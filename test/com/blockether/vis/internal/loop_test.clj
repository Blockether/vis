(ns com.blockether.vis.internal.loop-test
  (:require
    [babashka.http-client :as http]
    [charred.api :as json]
    [com.blockether.vis-python-runtime :as python-runtime]
    [com.blockether.vis.internal.gateway.wiring :as wiring]
    [com.blockether.vis.test-python-context :as tpc]
    [com.blockether.vis.test-temp :as test-temp]
    [com.blockether.vis.internal.foundation.shell :as shell]
    [com.blockether.vis.internal.foundation.shim-attach :as shim-attach]
    [com.blockether.vis.internal.foundation.housekeeping :as housekeeping]
    [com.blockether.vis.internal.gateway.resources :as resources]
    [com.blockether.vis.test-provider-policies :as policies]
    [clojure.java.io]
    [clojure.string :as str]
    [com.blockether.svar.core :as svar]
    [com.blockether.svar.internal.router :as svar-router]
    [com.blockether.svar.internal.llm :as svar-llm]
    [com.blockether.vis.internal.activity.core :as activity]
    [com.blockether.vis.internal.activity.event :as activity-event]
    [com.blockether.vis.internal.content :as content]
    [com.blockether.vis.internal.context.agents :as agents]
    [com.blockether.vis.internal.context.loop :as ctx-loop]
    [com.blockether.vis.internal.extension.client :as client-extensions]
    [com.blockether.vis.internal.extension.core :as extension]
    [com.blockether.vis.internal.channel.form :as form]
    [com.blockether.vis.internal.gateway.state :as gateway-state]
    [com.blockether.vis.internal.loop :as lp]
    [com.blockether.vis.internal.loop.accounting :as accounting]
    [com.blockether.vis.internal.loop.compaction :as compaction]
    [com.blockether.vis.internal.loop.environment :as loop-env]
    [com.blockether.vis.internal.loop.errors :as loop-errors]
    [com.blockether.vis.internal.loop.iteration :as iteration]
    [com.blockether.vis.test-direct-execution :as direct-exec]
    [com.blockether.vis.internal.context.renderer :as ctx-renderer]
    [com.blockether.vis.internal.runtime.block-execution :as block-execution]
    [com.blockether.vis.internal.runtime.execution :as runtime-execution]
    [com.blockether.vis.internal.runtime.worker-lifecycle :as lifecycle]
    [com.blockether.vis.internal.session.runtime :as session-runtime]
    [com.blockether.vis.internal.loop.router :as loop-router]
    [com.blockether.vis.internal.loop.transcript :as transcript]
    [com.blockether.vis.internal.loop.turn :as turn]
    [com.blockether.vis.internal.provider.service :as providers]
    [com.blockether.vis.internal.python.extensions :as python-extensions]
    [com.blockether.vis.internal.python.host :as python-host]
    [com.blockether.vis.internal.python.worker :as python-worker]
    [com.blockether.vis.internal.sandbox.policy]
    [com.blockether.vis.internal.context.prompt :as prompt]
            [com.blockether.vis.direct-surface :as direct-surface]
    [com.blockether.vis.internal.context.engine :as eng]
    [com.blockether.vis.internal.session.titling :as titling]
    [com.blockether.vis.internal.config.runtime-settings :as rt]
    [com.blockether.vis.internal.session.cancellation :as cancellation]
    [com.blockether.vis.internal.view.core :as hi]
    [com.blockether.vis.internal.channel.events :as ce]
    [com.blockether.vis.internal.provider.auth-health :as auth-health]
    [com.blockether.vis.internal.provider.error :as perr]
    [com.blockether.vis.internal.config.core :as config]
    [com.blockether.vis.internal.extension.provider-callbacks :as provider-callbacks]
    [com.blockether.vis.internal.extension.registry :as registry]
    [com.blockether.vis.test-direct-checkpoint :as direct-checkpoint]
    [com.blockether.vis.internal.python.env :as env]
    [com.blockether.vis.internal.persistance.core :as persistance]
    [com.blockether.vis.internal.persistance.sqlite.test-helpers :as sqlite-test]
    [com.blockether.vis.internal.paths :as paths]
    [taoensso.telemere :as tel]
    [com.blockether.vis.internal.session.model :as session-model]
    [com.blockether.vis.internal.config.toggles :as toggles]
    [com.blockether.vis.internal.util :as util]
    [com.blockether.vis.internal.workspace.core :as workspace]
    [com.blockether.vis.internal.attachment.vision-describe :as vision-describe]
    [com.blockether.vis.internal.session.goals :as goals]
    [lazytest.core :refer [around-each defdescribe describe it expect set-ns-context! throws?]])
  (:import [com.sun.net.httpserver HttpExchange HttpHandler HttpServer]
           [java.net InetSocketAddress]
           [java.util.concurrent Executors]))

(defn- by-turn-id
  "A `db-read-session-turns` stub built from a stub that reads one turn."
  [read-one]
  (fn [db session-id turn-ids]
    (into {}
          (keep (fn [id]
                  (when-some [turn (read-one db session-id id)]
                    [(str id) turn])))
          turn-ids)))

(wiring/install!)

;; The turn loop reads routing policy from the provider catalog; every test routes
;; through the first-party declarations, as a booted engine does.
(set-ns-context! [(around-each [f]
                               ;; Session tests use declared fixture tools, never packages from the developer checkout.
                               (with-redefs [python-extensions/ensure-python-extensions-loaded!
                                             (constantly {:loaded 0 :failed 0 :changed? false})]
                                 (policies/with-policies f)))])

(defdescribe
  python-providers-before-router-test
  (it "loads Python providers before resolving the first router, without reloading a warm router"
      (let [order
            (atom [])

            router
            {:providers [{:id :fixture}]}]

        (with-redefs-fn {#'loop-router/router-atom (atom nil)
                         #'python-extensions/ensure-python-extensions-loaded! (fn []
                                                                                (swap! order conj
                                                                                  :extensions))
                         #'config/load-config (fn [_]
                                                (swap! order conj :config)
                                                {:fixture true})
                         #'loop-router/build-router (fn [_]
                                                      (swap! order conj :build)
                                                      router)
                         #'loop-router/honor-config-roots! (fn [r _]
                                                             (swap! order conj :roots)
                                                             r)
                         #'providers/refresh-models-async! (fn [id _]
                                                             (expect (= :fixture id))
                                                             (swap! order conj :catalog))}
          (fn []
            (expect (= router (loop-router/get-router)))
            (expect (= router (loop-router/get-router)))
            (expect (= [:extensions :config :build :roots :catalog] @order)))))))

(defdescribe
  project-router-isolation-test
  (it
    "caches and rebuilds the router only for its project's merged configuration"
    (let [a
          (workspace/normalize-root "target/router-project-a")

          b
          (workspace/normalize-root "target/router-project-b")

          builds
          (atom [])]

      (with-redefs-fn {#'loop-router/router-atom (atom {})
                       #'config/load-config (fn [_]
                                              {:project workspace/*workspace-root*})
                       #'loop-router/build-router (fn [cfg]
                                                    (swap! builds conj cfg)
                                                    cfg)
                       #'loop-router/honor-config-roots! (fn [r _]
                                                           r)
                       #'providers/refresh-models-async! (fn [& _])}
        (fn []
          (binding [workspace/*workspace-root* a]
            (expect (false? (loop-router/router-initialized?)))
            (expect (= {:project a} (loop-router/get-router)))
            (expect (true? (loop-router/router-initialized?))))
          (binding [workspace/*workspace-root* b]
            (expect (false? (loop-router/router-initialized?)))
            (expect (= {:project b} (loop-router/get-router))))
          (binding [workspace/*workspace-root* a]
            (expect (= {:project a} (loop-router/get-router)))
            (loop-router/rebuild-router! {:project a :revision 2}))
          (binding [workspace/*workspace-root* b]
            (expect (= {:project b} (loop-router/get-router))))
          (binding [workspace/*workspace-root* a]
            (expect (= {:project a :revision 2} (loop-router/get-router))))
          (expect (= [{:project a} {:project b} {:project a :revision 2}] @builds)))))))

(defdescribe
  auto-bound-provider-precedence-test
  (it "does not promote preset transport fields to explicit config for auto-bound providers"
      (let [preset-row
            {:id :fixture
             :base-url "http://127.0.0.1:1/v1"
             :api-style :openai
             :models [{:name "fixture-model"}]}

            explicit-row
            (assoc preset-row :base-url "http://127.0.0.1:2/v1")

            seen
            (atom nil)]

        (with-redefs [providers/authenticated-preset-providers
                      (constantly [preset-row])

                      config/->svar-provider
                      (fn [p]
                        (reset! seen p)
                        p)]

          (#'loop-router/runtime-router-providers {:providers []})
          (expect (= (dissoc preset-row :base-url :api-style) @seen))
          (#'loop-router/runtime-router-providers {:providers [explicit-row]})
          (expect (= explicit-row @seen))))))

(defn- helper-router
  [provider-id network]
  (cond-> (svar/make-router [{:id provider-id
                              :api-key "test"
                              :base-url "http://127.0.0.1:1234/v1"
                              :models [{:name "model"}]}])
    network
    (update :providers
            #(mapv (fn [provider]
                     (assoc provider :network network))
                   %))))

(def ^:private helper-provider-network
  "Streaming policy the default helper router's provider carries.

   A local runtime prefills for minutes before its first token, so its own
   policy is deliberately wider than Vis' cloud-shaped runtime defaults — which
   is exactly the precedence these tests pin."
  {:timeout-ms 1800000
   :first-byte-timeout-ms 600000
   :idle-timeout-ms 600000
   :semantic-timeout-ms 600000})

(defn- captured-svar-ask-code-opts
  "Opts a global-router helper hands to `svar/ask-code!`, with no network call."
  ([invoke!]
   (captured-svar-ask-code-opts (helper-router :lmstudio helper-provider-network) invoke!))
  ([router invoke!]
   (let [seen (atom nil)]
     (with-redefs-fn {#'svar/session-capability (constantly nil)
                      #'loop-router/get-router (fn []
                                                 router)
                      #'svar/ask-code! (fn [router opts]
                                         (reset! seen {:router router :opts opts})
                                         {:blocks [] :raw ""})}
       invoke!)
     @seen)))

(defn- captured-ask-code-opts [opts] (captured-svar-ask-code-opts #(loop-router/ask-code! opts)))

(defn- captured-llm-text-opts [opts] (captured-svar-ask-code-opts #(loop-router/llm-text! opts)))

(def ^:private provider-error-explanation perr/provider-error-explanation)

(def ^:private turn-eval-evidence (deref #'transcript/turn-eval-evidence))

(def ^:private ask-code-block-observation (deref #'iteration/ask-code-block-observation))

(def ^:private log-stage-level (deref #'iteration/log-stage-level))

(defn- context-token-observations
  "Capture request-count diagnostics at the real dispatch boundary, without network IO."
  [{:keys [input-tokens counter error served-model accounting] :or {counter (constantly 1000)}}]
  (let [environment
        (loop-env/create-environment {:providers [{:id :lmstudio}]} {:db :memory})

        messages
        [{:role "user" :content "private-user-text"}
         {:role "assistant"
          :content [{:type "thinking"
                     :thinking "private-reasoning"
                     :thinking-signature "opaque-signed-reasoning"}]}]

        caught
        (atom nil)

        counted
        (atom [])

        result
        (atom nil)

        svar-log-data
        (atom nil)]

    (try
      (let [{:keys [signals]}
            (tel/with-signals
              (with-redefs [svar/session-capability (constantly nil)
                            svar/count-messages (fn ^long [model request]
                                                  (swap! counted conj [model request])
                                                  (long (counter model request)))
                            svar/count-tokens (fn ^long [_ _]
                                                20)
                            svar/ask-code!
                            (fn [_ _]
                              (reset! svar-log-data (#'svar-llm/log-data
                                                     {:request-id "upstream-request"}))
                              (if error
                                (throw error)
                                {:stop-reason :end
                                 :content "done"
                                 :routed/model (or served-model "gpt-4o")
                                 :routed/provider-id :lmstudio
                                 :request-accounting accounting
                                 :api-usage (when (some? input-tokens)
                                              {:input-tokens input-tokens :output-tokens 1})}))]

                (try (reset! result (iteration/run-iteration
                                      environment
                                      messages
                                      {:iteration 2
                                       :resolved-model {:provider :lmstudio :name "gpt-4o"}
                                       :request-context {:request-id "request-3"
                                                         :context-recovery-attempt 1
                                                         :prompt-base :resumed
                                                         :base-message-count 2
                                                         :trailer-iteration-count 0}}))
                     (catch Exception e (reset! caught e)))))]
        {:observations (filterv #(= ::transcript/context-token-counts (:id %)) signals)
         :health (:request-health @result)
         :error @caught
         :counted @counted
         :svar-log-data @svar-log-data
         :messages messages
         :session-id (:session-id environment)})
      (finally (loop-env/dispose-environment! environment)))))

(defdescribe
  context-token-logging-test
  (it "compares the same request in both directions and correlates the served route"
      ;; #186: logs and persisted breakdown must compare the same logical scope, including tools.
      (doseq [[input delta ratio] [[400 620 2.55] [2500 -1480 0.408]]]
        (let [{:keys [observations error health counted messages session-id svar-log-data]}
              (context-token-observations {:input-tokens input :served-model "gpt-4.1"})
              {:keys [level data]} (first observations)]

          (expect (nil? error))
          (expect (= 1 (count observations)))
          (expect (= :info level))
          (expect (= :succeeded (:outcome data)))
          (expect (= session-id (:session-id data)))
          (expect (= "request-3" (:request-id data)))
          (expect (= (:request-id data) (:query-id svar-log-data)))
          (expect (= (:iteration data) (:iteration svar-log-data)))
          (expect (= "upstream-request" (:request-id svar-log-data)))
          (expect (= 3 (:iteration data)))
          (expect (= 1 (:context-recovery-attempt data)))
          (expect (= :resumed (:prompt-base data)))
          (expect (= 0 (:trailer-iteration-count data)))
          (expect (= :lmstudio (:provider data)))
          (expect (= "gpt-4.1" (:model data)))
          (expect (= "gpt-4.1" (:local-estimate-model data)))
          (expect (some #{["gpt-4.1" [(first messages)]]} counted))
          (expect (= :logical-request (:counted-projection data)))
          (expect (= :svar-estimate (:local-count-source data)))
          (expect (= 1020 (:local-input-tokens data)))
          (expect (= (:local-input-tokens data)
                     (:estimated-input-tokens health)
                     (reduce + (map :tokens (:breakdown health)))))
          (expect (= :provider-usage (:provider-count-source data)))
          (expect (= input (:provider-input-tokens data)))
          (expect (= delta (:local-minus-provider-tokens data)))
          (expect (= ratio (:local-to-provider-ratio data)))
          (expect (= 1 (:thinking-block-count data)))
          (expect (= (count "opaque-signed-reasoning") (:thinking-signature-chars data)))
          (expect (not-any? #(str/includes? (pr-str data) %)
                            ["private-user-text" "private-reasoning" "opaque-signed-reasoning"])))))
  (it "uses prepared accounting from the served attempt without recounting logical replay"
      ;; #186: a routed fallback must not inherit the originally resolved model's count.
      (let [accounting
            {:source :svar-estimate
             :projection :prepared-request
             :model "gpt-4.1"
             :input-tokens 300
             :components {:messages 270 :instructions 10 :tools 17 :reply-priming 3}}

            {:keys [observations health error counted]}
            (context-token-observations {:input-tokens 250
                                         :served-model "gpt-4.1"
                                         :accounting accounting
                                         :counter (fn [& _]
                                                    (throw (ex-info "Must not recount" {})))})

            data
            (:data (first observations))]

        (expect (nil? error))
        (expect (empty? counted))
        (expect (= :prepared-request (:counted-projection health) (:counted-projection data)))
        (expect (= 300 (:estimated-input-tokens health) (:local-input-tokens data)))
        (expect (= 250 (:provider-input-tokens data)))
        (expect (= 50 (:local-minus-provider-tokens data)))))
  (it "logs prepared rejection accounting without reporting it as measured usage"
      ;; #186: provider rejections may identify the fallback only in prepared accounting.
      (let [error
            (ex-info "Context overflow"
                     {:type :svar.core/context-overflow
                      :input-tokens 1000
                      :max-input-tokens 900
                      :request-accounting {:source :svar-estimate
                                           :projection :prepared-request
                                           :model "gpt-4.1"
                                           :input-tokens 1000
                                           :components {:messages 997 :reply-priming 3}}})

            result
            (context-token-observations {:error error})

            data
            (:data (first (:observations result)))]

        (expect (identical? error (:error result)))
        (expect (= :prepared-request (:counted-projection data)))
        (expect (= "gpt-4.1" (:model data)))
        (expect (= 1000 (:local-input-tokens data)))
        (expect (= :unavailable (:provider-count-source data)))
        (expect (nil? (:local-minus-provider-tokens data)))))
  (it "keeps missing and zero provider counts distinct, without manufacturing a ratio"
      (doseq [input [nil 0]]
        (let [{:keys [observations error]} (context-token-observations {:input-tokens input})
              data (:data (first observations))]

          (expect (nil? error))
          (expect (= 1 (count observations)))
          (expect (= input (:provider-input-tokens data)))
          (expect (= (if (some? input) :provider-usage :unavailable) (:provider-count-source data)))
          (expect (nil? (:local-to-provider-ratio data))))))
  (it "does not let a diagnostic tokenizer failure fail a successful request or expose its message"
      (let [{:keys [observations error]}
            (context-token-observations {:input-tokens 400
                                         :counter (fn [& _]
                                                    (throw (ex-info "private-tokenizer-data" {})))})

            data
            (:data (first observations))]

        (expect (nil? error))
        (expect (= 1 (count observations)))
        (expect (= 400 (:provider-input-tokens data)))
        (expect (nil? (:local-input-tokens data)))
        (expect (= :unavailable (:local-count-source data)))
        (expect (nil? (:local-to-provider-ratio data)))
        (expect (not (str/includes? (pr-str data) "private-tokenizer-data"))))))

(defdescribe
  prepared-responses-health-test
  ;; #186: exercise public Svar routing + the real Responses adapter through Vis.
  ;; Only the provider transport is replaced; no paid requests or private payloads.
  (it
    "keeps prepared counts and same-call usage aligned across replay growth and folding"
    (let [base-environment
          (loop-env/create-environment {:providers [{:id :lmstudio}]} {:db :memory})

          model
          "gpt-6-astra"

          router
          (svar/make-router [{:id :prepared-test
                              :api-key "test"
                              :base-url "http://127.0.0.1:1"
                              :api-style :openai-compatible-responses
                              :models [{:name model :context 272000}]}])

          environment
          (assoc base-environment :router router)

          sent
          (atom [])

          dense
          (apply str (repeat 200 "result ąć中文={x:17}; "))

          replay
          (fn [size producing-model]
            [{:role "system" :content "System instructions"}
             {:role "user" :content "Check the result"}
             {:role "assistant"
              :model producing-model
              :content
              [{:type "thinking"
                :thinking "brief"
                :thinking-signature (json/write-json-str {:type "reasoning"
                                                          :id "rs_test"
                                                          :encrypted_content (apply str
                                                                               (repeat size "A"))
                                                          :summary []})}
               {:type "tool_use" :id "call_1" :name "py3" :input {:code "print(1)"}}]}
             {:role "user"
              :content [{:type "tool_result"
                         :tool_use_id "call_1"
                         :content [{:type "text" :text dense}]}]}])]

      (try (with-redefs [svar-llm/openai-responses-completion
                         (fn [body _]
                           (swap! sent conj body)
                           {:content "Done."
                            :api-usage {:input-tokens (+ 100 (count @sent)) :output-tokens 1}})]
             (doseq [messages [(replay 1000 model) (replay 2000 model) (replay 2000 "gpt-5.6-sol")
                               [{:role "system" :content "Fold checkpoint"}
                                {:role "user" :content "Resume work"}]]]
               (let [result (iteration/run-iteration environment
                                                     messages
                                                     {:resolved-model {:provider :prepared-test
                                                                       :name model}})
                     health (:request-health result)
                     expected (svar-router/count-responses-request model (last @sent))]

                 (expect (= :prepared-request (:counted-projection health)))
                 (expect (= model (:token-count-model health)))
                 (expect (= expected
                            (:estimated-input-tokens health)
                            (reduce + 0 (map :tokens (:breakdown health)))))
                 (expect (= (+ 100 (count @sent)) (get-in result [:api-usage :input-tokens])))
                 (expect (not (str/includes? (pr-str health) dense))))))
           (finally (loop-env/dispose-environment! base-environment)))))
  ;; Regression: Blockether/vis#268 — prepared accounting merged every injected
  ;; instruction into one row, hiding the workspace AGENTS.md it had just sent.
  (it
    "attributes injected project guidance inside a real prepared request"
    (let [base-environment
          (loop-env/create-environment {:providers [{:id :lmstudio}]} {:db :memory})

          model
          "gpt-6-astra"

          environment
          (assoc base-environment
            :router (svar/make-router [{:id :prepared-test
                                        :api-key "test"
                                        :base-url "http://127.0.0.1:1"
                                        :api-style :openai-compatible-responses
                                        :models [{:name model :context 272000}]}]))

          sent
          (atom [])]

      (try
        (with-redefs [agents/primary-instructions
                      (constantly {:files [{:scope :project
                                            :source :agents-md
                                            :path "/work/AGENTS.md"
                                            :content (apply str (repeat 40 "house rule "))}]})

                      agents/added-root-guidance-index
                      (constantly [])

                      svar-llm/openai-responses-completion
                      (fn [body _]
                        (swap! sent conj body)
                        {:content "Done." :api-usage {:input-tokens 100 :output-tokens 1}})]

          (let [messages
                (conj (vec (prompt/assemble-stable-prompt-messages {} {:active-extensions []}))
                      {:role "user" :content "Which fixed context can I cut?"})

                health
                (:request-health (iteration/run-iteration environment
                                                          messages
                                                          {:resolved-model {:provider :prepared-test
                                                                            :name model}}))

                row
                (fn [label]
                  (first (filter #(= label (:label %)) (:breakdown health))))]

            (expect (= :prepared-request (:counted-projection health)))
            (expect (= (svar-router/count-responses-request model (last @sent))
                       (:estimated-input-tokens health)
                       (reduce + 0 (map :tokens (:breakdown health)))))
            (expect (= {:label "Main AGENTS.md" :path "/work/AGENTS.md"}
                       (select-keys (row "Main AGENTS.md") [:label :path])))
            (expect (pos? (long (:tokens (row "Runtime rules") 0))))
            (expect (not (str/includes? (pr-str health) "house rule")))))
        (finally (loop-env/dispose-environment! base-environment))))))

(defdescribe
  context-overflow-logging-test
  (it "never relabels a preflight or unattributed rejection as provider usage"
      ;; Session 33cfa509: local preflight counts were logged as provider-tokens.
      (doseq [[type source expected] [[:svar.core/context-overflow nil :preflight]
                                      [:svar.tokens/context-overflow :preflight :preflight]
                                      [:svar.tokens/context-overflow :provider :provider]
                                      [:svar.tokens/context-overflow nil :unknown]]]
        (let [rejection (ex-info "private-provider-message"
                                 {:type type
                                  :source source
                                  :input-tokens 276317
                                  :max-input-tokens 272000
                                  :body "private-provider-body"})
              {:keys [observations error]} (context-token-observations {:error rejection})
              {:keys [level data]} (first observations)]

          (expect (identical? rejection error))
          (expect (= 1 (count observations)))
          (expect (= :warn level))
          (expect (= :context-overflow (:outcome data)))
          (expect (= expected (:rejection-source data)))
          (expect (= (if (= :provider expected) :provider-error :unspecified)
                     (:reported-count-source data)))
          (expect (= 276317 (:reported-input-tokens data)))
          (expect (= 272000 (:reported-input-limit data)))
          (expect (= 1020 (:local-input-tokens data)))
          (expect (= :unavailable (:provider-count-source data)))
          (expect (nil? (:provider-input-tokens data)))
          (expect (nil? (:local-to-provider-ratio data)))
          (expect (not-any? #(str/includes? (pr-str data) %)
                            ["private-provider-message" "private-provider-body" "private-user-text"
                             "private-reasoning" "opaque-signed-reasoning"])))))
  (it
    "correlates the terminal no-fold decision with the exact failed dispatch"
    (let [environment
          (loop-env/create-environment (helper-router :lmstudio nil) {:db :memory})

          tid
          (persistance/db-store-session-turn! (:db-info environment)
                                              {:parent-session-id (:session-id environment)
                                               :user-request "measure"})

          calls
          (atom 0)]

      (try
        (let [{:keys [signals]}
              (tel/with-signals
                (with-redefs [svar/session-capability
                              (constantly nil)

                              svar/ask-code!
                              (fn [_ _]
                                (swap! calls inc)
                                (throw (ex-info "Context overflow"
                                                {:type :svar.core/context-overflow
                                                 :input-tokens 276317
                                                 :max-input-tokens 272000})))]

                  (iteration/iteration-loop environment "measure" {:session-turn-id tid})))

              failed
              (:data (first (filter #(= ::transcript/context-token-counts (:id %)) signals)))

              terminal
              (:data (first (filter #(= ::iteration/context-overflow-terminal (:id %)) signals)))

              correlation
              [:request-id :session-id :session-turn-id :iteration :prompt-base :base-message-count
               :trailer-iteration-count]]

          (expect (= 1 @calls))
          (expect (some? (:request-id failed)))
          (expect (= (select-keys failed correlation) (select-keys terminal correlation)))
          (expect (= 0 (:trailer-iteration-count terminal)))
          (expect (= :canonical (:prompt-base terminal)))
          (expect (= :preflight (:rejection-source terminal)))
          (expect (= 1 (:recovery-attempts terminal)))
          (expect (false? (:output-started? terminal))))
        (finally (loop-env/dispose-environment! environment))))))

(defdescribe
  request-health-persistence-test
  (it
    "persists the served request's input and ceiling, leaving unknown model limits absent"
    (let [router
          (svar/make-router [{:id :lmstudio
                              :base-url "http://127.0.0.1:1234/v1"
                              :api-key "test"
                              :models [{:name "pinned" :input-limit 1000000}
                                       {:name "small" :input-limit 128000}]}])

          environment
          (loop-env/create-environment router {:db :memory})

          db
          (:db-info environment)

          sid
          (:session-id environment)]

      (try (doseq [[model input expected-limit expected-budget]
                   [["small" 32000 128000 115200] ["not-in-catalog" 4000 nil 200000]]]
             (let [tid (persistance/db-store-session-turn! db
                                                           {:parent-session-id sid
                                                            :user-request "measure"})]
               (with-redefs [svar/session-capability (constantly nil)
                             svar/ask-code! (fn [_ _]
                                              {:stop-reason :end
                                               :tool-calls []
                                               :content "done"
                                               :routed/provider-id :lmstudio
                                               :routed/model model
                                               :api-usage {:input-tokens input :output-tokens 1}
                                               :tokens {}})]

                 (iteration/iteration-loop environment "measure" {:session-turn-id tid}))
               (let [usage (persistance/db-session-usage-stats db sid)
                     health (:health usage)]

                 (expect (= input (:last-request-tokens health)))
                 (expect (= expected-limit (:model-input-limit health)))
                 (expect (= expected-budget (:budget-tokens health)))
                 (expect (= (* 3/4 expected-budget) (:reminder-tokens health)))
                 (expect (seq (:breakdown health)))
                 ;; #186: retain the estimate's scope and total alongside its own measured input.
                 (expect (= :logical-request (:counted-projection health)))
                 (expect (= (:estimated-input-tokens health)
                            (reduce + (map :tokens (:breakdown health)))))
                 (expect (false? (:stale health))))))
           (expect (= 36000 (:input-tokens (persistance/db-session-usage-stats db sid))))
           (finally (loop-env/dispose-environment! environment))))))

(defdescribe
  model-family-budget-test
  (it
    "prices turn start and persisted health with the routed window and the family budget"
    (doseq [[model limits expected-limit expected-budget]
            [["claude-opus-5-5" {:context 1000000 :output-limit 128000} 872000 250000]
             ["gpt-6-sol" {:context 272000 :input-limit 272000 :output-limit 128000} 204000
              183600]]]
      (let [router (svar/make-router [{:id :lmstudio
                                       :base-url "http://127.0.0.1:1234/v1"
                                       :api-key "test"
                                       :models [(assoc limits :name model)]}])
            environment (loop-env/create-environment router {:db :memory})
            db (:db-info environment)
            sid (:session-id environment)
            first-request (atom nil)]

        (try (let [tid (persistance/db-store-session-turn! db
                                                           {:parent-session-id sid
                                                            :user-request "measure"})]
               (with-redefs [svar/session-capability (constantly nil)
                             svar/ask-code! (fn [_ _]
                                              (compare-and-set! first-request
                                                                nil
                                                                (get @(:ctx-atom environment)
                                                                     "engine_utilization"))
                                              {:stop-reason :end
                                               :tool-calls []
                                               :content "done"
                                               :routed/provider-id :lmstudio
                                               :routed/model model
                                               :api-usage {:input-tokens 32000 :output-tokens 1}
                                               :tokens {}})]

                 (iteration/iteration-loop environment "measure" {:session-turn-id tid}))
               ;; Turn start priced the catalog's raw window (1M for Opus) until the
               ;; first response replaced it with Svar's routed budget.
               (expect (= expected-limit (get @first-request "model_input_limit")))
               (expect (= expected-budget (get @first-request "auto_compress_above")))
               (let [health (:health (persistance/db-session-usage-stats db sid))]
                 (expect (= expected-limit (:model-input-limit health)))
                 (expect (= expected-budget (:budget-tokens health)))
                 (expect (= (long (Math/ceil (* 0.75 expected-budget)))
                            (:reminder-tokens health)))))
             (finally (loop-env/dispose-environment! environment)))))))

(defn- fold-usage-scenario
  "Drive Python folding, persisted accounting and the next provider request together."
  ([fold-code] (fold-usage-scenario fold-code 0))
  ([fold-code prior-folds]
   (let [router
         (svar/make-router [{:id :lmstudio
                             :base-url "http://127.0.0.1:1234/v1"
                             :api-key "test"
                             :models [{:name "model" :input-limit 1000000}]}])

         environment
         (loop-env/create-environment router {:db :memory})

         db
         (:db-info environment)

         sid
         (:session-id environment)

         _
         (when (pos? prior-folds)
           (let [prior-tid (persistance/db-store-session-turn! db
                                                               {:parent-session-id sid
                                                                :user-request "prior work"})]
             (persistance/db-store-iteration! db
                                              {:session-turn-id prior-tid
                                               :idx 0
                                               :code "compact()"
                                               :status :done
                                               :forms [{:vis/tool-name "py3"
                                                        :src "compact()"
                                                        :stdout ""
                                                        :vis/fold-count prior-folds}]})))

         snapshots
         (atom [])

         checkpoints
         (atom [])

         tid
         (persistance/db-store-session-turn! db
                                             {:parent-session-id sid
                                              :user-request "fold settled work"})

         requests
         (atom [])

         steps
         [{:input 150000 :code "print('settled evidence')"} {:input 157843 :code fold-code}
          {:input 15614
           :code
           (str
             "print('sandbox-fold-count:', session['utilization'].get('fold_count'))\n"
             "print('sandbox-fold-measurement:', session['utilization'].get('fold_measurement'))")}
          {:input 20736}]]

     (try
       (with-redefs [svar/session-capability
                     (constantly nil)

                     svar/ask-code!
                     (fn [_ opts]
                       (let [idx
                             (count @requests)

                             {:keys [input code]}
                             (nth steps idx)]

                         (swap! requests conj (:messages opts))
                         (swap! snapshots conj (ctx-loop/session-snapshot environment))
                         ;; Capture data here: test failures must not become provider errors.
                         (when (= idx 2)
                           (swap! checkpoints conj
                             [(get @(:ctx-atom environment) "session_summaries")
                              (get (persistance/db-load-latest-ctx db sid) "session_summaries")]))
                         (merge {:api-usage {:input-tokens input :output-tokens 1}
                                 :routed/provider-id :lmstudio
                                 :routed/model "model"
                                 :tokens {}}
                                (if code
                                  {:stop-reason :tool-calls
                                   :tool-calls [{:id (str "call-" idx)
                                                 :name "py3"
                                                 :input {:code code}}]}
                                  {:stop-reason :end :tool-calls [] :content "done"}))))]

         (iteration/iteration-loop environment "fold settled work" {:session-turn-id tid}))
       (expect (= 4 (count @requests)))
       ;; A successful fold must survive before the turn finalizer runs.
       (doseq [[live saved] @checkpoints]
         (expect (= live saved)))
       (let [wire
             (str/join "\n" (filter string? (tree-seq coll? seq (last @requests))))

             readings
             (re-seq #"latest_measured_input_tokens[^\n]*?(\d+)" wire)

             folds
             (:fold-count (persistance/db-session-usage-stats db sid))]

         (expect (every? #(not (contains? (get % "session_utilization") "fold_count")) @snapshots))
         ;; Blockether/vis#174: provider-measured net change is retained in
         ;; request health, once for folds issued between the same two requests.
         (if (> folds prior-folds)
           (let [measurement (get-in (persistance/db-session-usage-stats db sid)
                                     [:health :fold-measurement])]
             (expect (= {"status" "measured"
                         "source" "provider_usage"
                         "before_input_tokens" 157843
                         "after_input_tokens" 15614
                         "net_reduction_tokens" 142229
                         "fold_count" (- folds prior-folds)}
                        (select-keys measurement
                                     ["status" "source" "before_input_tokens" "after_input_tokens"
                                      "net_reduction_tokens" "fold_count"])))
             (expect (= (get @(:ctx-atom environment) "engine_fold_measurement") measurement)))
           (expect (nil? (get-in (persistance/db-session-usage-stats db sid)
                                 [:health :fold-measurement]))))
         (expect (str/includes? wire "sandbox-fold-count: None"))
         (expect (str/includes? wire "sandbox-fold-measurement: None"))
         ;; The context text rounds 15614 to a step of 10000: the fresh value, not 157843.
         {:latest-input (some-> readings
                                last
                                second
                                parse-long)
          :folds folds})
       (finally (loop-env/dispose-environment! environment))))))

(defdescribe
  post-fold-utilization-and-accounting-test
  ;; Blockether/vis#174: the fold executes before run-iteration returns its usage.
  (it "prices the fold against the response that requested it, not the previous response"
      (let [baselines
            (atom [])

            original
            @#'compaction/compaction-verbs]

        (with-redefs-fn {#'compaction/compaction-verbs
                         (fn [& args]
                           (let [verbs
                                 (apply original args)

                                 fold
                                 (get verbs 'fold-session)

                                 ctx
                                 (first args)]

                             (assoc verbs
                               'fold-session
                               (fn [& params]
                                 (swap! baselines conj
                                   (get-in @ctx ["engine_utilization" "last_request_tokens"]))
                                 (apply fold params)))))}
          #(fold-usage-scenario "fold_session('-t1/i1', 'checkpoint')"))
        (expect (= [157843] @baselines))))
  ;; Regression: a successful fold looked ineffective because the next request
  ;; still carried pre-fold usage, and an unprinted receipt counted as zero folds.
  (it "keeps fresh provider usage and counts a fold without its printed receipt"
      (expect (= {:latest-input 20000 :folds 1}
                 (fold-usage-scenario
                   "fold_session('-t1/i1', 'evidence retained')\nprint('folded')"))))
  (it "counts folds invoked when the Python block prints nothing"
      (expect (= {:latest-input 20000 :folds 1}
                 (fold-usage-scenario "fold_session('-t1/i1', 'silent checkpoint')"))))
  (it "seeds resumed fold statistics before the first request"
      (expect (= {:latest-input 20000 :folds 4}
                 (fold-usage-scenario "fold_session('-t2/i1', 'resumed checkpoint')" 3))))
  (it "counts folds invoked through a helper even when a later statement fails"
      (expect (= {:latest-input 20000 :folds 2}
                 (fold-usage-scenario (str
                                        "def compact():\n    fold_session('-t1/i1', 'checkpoint')\n"
                                        "compact()\ncompact()\nraise ValueError('after folds')")))))
  (it "does not count fabricated receipts or a refused live-step fold"
      (expect (= {:latest-input 20000 :folds 0}
                 (fold-usage-scenario
                   (str "example = \"fold_session('-t1/i1', 'unused')\"\n"
                        "print('folded through t1/i1')\nfold_session('t1/i2', 'live')"))))))

(defn- context-delta-scenario
  "Run TURNS, each a vector of step codes (nil answers), on one environment. The
   `council` state changes while the first step runs. Answers each request's text."
  [turns]
  (let [router
        (svar/make-router [{:id :lmstudio
                            :base-url "http://127.0.0.1:1234/v1"
                            :api-key "test"
                            :models [{:name "model" :input-limit 1000000}]}])

        environment
        (loop-env/create-environment router {:db :memory})

        requests
        (atom [])

        steps
        (atom (vec (apply concat turns)))]

    (try
      (with-redefs [svar/session-capability
                    (constantly nil)

                    svar/ask-code!
                    (fn [_ opts]
                      (let [idx (count @requests)
                            code (nth @steps idx)]
                        (swap! requests conj
                          (str/join "\n" (filter string? (tree-seq coll? seq (:messages opts)))))
                        (when (zero? idx)
                          (swap! (:ctx-atom environment) assoc "session_council"
                            {"probe" "fold-delta-probe"}))
                        (merge {:api-usage {:input-tokens 1000 :output-tokens 1}
                                :routed/provider-id :lmstudio
                                :routed/model "model"
                                :tokens {}}
                               (if code
                                 {:stop-reason :tool-calls
                                  :tool-calls [{:id (str "call-" idx) :name "py3" :input {:code code}}]}
                                 {:stop-reason :end :tool-calls [] :content "done"}))))]

        (doseq [i (range (count turns))]
          (let [request (str "turn " (inc i))
                tid (persistance/db-store-session-turn! (:db-info environment)
                                                        {:parent-session-id (:session-id environment)
                                                         :user-request request})]
            (iteration/iteration-loop environment request {:session-turn-id tid})
            (persistance/db-update-session-turn! (:db-info environment) tid {:status :done}))))
      @requests
      (finally (loop-env/dispose-environment! environment)))))

(defdescribe
  fold-context-delta-test
  ;; A step delta `session[...] = …` rode only on its step. A rebuilt request dropped
  ;; it and the next delta diffed against the last emitted state, so the model kept the
  ;; old value of the key.
  (it "restates the session state after a fold removes the step that carried a change"
      (let [[first-request second-request last-request]
            (context-delta-scenario [["print('changed')" "fold_session('-t1/i1', 'changed')" nil]])]
        (expect (not (str/includes? first-request "fold-delta-probe")))
        (expect (str/includes? second-request "fold-delta-probe"))
        (expect (str/includes? last-request "folded t1/i1"))
        (expect (str/includes? last-request "fold-delta-probe"))))
  (it "restates the session state when a turn starts without the earlier request"
      (let [requests
            (context-delta-scenario [["print('changed')" nil] [nil]])

            turn-2
            (last requests)]

        (expect (= 3 (count requests)))
        (expect (str/includes? (second requests) "fold-delta-probe"))
        (expect (str/includes? turn-2 "session[\"council\"][\"probe\"] = \"fold-delta-probe\""))
        ;; Only the change from the frozen block, not the whole state again.
        (expect (not (str/includes? turn-2 "session[\"workspace\"] ="))))))

(defn- fold-durability-scenario
  "Resume an acknowledged fold after a terminal path that never saves the live context."
  [finish!]
  (let [db (persistance/db-create-connection! :memory)]
    (try
      (let [ws (persistance/db-workspace-insert! db
                                                 {:repo-id "fold-test" :root "/tmp/vis-fold-test"})
            sid (persistance/db-store-session! db {:workspace-id (:id ws)})
            prior
            (persistance/db-store-session-turn! db {:parent-session-id sid :user-request "prior"})
            old {"session_turn" 1
                 "session_summaries" [{"through" "t1/i1" "at_turn" 1 "gist" "old checkpoint"}]}
            _ (persistance/db-update-session-turn! db prior {:status :done :ctx old})
            tid (persistance/db-store-session-turn! db
                                                    {:parent-session-id sid
                                                     :user-request "continue"})
            ca (atom (assoc old
                       "session_turn" 2
                       "engine_iter_universe" ["t1/i1" "t2/i1"]))
            environment {:db-info db
                         :session-id sid
                         :ctx-atom ca
                         :turn-state-atom
                         (atom {:session-turn-id tid
                                :session-turn-state-id
                                (:state-id (last (persistance/db-list-session-turn-states db tid)))
                                :turn-position 2
                                :iteration 2
                                :form-idx 0})}
            fold
            (get
              (#'compaction/compaction-verbs ca nil #(#'compaction/checkpoint-fold! environment %))
              'fold-session)]

        (expect (str/includes? (fold "-t2/i1" "new checkpoint") "folded"))
        (let [saved (persistance/db-load-latest-ctx db sid)]
          (expect (= (get @ca "session_summaries") (get saved "session_summaries")))
          (expect (not-any? #(str/starts-with? % "engine_") (keys saved)))
          (expect (not (contains? saved "session_scope")))
          (finish! environment tid)
          (expect (= saved (persistance/db-load-latest-ctx db sid)))
          (expect (= :interrupted (:status (persistance/db-read-session-turn db sid tid)))))
        (let [restored (persistance/db-load-latest-ctx db sid)
              projected (#'transcript/apply-summaries
                         [[0 {:forms-vec [{:scope "t1/i1/f1" :stdout "old"}]}]
                          [1 {:forms-vec [{:scope "t2/i1/f1" :stdout "settled"}]}]
                          [2 {:forms-vec [{:scope "t3/i1/f1" :stdout "live"}]}]]
                         (get restored "session_summaries"))]

          (expect (= [true true nil] (mapv (comp :collapsed? second) projected)))
          (expect (= "new checkpoint" (get (last (get restored "session_summaries")) "gist")))))
      (finally (persistance/db-dispose-connection! db)))))

(defdescribe fold-checkpoint-durability-test
             ;; Restart orphan recovery used to restore the preceding turn's older fold ledger.
             (it "retains the fold when restart recovery runs without a turn finalizer"
                 (fold-durability-scenario
                   (fn [environment _]
                     (expect (= 1 (lp/db-sweep-orphaned-running-turns! (:db-info environment)))))))
             (it "retains the fold when forced cancellation owns the terminal write"
                 (fold-durability-scenario
                   (fn [environment tid]
                     (with-redefs [lp/db-info (constantly (:db-info environment))]
                       (#'gateway-state/persist-forced-terminal!
                        (:session-id environment)
                        tid
                        {:status :interrupted :content [] :prior-outcome :cancelled})))))
             (it "does not acknowledge or publish a fold when checkpoint persistence fails"
                 (let [before
                       {"session_turn" 1 "engine_iter_universe" ["t1/i1"]}

                       ca
                       (atom before)

                       fold
                       (get (#'compaction/compaction-verbs
                             ca
                             nil
                             (fn [_]
                               (throw (ex-info "checkpoint unavailable" {}))))
                            'fold-session)]

                   (expect (throws? clojure.lang.ExceptionInfo #(fold "-t1/i1" "checkpoint")))
                   (expect (= before @ca)))))

(defn- fold-measurement-fixture
  "A foldable context whose stale utilization deliberately disagrees with the response."
  [response]
  (let [ctx (atom (#'transcript/record-provider-input
                   {"session_turn" 2
                    "engine_iter_universe" ["t1/i1" "t1/i2"]
                    "engine_iter_weights" {"t1/i1" 12000 "t1/i2" 3400}
                    "engine_utilization" {"last_request_tokens" 999999}}
                   response))]
    [ctx (get (#'compaction/compaction-verbs ctx) 'fold-session)]))

(defdescribe
  provider-fold-measurement-test
  ;; Blockether/vis#174: provider totals, not tokenizer estimates, settle a fold batch.
  (it
    "keeps signed net changes and refuses missing or incomparable provider samples"
    (let [response
          {:llm-provider :lmstudio :llm-model "model" :api-usage {:input-tokens 100000}}

          input-path
          [:api-usage :input-tokens]]

      (doseq [[before after turn expected]
              [[response (assoc-in response input-path 20000) 2
                {"status" "measured" "net_reduction_tokens" 80000}]
               [response response 2 {"status" "measured" "net_reduction_tokens" 0}]
               [response (assoc-in response input-path 120000) 2
                {"status" "measured" "net_reduction_tokens" -20000}]
               [(dissoc response :api-usage) response 2
                {"status" "unavailable" "reason" "missing_before_usage"}]
               [(assoc-in response input-path 0) response 2
                {"status" "unavailable" "reason" "missing_before_usage"}]
               [(assoc-in response input-path -1) response 2
                {"status" "unavailable" "reason" "missing_before_usage"}]
               [response (dissoc response :api-usage) 2
                {"status" "unavailable" "reason" "missing_after_usage"}]
               [response (assoc-in response input-path 0) 2
                {"status" "unavailable" "reason" "missing_after_usage"}]
               [response (assoc response :llm-provider :other) 2
                {"status" "unavailable" "reason" "route_changed"}]
               [response (assoc response :llm-model "other") 2
                {"status" "unavailable" "reason" "route_changed"}]
               [(dissoc response :llm-provider) response 2
                {"status" "unavailable" "reason" "unknown_route"}]
               [response (assoc response :llm-model " ") 2
                {"status" "unavailable" "reason" "unknown_route"}]
               [response response 3 {"status" "unavailable" "reason" "turn_changed"}]]]
        (let [[ctx fold] (fold-measurement-fixture before)]
          (expect (str/includes? (fold "t1/i1" "retained") "provider net change pending"))
          (swap! ctx assoc "session_turn" turn)
          (swap! ctx #'transcript/record-provider-input after)
          (let [measurement (get @ctx "engine_fold_measurement")]
            (expect (= expected
                       (select-keys measurement ["status" "reason" "net_reduction_tokens"])))
            (expect (= 1 (get measurement "fold_count")))
            (expect (= "provider_usage" (get measurement "source")))
            (expect (nil? (get-in (eng/session-view @ctx)
                                  ["session_utilization" "fold_measurement"])))
            ;; A later response must not settle the same fold again, even when the
            ;; first post-fold response had no usage or a different route.
            (swap! ctx #'transcript/record-provider-input response)
            (expect (= measurement (get @ctx "engine_fold_measurement"))))))))
  (it "groups folds before one response and starts the next batch from its fresh input"
      (let [response
            {:llm-provider :lmstudio :llm-model "model" :api-usage {:input-tokens 100000}}

            [ctx fold]
            (fold-measurement-fixture response)]

        (fold "t1/i1" "first")
        (fold "t1/i1" "refined")
        (swap! ctx #'transcript/record-provider-input
          (assoc-in response [:api-usage :input-tokens] 20000))
        (expect (= {"fold_count" 2 "net_reduction_tokens" 80000}
                   (select-keys (get @ctx "engine_fold_measurement")
                                ["fold_count" "net_reduction_tokens"])))
        (fold "t1/i2" "next batch")
        (expect (= {"status" "pending" "fold_count" 1 "before_input_tokens" 20000}
                   (select-keys (get @ctx "engine_fold_measurement")
                                ["status" "fold_count" "before_input_tokens"
                                 "net_reduction_tokens"])))
        (swap! ctx #'transcript/record-provider-input
          (assoc-in response [:api-usage :input-tokens] 30000))
        (expect (= {"status" "measured" "fold_count" 1 "net_reduction_tokens" -10000}
                   (select-keys (get @ctx "engine_fold_measurement")
                                ["status" "fold_count" "net_reduction_tokens"]))))))

(defdescribe
  loop-stage-logging-test
  (it "keeps routine telemetry debug-only but logs failed turns and timeouts at error level"
      (expect (= :debug (log-stage-level :provider-call/stop {:duration-ms 12})))
      (expect (= :error (log-stage-level :error {:reason :provider-failed})))
      (expect (= :error (log-stage-level :code-result {:timeout? true})))
      (expect (= :error (log-stage-level :turn/complete {:status :error})))
      (expect (= :info (log-stage-level :error {:reason :cancelled})))
      (expect (= :info (log-stage-level :turn/complete {:status :cancelled})))))

(defn- reasoning-effort-router
  []
  (svar/make-router [{:id :test-zai
                      :api-key "test"
                      :base-url "http://example.invalid"
                      :api-style :anthropic
                      :models [{:name "glm-5.3"
                                :reasoning? true
                                :reasoning-style :zai-effort
                                :reasoning-options [{:type "effort" :values ["high" "max"]}]}]}]))

(defdescribe
  provider-native-reasoning-effort-preflight-test
  (it "rejects unsupported effort before the iteration/provider phase"
      (let [provider-calls
            (atom 0)

            env
            {:db-info ::db :environment-id ::environment :router (reasoning-effort-router)}

            thrown
            (try (with-redefs [turn/run-turn! (fn [& _]
                                                (swap! provider-calls inc)
                                                (throw (ex-info "should not run" {})))]
                   (turn/turn! env
                               [{:role "user" :content "task"}]
                               {:reasoning-effort "medium" :settings-snapshot {}}))
                 nil
                 (catch clojure.lang.ExceptionInfo e e))]

        (expect (= 0 @provider-calls))
        (expect (= :vis/unsupported-reasoning-effort (:type (ex-data thrown))))
        (expect (= ["high" "max"] (:supported (ex-data thrown))))))
  (it
    "returns content-free health for the request actually handed to the provider"
    (let [environment
          (loop-env/create-environment {:providers [{:id :lmstudio}]} {:db :memory})

          messages
          [{:role "system" :content "core"} {:role "user" :content "abcdefgh"}]

          seen
          (atom nil)]

      (try (with-redefs [svar/session-capability
                         (constantly nil)

                         svar/ask-code!
                         (fn [_ opts]
                           (reset! seen opts)
                           {:stop-reason :end
                            :tool-calls []
                            :content "done"
                            :api-usage {:input-tokens 300 :output-tokens 1}
                            :tokens {}})]

             (let [result (iteration/run-iteration environment
                                                   messages
                                                   {:iteration 0
                                                    :resolved-model {:provider :lmstudio
                                                                     :name "local-model"}})]
               (expect (= (:request-health result)
                          (prompt/request-health environment
                                                 (:messages @seen)
                                                 (:tools @seen)
                                                 "local-model")))
               (expect (seq (get-in result [:request-health :breakdown])))
               (expect (not (str/includes? (pr-str (:request-health result)) "abcdefgh")))))
           (finally (loop-env/dispose-environment! environment)))))
  (it
    "does not inject a prompt for models without native reasoning"
    (let [environment
          (loop-env/create-environment {:providers [{:id :lmstudio
                                                     :network {:timeout-ms 1800000
                                                               :first-byte-timeout-ms 600000
                                                               :idle-timeout-ms 600000
                                                               :semantic-timeout-ms 600000}}]}
                                       {:db :memory})

          seen
          (atom nil)

          messages
          [{:role "system" :content "core"} {:role "user" :content "task"}]

          message-text
          (fn [{:keys [content]}]
            (if (string? content) content (apply str (keep :text content))))]

      (try (with-redefs [svar/session-capability
                         (constantly nil)

                         svar/ask-code!
                         (fn [_router opts]
                           (reset! seen opts)
                           {:stop-reason :end :tool-calls [] :content "done" :tokens {}})]

             (iteration/run-iteration environment
                                      messages
                                      {:iteration 0
                                       :reasoning-level :deep
                                       :resolved-model
                                       {:provider :lmstudio :name "local-model" :reasoning? false}})
             (expect (= ["system" "user"] (mapv :role (:messages @seen))))
             (expect (= ["core" "task"] (mapv message-text (:messages @seen))))
             (expect (not (contains? @seen :reasoning))))
           (expect (= 1800000 (:timeout-ms @seen)))
           (expect (= 600000 (:first-byte-timeout-ms @seen)))
           (expect (= 600000 (:idle-timeout-ms @seen)))
           (expect (= 600000 (:semantic-timeout-ms @seen)))
           ;; Provider policy leaves Vis' existing pre-header TTFT behavior intact.
           (expect (= rt/ASK_CODE_TTFT_TIMEOUT_MS (:ttft-timeout-ms @seen)))
           (finally (loop-env/dispose-environment! environment)))))
  (it "builds valid evidence for same-model retries"
      (let [iteration
            {:iteration 1
             :provider "zai-coding-plan"
             :model "glm-5.3"
             :effective "high"
             :wire-style :zai-effort
             :wire-fragment {:thinking {:type "enabled"} :reasoning_effort "high"}
             :fallback? false
             :selected {:provider "zai-coding-plan" :model "glm-5.3"}
             :requested "high"}

            eval
            (turn-eval-evidence "high" [{:reasoning-effort iteration}])]

        (expect (true? (:valid? eval)))
        (expect (= [iteration] (get-in eval [:reasoning-effort :iterations])))))
  (it "explains invalid evidence when no iteration completed"
      (let [eval (turn-eval-evidence "high" [])]
        (expect (false? (:valid? eval)))
        (expect (= :missing-reasoning-effort-evidence (get-in eval [:invalid-reasons 0 :type])))))
  (it "a later provider/model fallback invalidates the whole eval"
      (let [base
            {:provider "zai-coding-plan"
             :model "glm-5.3"
             :effective "max"
             :wire-style :zai-effort
             :wire-fragment {:thinking {:type "enabled"} :reasoning_effort "max"}
             :selected {:provider "zai-coding-plan" :model "glm-5.3"}
             :requested "max"}

            eval
            (turn-eval-evidence "max"
                                [{:reasoning-effort (assoc base
                                                      :iteration 1
                                                      :fallback? false)}
                                 {:reasoning-effort (assoc base
                                                      :iteration 2
                                                      :provider "zai"
                                                      :fallback? true)}])]

        (expect (false? (:valid? eval)))
        (expect (= :provider-model-fallback (get-in eval [:invalid-reasons 0 :type])))
        (expect (= 2 (count (get-in eval [:reasoning-effort :iterations]))))))
  (it
    "threads raw max unchanged and bypasses abstract quick translation"
    (let [environment
          (loop-env/create-environment ::router {:db :memory})

          seen
          (atom nil)]

      (try (with-redefs [svar/session-capability
                         (constantly nil)

                         svar/ask-code!
                         (fn [_router opts]
                           (reset! seen opts)
                           {:stop-reason :end
                            :tool-calls []
                            :content "done"
                            :tokens {}
                            :routed/reasoning-effort {:requested "max"
                                                      :effective "max"
                                                      :supported ["high" "max"]
                                                      :wire-style :zai-effort
                                                      :extra-body {:thinking {:type "enabled"}
                                                                   :reasoning_effort "max"}}})]

             (let [result (iteration/run-iteration environment
                                                   []
                                                   {:iteration 0
                                                    :reasoning-level :quick
                                                    :reasoning-effort "max"
                                                    :resolved-model {:provider :zai-coding-plan
                                                                     :name "glm-5.3"
                                                                     :reasoning? true
                                                                     :reasoning-style
                                                                     :zai-effort}})]
               (expect (= "max" (:reasoning-effort @seen)))
               (expect (not (contains? @seen :reasoning)))
               (expect (= "max" (get-in result [:reasoning-effort-resolution :effective])))))
           (finally (loop-env/dispose-environment! environment)))))
  (it "sends the preferred provider rung beside the abstract level"
      (let [environment
            (loop-env/create-environment ::router {:db :memory})

            seen
            (atom nil)]

        (try (with-redefs [svar/session-capability
                           (constantly nil)

                           svar/ask-code!
                           (fn [_router opts]
                             (reset! seen opts)
                             {:stop-reason :end :tool-calls [] :content "done" :tokens {}})]

               (iteration/run-iteration environment
                                        []
                                        {:iteration 0
                                         :reasoning-level :quick
                                         :preferred-reasoning-effort "xhigh"
                                         :resolved-model {:provider :zai-coding-plan
                                                          :name "glm-5.3"
                                                          :reasoning? true
                                                          :reasoning-effort? true}})
               ;; svar picks the nearest rung of each attempted model; a model
               ;; without rungs keeps the abstract level.
               (expect (= "xhigh" (:preferred-reasoning-effort @seen)))
               (expect (contains? @seen :reasoning))
               (expect (not (contains? @seen :reasoning-effort))))
             (finally (loop-env/dispose-environment! environment))))))

(defdescribe
  thinking-display-ask-opts-test
  "The `thinking_summary` toggle becomes svar's `:thinking-display` ask opt."
  (let [ask-opts
        (fn [overrides]
          (let [environment (loop-env/create-environment ::router {:db :memory})
                seen (atom nil)]

            (try (with-redefs [svar/session-capability (constantly nil)
                               svar/ask-code!
                               (fn [_router opts]
                                 (reset! seen opts)
                                 {:stop-reason :end :tool-calls [] :content "done" :tokens {}})]

                   (binding [toggles/*overrides* overrides]
                     (iteration/run-iteration environment
                                              []
                                              {:iteration 0
                                               :resolved-model {:provider :anthropic
                                                                :name "claude-opus-5"
                                                                :reasoning? true
                                                                :thinking-display-style
                                                                :anthropic-display}}))
                   @seen)
                 (finally (loop-env/dispose-environment! environment)))))]
    (it "omits the thinking when the session turns it off"
        (expect (= "omitted" (:thinking-display (ask-opts {"thinking_summary" false})))))))

(def ^:private prose-beyond-code (deref #'transcript/prose-beyond-code))

(def ^:private test-prompt-cache-context {:id "pcctx-v1-test" :fixed-prefix-weight 0})

(defn- sample-prompt-cache!
  [history provider model messages input-tokens cache-read-tokens request-start-ms]
  (dissoc (#'transcript/note-prompt-cache-request!
           history
           provider
           model
           test-prompt-cache-context
           messages
           input-tokens
           cache-read-tokens
           request-start-ms)
    :reuse-kind))

(defn- complete-prompt-cache!
  "Build the disk-checkpoint fixture separately from the compact live history."
  [history provider model messages turn-position summaries stable-count assistant]
  (swap! history update
    [provider (str model)]
    #'transcript/completed-prompt-cache-entry
    messages
    turn-position
    summaries
    stable-count
    assistant))

(defn- resume-prompt-cache-context
  [history provider model context turn-position summaries stable-messages turn-messages]
  (#'transcript/resumable-prompt-message-base
   {:route [provider (str model)] :entry (get @history [provider (str model)])}
   provider
   model
   context
   turn-position
   summaries
   stable-messages
   turn-messages))

(defn- resume-prompt-cache
  [history provider model turn-position summaries stable-messages turn-messages]
  (resume-prompt-cache-context history
                               provider
                               model
                               test-prompt-cache-context
                               turn-position
                               summaries
                               stable-messages
                               turn-messages))

(defn- estimate-from-request-fixtures
  [history & args]
  (apply #'iteration/request-context-estimator
    (update-vals history #'transcript/compact-prompt-cache-entry)
    args))

(defdescribe
  prompt-cache-prefix-weight-reuse-test
  (it
    "serializes only the changed suffix of a same-context request"
    (let [prefix
          [{:role "system" :content "stable"} {:role "user" :content "first"}]

          appended
          (conj prefix {:role "assistant" :content "answer"})

          rewritten
          [(first prefix) {:role "user" :content "different"}]

          render
          util/canonical-json]

      (doseq [[messages context expected-renders]
              [[prefix test-prompt-cache-context 0] [appended test-prompt-cache-context 1]
               [rewritten test-prompt-cache-context 1]
               [prefix (assoc test-prompt-cache-context :id "changed") 2]
               [[] test-prompt-cache-context 0]]]
        (let [history (atom {})
              calls (atom 0)]

          (sample-prompt-cache! history :fixture "model" prefix 100 0 0)
          (with-redefs [util/canonical-json (fn [value]
                                              (swap! calls inc)
                                              (render value))]
            (#'transcript/note-prompt-cache-request!
             history
             :fixture
             "model"
             context
             messages
             120
             0
             1))
          ;; Equal messages may reuse a fingerprint, so a render count is an upper bound.
          (expect (<= @calls expected-renders))
          (expect (= (mapv #(count (render %)) messages)
                     (get-in @history [[:fixture "model"] :weights]))))))))

(defdescribe
  prompt-cache-reusable-prefix-test
  "The reuse denominator is what the previous same-route request could still have
   left in the provider cache. A fold, a rewrite or an expiry is CLASSIFIED and
   keeps its denominator: a metric that drops its own misses can only report
   survivors."
  (it
    "includes the fixed tool prefix, honors measured reads, and names estimated samples"
    (let [sample!
          @#'transcript/note-prompt-cache-request!

          prior
          [{:role "system" :content "stable"}
           {:role "user" :content (apply str (repeat 100 "old"))}]

          rewrite
          [{:role "system" :content "stable"} {:role "user" :content "folded"}]

          context
          {:id "pcctx-v1-tools" :fixed-prefix-weight 1000}

          no-fixed
          {:id "pcctx-v1-no-tools" :fixed-prefix-weight 0}

          with-fixed
          (atom {})

          without-fixed
          (atom {})]

      (expect (= {:reusable-tokens 0 :continuity :initial :reuse-kind nil}
                 (sample! with-fixed :anthropic "opus" context prior 10000 0 0)))
      (sample! without-fixed :anthropic "opus" no-fixed prior 10000 0 0)
      (let [estimated
            (sample! with-fixed :anthropic "opus" context rewrite 8000 7900 1000)

            message-only
            (sample! without-fixed :anthropic "opus" no-fixed rewrite 8000 0 1000)]

        ;; The one Python tool and provider preamble precede messages on the cache
        ;; wire. Once the shared system breakpoint survives, that fixed prefix is
        ;; part of the estimate rather than disappearing from its denominator.
        (expect (= :estimated (:reuse-kind estimated)))
        (expect (= :rewrite (:continuity estimated)))
        (expect (= 7900 (:reusable-tokens estimated)))
        (expect (> (:reusable-tokens estimated) (:reusable-tokens message-only))))
      ;; The provider's cache-read count is hard evidence and floors an estimate,
      ;; but never above this request's total input.
      (expect (= 8000
                 (:reusable-tokens (sample! with-fixed
                                            :anthropic
                                            "opus"
                                            context
                                            [{:role "system" :content "elsewhere"}]
                                            8000
                                            9000
                                            2000))))))
  (it
    "never estimates shared bytes beyond the last surviving breakpoint"
    (let [sample!
          @#'transcript/note-prompt-cache-request!

          context
          {:id "pcctx-v1-anchors" :fixed-prefix-weight 0}

          prior
          [{:role "system" :content "stable"} {:role "user" :content "u1"}
           {:role "assistant" :content "a1"} {:role "user" :content "u2"}
           {:role "assistant" :content "a2"} {:role "user" :content "u3"}
           {:role "assistant" :content "a3"}]

          shared-unmarked
          (conj (subvec (vec prior) 0 4) {:role "assistant" :content "changed"})

          system-only
          [(first prior) {:role "user" :content "changed"}]

          sample-after
          (fn [messages]
            (let [history (atom {})]
              (sample! history :anthropic "opus" context prior 10000 0 0)
              (sample! history :anthropic "opus" context messages 10000 0 1000)))

          through-unmarked
          (sample-after shared-unmarked)

          through-system
          (sample-after system-only)]

      ;; With seven prior messages, the anchors are the system block and indexes
      ;; 4-6. Shared messages 1-3 have no independent cache entry, so diverging
      ;; before index 4 can recover no more than the system-only rewrite.
      (expect (= :estimated (:reuse-kind through-unmarked)))
      (expect (pos? (:reusable-tokens through-unmarked)))
      (expect (= (:reusable-tokens through-system) (:reusable-tokens through-unmarked)))))
  (it "rotates the baseline when the provider fixed-prefix identity changes"
      (let [history
            (atom {})

            sample!
            @#'transcript/note-prompt-cache-request!

            messages
            [{:role "system" :content "stable"} {:role "user" :content "one"}]

            first-context
            {:id "pcctx-v1-first" :fixed-prefix-weight 500}

            changed-context
            {:id "pcctx-v1-changed" :fixed-prefix-weight 500}]

        (sample! history :anthropic "opus" first-context messages 6000 0 0)
        (expect (= {:reusable-tokens 0 :continuity :cache-context-changed :reuse-kind nil}
                   (sample! history :anthropic "opus" changed-context messages 6000 0 1000)))
        (expect (= changed-context (get-in @history [[:anthropic "opus"] :prompt-cache-context])))))
  (it "counts the whole prior request while it is still an exact prefix"
      (let [history
            (atom {})

            sample!
            sample-prompt-cache!]

        (expect
          (= {:reusable-tokens 0 :continuity :initial}
             (sample! history :openai-codex "gpt-5.6" [{:role "user" :content "one"}] 9463 0 1000)))
        (expect (= {:reusable-tokens 9463 :continuity :append-only}
                   (sample! history
                            :openai-codex
                            "gpt-5.6"
                            [{:role "user" :content "one"} {:role "assistant" :content "two"}]
                            31867
                            9728
                            2000)))
        ;; Another model is another cache, so it starts its own baseline instead
        ;; of inheriting one it could never have read.
        (expect (= {:reusable-tokens 0 :continuity :initial}
                   (sample! history
                            :openai-codex
                            "gpt-5.6-sol"
                            [{:role "user" :content "one"}]
                            12000
                            0
                            3000)))))
  (it "keeps a fold in the denominator as the share of the prior request that survived"
      (let [history
            (atom {})

            sample!
            sample-prompt-cache!

            msg
            (fn [n]
              {:role "user" :content (str n)})

            four
            (mapv msg (range 4))]

        (sample! history :anthropic "opus" four 4000 0 0)
        ;; A fold replaces the tail: half of the prior request survives, so half
        ;; of its input stays measurable — the case a coverage number must not
        ;; be allowed to skip.
        (expect (= {:reusable-tokens 2000 :continuity :rewrite}
                   (sample! history
                            :anthropic
                            "opus"
                            [(msg 0) (msg 1) {:role "user" :content "folded"}]
                            2600
                            1900
                            1000)))
        (expect
          (=
            {:reusable-tokens 0 :continuity :rewrite}
            (sample! history :anthropic "opus" [{:role "user" :content "elsewhere"}] 900 0 2000)))))
  (it
    "calls an untouched prefix expired when the window passed and nothing came back"
    (let [history
          (atom {})

          sample!
          sample-prompt-cache!

          one
          [{:role "user" :content "one"}]

          two
          (conj one {:role "assistant" :content "two"})]

      (sample! history :anthropic "opus" one 1000 0 0)
      ;; :anthropic writes 1-hour breakpoints, so five minutes is not stale there.
      (expect (= {:reusable-tokens 1000 :continuity :append-only}
                 (sample! history :anthropic "opus" two 1200 0 300001)))
      (expect (= {:reusable-tokens 1200 :continuity :expired}
                 (sample! history
                          :anthropic
                          "opus"
                          (conj two {:role "user" :content "three"})
                          1400
                          0
                          3900002)))
      ;; The provider proved the prefix is still resident, so age alone must not
      ;; call it expired.
      (expect (= {:reusable-tokens 1400 :continuity :append-only}
                 (sample!
                   history
                   :anthropic
                   "opus"
                   (conj two {:role "user" :content "three"} {:role "assistant" :content "four"})
                   1600
                   1100
                   7200002)))
      ;; A route left on the five-minute tier keeps the tighter window.
      (sample! history :zai-coding-plan "glm" one 1000 0 0)
      (expect (= {:reusable-tokens 1000 :continuity :expired}
                 (sample! history :zai-coding-plan "glm" two 1200 0 300001))))))

;; Regression, user report: a completed turn was reconstructed into a different request on
;; the next turn, discarding a provider-resident prefix; folds could then rewrite it repeatedly.
(defdescribe
  cross-turn-prompt-prefix-test
  "A successful live turn remains the exact provider prefix of its immediate follow-up;
   route or semantic-history changes deliberately fall back to the canonical conversation."
  (it
    "refuses exact replay when the opaque provider cache context changed"
    (let [history
          (atom {})

          sample!
          @#'transcript/note-prompt-cache-request!

          complete!
          complete-prompt-cache!

          resume
          resume-prompt-cache-context

          context
          {:id "pcctx-v1-current" :fixed-prefix-weight 400}

          changed
          {:id "pcctx-v1-new-tool-schema" :fixed-prefix-weight 450}

          stable
          [{:role "system" :content "stable"}]

          request
          (conj stable {:role "user" :content "turn one"})]

      (sample! history :anthropic "opus" context request 5000 0 (util/now-ms))
      (complete! history :anthropic "opus" request 1 [] 1 {:role "assistant" :content "done"})
      (expect (:resumed? (resume history
                                 :anthropic
                                 "opus"
                                 context
                                 2
                                 []
                                 stable
                                 [{:role "user" :content "turn two"}])))
      (expect (nil? (resume history
                            :anthropic
                            "opus"
                            changed
                            2
                            []
                            stable
                            [{:role "user" :content "turn two"}])))))
  (it
    "appends the accepted answer and next user message to the exact final request"
    (let [history
          (atom {})

          sample!
          sample-prompt-cache!

          complete!
          complete-prompt-cache!

          resume
          resume-prompt-cache

          stable
          [{:role "system" :content "stable"}]

          request
          (conj stable
                {:role "user" :content "turn one"}
                {:role "assistant" :content "tool call"}
                {:role "user" :content "tool result"})

          final-assistant
          {:role "assistant" :content "answer one"}

          next-user
          [{:role "user" :content "turn two"}]

          summaries
          [{"scopes" ["t1/i1"] "gist" "settled"}]]

      (sample! history :zai-coding-plan "glm-5.3-flash" request 12000 0 (util/now-ms))
      (complete! history
                 :zai-coding-plan
                 "glm-5.3-flash"
                 request
                 1
                 summaries
                 (count stable)
                 final-assistant)
      (let [base (resume history :zai-coding-plan "glm-5.3-flash" 2 summaries stable next-user)]
        (expect (:resumed? base))
        (expect (= request (subvec (:messages base) 0 (count request))))
        (expect (= (into (conj request final-assistant) next-user) (:messages base))))
      ;; #520: a hit kept the part marks of the old request. A handoff to a child then did not
      ;; see that an extension prompt is now for the leader only.
      (let [marked (mapv #(with-meta % {:mark :current}) stable)
            base (resume history :zai-coding-plan "glm-5.3-flash" 2 summaries marked next-user)]
        (expect (= (into (conj request final-assistant) next-user) (:messages base)))
        (expect (= [{:mark :current}] (mapv meta (subvec (:messages base) 0 (count stable))))))))
  (it
    "refuses a stale entry, different route, non-adjacent turn, changed ledger, or changed system"
    (let [history
          (atom {})

          sample!
          sample-prompt-cache!

          complete!
          complete-prompt-cache!

          resume
          resume-prompt-cache

          stable
          [{:role "system" :content "stable one"} {:role "system" :content "stable two"}]

          request
          (conj stable {:role "user" :content "turn one"})

          summaries
          [{"scopes" ["t1/i1"] "gist" "settled"}]

          args
          [:zai-coding-plan "glm-5.3-flash" 2 summaries stable [{:role "user" :content "turn two"}]]

          now
          (util/now-ms)]

      (sample! history :zai-coding-plan "glm-5.3-flash" request 8000 0 now)
      (complete! history
                 :zai-coding-plan
                 "glm-5.3-flash"
                 request
                 1
                 summaries
                 (count stable)
                 {:role "assistant" :content "answer one"})
      (expect (nil? (apply resume history (assoc args 1 "other-model"))))
      (expect (nil? (apply resume history (assoc args 2 3))))
      (expect (nil? (apply resume history (assoc args 3 []))))
      (expect (nil? (apply resume history (assoc args 4 [(first stable)]))))
      (expect (nil? (apply resume
                      history
                      (assoc args
                        4 [{:role "system" :content "changed one"}
                           {:role "system" :content "changed two"}]))))
      (swap! history assoc-in [[:zai-coding-plan "glm-5.3-flash"] :at-ms] (- now 300001))
      (expect (nil? (apply resume history args)))))
  (it
    "carries three turns, falls back once to the stable prefix after a fold, then grows again"
    (let [history
          (atom {})

          sample!
          sample-prompt-cache!

          complete!
          complete-prompt-cache!

          resume
          resume-prompt-cache

          base!
          @#'transcript/prompt-message-base!

          common-prefix
          @#'transcript/common-prefix-count

          provider
          :zai-coding-plan

          model
          "glm-5.3-flash"

          stable
          [{:role "system" :content "stable one"} {:role "system" :content "stable two"}]

          summaries
          []

          user-message
          (fn [position]
            {:role "user" :content (str "turn " position)})

          assistant-message
          (fn [position]
            {:role "assistant" :content (str "answer " position)})

          started-at
          (- (util/now-ms) 100)]

      (letfn
        [(finish-turn! [position request input-tokens]
           (sample! history provider model request input-tokens 0 (+ started-at position))
           (complete! history
                      provider
                      model
                      request
                      position
                      summaries
                      (count stable)
                      (assistant-message position))
           request)
         (next-base [position]
           (resume history provider model position summaries stable [(user-message position)]))]
        (let [request-1
              (finish-turn! 1 (conj stable (user-message 1)) 8000)

              base-2
              (next-base 2)

              request-2
              (finish-turn! 2 (:messages base-2) 8200)

              base-3
              (next-base 3)

              request-3
              (finish-turn! 3 (:messages base-3) 8400)

              base-4
              (next-base 4)

              request-before-fold
              (:messages base-4)

              _
              (sample! history provider model request-before-fold 8600 8400 (+ started-at 4))

              folded-summaries
              [{"through" "t3/i1" "gist" "folded"}]

              canonical-calls
              (atom 0)

              canonical-messages
              (into stable [{:role "user" :content "folded through turn three"} (user-message 4)])

              base-state
              (atom base-4)

              post-fold
              (base! base-state
                     folded-summaries
                     (fn []
                       (swap! canonical-calls inc)
                       canonical-messages))

              post-fold-again
              (base! base-state folded-summaries #(throw (ex-info "must stay stable" {})))

              rewrite
              (sample! history provider model (:messages post-fold) 8700 0 (+ started-at 5))

              request-after-tool
              (conj (:messages post-fold)
                    {:role "assistant" :content "tool call"}
                    {:role "user" :content "tool result"})

              recached
              (sample! history provider model request-after-tool 8900 8500 (+ started-at 6))]

          (expect (:resumed? base-2))
          (expect (:resumed? base-3))
          (expect (:resumed? base-4))
          (expect (= request-1 (subvec request-2 0 (count request-1))))
          (expect (= request-2 (subvec request-3 0 (count request-2))))
          (expect (= request-3 (subvec request-before-fold 0 (count request-3))))
          (expect (= 1 @canonical-calls))
          (expect (false? (:resumed? post-fold)))
          (expect (= post-fold post-fold-again))
          (expect (= (count stable) (common-prefix request-before-fold (:messages post-fold))))
          (expect (= :rewrite (:continuity rewrite)))
          (expect (pos? (:reusable-tokens rewrite)))
          (expect (< (:reusable-tokens rewrite) 8600))
          (expect (= :append-only (:continuity recached)))
          (expect (= 8700 (:reusable-tokens recached)))))))
  (it "hides the prior conversation and this turn's request behind an exact carried prefix"
      (let [prior-request
            ["t1/request"
             {:turn/boundary :request
              :turn/position 1
              :preserved-thinking/replay? false
              :turn/messages [{:role "user" :content "old question"}]}]

            seeded
            ["i1" {:preserved-thinking/replay? false :blocks [{:stdout "old"}]}]

            opening
            ["t2/request"
             {:turn/boundary :request
              :turn/position 2
              :turn/current? true
              :turn/messages [{:role "user" :content "new question"}]}]

            current
            [1 {:preserved-thinking/replay? true :blocks [{:stdout "new"}]}]

            trailer
            [prior-request seeded opening current]]

        (expect (= [current] (transcript/conversation-trailer-for-base trailer true)))
        (expect (= trailer (transcript/conversation-trailer-for-base trailer false))))))

(defdescribe
  prompt-cache-turn-completion-test
  (it
    "marks and checkpoints a persisted accepted answer, then removes the internal handoff"
    (let [history
          (atom {})

          stored
          (atom nil)

          sample!
          sample-prompt-cache!

          request
          [{:role "system" :content "stable"} {:role "user" :content "turn one"}]

          assistant
          {:role "assistant" :content "done"}

          standing
          {:block "<context>exact</context>" :baseline {"session_id" "s1"}}

          env
          {:db-info ::db
           :session-id "s1"
           :session/state-id "state-1"
           :router (helper-router :zai-coding-plan nil)
           :turn-state-atom (ctx-loop/make-turn-state-atom)
           :standing-ctx-atom (atom standing)
           :prompt-cache-history-atom history}]

      (sample! history :zai-coding-plan "model" request 5000 0 (util/now-ms))
      (with-redefs [persistance/db-store-session-turn!
                    (fn [& _]
                      "turn-1")

                    persistance/db-update-session-turn!
                    (fn [& _]
                      true)

                    persistance/db-set-session-prompt-cache-state!
                    (fn [_db state-id state]
                      (reset! stored [state-id state])
                      state)

                    transcript/session-turn-position
                    (fn [& _]
                      1)

                    titling/maybe-auto-title!
                    (fn [& _]
                      nil)

                    iteration/iteration-loop
                    (fn [& _]
                      {:answer "done"
                       :iteration-count 1
                       :duration-ms 1
                       :prompt-cache-completion {:provider :zai-coding-plan
                                                 :model "model"
                                                 :turn-position 1
                                                 :summaries []
                                                 :stable-message-count 1
                                                 :messages request
                                                 :assistant-message assistant}})]

        (let [result (#'turn/run-normal-turn! env "finish" {})]
          (expect (nil? (:prompt-cache-completion result)))
          (expect
            (= {:turn-position 1 :summaries [] :stable-message-count 1 :assistant-message assistant}
               (get-in @stored [1 :entry :completed-turn])))
          (expect (nil? (get-in @history [[:zai-coding-plan "model"] :completed-turn])))
          (expect (= "state-1" (first @stored)))
          (expect (= [:zai-coding-plan "model"] (get-in @stored [1 :route])))
          (expect (= request (get-in @stored [1 :entry :messages])))
          (expect (= standing (get-in @stored [1 :standing-ctx])))))))
  (it
    "does not mark a terminal that another caller already claimed"
    (let [history
          (atom {})

          sample!
          sample-prompt-cache!

          env
          {:db-info ::db
           :session-id "s1"
           :router (helper-router :zai-coding-plan nil)
           :turn-state-atom (ctx-loop/make-turn-state-atom)
           :prompt-cache-history-atom history}]

      (sample! history :zai-coding-plan "model" [{:role "system" :content "stable"}] 5000 0 1000)
      (with-redefs [persistance/db-store-session-turn!
                    (fn [& _]
                      "turn-1")

                    persistance/db-update-session-turn!
                    (fn [& _]
                      true)

                    transcript/session-turn-position
                    (fn [& _]
                      1)

                    titling/maybe-auto-title!
                    (fn [& _]
                      nil)

                    iteration/iteration-loop
                    (fn [& _]
                      {:answer "done"
                       :iteration-count 1
                       :duration-ms 1
                       :prompt-cache-completion {:provider :zai-coding-plan
                                                 :model "model"
                                                 :turn-position 1
                                                 :summaries []
                                                 :stable-message-count 1
                                                 :assistant-message {:role "assistant"
                                                                     :content "done"}}})]

        (#'turn/run-normal-turn! env "finish" {:hooks {:claim-terminal! (constantly false)}})
        (expect (nil? (get-in @history [[:zai-coding-plan "model"] :completed-turn])))))))

(defdescribe initiator-headers-test
             (it "marks requests with the initiator header the provider's policy names"
                 (expect (= {"X-Initiator" "agent"}
                            (loop-router/initiator-llm-headers {:provider :github-copilot}
                                                               "agent"))))
             (it "adds no initiator header for a provider whose policy names none"
                 (expect (nil? (loop-router/initiator-llm-headers {:provider :anthropic-coding-plan}
                                                                  "agent")))))

;; Provider-specific request identity enters through the extension lifecycle; the
;; engine only applies the generic provider/header contribution it receives.
(defdescribe
  session-provider-kickoff-headers-test
  (it
    "keeps session headers local and stable across conversation environments"
    (let [shared-router
          {:providers [{:id :opencode-go :llm-headers {"existing" "kept"}} {:id :anthropic}]}

          first-env
          (loop-env/create-environment shared-router {:db :memory})

          second-env
          (loop-env/create-environment shared-router {:db :memory})]

      (try (let [first-session
                 (str (:session-id first-env))

                 second-session
                 (str (:session-id second-env))

                 first-headers
                 (get-in first-env [:router :providers 0 :llm-headers])

                 second-headers
                 (get-in second-env [:router :providers 0 :llm-headers])]

             (expect (= {"existing" "kept" "x-opencode-session" first-session} first-headers))
             (expect (= second-session (get second-headers "x-opencode-session")))
             (expect (= first-session
                        (get-in first-env
                                [:session-llm-headers :opencode-go "x-opencode-session"])))
             (expect (not= first-session second-session))
             (expect (= {:id :anthropic} (get-in first-env [:router :providers 1])))
             (expect (= {:providers [{:id :opencode-go :llm-headers {"existing" "kept"}}
                                     {:id :anthropic}]}
                        shared-router)))
           (finally (loop-env/dispose-environment! first-env)
                    (loop-env/dispose-environment! second-env))))))

(defdescribe
  session-provider-kickoff-router-refresh-test
  (it "kicks off a provider added to a live session router"
      (let [initial-router
            {:providers [{:id :anthropic}]}

            refreshed-router
            {:providers [{:id :opencode-go :llm-headers {"existing" "kept"}} {:id :anthropic}]}

            environment
            (loop-env/create-environment initial-router {:db :memory})

            local-cache
            (atom {(:session-id environment) {:environment environment}})]

        (try (with-redefs-fn {#'loop-env/cache local-cache}
               (fn []
                 (loop-env/refresh-cached-routers! refreshed-router)))
             (let [refreshed-environment
                   (get-in @local-cache [(:session-id environment) :environment])

                   session-id
                   (str (:session-id environment))]

               (expect (= {"existing" "kept" "x-opencode-session" session-id}
                          (get-in refreshed-environment [:router :providers 0 :llm-headers])))
               (expect (= {"x-opencode-session" session-id}
                          (get-in refreshed-environment [:session-llm-headers :opencode-go])))
               (expect (= refreshed-router
                          {:providers [{:id :opencode-go :llm-headers {"existing" "kept"}}
                                       {:id :anthropic}]})))
             (finally (loop-env/dispose-environment! environment)))))
  (it
    "keeps a session whose kickoff fails on its previous environment"
    (let [initial-router
          {:providers [{:id :anthropic}]}

          refreshed-router
          {:providers [{:id :anthropic :model "next"}]}

          failing-env
          (loop-env/create-environment initial-router {:db :memory})

          moving-env
          (loop-env/create-environment initial-router {:db :memory})

          failing-id
          (:session-id failing-env)

          moving-id
          (:session-id moving-env)

          local-cache
          (atom {failing-id {:environment failing-env} moving-id {:environment moving-env}})

          kickoff
          @#'loop-router/kickoff-session-providers]

      (try (let [error (try (with-redefs-fn {#'loop-env/cache local-cache
                                             #'loop-router/kickoff-session-providers
                                             (fn [environment]
                                               (if (= failing-id (:session-id environment))
                                                 (throw (ex-info "hook failed" {}))
                                                 (kickoff environment)))}
                              #(loop-env/refresh-cached-routers! refreshed-router))
                            nil
                            (catch clojure.lang.ExceptionInfo e e))]
             (expect (= :vis/provider-kickoff-failed (:type (ex-data error))))
             (expect (= [failing-id] (:session-ids (ex-data error))))
             (expect (= {failing-id "hook failed"} (:errors (ex-data error))))
             (expect (= "hook failed" (ex-message (ex-cause error))))
             (expect (identical? failing-env (get-in @local-cache [failing-id :environment])))
             (expect (= refreshed-router (get-in @local-cache [moving-id :environment :router]))))
           (finally (loop-env/dispose-environment! failing-env)
                    (loop-env/dispose-environment! moving-env)))))
  (it
    "runs each kickoff once when the cache changes while hooks run"
    (let [initial-router
          {:providers [{:id :anthropic}]}

          refreshed-router
          {:providers [{:id :anthropic :model "next"}]}

          first-env
          (loop-env/create-environment initial-router {:db :memory})

          second-env
          (loop-env/create-environment initial-router {:db :memory})

          local-cache
          (atom {(:session-id first-env) {:environment first-env}
                 (:session-id second-env) {:environment second-env}})

          concurrent-write?
          (atom true)

          kicked
          (atom [])

          kickoff
          @#'loop-router/kickoff-session-providers]

      (try (with-redefs-fn {#'loop-env/cache local-cache
                            #'loop-router/kickoff-session-providers
                            (fn [environment]
                              (swap! kicked conj (:session-id environment))
                              (when (compare-and-set! concurrent-write? true false)
                                (swap! local-cache assoc ::unrelated {:environment ::unrelated}))
                              (kickoff environment))}
             #(loop-env/refresh-cached-routers! refreshed-router))
           (expect (= {(:session-id first-env) 1 (:session-id second-env) 1} (frequencies @kicked)))
           (expect (= {:environment ::unrelated} (get @local-cache ::unrelated)))
           (expect (= [refreshed-router refreshed-router]
                      (mapv #(get-in @local-cache [(:session-id %) :environment :router])
                            [first-env second-env])))
           (finally (loop-env/dispose-environment! first-env)
                    (loop-env/dispose-environment! second-env)))))
  (it
    "kicks off a replaced environment again and leaves an evicted session evicted"
    (let [initial-router
          {:providers [{:id :anthropic}]}

          refreshed-router
          {:providers [{:id :anthropic :model "next"}]}

          replaced-env
          (loop-env/create-environment initial-router {:db :memory})

          evicted-env
          (loop-env/create-environment initial-router {:db :memory})

          fresh-env
          (loop-env/create-environment initial-router {:db :memory})

          replaced-id
          (:session-id replaced-env)

          evicted-id
          (:session-id evicted-env)

          local-cache
          (atom {replaced-id {:environment replaced-env} evicted-id {:environment evicted-env}})

          concurrent-write?
          (atom true)

          kicked
          (atom [])

          kickoff
          @#'loop-router/kickoff-session-providers]

      (try (with-redefs-fn {#'loop-env/cache local-cache
                            #'loop-router/kickoff-session-providers
                            (fn [environment]
                              (swap! kicked conj (:session-id environment))
                              (when (compare-and-set! concurrent-write? true false)
                                (swap! local-cache #(-> %
                                                        (assoc-in [replaced-id :environment]
                                                                  fresh-env)
                                                        (dissoc evicted-id))))
                              (kickoff environment))}
             #(loop-env/refresh-cached-routers! refreshed-router))
           (expect (= {replaced-id 1 evicted-id 1 (:session-id fresh-env) 1} (frequencies @kicked)))
           (expect (not (contains? @local-cache evicted-id)))
           (expect (= (:session-id fresh-env)
                      (get-in @local-cache [replaced-id :environment :session-id])))
           (expect (= refreshed-router (get-in @local-cache [replaced-id :environment :router])))
           (finally (loop-env/dispose-environment! replaced-env)
                    (loop-env/dispose-environment! evicted-env)
                    (loop-env/dispose-environment! fresh-env))))))

(defdescribe
  codex-stateful-session-test
  (it
    "sends the canonical conversation over one sticky Codex session"
    (let [session-atom
          (atom nil)

          opened
          (atom 0)

          turns
          (atom [])

          closed
          (atom [])

          environment
          {:router ::router :llm-session-atom session-atom}

          resolved
          {:provider :openai-codex :name "gpt-5.6"}

          system
          {:role "system" :content "stable"}

          user
          {:role "user" :content "act"}

          assistant
          {:role "assistant" :content [{:type "tool_use" :id "call-1"}]}

          result
          {:role "user" :content [{:type "tool_result" :tool_use_id "call-1"}]}]

      (with-redefs [svar/session-capability
                    (fn [_ opts]
                      {:auto-open? (= :openai-codex (get-in opts [:routing :provider]))})

                    svar/open-session
                    (fn [router opts]
                      (expect (= ::router router))
                      (expect (nil? (:messages opts)))
                      (swap! opened inc)
                      ::session)

                    svar/ask!
                    (fn [session opts]
                      (swap! turns conj [session (:conversation opts)])
                      {:stop-reason :tool-calls :assistant-message assistant})

                    svar/close-session!
                    (fn [session]
                      (swap! closed conj session))]

        (#'transcript/ask-code-with-session! environment resolved {:messages [system user]})
        (#'transcript/ask-code-with-session!
         environment
         resolved
         {:messages [system user assistant result]})
        (expect (= 1 @opened))
        (expect (= [[::session [system user]] [::session [system user assistant result]]] @turns))
        (expect (= [] @closed)))))
  ;; Regression, issue 9cc1d0a0-2836-4518-b504-bc9f70eae7c4: the real Codex
  ;; credential hydration adds the token, endpoint, and account header to its bare
  ;; provider preset on every attempt. Equal effective routers were distinct objects,
  ;; so the session identity check closed and re-opened the socket every iteration.
  (it
    "keeps one session across equivalent real Codex credential hydration"
    (let [session-atom
          (atom nil)

          history
          (atom [])

          opened
          (atom 0)

          closed
          (atom [])

          router
          {:providers [{:id :openai-codex}] :health ::live}

          credential
          {:token "k"
           :api-url "https://chatgpt.example.test/backend-api"
           :llm-headers {"chatgpt-account-id" "account-1"}}

          environment
          {:router router :llm-session-atom session-atom}

          resolved
          {:provider :openai-codex :name "gpt-5.6"}

          system
          {:role "system" :content "stable"}

          user
          {:role "user" :content "act"}

          assistant
          {:role "assistant" :content [{:type "tool_use" :id "call-1"}]}

          result
          {:role "user" :content [{:type "tool_result" :tool_use_id "call-1"}]}]

      (with-redefs [svar/session-capability
                    (fn [_ opts]
                      {:auto-open? (= :openai-codex (get-in opts [:routing :provider]))})

                    registry/provider-by-id
                    (fn [_]
                      {:provider/get-token-fn (constantly credential)})

                    config/command-token
                    (fn [_]
                      nil)

                    svar/open-session
                    (fn [_ _]
                      (swap! opened inc)
                      ::session)

                    svar/session-history
                    (fn [_]
                      @history)

                    svar/ask!
                    (fn [_ opts]
                      (reset! history (into @history (concat (:messages opts) [assistant])))
                      {:stop-reason :tool-calls :assistant-message assistant})

                    svar/close-session!
                    (fn [session]
                      (swap! closed conj session))]

        (let [first-attempt
              (#'loop-router/hydrate-environment-router environment)

              first-router
              (:router first-attempt)]

          (expect (not (identical? router first-router)))
          (expect (= "k" (get-in first-router [:providers 0 :api-key])))
          (expect (= (:api-url credential) (get-in first-router [:providers 0 :base-url])))
          (#'transcript/ask-code-with-session! first-attempt resolved {:messages [system user]})
          (let [second-attempt
                (#'loop-router/hydrate-environment-router environment)

                second-router
                (:router second-attempt)]

            (expect (= first-router second-router))
            (expect (not (identical? first-router second-router)))
            (#'transcript/ask-code-with-session!
             second-attempt
             resolved
             {:messages [system user assistant result]})
            (expect (= 1 @opened))
            (expect (= [] @closed)))))))
  (it
    "reuses one Codex socket across model changes and pins each turn's model"
    (let [session-atom
          (atom nil)

          router
          (Object.)

          opened
          (atom [])

          turns
          (atom [])

          closed
          (atom [])

          system
          {:role "system" :content "stable"}

          first-user
          {:role "user" :content "luna"}

          first-assistant
          {:role "assistant" :content "luna answer"}

          second-user
          {:role "user" :content "terra"}

          second-assistant
          {:role "assistant" :content "terra answer"}]

      (with-redefs [svar/session-capability
                    (fn [_ opts]
                      {:auto-open? (= :openai-codex (get-in opts [:routing :provider]))})

                    svar/open-session
                    (fn [actual-router opts]
                      (swap! opened conj [actual-router opts])
                      ::session)

                    svar/ask!
                    (fn [session opts]
                      (let [assistant (if (empty? @turns) first-assistant second-assistant)]
                        (swap! turns conj [session (:conversation opts) (:routing opts)])
                        {:assistant-message assistant}))

                    svar/close-session!
                    (fn [session]
                      (swap! closed conj session))]

        (#'transcript/ask-code-with-session!
         {:router router :llm-session-atom session-atom}
         {:provider :openai-codex :name "gpt-5.6-luna"}
         {:messages [system first-user]})
        (#'transcript/ask-code-with-session!
         {:router router :llm-session-atom session-atom}
         {:provider :openai-codex :name "gpt-5.6-terra"}
         {:messages [system first-user first-assistant second-user]})
        (expect (= 1 (count @opened)))
        (expect (= [[::session [system first-user] {:provider :openai-codex :model "gpt-5.6-luna"}]
                    [::session [system first-user first-assistant second-user]
                     {:provider :openai-codex :model "gpt-5.6-terra"}]]
                   @turns))
        (expect (= [] @closed)))))
  (it
    "replaces a Codex session when reload supplies a new router snapshot"
    (let [old-router
          (with-meta {:id :router} {:generation :old})

          new-router
          (with-meta {:id :router} {:generation :new})

          session-atom
          (atom {:provider :openai-codex :router old-router :session ::old})

          opened
          (atom [])

          closed
          (atom [])

          asked
          (atom nil)]

      (with-redefs [svar/session-capability
                    (fn [_ opts]
                      {:auto-open? (= :openai-codex (get-in opts [:routing :provider]))})

                    svar/open-session
                    (fn [router opts]
                      (swap! opened conj [router opts])
                      ::fresh)

                    svar/session-history
                    (fn [_]
                      [])

                    svar/ask!
                    (fn [session opts]
                      (reset! asked [session opts])
                      {:stop-reason :end})

                    svar/close-session!
                    (fn [session]
                      (swap! closed conj session))]

        (#'transcript/ask-code-with-session!
         {:router new-router :llm-session-atom session-atom}
         {:provider :openai-codex :name "gpt-5.6"}
         {:messages [{:role "user" :content "after reload"}]})
        (expect (= old-router new-router))
        (expect (not (identical? old-router new-router)))
        (expect (= [::old] @closed))
        (expect (= 1 (count @opened)))
        (expect (identical? new-router (ffirst @opened)))
        (expect (= ::fresh (first @asked))))))
  (it
    "sends divergent canonical history without replacing the Codex session"
    (let [session-atom
          (atom {:provider :openai-codex :router ::router :session ::sticky})

          opened
          (atom [])

          closed
          (atom [])

          sent
          (atom nil)

          messages
          [{:role "system" :content "rebased"} {:role "user" :content "continue"}]]

      (with-redefs [svar/session-capability
                    (fn [_ opts]
                      {:auto-open? (= :openai-codex (get-in opts [:routing :provider]))})

                    svar/open-session
                    (fn [_ opts]
                      (swap! opened conj opts)
                      ::fresh)

                    svar/close-session!
                    (fn [session]
                      (swap! closed conj session))

                    svar/ask!
                    (fn [session opts]
                      (reset! sent [session (:conversation opts) (:messages opts)])
                      {:stop-reason :end})]

        (#'transcript/ask-code-with-session!
         {:router ::router :llm-session-atom session-atom}
         {:provider :openai-codex :name "gpt-5.6"}
         {:messages messages})
        (expect (= [] @closed))
        (expect (= [] @opened))
        (expect (= [::sticky messages nil] @sent))
        (expect (= ::sticky (:session @session-atom))))))
  (it
    "closes the sticky Codex session for another provider and opens fresh on return"
    (let [session-atom
          (atom {:provider :openai-codex :router ::router :session ::session})

          closed
          (atom [])

          opened
          (atom [])

          asked
          (atom nil)]

      (with-redefs [svar/session-capability
                    (fn [_ opts]
                      {:auto-open? (= :openai-codex (get-in opts [:routing :provider]))})

                    svar/close-session!
                    (fn [session]
                      (swap! closed conj session))

                    svar/ask-code!
                    (fn [router opts]
                      [router opts])

                    svar/open-session
                    (fn [router opts]
                      (swap! opened conj [router opts])
                      ::fresh)

                    svar/ask!
                    (fn [session opts]
                      (reset! asked [session opts])
                      {:stop-reason :end})]

        (expect (= [::router {:messages []}]
                   (#'transcript/ask-code-with-session!
                    {:router ::router :llm-session-atom session-atom}
                    {:provider :anthropic :name "claude"}
                    {:messages []})))
        (expect (= [::session] @closed))
        (expect (nil? @session-atom))
        (#'transcript/ask-code-with-session!
         {:router ::router :llm-session-atom session-atom}
         {:provider :openai-codex :name "gpt-5.6"}
         {:messages [{:role "user" :content "back"}]})
        (expect (= 1 (count @opened)))
        (expect (= ::fresh (first @asked)))
        (expect (= ::fresh (:session @session-atom))))))
  (it "passes the prompt-cache key and caller headers to the Codex session"
      ;; Svar adds the `session-id` affinity header and keeps prewarm off.
      (let [opened (atom nil)]
        (with-redefs [svar/session-capability
                      (fn [_ opts]
                        {:auto-open? (= :openai-codex (get-in opts [:routing :provider]))})
                      svar/open-session (fn [_ opts]
                                          (reset! opened opts)
                                          ::fresh)
                      svar/ask! (fn [_ _]
                                  {:stop-reason :end})]

          (#'transcript/ask-code-with-session!
           {:router ::router :llm-session-atom (atom nil)}
           {:provider :openai-codex :name "gpt-5.6"}
           {:messages [{:role "user" :content "go"}]
            :cache-key "vis-ws-abc"
            :llm-headers {"chatgpt-account-id" "acct"}})
          (expect (= "vis-ws-abc" (:cache-key @opened)))
          (expect (= {"chatgpt-account-id" "acct"} (:llm-headers @opened)))
          (expect (not (contains? @opened :websocket-prewarm?)))))))

(defdescribe
  environment-lifecycle-test
  ;; Regression, user report: a cold disposed environment could start a new worker.
  (it "never builds Python for creation, teardown, or entry after cold disposal"
      (let [builds (atom 0)]
        (with-redefs [env/create-python-context (fn [& _]
                                                  (swap! builds inc)
                                                  (throw (ex-info "unexpected build" {})))]
          (let [environment (loop-env/create-environment ::router {:db :memory})]
            (expect (nil? (env/python-context-if-built environment)))
            (expect (zero? @builds))
            (loop-env/dispose-environment! environment)
            (expect (zero? @builds))
            (expect (try (env/python-context environment) false (catch Throwable _ true)))
            (expect (zero? @builds))))))
  (it "refuses the python session of an environment it disposed"
      (let [environment
            (loop-env/create-environment ::router {:db :memory})

            python-context
            (env/python-context environment)]

        (loop-env/dispose-environment! environment)
        (expect (try (env/run-python-block python-context "1") false (catch Throwable _ true)))))
  ;; Regression, user report: a rebuilt CLI session defaulted to TUI, removing its
  ;; autonomous system block and breaking the exact provider prefix between turns.
  (it
    "restores the CLI channel and exact provider prefix after process rebuild"
    (let [dir
          (.toFile (java.nio.file.Files/createTempDirectory
                     "vis-prompt-prefix"
                     (make-array java.nio.file.attribute.FileAttribute 0)))

          db-path
          (.getPath (java.io.File. dir "vis.mdb"))

          route
          [:zai-coding-plan "glm-5.3-flash"]

          standing
          {:block "<context>exact</context>" :baseline {"session_id" "s1"}}

          stable-for
          (fn [environment]
            (prompt/assemble-stable-prompt-messages environment
                                                    {:active-extensions (prompt/active-extensions
                                                                          environment)
                                                     :session-context (:block standing)}))

          session-id
          (atom nil)

          persisted-entry
          (atom nil)

          first-stable
          (atom nil)]

      (try
        (let [first-env (loop-env/create-environment ::router {:db db-path :channel :cli})]
          (try (let [stable (stable-for first-env)
                     request (conj stable {:role "user" :content "turn one"})
                     entry {:messages request
                            :weights (vec (repeat (count request) 1))
                            :input-tokens 12000
                            :at-ms (util/now-ms)
                            :prompt-cache-context test-prompt-cache-context
                            :completed-turn {:turn-position 1
                                             :summaries []
                                             :stable-message-count (count stable)
                                             :assistant-message {:role "assistant"
                                                                 :content "done"}}}]

                 (reset! session-id (:session-id first-env))
                 (reset! persisted-entry entry)
                 (reset! first-stable stable)
                 (expect (some #(str/includes? (:content %) (direct-surface/core-section false)) stable))
                 (persistance/db-set-session-prompt-cache-state!
                   (:db-info first-env)
                   (:session/state-id first-env)
                   {:route route :entry entry :standing-ctx standing}))
               (finally (loop-env/dispose-environment! first-env))))
        (let [resumed (loop-env/create-environment ::router {:db db-path :session @session-id})]
          (try (let [stable (stable-for resumed)
                     next-user [{:role "user" :content "turn two"}]
                     base (#'transcript/resumable-prompt-message-base
                           (#'transcript/load-prompt-cache-state
                            (:db-info resumed)
                            (:session/state-id resumed))
                           (first route)
                           (second route)
                           test-prompt-cache-context
                           2
                           []
                           stable
                           next-user)]

                 (expect (= :cli (:channel resumed)))
                 (expect (= @first-stable stable))
                 (expect (nil? (get-in @(:prompt-cache-history-atom resumed) [route :messages])))
                 (expect (nil? (get-in @(:prompt-cache-history-atom resumed)
                                       [route :completed-turn])))
                 (expect (= standing @(:standing-ctx-atom resumed)))
                 (expect (:resumed? base))
                 (expect (= (:messages @persisted-entry)
                            (subvec (:messages base) 0 (count (:messages @persisted-entry))))))
               (finally (loop-env/dispose-environment! resumed))))
        (finally (doseq [file (reverse (file-seq dir))]
                   (.delete ^java.io.File file)))))))

(defdescribe
  fork-prompt-cache-state-test
  ;; Regression (session 80230818): a fork through an earlier turn sent a new prefix and missed the
  ;; provider cache that the source had already paid for.
  (let [route
        [:anthropic "claude-test"]

        stable
        [{:role "system" :content "system"}]

        opening
        (fn [turn request]
          (first (prompt/assemble-initial-messages
                   {:initial-user-content request
                    :turn-context
                    (str "session[\"turn\"] = " turn "\nsession[\"utilization\"] = {}")})))

        request
        (-> stable
            (conj (opening 1 "one")
                  {:role "assistant" :content "step"}
                  {:role "user" :content "result"})
            (conj {:role "assistant" :content "answer one"} (opening 2 "two"))
            (conj {:role "assistant" :content "answer two"} (opening 3 "three")))

        state
        {:route route
         :entry {:messages request
                 :weights (vec (repeat (count request) 10))
                 :input-tokens 900
                 :at-ms (util/now-ms)
                 :prompt-cache-context test-prompt-cache-context
                 :completed-turn {:turn-position 3
                                  :summaries []
                                  :stable-message-count (count stable)
                                  :assistant-message {:role "assistant" :content "answer three"}}}
         :standing-ctx {:block "<context>exact</context>" :baseline {"turn" 3}}}

        resume
        (fn [forked turn]
          (#'transcript/resumable-prompt-message-base
           forked
           (first route)
           (second route)
           test-prompt-cache-context
           turn
           []
           stable
           [(opening turn "fork")]))]

    (it "keeps the source request through the answer of the last copied turn"
        (let [forked
              (transcript/fork-prompt-cache-state state 1)

              base
              (resume forked 2)]

          (expect (:resumed? base))
          (expect (= (subvec request 0 5) (subvec (:messages base) 0 5)))
          (expect (= (opening 2 "fork") (peek (:messages base))))
          (expect (= {} (get-in forked [:standing-ctx :baseline])))
          (expect (= 450 (get-in forked [:entry :input-tokens])))))
    (it "keeps the checkpoint unchanged through its own turn"
        (expect (= state (transcript/fork-prompt-cache-state state 3))))
    (it "drops the checkpoint when the copied turn closes without an answer"
        (let [interrupted
              (assoc-in state [:entry :messages 4] {:role "user" :content "interrupted"})]
          (expect (nil? (transcript/fork-prompt-cache-state interrupted 1)))))))

(defdescribe
  workspace-policy-isolation-test
  ;; Regression: two projects on one gateway shared its startup policy and health roots.
  (it
    "uses the pinned workspace for new/resumed environments, prompts, and health roots"
    (let [dir
          (.toFile (java.nio.file.Files/createTempDirectory
                     "vis-project-policy"
                     (make-array java.nio.file.attribute.FileAttribute 0)))

          db
          (persistance/db-create-connection! :memory)

          store
          (clojure.java.io/file dir "global")

          startup
          (clojure.java.io/file dir "startup")

          other
          (clojure.java.io/file dir "other")

          bare
          (clojure.java.io/file dir "bare")

          old-dir
          (System/getProperty "user.dir")]

      (try
        (doseq [project [store startup other bare]]
          (.mkdirs project))
        (doseq [[project name] [[startup "startup"] [other "other"]]]
          (.mkdirs (clojure.java.io/file project "linked"))
          (spit (clojure.java.io/file project "linked/AGENTS.md") (str name " guidance"))
          (spit (clojure.java.io/file project "AGENTS.md") (str name "-instructions-marker"))
          (spit (clojure.java.io/file project "vis.yml")
                (str "system_prompt: "
                     name
                     "-project-marker\n"
                     "workspace:\n  filesystem:\n    - id: linked\n      path: "
                     (.getCanonicalPath (clojure.java.io/file project "linked"))
                     "\n" "jail:\n  filesystem:\n    allow: [linked]\n")))
        (System/setProperty "user.dir" (.getCanonicalPath startup))
        (with-redefs [config/config-dir
                      (constantly (.getPath store))

                      loop-env/last-good-security-snapshot
                      (atom {})]

          (doseq [[project name] [[startup "startup"] [other "other"] [bare nil]]]
            (let [ws (workspace/create-trunk-at! db (.getCanonicalPath project))
                  environment (loop-env/create-environment ::router {:db db :workspace-id (:id ws)})
                  sid (:session-id environment)
                  check!
                  (fn [environment]
                    (let [policy (:security-policy environment)
                          linked (.getCanonicalPath (clojure.java.io/file project "linked"))
                          health (prompt/request-health environment [] [])
                          project-roots (filterv #(str/starts-with? (:path %)
                                                                    (paths/abbreviate-home (.getCanonicalPath dir)))
                                          (:roots health))]

                      (expect (= (if name {"linked_path" linked} {}) (:project-paths policy)))
                      (expect (= (if name [(paths/abbreviate-home linked)] []) (mapv :path project-roots)))
                      (when name
                        (expect (= "available" (get-in project-roots [0 :guidance :status]))))
                      (doseq [text [(prompt/stable-prompt-text
                                      (prompt/assemble-stable-prompt-messages environment
                                                                              {:active-extensions
                                                                               []}))]]
                        (expect (= (boolean (= name "startup"))
                                   (str/includes? text "startup-project-marker")))
                        (expect (= (boolean (= name "other"))
                                   (str/includes? text "other-project-marker"))))
                      (let [text (prompt/stable-prompt-text (prompt/assemble-stable-prompt-messages
                                                              environment
                                                              {:active-extensions []}))]
                        (expect (= (= name "startup")
                                   (str/includes? text "startup-instructions-marker")))
                        (expect (= (= name "other")
                                   (str/includes? text "other-instructions-marker"))))))]

              (try (check! environment) (finally (loop-env/dispose-environment! environment)))
              ;; Resume carries no explicit workspace id and runs outside any workspace binding.
              (let [resumed (loop-env/create-environment ::router {:db db :session sid})]
                (try (check! resumed) (finally (loop-env/dispose-environment! resumed)))))))
        (finally (System/setProperty "user.dir" old-dir)
                 (config/invalidate-config-cache!)
                 (persistance/db-dispose-connection! db)
                 (doseq [file (reverse (file-seq dir))]
                   (.delete ^java.io.File file))))))
  ;; Regression for #364: after a gateway restart in a parent folder, a resumed session
  ;; got that folder as its sandbox root instead of its saved workspace.
  (it
    "keeps a resumed session in its saved workspace, never the gateway directory"
    (let [dir
          (.toFile (java.nio.file.Files/createTempDirectory
                     "vis-364"
                     (make-array java.nio.file.attribute.FileAttribute 0)))

          parent
          (.getCanonicalPath dir)

          project
          (.getCanonicalPath (clojure.java.io/file dir "proj"))

          db
          (persistance/db-create-connection! :memory)

          old-dir
          (System/getProperty "user.dir")]

      (try (.mkdirs (clojure.java.io/file project ".vis" "extensions"))
           (with-redefs [config/config-dir (constantly (.getPath (clojure.java.io/file dir
                                                                                       "global")))]
             (let [ws (workspace/create-trunk-at! db project)
                   created (loop-env/create-environment ::router {:db db :workspace-id (:id ws)})
                   sid (:session-id created)]

               (loop-env/dispose-environment! created)
               ;; The new gateway process runs in the parent folder.
               (System/setProperty "user.dir" parent)
               (let [resumed (loop-env/create-environment ::router {:db db :session sid})]
                 (try (expect (= project (workspace/workspace-root resumed)))
                      ;; Another thread builds the sandbox without a workspace binding.
                      (let [python (deref (future (env/python-context resumed)))]
                        (expect (= (str project "\n")
                                   (:stdout (env/run-python-block python
                                                                  "print(project_root_path)")))))
                      (finally (loop-env/dispose-environment! resumed))))
               ;; A saved workspace that cannot be read fails loudly, without a fallback.
               (with-redefs [persistance/db-workspace-for-session (constantly nil)]
                 (expect (= :session/workspace-missing
                            (try (loop-env/create-environment ::router {:db db :session sid})
                                 nil
                                 (catch clojure.lang.ExceptionInfo e (:type (ex-data e)))))))))
           (finally (System/setProperty "user.dir" old-dir)
                    (config/invalidate-config-cache!)
                    (persistance/db-dispose-connection! db)
                    (doseq [file (reverse (file-seq dir))]
                      (.delete ^java.io.File file))))))
  (it "never borrows a last-good policy from another workspace on invalid config"
      (with-redefs [loop-env/last-good-security-snapshot (atom {})]
        (let [snapshot #(binding [workspace/*workspace-root* %1]
                          (with-redefs [config/load-config-raw (constantly %2)]
                            (#'loop-env/security-config-snapshot)))
              valid {"workspace" {"filesystem" [{"id" "linked" "path" "/project-a/linked"}]}
                     "jail" {"filesystem" {"allow" ["linked"]}}}
              first-policy (snapshot "/project-a" valid)
              invalid {"unknown_config_key" true}
              other-policy (snapshot "/project-b" invalid)]

          (expect (= {"linked_path" "/project-a/linked"} (:project-paths first-policy)))
          (expect (some? (:config-error other-policy)))
          (expect (empty? (:project-paths other-policy)))
          (expect (= (:project-paths first-policy)
                     (:project-paths (snapshot "/project-a" invalid))))))))

(defdescribe
  permission-config-snapshot-test
  (it "keeps every process-jail and network grant immutable until environment rebuild"
      (require 'com.blockether.vis.internal.config.validation :reload)
      (require 'com.blockether.vis.internal.loop.environment :reload)
      (let [cfg
            (atom
              {"workspace" {"filesystem" [{"id" "full" "path" "/approved/full"}
                                          {"id" "read" "path" "/approved/read" "access" "read-only"}
                                          {"id" "cache" "path" "/approved/cache" "search" false}]}
               "jail" {"enabled" true
                       "filesystem" {"allow" ["full" "read" "cache"]}
                       "network" {"allowed_domains" ["approved.example"] "inbound_ports" [5273]}}})

            vis-home-root
            ;; Engine-level implicit grant: Vis's own session folder.
            (.getCanonicalPath (java.io.File. (paths/vis-home)))

            snapshot
            ;; The synthetic snapshot must not become the fallback for later
            ;; environments when their ambient configuration is unavailable.
            (with-redefs [loop-env/last-good-security-snapshot
                          (atom nil)

                          config/load-config-raw
                          #(deref cfg)

                          com.blockether.vis.internal.sandbox.policy/java-read-roots
                          (constantly [])

                          com.blockether.vis.internal.sandbox.policy/git-config-read-paths
                          (constantly [])]

              ((ns-resolve 'com.blockether.vis.internal.loop.environment
                           'security-config-snapshot)))]

        ;; This models a tool editing writable vis.yml after environment creation.
        (reset! cfg {"workspace" {"filesystem"
                                  [{"id" "full" "path" "/escaped/full"}
                                   {"id" "read" "path" "/escaped/read" "access" "read-only"}
                                   {"id" "cache" "path" "/escaped/cache" "search" false}]}
                     "jail" {"enabled" false
                             "filesystem" {"allow" ["full" "read" "cache"]}
                             "network" {"allowed_domains" ["escaped.example"]
                                        "inbound_ports" [9999]}}})
        (expect (= true (:jail-enabled snapshot)))
        ;; Vis's own session folder is granted implicitly by the engine.
        (expect (= ["/approved/full" "/approved/cache" vis-home-root]
                   (get-in snapshot [:process-jail :allow-read-write])))
        (expect (= ["/approved/read"] (get-in snapshot [:process-jail :allow-read])))
        (expect (= ["/approved/cache" vis-home-root] (get-in snapshot [:process-jail :no-search])))
        (expect (= [5273] (get-in snapshot [:process-jail :inbound-ports])))
        (expect (= ["approved.example"] (get-in snapshot [:network :allowed-domains])))
        (expect (not= @cfg snapshot))))
  (it "fails closed when no router is supplied"
      (expect (throws? clojure.lang.ExceptionInfo #(loop-env/create-environment nil {})))))

(defdescribe prose-beyond-code-test
             ;; The model often restates its py3 code in its message prose; that
             ;; prose must be SUPPRESSED so it doesn't render as a dim duplicate of the
             ;; real code block. Only genuine commentary survives.
             ;; The door (`normalize-tool-calls`) already stringified every argument key,
             ;; so this reads `"code"` — there is no keyword variant to fall back to.
             (let [tc [{:input {"code" "await patch(x)"}}]]
               (it "suppresses prose that is only the code in a fence"
                   (expect (nil? (prose-beyond-code "```python\nawait patch(x)\n```" tc))))
               (it "suppresses prose that is the code verbatim (no fence)"
                   (expect (nil? (prose-beyond-code "await patch(x)" tc))))
               (it "keeps prose that adds commentary beyond the code"
                   (expect (= "I'll bump the **timeout**.\n```python\nawait patch(x)\n```"
                              (prose-beyond-code
                                "I'll bump the **timeout**.\n```python\nawait patch(x)\n```"
                                tc))))))

(def ^:private eval-timeout-ms-for-code (deref #'rt/eval-timeout-ms-for-code))

(def ^:private preserved-thinking-replay-messages
  (deref #'transcript/preserved-thinking-replay-messages))

(def ^:private compatible-preserved-thinking-trailer-iters
  (deref #'transcript/compatible-preserved-thinking-trailer-iters))

(def ^:private conversation-suffix (deref #'transcript/conversation-suffix))

(def ^:private target-supports-vision? (deref #'transcript/target-supports-vision?))

(def ^:private emergency-fold-projection (deref #'iteration/emergency-fold-projection))

(def ^:private context-overflow-recovery! (deref #'iteration/context-overflow-recovery!))

(def ^:private estimator-undercount (deref #'transcript/estimator-undercount))

(def ^:private overflow-fold-budget (deref #'iteration/overflow-fold-budget))

(def ^:private provider-output-chunk? (deref #'iteration/provider-output-chunk?))

(def ^:private llm-provider-error-context (deref #'iteration/llm-provider-error-context))

(def ^:private iteration-error-feedback (deref #'iteration/iteration-error-feedback))

(def ^:private previous-request-usage (deref #'transcript/previous-request-usage))

(def ^:private run-normal-turn! (deref #'turn/run-normal-turn!))

(def ^:private maybe-auto-title! (deref #'titling/maybe-auto-title!))

;; Regression, issue #105: Vis retried a provider stream failure after Svar had already
;; finished its own policy, issuing the same user request more than once.
(defdescribe provider-stream-failure-is-terminal-test
             (it "does not retry a provider failure that escapes Svar"
                 (let [env
                       (loop-env/create-environment ::router {:db :memory})

                       calls
                       (atom 0)]

                   (try (with-redefs [svar/session-capability
                                      (constantly nil)

                                      svar/ask-code!
                                      (fn [_router _opts]
                                        (swap! calls inc)
                                        (throw (ex-info "Stream connection error: closed"
                                                        {:type :svar.core/http-error
                                                         :stream? true})))]

                          (expect (throws? clojure.lang.ExceptionInfo
                                           #(iteration/run-iteration
                                              env
                                              []
                                              {:iteration 0
                                               :resolved-model {:provider :openai :name "gpt-x"}
                                               :on-chunk (fn [_])})))
                          (expect (= 1 @calls)))
                        (finally (loop-env/dispose-environment! env))))))

(defdescribe
  terminal-auth-rejection-status-test
  (doseq [[status rejected?] [[401 true] [503 false]]]
    (it (str "publishes exhausted authentication status for HTTP " status)
        (let [pid :terminal-auth-test
              environment (loop-env/create-environment ::router {:db :memory})]

          (try
            (auth-health/note-ok! pid)
            (with-redefs [svar/session-capability (constantly nil)
                          svar/ask-code! (fn [& _]
                                           (throw (ex-info "Provider unavailable"
                                                           {:type :svar.llm/provider-unavailable
                                                            :attempts
                                                            [{:provider pid
                                                              :model "model"
                                                              :status status
                                                              :error (ex-info
                                                                       "Request rejected"
                                                                       {:type :svar.core/http-error
                                                                        :status status})}]})))]

              (expect (throws? clojure.lang.ExceptionInfo
                               #(iteration/run-iteration
                                  environment
                                  []
                                  {:iteration 0 :resolved-model {:provider pid :name "model"}})))
              (expect (= rejected? (some? (auth-health/rejection-status pid)))))
            (finally (auth-health/note-ok! pid) (loop-env/dispose-environment! environment)))))))

(def ^:private next-replay-evidence (deref #'iteration/next-replay-evidence))

(def ^:private stream-recovery-outcome (deref #'iteration/stream-recovery-outcome))

;; Regression, issue #401: a declined stream replay kept only a boolean, so a card
;; with 0 recorded output tokens could not show why the replay was unsafe.
(defdescribe
  stream-replay-evidence-test
  (let [dropped (ex-info "Stream connection error: closed"
                         {:type :svar.core/http-error :stream? true})]
    (it "counts answer chunks from the first one and ignores reasoning"
        (let [evidence (reduce next-replay-evidence
                               nil
                               [{:phase :reasoning :thinking "plan"} {:phase :content :delta "a"}
                                {:phase :content :delta "b"} {:phase :form-start}])]
          (expect (= {:output-phase :content :output-chunks 3} evidence))))
    (it "stays nil while only reasoning streamed"
        (expect (nil? (next-replay-evidence nil {:phase :reasoning :thinking "plan"}))))
    (it "puts the evidence in the declined recovery outcome"
        (expect (= {:attempts 0 :declined :output-started :output-phase :content :output-chunks 2}
                   (stream-recovery-outcome dropped {:output-phase :content :output-chunks 2}))))))

(defn- stream-replay-run
  "Run one turn whose provider streams `chunk` and then drops the stream on the first
   `drops` requests. With `stop?`, the person stops the turn at the first re-send.
   Answers the request count, the chunks and the result."
  [{:keys [drops chunk error-data stop?]
    :or {chunk {:content "Partial answer"} error-data {:content-acc-len 14}}}]
  (let [router (svar/make-router [{:id :lmstudio
                                   :base-url "http://127.0.0.1:1234/v1"
                                   :api-key "test"
                                   :models [{:name "model" :context 200000}]}])
        environment (loop-env/create-environment router {:db :memory})
        calls (atom 0)
        chunks (atom [])
        cancel-atom (atom false)]

    (try (with-redefs-fn {#'svar/session-capability (constantly nil)
                          #'iteration/STREAM_REPLAY_DELAYS_MS [1 1 1]
                          #'svar/ask-code! (fn [_ {:keys [on-chunk]}]
                                             (when (<= (swap! calls inc) drops)
                                               (on-chunk chunk)
                                               (throw (ex-info "Stream connection error: closed"
                                                               (merge {:type :svar.core/http-error
                                                                       :stream? true}
                                                                      error-data))))
                                             {:stop-reason :end :tool-calls [] :content "done" :tokens {}})}
           #(let [tid (persistance/db-store-session-turn! (:db-info environment)
                                                          {:parent-session-id (:session-id environment)
                                                           :user-request "answer"})
                  result (iteration/iteration-loop
                           environment
                           "answer"
                           {:session-turn-id tid
                            :cancel-atom cancel-atom
                            :hooks {:on-chunk (fn [chunk]
                                                (swap! chunks conj chunk)
                                                (when (and stop? (= :provider-retry-reset (:phase chunk)))
                                                  (reset! cancel-atom true)))}})]
              {:calls @calls :chunks @chunks :result result}))
         (finally (loop-env/dispose-environment! environment)))))

;; Regression, session 4898d047: a stream that dropped after 181 answer chunks ended
;; the turn. Vis runs a block only after the whole reply, so it re-sends, as pi does.
(defdescribe
  stream-replay-after-output-test
  (it "re-sends a reply whose stream dropped after answer text"
      (let [{:keys [calls chunks result]} (stream-replay-run {:drops 1})
            resets (filter #(= :provider-retry-reset (:phase %)) chunks)]
        (expect (= 2 calls))
        (expect (= [:stream-dropped] (mapv #(get-in % [:event :reason]) resets)))
        (expect (str/includes? (pr-str (:answer result)) "done"))
        (expect (not (str/includes? (pr-str (:answer result)) "interrupted")))))
  (it "re-sends a reply whose stream dropped while only tool input streamed"
      (let [{:keys [calls result]} (stream-replay-run {:drops 1
                                                       :chunk {:tool-input "{\"code\": \"print("}
                                                       :error-data {:tool-args-acc-len 18}})]
        (expect (= 2 calls))
        (expect (str/includes? (pr-str (:answer result)) "done"))))
  (it "keeps no discarded text when the person stops during the wait"
      (let [{:keys [calls result]} (stream-replay-run {:drops 1 :stop? true})]
        (expect (= 1 calls))
        (expect (not (str/includes? (pr-str result) "Partial answer")))
        (expect (false? (.isInterrupted (Thread/currentThread))))))
  (it "stops after the replay schedule and names the retries"
      (let [{:keys [calls result]} (stream-replay-run {:drops 10})]
        (expect (= 4 calls))
        (expect (str/includes? (pr-str result) "Automatic recovery stopped after 3 retries"))))
  (it "does not re-send after the whole reply arrived or after reasoning only"
      (let [dropped (ex-info "closed" {:type :svar.core/http-error :stream? true})]
        (expect (nil? (#'iteration/stream-replay-delay-ms
                        dropped
                        {:replays 0 :replay-evidence {:output-phase :content} :reply-received? true})))
        (expect (nil? (#'iteration/stream-replay-delay-ms dropped {:replays 0})))))
  (it "re-sends an incomplete response after output, but not a filtered one"
      (let [incomplete (fn [reason]
                         (ex-info "incomplete"
                                  {:type :svar.core/stream-incomplete :reason reason :tool-call-count 1}))]
        (expect (= 2000 (#'iteration/stream-replay-delay-ms (incomplete nil) {:replays 0})))
        (expect (nil? (#'iteration/stream-replay-delay-ms (incomplete "content_filter")
                                                          {:replays 0}))))))

(def ^:private failed-iteration-routing (deref #'iteration/failed-iteration-routing))

;; Regression, issue #402: a request that failed on the auth-fallback provider was
;; recorded under the selected provider, with `llm_fallback` false.
(defdescribe failed-iteration-routing-test
             (let [selected {:provider :token :name "gpt-6.1-sol"}]
               (it "records the fallback provider that really failed"
                   (expect
                     (= {:selected {:provider "token" :model "gpt-6.1-sol"}
                         :actual {:provider "prod" :model "claude-opus-5-5"}
                         :fallback? true
                         :trace [{:event/type :llm.routing/provider-fallback
                                  :from-provider "token"
                                  :from-model "gpt-6.1-sol"
                                  :to-provider "prod"
                                  :to-model "claude-opus-5-5"
                                  :status 401
                                  :reason :authentication}]}
                        (failed-iteration-routing selected
                                                  {:routed/provider-id :prod
                                                   :routed/model "claude-opus-5-5"
                                                   :routed/trace [{:event/type
                                                                   :llm.routing/provider-fallback
                                                                   :from-provider "token"
                                                                   :from-model "gpt-6.1-sol"
                                                                   :to-provider "prod"
                                                                   :to-model "claude-opus-5-5"
                                                                   :status 401
                                                                   :reason :authentication}]}))))
               (it "keeps the selected model when svar names no route"
                   (expect (= {:selected {:provider "token" :model "gpt-6.1-sol"}
                               :actual {:provider "token" :model "gpt-6.1-sol"}
                               :fallback? false}
                              (failed-iteration-routing selected {:status 400}))))))

;; Regression, issue #116: svar's empty-reply resend ladder was only collected in
;; an atom and prepended to the routing trace AFTER `ask-code!` returned, so a turn
;; healing empty replies painted NOTHING for minutes and a user Esc threw the whole
;; recap away with the cancelled turn.
(defdescribe
  empty-reply-resend-live-chunk-test
  (it
    "streams every empty-reply re-send to the channel WHILE the call is in flight"
    (let [env
          (loop-env/create-environment ::router {:db :memory})

          chunks
          (atom [])

          during
          (atom nil)]

      (try
        (with-redefs [svar/session-capability
                      (constantly nil)

                      svar/ask-code!
                      (fn [_router opts]
                        (when-let [on-resend (:on-empty-reply-resend opts)]
                          (on-resend {:model "claude-x"
                                      :provider-id :anthropic
                                      :attempt 1
                                      :max-resends 3
                                      :delay-ms 2000}))
                        ;; Everything the UI had been told while the ladder was still running.
                        (reset! during (vec @chunks))
                        {:stop-reason :end :tool-calls [] :content "ok" :tokens {}})]

          (iteration/run-iteration env
                                   []
                                   {:iteration 0
                                    :resolved-model {:provider :anthropic :name "claude-x"}
                                    :on-chunk #(swap! chunks conj %)})
          (let [live
                (filterv #(= :provider-retry-reset (:phase %)) @during)

                ev
                (:event (first live))]

            (expect (= 1 (count live)))
            (expect (= {:iteration 1 :attempt 1 :max-retries 3 :delay-ms 2000}
                       (select-keys (first live) [:iteration :attempt :max-retries :delay-ms])))
            (expect (= :svar.llm/empty-content (get-in (first live) [:error :type])))
            (expect (= :empty-content (:reason ev)))
            (expect (= "anthropic" (:from-provider ev)))
            (expect (= "claude-x" (:from-model ev)))))
        (finally (loop-env/dispose-environment! env))))))

;; Regression: svar speaks its own session notices on the SAME streaming callback as
;; routing events, and every chunk carrying `:event/type` was labelled
;; `:provider-fallback`. One session's journal recorded 54 provider swaps that never
;; happened - all of them Codex rate-limit snapshots - and a stream restart, which
;; replays text already painted, arrived as a fallback instead of a rewind.
(defdescribe
  session-notice-phase-test
  (let [chunks-of
        (fn [emit!]
          (let [env (loop-env/create-environment ::router {:db :memory})
                chunks (atom [])]

            (try (with-redefs [svar/session-capability (constantly nil)
                               svar/ask-code!
                               (fn [_router opts]
                                 (emit! (:on-chunk opts))
                                 {:stop-reason :end :tool-calls [] :content "ok" :tokens {}})]

                   (iteration/run-iteration env
                                            []
                                            {:iteration 0
                                             :resolved-model {:provider :anthropic :name "claude-x"}
                                             :on-chunk #(swap! chunks conj %)})
                   @chunks)
                 (finally (loop-env/dispose-environment! env)))))]
    (it "never reports a session telemetry snapshot as a provider fallback"
        (let [chunks (chunks-of (fn [on-chunk]
                                  (on-chunk {:event/type :llm.session/rate-limits
                                             :rate-limits {:limit-id "codex" :plan-type "pro"}
                                             :content ""
                                             :done? false})))]
          (expect (empty? (filterv #(= :provider-fallback (:phase %)) chunks)))
          (expect (nil? (some #(get-in % [:event :rate-limits]) chunks)))))
    (it "rewinds the live attempt when the session stream restarts"
        (let [chunks (chunks-of (fn [on-chunk]
                                  (on-chunk {:reasoning "thinking hard" :done? false})
                                  (on-chunk {:event/type :llm.session/stream-restarted
                                             :restarted? true
                                             :reason :reconnect
                                             :attempt 2
                                             :max-retries 5
                                             :content ""
                                             :done? false})
                                  (on-chunk {:reasoning "thinking hard" :done? false})))
              restarts (filterv #(= :provider-retry-reset (:phase %)) chunks)
              deltas (filterv seq (mapv :delta (filterv #(= :reasoning (:phase %)) chunks)))]

          (expect (= 1 (count restarts)))
          (expect (= {:attempt 2 :max-retries 5}
                     (select-keys (first restarts) [:attempt :max-retries])))
          (expect (= :llm.session/stream-restarted (get-in (first restarts) [:error :type])))
          ;; The replayed attempt streams its text from zero, so an append-only
          ;; consumer must be told to drop what it drew - and see the whole tail again.
          (expect (= ["thinking hard" "thinking hard"] deltas))))
    (it "rewinds reasoning when the router retries a semantic stall"
        (let [chunks (chunks-of (fn [on-chunk]
                                  (on-chunk {:reasoning "partial thought" :done? false})
                                  (on-chunk {:event/type :llm.routing/provider-retry
                                             :reason :stream-stalled
                                             :attempt 1
                                             :max-retries 2
                                             :content ""
                                             :done? false})
                                  (on-chunk {:reasoning "replacement thought" :done? false})))
              resets (filterv #(= :provider-retry-reset (:phase %)) chunks)
              deltas (filterv seq (mapv :delta (filterv #(= :reasoning (:phase %)) chunks)))]

          (expect (= 1 (count resets)))
          (expect (= :llm.routing/provider-retry (get-in (first resets) [:event :event/type])))
          (expect (= {:attempt 1 :max-retries 2}
                     (select-keys (first resets) [:attempt :max-retries])))
          (expect (= ["partial thought" "replacement thought"] deltas))))
    (it "reports no increment when the provider rewrites the reasoning cumulative"
        ;; Regression: the increment was sliced at the previous LENGTH, so when
        ;; Codex re-joined its reasoning summary parts with a blank line the
        ;; cumulative grew WITHOUT extending - and every append-only consumer was
        ;; handed a mid-word tail (`on**`) instead of the text the model wrote.
        (let [first-part "**Designing the role**"
              glued (str first-part "**Implementing the log**")
              rewritten (str first-part "\n\n**Implementing the log**")
              chunks (chunks-of (fn [on-chunk]
                                  (on-chunk {:reasoning first-part :done? false})
                                  (on-chunk {:reasoning glued :done? false})
                                  (on-chunk {:reasoning rewritten :done? false})))
              reasoning-chunks (filterv #(= :reasoning (:phase %)) chunks)
              deltas (mapv :delta reasoning-chunks)]

          (expect (= [first-part "**Implementing the log**"] (filterv seq deltas)))
          (expect (some #{rewritten} (mapv :thinking reasoning-chunks)))))
    (it "still reports a routing event as a provider fallback"
        (let [chunks (chunks-of (fn [on-chunk]
                                  (on-chunk {:event/type :llm.routing/provider-fallback
                                             :reason :provider-error
                                             :content ""
                                             :done? false})))
              fallbacks (filterv #(= :provider-fallback (:phase %)) chunks)]

          (expect (= 1 (count fallbacks)))
          (expect (= :llm.routing/provider-fallback
                     (get-in (first fallbacks) [:event :event/type])))))))

;; A native tool call streams only its arguments. The gateway saw no chunk while
;; the model wrote a long call, so the turn looked like a silent provider.
(defdescribe
  provider-wait-signals-test
  (let [chunks-of
        (fn [emit!]
          (let [env (loop-env/create-environment ::router {:db :memory})
                chunks (atom [])]

            (try (with-redefs [svar/session-capability (constantly nil)
                               svar/ask-code!
                               (fn [_router opts]
                                 (emit! (:on-chunk opts))
                                 {:stop-reason :end :tool-calls [] :content "ok" :tokens {}})]

                   (iteration/run-iteration env
                                            []
                                            {:iteration 0
                                             :resolved-model {:provider :anthropic :name "claude-x"}
                                             :on-chunk #(swap! chunks conj %)})
                   @chunks)
                 (finally (loop-env/dispose-environment! env)))))]
    (it "says at most once a second that the model writes a tool call"
        (let [clock (atom 5000)
              chunks (with-redefs [util/now-ms (fn ^long []
                                                 (long @clock))]
                       (chunks-of (fn [on-chunk]
                                    (doseq [[tick args] [[0 "{\"code\": \"pri"]
                                                         [0 "{\"code\": \"print(1"]
                                                         [1000 "{\"code\": \"print(1)\"}"]
                                                         [1000 "{\"code\": \"print(1)\"}"]]]
                                      (swap! clock + tick)
                                      (on-chunk {:content "" :tool-input args :done? false})))))]

          ;; The second chunk arrives in the same second, and the last one adds nothing.
          (expect (= [13 20] (mapv :chars (filterv #(= :tool-input (:phase %)) chunks))))))
    (it "says that hidden thinking is alive and draws no text for it"
        (let [chunks (chunks-of (fn [on-chunk]
                                  (dotimes [_ 2]
                                    (on-chunk {:content "" :thinking-alive? true :done? false}))))
              thinking (filterv #(= :provider-thinking (:phase %)) chunks)]

          (expect (= 2 (count thinking)))
          (expect (every? #(= #{:phase :iteration} (set (keys %))) thinking))
          (expect (not-any? #(and (= :content (:phase %)) (= "" (:content %))) chunks))))
    (it "hands the gateway the limits at which Svar re-sends the call"
        (let [call (first (filter #(= :provider-call (:phase %))
                                  (chunks-of (fn [_on-chunk]))))]
          (expect (= {:ttft-timeout-ms 200000
                      :first-byte-timeout-ms 120000
                      :idle-timeout-ms 300000
                      :semantic-timeout-ms 240000}
                     (:resend-limits call)))))))

;; Regression, issue #120: every provider request looked identical in the TUI, so a
;; long tool-result loop was indistinguishable from the client re-sending on its
;; own — the spinner said "Vis is calling the provider (iter 12)" and never why.
(defdescribe
  provider-call-continuation-reason-test
  (let [reason-of
        (fn [iteration]
          (let [env (loop-env/create-environment ::router {:db :memory})
                chunks (atom [])]

            (try (with-redefs [svar/session-capability (constantly nil)
                               svar/ask-code!
                               (fn [_router _opts]
                                 {:stop-reason :end :tool-calls [] :content "ok" :tokens {}})]

                   (iteration/run-iteration env
                                            []
                                            {:iteration iteration
                                             :resolved-model {:provider :anthropic :name "claude-x"}
                                             :on-chunk #(swap! chunks conj %)}))
                 (finally (loop-env/dispose-environment! env)))
            (:reason (first (filter #(= :provider-call (:phase %)) @chunks)))))]
    (it "names the FIRST provider call of a turn as the human's own submit"
        (expect (= :user-submit (reason-of 0))))
    (it "names every later call a tool-result continuation"
        (expect (= :tool-result (reason-of 1)))
        (expect (= :tool-result (reason-of 7))))))

(defdescribe persisted-form-keeps-canonical-facts-test
             (it "carries the timeout flag and derives no card from it"
                 (let [[envelope] (eng/blocks->forms [{:id 0
                                                       :code "time.sleep(99)"
                                                       :timeout? true
                                                       :error {:message "Timeout (30s)"
                                                               :data {:timeout-ms 30000}}}]
                                                     {:turn 1 :iter 1})]
                   (expect (true? (:timeout? envelope)))
                   (expect (nil? (form/stdout-display envelope))))))

(def ^:private short-eval-wall
  "A short eval wall floor and interrupt window for a describe. In production they are 3 s
   and 2 s, and a test that reaches the wall waits that long."
  (around-each [f]
               (with-redefs [rt/MIN_EVAL_TIMEOUT_MS
                             300

                             direct-exec/INTERRUPT_UNWIND_MS
                             500]

                 (f))))

(defdescribe
  guest-interrupt-on-eval-timeout-test
  {:context [short-eval-wall]}
  ;; REGRESSION: an eval timeout (and Esc cancel) only did `Future.cancel(true)`.
  ;; The interpreter does NOT observe `Thread.interrupt` inside guest code, so a
  ;; model block that spins (`while True: ...`) kept burning a whole core FOREVER
  ;; — measured at 1.01 busy cores with BOTH worker futures already cancelled —
  ;; and pinned its virtual thread's carrier. Only the interpreter's own
  ;; interrupt unwinds the guest frame, and it must leave the session REUSABLE.
  (it
    "unwinds a runaway guest loop and keeps the context usable"
    (tpc/with-own
      [pc {}]
      (let [cpu-ns
            (fn []
              (.getProcessCpuTime
                ^com.sun.management.OperatingSystemMXBean
                (java.lang.management.ManagementFactory/getOperatingSystemMXBean)))

            ;; `getProcessCpuTime` is JVM-WIDE, so it also counts the rest of the
            ;; suite running in parallel — on a loaded CI runner the absolute
            ;; number reached 2.14 cores with no guest alive at all (CI run
            ;; 30586924255). Only the DELTA against a baseline sampled under the
            ;; same load says anything about the guest, and a live spinning guest
            ;; is worth a whole extra core.
            busy-cores
            (fn [ms]
              (let [before (cpu-ns)]
                (Thread/sleep (long ms))
                (/ (double (- (cpu-ns) before)) (* 1.0e6 (double ms)))))

            ;; 250ms is plenty to see a whole core: a live spinner adds
            ;; ~1.0 to the delta, and the threshold below is 0.75.
            baseline
            (busy-cores 250)

            retired
            (atom false)

            environment
            {:python-context-retired-atom retired}]

        (try (let [result (binding [rt/*eval-timeout-ms* 400]
                            ((deref #'direct-exec/run-python-code)
                              pc
                              "while True:\n    pass"
                              :env
                              environment))]
               (expect (true? (:timeout? result)))
               ;; The guest is GONE: no EXTRA core is spinning after the timeout.
               ;; Take the quietest of four samples: a spinner adds a core to each,
               ;; but a loaded macOS CI runner gave 0.766 with the quieter of two.
               (expect (< (- (apply min (repeatedly 4 #(busy-cores 250))) baseline) 0.75))
               ;; ...and the interrupt did not retire or poison the context.
               (expect (false? @retired))
               (expect (= "42"
                          (clojure.string/trim (str (:stdout ((deref #'direct-exec/run-python-code)
                                                               pc
                                                               "print(40 + 2)"
                                                               :env
                                                               environment)))))))
             (finally (try (env/dispose-python-context! pc) (catch Throwable _ nil)))))))
  ;; Vis session 32bcc713: asyncio.sleep outlived the eval wall, retired Python and
  ;; ended the active turn; a native `time.sleep` held the interpreter the same way.
  ;; A timed-out sleep must leave the same context usable. The delay is a variable,
  ;; so the literal-sleep floor cannot lift the wall above it.
  (it "unwinds a long sleep without retiring the context"
      (tpc/with-own
        [pc {}]
        (let [environment {:python-context-retired-atom (atom false)}]
          (try (#'direct-exec/run-python-code pc "import asyncio, time\ndelay = 5" :env environment)
               (doseq [sleep-call ["await asyncio.sleep(delay)" "time.sleep(delay)"]]
                 (let [result (binding [rt/*eval-timeout-ms* 350]
                                (#'direct-exec/run-python-code pc sleep-call :env environment))]
                   (expect (true? (:timeout? result)))
                   (expect (false? @(:python-context-retired-atom environment)))
                   (expect
                     (= "ready\n"
                        (:stdout
                          (#'direct-exec/run-python-code pc "print('ready')" :env environment))))))
               (finally (env/dispose-python-context! pc)))))))

(defdescribe
  retired-python-follow-up-test
  ;; Issue #180: the first post-timeout block contained council.publish, but the
  ;; retired-environment guard failed before it could execute any Python. A timed-out
  ;; block now restarts Python; any other retirement still stops at this guard.
  (it
    "records rejected print and Council blocks and treats retirement as terminal"
    (let [environment
          (loop-env/create-environment (helper-router :lmstudio nil) {:db :memory})

          pc
          (env/python-context environment)

          retired
          (:python-context-retired-atom environment)

          entered
          (atom [])

          run-block
          env/run-python-block]

      (try
        (#'direct-exec/run-python-code pc "print('ready')" :env environment)
        ;; Retired from outside a timed-out block, as a detached environment is.
        (expect
          (true?
            (direct-exec/retire-python-context-once! pc environment :environment-detached nil)))
        (expect (true? @retired))
        (expect (false? (env/context-enterable? environment)))
        (with-redefs [env/run-python-block (fn [context code & args]
                                             (swap! entered conj code)
                                             (apply run-block context code args))]
          (doseq [code ["print(await council.publish('after timeout', title='Timeout regression'))"
                        "print(42)"]]
            (with-redefs [svar/session-capability (constantly nil)
                          svar/ask-code! (fn [_ _]
                                           {:stop-reason :tool-calls
                                            :tool-calls [{:id "follow_up"
                                                          :name "py3"
                                                          :input {:code code}}]})]

              (let [result (try (iteration/run-iteration environment
                                                         []
                                                         {:iteration 1
                                                          :resolved-model {:provider :lmstudio
                                                                           :name "model"}})
                                (catch Exception e {:thrown (ex-message e)}))
                    block (first (:blocks result))]

                (expect (nil? (:thrown result)))
                (expect (= code (:code block)))
                (expect (= ::env/context-retired (get-in block [:error :type])))))))
        (expect (empty? @entered))
        (let [error (try (env/python-context environment) nil (catch Exception e e))]
          (expect (= ::env/context-retired (:type (ex-data error))))
          (doseq [cause [error (ex-info "iteration wrapper" {} error)]]
            (let [result (loop-errors/handle-iteration-exception! cause {:iteration 2 :messages []})
                  card (first (#'loop-errors/runtime-error-content
                               (::loop-errors/iteration-error result)))]

              (expect (true? (::loop-errors/fatal-iteration-error result)))
              (expect (= "python_environment_retired" (get card "code")))
              (expect (false? (get card "retryable"))))))
        (finally (loop-env/dispose-environment! environment))))))

(defdescribe
  timed-out-python-restart-test
  {:context [short-eval-wall]}
  ;; A block waiting in native code does not respond to its stop, so its worker is
  ;; killed. The same turn goes on in a fresh Python with the saved definitions.
  (it
    "restarts Python, restores saved definitions and tells the model why"
    (let [environment
          (loop-env/create-environment (helper-router :lmstudio nil) {:db :memory})

          defs-file
          (paths/sandbox-defs-file (str (:session-id environment)))

          old-context
          (env/python-context environment)]

      (try
        (expect
          (nil?
            (:error
              (direct-exec/execute-code
                environment
                (str "assert project_root_path.is_absolute()\n"
                      "def saved_helper(root=project_root_path, path=session['workspace']['root']):\n"
                      "    assert path and root == project_root_path\n"
                      "    return 'restored'\nscratch = 1\nhandle = (n for n in range(3))")))))
        (let [timeout
              (binding [rt/*eval-timeout-ms* 1000]
                (direct-exec/execute-code
                  environment
                  "import select\nprint('before native wait')\nselect.select([], [], [], 10)"))]
          (expect (true? (:timeout? timeout)))
          (expect (str/includes? (str (:stdout timeout)) "before native wait"))
          (expect (nil? (get-in timeout [:error :type]))))
        (expect (false? @(:python-context-retired-atom environment)))
        (expect (env/context-enterable? environment))
        (let [after (direct-exec/execute-code
                      environment
                      "print(saved_helper(), scratch, 'handle' in globals())")]
          (expect (nil? (:error after)) (pr-str after))
          ;; `handle` is gone, and the first block in the new process still prints
          ;; only its own output: a restart adds no notice.
          (expect (= "restored 1 False\n" (str (:stdout after))) (pr-str after)))
        (expect (not= old-context (env/python-context environment)))
        (finally (loop-env/dispose-environment! environment)
                 (clojure.java.io/delete-file defs-file true))))))

;; Regression, vis session f2cfccd5: a stale `py` global restored into the session
;; sandbox made every tool bind fail, and the worker error carried no provider
;; evidence — so the loop treated it as correctable and re-asked the model for two
;; hours over a sandbox no model could repair, painting each attempt as an outage.
(defdescribe
  python-worker-failure-is-terminal-test
  (it
    "ends the turn instead of re-asking the model to rewrite its code"
    (doseq [error-type [:vis/python-worker :vis/python-worker-missing :vis/python-worker-timeout]]
      (let [cause (ex-info
                    "vis-python: ValueError: extension tool namespace collides with global: py"
                    {:type error-type :op "set-tools"})]
        (doseq [thrown [cause (ex-info "iteration wrapper" {} cause)]]
          (let [result (loop-errors/handle-iteration-exception! thrown {:iteration 2 :messages []})
                card (first (perr/provider-error-content (::loop-errors/iteration-error result)))]

            (expect (true? (::loop-errors/fatal-iteration-error result)))
            (expect (= "Python sandbox failed" (get card "title")))
            (expect (false? (get card "retryable")))
            (expect (str/includes? (str (get card "explanation")) "NOT a provider outage")))))))
  (it "leaves a RETIRED worker correctable, so the model can finish the turn"
      ;; worker.clj addresses that message to the MODEL: the sandbox is gone, so
      ;; finish this turn with what you have.
      (let [result (loop-errors/handle-iteration-exception!
                     (ex-info "The Python worker was retired"
                              {:type :vis/python-worker-retired :worker "k" :reason :idle})
                     {:iteration 2 :messages []})]
        (expect (nil? (::loop-errors/fatal-iteration-error result))))))

;; Regression, CTB kv-live-surgery: the provider answered, then the retired worker failed the
;; block. The error trace entry had no usage, so the turn total lost 50,262 input tokens.
(defdescribe
  failed-iteration-keeps-provider-usage-test
  (it
    "counts the response of an iteration whose block failed after the provider answered"
    (let [environment
          (loop-env/create-environment (helper-router :lmstudio nil) {:db :memory})

          tid
          (persistance/db-store-session-turn! (:db-info environment)
                                              {:parent-session-id (:session-id environment)
                                               :user-request "usage regression"})

          calls
          (atom 0)

          thrown?
          (atom false)]

      (try
        (let [result
              (with-redefs [svar/session-capability (constantly nil)
                            toggles/enabled? (constantly false)
                            env/refresh-confinement!
                            (fn [& _]
                              (when (and (= 1 @calls) (compare-and-set! thrown? false true))
                                (throw (ex-info "The Python worker was retired"
                                                {:type :vis/python-worker-retired
                                                 :worker "k"
                                                 :reason :exited}))))
                            svar/ask-code!
                            (fn [_ _]
                              (if (= 1 (swap! calls inc))
                                {:stop-reason :tool-calls
                                 :tool-calls
                                 [{:id "call_0" :name "py3" :input {:code "print(1)"}}]
                                 :api-usage {:input-tokens 1000 :output-tokens 10}}
                                {:stop-reason :end
                                 :content "done"
                                 :api-usage {:input-tokens 2000 :output-tokens 20}}))]

                (iteration/iteration-loop environment "usage regression" {:session-turn-id tid}))]
          (expect (true? @thrown?))
          (expect (= 2 @calls))
          (expect (= 1000 (get-in (first (:trace result)) [:usage :tokens "input"]))
                  (pr-str (first (:trace result))))
          (expect (= 3000 (get-in result [:tokens "input"])) (pr-str (:tokens result))))
        (finally (loop-env/dispose-environment! environment))))))

(defdescribe
  retired-python-stops-turn-test
  {:context [short-eval-wall]}
  ;; Issue #180: no automatic model retry or side-effect replay on a dead worker.
  ;; An environment without a sandbox factory cannot restart Python, so its turn
  ;; still ends at the native timeout.
  (doseq [same-response? [false true]]
    (it
      (str "stops after the native timeout without a restart; Council shares response="
           same-response?)
      (let [environment (loop-env/create-environment (helper-router :lmstudio nil) {:db :memory})
            db (:db-info environment)
            tid (persistance/db-store-session-turn! db
                                                    {:parent-session-id (:session-id environment)
                                                     :user-request "timeout regression"})
            timeout-code "import select\nprint('before native wait')\nselect.select([], [], [], 10)"
            publish-code "print(await council.publish('after timeout', title='Timeout regression'))"
            calls (atom 0)
            chunks (atom [])
            response (fn [codes]
                       {:stop-reason :tool-calls
                        :tool-calls (mapv (fn [idx code]
                                            {:id (str "call_" idx)
                                             :name "py3"
                                             :input {:code code}})
                                          (range)
                                          codes)})]

        (try (expect (nil? (:error (#'direct-exec/execute-code environment "print('ready')"))))
             (let [result (binding [rt/*eval-timeout-ms* 1000]
                            (with-redefs [svar/session-capability (constantly nil)
                                          toggles/enabled? (constantly false)
                                          svar/ask-code! (fn [_ _]
                                                           (case (swap! calls inc)
                                                             1
                                                             (response (cond-> [timeout-code]
                                                                         same-response?
                                                                         (conj publish-code)))

                                                             2
                                                             (response [publish-code])

                                                             {:stop-reason :end
                                                              :content "unexpected retry"}))]

                              (iteration/iteration-loop
                                (dissoc environment :python-sandbox-factory)
                                "timeout regression"
                                {:session-turn-id tid :hooks {:on-chunk #(swap! chunks conj %)}})))
                   iterations (persistance/db-list-session-turn-iterations db tid)
                   forms (:forms (first iterations))
                   terminal (first (:answer result))]

               (expect (= 1 @calls))
               (expect (= :error (:status result)))
               (expect (= "python_environment_retired" (get terminal "code")))
               (expect (false? (get terminal "retryable")))
               (expect (= 1 (count iterations)))
               (expect (= (if same-response? [timeout-code publish-code] [timeout-code])
                          (mapv :src forms)))
               (expect (str/includes? (str (:stdout (first forms))) "before native wait"))
               (expect (every? :error forms))
               (expect (= (if same-response? 2 1)
                          (count (filter #(= :form-result (:phase %)) @chunks)))))
             (finally (loop-env/dispose-environment! environment)))))))

(defdescribe
  timed-out-python-continues-turn-test
  {:context [short-eval-wall]}
  ;; The turn does not end when a timed-out block ignores its stop: the model reads
  ;; why the block stopped and continues in a fresh Python. Nothing is replayed.
  (doseq [same-response? [false true]]
    (it
      (str "restarts Python and asks the model again; Council shares response=" same-response?)
      (let [environment (loop-env/create-environment (helper-router :lmstudio nil) {:db :memory})
            db (:db-info environment)
            tid (persistance/db-store-session-turn! db
                                                    {:parent-session-id (:session-id environment)
                                                     :user-request "timeout restart"})
            timeout-code "import select\nprint('before native wait')\nselect.select([], [], [], 10)"
            after-code "print('handle' in globals())"
            ;; The block after a restart enters a sandbox that is new, and the slow macOS
            ;; runner used to spend the whole 3s limit there. Only the native wait must
            ;; time out; the next block gets room so that it can show the restart result.
            limit-for-code rt/eval-timeout-ms-for-code
            calls (atom 0)
            requests (atom [])]

        (try (expect (nil? (:error (direct-exec/execute-code
                                     environment
                                     "handle = (n for n in range(3))\nprint('ready')"))))
             (let [result
                   (binding [rt/*eval-timeout-ms* 1000]
                     (with-redefs [svar/session-capability (constantly nil)
                                   rt/eval-timeout-ms-for-code
                                   (fn [base code]
                                     (limit-for-code (if (= code after-code) 30000 base) code))
                                   svar/ask-code! (fn [_ opts]
                                                    (swap! requests conj (:messages opts))
                                                    (if (= 1 (swap! calls inc))
                                                      {:stop-reason :tool-calls
                                                       :tool-calls (mapv (fn [idx code]
                                                                           {:id (str "call_" idx)
                                                                            :name "py3"
                                                                            :input {:code code}})
                                                                         (range)
                                                                         (cond-> [timeout-code]
                                                                           same-response?
                                                                           (conj after-code)))}
                                                      {:stop-reason :end :content "done"}))]

                       (iteration/iteration-loop environment
                                                 "timeout restart"
                                                 {:session-turn-id tid})))
                   forms (:forms (first (persistance/db-list-session-turn-iterations db tid)))]

               (expect (= 2 @calls))
               (expect (= 2 (:iteration-count result)) (pr-str (:status result)))
               (expect (str/includes? (pr-str (:answer result)) "done"))
               (expect (= (if same-response? [timeout-code after-code] [timeout-code])
                          (mapv :src forms)))
               (expect (str/includes? (str (:stdout (first forms))) "before native wait"))
               ;; A second block of the same response runs in the fresh interpreter. It
               ;; prints only its own output: a restart adds no notice.
               (when same-response?
                 (expect (= "False\n" (str (:stdout (second forms)))) (pr-str (second forms))))
               (expect (false? @(:python-context-retired-atom environment)))
               (expect (env/context-enterable? environment)))
             (finally (loop-env/dispose-environment! environment)))))))

(defdescribe
  retired-python-cancelled-turn-test
  (it "keeps an explicit user cancellation distinct from runtime failure"
      (let [environment
            (loop-env/create-environment (helper-router :lmstudio nil) {:db :memory})

            tid
            (persistance/db-store-session-turn! (:db-info environment)
                                                {:parent-session-id (:session-id environment)
                                                 :user-request "cancel regression"})

            cancelled
            (atom false)

            calls
            (atom 0)]

        (try (let [result (with-redefs [svar/session-capability (constantly nil)
                                        svar/ask-code!
                                        (fn [_ _]
                                          (swap! calls inc)
                                          (reset! (:python-context-retired-atom environment) true)
                                          (reset! cancelled true)
                                          {:stop-reason :tool-calls
                                           :tool-calls [{:id "cancelled_call"
                                                         :name "py3"
                                                         :input {:code "print(42)"}}]})]

                            (iteration/iteration-loop environment
                                                      "cancel regression"
                                                      {:session-turn-id tid
                                                       :cancel-atom cancelled}))]
               (expect (= :cancelled (:status result)))
               (expect (= 1 @calls)))
             (finally (loop-env/dispose-environment! environment))))))

(defdescribe
  cancelled-provider-call-keeps-streamed-text-test
  ;; Regression, Vis session df632d9b-3d4c-44e8-b0b6-46cc6bbf447e: Esc during a model
  ;; call showed the streamed reasoning and answer live, but after a reload the
  ;; cancelled turn had no text, because the stop skipped every write.
  (it "keeps the reasoning and the answer text that streamed before the stop"
      (let [environment
            (loop-env/create-environment (helper-router :lmstudio nil) {:db :memory})

            tid
            (persistance/db-store-session-turn! (:db-info environment)
                                                {:parent-session-id (:session-id environment)
                                                 :user-request "stop mid stream"})

            cancelled
            (atom false)]

        (try (let [result (with-redefs [svar/session-capability (constantly nil)
                                        svar/ask-code!
                                        (fn [_ {:keys [on-chunk]}]
                                          (on-chunk {:reasoning "Reading the files."})
                                          (on-chunk {:content "The first half"})
                                          (reset! cancelled true)
                                          (throw (ex-info "stream cancelled"
                                                          {:type :svar.core/stream-cancelled})))]

                            (iteration/iteration-loop environment
                                                      "stop mid stream"
                                                      {:session-turn-id tid
                                                       :cancel-atom cancelled
                                                       :on-chunk (fn [_])}))]
               (expect (= :cancelled (:status result)))
               (expect (= {:answer "The first half"} (:answer result)))
               (expect (= ["Reading the files."]
                          (mapv :thinking
                                (persistance/db-list-session-turn-iterations (:db-info environment)
                                                                             tid)))))
             (finally (loop-env/dispose-environment! environment))))))

(defdescribe eval-timeout-keeps-partial-stdout-test
             {:context [short-eval-wall]}
             ;; The wall-clock backstop used to return only a timeout error. The
             ;; guest never reaches its final stdout outcome, so every line printed
             ;; before the timeout disappeared and the model reran the block blind.
             (it "surfaces what the block printed before the wall fired"
                 (tpc/with-own
                   [pc {}]
                   (try (let [result (binding [rt/*eval-timeout-ms* 500]
                                       ((deref #'direct-exec/run-python-code)
                                         pc
                                         "print('fetched 1')\nwhile True:\n    pass"))]
                          (expect (true? (:timeout? result)))
                          (expect (some? (re-find #"fetched 1" (str (:stdout result))))))
                        (finally (try (env/dispose-python-context! pc) (catch Throwable _ nil)))))))

(defdescribe
  host-failure-keeps-partial-stdout-test
  ;; A host failure after the guest printed (a lost worker, an unreadable
  ;; outcome) returned the error alone, so the model reran the whole block.
  (it "surfaces what the block printed before the host failed"
      (tpc/with-own
        [pc {}]
        (try (let [result (with-redefs-fn {#'env/read-json (fn [_]
                                                             (throw (ex-info "outcome lost" {})))}
                            #((deref #'direct-exec/run-python-code) pc "print('fetched 1')"))]
               (expect (some? (:error result)))
               (expect (some? (re-find #"fetched 1" (str (:stdout result))))))
             (finally (try (env/dispose-python-context! pc) (catch Throwable _ nil)))))))

(defdescribe
  python-block-human-stop-notice-test
  ;; Regression: a person stopped a live view with a note, but the block printed only
  ;; its own fields, so the model never read the note.
  (it "appends each live view that a person stopped to the block output"
      (let [notice (deref #'block-execution/envelope-with-human-stops)]
        (expect (= {:stdout "done"} (notice {:stdout "done"} [])))
        (expect (= (str "done\n\n[Vis] The person stopped the live view \"CI\" with this note: "
                        "Stop now. Do not watch it again. Read the note and answer the person.")
                   (:stdout (notice {:stdout "done"} [{:title "CI" :note "Stop now"}]))))
        (expect (str/starts-with?
                  (:stdout (notice {} [{:title "CI"}]))
                  "[Vis] The person stopped the live view \"CI\" without a note")))))

(defdescribe
  python-block-runs-in-the-session-context-test
  ;; REGRESSION: the eval worker thread bound only the per-block sinks, so the
  ;; block itself ran with NO session context. A sandbox SHIM bridge reads the
  ;; AMBIENT context (an extension SYMBOL installs its own around every call),
  ;; so `ls` saw an EMPTY `workspace/*filesystem-roots*` and refused every bound
  ;; extra filesystem root — "escapes the allowed workspace roots" — while
  ;; `cat`/`grep` on the very same path answered normally.
  (it
    "gives a shim bridge the filesystem roots the session actually bound"
    (tpc/with-own
      [pc {}]
      (let [;; Outside the primary cwd and outside every always-on root
            ;; (temp dirs, `~/.vis`) - reachable ONLY as a bound root. An empty
            ;; directory of its own, never the whole home: the guest `ls` COUNTS
            ;; what it lists, so a home-sized walk outlives the block's eval wall,
            ;; and the abandoned guest thread is still inside that host call when
            ;; the teardown below closes the context - a close that then waits for
            ;; it forever.
            outside
            (let [dir (java.io.File. (System/getProperty "user.home")
                                     (str "vis-loop-outside-" (System/nanoTime)))]
              (.mkdirs dir)
              (spit (java.io.File. dir "marker.txt") "marker\n")
              (.getAbsolutePath dir))

            code
            (str "try:\n"
                 "    rows = ls(" (pr-str outside)
                 ")\n" "    print('listed', 'marker.txt' in str(rows))\n"
                 "except Exception as e:\n" "    print('refused', e)\n")

            env-with
            (fn [roots]
              {:workspace/root (System/getProperty "user.dir")
               :workspace {:root (System/getProperty "user.dir")}
               :security-policy {:jail-enabled true
                                 :process-jail {:allow-read roots}}
               :security/filesystem-roots roots
               :security/no-search-roots []})

            listing
            (fn [roots]
              (str (:stdout
                     ((deref #'direct-exec/run-python-code) pc code :env (env-with roots)))))]

        (try
          ;; The path is genuinely outside what confinement grants by itself...
          (expect (str/starts-with? (listing []) "refused"))
          ;; ...and the moment the session binds it, the block's own `ls` reaches it.
          (expect (= "listed True" (str/trim (listing [outside]))))
          (finally (try (doseq [^java.io.File f (reverse (file-seq (java.io.File. ^String
                                                                                  outside)))]
                          (.delete f))
                        (catch Throwable _ nil))
                   (try (env/dispose-python-context! pc) (catch Throwable _ nil))))))))

(defdescribe
  python-tool-activity-lifecycle-test
  {:context [short-eval-wall]}
  ;; Regression, issue td-3614f0: opening Activity lifted the evaluation wall,
  ;; so a tool that hung after its start event never timed out or settled.
  ;; Regression, issue 81dbadcc-620e-43b8-a3e7-661804a2718f: the presentation-only
  ;; Activity receipt was appended to Python stdout and therefore shown twice and
  ;; sent back to the model as though the block had printed it.
  ;; Protocol 7 retired td-1ec00e with the shape that caused it: a settled receipt
  ;; is a value ON the form, so there is no live view to close and no attachment to
  ;; strand when a close fails. The redef below stays only to prove the retry path
  ;; is never entered.
  (it
    "pairs a real guest tool call and settles its Activity receipt on timeout"
    (let [env {:session-id "session-activity"
               :iteration-id "iteration-activity"
               :workspace/root (System/getProperty "user.dir")
               :workspace {:root (System/getProperty "user.dir")}}]
      (tpc/with-own
        [pc (extension/builtin-sandbox-bindings (constantly env))]
        (let [events (atom [])
              close-attempts (atom 0)
              close-live! hi/close-live!
              ;; Other tests in this JVM can still hold a view; judge only this run.
              before (hi/open-live-ids)]

          (with-redefs-fn {(requiring-resolve 'com.blockether.vis.internal.view.sink/views-dir)
                           (constantly (java.io.File. (System/getProperty "java.io.tmpdir")
                                                      (str "vis-activity-" (random-uuid))))
                           #'hi/close-live! (fn [& args]
                                              (if (= 1 (swap! close-attempts inc))
                                                (throw (ex-info "simulated first close failure" {}))
                                                (apply close-live! args)))}
            #(let
               [result
                (binding [rt/*eval-timeout-ms* 400]
                  ((deref #'direct-exec/run-python-code)
                    pc
                    "print('python-only')\ngrep({'query': 'org.clojure', 'paths': ['deps.edn']})\nwhile True:\n    pass"
                    :tool-event-fn
                    (fn [event]
                      (swap! events conj event))
                    :env
                    env))] (expect (true? (:timeout? result))) (expect (= [:start :terminal]
                                                                          (mapv :phase @events)))
               (expect (= 1 (count (set (map :invocation-id @events)))))
               ;; Ownerless: a lifecycle event names its own invocation and carries
               ;; nothing about the evaluation, iteration or form that ran it — the
               ;; form the block becomes is the snapshot's only identity.
               (expect (not-any? (fn [event]
                                   (some (partial contains? event)
                                         [:schema-version :evaluation-id :form-index]))
                                 @events))
               ;; No close, and no receipt filed: Activity rides the form now.
               (expect (= [0 []] [@close-attempts (vec (:attachments result))])) (expect
                                                                                   (=
                                                                                     "python-only\n"
                                                                                     (:stdout
                                                                                       result)))
               ;; The host derives presentation from the printed fact after execution.
               (expect (str/includes? (:body (form/stdout-display result)) "python-only"))
               (expect (not (str/includes? (:stdout result) "# Activity"))) (expect (not
                                                                                      (str/includes?
                                                                                        (:stdout
                                                                                          result)
                                                                                        "grep")))
               (expect (not (str/includes? (:stdout result) "[running]")))
               (expect (empty? (remove before (hi/open-live-ids)))))))))))

(defdescribe
  end-only-activity-publication-test
  (it
    "keeps starts and intermediate content internal until the operation settles"
    (doseq [show-start [false true]]
      (let [snapshots (atom [])
            events (atom [])
            processed (promise)
            details {:operation :quick_read
                     :presenter :generic
                     :activity {:headline "Read record" :show-start show-start}}]

        (tpc/with-own
          [pc {}]
          (with-redefs [env/run-python-block
                        (fn [_ _ _]
                          (let [ctx (activity-event/context)
                                invocation (activity-event/invocation ctx nil)
                                started (util/now-ms)]

                            (extension/*tool-event-sink*
                              (activity-event/start-event ctx invocation details))
                            (extension/*tool-event-sink*
                              (activity-event/content-event
                                ctx
                                invocation
                                details
                                {"headline" "Read record" "summary" "One record" "content" []}))
                            (expect (deref processed 2000 false))
                            (expect (= show-start (boolean (seq @snapshots))))
                            (extension/*tool-event-sink* (activity-event/terminal-event
                                                           ctx
                                                           invocation
                                                           (assoc details
                                                             :started-at-ms started
                                                             :outcome :succeeded
                                                             :result 1)))
                            {:stdout "done"}))]
            (let [result (#'direct-exec/run-python-code
                          pc
                          "pass"
                          :env
                          {:activity/on-snapshot #(swap! snapshots conj %)}
                          :tool-event-fn
                          (fn [event]
                            (swap! events conj event)
                            (when (= :content (:phase event)) (deliver processed true))))]
              (expect (nil? (:error result)))
              (expect (= [:start :content :terminal] (mapv :phase @events)))
              (expect (= "succeeded" (get-in result [:activity :rows 0 :state])))
              (expect (= "Read record"
                         (get-in result [:activity :rows 0 :presentation "headline"]))))))))))

(defdescribe
  activity-coalesced-content-test
  (it "flushes the final throttled presentation while the tool is still waiting"
      ;; The installed SDK's HTTP/stdio flow exposed a lost trailing update: a
      ;; start frame consumed the window and no timer published the pending content.
      (let [visible
            (promise)

            details
            {:operation "sdk_wait" :presenter "generic" :classification :observation}

            snapshot!
            (fn [snapshot]
              (when (= "Waiting" (get-in snapshot [:rows 0 :presentation "summary"]))
                (deliver visible true)))]

        (tpc/with-own
          [pc {}]
          (with-redefs [env/run-python-block
                        (fn [_ _ _]
                          (let [ctx (activity-event/context)
                                invocation (activity-event/invocation ctx nil)
                                started (util/now-ms)]

                            (extension/*tool-event-sink*
                              (activity-event/start-event ctx invocation details))
                            (extension/*tool-event-sink*
                              (activity-event/content-event
                                ctx
                                invocation
                                details
                                {"headline" "SDK" "summary" "Waiting" "content" []}))
                            (let [observed (deref visible 2000 false)]
                              (extension/*tool-event-sink* (activity-event/terminal-event
                                                             ctx
                                                             invocation
                                                             (assoc details
                                                               :started-at-ms started
                                                               :outcome :succeeded
                                                               :result {})))
                              {:stdout (str observed)})))]
            (let [result
                  (#'direct-exec/run-python-code pc "pass" :env {:activity/on-snapshot snapshot!})]
              (expect (= "true" (:stdout result)))
              (expect (nil? (:error result)))))))))

(defdescribe session-scratch-test
             (it "gives each session its own writable directory in shell and Python"
                 (let [home (test-temp/temp-dir "vis-scratch-env")]
                   (with-redefs [paths/scratch-root (constantly (clojure.java.io/file home "scratch"))]
                     (let [first-env (loop-env/create-environment ::router {:db :memory})
                           second-env (loop-env/create-environment ::router {:db :memory})]
                       (try
                         (doseq [environment [first-env second-env]]
                           (let [expected (str (.getCanonicalPath home) "/scratch/" (:session-id environment) "/tmp")
                                 result (shell/run-argv environment
                                                        ["bash" "-c"
                                                         "printf '%s\\n%s\\n' \"$TMPDIR\" \"$VIS_SESSION_TMPDIR\""])
                                 outcome (direct-exec/execute-code
                                           environment
                                           (str "import os, tempfile\n"
                                                "with tempfile.NamedTemporaryFile() as f:\n"
                                                "    print(os.path.dirname(f.name))\n"
                                                "print(os.environ.get('VIS_SESSION_TMPDIR'))"))]
                             (expect (= [expected expected] (str/split-lines (get result "out" ""))))
                             (expect (= [expected expected] (str/split-lines (:stdout outcome))))))
                         (finally
                           (loop-env/dispose-environment! first-env)
                           (loop-env/dispose-environment! second-env)))))))
             (it "sweeps old scratch after the last of two overlapping environments closes"
                 (let [home (test-temp/temp-dir "vis-scratch-release")
                       db-path (str (clojure.java.io/file home "vis.db"))
                       now (+ (System/currentTimeMillis) housekeeping/scratch-idle-ms housekeeping/day-ms)]
                   (with-redefs [paths/scratch-root (constantly (clojure.java.io/file home "scratch"))]
                     (let [environment (loop-env/create-environment ::router {:db db-path})
                           sid (:session-id environment)
                           next-env (loop-env/create-environment ::router {:db db-path :session sid})
                           scratch (clojure.java.io/file (:session/scratch environment))
                           db (:db-info next-env)]
                       (try
                         (loop-env/dispose-environment! environment)
                         (housekeeping/sweep-session-scratch! db now)
                         (expect (.isDirectory scratch))
                         (finally
                           (loop-env/dispose-environment! next-env)))
                       (let [db (persistance/db-create-connection! db-path)]
                         (try
                           (housekeeping/sweep-session-scratch! db now)
                           (expect (not (.exists scratch)))
                           (finally (persistance/db-dispose-connection! db))))))))
             (it "keeps old scratch for a managed shell after the environment closes"
                 (let [home (test-temp/temp-dir "vis-scratch-shell")
                       db-path (str (clojure.java.io/file home "vis.db"))
                       now (+ (System/currentTimeMillis) housekeeping/scratch-idle-ms housekeeping/day-ms)]
                   (with-redefs [paths/scratch-root (constantly (clojure.java.io/file home "scratch"))]
                     (let [environment (loop-env/create-environment ::router {:db db-path})
                           sid (:session-id environment)
                           scratch (clojure.java.io/file (:session/scratch environment))
                           db (persistance/db-create-connection! db-path)]
                       (try
                         (try
                           (let [started (shell/shell-dispatch environment {"op" "background"
                                                                          "id" "scratch-holder"
                                                                          "command" "exec sleep 60"})]
                             (expect (number? (get-in started [:result "pid"]))))
                           (finally (loop-env/dispose-environment! environment)))
                         (housekeeping/sweep-session-scratch! db now)
                         (expect (.isDirectory scratch))
                         (resources/stop-all! sid)
                         (expect (loop [attempts 100]
                                   (housekeeping/sweep-session-scratch! db now)
                                   (cond (not (.exists scratch)) true
                                         (pos? attempts) (do (Thread/sleep 20) (recur (dec attempts)))
                                         :else false)))
                         (finally
                           (resources/stop-all! sid)
                           (persistance/db-dispose-connection! db))))))))

(defdescribe tool-call-execution-test
             ;; REGRESSION: tool calling once shipped 100% broken — `run-iteration`
             ;; synthesized `env* (assoc environment)` (a 1-arg assoc) before execute-code, so
             ;; EVERY tool-call iteration threw ArityException ("Provider unavailable / Wrong
             ;; number of args (1) passed to clojure.core/assoc"). 120+ loop tests stayed green
             ;; because none drove a real tool-call response through `run-iteration`. This does.
             (it
               "executes a py3 tool call through run-iteration without throwing"
               (let [env
                     (loop-env/create-environment ::router {:db :memory})

                     chunks
                     (atom [])]

                 (try
                   (with-redefs [svar/session-capability
                                 (constantly nil)

                                 svar/ask-code!
                                 (fn [_router _opts]
                                   {:stop-reason :tool-calls
                                    :tool-calls [{:id "call_1"
                                                  :name "py3"
                                                  :input {:code "print(6*7)"}}]
                                    :content nil
                                    :reasoning "computing"
                                    :tokens {}})]

                     ;; The bug threw HERE — a tool-call iteration reaching the execute path.
                     (let [result
                           (iteration/run-iteration env
                                                    []
                                                    {:iteration 0
                                                     :resolved-model {:provider :zai-coding-plan
                                                                      :name "glm-5.1"}
                                                     :on-chunk #(swap! chunks conj %)})

                           tool-calls
                           (:tool-calls result)

                           form-res
                           (first (filter #(= :form-result (:phase %)) @chunks))]

                       ;; tool-call iteration (not a final answer)
                       (expect (nil? (:final-result result)))
                       (expect (= 1 (count tool-calls)))
                       (expect (= "py3" (:name (first tool-calls))))
                       ;; the call ACTUALLY executed in the sandbox (env was passed correctly):
                       ;; py3 returns what it print()s.
                       (expect (some? form-res))
                       (expect (nil? (:error form-res)))
                       (expect (str/includes? (str (:stdout form-res)) "42"))))
                   (finally (loop-env/dispose-environment! env))))))

(defdescribe
  responses-execution-boundary-test
  ;; Issue #173: cross the SSE parser, Vis normalization, actual Python execution
  ;; and Responses replay. Streamed items are the only items; a terminal snapshot
  ;; that repeats them under new ids adds no calls, results or replay entries.
  (doseq [echo? [true false]]
    (it
      (str "executes and replays each streamed call once; snapshot echo=" echo?)
      (let [environment (loop-env/create-environment ::router {:db :memory})
            code "execution_count = globals().get('execution_count', 0) + 1\nprint(execution_count)"
            call (fn [n]
                   {"type" "function_call"
                    "id" (str "fc_" n)
                    "call_id" (str "call_" n)
                    "name" "py3"
                    "arguments" (json/write-json-str {"code" code})})
            calls [(call "one") (call "two")]
            events (conj (vec (map-indexed (fn [idx item]
                                             {"type" "response.output_item.done"
                                              "output_index" idx
                                              "item" item})
                                           calls))
                         {"type" "response.completed"
                          "response"
                          {"output"
                           (if echo? (mapv #(assoc % "id" (str (get % "id") "_final")) calls) [])}})
            stream (apply str (map #(str "data: " (json/write-json-str %) "\n\n") events))]

        (try
          (with-redefs [svar/session-capability (constantly nil)
                        http/post (fn [_ _]
                                    {:status 200
                                     :body (java.io.ByteArrayInputStream. (.getBytes stream
                                                                                     "UTF-8"))})
                        svar/ask-code! (fn [_ _]
                                         (assoc (svar-llm/openai-responses-completion
                                                  {:model "test-model" :input []}
                                                  {:api-key "test"
                                                   :base-url "https://gateway.example.com/v1"
                                                   :on-chunk (constantly nil)})
                                           :stop-reason :tool-calls
                                           :tokens {}))]

            (let [result (iteration/run-iteration
                           environment
                           []
                           {:iteration 0 :resolved-model {:provider :openai :name "gpt-4o"}})
                  forms (eng/blocks->forms (:blocks result) {:turn 1 :iter 1})
                  replay (#'transcript/conversation-suffix
                          [[1 (assoc result :forms-vec forms)]]
                          {:provider :openai :model "gpt-4o"})
                  wire (mapcat #'svar-llm/responses-message-input-entries replay)
                  wire-calls (filter #(= "function_call" (:type %)) wire)
                  results (filter #(= "function_call_output" (:type %)) wire)]

              (expect (= 2 (count forms)))
              (expect (not-any? :error forms))
              (expect
                (= ["call_one" "call_two"] (mapv :call_id wire-calls) (mapv :call_id results)))
              (expect (= ["fc_one" "fc_two"] (mapv :id wire-calls)))
              (expect (= ["1" "2"] (mapv #(str/trim (str (:stdout %))) forms)))
              (expect (not-any? #(str/includes? (:output %) "printed nothing") results))))
          (finally (loop-env/dispose-environment! environment)))))))

(defdescribe
  activity-ownership-boundary-test
  (it
    "emits the persisted final Activity as its own settled chunk before the result"
    (let [env
          (loop-env/create-environment ::router {:db :memory})

          chunks
          (atom [])]

      (try
        (with-redefs [svar/session-capability
                      (constantly nil)

                      svar/ask-code!
                      (fn [_router _opts]
                        {:stop-reason :tool-calls
                         :tool-calls
                         [{:id "call_activity"
                           :name "py3"
                           :input {:code "grep({'query': 'defproject', 'paths': ['deps.edn']})"}}]
                         :content nil
                         :reasoning "checking"
                         :tokens {}})]

          (let [result
                (iteration/run-iteration env
                                         []
                                         {:iteration 0
                                          :resolved-model {:provider :zai-coding-plan
                                                           :name "glm-5.1"}
                                          :on-chunk #(swap! chunks conj %)})

                block
                (first (:blocks result))

                terminal
                (first (filter #(= :form-result (:phase %)) @chunks))

                activity-chunks
                (filterv #(= :form-activity (:phase %)) @chunks)

                settled
                (last activity-chunks)

                forms
                (eng/blocks->forms (:blocks result) {:turn 1 :iter 1})

                activity
                (:activity block)]

            (expect (seq activity-chunks))
            (expect (true? (:settled? settled)))
            (expect (= activity (:activity settled) (:activity (first forms))))
            (expect (not (contains? terminal :activity)))
            (expect (< (.indexOf @chunks settled) (.indexOf @chunks terminal)))
            (expect (= "succeeded" (:state activity)))
            (expect (seq (:rows activity)))
            (expect (empty? (:attachments block)))))
        (finally (loop-env/dispose-environment! env))))))

(defn- with-history-fixture
  "Exercise metadata projection and selected body reads from explicit history rows."
  [turns iterations test-fn]
  (let [turns-by-id
        (into {} (map (juxt :id identity)) turns)

        iterations-by-id
        (into {} (map (juxt :id identity)) (mapcat val iterations))]

    (with-redefs [persistance/db-list-session-turns-meta
                  (fn [_db session-id]
                    (expect (= "s1" session-id))
                    (mapv #(select-keys % [:id :position :status]) turns))

                  persistance/db-list-session-turns-iterations-meta
                  (fn [_db ids]
                    (into {}
                          (map (fn [id]
                                 [(str id)
                                  (mapv #(select-keys %
                                                      [:id :position :status :provider :model
                                                       :local-command-candidate?])
                                        (get iterations (str id)))]))
                          ids))

                  persistance/db-read-session-turns
                  (by-turn-id (fn [_db session-id turn-id]
                                (expect (= "s1" session-id))
                                (get turns-by-id (str turn-id))))

                  persistance/db-list-iterations
                  (fn [_db ids _opts]
                    (select-keys iterations-by-id (map str ids)))

                  persistance/db-list-iterations-attachments-meta
                  (constantly {})

                  persistance/db-list-session-attachments-meta
                  (constantly [])]

      (test-fn))))

(defn- prior-trailer
  "The prior-turn trailer of fixture session `s1` before turn `current` at `position`."
  [current position summaries]
  (transcript/prior-turn-trailer {:session-id "s1" :db-info ::db} current position summaries))

(defn- trailer-entry
  "The record of trailer entry `k`."
  [trailer k]
  (some (fn [[pos rec]]
          (when (= k pos) rec))
        trailer))

(defn- trailer-text
  "The message text of trailer turn boundary `k`."
  [trailer k]
  (str/join "\n" (map :content (:turn/messages (trailer-entry trailer k)))))

(defdescribe
  extension-reload-diagnostics-transcript-test
  (it
    "persists a failed reload and gives its diagnosis to the next model request"
    (let [environment
          (loop-env/create-environment ::router {:db :memory})

          report
          (str "Vis remains available.\n\n"
               "Python extension broken (/extensions/broken.py): not loaded.\n"
               "ImportError: missing_dependency. Run /reload to retry.")]

      (try (let [result
                 (#'turn/run-slash-turn!
                  environment
                  "/reload"
                  {:result {:slash/status :error
                            :slash/title "Reloaded · 1 extension · 1 failed"
                            :slash/body report
                            :slash/data {:loaded 1 :failed 1}}}
                  []
                  {})

                 turn-id
                 (:session-turn-id result)

                 stored
                 (persistance/db-read-session-turn (:db-info environment)
                                                   (:session-id environment)
                                                   turn-id)

                 history
                 (transcript/provider-history-metadata (:db-info environment) [turn-id])

                 trailer
                 (transcript/prior-turn-trailer environment "next-turn" 2 [])]

             (expect (str/includes? (content/text-projection (:content stored)) report))
             (expect (empty? (:local-turn-ids history)))
             (expect (str/includes? (pr-str trailer) "missing_dependency"))
             (expect (str/includes? (pr-str trailer) "Vis remains available")))
           (finally (loop-env/dispose-environment! environment))))))

(defdescribe
  prior-turn-trailer-test
  ;; Blockether/vis#174: an interrupted user message may be dense code, not prose.
  (it "carries a prior request verbatim without counting its tokens"
      (with-history-fixture
        [{:id "t1" :position 1 :status :interrupted :user-request "keep = {this: input}"}]
        {}
        (fn []
          (with-redefs [svar/count-messages
                        (fn [_ _]
                          (throw (ex-info "tokenizer unavailable" {})))

                        svar/count-tokens
                        (fn [_ _]
                          (throw (ex-info "tokenizer unavailable" {})))]

            (let [trailer (prior-trailer "t2" 2 [])]
              (expect (= ["t1/request" "t1/closing"] (mapv first trailer)))
              (expect (str/includes? (trailer-text trailer "t1/request") "keep = {this: input}"))
              (expect (str/includes? (trailer-text trailer "t1/closing")
                                     "<turn_interrupted>No answer was given.")))))))
  (it "prices a prior turn's request and closing messages as that turn's weight"
      (let [payload
            (apply str (repeat 1000 "ą中42={x:17};\n"))

            model
            "gpt-4"

            ca
            (atom {})

            wire-tokens
            (fn [messages]
              (- (svar/count-messages model messages) (svar/count-messages model [])))]

        (with-history-fixture
          [{:id "t1" :position 1 :status :interrupted :user-request payload}]
          {}
          (fn []
            (let [trailer (prior-trailer "t2" 2 [])]
              (transcript/stamp-iter-universe! ca
                                               trailer
                                               nil
                                               {:model model
                                                :replay-target {:provider :openai :model model}})
              (expect (= (+ (wire-tokens (:turn/messages (trailer-entry trailer "t1/request")))
                            (wire-tokens (:turn/messages (trailer-entry trailer "t1/closing"))))
                         (get-in @ca ["engine_turn_weights" 1])))
              (expect (> (get-in @ca ["engine_turn_weights" 1]) (quot (count payload) 4))))))))
  ;; Resume must be a pure function of the DB: every process sends the same wire.
  (it "carries every prior turn as its request, settled steps and closing, oldest first"
      (with-history-fixture
        [{:id "t1"
          :status :done
          :position 1
          :user-request "Read a"
          :content [(content/prose "Read it")]}
         {:id "t2"
          :status :done
          :position 2
          :user-request "Read b"
          :content [(content/prose "Read b too")]}
         {:id "t3" :status :running :position 3 :user-request "yes"}]
        {"t1" [{:id "i1" :status :done :position 1}]
         "t2" [{:id "i2" :status :done :position 1} {:id "i3" :status :running :position 2}]}
        (fn []
          (let [trailer (prior-trailer "t3" 3 [])]
            (expect (= ["t1/request" "i1" "t1/closing" "t2/request" "i2" "t2/closing"]
                       (mapv first trailer)))
            (expect (= ["t1/i1" "t2/i1"] (keep (comp :iteration-scope second) trailer)))
            (expect (every? (comp false? :preserved-thinking/replay? second) trailer))
            (expect (str/includes? (trailer-text trailer "t1/request") "session[\"turn\"] = 1"))
            (expect (str/includes? (trailer-text trailer "t1/request") "Read a"))
            (expect (= "Read b too" (trailer-text trailer "t2/closing")))
            (expect (= trailer (prior-trailer "t3" 3 [])))))))
  ;; Regression, reported from the app: interrupt filed the record after the
  ;; iteration had settled, but the next request's resumed context omitted it.
  (it "carries a late live-view record into the next model request"
      (with-history-fixture
        [{:id "t1"
          :status :done
          :position 1
          :user-request "watch it"
          :content [(content/prose "watching")]}]
        {"t1"
         [{:id "i1"
           :status :done
           :position 1
           :forms
           [{:scope "t1/i1/f1" :src "watch()" :stdout "started" :svar/tool-call-id "call-1"}]}]}
        (fn []
          (with-redefs [persistance/db-list-iterations-attachments-meta
                        (fn [_db ids]
                          (expect (= ["i1"] (mapv str ids)))
                          ;; Protocol 7 files no Activity attachment, so there is no
                          ;; classified sibling here for the replay path to exclude.
                          {"i1" [{:id "record-1"
                                  :tool-call-id "call-1"
                                  :filename "record.live.ndjson"
                                  :media-type "application/vnd.vis.live+ndjson"}]})]
            (let [text (pr-str (conversation-suffix (prior-trailer "t2" 2 [])
                                                    {:provider :openai :model "gpt-4o"}))]
              (expect (str/includes? text "record.live.ndjson"))
              (expect (str/includes? text "record-1"))
              (expect (str/includes? text "read_attachment"))
              (expect (not (str/includes? text "activity.live.ndjson"))))))))
  (it "keeps synthetic slash commands out of later provider context"
      (with-history-fixture
        [{:id "t1"
          :status :done
          :position 1
          :user-request "/cd /repo"
          :content [(content/prose "Changed workspace")]}]
        {"t1" [{:id "i1"
                :status :done
                :position 1
                :local-command-candidate? true
                :forms [{:scope "t1/i1/f1" :tag :user-slash :src "/cd /repo" :silent? true}]}]}
        (fn []
          (expect (= [] (prior-trailer "t2" 2 []))))))
  (it "applies folds before reading: a gist-less fold drops a step, a gist replaces it"
      (with-history-fixture
        [{:id "t1" :status :done :position 1 :user-request "q" :content [(content/prose "a")]}]
        {"t1" [{:id "i1" :status :done :position 1} {:id "i2" :status :done :position 2}]}
        (fn []
          (let [reads
                (atom [])

                trailer
                (with-redefs [persistance/db-list-iterations (fn [_db ids _opts]
                                                               (swap! reads into (map str ids))
                                                               {})]
                  (prior-trailer "t2"
                                 2
                                 [{"scopes" #{"t1/i1"} "at_turn" 2}
                                  {"scopes" #{"t1/i2"} "gist" "b pinned" "at_turn" 2}]))]

            (expect (= ["t1/request" "i1" "i2" "t1/closing"] (mapv first trailer)))
            (expect (:collapsed? (trailer-entry trailer "i1")))
            (expect (:collapsed? (trailer-entry trailer "i2")))
            (expect (= [[true nil ["t1/i1"]] [false "b pinned" ["t1/i2"]]]
                       (mapv (juxt :summary-drop? :summary-gist :summary-iters)
                             (mapcat (comp :forms-vec second) trailer))))
            (expect (= "a" (trailer-text trailer "t1/closing")))
            (expect (= [] @reads))))))
  (it "leaves out the current turn, running turns and later turns"
      (with-history-fixture
        [{:id "t1" :status :done :position 1 :user-request "old" :content [(content/prose "")]}
         {:id "t2" :status :running :position 2 :user-request "busy"}
         {:id "t3" :status :done :position 3 :user-request "now"}
         {:id "t4" :status :done :position 4 :user-request "later"}]
        {}
        (fn []
          (let [trailer (prior-trailer "t3" 3 [])]
            (expect (= ["t1/request" "t1/closing"] (mapv first trailer)))
            ;; A finished turn without an answer closes with nothing.
            (expect (= [] (:turn/messages (trailer-entry trailer "t1/closing"))))))))
  (it "closes a provider-error turn as unfinished, without the error as an answer"
      (with-history-fixture
        [{:id "t1"
          :status :error
          :position 1
          :user-request "fix web"
          :content [(content/error "provider_error" "failed" true)]}
         {:id "t2" :status :running :position 2 :user-request "continue"}]
        {"t1" [{:id "i1" :status :done :position 1}]}
        (fn []
          (let [trailer (prior-trailer "t2" 2 [])]
            (expect (= ["t1/request" "i1" "t1/closing"] (mapv first trailer)))
            (expect (= ["user"] (mapv :role (:turn/messages (trailer-entry trailer "t1/closing")))))
            (expect (str/includes? (trailer-text trailer "t1/closing")
                                   "<turn_interrupted>No answer was given."))))))
  (it "a fold over earlier folds leaves one checkpoint for every covered turn"
      (with-history-fixture
        [{:id "t1"
          :status :done
          :position 1
          :user-request "old q1"
          :content [(content/prose "old a1")]}
         {:id "t2"
          :status :done
          :position 2
          :user-request "old q2"
          :content [(content/prose "old a2")]}
         {:id "t3" :status :running :position 3 :user-request "now"}]
        {"t1" [{:id "i1" :status :done :position 1}] "t2" [{:id "i2" :status :done :position 1}]}
        (fn []
          (let [trailer (prior-trailer
                          "t3"
                          3
                          [{"scopes" #{"t1/i1"} "gist" "fine detail" "at_turn" 3}
                           {"through" "t2/i1" "gist" "one durable checkpoint" "at_turn" 3}])]
            (expect (every? (comp :collapsed? second) trailer))
            (expect (= [["one durable checkpoint" [1 2]]]
                       (mapv (juxt :summary-gist :summary-turns)
                             (mapcat (comp :forms-vec second) trailer))))))))
  ;; A turn without steps has no step to anchor its fold, so the fold marks its
  ;; request instead of letting the turn vanish without a trace.
  (it "a gist-less whole-turn fold of a turn without steps leaves one dropped line"
      (with-history-fixture
        [{:id "t1"
          :status :done
          :position 1
          :user-request "spent request"
          :content [(content/prose "spent answer")]} {:id "t2" :status :running :position 2}]
        {}
        (fn []
          (let [reads
                (atom 0)

                trailer
                (with-redefs [persistance/db-read-session-turns (by-turn-id (fn [& _]
                                                                              (swap! reads inc)
                                                                              nil))]
                  (prior-trailer "t2" 2 [{"scopes" #{"t1"} "at_turn" 2}]))]

            (expect (= ["t1/request" "t1/closing"] (mapv first trailer)))
            (expect (every? (comp :collapsed? second) trailer))
            (expect (zero? @reads))
            (expect (= [{:role "user" :content "# ⋯ dropped t1/*"}]
                       (conversation-suffix trailer {:provider :openai :model "gpt-4o"})))))))
  ;; Regression: folding every step of a turn by name is not whole-turn intent. Only
  ;; a bare tN or a range over the whole turn removes its request and answer.
  (it "an enumerated fold of every step keeps the turn's request and answer"
      (with-history-fixture
        [{:id "t1"
          :status :done
          :position 1
          :user-request "keep my question"
          :content [(content/prose "keep my answer")]} {:id "t2" :status :running :position 2}]
        {"t1" [{:id "i1" :status :done :position 1}]}
        (fn []
          (let [trailer (prior-trailer "t2" 2 [{"scopes" #{"t1/i1"} "gist" "read a" "at_turn" 2}])]
            (expect (str/includes? (trailer-text trailer "t1/request") "keep my question"))
            (expect (= "keep my answer" (trailer-text trailer "t1/closing")))
            (expect (:collapsed? (trailer-entry trailer "i1")))
            (expect (= ["read a"]
                       (mapv :summary-gist (:forms-vec (trailer-entry trailer "i1")))))))))
  ;; A bare tN fold recorded during turn N cannot remove the answer that turn gave
  ;; after the fold: it folds the turn's steps and keeps its request and answer.
  (it "a whole-turn fold issued during that turn keeps its request and answer"
      (with-history-fixture
        [{:id "t1"
          :status :done
          :position 1
          :user-request "keep my question"
          :content [(content/prose "keep my answer")]} {:id "t2" :status :running :position 2}]
        {"t1" [{:id "i1" :status :done :position 1}]}
        (fn []
          (let [trailer
                (prior-trailer "t2" 2 [{"scopes" #{"t1"} "gist" "folded so far" "at_turn" 1}])

                unstamped
                (prior-trailer "t2" 2 [{"scopes" #{"t1"} "gist" "invalid unstamped fold"}])]

            (expect (str/includes? (trailer-text trailer "t1/request") "keep my question"))
            (expect (= "keep my answer" (trailer-text trailer "t1/closing")))
            (expect (:collapsed? (trailer-entry trailer "i1")))
            ;; Fold intents always carry their owning turn. An intent without one owns nothing.
            (expect (= (mapv first trailer) (mapv first unstamped)))
            (expect (not-any? (comp :collapsed? second) unstamped))))))
  (it
    "a whole-turn fold issued in a later turn removes the turn's request and answer"
    (with-history-fixture
      [{:id "t1" :status :done :position 1 :user-request "old q" :content [(content/prose "old a")]}
       {:id "t2" :status :running :position 2}]
      {"t1" [{:id "i1" :status :done :position 1}]}
      (fn []
        (let [trailer
              (prior-trailer "t2" 2 [{"scopes" #{"t1"} "gist" "folded prior turn" "at_turn" 2}])

              text
              (pr-str (conversation-suffix trailer {:provider :openai :model "gpt-4o"}))]

          (expect (every? (comp :collapsed? second) trailer))
          (expect (str/includes? text "# ⋯ folded t1/* · folded prior turn"))
          (expect (not (str/includes? text "old q")))
          (expect (not (str/includes? text "old a")))))))
  (it "closes a cancelled turn with its settled steps and a cancellation notice"
      (with-history-fixture
        [{:id "t1" :status :cancelled :position 1 :user-request "inspect and fix"}
         {:id "t2" :status :running :position 2 :user-request "continue"}]
        {"t1" [{:id "i1" :status :done :position 1} {:id "i2" :status :running :position 2}]}
        (fn []
          (let [trailer (prior-trailer "t2" 2 [])]
            (expect (= ["t1/request" "i1" "t1/closing"] (mapv first trailer)))
            (expect (str/starts-with? (trailer-text trailer "t1/closing") "<turn_cancelled>"))))))
  ;; Reported from the app: a cancelled turn reached the next request as a bare
  ;; stored-iteration line, so the agent read its own output without the code
  ;; behind it and started the investigation over.
  (it
    "replays the code an unfinished turn ran and keeps its partial answer"
    (with-history-fixture
      [{:id "t1"
        :status :cancelled
        :position 1
        :user-request "fix the web chat"
        :content [(content/prose "I patched ChatContent.tsx")]}
       {:id "t2" :status :running :position 2}]
      {"t1" [{:id "i1"
              :status :done
              :position 1
              :assistant-prose "Patching the chat view."
              :forms [{:scope "t1/i1/f1"
                       :src "patch(\"ChatContent.tsx\", edits)"
                       :stdout "patched"
                       :svar/tool-call-id "toolu_1"}]}]}
      (fn []
        (let [trailer
              (prior-trailer "t2" 2 [])

              step
              (trailer-entry trailer "i1")

              closing
              (:turn/messages (trailer-entry trailer "t1/closing"))]

          (expect (= {:role "assistant"
                      :content [{:type "text" :text "Patching the chat view."}
                                {:type "tool_use"
                                 :id "vis_t1_i1_0"
                                 :name "py3"
                                 :input {"code" "patch(\"ChatContent.tsx\", edits)"}}]}
                     (:assistant-message step)))
          (expect (= ["vis_t1_i1_0"] (mapv :svar/tool-call-id (:forms-vec step))))
          (expect (= {:role "assistant" :content "I patched ChatContent.tsx"} (first closing)))
          (expect (str/starts-with? (:content (second closing)) "<turn_cancelled>"))))))
  ;; Reported from the app: a turn that stopped on a provider rate limit after
  ;; hundreds of steps reached the next request as its first 40 lines, so the next
  ;; turn lost its newest work. Every step now rides as its own tool call.
  (it "keeps every step of a long unfinished turn next to its fold"
      (with-history-fixture
        [{:id "t1"
          :status :error
          :position 1
          :user-request "migrate the store"
          :content [(content/error "provider_rate_limit" "Provider rate-limited" true)]}
         {:id "t2" :status :running :position 2}]
        {"t1" (mapv (fn [n]
                      {:id (str "i" n)
                       :status :done
                       :position n
                       :forms [{:scope (str "t1/i" n "/f1")
                                :src (str "step(" n ")")
                                :svar/tool-call-id (str "call-" n)}]})
                    (range 1 61))}
        (fn []
          (let [trailer
                (prior-trailer "t2"
                               2
                               [{"scopes" #{"t1/i1" "t1/i2"} "gist" "schema read" "at_turn" 1}])

                calls
                (keep (comp :input first :tool-calls second) trailer)]

            (expect (= 62 (count trailer)))
            (expect (= ["schema read"]
                       (keep :summary-gist (mapcat (comp :forms-vec second) trailer))))
            (expect (= (mapv #(str "step(" % ")") (range 3 61)) (mapv #(get % "code") calls))))))))

(defn- with-usage-history [f]
  (let [db (persistance/db-create-connection! :memory)]
    (try
      (let [sid (sqlite-test/store-session! db {:channel :api})
            ids (mapv (fn [i]
                        (persistance/db-store-session-turn!
                          db {:parent-session-id sid :status :success :user-request (str i)}))
                      (range 4))]
        (f {:session-id sid :db-info db} ids))
      (finally (persistance/db-dispose-connection! db)))))

(defdescribe previous-request-usage-test
  (it "loads the latest measured request, skipping the current turn and empty newer turns"
      (with-usage-history
        (fn [{db :db-info :as env} [first-id measured-id _ current-id]]
          (doseq [[id tokens] [[first-id 10000] [measured-id 51000] [current-id 90000]]]
            (sqlite-test/store-iteration! db {:session-turn-id id :code "" :tokens {"input" tokens}}))
          (expect (= {:last-request-tokens 51000
                      :last-request-turn-id measured-id
                      :last-request-turn-position 2
                      :last-request-iteration 1}
                     (previous-request-usage env current-id))))))
  (it "returns nil when no prior iteration has input tokens"
      (with-usage-history
        (fn [env ids]
          (expect (nil? (previous-request-usage env (peek ids))))))))

(defdescribe stamp-utilization-monotonic-test
             ;; Regression: the stamp used to (dissoc "engine_utilization") on a nil
             ;; measurement, so a transient req=0 (iter-1 seed miss / errored iter)
             ;; BLANKED an already-shown "session_utilization" — the "sometimes works,
             ;; sometimes doesn't" flicker. The stamp must be monotonic.
             (let [stamp
                   (var-get #'transcript/stamp-utilization!)

                   util1
                   {"last_request_tokens" 5000 "saturation" 3}

                   util2
                   {"last_request_tokens" 9000 "saturation" 5}]

               (it "stamps a real measurement onto the ctx-atom"
                   (let [ca (atom {})]
                     (stamp ca util1)
                     (expect (= util1 (get @ca "engine_utilization")))))
               (it "NEVER blanks an existing value on a transient nil measurement"
                   (let [ca (atom {"engine_utilization" util1})]
                     (stamp ca nil)
                     (expect (= util1 (get @ca "engine_utilization")))))
               (it "upgrades to a fresh measurement when one arrives"
                   (let [ca (atom {"engine_utilization" util1})]
                     (stamp ca util2)
                     (expect (= util2 (get @ca "engine_utilization")))))))

(defn- retained-fold-fixture
  "Price a prior-turn step whose full payload remains in an exact carried prefix."
  []
  (let [payload
        (apply str (repeat 4000 "settled evidence "))

        trailer
        [[0 {:forms-vec [{:scope "t1/i1/f1" :stdout payload}] :preserved-thinking/replay? false}]]

        base
        (atom {:messages [{:role "system" :content "stable"} {:role "user" :content payload}]
               :summaries []
               :resumed? true})

        ca
        (atom {"session_turn" 2
               "session_summaries" []
               "engine_utilization" {"last_request_tokens" 20000}})

        rebase
        (atom {:reclaimed-tokens 0 :pending? false})

        estimates
        (atom [])

        canonical
        (fn []
          [{:role "system" :content "stable"}])

        target
        {:provider :openai :model "gpt-4o"}

        counter
        (prompt/request-token-counter)

        estimator
        (#'transcript/request-fold-estimator
         {:message-base-atom base
          :canonical-messages-fn canonical
          :trailer-iters trailer
          :emergency-summaries-atom (atom [])
          :replay-target target
          :conversation-options {}
          :count-messages-fn counter})]

    (#'transcript/stamp-iter-universe! ca trailer)
    (swap! ca assoc
      "engine_fold_estimator"
      (fn [before after]
        (let [estimate (estimator before after)]
          (swap! estimates conj estimate)
          estimate)))
    {:ctx ca
     :base base
     :rebase rebase
     :estimates estimates
     :fold (get (#'compaction/compaction-verbs ca rebase) 'fold-session)
     :tokens (fn [ctx]
               (let [summaries
                     (get ctx "session_summaries")

                     selected
                     (#'transcript/prompt-message-base @base summaries canonical)]

                 (counter (:model target)
                          (#'transcript/conversation-messages
                           selected
                           (#'transcript/apply-summaries trailer summaries)
                           target
                           {}))))}))

(defdescribe
  retained-prefix-fold-estimate-test
  (it "prices the retained prefix, replacement gist and canonical rebase without mutating the base"
      (let [{:keys [ctx base rebase estimates fold tokens]}
            (retained-fold-fixture)

            before
            @ctx

            before-base
            @base

            receipt
            (with-redefs-fn {#'compaction/SESSION_REBASE_RECLAIMED_TOKENS 1000}
              #(fold "-t1/i1" "checkpoint"))

            actual
            (- (tokens before) (tokens @ctx))]

        (expect (< 1000 (get-in before ["engine_iter_weights" "t1/i1"])))
        (expect (> (first @estimates) 1000))
        ;; The receipt itself is new content; the estimate is not provider usage.
        (expect (< (abs (- actual (first @estimates))) 128))
        (expect (re-find #"estimated removal ~[1-9]" receipt))
        (expect (= before-base @base))
        (expect (= 20000 (get-in @ctx ["engine_utilization" "last_request_tokens"])))
        (expect (true? (:pending? @rebase)))))
  (it "does not charge a carried prefix twice and accounts for a larger replacement gist"
      (let [{:keys [fold estimates]} (retained-fold-fixture)]
        (fold "-t1/i1" "checkpoint")
        (fold "-t1/i1" "checkpoint")
        (expect (< (abs (second @estimates)) 128))
        (let [receipt (fold "-t1/i1" (apply str (repeat 6000 "larger gist ")))]
          (expect (neg? (long (last @estimates))))
          (expect (re-find #"estimated growth ~\d+k? tokens, so this fold saved no tokens" receipt))
          (expect (str/includes? receipt "fold a broader scope: \"-tN/iK\"")))))
  (it "reports an unavailable estimate instead of a false zero when projection pricing fails"
      (let [{:keys [ctx fold rebase]} (retained-fold-fixture)]
        (swap! ctx assoc
          "engine_fold_estimator"
          (fn [& _]
            (throw (ex-info "tokenizer unavailable" {}))))
        (let [receipt (fold "-t1/i1" "checkpoint")]
          (expect (str/includes? receipt "estimate unavailable"))
          (expect (not (str/includes? receipt "~0 tokens")))
          (expect (zero? (:reclaimed-tokens @rebase)))
          (expect (seq (get @ctx "session_summaries")))))))

(defdescribe
  fold-session-scope-test
  (let [scope-key
        (var-get #'eng/scope-key)

        expand-through
        (var-get #'eng/expand-through)

        apply-summaries
        (var-get #'transcript/apply-summaries)

        stamp-iter-universe!
        (var-get #'transcript/stamp-iter-universe!)]

    (it "scope-key parses iter + form scopes, dropping the form index"
        (expect (= [1 2] (scope-key "t1/i2")))
        (expect (= [1 2] (scope-key "t1/i2/f3")))
        (expect (= [10 20] (scope-key "t10/i20")))
        (expect (nil? (scope-key "garbage"))))
    (it "expand-through resolves a range cursor against the universe (inclusive)"
        (let [out (expand-through [{"through" "t1/i3" "gist" "g"}]
                                  ["t1/i1" "t1/i2" "t1/i3" "t1/i4"])]
          (expect (= #{"t1/i1" "t1/i2" "t1/i3"} (get (first out) "scopes")))
          (expect (nil? (get (first out) "through")))
          (expect (= "g" (get (first out) "gist")))))
    (it "apply-summaries collapses a through-range over the trailer, sparing later steps"
        (let [trailer
              [[0 {:forms-vec [{:scope "t1/i1/f1" :stdout "a"}]}]
               [1 {:forms-vec [{:scope "t1/i2/f1" :stdout "b"}]}]
               [2 {:forms-vec [{:scope "t1/i3/f1" :stdout "c"}]}]]

              out
              (apply-summaries trailer [{"through" "t1/i2" "gist" "early" "at_turn" 1}])]

          (expect (true? (:collapsed? (second (nth out 0)))))
          (expect (true? (:collapsed? (second (nth out 1)))))
          (expect (nil? (:collapsed? (second (nth out 2)))))))
    (it "prices only the projected wire while retaining the raw universe"
        (let [trailer
              [[0
                {:forms-vec [{:scope "t1/i1/f1"
                              :svar/tool-call-id "call-big"
                              :stdout (apply str (repeat 4000 "x"))}]}]
               [1 {:forms-vec [{:scope "t1/i2/f1" :stdout (apply str (repeat 400 "y"))}]}]]

              ca
              (atom {"session_summaries"
                     [{"scopes" #{"t1/i1"} "gist" "already folded" "at_turn" 1}]})

              wire
              (apply-summaries trailer (get @ca "session_summaries"))]

          (stamp-iter-universe! ca trailer wire)
          ;; A collapsed iteration keeps its identity in the universe but no longer
          ;; contributes its historical raw weight to a later broad fold.
          (expect (= ["t1/i1" "t1/i2"] (get @ca "engine_iter_universe")))
          (expect (= {"t1/i1" 0
                      "t1/i2" (#'transcript/estimated-iteration-tokens (second (second wire)))}
                     (get @ca "engine_iter_weights")))
          (expect (nil? (get @ca "engine_iter_ntr")))))
    ;; Every prior turn rides on the wire as its request, settled steps and closing,
    ;; so a prior step costs what it sends. A prior turn's request and closing price
    ;; as that turn's weight, which a whole-turn fold removes beyond its steps.
    (it
      "prices prior-turn steps in full and each prior turn's boundaries as its turn weight"
      (let [payload
            (apply str (repeat 4000 "x"))

            seed
            (fn [scope]
              {:forms-vec [{:scope scope :stdout payload}] :preserved-thinking/replay? false})

            boundary
            (fn [edge position text]
              [(str "t" position "/" (name edge))
               {:turn/boundary edge
                :turn/position position
                :preserved-thinking/replay? false
                :turn/messages [{:role (if (= :request edge) "user" "assistant") :content text}]}])

            trailer
            [(boundary :request 1 "question one") ["i1" (seed "t1/i1/f1")]
             (boundary :closing 1 "answer one") (boundary :request 2 "question two")
             ["i2" (seed "t2/i1/f1")] (boundary :closing 2 "stopped")
             ["t3/request"
              {:turn/boundary :request
               :turn/position 3
               :turn/current? true
               :turn/messages [{:role "user" :content "now"}]}]
             [1 {:forms-vec [{:scope "t3/i1/f1" :stdout payload}]}]]

            step-tokens
            (#'transcript/estimated-iteration-tokens (second (second trailer)))

            turn-tokens
            (fn [& idxs]
              (reduce +
                      (map #(#'transcript/estimated-boundary-tokens (second (nth trailer %)))
                           idxs)))

            ca
            (atom {})]

        (stamp-iter-universe! ca trailer)
        (expect (= ["t1/i1" "t2/i1" "t3/i1"] (get @ca "engine_iter_universe")))
        (expect (= {"t1/i1" step-tokens "t2/i1" step-tokens "t3/i1" step-tokens}
                   (get @ca "engine_iter_weights")))
        (expect (= {1 (turn-tokens 0 2) 2 (turn-tokens 3 5)} (get @ca "engine_turn_weights")))))
    ;; Frozen-prompt regression (session 0cfd25a7…): a fold recorded under an
    ;; EARLIER/foreign turn numbering kept re-resolving its range cursor against
    ;; every later live turn, collapsing the whole trailer. The model then never
    ;; saw its own tool results and re-issued the same call for 60+ iterations.
    (it "a fold whose cursor outlives the live turn numbering never collapses the live turn"
        (let [trailer
              [[0 {:forms-vec [{:scope "t95/i1/f1" :stdout "a"}]}]
               [1 {:forms-vec [{:scope "t95/i2/f1" :stdout "b"}]}]
               [2 {:forms-vec [{:scope "t95/i3/f1" :stdout "c"}]}]]

              out
              (apply-summaries trailer [{"through" "t113/i9" "gist" "stale numbering"}])]

          (expect (every? (fn [[_ rec]]
                            (nil? (:collapsed? rec)))
                          out))
          (expect (= trailer out))))
    (it
      "a fold recorded in an EARLIER turn never collapses the live turn"
      (let [trailer
            [[0 {:forms-vec [{:scope "t96/i1/f1" :stdout "a"}]}]
             [1 {:forms-vec [{:scope "t96/i2/f1" :stdout "b"}]}]]

            out
            (apply-summaries trailer [{"scopes" #{"t96/i1" "t96/i2"} "gist" "old" "at_turn" 95}])]

        (expect (every? (fn [[_ rec]]
                          (nil? (:collapsed? rec)))
                        out))))
    (it "an unstamped fold cannot collapse live-turn iterations"
        (let [trailer
              [[0 {:forms-vec [{:scope "t96/i1/f1" :stdout "a"}]}]
               [1 {:forms-vec [{:scope "t96/i2/f1" :stdout "b"}]}]]

              out
              (apply-summaries trailer [{"scopes" #{"t96/i1" "t96/i2"} "gist" "unstamped"}])]

          (expect (= trailer out))))
    (it "a fold recorded in THIS turn still collapses its own live iterations"
        (let [trailer
              [[0 {:forms-vec [{:scope "t96/i1/f1" :stdout "a"}]}]
               [1 {:forms-vec [{:scope "t96/i2/f1" :stdout "b"}]}]]

              out
              (apply-summaries trailer [{"through" "t96/i1" "gist" "in-turn" "at_turn" 96}])]

          (expect (true? (:collapsed? (second (nth out 0)))))
          (expect (nil? (:collapsed? (second (nth out 1)))))))
    (it "a stale-numbered fold still collapses PRIOR-turn scopes on the trailer"
        (let [trailer
              [[0
                {:preserved-thinking/replay? false :forms-vec [{:scope "t94/i1/f1" :stdout "old"}]}]
               [1 {:forms-vec [{:scope "t95/i1/f1" :stdout "live"}]}]]

              out
              (apply-summaries trailer [{"scopes" #{"t94/i1" "t95/i1"} "gist" "g" "at_turn" 94}])]

          (expect (true? (:collapsed? (second (nth out 0)))))
          (expect (nil? (:collapsed? (second (nth out 1)))))))
    (it "a fold at step scope covers that step's form scopes with ONE gist line"
        (let [trailer
              [["i1"
                {:preserved-thinking/replay? false
                 :forms-vec [{:scope "t1/i1/f1" :stdout "a"} {:scope "t1/i1/f2" :stdout "b"}]}]
               ["i2"
                {:preserved-thinking/replay? false :forms-vec [{:scope "t1/i2/f1" :stdout "c"}]}]]

              out
              (apply-summaries trailer [{"scopes" #{"t1/i1"} "gist" "explored" "at_turn" 2}])]

          (expect (= [{:scope :summary
                       :summary? true
                       :summary-gist "explored"
                       :summary-drop? false
                       :summary-iters ["t1/i1"]
                       :summary-turns []}]
                     (:forms-vec (second (first out)))))
          (expect (= (second trailer) (second out)))))
    ;; Resume-bloat regression: one fold over many steps once replayed its gist once
    ;; per step in every later request. One fold costs one line.
    (it "ONE fold over many steps renders ONE gist line"
        (let [trailer
              (mapv (fn [i]
                      [(str "i" i)
                       {:preserved-thinking/replay? false
                        :forms-vec [{:scope (str "t1/i" i "/f1") :stdout "r"}]}])
                    (range 1 21))

              out
              (apply-summaries trailer
                               [{"scopes" (into #{} (map #(str "t1/i" %)) (range 1 21))
                                 "gist" "one big gist"
                                 "at_turn" 2}])]

          (expect (= [{:role "user" :content "# ⋯ folded t1/i1-i20 · one big gist"}]
                     (conversation-suffix out {:provider :openai :model "gpt-4o"})))))
    (it "distinct gists stay distinct while each renders one line"
        (let [trailer
              (mapv (fn [i]
                      [(str "i" i)
                       {:preserved-thinking/replay? false
                        :forms-vec [{:scope (str "t1/i" i "/f1") :stdout "r"}]}])
                    (range 1 5))

              out
              (apply-summaries trailer
                               [{"scopes" #{"t1/i1" "t1/i2"} "gist" "A" "at_turn" 2}
                                {"scopes" #{"t1/i3" "t1/i4"} "gist" "B" "at_turn" 2}])]

          (expect (= ["# ⋯ folded t1/i1-i2 · A" "# ⋯ folded t1/i3-i4 · B"]
                     (mapv :content
                           (conversation-suffix out {:provider :openai :model "gpt-4o"}))))))
    (it "a gist-less fold renders ONE dropped line without its receipt note"
        (let [trailer
              [["i1"
                {:preserved-thinking/replay? false
                 :forms-vec [{:scope "t1/i1/f1" :stdout "a"} {:scope "t1/i1/f2" :stdout "b"}]}]]

              out
              (apply-summaries trailer
                               [{"scopes" #{"t1/i1"} "at_turn" 2 "note" " · saved ~1 token"}])]

          (expect (= [{:role "user" :content "# ⋯ dropped t1/i1"}]
                     (conversation-suffix out {:provider :openai :model "gpt-4o"})))))
    (it "renders whole-turn folds as turn ranges, with or without steps on the wire"
        (expect (= ["t1/*"] (eng/compress-scopes [] [] [1])))
        (expect (= ["t1/*" "t2/i1"] (eng/compress-scopes ["t2/i1"] ["t2/i1" "t2/i2"] [1])))
        (expect (= "t1-t2/*" (eng/pretty-scopes ["t1/i1"] nil [1 2])))
        (expect (= "t1/i1" (eng/pretty-scopes ["t1/i1"] nil))))
    (it "supersede-summaries collapses summary-of-summary (subset dropped, superset/newer wins)"
        (let [supersede (var-get #'eng/supersede-summaries)]
          ;; proper subset is covered by the broader fold → only the superset survives
          (expect (= [{"scopes" #{"t1/i2" "t1/i3" "t1/i4"} "gist" "B"}]
                     (supersede [{"scopes" #{"t1/i2" "t1/i3"} "gist" "A"}
                                 {"scopes" #{"t1/i2" "t1/i3" "t1/i4"} "gist" "B"}])))
          ;; equal sets → the later (newer) gist wins
          (expect (= [{"scopes" #{"t1/i1"} "gist" "new"}]
                     (supersede [{"scopes" #{"t1/i1"} "gist" "old"}
                                 {"scopes" #{"t1/i1"} "gist" "new"}])))
          ;; disjoint and partial-overlap → both kept (coverage differs)
          (expect (= 2
                     (count (supersede [{"scopes" #{"t1/i1"} "gist" "A"}
                                        {"scopes" #{"t1/i2"} "gist" "B"}]))))
          (expect (= 2
                     (count (supersede [{"scopes" #{"t1/i1" "t1/i2"} "gist" "A"}
                                        {"scopes" #{"t1/i2" "t1/i3"} "gist" "B"}]))))))))

(defdescribe
  turn-position-state-test
  (it
    "seeds turn-state with persisted turn position before iteration render"
    (let [seen
          (atom nil)

          env
          {:db-info ::db :session-id "s1" :turn-state-atom (ctx-loop/make-turn-state-atom)}]

      (with-redefs [persistance/db-store-session-turn!
                    (fn [_db opts]
                      (expect (= {:parent-session-id "s1"
                                  :user-request "follow up"
                                  :request-kind :user
                                  :council-entry-id nil
                                  :council-later-entry-ids nil
                                  :status :running}
                                 opts))
                      "turn-3")

                    persistance/db-update-session-turn!
                    (fn [_db turn-id opts]
                      (reset! seen {:turn-id turn-id :opts opts}))

                    transcript/session-turn-position
                    (fn [_env turn-id]
                      (expect (= "turn-3" turn-id))
                      3)

                    iteration/iteration-loop
                    (fn [env* user-request opts]
                      (expect (= "follow up" user-request))
                      (expect (= "turn-3" (:session-turn-id opts)))
                      (expect (= 3 (:turn-position (ctx-loop/read-turn-state env*))))
                      (expect (nil? (:iteration (ctx-loop/read-turn-state env*))))
                      {:iteration-count 1 :duration-ms 0})]

        (let [result (run-normal-turn! env "follow up" {})]
          (expect (= "turn-3" (:session-turn-id result)))
          (expect (= "turn-3" (:turn-id @seen))))))))

;; Regression, issue #71: cancelling a foreground turn launched the deferred LLM title request.
(defdescribe
  cancelled-turn-titling-test
  (it
    "does not launch an LLM title request after cancellation"
    (let [title-requests
          (atom 0)

          env
          {:db-info ::db :session-id "s1" :turn-state-atom (ctx-loop/make-turn-state-atom)}]

      (with-redefs [persistance/db-store-session-turn!
                    (fn [_db _opts]
                      "turn-1")

                    persistance/db-update-session-turn!
                    (fn [& _]
                      nil)

                    transcript/session-turn-position
                    (fn [& _]
                      1)

                    iteration/iteration-loop
                    (fn [& _]
                      {:status :cancelled :iteration-count 0 :duration-ms 0})

                    titling/maybe-auto-title!
                    (fn [& _]
                      nil)

                    titling/after-turn-auto-title!
                    (fn [& _]
                      (swap! title-requests inc))]

        (let [result (run-normal-turn! env "cancel this" {})]
          (expect (= :cancelled (:status result)))
          (expect (zero? @title-requests)))))))

;; Regression, issue #216: a completed or blocked goal still launched the deferred LLM title request.
(defdescribe
  resolved-goal-titling-test
  (doseq [[label status expected]
          [["launches the deferred LLM title after a turn without a goal" nil 1]
           ["does not launch an LLM title request after the goal completes" "complete" 0]
           ["does not launch an LLM title request after the goal is blocked" "blocked" 0]]]
    (it label
        (let [title-requests (atom 0)
              env (loop-env/create-environment ::router {:db :memory})]

          (try (when status
                 (goals/set-goal! (:db-info env) (:session-id env) "Verify the titling boundary" 4))
               (with-redefs [iteration/iteration-loop
                             (fn [env _ _]
                               (when (goals/check-goal env) (goals/update-goal env status))
                               {:status :success :iteration-count 1 :duration-ms 0})
                             titling/maybe-auto-title! (fn [& _]
                                                         nil)
                             titling/after-turn-auto-title! (fn [& _]
                                                              (swap! title-requests inc))]

                 (expect (= :success (:status (run-normal-turn! env "verify the goal" {}))))
                 (expect (= expected @title-requests)))
               (finally (loop-env/dispose-environment! env)))))))

(defdescribe
  responses-output-budget-loop-test
  ;; Issue #296: Svar owns the larger-budget re-send. Vis answers its canonical
  ;; failure with one compact recovery, never an endless turn.
  (doseq [mode [:recover :exhaust :cancel]]
    (it
      (name mode)
      (let [cancelled (atom false)
            environment (assoc (loop-env/create-environment (helper-router :lmstudio nil)
                                                            {:db :memory})
                          :cancel-atom cancelled)
            tid (persistance/db-store-session-turn! (:db-info environment)
                                                    {:parent-session-id (:session-id environment)
                                                     :user-request "finish compactly"})
            requests (atom [])
            cap-data {:type :svar.llm/max-tokens-exceeded
                      :max-output-tokens 65536
                      :output-ceiling 65536
                      :output-budget-resends 1
                      :api-usage {:output-tokens 65536 :output-tokens-details {:reasoning 65536}}}]

        (try (let [result
                   (with-redefs [svar/session-capability (constantly nil)
                                 svar/ask-code!
                                 (fn [_ opts]
                                   (let [call (count (swap! requests conj
                                                       (select-keys opts [:messages :extra-body])))]
                                     (if (or (= 1 call) (= :exhaust mode))
                                       (do (when (= :cancel mode) (reset! cancelled true))
                                           (throw (ex-info "Output budget exhausted" cap-data)))
                                       {:stop-reason :end :content "Finished compactly."})))]

                     (iteration/iteration-loop environment
                                               "finish compactly"
                                               {:session-turn-id tid :cancel-atom cancelled}))]
               (expect (= (case mode
                            :cancel
                            :cancelled

                            :exhaust
                            :error

                            :success)
                          (or (:status result) :success)))
               (expect (= (if (= :cancel mode) 1 2) (count @requests)))
               ;; Vis never re-sends the failed request with a budget of its own.
               (expect (apply = (map :extra-body @requests)))
               (when (= :recover mode)
                 (expect (some #(str/includes? (pr-str (:content %)) "Use a compact path now")
                               (:messages (second @requests))))
                 (expect (some #(str/includes? (pr-str (:content %)) "Svar already re-sent")
                               (:messages (second @requests))))))
             (finally (loop-env/dispose-environment! environment)))))))

(defdescribe
  output-budget-recovery-budget-test
  ;; Issue #464: the compact recovery request sent the budget that a gateway default
  ;; had already exhausted, so it stopped at the same cap.
  (it
    "asks for the larger budget Svar names and names the cap in the final error"
    (let [environment
          (loop-env/create-environment (helper-router :lmstudio nil) {:db :memory})

          tid
          (persistance/db-store-session-turn! (:db-info environment)
                                              {:parent-session-id (:session-id environment)
                                               :user-request "write the module"})

          requests
          (atom [])

          cap-data
          {:type :svar.llm/max-tokens-exceeded
           :max-output-tokens 4096
           :next-output-budget 8192
           :output-budget-resends 1
           :api-usage {:output-tokens 2048}}]

      (try
        (let [result
              (with-redefs [svar/session-capability (constantly nil)
                            svar/ask-code! (fn [_ opts]
                                             (swap! requests conj (:extra-body opts))
                                             (throw (ex-info "Output budget exhausted" cap-data)))]

                (iteration/iteration-loop environment "write the module" {:session-turn-id tid}))]
          (expect (= 2 (count @requests)))
          (expect (nil? (get (first @requests) "max_tokens")))
          (expect (= 8192 (get (second @requests) "max_tokens")))
          (expect (= :error (:status result)))
          (expect (str/includes? (get (first (:answer result)) "message")
                                 "stopped at 2048 output tokens; the request budget was 4096")))
        (finally (loop-env/dispose-environment! environment))))))

(defdescribe
  responses-output-budget-svar-boundary-test
  ;; Issue #296: exercise the actual Svar stream error and the next request's wire budget.
  (it
    "raises max_output_tokens across the Svar boundary without executing partial calls"
    (let [router
          (svar/make-router
            [{:id :fixture
              :api-key "test"
              :base-url "https://gateway.example.com/v1"
              :api-style :openai-compatible-responses
              :models
              [{:name "gpt-6-sol" :context 272000 :output-limit 32768 :output-ceiling 65536}]}])

          environment
          (loop-env/create-environment router {:db :memory})

          tid
          (persistance/db-store-session-turn! (:db-info environment)
                                              {:parent-session-id (:session-id environment)
                                               :user-request "Reply briefly"})

          requests
          (atom [])]

      (try
        (let [result
              (with-redefs [http/post
                            (fn [_ opts]
                              (let [body (json/read-json (:body opts))
                                    attempt (count (swap! requests conj body))
                                    events (if (= 1 attempt)
                                             [{"type" "response.incomplete"
                                               "response" {"incomplete_details"
                                                           {"reason" "max_output_tokens"}
                                                           "usage" {"input_tokens" 1000
                                                                    "output_tokens" 32768
                                                                    "output_tokens_details"
                                                                    {"reasoning_tokens" 32768}}}}]
                                             [{"type" "response.output_text.delta" "delta" "Done."}
                                              {"type" "response.completed"
                                               "response" {"status" "completed"
                                                           "usage" {"input_tokens" 1000
                                                                    "output_tokens" 4}}}])
                                    stream (apply str
                                             (map #(str "data: " (json/write-json-str %) "\n\n")
                                                  events))]

                                {:status 200
                                 :body (java.io.ByteArrayInputStream. (.getBytes stream
                                                                                 "UTF-8"))}))]
                (iteration/iteration-loop environment "Reply briefly" {:session-turn-id tid}))

              iterations
              (persistance/db-list-session-turn-iterations (:db-info environment) tid)]

          (expect (= :success (or (:status result) :success)))
          (expect (= [32768 65536] (mapv #(get % "max_output_tokens") @requests)))
          (expect (every? #(not (contains? % "max_tokens")) @requests))
          (expect (empty? (mapcat :forms iterations))))
        (finally (loop-env/dispose-environment! environment))))))

(defdescribe
  queued-user-input-transcript-test
  ;; A message sent into the running turn (`→ Send now`) names each stored file
  ;; that stays off the wire by its attachment id, live and on replay.
  (it "sends images to a vision target and names the other stored files by id"
      (let [entry {:request "look"
                   :attachments
                   [{:id "a1" :filename "photo.png" :media-type "image/png" :base64 "AAAA"}
                    {:id "a2" :filename "scan.heic" :media-type "image/heic"}]
                   :skipped [{:path "gone.png" :reason "missing"}]}]
        (expect (= [{:role "user"
                     :content [{:type "text"
                                :text (str "look"
                                           "\n\nAttached file: scan.heic (attachment id: a2)"
                                           "\n\n[Attached files not sent as images: gone.png]")}
                               {:type "image_url" :image_url {:url "data:image/png;base64,AAAA"}}]}]
                   (transcript/user-input-messages [entry] true)))
        (expect (= [{:role "user"
                     :content (str "look" "\n\nAttached file: photo.png (attachment id: a1)"
                                   "\n\nAttached file: scan.heic (attachment id: a2)"
                                   "\n\n[Attached files not sent as images: gone.png]")}]
                   (transcript/user-input-messages [entry] false)))
        (expect (= []
                   (transcript/user-input-messages [{:request "" :attachments [] :skipped []}]
                                                   true)))))
  (it "records stored files without bytes and names each one once"
      (let [entry
            {:queued-turn-id "q1"
             :request "look"
             :attachments [{:id "a1" :filename "photo.png" :media-type "image/png" :base64 "AAAA"}]
             :skipped [{:path "photo.png" :reason "no vision"} {:path "gone.png" :reason "missing"}]
             :stored [{:id "a1" :filename "photo.png" :media-type "image/png"}]}

            recorded
            (transcript/persisted-user-input [entry])]

        (expect (= [{:queued-turn-id "q1"
                     :request "look"
                     :attachments [{:id "a1" :filename "photo.png" :media-type "image/png"}]
                     :skipped [{:path "gone.png" :reason "missing"}]}]
                   recorded))
        (expect (= [{:role "user"
                     :content (str "look"
                                   "\n\nAttached file: photo.png (attachment id: a1)"
                                   "\n\n[Attached files not sent as images: gone.png]")}]
                   (transcript/user-input-messages recorded true)))
        (expect
          (= [{:request "x" :attachments [{:filename "x.png"}] :skipped []}]
             (transcript/persisted-user-input
               [{:request "x" :attachments [{:filename "x.png" :base64 "AAAA"}] :skipped []}])))
        (expect (nil? (transcript/persisted-user-input nil))))))

(defdescribe
  send-now-user-input-loop-test
  ;; A queued message sent into the running turn (`→ Send now`) reaches the next
  ;; request, keeps its image on the turn and replays it by attachment id.
  (doseq [vision? [true false]]
    (it
      (if vision? "vision target" "text-only target")
      (let
        [environment (loop-env/create-environment (helper-router :lmstudio nil) {:db :memory})
         db (:db-info environment)
         tid (persistance/db-store-session-turn! db
                                                 {:parent-session-id (:session-id environment)
                                                  :user-request "start"})
         qtid (str (random-uuid))
         png
         "iVBORw0KGgoAAAANSUhEUgAAAAEAAAABCAYAAAAfFcSJAAAADUlEQVR42mNkYPhfDwAChwGA60e6kgAAAABJRU5ErkJggg=="
         requests (atom [])
         takes (atom 0)]

        (try
          (with-redefs [svar/session-capability (constantly nil)
                        transcript/target-supports-vision? (constantly vision?)
                        svar/ask-code! (fn [_ opts]
                                         (swap! requests conj (select-keys opts [:messages]))
                                         {:stop-reason :end :content "Done."})]

            (iteration/iteration-loop environment
                                      "start"
                                      {:session-turn-id tid
                                       :hooks {:take-user-input
                                               (fn [_]
                                                 (when (= 1 (swap! takes inc))
                                                   [{:queued-turn-id qtid
                                                     :request "also check this"
                                                     :attachments [{:media-type "image/png"
                                                                    :base64 png
                                                                    :filename "chart.png"}]}]))}}))
          (let [rows (get (persistance/db-list-queued-turn-attachments db [qtid]) qtid)
                stored-id (:id (first rows))
                sent (pr-str (:messages (first @requests)))
                recorded (some :user-input (persistance/db-list-session-turn-iterations db tid))]

            (expect (= ["chart.png"] (mapv :filename rows)))
            (expect (some? stored-id))
            ;; The turn's own request images never include a delivered message's files.
            (expect (empty? (persistance/db-list-turn-attachments db tid)))
            (expect (str/includes? sent "also check this"))
            (expect (= vision? (str/includes? sent png)))
            (expect (= (not vision?) (str/includes? sent (str "(attachment id: " stored-id ")"))))
            (expect (= [stored-id] (mapv :id (:attachments (first recorded)))))
            (expect (not (str/includes? (pr-str recorded) png)))
            (expect (str/includes?
                      (pr-str (transcript/user-input-messages recorded true))
                      (str "Attached file: chart.png (attachment id: " stored-id ")"))))
          (finally (loop-env/dispose-environment! environment)))))))

(defdescribe
  parked-turn-loop-test
  ;; #419: a draining gateway parks a turn at an iteration boundary, and the next
  ;; gateway continues it after its stored steps.
  (it "parks before the next iteration when the gateway asks"
      (let [environment
            (loop-env/create-environment (helper-router :lmstudio nil) {:db :memory})

            tid
            (persistance/db-store-session-turn! (:db-info environment)
                                                {:parent-session-id (:session-id environment)
                                                 :user-request "start"})

            requests
            (atom [])]

        (try (with-redefs [svar/session-capability
                           (constantly nil)

                           svar/ask-code!
                           (fn [_ opts]
                             (swap! requests conj opts)
                             {:stop-reason :end :content "Done."})]

               (let [result (iteration/iteration-loop
                              environment
                              "start"
                              {:session-turn-id tid :hooks {:park-requested? (constantly true)}})]
                 (expect (= [:parked true] [(:status result) (:park-clean? result)]))
                 (expect (empty? @requests))))
             (finally (loop-env/dispose-environment! environment)))))
  (it "resumes a parked turn through turn! without a second turn row"
      ;; #419 follow-up: a gateway restart resumed every parked turn with a
      ;; session_turn_soul primary key failure, because turn! dropped :resume.
      (let [environment
            (loop-env/create-environment (helper-router :lmstudio nil) {:db :memory})

            tid
            (persistance/db-store-session-turn! (:db-info environment)
                                                {:parent-session-id (:session-id environment)
                                                 :user-request "start"})]

        (try (with-redefs [svar/session-capability
                           (constantly nil)

                           svar/ask-code!
                           (fn [_ _]
                             {:stop-reason :end :content "Done."})]

               (turn/turn! environment
                           [(svar/user "start")]
                           {:session-turn-id tid :resume {:turn-id tid :clean? true}})
               (expect (= [(str tid)]
                          (mapv (comp str :id)
                                (persistance/db-list-session-turns (:db-info environment)
                                                                   (:session-id environment))))))
             (finally (loop-env/dispose-environment! environment)))))
  (doseq [clean? [true false]]
    (it (if clean?
          "tells the model that a clean park continues"
          "tells the model about a forced park")
        (let [environment (loop-env/create-environment (helper-router :lmstudio nil) {:db :memory})
              tid (persistance/db-store-session-turn! (:db-info environment)
                                                      {:parent-session-id (:session-id environment)
                                                       :user-request "start"})
              requests (atom [])]

          (try (with-redefs [svar/session-capability (constantly nil)
                             svar/ask-code! (fn [_ opts]
                                              (swap! requests conj (select-keys opts [:messages]))
                                              {:stop-reason :end :content "Done."})]

                 (let [result (iteration/iteration-loop environment
                                                        "start"
                                                        {:session-turn-id tid
                                                         :resume {:turn-id tid :clean? clean?}})]
                   (expect (not= :parked (:status result)))
                   (let [wire (pr-str (:messages (first @requests)))]
                     (expect (str/includes? wire "continued this turn in a new process"))
                     (expect (= (not clean?) (str/includes? wire "Tool calls of that step"))))))
               (finally (loop-env/dispose-environment! environment)))))))

(defdescribe llm-provider-error-context-test
             ;; Iteration-error-data shape (built by `format-exception`):
             ;;   {:class "..."      — exception class name
             ;;    :message "..."    — ex-message
             ;;    :type ...         — svar's `:type`, copied from ex-data
             ;;    :data {...}       — raw `(ex-data t)` from svar, untouched
             ;;    :context {...}}   — vis loop ctx snapshot
             ;; So predicate / context helpers consume `(:data iter-err)` for any
             ;; svar-side ex-info keys, NOT top-level. Tests reflect that.
             (it "surfaces output-budget copy, usage and hint for :svar.llm/max-tokens-exceeded"
                 (let [ctx (llm-provider-error-context 3
                                                       {:type :svar.llm/max-tokens-exceeded
                                                        :data {:type :svar.llm/max-tokens-exceeded
                                                               :api-usage {:output-tokens 2048
                                                                           :output-tokens-details
                                                                           {:reasoning 1900}}}})]
                   (expect (= :llm-provider/output-budget-exhausted (:type ctx)))
                   (expect (= 1900 (:reasoning-tokens ctx)))
                   (expect (= 2048 (:output-tokens ctx)))
                   (expect (not (str/includes? (:message ctx) "re-sent")))
                   (expect (not (contains? ctx :source-type)))))
             (it "says Svar already re-sent the request with a larger budget"
                 (let [ctx (llm-provider-error-context 3
                                                       {:type :svar.llm/max-tokens-exceeded
                                                        :data {:type :svar.llm/max-tokens-exceeded
                                                               :api-usage {:output-tokens 65536}
                                                               :output-budget-resends 1}})]
                   (expect (= 65536 (:output-tokens ctx)))
                   (expect (nil? (:reasoning-tokens ctx)))
                   (expect (str/includes? (:message ctx) "Svar already re-sent"))))
             (it "carries Svar's re-send count from the exception to the message"
                 (let [e
                       (ex-info "max_tokens hit"
                                {:type :svar.llm/max-tokens-exceeded
                                 :output-budget-resends 1
                                 :api-usage {:output-tokens 65536
                                             :output-tokens-details {:reasoning 65000}}})

                       iter-err
                       (::loop-errors/iteration-error
                         (loop-errors/handle-iteration-exception! e {:iteration 2 :messages []}))]

                   (expect (= 1 (get-in iter-err [:data :output-budget-resends])))))
             (it "treats other incomplete streams as ordinary provider failures"
                 (let [ctx (llm-provider-error-context 2
                                                       {:type :svar.core/stream-incomplete
                                                        :message "Stream incomplete"
                                                        :data {:type :svar.core/stream-incomplete
                                                               :reason "content_filter"}})]
                   (expect (= :llm-provider/call-failed (:type ctx)))
                   (expect (= :svar.core/stream-incomplete (:source-type ctx))))))

(defn- stub-iter
  "Build a synthetic trailer-iters entry for preserved-thinking tests.
   `id` is any unique label for the position; `provider`/`model` control
   how `compatible-preserved-thinking-trailer-iters` filters; the rest
   default to a same-model, replay-eligible canonical thinking block."
  [{:keys [id provider model thinking signature replay?]
    :or {provider :zai-coding-plan model "glm-5.1" replay? true}}]
  [id
   {:assistant-message {:role "assistant"
                        :content [{:type "thinking"
                                   :thinking (or thinking (str "think-" id))
                                   :thinking-signature (or signature (str "sig-" id))}]}
    :llm-provider provider
    :llm-model model
    :preserved-thinking/replay? replay?}])

(defdescribe
  preserved-thinking-replay-test
  (it "returns every compatible assistant message in arrival order"
      ;; Why every message, not just the last: GLM clear_thinking,
      ;; Anthropic HMAC chains, and OpenAI Responses encrypted reasoning
      ;; all require the full assistant chain since the last user turn.
      ;; Returning only the latest step (the pre-fix behaviour) made GLM
      ;; re-derive scratch state each iteration, pinning `cached_tokens`
      ;; across many iterations before the fix.
      (let [target
            {:provider :zai-coding-plan :model "glm-5.1"}

            trailer
            (mapv #(stub-iter {:id %}) [1 2 3])

            compat
            (compatible-preserved-thinking-trailer-iters trailer target)

            replays
            (preserved-thinking-replay-messages compat)]

        (expect (= 3 (count compat)))
        (expect (= 3 (count replays)))
        (expect (= ["think-1" "think-2" "think-3"]
                   (mapv (fn [m]
                           (-> m
                               :content
                               first
                               :thinking))
                         replays)))))
  (it "drops iterations from a different provider/model"
      ;; Cross-provider replay is forbidden: provider-native thinking
      ;; signatures are not portable (z.ai = raw text, Anthropic = HMAC,
      ;; OpenAI Responses = JSON reasoning item). The compatible filter
      ;; must reject mismatches before this fn sees them.
      (let [target
            {:provider :zai-coding-plan :model "glm-5.1"}

            trailer
            [(stub-iter {:id 1}) (stub-iter {:id 2 :provider :anthropic :model "claude-sonnet-4.6"})
             (stub-iter {:id 3})]

            compat
            (compatible-preserved-thinking-trailer-iters trailer target)

            replays
            (preserved-thinking-replay-messages compat)]

        (expect (= 2 (count replays)))
        (expect (= ["think-1" "think-3"]
                   (mapv (fn [m]
                           (-> m
                               :content
                               first
                               :thinking))
                         replays)))))
  (it "replays only iterations explicitly opted in"
      ;; Prior-turn steps opt out and live iterations opt in. Missing ownership is
      ;; not interpreted as consent to replay provider-native state.
      (let [target
            {:provider :zai-coding-plan :model "glm-5.1"}

            missing-flag
            (-> (stub-iter {:id 0})
                second
                (dissoc :preserved-thinking/replay?))

            trailer
            [[0 missing-flag] (stub-iter {:id 1 :replay? false}) (stub-iter {:id 2 :replay? true})]

            compat
            (compatible-preserved-thinking-trailer-iters trailer target)

            replays
            (preserved-thinking-replay-messages compat)]

        (expect (= 1 (count replays)))
        (expect (= ["think-2"]
                   (mapv (fn [m]
                           (-> m
                               :content
                               first
                               :thinking))
                         replays)))))
  (it
    "returns empty when no iteration has an :assistant-message"
    ;; Iterations that errored before the model produced a usable
    ;; assistant turn (e.g. provider HTTP 4xx mid-stream) lack
    ;; `:assistant-message`; the compatible filter drops them so the
    ;; replay never tries to send an empty/partial block.
    (let [target
          {:provider :zai-coding-plan :model "glm-5.1"}

          trailer
          [[1
            {:llm-provider :zai-coding-plan :llm-model "glm-5.1" :preserved-thinking/replay? true}]]

          compat
          (compatible-preserved-thinking-trailer-iters trailer target)

          replays
          (preserved-thinking-replay-messages compat)]

      (expect (zero? (count compat)))
      (expect (zero? (count replays))))))

(defn- stub-tool-iter
  "Trailer entry for conversation-suffix tests: one tool call with its
   result, an assistant message carrying thinking + the tool_use."
  [{:keys [id provider model replay? content attachments]
    :or {provider :lmstudio model "google/gemma-4-12b-qat" replay? true}}]
  [id
   {:assistant-message {:role "assistant"
                        :content (or content
                                     [{:type "thinking"
                                       :thinking (str "think-" id)
                                       :thinking-signature (str "sig-" id)}
                                      {:type "tool_use"
                                       :id (str "tc-" id)
                                       :name "py3"
                                       :input {"query" "lmstudio"}}])}
    :llm-provider provider
    :llm-model model
    :preserved-thinking/replay? replay?
    :attachments attachments
    :tool-calls [{:id (str "tc-" id) :name "py3" :input {"query" "lmstudio"}}]
    :forms-vec [{:scope (str "t1/i" id)
                 :svar/tool-call-id (str "tc-" id)
                 :src "print(json.dumps(inventory))"
                 :stdout "{\"item_count\":2,\"paths\":[\"a.clj\",\"b.clj\"]}"}]}])

(defdescribe
  failed-tool-replay-test
  (it
    "replays a bounded preview of a long failed call without its signed thinking"
    (let [source
          (str "print('" (apply str (repeat 200 "large input ")) "')")

          [pos rec]
          (stub-tool-iter {:id 1})

          failed
          (-> rec
              (assoc-in [:assistant-message :content 1 :input] {"code" source})
              (assoc :tool-calls [{:id "tc-1" :name "py3" :input {"code" source}}]
                     :forms-vec [{:scope "t1/i1"
                                  :svar/tool-call-id "tc-1"
                                  :src source
                                  :error {:message "patch refused — nothing was written"}}]))

          target
          {:provider :lmstudio :model "google/gemma-4-12b-qat"}

          suffix
          (conversation-suffix [[pos failed]] target)

          prior-turn
          (conversation-suffix [[pos (assoc failed :preserved-thinking/replay? false)]] target)]

      (doseq [messages [suffix prior-turn]]
        (let [content (:content (first messages))]
          (expect (= 1 (count messages)))
          (expect (= "user" (:role (first messages))))
          (expect (string? content))
          (expect (str/includes? content "patch refused — nothing was written"))
          (expect (str/includes? content (str "```python\n" (subs source 0 160) "…\n```")))
          (expect (not (str/includes? content source)))))))
  (it
    "retains the successful call and names the failed call beside its error"
    (let [[pos rec]
          (stub-tool-iter {:id 1})

          failed-source
          "print('large failed input')"

          mixed
          (->
            rec
            (assoc :tool-calls [{:id "tc-1" :name "py3" :input {"code" "print('ok')"}}
                                {:id "tc-2" :name "py3" :input {"code" failed-source}}]
                   :forms-vec
                   [{:scope "t1/i1" :svar/tool-call-id "tc-1" :src "print('ok')" :stdout "ok"}
                    {:scope "t1/i1"
                     :svar/tool-call-id "tc-2"
                     :src failed-source
                     :error {:message "Permission denied"}}])
            (assoc-in [:assistant-message :content 1 :input] {"code" "print('ok')"})
            (update-in
              [:assistant-message :content]
              conj
              {:type "tool_use" :id "tc-2" :name "py3" :input {"code" failed-source}}))

          suffix
          (conversation-suffix [[pos mixed]] {:provider :lmstudio :model "google/gemma-4-12b-qat"})

          content
          (:content (first suffix))]

      (expect (= 1 (count suffix)))
      (expect (str/includes? content "```python\nprint('ok')\n```\nok"))
      (expect (str/includes?
                content
                (str "```python\n" failed-source "\n```\n✗ error: Permission denied")))))
  (it
    "shows the failed call beside its error so the model does not repeat it"
    ;; Real GPT runs repeated a failed Council read 4 to 8 times: the replay showed
    ;; the error without the call that caused it.
    (let
      [[pos rec]
       (stub-tool-iter {:id 1})

       source
       "print(await council.read(thread_id=reply_entry_id))"

       error-message
       "Council entry_id=2 is a reply in thread_id=1. Use thread_id=1 to read or continue this thread."

       failed
       (assoc rec
         :tool-calls [{:id "tc-1" :name "py3" :input {"code" source}}]
         :forms-vec [{:scope "t1/i4"
                      :svar/tool-call-id "tc-1"
                      :src source
                      :error {:message error-message
                              :data {:phase :python/host :line 1 :column 7}}}])

       suffix
       (conversation-suffix [[pos failed]] {:provider :lmstudio :model "google/gemma-4-12b-qat"})]

      (expect (= 1 (count suffix)))
      (expect (str/includes? (:content (first suffix))
                             (str "```python\n" source "\n```\n✗ host error: " error-message)))))
  (it "keeps the first lines and the failing line of a long failed block"
      (let [[pos rec]
            (stub-tool-iter {:id 1})

            lines
            (mapv #(str "step_" % "()") (range 1 13))

            source
            (str/join "\n" lines)

            failed
            (assoc rec
              :tool-calls [{:id "tc-1" :name "py3" :input {"code" source}}]
              :forms-vec [{:scope "t1/i2"
                           :svar/tool-call-id "tc-1"
                           :src source
                           :error {:message "step 10 failed"
                                   :data {:phase :python/host :line 10}}}])

            content
            (:content (first (conversation-suffix [[pos failed]]
                                                  {:provider :lmstudio
                                                   :model "google/gemma-4-12b-qat"})))]

        (expect (str/includes? content
                               (str "```python\n" (str/join "\n" (subvec lines 0 6))
                                    "\n# … 3 lines not shown\nstep_10()\n# … 2 lines not shown\n```"
                                    "\n✗ host error: step 10 failed"))))))

(defdescribe conversation-suffix-mismatch-test
             ;; The session-c4b630c7 regression: the health gate demoted lmstudio so the
             ;; SELECTED model (target) was anthropic/opus while the ACTUAL server was
             ;; lmstudio/gemma. The old suffix dropped the whole [assistant, tool_result]
             ;; pair on that mismatch — the model never saw its own grep result and
             ;; re-issued the identical call every iteration.
             (it "replays [assistant sans thinking, tool_result] on provider/model mismatch"
                 (let [target
                       {:provider :anthropic-coding-plan :model "claude-opus-4-8"}

                       suffix
                       (conversation-suffix [(stub-tool-iter {:id 1})] target)]

                   (expect (= 2 (count suffix)))
                   (let [[assistant results]
                         suffix

                         types
                         (mapv :type (:content assistant))]

                     (expect (= "assistant" (:role assistant)))
                     ;; thinking stripped, tool_use kept — the tool_result stays answerable
                     (expect (= ["tool_use"] types))
                     (expect (= "user" (:role results)))
                     (expect (= "tc-1"
                                (-> results
                                    :content
                                    first
                                    :tool_use_id)))
                     (expect (string? (-> results
                                          :content
                                          first
                                          :content)))
                     (expect (str/includes? (-> results
                                                :content
                                                first
                                                :content)
                                            "item_count")))))
             (it "replays thinking verbatim when provider+model match the target"
                 (let [target
                       {:provider :lmstudio :model "google/gemma-4-12b-qat"}

                       suffix
                       (conversation-suffix [(stub-tool-iter {:id 1})] target)]

                   (expect (= 2 (count suffix)))
                   (expect (= ["thinking" "tool_use"] (mapv :type (:content (first suffix)))))))
             (it "degrades to a plain-text results message when only thinking remains"
                 ;; No tool_use survives the strip → a tool_result would be orphaned
                 ;; (wire error on Anthropic), so the outputs ride as plain text.
                 (let [target
                       {:provider :anthropic-coding-plan :model "claude-opus-4-8"}

                       entry
                       (stub-tool-iter {:id 1
                                        :content [{:type "thinking"
                                                   :thinking "only-thinking"
                                                   :thinking-signature "sig"}]})

                       suffix
                       (conversation-suffix [entry] target)]

                   (expect (= 1 (count suffix)))
                   (let [[results] suffix]
                     (expect (= "user" (:role results)))
                     (expect (string? (:content results)))
                     (expect (str/includes? (:content results) "item_count")))))
             (it "replays a prior-turn step's call and output, never its reasoning"
                 ;; Even on the provider and model that produced it, a prior-turn step gets no
                 ;; provider-native replay. Each tool_use still has its tool_result.
                 (let [target
                       {:provider :lmstudio :model "google/gemma-4-12b-qat"}

                       suffix
                       (conversation-suffix [(stub-tool-iter {:id 1 :replay? false})] target)]

                   (expect (= ["assistant" "user"] (mapv :role suffix)))
                   (expect (= ["tool_use"] (mapv :type (:content (first suffix)))))
                   (expect (= ["tc-1"] (mapv :tool_use_id (:content (second suffix)))))
                   (expect (str/includes? (-> suffix
                                              second
                                              :content
                                              first
                                              :content)
                                          "item_count")))))

(defdescribe
  cancellation-continuity-provider-messages-test
  (it
    "sends the cancelled request, its settled call and output, then the cancellation notice"
    (with-history-fixture [{:id "t1" :status :cancelled :position 1 :user-request "inspect and fix"}
                           {:id "t2" :status :running :position 2 :user-request "continue"}]
                          {"t1" [{:id "i1"
                                  :status :done
                                  :position 1
                                  :provider :anthropic-coding-plan
                                  :model "claude-opus-4-8"
                                  :forms [{:scope "t1/i1/f1"
                                           :src "print(json.dumps(inventory))"
                                           :stdout "{\"item_count\":2}"
                                           :svar/tool-call-id "toolu_9"}]}]}
                          (fn []
                            (let [opening
                                  ["t2/request"
                                   {:turn/boundary :request
                                    :turn/position 2
                                    :turn/current? true
                                    :turn/messages (prompt/assemble-initial-messages
                                                     {:turn-context "session[\"turn\"] = 2"
                                                      :initial-user-content "continue"})}]

                                  [request call results notice current :as messages]
                                  (transcript/conversation-messages
                                    {:messages [] :resumed? false}
                                    (conj (prior-trailer "t2" 2 []) opening)
                                    {:provider :anthropic-coding-plan :model "claude-opus-4-8"}
                                    {})

                                  tool-use
                                  (last (:content call))]

                              (expect (= ["user" "assistant" "user" "user" "user"]
                                         (mapv :role messages)))
                              (expect (str/includes? (:content request) "inspect and fix"))
                              ;; The code that produced the output rides with it as the call it answers,
                              ;; so the model never reads output it cannot attribute and runs it again.
                              (expect (= {"code" "print(json.dumps(inventory))"} (:input tool-use)))
                              (expect (str/includes? (pr-str (:content results)) (:id tool-use)))
                              (expect (str/includes? (pr-str (:content results)) "item_count"))
                              (expect (str/starts-with? (:content notice) "<turn_cancelled>"))
                              (expect (str/includes? (:content current) "continue")))))))

;; 1x1 red PNG — REAL pixels. Every image block the loop emits is decoded at
  ;; SEND time, so a placeholder payload is (correctly) refused and never reaches
  ;; a provider.
(def ^:private replay-png-b64
  "iVBORw0KGgoAAAANSUhEUgAAAAEAAAABCAYAAAAfFcSJAAAADUlEQVR42mP8z8BQDwAEhQGAhKmMIQAAAABJRU5ErkJggg==")

(defdescribe
  conversation-suffix-image-replay-test
  ;; Generated figures (matplotlib plt.show()) an iteration's tool call
  ;; produced are persisted as :attachments and replayed to the model as
  ;; their OWN vision user message AFTER the <results> — but ONLY when the
  ;; target model advertises :vision.
  (let [att {:tool-call-id "tc-1"
             :media-type "image/png"
             :base64 replay-png-b64
             :filename "plot.png"
             :size 67}]
    (it "appends a vision user message with the image AFTER results"
        (let [target {:provider :anthropic-coding-plan :model "claude-opus-4-8"}
              suffix (conversation-suffix [(stub-tool-iter {:id 1 :attachments [att]})] target)]

          ;; [assistant-replay, <results>, image-user] — image is LAST so it
          ;; never sits between a tool_use and its tool_result.
          (expect (= 3 (count suffix)))
          (let [img (last suffix)]
            (expect (= "user" (:role img)))
            (expect (= ["image_url"] (mapv :type (:content img))))
            (expect (= (str "data:image/png;base64," replay-png-b64)
                       (-> img
                           :content
                           first
                           :image_url
                           :url))))))
    (it "omits the image entirely for a text-only (non-vision) target"
        (let [target {:provider :zai-coding-plan :model "glm-5-turbo"}
              suffix (conversation-suffix [(stub-tool-iter {:id 1 :attachments [att]})] target)]

          ;; back to the plain [assistant, results] pair, no image block
          (expect (= 2 (count suffix)))
          (expect (not-any? (fn [m]
                              (and (vector? (:content m))
                                   (some #(= "image_url" (:type %)) (:content m))))
                            suffix))))
    (it "skips a non-image attach artifact — a csv never rides as an image block"
        (let [target {:provider :anthropic-coding-plan :model "claude-opus-4-8"}
              csv {:tool-call-id "tc-2"
                   :media-type "text/csv"
                   :base64 "YSxi"
                   :filename "data.csv"
                   :size 3
                   :kind "file"}
              suffix (conversation-suffix [(stub-tool-iter {:id 1 :attachments [att csv]})] target)
              img (last suffix)]

          ;; the image still replays, but ONLY it — the csv artifact is
          ;; DB/display-only, never a broken data:text/csv image block.
          (expect (= 3 (count suffix)))
          (expect (= "user" (:role img)))
          (expect (= ["image_url"] (mapv :type (:content img))))
          (expect (= (str "data:image/png;base64," replay-png-b64)
                     (-> img
                         :content
                         first
                         :image_url
                         :url)))))
    (it
      "rasterizes an SVG figure to PNG on the way out"
      ;; No wire reads markup, so the vector is converted at SEND time — the
      ;; stored attachment stays SVG and is re-judged on every later turn.
      (let
        [target {:provider :anthropic-coding-plan :model "claude-opus-4-8"}
         svg
         {:tool-call-id "tc-3"
          :media-type "image/svg+xml"
          :base64
          (.encodeToString
            (java.util.Base64/getEncoder)
            (.getBytes
              "<svg xmlns=\"http://www.w3.org/2000/svg\" width=\"16\" height=\"16\"><rect width=\"16\" height=\"16\" fill=\"#333\"/></svg>"
              "UTF-8"))
          :filename "fig.svg"
          :kind "image"}
         suffix (conversation-suffix [(stub-tool-iter {:id 1 :attachments [svg]})] target)]

        (expect (= 3 (count suffix)))
        (expect (str/starts-with? (get-in (last suffix) [:content 0 :image_url :url])
                                  "data:image/png;base64,"))))
    (it "skips what cannot become a picture at all"
        ;; The session killer: an attachment that merely SAYS `image/…` used to
        ;; satisfy a coarse media-type test, so unrenderable markup, a corrupt
        ;; raster or an unverifiable blank type rode as an image block and the
        ;; provider answered 400 on EVERY later turn, because attachments replay
        ;; — the session never recovered. Now the bytes must decode here.
        (let [target {:provider :anthropic-coding-plan :model "claude-opus-4-8"}
              broken-svg {:tool-call-id "tc-3"
                          :media-type "image/svg+xml"
                          :base64 (.encodeToString (java.util.Base64/getEncoder)
                                                   (.getBytes "not an image at all" "UTF-8"))
                          :filename "fig.svg"
                          :kind "image"}
              ;; a perfect PNG signature + IHDR over an unreadable stream
              corrupt (assoc broken-svg
                        :media-type "image/png"
                        :filename "dot.png"
                        :base64 (.encodeToString
                                  (java.util.Base64/getEncoder)
                                  (byte-array (concat (take 33
                                                            (.decode (java.util.Base64/getDecoder)
                                                                     ^String replay-png-b64))
                                                      (repeat 24 0)))))
              blank (assoc broken-svg
                      :media-type ""
                      :filename "fig")
              only-bad (conversation-suffix [(stub-tool-iter
                                               {:id 1 :attachments [broken-svg corrupt blank]})]
                                            target)
              mixed (conversation-suffix [(stub-tool-iter {:id 1 :attachments [corrupt att]})]
                                         target)]

          ;; nothing replayable left → no vision message at all
          (expect (= 2 (count only-bad)))
          (expect (not-any? (fn [m]
                              (and (vector? (:content m))
                                   (some #(= "image_url" (:type %)) (:content m))))
                            only-bad))
          ;; the good PNG beside it still rides, alone
          (expect (= 3 (count mixed)))
          (expect (= [(str "data:image/png;base64," replay-png-b64)]
                     (mapv #(get-in % [:image_url :url]) (:content (last mixed)))))))
    (it "drops the image when fold_session collapsed the iteration"
        ;; The invariant: a figure's vision visibility TRACKS its iteration's
        ;; textual visibility. Once fold_session collapses the step, its image
        ;; bytes leave the wire with it and are never re-billed.
        (let [target {:provider :anthropic-coding-plan :model "claude-opus-4-8"}
              [pos rec] (stub-tool-iter {:id 1 :attachments [att]})
              suffix (conversation-suffix [[pos (assoc rec :collapsed? true)]] target)]

          (expect (not-any? (fn [m]
                              (and (vector? (:content m))
                                   (some #(= "image_url" (:type %)) (:content m))))
                            suffix))))
    (it "drops a folded prior-turn step's image"
        ;; A prior-turn step (:preserved-thinking/replay? false) folds like a live
        ;; step: its image bytes leave the wire with it.
        (let [target {:provider :anthropic-coding-plan :model "claude-opus-4-8"}
              [pos rec] (stub-tool-iter {:id 1 :replay? false :attachments [att]})
              suffix (conversation-suffix [[pos (assoc rec :collapsed? true)]] target)]

          (expect (not-any? (fn [m]
                              (and (vector? (:content m))
                                   (some #(= "image_url" (:type %)) (:content m))))
                            suffix))))
    (it "rides a NON-folded prior-turn step's image to a vision target after its result"
        (let [target {:provider :anthropic-coding-plan :model "claude-opus-4-8"}
              suffix (conversation-suffix [(stub-tool-iter
                                             {:id 1 :replay? false :attachments [att]})]
                                          target)]

          (expect (= ["assistant" "user" "user"] (mapv :role suffix)))
          (expect (= ["image_url"] (mapv :type (:content (last suffix)))))))))

(defdescribe
  target-vision-is-provider-scoped-test
  "Whether the target can SEE is a question about this provider's serving of the
   model, not about the model's name."
  ;; Regression: the gate asked svar for name-only metadata, so it read a curated
  ;; table plus a regex over the name. On a real fleet that mislabels one model in
  ;; four: every namespaced OpenRouter slug, Copilot's proxied upstreams, mistral's
  ;; whole line and `o3` were called blind and lost their pixels, while
  ;; `gpt-4o-search-preview` — text-only upstream — was handed image blocks and 400'd
  ;; on every replay of that attachment.
  (let [att {:tool-call-id "tc-1"
             :media-type "image/png"
             :base64 replay-png-b64
             :filename "plot.png"
             :size 67}]
    (it "believes the catalog over the model name, in both directions"
        ;; Sighted upstream, name says nothing.
        (expect (target-supports-vision? {:provider :openrouter
                                          :model "qwen/qwen2.5-vl-72b-instruct"}))
        (expect (target-supports-vision? {:provider :mistral :model "mistral-medium-latest"}))
        ;; Text-only upstream behind a name that matches the gpt-4o vision pattern.
        (expect (not (target-supports-vision? {:provider :openrouter
                                               :model "openai/gpt-4o-search-preview"})))
        ;; Unchanged: a coding-plan text model stays blind.
        (expect (not (target-supports-vision? {:provider :zai-coding-plan :model "glm-5-turbo"}))))
    (it "reads a provider the curated table never mentions"
        ;; models.dev carries `opencode-go`; svar's own KNOWN_PROVIDERS does not, and
        ;; the name heuristic has no idea what `mimo-v2.5` is.
        (expect (target-supports-vision? {:provider :opencode-go :model "mimo-v2.5"}))
        (expect (not (target-supports-vision? {:provider :opencode-go
                                               :model "deepseek-v4-flash"}))))
    (it "lets config speak for a model no catalog carries"
        ;; The escape hatch for local runtimes: nothing else can know a local
        ;; llava reads images.
        (expect (target-supports-vision?
                  {:provider :ollama :model "llava:13b" :capabilities #{:chat :vision}}))
        (expect (not (target-supports-vision? {:provider :ollama :model "llava:13b"}))))
    (it "answers nothing for a target with no provider but keeps the name's word"
        (expect (target-supports-vision? {:model "claude-opus-4-8"}))
        (expect (not (target-supports-vision? {:model "glm-5-turbo"}))))
    (it "replays PIXELS to a catalog-sighted target instead of paying for a description"
        (let [asked (atom 0)
              describer (fn [images]
                          (swap! asked inc)
                          (mapv (fn [_]
                                  {:text "a plot" :model "seer-1"})
                                images))
              suffix (conversation-suffix [(stub-tool-iter {:id 1 :attachments [att]})]
                                          {:provider :opencode-go :model "mimo-v2.5"}
                                          {:describe-images describer})]

          (expect (= 3 (count suffix)))
          (expect (= ["image_url"] (mapv :type (:content (last suffix)))))
          (expect (zero? @asked))))))

(defdescribe target-vision-follows-the-live-router-test
             "The gate's verdict rides the LIVE router, so a provider-level veto reaches it."
             ;; Regression: a real gateway proxies models models.dev lists as multimodal, but
             ;; its own request schema has no image content part — six of the fleet's models
             ;; answered an attached screenshot with HTTP 400 `unknown variant image_url,
             ;; expected text`. Trusting the catalog alone would have sent pixels into that
             ;; 400 on every turn that carried an image.
             (let [router-for
                   (fn [veto?]
                     (svar/make-router [(cond-> {:id :openrouter
                                                 :api-key "k"
                                                 :models [{:name "qwen/qwen2.5-vl-72b-instruct"}]}
                                          veto?
                                          (assoc :image-input? false))]))

                   target-for
                   (fn [veto?]
                     ((deref #'transcript/replay-context)
                       (svar/resolve-effective-model (router-for veto?) {})))]

               (it "carries the router's capabilities into the replay target"
                   (expect (contains? (:capabilities (target-for false)) :vision))
                   (expect (not (contains? (:capabilities (target-for true)) :vision))))
               (it "sends pixels only while the provider's wire accepts them"
                   (expect (target-supports-vision? (target-for false)))
                   (expect (not (target-supports-vision? (target-for true)))))))

(defn- with-throwaway-vision-store
  "Run `f` against a `~/.vis` of this test's own. What the gate learns about image support
   is PERSISTED, and the machine running the suite has a real memory to keep out of."
  [f]
  (let [dir (java.io.File. (System/getProperty "java.io.tmpdir")
                           (str "vis-vision-gate-" (System/nanoTime)))]
    (.mkdirs dir)
    (try (with-redefs [config/config-dir (constantly (.getPath dir))
                       config/state-path (constantly (str (.getPath dir) "/state.yml"))]

           (f))
         (finally (vision-describe/clear-image-blind!)))))

;; Regression: the wire's own answer died with the request. A gateway that refuses
  ;; image content parts (HTTP 400 `unknown variant image_url, expected text`) was asked
  ;; again on the very next turn, because every later decision re-read the catalog —
  ;; which describes the MODEL and knows nothing about the endpoint in front of it.
(defdescribe
  image-blind-learning-reaches-the-gate-test
  "What a failed request taught outranks every capability table, for this process and
   for the ones after it."
  (it "stops sending pixels to a provider whose wire refused them"
      (with-throwaway-vision-store
        (fn []
          (expect (target-supports-vision? {:provider :opencode-go :model "mimo-v2.5"}))
          (vision-describe/remember-image-blind! :opencode-go)
          (expect (not (target-supports-vision? {:provider :opencode-go :model "mimo-v2.5"})))
          ;; Only that provider: the rest of the fleet keeps its eyes.
          (expect (target-supports-vision? {:provider :openrouter
                                            :model "qwen/qwen2.5-vl-72b-instruct"})))))
  (it "learns from the turn's own failure, not only from the describer's"
      (with-throwaway-vision-store
        (fn []
          (loop-errors/handle-iteration-exception!
            (ex-info "All providers exhausted"
                     {:type :svar.llm/all-providers-exhausted
                      :attempts [{:provider "opencode-go"
                                  :model "mimo-v2.5"
                                  :status 400
                                  :error (str "Error from provider (Console Go): unknown variant "
                                              "`image_url`, expected `text`")}
                                 {:provider "anthropic"
                                  :model "claude-opus-4-8"
                                  :status 429
                                  :error "rate limited"}]})
            {:iteration 1 :messages [] :routing {} :reasoning-level nil})
          (expect (vision-describe/image-blind-provider? :opencode-go))
          ;; A provider that merely ran out of quota keeps its eyes.
          (expect (not (vision-describe/image-blind-provider? :anthropic))))))
  (it "teaches nothing when the turn failed for an ordinary reason"
      (with-throwaway-vision-store
        (fn []
          (loop-errors/handle-iteration-exception!
            (ex-info
              "Exceptional status code: 400"
              {:status 400 :provider-id :opencode-go :body "messages: at least one required"})
            {:iteration 1 :messages [] :routing {} :reasoning-level nil})
          (expect (not (vision-describe/image-blind-provider? :opencode-go))))))
  ;; The costly over-generalization in the other direction: one small model that
  ;; cannot read pixels used to cost its whole provider every pair of eyes it had,
  ;; because the refusal was charged to the endpoint that carried it.
  (it "keeps the provider's OTHER models when only one refused pixels"
      (with-throwaway-vision-store
        (fn []
          (expect (target-supports-vision? {:provider :opencode-go :model "mimo-v2.5"}))
          (expect (target-supports-vision? {:provider :opencode-go :model "qwen3.7-plus"}))
          (loop-errors/handle-iteration-exception!
            (ex-info "Exceptional status code: 400"
                     {:status 400
                      :provider-id :opencode-go
                      :model "mimo-v2.5"
                      :body "The model mimo-v2.5 does not support image input"})
            {:iteration 1 :messages [] :routing {} :reasoning-level nil})
          (expect (not (target-supports-vision? {:provider :opencode-go :model "mimo-v2.5"})))
          (expect (target-supports-vision? {:provider :opencode-go :model "qwen3.7-plus"}))
          (expect (not (vision-describe/image-blind-provider? :opencode-go)))
          (expect (vision-describe/image-blind-model? "mimo-v2.5")))))
  ;; A restart used to be amnesia: the gate re-read the catalog, sent pixels into the
  ;; same 400, and the user paid the discovery again on the first image of the session.
  (it "still knows, in the next process, what this one learned"
      (with-throwaway-vision-store
        (fn []
          (vision-describe/remember-image-blind! :opencode-go)
          (vision-describe/clear-image-blind!)
          (expect (not (target-supports-vision? {:provider :opencode-go :model "mimo-v2.5"})))))))

(defdescribe
  conversation-suffix-blind-description-test
  "A target with NO vision used to lose every generated figure outright: the image
   was skipped and the model was told to open the file with PIL, which answers pixel
   size and never meaning. With a sighted model anywhere in the fleet, the same
   newest-first plan now replays each figure as that model's REPORT — text the blind
   model can actually read — while the pixels themselves stay off its wire."
  (let [att
        {:tool-call-id "tc-1"
         :media-type "image/png"
         :base64 replay-png-b64
         :filename "plot.png"
         :size 67}

        blind-target
        {:provider :zai-coding-plan :model "glm-5-turbo"}

        seeing-target
        {:provider :anthropic-coding-plan :model "claude-opus-4-8"}

        describer
        (fn [images]
          (mapv (fn [img]
                  {:text (str "a plot of " (:filename img)) :model "seer-1"})
                images))

        suffix-for
        (fn [target opts]
          (conversation-suffix [(stub-tool-iter {:id 1 :attachments [att]})] target opts))]

    (it "replays the figure as text for a blind target"
        (let [suffix
              (suffix-for blind-target {:describe-images describer})

              note
              (last suffix)]

          (expect (= 3 (count suffix)))
          (expect (= "user" (:role note)))
          ;; TEXT, not pixels: a blind wire never sees an image block.
          (expect (string? (:content note)))
          (expect (str/includes? (:content note) "a plot of plot.png"))
          (expect (str/includes? (:content note) "plot.png"))
          (expect (str/includes? (:content note) "seer-1"))
          (expect (str/includes? (:content note) "second-hand"))
          (expect (not (str/includes? (pr-str suffix) "image_url")))))
    (it "never describes for a target that can SEE"
        (let [called
              (atom 0)

              suffix
              (suffix-for seeing-target
                          {:describe-images (fn [images]
                                              (swap! called inc)
                                              (describer images))})]

          (expect (zero? @called))
          (expect (= 3 (count suffix)))
          (expect (= ["image_url"] (mapv :type (:content (last suffix)))))))
    (it "degrades to today's behaviour when the describer answers nothing"
        ;; Toggle off, blind fleet, refused ask, deadline — all arrive here as nil.
        (let [suffix (suffix-for blind-target
                                 {:describe-images (fn [_]
                                                     nil)})]
          (expect (= 2 (count suffix)))))
    ;; Regression: the describer ran per ITERATION, so a turn that produced a figure
    ;; in each of three steps paid three SERIAL round trips — and three separate
    ;; hard deadlines — inside request assembly, with the user waiting on all of it.
    (it "describes the WHOLE trailer in one pass"
        (let [passes
              (atom [])

              trailer
              (mapv (fn [i]
                      (stub-tool-iter {:id (inc i)
                                       :attachments [(assoc att
                                                       :filename (str "plot-" i ".png")
                                                       :tool-call-id (str "tc-" (inc i)))]}))
                    (range 3))

              suffix
              (conversation-suffix trailer
                                   blind-target
                                   {:describe-images (fn [images]
                                                       (swap! passes conj (mapv :filename images))
                                                       (describer images))})

              reports
              (filter #(str/includes? (str (:content %)) "a plot of") suffix)]

          (expect (= 1 (count @passes)))
          (expect (= #{"plot-0.png" "plot-1.png" "plot-2.png"} (set (first @passes))))
          ;; Each iteration still gets ITS figure's report, in its own place.
          (expect (= 3 (count reports)))))
    (it "describes only the images the replay budget kept"
        (let [seen
              (atom [])

              suffix
              (suffix-for blind-target
                          {:describe-images (fn [images]
                                              (swap! seen into (map :filename images))
                                              (describer images))})]

          (expect (= ["plot.png"] @seen))
          (expect (= 3 (count suffix)))))))

(defdescribe
  conversation-suffix-real-describer-test
  "The replay seam wired to the REAL side-channel (only the provider call stubbed),
   so the loop's own plumbing — toggle, capability routing, cache, message shape —
   is exercised, not a hand-rolled stand-in."
  (let [att
        {:tool-call-id "tc-1"
         :media-type "image/png"
         :base64 replay-png-b64
         :filename "plot.png"
         :size 67}

        seeing-router
        (svar/make-router [{:id :seeing
                            :api-key "k"
                            :base-url "http://seeing.invalid"
                            :api-style :openai
                            :models [{:name "seer" :capabilities #{:chat :vision}}]}])]

    (it "replays a figure a blind model cannot see as that fleet's report"
        (vision-describe/clear-cache!)
        (let [suffix
              (with-redefs-fn {#'svar/ask! (fn [_ _]
                                             {:result {:description "a red pixel on white"}})}
                #(conversation-suffix [(stub-tool-iter {:id 1 :attachments [att]})]
                                      {:provider :zai-coding-plan :model "glm-5-turbo"}
                                      {:describe-images ((deref #'transcript/replay-image-describer)
                                                          {:router seeing-router}
                                                          "why is the plot empty?"
                                                          :seeing)}))

              note
              (last suffix)]

          (expect (= 3 (count suffix)))
          (expect (string? (:content note)))
          (expect (str/includes? (:content note) "a red pixel on white"))
          (expect (str/includes? (:content note) "seer"))
          (expect (not (str/includes? (pr-str suffix) "image_url")))))
    ;; Session a2fe5dda: a proactive fold re-rendered the trailer without the
    ;; descriptions this request had just waited for, so the blind model saw none.
    (it "keeps the descriptions through a proactive fold, asking for none of its own"
        (vision-describe/clear-cache!)
        (let [calls
              (atom 0)

              target
              {:provider :zai-coding-plan :model "glm-5-turbo"}

              base
              [{:role "user" :content "CURRENT REQUEST"}]

              trailer
              [(stub-tool-iter {:id 1})
               (assoc-in (stub-tool-iter {:id 2})
                 [1 :forms-vec 0 :stdout]
                 (str "TOOL PAYLOAD " (apply str (repeat 10000 "old work "))))
               (stub-tool-iter {:id 3 :attachments [(assoc att :tool-call-id "tc-3")]})]

              options
              {:describe-images ((deref #'transcript/replay-image-describer)
                                  {:router seeing-router}
                                  "why is the plot empty?"
                                  :seeing)}

              projection
              (with-redefs-fn {#'svar/ask! (fn [_ _]
                                             (swap! calls inc)
                                             {:result {:description "a red pixel on white"}})}
                #(#'iteration/pre-request-context-projection
                   {:request-messages (into base (conversation-suffix trailer target options))
                    :base-messages base
                    :trailer-iters trailer
                    :summaries []
                    :replay-target target
                    :model "gpt-4o"
                    :budget-tokens 1500
                    :conversation-options (transcript/recall-options options)}))

              text
              (str (:messages projection))]

          (expect (= :proactive-fold (:projection-kind projection)))
          (expect (not (str/includes? text "TOOL PAYLOAD")))
          (expect (str/includes? text "a red pixel on white"))
          (expect (= 1 @calls))))))

(defdescribe
  replay-image-describer-test
  "The describer is resolved from the SESSION's own fleet, so a session with nothing
   that can see never pays for the attempt."
  (let [describer #(deref #'transcript/replay-image-describer)]
    (it "is nil when no configured model has vision"
        (let [router (svar/make-router [{:id :blind
                                         :api-key "k"
                                         :base-url "http://blind.invalid"
                                         :api-style :openai
                                         :models [{:name "cheap-blind" :capabilities #{:chat}}]}])]
          (expect (nil? ((describer) {:router router} "ctx" :blind)))))
    (it "is a fn when the fleet has a seeing model"
        (let [router (svar/make-router [{:id :seeing
                                         :api-key "k"
                                         :base-url "http://seeing.invalid"
                                         :api-style :openai
                                         :models [{:name "seer" :capabilities #{:chat :vision}}]}])]
          (expect (fn? ((describer) {:router router} "ctx" :seeing)))))
    (it "is nil while the vision_fallback_describe toggle is off"
        (let [router (svar/make-router [{:id :seeing
                                         :api-key "k"
                                         :base-url "http://seeing.invalid"
                                         :api-style :openai
                                         :models [{:name "seer" :capabilities #{:chat :vision}}]}])]
          (toggles/set-value! "vision_fallback_describe" false)
          (try (expect (nil? ((describer) {:router router} "ctx" :seeing)))
               (finally (toggles/reset-to-default! "vision_fallback_describe")))))))

(defdescribe
  conversation-suffix-image-budget-test
  "An image is never REFERENCED by a later request, it is re-uploaded in full on
   every one of them — so an unbudgeted trailer eventually exceeds the provider's
   request limit and then EVERY turn fails, text-only ones included. Newest
   images ride; the rest are NAMED, with the id that brings them back."
  (let [target
        {:provider :anthropic-coding-plan :model "claude-opus-4-8"}

        att
        (fn [id]
          {:id (str "att-" id)
           :tool-call-id (str "tc-" id)
           :media-type "image/png"
           :base64 replay-png-b64
           :filename (str "plot-" id ".png")
           :size 67})

        trailer
        (fn []
          (mapv (fn [id]
                  (stub-tool-iter {:id id :attachments [(att id)]}))
                [1 2 3]))

        image-msgs
        (fn [suffix]
          (filterv #(and (vector? (:content %))
                         (some (fn [b]
                                 (= "image_url" (:type b)))
                               (:content %)))
            suffix))

        notes
        (fn [suffix]
          (filterv #(re-find #"show_attachment" (str (:content %))) suffix))]

    (it "replays every image when the budget is not under pressure"
        (let [suffix (conversation-suffix (trailer) target)]
          (expect (= 3 (count (image-msgs suffix))))
          (expect (empty? (notes suffix)))))
    (it "keeps the NEWEST image and names the older ones once the COUNT budget is spent"
        (with-redefs-fn {#'transcript/max-replay-images 1}
          (fn []
            (let [suffix
                  (conversation-suffix (trailer) target)

                  dropped
                  (str/join " " (map (comp str :content) (notes suffix)))]

              (expect (= 1 (count (image-msgs suffix))))
              (expect (= 2 (count (notes suffix))))
              ;; the freshest figure is the one the model is reasoning about
              (expect (= ["image_url"] (mapv :type (:content (last suffix)))))
              (expect (str/includes? dropped "att-1"))
              (expect (str/includes? dropped "att-2"))
              (expect (not (str/includes? dropped "att-3")))))))
    (it "never starves the model: the newest image rides even alone over the BYTE budget"
        (with-redefs-fn {#'transcript/max-replay-image-bytes 1}
          (fn []
            (let [suffix (conversation-suffix (trailer) target)]
              (expect (= 1 (count (image-msgs suffix))))
              (expect (= 2 (count (notes suffix))))))))
    (it "spends nothing on a text-only target — no images, and no notes about them"
        (with-redefs-fn {#'transcript/max-replay-images 1}
          (fn []
            (let [suffix (conversation-suffix (trailer)
                                              {:provider :zai-coding-plan :model "glm-5-turbo"})]
              (expect (empty? (image-msgs suffix)))
              (expect (empty? (notes suffix)))))))
    (it "keeps an audience \"user\" artifact out of the budget and off the wire entirely"
        (let [suffix (conversation-suffix
                       [(stub-tool-iter {:id 1 :attachments [(assoc (att 1) :audience "user")]})]
                       target)]
          ;; stored + displayed, but never an image block and never a budget note:
          ;; the caller already decided the model does not need these pixels.
          (expect (= 2 (count suffix)))
          (expect (empty? (image-msgs suffix)))
          (expect (empty? (notes suffix)))))))

;; #216: empty provider responses need an honest diagnostic in live and durable history.
(defdescribe
  empty-provider-response-diagnostic-test
  (it
    "keeps reasoning and usage while explaining why no tool or answer was produced"
    (doseq [reply [{:stop-reason :end}
                   {:stop-reason :end :content "  " :reasoning "Reasoning without an answer."}]]
      (let [env (loop-env/create-environment (svar/make-router [{:id :fixture
                                                                 :api-key "test"
                                                                 :base-url "http://127.0.0.1:1/v1"
                                                                 :models [{:name "model"}]}])
                                             {:db :memory})
            requests (atom 0)
            chunks (atom [])
            diagnostic
            "Provider returned no executable tool call or answer text; nothing was executed."]

        (try
          (with-redefs [svar/session-capability (constantly nil)
                        svar/ask-code!
                        (fn [_ _]
                          (case (swap! requests inc)
                            1
                            (assoc reply :api-usage {:input-tokens 10 :output-tokens 221})

                            2
                            {:stop-reason :end :content "A useful answer."}

                            (throw (AssertionError. "Unexpected empty-response continuation"))))]

            (let [result (turn/run-turn! env
                                         "Answer the question"
                                         {:hooks {:on-chunk #(swap! chunks conj %)}})
                  rows (persistance/db-list-session-turn-iterations (:db-info env)
                                                                    (:session-turn-id result))
                  empty-row (first rows)
                  final-row (second rows)]

              (expect (= 2 @requests))
              (expect (= diagnostic (:assistant-prose empty-row)))
              (expect (= diagnostic (:assistant-prose (first (:trace result)))))
              (expect (= [diagnostic]
                         (mapv :text (filter #(= :assistant-prose (:phase %)) @chunks))))
              (expect (empty? (:forms empty-row)))
              (expect (= 221 (:output-tokens empty-row)))
              (expect (= (:reasoning reply) (not-empty (:thinking empty-row))))
              (expect (str/blank? (:assistant-prose final-row)))
              (expect (= "A useful answer." (get-in result [:answer :answer])))))
          (finally (loop-env/dispose-environment! env)))))))

(defdescribe
  trace-usage-test
  (it "gives each trace entry the tokens of its provider call"
      (let [env (loop-env/create-environment (svar/make-router [{:id :fixture
                                                                 :api-key "test"
                                                                 :base-url "http://127.0.0.1:1/v1"
                                                                 :models [{:name "model"}]}])
                                             {:db :memory})]
        (try (with-redefs [svar/session-capability (constantly nil)
                           svar/ask-code! (fn [_ _]
                                            {:stop-reason :end
                                             :content "The answer."
                                             :api-usage {:input-tokens 10
                                                         :output-tokens 5
                                                         :input-tokens-details {:cache-read 4}}})]

               (let [result (turn/run-turn! env "Answer the question" {})]
                 (expect (= {"input" 10 "output" 5 "cached" 4 "cache_created" 0}
                            (get-in (first (:trace result)) [:usage :tokens])))))
             (finally (loop-env/dispose-environment! env))))))

(defdescribe
  provider-signal-turn-context-test
  ;; Issue #403: a provider warning inside a turn must carry its turn ids, so the DB
  ;; `log` row and the problem log file can be found by turn.
  (it "gives provider signals the session and turn ids"
      (let [env
            (loop-env/create-environment (svar/make-router [{:id :fixture
                                                             :api-key "test"
                                                             :base-url "http://127.0.0.1:1/v1"
                                                             :models [{:name "model"}]}])
                                         {:db :memory})

            seen
            (atom nil)]

        (try (with-redefs [svar/session-capability
                           (constantly nil)

                           svar/ask-code!
                           (fn [_ _]
                             (reset! seen (:ctx (tel/with-signal
                                                  (tel/log! {:level :warn
                                                             :id ::provider-retry-declined}
                                                            "not retrying provider failure"))))
                             {:stop-reason :end :content "The answer."})]

               (turn/turn! env [(svar/user "Answer the question")] {})
               (expect (= (:session-id env) (:session-soul-id @seen)))
               (expect (some? (:session-turn-id @seen)))
               (expect (= (str (:session-turn-id (ctx-loop/read-turn-state env)))
                          (str (:session-turn-id @seen))))
               (expect (= 1 (:turn @seen))))
             (finally (loop-env/dispose-environment! env))))))

(defdescribe
  finalize-answer-test
  "The ANSWER is the model's own prose and NOTHING else: `finalize-answer!` stores
   it verbatim as the turn's best answer — no artifact is ever spliced under it."
  (it "leaves the answer exactly as the model wrote it"
      (let [env
            {:turn-state-atom (atom {}) :ctx-atom (atom {})}

            value
            (with-redefs [ctx-loop/finalize-turn! (fn [_ _]
                                                    nil)]
              (#'iteration/finalize-answer! env "Just prose."))]

        (expect (= "Just prose." (if (map? value) (:answer value) value)))
        (expect (= "Just prose." (:answer-markdown (:best-answer @(:turn-state-atom env))))))))

;; multi-fence-hint / attach-multi-fence-hint / empty-code-error-with-observation
  ;; tests removed: those fns were deleted with the fenced-era machinery (lenient
  ;; mode yields <=1 block, so multi-fence merge + fence-dropped diagnostics are
  ;; unreachable). See refactor "remove dead fenced-era code-block machinery".
(defdescribe token-cost-test
             (it "applies an explicit service-tier cost multiplier to every billed token class"
                 (let [estimate
                       (deref #'loop-router/estimate-token-cost)

                       usage
                       {:input-tokens 8298 :output-tokens 6}

                       standard
                       (estimate "gpt-5.6-sol" 8298 6 {:api-usage usage})

                       priority
                       (estimate "gpt-5.6-sol" 8298 6 {:api-usage usage :cost-multiplier 2.0})]

                   (doseq [k ["input_cost" "output_cost" "total_cost"]]
                     (expect (< (Math/abs (- (* 2.0 (double (get standard k)))
                                             (double (get priority k))))
                                1.0E-12)))))
             (it "prices fast intent only when the provider declaring it serves the request"
                 (let [multiplier
                       loop-router/fast-mode-cost-multiplier

                       fast
                       {"codex_fast_mode" true}]

                   (expect (= 2.0 (multiplier {} fast :openai-codex)))
                   (expect (= 2.0 (multiplier {"service_tier" "PRIORITY"} {} "openai-codex")))
                   (expect (= 1.0 (multiplier {"service_tier" "priority"} fast :openai)))
                   (expect (= 1.0 (multiplier {} {} :openai-codex))))))

;; Regression, reported session b30f87ac-f20e-4d7f-9fd2-416788d10527:
  ;; a channel chose Codex Priority before the final provider route was known.
(defdescribe
  fast-mode-request-projection-test
  (let [project-router
        loop-router/fast-mode-router

        sanitize
        (deref #'loop-router/provider-extra-body)

        fast
        {"codex_fast_mode" true}

        verbosity
        {"text" {"verbosity" "high"}}

        router
        {:providers [{:id :openai-codex :extra-body {:service_tier "auto" :provider-option true}}
                     {:id :anthropic-coding-plan
                      :extra-body {:service_tier "standard_only" :max_tokens 1024}}]}

        provider-body
        (fn [r provider-id]
          (:extra-body (some #(when (= provider-id (:id %)) %) (:providers r))))]

    (it "scopes Fast to the Codex router entry before Svar can fall back"
        (let [projected (project-router router verbosity fast)]
          (expect (= {:service_tier "priority" :provider-option true}
                     (provider-body projected :openai-codex)))
          (expect (= {:service_tier "standard_only" :max_tokens 1024}
                     (provider-body projected :anthropic-coding-plan)))
          (expect (= verbosity (sanitize verbosity)))))
    (it "sends Ultrafast only to Codex and clears the caller-level tier"
        (let [features {"codex_fast_mode" "ultrafast"}
              legacy {"service_tier" "ultrafast" "max_tokens" 512}]
          (doseq [projected [(project-router router {} features)
                             (project-router router legacy {})]]
            (expect (= {:service_tier "ultrafast" :provider-option true}
                       (provider-body projected :openai-codex)))
            (expect (= {:service_tier "standard_only" :max_tokens 1024}
                       (provider-body projected :anthropic-coding-plan))))
          (expect (= {"max_tokens" 512} (sanitize legacy)))))
    (it "does not send a service tier when the explicit speed is Normal"
        (let [plain {:providers [{:id :openai-codex}]}
              legacy {"service_tier" "priority"}]
          (doseq [mode ["normal" false nil]]
            (expect (= plain (project-router plain legacy {"codex_fast_mode" mode}))))
          (expect (= plain (project-router plain {} {})))
          (expect (nil? (sanitize legacy)))))
    (it "moves legacy caller Priority to Codex without deleting valid tiers"
        (let [legacy
              {"service_tier" "PRIORITY" "max_tokens" 512}

              projected
              (project-router router legacy {})]

          (expect (= {:service_tier "priority" :provider-option true}
                     (provider-body projected :openai-codex)))
          (expect (= {:service_tier "standard_only" :max_tokens 1024}
                     (provider-body projected :anthropic-coding-plan)))
          (expect (= {"max_tokens" 512} (sanitize legacy)))
          (expect (= {"service_tier" "auto" "max_tokens" 1024}
                     (sanitize {"service_tier" "auto" "max_tokens" 1024})))))))

;; Regression: channels stopped sending response options per turn when settings
  ;; gained project, group and session scopes, so the engine reads them from the
  ;; turn's resolved setting snapshot instead.
(defdescribe
  scoped-response-settings-test
  (describe "reasoning level"
            (it "maps the setting's quick level to svar's low level"
                (expect (= :low (loop-router/normalize-reasoning-level "quick")))
                (expect (= :deep (loop-router/normalize-reasoning-level "deep")))
                (expect (nil? (loop-router/normalize-reasoning-level "unknown"))))
            (it "fills only an unset reasoning default from the snapshot"
                (let [defaults (deref #'turn/with-setting-defaults)]
                  (expect (= "deep" (:reasoning-default (defaults {} {"reasoning_level" "deep"}))))
                  (expect (= "quick"
                             (:reasoning-default (defaults {:reasoning-default "quick"}
                                                           {"reasoning_level" "deep"}))))))
            (it "aims at the saved provider rung only with simplified thinking modes off"
                (let [defaults
                      (deref #'turn/with-setting-defaults)

                      exact
                      {"simplified_thinking_modes" false
                       "reasoning_level" "balanced"
                       "reasoning_effort" "xhigh"}]

                  (expect (= "xhigh" (:preferred-reasoning-effort (defaults {} exact))))
                  ;; The base level stays for a model without rungs.
                  (expect (= "balanced" (:reasoning-default (defaults {} exact))))
                  (expect (nil? (:preferred-reasoning-effort
                                  (defaults {} (assoc exact "simplified_thinking_modes" true)))))
                  (expect (nil? (:preferred-reasoning-effort
                                  (defaults {} (dissoc exact "simplified_thinking_modes")))))
                  ;; An explicit caller depth wins over the saved rung.
                  (expect (nil? (:preferred-reasoning-effort (defaults {:reasoning-effort "low"}
                                                                       exact))))
                  (expect (nil? (:preferred-reasoning-effort (defaults {:reasoning-default "quick"}
                                                                       exact)))))))
  (describe "response speed"
            (it "passes the selected speed and maps legacy true to Fast"
                (doseq [[saved mode] [[true "fast"] ["fast" "fast"] ["ultrafast" "ultrafast"]]]
                  (expect (= {"codex_fast_mode" mode}
                             (loop-router/setting-turn-features {"codex_fast_mode" saved}))))
                (doseq [saved [false nil "normal"]]
                  (expect (nil? (loop-router/setting-turn-features {"codex_fast_mode" saved}))))
                (expect (nil? (loop-router/setting-turn-features {}))))
            (it "keeps explicit caller features over the snapshot"
                (let [defaults
                      (deref #'turn/with-setting-defaults)

                      snapshot
                      {"codex_fast_mode" "ultrafast"}]

                  (expect (= {"codex_fast_mode" "ultrafast" "voice_projection" true}
                             (:turn/features (defaults {:turn/features {"voice_projection" true}}
                                                       snapshot))))
                  (expect (= {"codex_fast_mode" false}
                             (:turn/features (defaults {:turn/features {"codex_fast_mode" false}}
                                                       snapshot))))
                  (expect (not (contains? (defaults {} {}) :turn/features)))))
            (it "keeps a caller's legacy service tier over the saved speed"
                (let [defaults (deref #'turn/with-setting-defaults)
                      opts (defaults {:extra-body {"service_tier" "priority"}}
                                     {"codex_fast_mode" "ultrafast"})]
                  (expect (= 2.0 (loop-router/fast-mode-cost-multiplier
                                   (:extra-body opts) (:turn/features opts) :openai-codex))))))
  (describe "verbosity"
            (let [request-body
                  (deref #'iteration/request-extra-body)

                  responses-model
                  {:name "gpt-5.6-sol" :verbosity-style :responses}]

              (it "sends the snapshot verbosity only to models that accept one"
                  (binding [toggles/*overrides* {"verbosity" "high"}]
                    (expect (= {"text" {"verbosity" "high"}} (request-body nil responses-model)))
                    (expect (nil? (request-body nil {:name "claude-opus-5"})))))
              (it "keeps a caller verbosity and removes fast service tiers"
                  (binding [toggles/*overrides* {"verbosity" "high"}]
                    (expect (= {"text" {"verbosity" "low"}}
                               (request-body {"text" {"verbosity" "low"} "service_tier" "priority"}
                                             responses-model))))))))

(defdescribe ask-code-block-observation-test
             (it "reports the block count (lenient mode: only the count is meaningful)"
                 (expect (= {:form-count 1}
                            (ask-code-block-observation {:blocks [{:source "(def x 1)"
                                                                   :lang "clojure"}]})))
                 (expect (= {:form-count 0} (ask-code-block-observation {:blocks []})))
                 (expect (= {:form-count 0} (ask-code-block-observation {})))))

(defdescribe
  auto-title-test
  (it "does NOT re-title when a real title already exists (generate once, never re-title)"
      (let [env (loop-env/create-environment {:providers []} {:db :memory :title "Old focus"})]
        (try
          ;; svar/ask! must NEVER fire — guard it so a regression to re-titling
          ;; throws instead of silently passing.
          (with-redefs [svar/ask! (fn [& _]
                                    (throw (ex-info "must not re-title" {})))]
            (expect (nil? (maybe-auto-title! env "some unrelated new request")))
            (expect (= "Old focus" @(:session-title-atom env))))
          (finally (loop-env/dispose-environment! env)))))
  (it "auto-title treats Untitled placeholders as missing previous titles"
      (let [seen
            (atom nil)

            router-stub
            {:providers [{:id :zai-coding-plan :models [{:name "glm-5-turbo"}]}]}

            env
            (loop-env/create-environment router-stub {:db :memory :title "Untitled"})]

        (try (with-redefs [svar/ask! (fn [_router opts]
                                       (reset! seen opts)
                                       {:result {:title "Current Bug Triage"}})]
               ;; The LLM upgrade is DEFERRED past the foreground turn by
               ;; default (Blockether/vis#71), so it is this entry point that
               ;; carries it, not `maybe-auto-title!`.
               (let [f (titling/after-turn-auto-title! env "Wez to sprawdz")]
                 @f
                 (expect (= "Current Bug Triage" @(:session-title-atom env)))))
             (finally (loop-env/dispose-environment! env)))))
  (it
    "auto-title declares the preferred plan order, then deterministic fallback when the chain fails"
    (let [router-stub
          {:providers [{:id :zai-coding-plan :models [{:name "glm-5-turbo"}]}
                       {:id :openai-codex :models [{:name "gpt-5.3-codex"}]}]}

          seen
          (atom nil)

          env
          (loop-env/create-environment router-stub {:db :memory :title "Untitled"})]

      (try
        ;; svar owns the per-provider walk now; the host makes ONE call that
        ;; declares `:prefer-providers`. A thrown call → deterministic fallback.
        (with-redefs [svar/ask! (fn [_router opts]
                                  (reset! seen opts)
                                  (throw (ex-info "Exceptional status code: 400" {})))]
          (let [f (titling/after-turn-auto-title!
                    env
                    "1dff1f5a-76dc-431e-ad2b-97af14c731f1 can you check why TUI title is missing?")]
            @f
            (expect (= [:zai-coding-plan :alibaba-coding-plan]
                       (take 2 (get-in @seen [:routing :prefer-providers]))))
            (expect (= "can you check why TUI title is missing?" @(:session-title-atom env)))))
        (finally (loop-env/dispose-environment! env)))))
  (it "set_session_title is NOT a tool — the title is host-generated"
      (let [env (loop-env/create-environment ::router {:db :memory})]
        (try
          ;; The model has no `set_session_title` binding; calling it raises
          ;; (NameError) and surfaces as a structured eval error.
          (let [bad (env/run-python-block (env/python-context env)
                                          "set_session_title(\"Liveness check\")")]
            (expect (some? (:error bad))))
          (finally (loop-env/dispose-environment! env))))))

(defdescribe
  provider-error-explanation-test
  (it
    "diagnoses auth failures; the re-authenticate step is a SEPARATE next-step block"
    (let
      [err
       {:message
        "API authentication failed. Check your API key. (Original: Exceptional status code: 401)"
        :data
        {:status 401
         :body
         "{\"type\":\"error\",\"error\":{\"type\":\"authentication_error\",\"message\":\"Invalid authentication credentials\"}}"}}

       text
       (provider-error-explanation err)

       step
       (perr/provider-error-next-step err)]

      (expect (str/includes? text "Invalid authentication credentials"))
      (expect (nil? (re-find #"(?i)ctrl\\+k|`vis " step))))))

(defdescribe
  ask-code-idle-timeout-test
  (it "leaves a provider with no policy on Vis' own 200s/300s/240s defaults"
      ;; 200s, not svar's two minutes: under Vis' pinned provider+model route
      ;; svar's router has no second candidate to cross to, so it re-sends a
      ;; silent request to the same provider and a slow queue gets three visible
      ;; tries instead of one verdict.
      (let [opts (:opts (captured-svar-ask-code-opts (helper-router :cloud nil)
                                                     #(loop-router/ask-code! {:lang "clojure"
                                                                              :messages []})))]
        (expect (= rt/ASK_CODE_TTFT_TIMEOUT_MS (:ttft-timeout-ms opts)))
        (expect (= rt/ASK_CODE_IDLE_TIMEOUT_MS (:idle-timeout-ms opts)))
        (expect (= rt/ASK_CODE_SEMANTIC_TIMEOUT_MS (:semantic-timeout-ms opts)))))
  (it "hands the routed provider's own policy the stream bounds instead"
      ;; Provider policy sits BETWEEN the call's explicit opts and those
      ;; defaults, so a local runtime's wide prefill window is what bounds this
      ;; stream — Vis' cloud-shaped numbers would call it dead mid-prefill.
      (let [opts (:opts (captured-ask-code-opts {:lang "clojure" :messages []}))]
        (expect (= (:first-byte-timeout-ms helper-provider-network) (:first-byte-timeout-ms opts)))
        (expect (= (:idle-timeout-ms helper-provider-network) (:idle-timeout-ms opts)))
        (expect (= (:semantic-timeout-ms helper-provider-network) (:semantic-timeout-ms opts)))
        ;; the policy names no TTFT, so that one still comes from Vis
        (expect (= rt/ASK_CODE_TTFT_TIMEOUT_MS (:ttft-timeout-ms opts)))))
  (it "preserves explicit ask-code TTFT and idle timeout overrides"
      (expect (= 77 (:ttft-timeout-ms (:opts (captured-ask-code-opts {:ttft-timeout-ms 77})))))
      (expect (contains? (:opts (captured-ask-code-opts {:ttft-timeout-ms nil})) :ttft-timeout-ms))
      (expect (nil? (:ttft-timeout-ms (:opts (captured-ask-code-opts {:ttft-timeout-ms nil})))))
      (expect (= 42 (:idle-timeout-ms (:opts (captured-ask-code-opts {:idle-timeout-ms 42})))))
      (expect (contains? (:opts (captured-ask-code-opts {:idle-timeout-ms nil})) :idle-timeout-ms))
      (expect (nil? (:idle-timeout-ms (:opts (captured-ask-code-opts {:idle-timeout-ms nil}))))))
  (it "accepts explicit semantic watchdog opt-in and opt-out"
      (let [opts (:opts (captured-ask-code-opts {:semantic-timeout-ms 180000}))]
        (expect (= 180000 (:semantic-timeout-ms opts)))
        ;; the override names ONE watchdog; the provider's idle bound stays put
        (expect (= (:idle-timeout-ms helper-provider-network) (:idle-timeout-ms opts))))
      (let [opts (:opts (captured-ask-code-opts {:semantic-timeout-ms nil}))]
        (expect (contains? opts :semantic-timeout-ms))
        (expect (nil? (:semantic-timeout-ms opts))))))

(defdescribe
  python-eval-test
  (it "gives a plain Python block five minutes before the backstop fires"
      ;; The watchdog is a BACKSTOP for a block that will never finish on its
      ;; own, never a co-deadline for work in progress. At two minutes ordinary
      ;; in-sandbox compute — a large parse, an image pass, an analytic loop —
      ;; was killed exactly where it got expensive, and it names no bounded call
      ;; for the widener below to see.
      (expect (= (* 5 60 1000) rt/DEFAULT_EVAL_TIMEOUT_MS))
      (expect (= rt/DEFAULT_EVAL_TIMEOUT_MS
                 (eval-timeout-ms-for-code rt/DEFAULT_EVAL_TIMEOUT_MS "print(1)")))
      ;; Every bounded-call floor stays ABOVE the plain default, so a block that
      ;; makes one still gets that call's own budget plus the widener's grace.
      (expect (< rt/DEFAULT_EVAL_TIMEOUT_MS (+ (* 1000 rt/HTTP_CALL_FLOOR_SECS) 10000)))
      (expect (< rt/DEFAULT_EVAL_TIMEOUT_MS rt/MAX_EVAL_TIMEOUT_MS)))
  ;; Session 3bcf13c4-499f-4033-9523-684d466bbcfa: a `bash(` in the block raised its
  ;; wall to 30 minutes, and a regex that never ended used all of that time.
  (it "does not widen the wall for a tool call, because a tool call parks it"
      (doseq [code ["await bash({\"command\": \"clojure -M:test\", \"timeout_secs\": 180})"
                    "r = await bash(command=\"sleep 300\")"
                    "sh = await bash(\"make\")\nawait asyncio.wait([sh], timeout=600)"
                    "secs = 600\nr = await bash(op=\"wait\", id=\"j\", timeout_secs=secs)"
                    "await probe(timeout_ms=300000)" "r = await block(secs=600)"
                    ;; `subprocess` never starts a process here, so it buys no time.
                    "subprocess.run([\"sleep\", \"1\"], timeout=300)"]]
        (expect (= 120000 (eval-timeout-ms-for-code 120000 code)) code)))
  (it "floors the watchdog above a block that reaches the network"
      ;; REGRESSION: HTTP was not a bounded-call FAMILY at all. The shims'
      ;; own per-request default is 30s, a sweep loops over N hosts, and the
      ;; fetch helper usually lives in an EARLIER block — so an ordinary
      ;; crawl raced the 120s watchdog and lost, with no output to show for
      ;; it.
      (expect (= (+ (* 1000 rt/HTTP_CALL_FLOOR_SECS) 10000)
                 (eval-timeout-ms-for-code 120000 "r = httpx.post(url, json=payload)")))
      (expect (= 310000 (eval-timeout-ms-for-code 120000 "import requests\nfetch_all(hosts)")))
      (expect (= 310000 (eval-timeout-ms-for-code 120000 "urlopen(u).read()")))
      ;; A literal `timeout=` bounds ONE request, never the loop around it,
      ;; so it must NOT shrink the floor the way a shell budget does.
      (expect (= 310000
                 (eval-timeout-ms-for-code 120000
                                           "for u in urls:\n    requests.get(u, timeout=5)")))
      ;; …but a longer explicitly requested budget still wins outright.
      (expect (= 610000 (eval-timeout-ms-for-code 120000 "requests.get(u, timeout=600)")))
      ;; Prose that merely mentions a client must not widen anything.
      (expect (= 120000 (eval-timeout-ms-for-code 120000 "print('requests are bounded')"))))
  ;; Vis session 32bcc713: `await asyncio.sleep(420)` under the five-minute base hit
  ;; the wall, which retired Python and ended the active turn.
  (it "floors the watchdog above a literal sleep that the base cannot hold"
      (expect (= 430000
                 (eval-timeout-ms-for-code rt/DEFAULT_EVAL_TIMEOUT_MS "await asyncio.sleep(420)")))
      (expect (= 430000 (eval-timeout-ms-for-code 120000 "import time\ntime.sleep(420)")))
      (expect (= 610000
                 (eval-timeout-ms-for-code 120000 "await asyncio.sleep(delay=600, result=1)")))
      (expect (= 130000 (eval-timeout-ms-for-code 120000 "time.sleep(120)")))
      (expect (= rt/MAX_EVAL_TIMEOUT_MS (eval-timeout-ms-for-code 120000 "time.sleep(86400)")))
      ;; A literal beyond the range of a long still clamps instead of throwing.
      (expect (= rt/MAX_EVAL_TIMEOUT_MS
                 (eval-timeout-ms-for-code 120000 "time.sleep(99999999999999999999)")))
      ;; A shorter sleep already fits. The scan cannot tell how often a loop
      ;; repeats it, so the base stays.
      (expect (= 120000 (eval-timeout-ms-for-code 120000 "for host in hosts:\n    time.sleep(5)")))
      (expect (= 3000 (eval-timeout-ms-for-code 3000 "time.sleep(2.5)")))
      ;; A computed delay and prose give the scan no number.
      (expect (= 120000 (eval-timeout-ms-for-code 120000 "time.sleep(delay)")))
      (expect (= 120000 (eval-timeout-ms-for-code 120000 "print('sleep for ten minutes')"))))
  ;; Session 3bcf13c4-499f-4033-9523-684d466bbcfa: a wedged block showed no sign of
  ;; its wedge for 20 minutes.
  (it "names a block busy after 30 seconds of its wall, with the time it has left"
      (let [busy-notice @#'lifecycle/busy-notice]
        (expect (nil? (busy-notice 300000 nil 1000 99)))
        (expect (nil? (busy-notice 300000 (+ 1000 271000) 1000 99)))
        (expect (= {:busy-ms 30000 :deadline-in-ms 270000 :cpu-percent 99}
                   (busy-notice 300000 (+ 1000 270000) 1000 99)))
        (expect (= {:busy-ms 300000 :deadline-in-ms 0} (busy-notice 300000 500 1000 nil)))))
  (it "measures the CPU of the worker between two samples"
      (let [cpu-percent @#'lifecycle/cpu-percent]
        (expect (nil? (cpu-percent nil [5000 4000])))
        (expect (nil? (cpu-percent [5000 1000] [5000 4000])))
        (expect (= 99 (cpu-percent [0 0] [5000 4950])))
        (expect (= 200 (cpu-percent [0 0] [5000 10000])))
        (expect (nil? (cpu-percent [0 5000] [5000 100])))
        (expect (= 0 (cpu-percent [0 100] [5000 100]))))))

(defdescribe
  python-process-cpu-test
  ;; Regression: the busy indicator showed zero for an idle launcher with a busy child.
  (it
    "counts child CPU when the platform cannot measure the whole tree through Java"
    (let [^Process launcher (.start (ProcessBuilder. ^java.util.List
                                                     ["sh" "-c"
                                                      "sleep 30 & printf '%s\n' \"$!\"; wait"]))]
      (try (with-open [^java.io.BufferedReader reader (clojure.java.io/reader (.getInputStream
                                                                                launcher))]
             (let [parent-pid (.pid launcher)
                   child-pid (Long/parseLong (.readLine reader))
                   ps-calls (atom [])
                   ps-sample (fn [pid]
                               (swap! ps-calls conj pid)
                               (get {parent-pid 0 child-pid 500} pid))
                   sample @#'lifecycle/process-cpu-ms]

               (with-redefs-fn {#'lifecycle/handle-cpu-ms (constantly nil)
                                #'lifecycle/ps-cpu-ms ps-sample}
                 #(do (expect (= 500 (sample parent-pid)))
                      (expect (= #{parent-pid child-pid} (set @ps-calls)))))
               (reset! ps-calls [])
               (with-redefs-fn {#'lifecycle/handle-cpu-ms (fn [^java.lang.ProcessHandle handle]
                                                              (when (= parent-pid (.pid handle)) 0))
                                #'lifecycle/ps-cpu-ms ps-sample}
                 #(do (expect (= 500 (sample parent-pid))) (expect (= [child-pid] @ps-calls))))
               (with-redefs-fn {#'lifecycle/handle-cpu-ms (fn [^java.lang.ProcessHandle handle]
                                                              (when (= parent-pid (.pid handle)) 0))
                                #'lifecycle/ps-cpu-ms (constantly nil)}
                 #(expect (nil? (sample parent-pid))))))
           (finally (with-open [children (.descendants (.toHandle launcher))]
                      (doseq [^java.lang.ProcessHandle child (.toList children)]
                        (.destroyForcibly child)))
                    (.destroyForcibly launcher)
                    (.waitFor launcher 2 java.util.concurrent.TimeUnit/SECONDS))))))

(defdescribe python-cpu-failure-logging-test
             ;; Regression: caught CPU sampling errors returned nil without a log.
             (doseq [[label sample failed-var event-id]
                     [["logs a Java CPU sampling failure" #'lifecycle/process-cpu-ms
                       #'lifecycle/handle-cpu-ms ::lifecycle/cpu-sample-failed]
                      ["logs a ps CPU sampling failure" #'lifecycle/ps-cpu-ms #'clojure.core/slurp
                       ::lifecycle/ps-cpu-sample-failed]]]
               (it label
                   (let [pid (.pid (java.lang.ProcessHandle/current))
                         failure (ex-info "CPU sampling failed" {:source label})
                         result (atom ::not-called)
                         {:keys [signals]}
                         (tel/with-signals
                           (with-redefs-fn {failed-var (fn [source]
                                                         (when (instance? java.io.InputStream
                                                                          source)
                                                           (.close ^java.io.InputStream source))
                                                         (throw failure))}
                             #(reset! result (sample pid))))
                         signal (first signals)]

                     (expect (nil? @result))
                     (expect (= [event-id] (mapv :id signals)))
                     (expect (= :warn (:level signal)))
                     (expect (identical? failure (:error signal)))
                     (expect (= {:pid pid} (:data signal)))))))

(defdescribe final-answer-gate-test
             ;; `final-answer-gate-error` itself carries ONLY extension
             ;; :turn.answer/validate vetoes. The structural "done() shared its fence with
             ;; a MUTATION/FAILED op" structural gate is GONE with the fence reader
             ;; (a reply with a ```python fence = code, else the prose is the answer);
             ;; this fn now carries ONLY extension
             ;; :turn.answer/validate vetoes.
             (it "does not reject a done() that ran alongside a pure read (cat)"
                 (expect (nil? (iteration/final-answer-gate-error
                                 {}
                                 1
                                 [{:id 0
                                   :code "cat(\"deps.edn\")"
                                   :channel [{:success? true :tag :observation :result [:ast {}]}]
                                   :error nil}]
                                 {:answer "done"}
                                 nil))))
             (it "allows answer-only iterations when no extension tool ran"
                 (expect (nil? (iteration/final-answer-gate-error {}
                                                                  1
                                                                  [{:id 0 :code "1 + 2" :error nil}]
                                                                  {:answer "done"}
                                                                  nil)))))

;; def-sink -> vars-snapshot (per-var precise source extraction)
(defdescribe
  iteration-summarize-test
  "summarize/drop operate at ITERATION (tN/iN) granularity: a summarized step
   collapses entirely (its assistant+tool_result pair leaves the wire) to one
   gist line; a non-collapsed step renders as a tool_result tagged `# tN/iN`."
  (let [apply-summaries
        (var-get #'transcript/apply-summaries)

        irm
        (var-get #'transcript/iteration-results-message)]

    (it "summarize([tN/iN]) tags the iteration :collapsed? and swaps it for the gist"
        (let [tis
              [[1 {:forms-vec [{:scope "t1/i1/f1" :stdout "big output"}]}]
               [2 {:forms-vec [{:scope "t1/i2/f1" :stdout "keep me"}]}]]

              out
              (apply-summaries tis [{"scopes" #{"t1/i1"} "gist" "did the thing" "at_turn" 1}])

              r1
              (second (first out))

              r2
              (second (second out))]

          (expect (true? (:collapsed? r1)))
          (expect (nil? (:collapsed? r2)))
          ;; collapsed → plain-text gist line (NOT a tool_result)
          (expect (= "# ⋯ folded t1/i1 · did the thing" (:content (irm r1))))))
    (it "a gist-less fold collapses to a `⋯ dropped <scopes>` line"
        (let [out (apply-summaries [[1 {:forms-vec [{:scope "t1/i1/f1" :stdout "big"}]}]]
                                   [{"scopes" #{"t1/i1"} "at_turn" 1}])]
          (expect (= "# ⋯ dropped t1/i1" (:content (irm (second (first out))))))))
    (it "a live step renders as a tool_result tagged with its # tN/iN handle"
        (let [m (irm {:forms-vec [{:scope "t1/i1/f1" :stdout "hello"}] :tool-calls [{:id "c1"}]})]
          (expect (= "c1" (get-in m [:content 0 :tool_use_id])))
          (expect (str/includes? (get-in m [:content 0 :content]) "# t1/i1"))
          (expect (str/includes? (get-in m [:content 0 :content]) "hello"))))
    ;; Regression, reported from the app: a live view interrupted after its tool
    ;; block returned filed a record, but the next model request was never told.
    (it "puts semantic live-view records back into the model's tool result"
        (let [m
              (irm {:forms-vec [{:scope "t1/i1/f1" :svar/tool-call-id "c1" :stdout "watching"}]
                    :tool-calls [{:id "c1"}]
                    ;; Protocol 7 files no Activity attachment, so the only record
                    ;; this rail can meet is a semantic one.
                    :attachments [{:id "record-1"
                                   :tool-call-id "c1"
                                   :filename "native.live.ndjson"
                                   :media-type "application/vnd.vis.live+ndjson"}]})

              body
              (get-in m [:content 0 :content])]

          (expect (str/includes? body "native.live.ndjson"))
          (expect (str/includes? body "record-1"))
          (expect (str/includes? body "read_attachment"))
          (expect (str/includes? body "watching"))))))

(defdescribe
  failed-block-keeps-its-output-test
  "A raise ends the block, not its output: whatever the program printed before
   the failure answers the call ALONGSIDE the error, so a block that batched
   several calls keeps the ones that already finished."
  ;; Regression: `form-output` short-circuited on `:error`, so a block whose LAST
  ;; call raised came back to the model as the traceback alone — every call that
  ;; had already printed was dropped on the wire (the store and the human card
  ;; kept it), and the whole round had to be run again.
  (let [irm
        (var-get #'transcript/iteration-results-message)

        body
        (fn [form]
          (get-in (irm {:tool-calls [{:id "A" :name "py3"}]
                        :forms-vec [(merge {:scope "t1/i1/f1" :svar/tool-call-id "A"} form)]})
                  [:content 0 :content]))]

    (it "partial stdout rides along with the error — printed output first"
        (let [b (body {:stdout "LISTED_THE_TREE"
                       :error {:message "NameError: name 'no_such_call' is not defined"}})]
          (expect (str/includes? b "LISTED_THE_TREE"))
          (expect (str/includes? b "no_such_call"))
          (expect (< (str/index-of b "LISTED_THE_TREE") (str/index-of b "no_such_call")))))
    (it "an awaited host verb that failed keeps the output too — phase is irrelevant"
        (let [b (body {:stdout "GREPPED_47_HITS"
                       :error {:message "No lint-fn handler for language nonexistent-lang"
                               :data {:phase :python/host}}})]
          (expect (str/includes? b "GREPPED_47_HITS"))
          (expect (str/includes? b "No lint-fn handler"))
          (expect (< (str/index-of b "GREPPED_47_HITS") (str/index-of b "No lint-fn handler")))))
    (it "a failure that printed nothing answers with the error alone"
        (expect (str/includes? (body {:error {:message "ValueError: boom"}})
                               "✗ error: ValueError: boom")))))

(defdescribe
  tool-result-pairing-test
  "An iteration is a list of `py3` calls. Each tool_use gets its own
   tool_result containing exactly what that call printed, grouped by
   `:svar/tool-call-id`."
  (let [irm
        (var-get #'transcript/iteration-results-message)

        pre
        (var-get #'iteration/code-entries-preflight)]

    (it "answers each parallel tool_use with its own stdout"
        (let [m
              (irm {:tool-calls [{:id "A" :name "py3"}
                                 {:id "B" :name "py3"}
                                 {:id "P" :name "py3"}]
                    :forms-vec [{:scope "t1/i1/f1" :svar/tool-call-id "A" :stdout "AAA"}
                                {:scope "t1/i1/f2" :svar/tool-call-id "B" :stdout "BBB"}
                                {:scope "t1/i1/f3" :svar/tool-call-id "P" :stdout "PPP"}]})

              by-id
              (into {} (map (juxt :tool_use_id :content)) (:content m))]

          (expect (= 3 (count (:content m))))
          (expect (str/includes? (by-id "A") "AAA"))
          (expect (not (str/includes? (by-id "A") "BBB")))
          (expect (str/includes? (by-id "B") "BBB"))
          (expect (str/includes? (by-id "P") "PPP"))))
    (it "advertises no recovery handle for printed output"
        (let [m
              (irm {:tool-calls [{:id "toolu_A" :name "py3"}
                                 {:id "P" :name "py3"}]
                    :forms-vec [{:scope "t1/i1/f1" :svar/tool-call-id "toolu_A" :stdout "AAA"}
                                {:scope "t1/i1/f2" :svar/tool-call-id "P" :stdout "PPP"}]})

              all
              (str/join "\n" (map :content (:content m)))]

          (expect (str/includes? all "AAA"))
          (expect (str/includes? all "PPP"))
          (expect (not (str/includes? all "ntr")))
          (expect (not (str/includes? all "# saved:")))))
    (it "flags a failed call's tool_result and leaves successful output unflagged"
        (let [m
              (irm {:tool-calls [{:id "ok" :name "py3"}
                                 {:id "bad" :name "py3"}]
                    :forms-vec
                    [{:scope "t1/i1/f1" :svar/tool-call-id "ok" :stdout "FILE"}
                     {:scope "t1/i1/f2" :svar/tool-call-id "bad" :error "No such file"}]})

              by-id
              (into {} (map (juxt :tool_use_id identity)) (:content m))]

          ;; svar passes :is_error to Anthropic as `is_error: true`; on OpenAI/Gemini
          ;; the error text carries the signal.
          (expect (nil? (:is_error (by-id "ok"))))
          (expect (true? (:is_error (by-id "bad"))))
          (expect (str/includes? (:content (by-id "bad")) "No such file"))))
    (it "folds an unpaired summary onto the first call"
        (let [m
              (irm {:tool-calls [{:id "A" :name "py3"}]
                    :forms-vec [{:scope "t1/i1/f1" :svar/tool-call-id "A" :stdout "body"}
                                {:summary? true :summary-iters ["t1/i0"] :summary-gist "ctx"}]})

              c
              (get-in m [:content 0 :content])]

          (expect (str/includes? c "body"))
          (expect (str/includes? c "folded t1/i0 · ctx"))))
    (it "code-entries-preflight keeps distinct tool-calls SEPARATE (no merge)"
        (let [entries (:code-entries (pre 1
                                          [{:lang "python"
                                            :source "cat(\"a\")"
                                            :svar/tool-call-id "A"
                                            :vis/tool-name "cat"}
                                           {:lang "python"
                                            :source "rg({\"any\":[\"x\"]})"
                                            :svar/tool-call-id "B"
                                            :vis/tool-name "rg"}]))]
          (expect (= 2 (count entries)))
          (expect (= ["A" "B"] (mapv :svar/tool-call-id entries)))))))

(defdescribe
  tool-call-identity-regression-test
  ;; Issue #173: source equality is not call identity, a repeated call id is
  ;; reported rather than merged, and a missing execution is not evidence that
  ;; Python printed nothing.
  (let [call
        (fn [id]
          {:id id :name "py3" :input {"code" "print(123)"}})

        blocks
        (fn [calls]
          (mapv (fn [tc]
                  {:lang "python" :source (get-in tc [:input "code"]) :svar/tool-call-id (:id tc)})
                calls))]

    (it "executes distinct logical calls even when their programs are identical"
        (let [calls
              (mapv call ["call_one|fc_one" "call_two|fc_two"])

              entries
              (:code-entries (#'iteration/code-entries-preflight 1 (blocks calls)))

              forms
              (mapv #(assoc %1 :stdout %2) entries ["FIRST" "SECOND"])

              result
              (#'transcript/iteration-results-message {:tool-calls calls :forms-vec forms})]

          (expect (= 2 (count entries)))
          (expect (= ["FIRST" "SECOND"] (mapv :content (:content result))))))
    (it "passes a repeated call id through and reports it"
        (let [calls
              (mapv call ["call_one|fc_old" "call_one|fc_old"])

              {:keys [signals]}
              (tel/with-signals (#'transcript/normalize-tool-calls calls))

              warning
              (first (filter #(= ::transcript/duplicate-tool-call-ids (:id %)) signals))]

          (expect (= ["call_one|fc_old" "call_one|fc_old"]
                     (mapv :id (#'transcript/normalize-tool-calls calls))))
          (expect (= :warn (:level warning)))
          (expect (= ["call_one|fc_old"] (get-in warning [:data :ids])))))
    (it "reports missing execution as an error rather than a successful empty print"
        (let [result
              (#'transcript/iteration-results-message
               {:tool-calls [(call "missing")] :forms-vec []})

              block
              (first (:content result))]

          (expect (true? (:is_error block)))
          (expect (not (str/includes? (:content block) "printed nothing")))))))

(defdescribe
  csv-attachment-wire-test
  "A `attach`ed CSV is DATA for the HUMAN. The ````vis-table` fence reaches
   the TRANSCRIPT whole — the channel paints it as a live grid — while the model
   wire keeps only the `[Table: …]` headline and a pointer back to the stored
   attachment. Replayed rows are the most expensive thing a session can carry:
   they are re-uploaded on every later request for the rest of the session."
  (let [irm
        (var-get #'transcript/iteration-results-message)

        display
        form/stdout-display

        fence
        (str "````vis-table\n" "[Table: fleet.csv 2 rows × 2 cols, 12 B] fleet counts\n"
             "fleet.csv\n" "text/csv\n"
             "2x2\n" "12 B\n"
             "machine,sessions\n" "studio,12\n"
             "rack-01,120\n" "````")

        stdout
        (str "before\n" fence "\nafter")

        wire
        (fn [out]
          (str (:content (first (:content (irm {:tool-calls [{:id "P" :name "py3"}]
                                                :forms-vec [{:scope "t1/i1/f1"
                                                             :svar/tool-call-id "P"
                                                             :stdout out}]}))))))]

    (it "keeps the headline on the wire but not one data row"
        (let [text (wire stdout)]
          (expect (str/includes? text "[Table: fleet.csv 2 rows × 2 cols, 12 B] fleet counts"))
          (expect (str/includes? text "read_attachment"))
          (expect (not (str/includes? text "rack-01")))
          (expect (not (str/includes? text "machine,sessions")))
          (expect (not (str/includes? text "````vis-table")))
          ;; Text around the fence is untouched — only the payload goes.
          (expect (str/includes? text "before"))
          (expect (str/includes? text "after"))))
    (it "leaves a vis-image fence alone: it carries a host path, not a payload"
        (let [text (wire (str "````vis-image\n[Image: shot.png 2×2, 9 B]\n"
                              "/tmp/shot.png\nimage/png\n2x2\n9 B\n````"))]
          (expect (str/includes? text "````vis-image"))
          (expect (str/includes? text "/tmp/shot.png"))))
    (it "still hands the WHOLE grid to the transcript"
        (let [body (str (:body (display {:stdout stdout})))]
          (expect (str/includes? body "````vis-table"))
          (expect (str/includes? body "rack-01,120"))))))

(defdescribe
  canonical-stdout-projection-test
  "Every stdout surface uses one tokenizer-priced excerpt; raw forms stay intact."
  (let [stdout
        (str "HEAD\n" (apply str (repeat 5000 "code = '🚀'\n")) "TAIL-ONLY")

        f
        {:scope "t2/i3" :svar/tool-call-id "call_A|fc_123" :llm-model "glm-5.3" :stdout stdout}

        render
        (fn [form error]
          (get-in (#'transcript/iteration-results-message
                   {:llm-model "glm-5.3"
                    :tool-calls [{:id (:svar/tool-call-id form) :name "py3"}]
                    :forms-vec [(cond-> form
                                  error
                                  (assoc :error {:message error}))]})
                  [:content 0]))]

    (it "keeps the same head and tail in model, card and gateway with a real budget"
        (with-redefs [toggles/enabled? #(= "introspection" %)]
          (let [model (:content (render f nil))
                projected (form/clip-to-wire stdout f)
                display (:body (form/stdout-display f))]

            (expect (str/includes? model projected))
            (expect (str/includes? display projected))
            (expect (str/starts-with? projected "HEAD"))
            (expect (str/ends-with? projected "TAIL-ONLY"))
            (expect (str/includes? projected "read_session("))
            (expect (str/includes? projected "r = await read_session(view=\"blocks\""))
            (expect (str/includes? projected "b.get(\"svar_tool_call_id\") == \"call_A|fc_123\""))
            (expect (<= (svar/count-tokens "glm-5.3" projected) form/MAX_FORM_OUTPUT_TOKENS))
            (expect (< (count projected) (count stdout)))
            (expect (= stdout (:stdout f))))))
    (it "pairs two same-scope calls with their own recovery identities"
        (let [other
              (assoc f
                :svar/tool-call-id "call_B|fc_456"
                :stdout (str (apply str (repeat 5000 "second\n")) "SECOND-ONLY"))

              calls
              [{:id "call_A|fc_123" :name "py3"}
               {:id "call_B|fc_456" :name "py3"}]

              [a b]
              (binding [toggles/*overrides* {"introspection" true}]
                (:content (#'transcript/iteration-results-message
                           {:llm-model "glm-5.3" :tool-calls calls :forms-vec [f other]})))]

          (expect (str/includes? (:content a) "call_A|fc_123"))
          (expect (not (str/includes? (:content a) "SECOND-ONLY")))
          (expect (str/includes? (:content b) "call_B|fc_456"))
          (expect (str/includes? (:content b) "SECOND-ONLY"))))
    (it "does not split an astral character, loses no error, and works without scope"
        (let [unicode
              (str (apply str (repeat 6000 "line 🚀\n")) "🚀END")

              out
              (form/clip-to-wire unicode (assoc f :stdout unicode))

              error
              (render (assoc f :stdout unicode) "ValueError: last failure")

              anonymous
              (form/clip-to-wire unicode {})]

          (expect (str/ends-with? out "🚀END"))
          (expect (= out (String. (.getBytes ^String out "UTF-8") "UTF-8")))
          (expect (:is_error error))
          (expect (str/ends-with? (:content error) "✗ error: ValueError: last failure"))
          (expect (not (str/includes? anonymous "read_session(")))))))

(defdescribe
  repeated-actions-continue-test
  "Repeated actions are valid work. The loop continues until the model returns an answer."
  (it "does not checkpoint or force-finalize identical actions"
      (let [router-stub
            (svar/make-router [{:id :zai-coding-plan
                                :api-key "test"
                                :base-url "https://example.invalid"
                                :models [{:name "glm-5-turbo"}]}])

            env
            (loop-env/create-environment router-stub {:db :memory})

            calls
            (atom 0)]

        (try (with-redefs [svar/session-capability
                           (constantly nil)

                           svar/ask-code!
                           (fn [_ _]
                             (if (<= (swap! calls inc) 4)
                               {:stop-reason :tool-calls
                                :tool-calls [{:id (str "repeat-" @calls)
                                              :name "py3"
                                              :input {:code "print(1)"}}]
                                :tokens {}}
                               {:stop-reason :end :tool-calls [] :content "finished" :tokens {}}))]

               (let [result (turn/turn! env [(svar/user "repeat if needed")] {})]
                 (expect (= 5 @calls))
                 (expect (= "finished" (transcript/answer-markdown (:answer result))))))
             (finally (loop-env/dispose-environment! env))))))

(defdescribe
  honor-config-roots-test
  (describe
    "honor-config-roots! — explicit primary/fallback pairs are the router's roots"
    (let [f (var-get #'loop-router/honor-config-roots!)]
      (it "honors string-valued defaults without treating provider/model order as configuration"
          (let [router {:providers [{:id :zai-coding-plan :models [{:name "glm-5.3"}]}
                                    {:id :anthropic-coding-plan
                                     :models [{:name "claude-opus-4-8"} {:name "claude-fable-5"}]}]}
                config {:default-provider "anthropic-coding-plan"
                        :default-model "claude-fable-5"
                        :providers [{:id :zai-coding-plan :models [{:name "glm-5.3"}]}
                                    {:id :anthropic-coding-plan
                                     :models [{:name "claude-opus-4-8"} {:name "claude-fable-5"}]}]}
                routed (f router config)
                p (first (:providers routed))]

            (expect (= [:anthropic-coding-plan :zai-coding-plan] (mapv :id (:providers routed))))
            (expect (= ["claude-fable-5" "claude-opus-4-8"] (mapv :name (:models p))))
            (expect (= "claude-fable-5" (:root p)))
            (expect (= "claude-fable-5" (:name (loop-router/resolve-effective-model routed))))))
      (it "keeps legacy first-provider/first-model behavior when explicit defaults are absent"
          (let [router {:providers [{:id :anthropic-coding-plan
                                     :models [{:name "claude-opus-4-8"}
                                              {:name "claude-sonnet-4-6"}]}]}
                config {:providers [{:id :anthropic-coding-plan :models ["claude-sonnet-4-6"]}]}
                routed (f router config)]

            (expect (= "claude-sonnet-4-6" (:name (loop-router/resolve-effective-model routed))))))
      (it "leaves the router intact when the explicit pair is not in its catalog"
          (let [router {:providers [{:id :zai-coding-plan :models [{:name "glm-5.3"}]}]}
                config {:default-provider "anthropic-coding-plan"
                        :default-model "claude-fable-5"
                        :providers [{:id :anthropic-coding-plan
                                     :models [{:name "claude-fable-5"}]}]}]

            (expect (= router (f router config)))))
      (it "a resolvable provider still wins when the model name does not match its catalog"
          (let [router {:providers
                        [{:id :zai-coding-plan :models [{:name "glm-5.3"} {:name "glm-4.7"}]}
                         {:id :anthropic-coding-plan :models [{:name "claude-fable-5"}]}]}
                config {:default-provider "anthropic-coding-plan"
                        :default-model "typo-model"
                        :providers [{:id :zai-coding-plan :models [{:name "glm-5.3"}]}
                                    {:id :anthropic-coding-plan
                                     :models [{:name "claude-fable-5"}]}]}
                routed (f router config)]

            (expect (= :anthropic-coding-plan (:id (first (:providers routed)))))
            (expect (= "claude-fable-5" (:root (first (:providers routed)))))))
      (it "a slash INSIDE a model id is not a provider tag"
          ;; openrouter serves ids like `z-ai/glm-4.6v`. Splitting them on the
          ;; slash asked for provider `:z-ai`, which no fleet has, so the
          ;; default the user picked never became the router's root.
          (let [fleet [{:id :anthropic-coding-plan :models [{:name "claude-fable-5"}]}
                       {:id :openrouter :models [{:name "glm-5.3"} {:name "z-ai/glm-4.6v"}]}]
                router {:providers fleet}
                config
                {:default-provider "openrouter" :default-model "z-ai/glm-4.6v" :providers fleet}
                routed (f router config)
                p (first (:providers routed))]

            (expect (= :openrouter (:id p)))
            (expect (= "z-ai/glm-4.6v" (:root p)))
            (expect (= "z-ai/glm-4.6v" (:name (loop-router/resolve-effective-model routed))))))
      (it "default_model accepts the provider/model form and its provider wins"
          (let [router {:providers
                        [{:id :zai-coding-plan :models [{:name "glm-5.3"} {:name "glm-4.7"}]}
                         {:id :anthropic-coding-plan :models [{:name "claude-fable-5"}]}]}
                config {:default-provider "anthropic-coding-plan"
                        :default-model "zai-coding-plan/glm-4.7"
                        :providers [{:id :zai-coding-plan :models [{:name "glm-5.3"}]}
                                    {:id :anthropic-coding-plan
                                     :models [{:name "claude-fable-5"}]}]}
                routed (f router config)
                p (first (:providers routed))]

            (expect (= :zai-coding-plan (:id p)))
            (expect (= "glm-4.7" (:root p)))
            (expect (= ["glm-4.7" "glm-5.3"] (mapv :name (:models p))))
            (expect (= "glm-4.7" (:name (loop-router/resolve-effective-model routed)))))))))

(defdescribe
  router-for-model-test
  (describe
    "router-for-model — a coordinator PROPOSES a child model"
    (let [router {:providers [{:id :anthropic-coding-plan :models [{:name "claude-opus-4-8"}]}
                              {:id :anthropic
                               :models [{:name "claude-haiku-4-5"} {:name "claude-sonnet-4-6"}]}]}]
      (it "the proposed model becomes the child's EFFECTIVE model"
          (expect (= "claude-haiku-4-5"
                     (:name (loop-router/resolve-effective-model
                              (loop-router/router-for-model router "claude-haiku-4-5")))))
          (expect (= "claude-sonnet-4-6"
                     (:name (loop-router/resolve-effective-model
                              (loop-router/router-for-model router "claude-sonnet-4-6"))))))
      (it "an ORDERED preference list reorders provider/model order (svar falls back)"
          (let [r (loop-router/router-for-model router ["claude-sonnet-4-6" "claude-haiku-4-5"])]
            ;; most-preferred is effective; the full order reflects the preference
            ;; then the rest as fallback — svar routes this order, no svar change.
            (expect (= "claude-sonnet-4-6" (:name (loop-router/resolve-effective-model r))))
            (expect (= ["claude-sonnet-4-6" "claude-haiku-4-5" "claude-opus-4-8"]
                       (vec (for [p (:providers r)
                                  m (:models p)]

                              (:name m)))))))
      (it "omitted (nil/blank) → child inherits the parent's default model"
          (expect (= "claude-opus-4-8"
                     (:name (loop-router/resolve-effective-model
                              (loop-router/router-for-model router nil)))))
          (expect (= "claude-opus-4-8"
                     (:name (loop-router/resolve-effective-model
                              (loop-router/router-for-model router "  "))))))
      (it "preserves the full provider set (just reordered) so keys/opts survive"
          (expect (= #{:anthropic-coding-plan :anthropic}
                     (set (map :id
                               (:providers
                                 (loop-router/router-for-model router "claude-haiku-4-5"))))))))))

(defdescribe
  router-order-binds-svar-selection-test
  "Reordering `:providers` is DECORATION unless `:priority` and `:root` move with
   it: svar sorts candidates by `:priority`, and `:strategy :root` reads the
   provider's `:root` NAME rather than the `:models` head. A `models` preference
   carries no forced `:routing`, so the turn
   kept running the default provider's root model while the turn card and the
   cost row named the cheap model that never ran."
  (let [router
        (svar/make-router [{:id :prov-a
                            :api-key "k"
                            :base-url "https://a.example.com"
                            :models [{:name "a-big"} {:name "a-small"}]}
                           {:id :prov-b
                            :api-key "k"
                            :base-url "https://b.example.com"
                            :models [{:name "b-cheap"}]}])

        ;; What svar ACTUALLY calls, not what Vis displays.
        selected
        (fn [r prefs]
          (let [[p m] (svar-router/select-provider r prefs)]
            [(:id p) (:name m)]))

        seats
        (fn [r]
          (mapv (juxt :id :priority :root) (:providers r)))]

    (it "svar itself picks the coordinator's model across providers"
        (expect (= [:prov-a "a-big"] (selected router {:strategy :root})))
        (expect (= [:prov-b "b-cheap"]
                   (selected (loop-router/router-for-model router "b-cheap") {:strategy :root}))))
    (it "…and WITHIN one provider, where only `:root` decides"
        (expect (= [:prov-a "a-small"]
                   (selected (loop-router/router-for-model router "a-small") {:strategy :root}))))
    (it "the preferred provider is renumbered to priority 0 and roots the pick"
        (expect (= [[:prov-b 0 "b-cheap"] [:prov-a 1 "a-big"]]
                   (seats (loop-router/router-for-model router "b-cheap")))))
    (it "every provider named in the list gets its own preferred root"
        (expect (= [[:prov-b 0 "b-cheap"] [:prov-a 1 "a-small"]]
                   (seats (loop-router/router-for-model router ["b-cheap" "a-small"])))))
    (it "an unknown model changes nothing — no accidental renumbering or reroot"
        (expect (= router (loop-router/router-for-model router "gpt-nope")))
        (expect (= [:prov-a "a-big"]
                   (selected (loop-router/router-for-model router "gpt-nope") {:strategy :root}))))
    (it "a pinned PROVIDER leads svar's priority sort too"
        ;; svar drops `:force-provider` on an auth fallback and re-sorts by
        ;; priority alone, so the pin must own the number, not just the slot.
        (let [pinned (@#'turn/router-for-pinned-provider router :prov-b)]
          (expect (= [[:prov-b 0 "b-cheap"] [:prov-a 1 "a-big"]] (seats pinned)))
          (expect (= [:prov-b "b-cheap"] (selected pinned {:strategy :root})))))))

(defdescribe
  router-for-pinned-provider-test
  (describe
    "a session pin must ATTRIBUTE to the provider it calls (duplicate model names)"
    (let [;; both providers expose "gpt-5.4" — the tie `router-for-model` cannot break
          router
          {:providers [{:id :openai-codex :models [{:name "gpt-5.4"} {:name "gpt-5.5"}]}
                       {:id :github-copilot :models [{:name "gpt-5.4"} {:name "claude-opus-5"}]}]}

          hoist
          #'turn/router-for-pinned-provider

          forced
          #'turn/forced-routing-for-pref]

      (it "model-only hoisting picks the CONFIG-order provider — the old, wrong attribution"
          (expect (= :openai-codex
                     (:provider (loop-router/resolve-effective-model
                                  (loop-router/router-for-model router "gpt-5.4"))))))
      (it "hoisting the PINNED provider makes root provider+model match the forced routing"
          (let [pinned
                (hoist (loop-router/router-for-model router "gpt-5.4") :github-copilot)

                root
                (loop-router/resolve-effective-model pinned)]

            (expect (= :github-copilot (:provider root)))
            (expect (= "gpt-5.4" (:name root)))
            (expect (= {:provider :github-copilot :model "gpt-5.4"}
                       (forced router "github-copilot" "gpt-5.4")))))
      (it "the pinned provider leads the FALLBACK order and no provider is dropped"
          (let [pinned (hoist router :github-copilot)]
            (expect (= [:github-copilot :openai-codex] (mapv :id (:providers pinned))))))
      (it "an unknown / nil provider leaves the router untouched"
          (expect (= router (hoist router :not-configured)))
          (expect (= router (hoist router nil)))))))

;; Regression: a session pinned to openai-codex/gpt-5.6-sol RAN on
  ;; github-copilot. The pinned provider was missing from the router (its
  ;; credential failed to build), so the pin degraded to model-only routing and the
  ;; other vendor advertising the same model NAME took the conversation — then 400d.
(defdescribe
  pinned-provider-missing-from-router-test
  (describe
    "a pin whose PROVIDER the router cannot serve is never re-homed onto another vendor"
    (let [;; openai-codex dropped at router build (expired credential); Copilot
          ;; advertises the very same `gpt-5.6-*` names.
          router
          {:providers [{:id :anthropic-coding-plan :models [{:name "claude-opus-5"}]}
                       {:id :github-copilot
                        :models [{:name "gpt-5.6-sol"} {:name "claude-opus-5"}]}]}

          forced
          #'turn/forced-routing-for-pref

          prepare
          #'turn/prepare-turn-context

          env
          {:db-info ::db :session-id "session-1" :router router}

          messages
          [{:role "user" :content "hello"}]]

      (it "forces NOTHING for the absent provider — Copilot never inherits the pick"
          (expect (= {} (forced router "openai-codex" "gpt-5.6-sol"))))
      (it "a pin that names NO provider still routes by model alone"
          (expect (= {:model "gpt-5.6-sol"} (forced router nil "gpt-5.6-sol"))))
      (it "the turn fails naming the pinned provider instead of calling another one"
          (with-redefs-fn {#'session-model/model-of (fn [& _]
                                                      {:provider "openai-codex"
                                                       :model "gpt-5.6-sol"})}
            #(let [thrown (try (prepare env messages {}) nil (catch Exception e e)) data
                   (ex-data thrown)] (expect (some? thrown)) (expect
                                                               (= :vis/pinned-provider-unavailable
                                                                  (:type data)))
               (expect (true? (:vis/user-error data))) (expect (str/includes? (ex-message thrown)
                                                                              "openai-codex"))
               (expect (str/includes? (ex-message thrown) "gpt-5.6-sol"))))))))

(defdescribe
  prepare-turn-model-preference-test
  (let [prepare
        #'turn/prepare-turn-context

        router
        {:providers [{:id :openai-codex :models [{:name "shared"} {:name "gpt-explicit"}]}
                     {:id :lmstudio :models [{:name "shared"} {:name "ornith"}]}]}

        env
        {:db-info ::db :session-id "session-1" :router router}

        messages
        [{:role "user" :content "hello"}]]

    (it "uses a persisted provider and model as one indivisible pin"
        (with-redefs-fn {#'session-model/model-of (fn [& _]
                                                    {:provider "lmstudio" :model "ornith"})}
          #(let [ctx (prepare env messages {})] (expect (= :lmstudio (:root-provider ctx)))
             (expect (= "ornith" (:root-model ctx))) (expect (= {:provider :lmstudio
                                                                 :model "ornith"
                                                                 :on-transient-error :hybrid}
                                                                (:routing ctx))))))
    (it "trims the persisted pin so the display root names the model that RAN"
        ;; The routing helpers trim; the display/cost root did not. A pref with
        ;; stray whitespace (a hand-edited DB row, a client that pads the field)
        ;; therefore BOUND "ornith" while the turn card named LM Studio's FIRST
        ;; model — a model that turn never ran.
        (with-redefs-fn {#'session-model/model-of (fn [& _]
                                                    {:provider "  lmstudio  " :model "  ornith  "})}
          #(let [ctx (prepare env messages {})] (expect (= :lmstudio (:root-provider ctx)))
             (expect (= "ornith" (:root-model ctx))) (expect (= {:provider :lmstudio
                                                                 :model "ornith"
                                                                 :on-transient-error :hybrid}
                                                                (:routing ctx))))))
    (it "honors a live-catalog model the pinned provider does not list statically"
        ;; What the pickers actually offer: `/v1/providers/:id/models` (the TUI's
        ;; "show all models", the companion's router dialog) lists the provider's
        ;; LIVE catalog, which is wider than vis.yml. Such a pick used to fall
        ;; through to the default model because the pinned provider's static
        ;; `:models` did not contain it.
        (with-redefs-fn {#'session-model/model-of (fn [& _]
                                                    {:provider "lmstudio" :model "qwen3-next-80b"})}
          #(let [ctx (prepare env messages {})] (expect (= :lmstudio (:root-provider ctx)))
             (expect (= "qwen3-next-80b" (:root-model ctx))) (expect (= {:provider :lmstudio
                                                                         :model "qwen3-next-80b"
                                                                         :on-transient-error
                                                                         :hybrid}
                                                                        (:routing ctx))))))
    (it "does not combine a caller model with the persisted provider"
        (with-redefs-fn {#'session-model/model-of (fn [& _]
                                                    {:provider "lmstudio" :model "shared"})}
          #(let [ctx (prepare env messages {:model "shared"})]
             ;; Both providers offer this model. An explicit model retains the
             ;; router's normal provider choice instead of borrowing LM Studio
             ;; from an unrelated persisted pair.
             (expect (= :openai-codex (:root-provider ctx))) (expect (= "shared" (:root-model ctx)))
             (expect (= {:model "shared" :on-transient-error :hybrid} (:routing ctx))))))
    ;; Regression, issue #154: a queued route snapshot lost its provider before engine dispatch.
    (it "uses an explicit provider + model snapshot without consulting the current session pin"
        (with-redefs-fn {#'session-model/model-of (fn [& _]
                                                    (throw (ex-info "must not read changed pin"
                                                                    {})))}
          #(let [ctx (prepare env messages {:provider "lmstudio" :model "shared"})]
             (expect (= :lmstudio (:root-provider ctx))) (expect (= "shared" (:root-model ctx)))
             (expect (= {:provider :lmstudio :model "shared" :on-transient-error :hybrid}
                        (:routing ctx))))))))

;; Regression, issue #154 follow-up, session ff83edc9-247d-4f04-9fab-3dd7072d5a34:
  ;; a manually selected fallback exhausted its quota and its hard pin kept the configured primary out.
(defdescribe
  selected-provider-fallback-order-test
  (it
    "tries the session pick first, then wraps to the configured primary"
    (let [router
          (svar/make-router [{:id :openai-codex
                              :api-key "test"
                              :base-url "https://openai.example.com"
                              :models [{:name "gpt-5.6-sol"}]}
                             {:id :anthropic-coding-plan
                              :api-key "test"
                              :base-url "https://anthropic.example.com"
                              :models [{:name "claude-fable-5-1"}]}]
                            {:rate-limit {:same-provider-delays-ms []
                                          :fallback-after-ms 0
                                          :fallback-provider? true}})

          env
          {:db-info ::db :session-id "session-1" :router router}

          messages
          [{:role "user" :content "continue"}]

          calls
          (atom [])]

      (with-redefs-fn {#'session-model/model-of (fn [& _]
                                                  {:provider "anthropic-coding-plan"
                                                   :model "claude-fable-5-1"})}
        #(let [ctx (#'turn/prepare-turn-context env messages {}) _
               (expect (= :hybrid (get-in ctx [:routing :on-transient-error]))) outcome
               (try (svar-router/with-provider-fallback
                      (:router ctx)
                      (:routing ctx)
                      (fn [provider model]
                        (swap! calls conj [(:id provider) (:name model)])
                        (if (= :anthropic-coding-plan (:id provider))
                          (throw (ex-info
                                   "Exceptional status code: 400"
                                   {:type :svar.core/http-error
                                    :status 400
                                    :body
                                    (str
                                      "{\"type\":\"error\",\"error\":{\"type\":"
                                      "\"invalid_request_error\",\"message\":"
                                      "\"Third-party apps now draw from your extra usage.\"}}")}))
                          {:api-usage {:total-tokens 1}})))
                    (catch Exception e e))] (expect (= [[:anthropic-coding-plan "claude-fable-5-1"]
                                                        [:openai-codex "gpt-5.6-sol"]]
                                                       @calls)) (expect (map? outcome)))))))

;; Regression, reported session b34c2a0f-3eff-4ab6-8b9c-bb0c8c7fbda5: the gateway freezes a turn
  ;; id in `submit-turn!` and names it in every `turn.*` event, cancel and forced terminal, and it
  ;; hands that id to the engine as `:session-turn-id`. The engine's own turn context dropped the
  ;; key, so the durable row was minted under a SECOND id: one submitted turn existed TWICE (the
  ;; gateway record the channels hold plus its persisted twin), and the trace behind the id the
  ;; channels hold answered nothing.
(defdescribe
  caller-frozen-turn-id-test
  (describe
    "a turn id the caller froze survives every engine hop down to the durable write"
    (let [prepare
          #'turn/prepare-turn-context

          run-phase
          #'turn/run-iteration-phase

          router
          {:providers [{:id :openai-codex :models [{:name "shared"}]}]}

          env
          {:db-info ::db :session-id "session-1" :router router}

          messages
          [{:role "user" :content "hello"}]

          captured-opts
          (fn [ctx]
            (let [seen (atom ::never-called)]
              (with-redefs-fn {#'turn/run-turn! (fn [_env _request opts]
                                                  (reset! seen opts)
                                                  {})}
                #(run-phase ctx))
              @seen))]

      (it "the iteration phase hands that id to run-turn!, which stores the durable row"
          (expect (= "frozen-turn-id"
                     (:session-turn-id (captured-opts {:environment {}
                                                       :user-request "hello"
                                                       :session-turn-id "frozen-turn-id"})))))
      (it "a direct engine caller that froze no id leaves the key absent, so one is minted"
          (let [ctx (prepare env messages {:model "shared"})]
            (expect (nil? (:session-turn-id ctx)))
            (expect (not (contains? (captured-opts (assoc ctx :environment {}))
                                    :session-turn-id))))))))

(defdescribe
  context-overflow-terminal-breaker-test
  "Typed context overflow must never be fed back into an unreachable next model call."
  (let [overflow-ex
        (fn overflow-ex ([input max-input source] (overflow-ex :svar.tokens/context-overflow input
                                                    max-input source)) ([type input max-input
                                                                         source]
                                                                        (ex-info "Context overflow"
                                                                          {:type type
                                                                           :source source
                                                                           :model "claude-fable-5"
                                                                           :input-tokens input
                                                                           :max-input-tokens
                                                                           max-input
                                                                           :overflow
                                                                           (when (and input
                                                                                   max-input)
                                                                             (- input
                                                                               max-input))})))

        ctx
        {:iteration 1 :messages [] :routing {} :reasoning-level nil}]

    (doseq [[label type input max-input source]
            [["extreme preflight" :svar.tokens/context-overflow 81325 8192 :preflight]
             ["exact limit edge" :svar.tokens/context-overflow 8193 8192 :preflight]
             ["marginal preflight" :svar.tokens/context-overflow 9000 8192 :preflight]
             ["provider-confirmed" :svar.tokens/context-overflow 200001 200000 :provider]
             ["unmeasured provider overflow" :svar.tokens/context-overflow nil nil :provider]
             ;; The type svar's `ask-code!` PREFLIGHT guard actually throws. VIS matched
             ;; only the `tokens` variant, so this one skipped every overflow handler:
             ;; a 1.44M-of-1M-token session fed the overflow back for three iterations
             ;; (each retry ~180 tokens BIGGER) and died with a bogus provider card.
             ["ask-code! preflight guard" :svar.core/context-overflow 1437952 1000000 :preflight]
             ["ask-code! guard, marginal" :svar.core/context-overflow 9000 8192 :preflight]]]
      (it (str label " is terminal")
          (let [result (loop-errors/handle-iteration-exception!
                         (overflow-ex type input max-input source)
                         ctx)]
            (expect (contains? result :com.blockether.vis.internal.loop.errors/iteration-error))
            (expect (true? (:com.blockether.vis.internal.loop.errors/fatal-iteration-error
                             result))))))
    (it "preserves typed details for the error card and diagnostics"
        (let [result
              (loop-errors/handle-iteration-exception! (overflow-ex 210000 200000 :provider) ctx)

              data
              (get-in result [:com.blockether.vis.internal.loop.errors/iteration-error :data])]

          (expect (= :svar.tokens/context-overflow (:type data)))
          (expect (= 210000 (:input-tokens data)))
          (expect (= 200000 (:max-input-tokens data)))
          (expect (= :provider (:source data)))))
    (it "does not make unrelated model errors terminal"
        (let [result (loop-errors/handle-iteration-exception! (ex-info "NameError: nope"
                                                                       {:type :vis/eval-error})
                                                              ctx)]
          (expect (not (:com.blockether.vis.internal.loop.errors/fatal-iteration-error result)))))))

;; Issue #403: the error card names the Vis query id, the key of the request's log rows.
(defdescribe iteration-error-log-id-test
             (it "keeps the Vis query id on the iteration failure"
                 (let [result (loop-errors/handle-iteration-exception!
                                (ex-info "Exceptional status code: 503" {:status 503})
                                {:iteration 0 :messages [] :log-id "q-403"})]
                   (expect (= "q-403"
                              (get-in result [::loop-errors/iteration-error :data :log-id]))))))

(defdescribe
  request-attempt-test
  "A context-overflow fold re-sends the request with the projection its recovery
   installed. Every provider retry, auth included, stays inside Svar's routed call."
  (let [request-with-retries
        @#'iteration/request-with-retries

        attempt
        {:extra-body {"max_tokens" 100} :env :env}]

    (it "answers the first real result without re-sending"
        (let [sent
              (atom [])

              send!
              (fn [attempt]
                (swap! sent conj attempt)
                {:result {:answer "done"} :env [:env 0]})]

          (expect (= {:answer "done"} (request-with-retries send! attempt)))
          (expect (= [attempt] @sent))))
    (it
      "re-sends after each context-overflow fold with the env that fold installed"
      (let [sent
            (atom [])

            results
            [::iteration/retry-context-overflow ::iteration/retry-context-overflow {:answer "done"}]

            send!
            (fn [attempt]
              (let [n (count @sent)]
                (swap! sent conj attempt)
                {:result (nth results n) :env [:env n]}))]

        (expect (= {:answer "done"} (request-with-retries send! attempt)))
        (expect (= [attempt (assoc attempt :env [:env 0]) (assoc attempt :env [:env 1])] @sent))))))

(defdescribe
  halted-turn-test
  "Before each iteration the loop asks `halted-turn` whether the turn stops there."
  (let [halted-turn
        @#'iteration/halted-turn

        turn-for
        (fn [env cancelled?]
          {:environment env
           :cancel-atom (atom cancelled?)
           :goal-at-turn-start nil
           :accounting-atom (atom (accounting/initial-usage nil))
           :turn-pricing (accounting/pricing "gpt-x" :openai nil nil)})]

    (it "ends a cancelled turn with its trace and iteration count"
        (let [env (loop-env/create-environment ::router {:db :memory})]
          (try (let [result (halted-turn (turn-for env true) {:iteration 2 :trace [:step]})]
                 (expect (= :cancelled (:status result)))
                 (expect (= [:step] (:trace result)))
                 (expect (= 2 (:iteration-count result))))
               (finally (loop-env/dispose-environment! env)))))
    (it "answers nil so the loop runs the iteration"
        (let [env (loop-env/create-environment ::router {:db :memory})]
          (try (expect (nil? (halted-turn (turn-for env false) {:iteration 0 :trace []})))
               (finally (loop-env/dispose-environment! env)))))))

(defdescribe
  stream-watchdog-terminal-error-test
  "Stream watchdog failures that reach here have spent Svar's bounded stream
   recovery and fallback policy. They must end the turn instead of becoming
   visible model-feedback iterations."
  (let [ctx {:iteration 5 :messages [] :routing {} :reasoning-level nil}]
    (doseq [error-type [:svar.core/stream-cancelled :svar.core/stream-ttft-timeout
                        :svar.core/stream-idle-timeout :svar.core/stream-semantic-timeout]]
      (it (str error-type " is fatal and cannot create a duplicate next iteration")
          (let [result (loop-errors/handle-iteration-exception!
                         (ex-info "Terminal stream watchdog failure" {:type error-type})
                         ctx)]
            (expect (contains? result :com.blockether.vis.internal.loop.errors/iteration-error))
            (expect (true? (:com.blockether.vis.internal.loop.errors/fatal-iteration-error
                             result))))))))

(defdescribe
  cancelled-turn-log-test
  ;; A stop interrupts the provider call. The problem log recorded each one as a
  ;; provider infrastructure error, next to a turn that ended as cancelled.
  (let [level (fn [ctx]
                (:level (tel/with-signal (loop-errors/handle-iteration-exception!
                                           (ex-info "Stream cancelled by caller."
                                                    {:type :svar.core/stream-cancelled})
                                           ctx))))]
    (it "records the interrupt of a cancelled turn below the problem levels"
        (expect (= :info (level {:iteration 5 :messages [] :cancelled? true})))
        (expect (= :error (level {:iteration 5 :messages []}))))))

(defn- anthropic-sse-event
  [type payload]
  (str "event: " type "\ndata: " (json/write-json-str (assoc payload "type" type)) "\n\n"))

(defn- anthropic-answer-stream
  "A complete Anthropic Messages SSE reply carrying one text block."
  [text]
  (str (anthropic-sse-event "message_start"
                            {"message" {"id" "msg_stub"
                                        "type" "message"
                                        "role" "assistant"
                                        "model" "model"
                                        "content" []
                                        "stop_reason" nil
                                        "usage" {"input_tokens" 1 "output_tokens" 0}}})
       (anthropic-sse-event "content_block_start"
                            {"index" 0 "content_block" {"type" "text" "text" ""}})
       (anthropic-sse-event "content_block_delta"
                            {"index" 0 "delta" {"type" "text_delta" "text" text}})
       (anthropic-sse-event "content_block_stop" {"index" 0})
       (anthropic-sse-event "message_delta"
                            {"delta" {"stop_reason" "end_turn" "stop_sequence" nil}
                             "usage" {"output_tokens" 5}})
       (anthropic-sse-event "message_stop" {})))

(defn- start-messages-stub!
  "Real loopback Anthropic-style `/v1/messages` endpoint, the dialect the helper's
   `:lmstudio` provider speaks. `behavior` maps the 1-based request number to
   `[:stall ms]` (accept the POST, send NO response header for `ms`),
   `[:reject status]` (an Anthropic error body with that HTTP status) or
   `[:answer text]` (a complete SSE reply). Returns
   `{:base-url :requests :api-keys :stop!}`; `requests` counts POSTs that reached the
   server, and `api-keys` keeps the credential each of them carried."
  [behavior]
  (let [requests
        (atom 0)

        api-keys
        (atom [])

        server
        (HttpServer/create (InetSocketAddress. "127.0.0.1" 0) 0)

        executor
        (Executors/newCachedThreadPool)]

    (.createContext
      server
      "/v1/messages"
      (reify
        HttpHandler
          ;; Hinting the PARAMETER makes the compiler refuse the void
          ;; `handle`; hint a local instead.
          (handle [_ e]
            (let [^HttpExchange exchange
                  e

                  n
                  (swap! requests inc)

                  api-key
                  (let [headers (.getRequestHeaders exchange)]
                    (or (.getFirst headers "x-api-key")
                        (some-> (.getFirst headers "Authorization")
                                (str/replace #"^Bearer " ""))))

                  [mode arg]
                  (behavior n)]

              (swap! api-keys conj api-key)
              (try (with-open [_ (.getRequestBody exchange)]
                     (case mode
                       :stall
                       (do (Thread/sleep (long arg)) (.sendResponseHeaders exchange 503 -1))

                       :reject
                       (let [body (.getBytes (str "{\"type\":\"error\",\"error\":{\"type\":"
                                                  "\"authentication_error\",\"message\":"
                                                  "\"invalid x-api-key\"}}")
                                             "UTF-8")]
                         (.add (.getResponseHeaders exchange) "Content-Type" "application/json")
                         (.sendResponseHeaders exchange (int arg) (alength body))
                         (with-open [out (.getResponseBody exchange)]
                           (.write out body)))

                       :answer
                       (do (.add (.getResponseHeaders exchange) "Content-Type" "text/event-stream")
                           (.sendResponseHeaders exchange 200 0)
                           (with-open [out (.getResponseBody exchange)]
                             (.write out (.getBytes (anthropic-answer-stream arg) "UTF-8"))
                             (.flush out)))))
                   (catch Throwable _ nil)
                   (finally (.close exchange)))
              nil))))
    ;; The stalled handler holds its thread for the whole stall: the retry must be
    ;; served concurrently, never queued behind the request it replaces.
    (.setExecutor server executor)
    (.start server)
    {:base-url (str "http://127.0.0.1:" (.getPort (.getAddress server)) "/v1")
     :requests requests
     :api-keys api-keys
     :stop! (fn []
              (.stop server 0)
              (.shutdownNow executor))}))

(defdescribe
  provider-ttft-recovery-real-router-test
  ;; Regression, issue #210: a provider accepted the POST and sent no response
  ;; header for the whole TTFT budget. Svar's typed watchdog fired, the retry
  ;; backoff died with `sleep interrupted` because the router had re-armed the
  ;; interrupt the watchdog already consumed, and the autonomous goal was paused
  ;; with a generic notice. This drives the REAL Svar router over a loopback HTTP
  ;; stub - no mocked `ask-code!` - through Svar's nonzero stream-recovery wait,
  ;; so the interrupt boundary and Vis' handling of the re-send are what is tested.
  (doseq [[label behavior expected-status expected-requests]
          [["retries once after a pre-header TTFT timeout and finishes on the second request"
            (fn [n]
              (if (= 1 n) [:stall 5000] [:answer "Recovered after the timeout."])) :success 2]
           ["exhausts its retry budget when every request stalls and names the cause"
            (fn [_]
              [:stall 5000]) :error 3]]]
    (it
      label
      (let [warming? (atom true)
            {:keys [base-url requests stop!]} (start-messages-stub!
                                                (fn [n]
                                                  (if @warming? [:answer "Ready."] (behavior n))))
            ;; NONZERO recovery wait: a leaked interrupt would abort Svar's sleep.
            router (svar/make-router [{:id :lmstudio
                                       :api-key "test"
                                       :base-url base-url
                                       :models [{:name "model" :context 200000}]}]
                                     {:stream-recovery-delays-ms [25 25]})
            environment (loop-env/create-environment router {:db :memory})
            db (:db-info environment)
            sid (:session-id environment)
            ;; A one-request budget: the recovered answer is accounted exactly once
            ;; and the goal stops on its budget instead of pausing on a failure.
            goal (goals/set-goal! db sid "Finish the loopback recovery drill" 1)
            chunks (atom [])
            provider-errors (atom [])
            ask-code! svar/ask-code!]

        (try
          ;; Issue #210 tests a stalled POST, not cold HTTP/SSE initialization.
          ;; Warm the same real router before arming the short watchdog budget;
          ;; otherwise a slow JVM can spend a retry before any POST reaches the stub.
          (expect (= "Ready."
                     (:content (svar/ask-code! router
                                               {:messages [{:role "user"
                                                            :content "Warm the transport."}]
                                                :tools []
                                                :on-chunk (fn [_])
                                                :ttft-timeout-ms 5000
                                                :idle-timeout-ms 5000
                                                :semantic-timeout-ms 5000}))))
          (expect (= 1 @requests))
          (reset! requests 0)
          (reset! warming? false)
          (let [result (with-redefs-fn
                         {#'svar/session-capability (constantly nil)
                          #'loop-router/provider-network-policy
                          (fn [_ _]
                            ;; First-output deadline = 1000 + 1000 ms.
                            ;; Leave scheduling headroom while keeping
                            ;; the stall longer than either watchdog.
                            {:ttft-timeout-ms 1000 :idle-timeout-ms 1000 :semantic-timeout-ms 1000})
                          ;; Observe the real router's errors, not its logger or UI wrapper.
                          #'svar/ask-code!
                          (fn [router opts]
                            (try (ask-code! router opts)
                                 (catch Exception e (swap! provider-errors conj e) (throw e))))}
                         #(#'turn/run-normal-turn!
                            environment
                            "loopback recovery"
                            {:hooks {:on-chunk (fn [chunk]
                                                 (swap! chunks conj chunk))}}))
                retries (filter #(= :no-response (get-in % [:event :reason])) @chunks)
                goal-after (goals/check-goal environment)
                row (first (filter #(= (:session-turn-id result) (:id %))
                                   (persistance/db-list-session-turns db sid)))]

            (expect (= expected-status (:status result)))
            (expect (= expected-requests @requests))
            (expect (= (dec expected-requests) (count retries)))
            ;; Svar re-sends inside one call, so only an exhausted recovery reaches
            ;; Vis, and it names the TTFT watchdog, not a generic cancellation.
            (expect (= (if (= :success expected-status) 0 1) (count @provider-errors)))
            (expect (every? (fn [error]
                              (some #(= :svar.core/stream-ttft-timeout (:type (ex-data %)))
                                    (take-while some? (iterate ex-cause error))))
                            @provider-errors))
            ;; The watchdog's own interrupt never reaches the caller.
            (expect (false? (.isInterrupted (Thread/currentThread))))
            (if (= :success expected-status)
              (do (expect (some #(str/includes? (str %) "Recovered after the timeout.") @chunks))
                  ;; The retried request counts once; nothing paused the goal.
                  (expect (= "budget_limited" (get goal-after "status")))
                  (expect (= 1 (get goal-after "iterations_used")))
                  (expect (= (get goal "version") (get goal-after "version")))
                  ;; A goal halt ends the loop with `:status :success`; the row must still
                  ;; settle with a CHECK-valid outcome instead of staying `:running` (#211).
                  (expect (= :done (:status row)))
                  (expect (= :complete (:prior-outcome row))))
              (let [card (first (:answer result))]
                (expect (= "error" (get card "type")))
                (expect (= :error (:status row)))
                ;; The error card names the cause; the goal records only that it paused.
                (expect (seq (get card "message")))
                (expect (= "paused" (get goal-after "status")))
                (expect (not (contains? goal-after "reason"))))))
          (finally (stop!) (loop-env/dispose-environment! environment)))
        ;; The abandoned attempts' watchdogs outlive the turn. Their deadline must
        ;; never interrupt this thread now that it runs the next work.
        (let [landed (atom [])
              t0 (System/nanoTime)]

          (while (< (- (System/nanoTime) t0) 3000000000)
            (try (Thread/sleep 100)
                 (catch InterruptedException _
                   (swap! landed conj (quot (- (System/nanoTime) t0) 1000000)))))
          (expect (= [] @landed)))))))

(defdescribe auth-then-stream-recovery-budget-test
             ;; Auth refresh and stream recovery once spent ONE per-iteration counter: after a
             ;; single forced OAuth refresh the first watchdog retry already announced its last
             ;; try, and the second stalled request failed the turn. Svar now owns both, the
             ;; credential re-send and the stream recovery schedule, each on its own budget.
             (it
               "keeps both stream recoveries after a credential re-send"
               (let [warming?
                     (atom true)

                     {:keys [base-url requests stop!]}
                     (start-messages-stub! (fn [n]
                                             (cond @warming? [:answer "Ready."]
                                                   (= n 1) [:reject 401]
                                                   (<= n 3) [:stall 5000]
                                                   :else [:answer "Recovered after two stalls."])))

                     router
                     (svar/make-router [{:id :lmstudio
                                         :api-key "test"
                                         :base-url base-url
                                         :models [{:name "model" :context 200000}]}]
                                       {:stream-recovery-delays-ms [25 25]})

                     environment
                     (loop-env/create-environment router {:db :memory})

                     chunks
                     (atom [])

                     refreshes
                     (atom [])

                     ask-code!
                     svar/ask-code!]

                 (try (goals/set-goal! (:db-info environment)
                                       (:session-id environment)
                                       "Finish the auth and stall drill"
                                       1)
                      ;; Warm the real router before arming the short watchdog budget (see #210).
                      (expect (= "Ready."
                                 (:content (ask-code! router
                                                      {:messages [{:role "user"
                                                                   :content "Warm the transport."}]
                                                       :tools []
                                                       :on-chunk (fn [_])
                                                       :ttft-timeout-ms 5000
                                                       :idle-timeout-ms 5000
                                                       :semantic-timeout-ms 5000}))))
                      (reset! requests 0)
                      (reset! warming? false)
                      (let [result
                            (with-redefs-fn {#'loop-router/provider-network-policy
                                             (fn [_ _]
                                               {:ttft-timeout-ms 1000
                                                :idle-timeout-ms 1000
                                                :semantic-timeout-ms 1000})
                                             ;; The stub rejects the first request. Its provider counts as
                                             ;; command-backed and the forced refresh succeeds, so Svar re-sends
                                             ;; with the credential that Vis' refresher hands back.
                                             #'config/command-backed? #(= :lmstudio %)
                                             #'loop-router/try-refresh-provider-token!
                                             (fn [pid rejected]
                                               (swap! refreshes conj [pid rejected])
                                               true)}
                              #(#'turn/run-normal-turn!
                                 environment
                                 "auth then stalls"
                                 {:hooks {:on-chunk (fn [chunk]
                                                      (swap! chunks conj chunk))}}))

                            attempts-by-reason
                            (fn [reason]
                              (into []
                                    (comp (filter #(= reason (get-in % [:event :reason])))
                                          (map #(get-in % [:event :attempt])))
                                    @chunks))]

                        (expect (= :success (:status result)))
                        (expect (= 4 @requests))
                        (expect (= [[:lmstudio "test"]] @refreshes))
                        (expect (= [1] (attempts-by-reason :authentication)))
                        (expect (= [1 2] (attempts-by-reason :no-response))))
                      (finally (stop!) (loop-env/dispose-environment! environment))))))

(defdescribe
  reasoning-only-stream-no-replay-test
  ;; Streamed text alone is replayed; see `stream-replay-after-output-test`.
  (doseq [phase [:form-start :tool-start :form-result]]
    (it (str "does not replay after " (name phase))
        (let [environment (loop-env/create-environment (helper-router :lmstudio nil) {:db :memory})
              tid (persistance/db-store-session-turn! (:db-info environment)
                                                      {:parent-session-id (:session-id environment)
                                                       :user-request "do not replay"})
              calls (atom 0)
              chunks (atom [])]

          (try
            (let [result
                  (with-redefs-fn {#'iteration/run-iteration
                                   (fn [_ _ opts]
                                     (swap! calls inc)
                                     ((:on-chunk opts) {:phase phase :iteration 1 :delta "started"})
                                     (throw (ex-info "Stream ended before terminal marker."
                                                     {:type :svar.core/stream-truncated})))}
                    #(iteration/iteration-loop environment
                                               "do not replay"
                                               {:session-turn-id tid
                                                :hooks {:on-chunk (fn [chunk]
                                                                    (swap! chunks conj chunk))}}))]
              (expect (= :error (:status result)))
              (expect (= 1 @calls))
              (expect (empty? (filter #(= :provider-retry-reset (:phase %)) @chunks))))
            (finally (loop-env/dispose-environment! environment)))))))

(defdescribe
  provider-unavailable-is-terminal-test
  ;; Regression, issue #105: Vis used to retry svar's terminal provider-unavailable
  ;; result three more times, stacking a second retry ladder above svar.
  (it "surfaces svar's provider-unavailable result without an outer Vis retry"
      (let [ctx
            {:iteration 1 :messages [] :routing {} :reasoning-level nil}

            result
            (loop-errors/handle-iteration-exception!
              (ex-info "Provider unavailable" {:type :svar.llm/provider-unavailable :status 503})
              ctx)]

        (expect (contains? result :com.blockether.vis.internal.loop.errors/iteration-error))
        (expect (true? (:com.blockether.vis.internal.loop.errors/fatal-iteration-error result))))))

;; The reply is ONE program: multiple fences a provider splits out collapse to a
  ;; single code-entry so the form cap spans the whole reply and r["…/fF"] numbers
  ;; continuously (no per-fence f1 collision).
(defdescribe code-entries-preflight-merge-test
             (it "collapses multiple fenced blocks into ONE code-entry = the normalized concat"
                 (let [pre
                       (@#'iteration/code-entries-preflight
                        2
                        [{:source "rg(1)" :lang "python"} {:source "cat(2)" :lang "python"}])

                       entries
                       (:code-entries pre)]

                   (expect (= 1 (count entries)))
                   (expect (= "rg(1)\n\ncat(2)" (:expr (first entries))))))
             (it "leaves a single fenced block untouched"
                 (let [entries (:code-entries (@#'iteration/code-entries-preflight
                                               1
                                               [{:source "rg(1)" :lang "python"}]))]
                   (expect (= 1 (count entries)))
                   (expect (= "rg(1)" (:expr (first entries))))))
             (it "joins identical id-less blocks as written instead of guessing a stutter"
                 (let [entries (:code-entries (@#'iteration/code-entries-preflight
                                               2
                                               [{:source "rg(1)" :lang "python"}
                                                {:source "rg(1)" :lang "python"}]))]
                   (expect (= 1 (count entries)))
                   (expect (= "rg(1)\n\nrg(1)" (:expr (first entries)))))))

;; The model-facing disclosure: a trimmed iteration tells the model what dropped.
(defdescribe
  literal-code-block-error-test
  ;; The guard's comment-only branch parses inside the SESSION's own CPython
  ;; context (post one-context consolidation), so the test threads a real
  ;; context through — built lazily ONCE for the block.
  (let [ctx
        (delay (:python-context (tpc/new-context {})))

        err
        (fn [expr]
          (#'direct-exec/literal-code-block-error @ctx expr))]

    (it "a bare string program is rejected and points at native answering, not :answer/:code"
        (let [m (err "\"just prose\"")]
          (expect (some? m))
          (expect (str/includes? m "py3"))
          (expect (not (str/includes? m ":answer")))))
    (it "a comment-only block references `#` (Python), not `;;`/`#_`"
        (let [m (err "# only a comment")]
          (expect (some? m))
          (expect (str/includes? m "#"))
          (expect (not (str/includes? m ";;")))))))

(defdescribe only-python-execution-is-advertised-test
             ;; ONE tool reaches the provider. Every other capability is already a bare Python
             ;; name inside that sandbox — found with `apropos(pattern)`, read with `doc(name)`,
             ;; called from inside a block — so a second JSON schema advertises a door the
             ;; model can open anyway and charges for it on every single request.
             (it
               "advertises exactly one tool, and it is py3"
               (let [tools
                     (@#'transcript/model-facing-tools)

                     tool
                     (first tools)]

                 (expect (= ["py3"] (mapv :name tools)))
                 ;; No extension can add a tool: `model-facing-tools` does not take extensions
                 ;; at all any more, which is the proof rather than an assertion about them.
                 (expect (= 1 (count tools)))
                 ;; Regression: `github-copilot`/`gpt-5.6-terra` 400ed the WHOLE request over a
                 ;; `:strict true` flag Vis derived from Anthropic's own grammar subset, so every
                 ;; turn failed before a token. The one tool is advertised unconstrained.
                 (expect (not-any? :strict tools))
                 ;; The raw-result contract is FOLDED into the description exactly once, and the
                 ;; separate `:result` key never reaches a provider.
                 (expect (= 1 (count (re-seq #"Raw result:" (:description tool)))))
                 (expect (not (contains? tool :result)))
                 ;; One tool, one argument: the whole model-facing schema surface.
                 (expect (= {:type "object"
                             :properties {"code" {:type "string" :description "Python source."}}
                             :required ["code"]
                             :additionalProperties false}
                            (:schema tool)))
                 ;; User decision: the tool states only what it runs and returns. The working rules
                 ;; live in the core prompt, the shell handle in `sandbox-shims` and the descriptor
                 ;; limit on the `python-sandbox` page.
                 (doseq [fact ["Run Python in the session sandbox" "The block runs as a script"
                               "plain Python name"
                               ;; The sandbox has ONE success channel. The runtime used to hand a
                               ;; bare trailing expression's value back as a second result.
                               "Only the `print(...)` output"
                               "an unprinted value does not come back" "An error always shows"]]
                   (expect (str/includes? (:description tool) fact) fact))
                 (doseq [gone ["Files:" "Network:" "`sh.logs()`" "VIS_PY_MAX_OPEN_FILES"]]
                   (expect (not (str/includes? (:description tool) gone)) gone)))))

;; ── post-refresh propagation backoff (gateway-wide OAuth-401 storm guard) ──
(def ^:private auth-last-refreshed (deref #'auth-health/last-refreshed))

(def ^:private note-provider-request-ok! (deref #'loop-router/note-provider-request-ok!))

(def ^:private AUTH_PROPAGATION_WINDOW_MS (deref #'auth-health/AUTH_PROPAGATION_WINDOW_MS))

(defdescribe
  auth-rejection-notes-test
  "Svar owns auth recovery: it re-sends with refreshed credentials and then applies
   `:on-auth-error`. Vis remembers which providers Svar left for their credentials,
   so a dead credential stays excluded after the request ends."
  (let [cooldown @#'auth-health/cooldowns]
    (it "starts one cooldown for every provider Svar left for its credentials"
        (try (reset! cooldown {})
             (expect (= #{:rbi-genai :openai}
                        (loop-router/note-auth-rejections!
                          [{:event/type :llm.routing/provider-retry
                            :reason :authentication
                            :provider :rbi-genai}
                           {:event/type :llm.routing/provider-fallback
                            :reason :authentication
                            :from-provider "rbi-genai"}
                           {:event/type :llm.routing/provider-fallback
                            :reason :transient-error
                            :from-provider :anthropic}]
                          #{:rbi-genai :openai})))
             (expect (= #{:rbi-genai :openai} (:cooled-providers (auth-health/cooldown-metrics))))
             (expect (= 1 (:hits (get @cooldown :rbi-genai))))
             (finally (reset! cooldown {}))))
    (it "notes nothing when Svar re-sent to the same provider or left none"
        (try (reset! cooldown {})
             (expect (= #{} (loop-router/note-auth-rejections! nil nil)))
             (expect (= #{}
                        (loop-router/note-auth-rejections! [{:event/type :llm.routing/provider-retry
                                                             :reason :authentication
                                                             :provider :rbi-genai}]
                                                           nil)))
             (expect (= {} @cooldown))
             (finally (reset! cooldown {}))))))

(defdescribe
  auth-cooldown-routing-test
  "A 401 fallback must OUTLIVE its iteration. The rescue route lives in a
   per-iteration atom, so before the cooldown every next iteration re-sent to the
   dead provider: 20 401s and 19 fallbacks in a quarter of an hour (issue #82)."
  (it "keeps a released provider excluded on the NEXT iteration and re-admits it on success"
      (let [cooldown
            @#'auth-health/cooldowns

            note!
            auth-health/note-failure!

            request-ok!
            @#'loop-router/note-provider-request-ok!

            apply-cooldown
            loop-router/apply-auth-recovery-routing

            base
            {:on-transient-error :fallback-model-in-the-same-provider}]

        (try (reset! cooldown {})
             ;; Iteration 1 exhausts auth recovery and falls back: FIRST trip, warns.
             (expect (= true (note! :rbi-genai)))
             ;; A repeat inside the window is not a first trip (logged at :debug).
             (expect (= false (note! :rbi-genai)))
             ;; Iteration 2 therefore STARTS with the dead provider released.
             (expect (= {:on-transient-error :fallback-model-in-the-same-provider
                         :on-auth-error :fallback-provider
                         :exclude-providers #{:rbi-genai}}
                        (apply-cooldown base)))
             ;; An accepted request (re-login, rotated key) re-admits it immediately.
             (request-ok! {:provider :rbi-genai} {:llm-provider :rbi-genai})
             (expect (= (assoc base :on-auth-error :fallback-provider) (apply-cooldown base)))
             (finally (reset! cooldown {})))))
  (it "expires with the window and releases even an explicitly pinned provider"
      (let [cooldown
            @#'auth-health/cooldowns

            apply-cooldown
            loop-router/apply-auth-recovery-routing

            now
            (System/currentTimeMillis)]

        (try
          ;; A lapsed window releases routing, but the STRIKE record survives it: the
          ;; next rejection has to escalate rather than restart at the base window
          ;; (issue #154). Only a record lapsed for longer than the ceiling is pruned.
          (reset! cooldown {:rbi-genai {:until (- now 1) :since (- now 60000) :hits 3 :strikes 3}})
          (expect (= {:on-auth-error :fallback-provider} (apply-cooldown {})))
          (expect (= 3 (:strikes (get @cooldown :rbi-genai))))
          (reset! cooldown {:rbi-genai
                            {:until (- now 7200000) :since (- now 7260000) :hits 3 :strikes 3}})
          (expect (= {:on-auth-error :fallback-provider} (apply-cooldown {})))
          (expect (= {} @cooldown))
          ;; A pin does NOT outrank the cooldown: every main turn is pinned, so the
          ;; old exemption exempted every turn (see `auth-cooldown-storm-test`).
          (reset! cooldown {:rbi-genai {:until (+ now 60000) :since now :hits 1}})
          (expect (= {:on-auth-error :fallback-provider :exclude-providers #{:rbi-genai}}
                     (apply-cooldown {:provider :rbi-genai :model "m"})))
          ;; A pin on a HEALTHY provider survives, with the cooled peer excluded around it.
          (expect (= {:provider :openai
                      :on-auth-error :fallback-provider
                      :exclude-providers #{:rbi-genai}}
                     (apply-cooldown {:provider :openai})))
          (finally (reset! cooldown {})))))
  (it "reports the cooldown for observability"
      (let [cooldown @#'auth-health/cooldowns]
        (try (reset! cooldown {})
             (auth-health/note-failure! :rbi-genai)
             (let [metrics (auth-health/cooldown-metrics)]
               (expect (= #{:rbi-genai} (:cooled-providers metrics)))
               (expect (= 300000 (:cooldown-ms metrics)))
               (expect (= 1 (:hits (get (:cooldowns metrics) :rbi-genai))))
               ;; The ceiling is part of the snapshot: an escalating window is only
               ;; readable if the reader knows where it stops.
               (expect (= 3600000 (:cooldown-max-ms metrics)))
               (expect (= 1 (:strikes (get (:cooldowns metrics) :rbi-genai)))))
             (finally (reset! cooldown {}))))))

;; Regression, issue #114: vis logged `Provider auth recovery exhausted; falling back
  ;; {:cooldown-ms 300000}` and then re-probed the very same dead credential ~12-16s
  ;; later, minting a fresh OAuth token on every single iteration. Two holes fed the
  ;; storm: every MAIN turn is pinned to the active provider (`prepare-turn-context`
  ;; forces provider+model into `:routing`) and a pinned provider was EXEMPT from the
  ;; cooldown, so the exemption covered every real turn; and a turn RESCUED on a peer
  ;; cleared the DEAD provider's cooldown, because the accepted request was noted
  ;; against Vis' pre-call guess (the router HEAD = the pinned provider) instead of
  ;; the provider that actually answered.
(defdescribe
  auth-cooldown-storm-test
  "The logged cooldown must be ENFORCED: a dead credential is neither re-probed nor
   re-minted until the window elapses or the provider itself accepts a request."
  (let [cooldown
        @#'auth-health/cooldowns

        note!
        auth-health/note-failure!

        request-ok!
        @#'loop-router/note-provider-request-ok!

        apply-cooldown
        loop-router/apply-auth-recovery-routing

        released
        {:on-auth-error :fallback-provider :exclude-providers #{:rbi-genai}}]

    (it "releases a PINNED dead provider instead of re-probing it every iteration"
        (try
          (reset! cooldown {})
          (note! :rbi-genai)
          ;; Exactly what a depth-0 turn asks for: the active provider+model, pinned.
          (expect (= (assoc released :on-transient-error :fallback-model-in-the-same-provider)
                     (apply-cooldown {:provider :rbi-genai
                                      :model "gpt-5"
                                      :on-transient-error :fallback-model-in-the-same-provider})))
          ;; `:force-provider` is the same pin under another name.
          (expect (= released (apply-cooldown {:force-provider :rbi-genai :force-model "gpt-5"})))
          (finally (reset! cooldown {}))))
    (it "keeps the cooldown armed when a PEER served the turn"
        (try (reset! cooldown {})
             (note! :rbi-genai)
             ;; `resolved-model` is the pre-call guess (router head, i.e. the pin); only
             ;; the iteration result knows which provider actually answered.
             (request-ok! {:provider :rbi-genai :name "gpt-5"} {:llm-provider :openai})
             (expect (= #{:rbi-genai} (:cooled-providers (auth-health/cooldown-metrics))))
             (expect (= released (apply-cooldown {:provider :rbi-genai :model "gpt-5"})))
             ;; The provider that DID answer is re-admitted at once.
             (request-ok! {:provider :rbi-genai :name "gpt-5"} {:llm-provider :rbi-genai})
             (expect (= #{} (:cooled-providers (auth-health/cooldown-metrics))))
             (finally (reset! cooldown {}))))))

(defdescribe
  auth-rejection-cooldown-real-router-test
  ;; Regression, issue #82: once Svar's router had walked the fleet it threw
  ;; `Provider unavailable` with no status and no auth prose, so a ladder that read
  ;; only that wrapper took no cooldown and re-probed the dead provider on every
  ;; iteration. Svar names the providers it left in `:auth-failed` and in the routing
  ;; trace. This drives the REAL Svar router over a loopback stub, so the test covers
  ;; that contract instead of a hand-built error.
  (doseq [[label behavior expected-status expected-cooled]
          [["cools the provider it left when a peer rescues the request"
            (fn [n]
              (if (= 1 n) [:reject 401] [:answer "Rescued by the peer."])) :success #{:lmstudio}]
           ["cools every provider when all of them reject their credentials"
            (fn [_]
              [:reject 401]) :error #{:lmstudio :peer}]]]
    (it label
        (let [{:keys [base-url requests stop!]} (start-messages-stub! behavior)
              provider (fn [id]
                         {:id id
                          :api-style :anthropic
                          :api-key (str (name id) "-key")
                          :base-url base-url
                          :models [{:name "model" :context 200000}]})
              router (svar/make-router [(provider :lmstudio) (provider :peer)])
              environment (loop-env/create-environment router {:db :memory})
              cooldown @#'auth-health/cooldowns]

          (try
            (reset! cooldown {})
            (goals/set-goal! (:db-info environment)
                             (:session-id environment)
                             "Finish the auth rescue drill"
                             1)
            (let [result (#'turn/run-normal-turn! environment "rescue the request" {})]
              (expect (= expected-status (:status result)))
              (expect (= 2 @requests))
              (expect (= expected-cooled (:cooled-providers (auth-health/cooldown-metrics)))))
            (finally (reset! cooldown {}) (stop!) (loop-env/dispose-environment! environment)))))))

;; Regression, issue #154: a provider whose credentials had been dead for hours was
  ;; re-probed every five minutes forever, and the session's PICK never moved off it — so
  ;; the picker chip named a provider the session could not reach, every later turn re-pinned
  ;; it, and each turn paid a 401, a forced refresh and a fallback before rescuing itself.
(defdescribe
  auth-rescue-pick-move-test
  "A rescued turn must MOVE the session, not just survive: the pick follows the provider
   that actually answered, the surfaces are told why, and the dead credential is probed
   ever less often instead of on a fixed five-minute loop."
  (let [cooldown
        @#'auth-health/cooldowns

        note!
        auth-health/note-failure!

        request-ok!
        @#'loop-router/note-provider-request-ok!

        window
        @#'auth-health/cooldown-window-ms

        cooled
        auth-health/cooled

        move
        @#'loop-router/auth-rescue-pick-move

        reseat!
        @#'loop-router/reseat-pick-after-auth-rescue!

        ;; Exactly the shape the DB hands back: provider and model as strings.
        pinned
        {:provider "rbi-genai" :model "gpt-5"}

        served
        {:llm-provider :openai :llm-model "gpt-5.4"}]

    (it "moves the pick onto the provider that answered once the pinned one is cooled"
        (expect (= {:from {:provider "rbi-genai" :model "gpt-5"}
                    :to {:provider "openai" :model "gpt-5.4"}}
                   (move pinned served #{:rbi-genai}))))
    (it "leaves a pick alone when its provider is not the one that died"
        ;; A model-level or transient fallback is not a verdict on the credential; the
        ;; session keeps the pick the human made.
        (expect (nil? (move pinned served #{})))
        (expect (nil? (move pinned served #{:openai}))))
    (it "moves nothing when the session never pinned a provider"
        ;; Nothing on screen is wrong yet, and adopting a rescue as a pin would silently
        ;; narrow a session that had the whole fleet.
        (expect (nil? (move nil served #{:rbi-genai})))
        (expect (nil? (move {:provider "rbi-genai"} served #{:rbi-genai}))))
    (it "refuses to land on a peer that is itself serving a cooldown"
        (expect (nil? (move pinned served #{:rbi-genai :openai}))))
    (it "refuses a rescue route that names no model, which would CLEAR the pick"
        (expect (nil? (move pinned {:llm-provider :openai} #{:rbi-genai})))
        (expect (nil? (move pinned {:llm-provider :openai :llm-model "  "} #{:rbi-genai}))))
    (it "writes the new pick with its reason and returns the chunk that says why"
        (let [set-args
              (atom nil)

              switch-args
              (atom nil)]

          (try (reset! cooldown {})
               (note! :rbi-genai)
               (with-redefs [session-model/model-of
                             (fn [& _]
                               pinned)

                             session-model/set-model!
                             (fn [& args]
                               (reset! set-args (vec args)))

                             session-model/record-switch!
                             (fn [& args]
                               (reset! switch-args (vec args)))]

                 (expect (= {:from {:provider "rbi-genai" :model "gpt-5"}
                             :to {:provider "openai" :model "gpt-5.4"}}
                            (reseat! {:db-info :db :session-id "sess-1"} served)))
                 ;; The reason rides the write, so the broadcast can tell the surfaces why
                 ;; the chip changed under the user's hands.
                 (expect (= [:db "sess-1" "openai" "gpt-5.4" :authentication-fallback] @set-args))
                 (expect (= [:db "sess-1" {:provider "rbi-genai" :model "gpt-5"}
                             {:provider "openai" :model "gpt-5.4"} :authentication-fallback]
                            @switch-args)))
               (finally (reset! cooldown {})))))
    (it "touches nothing when the pick was never on the dead provider"
        (let [set-args (atom nil)]
          (try (reset! cooldown {})
               (note! :some-other-provider)
               (with-redefs [session-model/model-of (fn [& _]
                                                      pinned)
                             session-model/set-model! (fn [& args]
                                                        (reset! set-args (vec args)))
                             session-model/record-switch! (fn [& _])]

                 (expect (nil? (reseat! {:db-info :db :session-id "sess-1"} served)))
                 (expect (nil? @set-args)))
               (finally (reset! cooldown {})))))
    (it "announces the move on the live stream and in the turn's own routing trace"
        ;; Two different readers: the progress chunk is what a channel draws while the
        ;; turn runs, the trace event is what the finished turn's note explains from.
        (let [move {:from {:provider "rbi-genai" :model "gpt-5"}
                    :to {:provider "openai" :model "gpt-5.4"}}]
          (expect (= {:phase :provider-fallback
                      :iteration 3
                      :reason :authentication-fallback
                      :failed-provider "rbi-genai/gpt-5"
                      :new-provider "openai/gpt-5.4"
                      :event {:event/type :llm.routing/provider-fallback
                              :reason :authentication-fallback
                              :scope :session-pick
                              :from-provider "rbi-genai"
                              :from-model "gpt-5"
                              :to-provider "openai"
                              :to-model "gpt-5.4"}}
                     (@#'loop-router/pick-moved-chunk 3 move)))
          ;; `:scope :session-pick` keeps it out of the turn's own route summary: the
          ;; turn is still reported as having run where it ran.
          (expect (= {:selected {:provider "rbi-genai" :model "gpt-5"}
                      :actual {:provider "openai" :model "gpt-5.4"}
                      :fallback? true
                      :trace [(@#'loop-router/pick-move-event move)]}
                     (@#'transcript/llm-routing-summary
                      {:provider :rbi-genai :name "gpt-5"}
                      {:llm-provider :openai
                       :llm-model "gpt-5.4"
                       :llm-routing-trace [(@#'loop-router/pick-move-event move)]})))))
    (it "probes a credential that keeps failing ever less often, up to an hour"
        ;; The point of the escalation: a key nobody has fixed stops costing a 401 +
        ;; refresh + fallback every five minutes for the rest of the day.
        (expect (= [300000 600000 1200000 2400000] (mapv window [1 2 3 4])))
        (expect (= 3600000 (window 9)))
        (expect (= 3600000 (window 99)))
        ;; A first rejection, and anything malformed, still gets the base window.
        (expect (= 300000 (window nil))))
    (it "escalates across UNBROKEN strikes and forgets the streak once a request lands"
        (try (reset! cooldown {})
             (note! :rbi-genai)
             (expect (= 1 (:strikes (get @cooldown :rbi-genai))))
             ;; A window that lapsed without any success is still a strike: re-probing
             ;; found the credential just as dead.
             (swap! cooldown assoc-in [:rbi-genai :until] (- (System/currentTimeMillis) 1000))
             (expect (= #{} (cooled)))
             (note! :rbi-genai)
             (let [entry (get @cooldown :rbi-genai)]
               (expect (= 2 (:strikes entry)))
               (expect (= #{:rbi-genai} (cooled)))
               ;; Doubled, not restarted at the base window.
               (expect (< (+ (System/currentTimeMillis) 300000) (long (:until entry)))))
             ;; One accepted request is proof the credential works again: back to base.
             (request-ok! {:provider :rbi-genai :name "gpt-5"} {:llm-provider :rbi-genai})
             (note! :rbi-genai)
             (let [entry (get @cooldown :rbi-genai)]
               (expect (= 1 (:strikes entry)))
               (expect (>= (+ (System/currentTimeMillis) 300000) (long (:until entry)))))
             (finally (reset! cooldown {}))))
    (it "forgets a record whose window lapsed long ago instead of hoarding it"
        (try (reset! cooldown {})
             (note! :rbi-genai)
             (swap! cooldown assoc-in [:rbi-genai :until] (- (System/currentTimeMillis) 7200000))
             (expect (= #{} (cooled)))
             (expect (nil? (get @cooldown :rbi-genai)))
             (finally (reset! cooldown {}))))))

;; Regression, issue #154: nothing let a human REFUSE the rescue. Every automatic route
  ;; off the picked model — the cooldown exclusion, the post-refresh rescue, the refusal
  ;; switch — happened unasked, answered from a model they had not chosen, and started that
  ;; provider's prompt cache from cold for the rest of the session.
(defdescribe
  provider-fallback-toggle-test
  "`provider_fallback` is the human's call. Every automatic route off the session's pick
   asks it first, and an untouched install still rescues exactly as before."
  (let [cooldown
        @#'auth-health/cooldowns

        note!
        auth-health/note-failure!

        cooldown-routing
        loop-router/apply-auth-recovery-routing

        pin
        @#'loop-router/pin-routing-to-model

        pinned
        {:provider :rbi-genai :model "gpt-5"}]

    (it "drops a cooled pin and excludes the dead credential while fallback is allowed"
        (try (reset! cooldown {})
             (note! :rbi-genai)
             (let [routed (cooldown-routing pinned)]
               (expect (= #{:rbi-genai} (:exclude-providers routed)))
               (expect (= :fallback-provider (:on-auth-error routed)))
               (expect (nil? (:provider routed))))
             (finally (reset! cooldown {}))))
    (it "leaves the pin exactly as it found it once fallback is off"
        ;; With nowhere to land, excluding the cooled provider would only trade its real
        ;; 401 for a routing failure that names no credential at all.
        (try (reset! cooldown {})
             (note! :rbi-genai)
             (toggles/set-value! "provider_fallback" false)
             (expect (= pinned (cooldown-routing pinned)))
             (finally (toggles/reset-to-default! "provider_fallback") (reset! cooldown {}))))
    (it "hands Svar no cross-provider auth rescue once fallback is off"
        (expect (= :fallback-provider (:on-auth-error (cooldown-routing pinned))))
        (try (toggles/set-value! "provider_fallback" false)
             (expect (= pinned (cooldown-routing pinned)))
             (finally (toggles/reset-to-default! "provider_fallback"))))
    (it "still asks for the refusal fallback once provider fallback is off"
        ;; A refusal is not a provider failure: the credential, the provider and the wire
        ;; all worked. Refusing PEER credentials must not also refuse the fallback model
        ;; of the SAME provider. `refusal_fallback` owns that call.
        (try (toggles/set-value! "provider_fallback" false)
             (expect (= "default" (loop-router/server-refusal-fallbacks)))
             (finally (toggles/reset-to-default! "provider_fallback"))))
    (it "pins the call to the model it resolved once fallback is off"
        ;; Without the pin, svar's own provider walk answers from a peer no matter what
        ;; Vis excluded upstream — the exclusion list is advice, the pin is a contract.
        (expect (= {} (pin nil {:provider :rbi-genai :name "gpt-5"})))
        (try (toggles/set-value! "provider_fallback" false)
             (expect (= {:provider :rbi-genai :model "gpt-5"}
                        (pin nil {:provider :rbi-genai :name "gpt-5"})))
             (expect (= {:capabilities #{:vision} :provider :rbi-genai :model "gpt-5"}
                        (pin {:capabilities #{:vision}} {:provider :rbi-genai :name "gpt-5"})))
             (finally (toggles/reset-to-default! "provider_fallback"))))
    (it "never pins half a route"
        ;; A provider with no model name — or a name with no provider — would pin a
        ;; DIFFERENT model than the one this very call resolved.
        (try (toggles/set-value! "provider_fallback" false)
             (expect (= {} (pin nil {:provider :rbi-genai})))
             (expect (= {} (pin nil {:name "gpt-5"})))
             (finally (toggles/reset-to-default! "provider_fallback"))))))

;; Regression, issue #154 follow-up: a safety refusal was handled like a provider failure.
  ;; Turning `provider_fallback` off silenced the recovery Anthropic documents. The recovery
  ;; is now the provider's own server-side fallback, so no model list in Vis can go stale.
(defdescribe
  refusal-fallback-scope-test
  "A safety refusal is HTTP 200 from a HEALTHY provider. The provider serves the request
   again on its default fallback model. One switch gates that, and Vis names no model."
  (let [event
        @#'iteration/server-refusal-fallback-event

        recovered
        {:from "claude-fable-5-2" :to "claude-opus-5-5" :category "cyber" :server-side? true}]

    (it "is its own switch: off sends no fallback option, on asks for the provider default"
        (try (toggles/set-value! "refusal_fallback" false)
             (expect (nil? (loop-router/server-refusal-fallbacks)))
             (finally (toggles/reset-to-default! "refusal_fallback")))
        (expect (= "default" (loop-router/server-refusal-fallbacks))))
    (it "traces the handoff as a MODEL fallback, never as a provider retry"
        ;; A retry event says the provider misbehaved; this one answered first time and
        ;; declined on purpose. The model-scoped type is also what tells the turn note the
        ;; cache is cold, because an Anthropic prompt cache belongs to ONE model.
        (expect (= {:event/type :llm.routing/model-fallback
                    :reason :refusal
                    :from-model "claude-fable-5-2"
                    :to-model "claude-opus-5-5"
                    :category "cyber"}
                   (event recovered))))
    (it "adds no event to a reply that the requested model served" (expect (nil? (event nil))))
    (it "names the fallback model as the model that answered"
        (let [summary (transcript/llm-routing-summary {:provider :anthropic-coding-plan
                                                       :name "claude-fable-5-2"}
                                                      {:llm-provider :anthropic-coding-plan
                                                       :llm-model "claude-fable-5-2"
                                                       :llm-routing-trace [(event recovered)]})]
          (expect (true? (:fallback? summary)))
          (expect (= "claude-fable-5-2" (get-in summary [:selected :model])))
          (expect (= "claude-opus-5-5" (get-in summary [:actual :model])))))))

;; Regression, issue #154: a turn rescued onto a peer kept being MEASURED against the model
  ;; it had left. `session["routing"]` named the provider that failed and `session_utilization`
  ;; priced the pin's context window, so a 1M-window pin rescued onto a 128K peer read ~90%
  ;; free right up to the provider's rejection.
(defdescribe
  served-route-follows-the-answer-test
  "What answered the last request is what the next one is measured against: the served
   provider/model reaches both the session dict's routing and the context ceiling, and
   never outlives the turn that observed it."
  (let [limit
        @#'loop-router/iteration-context-limit

        fold-budget
        @#'loop-router/context-fold-budget

        iteration-budget
        @#'loop-router/iteration-fold-budget

        model-of
        @#'loop-router/iteration-context-model

        stamp!
        @#'transcript/stamp-served-route!

        served-model
        @#'loop-router/turn-served-model

        router
        {:providers [{:id :pinned :models [{:name "big" :input-limit 1000000}]}
                     {:id :peer :models [{:name "small" :input-limit 128000}]}]}]

    (it "measures the window of the model that ANSWERED, not the one that was pinned"
        (expect (= 128000 (limit nil {:input-limit 128000} {:input-limit 1000000}))))
    (it "keeps the pinned window until something has actually served"
        (expect (= 1000000 (limit nil nil {:input-limit 1000000}))))
    (it "lets a caller-supplied ceiling outrank every resolved model"
        (expect (= 42 (limit 42 {:input-limit 128000} {:input-limit 1000000}))))
    (it "reads :context when models.dev exposes no separate input cap"
        (expect (= 300000 (limit nil {:context 300000} {:input-limit 1000000}))))
    (it "keeps a 10% reserve below every known window, up to the model's budget"
        (expect (= 7372 (fold-budget 8192 nil)))
        (expect (= 115200 (fold-budget 128000 nil)))
        (expect (= 129600 (fold-budget 144000 nil)))
        (expect (= 180000 (fold-budget 200000 nil)))
        (expect (= 200000 (fold-budget 1000000 nil))))
    ;; Svar's routed windows: openai-codex gpt-6-sol 204K, openai gpt-6-sol 794K,
    ;; anthropic claude-opus-5-5 872K and claude-opus-4-5 150K.
    (it "prices the budget for the model family whose window it measures"
        (expect (= 183600 (fold-budget 204000 "gpt-6-sol")))
        (expect (= 230000 (fold-budget 794000 "gpt-6-sol")))
        (expect (= 229999 (fold-budget 255555 "gpt-6-sol")))
        (expect (= 230000 (fold-budget 255556 "gpt-6-sol")))
        (expect (= 250000 (fold-budget 872000 "claude-opus-5-5")))
        (expect (= 135000 (fold-budget 150000 "claude-opus-4-5"))))
    (it "names the budget's model with the same precedence as its window"
        (expect (= "routed" (model-of {:name "served"} {:name "pinned"} {:model "routed"})))
        (expect (= "served" (model-of {:name "served"} {:name "pinned"})))
        (expect (= "pinned" (model-of nil {:model "pinned"})))
        (expect (= 183600
                   (iteration-budget nil
                                     nil
                                     {:name "gpt-6-sol"}
                                     {:model "gpt-6-sol" :max-input-tokens 204000})))
        (expect (= 250000
                   (iteration-budget nil
                                     {:name "claude-opus-5-5" :input-limit 1000000}
                                     {:name "gpt-6-sol"}))))
    ;; A window is config a human edits and a catalog a provider ships; neither is a promise,
    ;; and this number divides every saturation the session prints.
    (it "accepts a window quoted as a string, exactly as YAML hands one over"
        (expect (= 128000 (limit "128000" nil nil)))
        (expect (= 96000 (limit nil {:context " 96000 "} nil))))
    (it "skips a source that cannot name a positive window instead of publishing it"
        (expect (= 64000 (limit 0 {:input-limit -1} {:context 64000})))
        (expect (= 64000 (limit "" {:input-limit "n/a"} {:context 64000})))
        (expect (= 200000 (limit ##NaN {:input-limit ##Inf} {:context {}}))))
    (it "always answers a positive whole number of tokens"
        (expect (every? #(and (integer? %) (pos? %))
                        (for [a
                              [nil 0 -1 "x" ##NaN 1e14 :kw]

                              b
                              [nil {} {:context "128000"} {:input-limit 0}]]

                          (limit a b nil)))))
    (it "stamps the provider that answered and resolves it back to that model"
        (let [ctx-atom (atom {"session_turn" 3})]
          (stamp! {:ctx-atom ctx-atom :router router} {:llm-provider :peer :llm-model "small"})
          (expect (= {"provider" "peer" "model" "small"} (eng/served-route @ctx-atom)))
          (expect (= 128000 (:input-limit (served-model {:ctx-atom ctx-atom :router router}))))))
    (it "ignores a stamp left by an earlier turn"
        ;; The human may have picked another model in between, and a turn's first request
        ;; is sent before anything has served it.
        (let [ctx-atom (atom {"session_turn" 3})]
          (stamp! {:ctx-atom ctx-atom} {:llm-provider :peer :llm-model "small"})
          (swap! ctx-atom assoc "session_turn" 4)
          (expect (nil? (eng/served-route @ctx-atom)))
          (expect (nil? (served-model {:ctx-atom ctx-atom :router router})))))
    (it "refuses a half-named route rather than replacing the pin with it"
        (let [ctx-atom (atom {"session_turn" 1})]
          (stamp! {:ctx-atom ctx-atom} {:llm-provider :peer})
          (expect (nil? (eng/served-route @ctx-atom)))))
    (it "names the model that answered in the session dict the agent reads"
        (let [ctx
              (eng/stamp-served-route {"session_turn" 2 "session_id" "s1"} :peer "small")

              enriched
              (ctx-loop/enrich-ctx {:routing {"provider" "pinned" "model" "big"}} ctx)]

          (expect (= {"provider" "peer" "model" "small"} (get enriched "session_routing")))))
    (it "still shows the pinned route while the turn has been served by nobody"
        (let [enriched (ctx-loop/enrich-ctx {:routing {"provider" "pinned" "model" "big"}}
                                            {"session_turn" 2})]
          (expect (= {"provider" "pinned" "model" "big"} (get enriched "session_routing")))))))

;; Regression, issue #154: Vis recomputed and restored a stale prompt-cache ratio instead
  ;; of rendering the current, route-scoped status already measured by Svar.
(defdescribe
  prompt-cache-status-render-test
  "Vis keeps Svar's prompt-cache status for diagnostics, not the model."
  (let [stamp! @#'transcript/stamp-prompt-cache-status!]
    (it "retains Svar's status without projecting provider-cache metrics"
        (let [status {:kind :provider-prompt-cache
                      :provider-id :openai-codex
                      :model "gpt-5.6-sol"
                      :fresh? true
                      :sample-count 2
                      :token-read-percent 82
                      :request-hit-percent 50}
              ctx-atom (atom {"session_id" "s"
                              "session_turn" 2
                              "engine_utilization" {"last_request_tokens" 1000}})]

          (stamp! ctx-atom status)
          (expect (= {"kind" "provider-prompt-cache"
                      "provider_id" "openai-codex"
                      "model" "gpt-5.6-sol"
                      "is_fresh" true
                      "sample_count" 2
                      "token_read_percent" 82
                      "request_hit_percent" 50}
                     (get @ctx-atom eng/prompt-cache-status-key)))
          (expect (= {"latest_measured_input_tokens" 1000}
                     (get (eng/session-view @ctx-atom) "session_utilization")))
          (expect (not (contains? (eng/session-view @ctx-atom) eng/prompt-cache-status-key)))))
    (it "omits prompt-cache telemetry before Svar measures this process and turn"
        (let [util (eng/utilization 1000 200000 1000 100000)]
          (expect (= util (eng/with-prompt-cache-status util nil)))
          (expect (nil? (eng/with-prompt-cache-status nil {:fresh? true})))
          (expect (not (contains? (get (eng/session-view {"session_id" "s"
                                                          "session_turn" 1
                                                          "engine_utilization" util})
                                       "session_utilization")
                                  "prompt_cache")))))
    (it "clears the prior turn's snapshot while preserving an idempotent same-turn sync"
        (let [status {"kind" "provider-prompt-cache" "is_fresh" true}
              ctx {"session_turn" 2 eng/prompt-cache-status-key status}]

          (expect (= status (get (eng/enter-turn ctx 2) eng/prompt-cache-status-key)))
          (expect (not (contains? (eng/enter-turn ctx 3) eng/prompt-cache-status-key)))))
    (it "restores only the latest request size, never provider-cache telemetry from disk"
        (with-usage-history
          (fn [{db :db-info :as env} [_ measured-id _ current-id]]
            (sqlite-test/store-iteration! db {:session-turn-id measured-id :code ""
                                              :tokens {"input" 2000 "input-cache-read" 1800}})
            (expect (= {:last-request-tokens 2000
                        :last-request-turn-id measured-id
                        :last-request-turn-position 2
                        :last-request-iteration 1}
                       (previous-request-usage env current-id))))))
    (it "carries Svar's prompt-cache status out of a one-shot iteration unchanged"
        (let [environment (loop-env/create-environment ::router {:db :memory})
              status {:kind :provider-prompt-cache
                      :provider-id :lmstudio
                      :model "local-model"
                      :fresh? true
                      :token-read-percent 75
                      :request-hit-percent 100}]

          (try (with-redefs [svar/session-capability (constantly nil)
                             svar/ask-code! (fn [_router _opts]
                                              {:stop-reason :end
                                               :tool-calls []
                                               :content "done"
                                               :tokens {}
                                               :prompt-cache status})]

                 (let [result (iteration/run-iteration environment
                                                       []
                                                       {:iteration 0
                                                        :resolved-model {:provider :lmstudio
                                                                         :name "local-model"
                                                                         :reasoning? false}})]
                   (expect (= status (:prompt-cache result)))))
               (finally (loop-env/dispose-environment! environment)))))))

(defdescribe
  router-with-pinned-model-test
  "A session pick naming a model only the provider's LIVE catalog lists must still
   BIND. It used to validate away to `{}` and the turn silently ran the default
   model while the picker showed the pick as applied (issue #81)."
  (let [router
        {:providers [{:id :openai-codex :models [{:name "gpt-5.4"}]}
                     {:id :zai-coding-plan :models [{:name "glm-4.7"}]}]}

        materialise
        @#'turn/router-with-pinned-model

        forced
        @#'turn/forced-routing-for-pref]

    (it "a config-unknown model alone forces NOTHING — the regression"
        (expect (= {} (forced router :zai-coding-plan "glm-4.8"))))
    (it "materialising the pin makes the pick force routing and own the display root"
        (let [pinned (materialise router :zai-coding-plan "glm-4.8")]
          (expect (= [{:name "glm-4.7"} {:name "glm-4.8"}] (:models (second (:providers pinned)))))
          (expect (= {:provider :zai-coding-plan :model "glm-4.8"}
                     (forced pinned :zai-coding-plan "glm-4.8")))
          ;; …and display/cost attribution follows the same router.
          (expect (= :zai-coding-plan
                     (:provider (loop-router/resolve-effective-model
                                  (loop-router/router-for-model pinned "glm-4.8")))))))
    (it "leaves the router untouched without a real pin"
        ;; Already listed, unknown provider, no provider, blank model.
        (expect (= router (materialise router :zai-coding-plan "glm-4.7")))
        (expect (= router (materialise router :nope "glm-4.8")))
        (expect (= router (materialise router nil "glm-4.8")))
        (expect (= router (materialise router :zai-coding-plan "   ")))
        (expect (= router (materialise router :zai-coding-plan nil))))))

(def ^:private oauth-provider
  "Registry entry of an OAuth provider whose storage already holds the fresh token."
  {:provider/get-token-fn (fn []
                            {:token "T-fresh"})
   :provider/refresh-token-fn (fn [& _]
                                :ok)})

(defn- refresher-re-send
  "Run Vis' credential refresher for a 401 on provider `:ap` that sent `T-old`.
   Answers `[provider minted]`: the refresher's answer and each forced refresh."
  [{:keys [registered refreshed? environment attempt]
    :or {refreshed? true environment {} attempt 1}}]
  (let [minted (atom [])]
    (with-redefs [registry/provider-by-id (fn [_]
                                            registered)
                  loop-router/try-refresh-provider-token! (fn [pid rejected]
                                                            (swap! minted conj [pid rejected])
                                                            refreshed?)]

      [((loop-router/credential-refresher environment)
         {:provider {:id :ap :api-key "T-old"} :attempt attempt}) @minted])))

(defdescribe
  post-refresh-propagation-backoff-test
  (describe
    "a token we JUST refreshed that 401s again is treated as propagation lag, not dead"
    (it "re-reads storage without minting again inside the propagation window"
        ;; Regression for the Copilot 401 storm: a value-equality check (minted ==
        ;; baked token) never matched a rotating-token provider and fell open into an
        ;; endless re-mint. Recency matches every provider, whatever the token value.
        (reset! auth-last-refreshed {:ap {:at (System/currentTimeMillis)}})
        (let [[provider minted] (refresher-re-send {:registered oauth-provider})]
          (expect (= "T-fresh" (:api-key provider)))
          (expect (= [] minted))))
    (it "forces one refresh once the last refresh is older than the window (real rotation)"
        (reset! auth-last-refreshed {:ap {:at (- (System/currentTimeMillis)
                                                 (long AUTH_PROPAGATION_WINDOW_MS)
                                                 1)}})
        (let [[provider minted] (refresher-re-send {:registered oauth-provider})]
          (expect (= "T-fresh" (:api-key provider)))
          (expect (= [[:ap "T-old"]] minted))))
    (it "forces one refresh when the provider was never refreshed"
        (reset! auth-last-refreshed {})
        (expect (= [[:ap "T-old"]] (second (refresher-re-send {:registered oauth-provider})))))
    (it "only re-reads storage on the later re-sends of one request"
        (reset! auth-last-refreshed {})
        (let [[provider minted] (refresher-re-send {:registered oauth-provider :attempt 2})]
          (expect (= "T-fresh" (:api-key provider)))
          (expect (= [] minted))))
    (it "note-provider-request-ok! clears the marker so a later 401 re-mints, not backs off"
        (reset! auth-last-refreshed {:ap {:at (System/currentTimeMillis)}})
        (note-provider-request-ok! {:provider :ap} {:llm-provider :ap})
        (expect (nil? (get @auth-last-refreshed :ap)))
        (expect (= [[:ap "T-old"]] (second (refresher-re-send {:registered oauth-provider})))))))

(defdescribe
  credential-refresher-test
  "Svar asks Vis' refresher before each auth re-send. A nil answer ends the re-sends,
   and Svar applies `:on-auth-error`."
  (it "declines a provider without a way to renew its credentials"
      (reset! auth-last-refreshed {})
      (expect (= [nil []] (refresher-re-send {:registered nil}))))
  (it "declines when the forced refresh fails"
      (reset! auth-last-refreshed {})
      (expect (= [nil [[:ap "T-old"]]]
                 (refresher-re-send {:registered oauth-provider :refreshed? false}))))
  (it "keeps the session's provider headers on the new credentials"
      (reset! auth-last-refreshed {})
      (expect (= {"x-session" "s-1"}
                 (:llm-headers (first (refresher-re-send {:registered oauth-provider
                                                          :environment {:session-llm-headers
                                                                        {:ap {"x-session"
                                                                              "s-1"}}}})))))))

;; ── request-bound OAuth credentials + forced-refresh circuit breaker ──────
(def ^:private auth-refresh-events (deref #'auth-health/refresh-events))

(def ^:private auth-refresh-allowed? auth-health/refresh-allowed?)

(def ^:private hydrate-router-credentials (deref #'loop-router/hydrate-router-credentials))

(def ^:private try-refresh-provider-token! (deref #'loop-router/try-refresh-provider-token!))

(def ^:private managed-auth-flights (deref #'auth-health/auth-flights))

(def ^:private ensure-managed-provider-auth! auth-health/ensure-authenticated!)

(def ^:private hydrate-environment-router (deref #'loop-router/hydrate-environment-router))

(def ^:private AUTH_REFRESH_WINDOW_MS auth-health/AUTH_REFRESH_WINDOW_MS)

(def ^:private AUTH_REFRESH_WINDOW_MAX auth-health/AUTH_REFRESH_WINDOW_MAX)

;; Regression, issue #165: concurrent first requests to an automatically bound
  ;; managed provider could not invoke its declared interactive authentication at all.
(defdescribe
  managed-provider-first-use-auth-test
  (it "runs one authentication flight and lets every concurrent request reuse its credential"
      (reset! managed-auth-flights {})
      (let [token
            (atom nil)

            auth-calls
            (atom 0)

            entered
            (promise)

            release
            (promise)

            descriptor
            {:provider/id :corp
             :provider/is-managed true
             :provider/get-token-fn (fn []
                                      {:token @token})
             :provider/auth-fn (fn [_]
                                 (swap! auth-calls inc)
                                 (deliver entered true)
                                 @release
                                 (reset! token "signed-in"))}]

        (with-redefs [registry/provider-by-id (constantly descriptor)]
          (let [requests (vec (repeatedly 8 #(future (ensure-managed-provider-auth! :corp))))]
            (expect (= true (deref entered 2000 ::timed-out)))
            (deliver release true)
            (expect (every? #(= {:token "signed-in"} (deref % 2000 ::timed-out)) requests))
            (expect (= 1 @auth-calls)))))
      (reset! managed-auth-flights {}))
  (it "starts authentication only at the actual provider-request boundary"
      (reset! managed-auth-flights {})
      (let [token
            (atom nil)

            auth-calls
            (atom 0)

            descriptor
            {:provider/id :corp
             :provider/is-managed true
             :provider/get-token-fn (fn []
                                      {:token @token})
             :provider/auth-fn (fn [_]
                                 (swap! auth-calls inc)
                                 (reset! token "signed-in"))}

            environment
            {:router {:providers [{:id :corp}]}}]

        (with-redefs [registry/provider-by-id (constantly descriptor)]
          (expect (= environment (hydrate-environment-router environment)))
          (expect (zero? @auth-calls))
          (expect (= "signed-in"
                     (get-in (hydrate-environment-router environment :corp)
                             [:router :providers 0 :api-key])))
          (expect (= 1 @auth-calls))))
      (reset! managed-auth-flights {}))
  (it
    "returns one clear failure when authentication produces no credential"
    (reset! managed-auth-flights {})
    (let [auth-calls
          (atom 0)

          descriptor
          {:provider/id :corp
           :provider/is-managed true
           :provider/get-token-fn (constantly {:token nil})
           :provider/auth-fn (fn [_]
                               (swap! auth-calls inc))}

          failure
          (with-redefs [registry/provider-by-id (constantly descriptor)]
            (try (ensure-managed-provider-auth! :corp) nil (catch clojure.lang.ExceptionInfo e e)))]

      (expect (= 1 @auth-calls))
      (expect (= :provider/authentication-failed (:type (ex-data failure)))))
    (reset! managed-auth-flights {})))

(defdescribe
  auth-refresh-circuit-breaker-test
  "The breaker budgets forced refreshes per window and drains once they stop."
  (it "grants exactly the per-window budget, reports open, then denies without recording"
      (reset! auth-refresh-events {})
      (expect (every? true? (repeatedly AUTH_REFRESH_WINDOW_MAX #(auth-refresh-allowed? :ap))))
      (expect (= #{:ap} (:breaker-open (auth-health/refresh-metrics))))
      (dotimes [_ 25]
        (expect (false? (auth-refresh-allowed? :ap))))
      (expect (= (long AUTH_REFRESH_WINDOW_MAX) (long (count (get @auth-refresh-events :ap))))))
  (it "closes again once the recorded refreshes age out of the window"
      (let [stale (- (System/currentTimeMillis) (long AUTH_REFRESH_WINDOW_MS) 1)]
        (reset! auth-refresh-events {:ap (vec (repeat AUTH_REFRESH_WINDOW_MAX stale))})
        (expect (true? (auth-refresh-allowed? :ap)))
        (expect (= 1 (count (get @auth-refresh-events :ap))))))
  (it "budgets each provider independently"
      (reset! auth-refresh-events {})
      (dotimes [_ AUTH_REFRESH_WINDOW_MAX]
        (auth-refresh-allowed? :ap))
      (expect (false? (auth-refresh-allowed? :ap)))
      (expect (true? (auth-refresh-allowed? :other)))
      (reset! auth-refresh-events {})))

(defdescribe
  request-bound-credential-hydration-test
  "Every provider attempt reads dynamic auth fields without rebuilding router state."
  (it "replaces all dynamic credential fields while preserving router state"
      (let [state
            (atom {:health :warm})

            router
            {:providers [{:id :ap
                          :api-key "old"
                          :base-url "https://old.example"
                          :llm-headers {"old" "header"}
                          :responses-path "/old"}]
             :state state
             :budget {:spent 42}}]

        (with-redefs [registry/provider-by-id (fn [_]
                                                {:provider/get-token-fn
                                                 (fn []
                                                   {:token "fresh"
                                                    :api-url "https://fresh.example"
                                                    :llm-headers {"fresh" "header"}
                                                    :responses-path "/responses"})})]
          (let [hydrated (hydrate-router-credentials router)]
            (expect (identical? state (:state hydrated)))
            (expect (= {:spent 42} (:budget hydrated)))
            (expect (= {:id :ap
                        :api-key "fresh"
                        :base-url "https://fresh.example"
                        :llm-headers {"fresh" "header"}
                        :responses-path "/responses"}
                       (first (:providers hydrated))))))))
  (it "reapplies session headers after dynamic credential hydration"
      (let [environment {:router {:providers [{:id :ap :llm-headers {"old" "header"}}]}
                         :session-llm-headers {:ap {"session" "stable" "shared" "session"}}}]
        (with-redefs [registry/provider-by-id (fn [_]
                                                {:provider/get-token-fn
                                                 (fn []
                                                   {:token "fresh"
                                                    :llm-headers {"fresh" "header"
                                                                  "shared" "credential"}})})]
          (expect (= {"fresh" "header" "session" "stable" "shared" "session"}
                     (get-in (hydrate-environment-router environment)
                             [:router :providers 0 :llm-headers]))))))
  (it "retains the exact old provider snapshot when token lookup fails"
      (let [provider
            {:id :ap :api-key "still-usable" :base-url "https://old.example"}

            router
            {:providers [provider]}]

        (with-redefs [registry/provider-by-id (fn [_]
                                                {:provider/get-token-fn
                                                 (fn []
                                                   (throw (ex-info "disk race" {})))})]
          (expect (= provider (first (:providers (hydrate-router-credentials router))))))))
  (it "requires sign-in only for the selected provider after a refresh grant is rejected"
      (let [rejected?
            (atom true)

            environment
            {:router {:providers [{:id :expired :api-key "old"}
                                  {:id :healthy :api-key "current"}]}}]

        (with-redefs [registry/provider-by-id
                      (fn [id]
                        {:provider/get-token-fn
                         (fn []
                           (if (and (= id :expired) @rejected?)
                             (throw (ex-info "Select Connect to sign in again."
                                             {:type :provider/reauthentication-required}))
                             {:token "current"}))})]
          (expect (= "current"
                     (get-in (hydrate-environment-router environment :healthy)
                             [:router :providers 1 :api-key])))
          (let [failure (try (hydrate-environment-router environment :expired)
                             nil
                             (catch clojure.lang.ExceptionInfo e e))]
            (expect (= :provider/reauthentication-required (:type (ex-data failure))))
            (expect (= :expired (:provider-id (ex-data failure)))))
          (reset! rejected? false)
          (expect (= "current"
                     (get-in (hydrate-environment-router environment :expired)
                             [:router :providers 0 :api-key]))))))
  ;; Regression, issue #152: the credential could answer a responses path
  ;; but never the wire it speaks, so a runtime-issued Responses endpoint
  ;; kept the chat dialect the router had defaulted to.
  (it "fills a missing dialect from the credential, in any accepted spelling"
      (with-redefs [registry/provider-by-id (fn [_]
                                              {:provider/get-token-fn
                                               (fn []
                                                 {:token "t" :api-style "openai_responses"})})]
        (expect (= :openai-compatible-responses
                   (:api-style (first (:providers (hydrate-router-credentials {:providers
                                                                               [{:id :ap}]}))))))))
  (it "leaves a dialect the config already resolved alone"
      (with-redefs [registry/provider-by-id (fn [_]
                                              {:provider/get-token-fn
                                               (fn []
                                                 {:token "t" :api-style "openai-responses"})})]
        (expect (= :openai-compatible-chat
                   (:api-style (first (:providers (hydrate-router-credentials
                                                    {:providers [{:id :ap
                                                                  :api-style
                                                                  :openai-compatible-chat}]}))))))))
  (it "leaves static providers untouched"
      (let [router {:providers [{:id :static :api-key "configured"}]}]
        (with-redefs [registry/provider-by-id (constantly nil)]
          (expect (= router (hydrate-router-credentials router)))))))

(defdescribe request-bound-auth-refresh-test
             "401 recovery adopts peer rotations first and refreshes only the exact rejected token."
             (it "adopts a peer token without spending breaker budget or calling refresh"
                 (let [refreshes
                       (atom [])

                       rejected
                       "rejected"]

                   (reset! auth-refresh-events {})
                   (with-redefs [registry/provider-by-id
                                 (fn [_]
                                   {:provider/get-token-fn (fn []
                                                             {:token "peer-fresh"})
                                    :provider/refresh-token-fn (fn [rejected]
                                                                 (swap! refreshes conj rejected))})]
                     (expect (true? (try-refresh-provider-token! :ap rejected)))
                     (expect (= [] @refreshes))
                     (expect (= {} @auth-refresh-events)))))
             (it
               "passes the exact attempt token to refresh, not a process-global baked token"
               (let [refreshes
                     (atom [])

                     rejected
                     "attempt-rejected"]

                 (reset! auth-refresh-events {})
                 (with-redefs [config/baked-token
                               (constantly "wrong-global-token")

                               registry/provider-by-id
                               (fn [_]
                                 {:provider/get-token-fn (fn []
                                                           {:token "attempt-rejected"})
                                  :provider/refresh-token-fn (fn [rejected]
                                                               (swap! refreshes conj rejected))})]

                   (expect (true? (try-refresh-provider-token! :ap rejected)))
                   (expect (= ["attempt-rejected"] @refreshes))
                   (expect (= 1 (count (get @auth-refresh-events :ap)))))))
             (it "an open breaker neither refreshes nor mistakes the rejected token for a peer"
                 (let [refreshes
                       (atom 0)

                       rejected
                       "same"]

                   (reset! auth-refresh-events {:ap (vec (repeat AUTH_REFRESH_WINDOW_MAX
                                                                 (System/currentTimeMillis)))})
                   (with-redefs [registry/provider-by-id
                                 (fn [_]
                                   {:provider/get-token-fn (fn []
                                                             {:token "same"})
                                    :provider/refresh-token-fn (fn [& _]
                                                                 (swap! refreshes inc))})]
                     (expect (false? (try-refresh-provider-token! :ap rejected)))
                     (expect (= 0 @refreshes))
                     (expect (= AUTH_REFRESH_WINDOW_MAX (count (get @auth-refresh-events :ap))))))
                 (reset! auth-refresh-events {})))

;; Issue #204: a rejected cached token still looked usable after refresh failed,
  ;; so managed OAuth never reached interactive login before provider fallback.
(defdescribe
  managed-provider-reauth-test
  (it
    "authenticates after rejected or ineffective refresh and hydrates the next attempt"
    (doseq [refresh-outcome [:throws :empty :unchanged :absent]]
      (let [token (atom "expired")
            calls (atom [])
            descriptor (cond-> {:provider/is-managed true
                                :provider/get-token-fn #(hash-map :token @token)
                                :provider/auth-fn (fn [_]
                                                    (swap! calls conj :login)
                                                    (reset! token "signed-in"))}
                         (not= :absent refresh-outcome)
                         (assoc :provider/refresh-token-fn
                           (fn [rejected]
                             (swap! calls conj [:refresh rejected])
                             (case refresh-outcome
                               :throws
                               (throw (ex-info "Refresh rejected" {:status 401}))

                               :empty
                               nil

                               :unchanged
                               {:token @token}))))
            environment {:router {:providers [{:id :corp :api-key "expired"}]}}]

        (reset! auth-refresh-events {})
        (reset! auth-last-refreshed {})
        (with-redefs [registry/provider-by-id (constantly descriptor)]
          ;; Svar's credential hook is the entry point: it refreshes, signs in and
          ;; answers the hydrated provider for the re-send.
          (expect (= "signed-in"
                     (:api-key ((loop-router/credential-refresher {})
                                 {:provider {:id :corp :api-key "expired"} :attempt 1}))))
          (expect (= (if (= :absent refresh-outcome) [:login] [[:refresh "expired"] :login])
                     @calls))
          (expect (= "signed-in"
                     (get-in (hydrate-environment-router environment :corp)
                             [:router :providers 0 :api-key])))
          (expect (true? (auth-health/propagation-lag? :corp)))))))
  (it "does not accept the rejected token when interactive login is cancelled"
      (let [calls (atom 0)]
        (reset! auth-refresh-events {})
        (with-redefs [registry/provider-by-id (constantly {:provider/is-managed true
                                                           :provider/get-token-fn
                                                           (constantly {:token "expired"})
                                                           :provider/auth-fn (fn [_]
                                                                               (swap! calls inc)
                                                                               false)})]
          (let [failure (try (try-refresh-provider-token! :corp "expired")
                             nil
                             (catch clojure.lang.ExceptionInfo e e))]
            (expect (= 1 @calls))
            (expect (= :provider/authentication-failed (:type (ex-data failure)))))))))

(defdescribe
  managed-provider-reauth-concurrency-test
  ;; Issue #204: callers rejected on the same old token must share browser login.
  (it
    "shares reauthentication and adopts a peer's replacement credential"
    (let [token
          (atom "expired")

          logins
          (atom 0)

          entered
          (promise)

          release
          (promise)

          descriptor
          {:provider/is-managed true
           :provider/get-token-fn #(hash-map :token @token)
           :provider/auth-fn (fn [_]
                               (swap! logins inc)
                               (deliver entered true)
                               @release
                               (reset! token "signed-in"))}]

      (with-redefs [registry/provider-by-id (constantly descriptor)]
        (let [requests (vec (repeatedly 8 #(future (try-refresh-provider-token! :corp "expired"))))]
          (try (expect (= true (deref entered 5000 ::timed-out)))
               (deliver release true)
               (expect (every? true? (mapv #(deref % 5000 ::timed-out) requests)))
               (expect (= 1 @logins))
               (expect (true? (try-refresh-provider-token! :corp "expired")))
               (expect (= 1 @logins))
               (finally (deliver release true)
                        (doseq [request requests]
                          (future-cancel request))
                        (reset! auth-last-refreshed {})
                        (reset! managed-auth-flights {})))))))
  (it "does not log in after a successful refresh or for an unmanaged provider"
      (doseq [managed? [true false]]
        (let [token (atom "expired")
              logins (atom 0)
              descriptor {:provider/is-managed managed?
                          :provider/get-token-fn #(hash-map :token @token)
                          :provider/refresh-token-fn (fn [_]
                                                       (if managed?
                                                         (reset! token "refreshed")
                                                         (throw (ex-info "Refresh rejected"
                                                                         {:status 401}))))
                          :provider/auth-fn (fn [_]
                                              (swap! logins inc))}]

          (try (reset! auth-refresh-events {})
               (with-redefs [registry/provider-by-id (constantly descriptor)]
                 (expect (= managed? (try-refresh-provider-token! :corp "expired")))
                 (expect (zero? @logins)))
               (finally (reset! auth-refresh-events {}) (reset! auth-last-refreshed {})))))))

(defdescribe managed-provider-reauth-turn-test
             ;; Issue #204: exercise the request/recovery/fallback ladder, not a direct refresh probe.
             ;; The REAL Svar router sends to a loopback stub, so the re-send after sign-in is
             ;; Svar's credential recovery calling Vis' refresher.
             (it
               "keeps the explicit provider after refresh rejection and interactive sign-in"
               (let [token
                     (atom "expired")

                     logins
                     (atom 0)

                     descriptor
                     {:provider/is-managed true
                      :provider/get-token-fn #(hash-map :token @token)
                      :provider/refresh-token-fn (fn [_]
                                                   (throw (ex-info "Refresh rejected"
                                                                   {:status 401})))
                      :provider/auth-fn (fn [_]
                                          (swap! logins inc)
                                          (reset! token "signed-in"))}

                     {:keys [base-url api-keys stop!]}
                     (start-messages-stub! (fn [n]
                                             (if (= 1 n) [:reject 401] [:answer "Done"])))

                     provider
                     (fn [id api-key]
                       {:id id
                        :api-style :anthropic
                        :api-key api-key
                        :base-url base-url
                        :models [{:name "model" :context 200000}]})

                     router
                     (svar/make-router [(provider :corp "expired") (provider :peer "peer")])

                     environment
                     (loop-env/create-environment router {:db :memory})]

                 (reset! auth-refresh-events {})
                 (reset! auth-last-refreshed {})
                 (try (with-redefs [registry/provider-by-id #(when (= :corp %) descriptor)]
                        (let [result (turn/run-turn! environment
                                                     "Reply once"
                                                     {:routing {:provider :corp :model "model"}})]
                          (expect (= "Done" (get-in result [:answer :answer])))
                          (expect (= 1 @logins))
                          (expect (= ["expired" "signed-in"] @api-keys))
                          (expect (= #{} (:cooled-providers (auth-health/cooldown-metrics))))))
                      (finally (stop!)
                               (loop-env/dispose-environment! environment)
                               (reset! auth-refresh-events {})
                               (reset! auth-last-refreshed {})
                               (reset! @#'auth-health/cooldowns {}))))))

(def ^:private env-cache (deref #'loop-env/cache))

(def ^:private new-cache-entry (deref #'loop-env/new-cache-entry))

(def ^:private touch-entry! (deref #'loop-env/touch-entry!))

(def ^:private evict-if-idle! (deref #'loop-env/evict-if-idle!))

(defn- backdate-entry!
  "Push `entry`'s :last-active `ms` into the past so it reads as idle."
  [entry ms]
  (let [^java.util.concurrent.atomic.AtomicLong la (:last-active entry)]
    (.set la (- (System/currentTimeMillis) (long ms)))))

(defdescribe
  env-reaper-test
  ;; The idle-env reaper is the authoritative backstop against unbounded
  ;; Python session growth. An empty {} env is safe to dispose:
  ;; dispose-environment! no-ops with no :python-context / :db-info.
  (describe
    "evict-if-idle!"
    (it "disposes + evicts an idle, unlocked entry"
        (let [k
              "reaper-test/idle"

              entry
              (new-cache-entry {})]

          (swap! env-cache assoc k entry)
          (try (backdate-entry! entry 10000)
               (expect (true? (evict-if-idle! k 5000 :idle-timeout str)))
               (expect (not (contains? @env-cache k)))
               (finally (swap! env-cache dissoc k)))))
    (it "logs why it evicts a sandbox"
        ;; A sandbox restarted, and the gateway log never said why.
        (let [k
              "reaper-test/reason"

              logged
              (atom [])]

          (swap! env-cache assoc k (new-cache-entry {:session-id "s-1"}))
          (try (with-redefs [env/log-sandbox-stop! (fn [& args]
                                                     (swap! logged conj args))]
                 (backdate-entry! (get @env-cache k) 10000)
                 (expect (true? (evict-if-idle! k
                                                5000
                                                :idle-timeout
                                                #(str "idle " (quot (long %) 1000) " s")))))
               (expect (= [["s-1" :idle-timeout "idle 10 s"]] @logged))
               (finally (swap! env-cache dissoc k)))))
    (it
      "skips an entry whose lock is held (a running turn)"
      (let [k
            "reaper-test/busy"

            entry
            (new-cache-entry {})

            ^java.util.concurrent.locks.ReentrantLock lock
            (:lock entry)]

        (swap! env-cache assoc k entry)
        ;; A running turn holds the lock on ANOTHER thread;
        ;; ReentrantLock is reentrant, so the lock MUST be
        ;; held off-thread for tryLock to genuinely fail.
        (let [held
              (promise)

              release
              (promise)

              holder
              (Thread. ^Runnable
                       (fn []
                         (.lock lock)
                         (deliver held true)
                         @release
                         (.unlock lock)))]

          (try (backdate-entry! entry 10000)
               (.start holder)
               @held
               (expect (false? (evict-if-idle! k 5000 :idle-timeout str)))
               (expect (contains? @env-cache k))
               (finally (deliver release true) (.join holder 1000) (swap! env-cache dissoc k))))))
    (it "keeps a freshly-touched (not-yet-idle) entry"
        (let [k
              "reaper-test/warm"

              entry
              (new-cache-entry {})]

          (swap! env-cache assoc k entry)
          (try (touch-entry! entry)
               (expect (false? (evict-if-idle! k 60000 :idle-timeout str)))
               (expect (contains? @env-cache k))
               (finally (swap! env-cache dissoc k)))))
    (it "keeps an idle entry whose extension drives an open owned view"
        ;; A panel board closed after five idle minutes: the reaper disposed the
        ;; session sandbox and with it the extension context that drove the panel.
        (let [k
              "reaper-test/panel"

              entry
              (new-cache-entry {:marker :panel})

              driven
              (atom true)]

          (swap! env-cache assoc k entry)
          (try (backdate-entry! entry 10000)
               (with-redefs [env/python-context-if-built
                             (fn [environment]
                               (when (= :panel (:marker environment)) :worker))

                             python-extensions/drives-owned-view?
                             (fn [worker]
                               (and (= :worker worker) @driven))

                             loop-env/dispose-environment!
                             (fn [& _]
                               nil)]

                 (expect (false? (evict-if-idle! k 5000 :idle-timeout str)))
                 (expect (contains? @env-cache k))
                 (reset! driven false)
                 (expect (true? (evict-if-idle! k 5000 :idle-timeout str)))
                 (expect (not (contains? @env-cache k))))
               (finally (swap! env-cache dissoc k)))))
    ;; Report 2026-11-17: 92 sandboxes stayed live with a limit of 8, because
    ;; each one drove an owned view and no sweep could stop it.
    (doseq [cause [:session-limit :memory-pressure]]
      (it (str "stops an entry that drives an open owned view for " (name cause))
          (let [k "reaper-test/panel-over-limit"
                entry (new-cache-entry {:marker :panel})]

            (swap! env-cache assoc k entry)
            (try (with-redefs [env/python-context-if-built (fn [_]
                                                             :worker)
                               python-extensions/drives-owned-view? (fn [_]
                                                                      true)
                               loop-env/dispose-environment! (fn [& _]
                                                               nil)]

                   (expect (true? (evict-if-idle! k 0 cause str)))
                   (expect (not (contains? @env-cache k))))
                 (finally (swap! env-cache dissoc k))))))
    (it "puts the session to sleep: the disposal keeps the children of its Python"
        ;; Regression: an idle sandbox stop killed every process that its Python had
        ;; started. Only a gateway stop or a closed session ends them.
        (let [k
              "reaper-test/sleep"

              entry
              (new-cache-entry {})

              seen
              (atom [])]

          (swap! env-cache assoc k entry)
          (try (backdate-entry! entry 10000)
               (with-redefs [loop-env/dispose-environment!
                             (fn [_ cause _]
                               (swap! seen conj [cause python-worker/*keep-children?*]))]
                 (expect (true? (evict-if-idle! k 5000 :idle-timeout str)))
                 (expect (= [[:idle-timeout true]] @seen))
                 (expect (false? python-worker/*keep-children?*)))
               (finally (swap! env-cache dissoc k)))))))

(def ^:private reap-idle-envs! (deref #'loop-env/reap-idle-envs!))

(def ^:private memory-pressure? (deref #'loop-env/memory-pressure?))

(defdescribe
  env-memory-pressure-test
  ;; Layer 3: under process memory pressure the reaper evicts idle (unlocked)
  ;; envs, least recently used first and whatever their age, until RSS is
  ;; below the budget. A running turn (lock held off-thread) is still
  ;; skipped; the transcript reloads from the DB.
  (describe
    "reap-idle-envs! under memory pressure"
    (it "force-evicts fresh, unlocked entries when pressured"
        (let [k "watermark-test/fresh"]
          (swap! env-cache assoc k (new-cache-entry {}))
          (try
            ;; not idle (just touched) + default 3m TTL: a
            ;; normal sweep keeps it ...
            (with-redefs [loop-env/memory-pressure? (constantly false)]
              (reap-idle-envs!)
              (expect (contains? @env-cache k)))
            ;; ... but under pressure it is evicted now.
            (with-redefs [loop-env/memory-pressure? (constantly true)]
              (expect (pos? (reap-idle-envs!)))
              (expect (not (contains? @env-cache k))))
            (finally (swap! env-cache dissoc k)))))
    (it "still skips a locked entry (a running turn) under pressure"
        (let [k
              "watermark-test/busy"

              entry
              (new-cache-entry {})

              ^java.util.concurrent.locks.ReentrantLock lock
              (:lock entry)]

          (swap! env-cache assoc k entry)
          (let [held
                (promise)

                release
                (promise)

                holder
                (Thread. ^Runnable
                         (fn []
                           (.lock lock)
                           (deliver held true)
                           @release
                           (.unlock lock)))]

            (try (.start holder)
                 @held
                 (with-redefs [loop-env/memory-pressure? (constantly true)]
                   (reap-idle-envs!)
                   (expect (contains? @env-cache k)))
                 (finally (deliver release true) (.join holder 1000) (swap! env-cache dissoc k))))))
    (it "stops the least recently used idle sandbox first and stops below the budget"
        ;; Regression #467: pressure set the idle TTL to 0, so one sweep
        ;; stopped every idle sandbox, also when one stop was enough.
        (let [ks
              ["watermark-test/oldest" "watermark-test/middle" "watermark-test/newest"]

              own
              (fn []
                (set (filter (set ks) (keys @env-cache))))

              age!
              (fn [k age-ms]
                (.set ^java.util.concurrent.atomic.AtomicLong (:last-active (get @env-cache k))
                      (- (util/now-ms) (long age-ms))))]

          (doseq [k ks]
            (swap! env-cache assoc k (new-cache-entry {})))
          (doseq [[k age-ms] (map vector ks [30000 20000 10000])]
            (age! k age-ms))
          (try
            ;; The gateway holds 2 GB and each sandbox 1 GB: 5 GB is over the
            ;; 4.5 GB budget, and one stop brings the total back below it.
            (with-redefs-fn {#'loop-env/env-rss-budget-mb (delay 4608)
                             #'loop-env/system-free-pct (constantly nil)
                             #'loop-env/process-rss-bytes (fn []
                                                            (* 1024 1024 1024 (+ 2 (count (own)))))}
              (fn []
                (expect (= 1 (reap-idle-envs!)))
                (expect (= #{"watermark-test/middle" "watermark-test/newest"} (own)))))
            (finally (apply swap! env-cache dissoc ks)))))
    (it "derives the budget from physical memory, never below the warm floor"
        ;; Regression #467: the native image kept a fixed 3072 MB, below the
        ;; memory of a warm gateway, on a 36 GB machine with 67 % free.
        (let [budget (deref #'loop-env/rss-budget-mb)]
          (expect (= 12288 (budget nil 36864)))
          (expect (= 5120 (budget nil 8192)))
          (expect (= 3072 (budget nil 4096)))
          (expect (= 5120 (budget nil 0)))
          (expect (= 8192 (budget "8192" 36864)))
          (expect (= 0 (budget "0" 36864)))))
    (it "reads the memory of an LXC guest, not of its host"
        ;; Regression #467 on Linux: inside LXC the JVM and the native image report the
        ;; host's memory (257 GB on a 16 GB guest); lxcfs gives the guest's /proc/meminfo.
        (with-redefs-fn {#'loop-env/meminfo-total-mb (constantly 1024)}
          (fn []
            (expect (= 1024 ((deref #'loop-env/physical-memory-mb)))))))
    (it "memory-pressure? fires on the RSS budget"
        (expect (true? (with-redefs [loop-env/env-rss-budget-mb (delay 1)]
                         (memory-pressure?)))))))

(def ^:private recycle-env! (deref #'loop-env/recycle-env!))

(defdescribe env-recycle-test
             ;; A `/reload` recycle rebuilds a session's env IN PLACE, reusing the
             ;; same lock so a queued caller stays correct.
             (describe
               "recycle-env!"
               (it
                 "swaps a fresh env in place, reuses the lock, disposes the old"
                 (let [k
                       "recycle-test/reload"

                       old-env
                       {:marker :old}

                       fresh-env
                       {:marker :fresh}

                       entry
                       (new-cache-entry old-env)

                       disposed
                       (atom [])]

                   (swap! env-cache assoc k entry)
                   (try (with-redefs [loop-env/open-env!
                                      (fn [_ _]
                                        fresh-env)

                                      loop-env/dispose-environment!
                                      (fn [e]
                                        (swap! disposed conj [e python-worker/*keep-children?*]))]

                          (recycle-env! k))
                        (let [e2 (get @env-cache k)]
                          ;; fresh env installed under the same key
                          (expect (= fresh-env (:environment e2)))
                          ;; SAME lock preserved so a queued caller stays correct
                          (expect (identical? (:lock entry) (:lock e2)))
                          ;; the OLD env disposed exactly once. The session lives on, so the
                          ;; disposal keeps the processes that its Python started (REPLs).
                          (expect (= [[old-env true]] @disposed))
                          (expect (false? python-worker/*keep-children?*)))
                        (finally (swap! env-cache dissoc k)))))))

(defn- with-reload-cache
  "Isolate reload lifecycle tests from the global cache and record sandbox disposal."
  [f]
  (with-redefs [loop-env/cache
                (atom {})

                loop-env/policy-reload-epoch
                (atom 0)]

    (let [id
          (java.util.UUID/randomUUID)

          environment
          {:marker :old}

          entry
          (new-cache-entry environment)

          disposed
          (atom [])]

      (swap! loop-env/cache assoc id entry)
      (with-redefs [env/context-enterable?
                    (constantly true)

                    env/dispose-sandbox!
                    #(swap! disposed conj %)

                    loop-env/open-env!
                    (fn [_ _]
                      (throw (ex-info "unexpected eager rebuild" {})))]

        (f id entry disposed)))))

(defdescribe
  reload-sandbox-lifecycle-test
  (it "defers a reload on the turn's own thread until the turn returns"
      (with-reload-cache (fn [id entry disposed]
                           (with-redefs [turn/turn! (fn [environment _ _]
                                                      (loop-env/mark-policy-reload!)
                                                      (expect (empty? @disposed))
                                                      (expect (= (:environment entry) environment))
                                                      :finished)]
                             (expect (= :finished (lp/send! id "reload")))
                             (expect (= [(:environment entry)] @disposed))
                             (expect (identical? entry (get @loop-env/cache id)))))))
  ;; #305: a working session keeps its sandbox however many turns it runs; only
  ;; idleness, memory pressure or a `/reload` replaces it.
  (it "keeps one sandbox across many turns"
      (with-reload-cache (fn [id entry disposed]
                           (let [opened (atom 0)]
                             (with-redefs [turn/turn! (fn [environment _ _]
                                                        (expect (= (:environment entry)
                                                                   environment))
                                                        :finished)
                                           loop-env/open-env! (fn [_ _]
                                                                (swap! opened inc)
                                                                {:marker :fresh})]

                               (dotimes [_ 12]
                                 (expect (= :finished (lp/send! id "work"))))
                               (expect (zero? @opened))
                               (expect (empty? @disposed))
                               (expect (identical? entry (get @loop-env/cache id))))))))
  (it "closes a busy sandbox after the turn even when turn or bookkeeping fails"
      (doseq [failure [nil :turn :bookkeeping]]
        (with-reload-cache
          (fn [id entry disposed]
            (let [started (promise)
                  release (promise)
                  touch @#'loop-env/touch-entry!]

              (with-redefs [turn/turn! (fn [_ _ _]
                                         (deliver started true)
                                         (when (= ::timeout (deref release 5000 ::timeout))
                                           (throw (ex-info "test turn was not released" {})))
                                         (when (= failure :turn) (throw (ex-info "turn failed" {})))
                                         :finished)
                            loop-env/touch-entry! (fn [cur]
                                                    (when (= failure :bookkeeping)
                                                      (throw (ex-info "bookkeeping failed" {})))
                                                    (touch cur))]

                (let [turn (future (try (lp/send! id "busy") (catch Exception _ :failed)))]
                  (try (expect (= true (deref started 5000 ::timeout)))
                       (dotimes [_ 2]
                         (loop-env/mark-policy-reload!))
                       (expect (empty? @disposed))
                       (deliver release true)
                       (expect (= (if (= failure :turn) :failed :finished)
                                  (deref turn 5000 ::timeout)))
                       (expect (= [(:environment entry)] @disposed))
                       (expect (not (.isLocked ^java.util.concurrent.locks.ReentrantLock
                                               (:lock entry))))
                       (finally (deliver release true) (future-cancel turn))))))))))
  (it
    "does not close a replacement entry while holding its predecessor's lock"
    (with-reload-cache
      (fn [id _ disposed]
        (let [fresh
              (new-cache-entry {:marker :replacement})

              lock
              (proxy [java.util.concurrent.locks.ReentrantLock] []
                (tryLock [] (swap! loop-env/cache assoc id fresh) (proxy-super tryLock)))]

          (swap! loop-env/cache assoc id (assoc (new-cache-entry {:marker :displaced}) :lock lock))
          (loop-env/mark-policy-reload!)
          (expect (empty? @disposed))
          (expect (identical? fresh (get @loop-env/cache id)))))))
  (it "keeps a failed rebuild stale and reports its error instead of entering a closed sandbox"
      (with-reload-cache (fn [id entry _]
                           (loop-env/mark-policy-reload!)
                           (with-redefs [env/context-enterable?
                                         (constantly false)

                                         turn/turn!
                                         (fn [& _]
                                           (throw (ex-info "must not run a turn" {})))]

                             (expect (= "unexpected eager rebuild"
                                        (try (lp/send! id "retry rebuild")
                                             nil
                                             (catch clojure.lang.ExceptionInfo e (ex-message e)))))
                             (expect (identical? entry (get @loop-env/cache id)))
                             (expect (not (.isLocked ^java.util.concurrent.locks.ReentrantLock
                                                     (:lock entry)))))))))

(defdescribe session-sandbox-bindings-test
             (it "does not expose resource_stop in the sandbox"
                 (let [environment (loop-env/create-environment ::router {:db :memory})]
                   (try (let [result
                              (direct-exec/execute-code
                                environment
                                "print('resource_stop' in globals(), 'fold_session' in globals())")]
                          (expect (nil? (:error result)) (pr-str result))
                          (expect (= "False True" (str/trim (str (:stdout result))))))
                        (finally (loop-env/dispose-environment! environment))))))

(defdescribe reload-unbuilt-sandbox-test
             (it "does not start a worker just to close it"
                 (with-redefs [loop-env/cache
                               (atom {})

                               loop-env/policy-reload-epoch
                               (atom 0)]

                   (let [environment
                         {:python-sandbox (atom (delay (throw (ex-info "must stay lazy" {}))))
                          :python-context-retired-atom (atom false)}

                         entry
                         (new-cache-entry environment)]

                     (swap! loop-env/cache assoc (java.util.UUID/randomUUID) entry)
                     (loop-env/mark-policy-reload!)
                     (expect (not (realized? @(:python-sandbox environment))))
                     (expect @(:python-context-retired-atom environment))))))

;; #408: `/reload` in one session retired the Python sandbox of every other session,
  ;; also when their security policy did not change.
(defdescribe
  reload-policy-scope-test
  (it "keeps the sandbox of a session whose policy the reload did not change"
      (with-redefs [loop-env/cache
                    (atom {})

                    loop-env/policy-reload-epoch
                    (atom 0)]

        (let [environments
              (repeatedly 2 #(loop-env/create-environment ::router {:db :memory}))

              entries
              (mapv new-cache-entry environments)

              disposed
              (atom [])]

          (try (doseq [entry entries]
                 (swap! loop-env/cache assoc (java.util.UUID/randomUUID) entry))
               (with-redefs [env/dispose-sandbox! #(swap! disposed conj (:session-id %))]
                 (loop-env/mark-policy-reload!))
               (expect (= 0 (count @disposed)))
               (expect (= [false false] (mapv (comp boolean loop-env/policy-stale?) entries)))
               (finally (run! loop-env/dispose-environment! environments))))))
  (it "retires only the sandbox whose policy changed or cannot be checked"
      (with-redefs [loop-env/cache
                    (atom {})

                    loop-env/policy-reload-epoch
                    (atom 0)

                    env/context-enterable?
                    (constantly true)]

        (let [kept
              (new-cache-entry {:marker :kept :policy-current? (constantly true)})

              changed
              (new-cache-entry {:marker :changed :policy-current? (constantly false)})

              failing
              (new-cache-entry {:marker :failing
                                :policy-current? #(throw (ex-info "unreadable policy" {}))})

              disposed
              (atom [])]

          (doseq [entry [kept changed failing]]
            (swap! loop-env/cache assoc (java.util.UUID/randomUUID) entry))
          (with-redefs [env/dispose-sandbox! #(swap! disposed conj (:marker %))]
            (loop-env/mark-policy-reload!))
          (expect (= #{:changed :failing} (set @disposed)))
          (expect (not (loop-env/policy-stale? kept)))
          (expect (loop-env/policy-stale? changed))
          (expect (loop-env/policy-stale? failing))))))

;; #415: a reload kept the extension rows of a running session. The session missed new
  ;; tools, and its stale rows called into the registration that replaced theirs.
(defdescribe
  python-extension-reseat-test
  (let [row
        (fn [ext-name scope version]
          (cond-> {:ext/name ext-name :version version}
            scope
            (assoc :ext/source-scope scope)))

        native
        (row "native" nil 1)

        session
        (fn [sid root rows]
          {:environment {:session-id sid
                         :runtime-id session-runtime/python-id
                         :workspace/root root
                         :extensions (atom rows)}})

        rows
        #(mapv (juxt :ext/name :ext/source-scope :version) @(get-in % [:environment :extensions]))

        reseat!
        #((get @@#'python-extensions/change-listeners ::loop-env/reseat-legacy-extensions) %)]

    (it "rebuilds the rows in creation order and keeps the rows that no catalog supplies"
        (expect (= [["native" nil 1] ["kept" "global" 2] ["added" "global" 1] ["shadow" "project" 1]
                    ["project" "project" 2] ["package" nil 2] ["client" nil 2] ["custom" nil 1]]
                   (mapv (juxt :ext/name :ext/source-scope :version)
                         (#'loop-env/reseated-extensions
                          [native (row "removed" "global" 1) (row "kept" "global" 1)
                           (row "project" "project" 1) (row "client" nil 1) (row "custom" nil 1)
                            (assoc (row "package" nil 2)
                                    :com.blockether.vis.internal.extension.package-catalog/package true)]
                          [native (row "kept" "global" 2) (row "shadow" "global" 1)
                           (row "added" "global" 1) (row "package" "global" 3)]
                          [(row "shadow" "project" 1) (row "project" "project" 2)]
                          [(row "client" nil 2)])))))
    (it
      "reseats every session on a global change and keeps its project rows"
      (let [a
            (session "a" "/vis-415/a" [native (row "tool" "global" 1) (row "proj-a" "project" 1)])

            b
            (session "b" "/vis-415/b" [native (row "tool" "global" 1) (row "proj-b" "project" 1)])]

        (with-redefs [loop-env/cache
                      (atom {:a a :b b})

                      extension/registered-extensions
                      (fn [root]
                        (cond-> [native (row "tool" "global" 2) (row "new" "global" 1)]
                          root
                          (conj (row "other" "project" 1))))

                      client-extensions/extensions-for
                      (constantly [])]

          (reseat! {:project-root nil}))
        (expect (= [["native" nil 1] ["tool" "global" 2] ["new" "global" 1] ["proj-a" "project" 1]]
                   (rows a)))
        (expect (= [["native" nil 1] ["tool" "global" 2] ["new" "global" 1] ["proj-b" "project" 1]]
                   (rows b)))))
    (it "reseats only the sessions of the project whose catalog changed"
        (let [a
              (session "a" "/vis-415/a" [native (row "proj-a" "project" 1)])

              b
              (session "b" "/vis-415/b" [native (row "proj-b" "project" 1)])

              before
              @(get-in b [:environment :extensions])]

          (with-redefs [loop-env/cache
                        (atom {:a a :b b})

                        extension/registered-extensions
                        (fn [root]
                          (cond-> [native]
                            (= "/vis-415/a" root)
                            (conj (row "proj-a" "project" 2))))

                        client-extensions/extensions-for
                        (constantly [])]

            (reseat! {:project-root "/vis-415/a"}))
          (expect (= [["native" nil 1] ["proj-a" "project" 2]] (rows a)))
          (expect (identical? before @(get-in b [:environment :extensions])))))
    (it "reseats the other sessions when one of them fails"
        (let [a
              (session "a" "/vis-415/a" [(row "tool" "global" 1)])

              b
              (session "b" "/vis-415/b" [(row "tool" "global" 1)])]

          (with-redefs [loop-env/cache
                        (atom {:a a :b b})

                        extension/registered-extensions
                        (constantly [(row "tool" "global" 2)])

                        client-extensions/extensions-for
                        #(if (= "a" %) (throw (ex-info "client registry failed" {})) [])]

            (reseat! {:project-root nil}))
          (expect (= [["tool" "global" 1]] (rows a)))
          (expect (= [["tool" "global" 2]] (rows b)))))))

;; Regression, issue #106: a Settings flip only reached live tool bindings when it
  ;; arrived through the gateway HTTP handler, which called
  ;; `sync-cached-extension-symbols!` inline. A flip made anywhere else — the TUI
  ;; settings dialog calls `toggles/set-enabled!` directly, as does any extension —
  ;; persisted to state.yml and refreshed nothing: every other cached session kept
  ;; its stale tool surface (no `shell`, no `subprocess`) until a restart.
(defdescribe
  toggle-change-refreshes-cached-envs-test
  (describe
    "a toggle change from ANY channel"
    (it "refreshes extension bindings in every idle cached env"
        (toggles/register-toggle! {:id "loop_test_fanout" :label "Fan-out" :default false})
        (let [k
              "toggle-fanout-test/idle"

              entry
              (new-cache-entry {:marker :idle})

              synced
              (atom [])]

          (swap! env-cache assoc k entry)
          (try (with-redefs [loop-env/sync-active-extension-symbols! (fn [e]
                                                                       (swap! synced conj e))]
                 ;; NOT the HTTP handler: the bare toggles API the TUI
                 ;; dialog and every extension flip goes through.
                 (toggles/set-enabled! "loop_test_fanout" true))
               (expect (some #(= {:marker :idle} %) @synced))
               (finally (swap! env-cache dissoc k)
                        (toggles/set-enabled! "loop_test_fanout" false)))))
    (it "leaves a session that is mid-turn to its own next-turn sync"
        (toggles/register-toggle!
          {:id "loop_test_fanout_busy" :label "Fan-out busy" :default false})
        (let [k
              "toggle-fanout-test/busy"

              entry
              (new-cache-entry {:marker :busy})

              ^java.util.concurrent.locks.ReentrantLock lock
              (:lock entry)

              release
              (promise)

              started
              (promise)

              holder
              (doto (Thread. ^Runnable
                             (fn []
                               (.lock lock)
                               (deliver started true)
                               (try @release (finally (.unlock lock)))))
                (.setDaemon true)
                (.start))

              synced
              (atom [])]

          (swap! env-cache assoc k entry)
          (try @started
               (with-redefs [loop-env/sync-active-extension-symbols! (fn [e]
                                                                       (swap! synced conj e))]
                 (toggles/set-enabled! "loop_test_fanout_busy" true))
               (expect (not-any? #(= {:marker :busy} %) @synced))
               (finally (deliver release true)
                        (.join holder 1000)
                        (swap! env-cache dissoc k)
                        (toggles/set-enabled! "loop_test_fanout_busy" false)))))))

;; A session-scoped write changes only its own session. The fan-out refreshed every
  ;; idle cached session, so a TUI reasoning change waited 140-350 ms on the gateway.
(defdescribe session-setting-refreshes-own-env-test
             (it "refreshes only the cached env of the session that a session-scoped write changes"
                 (let [own
                       (java.util.UUID/randomUUID)

                       other
                       (java.util.UUID/randomUUID)

                       synced
                       (atom [])]

                   (swap! env-cache assoc
                     own
                     (new-cache-entry {:marker :own})
                     other
                     (new-cache-entry {:marker :other}))
                   (try (with-redefs [loop-env/sync-active-extension-symbols!
                                      (partial swap! synced conj)]
                          (#'loop-env/refresh-cached-settings!
                           {:scope "session" :target-id (str own) :id "reasoning_level"}))
                        (expect (some #(= {:marker :own} %) @synced))
                        (expect (not-any? #(= {:marker :other} %) @synced))
                        (finally (swap! env-cache dissoc own other))))))

(defdescribe env-reaper-enablement-test
             (it "starts for the RSS budget even when every older policy is off"
                 (let [enabled? (deref #'loop-env/env-reaper-enabled?)]
                   (expect (true? (with-redefs [loop-env/env-reaper-interval-ms (delay 1000)
                                                loop-env/env-idle-ttl-ms (delay 0)
                                                loop-env/env-cache-max (delay 0)
                                                loop-env/env-rss-budget-mb (delay 1)]

                                    (enabled?))))
                   (expect (false? (with-redefs [loop-env/env-reaper-interval-ms (delay 1000)
                                                 loop-env/env-idle-ttl-ms (delay 0)
                                                 loop-env/env-cache-max (delay 0)
                                                 loop-env/env-rss-budget-mb (delay 0)
                                                 loop-env/system-free-floor-pct (delay 0)]

                                     (enabled?))))))
             (it "samples bounded runtime metrics without mutating the cache"
                 (let [before
                       (count @env-cache)

                       snapshot
                       (loop-env/gateway-runtime-metrics)]

                   (expect (= before (:env-cache-size snapshot)))
                   (expect (pos? (:jvm-heap-max-bytes snapshot)))
                   (expect (pos? (:process-rss-bytes snapshot)))
                   (expect (not (neg? (:jvm-gc-count-total snapshot))))
                   (expect (pos? (:jvm-thread-count snapshot))))))

(defdescribe env-system-pressure-test
             ;; Regression #543: Vis used less than its RSS budget, another program held
             ;; the memory, and the machine panicked with 62 swap files.
             (it "stops an idle sandbox when the machine is low on memory, below the RSS budget"
                 (let [k "system-pressure-test/fresh"]
                   (swap! env-cache assoc k (new-cache-entry {}))
                   (try (with-redefs-fn {#'loop-env/env-rss-budget-mb (delay 1048576)
                                         #'loop-env/process-rss-bytes (constantly (* 1024 1024))
                                         #'loop-env/system-free-floor-pct (delay 25)
                                         #'loop-env/system-free-pct (constantly 10)}
                          (fn []
                            (expect (pos? (reap-idle-envs!)))
                            (expect (not (contains? @env-cache k)))))
                        (finally (swap! env-cache dissoc k)))))
             (it "keeps the sandbox with enough free memory or with the gate off"
                 (let [pressure? (deref #'loop-env/memory-pressure?)]
                   (with-redefs-fn {#'loop-env/env-rss-budget-mb (delay 1048576)
                                    #'loop-env/system-free-floor-pct (delay 25)}
                     (fn []
                       (expect (true? (pressure? (* 1024 1024) 24)))
                       (expect (false? (pressure? (* 1024 1024) 25)))
                       (expect (false? (pressure? (* 1024 1024) nil)))))
                   (with-redefs-fn {#'loop-env/env-rss-budget-mb (delay 1048576)
                                    #'loop-env/system-free-floor-pct (delay 0)}
                     (fn []
                       (expect (false? (pressure? (* 1024 1024) 0)))))))
             (it "reads the free percent of the machine without a process"
                 (let [free-pct ((deref #'loop-env/system-free-pct))]
                   (expect (or (nil? free-pct) (<= 0 (long free-pct) 100)))
                   (when (str/includes? (str/lower-case (System/getProperty "os.name")) "mac")
                     (expect (some? free-pct))))))

(defdescribe env-rss-pressure-test
             (it "detects the native memory an embedded interpreter holds outside the JVM heap"
                 (let [pressure? (deref #'loop-env/memory-pressure?)]
                   (with-redefs-fn {#'loop-env/env-rss-budget-mb (delay 1)
                                    #'loop-env/process-rss-bytes (constantly (* 2 1024 1024))}
                     (fn []
                       (expect (true? (pressure?))))))))

(defdescribe
  emergency-context-fold-projection-test
  (describe
    "one-shot overflow rescue"
    (it
      "folds the OLDEST settled work only, shrinks wire input, and leaves canonical history unchanged"
      (let [large
            (apply str (repeat 20000 "x"))

            content
            [{:type "text" :text large}
             {:type "tool_use" :id "tc" :name "grep" :input {"query" "x"}}]

            trailer
            [(stub-tool-iter {:id 1 :content content}) (stub-tool-iter {:id 2 :content content})]

            original
            trailer

            recovery
            (emergency-fold-projection [{:role "system" :content "stable"}]
                                       trailer
                                       []
                                       {:provider :openai :model "gpt"}
                                       "gpt-4o"
                                       (constantly 1000000))]

        (expect (some? recovery))
        (expect (< (:after-tokens recovery) (:before-tokens recovery)))
        ;; Graduated: the newest iteration survives verbatim because folding the
        ;; oldest one already fits the budget.
        (expect (= #{"t1/i1"} (:scopes recovery)))
        (expect (= original trailer))
        (expect (= "stable"
                   (-> recovery
                       :messages
                       first
                       :content)))
        (expect (some #(re-find #"Emergency transport fold" (str (:content %)))
                      (:messages recovery)))
        (expect (some #(re-find #"1 tool call" (str (:content %))) (:messages recovery)))))
    ;; Regression, LongMemEval run of 2026-10-23: Haiku answered pasted chat logs
    ;; without tool calls. Its turn 16 overflowed, and the rescue found nothing to fold,
    ;; because the user messages of earlier turns were not foldable units.
    (it
      "after an overflow folds the OLDEST earlier chat turns whole, user messages included"
      (let [large
            (apply str (repeat 20000 "x"))

            boundary
            (fn [edge position text & [current?]]
              [(str "t" position "/" (name edge))
               (cond-> {:turn/boundary edge
                        :turn/position position
                        :preserved-thinking/replay? false
                        :turn/messages [{:role (if (= :request edge) "user" "assistant")
                                         :content text}]}
                 current?
                 (assoc :turn/current? true))])

            trailer
            [(boundary :request 1 (str "OLDEST LOG " large)) (boundary :closing 1 "OK")
             (boundary :request 2 (str "MIDDLE LOG " large)) (boundary :closing 2 "OK")
             (boundary :request 3 "What degree did I graduate with?" true)]

            rescue
            (fn [reason]
              (emergency-fold-projection []
                                         trailer
                                         []
                                         {:provider :openai :model "gpt"}
                                         "gpt-4o"
                                         (fn [before]
                                           (- (long before) 1000))
                                         {:reason reason}))

            recovery
            (rescue nil)

            text
            (str/join "\n" (map (comp str :content) (:messages recovery)))]

        (expect (some? recovery))
        (expect (= #{1} (get-in recovery [:summary "turns"])))
        (expect (= 1 (:folded-turns recovery)))
        (expect (not (str/includes? text "OLDEST LOG")))
        (expect (str/includes? text "MIDDLE LOG"))
        (expect (str/includes? text "What degree did I graduate with?"))
        (expect (str/includes? text "1 earlier turn(s) with their messages"))
        ;; The budget fold leaves the user messages to a model-written gist.
        (expect (nil? (rescue :budget)))))
    (it "treats tool-only payloads as foldable context"
        ;; Boundary contract: Svar owns canonical structured-message token counting;
        ;; overflow rescue must inherit that count instead of treating tool payloads as free.
        (let [large
              (apply str (repeat 8000 "x"))

              content
              [{:type "tool_use" :id "tc" :name "py3" :input {"code" large}}]

              trailer
              [(stub-tool-iter {:id 1 :content content}) (stub-tool-iter {:id 2 :content content})]

              recovery
              (emergency-fold-projection []
                                         trailer
                                         []
                                         {:provider :openai :model "gpt-4o"}
                                         "gpt-4o"
                                         (fn [n]
                                           (- (long n) 100)))]

          (expect (some? recovery))
          (expect (< 1000 (long (:before-tokens recovery))))
          (expect (pos? (long (:saved-tokens recovery))))))
    (it "measures the estimator's undercount from the refused request, never a constant"
        (let [;; Session cd24926e: the provider priced the very same 132-iteration seed at
              ;; 1,437,952 where the local estimator read 963,503.
              factor
              (estimator-undercount 1437952 963503)

              budget
              (overflow-fold-budget {:reported-tokens 1437952 :reported-limit 1000000 :margin 0.9}
                                    963503)]

          (expect (< 1.49 (double factor) 1.5))
          ;; A DIFFERENT mix measures differently — that is the point of measuring.
          (expect (< 1.09 (double (estimator-undercount 1100 1000)) 1.11))
          ;; A generous estimator buys no extra room, and an unmeasurable side stays nil.
          (expect (= 1.0 (estimator-undercount 500 1000)))
          (expect (nil? (estimator-undercount nil 963503)))
          (expect (nil? (estimator-undercount 1437952 0)))
          ;; The budget is spent in LOCAL currency, and priced back through the measured
          ;; factor it lands under the provider's limit instead of hoping to.
          (expect (< 600000 (long budget) 606000))
          (expect (< (* (double budget) (double factor)) 1000000.0))
          ;; Blind path: no provider numbers to measure, so bisect our own estimate only.
          (expect (= 5000 (overflow-fold-budget {:cut 0.5} 10000)))
          (expect (= 5000 (overflow-fold-budget {:reported-limit 999 :cut 0.5} 10000)))
          (expect (nil? (overflow-fold-budget {} 10000)))))
    (it
      "escalates: each rescue folds strictly more, then goes terminal"
      (let [content
            [{:type "text" :text (apply str (repeat 5000 "x"))}
             {:type "tool_use" :id "tc" :name "grep" :input {"query" "x"}}]

            trailer
            (mapv (fn [i]
                    (stub-tool-iter {:id i :content content}))
                  (range 1 13))

            state
            (atom {:attempts 0})

            overflow
            (ex-info "Context overflow"
                     {:type :svar.core/context-overflow
                      :source :preflight
                      :input-tokens 20000
                      :max-input-tokens 10000})

            rescue
            (fn []
              (context-overflow-recovery! {:error overflow
                                           :output-started? (atom false)
                                           :recovery-state state
                                           :ctx-atom (atom {})
                                           :turn-input-tokens 0
                                           :base-messages []
                                           :trailer-iters trailer
                                           :summaries []
                                           :replay-target {:provider :openai :model "gpt"}
                                           :replay-policies {}
                                           :model "gpt-4o"}))

            rescues
            (mapv (fn [_]
                    (rescue))
                  (range 4))]

        (expect (= [1 2 3 nil] (mapv :attempt rescues)))
        (expect (nil? (last rescues)))
        ;; Every rescue keeps recent work; only the oldest prefix collapses.
        (expect (every? #(< (count (:scopes %)) (count trailer)) (butlast rescues)))
        (expect (apply < (mapv #(count (:scopes %)) (butlast rescues))))
        (expect (apply > (mapv :after-tokens (butlast rescues))))
        (expect (every? #(<= (long (:after-tokens %)) (long (:budget-tokens %))) (butlast rescues)))
        ;; Every rescue reports the undercount it measured, and its projection priced
        ;; through that measurement stays under the limit the provider refused.
        (expect (every? #(some? (:estimator-undercount %)) (butlast rescues)))
        (expect (every? #(= :preflight (:rejection-source %)) (butlast rescues)))
        (expect (every? #(= :svar-message-estimate (:projection-count-source %)) (butlast rescues)))
        (expect (not-any? #(contains? % :provider-tokens) (butlast rescues)))
        (expect (every? #(< (* (double (:after-tokens %)) (double (:estimator-undercount %)))
                            (double (:reported-input-limit %)))
                        (butlast rescues)))
        (expect (not-any? #(contains? (:scopes %) "t1/i12") (butlast rescues)))))
    (it "preserves existing semantic fold gists"
        (let [large
              (apply str (repeat 5000 "x"))

              content
              [{:type "text" :text large}
               {:type "tool_use" :id "tc" :name "grep" :input {"query" "x"}}]

              trailer
              [(stub-tool-iter {:id 1 :content content}) (stub-tool-iter {:id 2 :content content})]

              recovery
              (emergency-fold-projection
                []
                trailer
                [{"scopes" #{"t1/i1"} "gist" "IMPORTANT ROOT CAUSE" "at_turn" 1}]
                {:provider :openai :model "gpt"}
                "gpt-4o"
                (constantly 1000000))

              contents
              (mapv (comp str :content) (:messages recovery))]

          (expect (= #{"t1/i2"} (:scopes recovery)))
          (expect (some #(str/includes? % "IMPORTANT ROOT CAUSE") contents))
          (expect (some #(str/includes? % "Emergency transport fold") contents))))
    (it "refuses a retry whose folded estimate still exceeds the provider budget"
        (let [content
              [{:type "text" :text (apply str (repeat 5000 "x"))}
               {:type "tool_use" :id "tc" :name "grep" :input {"query" "x"}}]

              trailer
              [(stub-tool-iter {:id 1 :content content})]]

          (expect (nil? (emergency-fold-projection []
                                                   trailer
                                                   []
                                                   {:provider :openai :model "gpt"}
                                                   "gpt-4o"
                                                   (constantly 1))))))
    (it "distinguishes replay-safe lifecycle chunks from output and side effects"
        (expect (false? (provider-output-chunk? {:phase :provider-call})))
        (expect (false? (provider-output-chunk? {:phase :response-parse})))
        (doseq [phase [:reasoning :content :assistant-prose]]
          (expect (false? (provider-output-chunk? {:phase phase :delta ""})))
          (expect (true? (provider-output-chunk? {:phase phase :delta "output"}))))
        (doseq [phase [:form-start :tool-start :form-result]]
          (expect (true? (provider-output-chunk? {:phase phase})))))
    (it
      "performs exactly one smaller retry, preserves live and canonical input, then terminates"
      (let [large
            (apply str (repeat 30000 "x"))

            content
            [{:type "text" :text large}
             {:type "tool_use" :id "tc" :name "grep" :input {"query" "x"}}]

            canonical
            [(stub-tool-iter {:id 1 :content content})]

            original
            canonical

            base
            [{:role "system" :content "stable"} {:role "user" :content "CURRENT USER REQUEST"}]

            calls
            (atom [])

            rescue-state
            (atom {:attempts 0})

            output?
            (atom false)

            ctx-atom
            (atom {"session_turn" 1})

            overflow
            (ex-info "Context overflow"
                     {:type :svar.tokens/context-overflow
                      :source :preflight
                      :input-tokens 20000
                      :max-input-tokens 10000})

            terminal
            (loop [messages (into base
                                  (conversation-suffix canonical {:provider :openai :model "gpt"}))]
              (swap! calls conj messages)
              (let [result (try (throw overflow) (catch Exception e e))]
                (if-let [recovery (context-overflow-recovery! {:error result
                                                               :output-started? output?
                                                               :recovery-state rescue-state
                                                               :ctx-atom ctx-atom
                                                               :turn-input-tokens 0
                                                               :base-messages base
                                                               :trailer-iters canonical
                                                               :summaries []
                                                               :replay-target {:provider :openai
                                                                               :model "gpt"}
                                                               :replay-policies {}
                                                               :model "gpt-4o"})]
                  (recur (:messages recovery))
                  result)))]

        (expect (= 2 (count @calls)))
        (expect (< (count (pr-str (second @calls))) (count (pr-str (first @calls)))))
        (expect (every? #(some (fn [m]
                                 (= "CURRENT USER REQUEST" (:content m)))
                               %)
                        @calls))
        (expect (= original canonical))
        (expect (= :svar.tokens/context-overflow (:type (ex-data terminal))))
        (expect (= 20000 (get-in @ctx-atom ["engine_utilization" "last_request_tokens"])))
        (expect (= 10000 (get-in @ctx-atom ["engine_utilization" "model_input_limit"])))))))

(defdescribe
  session-rebase-prompt-prefix-test
  ;; Regression: a large fold rebased the standing session block only at the next
  ;; turn start, so that turn changed its stable prefix and missed the prompt cache.
  (it
    "carries the rebased session block in the fold request and keeps it next turn"
    (let [router
          (svar/make-router [{:id :lmstudio
                              :base-url "http://127.0.0.1:1234/v1"
                              :api-key "test"
                              :models [{:name "model" :input-limit 50000}]}])

          environment
          (loop-env/create-environment router {:db :memory})

          requests
          (atom [])

          texts
          (fn [messages]
            (filter string? (tree-seq coll? seq messages)))

          system-prefix
          (fn [messages]
            (filterv #(= "system" (:role %)) messages))

          delta-count
          (fn [messages]
            (->> (texts (remove #(= "system" (:role %)) messages))
                 (map #(count (re-seq #"session\[\"" %)))
                 (reduce + 0)))

          run-turn!
          (fn [request]
            (iteration/iteration-loop environment
                                      request
                                      {:session-turn-id (persistance/db-store-session-turn!
                                                          (:db-info environment)
                                                          {:parent-session-id (:session-id
                                                                                environment)
                                                           :user-request request})}))]

      (try (with-redefs [svar/session-capability
                         (constantly nil)

                         svar/ask-code!
                         (fn [_ opts]
                           (let [idx (count (swap! requests conj (:messages opts)))]
                             ;; The first iteration folds enough settled work to rebase.
                             (when (= 1 idx)
                               (swap! (:session-rebase-atom environment) assoc :pending? true))
                             (merge {:api-usage {:input-tokens 1000 :output-tokens 1}
                                     :routed/provider-id :lmstudio
                                     :routed/model "model"
                                     :tokens {}}
                                    (if (= 1 idx)
                                      {:stop-reason :tool-calls
                                       :tool-calls [{:id "call-1"
                                                     :name "py3"
                                                     :input {:code "print('settled evidence')"}}]}
                                      {:stop-reason :end :tool-calls [] :content "done"}))))]

             (run-turn! "fold settled work")
             (run-turn! "continue"))
           (let [[first-request fold-request next-turn]
                 @requests

                 block
                 (:block @(:standing-ctx-atom environment))]

             (expect (= 3 (count @requests)))
             (expect (not= (system-prefix first-request) (system-prefix fold-request)))
             (expect (some #(str/includes? % block) (texts (system-prefix fold-request))))
             ;; Kept steps after the new block can hold older values, so the delta after
             ;; them states the current ones (fold-context-restate-test).
             (expect (< (delta-count first-request) (delta-count fold-request)))
             (expect (= (system-prefix fold-request) (system-prefix next-turn))))
           (finally (loop-env/dispose-environment! environment))))))

(defn- overflow-loop-scenario
  "Exercise overflow handling, Python execution and the following provider request."
  [{:keys [carried responses request-estimate]}]
  (let [router
        (svar/make-router [{:id :lmstudio
                            :base-url "http://127.0.0.1:1234/v1"
                            :api-key "test"
                            :models [{:name "model" :input-limit 50000}]}])

        environment
        (loop-env/create-environment router {:db :memory})

        tid
        (persistance/db-store-session-turn! (:db-info environment)
                                            {:parent-session-id (:session-id environment)
                                             :user-request "CURRENT REQUEST"})

        requests
        (atom [])

        signals
        (atom [])

        successes
        (atom 0)

        summaries
        (#'transcript/current-session-summaries environment)

        replacements
        (cond-> {#'transcript/prior-turn-trailer
                 (fn [& _]
                   [["t1/request"
                     {:turn/boundary :request
                      :turn/position 1
                      :preserved-thinking/replay? false
                      :turn/messages [{:role "user" :content "PRIOR REQUEST"}]}]
                    ["t1/closing"
                     {:turn/boundary :closing
                      :turn/position 1
                      :preserved-thinking/replay? false
                      :turn/messages [{:role "assistant" :content "PRIOR OUTCOME"}]}]])
                 #'svar/ask-code!
                 (fn [_ opts]
                   (let [messages
                         (:messages opts)

                         n
                         (svar/count-messages "model" messages)]

                     (swap! requests conj messages)
                     (if (> n 50000)
                       (throw (ex-info "Context overflow"
                                       {:type :svar.core/context-overflow
                                        :source :preflight
                                        :input-tokens n
                                        :max-input-tokens 50000}))
                       (let [{:keys [code text]}
                             (nth responses @successes {})

                             id
                             (str "call-" (swap! successes inc))

                             call
                             {:id id :name "py3" :input {:code code}}]

                         (merge {:api-usage {:input-tokens n :output-tokens 1} :tokens {}}
                                (if code
                                  (cond-> {:stop-reason :tool-calls :tool-calls [call]}
                                    text
                                    (assoc :assistant-message
                                      {:role "assistant"
                                       :content [{:type "text" :text text}
                                                 (assoc call :type "tool_use")]}))
                                  {:stop-reason :end :tool-calls [] :content "done"}))))))}
          carried
          (assoc #'transcript/resumable-prompt-message-base
            (fn [_history _provider _model _context _turn ledger _stable _current]
              {:messages carried :summaries ledger :resumed? true}))

          request-estimate
          (assoc #'iteration/request-context-estimator
            (fn [& _]
              request-estimate)))]

    (try (with-redefs-fn replacements
           (fn []
             (tel/with-handler
               ::overflow-test
               (fn [signal]
                 (when (contains? #{::transcript/context-token-counts
                                    ::iteration/context-overflow-emergency-fold
                                    ::iteration/context-overflow-terminal
                                    ::iteration/context-proactive-fold}
                                  (:id signal))
                   (swap! signals conj (select-keys signal [:id :data]))))
               {:async? false}
               (iteration/iteration-loop environment "CURRENT REQUEST" {:session-turn-id tid}))))
         {:requests @requests
          :counts (mapv :data (filter #(= ::transcript/context-token-counts (:id %)) @signals))
          :rescues (mapv :data
                         (filter #(= ::iteration/context-overflow-emergency-fold (:id %)) @signals))
          :proactive (mapv :data (filter #(= ::iteration/context-proactive-fold (:id %)) @signals))
          :summaries-unchanged? (= summaries (#'transcript/current-session-summaries environment))}
         (finally (loop-env/dispose-environment! environment)))))

(defdescribe
  resumed-context-overflow-test
  ;; Regression: a refused carried prefix hid all prior settled work from the
  ;; first iteration's emergency fold. Force a missed estimate so these cases
  ;; keep exercising real preflight rejection independently of proactive folding.
  (it "rebuilds a refused carried prefix and keeps the next iteration canonical"
      (let [carried
            [{:role "system" :content "stable"}
             {:role "assistant"
              :content (str "CARRIED PAYLOAD " (apply str (repeat 80000 "old work ")))}
             {:role "user" :content "CURRENT REQUEST"}]

            {:keys [requests counts rescues summaries-unchanged?]}
            (overflow-loop-scenario {:carried carried
                                     :request-estimate (constantly 0)
                                     :responses [{:code "print('LIVE RESULT')"} {}]})]

        (expect (= 3 (count requests)))
        (expect (> (svar/count-messages "model" (first requests)) 50000))
        (expect (= [:resumed :canonical :canonical] (mapv :prompt-base counts)))
        (expect (= [0 1 0] (mapv :context-recovery-attempt counts)))
        (expect (= [:canonical-rebuild] (mapv :projection-kind rescues)))
        (expect summaries-unchanged?)
        (doseq [messages (rest requests)]
          (let [text (str messages)]
            (expect (not (str/includes? text "CARRIED PAYLOAD")))
            (expect (str/includes? text "CURRENT REQUEST"))
            (expect (str/includes? text "PRIOR OUTCOME"))
            (expect (< (svar/count-messages "model" messages) 50000))))
        (expect (str/includes? (str (last requests)) "LIVE RESULT"))))
  (it "retains a transport fold across the next successful iteration without changing the ledger"
      (let [{:keys [requests counts rescues summaries-unchanged?]}
            (overflow-loop-scenario
              {:request-estimate (constantly 0)
               :responses [{:code "print('old result')"
                            :text (str "SETTLED PAYLOAD " (apply str (repeat 80000 "old work ")))}
                           {:code "print('LIVE RESULT')"} {}]})]
        (expect (= 4 (count requests)))
        (expect (= [:succeeded :context-overflow :succeeded :succeeded] (mapv :outcome counts)))
        (expect (= [:emergency-fold] (mapv :projection-kind rescues)))
        (expect summaries-unchanged?)
        (doseq [messages (drop 2 requests)]
          (expect (not (str/includes? (str messages) "SETTLED PAYLOAD")))
          (expect (str/includes? (str messages) "Emergency transport fold")))
        (expect (str/includes? (str (last requests)) "LIVE RESULT")))))

(defdescribe proactive-context-fold-test
             ;; A low previous usage/hint must not let an oversized pending request reach
             ;; preflight. Both inherited history and newly completed tool work are foldable.
             (it "rebuilds an oversized resumed base before the first provider request"
                 (let [carried
                       [{:role "system" :content "stable"}
                        {:role "assistant"
                         :content (str "CARRIED PAYLOAD " (apply str (repeat 80000 "old work ")))}
                        {:role "user" :content "CURRENT REQUEST"}]

                       {:keys [requests counts rescues summaries-unchanged?]}
                       (overflow-loop-scenario {:carried carried
                                                :responses [{:code "print('LIVE RESULT')"} {}]})]

                   (expect (= 2 (count requests)))
                   (expect (every? #(= :succeeded (:outcome %)) counts))
                   (expect (every? #(= :canonical (:prompt-base %)) counts))
                   (expect (every? #(zero? (:context-recovery-attempt %)) counts))
                   (expect (empty? rescues))
                   (expect summaries-unchanged?)
                   (doseq [messages requests]
                     (expect (<= (svar/count-messages "model" messages) 45000))
                     (expect (not (str/includes? (str messages) "CARRIED PAYLOAD")))
                     (expect (str/includes? (str messages) "CURRENT REQUEST"))
                     (expect (str/includes? (str messages) "PRIOR OUTCOME")))
                   (expect (str/includes? (str (last requests)) "LIVE RESULT"))))
             (it "folds growth before a follow-up request and does not resurrect it afterwards"
                 (let [{:keys [requests counts rescues proactive summaries-unchanged?]}
                       (overflow-loop-scenario
                         {:responses [{:code "print('old result')"
                                       :text (str "SETTLED PAYLOAD "
                                                  (apply str (repeat 80000 "old work ")))}
                                      {:code "print('LIVE RESULT')"} {}]})]
                   (expect (= 3 (count requests)))
                   (expect (every? #(= :succeeded (:outcome %)) counts))
                   (expect (empty? rescues))
                   (expect (= [:proactive-fold] (mapv :projection-kind proactive)))
                   (expect (every? #(not (contains? % :attempt)) proactive))
                   (expect summaries-unchanged?)
                   (doseq [messages (rest requests)]
                     (expect (<= (svar/count-messages "model" messages) 45000))
                     (expect (not (str/includes? (str messages) "SETTLED PAYLOAD")))
                     (expect (str/includes? (str messages) "Proactive transport fold")))
                   (expect (str/includes? (str (last requests)) "LIVE RESULT")))))

(defdescribe
  request-token-count-reuse-test
  (it "counts an unchanged request message once across budgeting and health"
      ;; JVM dogfooding: pre-request estimation and post-response health repeated BPE work.
      (let [probe
            (apply str (repeat 50 "REQUEST TOKEN COUNT PROBE ą中42; "))

            router
            (svar/make-router [{:id :fixture
                                :api-key "test"
                                :base-url "http://127.0.0.1:1/v1"
                                :models [{:name "gpt-4o" :input-limit 200000}]}])

            environment
            (loop-env/create-environment router {:db :memory})

            count-messages
            svar/count-messages

            counted
            (atom [])]

        (try (with-redefs [svar/session-capability
                           (constantly nil)

                           svar/count-messages
                           (fn (^long [model messages] (count-messages model messages {}))
                             (^long [model messages opts] (swap! counted into (for [message
                                                                                    messages

                                                                                    :when
                                                                                    (str/includes?
                                                                                      (str
                                                                                        (:content
                                                                                          message))
                                                                                      probe)]

                                                                                [model message]))
                              (count-messages model messages opts)))

                           svar/ask-code!
                           (fn [_ _]
                             {:stop-reason :end
                              :content "Done"
                              :provider :fixture
                              :model "gpt-4o"
                              :api-usage {:input-tokens 2000 :output-tokens 1}})]

               (let [result (turn/run-turn! environment
                                            probe
                                            {:routing {:provider :fixture :model "gpt-4o"}})]
                 (expect (= "Done" (get-in result [:answer :answer])))
                 (expect (seq @counted))
                 (expect (= #{1} (set (vals (frequencies @counted)))))))
             (finally (loop-env/dispose-environment! environment))))))

(defdescribe
  request-context-estimator-test
  (it "adds pending assistant/tool/user growth once to exact provider input, including cached input"
      (let [prior
            [{:role "system" :content "stable"} {:role "user" :content "old request"}]

            context
            {:id "same-tools-and-account" :fixed-prefix-weight 20}

            entry
            {:messages prior
             :input-tokens 10000
             :cache-read-tokens 10000
             :at-ms 0
             :prompt-cache-context context}

            estimate
            (estimate-from-request-fixtures {[:openai "gpt-4o"] entry} :openai "gpt-4o" context)

            tail
            [{:role "assistant" :content "new reasoning and answer"}
             {:role "user"
              :content [{:type "tool_result" :tool_use_id "call-1" :content "new result"}]}
             {:role "user" :content "CURRENT REQUEST"}]]

        (expect (= 10000 (estimate prior)))
        (expect (= (+ 10000
                      (- (svar/count-messages "gpt-4o" tail) (svar/count-messages "gpt-4o" [])))
                   (estimate (into prior tail))))))
  (it "invalidates the usage anchor after a rewrite, route change, or fixed-prefix change"
      (let [prior
            [{:role "user" :content "old request"}]

            context
            {:id "original" :fixed-prefix-weight 20}

            entry
            {:messages prior :input-tokens 10000 :prompt-cache-context context}

            history
            {[:openai "gpt-4o"] entry}]

        (doseq [[provider model ctx messages]
                [[:other "gpt-4o" context prior] [:openai "other-model" context prior]
                 [:openai "gpt-4o" (assoc context :id "different-account") prior]
                 [:openai "gpt-4o" (assoc context :fixed-prefix-weight 21) prior]
                 [:openai "gpt-4o" nil prior]
                 [:openai "gpt-4o" context [{:role "user" :content "rewritten conversation"}]]]]
          (expect (= (svar/count-messages model messages)
                     ((estimate-from-request-fixtures history provider model ctx) messages))))))
  (it "ignores missing or invalid usage"
      (let [messages
            [{:role "user" :content (apply str (repeat 1000 "reasoning "))}]

            context
            {:id "original" :fixed-prefix-weight 20}

            local
            (svar/count-messages "gpt-4o" messages)]

        (doseq [input [nil 0 -1]]
          (expect (= local
                     ((estimate-from-request-fixtures
                        {[:openai "gpt-4o"]
                         {:messages messages :input-tokens input :prompt-cache-context context}}
                        :openai
                        "gpt-4o"
                        context)
                       messages)))))))

(defdescribe
  provider-usage-calibration-regression-test
  ;; Issue #173: an accepted prefix must not be estimated a second time at 2.2x.
  (it
    "uses measured input for the exact prefix and counts only the new tail locally"
    (let [prior
          [{:role "user" :content (apply str (repeat 10000 "evidence "))}]

          tail
          [{:role "assistant" :content "new evidence"}]

          context
          {:id "same-route" :fixed-prefix-weight 20}

          estimate
          (estimate-from-request-fixtures
            {[:openai "gpt-4o"] {:messages prior :input-tokens 4500 :prompt-cache-context context}}
            :openai
            "gpt-4o"
            context)]

      (expect (> (svar/count-messages "gpt-4o" prior) 9000))
      (expect (= 4500 (estimate prior)))
      (expect (= (+ 4500 (- (svar/count-messages "gpt-4o" tail) (svar/count-messages "gpt-4o" [])))
                 (estimate (into prior tail))))
      (expect (nil? (#'iteration/pre-request-context-projection
                     {:request-messages (into prior tail)
                      :model "gpt-4o"
                      :budget-tokens 6000
                      :count-messages-fn estimate
                      :canonical-base-messages-fn (fn []
                                                    (throw (ex-info "Unexpected lossy fold"
                                                                    {})))})))))
  (it "counts only the tail when provider usage already priced the prefix"
      (let [prior
            [{:role "user" :content "accepted input"}]

            tail
            [{:role "assistant" :content "new output"}]

            context
            {:id "same-route" :fixed-prefix-weight 20}

            counted
            (atom [])]

        (with-redefs [svar/count-messages (fn ^long [_ messages]
                                            (swap! counted conj (vec messages))
                                            (+ 3 (count messages)))]
          (let [estimate (estimate-from-request-fixtures
                           {[:openai "gpt-4o"]
                            {:messages prior :input-tokens 500 :prompt-cache-context context}}
                           :openai
                           "gpt-4o"
                           context)]
            (expect (= 501 (estimate (into prior tail))))
            (expect (= [[] tail] @counted)))))))

(defdescribe
  pre-request-context-projection-test
  (it "does no canonical work below budget, but acts at the boundary including pending user input"
      (let [base
            [{:role "user" :content "CURRENT REQUEST"}]

            messages
            (conj base {:role "assistant" :content (apply str (repeat 1000 "old work "))})

            n
            (svar/count-messages "gpt-4o" messages)

            calls
            (atom 0)

            opts
            {:request-messages messages
             :base-messages messages
             :trailer-iters []
             :summaries []
             :replay-target {:provider :openai :model "gpt-4o"}
             :model "gpt-4o"
             :canonical-base-messages-fn (fn []
                                           (swap! calls inc)
                                           base)
             :canonical-trailer-iters []}]

        (expect (nil? (#'iteration/pre-request-context-projection
                       (assoc opts :budget-tokens (inc n)))))
        (expect (zero? @calls))
        (let [projection (#'iteration/pre-request-context-projection (assoc opts :budget-tokens n))]
          (expect (= 1 @calls))
          (expect (= base (:messages projection)))
          (expect (= :canonical-rebuild (:projection-kind projection))))))
  (it "will not drop immutable input or install a nonshrinking or still-oversized projection"
      (let [request
            [{:role "user" :content (apply str (repeat 1000 "CURRENT REQUEST "))}]

            opts
            {:request-messages request
             :base-messages request
             :trailer-iters []
             :summaries []
             :replay-target {:provider :openai :model "gpt-4o"}
             :model "gpt-4o"
             :budget-tokens 100}]

        (expect (nil? (#'iteration/pre-request-context-projection opts)))
        (expect (nil? (#'iteration/pre-request-context-projection
                       (assoc opts
                         :canonical-base-messages-fn (constantly request)
                         :canonical-trailer-iters []))))))
  (it
    "uses measured prefix pressure even while the local estimate and last-input hint are small"
    (let [base
          [{:role "user" :content "CURRENT REQUEST"}]

          target
          {:provider :openai :model "gpt-4o"}

          trailer
          (mapv #(stub-tool-iter {:id %
                                  :content [{:type "text"
                                             :text (apply str
                                                     (repeat (if (= 3 %) 20000 1000) "work "))}]})
                [1 2 3])

          prior
          (into base (conversation-suffix (subvec trailer 0 2) target))

          request
          (into base (conversation-suffix trailer target))

          context
          {:id "same-prefix" :fixed-prefix-weight 20}

          estimate
          (estimate-from-request-fixtures
            {[:openai "gpt-4o"] {:messages prior :input-tokens 30000 :prompt-cache-context context}}
            :openai
            "gpt-4o"
            context)

          projection
          (#'iteration/pre-request-context-projection
           {:request-messages request
            :base-messages base
            :trailer-iters trailer
            :summaries []
            :replay-target target
            :model "gpt-4o"
            :budget-tokens 45000
            :count-messages-fn estimate})]

      (expect (< (svar/count-messages "gpt-4o" request) 45000))
      (expect (>= (:before-tokens projection) 45000))
      (expect (= 1 (:folded-scopes projection)))
      (expect (<= (estimate (:messages projection)) 45000))
      (expect (str/includes? (str (:messages projection)) "CURRENT REQUEST")))))

(defdescribe
  pre-request-tool-result-fold-test
  (it
    "folds large tool results while retaining semantic gists and recent tool pairs"
    (let [base
          [{:role "user" :content "CURRENT REQUEST"}]

          target
          {:provider :openai :model "gpt-4o"}

          raw
          [(stub-tool-iter {:id 1})
           (assoc-in (stub-tool-iter {:id 2})
             [1 :forms-vec 0 :stdout]
             (str "TOOL PAYLOAD " (apply str (repeat 10000 "old work "))))
           (assoc-in (stub-tool-iter {:id 3}) [1 :forms-vec 0 :stdout] "LIVE RESULT")]

          ledger
          [{"scopes" #{"t1/i1"} "gist" "MEANINGFUL FINDING" "at_turn" 1}]

          visible
          (#'transcript/apply-summaries raw ledger)

          request
          (into base (conversation-suffix visible target))

          projection
          (#'iteration/pre-request-context-projection
           {:request-messages request
            :base-messages base
            :trailer-iters visible
            :summaries ledger
            :replay-target target
            :model "gpt-4o"
            :budget-tokens 1500})

          text
          (str (:messages projection))]

      (expect (= #{"t1/i2"} (:scopes projection)))
      (expect (= :proactive-fold (:projection-kind projection)))
      (expect (<= (svar/count-messages "gpt-4o" (:messages projection)) 1500))
      (expect (str/includes? text "MEANINGFUL FINDING"))
      (expect (str/includes? text "LIVE RESULT"))
      (expect (str/includes? text "tc-3"))
      (expect (not (str/includes? text "TOOL PAYLOAD"))))))

(defdescribe
  canonical-overflow-projection-test
  (it
    "folds a canonical rebuild when rebuilding alone is still over budget"
    (let [base
          [{:role "system" :content "stable"} {:role "user" :content "CURRENT REQUEST"}]

          request
          (conj base {:role "assistant" :content (apply str (repeat 30000 "old work "))})

          trailer
          [(stub-tool-iter {:id 1
                            :content [{:type "text" :text (apply str (repeat 5000 "work "))}]})
           (stub-tool-iter {:id 2
                            :content [{:type "text" :text (apply str (repeat 5000 "work "))}]})]

          n
          (svar/count-messages "gpt-4o" request)

          recovery
          (context-overflow-recovery!
            {:error (ex-info "Context overflow"
                             {:type :svar.core/context-overflow
                              :source :preflight
                              :input-tokens n
                              :max-input-tokens 8000})
             :output-started? (atom false)
             :recovery-state (atom {:attempts 0})
             :ctx-atom (atom {})
             :turn-input-tokens 0
             :request-messages request
             :base-messages request
             :trailer-iters []
             :summaries []
             :canonical-base-messages-fn (constantly base)
             :canonical-trailer-iters trailer
             :replay-target {:provider :openai :model "gpt-4o"}
             :model "gpt-4o"})]

      (expect (= :emergency-fold (:projection-kind recovery)))
      (expect (= n (:before-tokens recovery)))
      (expect (< (:after-tokens recovery) 7201))
      (expect (= base (:canonical-base-messages recovery)))
      (expect (some? (:summary recovery)))))
  (it "never rebuilds or retries after output, for unrelated errors, or without shrinkage"
      (let [request
            [{:role "user" :content "CURRENT REQUEST"}]

            overflow
            (ex-info "Context overflow" {:type :svar.core/context-overflow})]

        (doseq [[error output?] [[overflow true] [(ex-info "Unrelated" {}) false] [overflow false]]]
          (let [calls (atom 0)
                state (atom {:attempts 0})
                result (context-overflow-recovery! {:error error
                                                    :output-started? (atom output?)
                                                    :recovery-state state
                                                    :ctx-atom (atom {})
                                                    :turn-input-tokens 0
                                                    :request-messages request
                                                    :base-messages request
                                                    :trailer-iters []
                                                    :summaries []
                                                    :canonical-base-messages-fn (fn []
                                                                                  (swap! calls inc)
                                                                                  request)
                                                    :canonical-trailer-iters []
                                                    :replay-target {:provider :openai
                                                                    :model "gpt-4o"}
                                                    :model "gpt-4o"})]

            (expect (nil? result))
            (expect (nil? (:last-after-tokens @state)))
            (expect (= (if (and (= error overflow) (not output?)) 1 0) @calls)))))))

(defdescribe attachment-reinspection-wire-test
             (it "renders a reinspection image as a canonical vision message"
                 (let [wired-images
                       #(get-in (#'transcript/replay-image-plan [[1 %]]) [1 :images])

                       image-messages
                       (deref #'transcript/iteration-image-messages)

                       msg
                       (first (image-messages {:images (wired-images {:reinspect-attachments
                                                                      [{:id "att-1"
                                                                        :media-type "image/png"
                                                                        :base64
                                                                        replay-png-b64}]})}))]

                   (expect (= "user" (:role msg)))
                   (expect (= "image_url" (get-in msg [:content 0 :type])))
                   (expect (= (str "data:image/png;base64," replay-png-b64)
                              (get-in msg [:content 0 :image_url :url]))))))

(def ^:private env-gap-router-error (deref #'loop-router/env-gap-router-error))

(defdescribe
  env-gap-router-error-test
  (describe
    "an empty fleet caused by an unset ${NAME}"
    (it "names the variable instead of svar's generic 'at least one provider'"
        (let [cfg
              {:providers
               [{:id :rbi-genai :api-key "${VIS_TEST_UNSET_RBI_KEY}" :models [{:name "gpt-4o"}]}]}

              svar-err
              (ex-info "make-router requires at least one provider" {:type :svar/no-providers})

              restated
              (env-gap-router-error cfg svar-err)]

          (expect (str/includes? (ex-message restated) "VIS_TEST_UNSET_RBI_KEY"))
          (expect (str/includes? (ex-message restated) "rbi-genai"))
          ;; The TUI routes on the cause chain + `:type` — both must survive.
          (expect (= :svar/no-providers (:type (ex-data restated))))
          (expect (:vis/user-error (ex-data restated)))
          (expect (= {:rbi-genai ["VIS_TEST_UNSET_RBI_KEY"]} (:env-gaps (ex-data restated))))
          (expect (identical? svar-err (.getCause ^Throwable restated)))))
    (it "restates through a wrapping exception too"
        (let [cfg
              {:providers [{:id :rbi-genai :api-key "${VIS_TEST_UNSET_RBI_KEY}"}]}

              wrapped
              (ex-info "creating session"
                       {}
                       (ex-info "make-router requires at least one provider"
                                {:type :svar/no-providers}))]

          (expect (str/includes? (ex-message (env-gap-router-error cfg wrapped))
                                 "VIS_TEST_UNSET_RBI_KEY")))))
  (describe "anything else"
            (it "is returned untouched — no env gap, or not a no-providers failure"
                (let [gapped
                      {:providers [{:id :rbi-genai :api-key "${VIS_TEST_UNSET_RBI_KEY}"}]}

                      resolved
                      {:providers [{:id :ok :api-key "sk-literal"}]}

                      svar-err
                      (ex-info "make-router requires at least one provider"
                               {:type :svar/no-providers})

                      other
                      (ex-info "boom" {})]

                  (expect (identical? svar-err (env-gap-router-error resolved svar-err)))
                  (expect (identical? other (env-gap-router-error gapped other)))))))

(defdescribe
  non-correctable-provider-error-test
  "A provider failure the model cannot fix (rate limit, auth, spend cap) must END
   the turn instead of being fed back as a synthetic user message — feeding it
   back re-asks the SAME provider that just refused, which surfaced as repeated
   question/answer pairs before the consecutive-error limit killed the turn."
  (let [fatal? (fn [e]
                 (boolean (::loop-errors/fatal-iteration-error
                            (loop-errors/handle-iteration-exception!
                              e
                              {:iteration 2 :messages [{:role "user" :content "hi"}]}))))]
    (it "fails the turn on a rate limit"
        (expect (fatal? (ex-info "provider rate limited this request"
                                 {:status 429
                                  :provider :anthropic-coding-plan
                                  :body "{\"error\":{\"type\":\"rate_limit_error\"}}"}))))
    (it "fails the turn on an auth failure"
        (expect (fatal? (ex-info "unauthorized" {:status 401 :provider :openai-codex}))))
    (it "fails the turn when svar classifies an account limit as quota exhausted"
        (expect (fatal? (ex-info
                          "Exceptional status code: 400"
                          {:status 400
                           :provider :anthropic-coding-plan
                           :body (str "{\"type\":\"error\",\"error\":{\"type\":"
                                      "\"invalid_request_error\",\"message\":"
                                      "\"Third-party apps now draw from your extra usage.\"}}")}))))
    (it "still feeds a correctable model/code failure back for self-correction"
        (expect (not (fatal? (ex-info "Syntax error in generated code" {:type :vis/code-error})))))
    (it "still feeds a plain internal bug back for self-correction"
        (expect (not (fatal? (ex-info "assert failed" {}))))))
  (it "fails once when a wrapped rate-limit error reaches the gateway"
      ;; Reproduces the HTTP/client wrapper seen by the gateway: the outer
      ;; exception is untyped, while its cause carries the 429 provider data.
      ;; It must be terminal, otherwise iteration-loop adds synthetic user
      ;; feedback and asks the same rate-limited provider again.
      (let [result (loop-errors/handle-iteration-exception!
                     (ex-info "HTTP client request failed"
                              {}
                              (ex-info "provider rate limited this request"
                                       {:status 429
                                        :provider :anthropic-coding-plan
                                        :body "{\"error\":{\"type\":\"rate_limit_error\"}}"}))
                     {:iteration 2 :messages [{:role "user" :content "hi"}]})]
        (expect (true? (::loop-errors/fatal-iteration-error result)))))
  (it "fails once when a wrapped invalid-key error reaches the gateway"
      (let [result (loop-errors/handle-iteration-exception!
                     (ex-info "HTTP client request failed"
                              {}
                              (ex-info "invalid API key" {:status 401 :provider :openai-codex}))
                     {:iteration 2 :messages [{:role "user" :content "hi"}]})]
        (expect (true? (::loop-errors/fatal-iteration-error result))))))

;; Regression, issue #162: a provider-declared `max_output_tokens` cap was folded
  ;; into the terminal provider-failure path, so Vis ended the turn instead of making
  ;; one materially changed, compact recovery iteration.
(defdescribe
  output-budget-exhaustion-recovery-test
  ;; Svar raises this after its own larger-budget re-send; Codex strips the budget
  ;; control, so the failure carries no `:max-output-tokens`.
  (let [cap-data
        {:type :svar.llm/max-tokens-exceeded
         :stream? true
         :reason "max_output_tokens"
         :provider :openai-codex
         :max-output-tokens nil
         :output-budget-resends 0
         :content-acc-len 0
         :reasoning-acc-len 128}

        cap-error
        (ex-info "Stream ended with incomplete response, reason: max_output_tokens" cap-data)]

    (doseq [[label error] [["direct" cap-error]
                           ["wrapped" (ex-info "HTTP client request failed" {} cap-error)]]]
      (it (str "keeps the " label " output-cap signal recoverable and intact")
          (let [result (loop-errors/handle-iteration-exception!
                         error
                         {:iteration 2 :messages [{:role "user" :content "finish the task"}]})
                iteration-error (::loop-errors/iteration-error result)
                feedback (iteration-error-feedback 2 iteration-error "finish the task")]

            (expect (contains? result ::loop-errors/iteration-error))
            (expect (not (::loop-errors/fatal-iteration-error result)))
            (expect (= :svar.llm/max-tokens-exceeded (get-in iteration-error [:data :type])))
            (expect (= "max_output_tokens" (get-in iteration-error [:data :reason])))
            (expect (= "llm-provider/output-budget-exhausted"
                       (get (json/read-json (nth (str/split-lines feedback) 2)) "type"))))))))

(defdescribe
  provider-classification-survives-normalization-test
  ;; A message-less ConnectException was correctly classified while live, but
  ;; became "Provider unavailable" after the loop stored it as an error map.
  (doseq [cause
          [(java.net.ConnectException.) (java.net.UnknownHostException. "gateway.example.com")
           (java.net.http.HttpConnectTimeoutException. "connect timed out")]

          wrapped?
          [false true]]

    (it (str (.getSimpleName (class cause)) " / wrapped=" wrapped?)
        (let [error
              (if wrapped?
                (ex-info "Provider unavailable" {:type :svar.llm/provider-unavailable} cause)
                cause)

              normalized
              (::loop-errors/iteration-error
                (loop-errors/handle-iteration-exception! error {:iteration 1 :messages []}))

              verdict
              (perr/svar-classification error)

              block
              (first (perr/provider-error-content normalized))]

          (expect (= :connect-timeout (:category verdict)))
          (expect (= verdict (perr/svar-classification normalized)))
          (expect (= "Could not connect to provider" (get block "title")))
          (expect (true? (get block "retryable")))
          (expect (str/includes? (get block "explanation")
                                 "connection to the provider could not be established"))
          (expect (str/includes? (get block "next_step") "network/proxy reachability"))
          (expect (not (str/includes? (get block "next_step")
                                      "raise the provider request timeout")))))))

;; Regression: a stream that ended before the provider's terminal marker reached
  ;; the log as class/message/type alone. Svar had already measured WHY — the last
  ;; SSE event, the finish reason, how much had streamed — and `format-exception-short`
  ;; dropped all of it, while the fatal line called the failure a rate limit /
  ;; auth / spend cap problem and sent the reader after a billing bug.
(defdescribe
  provider-failure-diagnostics-test
  "Svar refuses to resend a stream once output has been rendered, so a truncation
   is TERMINAL by design and the log line is the only record left. It must carry
   svar's bounded stream-finalization evidence and name the classified kind."
  (let [reasoning-transcript
        (apply str (repeat 200 "reasoning-transcript "))

        truncated
        (ex-info "Stream ended before terminal marker."
                 {:type :svar.core/stream-truncated
                  :stream? true
                  :url "https://gateway.example.com/v1/messages"
                  :stream-finalization {:terminal? false
                                        :terminal-kind nil
                                        :terminal-event-type nil
                                        :last-event-type "content_block_delta"
                                        :finish-reason nil
                                        :incomplete? false
                                        :incomplete-reason nil
                                        :content-acc-len 0
                                        :reasoning-acc-len 4200
                                        :http-status 200}
                  :content-acc-len 0
                  :reasoning-acc-len 4200
                  :partial-content nil
                  :reasoning reasoning-transcript})

        format-exception-short
        #'com.blockether.vis.internal.loop.errors/format-exception-short

        log-message
        #'com.blockether.vis.internal.loop.errors/non-correctable-log-message

        short-form
        (format-exception-short truncated)]

    (it "keeps svar's stream-finalization evidence in the logged short form"
        (expect (= {:terminal? false
                    :last-event-type "content_block_delta"
                    :incomplete? false
                    :content-acc-len 0
                    :reasoning-acc-len 4200
                    :http-status 200}
                   (:stream-finalization short-form))))
    (it "keeps a zero accumulator length — the fact that no content ever streamed"
        (expect (= 0 (:content-acc-len short-form)))
        (expect (= 4200 (:reasoning-acc-len short-form))))
    (it "never copies the streamed transcript into the log"
        (expect (nil? (:reasoning short-form)))
        (expect (nil? (:partial-content short-form)))
        (expect (not (str/includes? (pr-str short-form) "reasoning-transcript"))))
    (it "names the classified kind in the fatal line instead of a spend cap"
        (expect (str/includes? (log-message (ex-info "provider rate limited this request"
                                                     {:status 429
                                                      :provider :anthropic-coding-plan}))
                               "(rate-limit)")))
    (it "still ends the turn and carries the evidence onto the turn row"
        (let [result (loop-errors/handle-iteration-exception!
                       truncated
                       {:iteration 14 :messages [{:role "user" :content "hi"}]})]
          (expect (true? (::loop-errors/fatal-iteration-error result)))
          (expect (= "content_block_delta"
                     (get-in (::loop-errors/iteration-error result)
                             [:stream-finalization :last-event-type])))))))

(defdescribe
  user-configuration-error-test
  "An unset `${API_KEY}` env var (issues #51/#54) reaches the loop as a
   `:vis/user-error` / `:svar/no-providers` failure. The model cannot export a
   shell variable, so the turn must end ONCE with the actionable message —
   not be fed back for self-correction and not be flattened into the generic
   provider card."
  (let [handle
        (fn [e]
          (loop-errors/handle-iteration-exception! e
                                                   {:iteration 1
                                                    :messages [{:role "user" :content "hi"}]}))

        fatal?
        (fn [e]
          (boolean (::loop-errors/fatal-iteration-error (handle e))))

        user-error-content
        #'com.blockether.vis.internal.loop.errors/user-error-content

        env-gap
        (ex-info (str
                   "No usable provider — can't use rbi-genai: "
                   "RBI_GENAI_API_KEY is not set.\n"
                   "Set RBI_GENAI_API_KEY in your shell (export NAME=value) and start vis again.")
                 {:type :svar/no-providers
                  :vis/user-error true
                  :env-gaps {:rbi-genai ["RBI_GENAI_API_KEY"]}})]

    (it "fails the turn on an unset provider env var" (expect (fatal? env-gap)))
    (it "fails the turn when the user error is only on a cause"
        (expect (fatal? (ex-info "iteration failed" {} env-gap))))
    (it "fails the turn on a bare :svar/no-providers failure"
        (expect (fatal? (ex-info "make-router requires at least one provider"
                                 {:type :svar/no-providers}))))
    (it "renders the actionable env-var message instead of the generic provider card"
        (let [blocks
              (user-error-content (::loop-errors/iteration-error (handle env-gap)))

              block
              (first blocks)]

          (expect (= 1 (count blocks)))
          (expect (= "error" (get block "type")))
          (expect (= "config_error" (get block "code")))
          (expect (str/includes? (get block "message") "RBI_GENAI_API_KEY is not set"))
          (expect (false? (get block "retryable")))))))

;; Regression, issue #105: Vis used to override Svar's terminal 402 quota
  ;; classification with its own legacy billing kind.
(defdescribe
  quota-error-is-terminal-test
  (it "ends a 402 turn once and preserves Svar's actionable quota card"
      (let [result
            (loop-errors/handle-iteration-exception!
              (ex-info "Exceptional status code: 402"
                       {:status 402
                        :provider :anthropic-coding-plan
                        :body "{\"error\":{\"message\":\"Payment required: add credits\"}}"})
              {:iteration 1 :messages [{:role "user" :content "hi"}]})

            block
            (first (perr/provider-error-content (::loop-errors/iteration-error result)))]

        (expect (true? (::loop-errors/fatal-iteration-error result)))
        (expect (= "provider_quota_exhausted" (get block "code")))
        (expect (str/includes? (get block "message") "plan, usage limits")))))

;; The default pair before and after a Settings change, over one two-provider fleet.
(def ^:private luna-route {:default-provider :openai-codex :default-model "gpt-5.6-luna"})

(def ^:private opus-route
  {:default-provider :anthropic-coding-plan :default-model "claude-opus-5-5"})

(defn- with-project-routers
  "Call `(f context)` with an empty router cache, an empty session cache and a stub
   fleet whose default pair is `@selection`. `context` holds a temporary `:project`
   root, the session `:cache` and `:builds`, the root of each router build."
  [selection f]
  (let [fleet
        [{:id :openai-codex :models [{:name "gpt-5.6-luna"}]}
         {:id :anthropic-coding-plan :models [{:name "claude-opus-5-5"}]}]

        current
        (fn []
          (merge {:providers fleet} @selection))

        builds
        (atom [])

        cache
        (atom {})

        project
        (.getCanonicalPath (.toFile (java.nio.file.Files/createTempDirectory
                                      "vis-route"
                                      (make-array java.nio.file.attribute.FileAttribute 0))))]

    (with-redefs-fn {#'loop-router/router-atom (atom {})
                     #'loop-router/build-router (fn [config]
                                                  (swap! builds conj (workspace/cwd-root))
                                                  {:providers (mapv #(select-keys % [:id :models])
                                                                    (:providers config))})
                     #'loop-router/refresh-router-models! (fn [_]
                                                            nil)
                     #'config/load-config (fn [& _]
                                            (current))
                     #'config/current-config current
                     #'loop-env/cache cache}
      #(f {:project project :cache cache :builds builds}))))

(defn- routed-pair
  "The provider and model that a turn without a session pick runs on with `router`."
  [router]
  ((juxt :provider :name) (loop-router/resolve-effective-model router)))

(defn- project-router
  "The router that a new session in `project` gets."
  [project]
  (binding [workspace/*workspace-root* project]
    (loop-router/get-router)))

(defdescribe
  reload-router-hook-test
  ;; `/reload` used to re-read vis.yml WITHOUT rebuilding the router, so a
  ;; changed `default_model` kept routing to the old model and the TUI footer
  ;; chip kept naming it until a restart.
  (describe
    "reload-router!"
    (it
      "builds nothing while no router exists and no session is cached (lazy first use is preserved)"
      (with-project-routers (atom luna-route)
                            (fn [{:keys [builds]}]
                              (expect (nil? (loop-env/reload-router!)))
                              (expect (= [] @builds)))))
    (it "rebuilds the caller's root from the reloaded config when it had a router"
        (let [selection (atom luna-route)]
          (with-project-routers selection
                                (fn [_]
                                  (expect (= [:openai-codex "gpt-5.6-luna"]
                                             (routed-pair (loop-router/get-router))))
                                  (reset! selection opus-route)
                                  (loop-env/reload-router!)
                                  (expect (loop-router/router-initialized?))
                                  (expect (= [:anthropic-coding-plan "claude-opus-5-5"]
                                             (routed-pair (loop-router/get-router))))))))
    ;; Regression, issue #311: the gateway runs this hook on a request thread with no
    ;; project bound, so the caller's root is the daemon's launch directory. That root
    ;; had no router, so the hook did nothing. The footer named the new default, but
    ;; existing and new sessions of every project kept the old default.
    (it "moves every project router to the new default when the caller's root has none"
        (let [selection (atom luna-route)]
          (with-project-routers
            selection
            (fn [{:keys [project]}]
              (expect (= [:openai-codex "gpt-5.6-luna"] (routed-pair (project-router project))))
              (expect (not= project (workspace/cwd-root)))
              (reset! selection opus-route)
              (loop-env/reload-router!)
              (expect (= [:anthropic-coding-plan "claude-opus-5-5"]
                         (routed-pair (project-router project))))
              (expect (not (loop-router/router-initialized?)) "the caller's root stays lazy")))))
    (it "reseats a cached session of another project on the new default"
        (let [selection (atom luna-route)]
          (with-project-routers
            selection
            (fn [{:keys [project cache]}]
              (swap! cache assoc
                "s-311"
                {:environment
                 {:session-id "s-311" :workspace/root project :router (project-router project)}})
              (reset! selection opus-route)
              (loop-env/reload-router!)
              (expect (= [:anthropic-coding-plan "claude-opus-5-5"]
                         (routed-pair (get-in @cache ["s-311" :environment :router]))))
              (expect (= [:anthropic-coding-plan "claude-opus-5-5"]
                         (routed-pair (project-router project)))))))))
  (describe "/reload wiring"
            (it "is registered as a reload hook that moves project routers to the reloaded config"
                (let [hook
                      (get @@#'extension/reload-hooks
                           :com.blockether.vis.internal.loop.environment/router-reload)

                      selection
                      (atom luna-route)]

                  (expect (ifn? hook))
                  (with-project-routers selection
                                        (fn [{:keys [project]}]
                                          (project-router project)
                                          (reset! selection opus-route)
                                          (hook)
                                          (expect (= [:anthropic-coding-plan "claude-opus-5-5"]
                                                     (routed-pair (project-router project))))))))))

(defdescribe human-input-parks-the-eval-wall-test
             ;; REGRESSION: HITL. Code that ASKS the operator blocks in
             ;; human-input/request!, and the enclosing wall used to bill that
             ;; thinking time — the call died with a timeout while the dialog was
             ;; still on screen and the answer was never applied.
             (it
               "a human-input pause parks the enclosing wall instead of timing out"
               (let [chan (keyword "vis-test" (str "loop-hitl-" (random-uuid)))
                     request-id (promise)
                     clock (atom 10000)
                     {:keys [deadline park]} (rt/parkable-wall @clock 20)]
                 (ce/add-channel-event-listener!
                   chan ::hitl-wall
                   #(when (and (= :view/open (:op %)) (= :input (:kind %)))
                      (deliver request-id (:view-id %))))
                 (try
                   (with-redefs [util/now-ms (fn ^long [] (long @clock))]
                     (let [result
                           (binding [rt/*blocking-wall-park*
                                     (fn [wait]
                                       (park (fn []
                                               (expect (nil? @deadline))
                                               (swap! clock + 1500)
                                               (hi/submit! (deref request-id 0 nil) {"otp" "123456"})
                                               (wait))))]
                             (hi/request! {:title "Login"
                                           :session-id "loop-hitl-session"
                                           :nodes [{:id "otp" :label "OTP"}]
                                           :timeout-ms 1000
                                           :channel-ids [chan]}))]
                       (expect (true? (:is-submitted result)))
                       (expect (= 11520 @deadline))))
                   (finally (ce/remove-channel-event-listener! chan ::hitl-wall))))))

(def ^:private live-views-dir
  "The private var every view record hangs under, redefined per test so nothing
   here writes anywhere near the developer's own `~/.vis`."
  (requiring-resolve 'com.blockether.vis.internal.view.sink/views-dir))

(defn- bind-live-door!
  "The ONE host door these tests need, installed in a SANDBOX session.

   `python-extensions/bind-host!` binds the whole extension surface in the
   unconfined CHILD process, which is not where a sandbox block runs."
  ([pc] (bind-live-door! pc nil))
  ([pc installer]
   (python-host/install-sync-tools! pc
                                    {"__vis_host_live__" (fn [envelope]
                                                           (hi/live-json! envelope))}
                                    (or installer
                                        (fn [session name]
                                          (python-runtime/install-sync-tool! session name))))))

(defn- open-a-view
  "Guest code opening a live view through the host bridge an extension crosses,
   printing the id the engine minted for it."
  []
  (str "import json\n"
       "answer = json.loads(__vis_host_live__(json.dumps("
       "{'op': 'open', 'view': {'session_id': 'vis-test-wall', 'title': 'Watching', "
       "'nodes': [{'id': 'run', 'type': 'status', 'text': 'polling'}]}})))\n"
       "print(answer['view_id'])\n"))

(defn- watching-block
  "Run `code` in a python context of its own under the SHORTEST eval wall the
   engine allows (`rt/MIN_EVAL_TIMEOUT_MS`, 3s), records under a temp directory,
   and answer `[result ids-the-block-left-open]`. Anything left open is closed
   here, so one test cannot leak a view into the next."
  [code]
  (with-redefs-fn {live-views-dir (constantly (java.io.File. (System/getProperty "java.io.tmpdir")
                                                             (str "vis-views-" (random-uuid))))}
    (fn []
      (tpc/with-own [pc {}]
                    (let [;; The bridge an extension crosses for a view, on a context of its own.
                          _
                          (bind-live-door! pc)

                          before
                          (hi/open-live-ids)

                          left
                          #(remove before (hi/open-live-ids))]

                      (try [(binding [rt/*eval-timeout-ms* rt/MIN_EVAL_TIMEOUT_MS]
                              ((deref #'direct-exec/run-python-code) pc code)) (vec (left))]
                           (finally (doseq [view-id (left)]
                                      (hi/close-live! view-id))
                                    (try (env/dispose-python-context! pc)
                                         (catch Throwable _ nil)))))))))

(defdescribe
  live-activity-owner-boundary-test
  ;; Regression #222: the host callback carries the same history as its resulting form.
  (it
    "stamps the observed invocation and persistent Activity history across the Python bridge"
    (with-redefs-fn {live-views-dir (constantly (java.io.File. (System/getProperty "java.io.tmpdir")
                                                               (str "vis-views-" (random-uuid))))}
      (fn []
        (let [environment
              (loop-env/create-environment (helper-router :lmstudio nil) {:db :memory})

              opened
              (atom nil)]

          (try
            (tpc/with-own
              [pc {}]
              (python-host/install-sync-tools!
                pc
                {"__vis_host_live__"
                 (fn [envelope]
                   (let [ctx
                         extension/*tool-event-context*

                         invocation
                         (activity-event/invocation ctx nil)

                         details
                         {:operation :watch_build
                          :presenter :generic
                          :activity {:headline "Watch build" :show-start true}}]

                     (extension/*tool-event-sink*
                       (activity-event/start-event ctx invocation details))
                     (try (binding [extension/*current-invocation-id* (:invocation-id invocation)]
                            (let [answer (hi/live-json! envelope)]
                              (reset! opened (get (json/read-json answer) "view_id"))
                              answer))
                          (finally (extension/*tool-event-sink* (activity-event/terminal-event
                                                                  ctx
                                                                  invocation
                                                                  (assoc details
                                                                    :started-at-ms (util/now-ms)
                                                                    :outcome :succeeded
                                                                    :result nil)))))))}
                (fn [session name]
                  (python-runtime/install-sync-tool! session name)))
              (let [result
                    (#'direct-exec/run-python-code pc (open-a-view) :env environment)

                    owner
                    (:owner (hi/live-view @opened))]

                (expect (nil? (:error result)))
                (expect (some? (:invocation-id owner)))
                (expect (= (:invocation-id owner) (get-in result [:activity :rows 0 :id])))
                (expect (= (:activity-id owner) (get-in result [:activity :history :id])))
                (expect (some? (:activity-id owner)))))
            (finally (when @opened (hi/close-live! @opened))
                     (loop-env/dispose-environment! environment))))))))

(defdescribe
  live-view-cross-session-cleanup-boundary-test
  ;; Regression: B's failed block closed a view that A opened after B started.
  (it
    "keeps A running and files only B's view when overlapping Python blocks fail"
    (with-redefs-fn {live-views-dir (constantly (java.io.File. (System/getProperty "java.io.tmpdir")
                                                               (str "vis-views-" (random-uuid))))}
      (fn []
        (tpc/with-own
          [a-pc {}]
          (tpc/with-own
            [b-pc {}]
            (let [b-started
                  (promise)

                  a-opened
                  (promise)

                  release-a
                  (promise)

                  a-work
                  (atom nil)

                  b-work
                  (atom nil)

                  before
                  (hi/open-live-ids)

                  a-code
                  (str/replace (open-a-view) "vis-test-wall" "session-A")

                  b-code
                  (-> (open-a-view)
                      (str/replace "vis-test-wall" "session-B")
                      (str/replace "Watching" "B view"))]

              (python-host/install-sync-tools!
                a-pc
                {"__vis_host_live__" (fn [envelope]
                                       (let [answer (hi/live-json! envelope)]
                                         (when (= "open" (get (json/read-json envelope) "op"))
                                           (deliver a-opened
                                                    (get (json/read-json answer) "view_id")))
                                         answer))
                 "__vis_test_wait__" (fn []
                                       (deref release-a 10000 nil))}
                (fn [pc name]
                  (python-runtime/install-sync-tool! pc name)))
              (python-host/install-sync-tools! b-pc
                                               {"__vis_host_live__" hi/live-json!
                                                "__vis_test_wait__" (fn []
                                                                      (deliver b-started true)
                                                                      (deref a-opened 10000 nil))}
                                               (fn [pc name]
                                                 (python-runtime/install-sync-tool! pc name)))
              (try
                (reset! b-work (future (#'direct-exec/run-python-code
                                        b-pc
                                        (str "__vis_test_wait__()\n"
                                             b-code
                                             "raise RuntimeError('B deliberate failure')\n")
                                        :env
                                        {:session-id "session-B"})))
                (expect (= true (deref b-started 10000 ::timeout)))
                (reset! a-work
                  (future
                    (#'direct-exec/run-python-code
                     a-pc
                     (str
                       a-code
                       "__vis_test_wait__()\n"
                       "state = json.loads(__vis_host_live__(json.dumps({'op': 'state', 'view_id': answer['view_id']})))\n"
                       "assert state['is_open']\n")
                     :env
                     {:session-id "session-A"})))
                (let [a-id
                      (deref a-opened 10000 ::timeout)

                      b-result
                      (deref @b-work 10000 ::timeout)]

                  (expect (not= ::timeout a-id))
                  (expect (not= ::timeout b-result))
                  (expect (some? (:error b-result)))
                  (expect (= ["session-B"] (mapv :session-id (:attachments b-result))))
                  (expect (str/includes? (str (:stdout b-result)) "# B view"))
                  (expect (not (str/includes? (str (:stdout b-result)) "# Watching")))
                  (expect (some? (hi/live-view a-id)))
                  (expect (empty? (hi/adopt-open-views! "session-A" "A-running")))
                  (expect (empty? (hi/adopt-open-views! "session-B" "B-iteration")))
                  (deliver release-a true)
                  (let [a-result (deref @a-work 10000 ::timeout)]
                    (expect (not= ::timeout a-result))
                    (expect (nil? (:error a-result)))
                    (expect (empty? (:attachments a-result)))
                    (expect (= [a-id] (hi/adopt-open-views! "session-A" "A-iteration")))))
                (finally (deliver release-a true)
                         (deliver a-opened nil)
                         (doseq [work
                                 [@a-work @b-work]

                                 :when work]

                           (deref work 10000 nil)
                           (future-cancel work))
                         (doseq [id (remove before (hi/open-live-ids))]
                           (hi/close-live! id)))))))))))

(defn- cancelled-watching-block
  "The same block as [[watching-block]], stopped the way a person's Cancel stops
   one: the turn's cancellation token is fired the moment the view is up, and the
   guest is killed from outside without ever reaching its own close."
  [code]
  (with-redefs-fn {live-views-dir (constantly (java.io.File. (System/getProperty "java.io.tmpdir")
                                                             (str "vis-views-" (random-uuid))))}
    (fn []
      (tpc/with-own
        [pc {} nil
         {:worker? true
          :jail-enabled? false
          :enabled? false
          :allowed-domains []
          :denied-domains []}]
        (let [_
              (bind-live-door! pc
                               (fn [session name]
                                 (python-worker/install-sync-tool! session session name)))

              before
              (hi/open-live-ids)

              left
              #(remove before (hi/open-live-ids))

              token
              (cancellation/cancellation-token)

              ;; The human watches for a moment, then presses Cancel.
              stopper
              (future (loop [n 0]
                        (if (seq (left))
                          (do (Thread/sleep 200) (cancellation/cancel! token :client-cancel-turn))
                          (when (< n 400) (Thread/sleep 10) (recur (inc n))))))]

          (try [(binding [rt/*eval-timeout-ms* rt/MIN_EVAL_TIMEOUT_MS]
                  ((deref #'direct-exec/run-python-code) pc code :env {:cancel-token token}))
                (vec (left))]
               (finally (deref stopper 5000 nil)
                        (doseq [view-id (left)]
                          (hi/close-live! view-id))
                        (try (env/dispose-python-context! pc) (catch Throwable _ nil)))))))))

(defdescribe live-view-blocking-wait-bridge-test
             (it "waits through the guest host bridge and returns only a timeout envelope"
                 (let [[result left]
                       (watching-block
                         (str (open-a-view)
                              "before = __import__('time').monotonic()\n"
                              "waited = json.loads(__vis_host_live__(json.dumps({'op': 'state', "
                              "'view_id': answer['view_id'], 'after_seq': answer['view']['seq'], "
                              "'timeout_ms': 30})))\n"
                              "assert waited['timed_out'] and 'view' not in waited\n"
                              "assert __import__('time').monotonic() - before >= 0.03\n"
                              "print('waited without polling')\n"))]
                   (expect (nil? (:error result)))
                   (expect (str/includes? (str (:stdout result)) "waited without polling"))
                   (expect (= 1 (count left))))))

(defdescribe live-view-owns-the-eval-wall-test
             ;; Regression, reported from the app: watching a CI run died at `Timeout (300s)` with the
             ;; build still going — five minutes is the eval backstop, and a run worth
             ;; showing a human takes fifteen. Worse, the pane the wall left behind never
             ;; closed: hours later the phone still painted the last poll it had seen and
             ;; still offered a Stop nobody was listening to.
             (describe "a run SHOWING its work holds the wall, and the run's end ends the view"
                       (it "is not killed at the eval wall while a live view is open"
                           (let [[result left] (watching-block
                                                 (str (open-a-view)
                                                      "import time\n" "watch_secs = 4.0\n"
                                                      "time.sleep(watch_secs)\n"
                                                      "print('watched to the end')\n"))]
                             ;; 4s of watching under a 3s wall: without the hold this is `Timeout (3s)`.
                             ;; The delay is a variable, so the literal-sleep floor cannot lift the wall.
                             (expect (false? (:timeout? result)))
                             (expect (some? (re-find #"watched to the end" (str (:stdout result)))))
                             (expect (= 1 (count left)))))
                       (it "closes a view the block never closed, so no pane outlives its run"
                           (let [[result left] (watching-block
                                                 (str (open-a-view)
                                                      "raise RuntimeError('the poll blew up')\n"))]
                             (expect (some? (:error result)))
                             (expect (= [] left))
                             ;; Both halves reach the block that died holding it: the record
                             ;; as a row, the picture in what the block printed.
                             (expect (= 1 (count (:attachments result))))
                             (expect (str/includes? (str (:stdout result)) "# Watching"))))))

(defdescribe
  live-view-outlives-the-block-that-showed-it-test
  ;; Regression, reported from the app: a `gh` watch of a CI run was cancelled
  ;; two hours in. The pane went away, which is right — but nothing of it
  ;; reached the transcript. The block answered a bare
  ;; `java.lang.InterruptedException`, no attachment row was ever filed, and
  ;; everything the human had been watching survived only as an NDJSON record
  ;; on disk that nothing pointed at.
  (describe
    "a stopped block still hands over what it was SHOWING"
    (it "answers the record and the picture of the view a cancel killed"
        (let [outcomes
              (atom [])

              settle-running
              activity/settle-running

              [result left]
              (with-redefs [activity/settle-running (fn [state outcome summary selection]
                                                      (swap! outcomes conj outcome)
                                                      (settle-running state outcome summary selection))]
                (cancelled-watching-block
                  (str (open-a-view)
                       "print('polled once')\n"
                       "__vis_host_live__(json.dumps({'op': 'state', 'view_id': answer['view_id'], "
                       "'after_seq': answer['view']['seq'], 'timeout_ms': 30000}))\n")))

              row
              (first (:attachments result))]

          (expect (= [] left))
          (expect (= [:cancelled] @outcomes))
          ;; The human's half: the record is a ROW, so the gallery and the
          ;; database hold what they watched.
          (expect (= 1 (count (:attachments result))))
          (expect (= "file" (:kind row)))
          (expect (str/ends-with? (str (:filename row)) ".live.ndjson"))
          ;; The model's half: the picture the view ended on, and the lines
          ;; the block printed before the stop.
          (expect (str/includes? (str (:stdout result)) "# Watching"))
          (expect (str/includes? (str (:stdout result)) "polled once"))))))

(defdescribe normalize-tool-input-strings-only-test
             (describe "model-drift and extension EDN are stringified, keys AND values"
                       (it "stringifies keyword/symbol values at every depth"
                           (let [normalize
                                 #'transcript/normalize-tool-input

                                 normalized
                                 (normalize {:op :delete
                                             :paths ['a "b"]
                                             :edits [{:mode :replace/nested}]
                                             :count 3
                                             :is_overwrite true})]

                             (expect (= {"op" "delete"
                                         "paths" ["a" "b"]
                                         "edits" [{"mode" "replace/nested"}]
                                         "count" 3
                                         "is_overwrite" true}
                                        normalized))))))

(defdescribe tool-call-door-strings-only-test
             (describe
               "model drift is repaired once, at the door"
               (it "normalizes every tool call's :input at every depth"
                   (let [door
                         #'transcript/normalize-tool-calls

                         calls
                         (door [{:id "t1"
                                 :name "patch"
                                 :input {:edits [{:path "a.clj" :from_anchor "1:aa" :replace "x"}]}}
                                {:id "t2" :name "delete" :input {:paths ["x"]}}])]

                     (expect (= [{"edits" [{"path" "a.clj" "from_anchor" "1:aa" "replace" "x"}]}
                                 {"paths" ["x"]}]
                                (mapv :input calls)))
                     (expect (= ["t1" "t2"] (mapv :id calls)))))
               (it "repairs a model-drift `\":path\"` key at every depth"
                   ;; svar hands the wire key over verbatim, so a model that writes a leading
                   ;; colon INTO its JSON is repaired here and nowhere else.
                   (let [[tc] (#'transcript/normalize-tool-calls
                               [{:id "p"
                                 :name "patch"
                                 :input {":edits" [{":path" "a.clj" ":from_anchor" "1:aa"}]}}])]
                     (expect (= {"edits" [{"path" "a.clj" "from_anchor" "1:aa"}]} (:input tc)))))))

;; A tool call whose arguments were CORRUPTED inside the provider's own
  ;; tool-call encoding: the model's closing tag arrived mangled
  ;; (`</antmlutparameter>`, `</invoke>`) and the API handed that tag over as the
  ;; VALUE of an argument. Vis ran the call verbatim, so `apropos()` became
  ;; `apropos("</antmlutparameter>\n")` and answered "no unadvertised capabilities
  ;; match" to a question nobody asked, and a `cat` whose JSON the model
  ;; entity-escaped (`&quot;`) reached the tool as one garbage key.
(defdescribe
  tool-call-protocol-leak-test
  (describe
    "a leaked tool-call tag is not an argument value"
    (it "drops the mangled closing tag and runs the call the model meant"
        (let [[tc] (#'transcript/normalize-tool-calls
                    [{:id "a" :name "py3" :input {"code" "</antmlutparameter>\n"}}])]
          (expect (= {} (:input tc)))))
    (it "drops a `</invoke>` value carried under an entity-escaped key"
        (let [[tc] (#'transcript/normalize-tool-calls
                    [{:id "c"
                      :name "cat"
                      :input {"workflows/ci.yml&quot;, &quot;ranges&quot;: [[-1, -1]]}]"
                              "\n</invoke>\n"}}])]
          (expect (= {} (:input tc)))))
    (it "keeps a value that merely MENTIONS the tag"
        (let [[tc] (#'transcript/normalize-tool-calls
                    [{:id "g" :name "grep" :input {"query" "who writes </parameter> here"}}])]
          (expect (= {"query" "who writes </parameter> here"} (:input tc)))))
    ;; The drop is the right repair, but it also ERASES the evidence: the second
    ;; instance of this fault was only ever found because the mangled tag had
    ;; been persisted in `session_turn_iteration.tool_calls`. Nothing corrupt
    ;; reaches engine data now, so the log line is the only trace left of a
    ;; provider that mangled its own tool-call encoding.
    (it "records the argument it dropped"
        (let [{:keys [signals]}
              (tel/with-signals
                (#'transcript/normalize-tool-calls
                 [{:id "a" :name "apropos" :input {"query" "</antmlutparameter>\n"}}]))

              leak
              (first (filter #(= ::transcript/tool-protocol-leak (:id %)) signals))]

          (expect (some? leak))
          (expect (= :warn (:level leak)))
          (expect (= "query"
                     (-> leak
                         :data
                         :argument)))
          (expect (= "</antmlutparameter>\n"
                     (-> leak
                         :data
                         :value))))))
  ;; The same wreckage one level up: the corrupted `arguments` payload never
  ;; decoded to an OBJECT at all. svar's tool-argument decode is strict and
  ;; FAITHFUL — it hands whatever JSON value it read straight back, so
  ;; `"\"</invoke>\""` arrives as a String and `"[1,2]"` as a vector — while
  ;; every consumer past this door (the sandbox program, persistence) reads a
  ;; string-keyed map.
  (describe "an arguments payload that is not an object at all"
            (it "drops a bare string payload and runs the call the model meant"
                (let [[tc] (#'transcript/normalize-tool-calls
                            [{:id "a" :name "py3" :input "</invoke>"}])]
                  (expect (= {} (:input tc)))))
            (it "records the payload it refused"
                (let [{:keys [signals]}
                      (tel/with-signals (#'transcript/normalize-tool-calls
                                         [{:id "a" :name "apropos" :input "</invoke>"}]))

                      leak
                      (first (filter #(= ::transcript/tool-input-not-an-object (:id %)) signals))]

                  (expect (some? leak))
                  (expect (= :warn (:level leak)))
                  (expect (= "</invoke>" (json/read-json (get-in leak [:data :value]))))))))

;; GitHub Copilot bills a request as a FULL premium interaction unless the
  ;; caller marks it `X-Initiator: agent` (a MISSING header means `user`), and
  ;; svar infers that header from message roles. Vis' background one-shots build a
  ;; fresh system+user pair, which reads exactly like a human prompt, so every
  ;; extension helper call used to be billed as a premium user interaction.
(defdescribe
  copilot-agent-initiator-defaults-test
  (it "marks one-shot ask-code! helper calls as agent initiated"
      (expect (= "agent"
                 (get-in (captured-ask-code-opts {:messages [{:role "user" :content "hi"}]})
                         [:opts :llm-headers "X-Initiator"]))))
  (it "marks llm-text! helper calls as agent initiated"
      (expect (= "agent"
                 (get-in (captured-llm-text-opts {:prompt "hi"})
                         [:opts :llm-headers "X-Initiator"]))))
  (it "still lets a caller pin the initiator explicitly"
      (expect (= "user"
                 (get-in (captured-ask-code-opts {:messages [] :llm-headers {"X-Initiator" "user"}})
                         [:opts :llm-headers "X-Initiator"]))))
  (it "applies the routed provider policy to both one-shot helpers"
      (expect (= 600000
                 (get-in (captured-ask-code-opts {:messages []}) [:opts :first-byte-timeout-ms])))
      (expect (= 600000
                 (get-in (captured-llm-text-opts {:prompt "hi"}) [:opts :first-byte-timeout-ms]))))
  (it "keeps explicit helper overrides above provider defaults"
      (expect (= 700000
                 (get-in (captured-ask-code-opts {:messages [] :first-byte-timeout-ms 700000})
                         [:opts :first-byte-timeout-ms]))))
  (it "leaves providers without policy on svar's first-byte default"
      (expect (not (contains? (:opts (captured-svar-ask-code-opts (helper-router :cloud nil)
                                                                  #(loop-router/ask-code! {:messages
                                                                                           []})))
                              :first-byte-timeout-ms)))))

;; Regression: Copilot Claude capped `:deep` to `:balanced`. The cap was written
  ;; for the OPENAI-compatible chat wire, where `reasoning_effort` mis-routed the
  ;; proxy; on the native `/v1/messages` wire the cap only bought thinking
  ;; SHALLOWER than Anthropic's own default effort, which is how a `:deep` turn
  ;; came back with two-word thinking summaries.
(defdescribe casual-reasoning-level-test
             (it "sends the requested depth for Copilot Claude"
                 (expect (= :deep
                            (loop-router/casual-reasoning-level {:provider :github-copilot
                                                                 :name "claude-opus-5"}
                                                                "please refactor the loop"
                                                                :deep))))
             (it "keeps the requested level for casual chat to a provider without adaptive models"
                 (expect (= :deep
                            (loop-router/casual-reasoning-level {:provider :anthropic-coding-plan
                                                                 :name "claude-opus-5"}
                                                                "hey"
                                                                :deep))))
             (it "keeps the requested level for casual chat to a model outside the pattern"
                 (expect (= :deep
                            (loop-router/casual-reasoning-level {:provider :github-copilot
                                                                 :name "gpt-5.6"}
                                                                "hey"
                                                                :deep))))
             (it "names no depth for casual Copilot chat, leaving it to adaptive thinking"
                 (expect (nil? (loop-router/casual-reasoning-level {:provider :github-copilot
                                                                    :name "claude-opus-5"}
                                                                   "hey"
                                                                   :deep)))))

;; Regression, issue #112: the `:provider-call` lifecycle marker carried only the iteration
  ;; and a start timestamp, so a stalled stream had nothing to name — the gateway failed the
  ;; turn without ever telling the human which provider and model went silent.
(defdescribe provider-call-chunk-test
             (it "names the provider and model the call is dispatched to"
                 (expect (= {:phase :provider-call
                             :iteration 3
                             :reason :tool-result
                             :started-at-ms 42
                             :provider "github-copilot"
                             :model "claude-opus-5"}
                            (#'transcript/provider-call-chunk
                             3
                             {:provider :github-copilot :name "claude-opus-5"}
                             42))))
             (it "keeps the gateway backstop past Svar's worst case for one attempt"
                 ;; Copilot's policy: the stall ceiling once equalled Svar's 300s semantic
                 ;; watchdog, so the gateway raced Svar and cancelled a recoverable turn.
                 (expect (= {:first-output-timeout-ms 570000 :stall-timeout-ms 330000}
                            (#'loop-router/provider-watchdog-timeouts
                             {:timeout-ms 900000
                              :ttft-timeout-ms 240000
                              :first-byte-timeout-ms 240000
                              :idle-timeout-ms 120000
                              :semantic-timeout-ms 300000})))
                 ;; Vis defaults: a 200s header wait plus the 300s idle watchdog. After
                 ;; output, Svar's 240s semantic watchdog fires first on the gateway clock:
                 ;; Svar reports each progress event, also one without text.
                 (expect (= {:first-output-timeout-ms 530000 :stall-timeout-ms 270000}
                            (#'loop-router/provider-watchdog-timeouts nil)))
                 ;; A whole-request cap bounds both phases.
                 (expect (= {:first-output-timeout-ms 430000 :stall-timeout-ms 270000}
                            (#'loop-router/provider-watchdog-timeouts {:timeout-ms 400000})))
                 ;; With the semantic watchdog off, only the idle watchdog stays.
                 (expect (= 75000
                            (:stall-timeout-ms (#'loop-router/provider-watchdog-timeouts
                                                {:idle-timeout-ms 45000
                                                 :semantic-timeout-ms nil}))))
                 (expect (= {:first-output-timeout-ms 700 :stall-timeout-ms 600}
                            (select-keys (#'transcript/provider-call-chunk
                                          1
                                          {:provider :lmstudio :name "dense"}
                                          42
                                          {:first-output-timeout-ms 700 :stall-timeout-ms 600})
                                         [:first-output-timeout-ms :stall-timeout-ms])))))

(defdescribe
  provider-resend-deadline-test
  (it "follows the provider policy and an explicit nil that turns a watchdog off"
      (let [limits (loop-router/provider-resend-limits {:idle-timeout-ms 45000
                                                        :semantic-timeout-ms nil})]
        (expect (= {:ttft-timeout-ms 200000 :first-byte-timeout-ms 120000 :idle-timeout-ms 45000}
                   limits))
        (expect (= 75000
                   (svar/watchdog-deadline-ms limits {:started-ms 1000 :byte-ms 30000} 31000))))))

;; Regression: `list_attachments()` located a TOOL artifact by its iteration
  ;; alone, so a descriptor for anything the model produced carried no turn id at
  ;; all — only a user image got `:turn-id` — and nothing on the rail could be
  ;; grouped by the turn it belongs to without a second lookup.
(defdescribe
  attachment-descriptor-test
  "Every `session_attachment` row carries `session_turn_soul_id`, so EVERY
   descriptor carries `:turn-id`. The iteration / tool-call grain is the FINER
   provenance a tool artifact also has, and a user image omits it rather than
   carrying nils."
  (it "gives a tool artifact its turn id, not only its iteration"
      (let [d (shim-attach/attachment-descriptor {:id "a1"
                                                  :source :tool
                                                  :filename "chart.png"
                                                  :version 2
                                                  :media-type "image/png"
                                                  :kind "image"
                                                  :size 7
                                                  :position 0
                                                  :turn-soul-id "turn-1"
                                                  :iteration-id "it-1"
                                                  :tool-call-id "call-1"
                                                  :base64 "PNGDATA"})]
        (expect (= "turn-1" (:turn-id d)))
        (expect (= "it-1" (:iteration-id d)))
        (expect (= "call-1" (:tool-call-id d)))
        (expect (= 2 (:version d)))
        ;; A descriptor is metadata: the payload never rides along.
        (expect (nil? (:base64 d)))))
  (it "gives a user image the same turn id and no tool grain"
      (let [d (shim-attach/attachment-descriptor {:id "u1"
                                                  :source :user
                                                  :filename "photo.png"
                                                  :version 1
                                                  :media-type "image/png"
                                                  :kind "image"
                                                  :size 3
                                                  :position 0
                                                  :turn-soul-id "turn-1"})]
        (expect (= "turn-1" (:turn-id d)))
        (expect (not (contains? d :iteration-id)))
        (expect (not (contains? d :tool-call-id))))))

(def ^:private cache-key (deref #'loop-env/cache-key))

(def ^:private acquire-turn-lock! (deref #'loop-env/acquire-turn-lock!))

(defn- hold-lock-forever!
  "Start a thread that takes `lock` and keeps it until the returned `:release`
   promise is delivered — a turn wedged inside the engine, which is the only way
   to make an off-thread `tryLock` genuinely fail (the lock is reentrant)."
  [^java.util.concurrent.locks.ReentrantLock lock]
  (let [held
        (promise)

        release
        (promise)

        ghost
        (Thread. ^Runnable
                 (fn []
                   (.lock lock)
                   (deliver held true)
                   @release
                   (.unlock lock))
                 "wedged-engine-test-ghost")]

    (.setDaemon ghost true)
    (.start ghost)
    @held
    {:release release :thread ghost}))

(defn- await-lock-queue?
  "Wait for this thread to queue on the lock, not just for time to pass."
  [^java.util.concurrent.locks.ReentrantLock lock ^Thread thread]
  (let [deadline (+ (System/nanoTime) 5000000000)]
    (loop []
      (cond (.hasQueuedThread lock thread) true
            (not (.isAlive thread)) false
            (< (System/nanoTime) deadline) (do (Thread/sleep 5) (recur))
            :else false))))

;; Regression, session e8c9dbc9-388d-43a4-8264-9dd5adec4449: a turn wedged inside
  ;; the engine (parked on CPython's GIL, where `Thread.interrupt` never reaches it)
  ;; never released its session's `ReentrantLock`. The daemon's cancel backstop
  ;; synthesized `turn.cancelled` and reported the session idle — but `send!` took
  ;; that lock with a bare `.lock`, so the NEXT turn parked in `Unsafe.park`
  ;; forever: `turn.started` on the wire, not one event after it, and deaf to its
  ;; own cancel. The session was dead for the life of the daemon.
(defdescribe
  wedged-engine-lock-test
  (describe
    "a turn queued behind a wedged one"
    (it
      "waits while the lock is legitimately held, but stays interruptible"
      (let [id
            "wedge-test/queued"

            k
            (cache-key id)

            entry
            (new-cache-entry {:marker :ghost})

            ghost
            (hold-lock-forever! (:lock entry))

            outcome
            (promise)]

        (swap! env-cache assoc k entry)
        (try (let [queued (Thread.
                            ^Runnable
                            (fn []
                              (try (lp/send! id "hello" {})
                                   (deliver outcome :returned)
                                   (catch InterruptedException _ (deliver outcome :interrupted))
                                   (catch Throwable t (deliver outcome [:threw (str (class t))]))))
                            "wedged-engine-test-queued")]
               (.setDaemon queued true)
               (.start queued)
               ;; a running turn owns the lock: queueing is correct, so nothing resolves
               (expect (await-lock-queue? (:lock entry) queued))
               (expect (not (realized? outcome)))
               ;; ...but a cancel must be able to take this turn OFF that queue
               (.interrupt queued)
               (expect (= :interrupted (deref outcome 5000 :parked-forever)))
               (.join queued 1000))
             (finally (deliver (:release ghost) true)
                      (.join ^Thread (:thread ghost) 2000)
                      (swap! env-cache dissoc k)))))
    (it
      "abandons a CONDEMNED engine and runs on a fresh context"
      (let [id
            "wedge-test/condemned"

            k
            (cache-key id)

            entry
            (new-cache-entry {:marker :ghost})

            ^java.util.concurrent.locks.ReentrantLock dead-lock
            (:lock entry)

            ghost
            (hold-lock-forever! dead-lock)

            got
            (promise)]

        (swap! env-cache assoc k entry)
        (try (with-redefs-fn {#'loop-env/open-env! (fn [_ _]
                                                     {:marker :fresh})}
               (fn []
                 (let [waiter (Thread. ^Runnable
                                       (fn []
                                         (let [e (acquire-turn-lock! id)]
                                           (.unlock ^java.util.concurrent.locks.ReentrantLock
                                                    (:lock e))
                                           (deliver got e)))
                                       "wedged-engine-test-waiter")]
                   (.setDaemon waiter true)
                   (.start waiter)
                   ;; nothing has declared the holder dead yet, so we keep waiting
                   (expect (await-lock-queue? dead-lock waiter))
                   (expect (not (realized? got)))
                   ;; the daemon's cancel backstop declares the turn over
                   (expect (true? (loop-env/condemn-env! id)))
                   (let [fresh (deref got 5000 ::parked)]
                     (expect (not= ::parked fresh))
                     ;; a FRESH env under a FRESH lock — the ghost keeps the old one
                     (expect (= {:marker :fresh} (:environment fresh)))
                     (expect (not (identical? dead-lock (:lock fresh)))))
                   (.join waiter 1000))))
             (finally (deliver (:release ghost) true)
                      (.join ^Thread (:thread ghost) 2000)
                      (swap! env-cache dissoc k)))))
    ;; Regression, session 6e214dfd-6653-42a6-b45a-710864b0ccbd: the user pressed stop
    ;; on a live view. The cancelled turn unwound and released the engine lock, but the
    ;; guest thread it abandoned died OWNING CPython's GIL, so the context could never
    ;; be entered again. The NEXT turn took the free lock, walked into the engine and
    ;; parked in `PythonContext.acquireGil` before its first iteration — `turn.started`,
    ;; zero iterations, buried by the stall watchdog two minutes later, and the same for
    ;; every message sent afterwards. One stop bricked the session for the life of the
    ;; daemon.
    (it
      "abandons an engine whose Python context can no longer be ENTERED"
      (let [id
            "wedge-test/unenterable"

            k
            (cache-key id)

            entry
            (new-cache-entry {:marker :ghost})

            opened
            (atom 0)

            got
            (promise)]

        (swap! env-cache assoc k entry)
        (try (with-redefs-fn {#'loop-env/open-env! (fn [_ _]
                                                     (swap! opened inc)
                                                     {:marker :fresh})
                              ;; the leaked GIL: nothing will ever enter this context
                              #'env/context-enterable? (fn [_]
                                                         false)}
               (fn []
                 (let [waiter (Thread. ^Runnable
                                       (fn []
                                         (let [e (acquire-turn-lock! id)]
                                           (.unlock ^java.util.concurrent.locks.ReentrantLock
                                                    (:lock e))
                                           (deliver got e)))
                                       "wedged-context-test-waiter")]
                   (.setDaemon waiter true)
                   (.start waiter)
                   (let [fresh (deref got 5000 ::parked)]
                     ;; the turn RUNS instead of parking on a context nobody owns
                     (expect (not= ::parked fresh))
                     (expect (= {:marker :fresh} (:environment fresh)))
                     (expect (not (identical? (:lock entry) (:lock fresh))))
                     ;; ...and the rescue is taken ONCE: a fresh context that still
                     ;; refuses is a failure to report, not a reason to mint another
                     (expect (= 1 @opened)))
                   (.join waiter 1000))))
             (finally (swap! env-cache dissoc k)))))
    (it "keeps the SAME engine when its context still answers"
        (let [id
              "wedge-test/enterable"

              k
              (cache-key id)

              entry
              (new-cache-entry {:marker :live})

              opened
              (atom 0)]

          (swap! env-cache assoc k entry)
          (try (with-redefs-fn {#'loop-env/open-env! (fn [_ _]
                                                       (swap! opened inc)
                                                       {:marker :fresh})
                                #'env/context-enterable? (fn [_]
                                                           true)}
                 (fn []
                   (let [e (acquire-turn-lock! id)]
                     (.unlock ^java.util.concurrent.locks.ReentrantLock (:lock e))
                     ;; a healthy context is never thrown away: same entry, same globals
                     (expect (identical? entry e))
                     (expect (zero? @opened)))))
               (finally (swap! env-cache dissoc k)))))
    ;; A new session rebuilt its deferred env in the background while its first turn
    ;; waited on the lock. That turn checked the disposed env and logged it as unsafe.
    (it "takes the env that replaced its entry while the turn waited on the lock"
        (let [id
              "wedge-test/replaced-while-waiting"

              k
              (cache-key id)

              entry
              (new-cache-entry {:marker :deferred})

              ^java.util.concurrent.locks.ReentrantLock lock
              (:lock entry)

              checked
              (atom [])

              held
              (promise)

              release
              (promise)]

          (swap! env-cache assoc k entry)
          (try (with-redefs-fn {#'env/context-enterable? (fn [environment]
                                                           (swap! checked conj (:marker environment))
                                                           (not= :deferred (:marker environment)))}
                 (fn []
                   (let [holder
                         (future (.lock lock)
                                 (deliver held true)
                                 @release
                                 (swap! env-cache assoc k (assoc entry :environment {:marker :fresh}))
                                 (.unlock lock))

                         _
                         @held

                         waiter
                         (future (let [e (acquire-turn-lock! id)]
                                   (.unlock ^java.util.concurrent.locks.ReentrantLock (:lock e))
                                   e))]

                     (expect (loop [remaining 200]
                               (cond (.hasQueuedThreads lock) true
                                     (zero? remaining) false
                                     :else (do (Thread/sleep 5) (recur (dec remaining))))))
                     (deliver release true)
                     @holder
                     (expect (= {:marker :fresh} (:environment (deref waiter 5000 nil))))
                     (expect (= [:fresh] @checked)))))
               (finally (swap! env-cache dissoc k)))))))

(defdescribe
  register-client-extensions-during-startup-test
  (it "installs client declarations in the environment rebuilt during project startup"
      (let [id (random-uuid)
            entry (new-cache-entry {:extensions/deferred? true})
            ^java.util.concurrent.locks.ReentrantLock lock (:lock entry)
            rebuilding (promise)
            ready (promise)
            fresh {:marker :fresh :extensions (atom [])}
            declaration {:ext/name "recipe"}]
        (swap! env-cache assoc id entry)
        (try
          (with-redefs [python-extensions/prepare-project! (constantly nil)
                        loop-env/open-env! (fn [_ _]
                                             (deliver rebuilding true)
                                             @ready
                                             fresh)
                        loop-env/dispose-environment! (constantly nil)
                        client-extensions/register! (fn [_ _ _ _ _] [declaration])
                        loop-env/install-extension! (fn [environment ext]
                                                      (swap! (:extensions environment) conj ext))]
            (let [startup (#'loop-env/complete-deferred-env! id ".")]
              (try
                (expect (= true (deref rebuilding 5000 nil)))
                (let [registration (future (lp/register-client-extensions!
                                             id "client" {} (constantly true)))]
                  (loop [remaining 200]
                    (when (and (pos? remaining)
                               (not (.hasQueuedThreads lock))
                               (not (realized? registration)))
                      (Thread/sleep 5)
                      (recur (dec remaining))))
                  (deliver ready true)
                  (expect (= {} (deref registration 5000 nil)))
                  (expect (= [declaration] @(:extensions fresh))))
                (finally
                  (deliver ready true)
                  (deref startup 5000 nil)))))
          (finally (swap! env-cache dissoc id))))))

(defdescribe
  readiness-probe-lock-test
  (it "releases the turn lock when the readiness check is cancelled or fails"
      (doseq [error [(InterruptedException. "cancel readiness") (ex-info "readiness failed" {})]]
        (let [id "wedge-test/readiness-cancel"
              k (cache-key id)
              entry (new-cache-entry {:marker :probing})
              ^java.util.concurrent.locks.ReentrantLock lock (:lock entry)]

          (swap! env-cache assoc k entry)
          (try (with-redefs [env/context-enterable? (fn [_]
                                                      (throw error))]
                 (expect (identical?
                           error
                           (try (acquire-turn-lock! id) nil (catch Throwable caught caught))))
                 (expect (not (.isLocked lock))))
               (finally (when (.isHeldByCurrentThread lock) (.unlock lock))
                        (swap! env-cache dissoc k)))))))

(defdescribe
  unresponsive-worker-recovery-test
  ;; A completed block can leave background native code holding the GIL. PID
  ;; liveness must not let the next turn park before its first provider request.
  (it
    "replaces the context when only its extension worker holds the GIL (#472)"
    (let [dir
          (.toFile (java.nio.file.Files/createTempDirectory
                     "vis-readiness-"
                     (make-array java.nio.file.attribute.FileAttribute 0)))

          trigger
          (java.io.File. dir "start")

          entered
          (java.io.File. dir "entered")]

      (try
        (tpc/with-own
          [ctx {} (constantly [(.getCanonicalPath dir)])
           {:worker? true :jail-enabled? true :enabled? false}]
          (let [answer
                (env/run-python-block ctx "print('sandbox')")

                extension-worker
                (python-worker/extension-worker-key ctx)

                id
                "wedge-test/extension-gil"

                k
                (cache-key id)

                retired
                (atom false)

                entry
                (new-cache-entry {:python-context ctx :python-context-retired-atom retired})

                opened
                (atom 0)]

            (expect (= "sandbox\n" (:stdout answer)) (pr-str answer))
            (python-worker/start-worker! extension-worker)
            (python-worker/exec! extension-worker
                                 "occupy"
                                 (str
                                   "import threading, time\nfrom pathlib import Path\n"
                                   "def occupy_guest():\n"
                                   "    while not Path("
                                   (env/py-json-literal (str trigger))
                                   ").exists():\n"
                                   "        time.sleep(0.005)\n"
                                   "    Path("
                                   (env/py-json-literal (str entered))
                                   ").write_text('ready')\n"
                                   "    sum(range(1000000000000000000))\n"
                                   "threading.Thread(target=occupy_guest, daemon=True).start()\n"))
            (spit trigger "start")
            (expect (loop [remaining 200]
                      (cond (.exists entered) true
                            (zero? remaining) false
                            :else (do (Thread/sleep 5) (recur (dec remaining))))))
            (Thread/sleep 50)
            (expect (python-worker/worker-live? extension-worker))
            (swap! env-cache assoc k entry)
            (try (with-redefs-fn {#'python-worker/READY_REPLY_MS 100
                                  #'loop-env/open-env! (fn [_ _]
                                                         (swap! opened inc)
                                                         {:marker :fresh})}
                   (fn []
                     (let [fresh (acquire-turn-lock! id)]
                       (try (expect (= {:marker :fresh} (:environment fresh)))
                            (expect (= 1 @opened))
                            (expect @retired)
                            (expect (not (python-worker/worker-live? extension-worker)))
                            (finally (.unlock ^java.util.concurrent.locks.ReentrantLock
                                              (:lock fresh)))))))
                 (finally (swap! env-cache dissoc k)))))
        (finally (doseq [file [trigger entered dir]]
                   (clojure.java.io/delete-file file true))))))
  (it
    "replaces the unresponsive interpreter once and releases its process"
    (let [dir
          (.toFile (java.nio.file.Files/createTempDirectory
                     "vis-readiness-"
                     (make-array java.nio.file.attribute.FileAttribute 0)))

          trigger
          (java.io.File. dir "start")

          entered
          (java.io.File. dir "entered")]

      (try
        (tpc/with-own
          [ctx {} (constantly [(.getCanonicalPath dir)])
           {:worker? true :jail-enabled? true :enabled? false}]
          (let [answer
                (env/run-python-block
                  ctx
                  (str "import threading, time\nfrom pathlib import Path\n" "def occupy_guest():\n"
                       "    while not Path(" (env/py-json-literal (str trigger))
                       ").exists():\n" "        time.sleep(0.005)\n"
                       "    Path(" (env/py-json-literal (str entered))
                       ").write_text('ready')\n" "    sum(range(1000000000000000000))\n"
                       "threading.Thread(target=occupy_guest, daemon=True).start()\n"
                       "print('armed')"))

                id
                "wedge-test/background-gil"

                k
                (cache-key id)

                retired
                (atom false)

                entry
                (new-cache-entry {:python-context ctx :python-context-retired-atom retired})

                opened
                (atom 0)]

            (expect (nil? (:error answer)) (pr-str answer))
            (expect (= "armed\n" (:stdout answer)))
            (spit trigger "start")
            (expect (loop [remaining 200]
                      (cond (.exists entered) true
                            (zero? remaining) false
                            :else (do (Thread/sleep 5) (recur (dec remaining))))))
            (Thread/sleep 50)
            (swap! env-cache assoc k entry)
            (try (with-redefs-fn {#'python-worker/READY_REPLY_MS 100
                                  #'loop-env/open-env! (fn [_ _]
                                                         (swap! opened inc)
                                                         {:marker :fresh})}
                   (fn []
                     (let [fresh (acquire-turn-lock! id)]
                       (try (expect (= {:marker :fresh} (:environment fresh)))
                            (expect (= 1 @opened))
                            (expect (not (identical? (:lock entry) (:lock fresh))))
                            (expect @retired)
                            (expect (not (python-worker/worker-live? ctx)))
                            (finally (.unlock ^java.util.concurrent.locks.ReentrantLock
                                              (:lock fresh)))))))
                 (finally (swap! env-cache dissoc k)))))
        (finally (doseq [file [trigger entered dir]]
                   (clojure.java.io/delete-file file true)))))))

(defdescribe
  live-voice-provider-prompt-test
  (it
    "changes provider instructions when live voice starts and ends between turns"
    (let [router
          (svar/make-router [{:id :lmstudio
                              :base-url "http://127.0.0.1:1234/v1"
                              :api-key "test"
                              :models [{:name "model" :input-limit 1000000}]}])

          environment
          (loop-env/create-environment router {:db :memory})

          observed
          (atom [])]

      (try (with-redefs
             [svar/ask-code!
              (fn [_ opts]
                (let [request (str/join "\n" (filter string? (tree-seq coll? seq (:messages opts))))
                      live? (str/includes? request
                                           "Each final reply must contain an answer conversation")]

                  (swap! observed conj
                    [live? (str/includes? request "Each complete record is immutable")])
                  {:stop-reason :end
                   :tool-calls []
                   :content
                   (if live?
                     "{\"type\":\"conversation\",\"text\":\"I am here.\",\"phase\":\"answer\"}\n"
                     "I am here.")
                   :routed/provider-id :lmstudio
                   :routed/model "model"
                   :api-usage {:input-tokens 100 :output-tokens 4}
                   :tokens {}}))]
             (doseq [enabled? [false true true false]]
               (let [request "Testing one two three."
                     tid (persistance/db-store-session-turn!
                           (:db-info environment)
                           {:parent-session-id (:session-id environment) :user-request request})]

                 (iteration/iteration-loop environment
                                           request
                                           {:session-turn-id tid
                                            :turn-features {"voice_projection" enabled?
                                                            "voice_segments" enabled?}}))))
           (expect (= [[false false] [true true] [true true] [false false]] @observed))
           (finally (loop-env/dispose-environment! environment))))))

(defdescribe voice-projection-prompt-test
             ;; Regression: session a853a9c9-6296-42f9-ab32-67ee83447023 omitted the spoken outcome.
             (it "changes the system prompt only for a live voice turn"
                 (expect (not= "base"
                               (#'iteration/voice-system-prompt
                                "base"
                                {"voice_projection" true "voice_segments" true})))
                 (doseq [features [{} {"voice_segments" true} {"voice_projection" true}
                                   {:voice_projection true :voice_segments true}]]
                   (expect (= "base" (#'iteration/voice-system-prompt "base" features))))))

(def ^:private failed-turn-outcome
  "A finished turn's terminal payload: content, structured error, counters, CTX."
  {:content [(content/error "python_runtime" "boom" true)]
   :error {"type" "error" "message" "boom"}
   :iteration-count 33
   :duration-ms 1234
   :status :error
   :prior-outcome :error
   :ctx {"fact" "value"}})

(defn- outcome-writes
  "Every payload `persist-turn-outcome!` hands the store, plus what it returned.
   `reject?` decides which payloads the store refuses."
  [reject? opts]
  (let [calls
        (atom [])

        result
        (atom nil)

        {:keys [signals]}
        (tel/with-signals
          (with-redefs-fn {#'persistance/db-update-session-turn!
                           (fn [_db _id o]
                             (swap! calls conj o)
                             (when (reject? o)
                               (throw (ex-info "[SQLITE_TOOBIG] String or BLOB exceeds size limit"
                                               {})))
                             :written)}
            #(reset! result (#'transcript/persist-turn-outcome! {} "turn-1" opts))))]

    {:calls @calls :result @result :signals signals}))

;; Regression (session 4b6897d4): the write that RECORDS a turn's outcome was
  ;; itself unguarded, so a payload the store refused (`[SQLITE_TOOBIG]` on an
  ;; error message quoting the whole document that broke the turn) left the turn
  ;; `running` for good -- no status, no error, no iteration count -- inside a
  ;; session that had already finished it.
(defdescribe
  turn-outcome-guard-test
  "Persistence degrades from full outcome to no context, then minimal content.
   Snapshot failure alone never discards the answer or its structured error."
  (it "writes once and reports success when the store accepts the payload"
      (let [{:keys [calls result]} (outcome-writes (constantly false) failed-turn-outcome)]
        (expect (true? result))
        (expect (= [failed-turn-outcome] calls))))
  (it "degrades only after the answer itself is refused and logs each failed write"
      (let [{:keys [calls result signals]}
            (outcome-writes #(= (:content failed-turn-outcome) (:content %)) failed-turn-outcome)

            degraded
            (last calls)]

        (expect (true? result))
        (expect (= 3 (count calls)))
        (expect (= :error (:status degraded)))
        (expect (= 33 (:iteration-count degraded)))
        (expect (= 1234 (:duration-ms degraded)))
        (expect (= :error (:prior-outcome degraded)))
        (expect (nil? (:ctx degraded)))
        (expect (= 1 (count (:content degraded))))
        (expect (= "turn_outcome_persist_failed" (get (:error degraded) "code")))
        (expect (< (count (get (:error degraded) "message")) 256))
        (expect (= [::transcript/turn-outcome-persist-failed
                    ::transcript/turn-outcome-without-context-failed]
                   (mapv :id signals)))
        (expect (every? #(= :warn (:level %)) signals))))
  (it "preserves the original structured error when only CTX is refused"
      (let [{:keys [calls result signals]} (outcome-writes #(contains? % :ctx) failed-turn-outcome)]
        (expect (true? result))
        (expect (= [failed-turn-outcome (dissoc failed-turn-outcome :ctx)] calls))
        (expect (= [::transcript/turn-outcome-persist-failed] (mapv :id signals)))))
  (it "preserves a successful answer when only the context snapshot is refused"
      (let [outcome
            (assoc failed-turn-outcome
              :content [(content/prose "The completed answer")]
              :status :success
              :error nil
              :prior-outcome :complete)

            {:keys [calls result]}
            (outcome-writes #(some? (:ctx %)) outcome)]

        (expect (true? result))
        (expect (= 2 (count calls)))
        (expect (= (dissoc outcome :ctx) (second calls)))))
  (it "reports failure instead of throwing when even the minimal outcome is refused"
      (let [{:keys [calls result signals]} (outcome-writes (constantly true) failed-turn-outcome)]
        (expect (false? result))
        (expect (= 3 (count calls)))
        (expect (= ::transcript/turn-outcome-lost (:id (last signals))))
        (expect (= :error (:level (last signals))))))
  (it "does not write after another terminal path owns the turn"
      (let [writes
            (atom [])

            claimed
            (atom 0)]

        (with-redefs-fn {#'persistance/db-update-session-turn! (fn [& args]
                                                                 (swap! writes conj args))}
          #(expect (false? (#'transcript/persist-turn-outcome!
                            {}
                            "turn-1"
                            failed-turn-outcome
                            (fn []
                              (swap! claimed inc)
                              false)))))
        (expect (= 1 @claimed))
        (expect (empty? @writes)))))

;; Regression (vis session 26af5650): an upstream stream timeout killed a turn
  ;; and history showed no answer, error card, counters, or duration. Persisting a
  ;; raw provider fallback through answer validation masked the real failure.
(defdescribe
  failed-turn-persistence-test
  (it
    "records one terminal outcome with the provider diagnostic"
    (let [writes
          (atom [])

          trace
          [{:iteration 1}
           {:iteration 2
            :error {:message "Stream idle timeout (300000ms with no bytes): closed"
                    :data {:type :svar.core/stream-idle-timeout :idle-timeout-ms 300000}}}]

          env
          {:db-info ::db
           :session-id "session-1"
           :router {:providers [{:id :openai :models [{:name "gpt-canonical"}]}]}
           :turn-state-atom (ctx-loop/make-turn-state-atom)}]

      (with-redefs [persistance/db-store-session-turn!
                    (fn [_db _opts]
                      "turn-1")

                    persistance/db-update-session-turn!
                    (fn [_db turn-id opts]
                      (swap! writes conj [turn-id opts])
                      true)

                    transcript/session-turn-position
                    (fn [_env _turn-id]
                      1)

                    iteration/iteration-loop
                    (fn [_env _request _opts]
                      {:answer {:overloaded true :status 529}
                       :status :error
                       :iteration-count 2
                       :duration-ms 17
                       :trace trace
                       :tokens {}
                       :cost {"total_cost" 0.25}})]

        (let [result
              (run-normal-turn! env "explain the failure" {})

              [written-id written]
              (first @writes)

              card
              (first (:content written))]

          (expect (= 1 (count @writes)))
          (expect (= "turn-1" written-id))
          (expect (= :error (:status written)))
          (expect (= 2 (:iteration-count written)))
          (expect (= "error" (get card "type")))
          (expect (str/includes? (get card "message") "Stream went quiet"))
          (expect (= {"total_cost" 0.25 "model" "gpt-canonical" "provider" "openai"}
                     (:cost written)))
          (expect (= card (:error written)))
          (expect (= :error (:status result))))))))

;; Regression: `set-provider!` handed `save-config!` a map holding ONLY
  ;; `:providers`, so persisting one provider replaced the whole machine store —
  ;; toggles, the vision memory, the MCP servers and the selection tags were gone.
(defdescribe set-provider-keeps-the-rest-of-the-store-test
             "Persisting a provider is an update of the machine store, not a replacement."
             (it
               "leaves every unrelated machine key in place"
               (let [dir
                     (.toFile (java.nio.file.Files/createTempDirectory
                                "vis-set-provider"
                                (make-array java.nio.file.attribute.FileAttribute 0)))

                     home
                     (java.io.File. dir "home")

                     store-dir
                     (java.io.File. home ".vis")

                     old-home
                     (System/getProperty "vis.home")]

                 (try (.mkdirs store-dir)
                      (spit (java.io.File. store-dir "state.yml")
                            "toggles:\n  introspection: true\ndefault_provider: keep-me\n")
                      (System/setProperty "vis.home" (.getPath store-dir))
                      (config/invalidate-config-cache!)
                      (with-redefs-fn {#'loop-router/rebuild-router! (fn [_]
                                                                       :router)
                                       #'loop-env/refresh-cached-routers! (fn [_]
                                                                            nil)
                                       #'config/current-config (fn []
                                                                 {:providers []})}
                        (fn []
                          (loop-env/set-provider! {:id :probe :api-key "k" :models [{:name "m"}]})))
                      (let [store (config/load-global-config-raw)]
                        (expect (= {"introspection" true} (get store "toggles")))
                        (expect (= "keep-me" (get store "default_provider")))
                        (expect (= ["probe"] (mapv #(get % "id") (get store "providers")))))
                      (finally (if old-home
                                  (System/setProperty "vis.home" old-home)
                                  (System/clearProperty "vis.home"))
                               (config/invalidate-config-cache!))))))

(defdescribe create-environment-failure-disposes-sandbox-test
             ;; The defs restore and the extension symbol sync run AFTER the sandbox exists.
             ;; A throw in that stretch must not abandon it — an abandoned sandbox is never
             ;; reclaimed: its Python namespace is a reference cycle through every function
             ;; defined in it, and the host half holds one closure per tool. So the FAILURE
             ;; path leaks worse than success can, on exactly the runs a caller retries.
             ;;
             ;; The sandbox is built lazily, so this stretch no longer runs inside
             ;; `create-environment`: it runs when something first enters Python, and the
             ;; guarantee moved there with it. Forcing is what can fail, and forcing is
             ;; what has to clean up.
             (it "closes the sandbox it built when a later step throws"
                 (let [disposed
                       (atom [])

                       boom
                       (RuntimeException. "workspace exploded")]

                   (with-redefs-fn {#'env/dispose-python-context! (fn [session]
                                                                    (swap! disposed conj session)
                                                                    nil)
                                    ;; A step that runs AFTER the sandbox exists, and fails.
                                    #'direct-checkpoint/restore-session-defs! (fn [& _]
                                                                  (throw boom))}
                     (fn []
                       (let [environment
                             (loop-env/create-environment ::router {:db :memory})

                             _
                             (expect (empty? @disposed)
                                     "creating a session must not build a sandbox to dispose")

                             thrown
                             (try (env/python-context environment) nil (catch Throwable t t))]

                         (expect (identical? boom thrown)
                                 "the original failure must reach the caller")
                         (expect (= 1 (count @disposed))
                                 (str "the sandbox was abandoned on the failure path"
                                      " (dispose calls: "
                                      (count @disposed)
                                      ")"))
                         (expect (some? (first @disposed))
                                 "the disposed value must be the session it built")))))))

(defdescribe
  council-python-model-history-test
  (it
    "Projectless sessions: real Python publication reaches the next model input and history"
    (if-not (clojure.java.io/resource "com/blockether/vis/internal/council/core.clj")
      (expect false "Council has not been implemented")
      (let [router
            ;; This history fixture needs space for the full system prompt plus Council input.
            (assoc-in (helper-router :lmstudio nil) [:providers 0 :models 0 :context] 200000)

            a
            (loop-env/create-environment router {:db :memory})

            db
            (:db-info a)

            b
            (loop-env/create-environment router {:db db})

            aid
            (str (:session-id a))

            bid
            (str (:session-id b))

            update!
            (requiring-resolve 'com.blockether.vis.internal.gateway.state/update-session!)

            drop!
            (ns-resolve 'com.blockether.vis.internal.gateway.state 'drop-session!)

            requests
            (atom [])

            source
            (str
              "assert session['id'] == '"
              aid
              "'\n"
              "assert set(session['council']) == {'default_group_id', 'pending_replies'}\n"
              "session['council']['default_group_id'] = 'tampered'\n"
              "await council.publish(content='Boundary message ' + 'é' * 2000, title='API', ping=['"
              bid
              "'])\n" "await council.members()")]

        (try
          (doseq [sid [aid bid]]
            (expect (nil? (:project-id (persistance/db-get-session db sid))))
            (update! sid
                     (constantly {:current-turn "fixture"
                                  :turns {"fixture" {:status "running"
                                                     :cancel-token
                                                     (cancellation/cancellation-token)}}})))
          (with-redefs [toggles/enabled? (fn [id]
                                           (contains? #{"council" "introspection"} id))]
            (doseq
              [[environment request codes]
               [[a "publish" [source]]
                [b "receive"
                 [:error :empty
                  "page = await council.threads()\nentries = await council.read(thread_id=page['entries'][0]['thread_id'], limit=1)\nentry = await council.get(entry_id=entries['entries'][0]['entry_id'])\nprint(len(entry['content']))"
                  "before = await read_session(view=\"blocks\", turn=1, iteration=1)\nping = before['transcript']['turns'][0]['iterations'][0]['council_input']\nfold_session('-t1/i1', 'Council reviewed')\nafter = await read_session(view=\"blocks\", turn=1, iteration=1)\nassert ping == after['transcript']['turns'][0]['iterations'][0]['council_input']"]]]]
              (let [idx (atom -1)
                    loop-result (atom nil)
                    tid (persistance/db-store-session-turn!
                          db
                          {:parent-session-id (:session-id environment) :user-request request})]

                (with-redefs [svar/session-capability (constantly nil)
                              svar/ask-code!
                              (fn [_ opts]
                                (swap! requests conj
                                  {:sid (str (:session-id environment)) :messages (:messages opts)})
                                (let [code (get codes (swap! idx inc))]
                                  (cond (= :error code) (throw (ex-info
                                                                 "Recoverable model-format fixture"
                                                                 {:type :fixture/format-error}))
                                        (= :empty code)
                                        {:stop-reason :tool-calls :tool-calls [] :tokens {}}
                                        code {:stop-reason :tool-calls
                                              :tool-calls [{:id "council-block"
                                                            :name "py3"
                                                            :input {:code code}}]
                                              :tokens {}}
                                        :else {:stop-reason :end
                                               :content "done"
                                               :tool-calls []
                                               :tokens {}})))]

                  (let [result
                        (iteration/iteration-loop environment request {:session-turn-id tid})]
                    (reset! loop-result
                      (assoc (select-keys result [:status-id :trace :iteration-count])
                        :worker-errors
                        (mapv (fn [path]
                                (with-open [reader (clojure.java.io/reader path)]
                                  (vec (take-last 30
                                                  (remove #(str/starts-with?
                                                             %
                                                             "Picked up JAVA_TOOL_OPTIONS:")
                                                    (line-seq reader))))))
                              (keep #(get-in % [:error :data :log]) (:trace result)))))
                    (expect (pos? @idx) (pr-str result))
                    ;; Council's input-state Atom belongs to the live activation,
                    ;; never to the context snapshot saved with the final answer.
                    (let [ctx @(:ctx-atom environment)
                          clean (eng/strip-ephemeral ctx)]

                      (expect (not (contains? (ctx-loop/read-turn-state environment) :council)))
                      (expect (not (contains? ctx :council-actor)))
                      (expect (not-any? #(str/starts-with? % "engine_council_")
                                        (filter string? (keys ctx))))
                      (expect (every? string? (keys clean)))
                      (expect (not-any? #(str/starts-with? % "engine_council_")
                                        (filter string? (keys clean))))
                      (expect (true? (#'transcript/persist-turn-outcome!
                                      db
                                      tid
                                      {:status :success
                                       :content {:type "text" :text "done"}
                                       :ctx clean})))
                      (expect (nil? (:error (first (persistance/db-list-session-turns
                                                     db
                                                     (:session-id environment)))))))))
                (let [iterations (persistance/db-list-session-turn-iterations db tid)
                      rows (mapcat #(tree-seq (comp seq :children) :children %)
                                   (mapcat #(get-in % [:activity :rows])
                                           (mapcat :forms iterations)))
                      operations (filter #(str/starts-with? (:operation %) "council.") rows)]

                  ;; User request: the UI shows the Council, so a Council call has no Activity row.
                  (expect (empty? operations)
                          (pr-str {:request request
                                   :loop-result @loop-result
                                   :worker-policy (select-keys ((:jail-policy-fn environment))
                                                               [:disabled? :inbound-ports
                                                                :loopback-port])
                                   :forms (mapv #(select-keys % [:error :stdout :activity])
                                                (mapcat :forms iterations))}))
                  (expect (= (if (= request "receive") 5 2) (count iterations)))
                  (expect (empty? (remove #(= :vis/preflight (get-in % [:block :phase]))
                                    (keep :error (mapcat :forms iterations)))))
                  (if (= request "receive")
                    (expect (seq (:entries (:council-input (first iterations)))))
                    (expect (seq (:council-publications (first iterations)))))))))
          (let [incoming
                (:messages (first (filter #(= bid (:sid %)) @requests)))

                system-text
                (pr-str (filter #(contains? #{"system" "developer"} (:role %)) incoming))

                data-text
                (pr-str (remove #(contains? #{"system" "developer"} (:role %)) incoming))]

            (expect (str/includes? system-text "council.publish"))
            (expect (not (str/includes? system-text "Boundary message")))
            (expect (str/includes? data-text "Boundary message"))
            (expect (str/includes? data-text "truncated"))
            ;; C14: a tool-free continuation does not consume or duplicate the first input
            ;; snapshot. Svar re-sends a broken stream inside one ask-code! call, so C13 needs
            ;; no Vis-side replay here.
            (let [received
                  (mapv :messages (filter #(= bid (:sid %)) @requests))

                  previews
                  (mapv #(filterv (fn [message]
                                    (let [body
                                          (:content message)

                                          texts
                                          (if (string? body) [body] (keep :text body))]

                                      (some (fn [text]
                                              (str/starts-with? text "Council ping —"))
                                            texts)))
                           %)
                        received)]

              (expect (= 5 (count received)))
              (expect (= [1 1 1 1 0] (mapv count previews)))
              (expect (apply = (take 4 previews)))))
          (finally (doseq [sid [aid bid]]
                     (drop! sid))
                   (loop-env/dispose-environment! b)
                   (loop-env/dispose-environment! a)))))))

(defdescribe
  council-execution-state-test
  (it "collects publication references outside CTX and detaches them before persistence"
      (let [environment
            {:session-id "session"
             :ctx-atom (atom {})
             :turn-state-atom (ctx-loop/make-turn-state-atom)}

            publication
            {:entry_id 7 :thread_id 7 :group_id "group"}

            result
            (#'iteration/with-council-execution
             environment
             {:activation-id "active"}
             ["turn" 1]
             (fn []
               (expect (= "active"
                          (get-in (ctx-loop/read-turn-state environment)
                                  [:council :activation-id])))
               (expect (empty? @(:ctx-atom environment)))
               (ctx-loop/swap-turn-state! environment
                                          update-in
                                          [:council :publications]
                                          conj
                                          publication)
               {:status :success}))]

        (expect (= [publication] (:council-publications result)))
        (expect (not (contains? (ctx-loop/read-turn-state environment) :council)))
        (expect (empty? @(:ctx-atom environment)))))
  (it "does not lose a publication accepted while execution is being detached"
      (let [environment
            {:turn-state-atom (ctx-loop/make-turn-state-atom)}

            publication
            {:id 9}

            accepted?
            (atom false)

            swap-state!
            ctx-loop/swap-turn-state!

            result
            (with-redefs [ctx-loop/swap-turn-state! (fn [env f & args]
                                                      ;; Complete a host publication immediately before cleanup.
                                                      (when (:council (ctx-loop/read-turn-state
                                                                        env))
                                                        (reset! accepted? true)
                                                        (swap! (:turn-state-atom env) update-in
                                                          [:council :publications]
                                                          conj
                                                          publication))
                                                      (apply swap-state! env f args))]
              (#'iteration/with-council-execution
               environment
               {:activation-id "active"}
               ["turn" 1]
               (constantly {})))]

        (expect (or (not @accepted?) (= [publication] (:council-publications result))))
        (expect (not (contains? (ctx-loop/read-turn-state environment) :council)))))
  (it "cleans execution state after an exception or cancellation"
      (doseq [error [(ex-info "fixture failure" {}) (InterruptedException. "fixture cancellation")]]
        (let [environment {:turn-state-atom (ctx-loop/make-turn-state-atom)}
              caught (try (#'iteration/with-council-execution
                           environment
                           {:activation-id "active"}
                           ["turn" 1]
                           (fn []
                             (throw error)))
                          nil
                          (catch Throwable t t))]

          (expect (identical? error caught))
          (expect (not (contains? (ctx-loop/read-turn-state environment) :council))))))
  (it "does not collect or clear a newer execution when stale work returns"
      (let [environment
            {:session-id "session" :turn-state-atom (ctx-loop/make-turn-state-atom)}

            newer
            {:activation-id "new" :iteration-key ["turn" 2] :publications [{:id 8}]}

            result
            (atom nil)

            {:keys [signals]}
            (tel/with-signals
              (reset! result (#'iteration/with-council-execution
                              environment
                              {:activation-id "old"}
                              ["turn" 1]
                              (fn []
                                (ctx-loop/set-turn-state! environment :council newer)
                                {}))))]

        (expect (nil? (:council-publications @result)))
        (expect (= newer (:council (ctx-loop/read-turn-state environment))))
        (expect (= [::iteration/council-execution-superseded] (mapv :id signals))))))

(defdescribe
  unfreezable-context-preserves-answer-test
  (it
    "persists a successful answer in real SQLite when its snapshot cannot be frozen"
    (let [environment
          (loop-env/create-environment (helper-router :lmstudio nil) {:db :memory})

          db
          (:db-info environment)

          sid
          (:session-id environment)

          tid
          (persistance/db-store-session-turn! db
                                              {:parent-session-id sid
                                               :user-request "snapshot fixture"})

          answer
          [(content/prose "The completed answer")]]

      (try (let [written
                 (atom nil)

                 {:keys [signals]}
                 (tel/with-signals (reset! written (#'transcript/persist-turn-outcome!
                                                    db
                                                    tid
                                                    {:status :success
                                                     :content answer
                                                     :iteration-count 2
                                                     :duration-ms 42
                                                     :ctx {"unsupported" (Object.)}})))

                 stored
                 (first (persistance/db-list-session-turns db sid))]

             (expect (true? @written))
             (expect (= answer (:content stored)))
             (expect (= :done (:status stored)))
             (expect (= 2 (:iteration-count stored)))
             (expect (= 42 (:duration-ms stored)))
             (expect (nil? (:error stored)))
             (expect (= [::transcript/turn-outcome-persist-failed] (mapv :id signals))))
           (finally (loop-env/dispose-environment! environment))))))

(defdescribe
  provider-context-contract-test
  (it "drops learned limits when credentials change, retaining explicit limits and router state"
      (let [provider
            {:id :custom
             :api-key "account-a"
             :base-url "https://gateway.example.com/v1"
             :models [{:name "m" :context 100000 :output-limit 20000}]}

            catalog
            {:identity (svar/model-catalog-identity (config/->svar-provider provider))
             :models [{:name "m" :input-limit 70000 :tokenizer "cl100k_base"}]}

            router
            (loop-router/build-router {:providers [(assoc provider :model-metadata catalog)]})]

        (expect (= 70000 (get-in router [:providers 0 :models 0 :input-limit])))
        (with-redefs [registry/provider-by-id (constantly {:provider/get-token-fn
                                                           (constantly {:token "account-b"})})]
          (let [hydrated (hydrate-router-credentials router)
                model (get-in hydrated [:providers 0 :models 0])]

            (expect (identical? (:state router) (:state hydrated)))
            (expect (nil? (:input-limit model)))
            (expect (nil? (:tokenizer model)))
            (expect (= 100000 (:context model)))
            (expect (= 20000 (:output-limit model)))))))
  ;; Issue #463: a refreshed token dropped the extension's per-model api_style and
  ;; limits, so Claude went to /responses with a 2048 default budget.
  (it
    "keeps the model facts a provider extension enriched when credentials change"
    (let [provider
          {:id :managed
           :api-key "account-a"
           :base-url "https://gateway.example.com/v1"
           :api-style :openai-compatible-responses
           :models [{:name "claude-sonnet-5-5"}]}

          catalog
          {:identity (svar/model-catalog-identity (config/->svar-provider provider))
           :models [{:name "claude-sonnet-5-5" :input-limit 70000}]}

          enriched
          (#'provider-callbacks/->svar-model
           {"name" "claude-sonnet-5-5"
            "context" 1000000
            "is_tool_calls_supported" true
            "api_style" "anthropic"
            "output_limit" 128000})

          token
          (atom nil)

          hooks
          {:provider/enrich-models-fn (fn [_ _]
                                        [enriched])
           :provider/get-token-fn (fn []
                                    (some->> @token
                                             (hash-map :token)))}]

      (with-redefs [registry/provider-by-id (fn [id]
                                              (when (= :managed id) hooks))]
        (let [router (loop-router/build-router {:providers [(assoc provider
                                                              :model-metadata catalog)]})]
          (expect (= 70000 (get-in router [:providers 0 :models 0 :input-limit])))
          (reset! token "account-b")
          (let [model (get-in (hydrate-router-credentials router) [:providers 0 :models 0])]
            (expect (nil? (:input-limit model)))
            (expect (= :anthropic (:api-style model)))
            (expect (= 1000000 (:context model)))
            (expect (= 128000 (:output-limit model))))))))
  (it "uses the routed input budget once, bounded by an optional caller ceiling"
      (let [limit
            @#'loop-router/iteration-context-limit

            budget
            {:max-input-tokens 70000 :output-reserve 20000}]

        (expect (= 70000 (limit nil nil {:context 100000} budget)))
        (expect (= 50000 (limit 50000 nil {:context 100000} budget)))
        (expect (= 70000 (limit 200000 nil {:context 100000} budget)))))
  (it
    "calibrates the actual routed preflight and declines mismatched prefixes"
    (let [messages
          [{:role "user" :content "accepted request"}]

          context
          {:id "account-and-tools" :fixed-prefix-weight 20}

          history
          (atom {[:custom "m"]
                 (#'transcript/compact-prompt-cache-entry
                  {:messages messages :input-tokens 12000 :prompt-cache-context context})})

          factory
          (ns-resolve 'com.blockether.vis.internal.loop.iteration 'request-input-token-estimator)]

      (expect (some? factory))
      (when factory
        (let [estimate
              (factory history)

              request
              {:provider-id :custom
               :model "m"
               :messages messages
               :prompt-cache-context context
               :tokenizer "cl100k_base"}]

          (expect (= 12000 (estimate request)))
          (doseq [changed [(assoc request :provider-id :peer) (assoc request :model "other")
                           (assoc request :prompt-cache-context (assoc context :id "other-account"))
                           (assoc request :messages [{:role "user" :content "rewritten"}])]]
            (expect (nil? (estimate changed))))
          (let [tail
                [{:role "assistant" :content "new answer"}]

                opts
                {:tokenizer "cl100k_base"}]

            (expect (= (+ 12000
                          (- (svar/count-messages "m" tail opts) (svar/count-messages "m" [] opts)))
                       (estimate (update request :messages into tail)))))
          (reset! history {})
          (expect (nil? (estimate request)))))))
  (it
    ;; Vis sends breakpoint-marked messages and records unmarked ones. The estimator
    ;; then declined every request, and Svar tokenized the whole conversation each step.
    "anchors a request whose messages carry prompt-cache breakpoints"
    (let [messages
          [{:role "system" :content "shared system prompt"}
           {:role "user" :content "accepted request"}
           {:role "assistant" :content [{:type "text" :text "accepted answer"}]}]

          context
          {:id "account-and-tools" :fixed-prefix-weight 20}

          history
          (atom {})

          tail
          [{:role "user" :content "next request"}]

          opts
          {:tokenizer "cl100k_base"}

          sent
          (#'transcript/apply-cache-breakpoints (into messages tail) :anthropic)]

      (transcript/note-prompt-cache-request! history :anthropic "m" context messages 12000 0 0)
      (expect (not= (into messages tail) sent))
      (expect (= (+ 12000 (- (svar/count-messages "m" tail opts) (svar/count-messages "m" [] opts)))
                 ((#'iteration/request-input-token-estimator history)
                   {:provider-id :anthropic
                    :model "m"
                    :messages sent
                    :prompt-cache-context context
                    :tokenizer "cl100k_base"}))))))

(defdescribe
  calibrated-svar-preflight-boundary-test
  (it
    "uses the Vis usage anchor in actual Svar preflight across all wire dialects"
    (doseq [style [:openai-compatible-chat :openai-compatible-responses :anthropic :gemini]]
      (let [router (svar/make-router [{:id :fixture
                                       :api-key "test"
                                       :base-url "https://gateway.example.com/v1"
                                       :api-style style
                                       :models [{:name "m"
                                                 :context 2000
                                                 :input-limit 1000
                                                 :output-limit 200
                                                 :tokenizer "cl100k_base"}]}])
            messages [{:role "user" :content (apply str (repeat 3000 "accepted prefix "))}]
            opts {:messages messages :routing {:provider :fixture :model "m"}}
            context (svar/prompt-cache-context router opts)
            history (atom {[:fixture "m"]
                           (#'transcript/compact-prompt-cache-entry
                            {:messages messages :input-tokens 800 :prompt-cache-context context})})
            estimate (#'iteration/request-input-token-estimator history)
            calls (atom 0)]

        (expect (> (svar/count-messages "m" messages) 1000))
        (with-redefs-fn {#'svar-llm/chat-completion
                         (fn [& _]
                           (swap! calls inc)
                           {:content "ok" :api-usage {:input-tokens 811 :output-tokens 1}})}
          (fn []
            (let [result (svar/ask-code! router (assoc opts :input-token-estimator estimate))]
              (expect (= 811 (get-in result [:api-usage :input-tokens])))
              (expect (= 1 @calls)))
            (reset! history {})
            (expect (throws? clojure.lang.ExceptionInfo
                             #(svar/ask-code! router
                                              (assoc opts :input-token-estimator estimate))))))))))

(defdescribe
  final-utilization-budget-test
  (it
    "reports the served request budget in live CTX, the final answer and persisted health"
    (let [router
          (svar/make-router
            [{:id :fixture
              :api-key "test"
              :base-url "http://127.0.0.1:1/v1"
              :models [{:name "large" :context 200000 :input-limit 150000 :output-limit 10000}]}
             {:id :peer
              :api-key "test"
              :base-url "http://127.0.0.1:1/v1"
              :models [{:name "small" :context 80000 :input-limit 70000 :output-limit 20000}]}])

          environment
          (loop-env/create-environment router {:db :memory})]

      (try (with-redefs [svar/session-capability
                         (constantly nil)

                         svar/ask-code!
                         (fn [_ _]
                           {:stop-reason :end
                            :content "Done"
                            :routed/provider-id :peer
                            :routed/model "small"
                            :api-usage {:input-tokens 1000 :output-tokens 1}})]

             (let [result (iteration/iteration-loop environment
                                                    "Return the result"
                                                    {:routing {:provider :fixture :model "large"}
                                                     :extra-body {"max_tokens" 20000}
                                                     :session-turn-id
                                                     (persistance/db-store-session-turn!
                                                       (:db-info environment)
                                                       {:parent-session-id (:session-id environment)
                                                        :user-request "Return the result"})})]
               (expect (= 60000
                          (get-in @(:ctx-atom environment)
                                  ["engine_utilization" "model_input_limit"])))
               (expect (= 60000 (get-in result [:utilization "model_input_limit"])))
               (expect (= 60000
                          (get-in (persistance/db-session-usage-stats (:db-info environment)
                                                                      (:session-id environment))
                                  [:health :model-input-limit])))))
           (finally (loop-env/dispose-environment! environment))))))

(defdescribe
  tool-call-provider-test
  ;; #507: a tool-call policy needs the provider that served the reply, not the selection.
  (it
    "gives each block the provider that served its reply, and none without a route"
    (let [router
          (svar/make-router [{:id :fixture
                              :api-key "test"
                              :base-url "http://127.0.0.1:1/v1"
                              :models [{:name "large"}]}
                             {:id :peer
                              :api-key "test"
                              :base-url "http://127.0.0.1:1/v1"
                              :models [{:name "small"}]}])

          environment
          (loop-env/create-environment router {:db :memory})

          replies
          [{:stop-reason :tool-calls
            :tool-calls [{:id "call-0" :name "py3" :input {:code "x = 1"}}]
            :routed/provider-id :peer
            :routed/model "small"}
           {:stop-reason :tool-calls
            :tool-calls [{:id "call-1" :name "py3" :input {:code "x = 2"}}]
            :routed/provider-id :external/peer
            :routed/model "small"}
           {:stop-reason :tool-calls
            :tool-calls [{:id "call-2" :name "py3" :input {:code "x = 3"}}]}
           {:stop-reason :end :tool-calls [] :content "Done" :routed/provider-id :fixture}]

          asked
          (atom 0)

          seen
          (atom [])

          execute
          direct-exec/execute-code]

      (try (with-redefs [svar/session-capability
                         (constantly nil)

                         svar/ask-code!
                         (fn [_ _]
                           (merge {:api-usage {:input-tokens 100 :output-tokens 1} :tokens {}}
                                  (nth replies (dec (swap! asked inc)))))

                         direct-exec/execute-code
                         (fn [env & args]
                           (swap! seen conj (:tool-call/provider env))
                           (apply execute env args))]

             (iteration/iteration-loop environment
                                       "Run two blocks"
                                       {:routing {:provider :fixture :model "large"}
                                        :session-turn-id
                                        (persistance/db-store-session-turn!
                                          (:db-info environment)
                                          {:parent-session-id (:session-id environment)
                                           :user-request "Run two blocks"})})
             ;; The full ID: a policy must tell `:external/peer` from `:peer`.
             (expect (= ["peer" "external/peer" nil] @seen))
             (expect (nil? (:tool-call/provider environment))))
           (finally (loop-env/dispose-environment! environment))))))

(defdescribe
  project-folder-test
  (it
    "names a new project by its folder and moves it with its sessions"
    (let [home
          (.getCanonicalPath (.toFile (java.nio.file.Files/createTempDirectory
                                        "vis-project-folder-"
                                        (make-array java.nio.file.attribute.FileAttribute 0))))

          dir!
          (fn [^String path]
            (let [dir (java.io.File. home path)]
              (.mkdirs dir)
              (.getCanonicalPath dir)))

          prepared
          (atom [])]

      ;; #407: project metadata alone must not prepare dependency environments or import
      ;; extensions; the first session in the project or a gateway (#456) does that.
      (with-redefs [config/resolve-db-spec
                    (constantly (str home "/vis.db"))

                    python-extensions/prepare-project!
                    #(swap! prepared conj %)]

        (let [old
              (dir! "old/vis")

              new
              (dir! "new/app")

              taken
              (dir! "taken")

              project
              (lp/ensure-project-for-root! old)

              _
              (lp/ensure-project-for-root! taken)

              trunk
              (workspace/create-trunk-at! (lp/db-info) old)

              failure
              (fn [root]
                (try (lp/update-project! (:id project) {:workspace-root root})
                     nil
                     (catch clojure.lang.ExceptionInfo e (:type (ex-data e)))))]

          (expect (= "vis" (:name project)))
          (expect (= "direct"
                     (:name (lp/create-project! {:name "direct" :workspace-root (dir! "direct")}))))
          (doseq [create! [#(lp/create-project! {:name "missing" :workspace-root %})
                           lp/ensure-project-for-root!]]
            (expect (= :project/not-a-directory
                       (try (create! (str home "/missing"))
                            nil
                            (catch clojure.lang.ExceptionInfo e (:type (ex-data e)))))))
          (expect (= :project/not-a-directory (failure (str home "/missing"))))
          (expect (= :project/root-taken (failure taken)))
          (let [moved (lp/update-project! (:id project) {:workspace-root new})]
            (expect (= new (:workspace-root moved)))
            (expect (= "vis" (:name moved)))
            (expect (= new (:root (persistance/db-workspace-get (lp/db-info) (:id trunk))))))
          (expect (= [] @prepared))))))
  (it "stores the real path of a root given through a symlink, so one folder is one project"
      ;; #456: extensions own automations by the real path. A project kept by its link
      ;; left them behind when it was deleted or moved.
      (let [home
            (.getCanonicalPath (.toFile (java.nio.file.Files/createTempDirectory
                                          "vis-project-link-"
                                          (make-array java.nio.file.attribute.FileAttribute 0))))

            real
            (doto (java.io.File. home "real") .mkdirs)

            link!
            (fn [^String link-name]
              (str (java.nio.file.Files/createSymbolicLink
                     (.toPath (java.io.File. home link-name))
                     (.toPath real)
                     (make-array java.nio.file.attribute.FileAttribute 0))))]

        (with-redefs [config/resolve-db-spec (constantly (str home "/vis.db"))]
          (let [created (lp/create-project! {:name "app" :workspace-root (link! "created")})]
            (expect (= (.getCanonicalPath real) (:workspace-root created)))
            (expect (= (:id created) (:id (lp/ensure-project-for-root! (link! "ensured")))))
            (expect (= (:id created)
                       (:id (lp/ensure-project-for-root! "local" (.getPath real) nil)))))))))

;; User report: the ticker said `waiting up to 600s for: npx …` for two minutes after npx ended,
;; while `gather` still waited for the Clojure tests.
(defdescribe tool-ticker-test
             (it "names a tool that still runs when the named tool ends"
                 (let [shown
                       (atom [])

                       ticker
                       (#'iteration/tool-ticker #(swap! shown conj (:label %)))

                       start
                       (fn [id label]
                         (ticker {:invocation-id id :phase :start :label label}))

                       end
                       (fn [id]
                         (ticker {:invocation-id id :phase :terminal :succeeded true}))]

                   (start "tests" "Run Clojure tests")
                   (start "npx" "waiting for npx")
                   (end "npx")
                   (expect (= ["Run Clojure tests" "waiting for npx" "Run Clojure tests"] @shown))
                   ;; An older tool that ends changes nothing. When the last tool ends, the
                   ;; ticker names the block again (nil).
                   (start "grep" "grep")
                   (end "tests")
                   (end "grep")
                   (expect (= ["Run Clojure tests" "waiting for npx" "Run Clojure tests" "grep" nil]
                              @shown))))
             ;; User report: the ticker named a finished bash command for an hour while the block
             ;; waited for subagents.
             (it "names a repeated start once and names its change"
                 (let [shown
                       (atom [])

                       ticker
                       (#'iteration/tool-ticker #(swap! shown conj (:phrase %)))

                       wait
                       (fn [phrase]
                         (ticker {:invocation-id :wait :phase :start :phrase phrase}))]

                   (wait "waiting for 2 subagents")
                   (wait "waiting for 2 subagents")
                   (wait "waiting for a subagent")
                   (ticker {:invocation-id :wait :phase :terminal})
                   (expect (= ["waiting for 2 subagents" "waiting for a subagent" nil] @shown))))
             (it "does not name a tool whose start is hidden"
                 (let [shown
                       (atom [])

                       ticker
                       (#'iteration/tool-ticker #(swap! shown conj (:label %)))]

                   (ticker {:invocation-id "quiet" :phase :start :show-start false :label "quiet"})
                   (ticker {:invocation-id "loud" :phase :start :label "loud"})
                   (ticker {:invocation-id "loud" :phase :terminal :succeeded true})
                   (expect (= ["loud" nil] @shown)))))

(defdescribe
  session-refusal-error-test
  (it
    "reports a session refusal through the provider error path"
    (let [details
          {"category" "cyber" "explanation" "declined"}

          session-atom
          (atom nil)]

      (with-redefs [svar/session-capability
                    (fn [_ _]
                      {:auto-open? true})

                    svar/open-session
                    (fn [_ _]
                      ::session)

                    svar/ask!
                    (fn [_ _]
                      {:stop-reason :refusal :content "No." :tool-calls [] :stop-details details})]

        (let [error (try (transcript/ask-code-with-session!
                           {:router {} :llm-session-atom session-atom}
                           {:provider :anthropic :name "claude-fable-5-2"}
                           {:messages [{:role "user" :content "question"}]})
                         nil
                         (catch clojure.lang.ExceptionInfo e (ex-data e)))]
          (expect (= :svar.llm/refusal (:type error)))
          (expect (= details (:stop-details error)))
          (expect (= "claude-fable-5-2" (:model error)))
          (expect (= :anthropic (:provider-id error))))))))

(defn- restate-fold-text [messages]
  (str/join "\n" (filter string? (tree-seq coll? seq messages))))

(defn- restate-fold-tool-reply [code id & [text]]
  (let [call {:id (str "restate-" id) :name "py3" :input {:code code}}]
    (cond-> {:stop-reason :tool-calls :tool-calls [call]}
      text (assoc :assistant-message
                  {:role "assistant"
                   :content [{:type "text" :text text} (assoc call :type "tool_use")]}))))

(def ^:private restate-fold-answer {:stop-reason :end :tool-calls [] :content "done"})

(defn- restate-fold-context-run
  "Run a scenario against one in-memory environment. Capture the logical provider messages."
  [input-limit scenario]
  (let [router (svar/make-router [{:id :lmstudio :api-key "test"
                                  :base-url "http://127.0.0.1:1234/v1"
                                  :models [{:name "model" :input-limit input-limit}]}])
        environment (loop-env/create-environment router {:db :memory})
        requests (atom [])
        turn! (fn [id opts]
                (iteration/iteration-loop environment "request" (assoc opts :session-turn-id id)))
        new-turn! (fn []
                    (persistance/db-store-session-turn! (:db-info environment)
                      {:parent-session-id (:session-id environment) :user-request "request"}))]
    (try
      ;; Only the guest is fake. Tool-call bookkeeping, the DB and request assembly are real.
      (with-redefs [svar/session-capability (constantly nil)
                    com.blockether.vis.internal.python.env/python-context (constantly nil)
                    direct-exec/literal-code-block-error (constantly nil)
                    runtime-execution/run-block!
                    (fn [_ source _] {:stdout source :duration-ms 0})]
        (scenario environment requests turn! new-turn!))
      @requests
      (finally (loop-env/dispose-environment! environment)))))

(defn- restate-transport-fold-context [reactive?]
  (restate-fold-context-run
    50000
    (fn [environment requests turn! new-turn!]
      (let [successes (atom 0)
            estimate @#'iteration/request-context-estimator
            large (str "A11 SETTLED PAYLOAD " (apply str (repeat 80000 "old work ")))]
        (with-redefs-fn
          {#'iteration/request-context-estimator (if reactive? (fn [& _] (constantly 0)) estimate)
           #'transcript/ask-code-with-session!
           (fn [_ _ opts]
             (let [messages (:messages opts)
                   n (svar/count-messages "model" messages)]
               (swap! requests conj messages)
               (when (> n 50000)
                 (throw (ex-info "Context overflow" {:type :svar.core/context-overflow
                                                     :source :preflight
                                                     :input-tokens n :max-input-tokens 50000})))
               (merge {:api-usage {:input-tokens n :output-tokens 1} :tokens {}}
                      (case (swap! successes inc)
                        1 (do (swap! (:ctx-atom environment) assoc
                                     "session_council" {"probe" "restate-transport-value"})
                              (restate-fold-tool-reply "print('settled work')" 1 large))
                        2 (restate-fold-tool-reply "print('live result')" 2)
                        restate-fold-answer))))}
          #(turn! (new-turn!) {}))))))

(defdescribe fold-context-restate-test
  (it "keeps the changed session value in the overflow retry and the next request"
    (let [requests (mapv restate-fold-text (restate-transport-fold-context true))]
      (expect (= 4 (count requests)))
      (expect (str/includes? (nth requests 1) "A11 SETTLED PAYLOAD"))
      (expect (every? #(str/includes? % "Emergency transport fold") (drop 2 requests)))
      (expect (= [false true true true]
                 (mapv #(str/includes? % "restate-transport-value") requests)))))
  (it "keeps the changed session value across a proactive transport fold"
    (let [requests (mapv restate-fold-text (restate-transport-fold-context false))]
      (expect (= 3 (count requests)))
      (expect (every? #(str/includes? % "Proactive transport fold") (rest requests)))
      (expect (= [false true true]
                 (mapv #(str/includes? % "restate-transport-value") requests)))))
  (it "sends the parked step's latest session value when the preceding turn's prefix is carried"
    (let [prefix (atom nil)
          resume-base transcript/resumable-prompt-message-base
          cache-policy svar/provider-prompt-cache
          [_ _ resumed]
          (restate-fold-context-run
            1000000
            (fn [environment requests turn! new-turn!]
              (swap! (:ctx-atom environment) assoc "session_council" {"probe" "restate-before-park"})
              (with-redefs [svar/provider-prompt-cache (fn [id] (assoc (cache-policy id) :ttl-ms 60000))
                            transcript/resolved-prompt-cache-context
                            (constantly {:id "pcctx-v1-a11" :fixed-prefix-weight 0})
                            transcript/resumable-prompt-message-base
                            (fn [_ provider model context position summaries stable current]
                              (when (= 2 position)
                                (let [messages (conj (vec stable) {:role "user" :content "restate-carried"})
                                      provider (or provider :lmstudio)
                                      model (or model "model")]
                                  (reset! prefix messages)
                                  (resume-base {:route [provider (str model)]
                                                :entry {:messages messages
                                                        :at-ms (System/currentTimeMillis)
                                                        :prompt-cache-context context
                                                        :completed-turn
                                                        {:turn-position 1 :summaries summaries
                                                         :stable-message-count (count stable)
                                                         :assistant-message {:role "assistant" :content "done"}}}}
                                               provider model context position summaries stable current))))
                            transcript/ask-code-with-session!
                            (fn [_ _ opts]
                              (let [n (count (swap! requests conj (:messages opts)))]
                                (merge {:api-usage {:input-tokens 1000 :output-tokens 1} :tokens {}}
                                       (if (= n 2)
                                         (do (swap! (:ctx-atom environment) assoc
                                                    "session_council" {"probe" "restate-after-park"})
                                             (restate-fold-tool-reply "print('a11 parked step')" n))
                                         restate-fold-answer))))]
                (let [id (new-turn!)]
                  (turn! id {})
                  (persistance/db-update-session-turn! (:db-info environment) id {:status :done}))
                (let [checkpoint @(:standing-ctx-atom environment)
                      id (new-turn!)
                      result (turn! id {:hooks {:park-requested? #(<= 2 (count @requests))}})]
                  (expect (= :parked (:status result)))
                  ;; The replacement process loads the completed-turn standing checkpoint.
                  (reset! (:standing-ctx-atom environment) checkpoint)
                  (turn! id {:resume {:turn-id id :clean? true}})))))
          text (restate-fold-text resumed)]
      (expect (= @prefix (vec (take (count @prefix) resumed))))
      (expect (str/includes? text "a11 parked step"))
      (expect (str/includes? text "continued this turn in a new process"))
      (expect (str/includes? text "restate-after-park"))))
  (it "renders a pre-upgrade block again, so a key that is gone leaves the request"
    (let [[request]
          (restate-fold-context-run
            1000000
            (fn [environment requests turn! new-turn!]
              (reset! (:standing-ctx-atom environment)
                {:block (ctx-renderer/render-ctx-map
                          {"workspace" {} "apps" {"probe" "restate-stale-app"}})
                 :baseline {"workspace" {}}})
              (with-redefs [transcript/resumable-prompt-message-base (constantly nil)
                            transcript/ask-code-with-session!
                            (fn [_ _ opts]
                              (swap! requests conj (:messages opts))
                              restate-fold-answer)]
                (turn! (new-turn!) {}))))
          text (restate-fold-text request)]
      ;; The block is rendered again, so the old value is gone.
      (expect (not (str/includes? text "restate-stale-app")))))
  (it "makes the rebased value win over an older delta in a kept step"
    (let [[_ second-request rebased]
          (restate-fold-context-run
            1000000
            (fn [environment requests turn! new-turn!]
              (swap! (:ctx-atom environment) assoc "session_council" {"probe" "restate-rebase-initial"})
              (with-redefs [transcript/ask-code-with-session!
                            (fn [_ _ opts]
                              (let [n (count (swap! requests conj (:messages opts)))]
                                (merge {:api-usage {:input-tokens 1000 :output-tokens 1} :tokens {}}
                                       (case n
                                         1 (do (swap! (:ctx-atom environment) assoc
                                                      "session_council" {"probe" "restate-rebase-A"})
                                               (restate-fold-tool-reply "print('a11 kept step')" n))
                                         2 (do (swap! (:ctx-atom environment) assoc
                                                      "session_council" {"probe" "restate-rebase-B"})
                                               (swap! (:session-rebase-atom environment) assoc :pending? true)
                                               (restate-fold-tool-reply "print('a11 rebase step')" n))
                                         restate-fold-answer))))]
                (turn! (new-turn!) {}))))
          text (restate-fold-text rebased)
          markers (re-seq #"restate-rebase-[AB]" text)]
      (expect (str/includes? (restate-fold-text second-request) "restate-rebase-A"))
      (expect (str/includes? text "a11 kept step"))
      (expect (= "restate-rebase-B" (last markers))))))

(defn- carried-context-run [large? & [first-reply]]
  (let [prefix (atom nil)
        captured (atom nil)
        answers
        (restate-fold-context-run (if large? 50000 1000000)
          (fn [environment requests turn! new-turn!]
            (let [prior-id (new-turn!)]
              (with-redefs [transcript/ask-code-with-session!
                            (fn [_ _ opts] (reset! captured (:messages opts)) restate-fold-answer)]
                (turn! prior-id {}))
              (persistance/db-update-session-turn! (:db-info environment) prior-id {:status :done}))
            (swap! (:ctx-atom environment) assoc "session_council" {"probe" "carried-held"})
            (swap! (:standing-ctx-atom environment) assoc-in [:baseline "council" "probe"] "carried-held")
            (with-redefs [transcript/resumable-prompt-message-base
                          (fn [_ _ _ _ _ summaries stable current]
                            (let [carried (conj (vec stable)
                                               {:role "user" :content "first request"}
                                               {:role "assistant"
                                                :content (if large? (apply str (repeat 80000 "old work ")) "ok")}
                                               {:role "user" :content "session[\"council\"][\"probe\"] = \"carried-held\""})]
                              (reset! prefix carried)
                              {:messages (into (conj carried {:role "assistant" :content "done"}) current)
                               :summaries summaries :resumed? true}))
                          transcript/ask-code-with-session!
                          (fn [_ _ opts]
                            (let [n (count (swap! requests conj (:messages opts)))]
                              (merge {:api-usage {:input-tokens 1000 :output-tokens 1} :tokens {}}
                                     (if (and large? (= n 1))
                                       (or first-reply
                                           (restate-fold-tool-reply "print('rebuild live step')" n))
                                       restate-fold-answer))))]
              (turn! (new-turn!) {}))))]
    {:prefix @prefix :requests answers}))

(defdescribe carried-context-restate-test
  (it "preserves the ordinary carried prefix without repeating its state"
    (let [{:keys [prefix requests]} (carried-context-run false)
          request (first requests)]
      (expect (true? (= prefix (vec (take (count prefix) request)))))
      (expect (= 1 (count (re-seq #"carried-held" (restate-fold-text request)))))))
  (it "keeps the carried session value beyond a canonical-only transport rebuild"
    (let [{:keys [requests]} (carried-context-run true)
          text (mapv restate-fold-text requests)]
      (expect (= 2 (count requests)))
      (expect (str/includes? (last text) "rebuild live step"))
      (expect (= [true true] (mapv #(str/includes? % "carried-held") text)))))
  (it "keeps the carried session value when the reply after a canonical rebuild is empty"
    (let [{:keys [requests]} (carried-context-run true {:stop-reason :tool-calls :tool-calls []
                                                        :thinking "reasoning with no tool call"})
          text (mapv restate-fold-text requests)]
      (expect (= 2 (count requests)))
      (expect (not-any? #(str/includes? % "old work old work old work") text))
      (expect (= [true true] (mapv #(str/includes? % "carried-held") text))))))


(defdescribe turn-start-prompt-cache-identity-test
  (it "computes the turn-start cache identity with the refreshed credential, as each request does"
    (let [seen (atom [])
          resolve-context transcript/resolved-prompt-cache-context
          provider-by-id registry/provider-by-id]
      (restate-fold-context-run
        1000000
        (fn [_ _ turn! new-turn!]
          ;; The router keeps the token from its build ("test"). The registry holds a newer one.
          (with-redefs [registry/provider-by-id
                        (fn [id]
                          (if (= :lmstudio id)
                            {:provider/get-token-fn (constantly {:token "T-fresh"})}
                            (provider-by-id id)))
                        transcript/resolved-prompt-cache-context
                        (fn [environment & more]
                          (swap! seen conj (-> environment :router :providers first :api-key))
                          (apply resolve-context environment more))
                        transcript/ask-code-with-session!
                        (fn [_ _ _] (merge {:api-usage {:input-tokens 10 :output-tokens 1} :tokens {}}
                                           restate-fold-answer))]
            (turn! (new-turn!) {}))))
      (expect (seq @seen))
      (expect (= #{"T-fresh"} (set @seen))))))


(defdescribe renewed-token-prompt-cache-identity-test
  (it "keeps the cache identity when the OAuth token of one account renews"
    (let [ids (atom [])
          credential (atom {:token "T-1" :cache-account "account-1"})
          resolve-context transcript/resolved-prompt-cache-context
          provider-by-id registry/provider-by-id]
      (restate-fold-context-run
        1000000
        (fn [_ _ turn! new-turn!]
          (with-redefs [registry/provider-by-id
                        (fn [id]
                          (if (= :lmstudio id)
                            {:provider/get-token-fn (fn [] @credential)}
                            (provider-by-id id)))
                        transcript/resolved-prompt-cache-context
                        (fn [environment & more]
                          (let [context (apply resolve-context environment more)]
                            (swap! ids conj (:id context))
                            context))
                        transcript/ask-code-with-session!
                        (fn [_ _ _] (merge {:api-usage {:input-tokens 10 :output-tokens 1} :tokens {}}
                                           restate-fold-answer))]
            (doseq [next-credential [{:token "T-2" :cache-account "account-1"}
                                     {:token "T-2" :cache-account "account-2"}]]
              (turn! (new-turn!) {})
              (reset! credential next-credential))
            (turn! (new-turn!) {}))))
      ;; Turns 1 and 2 use one account with two tokens; turn 3 uses another account.
      (expect (every? string? @ids))
      (expect (= 2 (count (partition-by identity @ids)))))))

(defdescribe
  interrupted-turn-prompt-cache-test
  (it
    "resumes the last confirmed request with its remaining tool results and canonical ending"
    (doseq [[source prepare-result status notice]
            [[:agent-cancel identity :cancelled "Cancelled by the leader."]
             [:client-cancel-turn identity :cancelled "Cancelled by the user."]
             [:stall-watchdog
              #(assoc %
                 :status :error
                 :answer [(content/error "turn_failed" "The stream stalled.")]) :error
              "No answer was given. Continue the work."]]]
      (let [resumed (atom nil)
            resume-base transcript/resumable-prompt-message-base
            cache-policy svar/provider-prompt-cache
            token (cancellation/cancellation-token)
            [_ stopped-request next-request]
            (restate-fold-context-run
              1000000
              (fn [environment requests _ _]
                (with-redefs [providers/demote-unreachable-providers (fn [router]
                                                                       {:router router})
                              svar/provider-prompt-cache (fn [id]
                                                           (assoc (cache-policy id) :ttl-ms 60000))
                              transcript/resolved-prompt-cache-context
                              (constantly {:id "pcctx-v1-a11" :fixed-prefix-weight 0})
                              transcript/resumable-prompt-message-base
                              (fn [& args]
                                (reset! resumed (apply resume-base args)))
                              transcript/ask-code-with-session!
                              (fn [_ _ opts]
                                (let [n (count (swap! requests conj (:messages opts)))]
                                  (merge {:api-usage {:input-tokens 1000 :output-tokens 1}
                                          :prompt-cache-context {:id "pcctx-v1-a11"
                                                                 :fixed-prefix-weight 0}}
                                         (if (= n 2)
                                           (do (swap! (:ctx-atom environment) assoc
                                                 "session_council"
                                                 {"probe" "updated-after-stop"})
                                               (restate-fold-tool-reply "final-tool-evidence" n))
                                           (assoc restate-fold-answer
                                             :assistant-message {:role "assistant"
                                                                 :content "done"})))))]

                  (turn/run-turn! environment "earlier request" {})
                  (let [stopped (turn/run-turn!
                                  environment
                                  "first request"
                                  {:cancel-token token
                                   :cancel-atom (cancellation/cancellation-atom token)
                                   :hooks {:prepare-result prepare-result
                                           :on-chunk (fn [{:keys [phase]}]
                                                       (when (= :iteration-final phase)
                                                         (cancellation/cancel! token source)))}})]
                    (expect (= status (:status stopped))))
                  (turn/run-turn! environment "next request" {}))))
            carried (vec (take (count stopped-request) next-request))]

        (expect (true? (:resumed? @resumed)))
        (expect (= stopped-request carried))
        (expect (str/includes? (restate-fold-text (drop (count stopped-request) next-request))
                               "final-tool-evidence"))
        (expect (str/includes? (restate-fold-text next-request) "updated-after-stop"))
        (expect (str/includes? (restate-fold-text next-request) notice))))))

(defdescribe prompt-cache-checkpoint-miss-log-test
  (it "names why a later turn has no checkpoint to resume"
    (let [router (svar/make-router [{:id :openai :api-key "test" :base-url "http://127.0.0.1:1/v1"
                                    :models [{:name "gpt-4o"}]}])
          environment (loop-env/create-environment router {:db :memory})
          db (:db-info environment)
          state-id (:session/state-id environment)
          request [{:role "system" :content "stable"} {:role "user" :content "turn one"}]
          checkpoint {:route [:openai "gpt-4o"]
                      :entry {:messages request
                              :weights [1 1]
                              :input-tokens 100
                              :at-ms 0
                              :prompt-cache-context test-prompt-cache-context
                              :completed-turn {:turn-position 1
                                               :summaries []
                                               :stable-message-count 1
                                               :assistant-message {:role "assistant" :content "done"}}}
                      :standing-ctx {:block "block" :baseline {}}}
          misses (fn [turn]
                   (->> (tel/with-signals (transcript/log-prompt-cache-checkpoint-miss! db state-id turn))
                        :signals
                        (filter #(= ::transcript/prompt-cache-resume-miss (:id %)))
                        (mapv (comp :failed :data))))]
      (try
        (expect (= [] (misses 1)))
        (expect (= [[:absent]] (misses 2)))
        (persistance/db-set-session-prompt-cache-state! db state-id checkpoint)
        (expect (nil? (transcript/load-prompt-cache-state db state-id)))
        (expect (= [[:expired]] (misses 2)))
        (persistance/db-set-session-prompt-cache-state! db state-id (assoc checkpoint :standing-ctx {}))
        (expect (= [[:invalid]] (misses 2)))
        (persistance/db-set-session-prompt-cache-state! db state-id (assoc checkpoint :route :malformed))
        (expect (nil? (transcript/load-prompt-cache-state db state-id)))
        (expect (= [[:invalid]] (misses 2)))
        (finally (loop-env/dispose-environment! environment))))))
