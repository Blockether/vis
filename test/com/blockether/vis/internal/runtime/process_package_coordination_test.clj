(ns com.blockether.vis.internal.runtime.process-package-coordination-test
  (:require [babashka.fs :as fs]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [com.blockether.svar.core :as svar]
            [com.blockether.vis.contract.wire :as wire]
            [com.blockether.vis.internal.config.toggles :as toggles]
            [com.blockether.vis.internal.context.loop :as ctx-loop]
            [com.blockether.vis.internal.council.core :as council]
            [com.blockether.vis.internal.foundation.mcp.core :as mcp]
            [com.blockether.vis.internal.loop.environment :as loop-env]
            [com.blockether.vis.internal.loop.transcript :as transcript]
            [com.blockether.vis.internal.persistance.core :as ps]
            [com.blockether.vis.internal.python.env :as compiled]
            [com.blockether.vis.internal.runtime.activation :as activation]
            [com.blockether.vis.internal.runtime.execution :as execution]
            [com.blockether.vis.internal.runtime.packages :as packages]
            [com.blockether.vis.internal.runtime.process-package-test :as fixture]
            [com.blockether.vis.internal.runtime.python :as compiled-runtime]
            [com.blockether.vis.internal.session.agents :as agents]
            [com.blockether.vis.internal.session.cancellation :as cancellation]
            [com.blockether.vis.internal.session.checkpoint :as checkpoint]
            [com.blockether.vis.internal.session.runtime :as runtime]
            [com.blockether.vis.internal.workspace.core :as workspace]
            [com.blockether.vis.test-python-context :as tpc]
            [lazytest.core :refer [around-each defdescribe expect it set-ns-context!]]))

(set-ns-context!
  [(around-each [run]
                (when-not (fs/windows?)
                  (let [root
                        (fs/file (fs/create-temp-dir {:prefix "vis-coordination-"}))

                        worker
                        (io/file root "worker")

                        work
                        (fs/create-dir (io/file root "work"))]

                    (try (fixture/stage! worker)
                         (spit (fs/file work "AGENTS.md") "Read the fixture guide.\n")
                         (let [file (io/file worker "vis-runtime.json")]
                           (spit file
                                 (wire/json-str (assoc (wire/parse-json (slurp file))
                                                  "id" "coordination"))))
                         (binding [packages/*registry*
                                   (atom {})

                                   activation/*boot-view*
                                   (atom nil)

                                   runtime/*adapters*
                                   (atom {})

                                   workspace/*workspace-root*
                                   (str work)]

                           (packages/register! worker)
                           (run))
                         (finally (fs/delete-tree root))))))])

(defn- with-environment
  [f]
  (let [router
        (svar/make-router [{:id :lmstudio
                            :api-key "test"
                            :base-url "http://127.0.0.1:1234/v1"
                            :models [{:name "fixture"}]}])

        env
        (loop-env/create-environment router {:db :memory :runtime-id "coordination"})

        sid
        (:session-id env)]

    (try (f env)
         (finally (mcp/clear-session-servers! (str sid))
                  (loop-env/dispose-environment! env)
                  (checkpoint/delete-tree! (checkpoint/snapshot-dir sid))))))

(defn- run-block!
  [env code]
  (let [reply (execution/run-block! env code {:timeout-ms 10000})]
    (expect (:settled reply) (pr-str reply))
    (expect (nil? (:error reply)) (pr-str reply))
    (:stdout reply)))

(defdescribe
  session-read-test
  (it
    "reads the same session rows as the compiled adapter and refuses a call without the grant"
    (with-environment
      (fn [env]
        (let [db
              (:db-info env)

              sid
              (:session-id env)

              request
              "Read the session fixture."

              _
              (ps/db-store-session-turn!
                db
                {:parent-session-id sid :user-request request :status :done})

              allowed?
              (atom true)

              enabled?
              toggles/enabled?

              source
              (str "import json\nsaved_list_sessions = list_sessions\n"
                   "print(json.dumps([await read_session(turn=1), "
                   "await list_sessions(limit=1), await get_session(), "
                   "await main_agent_instructions()], sort_keys=True))")]

          (with-redefs [toggles/enabled? #(if (= % "introspection") @allowed? (enabled? %))]
            (tpc/with-own
              [ctx]
              (let [extensions @(:extensions env)]
                (loop-env/sync-extension-symbols-into! ctx
                                                       (assoc env
                                                         :runtime-id "python"
                                                         :runtime/adapter compiled-runtime/adapter
                                                         :extension-sync (atom {})
                                                         :bound-extension-symbols (atom #{})
                                                         :python-context ctx)
                                                       extensions)
                (let [compiled (compiled/run-python-block ctx source)
                      package (run-block! env source)]

                  (expect (nil? (:error compiled)) (pr-str compiled))
                  (expect (= (wire/parse-json (:stdout compiled)) (wire/parse-json package)))
                  (expect (= request
                             (get-in (wire/parse-json package) [0 "turn" "user_request"])))
                  (expect (str/includes? (get-in (wire/parse-json package) [3 "content"])
                                         "Read the fixture guide.")))))
            (reset! allowed? false)
            (expect
              (= "tool_disabled\n"
                 (run-block!
                   env
                   (str "from vis_runtime import VisToolError\n"
                        "try:\n    await saved_list_sessions()\n"
                        "except VisToolError as fault:\n    del saved_list_sessions\n    print(fault.vis_data['code'])"))))))))))

(defdescribe
  council-and-fold-test
  (it
    "stores a Council message and folds a completed step with the host's checkpoint"
    (with-environment
      (fn [{:keys [db-info session-id ctx-atom] :as env}]
        (let [sid
              (str session-id)

              gid
              (str (:id (ps/db-create-project! db-info {:name "Council fixture"})))

              turn
              (ps/db-store-session-turn!
                db-info
                {:parent-session-id session-id :user-request "Fold a step." :status :running})

              state-id
              (:state-id (last (ps/db-list-session-turn-states db-info turn)))

              activation
              (str (random-uuid))

              enabled?
              toggles/enabled?]

          (ps/db-set-session-project! db-info session-id gid)
          (ctx-loop/set-turn-state! env
                                    :session-turn-id turn
                                    :session-turn-state-id state-id
                                    :turn-position 1
                                    :iteration 2
                                    :form-idx 0
                                    :council {:activation-id activation
                                              :iteration-key [turn 2]
                                              :publications []})
          (swap! ctx-atom assoc "session_turn" 1 "engine_iter_universe" ["t1/i1"])
          (with-redefs [toggles/enabled?
                        #(or (= % "council") (enabled? %))

                        council/runtime
                        (constantly {sid
                                     {:activation-id activation :group-id gid :state "running"}})]

            (expect
              (= "Proof from the package\n"
                 (run-block!
                   env
                   (str "entry = await council.publish('Proof from the package', title='Fixture')\n"
                        "page = await council.read(thread_id=entry['thread_id'])\n"
                        "print(page['entries'][0]['content'])")))))
          (expect (str/includes?
                    (run-block! env "print(fold_session('t1/i1', gist='Keep the result.'))")
                    "Keep the result."))
          (let [saved
                (ps/db-load-latest-ctx db-info session-id)

                projected
                (transcript/apply-summaries
                  [[1 {:forms-vec [{:scope "t1/i1/f1" :stdout "Remove this output."}]}]]
                  (get saved "session_summaries"))]

            (expect (= "Keep the result." (get-in projected [0 1 :forms-vec 0 :summary-gist])))
            (expect (not (str/includes? (pr-str projected) "Remove this output.")))))))))

(defdescribe
  council-wait-test
  (it
    "parks the block deadline during a Council request and unwinds on cancel"
    (with-environment
      (fn [env]
        (let [sid
              (str (:session-id env))

              entered
              (promise)

              removed
              (promise)

              remove-request!
              @#'agents/remove-request!

              parent
              (str (random-uuid))

              token
              (cancellation/cancellation-token)

              env
              (assoc env :cancel-token token)

              saved
              @@#'agents/runtime

              enabled?
              toggles/enabled?

              child
              {:session_id sid :parent_id parent :leader_id parent :status "running"}]

          (with-redefs [toggles/enabled?
                        #(or (#{"council" "subagents"} %) (enabled? %))

                        agents/info
                        (constantly child)

                        agents/remove-request!
                        (fn [sid id]
                          (remove-request! sid id)
                          (deliver removed true))]

            (agents/install-runtime! (assoc saved
                                       :live? (constantly true)
                                       :publish (fn [_ _]
                                                  (deliver entered true)
                                                  {:entry_id 1})))
            (try
              ;; Keep worker startup out of the short evaluation wall.
              (runtime/context env)
              (let [block (cancellation/worker-future
                            "council-wait-fixture"
                            (bound-fn []
                                      (execution/run-block!
                                        env
                                        "await council.ask('Which option?', reply_timeout_s=20)"
                                        {:timeout-ms 1500})))]
                (try (expect (true? (deref entered 10000 false)))
                     (expect (= ::waiting (deref block 2000 ::waiting)))
                     (cancellation/cancel! token)
                     (expect (= :vis/interrupted (get-in (deref block 10000 nil) [:error :type])))
                     (expect (true? (deref removed 10000 false)))
                     (finally (cancellation/cancel! token))))
              (finally (agents/install-runtime! saved)))))))))

(defdescribe
  package-mcp-test
  (it "calls the MCP fixture by its catalog name and denies a saved handle after removal"
      (with-environment
        (fn [{:keys [session-id] :as env}]
          (let [sid
                (str session-id)

                server
                (str (fs/absolutize "test/resources/mcp/fake_mcp_server.py"))]

            (expect (= ["catalog-fixture"]
                       (get (mcp/set-session-servers! sid
                                                      {"catalog-fixture" {"transport" "stdio"
                                                                          "command" "python3"
                                                                          "args" [server]}})
                            "connected")))
            (expect (= "echo\n"
                       (run-block! env "print((await catalog_fixture())['tools'][0]['name'])")))
            (expect (str/starts-with?
                      (run-block!
                        env
                        (str "saved_call = catalog_fixture.echo\n"
                             "print((await saved_call(msg='package'))['content'][0]['text'])"))
                      "echo: package\n"))
            (mcp/clear-session-servers! sid)
            (expect (str/starts-with?
                      (run-block!
                        env
                        (str "from vis_runtime import VisToolError\n"
                             "print('catalog_fixture' in globals())\n"
                             "try:\n    await saved_call(msg='refuse')\n"
                             "except VisToolError as fault:\n    print(fault.vis_data['code'])"))
                      "False\ntool_disabled\n")))))))
