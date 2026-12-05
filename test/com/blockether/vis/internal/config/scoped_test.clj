(ns com.blockether.vis.internal.config.scoped-test
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [charred.api :as json]
            [com.blockether.vis.contract.document :as document]
            [com.blockether.vis.internal.gateway.server.settings :as settings-api]
            [com.blockether.vis.internal.gateway.server.settings-edit :as settings-edit]
            [com.blockether.vis.internal.loop :as lp]
            [com.blockether.vis.internal.foundation.harness.discovery :as discovery]
            [com.blockether.vis.internal.foundation.harness.core :as harness]
            [com.blockether.vis.internal.docs.corpus :as corpus]
            [com.blockether.vis.internal.config.sources :as sources]
            [com.blockether.vis.internal.workspace.core :as workspace]
            [com.blockether.vis.contract.toggle :as contract]
            [com.blockether.vis.internal.config.core :as config]
            [com.blockether.vis.internal.config.scoped :as scoped]
            [com.blockether.vis.internal.sandbox.scoped-policy :as policy]
            [com.blockether.vis.internal.foundation.mcp.core :as mcp]
            [com.blockether.vis.internal.foundation.mcp.client :as client]
            [com.blockether.vis.internal.extension.core :as extension]
            [com.blockether.vis.internal.extension.package-catalog :as package-catalog]
            [com.blockether.vis.internal.persistance.core :as store]
            [com.blockether.vis.internal.python.extensions :as python-extensions]
            [com.blockether.vis.internal.persistance.sqlite.test-helpers :as h]
            [com.blockether.vis.internal.config.toggles :as toggles]
            [com.blockether.vis.internal.util :as util]
            [lazytest.core :refer [defdescribe it expect]]))

(h/use-mem-store!)

(defmacro with-empty-config
  [& body]
  `(with-redefs [config/load-global-yaml-config-raw
                 (constantly {})

                 config/load-global-config-raw
                 (constantly {})

                 config/load-project-tiers-raw
                 (constantly {})

                 config/load-project-config-raw
                 (constantly {})]

     ~@body))

(defdescribe
  scope-resolution
  (it "resolves per key, preserving false and inheriting omitted values"
      (let [specs
            [{:id "a" :default true :scopes contract/scopes}
             {:id "b" :default "deep" :scopes contract/scopes}]

            layers
            [{:scope "global" :values {"a" true "b" "quick"}} {:scope "project" :values {"a" false}}
             {:scope "group" :values {"b" "balanced"}} {:scope "session" :values {"b" "deep"}}]

            rows
            (scoped/resolve-layers specs layers "session" {"b" "deep"})]

        (expect (= [false "deep"] (mapv :value rows)))
        (expect (= ["project" "session"] (mapv :source rows)))
        (expect (= [false true] (mapv :is-override rows)))
        (expect (= [false "balanced"]
                   (mapv :value (scoped/resolve-layers specs (butlast layers) "session" {}))))))
  (it "enforces every allowed-scope combination even for YAML declarations"
      (doseq [mask (range 1 16)]
        (let [allowed (vec (keep-indexed #(when (bit-test mask %1) %2) contract/scopes))
              layers (mapv #(hash-map :scope % :values {"a" %}) contract/scopes)
              row (first (scoped/resolve-layers [{:id "a" :default false :scopes allowed}]
                                                layers
                                                "session"
                                                {}))]

          (expect (= (last allowed) (:value row)))
          (expect (= (last allowed) (:source row))))))
  (it "requires a nonempty unique allowed-scope set"
      (doseq [scopes [[] ["session" "session"] ["device"]]]
        (expect (not (contract/contribution-valid?
                       {:id "scope_test" :label "Test" :default true :scopes scopes})))))
  (it "keeps undeclared extension settings global"
      (toggles/register-toggle! {:id "scope_test_default" :label "Test" :default true})
      (expect (= ["global"] (:scopes (toggles/toggle-spec "scope_test_default"))))))

(defdescribe
  process-hydration
  (it
    "applies project YAML only to keys that the session rules let it set"
    (let [ids
          ["hydrate_url" "hydrate_project" "hydrate_restricted"]

          events
          (atom [])]

      (toggles/register-toggle! {:id "hydrate_url"
                                 :label "URL"
                                 :type :string
                                 :default ""
                                 :scopes ["global"]
                                 :persist? true})
      (toggles/register-toggle! {:id "hydrate_project"
                                 :label "Project"
                                 :default false
                                 :scopes contract/scopes
                                 :persist? true})
      (toggles/register-toggle! {:id "hydrate_restricted"
                                 :label "Restricted"
                                 :default true
                                 :scopes contract/scopes
                                 :inheritance "restrict"
                                 :persist? true})
      (let [detach (toggles/add-listener! #(when (some #{(:id %)} ids) (swap! events conj %)))]
        (try (with-redefs [config/load-global-yaml-config-raw
                           (constantly {"toggles" {"hydrate_url" "https://kb.example.com"}})
                           config/load-global-config-raw (constantly {"toggles"
                                                                      {"hydrate_restricted" false}})
                           config/load-project-tiers-raw
                           (constantly {"toggles" {"hydrate_url" "https://other.example.com"
                                                   "hydrate_project" true
                                                   "hydrate_restricted" true}})
                           ;; The merged view of the tiers above: the project tiers win.
                           config/load-config-raw
                           (constantly {"toggles" {"hydrate_url" "https://other.example.com"
                                                   "hydrate_project" true
                                                   "hydrate_restricted" true}})]

               (scoped/hydrate! false)
               (expect (= ["https://kb.example.com" false false] (mapv toggles/value-of ids)))
               (scoped/hydrate! true)
               (expect (= ["https://kb.example.com" true false] (mapv toggles/value-of ids)))
               ;; Hydration only reads files; it never asks the gateway to persist.
               (expect (seq @events))
               (expect (every? false? (map :persist? @events))))
             (finally (detach)
                      (doseq [id ids]
                        (toggles/reset-to-default! id)
                        (toggles/unregister-toggle! id)))))))
  (it
    "ignores a secret value in project files for every reader"
    (let [db
          (h/store)

          project
          (store/db-create-project!
            db
            {:name "Secret"
             :workspace-root (.getCanonicalPath (java.io.File. "/tmp/scoped-secret-project"))})

          group
          (store/db-create-session-group! db (:id project) {:name "Work"})

          sid
          (h/store-session! db {:title "Secret"})

          id
          "hydrate_secret"]

      (store/db-set-session-group! db sid (:id group))
      (toggles/register-toggle!
        {:id id :label "Token" :type :string :default "" :secret? true :persist? true})
      (try (with-redefs [config/load-global-yaml-config-raw
                         (constantly {})

                         config/load-global-config-raw
                         (constantly {})

                         config/load-project-tiers-raw
                         (constantly {"toggles" {id "kb-token-from-repo"}})

                         config/load-project-config-raw
                         (constantly {})

                         config/load-config-raw
                         (constantly {"toggles" {id "kb-token-from-repo"}})]

             (let [value-at (fn [target]
                              (:value (first (filter #(= id (:id %))
                                                     (scoped/settings db target)))))]
               (expect (= "" (value-at (scoped/target db "project" (:id project)))))
               (expect (= "" (value-at (scoped/target db "session" sid))))
               (expect (= "" (get (scoped/values db sid) id)))
               (scoped/hydrate! true)
               (expect (= "" (toggles/value-of id)))))
           (finally (toggles/reset-to-default! id) (toggles/unregister-toggle! id)))))
  (it "takes values only from the merged configuration, which a test can replace"
      ;; Regression, CI run 40043897060: a test that replaced `load-config-raw` still got
      ;; `introspection` from the repository vis.yml, and the value stayed in the worker JVM.
      (let [id "hydrate_isolated"]
        (toggles/register-toggle!
          {:id id :label "Isolated" :default false :scopes contract/scopes :persist? true})
        (try (with-redefs [config/load-config-raw (constantly {})
                           config/load-global-yaml-config-raw (constantly {"toggles" {id true}})
                           config/load-global-config-raw (constantly {})
                           config/load-project-tiers-raw (constantly {"toggles" {id true}})]

               (scoped/hydrate! true)
               (expect (false? (toggles/value-of id))))
             (finally (toggles/reset-to-default! id) (toggles/unregister-toggle! id))))))

(defdescribe
  durable-scopes
  (it "reads legacy Codex speed overrides and keeps Speed out of every settings catalog"
      (with-empty-config
        (let [db
              (h/store)

              project
              (store/db-create-project! db {:name "Codex Speed"})

              group
              (store/db-create-session-group! db (:id project) {:name "Work"})

              sid
              (h/store-session! db {:title "Codex Speed"})

              key
              "codex_fast_mode"]

          (store/db-set-session-group! db sid (:id group))
          (store/db-set-scoped-setting! db "group" (:id group) key true)
          (expect (= "normal" (get (scoped/values db sid) key)))
          (store/db-set-scoped-setting! db "session" sid key false)
          (expect (= "normal" (get (scoped/values db sid) key)))
          (with-redefs [lp/db-info (constantly db)
                        discovery/all-skills (constantly [])]
            (doseq [[scope id] [["global" nil] ["project" (:id project)]
                                ["group" (:id group)] ["session" sid]]]
              (let [params (cond-> {"scope" scope} id (assoc "target_id" (str id)))
                    response (#'settings-api/list-settings-handler {:query-params params})]
                (expect (= 200 (:status response)))
                (expect (not (str/includes? (:body response) (str "\"" key "\""))))))
            (let [params {"scope" "session" "target_id" (str sid)}
                  response (#'settings-api/get-setting-handler {:query-params params
                                                               :path-params {:id key}})]
              (expect (= 200 (:status response)))
              (expect (= "normal" (get (json/read-json (:body response)) "value")))
              (doseq [[saved speeds] [[false ["fast" "ultrafast" "normal"]]
                                      [true ["ultrafast" "normal" "fast"]]]]
                (store/db-set-scoped-setting! db "session" sid key saved)
                (doseq [speed speeds]
                  (let [response (#'settings-api/set-setting-handler
                                   {:query-params (assoc params "id" key "action" "cycle")
                                    :body (java.io.StringReader. "{}")})]
                    (expect (= 200 (:status response)))
                    (expect (= speed (get (json/read-json (:body response)) "value")))
                    (expect (= speed (get (scoped/values db sid) key)))))))))))
  (it
    "keeps false, deletes only the selected override, and observes ancestor edits"
    (with-empty-config
      (let [db
            (h/store)

            project
            (store/db-create-project! db
                                      {:name "Scoped"
                                       :workspace-root (.getCanonicalPath
                                                         (java.io.File. "/tmp/scoped-project"))})

            group
            (store/db-create-session-group! db (:id project) {:name "Work"})

            sid
            (h/store-session! db {:title "A"})

            other
            (h/store-session! db {:title "B"})

            id
            "scope_isolation"]

        (toggles/register-toggle! {:id id :label "Isolation" :default true :scopes contract/scopes})
        (doseq [session [sid other]]
          (store/db-set-session-group! db session (:id group)))
        (let [gt
              (scoped/target db "group" (:id group))

              st
              (scoped/target db "session" sid)]

          (scoped/set-setting! db gt id "value" false)
          (expect (false? (get (scoped/values db sid) id)))
          (expect (false? (get (scoped/values db other) id)))
          (scoped/set-setting! db st id "value" true)
          (expect (true? (get (scoped/values db sid) id)))
          (expect (false? (get (scoped/values db other) id)))
          (expect (= {id false} (store/db-scoped-settings db "group" (:id group))))
          (scoped/set-setting! db st id "inherit" nil)
          (expect (= {} (store/db-scoped-settings db "session" sid)))
          (expect (false? (get (scoped/values db sid) id)))
          (expect (= (str (:id project))
                     (:target-id (scoped/target db "project" "/tmp/scoped-project"))))))))
  (it "keeps own overrides through moves and copies them into forks"
      (with-empty-config
        (let [db
              (h/store)

              project
              (store/db-create-project! db {:name "Move"})

              a
              (store/db-create-session-group! db (:id project) {:name "A"})

              b
              (store/db-create-session-group! db (:id project) {:name "B"})

              sid
              (h/store-session! db {:title "Source"})

              id
              "scope_move"]

          (toggles/register-toggle! {:id id :label "Move" :default true :scopes contract/scopes})
          (store/db-set-session-group! db sid (:id a))
          (scoped/set-setting! db (scoped/target db "session" sid) id "value" false)
          (let [turn
                (store/db-store-session-turn! db
                                              {:parent-session-id sid
                                               :user-request "Q"
                                               :status :done})

                fork
                (h/fork-session-at-turn! db sid {:through-turn-id turn})]

            (expect (false? (get (scoped/values db fork) id))))
          (store/db-set-session-group! db sid (:id b))
          (expect (false? (get (scoped/values db sid) id)))
          (scoped/set-setting! db (scoped/target db "session" sid) id "inherit" nil)
          (expect (true? (get (scoped/values db sid) id))))))
  (it "rejects unsupported scopes before writing and retains different concurrent keys"
      (with-empty-config
        (let [db
              (h/store)

              sid
              (h/store-session! db {:title "Concurrent"})

              target
              (scoped/target db "session" sid)]

          (expect (= 400
                     (try (scoped/set-setting! db target "scope_test_default" "value" false)
                          nil
                          (catch clojure.lang.ExceptionInfo e (:status (ex-data e))))))
          (let [writes
                (mapv #(future (store/db-set-scoped-setting! db "session" sid (str "key_" %) false))
                      (range 12))]
            (run! deref writes)
            (expect (= 12 (count (store/db-scoped-settings db "session" sid)))))))))

(defdescribe
  setting-change-hooks
  ;; #369: a setting had no change hook, so an extension had to poll for a change.
  (it "calls the hook once for each change of the effective value"
      (with-empty-config
        (let [db
              (h/store)

              sid
              (h/store-session! db {:title "Hooks"})

              calls
              (atom [])

              id
              "change_hook_feature"

              target
              (scoped/target db "session" sid)]

          (toggles/register-toggle! {:id id
                                     :label "Hooked"
                                     :default true
                                     :scopes contract/scopes
                                     :on-change-fn #(swap! calls conj
                                                      (select-keys % [:id :old :new :scope]))})
          (scoped/set-setting! db target id "value" false)
          (scoped/set-setting! db target id "value" false)
          (expect (= [{:id id :old true :new false :scope "session"}] @calls))
          (expect (nil? (:change-error (scoped/set-setting! db target id "inherit" nil))))
          (expect (= [{:id id :old true :new false :scope "session"}
                      {:id id :old false :new true :scope "session"}]
                     @calls)))))
  (it
    "keeps the saved value and reports a failed hook over HTTP"
    (with-empty-config
      (let [db
            (h/store)

            sid
            (h/store-session! db {:title "Failing hook"})

            id
            "change_hook_failure"

            body
            {"scope" "session" "target_id" (str sid) "id" id}

            message
            "Saved, but the change hook of Failing failed: Disk is full"]

        (toggles/register-toggle! {:id id
                                   :label "Failing"
                                   :default true
                                   :scopes contract/scopes
                                   :on-change-fn (fn [_]
                                                   (throw (ex-info "Disk is full" {})))})
        (with-redefs [lp/db-info
                      (constantly db)

                      discovery/all-skills
                      (constantly [])]

          (let [response
                (#'settings-api/set-setting-handler
                 {:body (java.io.StringReader. (json/write-json-str (assoc body
                                                                      "action" "toggle")))})

                row
                (json/read-json (:body response))]

            (expect (= 200 (:status response)))
            (expect (document/valid? "gateway" "setting" row))
            (expect (false? (get row "enabled")))
            (expect (= message (get row "change_error")))
            (expect (false? (get (scoped/values db sid) id))))
          (let [target
                (scoped/target db "session" sid)

                result
                (settings-edit/apply! db
                                      target
                                      (settings-edit/revision db target)
                                      [{"id" id "action" "value" "value" true}])]

            (expect (= {id message} (:change-errors result)))
            (expect (true? (get (scoped/values db sid) id))))))))
  (it "keeps the hook message of a secret setting out of its change error"
      (let [row {:id "hook_secret"
                 :label "Token"
                 :secret? true
                 :on-change-fn (fn [_]
                                 (throw (ex-info "Rejected kb-token-in-hook-message" {})))}]
        (expect (= {"hook_secret" "Saved, but the change hook of Token failed."}
                   (#'scoped/run-change-hooks!
                    {:scope "global"}
                    [(assoc row :value "")]
                    [(assoc row :value "kb-token-in-hook-message")]))))))

(defdescribe
  scoped-resources
  (it
    "persists MCP definitions, isolates namesakes, and gates already-known names live"
    (with-empty-config
      (let [db
            (h/store)

            sid
            (h/store-session! db {:title "MCP"})

            other
            (h/store-session! db {:title "Other"})

            target
            (scoped/target db "session" sid)

            env
            {:db-info db :session-id sid}]

        (mcp/save-scoped-server! db target "local" {"transport" "stdio" "command" "echo"})
        (expect (= "echo"
                   (get-in (first (scoped/definitions db target ["mcp" "servers"]))
                           [:value "command"])))
        (expect (empty?
                  (scoped/definitions db (scoped/target db "session" other) ["mcp" "servers"])))
        (expect (scoped/resource-enabled? env :mcp "local"))
        ;; Regression: a hosted MCP App view of a scoped server got "not available".
        (with-redefs [mcp/ensure-in-pool!
                      (fn [& _]
                        {:spec {}})

                      client/list-tools
                      (constantly [])]

          (expect (= {"tools" []} (mcp/app-request db sid "local" "tools/list" {}))))
        ;; Regression: a session server saved in Settings showed 0 tools until a
        ;; turn used it, so a working URL looked broken. Disable closes it.
        (with-redefs [client/connect
                      (fn [& _]
                        {:server-capabilities {}})

                      client/list-tools
                      (constantly [{"name" "exec"}])

                      client/alive?
                      (constantly true)

                      client/close
                      (constantly nil)]

          (let [row (mcp/save-scoped-server! db
                                             target
                                             "url"
                                             {"transport" "streamable_http"
                                              "url" "https://u.example.com/?access=x"})]
            (expect (= ["connected" 1] [(get row "status") (get row "tools")])))
          (expect (= "disconnected"
                     (get (mcp/set-scoped-server-enabled! db target "url" false) "status")))
          (mcp/delete-scoped-server! db target "url"))
        (mcp/set-scoped-server-enabled! db target "local" false)
        (expect (false? (scoped/resource-enabled? env :mcp "local")))
        (expect (scoped/resource-enabled? {:db-info db :session-id other} :mcp "local"))
        ;; A scoped HTTP server keeps its own bearer header. The inventory names it
        ;; and never returns its value; an edit that omits it keeps it on the same
        ;; origin and drops it on another one.
        (let [row
              (mcp/save-scoped-server! db
                                       target
                                       "secret"
                                       {"transport" "streamable_http"
                                        "url" "https://gateway.example.com/mcp"
                                        "headers" {"Authorization" "Bearer kb-scoped-token"}})

              stored
              #(get-in (first (filter (comp #{"secret"} :name)
                                      (scoped/definitions db target ["mcp" "servers"])))
                       [:value "headers"])]

          (expect (= ["Authorization"] (get row "header_names")))
          (expect (not (str/includes? (pr-str (mcp/scoped-servers db target)) "kb-scoped-token")))
          (mcp/save-scoped-server! db
                                   target
                                   "secret"
                                   {"transport" "streamable_http"
                                    "url" "https://gateway.example.com/v2"})
          (expect (= {"Authorization" "Bearer kb-scoped-token"} (stored)))
          (mcp/save-scoped-server! db
                                   target
                                   "secret"
                                   {"transport" "streamable_http"
                                    "url" "https://other.example.com/mcp"})
          (expect (nil? (stored)))
          ;; Regression: an edit of the other headers dropped the stored token; a
          ;; blank value removes it.
          (mcp/save-scoped-server! db
                                   target
                                   "secret"
                                   {"transport" "streamable_http"
                                    "url" "https://gateway.example.com/mcp"
                                    "headers" {"Authorization" "Bearer kb-scoped-token"}})
          (mcp/save-scoped-server! db
                                   target
                                   "secret"
                                   {"transport" "streamable_http"
                                    "url" "https://gateway.example.com/mcp"
                                    "headers" {"X-Team" "blue"}})
          (expect (= {"Authorization" "Bearer kb-scoped-token" "X-Team" "blue"} (stored)))
          (mcp/save-scoped-server! db
                                   target
                                   "secret"
                                   {"transport" "streamable_http"
                                    "url" "https://gateway.example.com/mcp"
                                    "headers" {"X-Team" "red" "Authorization" ""}})
          (expect (= {"X-Team" "red"} (stored)))
          (mcp/save-scoped-server! db
                                   target
                                   "secret"
                                   {"transport" "streamable_http" "url" "https://other.example.com/mcp" "headers" {}})
          ;; Regression: a project server's OAuth challenge was seen only by its
          ;; probe, so the row lost `needs_auth` after the save.
          (with-redefs [client/connect (fn [_ spec]
                                         (some-> (:www-auth-atom spec) (reset! "Bearer realm=\"mcp\""))
                                         (throw (ex-info "401" {:type :mcp/http-error :status 401})))]
            (expect (true? (get (mcp/test-scoped-server! db
                                                         target
                                                         "secret"
                                                         {"transport" "streamable_http"
                                                          "url" "https://other.example.com/mcp"})
                                "needs_auth"))))
          (expect (true? (get (first (filter #(= "secret" (get % "name")) (get (mcp/scoped-servers db target) "servers")))
                              "needs_auth")))
          ;; Without a static header the scoped server signs in with OAuth.
          (expect (fn? (:bearer-fn (#'mcp/oauth-server-spec db target "secret"))))
          (mcp/delete-scoped-server! db target "secret"))
        (mcp/delete-scoped-server! db target "local")
        (expect (empty? (scoped/definitions db target ["mcp" "servers"]))))))
  (it "denies a saved raw extension handle after the engine is switched off"
      (with-empty-config
        (let [db
              (h/store)

              sid
              (h/store-session! db {:title "Engine"})

              ext
              {:ext/name "scoped-helper"
               :ext/engine {:ext.engine/symbols [{:ext.symbol/symbol 'answer
                                                  :ext.symbol/raw? true
                                                  :ext.symbol/fn (constantly 42)}]}}

              target
              (scoped/target db "session" sid)

              handle
              (get (extension/wrap-extension-thunked ext (constantly {:db-info db :session-id sid}))
                   'answer)

              id
              (scoped/engine-setting! ext)]

          (expect (= 42 (handle)))
          (scoped/set-setting! db target id "value" "off")
          (expect
            (= :extension/disabled
               (try (handle) nil (catch clojure.lang.ExceptionInfo e (:type (ex-data e))))))))))

(defdescribe access-ceiling
             (it "rejects disabling confinement or removing a host network deny"
                 (let [host {"jail" {"enabled" true
                                     "network" {"denied_domains" ["gateway.example.com"]}}}]
                   (doseq [candidate [(assoc-in host ["jail" "enabled"] false)
                                      (assoc-in host ["jail" "network"] {})]]
                     (expect (= :settings/host-policy
                                (try (policy/assert-bounded! host candidate "/tmp")
                                     nil
                                     (catch clojure.lang.ExceptionInfo e (:type (ex-data e)))))))
                   (expect (:jail-enabled (policy/assert-bounded! host host "/tmp"))))))

(defdescribe
  scoped-storage-boundary
  (it
    "persists explicit global access without importing project grants on other writes"
    (let [dir
          (.toFile (java.nio.file.Files/createTempDirectory
                     "vis-global-access"
                     (make-array java.nio.file.attribute.FileAttribute 0)))

          path
          (str (io/file dir "state.yml"))

          filesystem
          [{"id" "global-access" "path" (.getCanonicalPath dir)}]]

      (try
        (with-redefs [config/config-dir
                      (constantly (.getCanonicalPath dir))

                      config/state-path
                      (constantly path)

                      config/load-global-yaml-config-raw
                      (constantly {})]

          (let [db
                (h/store)

                target
                (scoped/target db "global" nil)]

            (policy/set-setting! db target "workspace_filesystem" "value" filesystem)
            (policy/set-setting! db target "jail_enabled" "value" false)
            (config/invalidate-config-cache!)
            (expect (= filesystem
                       (get-in (config/load-global-config-raw) ["workspace" "filesystem"])))
            (expect (false? (get-in (config/load-global-config-raw) ["jail" "enabled"])))
            ;; Whole-store callers may still hold a merged project configuration.
            (config/save-config! {"providers" [{"id" "prov-a" "api_key" "key-a"}]
                                  "workspace" {"filesystem" [{"id" "project-access"
                                                              "path" "/tmp/project-access"}]}
                                  "jail" {"enabled" true}
                                  "environment" {"FROM_PROJECT" "yes"}})
            (config/update-machine-config! #(assoc-in % ["toggles" "subagents"] false))
            (expect (= filesystem
                       (get-in (config/load-global-config-raw) ["workspace" "filesystem"])))
            (expect (false? (get-in (config/load-global-config-raw) ["jail" "enabled"])))
            (expect (nil? (get (config/load-global-config-raw) "environment")))
            (expect (not (str/includes? (slurp path) "project-access")))
            (policy/set-setting! db target "workspace_filesystem" "inherit" nil)
            (policy/set-setting! db target "jail_enabled" "inherit" nil)
            (config/invalidate-config-cache!)
            (expect (nil? (get-in (config/load-global-config-raw) ["workspace" "filesystem"])))
            (expect (nil? (get-in (config/load-global-config-raw) ["jail" "enabled"])))
            (expect (= "prov-a" (get-in (config/load-global-config-raw) ["providers" 0 "id"])))))
        (finally (config/invalidate-config-cache!)
                 (doseq [file (reverse (file-seq dir))]
                   (io/delete-file file true))))))
  (it
    "creates the local project overlay atomically without modifying authored YAML"
    (let [dir
          (.toFile (java.nio.file.Files/createTempDirectory
                     "vis-scoped-project"
                     (make-array java.nio.file.attribute.FileAttribute 0)))

          root
          (.getCanonicalPath dir)

          authored
          (io/file dir "vis.yml")]

      (try (spit authored "toggles:
  subagents: true
")
           (binding [workspace/*workspace-root* root]
             (with-redefs [config/load-global-yaml-config-raw (constantly {})
                           config/load-global-config-raw (constantly {})]

               (let [db (h/store)
                     project (store/db-create-project! db {:name "Disk" :workspace-root root})
                     target (scoped/target db "project" (:id project))]

                 (scoped/set-setting! db target "subagents" "value" false)
                 (expect (false? (get-in (config/load-project-config-raw) ["toggles" "subagents"])))
                 (let [writes (mapv (fn [n]
                                      (future
                                        (config/update-project-config!
                                          #(assoc-in % ["toggles" (str "scoped_key_" n)] false))))
                                    (range 8))]
                   (run! deref writes)
                   (expect (= 9 (count (get (config/load-project-config-raw) "toggles")))))
                 (scoped/set-setting! db target "subagents" "inherit" nil)
                 (expect (true? (:value (first (filter #(= "subagents" (:id %))
                                                       (scoped/settings db target)))))))))
           (expect (= "toggles:
  subagents: true
" (slurp authored)))
           (finally (doseq [file (reverse (file-seq dir))]
                      (io/delete-file file true))))))
  (it "removes the project overlay when its last setting inherits"
      (let [dir
            (.toFile (java.nio.file.Files/createTempDirectory
                       "vis-scoped-project"
                       (make-array java.nio.file.attribute.FileAttribute 0)))

            root
            (.getCanonicalPath dir)

            overlay
            (io/file dir ".vis" "config.yml")]

        (try (binding [workspace/*workspace-root* root]
               (with-redefs [config/load-global-yaml-config-raw (constantly {})
                             config/load-global-config-raw (constantly {})]

                 (let [db (h/store)
                       project (store/db-create-project! db {:name "Disk" :workspace-root root})
                       target (scoped/target db "project" (:id project))]

                   (scoped/set-setting! db target "subagents" "value" false)
                   (expect (.exists overlay))
                   (scoped/set-setting! db target "subagents" "inherit" nil)
                   (expect (not (.exists overlay))))))
             (finally (doseq [file (reverse (file-seq dir))]
                        (io/delete-file file true))))))
  (it "retains sparse false values after reopening the database and cascades owner deletion"
      (let [file
            (.toFile (java.nio.file.Files/createTempDirectory
                       "vis-scoped-store"
                       (make-array java.nio.file.attribute.FileAttribute 0)))

            db
            (store/db-create-connection! (.getPath file))

            sid
            (h/store-session! db {:title "Persist"})]

        (try (store/db-set-scoped-setting! db "session" sid "subagents" false)
             (store/db-dispose-connection! db)
             (let [reopened (store/db-create-connection! (.getPath file))]
               (try (expect (= {"subagents" false}
                               (store/db-scoped-settings reopened "session" sid)))
                    (store/db-delete-session-tree! reopened sid)
                    (expect (empty? (store/db-scoped-settings reopened "session" sid)))
                    (finally (store/db-dispose-connection! reopened))))
             (finally (store/db-dispose-connection! db)
                      (doseq [f (reverse (file-seq file))]
                        (io/delete-file f true))))))
  (it
    "ignores a retired plans value at every scope without an error"
    (with-redefs [config/load-global-yaml-config-raw
                  (constantly {"toggles" {"plans" true}})

                  config/load-global-config-raw
                  (constantly {"toggles" {"plans" true}})

                  config/load-project-tiers-raw
                  (constantly {"toggles" {"plans" true}})

                  config/load-project-config-raw
                  (constantly {"toggles" {"plans" true}})]

      (let [db
            (h/store)

            project
            (store/db-create-project! db
                                      {:name "Retired"
                                       :workspace-root (.getCanonicalPath
                                                         (java.io.File. "/tmp/scoped-retired"))})

            group
            (store/db-create-session-group! db (:id project) {:name "Work"})

            sid
            (h/store-session! db {:title "Retired"})

            retired?
            #(= "plans" (:id %))]

        (store/db-set-session-group! db sid (:id group))
        (store/db-set-scoped-setting! db "group" (:id group) "plans" true)
        (store/db-set-scoped-setting! db "session" sid "plans" true)
        (doseq [[scope id] [["global" nil] ["project" (:id project)] ["group" (:id group)]
                            ["session" sid]]]
          (expect (not-any? retired? (scoped/settings db (scoped/target db scope id)))))
        (expect (not (contains? (scoped/values db sid) "plans")))))))

;; A session started with `--no-global` once took the global settings again on a
;; thread without the tier binding. Its system prompt then changed between turns.
(defdescribe
  session-config-tiers
  (it "reads the tiers that the session was created with, whatever the caller has bound"
      (let [dir (.toFile (java.nio.file.Files/createTempDirectory
                           "vis-session-tiers"
                           (make-array java.nio.file.attribute.FileAttribute 0)))]
        (toggles/register-toggle! {:id "session_tier_probe"
                                   :label "Tier"
                                   :default false
                                   :scopes contract/scopes
                                   :persist? true})
        (try (with-redefs [config/config-dir (constantly (.getCanonicalPath dir))
                           config/state-path (constantly (str (io/file dir "state.yml")))
                           config/load-global-yaml-config-raw (constantly {})]

               (config/update-machine-config! #(assoc-in % ["toggles" "session_tier_probe"] true))
               (config/invalidate-config-cache!)
               (let [db (h/store)
                     project-only (h/store-session! db {:title "Project only"})
                     every-tier (h/store-session! db {:title "Every tier"})
                     probe #(get (scoped/values db %) "session_tier_probe")]

                 (store/db-set-scoped-setting! db
                                               "session"
                                               project-only
                                               workspace/config-sources-setting
                                               ["project"])
                 (expect (false? (probe project-only)))
                 (expect (true? (probe every-tier)))
                 (binding [sources/*config-sources* #{"project"}]
                   (expect (false? (probe project-only)))
                   (expect (true? (probe every-tier))))))
             (finally (config/invalidate-config-cache!)
                      (doseq [file (reverse (file-seq dir))]
                        (io/delete-file file true)))))))

(defdescribe
  retired-key-in-a-scoped-value-test
  "An older Vis version stored `draft` on a root entry of a session or a group. The
   contract no longer has that key, so the access policy of that session failed and
   each save of the list from a client got a 400."
  (it "reads the stored root entry without the key"
      (with-empty-config
        (let [db
              (h/store)

              sid
              (h/store-session! db {:title "Old"})

              target
              (scoped/target db "session" sid)

              entry
              {"id" "lib" "path" "/tmp" "description" "Old root" "access" "read-write"}

              roots
              #(:value (first (filter (comp #{"workspace_filesystem"} :id)
                                      (policy/settings db target))))]

          (store/db-set-scoped-setting! db
                                        "session" sid
                                        "config:workspace:filesystem" [(assoc entry
                                                                         "draft" "copy-only")])
          (expect (= [entry] (roots)))
          (expect (nil? (:config-error (policy/snapshot db sid))))
          ;; A client sends the list that it read, with one more root.
          (policy/set-setting! db
                               target
                               "workspace_filesystem"
                               "value"
                               (conj (roots) (assoc entry "id" "more")))
          (expect (= ["lib" "more"] (mapv #(get % "id") (roots))))))))

(defdescribe
  provider-thinking-defaults
  (it
    "takes the session's thinking defaults from its provider and keeps session picks"
    (with-empty-config
      (let [db
            (h/store)

            sid
            (h/store-session! db {:title "Thinking"})

            ;; Mirrors `session.model/model-of`, which also sees an unsaved choice.
            unsaved
            (atom nil)

            level
            #(get (scoped/values db sid) "reasoning_level")]

        (with-redefs [config/load-config (constantly {:default-provider "anthropic"
                                                      :providers
                                                      [{:id :openai :reasoning-effort "high"}
                                                       {:id :anthropic :reasoning-level "quick"}]})]
          (expect (= "quick" (level)) "the default provider decides")
          (store/db-set-session-model-pref! db sid "openai" "gpt-5")
          (expect (= "balanced" (level)) "a provider without a level keeps the built-in one")
          (try (scoped/set-session-model-fn! (fn [_ _]
                                               @unsaved))
               (reset! unsaved {:provider "anthropic" :model "claude"})
               (expect (= "quick" (level)) "the installed reader sees an unsaved choice")
               (finally (scoped/set-session-model-fn! #'scoped/saved-session-model)))
          (expect (= "high" (get (scoped/values db sid) "reasoning_effort")))
          (scoped/set-setting! db (scoped/target db "session" sid) "reasoning_level" "value" "deep")
          (expect (= "deep" (level)) "the session pick wins")
          (expect (= 400
                     (try (scoped/set-setting! db
                                               (scoped/target db "global" nil)
                                               "reasoning_level"
                                               "value"
                                               "deep")
                          nil
                          (catch clojure.lang.ExceptionInfo e (:status (ex-data e)))))
                  "the machine scope does not hold a thinking level"))))))

(defdescribe
  scoped-http-boundary
  (it
    "round-trips false, provenance and inheritance using the portable wire schema"
    (with-empty-config
      (let [db
            (h/store)

            sid
            (h/store-session! db {:title "HTTP"})

            target
            {"scope" "session" "target_id" (str sid)}

            id
            "http_scoped_feature"

            write!
            (fn [body]
              (#'settings-api/set-setting-handler
               {:body (java.io.StringReader. (json/write-json-str body))}))]

        (toggles/register-toggle! {:id id :label "Feature" :default true :scopes contract/scopes})
        (with-redefs [lp/db-info
                      (constantly db)

                      discovery/all-skills
                      (constantly [])]

          (let [response
                (write! (merge target {"id" id "action" "value" "value" false}))

                row
                (json/read-json (:body response))]

            (expect (= 200 (:status response)))
            (expect (document/valid? "gateway" "setting" row))
            (expect (false? (get row "enabled")))
            (expect (= "session" (get row "source")))
            (expect (true? (get row "is_override"))))
          (let [response
                (write! (merge target {"id" id "action" "inherit"}))

                row
                (json/read-json (:body response))]

            (expect (= 200 (:status response)))
            (expect (document/valid? "gateway" "setting" row))
            (expect (true? (get row "enabled")))
            (expect (= "default" (get row "source")))
            (expect (false? (get row "is_override"))))
          (expect (= 400 (:status (write! {"id" id "scope" "unknown"}))))
          (expect (= 400 (:status (write! {"id" id "scope" "session"}))))
          (expect (= 404 (:status (write! (assoc target "id" "missing_setting")))))
          (expect (= 400
                     (:status (write! (assoc target
                                        "id" "agent_name"
                                        "value" "Local")))))
          (toggles/register-toggle! {:id "http_global_feature" :label "Global" :default true})
          (expect (= 400 (:status (write! (assoc target "id" "http_global_feature")))))))))
  (it
    "marks rows a more specific scope decides for the context session and nothing else"
    (with-empty-config
      (let [db
            (h/store)

            project
            (store/db-create-project! db
                                      {:name "Context"
                                       :workspace-root (.getCanonicalPath
                                                         (java.io.File. "/tmp/context-project"))})

            sid
            (h/store-session! db {:title "In project"})

            loose
            (h/store-session! db {:title "Outside the project"})

            id
            "context_feature"

            row
            (fn [response]
              (let [body (json/read-json (:body response))]
                (or (some #(when (= id (get % "id")) %)
                          (mapcat #(get % "toggles") (get body "groups")))
                    body)))

            list!
            (fn [params]
              (row (#'settings-api/list-settings-handler {:query-params params})))]

        (toggles/register-toggle! {:id id :label "Context" :default true :scopes contract/scopes})
        (store/db-set-session-project! db sid (:id project))
        (with-redefs [lp/db-info
                      (constantly db)

                      discovery/all-skills
                      (constantly [])

                      config/load-project-tiers-raw
                      (constantly {"toggles" {id false}})]

          (let [locked (list! {"context_session_id" (str sid)})]
            (expect (document/valid? "gateway" "setting" locked))
            (expect (true? (get locked "enabled")))
            (expect (= {"scope" "project" "enabled" false} (get locked "overridden_by"))))
          (expect (= {"scope" "project" "enabled" false}
                     (get (row (#'settings-api/get-setting-handler
                                {:path-params {:id id}
                                 :query-params {"context_session_id" (str sid)}}))
                          "overridden_by")))
          (doseq [params [{} {"context_session_id" "missing-session"} {"context_session_id" " "}]]
            (expect (not (contains? (list! params) "overridden_by"))))
          (scoped/set-setting! db (scoped/target db "session" sid) id "value" true)
          (let [project-params {"scope" "project" "target_id" (str (:id project))}]
            (expect (= {"scope" "session" "enabled" true}
                       (get (list! (assoc project-params "context_session_id" (str sid)))
                            "overridden_by")))
            (expect (not (contains? (list! (assoc project-params "context_session_id" (str loose)))
                                    "overridden_by")))))))))

(defdescribe
  scoped-skill-visibility
  (it "removes disabled skills from prompt, docs and slash menus and denies saved expansions"
      (with-empty-config
        (let [db
              (h/store)

              sid
              (h/store-session! db {:title "Skills"})

              env
              {:db-info db :session-id sid}

              skill
              {:name "scoped_fixture" :description "Scoped skill" :body "Fixture body" :dir "/tmp"}

              id
              (scoped/register-resource! :skills (:name skill))]

          (with-redefs [discovery/all-skills (constantly [skill])]
            (binding [extension/*current-environment* env]
              (let [expand (:expand-fn (first (#'harness/skill-template-entries)))]
                (expect (some #(= "scoped_fixture" (:name %)) (corpus/entries)))
                (scoped/set-setting! db (scoped/target db "session" sid) id "value" false)
                (expect (empty? (discovery/skills)))
                (expect (empty? (#'harness/skill-template-entries)))
                (expect (not (some #(= "scoped_fixture" (:name %)) (corpus/entries))))
                (expect (not (re-find #"scoped_fixture" (str (#'harness/skills-prompt env)))))
                (expect (= :skill/unavailable
                           (try (expand env "task")
                                nil
                                (catch clojure.lang.ExceptionInfo e (:type (ex-data e))))))
                (scoped/set-setting! db (scoped/target db "session" sid) id "inherit" nil)
                (expect (= [skill] (discovery/skills)))))))))
  (it
    "lets a packaged skill without its own switch follow its extension"
    (with-empty-config
      (let [db
            (h/store)

            sid
            (h/store-session! db {:title "Packaged skill"})

            env
            {:db-info db :session-id sid}

            target
            (scoped/target db "session" sid)

            ext
            {:ext/name "follow-fixture" :ext/engine {:ext.engine/symbols ['fixture]}}

            skill
            {:name "follow-fixture/guide"
             :description "Packaged skill"
             :body "Fixture body"
             :dir "/tmp"
             :package {:name "follow-fixture" :version "1.0.0"}
             :settings? false}]

        (try (with-redefs [discovery/all-skills
                           (constantly [skill])

                           extension/registered-extensions
                           (constantly [ext])]

               (binding [extension/*current-environment* env]
                 (let [expand (:expand-fn (first (#'harness/skill-template-entries)))]
                   ;; A switch saved before the extension hid the skill no longer applies.
                   (scoped/set-setting! db
                                        target
                                        (scoped/register-resource! :skills (:name skill))
                                        "value"
                                        false)
                   (expect (= [skill] (discovery/skills)))
                   (scoped/set-setting! db target (scoped/engine-setting! ext) "value" "off")
                   (expect (empty? (discovery/skills)))
                   (expect (= :skill/unavailable
                              (try (expand env "task")
                                   nil
                                   (catch clojure.lang.ExceptionInfo e (:type (ex-data e))))))
                   (scoped/set-setting! db target (scoped/engine-setting! ext) "value" "on")
                   (expect (= [skill] (discovery/skills))))))
             (finally (toggles/unregister-owner! "follow-fixture")))))))

(defdescribe
  scoped-live-values
  (it "reads a resource registered after a batch snapshot from the store"
      (with-empty-config
        (let [db
              (h/store)

              sid
              (h/store-session! db {:title "Live"})

              env
              {:db-info db :session-id sid}

              live
              (scoped/live-values env)

              id
              (scoped/register-resource! :skills "late_fixture")]

          (scoped/set-setting! db (scoped/target db "session" sid) id "value" false)
          (expect (not (contains? live id)))
          (expect (false? (scoped/resource-enabled? env :skills "late_fixture" live)))
          (expect
            (false?
              (scoped/resource-enabled? env :skills "late_fixture" (scoped/live-values env)))))))
  ;; Perf pass 2026-11: one context render resolved the session settings 10 times.
  (it "resolves the session settings once inside one snapshot"
      (with-empty-config
        (let [db
              (h/store)

              sid
              (h/store-session! db {:title "Snapshot"})

              env
              {:db-info db :session-id sid}

              calls
              (atom 0)

              values
              scoped/values]

          (with-redefs [scoped/values (fn [& args]
                                        (swap! calls inc)
                                        (apply values args))]
            (util/with-memo-scope (scoped/live-values env)
                                  (scoped/live-values env)
                                  (util/with-memo-scope (scoped/live-values env))))
          (expect (= 1 @calls)))))
  ;; Perf pass 2026-11: one render resolved the session target for settings and MCP.
  (it "resolves the session target once for settings and MCP definitions in one snapshot"
      (with-empty-config
        (let [db
              (h/store)

              sid
              (h/store-session! db {:title "Target"})

              env
              {:db-info db :session-id sid}

              calls
              (atom 0)

              target
              scoped/target]

          (with-redefs [scoped/target (fn [& args]
                                        (swap! calls inc)
                                        (apply target args))]
            (binding [extension/*current-environment* env]
              (util/with-memo-scope (scoped/live-values env) (#'mcp/session-definitions sid))))
          (expect (= 1 @calls)))))
  (it "resolves no session settings unless a checked extension owns an engine setting"
      (with-empty-config
        (let [db
              (h/store)

              ;; A hook environment can name a session the store does not hold.
              env
              {:db-info db :session-id "missing-session"}

              live
              (delay (scoped/live-values env))]

          (expect (= "auto" (scoped/engine-mode env {:ext/name "infrastructure_fixture"} live)))
          (expect (not (realized? live))))))
  (it
    "titles groups in plain words and hides unloaded engines and scoped MCP rows"
    (with-empty-config
      (let [db
            (h/store)

            project
            (store/db-create-project! db {:name "Titles"})

            sid
            (h/store-session! db {:title "Titles"})

            target
            (scoped/target db "session" sid)]

        (scoped/engine-setting! {:ext/name "title-fixture"
                                 :ext/engine {:ext.engine/symbols ['fixture]}})
        (scoped/set-definition! db target ["mcp" "servers"] "title_fixture" {"command" "true"})
        (with-redefs [lp/db-info
                      (constantly db)

                      discovery/all-skills
                      (constantly [])]

          (let [catalog
                #(-> (#'settings-api/list-settings-handler {:query-params %})
                     :body
                     json/read-json
                     (get "groups"))

                groups
                (catalog {"scope" "session" "target_id" (str sid)})

                titles
                (into {} (map (juxt #(get % "id") #(get % "title"))) groups)

                general-ids
                (fn [groups]
                  (set (map #(get % "id")
                            (get (first (filter #(= "general" (get % "id")) groups)) "toggles"))))]

            (expect (not (contains? titles "engines")))
            ;; User report: response rows stood in their own Response section, apart from
            ;; General, and the footer controls (Fast mode) showed again in session settings.
            (expect (not (contains? titles "providers")))
            (expect (contains? (general-ids groups) "provider_fallback"))
            (expect (not (contains? (general-ids groups) "verbosity")))
            ;; A project can still set the default that the footer starts each session with.
            (expect (contains? (general-ids (catalog {"scope" "project"
                                                      "target_id" (str (:id project))}))
                               "verbosity"))
            ;; Voice rows stand in General.
            (expect (= "General" (get titles "general")))
            (expect (not (contains? titles "voice")))
            (expect (not (contains? titles "mcp"))))))))
  (it
    "puts an extension's engine choice, settings and switchable skills in its own section"
    (with-empty-config
      (let [db
            (h/store)

            ext
            {:ext/name "section-fixture"
             :ext/engine {:ext.engine/symbols ['fixture]}
             :ext/toggles [{:id "section_fixture_flag"}]
             :ext/skills [{:name "section-fixture/guide"}
                          {:name "section-fixture/browser" :settings? false}]}]

        (toggles/register-toggle! {:id "section_fixture_flag"
                                   :label "Flag"
                                   :default true
                                   :owner "section-fixture"
                                   :scopes contract/scopes})
        (try (with-redefs [lp/db-info
                           (constantly db)

                           extension/registered-extensions
                           (constantly [ext])]

               (let [engine
                     (scoped/engine-setting! ext)

                     groups
                     (-> (#'settings-api/list-settings-handler {:query-params {}})
                         :body
                         json/read-json
                         (get "groups"))

                     section
                     (last groups)]

                 (expect (= "extension:section-fixture" (get section "id")))
                 (expect (= "section-fixture" (get section "title")))
                 (expect (= [engine "section_fixture_flag"
                             (scoped/resource-id :skills "section-fixture/guide")]
                            (mapv #(get % "id") (get section "toggles"))))
                 (expect (nil? (toggles/toggle-spec
                                 (scoped/resource-id :skills "section-fixture/browser"))))
                 (expect (not-any? #(#{"engines" "skills"} (get % "id")) groups))))
             (finally (toggles/unregister-owner! "section-fixture"))))))
  (it
    "lists a project extension's settings only in that project"
    ;; #302: project extension settings never reached a settings catalog.
    (with-empty-config
      (let [db
            (h/store)

            root
            (workspace/normalize-root "target/project-settings-catalog")

            project
            (store/db-create-project! db {:name "Project settings" :workspace-root root})

            sid
            (h/store-session! db {:title "In project"})

            rows
            (fn [params]
              (into {}
                    (for [group
                          (-> (#'settings-api/list-settings-handler {:query-params params})
                              :body
                              json/read-json
                              (get "groups"))

                          row
                          (get group "toggles")]

                      [(get row "id") (assoc row "group" (get group "id"))])))]

        (store/db-set-session-project! db sid (:id project))
        (try (extension/set-project-extensions! root
                                                [{:ext/name "project-settings-fixture"
                                                  :ext/description "Project settings fixture"
                                                  :ext/toggles [{:id "project_settings_flag"
                                                                 :label "Flag"
                                                                 :default false
                                                                 :scopes ["global" "project"
                                                                          "session"]}]}])
             (with-redefs [lp/db-info
                           (constantly db)

                           discovery/all-skills
                           (constantly [])]

               (let [row (get (rows {"scope" "project" "target_id" (str (:id project))})
                              "project_settings_flag")]
                 (expect (= "extension:project-settings-fixture" (get row "group")))
                 (expect (= ["project" "session"] (get row "scopes"))))
               (expect (not (contains? (rows {}) "project_settings_flag")))
               (scoped/set-setting! db
                                    (scoped/target db "session" sid)
                                    "project_settings_flag"
                                    "toggle"
                                    nil)
               (expect (true? (get-in (rows {"scope" "session" "target_id" (str sid)})
                                      ["project_settings_flag" "enabled"])))
               (expect (= 404
                          (try (scoped/set-setting! db
                                                    (scoped/target db "global" nil)
                                                    "project_settings_flag"
                                                    "toggle"
                                                    nil)
                               nil
                               (catch clojure.lang.ExceptionInfo e (:status (ex-data e)))))))
             (finally (extension/set-project-extensions! root []))))))
  (it
    "shows each extension's origin and load failure"
    ;; #302: a failed extension lost its controls without a word.
    (with-empty-config
      (let [db
            (h/store)

            home
            (System/getProperty "user.home")

            body
            (fn []
              (-> (#'settings-api/list-settings-handler {:query-params {}})
                  :body
                  json/read-json))

            sections
            (fn [catalog]
              (into {} (map (juxt #(get % "id") identity)) (get catalog "groups")))]

        (toggles/register-toggle! {:id "state_fixture_flag"
                                   :label "Flag"
                                   :default true
                                   :owner "state-fixture"
                                   :scopes contract/scopes})
        (try
          (with-redefs [lp/db-info
                        (constantly db)

                        discovery/all-skills
                        (constantly [])

                        extension/registered-extensions
                        (constantly [{:ext/name "state-fixture"
                                      :ext/toggles [{:id "state_fixture_flag"}]}])

                        python-extensions/loaded-python-extensions
                        (constantly {(str home "/.vis/extensions/state.py")
                                     {:ext-name "state-fixture" :project-root nil}})

                        python-extensions/load-failures
                        (constantly [{:file (str home "/.vis/extensions/state.py")
                                      :extension "state-fixture"
                                      :stale? true
                                      :error "Fixture reload failure"}
                                     {:file (str home "/.vis/extensions/broken.py")
                                      :stale? false
                                      :error "Fixture syntax error"}])]

            (let [catalog
                  (body)

                  groups
                  (sections catalog)]

              (expect (document/valid-json? "gateway" "settings" catalog))
              (expect (= {"name" "state-fixture"
                          "origin" "global"
                          "path" "~/.vis/extensions/state.py"
                          "status" "stale"
                          "error" "Fixture reload failure"}
                         (get-in groups ["extension:state-fixture" "extension"])))
              (expect (= ["state_fixture_flag"]
                         (mapv #(get % "id")
                               (get-in groups ["extension:state-fixture" "toggles"]))))
              (expect (= {"title" "broken.py"
                          "extension" {"name" "broken.py"
                                       "origin" "global"
                                       "path" "~/.vis/extensions/broken.py"
                                       "status" "failed"
                                       "error" "Fixture syntax error"}
                          "toggles" []}
                         (dissoc (get groups "extension:broken.py") "id")))))
          (finally (toggles/unregister-owner! "state-fixture"))))))
  (it "lists a secret row that the gateway contract accepts"
      ;; Regression: a secret row sent "inherited_value": null, and the settings schema refused
      ;; the whole catalog once an installed extension (vis-graphify) had a secret toggle.
      (with-empty-config
        (let [db
              (h/store)

              id
              "catalog_secret"]

          (toggles/register-toggle! {:id id :label "Token" :type :string :default "" :secret? true})
          (try (with-redefs [lp/db-info
                             (constantly db)

                             discovery/all-skills
                             (constantly [])]

                 (let [catalog
                       (-> (#'settings-api/list-settings-handler {:query-params {}})
                           :body
                           json/read-json)

                       row
                       (first (filter #(= id (get % "id"))
                                      (mapcat #(get % "toggles") (get catalog "groups"))))]

                   (expect (= "secret" (get row "editor")))
                   (expect (not (contains? row "inherited_value")))
                   (expect (document/valid-json? "gateway" "settings" catalog))))
               (finally (toggles/unregister-toggle! id))))))
  (it
    "reloads extension code only on request, where the target runs"
    (with-empty-config
      (let [db
            (h/store)

            root
            (workspace/normalize-root "target/project-extension-reload")

            project
            (store/db-create-project! db {:name "Extension reload" :workspace-root root})

            calls
            (atom [])

            reload
            (fn [body]
              (let [response (#'settings-api/reload-extensions-handler
                              {:body (io/input-stream (.getBytes ^String (json/write-json-str body)
                                                                 "UTF-8"))})]
                [(:status response) (json/read-json (:body response))]))]

        (with-redefs [lp/db-info
                      (constantly db)

                      discovery/all-skills
                      (constantly [])

                      python-extensions/reload-python-extensions!
                      (fn [opts]
                        (swap! calls conj [workspace/*workspace-root* opts])
                        {:loaded 2
                         :failed 1
                         :changed? true
                         :scopes [{:scope :global
                                   :dirs ["/home/user/.vis/extensions"]
                                   :loaded 2
                                   :failed 1
                                   :extensions ["memo" "spel"]}]})

                      ;; Issue #393: the response names the event that every client gets.
                      package-catalog/complete-reload!
                      (constantly "reload-1")]

          ;; Issue #348: the response names each scanned scope and its directory.
          (expect (= [200
                      {"loaded" 2
                       "failed" 1
                       "scopes" [{"scope" "global"
                                  "dirs" ["/home/user/.vis/extensions"]
                                  "loaded" 2
                                  "failed" 1
                                  "extensions" ["memo" "spel"]}]
                       "reload_id" "reload-1"}]
                     (reload {"scope" "project" "target_id" (str (:id project))})))
          (expect (= 200 (first (reload {"scope" "global"}))))
          (expect (= 400 (first (reload {"scope" "project"}))))
          (#'settings-api/list-settings-handler {:query-params {}})
          (expect (= [[root nil] [nil {:global-only? true}]] @calls)))))))

;; #308: a custom sound preset is an object setting. state.yml once refused any
;; setting value that was not a scalar, so the saved preset was lost on the next read.
(defdescribe
  object-setting-storage-test
  (it
    "saves a sound preset in state.yml, reads it back and refuses a missing file"
    (let [dir
          (.toFile (java.nio.file.Files/createTempDirectory
                     "vis-object-setting"
                     (make-array java.nio.file.attribute.FileAttribute 0)))

          own
          (doto (io/file dir "own.wav") (spit "RIFF"))

          value
          {"active" "Mine"
           "custom" [{"name" "Mine" "slots" {"finish" (.getPath own) "input" "glass" "error" ""}}]}]

      (try
        (with-redefs [config/config-dir
                      (constantly (.getCanonicalPath dir))

                      config/state-path
                      (constantly (str (io/file dir "state.yml")))

                      config/load-global-yaml-config-raw
                      (constantly {})]

          (let [db
                (h/store)

                target
                (scoped/target db "global" nil)]

            (scoped/set-setting! db target "sound_presets" "value" value)
            (config/invalidate-config-cache!)
            (expect (= value (get-in (config/load-global-config-raw) ["toggles" "sound_presets"])))
            (expect (= value
                       (:value (first (filter #(= "sound_presets" (:id %))
                                              (scoped/settings db target))))))
            (let [missing
                  (assoc-in value ["custom" 0 "slots" "finish"] (str (io/file dir "gone.wav")))

                  refused
                  (try (scoped/set-setting! db target "sound_presets" "value" missing)
                       nil
                       (catch clojure.lang.ExceptionInfo e (ex-data e)))]

              (expect (= 400 (:status refused))))
            (config/invalidate-config-cache!)
            (expect (= value (get-in (config/load-global-config-raw) ["toggles" "sound_presets"])))
            (scoped/set-setting! db target "sound_presets" "inherit" nil)))
        (finally (config/invalidate-config-cache!)
                 (toggles/reset-to-default! "sound_presets")
                 (doseq [file (reverse (file-seq dir))]
                   (io/delete-file file true)))))))

(defdescribe
  external-project-settings
  ;; #477: a setting whose value another tool saves. Vis kept a second value, and the two
  ;; could disagree. The external storage is now the project value for every reader.
  (it
    "gives Settings and the session snapshot the value in external storage"
    (with-empty-config
      (let [db
            (h/store)

            root
            (.getCanonicalPath (java.io.File. "/tmp/external-project"))

            project
            (store/db-create-project! db {:name "External" :workspace-root root})

            group
            (store/db-create-session-group! db (:id project) {:name "Work"})

            sid
            (h/store-session! db {:title "A"})

            id
            "external_project_test"

            saved
            (atom {})

            target
            (scoped/target db "project" (str (:id project)))

            row
            #(first (filter (fn [r]
                              (= id (:id r)))
                            (scoped/settings db %)))]

        (store/db-set-session-group! db sid (:id group))
        (toggles/register-toggle!
          {:id id
           :label "External"
           :default false
           :scopes ["project"]
           :read-fn #(get @saved %)
           :write-fn (fn [root value]
                       (if (nil? value) (swap! saved dissoc root) (swap! saved assoc root value)))})
        (try (expect (= [false "default" false] ((juxt :value :source :is-override) (row target))))
             ;; The tool changes its own file.
             (swap! saved assoc root true)
             (expect (= [true "project" true true]
                        ((juxt :value :source :is-override :own-value) (row target))))
             (expect (true? (get (scoped/values db sid) id)))
             ;; Another project has its own storage.
             (expect (false? (:value (row {:scope "project" :target-id "x" :root "/tmp/other"}))))
             (with-redefs [config/update-project-config! (fn [_]
                                                           (throw (ex-info "Unexpected Vis write"
                                                                           {})))]
               (expect (false? (:value (scoped/set-setting! db target id "value" false))))
               (expect (= {root false} @saved))
               (expect (false? (get (scoped/values db sid) id)))
               (expect (false? (:is-override (scoped/set-setting! db target id "inherit" nil))))
               (expect (= {} @saved)))
             ;; A Vis file gives this key no second value.
             (with-redefs [config/load-project-tiers-raw (constantly {"toggles" {id true}})]
               (expect (= [false "default"] ((juxt :value :source) (row target)))))
             ;; A caller that holds a memo scope gets the row of the new value.
             (expect (true? (:value (util/with-memo-scope
                                      (scoped/set-setting! db target id "value" true)))))
             (finally (toggles/unregister-toggle! id))))))
  (it "calls no storage for an engine check, a project without a directory or a global-only session"
      ;; Each tool call checks the engine of its extension. That check called `read` of
      ;; each extension, and waited while one of them ran.
      (with-empty-config
        (let [db
              (h/store)

              project
              (store/db-create-project! db {:name "Engine" :workspace-root "/tmp/external-engine"})

              group
              (store/db-create-session-group! db (:id project) {:name "Work"})

              sid
              (h/store-session! db {:title "A"})

              id
              "external_engine_test"

              reads
              (atom [])]

          (store/db-set-session-group! db sid (:id group))
          (toggles/register-toggle! {:id id
                                     :label "External"
                                     :default false
                                     :scopes ["project"]
                                     :read-fn #(do (swap! reads conj %) nil)
                                     :write-fn (fn [_ _])})
          (try (scoped/values db sid)
               (expect (= 1 (count @reads)))
               (scoped/live-values {:db-info db :session-id sid})
               (scoped/settings db {:scope "project" :target-id "none" :root nil})
               ;; A session that reads only the global tier gets no project value.
               (binding [sources/*config-sources* #{"global"}]
                 (scoped/settings db (scoped/target db "project" (str (:id project)))))
               (expect (= 1 (count @reads)))
               (finally (toggles/unregister-toggle! id))))))
  (it
    "keeps the other settings and the saved value when the storage fails"
    (with-empty-config
      (let [id
            "external_failure_test"

            target
            {:scope "project" :target-id "external" :root "/tmp/external"}

            fail
            (fn [& _]
              (throw (ex-info "Tool file is locked" {})))]

        (toggles/register-toggle! {:id id
                                   :label "External"
                                   :default false
                                   :scopes ["project"]
                                   :read-fn fail
                                   :write-fn fail})
        (try (expect (false? (:value (first (filter #(= id (:id %))
                                                    (scoped/settings nil target))))))
             (expect (= [409 :setting-not-saved "External was not saved: Tool file is locked"]
                        (try (scoped/set-setting! nil target id "value" true)
                             (catch clojure.lang.ExceptionInfo e
                               [(:status (ex-data e)) (:type (ex-data e)) (ex-message e)]))))
             ;; A cancelled reader stays cancelled: the default is not its answer.
             (toggles/register-toggle! {:id id
                                        :label "External"
                                        :default false
                                        :scopes ["project"]
                                        :read-fn
                                        (fn [_]
                                          (throw (ex-info "Cancelled" {} (InterruptedException.))))
                                        :write-fn fail})
             (expect (= "Cancelled"
                        (try (scoped/settings nil target)
                             (catch clojure.lang.ExceptionInfo e (ex-message e)))))
             (finally (toggles/unregister-toggle! id))))))
  (it
    "sends a batch edit to the external storage and reports a failed write on its row"
    ;; The batch route saved the value in the Vis overlay, and the tool kept its old choice.
    (with-empty-config
      (let [db
            (h/store)

            dir
            (.toFile (java.nio.file.Files/createTempDirectory
                       "external-batch"
                       (make-array java.nio.file.attribute.FileAttribute 0)))

            root
            (.getCanonicalPath dir)

            project
            (store/db-create-project! db {:name "Batch" :workspace-root root})

            target
            (scoped/target db "project" (str (:id project)))

            saved
            (atom {})

            locked?
            (atom false)

            locked-reads
            (atom 0)

            update!
            config/update-project-config!

            apply!
            #(:change-errors (settings-edit/apply! db target (settings-edit/revision db target) %))

            declare!
            (fn [id label write-fn]
              (toggles/register-toggle! {:id id
                                         :label label
                                         :default false
                                         :scopes ["project"]
                                         :read-fn #(do (when @locked? (swap! locked-reads inc))
                                                       (get @saved %))
                                         :write-fn write-fn}))]

        (declare! "external_batch_test"
                  "External"
                  (fn [root value]
                    (if (nil? value) (swap! saved dissoc root) (swap! saved assoc root value))))
        (declare! "external_batch_locked"
                  "Locked"
                  (fn [_ _]
                    (throw (ex-info "Tool file is locked" {}))))
        (try
          (with-redefs [config/update-project-config!
                        (fn [f]
                          (update!
                            #(try (reset! locked? true) (f %) (finally (reset! locked? false)))))]
            (expect (= {} (apply! [{"id" "external_batch_test" "action" "value" "value" true}]))))
          ;; The store lock does not wait for an extension that waits for the store.
          (expect (zero? @locked-reads))
          (expect (= {root true} @saved))
          (expect (not (.exists (io/file root ".vis/config.yml"))))
          (expect (= {"external_batch_locked" "Locked was not saved: Tool file is locked"}
                     (apply! [{"id" "external_batch_locked" "action" "value" "value" true}
                              {"id" "external_batch_test" "action" "inherit"}])))
          (expect (= {} @saved))
          (finally (toggles/unregister-toggle! "external_batch_test")
                   (toggles/unregister-toggle! "external_batch_locked")
                   (doseq [file (reverse (file-seq dir))]
                     (io/delete-file file true))))))))
