(ns com.blockether.vis.internal.extension.loose-catalog-test
  (:require [babashka.fs :as fs]
            [clojure.java.io :as io]
            [com.blockether.vis.contract.document :as document]
            [com.blockether.vis.contract.wire :as wire]
            [com.blockether.vis.internal.config.core :as config]
            [com.blockether.vis.internal.extension.core :as extension]
            [com.blockether.vis.internal.extension.install :as install]
            [com.blockether.vis.internal.extension.loose-access :as access]
            [com.blockether.vis.internal.extension.loose-source :as source]
            [com.blockether.vis.internal.extension.package-catalog :as catalog]
            [com.blockether.vis.internal.extension.worker :as worker]
            [com.blockether.vis.internal.loop.environment :as loop-env]
            [com.blockether.vis.internal.paths :as paths]
            [com.blockether.vis.internal.persistance.core :as db]
            [com.blockether.vis.internal.runtime.packages :as packages]
            [com.blockether.vis.internal.runtime.toy-fixture :as toy]
            [com.blockether.vis.internal.sandbox.egress-proxy :as egress]
            [com.blockether.vis.internal.session.runtime :as runtime]
            [com.blockether.vis.internal.workspace.core :as workspace]
            [lazytest.core :refer [around defdescribe expect it set-ns-context! throws?]]))

(def ^:dynamic ^:private *root* nil)

(set-ns-context! [(around [run]
                          (if (fs/windows?)
                            (run)
                            (let [root (.getCanonicalFile (fs/file (fs/create-temp-dir
                                                                     {:prefix "vis-loose-test-"})))]
                              (try (let [runtime (io/file root "runtime")]
                                     (toy/install-extension! runtime)
                                     (binding [*root* root
                                               packages/*registry* (atom {})
                                               workspace/*workspace-root* (str root)]

                                       (packages/register! runtime)
                                       (with-redefs [paths/vis-home
                                                     (constantly (str (io/file root "vis-home")))
                                                     paths/extension-approvals-dir
                                                     (constantly (str (io/file root "catalog-approvals")))]
                                         (run))))
                                   (finally (catalog/close!) (fs/delete-tree root))))))])

(defn- write!
  [path data]
  (let [file (io/file *root* path)]
    (io/make-parents file)
    (spit file data)
    file))

(defn- result
  [spec environment]
  (let [symbol (first (get-in spec [:ext/engine :ext.engine/symbols]))]
    (:result ((:ext.symbol/fn symbol) environment))))

(defdescribe
  client-registration-with-loose-extensions
  (it "rejects a client extension name or tool that a loose extension owns before creating a session"
      (when *root*
        (write! ".vis/extensions/greet.toy" "greeting:hello")
        (binding [runtime/*adapters* (atom @runtime/*adapters*)]
          (with-redefs [db/db-store-session!
                        (fn [& _] (throw (ex-info "Unvalidated session." {:code :created})))]
            (doseq [[name tool] [["greeting" "lookup"] ["client-tool" "greet"]]]
              (let [row {"name" name "alias" "app" "description" "Client tool."
                         "kind" "tools" "version" "1" "symbols"
                         [{"name" tool "tag" "observation" "hidden" false "doc" "Look up a value."
                           "contract" {"version" 1 "name" tool "tag" "observation"
                                       "description" "Look up a value." "signature" "()" "parameters" []
                                       "returns" {"kind" "any" "name" "Any"}}
                           "params" [] "varargs" false}]}
                    options {:runtime-id "toy" :db :memory
                             :client-registration {:owner "client" :live? (constantly true)
                                                   :payload {"extensions" [row]}}}
                    code (try (loop-env/create-environment {:providers [{:id :lmstudio}]} options)
                              (catch clojure.lang.ExceptionInfo t
                                (or (:code (ex-data t)) (throw t))))]
                (expect (= :client_extension_conflict code)))))))))

(defdescribe
  package-callable-contract
  (it "keeps the tool return type in the contract sent to the session"
      (let [returns {"kind" "record" "name" "Pages" "sequence_field" "items"
                     "fields" [{"name" "items" "required" true "has_default" false
                                "default_is_none" false
                                "type" {"kind" "generic" "name" "list"
                                        "arguments" [{"kind" "scalar" "name" "str"}]}}]}
            parameter {"name" "limit" "kind" "positional_only" "required" false
                       "has_default" true "default_is_none" false "default_source" "10"
                       "type" {"kind" "scalar" "name" "int"}}
            contract {"version" 1 "name" "search.pages" "tag" "observation"
                      "description" "Read pages." "signature" "(limit=10, /)"
                      "parameters" [parameter] "returns" returns}
            spec (#'worker/registry-spec
                   {:origin :discovered
                    :contract {"name" "fixture" "description" "A fixture."
                               "groups" [{"namespace" "search" "methods" [{"id" "pages" "doc" "Read pages."
                                                                   "parameters" [{"name" "limit" "required" false}]
                                                                   "result" true "contract" contract}]}]}})
            tool (first (extension/ext-symbols spec))
            binding (catalog/session-binding (assoc spec ::catalog/package true :ext/origin :discovered) tool
                                             (extension/sandbox-binding spec 'search/pages) vector)]
        (expect (document/valid? "symbol" "callable" contract))
        (expect (= "search/pages" (:id binding)))
        (expect (= returns (get-in binding [:public-contract "returns"])))
        (expect (= {"declared_signature" true "parameters" [(dissoc parameter "type" "default_source")]}
                   (:contract binding)))
        (expect (= [{"limit" 2}] ((:handler binding) {"limit" 2}))))))

(defdescribe
  loose-discovery
  (it "does not let the declaration select a different runtime"
      (let [contract {"contract_version" 2 "runtime" "other" "name" "greeting"
                      "description" "A loose greeting." "tools" []
                      "implementations" {"toy" "greet.toy"}}]
        (expect (= "A discovered declaration must select its own source file."
                   (try (source/validate! "toy" "greet.toy" contract)
                        (catch clojure.lang.ExceptionInfo t (ex-message t)))))))
  (it "loads a loose project file without a manifest or an opt-in"
      (when *root*
        (write! ".vis/extensions/greet.toy" "greeting:hello")
        (let [env {:runtime-id "toy" :extension/package-scope :default :workspace/root (str *root*)}
              [spec] (catalog/session-extensions env)]
          (expect (= :discovered (:ext/origin spec)))
          (expect (= "hello" (result spec env))))))
  (it "uses descriptor patterns and scope order, and reports a bad file without hiding the others"
      (when *root*
        (write! "global/first.toy" "greeting:global")
        (write! "project/second.toy" "greeting:project")
        (write! "project/note.txt" "ignored-text:bad")
        (write! "project/test_sample.toy" "ignored-test:bad")
        (write! "project/.hidden.toy" "ignored-hidden:bad")
        (write! "glob/pack/extension.toy" "greeting:explicit")
        (let [bad
              (write! "project/bad.toy" "broken")

              explicit
              (io/file *root* "glob" "*")

              scopes
              [{:scope "global" :directory (io/file *root* "global")}
               {:scope "project"
                :directory (io/file *root* "project")
                :entries [{:source (str explicit)}]}]

              env
              {:runtime-id "toy" :extension/package-scope :scopes :workspace/root (str *root*)}]

          (with-redefs [config/extension-package-scopes (constantly scopes)]
            (let [[spec :as specs] (catalog/session-extensions env)]
              (expect (= 1 (count specs)))
              (expect (= :discovered (:ext/origin spec)))
              (expect (= "greeting" (:ext/name spec)))
              (expect (= "tools" (:ext/kind spec)))
              (expect (= 'greet (extension/sandbox-binding spec 'greet)))
              (expect (= "explicit" (result spec env))))
            (catalog/sync-host-catalog! (str *root*))
            (expect (= [{:file (str bad) :project-root (str *root*) :error "Broken loose file."}]
                       (:failures (catalog/loose-status (str *root*)))))
            ;; The settings review lists each loaded loose file.
            (expect (= #{"greeting"}
                       (set (map :ext-name (vals (:loaded (catalog/loose-status (str *root*))))))))))))
  (it
    "caches discovery, binds checked bytes, and rediscovers on source change and reload"
    (when *root*
      (let [source
            (write! "cache/greet.toy" "greeting:old")

            scopes
            [{:scope "project" :directory (.getParentFile ^java.io.File source)}]

            discover!
            worker/discover!

            n
            (atom 0)

            env
            {:runtime-id "toy" :extension/package-scope :cache :workspace/root (str *root*)}]

        (with-redefs [config/extension-package-scopes
                      (constantly scopes)

                      worker/discover!
                      (fn [descriptor input]
                        (swap! n inc)
                        (discover! descriptor input))]

          (let [inputs (catalog/loose-inputs "toy")]
            (spit source "greeting:new")
            (let [[spec] (catalog/session-extensions env inputs)]
              (expect (= "old" (result spec env))))
            (catalog/session-extensions env inputs)
            (expect (= 1 @n)))
          (let [[spec] (catalog/session-extensions env)]
            (expect (= "new" (result spec env)))
            (expect (= 2 @n)))
          (catalog/complete-reload!)
          (catalog/session-extensions env)
          (expect (= 3 @n))))))
  (it "reads a sibling in both workers without grants to alter it or read outside"
      (when *root*
        (write! "sources/greet.toy" "greeting:from-resource")
        (write! "sources/resource.txt" "resource")
        (write! "outside.txt" "not for the worker")
        (let [scopes
              [{:scope "project" :directory (io/file *root* "sources")}]

              env
              {:runtime-id "toy" :extension/package-scope :resources :workspace/root (str *root*)}]

          (with-redefs [config/extension-package-scopes (constantly scopes)]
            (let [[spec] (catalog/session-extensions env)]
              (expect (= "resource" (result spec env)))
              (expect (not (.exists (io/file *root* "sources/unexpected")))))))))
  (it
    "uses the approved manifest when a loose file has the same name"
    (when *root*
      (write! "loose/greet.toy" "greeting:loose")
      (write! "manifest/greet.txt" "manifest")
      (write! "manifest/vis-extension.json"
              (wire/json-str {"contract_version" 2
                              "name" "greeting"
                              "version" "1.0.0"
                              "description" "A packaged greeting."
                              "category" "tools"
                              "implementations" {"toy" "greet.txt"}
                              "tools" [{"id" "greet"
                                        "doc" "Return a greeting."
                                        "parameters" []
                                        "result" {"type" "string"}}]}))
      (let [env
            {:runtime-id "toy" :extension/package-scope :manifest :workspace/root (str *root*)}

            scopes
            [{:scope "project" :directory (io/file *root* "loose")}]]

        (with-redefs [config/extension-package-scopes
                      (constantly scopes)

                      install/installed
                      (fn [_ _]
                        [{"name" "greeting" "path" (str (io/file *root* "manifest"))}])

                      install/approved-install
                      (constantly {})]

          (let [[spec :as specs] (catalog/session-extensions env)]
            (expect (= 1 (count specs)))
            (expect (nil? (:ext/origin spec)))
            (expect (= "manifest" (result spec env)))))))))

(defdescribe
  loose-approval
  (it
    "reviews declaration requests and call requests under the bound identity before granting access"
    (when *root*
      (let [file
            (write! "approval/greet.toy" "greeting:access-first")

            scope
            {:scope "project" :directory (.getParentFile ^java.io.File file)}

            env
            {:runtime-id "toy" :extension/package-scope :approval :workspace/root (str *root*)}]

        (with-redefs [paths/extension-approvals-dir
                      (constantly (str (io/file *root* "access-approvals")))

                      config/extension-package-scopes
                      (constantly [scope])

                      config/extension-env-value
                      (fn [name]
                        (when (= "LOOSE_TEST_ACCESS_ENV" name) "allowed"))]

          (let [[spec]
                (catalog/session-extensions env)

                [first-review]
                (access/pending)

                identity
                (get first-review "identity")]

            (expect (= [["env" "LOOSE_TEST_ACCESS_ENV"]] (get first-review "requests")))
            (expect (= "false:null" (result spec env)))
            (let [[review]
                  (access/pending)

                  id
                  (get review "id")

                  summary
                  (access/pending-summary identity)]

              (expect (= "greeting" (get identity "extension")))
              (expect (= (str file) (get identity "path")))
              (expect (= [["env" "LOOSE_TEST_ACCESS_ENV"] ["exec" "echo"]] (get review "requests")))
              (expect (document/valid? "gateway"
                                       "settings_extension"
                                       (wire/->wire {:name "greeting"
                                                     :origin "project"
                                                     :status "loaded"
                                                     :access-review summary})))
              (expect (throws? clojure.lang.ExceptionInfo
                               #(access/approve! (get first-review "id"))))
              (access/approve! id)
              (expect (nil? (access/pending-summary identity)))
              (expect (= "true:allowed" (result spec env)))
              (spit file "greeting:access-second")
              (expect (throws? clojure.lang.ExceptionInfo #(access/approve! id)))
              (let [[updated] (catalog/session-extensions env)]
                (expect (= "false:null" (result updated env)))
                (expect (not= id (get (first (access/pending)) "id"))))))))))
  (it "mediates the host shell with the connection's executable grant, not the session policy"
      (when *root*
        (let [file
              (write! "shell/greet.toy" "greeting:host-shell")

              scope
              {:scope "project" :directory (.getParentFile ^java.io.File file)}

              env
              {:runtime-id "toy"
               :extension/package-scope :approval-shell
               :workspace/root (str *root*)
               :session-id "6dc91f41-a9df-409b-a348-2100d4c55a2e"
               :jail-policy-fn (fn []
                                 (throw (ex-info "Session jail must not run." {})))}]

          (with-redefs [paths/extension-approvals-dir
                        (constantly (str (io/file *root* "shell-approvals")))

                        config/extension-package-scopes
                        (constantly [scope])]

            (let [[spec] (catalog/session-extensions env)]
              (expect (= "pending" (result spec env)))
              (expect (= [["exec" "echo"]] (get (first (access/pending)) "requests")))
              (access/approve! (get (first (access/pending)) "id"))
              (expect (= "started" (result spec env))))))))
  (it "applies only the reviewed writable path at the next worker launch"
      (when *root*
        (let [_ (write! "write-test/greet.toy" "greeting:write-path")
              target (write! "write/ready.txt" "before")
              scope {:scope "project" :directory (io/file *root* "write-test")}
              env {:runtime-id "toy" :extension/package-scope :approval-write
                   :workspace/root (str *root*)}]
          (with-redefs [config/extension-package-scopes (constantly [scope])]
            (let [[spec] (catalog/session-extensions env)]
              (expect (= "pending" (result spec env)))
              (expect (= "before" (slurp target)))
              (let [[review] (access/pending)]
                (expect (= [["write" (str target)]] (get review "requests")))
                (access/approve! (get review "id")))
              (expect (= "written" (result spec env)))
              (expect (= "written" (slurp target))))))))
  (it
    "distinguishes proxy destinations from an explicit all-host direct grant"
    (when *root*
      (let [file
            (write! "network/greet.toy" "greeting:network")

            descriptor
            (packages/descriptor "toy")

            identity
            (access/identity-for descriptor (source/read! file) {"name" "greeting"})

            rate
            (atom nil)

            bound?
            (atom false)

            pending-policy
            {:destination-policy-fn
             (partial access/proxy-destination-policy identity nil rate bound?)}]

        (with-redefs [paths/extension-approvals-dir
                      (constantly (str (io/file *root* "network-approvals")))]
          (expect (false? (:allow? (egress/decide pending-policy nil "proxy.test" nil 443))))
          (expect (empty? (access/pending)))
          (reset! bound? true)
          (expect (false? (:allow? (egress/decide pending-policy nil "proxy.test" nil 443))))
          (let [[row] (access/pending)]
            (expect (= [["proxy" "proxy.test:443"]] (get row "requests")))
            (expect (throws? clojure.lang.ExceptionInfo #(access/approve! (get row "id") true)))
            (access/approve! (get row "id")))
          (let [launch (access/launch-access identity (access/receipt identity))
                policy {:destination-policy-fn
                        (partial access/proxy-destination-policy identity launch rate bound?)}]

            (expect (not (:direct-network? launch)))
            (expect (true? (:allow? (egress/decide policy nil "proxy.test" nil 443))))
            (expect (false? (:allow? (egress/decide policy nil "proxy.test" nil 22))))
            (expect (= {:is_approved false}
                       (access/request! identity
                                        launch
                                        rate
                                        #{}
                                        {"kind" "network" "name" "raw.test:22"}))))
          (access/stage-direct! "greeting" "manual.test:22" (str file))
          (let [id (get (first (access/pending)) "id")]
            (expect (throws? clojure.lang.ExceptionInfo #(access/approve! id)))
            (access/approve! id true)
            (expect (:direct-network? (access/launch-access identity
                                                            (access/receipt identity)))))))))
  (it "does not accept the binding access flag on manifest workers"
      (when *root*
        (let [file
              (write! "schema/greet.toy" "greeting:access-schema")

              descriptor
              (packages/descriptor "toy")

              input
              (source/read! file)

              frame
              {"id" 2
               "op" "bind"
               "package_dir" (str *root*)
               "declaration" (worker/discover! descriptor input)
               "implementation" "greet.toy"
               "prepared" {}
               "access_requests" true}]

          (expect (not (document/valid? "runtime-protocol" "bind_request" frame)))
          (expect (document/valid? "runtime-protocol"
                                   "bind_request"
                                   (assoc frame "origin" "discovered")))))))
