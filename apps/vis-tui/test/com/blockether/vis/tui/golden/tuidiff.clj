(ns com.blockether.vis.tui.golden.tuidiff
  "Start an isolated real gateway with a finished turn for the PTY scenarios."
  (:require [charred.api :as json]
            [clojure.java.io :as io]
            [com.blockether.vis.contract.activity :as activity]
            [com.blockether.vis.internal.extension.core :as extension]
            [com.blockether.vis.internal.gateway.server :as gateway]
            [com.blockether.vis.internal.loop :as loop]
            [com.blockether.vis.internal.loop.router :as loop-router]
            [com.blockether.vis.internal.persistance.sqlite.core :as db]
            [com.blockether.vis.internal.provider.service :as providers]
            [com.blockether.vis.internal.session.runtime :as runtime]))

(def ^:private audit-session-id "0d3140a1-36fd-4e2f-a014-d0264ca9e0aa")

(def ^:private scratch-session-id "c55b6250-1526-4b99-88a5-45eb99d89f51")

(defn- seed!
  [root]
  (let [store
        (loop/db-info)

        workspace
        (db/db-workspace-insert! store {:repo-id "tuidiff-fixture" :root root :state :active})

        project
        (db/db-create-project! store {:name "Sample project" :workspace-root root})

        sid
        (str (db/db-store-session! store
                                   {:channel :tui
                                    :workspace-id (:id workspace)
                                    :title "Audit the sample"
                                    :runtime-id "python"
                                    :session-id audit-session-id}))

        tid
        (db/db-store-session-turn! store
                                   {:parent-session-id sid :user-request "Show the sample result."})

        fixture
        (json/read-json (slurp (io/resource "vis-contract/fixtures/activity-shell.json")))

        projection
        (activity/from-wire (get (nth fixture 5) "projection"))

        code
        "print(2 + 2)"

        answer
        [{:type "prose"
          :markdown "## Sample result\n\nThe answer is **four**.\n\n```python\nprint(2 + 2)\n```"}]]

    (db/db-store-iteration! store
                            {:session-turn-id tid
                             :code code
                             :duration-ms 1200
                             :forms
                             [{:tag :observation :src code :stdout "4" :activity projection}]})
    (db/db-update-session-turn!
      store
      tid
      {:status :done :content answer :iteration-count 1 :duration-ms 1250})
    (db/db-set-session-project! store sid (:id project))
    (let [workspace
          (db/db-workspace-insert! store
                                   {:repo-id "tuidiff-fixture-scratch" :root root :state :active})

          sid
          (db/db-store-session! store
                                {:channel :tui
                                 :workspace-id (:id workspace)
                                 :title "Scratch pad"
                                 :runtime-id "python"
                                 :session-id scratch-session-id})]

      (db/db-set-session-project! store sid (:id project)))
    project))

(defn- seed-search-scopes!
  [root]
  (let [project (seed! root)
        store (loop/db-info)
        first-group (db/db-create-session-group! store (:id project) {:name "Analysis"})]
    (db/db-create-session-group! store (:id project) {:name "Review"})
    (db/db-set-session-group! store audit-session-id (:id first-group))
    (db/db-create-project! store {:name "Second project"
                                  :workspace-root (.getCanonicalPath (io/file root "other"))})))

(defn- seed-key-rules!
  [root]
  (seed! root)
  (let [binding (fn [key group label title]
                  {:key key :group group :label label :run true
                   :run-fn (fn [_] {"status" "ok" "title" title})})]
    (extension/register-extension!
      {:ext/name "tuidiff-fixture-key-rules"
       :ext/description "Check extension key resolution."
       :ext/keybindings [(binding "z" "Proof" "Lower case action" "Lower case ran")
                         (binding "Z" "pRoOf" "Upper case action" "Upper case ran")
                         (binding "a" "PROOF" "Lower fallback action" "Lower fallback ran")
                         (binding "z" "PROOF" "Refused collision" "Collision ran")
                         (binding "g" "Proof" "Refused abort" "Abort ran")
                         (binding "2" "Proof" "Refused digit" "Digit ran")]})))

(defn -main
  "Start the gateway on PORT. Use a new VIS_HOME for each world."
  [port world root]
  (when-not (seq (System/getenv "VIS_HOME"))
    (throw (ex-info "Set VIS_HOME to an empty temporary folder" {})))
  (case world
    "empty"
    (runtime/register! @(requiring-resolve 'com.blockether.vis.test-direct-runtime/adapter))

    "sessions"
    (seed! (.getCanonicalPath (io/file root)))

    "search-scopes"
    (seed-search-scopes! (.getCanonicalPath (io/file root)))

    "search-actions"
    (do (runtime/register! @(requiring-resolve 'com.blockether.vis.test-direct-runtime/adapter))
        (seed-search-scopes! (.getCanonicalPath (io/file root))))

    "key-rules"
    (seed-key-rules! (.getCanonicalPath (io/file root)))

    (throw (ex-info "Use empty, sessions, search-scopes, search-actions or key-rules" {})))
  (letfn [(serve! []
            (let [{:keys [host port]} (gateway/start! {:port (parse-long port)})]
              (println (str "Gateway ready at http://" host ":" port))
              (flush)
              @(promise)))]
    (if (= "search-actions" world)
      ;; Create the session without the local provider catalog or a provider call.
      (with-redefs [loop-router/get-router (constantly {:providers [{:id :fixture
                                                                  :models [{:name "fixture-model"}]}]})
                    providers/picker-fleet (constantly [])]
        (serve!))
      (serve!))))
