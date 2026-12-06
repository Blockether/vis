(ns com.blockether.vis.tui.golden.tuidiff
  "Start an isolated real gateway with a finished turn for the PTY scenarios."
  (:require [charred.api :as json]
            [clojure.java.io :as io]
            [clojure.java.shell :as shell]
            [clojure.string :as str]
            [com.blockether.vis.contract.activity :as activity]
            [com.blockether.vis.internal.content :as content]
            [com.blockether.vis.internal.extension.core :as extension]
            [com.blockether.vis.internal.gateway.server :as gateway]
            [com.blockether.vis.internal.loop :as loop]
            [com.blockether.vis.internal.loop.router :as loop-router]
            [com.blockether.vis.internal.persistance.codec :as codec]
            [com.blockether.vis.internal.persistance.core :as store]
            [com.blockether.vis.internal.persistance.sqlite.core :as db]
            [com.blockether.vis.internal.provider.service :as providers]
            [com.blockether.vis.internal.session.runtime :as runtime]
            [com.blockether.vis.internal.util :as util])
  (:import [java.io File]
           [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]))

(def ^:private audit-session-id "0d3140a1-36fd-4e2f-a014-d0264ca9e0aa")

(def ^:private scratch-session-id "c55b6250-1526-4b99-88a5-45eb99d89f51")

(defn- seed!
  [root & [cost-usd]]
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
                             :cost-usd cost-usd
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
    (:id project)))

(defn- seed-groups!
  [root]
  (let [pid
        (seed! root)

        store
        (loop/db-info)

        group
        (db/db-create-session-group! store pid {:name "Sample group" :color "blue"})]

    (db/db-set-session-group! store scratch-session-id (:id group))))

(defn- seed-sidebar-projects!
  [root]
  (let [sample
        (seed! root)

        store
        (loop/db-info)

        saved-root
        (str root "-saved")

        empty-root
        (str root "-empty")

        _
        (doseq [path [saved-root empty-root]]
          (.mkdirs (io/file path)))

        saved
        (db/db-create-project! store {:name "Saved project" :workspace-root saved-root})

        workspace
        (db/db-workspace-insert! store
                                 {:repo-id "tuidiff-fixture-saved" :root saved-root :state :active})

        sid
        (db/db-store-session! store
                              {:channel :tui
                               :workspace-id (:id workspace)
                               :title "Stored note"
                               :runtime-id "python"
                               :session-id "d56b6250-1526-4b99-88a5-45eb99d89f51"})]

    (db/db-set-session-project! store sid (:id saved))
    (db/db-create-project! store {:name "Empty project" :workspace-root empty-root})
    (db/db-create-session-group! store sample {:name "Review group"})))

(defn export!
  "Capture the production TUI in both themes. Run from the repository root."
  [out-dir]
  (transduce
    (map
      (fn [theme]
        (let [staging
              (.toFile (Files/createTempDirectory "tuidiff-export" (make-array FileAttribute 0)))

              out
              (io/file out-dir theme)]

          (try (doseq [mode ["empty" "session"]]
                 (let [{:keys [exit] :as result}
                       (shell/sh "apps/vis-tui-rs/e2e/reference.sh" mode theme (.getPath staging))]
                   (when-not (zero? (long exit))
                     (throw (ex-info "Reference capture failed"
                                     (assoc result
                                       :mode mode
                                       :theme theme))))))
               (.mkdirs out)
               (let [captures (filter #(re-find #"\.(json|txt)$" (.getName ^File %))
                                      (.listFiles staging))]
                 (doseq [file captures]
                   (io/copy file (io/file out (.getName file))))
                 (count (filter #(str/ends-with? (.getName ^File %) ".json") captures)))
               (finally (doseq [file (reverse (file-seq staging))]
                          (io/delete-file file true)))))))
    +
    ["dark" "light"]))

(defn- seed-keybindings!
  [root]
  (seed! root)
  (extension/register-extension! {:ext/name "tuidiff-fixture-keys"
                                  :ext/description "Check extension key handling in the TUI."
                                  :ext/keybindings [{:key "z"
                                                     :group "Proof"
                                                     :label "Check the fixture"
                                                     :run true
                                                     :run-fn (fn [_]
                                                               {"status" "ok"
                                                                "title" "Fixture key ran"})}]}))

(defn- finish-seed!
  "Finish a fixture turn without sending the message to a model."
  [sid request {:keys [session-turn-id hooks]}]
  (let [store (loop/db-info)
        answer [(content/prose "fixture-seed" "The seed arrived.")]]
    (db/db-store-session-turn! store {:parent-session-id sid
                                      :session-turn-id session-turn-id
                                      :user-request request
                                      :status :running})
    (when ((:claim-terminal! hooks))
      (db/db-update-session-turn! store session-turn-id {:status :done :content answer}))
    {:status :done :answer answer}))

(defn- start!
  [port]
  (let [{:keys [host port]} (gateway/start! {:port (parse-long port)})]
    (println (str "Gateway ready at http://" host ":" port))
    (flush)
    @(promise)))

(defn- start-sidebar-import!
  [port]
  (let [import-tree
        store/db-import-session-tree!

        new-uuid
        codec/new-uuid]

    (with-redefs [store/db-import-session-tree!
                  (fn [db-info tree opts]
                    ;; The footer shows the new session ID. Give both clients the same ID.
                    (let [id (atom (parse-uuid "ecb19d8c-10d9-4654-95c2-c8c8d2b479bc"))]
                      (with-redefs [codec/new-uuid (fn []
                                                     (or (first (reset-vals! id nil)) (new-uuid)))]
                        (import-tree db-info tree opts))))]
      (start! port))))

(defn- start-sidebar-projects!
  [port]
  (let [store-session
        store/db-store-session!

        ids
        (atom ["9619e200-a152-4da9-be8a-a77611567121" "104276bc-7843-49d8-9925-988d15c343c2"])]

    (with-redefs [store/db-store-session!
                  (fn [db-info opts]
                    (let [id (when (and (= :tui (:channel opts)) (not (:session-id opts)))
                               (ffirst (swap-vals! ids #(if (seq %) (subvec % 1) %))))]
                      (store-session db-info
                                     (cond-> opts
                                       id
                                       (assoc :session-id id)))))]
      (start! port))))

(defn- seed-search-scopes!
  [root]
  (let [project (seed! root)
        store (loop/db-info)
        first-group (db/db-create-session-group! store project {:name "Analysis"})]
    (db/db-create-session-group! store project {:name "Review"})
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

    "metrics"
    (seed! (.getCanonicalPath (io/file root)) 0.045)

    "search-scopes"
    (seed-search-scopes! (.getCanonicalPath (io/file root)))

    "search-actions"
    (do (runtime/register! @(requiring-resolve 'com.blockether.vis.test-direct-runtime/adapter))
        (seed-search-scopes! (.getCanonicalPath (io/file root))))

    "key-rules"
    (seed-key-rules! (.getCanonicalPath (io/file root)))

    ("sidebar" "sidebar-transfer" "sidebar-import" "sidebar-projects")
    ;; The reference and candidate start at different times. Keep the saved row dates the same.
    (do (when (not= world "sidebar")
          (runtime/register! @(requiring-resolve 'com.blockether.vis.test-direct-runtime/adapter)))
        (let [clock (atom 1700000000000)]
          (with-redefs [util/now-ms (fn ^long []
                                      (long (swap! clock inc)))]
            ((if (= world "sidebar-projects") seed-sidebar-projects! seed!)
              (.getCanonicalPath (io/file root))))))

    ("groups" "group-transfers")
    (do (when (= world "group-transfers")
          (runtime/register! @(requiring-resolve 'com.blockether.vis.test-direct-runtime/adapter)))
        (seed-groups! (.getCanonicalPath (io/file root))))

    "codex"
    (do ((requiring-resolve 'com.blockether.vis.internal.provider.vendor.openai-codex/register!))
        (seed! (.getCanonicalPath (io/file root))))

    "keybindings"
    (seed-keybindings! (.getCanonicalPath (io/file root)))

    ("transfers" "seeded-session")
    (do (runtime/register! @(requiring-resolve 'com.blockether.vis.test-direct-runtime/adapter))
        (seed! (.getCanonicalPath (io/file root))))

    (throw (ex-info "Unknown TUI fixture" {:fixture world})))
  (cond
    (= "sidebar-import" world) (start-sidebar-import! port)
    (= "sidebar-projects" world) (start-sidebar-projects! port)

    (= "search-actions" world)
    (with-redefs [loop-router/get-router (constantly {:providers [{:id :fixture :models [{:id :fixture-model}]}]})
                  providers/picker-fleet (constantly [])]
      (start! port))

    (contains? #{"transfers" "group-transfers" "seeded-session"} world)
    ;; Use a local test router. The fixtures do not send a model request.
    (let [make-router (requiring-resolve 'com.blockether.svar.core/make-router)
          get-router (requiring-resolve 'com.blockether.vis.internal.loop.router/get-router)
          router (make-router [{:id :lmstudio :api-key "test"
                                :base-url "http://127.0.0.1:1234/v1"
                                :models [{:name "fixture"}]}])]
      (with-redefs-fn (cond-> {get-router (constantly router)}
                        (= "seeded-session" world) (assoc #'loop/send! finish-seed!))
        #(start! port)))
    :else (start! port)))
