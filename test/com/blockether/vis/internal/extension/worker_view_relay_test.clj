(ns com.blockether.vis.internal.extension.worker-view-relay-test
  (:require [babashka.fs :as fs]
            [clojure.java.io :as io]
            [com.blockether.vis.contract.document :as document]
            [com.blockether.vis.contract.wire :as wire]
            [com.blockether.vis.internal.channel.events :as events]
            [com.blockether.vis.internal.config.core :as config]
            [com.blockether.vis.internal.extension.install :as install]
            [com.blockether.vis.internal.extension.loose-catalog :as loose]
            [com.blockether.vis.internal.extension.package-catalog :as catalog]
            [com.blockether.vis.internal.extension.worker :as worker]
            [com.blockether.vis.internal.paths :as paths]
            [com.blockether.vis.internal.runtime.packages :as packages]
            [com.blockether.vis.internal.runtime.toy-fixture :as toy]
            [com.blockether.vis.internal.view.core :as view]
            [com.blockether.vis.internal.view.sink :as sink]
            [com.blockether.vis.internal.workspace.core :as workspace]
            [lazytest.core :refer [defdescribe expect it]]))

(defn- with-worker
  [test!]
  (when-not (fs/windows?)
    (let [root
          (.getCanonicalFile (fs/file (fs/create-temp-dir {:prefix "vis-view-relay-"})))

          runtime-root
          (io/file root "runtime")

          source
          (io/file root "source")

          env
          {:runtime-id "toy" :session-id (str (random-uuid))}

          pool
          (worker/pool)

          opened
          (atom (promise))]

      (try
        (binding [packages/*registry* (atom {})]
          (with-redefs [paths/extension-approvals-dir (constantly (str (io/file root "receipts")))
                        sink/views-dir (constantly (io/file root "views"))]

            (events/add-channel-event-listener! :tui
                                                ::open
                                                #(when (and (= :view/open (:op %))
                                                            (= (:session-id env) (:session-id %)))
                                                   (deliver @opened %)))
            (toy/install-extension! runtime-root)
            (packages/register! runtime-root)
            (io/make-parents (io/file source "greet.txt"))
            (spit (io/file source "greet.txt") "relays")
            (spit (io/file source "vis-extension.json")
                  (wire/json-str
                    (assoc
                      (wire/parse-json
                        (slurp
                          "test/resources/fixtures/runtime/package-greeter/vis-extension.json"))
                      "implementations" {"toy" "greet.txt"})))
            (let [row (install/install! {:source (str source)
                                         :directory (io/file root "extensions")
                                         :scope :project
                                         :runtime "toy"
                                         :trust true})
                  register! #(worker/register! pool
                                               {:scope %
                                                :environment env
                                                :timeout-ms 20000
                                                :package-root (get row "path")
                                                :approved-install? true})
                  entry (register! :relay)]

              (test! (fn invoke!
                       ([message] (invoke! message :owner))
                       ([message mode]
                        (case mode
                          :owner (worker/invoke! entry env "greet" [message])
                          :other-session (worker/invoke! entry (assoc env :session-id (str (random-uuid)))
                                                         "greet" [message])
                          :other-worker (worker/invoke! (register! :other) env "greet" [message]))))
                     opened
                     #(worker/stop-scope! pool :relay))
              (worker/close! pool)
              (view/flush-owned!))))
        (finally (events/remove-channel-event-listener! :tui ::open)
                 (worker/close! pool)
                 (fs/delete-tree root))))))

(defn- form-id
  [opened]
  (let [{:keys [view-id kind view]} (deref @opened 5000 nil)]
    (expect (= :input kind))
    (expect (string? view-id))
    (expect (nil? (:input-relay view)))
    (expect (nil? (get-in view [:nodes 0 :validate])))
    view-id))

(defdescribe
  worker-view-relay
  (it "routes live events, rejects and retries a submission, and cancels pending validation"
      (with-worker
        (fn [invoke! opened stop!]
          (let [id (invoke! "open-view")]
            (expect (= (:view-id (deref @opened 5000 nil)) id))
            (expect (:is-accepted (view/action! id {:action "activate" :node-id "go"})))
            (expect (= (str id ":go")
                       (loop [tries 100]
                         (let [last-event (invoke! "last-event")]
                           (if (and (empty? last-event) (pos? tries))
                             (do (Thread/sleep 20) (recur (dec tries)))
                             last-event)))))
            (expect (= "service-error" (invoke! "bad-field")))
            (reset! opened (promise))
            (let [job (future (invoke! "form"))]
              (try (let [form (form-id opened)]
                     (expect (= {:is-accepted false :errors {"full_name" "Use Ada."}}
                                (view/submit! form {"full_name" "No"})))
                     (expect (not (realized? job)))
                     (expect (= {:is-accepted true} (view/submit! form {"full_name" "Ada"})))
                     (expect (= "submitted:Ada" (deref job 5000 ::timeout))))
                   (finally (future-cancel job))))
            (reset! opened (promise))
            (let [job (future (invoke! "cancel-form"))]
              (try (let [form (form-id opened)]
                     (expect (= {:is-accepted false :reason "unknown"}
                                (view/submit! form {"full_name" "Ada"})))
                     (expect (= "cancelled:" (deref job 5000 ::timeout))))
                   (finally (future-cancel job))))
            (stop!)
            (expect (nil? (view/live-view id)))))))
  (it "allows only the opening worker in the same session to drive an inline view"
      (with-worker
        (fn [invoke! _ _]
          (let [id (invoke! "inline-open")]
            (try
              (expect (= "denied" (invoke! (str "inline-patch:" id) :other-session)))
              (expect (= "denied" (invoke! (str "inline-patch:" id) :other-worker)))
              (expect (= "ok" (invoke! (str "inline-patch:" id))))
              (expect (= "After" (get-in (view/live-view id) [:nodes 0 :text])))
              (expect (= "ok" (invoke! (str "inline-close:" id))))
              (expect (= "ok" (invoke! (str "inline-state:" id))))
              (finally (when (view/live-view id) (view/close-live! id))))))))
  (it "bounds validator declarations and accepts only a matching live-open operation"
      (let [valid?
            #(document/valid? "extension-host" %1 %2)

            live?
            #(valid? "live_service/properties/payload" %)

            input?
            #(valid? "input-cancel_service/properties/payload" %)

            open
            {"op" "open"
             "request" {"title" "Enter a name" "nodes" [{"name" "name" "type" "plaintext"}]}}]

        (expect (live? {"op" "open" "is_worker_listener" true}))
        (expect (not (live? {"op" "open" "is_worker_listener" true "on_event" "other"})))
        (expect (not (live? {"op" "patch" "is_worker_listener" true})))
        (expect (input? (assoc open "validators" {"name" 8})))
        (doseq [counts [{"name" 0} {"name" 9} {"name" 1.5} {}]]
          (expect (not (input? (assoc open "validators" counts)))))
        (let [validate {"op" "validate" "id" "form" "validation_id" (str (random-uuid))}]
          (expect (input? (assoc validate "verdict" nil)))
          (expect (not (input? validate)))
          (expect (not (input? (assoc validate "verdict" (apply str (repeat 4097 "x"))))))))))

(defdescribe
  bundled-loose-view-relay
  (it
    "runs SDK callbacks and nested validators from a loose file in the pinned worker"
    (when-let [runtime (System/getenv "VIS_TEST_BUNDLED_RUNTIME")]
      (when (and (not (fs/windows?))
                 (get (wire/parse-json (slurp (io/file runtime "vis-runtime.json"))) "discovery"))
        (let [root (.getCanonicalFile (fs/file (fs/create-temp-dir {:prefix "vis-sdk-relay-"})))
              source (io/file root ".vis" "extensions" "relay_demo.py")
              sid (str (random-uuid))
              opened (atom (promise))
              scope (random-uuid)]

          (try
            (binding [packages/*registry* (atom {})
                      loose/*enabled* true
                      workspace/*workspace-root* (str root)]

              (let [runtime-id (get (packages/register! runtime) "id")
                    env {:runtime-id runtime-id
                         :session-id sid
                         :workspace/root (str root)
                         :extension/package-scope scope}]

                (io/make-parents source)
                (io/copy (io/file "test/resources/fixtures/runtime/loose_view_relay.py") source)
                (with-redefs [config/extension-package-scopes
                              (constantly [{:scope "project" :directory (.getParentFile source)}])
                              sink/views-dir (constantly (io/file root "views"))]

                  (events/add-channel-event-listener! :tui
                                                      scope
                                                      #(when (and (= :view/open (:op %))
                                                                  (= sid (:session-id %)))
                                                         (deliver @opened %)))
                  (try (let [[spec] (catalog/session-extensions env)
                             symbols (get-in spec [:ext/engine :ext.engine/symbols])
                             tools (into {} (map (juxt :ext.symbol/symbol :ext.symbol/fn)) symbols)
                             invoke! (fn [id]
                                       (:result ((get tools id) env)))]

                         (expect (= :discovered (:ext/origin spec)))
                         (let [view-id (invoke! 'relay/open)]
                           (try (expect (:is-accepted (view/action! view-id
                                                                    {:action "activate"
                                                                     :node-id "go"})))
                                (expect (= "go"
                                           (loop [tries 100]
                                             (let [value (invoke! 'relay/last-event)]
                                               (if (and (empty? value) (pos? tries))
                                                 (do (Thread/sleep 20) (recur (dec tries)))
                                                 value)))))
                                (finally (view/close-live! view-id))))
                         (reset! opened (promise))
                         (let [job (future (invoke! 'relay/ask))]
                           (try (let [form (form-id opened)]
                                  (expect (= {:is-accepted false :errors {"full_name" "Use Ada."}}
                                             (view/submit! form {"full_name" "No"})))
                                  (expect (= {:is-accepted true}
                                             (view/submit! form {"full_name" "Ada"})))
                                  (expect (= "Ada" (deref job 5000 ::timeout))))
                                (finally (future-cancel job)))))
                       (finally (catalog/stop! env))))))
            (finally (events/remove-channel-event-listener! :tui scope) (fs/delete-tree root))))))))
