(ns com.blockether.vis.internal.gateway.state-test
  "Wire-event projection. Form errors ship LEAN, single-surface:
   `block.output` carries human text (message + line/col + hint), never the
   pr-str'd op-error map (which nests host trace/data chains), and is omitted
   entirely when an errored op in the form's sink slice already renders the
   same failure as an op card — the web thread painted that failure twice."
  (:require [com.blockether.vis.internal.gateway.replay-helpers :as replay]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [com.blockether.vis.internal.gateway.wiring :as wiring]
            [com.blockether.vis.internal.session.cancellation :as cancellation]
            [com.blockether.vis.internal.config.core :as config]
            [com.blockether.vis.internal.config.toggles :as toggles]
            [com.blockether.vis.internal.config.scoped :as scoped]
            [com.blockether.vis.internal.content :as content]
            [com.blockether.vis.internal.council.core :as council]
            [com.blockether.vis.internal.session.agents :as agents]
            [com.blockether.svar.core :as svar]
            [com.blockether.vis.internal.channel.form :as form]
            [com.blockether.vis.internal.gateway.journal :as journal]
            [com.blockether.vis.internal.gateway.state :as state]
            [com.blockether.vis.internal.gateway.event-store :as event-store]
            [com.blockether.vis.internal.gateway.voice :as voice]
            [com.blockether.vis.contract.activity :as activity-contract]
            [com.blockether.vis.contract.attach :as attach]
            [com.blockether.vis.contract.document :as contract]
            [com.blockether.vis.contract.wire :as wire]
            [com.blockether.vis.internal.loop :as lp]
            [com.blockether.vis.internal.paths :as paths]
            [com.blockether.vis.test-temp :as test-temp]
            [com.blockether.vis.internal.session.checkpoint :as checkpoint]
            [com.blockether.vis.internal.loop.environment :as loop-env]
            [com.blockether.vis.internal.loop.iteration :as iteration]
            [com.blockether.vis.internal.loop.transcript :as transcript]
            [com.blockether.vis.internal.loop.turn :as turn]
            [com.blockether.vis.internal.persistance.core :as persistance]
            [com.blockether.vis.internal.persistance.sqlite.core :as sqlite]
            [com.blockether.vis.internal.persistance.sqlite.test-helpers :as h]
            [com.blockether.vis.internal.session.model :as smodel]
            [com.blockether.vis.internal.session.runtime :as runtime]
            [com.blockether.vis.internal.workspace.core :as workspace]
            [com.blockether.vis.internal.util :as util]
            [com.blockether.vis.internal.task :as task]
            [lazytest.core :refer [around-each defdescribe expect it set-ns-context!]]
            [com.blockether.vis.internal.gateway.event-check :as event-check]
            [taoensso.telemere :as tel]))

;; Each published event payload must match its payload schema (#487).
(set-ns-context! [(around-each [f] (event-check/checked f))])

(wiring/install!)

(defdescribe queue-neutral-append-test
  (it "does not scan the turn order for a status-neutral append"
      (let [sid "neutral-append"
            order (mapv str (range 1000))
            turns (zipmap order (repeat {:status "done" :position 1 :created_at 1}))
            registry (atom {sid {:turn-order order :turns turns}})
            scans (atom 0)
            queue-slice @#'state/queue-slice]
        (with-redefs-fn {#'state/registry registry
                         #'journal/next-seq! (fn [_ n] (inc n))
                         #'state/queue-slice (fn [entry]
                                               (swap! scans inc)
                                               (queue-slice entry))}
          (fn []
            (dotimes [_ 5]
              (state/append-event! sid "block.output"
                                   {:turn_id "0" :form_index 0 :stdout "more"}
                                   {:store? false :mirror? false}))))
        (expect (= 5 (get-in @registry [sid :next-seq])))
        (expect (zero? @scans)))))

(defdescribe sqlite-transcript-window-test
  (it "stitches SQL windows in display order and returns the same Unicode wire rows"
      (let [store (sqlite/db-open! :memory)]
        (try
          (let [sid (h/store-session! store {:channel :api})
                ids (mapv (fn [i]
                            (persistance/db-store-session-turn!
                              store {:parent-session-id sid :status :success
                                     :user-request (str "山 ☀ \" " i)}))
                          (range 7))]
            (with-redefs [lp/db-info (constantly store)]
              (doseq [[limit offset wanted] [[2 nil [5 6]] [3 2 [2 3 4]] [4 -1 [0 1 2 3]] [0 8 []]]]
                (let [page (state/transcript-page sid {:limit limit :offset offset :retain-json? true})]
                  (expect (= 7 (:total page)))
                  (expect (= (mapv (comp str ids) wanted) (mapv #(get % "turn_id") (:turns page))))
                  (expect (= (:turns page) (mapv wire/parse-json (:turns-json page))))))))
          (finally (sqlite/db-close! store))))))

(defn- turn-window [rows]
  (fn [_ _ limit offset]
    (let [total (count rows)
          limit (min total (max 0 limit))
          start (if offset (min total (max 0 offset)) (max 0 (- total limit)))]
      {:total total :offset start :turns (subvec (vec rows) start (min total (+ start limit)))})))

(defn- rows-by-id
  "Stub `persistance/db-read-session-turns` over the stubbed turn `rows`."
  [rows]
  (fn [_ _ ids]
    (let [by-id (into {} (map (juxt (comp str :id) identity)) rows)]
      (into {}
            (keep #(some->> (get by-id (str %))
                            (vector (str %))))
            ids))))

(defdescribe
  voice-admission-recovery-test
  (it
    "recovers scoped admission receipts after the gateway registry is lost"
    (let [store
          (sqlite/db-open! :memory)

          registry
          (atom {})

          sid
          (h/store-session! store {:channel :api})

          other
          (h/store-session! store {:channel :api})

          voice-id
          (str (random-uuid))

          receipt
          {:voice-session-id voice-id
           :utterance-id 7
           :idempotency-key (str "voice/" voice-id "/7")
           :text "Explain the result."
           :revision 3
           :turn-id (str (random-uuid))
           :status "running"}

          rejected
          {:voice-session-id voice-id
           :utterance-id 8
           :idempotency-key (str "voice/" voice-id "/8")
           :text ""
           :revision 0
           :error "input_overflow"}]

      (try (with-redefs-fn {#'state/registry registry
                            #'voice/sessions (atom {})
                            #'lp/db-info (constantly store)
                            #'journal/publish! (fn [& _]
                                             nil)
                            #'event-store/write-event! #(select-keys % ["seq" "type"])}
             (fn []
               (state/append-event! sid "voice.admission" receipt)
               (state/append-event! sid "voice.admission" receipt)
               (state/append-event! sid "voice.admission" rejected)
               (reset! registry {})
               (expect (empty? (replay/events-since sid 0)))
               (expect (= [receipt rejected] (:receipts (voice/snapshot-for sid voice-id))))
               (expect (= "off" (get-in (voice/snapshot-for sid voice-id) [:state :capture])))
               (expect (nil? (voice/runtime-for sid voice-id)))
               (expect (nil? (voice/snapshot-for other voice-id)))
               (expect (nil? (voice/snapshot-for nil voice-id)))
               (expect (nil? (voice/snapshot-for sid (str (random-uuid)))))))
           (finally (sqlite/db-close! store))))))

(defdescribe
  create-session-in-project-group-test
  (it
    "uses the folder of the group's project when the request has no root"
    (let [store
          (sqlite/db-open! :memory)

          project-root
          (.getCanonicalPath (.toFile (java.nio.file.Files/createTempDirectory
                                        "vis-group-project"
                                        (make-array java.nio.file.attribute.FileAttribute 0))))]

      (try
        (let [project
              (persistance/db-create-project! store {:name "Project" :workspace-root project-root})

              group
              (persistance/db-create-session-group! store (:id project) {:name "Work"})]

          (with-redefs-fn {#'lp/db-info (constantly store)
                           #'lp/create! (fn [channel opts]
                                          {:id (random-uuid)
                                           :channel channel
                                           :workspace-id (:workspace-id opts)})
                           #'lp/assign-session-group! (fn [_ _]
                                                        nil)
                           #'state/put-session! (fn [_ _]
                                                  nil)}
            (fn []
              (let [created (state/create-session! {:channel :api :group-id (:id group)})]
                (expect (= project-root
                           (:root (persistance/db-workspace-get store
                                                                (get created "workspace_id"))))))
              (let [other
                    (System/getProperty "java.io.tmpdir")

                    created
                    (state/create-session! {:channel :api :group-id (:id group) :root other})]

                (expect (= (workspace/normalize-root other)
                           (:root (persistance/db-workspace-get store
                                                                (get created "workspace_id")))))))))
        (finally (sqlite/db-close! store) (.delete (io/file project-root)))))))

(defdescribe new-session-runtime-selection-test
  (it "uses the effective runtime when the create request has no ID"
      (with-redefs-fn {#'config/effective-runtime (constantly "fixture")
                       #'runtime/require-available! (fn [_] nil)
                       #'lp/create! (fn [channel opts]
                                      {:id (random-uuid) :channel channel :runtime-id (:runtime-id opts)})
                       #'state/put-session! (fn [_ _] nil)}
        (fn []
          (expect (= "fixture" (get (state/create-session! {:runtime-id nil :claimed? false}) "runtime_id")))
          (expect (= "python" (get (state/create-session! {:runtime-id "python" :claimed? false}) "runtime_id")))))))

;; User report (2026-10-31 gallery retake): sessions that the Python SDK started in
;; a project folder were missing from the TUI Projects sidebar. The app lists a
;; project by folder, but the TUI lists it by the stored project.
(defdescribe create-session-files-root-project-test
             (it "files a session started at a folder in the project of that folder"
                 (let [store
                       (sqlite/db-open! :memory)

                       root
                       (.getCanonicalPath
                         (.toFile (java.nio.file.Files/createTempDirectory
                                    "vis-root-project"
                                    (make-array java.nio.file.attribute.FileAttribute 0))))]

                   (try (with-redefs-fn {#'lp/db-info (constantly store)
                                         #'lp/create! (fn [channel opts]
                                                        {:id (persistance/db-store-session!
                                                               store
                                                               {:channel channel
                                                                :workspace-id (:workspace-id opts)})
                                                         :channel channel
                                                         :workspace-id (:workspace-id opts)})
                                         #'state/put-session! (fn [_ _]
                                                                nil)}
                          (fn []
                            (let [created (state/create-session! {:channel :app :root root})]
                              (expect (= (:id (lp/get-project-by-root "local" root))
                                         (:project-id (persistance/db-get-session
                                                        store
                                                        (parse-uuid (get created "id"))))))
                              (expect (some? (:project-id (persistance/db-get-session
                                                            store
                                                            (parse-uuid (get created "id")))))))))
                        (finally (sqlite/db-close! store) (.delete (io/file root)))))))

(defdescribe
  session-usage-cache-metrics-test
  "The gateway names both cache denominators and converts each to an integer percent once."
  (it "distinguishes cached input share from reusable-prefix coverage"
      (with-redefs [lp/db-info
                    (constantly ::db)

                    persistance/db-session-usage-stats
                    (constantly {:input-tokens 259653
                                 :input-cache-read-tokens 209408
                                 :prompt-cache-reusable-tokens 212752
                                 :prompt-cache-reused-tokens 209408
                                 :prompt-cache-sample-count 7})]

        (expect (= {"cache_read_share_percent" 81
                    "reusable_prefix_coverage_percent" 98
                    "input_tokens" 259653
                    "input_cache_read_tokens" 209408
                    "prompt_cache_reusable_tokens" 212752
                    "prompt_cache_reused_tokens" 209408
                    "prompt_cache_sample_count" 7
                    "total_cost_usd" 0.0}
                   (state/session-usage-info "session"))))))

(defdescribe session-usage-estimated-cache-metrics-test
             ;; #186: the metric owner classifies the sample; clients only render the flag.
             (it "reports exact, estimated and unrecorded reuse samples"
                 (doseq [[recorded expected] [[{} {}]
                                              [{:prompt-cache-estimated-sample-count 0}
                                               {"reusable_prefix_estimated" false}]
                                              [{:prompt-cache-estimated-sample-count 2}
                                               {"reusable_prefix_estimated" true}]]]
                   (with-redefs [lp/db-info (constantly ::db)
                                 persistance/db-session-usage-stats (constantly recorded)]

                     (expect (= expected
                                (select-keys (state/session-usage-info "session")
                                             ["reusable_prefix_estimated"])))))))

(defdescribe
  session-health-wire-test
  (it
    "ships measured request health as snake-case without replacing it with cumulative usage"
    (with-redefs [lp/db-info
                  (constantly ::db)

                  persistance/db-session-usage-stats
                  (constantly {:input-tokens 900000
                               :health
                               {:last-request-tokens 32000
                                :budget-tokens 200000
                                :counted-projection :prepared-request
                                :estimated-input-tokens 33000
                                :breakdown [{:label "Conversation and tool results" :tokens 33000}]
                                :call 5
                                :stale true
                                :roots [{:path "/linked"}
                                        {:path "/guided" :guidance {:status "available"}}]}})]

      (let [usage (state/session-usage-info "session")]
        (expect (= 900000 (get usage "input_tokens")))
        (expect
          (= {"last_request_tokens" 32000
              "budget_tokens" 200000
              "budget_state" "within-budget"
              "budget_used_percent" 16
              "budget_used_ratio" 0.16
              "budget_remaining_tokens" 168000
              "estimate_difference_tokens" 1000
              "estimate_difference_percent" 3.1
              "root_count" 2
              "estimated_root_count" 1
              "counted_projection" "prepared-request"
              "estimated_input_tokens" 33000
              "breakdown" [{"label" "Conversation and tool results" "tokens" 33000}]
              "call" 5
              "stale" true
              "roots" [{"path" "/linked"} {"path" "/guided" "guidance" {"status" "available"}}]}
             (get usage "health")))))))

(defdescribe session-health-derived-metrics-test
             ;; #186: both clients consume these gateway responses without deriving metrics.
             (it "derives the shared client fixture from persisted request facts"
                 (doseq [{:strs [recorded_health health]}
                         (get (wire/parse-json
                                (slurp (io/resource "vis-contract/fixtures/session-health.json")))
                              "cases")]
                   (with-redefs [lp/db-info (constantly ::db)
                                 persistance/db-session-usage-stats
                                 (constantly (cond-> {:input-tokens 2100000}
                                               recorded_health
                                               (assoc :health (wire/->engine recorded_health))))]

                     (expect (= health (get (state/session-usage-info "session") "health"))))))
             (it "uses the recorded total rather than summing displayed breakdown rows"
                 (with-redefs [lp/db-info
                               (constantly ::db)

                               persistance/db-session-usage-stats
                               (constantly {:health {:last-request-tokens 100
                                                     :estimated-input-tokens 120
                                                     :breakdown [{:label "Partial row"
                                                                  :tokens 1}]}})]

                   (let [health (get (state/session-usage-info "session") "health")]
                     (expect (= 120 (get health "estimated_input_tokens")))
                     (expect (= 20 (get health "estimate_difference_tokens")))
                     (expect (= 20.0 (get health "estimate_difference_percent")))))))

(def ^:private tool-error
  {:message "rg spec has unknown keys: spec."
   :data {:phase :python/host :type :vis/tool-failure :symbol :rg}})

(defdescribe session-model-audit-test
             (it "records changed picker preferences without making audit failure part of selection"
                 (let [recorded
                       (atom nil)

                       before
                       {:provider "anthropic" :model "claude-5"}

                       after
                       {:provider "openai" :model "gpt-5"}]

                   (with-redefs [lp/db-info
                                 (constantly :db)

                                 smodel/model-of
                                 (constantly before)

                                 smodel/set-model!
                                 (constantly after)

                                 smodel/record-switch!
                                 (fn [& args]
                                   (reset! recorded args))

                                 state/append-event!
                                 (fn [& _])]

                     (expect (= after (state/set-session-model! "audit-session" "openai" "gpt-5")))
                     (expect (= [:db "audit-session" before after :gateway] @recorded))))))

(defdescribe session-notification-broadcast-test
             ;; vis.notify of an extension reaches the people of its session, or of every open session.
             ;; It is never replayed, so a reconnect never shows an old notice again.
             (let [deployed
                   {:session-id "sess-1"
                    :scope "session"
                    :text "Deployed"
                    :level :success
                    :extension "forge"
                    :title "Release"
                    :duration-ms 5000
                    :notice-id "deploy"}

                   sent
                   {:text "Deployed"
                    :level "success"
                    :scope "session"
                    :extension "forge"
                    :title "Release"
                    :duration-ms 5000
                    :notice-id "deploy"}

                   run
                   (fn [watched? f]
                     (let [appended (atom [])]
                       (with-redefs-fn {#'state/registry (atom {"sess-1" {:next-seq 0}})
                                        #'state/append-event! (fn [& args]
                                                                (swap! appended conj (vec args)))
                                        #'state/client-watched? (constantly watched?)
                                        #'journal/watched-elsewhere? (constantly false)
                                        #'journal/sync-watching! (fn [& _])
                                        #'state/hydrate-foreign-turn! (fn [_])
                                        #'state/read-replay! (fn [& _]
                                                               [])}
                         #(f appended))))]

               (it "sends a session notice live while a client shows the session"
                   (run true
                        (fn [appended]
                          (#'state/broadcast-notification! deployed)
                          (expect (= [["sess-1" "notification" sent {:store? false}]] @appended)))))
               ;; User report: a session notice must stay until someone opens the session. It was live
               ;; only before, so a notice for a session that no client showed was lost.
               (it "holds a session notice until a client opens the session, and gives it once"
                   (run false
                        (fn [appended]
                          (#'state/broadcast-notification! deployed)
                          (expect (= [] @appended))
                          (state/subscribe! "sess-1"
                                            "sse-a"
                                            (fn [_])
                                            0)
                          (expect (= [["sess-1" "notification" sent {:store? false}]] @appended))
                          (state/subscribe! "sess-1"
                                            "sse-b"
                                            (fn [_])
                                            0)
                          (expect (= 1 (count @appended))))))
               ;; A notice from a background thread or a startup hook has no session. It was dropped
               ;; before, so no client showed it.
               (it "sends a global notice to every open session with one notice id"
                   (let [appended (atom [])]
                     (with-redefs [state/registry (atom {"a" {} "b" {}})
                                   state/append-event! (fn [& args]
                                                         (swap! appended conj (vec args)))]

                       (#'state/broadcast-notification!
                        {:session-id nil :scope "global" :text "Indexed" :level :info}))
                     (expect (= #{"a" "b"} (set (map first @appended))))
                     (expect (= #{"global"} (set (map #(get-in % [2 :scope]) @appended))))
                     (expect (= 1 (count (set (map #(get-in % [2 :notice-id]) @appended)))))
                     (expect (string? (get-in (first @appended) [2 :notice-id])))))
               (it "sends nothing for a blank text"
                   (run true
                        (fn [appended]
                          (#'state/broadcast-notification! (assoc deployed :text " "))
                          (expect (= [] @appended)))))))

(defdescribe
  session-model-broadcast-test
  ;; The pin is shared, but every attached surface renders its OWN copy: the TUI
  ;; footer chip (`chat/gateway-event->chunk` -> `:sync-session-model`) and the
  ;; companion's header chip (`SessionScreen` -> `client.noteSessionModel`) both
  ;; follow THIS frame. Without it, switching the model in one surface leaves
  ;; every other surface naming the model it no longer runs on.
  ;;
  ;; Regression, issue #154: the frame was appended by THIS facade, so a pick moved
  ;; by a writer that never calls it — the engine repointing a session off a
  ;; credential whose 401 it just survived — changed the DB while every chip kept
  ;; naming the dead provider. The broadcast hangs off the session-model store now.
  (let [broadcasts
        (fn [pick]
          (let [appended (atom [])]
            (with-redefs [state/append-event! (fn [& args]
                                                (swap! appended conj (vec args)))]
              (#'state/broadcast-model-event! "sess-1" pick)
              @appended)))

        payload
        (fn [pick]
          (nth (first (broadcasts pick)) 2))]

    (it "broadcasts the new pin live-only, so a cursor replay cannot re-apply it"
        (expect (= [["sess-1" "session.model_updated" {:provider "openai" :model "gpt-5"}
                     {:store? false}]]
                   (broadcasts {:provider "openai" :model "gpt-5"}))))
    (it "a CLEARED override broadcasts too, as a blank pair rather than silence"
        ;; Blank fields are how every client learns to fall back to the router
        ;; default; dropping the event would freeze the last pick on their chips.
        (expect (= [["sess-1" "session.model_updated" {:provider nil :model nil} {:store? false}]]
                   (broadcasts {:provider nil :model ""}))))
    (it "a keyword provider still crosses the wire as its bare name"
        (expect (= {:provider "anthropic" :model "claude-opus-5"}
                   (payload {:provider :anthropic :model "claude-opus-5"}))))
    (it "names the REASON when something other than the human moved the pick"
        ;; The surfaces cannot explain a chip that changed by itself unless the
        ;; frame says why it changed.
        (expect (= {:provider "openai" :model "gpt-5.4" :reason "authentication-fallback"}
                   (payload
                     {:provider "openai" :model "gpt-5.4" :reason :authentication-fallback}))))
    (it "carries no reason for a pick the human made"
        (expect (= [:model :provider] (sort (keys (payload {:provider "openai" :model "gpt-5"}))))))
    (it "still persists the pick and records the switch"
        (let [recorded
              (atom nil)

              after
              {:provider "openai" :model "gpt-5"}]

          (with-redefs [lp/db-info
                        (constantly :db)

                        smodel/model-of
                        (constantly nil)

                        smodel/set-model!
                        (fn [& _]
                          after)

                        smodel/record-switch!
                        (fn [& args]
                          (reset! recorded (vec args)))

                        state/append-event!
                        (fn [& _])]

            (expect (= after (state/set-session-model! "sess-1" "openai" "gpt-5")))
            (expect (= [:db "sess-1" nil after :gateway] @recorded)))))))

;; Regression, issue #154: changing the next-message selector cancelled the live turn.
(defdescribe
  active-model-switch-test
  (it "leaves the active turn untouched when a human changes the next-message route"
      (let [sid
            (str "model-switch-active-" (java.util.UUID/randomUUID))

            token
            (cancellation/cancellation-token)

            registry
            (atom {sid {:current-turn "active-turn"
                        :turns {"active-turn"
                                {:turn_id "active-turn" :status "running" :cancel-token token}}}})

            notify!
            (fn [pick]
              (doseq [listener @@#'smodel/model-listeners]
                (listener sid pick)))]

        (with-redefs-fn {#'state/registry registry
                         #'state/append-event! (fn [& _]
                                                 nil)
                         #'state/start-cancel-terminal-backstop! (fn [& _]
                                                                   nil)}
          (fn []
            (notify! {:provider "anthropic" :model "claude-opus-5" :reason nil})
            (expect (nil? (cancellation/cancel-reason token)))
            (expect (= "active-turn" (get-in @registry [sid :current-turn])))
            (expect (= "running" (get-in @registry [sid :turns "active-turn" :status]))))))))

(defdescribe
  soul-model-pin-test
  "The session's model PIN rides the soul, so ONE `GET /v1/sessions` already says
   which model each row runs on. Without it every client that names the model has
   to follow up with `GET /v1/sessions/:sid/model` per session it opens."
  (it "carries the persisted pin as model_pref"
      (with-redefs [lp/by-id
                    (constantly {:id "s1"
                                 :channel :api
                                 :title "t"
                                 :model "root-model"
                                 :model-pref {:provider "anthropic" :model "claude-opus-5"}})

                    lp/db-info
                    (constantly nil)

                    persistance/db-session-turn-stats
                    (constantly nil)]

        (let [row (state/soul "s1")]
          (expect (= {"provider" "anthropic" "model" "claude-opus-5"} (get row "model_pref")))
          ;; The state's ROOT model is a DIFFERENT fact (no provider, not the
          ;; user's pick) and keeps its own key.
          (expect (= "root-model" (get row "model"))))))
  (it "omits model_pref for a session on the router default"
      (with-redefs [lp/by-id
                    (constantly {:id "s2" :channel :api :title "t"})

                    lp/db-info
                    (constantly nil)

                    persistance/db-session-turn-stats
                    (constantly nil)]

        (expect (not (contains? (state/soul "s2") "model_pref")))))
  ;; Regression, user report (paraphrased: "opening a session makes it the freshest
  ;; thing on the list"): the row carried `last_active_at`, a stamp every appended
  ;; event and every daemon start moves, so a client could rank a merely-read
  ;; session above one that changed. The touch clock stays inside this process.
  (it "keeps the registry TOUCH clock off the wire"
      (with-redefs [lp/by-id
                    (constantly {:id "s-touched" :channel :api :title "t"})

                    lp/db-info
                    (constantly nil)

                    persistance/db-session-turn-stats
                    (constantly nil)]

        (#'state/put-session! "s-touched" {:next-seq 0 :last-active 9000})
        (expect (not (contains? (state/soul "s-touched") "last_active_at")))))
  (it "an UNFLUSHED pick beats the persisted row during its debounce window"
      (with-redefs [lp/by-id
                    (constantly {:id "s3"
                                 :channel :api
                                 :title "t"
                                 :model-pref {:provider "anthropic" :model "old"}})

                    lp/db-info
                    (constantly nil)

                    persistance/db-session-turn-stats
                    (constantly nil)

                    smodel/pending-pref
                    (constantly [true {:provider "zai" :model "glm-5.3"}])]

        (expect (= {"provider" "zai" "model" "glm-5.3"} (get (state/soul "s3") "model_pref")))))
  (it "a pending CLEAR drops the pin instead of repainting the old one"
      (with-redefs [lp/by-id
                    (constantly {:id "s4"
                                 :channel :api
                                 :title "t"
                                 :model-pref {:provider "anthropic" :model "old"}})

                    lp/db-info
                    (constantly nil)

                    persistance/db-session-turn-stats
                    (constantly nil)

                    smodel/pending-pref
                    (constantly [true nil])]

        (expect (not (contains? (state/soul "s4") "model_pref"))))))

(defdescribe
  soul-awaiting-input-test
  "A run PARKED on a human is the one state a session list cannot derive: the
   turn is still live, nothing is streaming, and only the operator can move it.
   The soul carries the fact and the navigator order acts on it, so the phone,
   the TUI picker and the gateway's own listing all point at the same session."
  (it "carries the machine-wide waiting fact as is_awaiting_input"
      (with-redefs [lp/by-id
                    (fn [sid]
                      {:id sid :channel :api :title "t"})

                    lp/db-info
                    (constantly nil)

                    persistance/db-session-turn-stats
                    (constantly nil)

                    journal/waiting-requests
                    (constantly {"s-parked" [{"id" "req-1" "since" 1}]})]

        (expect (true? (get (state/soul "s-parked") "is_awaiting_input")))
        (expect (false? (get (state/soul "s-busy") "is_awaiting_input")))))
  ;; Regression, user report (paraphrased: "opening a session makes it the freshest
  ;; thing and it jumps to the top, and the list keeps moving while I read it"): a run
  ;; parked on a human, and a turn in flight, used to LEAD the navigator key, so the
  ;; lifecycle of a turn MOVED rows under the reader - and, because the key is applied
  ;; before the page is cut, pushed another session out of the window entirely.
  (it
    "does not lift a parked session: demand is a FIELD, never a place in the order"
    (let [rows
          [{"id" "live-now" "live" true "modified_at" "2026-01-02T00:00:00Z"}
           {"id" "parked" "live" true "is_awaiting_input" true "modified_at" "2026-01-01T00:00:00Z"}
           {"id" "idle" "modified_at" "2026-01-03T00:00:00Z"}]]
      (expect (= ["idle" "live-now" "parked"]
                 (mapv #(get % "id") (#'state/order-session-summaries rows)))))))

(defdescribe
  thinking-newline-normalization-test
  "Live SSE frames carry raw reasoning text with its block offset. Poll/replay of a
   finished iteration and session history carry the normalized text, so a client
   normalizes only what it paints live."
  (it "streams raw reasoning deltas with their block offset"
      ;; Each client normalizes the text it shows; the wire keeps the raw increment.
      (let [[type store? payload] (#'state/chunk->event
                                   {:phase :reasoning
                                    :iteration 1
                                    :thinking "First thought.  Second thought.  "
                                    :stream-block-id "t1:reasoning:1"
                                    :stream-delta "Second thought.  "
                                    :stream-offset 16})]
        (expect (= "content.block.delta" type))
        (expect store?)
        (expect (= "Second thought.  " (:text payload)))
        (expect (= 16 (:offset payload)))
        (expect (not (contains? payload :cumulative)))))
  (it "normalizes iteration-boundary thinking for pinned session history"
      (let [[type store? payload]
            (#'state/chunk->event
             {:phase :iteration-final :done? true :thinking " alpha.\n\n\n beta.  \n\t\n gamma. "})]
        (expect (= "iteration.completed" type))
        (expect store?)
        (expect (= "alpha.\n beta.\n gamma." (:thinking payload)))))
  (it "projects one canonical persisted turn shape"
      (with-redefs [persistance/db-list-session-turns
                    (fn [_ sid]
                      [{:id sid :user-request "hello" :status :success}])

                    persistance/db-list-session-turns-iterations
                    (fn [_ ids & _]
                      (zipmap (map str ids) (repeat [{:thinking " alpha.\n\n beta.  \n"}])))]

        (let [turn (first (state/transcript "session-1"))]
          (expect (= "session-1" (get turn "turn_id")))
          (expect (= "hello" (get turn "request")))
          (expect (not (contains? turn "id")))
          (expect (not (contains? turn "user_request")))
          (expect (= "alpha.\n beta." (get-in turn ["iterations" 0 "thinking"])))))))

(defdescribe transcript-throughput-test
             (it "rates a persisted turn over its timed model responses only"
                 (with-redefs [persistance/db-list-session-turns
                               (fn [_ sid]
                                 [{:id sid
                                   :status :success
                                   :provider :openai
                                   :model "gpt/5.4"
                                   :input-tokens 200
                                   :output-tokens 50
                                   :duration-ms 2300}])

                               persistance/db-list-session-turns-iterations
                               (fn [_ ids & _]
                                 (zipmap (map str ids)
                                         (repeat [{:output-tokens 20 :llm-full-duration-ms 2000}
                                                  {:output-tokens 30 :llm-full-duration-ms 3000}
                                                  ;; A failed iteration stores no model time.
                                                  {:output-tokens 0 :llm-full-duration-ms 0}])))]

                   (let [turn (first (state/transcript :session-1))]
                     (expect (= 10.0 (get turn "tokens_per_second")))))))

(defdescribe transcript-in-flight-footer-test
             ;; The engine persists the row at SUBMIT and stamps routing from the
             ;; last completed iteration, so a turn that is still working already
             ;; has `:llm-actual`. Shipping the footer then painted a
             ;; "provider/model" meta line — with no tokens, cost or duration —
             ;; under a turn the user is still watching stream.
             (it "withholds the footer while the turn is still running"
                 (with-redefs [persistance/db-list-session-turns
                               (fn [_ sid]
                                 [{:id sid :status :running}])

                               persistance/db-list-session-turn-iterations
                               (fn [_ _]
                                 [{:llm-actual {:provider :anthropic :model "claude/opus-5"}}])]

                   (let [turn (first (state/transcript :session-1))]
                     (expect (nil? (get turn "meta_summary")))
                     (expect (nil? (get turn "meta_fallback_note")))))))

;; User report: a stored team card showed its leader with 0 s. Turns before the engine fix
;; stored `duration_ms` 0; their steps still give the time from the start to the newest step end.
(defdescribe
  transcript-legacy-duration-test
  (it "gives an ended turn that stored no time the span to the end of its newest step"
      (with-redefs [persistance/db-list-session-turns
                    (fn [_ _]
                      [{:id "ended" :status :done :duration-ms 0 :created-at (java.util.Date. 1000)}
                       {:id "timed" :status :done :duration-ms 7 :created-at (java.util.Date. 1000)}
                       {:id "live"
                        :status :running
                        :duration-ms 0
                        :created-at (java.util.Date. 1000)}])

                    persistance/db-list-session-turns-iterations
                    (fn [_ ids & _]
                      (zipmap (map str ids)
                              (repeat [{:finished-at (java.util.Date. 61000)}
                                       {:finished-at (java.util.Date. 91000)}])))]

        (let [by-id
              (into {} (map (juxt #(get % "turn_id") identity)) (state/transcript :session-1))]
          (expect (= 90000 (get-in by-id ["ended" "duration_ms"])))
          (expect (= 7 (get-in by-id ["timed" "duration_ms"])))
          (expect (= 0 (get-in by-id ["live" "duration_ms"]))))))
  (it "does not visit steps when a turn has a duration or has not ended"
      (let [visits (atom 0)
            turn {:created-at (java.util.Date. 1000)}
            steps #(map (fn [ms]
                          (swap! visits inc)
                          {:finished-at (java.util.Date. (long ms))})
                        [61000 91000])]
        (doseq [row [(assoc turn :status :done :duration-ms 7)
                     (assoc turn :status :running :duration-ms 0)]]
          (expect (identical? row (#'state/repair-missing-duration row (steps)))))
        (expect (zero? @visits)))))

(defdescribe form-result-error-wire-test
             (it "a form error always surfaces on the wire"
                 (let [[type _ payload]
                       (#'state/chunk->event
                        {:phase :form-result :position 0 :code "rg(...)" :error tool-error})]
                   (expect (= "block.output" type))
                   (expect (= "rg spec has unknown keys: spec." (:error payload))))))

(defdescribe
  turn-progress-wire-event-test
  "Coarse live-progress phases (provider wait, response parse, nested shell/tool
   call) ship as an EPHEMERAL `turn.progress` event (store? false) so a long call
   never leaves the bubble frozen; nothing persists into the durable trace."
  (it "a nested tool-start ships an ephemeral progress event with its precise label"
      (let [[type store? payload]
            (#'state/chunk->event
             {:phase :tool-start :iteration 2 :tool-event {:op :bash :label "clojure -M:test"}})]
        (expect (= "turn.progress" type))
        (expect (false? store?))
        (expect (= {:progress "tool" :iteration 2 :op "bash" :label "clojure -M:test"} payload))))
  (it "provider-call and bash-run project to ephemeral progress events"
      (expect (= ["turn.progress" false {:progress "provider-call" :iteration 1}]
                 (#'state/chunk->event {:phase :provider-call :iteration 1})))
      (expect (= ["turn.progress" false {:progress "bash-run" :iteration 1 :cmd "clojure -M:test"}]
                 (#'state/chunk->event {:phase :bash-run :iteration 1 :cmd "clojure -M:test"}))))
  ;; Regression, issue #120: the progress ticker never said WHY a provider request
  ;; was being made, so an attached client could not tell a tool-result
  ;; continuation from the human's own submit.
  (it "a provider call ships the continuation reason that opened it"
      (expect (= ["turn.progress" false
                  {:progress "provider-call" :iteration 3 :reason "tool-result"}]
                 (#'state/chunk->event {:phase :provider-call :iteration 3 :reason :tool-result}))))
  ;; Regression, reported as "I send and nothing happens for seconds": this marker
  ;; is the ONLY event on the wire between a submit and the first token (measured
  ;; on one machine: 6.4s median to the first painted token, 10.5s at p90, never
  ;; under a second), so a channel that is not told WHO the turn is waiting on can
  ;; only repeat one frozen sentence for the whole wait.
  (it "a provider call names the model the router resolved to"
      (expect
        (= ["turn.progress" false
            {:progress "provider-call" :iteration 1 :reason "user-submit" :model "claude-opus-5"}]
           (#'state/chunk->event
            {:phase :provider-call :iteration 1 :reason :user-submit :model "claude-opus-5"}))))
  (it "response-parse :done does NOT emit a progress event (the parse finished)"
      (let [[type] (#'state/chunk->event {:phase :response-parse :iteration 1 :status :done})]
        (expect (not= "turn.progress" type)))))

(defdescribe provider-retry-wire-event-test
             (it "ships structured retry metadata instead of an opaque detail string"
                 (let [[type store? payload] (#'state/chunk->event
                                              {:phase :provider-retry-reset
                                               :iteration 2
                                               :attempt 1
                                               :max-retries 3
                                               :delay-ms 1000
                                               :error {:type :svar.llm/provider-unavailable
                                                       :message "Provider unavailable"
                                                       :mini-trace ["must not cross the wire"]}
                                               :event {:event/type :llm.routing/provider-retry
                                                       :reason :provider-unavailable
                                                       :provider "openai"
                                                       :model "gpt-x"
                                                       :attempt 1
                                                       :delay-ms 1000}})]
                   (expect (= "provider.retry" type))
                   (expect store?)
                   (expect (= 2 (:iteration payload)))
                   (expect (= {:type :svar.llm/provider-unavailable :message "Provider unavailable"}
                              (:error payload)))
                   (expect (= 1 (:attempt payload)))
                   (expect (= 3 (:max-retries payload)))
                   (expect (= 1000 (:delay-ms payload)))
                   (expect (not (contains? (:error payload) :mini-trace))))))

(defdescribe
  form-event-iteration-wire-test
  ;; THE "live shows reasoning but no code" bug: every streaming chunk carries
  ;; its iteration POSITION under `:iteration`, and that MUST ride the wire
  ;; event — `make-progress-tracker` DROPS any chunk with no iteration, which is
  ;; how `block.started` / `block.output` once lost their forms and the live
  ;; bubble showed reasoning but no code.
  (it "block.started carries its iteration and form index on the wire"
      (let [[type _ payload] (#'state/chunk->event
                              {:phase :form-start :iteration 1 :position 0 :code "import hashlib"})]
        (expect (= "block.started" type))
        (expect (= 1 (:iteration payload)))
        (expect (= 0 (:form-index payload)))))
  (it "block.output carries one canonical stdout payload"
      (let [[type _ payload]
            (#'state/chunk->event
             {:phase :form-result :iteration 3 :position 0 :code "print(42)" :stdout "42"})]
        (expect (= "block.output" type))
        (expect (= {:form-index 0 :code "print(42)" :stdout "42" :silent false}
                   (dissoc payload :iteration)))
        (expect (= 3 (:iteration payload)))))
  (it "ships kebab payload keys as the canonical snake_case wire keys"
      (let [[_ _ started]
            (#'state/chunk->event
             {:phase :form-start :iteration 1 :position 0 :code "x" :svar/tool-call-id "call_1"})

            [_ _ output]
            (#'state/chunk->event
             {:phase :form-result
              :iteration 1
              :position 0
              :code "x"
              :envelope {:started-at-ms 10 :finished-at-ms 25}})

            [_ _ delta]
            (#'state/chunk->event
             {:phase :content :iteration 1 :stream-block-id "t1:prose:1" :stream-delta "hi"})]

        (expect (= {"form_index" 0 "tool_call_id" "call_1"}
                   (select-keys (wire/canonical started) ["form_index" "tool_call_id"])))
        (expect (= 15 (get (wire/canonical output) "duration_ms")))
        (expect (= "t1:prose:1" (get (wire/canonical delta) "block_id")))))
  ;; One form body, one ceiling. The wire carries stdout once and clips that fact at
  ;; the same boundary used for model context and both human channels.
  (it "block.output clips stdout at the form-body ceiling"
      (let [printed
            (apply str (repeat 10000 "x"))

            [_ _ payload]
            (#'state/chunk->event
             {:phase :form-result :iteration 3 :position 0 :code "print(1)" :stdout printed})]

        (expect (= (form/clip-to-wire printed) (:stdout payload)))))
  (it "block.output recovery names the saved block of the live form scope"
      (let [printed
            (apply str (repeat 6000 "printed token "))

            [_ _ payload]
            (binding [toggles/*overrides* {"introspection" true}]
              (#'state/chunk->event
               {:phase :form-result
                :iteration 3
                :position 0
                :scope "t1/i3/f1"
                :svar/tool-call-id "call_A"
                :llm-model "glm-5.3"
                :code "print(1)"
                :stdout printed}))]

        (expect (str/includes? (:stdout payload)
                               "read_session(view=\"blocks\", turn=1, iteration=3, block=1, limit=84000)"))
        (expect (<= (svar/count-tokens "glm-5.3" (:stdout payload)) form/MAX_FORM_OUTPUT_TOKENS))))
  ;; Activity has one event type for both timing classes: live revisions are
  ;; transient but materialized last-one-wins; the settled revision is durable.
  ;; `block.output` owns only the execution result.
  (it "a running form's Activity streams transient and routes on the form position"
      (let [snapshot
            {:state :running
             :counts {:running 1 :succeeded 0 :failed 0 :cancelled 0}
             :rows [{:id "call-1" :sequence 1 :operation "grep" :state :running}]}

            [type store? payload]
            (#'state/chunk->event
             {:phase :form-activity :iteration 3 :position 2 :activity snapshot})]

        (expect (= "block.activity" type))
        (expect (false? store?))
        (expect (= {:form-index 2 :iteration 3 :activity snapshot} payload))))
  (it "ships the settled Activity as durable block.activity and never on block.output"
      (let [snapshot
            {:state :succeeded
             :counts {:running 0 :succeeded 1 :failed 0 :cancelled 0}
             :rows [{:id "call-1" :sequence 1 :operation "grep" :state :succeeded}]}

            [type store? activity-payload]
            (#'state/chunk->event
             {:phase :form-activity :settled? true :iteration 3 :position 2 :activity snapshot})

            [_ output-store? output-payload]
            (#'state/chunk->event
             {:phase :form-result :iteration 3 :position 2 :code "grep(...)" :activity snapshot})]

        (expect (= "block.activity" type))
        (expect store?)
        (expect (= {:form-index 2 :iteration 3 :activity snapshot} activity-payload))
        (expect output-store?)
        (expect (not (contains? output-payload :activity)))))
  (it "reasoning streams as a replayable typed block delta"
      (let [[type store? payload] (#'state/chunk->event
                                   {:phase :reasoning
                                    :iteration 2
                                    :thinking "hmm"
                                    :stream-block-id "t1:reasoning:2"
                                    :stream-delta "hmm"})]
        (expect (= "content.block.delta" type))
        (expect store?)
        (expect (= 2 (:iteration payload)))
        (expect (= "t1:reasoning:2" (:block-id payload)))
        (expect (= "text" (:field payload)))
        (expect (= "hmm" (:text payload)))
        (expect (= 0 (:offset payload)))))
  (it "iteration-final carries :iteration and complete assistant prose on the wire"
      (let [[type _ payload] (#'state/chunk->event
                              {:phase :iteration-final
                               :iteration 5
                               :done true
                               :thinking "t"
                               :assistant-prose " full prose "})]
        (expect (= "iteration.completed" type))
        (expect (= 5 (:iteration payload)))
        (expect (= "full prose" (:assistant-prose payload)))))
  (it "the streaming code preview is a distinct replayable block event"
      (let [[type store? payload] (#'state/chunk->event
                                   {:phase :tool-preview
                                    :iteration 1
                                    :position 0
                                    :code "print(4"
                                    :svar/tool-call-id "call_1"})]
        (expect (= "block.preview" type))
        (expect store?)
        (expect (= 1 (:iteration payload)))
        (expect (= 0 (:form-index payload)))
        (expect (= "print(4" (:code payload)))
        ;; The preview names no tool: there is exactly one, and a
        ;; card's identity is the printed result's own `op`.
        (expect (nil? (:tool_name payload)))
        (expect (= "call_1" (get (wire/canonical payload) "tool_call_id"))))))

(defdescribe iteration-attachment-descriptor-wire-test
             ;; Live `iteration.completed` carries metadata-ONLY attachment descriptors
             ;; (NEVER base64) so a native client (iOS/RN) learns an image was produced and
             ;; lazy-fetches it from the byte endpoint. `:index` is the position in the SAME
             ;; ordered list the byte endpoint serves, so index N always names one artifact.
             (it "omits :attachments when the iteration produced none"
                 (let [[type _ payload]
                       (#'state/chunk->event
                        {:phase :iteration-final :iteration 2 :done true :thinking "t"})]
                   (expect (= "iteration.completed" type))
                   (expect (not (contains? payload :attachments)))))
             ;; User report: an assistant's attachment link had no stable id in the descriptor,
             ;; so tapping its preview link could not identify the artifact to open.
             (it
               "projects lean snake-case descriptors and NEVER leaks base64"
               (with-redefs [state/iteration-attachments
                             (fn [_iid]
                               [{:id "00000000-0000-0000-0000-0000000000f1"
                                 :tool-call-id "call_A"
                                 :kind "image"
                                 :media-type "image/png"
                                 :filename "fig.png"
                                 :size 1234
                                 :base64 "SECRET"}
                                {:tool-call-id nil
                                 :media-type "application/vnd.vis.live+ndjson"
                                 :size 0
                                 :owner {:invocation-id "00000000-0000-0000-0000-0000000000a1"
                                         :activity-id "00000000-0000-0000-0000-0000000000a2"}}])]
                 (let [[_ _ payload] (#'state/chunk->event
                                      {:phase :iteration-final
                                       :iteration 4
                                       :done false
                                       :iteration-id "00000000-0000-0000-0000-0000000000ab"
                                       :attachment-count 2})
                       atts (:attachments payload)]

                   (expect (= 2 (count atts)))
                   (expect (= [0 1] (mapv :index atts)))
                   (expect (= "00000000-0000-0000-0000-0000000000f1" (:attachment_id (first atts))))
                   (expect (not (contains? (second atts) :attachment_id)))
                   ;; Regression #222: persisted live ownership crosses the attachment descriptor boundary.
                   (expect (= {"invocation_id" "00000000-0000-0000-0000-0000000000a1"
                               "activity_id" "00000000-0000-0000-0000-0000000000a2"}
                              (:owner (second atts))))
                   (expect (not (contains? (first atts) :owner)))
                   (expect (= "image/png" (:media_type (first atts))))
                   (expect (= "call_A" (:tool_call_id (first atts))))
                   (expect (= 1234 (:size (first atts))))
                   ;; default kind for the un-kinded second artifact
                   (expect (= "image" (:kind (second atts))))
                   ;; bytes NEVER ride the frame
                   (expect (not (str/includes? (pr-str payload) "SECRET")))
                   (expect (every? #(not (contains? % :base64)) atts))))))

(defdescribe
  broadcast-title-poll-parity-test
  "A sibling-session title update must be STORED on every other registered
   session, so the /poll fallback (which reads the replay ring and never
   registers as a subscriber) delivers the identical frame the live SSE
   client gets. Previously the copy was live-only + gated on `:subscribers`,
   so poll clients silently missed it."
  (it
    "stores the sibling title event on a session with NO subscriber (poll-only)"
    (let [a
          (java.util.UUID/randomUUID)

          b
          (java.util.UUID/randomUUID)

          registry
          @#'state/registry

          saved
          @registry]

      (try
        ;; b carries no :subscribers — exactly a client on the /poll fallback
        ;; keyed the way `sid-key` spells a session: one entry per session, whatever
        ;; spelling the caller holds
        (reset! registry {(str a) {:next-seq 0} (str b) {:next-seq 0}})
        (#'state/broadcast-title-event! a "Tidal Forces")
        (let [a-events
              (replay/events-since a 0)

              b-events
              (replay/events-since b 0)]

          ;; the titled session keeps its own stored event
          (expect (= 1 (count a-events)))
          (expect (= "session.title_updated" (get (first a-events) "type")))
          ;; the sibling (poll-only) session ALSO has it stored → /poll sees it
          (expect (= 1 (count b-events)))
          (expect (= "session.title_updated" (get (first b-events) "type")))
          ;; `session_id` ALWAYS names the ring the event was appended to — the
          ;; foreign copy names its subject separately. Re-stamping `session_id`
          ;; here handed a's high seq to b's per-session cursor on both ends of
          ;; the session SSE stream and silently killed b's live stream.
          (expect (= (str b) (get (first b-events) "session_id")))
          (expect (= (str a) (get (first b-events) "titled_session_id")))
          (expect (nil? (get (first a-events) "titled_session_id"))))
        (finally (reset! registry saved))))))

(defdescribe canonical-answer-content-test
             (it "normalizes Markdown to one prose block"
                 (let [blocks (#'state/answer-content {:answer "## hello"})]
                   (expect (= 1 (count blocks)))
                   (expect (= "prose" (get-in blocks [0 "type"])))
                   (expect (= "## hello" (get-in blocks [0 "markdown"]))))))

(defdescribe
  list-turns-dedup-test
  "The live overlay and durable row share one turn id. A running durable placeholder
   yields to the live paint; a settled durable row replaces it exactly."
  (it
    "prefers the settled durable row with the same id"
    (let [sid
          (str (random-uuid))

          tid
          (str (random-uuid))

          registry
          @#'state/registry

          saved
          @registry]

      (try (reset! registry {sid {:next-seq 0
                                  :turn-order [tid]
                                  :turns {tid {:turn_id tid
                                               :session_id sid
                                               :status "completed"
                                               :request "hello"
                                               :content
                                               [{"id" "live" "type" "prose" "markdown" "hi"}]}}}})
           (with-redefs [persistance/db-list-session-turns
                         (fn [_ _]
                           [{:id tid
                             :status :success
                             :user-request "hello"
                             :content [{"id" "stored" "type" "prose" "markdown" "hi"}]
                             :iteration-count 2
                             :created-at (java.util.Date. 1010)}])]
             (let [turns (state/list-turns sid)]
               (expect (= 1 (count turns)))
               (expect (= tid (get (first turns) "turn_id")))
               (expect (= "hello" (get (first turns) "request")))
               (expect (not (contains? (first turns) "id")))
               (expect (not (contains? (first turns) "user_request")))
               (expect (= 2 (get (first turns) "iteration_count")))
               (expect (= "stored" (get-in (first turns) ["content" 0 "id"])))))
           (finally (reset! registry saved)))))
  ;; SDK CI 34405863589: persisted completion is not a Council activation barrier.
  (it "keeps the runtime running after history settles until gateway completion"
      (let [sid
            "council-finishing"

            tid
            "turn-1"

            registry
            (atom {sid {:turn-order [tid]
                        :current-turn tid
                        :council {:activation-id "active" :input-state (atom {})}
                        :turns {tid {:turn_id tid
                                     :session_id sid
                                     :status "running"
                                     :cancel-token (cancellation/cancellation-token)}}}})]

        (with-redefs-fn {#'state/registry registry
                         #'lp/db-info (constantly nil)
                         #'persistance/db-list-session-turns
                         (fn [_ _]
                           [{:id tid :status :success :content []}])
                         #'persistance/db-list-turns-attachments (constantly {})}
          (fn []
            (expect (= "completed" (get (first (state/list-turns sid)) "status")))
            (expect (= "streaming" (get (state/get-turn sid tid) "status")))
            (expect (= "active" (get-in @registry [sid :council :activation-id])))
            (#'state/finish-turn! sid tid {:status "completed"})
            (expect (= "completed" (get (state/get-turn sid tid) "status")))
            (expect (nil? (get-in @registry [sid :council])))))))
  (it "prefers the live paint while the same durable row is running"
      (let [sid
            (str (random-uuid))

            tid
            (str (random-uuid))

            registry
            @#'state/registry

            saved
            @registry]

        (try
          (reset! registry {sid {:next-seq 0
                                 :turn-order [tid]
                                 :turns {tid {:turn_id tid
                                              :session_id sid
                                              :status "running"
                                              :request "live request"
                                              :content
                                              [{"id" "live" "type" "prose" "markdown" "now"}]}}}})
          (with-redefs [persistance/db-list-session-turns
                        (fn [_ _]
                          [{:id tid :status :running :user-request "stored request" :content []}])]
            (let [turn (first (state/list-turns sid))]
              (expect (= "streaming" (get turn "status")))
              (expect (= "live request" (get turn "request")))))
          (finally (reset! registry saved))))))

;; Regression, issue td-75dad4: trace lookup used a second identity and could
;; resolve a settled execution to no iterations.
(defdescribe canonical-turn-trace-id-test
             (it "reads the persisted trace by the submitted turn id"
                 (let [sid
                       (random-uuid)

                       tid
                       (random-uuid)]

                   (with-redefs [lp/db-info
                                 (constantly :db)

                                 persistance/db-read-turn-trace
                                 (fn [_ turn-id before revision]
                                   (expect (= tid turn-id))
                                   (expect (nil? before))
                                   (expect (nil? revision))
                                   {:iterations [{:id (random-uuid) :forms [{:src "attach(page)"}]}]})

                                 persistance/db-list-iterations-attachments-meta
                                 (constantly {})]

                     (expect (= "attach(page)"
                                (get-in (state/turn-trace sid tid) [0 "forms" 0 "src"])))))))

(defdescribe
  list-queued-turns-test
  "`GET /turns?status=queued` is a poll: a tray asks it every few seconds only to
  learn whether anything is waiting. It must therefore return the queued overlay
  rows and NOTHING else — no completed history, and no DB hydration at all."
  (it
    "returns only queued rows and never touches turn-history persistence"
    (let [sid
          (java.util.UUID/randomUUID)

          registry
          @#'state/registry

          saved
          @registry]

      (try (reset! registry {(str sid) {:next-seq 0
                                        :turn-order ["done" "waiting"]
                                        :turns {"done" {:turn_id "done"
                                                        :session_id (str sid)
                                                        :status "completed"
                                                        :request "already answered"
                                                        :content
                                                        [{"id" "b1" "type" "prose" "markdown" "hi"}]
                                                        :started_at 1000}
                                                "waiting" {:turn_id "waiting"
                                                           :session_id (str sid)
                                                           :status "queued"
                                                           :request "next please"
                                                           :queued_at 2000}}}})
           (with-redefs [persistance/db-list-session-turns
                         (fn [_ _]
                           (throw (ex-info "queued poll must not hydrate history" {})))]
             (let [turns (state/list-queued-turns sid)]
               (expect (= 1 (count turns)))
               (expect (= "waiting" (get (first turns) "turn_id")))
               (expect (= "queued" (get (first turns) "status")))))
           (finally (reset! registry saved)))))
  (it "keeps execution inputs and the settings snapshot out of every turn view"
      ;; A queued turn keeps its engine options. Their settings snapshot holds secret values.
      (let [sid
            (java.util.UUID/randomUUID)

            registry
            @#'state/registry

            saved
            @registry

            secret
            "kb-token-never-on-the-wire"

            execution-keys
            ["engine_opts" "messages" "extra_body" "turn_features" "reasoning_default"]]

        (try (reset! registry {(str sid) {:next-seq 0
                                          :turn-order ["waiting"]
                                          :turns {"waiting"
                                                  {:turn_id "waiting"
                                                   :session_id (str sid)
                                                   :status "queued"
                                                   :request "next please"
                                                   :queued_at 2000
                                                   :engine-opts {:settings-snapshot
                                                                 {"graphify_kb_token" secret}}
                                                   :messages [{:role "user" :content "next please"}]
                                                   :extra-body {"metadata" {"note" secret}}
                                                   :turn-features {"plan" true}
                                                   :reasoning-default "high"}}}})
             (with-redefs [lp/db-info
                           (constantly nil)

                           persistance/db-list-session-turns
                           (constantly [])

                           persistance/db-read-session-turn
                           (constantly nil)]

               (let [queued
                     (state/list-queued-turns sid)

                     listed
                     (state/list-turns sid)

                     single
                     (state/get-turn sid "waiting")]

                 (expect (= ["waiting"] (mapv #(get % "turn_id") queued)))
                 (expect (= ["waiting"] (mapv #(get % "turn_id") listed)))
                 (expect (= "next please" (get single "request")))
                 (expect (not (str/includes? (pr-str [queued listed single]) secret)))
                 (doseq [view (concat queued listed [single])]
                   (expect (not-any? #(contains? view %) execution-keys)))))
             (finally (reset! registry saved))))))

(defdescribe
  turn-attachments-test
  "The bytes of a user's images must be reachable from the GATEWAY, not only from
   the device that sent them: an app restart (or a second device) mid-turn has no
   other source, because the live rail ships byte-free chips and the persisted
   row does not exist until the turn lands."
  (it "serves an in-flight turn's inline attachments in the canonical wire shape"
      (let [sid
            (str (java.util.UUID/randomUUID))

            registry
            @#'state/registry

            saved
            @registry]

        (try (reset! registry {sid {:next-seq 0
                                    :turn-order ["t1"]
                                    :turns {"t1" {:turn_id "t1"
                                                  :session_id sid
                                                  :status "running"
                                                  :request "look at this"
                                                  :attachments [{:filename "shot.png"
                                                                 :media-type "image/png"
                                                                 :base64 "QUJD"
                                                                 :size 3}]}}}})
             (let [rows (state/turn-attachments sid "t1")]
               (expect (= 1 (count rows)))
               (expect (= "shot.png" (get (first rows) "filename")))
               (expect (= "image/png" (get (first rows) "media_type")))
               (expect (= "QUJD" (get (first rows) "base64"))))
             (finally (reset! registry saved)))))
  (it
    "keeps distinct image references with the same filename in live bytes and queue previews"
    (let [sid
          (str (java.util.UUID/randomUUID))

          registry
          @#'state/registry

          saved
          @registry

          images
          [{:filename "clipboard.png"
            :media-type "image/png"
            :base64 "QUJD"
            :reference "[IMAGE #2]"}
           {:filename "clipboard.png"
            :media-type "image/png"
            :base64 "REVG"
            :reference "[IMAGE #5]"}]]

      (try (reset! registry {sid {:turns {"t1" {:turn_id "t1"
                                                :session_id sid
                                                :status "queued"
                                                :request "Compare [IMAGE #5] and [IMAGE #2]"
                                                :attachments images}}}})
           (let [rows
                 (state/turn-attachments sid "t1")

                 previews
                 (#'state/attachment-previews "Compare [IMAGE #5] and [IMAGE #2]" images nil)]

             (expect (= ["[IMAGE #2]" "[IMAGE #5]"] (mapv #(get % "reference") rows)))
             (expect (= ["QUJD" "REVG"] (mapv #(get % "base64") rows)))
             (expect (= ["[IMAGE #2]" "[IMAGE #5]"] (mapv :reference previews)))
             (expect (every? #(not (contains? % :base64)) previews))
             (expect (= 2
                        (count (#'state/attachment-previews
                                ""
                                (conj images (dissoc (first images) :reference))
                                nil)))))
           (finally (reset! registry saved)))))
  (it "falls back to the attachment store for a turn that has already landed"
      (let [sid
            (str (java.util.UUID/randomUUID))

            registry
            @#'state/registry

            saved
            @registry]

        (try (reset! registry {sid {:next-seq 0 :turns {}}})
             (with-redefs [persistance/db-list-turns-attachments
                           (fn [_ ids & _]
                             {(str (first ids))
                              [{:filename "landed.png" :media-type "image/png" :base64 "REVG"}]})]
               (let [rows (state/turn-attachments sid "t9")]
                 (expect (= 1 (count rows)))
                 (expect (= "landed.png" (get (first rows) "filename")))
                 (expect (= "REVG" (get (first rows) "base64")))))
             (finally (reset! registry saved)))))
  (it "answers the stored recording, not the upload, once the turn has stored it"
      ;; Session 1fb27f24: the Companion read the 27.4 MB upload of a finished turn
      ;; and showed no duration, because the registry still held that upload.
      (let [sid
            (str (java.util.UUID/randomUUID))

            registry
            @#'state/registry

            saved
            @registry]

        (try (reset! registry {sid {:next-seq 0
                                    :turn-order ["t1"]
                                    :turns {"t1" {:turn_id "t1"
                                                  :session_id sid
                                                  :status "error"
                                                  :attachments [{:filename "memo.m4a"
                                                                 :media-type "audio/mp4"
                                                                 :base64 "QUJD"
                                                                 :size 3}]}}}})
             (with-redefs [persistance/db-list-turns-attachments
                           (fn [_ ids & _]
                             {(str (first ids)) [{:id "a1"
                                                  :filename "memo.m4a"
                                                  :media-type "audio/mp4"
                                                  :size 2
                                                  :duration 1.5}]})]
               (expect (= [["a1" 1.5 nil]]
                          (mapv #(mapv % ["id" "duration" "base64"])
                                (state/turn-attachments sid "t1" {:inline-limit -1})))))
             (finally (reset! registry saved)))))
  (it
    "finds a stored attachment by its id when the landed turn still holds its upload"
    ;; Session 1b75d634: the desktop app asked for the stored id of a phone picture and
    ;; got 404, because the upload copy matched no id and stopped the search.
    (let [sid
          (str (java.util.UUID/randomUUID))

          registry
          @#'state/registry

          saved
          @registry]

      (try (reset! registry {sid {:turns {"t9" {:turn_id "t9"
                                                :session_id sid
                                                :status "completed"
                                                :request "[IMAGE #1] look"
                                                :attachments [{:filename "photo.jpg"
                                                               :media-type "image/jpeg"
                                                               :base64 "QUJD"
                                                               :reference "[IMAGE #1]"}]}}}})
           (with-redefs [persistance/db-list-turns-attachments
                         (fn [_ ids & _]
                           {(str (first ids))
                            [{:id "a1" :filename "photo.jpg" :media-type "image/jpeg" :size 3}]})]
             (expect (= "a1" (get (state/turn-attachment sid "t9" "a1") "id"))))
           (finally (reset! registry saved)))))
  (it
    "serves a sent queued message's files from the step that stored them"
    (let [sid
          (str (java.util.UUID/randomUUID))

          registry
          @#'state/registry

          saved
          @registry

          asked
          (atom [])]

      (try
        (reset! registry {sid {:next-seq 0
                               :turn-order ["r0"]
                               :turns
                               {"r0"
                                {:turn_id "r0" :session_id sid :status "running" :request "run"}
                                "q1" {:turn_id "q1"
                                      :session_id sid
                                      :status "sent"
                                      :into_turn_id "r0"
                                      :iteration 2
                                      :request "look"}}}})
        (with-redefs [persistance/db-list-queued-turn-attachments
                      (fn [_ ids]
                        (swap! asked conj (vec ids))
                        {"q1"
                         [{:id "a1" :filename "chart.png" :media-type "image/png" :base64 "REVG"}]})

                      persistance/db-list-turns-attachments
                      (fn [_ ids & _]
                        {(str (first ids))
                         [{:filename "other.png" :media-type "image/png" :base64 "T1RI"}]})]

          (let [rows (state/turn-attachments sid "q1")]
            (expect (= ["chart.png"] (mapv #(get % "filename") rows)))
            (expect (= "REVG" (get (first rows) "base64")))
            (expect (= [["q1"]] @asked))))
        (finally (reset! registry saved)))))
  (it "serves a sent queued message's files after the gateway forgets its receipt"
      (let [sid
            (str (java.util.UUID/randomUUID))

            registry
            @#'state/registry

            saved
            @registry]

        (try (reset! registry {sid {:next-seq 0 :turns {}}})
             (with-redefs [persistance/db-list-turns-attachments
                           (fn [_ _ & _]
                             {})

                           persistance/db-list-queued-turn-attachments
                           (fn [_ ids]
                             {(str (first ids)) [{:id "a1"
                                                  :filename "chart.png"
                                                  :media-type "image/png"
                                                  :base64 "REVG"}]})]

               (let [rows (state/turn-attachments sid "q1")]
                 (expect (= ["chart.png"] (mapv #(get % "filename") rows)))
                 (expect (= "REVG" (get (first rows) "base64")))))
             (finally (reset! registry saved)))))
  ;; Regression, issue #1: an image sent from the TUI painted only a filename
  ;; chip in the companion's live user bubble - the picture appeared only after
  ;; the turn landed and the session was reloaded. The TUI authors a message that
  ;; merely NAMES the file (a `vis-image` fence around an absolute path), so the
  ;; gateway holds no inline `:attachments`, and the engine's stored bytes are
  ;; keyed by its own session-turn soul id and do not exist until the turn lands:
  ;; both existing arms missed, and this endpoint answered `[]`.
  (it
    "serves the images a turn's own request TEXT names, before the turn lands"
    (let [sid
          (str (java.util.UUID/randomUUID))

          dir
          (str (java.nio.file.Files/createTempDirectory
                 "vis-turn-attachments"
                 (into-array java.nio.file.attribute.FileAttribute [])))

          png
          (java.io.File. dir "clipboard-2026-08-07-104042.png")

          pixels
          (.decode (java.util.Base64/getDecoder)
                   (str "iVBORw0KGgoAAAANSUhEUgAAAAEAAAABCAYAAAAfFcSJAAAADUlEQVR4"
                        "2mP8z8BQDwAEhQGAhKmMIQAAAABJRU5ErkJggg=="))

          registry
          @#'state/registry

          saved
          @registry]

      (try (java.nio.file.Files/write (.toPath png)
                                      ^bytes pixels
                                      (into-array java.nio.file.OpenOption []))
           (reset! registry {sid {:next-seq 0
                                  :turn-order ["t5"]
                                  :turns {"t5" {:turn_id "t5"
                                                :session_id sid
                                                :status "running"
                                                :workspace {:root dir}
                                                :request (str "look at this\n\n```vis-image\n"
                                                              (.getAbsolutePath png)
                                                              "\n```")}}}})
           (let [rows (state/turn-attachments sid "t5")]
             (expect (= 1 (count rows)))
             (expect (= "clipboard-2026-08-07-104042.png" (get (first rows) "filename")))
             (expect (= "image/png" (get (first rows) "media_type")))
             (expect (= (.encodeToString (java.util.Base64/getEncoder) pixels)
                        (get (first rows) "base64")))
             (expect (= "user" (get (first rows) "source")))
             (expect (= "both" (get (first rows) "audience"))))
           (finally (reset! registry saved) (.delete png))))))

(defdescribe
  session-artifacts-test
  "A client's gallery used to be derived from the transcript rows it happened to
   hold. The transcript is read newest-page-first, so a long session listed only
   the artifacts the reader had already scrolled back to. This index answers the
   WHOLE session without reading any payload."
  (it
    "indexes every produced artifact with the turn that made it"
    (let [sid
          (java.util.UUID/randomUUID)

          turns
          [{:id "soul-0"} {:id "soul-1"} {:id "soul-2"}]

          full-reads
          (atom 0)

          att
          (fn [m]
            (merge {:kind "image" :media-type "image/png" :audience "both" :size 10 :position 0}
                   m))]

      (with-redefs-fn {#'lp/db-info (constantly ::db)
                       #'persistance/db-list-session-turns (fn [_ _]
                                                             (swap! full-reads inc)
                                                             turns)
                       #'persistance/db-list-session-turns-meta (fn [_ _] turns)
                       #'persistance/db-list-session-attachments-meta
                       (fn [_ _]
                         [;; A user's own uploaded image: no iteration, not an artifact the
                          ;; model produced.
                          (att {:filename "upload.png" :turn-soul-id "soul-0" :iteration-id nil})
                          (att {:filename "second.png"
                                :turn-soul-id "soul-0"
                                :iteration-id "i1"
                                :tool-call-id "call_B"})
                          (att {:filename "first.png"
                                :turn-soul-id "soul-0"
                                :iteration-id "i1"
                                :tool-call-id "call_A"})
                          ;; Model-only: absent from the byte endpoint, so absent here.
                          (att {:filename "hidden.png"
                                :audience "model"
                                :turn-soul-id "soul-2"
                                :iteration-id "i9"
                                :tool-call-id "call_C"})
                          (att {:filename "late.png"
                                :turn-soul-id "soul-2"
                                :iteration-id "i9"
                                :tool-call-id "call_D"
                                :version 3})])}
        (fn []
          (let [rows (state/session-artifacts sid)]
            (expect (= ["first.png" "second.png" "late.png"] (mapv :filename rows)))
            ;; The turn ordinal is counted from the START of the session, so a
            ;; client never has to hold the earlier pages to name it.
            (expect (= [1 1 3] (mapv :turn rows)))
            ;; The turn ID lets an SDK program take the files of one turn without
            ;; a second read that maps an ordinal to a turn.
            (expect (= ["soul-0" "soul-0" "soul-2"] (mapv :turn_id rows)))
            ;; `(tool_call_id, position)` is the byte endpoint's own order, so
            ;; index N names the same artifact everywhere — and that endpoint drops
            ;; model-only rows BEFORE it numbers what is left, so `late.png` is i9's
            ;; index 0 even though `hidden.png` sorts ahead of it.
            (expect (= [0 1 0] (mapv :index rows)))
            (expect (= ["i1" "i1" "i9"] (mapv :iteration_id rows)))
            (expect (= 3 (:version (last rows))))
            (expect (zero? @full-reads)))))))
  (it "is empty, never an exception, when the read fails"
      (with-redefs-fn {#'lp/db-info (constantly ::db)
                       #'persistance/db-list-session-turns-meta (fn [_ _]
                                                                  (throw (ex-info "nope" {})))}
        (fn []
          (expect (= [] (state/session-artifacts (java.util.UUID/randomUUID))))))))

(defdescribe transcript-page-encoding-test
  (it "encodes each retained step once and carries its exact enriched JSON bytes"
      (let [turn {:id "t1" :user-request "Question" :status "done"}
            iterations [{:id "i1" :position 1 :assistant-prose "Zażółć 😀"}
                        {:id "i2" :position 2 :assistant-prose "Quote: \"\n"}]
            encode wire/write-canonical-json!
            encoded (atom [])
            count-steps (fn [value]
                          (->> (tree-seq coll? seq value)
                               (keep #(when (map? %) (get % "id")))
                               (filter #{"i1" "i2"})))
            page (with-redefs [lp/db-info (constantly ::db)
                               persistance/db-session-turn-window (turn-window [turn])
                               persistance/db-read-session-turns (rows-by-id [turn])
                               persistance/db-list-turns-attachments (constantly {})
                               persistance/db-list-session-turn-iterations (constantly iterations)
                               persistance/db-list-iterations-attachments-meta
                               (constantly {"i1" [{:kind "image" :filename "chart.png" :media-type "image/png"
                                                  :audience "both" :position 0 :size 9}]})
                               wire/write-canonical-json! (fn [out value]
                                                            (swap! encoded into (count-steps value))
                                                            (encode out value))]
                   (with-redefs-fn {#'state/TRANSCRIPT_PAGE_MAX_BYTES (delay 1)}
                     #(state/transcript-page "s1" {:limit 1 :iteration-limit 8 :retain-json? true})))
            row (first (:turns page))
            json (first (:turns-json page))
            before (wire/canonical-json-str row)
            utf8-size (fn [^String text] (alength (.getBytes text java.nio.charset.StandardCharsets/UTF_8)))]
        (expect (= {"i1" 1 "i2" 1} (frequencies @encoded)))
        (expect (= "chart.png" (get-in row ["iterations" 0 "attachments" 0 "filename"])))
        (expect (= row (wire/parse-json json)))
        (expect (= (utf8-size before) (utf8-size json)))
        (expect (= 0 (:offset page)) "The turn crossing the byte limit is kept"))))

(defdescribe
  transcript-iteration-window-test
  (it
    "hydrates only recent steps and leaves complete history available"
    (let [sid
          (random-uuid)

          tid
          (random-uuid)

          seen
          (atom [])

          iterations
          (mapv (fn [n]
                  {:id (str "i" n)
                   :position n
                   :assistant-prose (str "Step " n)
                   :forms [{:code (apply str (repeat 10000 "x"))}]})
                (range 1 101))]

      (with-redefs-fn {#'lp/db-info (constantly ::db)
                       #'persistance/db-list-session-turns
                       (fn [_ _]
                         [{:id tid :status "done" :content [{:type "prose" :markdown "Ready"}]}])
                       #'persistance/db-session-turn-window (turn-window [{:id tid :status "done" :content [{:type "prose" :markdown "Ready"}]}])
                       #'persistance/db-read-session-turns
                       (rows-by-id
                         [{:id tid :status "done" :content [{:type "prose" :markdown "Ready"}]}])
                       #'persistance/db-list-turns-attachments (fn [_ _]
                                                                 {})
                       #'persistance/db-list-session-turn-iterations (fn [_ _]
                                                                       iterations)
                       #'persistance/db-list-iterations-attachments-meta (fn [_ _]
                                                                           {})
                       #'state/with-display-iteration (fn [row]
                                                        (swap! seen conj (:position row))
                                                        row)}
        (fn []
          ;; Turn paging alone still sent every tool step during a session switch.
          (let [page
                (state/transcript-page sid {:limit 2 :iteration-limit 8})

                row
                (first (:turns page))]

            (expect (= (vec (range 93 101)) @seen))
            (expect (= 92 (get row "iterations_offset")))
            (expect (= 100 (get row "iterations_total")))
            (expect (= 8 (count (get row "iterations"))))
            (expect (= "Ready" (get-in row ["content" 0 "markdown"])))
            (expect (< (count (wire/json-str page)) 100000)))
          ;; One large tool result must not defeat the recent-step count limit.
          (doseq [at [98 99]]
            (with-redefs [persistance/db-list-session-turn-iterations (fn [_ _]
                                                                        (assoc-in iterations
                                                                          [at :forms 0 :code]
                                                                          (apply str
                                                                            (repeat 1000000 "x"))))]
              (let [row (first (:turns (state/transcript-page sid {:limit 2 :iteration-limit 8})))]
                (expect (= (inc at) (get row "iterations_offset")))
                (expect (= (- 99 at) (count (get row "iterations"))))
                (expect (= "Ready" (get-in row ["content" 0 "markdown"])))
                (expect (< (count (wire/json-str row)) 20000)))))
          ;; Recent-step pages must not fill the old multi-megabyte page budget.
          (let [rows (mapv (fn [_]
                             {:id (random-uuid)
                              :status "done"
                              :content [{:type "prose" :markdown "Ready"}]})
                           (range 10))]
            (with-redefs [persistance/db-list-session-turns (fn [_ _]
                                                              rows)
                          persistance/db-session-turn-window (turn-window rows)
                          persistance/db-read-session-turns (rows-by-id rows)]

              (let [page (state/transcript-page sid {:limit 24 :iteration-limit 8})]
                (expect (= 4 (count (:turns page))))
                (expect (= 6 (:offset page)))
                (expect (:has-more page)))))
          ;; A malformed trace must not hide a persisted answer.
          (with-redefs-fn {#'state/with-display-iteration (fn [_]
                                                            (throw (ex-info "Invalid trace" {})))}
            #(expect (= "Ready"
                        (get-in (state/transcript-page sid {:limit 2 :iteration-limit 8})
                                [:turns 0 "content" 0 "markdown"]))))
          (reset! seen [])
          (let [full (first (state/transcript sid))]
            (expect (= 100 (count (get full "iterations"))))
            (expect (nil? (get full "iterations_offset")))))))))

(defdescribe
  transcript-page-test
  "The transcript window exists so a client never pays for history it will not
   paint: a long session is tens of megabytes and nearly all of that cost is
   per-turn hydration. The window must therefore be sliced BEFORE hydration,
   and the cursor must be an index — `:position` is neither unique nor
   monotonic in real sessions, so it cannot page anything."
  (it
    "hydrates ONLY the requested window and reports the full total"
    (let [sid
          (java.util.UUID/randomUUID)

          rows
          (mapv (fn [n]
                  {:id (str "turn-" n) :position 1})
                (range 10))

          hydrated
          (atom [])]

      (with-redefs-fn {#'lp/db-info (constantly ::db)
                       #'persistance/db-list-session-turns (fn [_ _]
                                                             rows)
                       #'persistance/db-session-turn-window (turn-window rows)
                       #'persistance/db-read-session-turns (rows-by-id rows)
                       #'persistance/db-list-turns-attachments (fn [_ ids]
                                                                 (zipmap ids (repeat [])))
                       #'state/transcript-turn (fn [_db _att row]
                                                 (swap! hydrated conj (:id row))
                                                 {:turn_id (:id row)})}
        (fn []
          ;; Newest page: no offset given, so the window is the LAST `limit` rows.
          (let [page (state/transcript-page sid {:limit 3})]
            (expect (= ["turn-7" "turn-8" "turn-9"] (mapv #(get % "turn_id") (:turns page))))
            (expect (= 10 (:total page)))
            (expect (= 7 (:offset page)))
            (expect (:has-more page))
            ;; The saving IS this: seven older turns were never hydrated. A
            ;; windowed page hydrates NEWEST-first so the byte budget can stop
            ;; early, so that is the order the rows are visited in.
            (expect (= ["turn-9" "turn-8" "turn-7"] @hydrated)))
          ;; Paging backwards from that window reaches the very beginning.
          (reset! hydrated [])
          (let [page (state/transcript-page sid {:offset 0 :limit 7})]
            (expect (= "turn-0" (get (first (:turns page)) "turn_id")))
            (expect (= "turn-6" (get (last (:turns page)) "turn_id")))
            (expect (= 0 (:offset page)))
            (expect (not (:has-more page)))
            (expect (= 7 (count @hydrated))))
          ;; No window asked for = the whole transcript, so an older client that
          ;; sends no params still gets exactly what it always got.
          (expect (= 10 (count (:turns (state/transcript-page sid {})))))
          ;; A cursor past the end is clamped, never an exception or a wrap-around.
          (let [page (state/transcript-page sid {:offset 99999 :limit 5})]
            (expect (= [] (:turns page)))
            (expect (= 10 (:offset page)))
            (expect (:has-more page)))))))
  (it "caps a WINDOWED page in BYTES, dropping the oldest rows and raising the offset"
      ;; Turn COUNT does not bound bytes: one real 38-turn session encodes its
      ;; newest 24 turns to 9.5 MB because a single turn carried a 5 MB tool
      ;; result. A page that big is the cost paging exists to avoid.
      (let [sid
            (java.util.UUID/randomUUID)

            rows
            (mapv (fn [n]
                    {:id (str "turn-" n) :position 1})
                  (range 10))

            hydrated
            (atom [])]

        (with-redefs-fn {#'lp/db-info (constantly ::db)
                         #'persistance/db-list-session-turns (fn [_ _]
                                                               rows)
                         #'persistance/db-session-turn-window (turn-window rows)
                         #'persistance/db-read-session-turns (rows-by-id rows)
                         #'persistance/db-list-turns-attachments (fn [_ ids]
                                                                   (zipmap ids (repeat [])))
                         (ns-resolve 'com.blockether.vis.internal.gateway.state
                                     'TRANSCRIPT_PAGE_MAX_BYTES)
                         (delay 2000)
                         #'state/transcript-turn (fn [_db _att row]
                                                   (swap! hydrated conj (:id row))
                                                   {:turn_id (:id row)
                                                    :text (apply str (repeat 900 "x"))})}
          (fn []
            (let [page (state/transcript-page sid {:limit 10})]
              ;; ~930 encoded bytes per row against a 2000-byte budget: two rows
              ;; fit and the third busts it. The buster is KEPT — deferring it
              ;; silently swallowed the newest turn carrying a user image, so a
              ;; re-entered session painted no image at all.
              (expect (= ["turn-7" "turn-8" "turn-9"] (mapv #(get % "turn_id") (:turns page))))
              (expect (= 10 (:total page)))
              ;; The dropped rows raise the offset — which is exactly where the
              ;; client's next `load earlier` resumes, so nothing is skipped.
              (expect (= 7 (:offset page)))
              (expect (:has-more page))
              ;; Newest-first hydration: the seven rows older than the buster are
              ;; never hydrated at all.
              (expect (= ["turn-9" "turn-8" "turn-7"] @hydrated)))
            (reset! hydrated [])
            ;; NO window asked for is the TUI's whole-transcript read: never
            ;; budgeted, or resuming the TUI would silently lose history.
            (let [page (state/transcript-page sid {})]
              (expect (= 10 (count (:turns page))))
              (expect (= 0 (:offset page)))
              (expect (not (:has-more page))))))))
  (it
    "keeps one row even when that row alone busts the budget, so paging always advances"
    (let [sid
          (java.util.UUID/randomUUID)

          rows
          (mapv (fn [n]
                  {:id (str "turn-" n) :position 1})
                (range 10))]

      (with-redefs-fn {#'lp/db-info (constantly ::db)
                       #'persistance/db-list-session-turns (fn [_ _]
                                                             rows)
                       #'persistance/db-session-turn-window (turn-window rows)
                       #'persistance/db-read-session-turns (rows-by-id rows)
                       #'persistance/db-list-turns-attachments (fn [_ ids]
                                                                 (zipmap ids (repeat [])))
                       (ns-resolve 'com.blockether.vis.internal.gateway.state
                                   'TRANSCRIPT_PAGE_MAX_BYTES)
                       (delay 100)
                       #'state/transcript-turn (fn [_db _att row]
                                                 {:turn_id (:id row)
                                                  :text (apply str (repeat 900 "x"))})}
        (fn []
          ;; An empty page would strand the client: it would fetch forever and
          ;; paint nothing.
          (let [page (state/transcript-page sid {:limit 5})]
            (expect (= ["turn-9"] (mapv #(get % "turn_id") (:turns page))))
            (expect (= 9 (:offset page)))
            (expect (:has-more page)))
          ;; And the page BEFORE it advances by one too, so a walk terminates.
          (let [page (state/transcript-page sid {:offset 4 :limit 5})]
            (expect (= ["turn-8"] (mapv #(get % "turn_id") (:turns page))))
            (expect (= 8 (:offset page)))))))))

(defdescribe
  newest-answer-text-test
  "A banner raised from POLLING has no turn id to ask about: the desktop app
   compares session rows and then asks what the newest answer SAID. That read is
   one turn wide, and a Council turn is never the answer it is about."
  (it "projects the newest settled turn, and never a Council one"
      (let [sid
            (java.util.UUID/randomUUID)

            rows
            (mapv (fn [n]
                    {:id (str "turn-" n) :position 1})
                  (range 3))

            answer-of
            (fn [kind]
              (with-redefs-fn {#'lp/db-info (constantly ::db)
                               #'persistance/db-list-session-turns (fn [_ _]
                                                                     rows)
                               #'persistance/db-session-turn-window (turn-window rows)
                               #'persistance/db-read-session-turns (rows-by-id rows)
                               #'persistance/db-list-turns-attachments (fn [_ ids]
                                                                         (zipmap ids (repeat [])))
                               #'state/transcript-turn
                               (fn [_db _att row]
                                 {:turn_id (:id row)
                                  :request_kind kind
                                  :content [{:type "prose"
                                             :markdown (str "Shipped " (:id row) ".")}]})}
                (fn []
                  (state/newest-answer-text sid))))]

        (expect (= "Shipped turn-2." (answer-of "user")))
        (expect (nil? (answer-of "council"))))))

(defdescribe
  queued-update-payload-test
  "Editing a queued request must also edit the provider message payload;
  otherwise the drained queued turn answers the pre-edit prompt."
  (it "replaces the last user message content"
      (let [messages [{:role "system" :content "rules"} {:role "user" :content "old prompt"}
                      {:role "assistant" :content "old answer"}
                      {:role "user" :content "queued old"}]]
        (expect (= [{:role "system" :content "rules"} {:role "user" :content "old prompt"}
                    {:role "assistant" :content "old answer"} {:role "user" :content "queued new"}]
                   (#'state/replace-last-user-message-content messages "queued new"))))))

(defdescribe
  mirror-turn-row-test
  "A turn running in a sibling process materializes under the producer's canonical
   id and settles that same row."
  (let [reg
        @#'state/registry

        sid
        (str (random-uuid))]

    (it
      "materializes a running row on turn.started, terminal on turn.completed"
      (try (swap! reg assoc sid {:next-seq 0})
           (#'state/ingest-mirrored-event!
            sid
            false
            {"type" "turn.started" "turn_id" "T1" "request" "hello world" "started_at" 777})
           (let [started (get @reg sid)]
             (expect (= "T1" (:current-turn started)))
             (expect (= ["T1"] (:turn-order started)))
             (expect (= "running" (get-in started [:turns "T1" :status])))
             (expect (= "hello world" (get-in started [:turns "T1" :request])))
             ;; The turn row owns its replay boundary. Channels must not scan
             ;; the event ring to rediscover the matching turn.started event.
             (expect (= 1 (get-in started [:turns "T1" :event_start_seq])))
             (expect (= 1 (get (state/get-turn sid "T1") "event_start_seq")))
             ;; the mirror adopts the PRODUCER's canonical run-start clock —
             ;; stamping mirror-local time desynced elapsed across processes
             (expect (= 777 (get-in started [:turns "T1" :started_at]))))
           (#'state/ingest-mirrored-event!
            sid
            false
            {"type" "turn.completed" "turn_id" "T1" "status" "completed"})
           (let [done (get @reg sid)]
             (expect (nil? (:current-turn done)))
             (expect (= "completed" (get-in done [:turns "T1" :status]))))
           (swap! reg assoc sid {:next-seq 0})
           (#'state/ingest-mirrored-event!
            sid
            false
            {"type" "turn.started" "turn_id" "T2" "request" "please stop"})
           (#'state/ingest-mirrored-event!
            sid
            false
            {"type" "turn.cancelled" "turn_id" "T2" "status" "cancelled"})
           (let [cancelled (get @reg sid)]
             (expect (nil? (:current-turn cancelled)))
             (expect (= "cancelled" (get-in cancelled [:turns "T2" :status]))))
           (finally (swap! reg dissoc sid))))
    (it "keeps the Council note and full entry when another process starts the turn"
        (let [entry {"entry_id" 7 "thread_id" 7 "author_session_id" "child"
                     "source" "sdk" "content" "Full entry.\nMore detail."
                     "note" "VERIFY | Review: Full entry."}]
          (try
            (swap! reg assoc sid {:next-seq 0})
            (#'state/ingest-mirrored-event!
             sid false {"type" "turn.started" "turn_id" "TW" "request" "Model instruction"
                        "request_kind" "council" "council" entry})
            (let [turn (state/get-turn sid "TW")]
              (expect (= ["council" entry (get entry "content")]
                         (mapv turn ["request_kind" "council" "request"]))))
            (finally (swap! reg dissoc sid)))))
    (it "ignores mirrored events for a session this process never touched"
        (expect (nil? (#'state/ingest-mirrored-event!
                       "never-touched-sid"
                       false
                       {"type" "turn.started" "turn_id" "X" "request" "hi"})))
        (expect (not (contains? @reg "never-touched-sid"))))))

(defdescribe
  queue-drain-mirror-event-test
  (it "replays a queue drain to a client that read the queue before it subscribed"
      (let [sid
            (str "drain-test-" (java.util.UUID/randomUUID))

            registry
            @#'state/registry

            launched
            (atom nil)

            seen
            (atom [])]

        (try (swap! registry assoc
               sid
               {:next-seq 0
                :subscribers {"test" #(swap! seen conj %)}
                :turns
                {"q1"
                 {:turn_id "q1" :session_id sid :status "queued" :request "hello" :queued_at 1}}
                :turn-order ["q1"]})
             (with-redefs-fn {#'state/launch-turn-worker! (fn [& args]
                                                            (reset! launched (vec (take 2 args))))}
               #(#'state/drain-next-queued! sid))
             (expect (= [sid "q1"] @launched))
             (expect (= "streaming" (get (state/get-turn sid "q1") "status")))
             (expect (= ["turn.queued.drained"] (mapv #(get % "type") @seen)))
             (expect (= @seen (replay/events-since sid 0)))
             (finally (swap! registry dissoc sid))))))

(defdescribe
  drain-idle-test
  ;; Auto-start on open/resume: an attaching channel calls `drain-idle!` to kick
  ;; an orphaned queued backlog into motion — but ONLY when the session is idle.
  ;; A turn already in flight must be left alone (one engine turn per session).
  (it "drain-idle! starts the queued head when the session is idle"
      (let [sid
            (str "drain-idle-" (java.util.UUID/randomUUID))

            registry
            @#'state/registry

            launched
            (atom nil)]

        (try (swap! registry assoc
               sid
               {:next-seq 0
                :turns {"q1"
                        {:turn_id "q1" :session_id sid :status "queued" :request "hi" :queued_at 1}}
                :turn-order ["q1"]})
             (with-redefs-fn {#'state/launch-turn-worker! (fn [& args]
                                                            (reset! launched (vec (take 2 args))))}
               #(state/drain-idle! sid))
             (expect (= [sid "q1"] @launched))
             (expect (= "streaming" (get (state/get-turn sid "q1") "status")))
             (finally (swap! registry dissoc sid)))))
  (it "drain-idle! is a no-op while a turn is already running"
      (let [sid
            (str "drain-idle-busy-" (java.util.UUID/randomUUID))

            registry
            @#'state/registry

            launched
            (atom nil)

            result
            (atom :unset)]

        (try (swap! registry assoc
               sid
               {:next-seq 0
                :current-turn "r0"
                :turns {"r0" {:turn_id "r0" :session_id sid :status "running" :request "run"}
                        "q1"
                        {:turn_id "q1" :session_id sid :status "queued" :request "hi" :queued_at 1}}
                :turn-order ["r0" "q1"]})
             (with-redefs-fn {#'state/launch-turn-worker! (fn [& args]
                                                            (reset! launched (vec (take 2 args))))}
               #(reset! result (state/drain-idle! sid)))
             (expect (nil? @result))
             (expect (nil? @launched))
             (expect (= "queued" (get (state/get-turn sid "q1") "status")))
             (finally (swap! registry dissoc sid))))))

;; Regression, issue #154: queued messages inherited whichever route was selected when they drained.
(defdescribe
  gateway-turn-route-snapshot-test
  "Each submission freezes provider + model together; later picker changes affect only later sends."
  (it "forwards the selected route to an immediately accepted turn"
      (let [registry
            @#'state/registry

            sid
            (str "route-snapshot-accepted-" (java.util.UUID/randomUUID))

            launched
            (atom nil)]

        (try (swap! registry assoc sid {:next-seq 0 :turns {} :turn-order []})
             (with-redefs-fn {#'lp/by-id (fn [_]
                                           {:id sid})
                              #'scoped/values (constantly {"subagents" false})
                              #'state/session-model (fn [_]
                                                      {:provider "lmstudio" :model "ornith"})
                              #'state/launch-turn-worker! (fn [& args]
                                                            (reset! launched (vec args)))}
               #(state/submit-turn! sid {:request "hello"}))
             (expect (= "lmstudio" (get-in @launched [3 :provider])))
             (expect (= "ornith" (get-in @launched [3 :model])))
             (expect (= {"subagents" false} (get-in @launched [3 :engine-opts :settings-snapshot])))
             (expect (= "lmstudio" (get (state/get-turn sid (second @launched)) "provider")))
             (expect (= "ornith" (get (state/get-turn sid (second @launched)) "model")))
             (finally (swap! registry dissoc sid)))))
  (it
    "preserves distinct route snapshots for messages waiting in the same queue"
    (let [registry
          @#'state/registry

          sid
          (str "route-snapshot-queued-" (java.util.UUID/randomUUID))

          pin
          (atom {:provider "openai-codex" :model "gpt-5.6-sol" :settings {"subagents" false}})

          launched
          (atom [])]

      (try
        (swap! registry assoc
          sid
          {:next-seq 0
           :current-turn "r0"
           :turns {"r0" {:turn_id "r0" :session_id sid :status "running" :request "run"}}
           :turn-order ["r0"]})
        (with-redefs-fn {#'lp/by-id (fn [_]
                                      {:id sid})
                         #'scoped/values (fn [& _]
                                           (:settings @pin))
                         #'state/session-model (fn [_]
                                                 @pin)
                         #'state/append-event! (fn [& _]
                                                 nil)
                         #'state/launch-turn-worker! (fn [& args]
                                                       (swap! launched conj (vec args)))}
          (fn []
            (state/submit-turn! sid {:request "first queued"})
            (reset! pin {:provider "anthropic" :model "claude-opus-5" :settings {"subagents" true}})
            (state/submit-turn! sid {:request "second queued"})
            (reset! pin {:provider "lmstudio" :model "ornith" :settings {"subagents" false}})
            (let [[q1 q2] (subvec (get-in @registry [sid :turn-order]) 1)]
              (expect (= ["openai-codex" "gpt-5.6-sol"]
                         (mapv #(get-in @registry [sid :turns q1 %]) [:provider :model])))
              (expect (= ["anthropic" "claude-opus-5"]
                         (mapv #(get-in @registry [sid :turns q2 %]) [:provider :model])))
              (swap! registry assoc-in [sid :current-turn] nil)
              (state/drain-idle! sid)
              (expect (= ["openai-codex" "gpt-5.6-sol"]
                         (mapv #(get-in (first @launched) [3 %]) [:provider :model])))
              (expect (= {"subagents" false}
                         (get-in (first @launched) [3 :engine-opts :settings-snapshot])))
              (swap! registry (fn [entries]
                                (-> entries
                                    (assoc-in [sid :current-turn] nil)
                                    (assoc-in [sid :turns q1 :status] "completed"))))
              (state/drain-idle! sid)
              (expect (= ["anthropic" "claude-opus-5"]
                         (mapv #(get-in (second @launched) [3 %]) [:provider :model])))
              (expect (= {"subagents" true}
                         (get-in (second @launched) [3 :engine-opts :settings-snapshot]))))))
        (finally (swap! registry dissoc sid))))))

(defdescribe turn-terminal-claim-once-test
             (it "allows exactly one terminal landing for a turn"
                 (let [sid
                       (str "terminal-claim-" (java.util.UUID/randomUUID))

                       tid
                       "one-run"

                       registry
                       @#'state/registry

                       claim!
                       #'state/claim-turn-terminal!

                       release!
                       #'state/release-turn-terminal-claim!

                       token
                       (cancellation/cancellation-token)]

                   (try (swap! registry assoc
                          sid
                          {:current-turn tid
                           :turns {tid {:turn_id tid :status "running" :cancel-token token}}})
                        (expect (true? (claim! sid tid token)))
                        (expect (false? (claim! sid tid token)))
                        (finally (swap! registry dissoc sid) (release! sid tid))))))

(defdescribe
  release-session-busy-test
  ;; Sessions are SHARED. A TUI tab close (or TUI exit) releases the session view,
  ;; and that release used to tear down the daemon runtime unconditionally — which
  ;; killed the turn the companion app was streaming in that same session. Closing
  ;; a view is never a cancel: only an explicit cancel stops work.
  (it
    "leaves running/queued sessions alone and still releases an idle one"
    (let [busy-sid
          (str "release-busy-" (java.util.UUID/randomUUID))

          queued-sid
          (str "release-queued-" (java.util.UUID/randomUUID))

          idle-sid
          (str "release-idle-" (java.util.UUID/randomUUID))

          registry
          @#'state/registry

          calls
          (atom [])]

      (try (swap! registry assoc
             busy-sid
             {:current-turn "t-run" :turns {"t-run" {:turn_id "t-run" :status "running"}}}
             queued-sid
             {:turns {"t-q" {:turn_id "t-q" :status "queued"}}}
             idle-sid
             {:turns {"t-done" {:turn_id "t-done" :status "completed"}}})
           (with-redefs-fn {(requiring-resolve
                              'com.blockether.vis.internal.gateway.resources/stop-all!)
                            (fn [sid]
                              (swap! calls conj [:stop-all sid]))
                            #'lp/close! (fn [sid]
                                          (swap! calls conj [:close sid]))}
             #(run! state/release-session! [busy-sid queued-sid idle-sid]))
           (expect (= [true true false] (mapv state/session-busy? [busy-sid queued-sid idle-sid])))
           (expect (= [[:stop-all idle-sid] [:close idle-sid]] @calls))
           (finally (swap! registry dissoc busy-sid queued-sid idle-sid))))))

(defdescribe
  cancel-and-queue-in-the-same-millisecond-test
  (it "drops a request queued before cancel and starts one queued after it at the same time"
      (let [sid (str (random-uuid))
            token (cancellation/cancellation-token)
            registry (atom {sid {:next-seq 0
                                 :current-turn "r0"
                                 :turn-order ["r0"]
                                 :idempotency {"owner" "r0"}
                                 :turns {"r0" {:turn_id "r0" :session_id sid :status "running"
                                               :idempotency_key "owner" :cancel-token token}}}})
            launched (atom [])]
        (with-redefs-fn {#'state/registry registry
                         #'lp/by-id (constantly {:id sid})
                         #'scoped/values (constantly {})
                         #'state/session-model (constantly nil)
                         #'util/now-ms (fn ^long [] 100)
                         #'state/start-cancel-terminal-backstop! (constantly nil)
                         #'state/launch-turn-worker! (fn [_ tid _ _] (swap! launched conj tid))}
          (fn []
            (let [submit! (fn [text] (get-in (state/submit-turn! sid {:request text}) [:turn "turn_id"]))
                  before (submit! "before")]
              (expect (= "queued" (get (state/get-turn sid before) "status")))
              (expect (= {:status "cancelling" :turn_id "r0"} (state/cancel-current-turn! sid "owner")))
              (let [after (submit! "after")]
                (expect (= "queued" (get (state/get-turn sid after) "status")))
                ;; Let the cancelled turn reach its terminal before the queue kick.
                (swap! registry update sid #(-> %
                                               (dissoc :current-turn)
                                               (assoc-in [:turns "r0" :status] "cancelled")))
                (#'state/after-turn-terminal! sid "r0" {:cancel-token token})
                (expect (= [after] @launched))
                (expect (nil? (state/get-turn sid before))))))))))

(defdescribe
  cancelled-backlog-test
  ;; The queue-storm regression: a user cancel must not merely SKIP the backlog
  ;; it stopped, it must DELETE it. Anything left `queued` is a live wire — any
  ;; later terminal, attach kick or resume can start it minutes and turns later.
  (it
    "a user cancel drops the pre-cancel backlog and keeps post-cancel intent"
    (let [sid
          (str "cancel-backlog-" (java.util.UUID/randomUUID))

          registry
          @#'state/registry

          launched
          (atom [])

          seen
          (atom [])]

      (try
        (swap! registry assoc
          sid
          {:next-seq 0
           :subscribers {"test" #(swap! seen conj %)}
           :turns
           {"r0" {:turn_id "r0" :session_id sid :status "running" :cancelling_at 100 ::state/cancel-floor 1}
            "old" {:turn_id "old" :session_id sid :status "queued" :request "before" :queued_at 50}
            "new" {:turn_id "new" :session_id sid :status "queued" :request "after" :queued_at 150
                   ::state/queue-epoch 1}}
           :turn-order ["r0" "old" "new"]
           :idempotency {"k-old" "old" "k-new" "new"}})
        (with-redefs-fn {#'state/launch-turn-worker! (fn [& args]
                                                       (swap! launched conj (vec (take 2 args))))
                         #'cancellation/cancelled? (constantly true)}
          #(#'state/after-turn-terminal!
             sid
             "r0"
             {:failed? false :transient? false :cancel-token :tok :stalled? false}))
        ;; the stopped backlog is GONE (not merely skipped) — registry row,
        ;; order entry and idempotency key all released
        (expect (nil? (state/get-turn sid "old")))
        (expect (= ["r0" "new"] (get-in @registry [sid :turn-order])))
        (expect (= {"k-new" "new"} (get-in @registry [sid :idempotency])))
        ;; clients are told, so a mirrored "Queued" row and any waiter settle
        (expect (contains? (set (mapv #(get % "type") @seen)) "turn.queued.deleted"))
        ;; "stop that, run THIS" still runs
        (expect (= [[sid "new"]] @launched))
        (finally (swap! registry dissoc sid)))))
  ;; Regression, user report in this Vis session: after a stop, the stopped rows stayed
  ;; in the TUI and web queues for seconds, until the cancelled worker unwound.
  (it
    "cancel-turn! drops the pre-cancel backlog before the worker unwinds"
    (let [sid
          (str "cancel-backlog-now-" (java.util.UUID/randomUUID))

          token
          (cancellation/cancellation-token)

          seen
          (atom [])

          registry
          (atom {sid {:next-seq 0
                      :current-turn "r0"
                      :subscribers {"test" #(swap! seen conj %)}
                      :turns
                      {"r0" {:turn_id "r0" :status "running" :cancel-token token}
                       "old"
                       {:turn_id "old" :status "queued" :request "queued before" :queued_at 1}}
                      :turn-order ["r0" "old"]
                      :idempotency {"k-old" "old"}}})]

      (with-redefs-fn {#'state/registry registry
                       #'state/start-cancel-terminal-backstop! (fn [& _]
                                                                 nil)}
        (fn []
          (expect (= {:status "cancelling"} (state/cancel-turn! sid "r0")))
          ;; No terminal landed, yet the stopped row is gone and every channel knows.
          (expect (nil? (state/get-turn sid "old")))
          (expect (= ["r0"] (get-in @registry [sid :turn-order])))
          (expect (= [["turn.queued.deleted" "old" "cancelled" "queued before"]]
                     (into []
                           (comp (filter #(= "turn.queued.deleted" (get % "type")))
                                 (map (juxt #(get % "type")
                                            #(get % "turn_id")
                                            #(get % "reason")
                                            #(get % "request"))))
                           @seen)))
          (expect (= "running" (get-in @registry [sid :turns "r0" :status])))
          (expect (cancellation/cancelled? token))))))
  ;; Regression, user report: a queued message with an image came back from a stop as
  ;; the bare `[IMAGE #1]` text on every channel that had no own copy of the bytes, so
  ;; the re-sent turn named an image that it did not carry.
  (it
    "a cancelled queued row's frame carries its images, so any channel can restore them"
    (let
      [sid
       (str "cancel-backlog-image-" (java.util.UUID/randomUUID))

       png
       "iVBORw0KGgoAAAANSUhEUgAAAAEAAAABCAYAAAAfFcSJAAAADUlEQVR42mNk+M9QDwADhgGAWjR9awAAAABJRU5ErkJggg=="

       seen
       (atom [])

       registry
       (atom {sid {:next-seq 0
                   :current-turn "r0"
                   :subscribers {"test" #(swap! seen conj %)}
                   :turns {"r0" {:turn_id "r0"
                                 :status "running"
                                 :cancel-token (cancellation/cancellation-token)}
                           "old" {:turn_id "old"
                                  :status "queued"
                                  :request "[IMAGE #1] what is this"
                                  :queued_at 1
                                  :attachments [{:filename "shot.png"
                                                 :media-type "image/png"
                                                 :base64 png
                                                 :reference "[IMAGE #1]"}]}}
                   :turn-order ["r0" "old"]
                   :idempotency {}}})]

      (with-redefs-fn {#'state/registry registry
                       #'state/start-cancel-terminal-backstop! (fn [& _]
                                                                 nil)}
        (fn []
          (state/cancel-turn! sid "r0")
          (let [deleted (first (filter #(= "turn.queued.deleted" (get % "type")) @seen))]
            (expect (= [["shot.png" "image/png" png "[IMAGE #1]"]]
                       (mapv (juxt #(get % "filename")
                                   #(get % "media_type")
                                   #(get % "base64")
                                   #(get % "reference"))
                             (get deleted "attachments")))))))))
  (it "a stalled force-cancel is a failure, not a user stop: backlog survives"
      (let [sid
            (str "cancel-stall-" (java.util.UUID/randomUUID))

            registry
            @#'state/registry

            launched
            (atom [])]

        (try (swap! registry assoc
               sid
               {:next-seq 0
                :turns
                {"r0" {:turn_id "r0" :session_id sid :status "running" :cancelling_at 100}
                 "old"
                 {:turn_id "old" :session_id sid :status "queued" :request "before" :queued_at 50}}
                :turn-order ["r0" "old"]})
             (with-redefs-fn {#'state/launch-turn-worker! (fn [& args]
                                                            (swap! launched conj
                                                              (vec (take 2 args))))
                              #'cancellation/cancelled? (constantly true)}
               #(#'state/after-turn-terminal!
                  sid
                  "r0"
                  {:failed? false :transient? false :cancel-token :tok :stalled? true}))
             (expect (= [[sid "old"]] @launched))
             (finally (swap! registry dissoc sid)))))
  (it
    "no path resurrects a cancel-stopped head; an explicit resume still can"
    (let [sid
          (str "cancel-gate-" (java.util.UUID/randomUUID))

          registry
          @#'state/registry

          launched
          (atom [])

          seed!
          #(swap! registry assoc
             sid
             {:next-seq 0
              ;; the floor a completed user cancel left behind
              :cancel-floor 1
              ;; …and a paused queue, the state an explicit resume acts on
              :queue-paused {:reason "provider_error" :held 1 :fails 1 :gen 1}
              :turns
              {"r0" {:turn_id "r0" :session_id sid :status "completed" :cancelling_at 100}
               "old"
               {:turn_id "old" :session_id sid :status "queued" :request "before" :queued_at 50}}
              :turn-order ["r0" "old"]})]

      (try (seed!)
           (with-redefs-fn {#'state/launch-turn-worker! (fn [& args]
                                                          (swap! launched conj
                                                            (vec (take 2 args))))}
             (fn []
               ;; a later terminal drain and an attach kick both refuse it
               (#'state/drain-next-queued! sid)
               (state/drain-idle! sid)
               (expect (= [] @launched))
               (expect (= "queued" (get (state/get-turn sid "old") "status")))
               ;; the user asking for it explicitly is the one override: it
               ;; lifts the floor and drains the head it deliberately resumed
               (state/resume-queue! sid {:auto? false})
               (expect (nil? (get-in @registry [sid :cancel-floor])))
               (expect (= [[sid "old"]] @launched))))
           (finally (swap! registry dissoc sid)))))
  (it "a stopped straggler is skipped, not parked at the head blocking the queue"
      ;; Cross-validation: the gate lives at SELECTION. A pre-cancel turn that
      ;; survived the sweep (a submit that raced it) must not wedge the
      ;; post-cancel "stop that, run THIS" message behind it.
      (let [sid
            (str "cancel-skip-" (java.util.UUID/randomUUID))

            registry
            @#'state/registry

            launched
            (atom [])]

        (try (swap! registry assoc
               sid
               {:next-seq 0
                :cancel-floor 1
                :turns
                {"old"
                 {:turn_id "old" :session_id sid :status "queued" :request "before" :queued_at 500}
                 "new"
                 {:turn_id "new" :session_id sid :status "queued" :request "after" :queued_at 2000
                  ::state/queue-epoch 1}}
                :turn-order ["old" "new"]})
             (with-redefs-fn {#'state/launch-turn-worker! (fn [& args]
                                                            (swap! launched conj
                                                              (vec (take 2 args))))}
               (fn []
                 (state/drain-idle! sid)
                 (expect (= [[sid "new"]] @launched))
                 (expect (= "queued" (get (state/get-turn sid "old") "status")))))
             (finally (swap! registry dissoc sid)))))
  (it "a token cancelled with no user-cancel stamp (shutdown) drains nothing"
      (let [sid
            (str "cancel-shutdown-" (java.util.UUID/randomUUID))

            registry
            @#'state/registry

            launched
            (atom [])]

        (try (swap! registry assoc
               sid
               {:next-seq 0
                :turns
                {"r0" {:turn_id "r0" :session_id sid :status "running"}
                 "old"
                 {:turn_id "old" :session_id sid :status "queued" :request "before" :queued_at 50}}
                :turn-order ["r0" "old"]})
             (with-redefs-fn {#'state/launch-turn-worker! (fn [& args]
                                                            (swap! launched conj
                                                              (vec (take 2 args))))
                              #'cancellation/cancelled? (constantly true)}
               #(#'state/after-turn-terminal!
                  sid
                  "r0"
                  {:failed? false :transient? false :cancel-token :tok :stalled? false}))
             (expect (= [] @launched))
             (expect (= "queued" (get (state/get-turn sid "old") "status")))
             (finally (swap! registry dissoc sid))))))

(defdescribe
  delta-coalesce-test
  ;; Model text phases stream LIVE but coalesced to SENTENCE granularity: a frame
  ;; is skipped only while still mid-sentence AND within the time cap. A closed
  ;; sentence, the cap, a `:done?` frame, and the first frame of a phase all pass.
  ;; `last-emit` is [phase iteration] -> {:ms emit-epoch :len emitted-text-length}.
  (let [coalesce? @#'state/coalesce-delta?]
    (it "skips a mid-sentence reasoning delta inside the time cap"
        (expect (true? (coalesce? {[:reasoning 0] {:ms 1000 :len 0}}
                                  {:phase :reasoning :thinking "still going"}
                                  1500))))
    (it "passes once a sentence closes, even inside the time cap"
        (expect (false? (coalesce? {[:reasoning 0] {:ms 1000 :len 0}}
                                   {:phase :reasoning :thinking "done here. "}
                                   1500))))
    (it "passes once the time cap elapses, even mid-sentence"
        (expect (false? (coalesce? {[:reasoning 0] {:ms 1000 :len 0}}
                                   {:phase :reasoning :thinking "still going"}
                                   3001))))
    (it "a :done? frame always passes"
        (expect (false? (coalesce? {[:reasoning 0] {:ms 1000 :len 0}}
                                   {:phase :reasoning :thinking "x" :done? true}
                                   1500))))
    (it "the FIRST frame of a phase always passes (no prior emit)"
        (expect (false? (coalesce? {} {:phase :reasoning :thinking "still going"} 1500))))
    (it "only a sentence in the NEW suffix (past :len) flushes"
        ;; the '.' sits BEFORE :len — already emitted — so the fresh tail is
        ;; mid-sentence and coalesces inside the cap.
        (expect (true? (coalesce? {[:reasoning 0] {:ms 1000 :len 5}}
                                  {:phase :reasoning :thinking "done. more"}
                                  1500)))
        (expect (false? (coalesce? {[:reasoning 0] {:ms 1000 :len 5}}
                                   {:phase :reasoning :thinking "done. more!"}
                                   1500))))
    (it "phases track independent clocks"
        (expect (false? (coalesce? {[:reasoning 0] {:ms 1000 :len 0}}
                                   {:phase :content :content "fresh"}
                                   1050))))
    (it "tool phases always pass"
        (expect (false?
                  (coalesce? {[:reasoning 0] {:ms 1000 :len 0}} {:phase :form-result} 1050)))))
  (it "coalesces native-call code without classifying it as content"
      (let [coalesce?
            @#'state/coalesce-delta?

            prior
            {[:tool-preview 1] {:ms 1000 :len 3}}]

        (expect (true? (coalesce? prior {:phase :tool-preview :iteration 1 :code "prin"} 1200)))
        (expect (false? (coalesce? prior {:phase :tool-preview :iteration 1 :code "print\n"} 1200)))
        (expect (false? (coalesce? prior
                                   {:phase :tool-preview :iteration 1 :code "print" :done? true}
                                   1200))))))

;; A gateway starting next to a sibling vis process on the same database swept the
;; sibling's LIVE turn to :interrupted. Every later fold checkpoint of that turn
;; was then refused ("the turn changed or ended") and its terminal write found the
;; turn already settled. The startup sweep must spare turns a live process announces.
(defdescribe
  orphan-sweep-spares-live-turns-test
  (it "interrupts only the running turns that no live process announces"
      (let [store (sqlite/db-open! :memory)]
        (try
          (let [live-sid (h/store-session! store {:channel :api})
                dead-sid (h/store-session! store {:channel :api})
                live (persistance/db-store-session-turn! store
                                                         {:parent-session-id live-sid
                                                          :user-request "still running"})
                orphan (persistance/db-store-session-turn! store
                                                           {:parent-session-id dead-sid
                                                            :user-request "killed"})
                live-state (:state-id (last (persistance/db-list-session-turn-states store live)))]

            (with-redefs [lp/db-info (constantly store)
                          journal/live-turns (constantly {(str live-sid) (str live)})]

              (expect (= 1 (state/reconcile-orphaned-turns!))))
            (expect (= :running (:status (persistance/db-read-session-turn store live-sid live))))
            (expect (= :interrupted
                       (:status (persistance/db-read-session-turn store dead-sid orphan))))
            (expect (true? (persistance/db-checkpoint-session-turn-ctx!
                             store
                             live
                             live-state
                             {"session_summaries_revision" 1}))))
          (finally (sqlite/db-close! store))))))

(defdescribe
  turn-stall-watchdog-test
  "A turn wedged with NO chunk activity past the backstop ceiling is
   force-cancelled: the shared cancellation token flips (which closes the
   in-flight stream) and the turn is flagged stalled so the queue can drain.
   This covers a stuck `:provider-call` AND the between-iteration
   `:iteration-final` gap. A legitimately long tool/eval phase is left untouched."
  (let [advance
        @#'state/advance-turn-stall-state

        watchdog
        @#'state/start-turn-stall-watchdog!

        decision
        @#'state/turn-stall-decision

        registry
        @#'state/registry

        await-cancel
        (fn [token ms]
          (let [deadline (+ (System/currentTimeMillis) (long ms))]
            (loop []

              (cond (cancellation/cancelled? token) true
                    (>= (System/currentTimeMillis) deadline) false
                    :else (do (Thread/sleep 25) (recur))))))]

    (it "does not treat empty streaming callbacks as progress"
        (let [initial
              {:phase :reasoning :last-ms 10}

              content-heartbeat
              (advance initial {:phase :content :delta ""} 20)

              reasoning-heartbeat
              (advance content-heartbeat {:phase :reasoning :delta ""} 30)]

          (expect (= {:phase :reasoning :last-ms 10} reasoning-heartbeat))
          (expect (= 40
                     (:last-ms (advance reasoning-heartbeat {:phase :reasoning :delta "more"} 40))))
          (expect (= 50
                     (:last-ms
                       (advance reasoning-heartbeat {:phase :reasoning :delta "" :done? true} 50))))
          (expect (= 60
                     (:last-ms (advance reasoning-heartbeat
                                        {:phase :response-parse :status :started}
                                        60))))))
    (it "force-cancels a turn stuck in :provider-call past the ceiling"
        (let [sid
              (str "stall-" (java.util.UUID/randomUUID))

              tid
              "t1"

              token
              (cancellation/cancellation-token)

              stall
              ;; `:produced?` — this turn STREAMED and then went quiet, which is what
              ;; the full stall ceiling is for.
              (atom {:phase :provider-call
                     :started? true
                     :produced? true
                     :last-ms (- (System/currentTimeMillis) 60000)})]

          (try (swap! registry assoc sid {:next-seq 0 :current-turn tid})
               ;; await INSIDE with-redefs so the async watchdog thread reads the
               ;; lowered ceiling before with-redefs reverts it (alter-var-root is
               ;; global, not thread-local).
               (with-redefs [state/TURN_STALL_TIMEOUT_MS 150]
                 (watchdog sid tid token stall)
                 (expect (true? (await-cancel token 4000))))
               (expect (true? (:stalled? @stall)))
               (finally (cancellation/cancel! token) (swap! registry dissoc sid)))))
    (it "force-cancels a turn wedged in the between-iteration :iteration-final gap"
        ;; Regression: a turn that finished an iteration but hangs building the
        ;; next provider call (e.g. a blocked auth-header refresh) emits NO more
        ;; chunks and NO terminal event, so its phase stays :iteration-final.
        ;; The old `:provider-call`-only gate never caught it and the session
        ;; queue wedged forever.
        (let [sid
              (str "stall-" (java.util.UUID/randomUUID))

              tid
              "t1"

              token
              (cancellation/cancellation-token)

              stall
              (atom {:phase :iteration-final
                     :started? true
                     :produced? true
                     :last-ms (- (System/currentTimeMillis) 60000)})]

          (try (swap! registry assoc sid {:next-seq 0 :current-turn tid})
               (with-redefs [state/TURN_STALL_TIMEOUT_MS 150]
                 (watchdog sid tid token stall)
                 (expect (true? (await-cancel token 4000))))
               (expect (true? (:stalled? @stall)))
               (finally (cancellation/cancel! token) (swap! registry dissoc sid)))))
    (it "leaves a turn alone during long tool execution or Activity waits"
        ;; Regression: gh.watch can wait past the stall ceiling after its last
        ;; Activity snapshot, without the running tool being stalled.
        (doseq [phase [:tool-start :form-activity]]
          (let [sid (str "stall-" (java.util.UUID/randomUUID))
                tid "t1"
                token (cancellation/cancellation-token)
                stall (atom (advance {:started? true}
                                     {:phase phase}
                                     (- (System/currentTimeMillis) 60000)))]

            (try (swap! registry assoc sid {:next-seq 0 :current-turn tid})
                 (with-redefs [state/TURN_STALL_TIMEOUT_MS 150]
                   (watchdog sid tid token stall)
                   ;; The watchdog polls every 25ms here, so 400ms is a dozen-plus
                   ;; decisions past the 150ms ceiling — proof, not a longer nap.
                   (expect (false? (await-cancel token 400))))
                 (expect (nil? (:stalled? @stall)))
                 (finally (cancellation/cancel! token) (swap! registry dissoc sid))))))
    (it "leaves a turn alone once it is no longer the current turn"
        (let [sid
              (str "stall-" (java.util.UUID/randomUUID))

              token
              (cancellation/cancellation-token)

              stall
              (atom {:phase :provider-call
                     :started? true
                     :last-ms (- (System/currentTimeMillis) 60000)})]

          (try
            ;; a DIFFERENT current turn than the one the watchdog guards
            (swap! registry assoc sid {:next-seq 0 :current-turn "other"})
            (with-redefs [state/TURN_STALL_TIMEOUT_MS 150]
              (watchdog sid "t1" token stall)
              (expect (false? (await-cancel token 400))))
            (expect (nil? (:stalled? @stall)))
            (finally (cancellation/cancel! token) (swap! registry dissoc sid)))))
    (it "lands a terminal for a launched turn whose worker body never began"
        ;; Regression: `turn.started` was on the wire and `:current-turn` pinned,
        ;; but nothing ever entered the worker body — so no terminal event could
        ;; ever be emitted and the session wedged on a spinner that could not be
        ;; cancelled or drained. The watchdog now guards from LAUNCH, not from the
        ;; first chunk.
        (let [sid
              (str "stall-" (java.util.UUID/randomUUID))

              tid
              "t1"

              token
              (cancellation/cancellation-token)

              landed
              (atom nil)

              ;; no `:started?`: the worker never stamped proof of life
              stall
              (atom {:phase nil :last-ms (- (System/currentTimeMillis) 60000)})]

          (try (swap! registry assoc sid {:next-seq 0 :current-turn tid})
               (with-redefs [state/TURN_LAUNCH_TIMEOUT_MS
                             150

                             state/CANCEL_TERMINAL_GRACE_MS
                             50

                             state/SILENT_CANCEL_TERMINAL_GRACE_MS
                             50

                             state/fail-orphaned-turn!
                             (fn [_sid _tid _token reason]
                               (reset! landed reason)
                               true)]

                 (watchdog sid tid token stall)
                 (expect (true? (await-cancel token 4000)))
                 (Thread/sleep 400))
               (expect (true? (:stalled? @stall)))
               (finally (cancellation/cancel! token) (swap! registry dissoc sid)))))
    (it "holds a started turn to the stall ceiling, never the launch ceiling"
        (let [sid
              (str "stall-" (java.util.UUID/randomUUID))

              tid
              "t1"

              token
              (cancellation/cancellation-token)

              stall
              (atom {:phase :awaiting-permit
                     :started? true
                     :last-ms (- (System/currentTimeMillis) 60000)})]

          (try (swap! registry assoc sid {:next-seq 0 :current-turn tid})
               (with-redefs [state/TURN_LAUNCH_TIMEOUT_MS
                             150

                             state/TURN_STALL_TIMEOUT_MS
                             300000]

                 (watchdog sid tid token stall)
                 (expect (false? (await-cancel token 500))))
               (expect (nil? (:stalled? @stall)))
               (finally (cancellation/cancel! token) (swap! registry dissoc sid)))))
    (it "does not count host sleep as inactivity, but trips a hang after the wake"
        ;; Issue #476: macOS slept for one hour while a turn prepared its session.
        ;; On the wake, the first tick read one hour of wall-clock idle time and
        ;; failed the turn.
        (let [sid
              (str "stall-" (java.util.UUID/randomUUID))

              tid
              "t1"

              token
              (cancellation/cancellation-token)

              offset
              (atom 0)

              landed
              (atom nil)

              stall
              (atom {:phase :engine-start :started? true :last-ms (System/currentTimeMillis)})]

          (try (swap! registry assoc sid {:next-seq 0 :current-turn tid})
               (with-redefs [state/TURN_FIRST_OUTPUT_TIMEOUT_MS
                             1500

                             state/TURN_STALL_TIMEOUT_MS
                             1500

                             state/CANCEL_TERMINAL_GRACE_MS
                             50

                             state/SILENT_CANCEL_TERMINAL_GRACE_MS
                             50

                             state/fail-orphaned-turn!
                             (fn [_sid _tid _token _reason & [code]]
                               (reset! landed code)
                               true)

                             util/now-ms
                             (fn ^long []
                               (+ (System/currentTimeMillis) (long @offset)))]

                 (watchdog sid tid token stall)
                 (Thread/sleep 100)
                 ;; The host sleeps: the wall clock moves one hour between two ticks.
                 (reset! offset 3600000)
                 (expect (false? (await-cancel token 700)))
                 (expect (true? (await-cancel token 4000)))
                 (Thread/sleep 300))
               (expect (true? (:stalled? @stall)))
               ;; The automation runner retries only this code: the turn never
               ;; reached the provider, so no tool ran.
               (expect (= "turn_stalled" @landed))
               (finally (cancellation/cancel! token) (swap! registry dissoc sid)))))
    (it "counts the bare :provider-call marker as a lifecycle stamp, not output"
        ;; Regression: the engine emits `{:phase :provider-call}` the INSTANT the
        ;; request goes out, and the stall state counted it as model output. A
        ;; turn the provider never answered therefore looked like a producing one
        ;; and kept both the full cancel grace and the full stall ceiling.
        (let [marker (advance {} {:phase :provider-call :iteration 0 :started-at-ms 1} 100)]
          (expect (= {:phase :provider-call
                      :produced? false
                      :call-output? false
                      :last-ms 100
                      :attempt {:started-ms 1 :retry? true :iteration 0}}
                     marker))
          (expect (true? (:produced? (advance marker {:phase :content :delta "hi"} 200))))))
    (it "force-cancels a started turn the provider never answered at all"
        ;; Regression: a turn sat 3m47s with zero iterations, holding the whole
        ;; session queue, because silence from the very first byte was budgeted
        ;; like a stream that died mid-answer (`TURN_STALL_TIMEOUT_MS`, 6min).
        (let [sid
              (str "stall-" (java.util.UUID/randomUUID))

              tid
              "t1"

              token
              (cancellation/cancellation-token)

              stall
              (atom {:phase :provider-call
                     :started? true
                     :last-ms (- (System/currentTimeMillis) 60000)})]

          (try (swap! registry assoc sid {:next-seq 0 :current-turn tid})
               (with-redefs [state/TURN_FIRST_OUTPUT_TIMEOUT_MS
                             150

                             state/TURN_STALL_TIMEOUT_MS
                             300000]

                 (watchdog sid tid token stall)
                 (expect (true? (await-cancel token 4000))))
               (expect (true? (:stalled? @stall)))
               (finally (cancellation/cancel! token) (swap! registry dissoc sid)))))
    ;; Regression, issue td-e06f95: the gateway's fixed two-minute first-output
    ;; watchdog cancelled LM Studio before its provider-scoped prefill budget elapsed.
    (it "accepts delayed provider output past the former ceiling without wall-clock sleeps"
        (with-redefs [state/TURN_FIRST_OUTPUT_TIMEOUT_MS
                      150

                      state/TURN_STALL_TIMEOUT_MS
                      300]

          (let [marker
                (advance {}
                         {:phase :provider-call
                          :provider "lmstudio"
                          :first-output-timeout-ms 700
                          :stall-timeout-ms 600}
                         0)

                delayed-output
                (advance (assoc marker :started? true) {:phase :content :delta "ready"} 200)

                completed
                (advance delayed-output {:phase :content :done? true} 201)]

            (expect (false? (:tripped? (decision (assoc marker :started? true) 151))))
            (expect (true? (:produced? delayed-output)))
            (expect (false? (:tripped? (decision completed 599))))
            (expect (true? (:tripped? (decision completed 600)))))))
    (it "honors a provider call's longer bounded first-output ceiling"
        (let [sid
              (str "stall-" (java.util.UUID/randomUUID))

              tid
              "t1"

              token
              (cancellation/cancellation-token)

              marker
              (advance {}
                       {:phase :provider-call
                        :provider "lmstudio"
                        :first-output-timeout-ms 700
                        :stall-timeout-ms 600}
                       (System/currentTimeMillis))

              stall
              (atom (assoc marker :started? true))]

          (try (swap! registry assoc sid {:next-seq 0 :current-turn tid})
               (with-redefs [state/TURN_FIRST_OUTPUT_TIMEOUT_MS
                             150

                             state/TURN_STALL_TIMEOUT_MS
                             300000]

                 (watchdog sid tid token stall)
                 (expect (false? (await-cancel token 350)))
                 (expect (true? (await-cancel token 1200))))
               (finally (cancellation/cancel! token) (swap! registry dissoc sid)))))
    ;; Regression, issue #169: every `:provider-call` reset turn-level `:produced?`, so a
    ;; 71-iteration turn was treated as wholly unanswered and cancelled at the 120s ceiling.
    (it "keeps turn-level output state across provider iterations"
        (let [answered (advance {:produced? true :first-output-timeout-ms 700 :stall-timeout-ms 600}
                                {:phase :provider-call :provider "cloud"}
                                42)]
          (expect (true? (:produced? answered)))
          (expect (not (contains? answered :first-output-timeout-ms)))
          (expect (not (contains? answered :stall-timeout-ms)))
          (expect (false? (:tripped? (decision (assoc answered :started? true) 120001))))))
    ;; Regression: GitHub Copilot turns failed as stalled while a later iteration still
    ;; waited for its first token. That call named a longer first-output window, but the
    ;; turn had already produced output, so the gateway applied the shorter stall ceiling
    ;; and cancelled the prefill before the provider watchdog could act.
    (it "gives a later provider call its own first-output window"
        (let [call
              (-> {:produced? true :call-output? true}
                  (advance {:phase :provider-call
                            :provider "github-copilot"
                            :model "claude-opus-5"
                            :first-output-timeout-ms 700
                            :stall-timeout-ms 600}
                           0)
                  (assoc :started? true))

              streaming
              (advance call {:phase :content :delta "hi"} 10)]

          (expect (true? (:produced? call)))
          (expect (false? (:call-output? call)))
          (expect (false? (:tripped? (decision call 650))))
          (expect (true? (:tripped? (decision call 700))))
          (expect (true? (:call-output? streaming)))
          (expect (true? (:tripped? (decision streaming 600))))))
    (it "restarts the first-output window when Svar re-sends a broken stream"
        (let [streaming
              (-> {:started? true}
                  (advance
                    {:phase :provider-call :first-output-timeout-ms 700 :stall-timeout-ms 600}
                    0)
                  (advance {:phase :reasoning :delta "thinking"} 10))

              re-sent
              (advance streaming {:phase :provider-retry-reset :attempt 1} 20)]

          (expect (true? (:call-output? streaming)))
          (expect (false? (:call-output? re-sent)))
          (expect (= 20 (:last-ms re-sent)))
          (expect (false? (:tripped? (decision re-sent 650))))
          (expect (true? (:tripped? (decision re-sent 700))))))
    (it "holds a turn that already streamed output to the full stall ceiling"
        (let [sid
              (str "stall-" (java.util.UUID/randomUUID))

              tid
              "t1"

              token
              (cancellation/cancellation-token)

              stall
              (atom {:phase :provider-call
                     :started? true
                     :produced? true
                     :last-ms (- (System/currentTimeMillis) 60000)})]

          (try (swap! registry assoc sid {:next-seq 0 :current-turn tid})
               (with-redefs [state/TURN_FIRST_OUTPUT_TIMEOUT_MS
                             150

                             state/TURN_STALL_TIMEOUT_MS
                             300000]

                 (watchdog sid tid token stall)
                 (expect (false? (await-cancel token 400))))
               (expect (nil? (:stalled? @stall)))
               (finally (cancellation/cancel! token) (swap! registry dissoc sid)))))
    (it "never applies the first-output ceiling to a turn queueing for a permit"
        ;; Waiting behind another session's turn for the process-wide execution
        ;; permit is queueing, not a wedged provider.
        (let [sid
              (str "stall-" (java.util.UUID/randomUUID))

              tid
              "t1"

              token
              (cancellation/cancellation-token)

              stall
              (atom {:phase :awaiting-permit
                     :started? true
                     :last-ms (- (System/currentTimeMillis) 60000)})]

          (try (swap! registry assoc sid {:next-seq 0 :current-turn tid})
               (with-redefs [state/TURN_FIRST_OUTPUT_TIMEOUT_MS
                             150

                             state/TURN_STALL_TIMEOUT_MS
                             300000]

                 (watchdog sid tid token stall)
                 (expect (false? (await-cancel token 400))))
               (expect (nil? (:stalled? @stall)))
               (finally (cancellation/cancel! token) (swap! registry dissoc sid)))))
    (it "guards a turn whose record is still running after the pin moved on"
        (let [sid
              (str "stall-" (java.util.UUID/randomUUID))

              token
              (cancellation/cancellation-token)

              stall
              (atom {:phase :provider-call
                     :started? true
                     :produced? true
                     :last-ms (- (System/currentTimeMillis) 60000)})]

          (try (swap! registry assoc
                 sid
                 {:next-seq 0
                  :current-turn "other"
                  :turns {"t1" {:status "running" :cancel-token token}}})
               (with-redefs [state/TURN_STALL_TIMEOUT_MS 150]
                 (watchdog sid "t1" token stall)
                 (expect (true? (await-cancel token 4000))))
               (expect (true? (:stalled? @stall)))
               (finally (cancellation/cancel! token) (swap! registry dissoc sid)))))))

;; Claude Code and Hermes say after about 20s that they still wait for the model.
;; Vis waited as long but showed nothing, so a slow provider looked like a slow Vis.
(defdescribe
  provider-wait-notice-test
  "While the model of a provider attempt is silent, the gateway says so live: for
   how long, if stream events still arrive and when Svar re-sends the call."
  (let [advance
        @#'state/advance-turn-stall-state

        notice
        @#'state/provider-wait-notice

        due?
        @#'state/provider-wait-due?

        publish!
        @#'state/publish-provider-wait!

        limits
        {:ttft-timeout-ms 200000 :idle-timeout-ms 300000 :semantic-timeout-ms 240000}

        called
        (fn [started-ms]
          (advance {:started? true}
                   {:phase :provider-call
                    :iteration 3
                    :reason :tool-result
                    :started-at-ms started-ms
                    :model "claude-x"
                    :resend-limits limits}
                   started-ms))

        probe!
        (fn [sid events token]
          (swap! @#'state/registry assoc
            sid
            {:next-seq 0
             :events []
             :current-turn "t1"
             :open-step (attach/compact attach/limits nil {"type" "turn.started" "turn_id" "t1" "seq" 0})
             :turns {"t1" {:cancel-token token}}
             :subscribers {"probe" #(swap! events conj %)}}))]

    (it
      "follows the live provider attempt"
      (let [call
            (advance {}
                     {:phase :provider-call
                      :iteration 2
                      :reason :tool-result
                      :started-at-ms 1000
                      :model "claude-x"
                      :resend-limits limits}
                     1500)

            pinged
            (advance call {:phase :reasoning :delta ""} 5000)

            thought
            (advance pinged {:phase :reasoning :delta "hmm"} 6000)

            writing
            (advance thought {:phase :tool-input :iteration 2 :chars 40} 7000)

            resent
            (advance
              writing
              {:phase :provider-retry-reset :iteration 2 :attempt 2 :max-retries 2 :delay-ms 3000}
              8000)]

        (expect
          (= {:iteration 2 :reason :tool-result :resend-limits limits :started-ms 1000 :retry? true}
             (:attempt call)))
        ;; A keepalive proves the connection, not the model.
        (expect (= 5000 (get-in pinged [:attempt :byte-ms])))
        (expect (nil? (get-in pinged [:attempt :output-ms])))
        (expect (= {:byte-ms 6000 :output-ms 6000 :output-phase :reasoning}
                   (select-keys (:attempt thought) [:byte-ms :output-ms :output-phase :answer?])))
        ;; Svar does not re-send a call whose answer has begun.
        (expect (= {:output-phase :tool-input :answer? true}
                   (select-keys (:attempt writing) [:output-phase :answer?])))
        ;; A re-send starts after its delay, and the last allowed one cannot re-send.
        (expect (= {:iteration 2
                    :reason :tool-result
                    :resend-limits limits
                    :started-ms 11000
                    :retry? false}
                   (:attempt resent)))
        (expect (true? (get-in (advance resent {:phase :content :delta "" :done? true} 12000)
                               [:attempt :done?])))))
    (it "says after 20 seconds of model silence what Vis waits for"
        (let [pinged
              (advance (called 0) {:phase :reasoning :delta ""} 15000)

              answering
              (advance pinged {:phase :content :delta "Hi"} 30000)]

          (expect (nil? (notice pinged 19999)))
          (expect (= {:progress "provider-wait"
                      :iteration 3
                      :model "claude-x"
                      :silent-ms 25000
                      :connection "alive"
                      :awaiting-output true
                      :deadline-in-ms 215000
                      :deadline-action "retry"}
                     (notice pinged 25000)))
          ;; No stream event for a minute: the connection is silent too.
          (expect (= "silent" (:connection (notice pinged 76000))))
          ;; Silence after the answer began: Svar ends the call and does not re-send it.
          (expect (= {:silent-ms 21000
                      :connection "silent"
                      :awaiting-output false
                      :deadline-in-ms 219000
                      :deadline-action "timeout"}
                     (select-keys (notice answering 51000)
                                  [:silent-ms :connection :awaiting-output :deadline-in-ms
                                   :deadline-action])))
          (expect (nil? (notice (advance answering {:phase :content :delta "" :done? true} 52000)
                                80000)))
          (expect (nil? (notice (advance answering {:phase :response-parse :status :started} 52000)
                                80000)))))
    ;; With the thinking display omitted, Claude sends no text while it thinks. Svar
    ;; forwards each keepalive inside the thinking block, about 30 seconds apart.
    (it "keeps hidden thinking alive without counting it as output"
        (let [thinking (reduce (fn [stall ms]
                                 (advance stall {:phase :provider-thinking :iteration 3} ms))
                               (called 0)
                               (range 30000 300000 30000))]
          (expect (= 270000 (:last-ms thinking)))
          (expect (false? (:produced? thinking)))
          (expect (= {:byte-ms 270000 :thinking-ms 270000}
                     (select-keys (:attempt thinking) [:byte-ms :thinking-ms :output-ms])))
          ;; Svar re-sends only 240 seconds after the last keepalive.
          (expect (= {:silent-ms 280000
                      :connection "alive"
                      :awaiting-output true
                      :deadline-in-ms 230000
                      :deadline-action "retry"}
                     (select-keys (notice thinking 280000)
                                  [:silent-ms :connection :awaiting-output :deadline-in-ms
                                   :deadline-action])))))
    (it "sends the notice again only when it tells something new"
        (let [n
              {:connection "alive" :deadline-action "retry" :deadline-in-ms 200000}

              shown
              {:notice n :started-ms 0 :ms 25000}]

          (expect (true? (due? nil n 0 25000)))
          ;; The countdown moves with the clock, so it is no news.
          (expect (false? (due? shown (assoc n :deadline-in-ms 199000) 0 26000)))
          (expect (true? (due? shown
                               (assoc n
                                 :connection "silent"
                                 :deadline-in-ms 199000)
                               0
                               26000)))
          (expect (true? (due? shown (assoc n :deadline-in-ms 150000) 0 26000)))
          (expect (true? (due? shown (dissoc n :deadline-in-ms) 0 26000)))
          (expect (true? (due? shown n 5000 26000)))
          (expect (true? (due? shown (assoc n :deadline-in-ms 190000) 0 35000)))))
    (it
      "publishes the notice live and puts the provider call back after a tool call"
      (let [sid
            (str "wait-" (random-uuid))

            events
            (atom [])

            shown
            (volatile! nil)

            call
            (called 0)

            writing
            (advance call {:phase :tool-input :iteration 3 :chars 40} 26500)]

        (try (probe! sid events nil)
             (publish! sid "t1" nil call shown 25000)
             (publish! sid "t1" nil call shown 26000)
             (publish! sid "t1" nil writing shown 27000)
             (publish! sid "t1" nil writing shown 28000)
             (expect (= [["turn.progress" "provider-wait"] ["turn.progress" "provider-call"]]
                        (mapv (juxt #(get % "type") #(get % "progress")) @events)))
             (expect (= {"turn_id" "t1"
                         "iteration" 3
                         "model" "claude-x"
                         "silent_ms" 25000
                         "connection" "silent"
                         "awaiting_output" true
                         "deadline_in_ms" 175000
                         "deadline_action" "retry"}
                        (select-keys (first @events)
                                     ["turn_id" "iteration" "model" "silent_ms" "connection"
                                      "awaiting_output" "deadline_in_ms" "deadline_action"])))
             (expect (nil? @shown))
             ;; A reconnect must not replay an old countdown. It replays only the
             ;; latest ticker without clocks: the provider call.
             (expect (= [["turn.progress" "provider-call"]]
                        (mapv (juxt #(get % "type") #(get % "progress"))
                              (replay/events-since sid 0))))
             (finally (swap! @#'state/registry dissoc sid)))))
    (it "does not publish the prior step's progress after the next step starts"
        (let [sid (str (random-uuid))
              events (atom [])
              call (called 0)
              writing (advance call {:phase :tool-input :iteration 3 :chars 40} 26500)
              shown (volatile! nil)]
          (try (probe! sid events nil)
               (state/append-event! sid "turn.started" {:turn-id "t1"})
               (publish! sid "t1" nil call shown 25000)
               (state/append-event! sid "block.started" {:turn-id "t1" :iteration 4 :form-index 0 :code "work()"})
               (reset! events [])
               (publish! sid "t1" nil writing shown 27000)
               (publish! sid "t1" nil call shown 28000)
               (expect (empty? @events))
               (finally (#'state/drop-session! sid)))))
    (it "comes from the turn watchdog while the model is silent"
        (let [sid
              (str "wait-" (random-uuid))

              events
              (atom [])

              token
              (cancellation/cancellation-token)

              now
              (System/currentTimeMillis)

              stall
              (atom (advance (called (- now 25000)) {:phase :reasoning :delta ""} (- now 10000)))]

          (try (probe! sid events token)
               (@#'state/start-turn-stall-watchdog! sid "t1" token stall)
               (loop [n 0]
                 (when (and (empty? @events) (< n 200)) (Thread/sleep 25) (recur (inc n))))
               (let [event (first @events)]
                 (expect (= "provider-wait" (get event "progress")))
                 (expect (= "alive" (get event "connection")))
                 (expect (<= 25000 (long (get event "silent_ms")) 35000)))
               (finally (cancellation/cancel! token) (swap! @#'state/registry dissoc sid)))))))

(defdescribe
  extension-readiness-progress-test
  (it "shows a long extension wait once, and clears it without moving the stall deadline (#498)"
      (let [sid (str (random-uuid))
            tid "turn-1"
            token (cancellation/cancellation-token)
            registry @#'state/registry
            now (System/currentTimeMillis)
            cell (atom {:stage :preparing :package "vis-spel" :since-ms now})
            stall (atom {:phase :engine-start :started? true :last-ms now :extension-readiness cell})
            events (atom [])
            ready (promise)
            cleared (promise)
            append! state/append-event!]
        (try
          (swap! registry assoc sid {:current-turn tid
                                     :turns {tid {:turn_id tid :status "running" :cancel-token token}}})
          (state/append-event! sid "turn.started" {:turn-id tid :request "Start."} {:store? false})
          (with-redefs-fn
            {#'state/TURN_WATCHDOG_TICK_MS 25
             #'state/append-event! (fn [session-id type payload opts]
                                    (when-let [event (append! session-id type payload opts)]
                                      (when (= "turn.progress" type)
                                        (swap! events conj (:store? opts))
                                        (case (:progress payload)
                                          "extension-readiness" (deliver ready event)
                                          "starting" (deliver cleared event)
                                          nil))
                                      event))}
            (fn []
              (#'state/start-turn-stall-watchdog! sid tid token stall)
              (expect (= ::timeout (deref ready 100 ::timeout)))
              (let [frame (deref ready 3000 ::timeout)]
                (expect (= {"turn_id" tid "progress" "extension-readiness"
                            "extension_wait" {"stage" "preparing" "package" "vis-spel" "since_ms" now}}
                           (select-keys frame ["turn_id" "progress" "extension_wait"])))
                (expect (= [frame] (replay/events-since sid 0))))
              (Thread/sleep 100)
              (reset! cell nil)
              (let [frame (deref cleared 1500 ::timeout)]
                (expect (= "starting" (get frame "progress")))
                (expect (= [frame] (replay/events-since sid 0))))
              (expect (= [false false] @events))
              (expect (= now (:last-ms @stall)))))
          (finally (cancellation/cancel! token) (swap! registry dissoc sid))))))

;; Session 3bcf13c4-499f-4033-9523-684d466bbcfa: a block that computed for 20 minutes
;; showed only the phrase of its last tool call, so nobody saw the wedge.
(defdescribe
  running-block-progress-test
  (it "publishes the busy time, the wall and the CPU of a block"
      (expect
        (= ["turn.progress" false
            {:progress "running-block" :iteration 4 :display-language "Toy" :busy-ms 72000 :deadline-in-ms 228000 :cpu-percent 99}]
           (#'state/progress-chunk->event
            {:phase :running-block
             :iteration 4
             :position 0
             :display-language "Toy"
             :busy-ms 72000
             :deadline-in-ms 228000
             :cpu-percent 99})))
      (expect (= ["turn.progress" false {:progress "running-block" :iteration 4}]
                 (#'state/progress-chunk->event {:phase :running-block :iteration 4 :position 0}))))
  (it "never lets the turn watchdog stop a busy block"
      (let [decision @#'state/turn-stall-decision]
        (expect (not (:tripped? (decision {:phase :running-block
                                           :started? true
                                           :produced? true
                                           :stall-timeout-ms 1000
                                           :first-output-timeout-ms 1000}
                                          3600000)))))))

(defdescribe
  turn-launch-orphan-test
  "A throw anywhere AFTER `turn.started` — every caller of `launch-turn-worker!`
   is an HTTP handler or a Throwable-swallowing daemon thread — used to leave a
   public turn nobody runs and nobody ends. It must land a terminal instead."
  (it
    "lands turn.failed when the launch throws after turn.started"
    (let [launch
          @#'state/launch-turn-worker!

          registry
          @#'state/registry

          sid
          (str "launch-" (java.util.UUID/randomUUID))

          tid
          "t1"

          token
          (cancellation/cancellation-token)

          events
          (atom [])

          failed
          (atom nil)]

      (try (swap! registry assoc sid {:next-seq 0 :current-turn tid})
           (with-redefs [state/append-event!
                         (fn [_sid kind _payload _opts]
                           (swap! events conj kind)
                           nil)

                         state/start-turn-stall-watchdog!
                         (fn [& _]
                           nil)

                         state/fail-orphaned-turn!
                         (fn [_sid _tid _token reason]
                           (reset! failed reason)
                           true)

                         cancellation/worker-future
                         (fn [& _]
                           (throw (ex-info "boom" {})))]

             (expect (nil? (launch sid tid "hi" {:cancel-token token}))))
           (expect (= ["turn.started"] @events))
           (finally (cancellation/cancel! token) (swap! registry dissoc sid))))))

;; Regression, user report (paraphrased: "the search results are not sorted by
;; freshness"): a search answered in its own relevance order, which had nothing
;; to do with the order the same sessions are LISTED in, so scanning the results
;; meant reading dates that jumped up and down. The store now answers
;; freshest-first and NOTHING re-sorts it - a running session is not lifted over
;; that either, because a band that flips when a turn starts is exactly the motion
;; the navigator's own key just lost.
(defdescribe gateway-search-order-test
             (it "paints the store's freshest-first order and lifts nothing"
                 (with-redefs [lp/db-info
                               (constantly {:db :fake})

                               persistance/db-search-session-matches
                               (fn [_ _ _]
                                 [{:id "new" :rank 0} {:id "old" :rank 2} {:id "run" :rank 1}])

                               ;; A turn in flight is a FIELD on the row, never a place in the answer.
                               journal/live-turns
                               (constantly {"run" "turn-1"})]

                   (expect (= ["new" "old" "run"]
                              (mapv :session_id (state/search-session-matches "q")))))))

(defdescribe session-page-resolves-agent-name-once-per-workspace-test
             ;; Regression: every row reparsed all YAML tiers, including duplicate awaiting rows.
             (it
               "shares workspace identities across the window and awaiting rows, not requests"
               (let [calls
                     (atom [])

                     label
                     (atom "first")

                     roots
                     {"a" "/repo/a" "b" "/repo/a" "c" "/repo/b" "d" nil}

                     records
                     (mapv (fn [sid]
                             {:id sid :title sid :channel :api :created-at 1000})
                           ["a" "b" "c" "d" "unlisted"])]

                 (with-redefs-fn {#'lp/db-info (constantly ::db)
                                  #'lp/by-channel (constantly records)
                                  #'lp/by-id (into {} (map (juxt :id identity)) records)
                                  #'persistance/db-listed-session-turn-stats (constantly {})
                                  #'journal/live-turns (constantly {})
                                  #'journal/live-turn-id (constantly nil)
                                  #'journal/session-waiting? (constantly false)
                                  #'journal/waiting-requests (constantly {"a" [] "c" [] "d" []})
                                  #'state/resolve-workspace (fn [_ sid]
                                                              {:root (get roots sid)})
                                  #'state/session-summary-extra (fn [row _ _]
                                                                   row)
                                  #'config/agent-name (fn [workspace-root]
                                                        (swap! calls conj workspace-root)
                                                        (str @label ":" workspace-root))}
                   (fn []
                     (doseq [prefix ["first" "updated"]]
                       (reset! label prefix)
                       (reset! calls [])
                       (let [page (state/list-sessions-page :all {:limit 2})]
                         (expect (= ["a" "b"] (mapv #(get % "id") (:sessions page))))
                         (expect (= {"/repo/a" 1 "/repo/b" 1 nil 1} (frequencies @calls)))
                         (doseq [row (concat (:sessions page) (:awaiting page))]
                           (expect (= (str prefix ":" (get roots (get row "id")))
                                      (get row "agent_name")))))))))))

;; Regression: a whole-transcript read (the TUI's) read the iterations of each turn
;; on its own: 20 ms of a 40-turn transcript went to those reads. A windowed page
;; (the open of every session in the TUI and the Companion) did the same.
(defn- iteration-reads
  "Call `read` over three stored turns. Answer the batch reads, single reads,
   attachment reads, full turn lists and the result."
  [read]
  (let [singles
        (atom 0)

        batches
        (atom [])

        attachment-reads
        (atom 0)

        full-lists
        (atom 0)

        rows
        (mapv (fn [n]
                {:id (str "turn-" n) :position n :status :success})
              (range 3))]

    (with-redefs-fn {#'lp/db-info (constantly ::db)
                     #'persistance/db-list-session-turns (fn [_ _]
                                                           (swap! full-lists inc)
                                                           rows)
                     #'persistance/db-session-turn-window (turn-window rows)
                     #'persistance/db-read-session-turns (rows-by-id rows)
                     #'persistance/db-list-turns-attachments (fn [_ ids]
                                                               (zipmap ids (repeat [])))
                     #'persistance/db-list-iterations-attachments-meta (fn [_ _]
                                                                         (swap! attachment-reads
                                                                           inc)
                                                                         {})
                     #'persistance/db-list-session-turns-iterations
                     (fn [_ ids & _]
                       (swap! batches conj (vec ids))
                       (into {}
                             (map (fn [id]
                                    [(str id) [{:id (str id "-it") :position 0}]]))
                             ids))
                     #'persistance/db-list-session-turn-iterations (fn [_ _]
                                                                     (swap! singles inc)
                                                                     [])}
      (fn []
        (let [result (read)]
          {:batches @batches
           :singles @singles
           :attachment-reads @attachment-reads
           :full-lists @full-lists
           :result result})))))

(defdescribe transcript-reads-iterations-once-test
             (it "reads the iterations of every turn in one batch"
                 (let [{:keys [batches singles attachment-reads result]}
                       (iteration-reads #(state/transcript "sid"))]
                   (expect (= [["turn-0" "turn-1" "turn-2"]] batches))
                   (expect (= 0 singles))
                   (expect (= 1 attachment-reads))
                   (expect (= ["turn-0-it" "turn-1-it" "turn-2-it"]
                              (mapv #(get-in % ["iterations" 0 "id"]) result)))))
             ;; A windowed page listed the payload of every turn to cut its window:
             ;; 1.7 ms of a 200-turn page, against 0.9 ms for metadata and the window.
             (it "reads the iterations of a windowed page in one batch"
                 (let [{:keys [batches singles attachment-reads full-lists result]}
                       (iteration-reads #(state/transcript-page "sid"
                                                                {:limit 3 :iteration-limit 8}))]
                   (expect (= [["turn-0" "turn-1" "turn-2"]] batches))
                   (expect (= 0 singles))
                   (expect (= 1 attachment-reads))
                   (expect (= 0 full-lists))
                   (expect (= ["turn-0-it" "turn-1-it" "turn-2-it"]
                              (mapv #(get-in % ["iterations" 0 "id"]) (:turns result)))))))

(defdescribe
  session-page-reads-turn-stats-once-test
  ;; Regression: every row of a `GET /v1/sessions` page queried its own turn
  ;; stats, beside the store-wide query the page had already read
  ;; (52 of 84 native samples of a 100-row page), and resolved its
  ;; workspace twice: once for the path and once for the agent name.
  (it
    "decorates every row from the store-wide stats of the page"
    (let [per-session
          (atom 0)

          resolutions
          (atom 0)

          records
          (mapv (fn [sid]
                  {:id sid :title sid :channel :api :created-at 1000})
                ["a" "b" "c"])]

      (with-redefs-fn {#'lp/db-info (constantly ::db)
                       #'lp/by-channel (constantly records)
                       #'lp/by-id (into {} (map (juxt :id identity)) records)
                       #'persistance/db-listed-session-turn-stats
                       (constantly {"a" {:turn-count 3 :answer-count 2}})
                       #'persistance/db-session-turn-stats
                       (fn [_ _] (swap! per-session inc) nil)
                       #'journal/live-turns (constantly {})
                       #'journal/live-turn-id (constantly nil)
                       #'journal/session-waiting? (constantly false)
                       #'journal/waiting-requests (constantly {"b" []})
                       #'state/resolve-workspace (fn [_ _]
                                                   (swap! resolutions inc)
                                                   {:root "/repo"})
                       #'config/agent-name (constantly "vis")}
        (fn []
          (let [page (state/list-sessions-page :all {:limit 3})]
            (expect (= {"a" 3 "b" 0 "c" 0}
                       (into {} (map (juxt #(get % "id") #(get % "turn_count"))) (:sessions page))))
            (expect (= ["b"] (mapv #(get % "id") (:awaiting page))))
            (expect (= 0 @per-session))
            ;; The parked row reuses its decoration from the window.
            (expect (= 3 @resolutions)))))))
  ;; Regression: each row of a page read its session, workspace, agent and
  ;; routing lock on its own: 125 queries for a page of 20 rows.
  (it
    "decorates every row from the store facts read once for the page"
    (let [store-checks
          (atom 0)

          single-reads
          (atom 0)

          batches
          (atom [])

          single!
          (fn [& _]
            (swap! single-reads inc)
            nil)

          records
          (mapv (fn [sid]
                  {:id sid :title sid :channel :api :created-at 1000})
                ["a" "b" "c"])

          facts
          (into {}
                (map (fn [sid]
                       [sid
                        {:session {:id sid :title (str "stored " sid) :channel :api}
                         :workspace {:root (str "/repo/" sid)}
                         :agent (when (= "a" sid) {:parent_id "p" :leader_id "p" :status "running"})
                         :routing-locked? (= "b" sid)}]))
                ["a" "b" "c"])]

      (with-redefs-fn {#'lp/db-info (fn [] (swap! store-checks inc) ::db)
                       #'lp/session-read-marks (constantly {"a" 0 "b" 0})
                       #'lp/archived-session-group-ids (constantly #{})
                       #'lp/by-channel (constantly records)
                       #'lp/by-id single!
                       #'persistance/db-listed-session-turn-stats (constantly {})
                       #'persistance/db-session-page-facts (fn [_ ids]
                                                             (swap! batches conj (set ids))
                                                             (select-keys facts (map str ids)))
                       #'persistance/db-agent-info single!
                       #'persistance/db-routing-locked? single!
                       #'journal/live-turns (constantly {})
                       #'journal/live-turn-id (constantly nil)
                       #'journal/session-waiting? (constantly false)
                       #'journal/waiting-requests (constantly {"b" []})
                       #'state/resolve-workspace single!
                       #'config/agent-name (constantly "vis")}
        (fn []
          (let [page
                (state/list-sessions-page :all {:limit 2})

                rows
                (into {}
                      (map (juxt #(get % "id") identity))
                      (concat (:sessions page) (:awaiting page)))]

            (expect (= [#{"a" "b"}] @batches))
            (expect (= 0 @single-reads))
            (expect (= 1 @store-checks))
            (expect (= "stored a" (get-in rows ["a" "title"])))
            (expect (= "/repo/b" (get-in rows ["b" "workspace" "root"])))
            (expect (true? (get-in rows ["b" "agent" "routing_locked"])))
            (expect (= "subagent" (get-in rows ["a" "agent" "role"])))
            (expect (false? (get-in rows ["a" "agent" "routing_locked"]))))))))
  ;; Regression: a page whose batch store read failed opened with each row
  ;; read alone and left no trace of the failure in the gateway log.
  (it "logs a failed page read and still answers every row"
      (let [records
            (mapv (fn [sid]
                    {:id sid :title sid :channel :api :created-at 1000})
                  ["a" "b"])

            {:keys [value signals]}
            (tel/with-signals
              (with-redefs-fn {#'lp/db-info (constantly ::db)
                               #'lp/by-channel (constantly records)
                               #'lp/by-id (into {} (map (juxt :id identity)) records)
                               #'persistance/db-listed-session-turn-stats (constantly {})
                               #'persistance/db-session-page-facts (fn [_ _]
                                                                     (throw (ex-info "store locked"
                                                                                     {})))
                               #'journal/live-turns (constantly {})
                               #'journal/live-turn-id (constantly nil)
                               #'journal/session-waiting? (constantly false)
                               #'journal/waiting-requests (constantly {})
                               #'state/resolve-workspace (constantly {:root "/repo"})
                               #'config/agent-name (constantly "vis")}
                #(state/list-sessions-page :all {:limit 2})))

            failure
            (first (filter #(= :com.blockether.vis.internal.gateway.state/read-failed (:id %))
                           signals))]

        (expect (= ["a" "b"] (sort (map #(get % "id") (:sessions value)))))
        (expect (= :warn (:level failure)))
        (expect (= :page-facts (get-in failure [:data :read])))
        (expect (= "store locked" (get-in failure [:data :error]))))))

;; Regression: a navigator must follow liveness and content recency before paging.
(defdescribe
  gateway-session-live-order-test
  (it
    "keeps stars and drafts first, then live sessions and idle sessions newest first"
    (let [records
          [{:id "idle-new" :title "idle-new" :created-at 6000}
           {:id "live-old" :title "live-old" :created-at 1000}
           {:id "live-new" :title "live-new" :created-at 4000}
           {:id "live-tie" :title "live-tie" :created-at 4000}
           {:id "idle-old" :title "idle-old" :created-at 2000}
           {:id "starred" :title "starred" :created-at 0 :favorite-rank 1}
           {:id "draft" :created-at 0}]

          live
          (atom {"live-old" "turn-1" "live-new" "turn-2" "live-tie" "turn-3"})]

      (with-redefs [lp/db-info
                    (constantly nil)

                    persistance/db-listed-session-turn-stats
                    (constantly nil)

                    lp/by-channel
                    (constantly records)

                    journal/live-turns
                    (fn []
                      @live)

                    journal/waiting-requests
                    (constantly {})

                    state/soul
                    (fn [sid]
                      {"id" (str sid) "live" (contains? @live (str sid))})]

        (let [head
              (state/list-sessions-page :all {:limit 3 :dirty #{"draft"}})

              tail
              (state/list-sessions-page :all
                                        {:limit 10 :dirty #{"draft"} :after (:next-cursor head)})]

          (expect (= ["starred" "draft" "live-new"] (mapv #(get % "id") (:sessions head))))
          (expect (= ["live-tie" "live-old" "idle-new" "idle-old"]
                     (mapv #(get % "id") (:sessions tail)))))
        (reset! live {"idle-old" "turn-4"})
        (expect (= ["starred" "draft" "idle-old" "idle-new" "live-new" "live-tie" "live-old"]
                   (mapv #(get % "id")
                         (:sessions (state/list-sessions-page :all {:dirty #{"draft"}})))))))))

(defdescribe gateway-session-order-test
             (it "orders by content time alone, whatever happens to be running"
                 (let [order-summaries
                       #'state/order-session-summaries

                       sessions
                       [{"id" "idle-new" "live" false "modified_at" 4000}
                        {"id" "live-old" "live" true "modified_at" 1000}
                        {"id" "idle-old" "live" false "modified_at" 2000}
                        {"id" "live-new" "live" true "modified_at" (java.util.Date. 3000)}]]

                   (expect (= ["idle-new" "live-new" "idle-old" "live-old"]
                              (mapv #(get % "id") (order-summaries sessions)))))))

;; Regression, same report: with the band gone from the ordering key, a run parked on
;; a human sits wherever its content time puts it - past the end of the first window in
;; a big fleet - so the one state only the operator can clear had to reach a client
;; BESIDE the window instead of being lifted into it.
(defdescribe gateway-awaiting-beside-the-window-test
             (it "answers every parked session in full, outside the window"
                 (with-redefs [lp/db-info
                               (constantly nil)

                               persistance/db-listed-session-turn-stats
                               (constantly nil)

                               lp/by-channel
                               (fn [_]
                                 [{:id "fresh" :title "fresh" :created-at 3000}
                                  {:id "middle" :title "middle" :created-at 2000}
                                  {:id "parked" :title "parked" :created-at 1000}])

                               journal/waiting-requests
                               (constantly {"parked" [{"id" "req-1" "since" 1}]})

                               journal/session-waiting?
                               (fn [sid]
                                 (= "parked" (str sid)))

                               state/soul
                               (fn [sid]
                                 {"id" (str sid)
                                  "created_at" 1000
                                  "is_awaiting_input" (= "parked" (str sid))})]

                   (let [page (state/list-sessions-page :all {:limit 1})]
                     (expect (= ["fresh"] (mapv #(get % "id") (:sessions page))))
                     (expect (= 3 (:total page)))
                     ;; Deep in the fleet, absent from the window, and still complete here.
                     (expect (= ["parked"] (mapv #(get % "id") (:awaiting page))))))))

;; Regression, user report (paraphrased: "the list keeps jumping while I read it"): a
;; window was an OFFSET into an ordering RECOMPUTED per request, so a turn landing while a
;; client walked the pages shifted every row below it - one session arrived twice (a
;; duplicate id) and another vanished from the list, with the merged count still equal to
;; `total`, so nothing downstream could notice.
(defdescribe
  gateway-session-keyset-window-test
  (it
    "pages by the CURSOR of the last row, so a turn landing mid-walk cannot duplicate or drop one"
    (let [fleet (atom [{:id "e" :title "e" :created-at 5000} {:id "d" :title "d" :created-at 4000}
                       {:id "c" :title "c" :created-at 3000} {:id "b" :title "b" :created-at 2000}
                       {:id "a" :title "a" :created-at 1000}])]
      (with-redefs [lp/db-info (constantly nil)
                    persistance/db-listed-session-turn-stats (constantly nil)
                    lp/by-channel (fn [_]
                                    @fleet)
                    journal/waiting-requests (constantly {})
                    state/soul (fn [sid]
                                 ;; The decoration reports the same content time the ranking read,
                                 ;; so the window is the cut a fully decorated sort would have made.
                                 (let [id (str sid)]
                                   {"id" id
                                    "created_at" (some #(when (= id (:id %)) (:created-at %))
                                                       @fleet)}))]

        (let [head (state/list-sessions-page :all {:limit 2})]
          (expect (= ["e" "d"] (mapv #(get % "id") (:sessions head))))
          (expect (= "3:-4000:d" (:next-cursor head)))
          (expect (:has-more head))
          ;; A turn lands in the OLDEST session while the client is still
          ;; walking. Its content time is now the freshest in the fleet, so it
          ;; ranks to the very top - which under an offset pushed every row
          ;; below the head down one place.
          (swap! fleet (fn [rows]
                         (mapv #(if (= "a" (:id %)) (assoc % :created-at 9000) %) rows)))
          (let [page (state/list-sessions-page :all {:limit 2 :after (:next-cursor head)})]
            ;; `d` is not served twice and `c` is not skipped: the cursor names
            ;; a ROW, so the page after it is the same page whatever moved.
            (expect (= ["c" "b"] (mapv #(get % "id") (:sessions page))))
            (expect (= 5 (:total page)))
            (expect (not (:has-more page)))
            (expect (nil? (:next-cursor page))))))))
  (it "breaks a recency tie by id, so a cursor never skips the row beside it"
      (with-redefs [lp/db-info
                    (constantly nil)

                    persistance/db-listed-session-turn-stats
                    (constantly nil)

                    lp/by-channel
                    (fn [_]
                      [{:id "y" :title "y" :created-at 2000} {:id "x" :title "x" :created-at 2000}])

                    journal/waiting-requests
                    (constantly {})

                    state/soul
                    (fn [sid]
                      {"id" (str sid) "created_at" 1000})]

        (let [head (state/list-sessions-page :all {:limit 1})]
          (expect (= ["x"] (mapv #(get % "id") (:sessions head))))
          (expect (= "3:-2000:x" (:next-cursor head)))
          (expect (= ["y"]
                     (mapv #(get % "id")
                           (:sessions
                             (state/list-sessions-page :all {:limit 1 :after "3:-2000:x"}))))))))
  (it "reads a cursor back, and answers nil for anything that is not one"
      (expect (= [2 -4000 "d"] (state/parse-session-cursor "2:-4000:d")))
      ;; Only the first TWO colons end the numbers; the rest is the id.
      (expect (= [0 1 "a:b"] (state/parse-session-cursor "0:1:a:b")))
      ;; The two-part cursor the single-band order used is not one any more: a
      ;; recency alone cannot name a row in a banded list.
      (expect (nil? (state/parse-session-cursor "4000:d")))
      (expect (nil? (state/parse-session-cursor "4000")))
      (expect (nil? (state/parse-session-cursor "2:nope:d")))
      (expect (nil? (state/parse-session-cursor "2:-4000:")))
      (expect (nil? (state/parse-session-cursor "::d")))
      (expect (nil? (state/parse-session-cursor "")))
      (expect (nil? (state/parse-session-cursor nil)))))

;; Regression, user report ("we should go by pages ... and we should decide how many
;; documents a page holds"): the gateway ranked every session it had while the CLIENT
;; decided which of them the list actually shows and in what order, so a
;; `?root=&limit=` window was a different list at the same address - on one machine
;; 1034 sessions counted against 763 painted, the last page 27 pages out - and no
;; client could page anything without downloading the fleet first.
(def ^:private navigator-fleet
  "One of each kind of row: used, an abandoned tap, a starred empty, an empty
   holding unsent words, and a title-less session with a turn in flight."
  [{:id "used" :title "Refactor the pager" :created-at 3000} {:id "blank" :created-at 2500}
   {:id "starred" :created-at 2400 :favorite-rank 1} {:id "typed" :created-at 2300}
   {:id "busy" :created-at 100}])

(defn- navigator-page
  [opts]
  (with-redefs-fn {#'lp/db-info (constantly nil)
                   #'persistance/db-listed-session-turn-stats (constantly nil)
                   #'lp/by-channel (constantly navigator-fleet)
                   #'journal/live-turns (constantly {"busy" "turn-1"})
                   #'journal/waiting-requests (constantly {})
                   #'state/soul (fn [sid]
                                  {"id" (str sid)})}
    (fn []
      (state/list-sessions-page :all opts))))

(defn- navigator-ids [opts] (mapv #(get % "id") (:sessions (navigator-page opts))))

(defn- navigator-search
  "`state/search-sessions` over `navigator-fleet`, the store answering `matches`."
  [opts matches]
  (with-redefs-fn {#'lp/db-info (constantly nil)
                   #'persistance/db-listed-session-turn-stats (constantly nil)
                   #'lp/by-channel (constantly navigator-fleet)
                   #'journal/live-turns (constantly {"busy" "turn-1"})
                   #'journal/waiting-requests (constantly {})
                   #'state/soul (fn [sid]
                                  {"id" (str sid)})
                   #'state/search-session-matches (fn [_ _ & _scope]
                                                    matches)}
    (fn []
      (state/search-sessions opts))))

;; User report (paraphrased: "the session search should show recent sessions, like the
;; terminal's session list, and every surface should use one search API"): an empty
;; search showed nothing, and each client fetched the rows of its hits with a second read
;; and merged them into its own list. `search-sessions` answers both with list rows.
(defdescribe
  gateway-search-sessions-test
  (it "answers the RECENTS for a blank query, by content time alone"
      ;; The navigator lifts the star and the running turn; the recents do not.
      (expect (= ["starred" "busy" "used"] (navigator-ids {})))
      (let [head (navigator-search {:query "  " :limit 2} nil)]
        (expect (= ["used" "starred"] (mapv #(get % "id") (:sessions head))))
        (expect (= 3 (:total head)))
        (expect (:has-more head))
        (expect (= "0:-2400:starred" (:next-cursor head)))
        (expect (not-any? #(contains? % "match") (:sessions head)))
        (let [tail (navigator-search {:query "" :limit 2 :after (:next-cursor head)} nil)]
          (expect (= ["busy"] (mapv #(get % "id") (:sessions tail))))
          (expect (not (:has-more tail))))))
  (it "answers the matched list rows with their match, in the same order"
      (let [answer (navigator-search {:query "pager" :limit 10}
                                     [{:session_id "busy" :rank 2 :is_in_reply true :hits []}
                                      {:session_id "blank" :rank 0 :is_in_title true :hits []}
                                      {:session_id "used"
                                       :rank 0
                                       :is_in_title true
                                       :hits [{:side "request" :snippet "the pager" :at 5}]}])]
        ;; `blank` matched, but an abandoned tap is not in the list, so it is not a hit.
        (expect (= ["used" "busy"] (mapv #(get % "id") (:sessions answer))))
        (expect (= 2 (:total answer)))
        (expect (= "pager" (:query answer)))
        (expect
          (= {"rank" 0 "is_in_title" true "hits" [{"side" "request" "snippet" "the pager" "at" 5}]}
             (get (first (:sessions answer)) "match")))
        (expect (= 2 (get-in (second (:sessions answer)) ["match" "rank"])))))
  (it "answers nothing, not the whole list, when nothing matched"
      (let [answer (navigator-search {:query "zzz" :limit 10} [])]
        (expect (= [] (:sessions answer)))
        (expect (zero? (:total answer)))
        (expect (false? (:has-more answer)))
        (expect (nil? (:next-cursor answer))))))

(defdescribe
  gateway-search-scope-test
  (it "cuts project and group scopes before counting or paging recents and matches"
      (with-redefs [navigator-fleet
                    [{:id "a" :title "First" :created-at 4000 :project-id "p1" :group-id "g1"}
                     {:id "b" :title "Second" :created-at 3000 :project-id "p2" :group-id "g1"}
                     {:id "c" :title "Third" :created-at 2000 :project-id "p1" :group-id "g2"}
                     {:id "d" :title "Fourth" :created-at 1000 :project-id "p1" :group-id "g3"}]]
        (doseq [query ["" "needle"]]
          (let [matches (when (seq query) (mapv #(hash-map :session_id %) ["a" "b" "c" "d"]))
                opts
                {:query query :archived :include :project-id "p1" :group-ids #{"g1" "g2"} :limit 1}
                head (navigator-search opts matches)
                tail (navigator-search (assoc opts :after (:next-cursor head)) matches)]

            (expect (= ["a"] (mapv #(get % "id") (:sessions head))))
            (expect (= 2 (:total head)))
            (expect (:has-more head))
            (expect (= ["c"] (mapv #(get % "id") (:sessions tail))))
            (expect (= 2 (:total tail)))
            (expect (not (:has-more tail)))))
        (expect (zero? (:total (navigator-search {:query "" :archived :include :group-ids #{}}
                                                 nil)))))))

(defdescribe
  gateway-search-scopes-before-store-budgets-test
  (it
    "finds older scoped title and transcript matches beyond newer unscoped hits"
    (let [store (sqlite/db-open! :memory)]
      (try
        (let [store-row (fn [row]
                          (let [workspace (persistance/db-workspace-insert! store
                                                                            {:repo-id "search-test"
                                                                             :root "/search"
                                                                             :state :active})]
                            (assoc row
                              :id (sqlite/db-store-session! store
                                                            (assoc row
                                                              :channel :tui
                                                              :workspace-id (:id workspace))))))
              named (store-row
                      {:title "needle named" :created-at 1000 :project-id "p1" :group-id "g1"})
              asked (store-row {:title "Asked" :created-at 2000 :project-id "p1" :group-id "g2"})
              outside (store-row
                        {:title "needle outside" :created-at 3000 :project-id "p2" :group-id "g1"})
              rows [named asked outside]]

          (doseq [row [asked outside]]
            (sqlite/db-store-session-turn!
              store
              {:parent-session-id (:id row) :user-request "needle request" :status :done}))
          ;; Scope must precede both the FTS scan budget and the matching-session cap.
          (with-redefs-fn {#'sqlite/transcript-hit-scan-limit 1
                           #'sqlite/transcript-hit-sessions-limit 1
                           #'lp/db-info (constantly store)
                           #'lp/by-channel (constantly rows)
                           #'lp/session-read-marks (constantly {})
                           #'journal/live-turns (constantly {})
                           #'journal/waiting-requests (constantly {})
                           #'state/soul (fn [sid]
                                          {"id" (str sid)})}
            (fn []
              (let [opts {:query "needle"
                          :archived :include
                          :project-id "p1"
                          :group-ids #{"g1" "g2"}
                          :limit 1}
                    head (state/search-sessions opts)
                    tail (state/search-sessions (assoc opts :after (:next-cursor head)))]

                (expect (= 2 (:total head)))
                (expect (:has-more head))
                (expect
                  (= #{(str (:id named)) (str (:id asked))}
                     (into #{} (map #(get % "id")) (concat (:sessions head) (:sessions tail)))))
                (expect (not (:has-more tail)))
                (expect (zero? (:total (state/search-sessions (assoc opts :group-ids #{})))))))))
        (finally (sqlite/db-close! store))))))

(defdescribe
  gateway-owns-the-navigator-list-test
  "Which sessions are in the list, and where each one sits, is the GATEWAY's answer."
  (it "leaves out the taps nobody ever used, and counts what is left"
      ;; "New session" creates the row before the first message exists, so an
      ;; abandoned tap is a session with no title, no turns and nothing running.
      (expect (= ["starred" "busy" "used"] (navigator-ids {})))
      (expect (= 3 (:total (navigator-page {})))))
  (it "lists an empty session the reader marked, and bands it above the rest"
      ;; A star is the gateway's own fact; unsent words are the device's, and the
      ;; only part of this list it has to be told about.
      (expect (= ["starred" "typed" "busy" "used"] (navigator-ids {:dirty ["typed"]})))
      (expect (= 4 (:total (navigator-page {:dirty ["typed"]})))))
  (it "walks the bands with ONE cursor, so a page boundary inside them holds"
      (let [head (navigator-page {:limit 1 :dirty ["typed"]})]
        (expect (= ["starred"] (mapv #(get % "id") (:sessions head))))
        (expect (= "0:1:starred" (:next-cursor head)))
        (let [second-page (navigator-page {:limit 2 :after (:next-cursor head) :dirty ["typed"]})]
          ;; Across the band boundary: no row served twice, none skipped.
          (expect (= ["typed" "busy"] (mapv #(get % "id") (:sessions second-page))))
          (expect (= "2:-100:busy" (:next-cursor second-page))))))
  ;; Issue #484: an SDK caller created a session and did not find it in the
  ;; list, because a session with no title and no turns is not painted.
  (it "lists the empty sessions when the caller asks, and pages and counts them"
      (expect (= ["starred" "busy" "used" "blank" "typed"] (navigator-ids {:include-empty true})))
      (let [head
            (navigator-page {:limit 3 :include-empty true})

            tail
            (navigator-page {:limit 3 :include-empty true :after (:next-cursor head)})]

        (expect (= 5 (:total head)))
        (expect (:has-more head))
        (expect (= ["blank" "typed"] (mapv #(get % "id") (:sessions tail))))
        (expect (not (:has-more tail)))
        (expect (nil? (:next-cursor tail))))
      (expect (= ["starred" "busy" "used"] (navigator-ids {:include-empty false})))))

;; Regression, reported in this Vis session ("po co my w ogóle wysyłamy wiersze ... to
;; powinny być najpotrzebniejsze rzeczy"): every listed session carried the prose it
;; opened with (`first_request` - 228 bytes a row, a QUARTER of a 20-row window) plus
;; `external_id` and `owner_id`, which no client paints. The prose was not free either:
;; finding it grouped `user_request` over EVERY turn in the store on every list read.
(defdescribe
  session-row-is-what-a-picker-paints-test
  (it "keeps the store's opening prose out of a listed row"
      (let [stats
            {"used" {:turn-count 2
                     :latest-turn-at (java.util.Date. 3000)
                     :first-request "Refactor the pager so it stops draining the fleet"}}

            page
            (with-redefs-fn {#'lp/db-info (constantly :db)
                             #'persistance/db-listed-session-turn-stats (constantly stats)
                             #'lp/by-channel (constantly [{:id "used"
                                                           :title "Refactor the pager"
                                                           :created-at 3000}])
                             #'journal/live-turns (constantly {})
                             #'journal/waiting-requests (constantly {})
                             #'state/soul (fn [sid]
                                            {"id" (str sid)})}
              (fn []
                (state/list-sessions-page :all {})))

            row
            (first (:sessions page))]

        (expect (= "used" (get row "id")))
        (expect (= 2 (get row "turn_count")))
        (expect (not (contains? row "first_request")))))
  (it "carries neither the owner nor the channel's own id"
      (let [row (with-redefs-fn {#'lp/by-id (constantly {:id "used"
                                                         :channel :cli
                                                         :title "Refactor the pager"
                                                         :created-at 3000
                                                         :external-id "chat-42"
                                                         :owner-id "local"})
                                 #'lp/db-info (constantly :db)
                                 #'persistance/db-session-turn-stats
                                 (constantly {:turn-count 2
                                              :latest-turn-at (java.util.Date. 3000)
                                              :first-request
                                              "Refactor the pager so it stops draining"})
                                 #'journal/live-turn-id (constantly nil)
                                 #'journal/session-waiting? (constantly false)
                                 #'smodel/pending-pref (constantly [false nil])}
                  (fn []
                    (state/soul "used")))]
        (expect (= "used" (get row "id")))
        (expect (= 2 (get row "turn_count")))
        (expect (not (contains? row "first_request")))
        (expect (not (contains? row "external_id")))
        (expect (not (contains? row "owner_id"))))))

;; Regression, user report (paraphrased: a dying gateway is restarted and the sessions it
;; killed mid-answer carry no mark at all in the companion list, not even the one a new
;; answer gets). `reconcile-orphaned-turns!` writes the verdict to the STORE at startup,
;; and the row flattened it away: `status` is derived from this process's registry, which
;; is empty exactly after that restart, so every swept session reported itself idle.
(defdescribe
  soul-interrupted-verdict-test
  (it "carries the store's verdict as was_interrupted"
      (let [row (with-redefs-fn {#'lp/by-id (constantly {:id "s-killed" :channel :api :title "t"})
                                 #'lp/db-info (constantly :db)
                                 #'persistance/db-session-turn-stats
                                 (constantly
                                   {:turn-count 3 :answer-count 3 :latest-turn-interrupted? true})
                                 #'journal/live-turn-id (constantly nil)
                                 #'journal/session-waiting? (constantly false)
                                 #'smodel/pending-pref (constantly [false nil])}
                  (fn []
                    (state/soul "s-killed")))]
        (expect (true? (get row "was_interrupted")))
        ;; This process never ran the killed turn, so `status` cannot say it — which is
        ;; the whole reason the verdict needs a field of its own.
        (expect (= "idle" (get row "status")))))
  (it "says false for a session that simply went idle"
      (let [row (with-redefs-fn {#'lp/by-id (constantly {:id "s-idle" :channel :api :title "t"})
                                 #'lp/db-info (constantly :db)
                                 #'persistance/db-session-turn-stats
                                 (constantly
                                   {:turn-count 3 :answer-count 3 :latest-turn-interrupted? false})
                                 #'journal/live-turn-id (constantly nil)
                                 #'journal/session-waiting? (constantly false)
                                 #'smodel/pending-pref (constantly [false nil])}
                  (fn []
                    (state/soul "s-idle")))]
        (expect (false? (get row "was_interrupted")))
        (expect (false? (get row "was_failed")))))
  ;; Vis session 32bcc713: a failed turn must not disappear into an idle row.
  (it "carries a failed turn's verdict independently of interruption"
      (let [row (with-redefs-fn {#'lp/by-id (constantly {:id "s-failed" :channel :api :title "t"})
                                 #'lp/db-info (constantly :db)
                                 #'persistance/db-session-turn-stats
                                 (constantly
                                   {:turn-count 3 :answer-count 3 :latest-turn-failed? true})
                                 #'journal/live-turn-id (constantly nil)
                                 #'journal/session-waiting? (constantly false)
                                 #'smodel/pending-pref (constantly [false nil])}
                  (fn []
                    (state/soul "s-failed")))]
        (expect (true? (get row "was_failed")))
        (expect (false? (get row "was_interrupted")))
        (expect (= "idle" (get row "status")))))
  ;; ALWAYS present, like `favorite_rank`: a client merging this row onto a cached one
  ;; has to see the mark taken away, not merely not-mentioned.
  (it "stays on the row even when the store has nothing to say"
      (let [row (with-redefs-fn {#'lp/by-id (constantly {:id "s-bare" :channel :api :title "t"})
                                 #'lp/db-info (constantly nil)
                                 #'persistance/db-session-turn-stats (constantly nil)
                                 #'journal/live-turn-id (constantly nil)
                                 #'journal/session-waiting? (constantly false)
                                 #'smodel/pending-pref (constantly [false nil])}
                  (fn []
                    (state/soul "s-bare")))]
        (expect (contains? row "was_interrupted"))
        (expect (false? (get row "was_interrupted")))
        (expect (contains? row "was_failed"))
        (expect (false? (get row "was_failed"))))))

;; The human's ARCHIVE behaves like the star: the gateway owns it, every client reads the
;; same stamp, and the row CARRIES the field even when it is empty - a client merging this
;; row onto a cached one has to see an archive taken away, not merely not-mentioned.
(defdescribe soul-carries-the-archive-stamp-test
             (it "says when the session was put away, and stays present while it is not"
                 (let [row
                       (fn [session]
                         (with-redefs-fn {#'lp/by-id (constantly session)
                                          #'lp/db-info (constantly nil)
                                          #'persistance/db-session-turn-stats (constantly nil)
                                          #'journal/live-turn-id (constantly nil)
                                          #'journal/session-waiting? (constantly false)
                                          #'smodel/pending-pref (constantly [false nil])}
                           (fn []
                             (state/soul (:id session)))))

                       active
                       (row {:id "s-active" :channel :api :title "t"})

                       filed
                       (row {:id "s-filed"
                             :channel :api
                             :title "t"
                             :archived-at #inst "2024-05-01T10:00:00.000Z"})]

                   (expect (contains? active "archived_at"))
                   (expect (nil? (get active "archived_at")))
                   (expect (some? (get filed "archived_at"))))))

;; The archive is a CUT on the RANKING, so a session put away leaves the window, the
;; awaiting shelf and the total TOGETHER: a navigator counting rows no page can paint is
;; the bug the project window already answered for.
(defdescribe
  gateway-session-archive-cut-test
  (it
    "hides the archive by default and answers it only when the caller names the view"
    (with-redefs [lp/db-info
                  (constantly nil)

                  persistance/db-session-turn-stats
                  (constantly nil)

                  lp/by-channel
                  (fn [_]
                    [{:id "active" :title "active" :created-at 3000}
                     {:id "filed"
                      :title "filed"
                      :created-at 2000
                      :archived-at #inst "2024-05-01T10:00:00.000Z"}])

                  journal/waiting-requests
                  (constantly {"filed" [{:id "req-1" :since 1}]})

                  journal/session-waiting?
                  (fn [sid]
                    (= "filed" (str sid)))

                  state/soul
                  (fn [sid]
                    {"id" (str sid) "created_at" 1000 "is_awaiting_input" (= "filed" (str sid))})]

      (let [page (state/list-sessions-page :all {:limit 1})]
        (expect (= ["active"] (mapv #(get % "id") (:sessions page))))
        ;; The total counts the list the client can actually walk.
        (expect (= 1 (:total page)))
        ;; An archived session parked on a human is not a chore anyone can do from a
        ;; list that does not show it, so it leaves the awaiting shelf too.
        (expect (= [] (mapv #(get % "id") (:awaiting page)))))
      (let [page (state/list-sessions-page :all {:limit 1 :archived :include})]
        (expect (= ["active"] (mapv #(get % "id") (:sessions page))))
        (expect (= 2 (:total page)))
        (expect (= ["filed"] (mapv #(get % "id") (:awaiting page)))))
      ;; What a REVEAL asks for: the archive alone.
      (let [page (state/list-sessions-page :all {:limit 1 :archived :only})]
        (expect (= ["filed"] (mapv #(get % "id") (:sessions page))))
        (expect (= 1 (:total page)))))))

;; One visibility rule, two places it can come from: a session is out of sight when it
;; carries its OWN stamp or when the GROUP holding it does. Archiving a shelf never
;; stamps the conversations standing on it, so unarchiving it restores exactly the set
;; that was visible before.
(defdescribe
  gateway-archived-group-hides-its-sessions-test
  (it
    "takes a group's sessions out of every band and gives them back under the reveal"
    (with-redefs [lp/db-info
                  (constantly nil)

                  persistance/db-session-turn-stats
                  (constantly nil)

                  lp/archived-session-group-ids
                  (constantly #{"shelf"})

                  lp/by-channel
                  (fn [_]
                    [{:id "loose" :title "loose" :created-at 3000}
                     ;; filed on the shelf the human put away, never stamped itself
                     {:id "filed" :title "filed" :created-at 2000 :group-id "shelf"}
                     {:id "open" :title "open" :created-at 1000 :group-id "active"}
                     ;; archived on its own INSIDE a group that is still active
                     {:id "stamped"
                      :title "stamped"
                      :created-at 500
                      :group-id "active"
                      :archived-at #inst "2024-05-01T10:00:00.000Z"}])

                  journal/waiting-requests
                  (constantly {"filed" [{:id "req-1" :since 1}]})

                  journal/session-waiting?
                  (fn [sid]
                    (= "filed" (str sid)))

                  state/soul
                  (fn [sid]
                    {"id" (str sid) "created_at" 1000 "is_awaiting_input" (= "filed" (str sid))})]

      (let [ids
            (fn [page k]
              (mapv #(get % "id") (k page)))

            page
            (fn [opts]
              (state/list-sessions-page :all (merge {:limit 10} opts)))]

        (let [default (page {})]
          (expect (= ["loose" "open"] (ids default :sessions)))
          (expect (= 2 (:total default)))
          ;; A chore nobody can reach from a list that does not show the row is not a
          ;; chore: the shelf takes the awaiting band with it too.
          (expect (= [] (ids default :awaiting))))
        ;; ... and out of the group shelves a client paints beside the window
        (let [aside (page {:grouped "aside"})]
          (expect (= ["loose"] (ids aside :sessions)))
          (expect (= ["open"] (ids aside :grouped))))
        (let [revealed (page {:archived :only})]
          (expect (= ["filed" "stamped"] (ids revealed :sessions)))
          (expect (= 2 (:total revealed)))
          (expect (= ["filed"] (ids revealed :awaiting))))
        (let [both (page {:archived :include})]
          (expect (= ["loose" "filed" "open" "stamped"] (ids both :sessions)))
          (expect (= 4 (:total both))))
        ;; What a GROUP's own reveal asks for: the rows archived inside a group that is
        ;; still active, and - when the group itself is away - everything it holds.
        (expect (= ["stamped"] (ids (page {:group-id "active" :archived :only}) :sessions)))
        (expect (= ["open"] (ids (page {:group-id "active"}) :sessions)))
        (expect (= ["filed"] (ids (page {:group-id "shelf" :archived :only}) :sessions)))))
    (with-redefs [lp/db-info
                  (constantly nil)

                  persistance/db-session-turn-stats
                  (constantly nil)

                  ;; the shelf is back
                  lp/archived-session-group-ids
                  (constantly #{})

                  lp/by-channel
                  (fn [_]
                    [{:id "loose" :title "loose" :created-at 3000}
                     {:id "filed" :title "filed" :created-at 2000 :group-id "shelf"}
                     {:id "stamped"
                      :title "stamped"
                      :created-at 500
                      :group-id "active"
                      :archived-at #inst "2024-05-01T10:00:00.000Z"}])

                  journal/waiting-requests
                  (constantly {})

                  journal/session-waiting?
                  (constantly false)

                  state/soul
                  (fn [sid]
                    {"id" (str sid) "created_at" 1000})]

      ;; Unarchiving the group brings back the member it hid and nothing else: the
      ;; session that owns a stamp of its own stays put away.
      (let [page (state/list-sessions-page :all {:limit 10})]
        (expect (= ["loose" "filed"] (mapv #(get % "id") (:sessions page))))
        (expect (= 2 (:total page)))))))

;; The two questions every archive write asks before it changes anything: is this session
;; already put away - its own stamp, or the shelf holding it - and is somebody still
;; waiting on work inside it.
(defdescribe gateway-archive-write-guards-test
             (it "reads the archive exactly the way the lists do: own stamp OR the group's"
                 (with-redefs [lp/archived-session-group-ids
                               (constantly #{"shelf"})

                               lp/by-id
                               (fn [sid]
                                 ({"stamped" {:id "stamped"
                                              :archived-at #inst "2024-05-01T10:00:00.000Z"}
                                   "filed" {:id "filed" :group-id "shelf"}
                                   "open" {:id "open" :group-id "active"}}
                                  (str sid)))]

                   (expect (true? (state/session-archived? "stamped")))
                   ;; Never stamped itself: the shelf it stands on is what puts it away.
                   (expect (true? (state/session-archived? "filed")))
                   (expect (false? (state/session-archived? "open")))
                   ;; A session this gateway does not know is not archived - its 404 says so.
                   (expect (nil? (state/session-archived? "nobody")))))
             (it "counts a running turn, a queued turn and an open prompt as work in flight"
                 (with-redefs [journal/live-turn-id
                               (fn [sid]
                                 (when (= "running" (str sid)) "turn-1"))

                               journal/session-waiting?
                               (fn [sid]
                                 (= "asked" (str sid)))

                               state/list-queued-turns
                               (fn [sid]
                                 (when (= "queued" (str sid)) [{"turn_id" "turn-2"}]))]

                   (expect (true? (state/session-working? "running")))
                   (expect (true? (state/session-working? "queued")))
                   ;; A question nobody answered is work too: archiving would hide the asking.
                   (expect (true? (state/session-working? "asked")))
                   (expect (false? (state/session-working? "idle")))))
             (it "names the member holding a whole shelf up, and nil when the group is idle"
                 (with-redefs [lp/session-group-session-ids
                               (fn [gid]
                                 (when (= "shelf" (str gid)) ["idle-one" "running" "idle-two"]))

                               journal/live-turn-id
                               (fn [sid]
                                 (when (= "running" (str sid)) "turn-1"))

                               journal/session-waiting?
                               (constantly false)

                               state/list-queued-turns
                               (constantly nil)]

                   (expect (= "running" (state/busy-session-in-group "shelf")))
                   (expect (nil? (state/busy-session-in-group "empty"))))))

;; Regression: SDK reactivation could miss a ping between terminal state and journal cleanup.
(defdescribe
  council-wake-after-terminal-marker-test
  (it "accepts a local terminal even while its machine-wide marker remains"
      (doseq [status ["completed" "failed" "cancelled" "suspended"]]
        (with-redefs-fn {#'state/registry (atom {"peer" {:turns {"ended" {:status status}}}})
                         #'persistance/db-get-session (constantly {:id "peer"})
                         #'journal/live-turns (constantly {"peer" "ended"})}
          #(expect (true? (#'state/council-wake-eligible? ::db "peer")) status))))
  (it "does not treat a different live turn or an unfinished local turn as idle"
      (doseq [[status marker] [["completed" "elsewhere"] ["running" "ended"]]]
        (with-redefs-fn {#'state/registry (atom {"peer" {:turns {"ended" {:status status}}}})
                         #'persistance/db-get-session (constantly {:id "peer"})
                         #'journal/live-turns (constantly {"peer" marker})}
          #(expect (false? (#'state/council-wake-eligible? ::db "peer")) [status marker]))))
  (it "still refuses a paused queue or a current local turn"
      (doseq [held [{:queue-paused true} {:current-turn "next"}]]
        (with-redefs-fn {#'state/registry (atom {"peer" (assoc held
                                                          :turns {"ended" {:status "completed"}})})
                         #'persistance/db-get-session (constantly {:id "peer"})
                         #'journal/live-turns (constantly {"peer" "ended"})}
          #(expect (false? (#'state/council-wake-eligible? ::db "peer")) held)))))

;; Regression, reported in Vis session 3c5c6319: the user stopped the leader turn, and each later
;; subagent result started one more leader turn.
(defdescribe
  council-wake-after-a-stop-test
  (let [run (fn [agent f]
              (with-redefs-fn {#'state/registry (atom {"lead" {:turns {}}})
                               #'persistance/db-get-session (constantly {:id "lead"})
                               #'persistance/db-agent-info (constantly agent)
                               #'journal/live-turns (constantly {})}
                f))]
    (it "keeps a stopped session idle until a turn ends without a stop"
        (run nil
             (fn []
               (#'state/note-stop! "lead" {:status "cancelled"})
               (expect (false? (state/council-wake-eligible? ::db "lead")))
               (#'state/note-stop! "lead" {:status "completed"})
               (expect (true? (state/council-wake-eligible? ::db "lead"))))))
    (it "leaves the stop of a managed subagent to its team rule"
        (run {:session_id "lead" :status "cancelled"}
             (fn []
               (#'state/note-stop! "lead" {:status "cancelled"})
               (expect (true? (state/council-wake-eligible? ::db "lead"))))))
    ;; resources/tla/runtime/CouncilLeaderWake.tla: a restart empties the registry, not the store.
    (it "keeps a stopped session idle after a gateway restart"
        (run nil
             (fn []
               (with-redefs-fn {#'persistance/db-list-session-turns-meta
                                (constantly [{:status :completed} {:status :cancelled}])}
                 #(expect (false? (state/council-wake-eligible? ::db "lead"))))
               (with-redefs-fn {#'persistance/db-list-session-turns-meta
                                (constantly [{:status :cancelled} {:status :completed}])}
                 #(expect (true? (state/council-wake-eligible? ::db "lead")))))))))

;; Regression, reported in Vis session 74b502e2: a 429 failed the leader turn. Then each of its
;; four subagent results started one more leader turn, and each one failed with the same error.
(defdescribe
  council-wake-holds-during-a-rate-limit-test
  (let [limited
        {:status "failed" :content [{"type" "error" "code" "provider_rate_limit"}]}

        entry
        (fn [id]
          {:entry_id id
           :group_id "g"
           :author_session_id (str "child-" id)
           :content (str "result " id)})

        run
        (fn [agent f]
          (let [submitted
                (atom [])

                scheduled
                (atom [])

                ;; The hold marks of the store: entry id to session id.
                marks
                (atom (sorted-map))]

            (with-redefs-fn {#'state/registry (atom {"lead" {:turns {}}})
                             #'toggles/enabled? (constantly true)
                             #'state/council-wake-eligible? (constantly true)
                             #'council/default-group (constantly "g")
                             #'lp/db-info (constantly ::db)
                             #'persistance/db-agent-info (constantly agent)
                             #'persistance/db-council-hold!
                             (fn [_ id sid held?]
                               (if held? (swap! marks assoc id sid) (swap! marks dissoc id)))
                             #'persistance/db-council-held (fn [_]
                                                             (mapv (fn [[id sid]]
                                                                     {:session-id sid
                                                                      :entry (entry id)})
                                                                   @marks))
                             #'state/schedule-held-wakes! (fn [sid ms]
                                                            (swap! scheduled conj [sid ms]))
                             ;; The turn that takes an entry binds its ping.
                             #'state/submit-turn! (fn [_ opts]
                                                    (swap! submitted conj opts)
                                                    (apply swap! marks dissoc
                                                      (get-in opts [:council-ping :entry-id])
                                                      (get-in opts [:engine-opts :council-later-entry-ids]))
                                                    {:turn {}})}
              #(f submitted scheduled))))

        end-hold!
        (fn []
          (swap! @#'state/registry assoc-in ["lead" :rate-limit :until] 0))]

    (it "holds each notification while the rate limit lasts and schedules one release"
        (run nil
             (fn [submitted scheduled]
               (#'state/note-rate-limit! "lead" limited)
               (doseq [id [1 2 3 4]]
                 (expect (state/council-wake! ::db "lead" (entry id))))
               (expect (= [] @submitted))
               (expect (= 1 (count @scheduled)))
               (expect (<= 1 (second (first @scheduled)) 60000)))))
    (it "gives the held notifications to one turn when the hold ends"
        (run nil
             (fn [submitted _]
               (#'state/note-rate-limit! "lead" limited)
               (doseq [id [1 2 3 4]]
                 (state/council-wake! ::db "lead" (entry id)))
               (end-hold!)
               (#'state/release-held-wakes! "lead")
               (expect (= [1] (mapv #(get-in % [:council-ping :entry-id]) @submitted)))
               (expect (str/includes? (:request (first @submitted))
                                      "Council notifications #1, #2, #3, #4."))
               (expect (= "result 1\n\nresult 2\n\nresult 3\n\nresult 4"
                          (:display-request (first @submitted))))
               (expect (= [2 3 4] (get-in (first @submitted) [:engine-opts :council-later-entry-ids]))
                       "the turn stores every entry that it took")
               (expect (nil? (:council-held (get @@#'state/registry "lead")))))))
    ;; Review 2026-11-17: the held entries were only in the registry of the gateway.
    (it "gives the held notifications to their session after the gateway starts again"
        (run nil
             (fn [submitted _]
               (#'state/note-rate-limit! "lead" limited)
               (doseq [id [1 2]]
                 (state/council-wake! ::db "lead" (entry id)))
               ;; A new process has no registry entry of the hold.
               (reset! @#'state/registry {"lead" {:turns {}}})
               (expect (= 2 (state/restore-held-wakes!)))
               (expect (= [1] (mapv #(get-in % [:council-ping :entry-id]) @submitted)))
               (expect (= [2] (get-in (first @submitted) [:engine-opts :council-later-entry-ids])))
               (expect (str/includes? (:request (first @submitted))
                                      "Council notifications #1, #2."))
               (expect (= 0 (state/restore-held-wakes!)) "a turn took the entries"))))
    (it "holds them again when the release comes before the end of the hold"
        (run nil
             (fn [submitted scheduled]
               (#'state/note-rate-limit! "lead" limited)
               (state/council-wake! ::db "lead" (entry 1))
               (#'state/release-held-wakes! "lead")
               (expect (= [] @submitted))
               (expect (= 2 (count @scheduled)))
               (expect (= [1]
                          (mapv :entry_id
                                (get-in @@#'state/registry ["lead" :council-held :entries])))))))
    (it "doubles the hold for each rate limit in a row and clears it after another end"
        (run nil
             (fn [_ _]
               (let [hold-ms (fn [patch]
                               (let [before (util/now-ms)]
                                 (#'state/note-rate-limit! "lead" patch)
                                 (some-> (get-in @@#'state/registry ["lead" :rate-limit :until])
                                         (- before))))]
                 (expect (<= 60000 (hold-ms limited) 61000))
                 (expect (<= 120000 (hold-ms limited) 121000))
                 (expect (nil? (hold-ms {:status "completed" :content []})))
                 (expect (<= 60000 (hold-ms limited) 61000))))))
    (it "starts the follow-up turn of a managed subagent during the hold"
        (run {:status "failed" :iterations_used 0 :iteration_budget 10}
             (fn [submitted scheduled]
               (#'state/note-rate-limit! "lead" limited)
               (with-redefs-fn {#'agents/wake-allowed? (constantly true)
                                #'agents/queue-turn! (constantly (constantly nil))}
                 #(state/council-wake! ::db "lead" (entry 1)))
               (expect (= [1] (mapv #(get-in % [:council-ping :entry-id]) @submitted)))
               (expect (= [] @scheduled)))))))

;; Regression, reported in this Vis session ("dalej wisi a jesteśmy przy 1h już"): the
;; stall watchdog failed a turn, the registry recorded `turn.failed`, but the journal
;; write carrying it was lost and the machine-wide liveness marker stayed. `soul`
;; trusted the marker over its own terminal, so the session read `running` for an hour.
(defdescribe soul-heals-a-stale-liveness-marker-test
             (it "ignores AND retracts a marker naming a turn this registry already ended"
                 (let [registry
                       (atom {"stale" {:turns {"T-1" {:status "failed" :role "assistant"}}
                                       :turn-order ["T-1"]
                                       :current-turn nil}})

                       retracted
                       (atom [])

                       row
                       (with-redefs-fn {#'state/registry registry
                                        #'lp/by-id (constantly
                                                     {:id "stale" :channel :cli :title "Stalled"})
                                        #'lp/db-info (constantly nil)
                                        #'journal/live-turn-id (constantly "T-1")
                                        #'journal/retract-live! (fn [sid]
                                                              (swap! retracted conj (str sid)))
                                        #'journal/session-waiting? (constantly false)
                                        #'smodel/pending-pref (constantly [false nil])}
                         (fn []
                           (state/soul "stale")))]

                   (expect (= "idle" (get row "status")))
                   (expect (false? (get row "live")))
                   (expect (nil? (get row "current_turn_id")))
                   (expect (= ["stale"] @retracted))))
             (it "still reports a sibling process's turn this registry never saw"
                 (let [row (with-redefs-fn
                             {#'state/registry (atom {})
                              #'lp/by-id (constantly {:id "sib" :channel :cli :title "Elsewhere"})
                              #'lp/db-info (constantly nil)
                              #'journal/live-turn-id (constantly "T-9")
                              #'journal/retract-live! (fn [_]
                                                    (throw (ex-info "must not retract" {})))
                              #'journal/session-waiting? (constantly false)
                              #'smodel/pending-pref (constantly [false nil])}
                             (fn []
                               (state/soul "sib")))]
                   (expect (= "running" (get row "status")))
                   (expect (true? (get row "live")))
                   (expect (= "T-9" (get row "current_turn_id"))))))

;; Regression, same report: a project header carried the GATEWAY's tally while the rows
;; under it were the client's own filtered list, so the header said 1034 over pages that
;; held 763 - the two numbers could only agree by accident.
(defdescribe
  gateway-header-count-is-the-page-count-test
  (it "counts a project exactly as its own pages fill"
      (let [fleet [{:id "s1" :title "One" :created-at 300} {:id "s2" :title "Two" :created-at 200}
                   ;; Never used: not in the list, and not in the header either.
                   {:id "s3" :created-at 100}]]
        (with-redefs-fn {#'lp/db-info (constantly ::db)
                         #'lp/projects (constantly [])
                         #'persistance/db-listed-session-turn-stats (constantly nil)
                         #'lp/by-channel (constantly fleet)
                         #'state/session-project-root (constantly "/repo/a")
                         #'journal/live-turns (constantly {})
                         #'journal/waiting-requests (constantly {})
                         #'state/soul (fn [sid]
                                        {"id" (str sid)})}
          (fn []
            (let [overview (state/projects-overview)
                  header (get-in (into {}
                                       (map (fn [p]
                                              [(get p "root") p]))
                                       (:projects overview))
                                 ["/repo/a" "session_count"])]

              (expect (= 2 header))
              (expect (= header (:total (state/list-sessions-page :all {:root "/repo/a"}))))
              (expect (= 2 (:session_count overview)))))))))

;; User report: a workflow run works in its own folder and its session is in a group of
;; the project. No list of that project showed the session.
(defdescribe
  grouped-session-lists-in-the-project-of-its-group-test
  (it
    "lists and counts a session in a group under the folder of the project of that group"
    (let [store (sqlite/db-open! :memory)]
      (try (let [project
                 (persistance/db-create-project! store {:name "Shop" :workspace-root "/repo/shop"})
                 group
                 (persistance/db-create-session-group! store (:id project) {:name "Workflows"})
                 fleet [{:id "run"
                         :title "Run"
                         :created-at 300
                         :project-id (:id project)
                         :group-id (:id group)}
                        {:id "plain" :title "Plain" :created-at 200 :project-id (:id project)}
                        {:id "other" :title "Other" :created-at 100}]
                 roots {"run" "/repo/run-1" "plain" "/repo/shop" "other" "/repo/other"}]

             (with-redefs-fn {#'lp/db-info (constantly store)
                              #'lp/projects (constantly [])
                              #'persistance/db-listed-session-turn-stats (constantly nil)
                              #'lp/by-channel (constantly fleet)
                              #'state/session-project-root (fn [_ sid]
                                                             (get roots (str sid)))
                              #'journal/live-turns (constantly {})
                              #'journal/waiting-requests (constantly {})
                              #'state/soul (fn [sid]
                                             {"id" (str sid)})}
               (fn []
                 (let [page (state/list-sessions-page :all {:root "/repo/shop" :grouped :aside})
                       counts (into {}
                                    (map (juxt #(get % "root") #(get % "session_count")))
                                    (:projects (state/projects-overview)))]

                   (expect (= ["plain"] (mapv #(get % "id") (:sessions page))))
                   (expect (= ["run"] (mapv #(get % "id") (:grouped page))))
                   (expect (= {"/repo/shop" 2 "/repo/other" 1} counts))))))
           (finally (sqlite/db-close! store))))))

;; Regression, this Vis session (paraphrased: "the TUI should use the limit on the session
;; list too"): a channel that wanted ONE project's tab set, or the session a short id
;; names, downloaded the whole fleet and filtered the answer in its own process.
(defn- three-session-window
  "One `list-sessions-page` answer over a fixed three-session fleet."
  [opts]
  (with-redefs-fn {#'lp/db-info (constantly ::db)
                   #'lp/projects (constantly [])
                   #'persistance/db-listed-session-turn-stats (constantly nil)
                   #'lp/by-channel (constantly
                                     [{:id "aa11" :title "One" :created-at 300 :project-id "p1"}
                                      {:id "aa22" :title "Two" :created-at 200 :project-id "p2"}
                                      {:id "bb33" :title "Three" :created-at 100 :project-id "p1"}])
                   #'journal/live-turns (constantly {})
                   #'journal/waiting-requests (constantly {})
                   #'state/soul (fn [sid]
                                  {"id" (str sid)})}
    (fn []
      (state/list-sessions-page :all opts))))

(defdescribe gateway-cuts-the-window-to-the-question-test
             (it "answers one project's tab set instead of the fleet"
                 (let [got (three-session-window {:project-id "p1"})]
                   (expect (= ["aa11" "bb33"] (mapv #(get % "id") (:sessions got))))
                   (expect (= 2 (:total got)))))
             (it "answers the session a short id names"
                 (let [got (three-session-window {:id-prefix "aa" :limit 2})]
                   (expect (= ["aa11" "aa22"] (mapv #(get % "id") (:sessions got))))
                   (expect (= 2 (:total got)))))
             (it "answers the rows a set of ids names, in its OWN order"
                 ;; What a picker holding ONE window paints a search hit outside it with.
                 (let [got (three-session-window {:ids ["bb33" "aa22"]})]
                   (expect (= ["aa22" "bb33"] (mapv #(get % "id") (:sessions got))))
                   (expect (= 2 (:total got)))))
             (it "leaves the list whole when the window asks nothing of it"
                 (expect (= 3 (:total (three-session-window {}))))))

;; Regression, user report (paraphrased: "the No project header says one session and the
;; pager under it says 128 pages"): a session whose workspace does not resolve is counted
;; under the BLANK root by `projects-overview`, and a client pages that shelf with `?root=`.
;; Read as no cut at all, the gateway answered it with the whole fleet - one session in the
;; header over every other project's pages, carrying their filed sessions with it.
(defn- with-rootless-fleet
  "A fleet of three sessions where one of them belongs to no project at all."
  [f]
  (with-redefs-fn {#'lp/db-info (constantly ::db)
                   #'lp/projects (constantly [])
                   #'persistance/db-listed-session-turn-stats (constantly nil)
                   #'lp/by-channel (constantly [{:id "rooted-1" :title "One" :created-at 300}
                                                {:id "loose" :title "Two" :created-at 200}
                                                {:id "rooted-2" :title "Three" :created-at 100}])
                   #'state/session-project-root (fn [_ sid]
                                                  (when-not (= "loose" (str sid)) "/repo/a"))
                   #'journal/live-turns (constantly {})
                   #'journal/waiting-requests (constantly {})
                   #'state/soul (fn [sid]
                                  {"id" (str sid)})}
    f))

(defdescribe
  gateway-answers-the-shelf-of-rootless-sessions-test
  (it "cuts a blank root to the sessions no project holds"
      (with-rootless-fleet (fn []
                             (let [got (state/list-sessions-page :all {:root ""})]
                               (expect (= ["loose"] (mapv #(get % "id") (:sessions got))))
                               (expect (= 1 (:total got)))))))
  (it "still narrows a named root to that project alone"
      (with-rootless-fleet (fn []
                             (let [got (state/list-sessions-page :all {:root "/repo/a"})]
                               (expect (= ["rooted-1" "rooted-2"]
                                          (mapv #(get % "id") (:sessions got))))
                               (expect (= 2 (:total got)))))))
  (it "counts that shelf exactly as its own project header counts it"
      (with-rootless-fleet (fn []
                             (let [header (->> (:projects (state/projects-overview))
                                               (filter #(= "" (get % "root")))
                                               first)]
                               (expect (= 1 (get header "session_count")))
                               (expect (= (get header "session_count")
                                          (:total (state/list-sessions-page :all {:root ""})))))))))

;; Regression, user report (paraphrased: "groups should be outside the paging, and there is
;; no way to tell whether a session is in a group at all"): a client painted its group bands
;; from the CURRENT PAGE, so a session filed deeper in the fleet was missing from its own
;; group until the reader paged down to it (BLO-167).
(defn- grouped-fleet-window
  "One `list-sessions-page` answer over a fleet where two sessions are filed."
  [opts]
  (with-redefs-fn {#'lp/db-info (constantly ::db)
                   #'lp/projects (constantly [])
                   #'persistance/db-listed-session-turn-stats (constantly nil)
                   #'lp/by-channel (constantly
                                     [{:id "loose1" :title "One" :created-at 400}
                                      {:id "filed1" :title "Two" :created-at 300 :group-id "g1"}
                                      {:id "loose2" :title "Three" :created-at 200}
                                      {:id "filed2" :title "Four" :created-at 100 :group-id "g2"}])
                   #'journal/live-turns (constantly {})
                   #'journal/waiting-requests (constantly {})
                   #'state/soul (fn [sid]
                                  {"id" (str sid)})}
    (fn []
      (state/list-sessions-page :all opts))))

(defdescribe
  gateway-keeps-group-shelves-outside-the-window-test
  (it "answers the filed sessions complete, beside a window of the loose ones"
      (let [got (grouped-fleet-window {:limit 1 :grouped "aside"})]
        (expect (= ["loose1"] (mapv #(get % "id") (:sessions got))))
        ;; Deeper in the fleet than this window reaches, and still whole here.
        (expect (= ["filed1" "filed2"] (mapv #(get % "id") (:grouped got))))
        ;; The pager printed under the shelves counts the LOOSE sessions alone.
        (expect (= 2 (:total got)))
        (expect (:has-more got))))
  (it "walks the loose sessions alone once the shelves stand aside"
      (let [head
            (grouped-fleet-window {:limit 1 :grouped "aside"})

            tail
            (grouped-fleet-window {:limit 1 :grouped "aside" :after (:next-cursor head)})]

        (expect (= ["loose2"] (mapv #(get % "id") (:sessions tail))))
        (expect (not (:has-more tail)))))
  (it "leaves every session in the window when no caller asks for shelves"
      (let [got (grouped-fleet-window {})]
        (expect (= ["loose1" "filed1" "loose2" "filed2"] (mapv #(get % "id") (:sessions got))))
        (expect (empty? (:grouped got)))
        (expect (= 4 (:total got)))))
  ;; A wall of groups would be a wall of shelves on the first paint, so a client
  ;; paging its bands names the page it is painting and the shelves follow it.
  (it "paints only the shelves the band window names"
      (let [got (grouped-fleet-window {:limit 1 :grouped "aside" :group-ids ["g2"]})]
        (expect (= ["filed2"] (mapv #(get % "id") (:grouped got))))
        ;; The loose window never moves when the bands turn.
        (expect (= ["loose1"] (mapv #(get % "id") (:sessions got))))
        (expect (= 2 (:total got)))))
  (it "answers no shelf at all for a band window that names none"
      (let [got (grouped-fleet-window {:limit 1 :grouped "aside" :group-ids []})]
        (expect (= [] (mapv #(get % "id") (:grouped got))))
        ;; A filed session is out of the page whether or not its band is on screen.
        (expect (= ["loose1"] (mapv #(get % "id") (:sessions got))))
        (expect (= 2 (:total got)))))
  ;; A shelf is a whole band, so it does not PAGE: re-shipping it under every
  ;; cursor sent the entire filed fleet again with each tail window - measured
  ;; 184KB for a second page of five sessions, 19KB without it.
  (it "ships the shelves on the HEAD window alone"
      (let [head
            (grouped-fleet-window {:limit 1 :grouped "aside"})

            tail
            (grouped-fleet-window {:limit 1 :grouped "aside" :after (:next-cursor head)})]

        (expect (= ["filed1" "filed2"] (mapv #(get % "id") (:grouped head))))
        ;; ABSENT on the tail, never an empty vector: a reader that cannot tell
        ;; "not shipped on this window" from "this project has no bands" wipes the
        ;; shelves the head already painted the moment it turns to page two.
        (expect (not (contains? tail :grouped)))
        ;; The loose cut, the total and the cursor do not move with it.
        (expect (= ["loose2"] (mapv #(get % "id") (:sessions tail))))
        (expect (= 2 (:total tail)))
        (expect (not (:has-more tail))))))

;; Regression, live gateway log: a project poll with `grouped=aside` decorated and sent
;; all 615 sessions of one group (about 560KB) while the app painted at most 60 of them,
;; and each poll took about 400ms when turns ran.
(defdescribe
  gateway-cuts-each-shelf-to-the-shelf-limit-test
  (it "decorates only the rows each shelf paints and counts the rest"
      (let [decorated
            (atom #{})

            seeded
            (atom nil)

            got
            (with-redefs-fn
              {#'lp/db-info (constantly ::db)
               #'lp/projects (constantly [])
               #'persistance/db-listed-session-turn-stats
               (constantly {"f5" {:answer-count 1 :latest-turn-failed? true}
                            "f6" {:answer-count 2}
                            "f7" {:answer-count 3}})
               #'lp/session-read-marks (constantly {"f5" 0 "f6" 0})
               #'lp/seed-session-read-marks! (fn [_ fresh] (reset! seeded fresh))
               #'lp/by-channel (constantly
                                 [{:id "loose" :title "Loose" :created-at 400}
                                  {:id "f1" :title "1" :created-at 300 :group-id "g1"}
                                  {:id "f2" :title "2" :created-at 250 :group-id "g1"}
                                  {:id "f3" :title "3" :created-at 200 :group-id "g1"}
                                  {:id "f4" :title "4" :created-at 150 :group-id "g1"}
                                  {:id "f5" :title "5" :created-at 120 :group-id "g1"}
                                  {:id "f6" :title "6" :created-at 110 :group-id "g1"}
                                  {:id "f7" :title "7" :created-at 100 :group-id "g2"}])
               #'journal/live-turns (constantly {"f3" "turn-3"})
               #'journal/waiting-requests (constantly {"f4" [{:id "request"}]})
               #'state/soul (fn [sid]
                              (swap! decorated conj (str sid))
                              {"id" (str sid)})}
              #(state/list-sessions-page :all
                                         {:limit 5 :grouped "aside" :order :recent :shelf-limit 2}))]

        (expect (= ["f1" "f2" "f7"] (mapv #(get % "id") (:grouped got))))
        (expect (= [{:group-id "g1" :sessions 4 :live 1 :awaiting 1 :unread 1 :stopped 1}]
                   (:grouped-rest got)))
        ;; The loose window, the parked row beside it and the shelf rows. Never f3,
        ;; f5 or f6.
        (expect (= #{"loose" "f4" "f1" "f2" "f7"} @decorated))
        ;; A row behind the limit is met all the same, so its NEXT answer reads as NEW.
        (expect (= 3 (get @seeded "f7")))
        (expect (= 0 (get @seeded "f3")))
        (expect (not (contains? @seeded "f5")))))
  (it "keeps every shelf whole without a shelf limit"
      (let [got (grouped-fleet-window {:limit 1 :grouped "aside"})]
        (expect (= ["filed1" "filed2"] (mapv #(get % "id") (:grouped got))))
        (expect (not (contains? got :grouped-rest))))))

;; Regression: a SINGLE-session payload (`GET`/`PATCH /v1/sessions/:sid`, `PUT
;; /v1/sessions/:sid/group`) carried `project_id`/`project_name` and no path at all,
;; because only the LIST path attached the lean `workspace`. A client keys a row to
;; its project BY PATH, so that row keyed to the empty path and painted a SECOND
;; project header beside the one the session was already under.
(defn- with-pathed-fleet
  "Run `f` over a two-session fleet whose workspaces `resolve` answers."
  [resolve f]
  (let [records [{:id "a" :title "A" :channel :api :created-at 1000}
                 {:id "b" :title "B" :channel :api :created-at 900}]]
    (with-redefs-fn {#'lp/db-info (constantly ::db)
                     #'lp/projects (constantly [])
                     #'lp/by-channel (constantly records)
                     #'lp/by-id (into {} (map (juxt :id identity)) records)
                     #'persistance/db-listed-session-turn-stats (constantly {})
                     #'journal/live-turns (constantly {})
                     #'journal/live-turn-id (constantly nil)
                     #'journal/waiting-requests (constantly {})
                     #'journal/session-waiting? (constantly false)
                     #'state/resolve-workspace (fn [_db sid]
                                                 (resolve sid))
                     #'config/agent-name (constantly "vis")}
      f)))

(defn- repo-workspace [sid] {:root (str "/repo/" sid) :label (str "L" sid)})

(defdescribe
  gateway-every-session-payload-carries-its-path-test
  (it "carries the lean workspace on a single-session soul"
      (with-pathed-fleet repo-workspace
                         (fn []
                           (let [ws (get (state/soul "a") "workspace")]
                             (expect (map? ws))
                             (expect (= {"root" "/repo/a" "label" "La"} ws))))))
  (it "answers the SAME workspace value in a list row and in a single read"
      (with-pathed-fleet repo-workspace
                         (fn []
                           (let [rows (:sessions (state/list-sessions-page :all {:limit 2}))]
                             (expect (= 2 (count rows)))
                             (doseq [row rows]
                               (expect (contains? row "workspace"))
                               (expect (= (get (state/soul (get row "id")) "workspace")
                                          (get row "workspace"))))))))
  ;; An unresolvable workspace must leave the key OUT, never ship an empty path:
  ;; an empty path is the `No project` bucket, which is the wrong header again.
  (it "omits the key when the workspace cannot be resolved"
      (with-pathed-fleet (constantly nil)
                         (fn []
                           (expect (not (contains? (state/soul "a") "workspace")))
                           (let [row (first (:sessions (state/list-sessions-page :all {:limit 1})))]
                             (expect (not (contains? row "workspace"))))))))

;; The overview is embedded in every HEAD read of the session list, and grouping it
;; costs one workspace resolution PER SESSION: measured 0.30-0.36s over 1899
;; sessions, which made a `limit=1` head read cost 0.59-0.65s against 0.19s for a
;; tail page. It is cached - and a cached COUNT would be a bug, so the fingerprint
;; holds every fact the tally reads.
(defn- counted-overview
  "`projects-overview` over a fleet whose facts the caller supplies, beside the
   number of workspace resolutions that answer paid for."
  [{:keys [records live waiting marks roots]}]
  (let [resolutions (atom 0)]
    (with-redefs-fn {#'lp/db-info (constantly ::db)
                     #'lp/projects (constantly [])
                     #'persistance/db-listed-session-turn-stats (constantly {})
                     #'lp/by-channel (constantly records)
                     #'lp/session-read-marks (constantly (or marks {}))
                     #'journal/live-turns (constantly (or live {}))
                     #'journal/waiting-requests (constantly (or waiting {}))
                     #'state/resolve-workspace (fn [_db sid]
                                                 (swap! resolutions inc)
                                                 {:root (get roots sid)})}
      (fn []
        [(state/projects-overview) @resolutions]))))

(def ^:private two-project-fleet
  {:records [{:id "a" :title "A" :created-at 300} {:id "b" :title "B" :created-at 200}]
   :roots {"a" "/repo/a" "b" "/repo/b"}})

(defn- overview-stats-reads
  "Store-wide stats queries that one `projects-overview` paid for when handed `facts`."
  [dirty facts-of]
  (let [reads
        (atom 0)

        {:keys [records roots]}
        two-project-fleet]

    (reset! @#'state/projects-overview-cache nil)
    (with-redefs-fn {#'lp/db-info (constantly ::db)
                     #'lp/projects (constantly [])
                     #'persistance/db-listed-session-turn-stats (fn [& _]
                                                           (swap! reads inc)
                                                           {})
                     #'lp/by-channel (constantly records)
                     #'lp/session-read-marks (constantly {})
                     #'journal/live-turns (constantly {})
                     #'journal/waiting-requests (constantly {})
                     #'state/resolve-workspace (fn [_db sid]
                                                 {:root (get roots sid)})}
      (fn []
        (try (let [facts
                   (facts-of)

                   answer
                   (state/projects-overview :all dirty facts)]

               [(:session_count answer) @reads])
             (finally (reset! @#'state/projects-overview-cache nil)))))))

(defdescribe
  gateway-caches-the-projects-overview-test
  ;; A head read of `GET /v1/sessions` ran the store-wide stats query and the ranking
  ;; twice: once for its page and once for the overview it embeds.
  (it "reuses the facts of the page it rides beside"
      (let [facts (fn []
                    {:channel :all
                     :unsent #{}
                     :reader-id @#'state/default-reader-id
                     :stats {}
                     :live {}
                     :ranking (@#'state/session-ranking :all {} {} #{})
                     :marks {}})]
        (expect (= [2 0] (overview-stats-reads nil facts)))
        (expect (= [2 1] (overview-stats-reads ["a"] facts)))
        (expect (= [2 1] (overview-stats-reads nil (constantly nil))))))
  (it "answers the same counts twice and resolves no workspace the second time"
      (let [[first-answer first-resolutions]
            (counted-overview two-project-fleet)

            [second-answer second-resolutions]
            (counted-overview two-project-fleet)]

        (expect (= 2 (:project_count first-answer)))
        (expect (= 2 (:session_count first-answer)))
        (expect (pos? first-resolutions))
        (expect (zero? second-resolutions))
        (expect (= (dissoc first-answer :server_time_ms) (dissoc second-answer :server_time_ms)))))
  (it "recounts when a session starts running"
      (let [[_ _]
            (counted-overview two-project-fleet)

            [answer resolutions]
            (counted-overview (assoc two-project-fleet :live {"a" "t1"}))]

        (expect (pos? resolutions))
        (expect (= 1 (:live_count answer)))
        (expect (= 1
                   (->> (:projects answer)
                        (filter #(= "/repo/a" (get % "root")))
                        first
                        (#(get % "live_count")))))))
  (it "recounts when a session parks on a human"
      (let [[_ _]
            (counted-overview two-project-fleet)

            [answer resolutions]
            (counted-overview (assoc two-project-fleet :waiting {"b" [:req]}))]

        (expect (pos? resolutions))
        (expect (= 1 (:awaiting_count answer)))))
  (it "recounts when a session joins the fleet"
      (let [[_ _]
            (counted-overview two-project-fleet)

            [answer resolutions]
            (counted-overview (-> two-project-fleet
                                  (update :records conj {:id "c" :title "C" :created-at 100})
                                  (assoc-in [:roots "c"] "/repo/a")))]

        (expect (pos? resolutions))
        (expect (= 3 (:session_count answer)))))
  ;; A root MOVE is a fact the fingerprint cannot see in the session rows, so the
  ;; workspace root counter is part of it. `/cd` moves a root without this namespace.
  (it "recounts after a session's root moves under it"
      (let [[_ _]
            (counted-overview two-project-fleet)

            moved
            (inc (long (workspace/root-change-count)))

            [answer resolutions]
            (with-redefs-fn {#'workspace/root-change-count (constantly moved)}
              (fn []
                (counted-overview (assoc-in two-project-fleet [:roots "a"] "/repo/b"))))]

        (expect (pos? resolutions))
        (expect (= 1 (:project_count answer))))))

;; Regression, user report: a long block lost most of its Activity steps.
;; The gateway cut every `block.activity` frame to 16,000 characters and every text
;; field to 2,000, below the contract page that already bounds the frame
;; (`x-vis-max-page-rows`, `x-vis-page-target-bytes`) and keeps later rows pageable
;; through `history`. The rows it cut never reached the client.
(defn- activity-of
  [rows]
  (:activity (nth (#'state/form-activity-chunk->event
                   {:phase :form-activity
                    :position 0
                    :activity {:state "running" :counts {:running 1} :rows rows}})
                  2)))

(defn- activity-rows
  [n text]
  (mapv (fn [i]
          {:id (str "row-" i)
           :sequence i
           :operation "shell.run"
           :presenter "command"
           :signal "observation"
           :state "succeeded"
           :summary "read one observed file"
           :resources []
           :evidence [{:kind "text" :text text}]})
        (range n)))

(defdescribe
  block-activity-ships-the-page-whole-test
  (it "ships every row of a full page and omits none"
      (let [rows
            (activity-rows activity-contract/page-row-limit (apply str (repeat 1000 "x")))

            shipped
            (activity-of rows)]

        (expect (= rows (:rows shipped)))))
  (it "ships evidence text the contract allows without cutting it"
      (let [rows (activity-rows 1 (apply str (repeat activity-contract/detail-byte-limit "x")))]
        (expect (= rows (:rows (activity-of rows)))))))

;; The bands of one project are a WALL a human keeps growing, so the list a client
;; paints them from is a window with a total of its own - what its pager prints.
(defn- paged-band-wall
  "`list-session-groups-page` over a project holding four bands in manual order."
  [opts]
  (with-redefs-fn {#'lp/session-groups (fn [_pid _opts]
                                         [{:id "g1" :name "One" :session-count 2}
                                          {:id "g2" :name "Two" :session-count 3}
                                          {:id "g3" :name "Three" :session-count 5}
                                          {:id "g4" :name "Four" :session-count 7}])}
    (fn []
      (state/list-session-groups-page "p1" opts))))

(defdescribe gateway-pages-the-wall-of-bands-test
             (it "cuts one page out of the wall and counts the whole of it"
                 (let [got (paged-band-wall {:limit 2 :offset 2})]
                   (expect (= ["Three" "Four"] (mapv #(get % "name") (:groups got))))
                   (expect (= 4 (:total got)))
                   (expect (= 2 (:limit got)))
                   (expect (= 2 (:offset got)))
                   (expect (not (:has-more got)))))
             ;; A count over a wall is a count OF THE WALL: the sum follows the whole
             ;; list, so a reader walking the bands does not watch it change.
             (it "counts the sessions filed across every band, not this page's"
                 (let [got (paged-band-wall {:limit 2 :offset 2})]
                   (expect (= 17 (:session-total got)))
                   (expect (= 17 (:session-total (paged-band-wall {}))))))
             (it "tells a pager there is another page of bands to turn to"
                 (let [got (paged-band-wall {:limit 2})]
                   (expect (= ["One" "Two"] (mapv #(get % "name") (:groups got))))
                   (expect (= 0 (:offset got)))
                   (expect (:has-more got))))
             (it "answers the whole wall when no window is asked for"
                 (let [got (paged-band-wall {})]
                   (expect (= 4 (count (:groups got))))
                   (expect (nil? (:limit got)))
                   (expect (not (:has-more got)))))
             (it "runs off the end of the wall without an exception"
                 (let [got (paged-band-wall {:limit 2 :offset 9})]
                   (expect (= [] (:groups got)))
                   (expect (= 4 (:total got)))
                   (expect (not (:has-more got))))))

;; Regression, user report (paraphrased: "clicking a session suddenly makes it the
;; freshest thing and it jumps to the top, and after the gateway restarts the empty
;; report: the navigator key read the registry's `:last-active` TOUCH clock -
;; `append-event!` and `set-session-model!` bump it, and a daemon start stamps every
;; session with one hydration time. It no longer reaches a client at all; the old
;; spelling stays in the row below so the order is proven against ANY stray key.
(defdescribe gateway-session-touch-order-test
             (it "orders by content time alone, whatever else a row carries"
                 (let [ids
                       (fn [rows]
                         (mapv #(get % "id") (#'state/order-session-summaries rows)))

                       worked
                       [{"id" "worked" "created_at" 1000 "modified_at" 2000}
                        {"id" "turnless" "created_at" 1500}]

                       touched
                       [{"id" "worked" "created_at" 1000 "modified_at" 2000}
                        {"id" "turnless" "created_at" 1500 "last_active_at" 9000}]]

                   (expect (= ["worked" "turnless"] (ids worked)))
                   ;; The two payloads differ ONLY in the touch, so the sequence must
                   ;; be identical: no motion without a change of content.
                   (expect (= (ids worked) (ids touched))))))

(defdescribe
  running-form-activity-resume-test
  "A reconnect replays one materialized Activity snapshot, not the revisions that led to it."
  (it
    "replaces transient revisions with the durable settled snapshot and keeps it through block.output"
    (let [sid
          (str (java.util.UUID/randomUUID))

          tid
          "turn-activity"

          registry
          @#'state/registry

          saved
          @registry]

      (with-redefs [journal/publish! (fn [& _])]
        (try
          (reset! registry {sid {:next-seq 0 :current-turn tid :turns {tid {:turn_id tid}}}})
          (state/append-event! sid "turn.started" {:turn_id tid :request "Inspect"})
          (state/append-event! sid "block.started" {:turn_id tid :iteration 1 :form_index 0})
          (state/append-event! sid
                               "block.activity"
                               {:turn_id tid
                                :iteration 1
                                :form_index 0
                                :activity {:state "running"
                                           :counts {:running 1 :succeeded 0 :failed 0 :cancelled 0}
                                           :rows []}}
                               {:store? false})
          (state/append-event! sid
                               "block.activity"
                               {:turn_id tid
                                :iteration 1
                                :form_index 0
                                :activity {:state "running"
                                           :counts {:running 2 :succeeded 0 :failed 0 :cancelled 0}
                                           :rows []}}
                               {:store? false})
          (let [replay (get-in (replay/attachment-snapshot sid "activity-resume")
                        ["turn" "frames"])
                activities (filterv #(= "block.activity" (get % "type")) replay)]

            (expect (= 1 (count activities)))
            (expect (= 2 (get-in activities [0 "activity" "counts" "running"]))))
          (state/append-event! sid
                               "block.activity"
                               {:turn_id tid
                                :iteration 1
                                :form_index 0
                                :activity {:state "running"
                                           :counts {:running 3 :succeeded 0 :failed 0 :cancelled 0}
                                           :rows []}})
          (state/append-event! sid
                               "block.output"
                               {:turn_id tid :iteration 1 :form_index 0 :stdout "done"})
          (let [activities (filterv #(= "block.activity" (get % "type"))
                             (replay/events-since sid 0))]
            (expect (= 1 (count activities)))
            (expect (= 3 (get-in activities [0 "activity" "counts" "running"]))))
          (finally (state/unsubscribe! sid "activity-resume") (reset! registry saved)))))))

(defdescribe
  running-turn-progress-resume-test
  "A client that attaches mid-wait replays the current progress ticker, not a generic phase."
  (it
    "keeps only the latest turn.progress of the session in the replay ring"
    (let [sid
          (str (java.util.UUID/randomUUID))

          tid
          "turn-progress"

          registry
          @#'state/registry

          saved
          @registry]

      (with-redefs [journal/publish! (fn [& _])]
        (try
          (reset! registry {sid {:next-seq 0 :current-turn tid :turns {tid {:turn_id tid}}}})
          (state/append-event! sid "turn.started" {:turn_id tid :request "Wait"})
          (state/append-event! sid
                               "turn.progress"
                               {:turn_id tid :progress "provider-call" :iteration 1}
                               {:store? false})
          (state/append-event! sid "block.started" {:turn_id tid :iteration 1 :form_index 0})
          (state/append-event!
            sid
            "turn.progress"
            {:turn_id tid :progress "tool" :iteration 1 :phrase "waiting up to 320s for: sleep 280"}
            {:store? false})
          ;; A notice with clocks stays live only and never replaces the kept ticker.
          (state/append-event! sid
                               "turn.progress"
                               {:turn_id tid :progress "running-block" :iteration 1 :busy_ms 60000}
                               {:store? false})
          (let [replay (get-in (replay/attachment-snapshot sid "progress-resume")
                        ["turn" "frames"])
                progress (filterv #(= "turn.progress" (get % "type")) replay)]

            (expect (= 1 (count progress)))
            (expect (= ["turn.started" "block.started" "turn.progress"]
                       (mapv #(get % "type") replay))))
          (finally (state/unsubscribe! sid "progress-resume") (reset! registry saved)))))))

(defdescribe
  queue-failure-pause-test
  (it
    "holds only later requests after a failure and resumes them explicitly"
    (let [sid
          "queue-pause-test"

          reg
          @#'state/registry

          evs
          (atom [])

          seed!
          (fn []
            (reset! reg {sid {:next-seq 0
                              :current-turn nil
                              :turn-order ["q1" "q2"]
                              :turns {"q1" {:turn_id "q1" :status "failed"}
                                      "q2" {:turn_id "q2" :status "queued" :queued_at 2}}}})
            (reset! evs []))]

      (try (with-redefs-fn {#'state/append-event! (fn [_ type payload & _]
                                                    (swap! evs conj [type payload]))
                            #'state/drain-next-queued! (fn [_ & _]
                                                         (swap! evs conj [:drained nil]))
                            #'state/left-queued-by-cancel? (fn [_ _]
                                                             false)
                            #'cancellation/cancelled? (fn [_]
                                                        false)}
             (fn []
               (seed!)
               (#'state/after-turn-terminal!
                sid
                "q1"
                {:failed? true :cancel-token :token :stalled? false})
               (expect (= [["queue.paused" {:reason "turn_failed" :held 1}]] @evs))
               (expect (= "failed" (get-in @reg [sid :turns "q1" :status])))
               (expect (= "queued" (get-in @reg [sid :turns "q2" :status])))
               (expect (some? (state/queue-paused-info sid)))
               (reset! evs [])
               (state/resume-queue! sid {:auto? false})
               (expect (= ["queue.resumed" :drained] (mapv first @evs)))
               (expect (nil? (state/queue-paused-info sid)))))
           (finally (swap! reg dissoc sid))))))

(defdescribe
  queue-failure-submit-resume-test
  ;; A new message is the advertised recovery action after a provider failure.
  ;; Publish the resume before its worker starts, not after it finishes.
  (it
    "resumes a fresh submission immediately, draining only on success and holding on failure"
    (doseq [failed? [false true]]
      (let [sid (str (java.util.UUID/randomUUID))
            registry @#'state/registry
            saved @registry
            events (atom [])
            launched (atom [])
            token (cancellation/cancellation-token)]

        (try
          (swap! registry assoc
            sid
            {:next-seq 0
             :turn-order ["failed" "held"]
             :idempotency {"failed-client" "failed" "held-client" "held"}
             :turns {"failed" {:turn_id "failed" :status "failed"}
                     "held"
                     {:turn_id "held" :status "queued" :request "next request" :queued_at 2}}})
          (with-redefs-fn {#'lp/by-id (constantly {:id sid})
                           #'scoped/values (constantly {})
                           #'state/session-model (constantly nil)
                           #'state/append-event! (fn [_ type payload & _]
                                                   (swap! events conj [type payload]))
                           #'state/launch-turn-worker! (fn [_ tid _ _]
                                                         (swap! launched conj
                                                           [tid (state/queue-paused-info sid)])
                                                         (swap! events conj ["launched" tid]))}
            (fn []
              (#'state/after-turn-terminal! sid "failed" {:failed? true :cancel-token token})
              (expect (some? (state/queue-paused-info sid)))
              ;; Background attach and transport replays are not new user intent.
              (expect (nil? (state/drain-idle! sid)))
              (doseq [client-id ["failed-client" "held-client"]]
                (expect (:idempotent? (state/submit-turn! sid
                                                          {:request "try again"
                                                           :idempotency-key client-id}))))
              (expect (some? (state/queue-paused-info sid)))
              (expect (empty? @launched))
              (let [request {:request "try again" :idempotency-key "retry"}
                    result (state/submit-turn! sid request)
                    tid (get-in result [:turn "turn_id"])]

                (expect (= "streaming" (get-in result [:turn "status"])))
                (expect (nil? (state/queue-paused-info sid)))
                (expect (= [[tid nil]] @launched))
                (expect (= ["queue.paused" "queue.resumed" "launched"] (mapv first @events)))
                (expect (= ["queue.resumed" {:is_auto false}] (second @events)))
                (expect (:idempotent? (state/submit-turn! sid request)))
                (expect (= 3 (count @events)))
                (expect (= "failed" (get (state/get-turn sid "failed") "status")))
                (expect (= "queued" (get (state/get-turn sid "held") "status")))
                (swap! registry update
                  sid
                  #(-> %
                       (dissoc :current-turn)
                       (assoc-in [:turns tid :status] (if failed? "failed" "completed"))))
                (#'state/after-turn-terminal! sid tid {:failed? failed? :cancel-token token})
                (if failed?
                  (do (expect (= [[tid nil]] @launched))
                      (expect (some? (state/queue-paused-info sid)))
                      (expect (= "queued" (get (state/get-turn sid "held") "status"))))
                  (do (expect (= [[tid nil] ["held" nil]] @launched))
                      (expect (nil? (state/queue-paused-info sid)))
                      (expect (= "streaming" (get (state/get-turn sid "held") "status"))))))))
          (finally (reset! registry saved)))))))

(defdescribe
  queue-late-failure-pause-test
  (it "does not re-pause a recovery that started before the old failure's queue handling"
      (let [sid
            (str (java.util.UUID/randomUUID))

            registry
            @#'state/registry

            saved
            @registry

            events
            (atom [])]

        (try (swap! registry assoc
               sid
               {:next-seq 0
                :current-turn "retry"
                :turn-order ["failed" "held" "retry"]
                :turns {"failed" {:turn_id "failed" :status "failed"}
                        "held" {:turn_id "held" :status "queued" :queued_at 2}
                        "retry" {:turn_id "retry" :status "running"}}})
             (with-redefs [state/append-event! (fn [_ type _ & _]
                                                 (swap! events conj type))]
               (#'state/after-turn-terminal!
                sid
                "failed"
                {:failed? true :cancel-token (cancellation/cancellation-token)})
               (expect (nil? (state/queue-paused-info sid)))
               (expect (empty? @events))
               (expect (= "retry" (get-in @registry [sid :current-turn])))
               (expect (= "queued" (get-in @registry [sid :turns "held" :status]))))
             (finally (reset! registry saved))))))

(defdescribe
  gateway-resource-bounds-test
  (it "retains only the configured replay tail and remembers what it evicted"
      (with-redefs-fn {#'state/EVENT_RING_MAX (delay 3)}
        (fn []
          (let [conj-ring
                (deref #'state/conj-ring)

                [entry retired]
                (reduce (fn [[entry retired] event] (conj-ring entry event retired))
                        [{} []]
                        (map #(hash-map "seq" %) [1 2 3 4 5]))]

            (expect (= [3 4 5] (mapv #(get % "seq") (:events entry))))
            (expect (= [1 2] (mapv #(get % "seq") retired)))
            (expect (instance? com.blockether.vis.internal.gateway.replay_ring.Ring
                               (:events entry)))
            ;; Seqs 1 and 2 left the ring: a resume at or below 2 cannot be
            ;; served from it, and only this high-water says so.
            (expect (= 2 (:evicted-through entry)))))))
  (it "reports the evicted high-water as the session's replay floor"
      (let [sid
            (str (java.util.UUID/randomUUID))

            registry
            @#'state/registry

            saved
            @registry]

        (try (reset! registry {sid {:next-seq 9 :evicted-through 4}})
             (expect (= 4 (replay/replay-floor sid)))
             ;; A ring that dropped nothing has no floor - and neither does a
             ;; session this process has never seen.
             (expect (= 0 (replay/replay-floor (str (java.util.UUID/randomUUID)))))
             (finally (reset! registry saved)))))
  (it "marks journal positions that are not in a new gateway's replay window"
      (let [sid (str (random-uuid))]
        (with-redefs-fn {#'state/registry (atom {})
                         #'journal/journal-high-water-seq (constantly 12)}
          (fn []
            (#'state/ensure-session-entry! sid)
            (expect (= 12 (state/current-seq sid)))
            (expect (= 12 (replay/replay-floor sid)))))))
  (it "waits for a global turn permit and lets cancellation win without execution"
      (let [semaphore
            (java.util.concurrent.Semaphore. 1 true)

            token
            (cancellation/cancellation-token)

            acquire!
            (deref #'state/acquire-turn-permit!)

            waiting
            (var-get #'state/turns-waiting)

            queued
            (promise)]

        (.acquire semaphore)
        (try (with-redefs-fn {#'state/turn-permits (delay semaphore)}
               (fn []
                 (add-watch waiting
                            ::queued
                            (fn [_ _ _ n]
                              (when (pos? n) (deliver queued true))))
                 (try (let [result (future (acquire! token (volatile! nil)))]
                        (expect (= true (deref queued 1000 false)))
                        (expect (not (realized? result)))
                        (cancellation/cancel! token)
                        (expect (= false (deref result 1000 ::timeout))))
                      (finally (remove-watch waiting ::queued)))))
             (finally (.release semaphore)))))
  ;; Regression, issue #161: a cancelled worker that stayed stuck after its
  ;; terminal backstop kept the process-wide permit forever, so a turn in
  ;; another session waited until its stall watchdog auto-cancelled it.
  (it
    "reclaims an abandoned worker's permit before another session stalls"
    (let [sid-a
          (str "abandoned-a-" (java.util.UUID/randomUUID))

          sid-b
          (str "unrelated-b-" (java.util.UUID/randomUUID))

          tid-a
          "stuck"

          tid-b
          "healthy"

          token-a
          (cancellation/cancellation-token)

          token-b
          (cancellation/cancellation-token)

          semaphore
          (java.util.concurrent.Semaphore. 1 true)

          registry
          @#'state/registry

          executing
          (var-get #'state/turns-executing)

          waiting
          (var-get #'state/turns-waiting)

          executing-before
          @executing

          waiting-before
          @waiting

          entered-a
          (promise)

          returned-a
          (promise)

          release-a
          (promise)

          entered-b
          (promise)

          await
          (fn [pred ms]
            (let [deadline (+ (System/currentTimeMillis) (long ms))]
              (loop []

                (cond (pred) true
                      (>= (System/currentTimeMillis) deadline) false
                      :else (do (Thread/sleep 10) (recur))))))

          finish-test-turn!
          (fn [sid tid status]
            (swap! registry (fn [entries]
                              (-> entries
                                  (assoc-in [sid :current-turn] nil)
                                  (assoc-in [sid :turns tid :status] status)))))

          fake-run!
          (fn [sid _tid _request {:keys [stall]}]
            (if (= sid sid-a)
              (try (swap! stall assoc :phase :form-start :last-ms (System/currentTimeMillis))
                   (deliver entered-a true)
                   (loop []

                     (when-not (realized? release-a)
                       (try (Thread/sleep 25) (catch InterruptedException _ nil))
                       (recur)))
                   (finally (deliver returned-a true)))
              (do (deliver entered-b true) (finish-test-turn! sid tid-b "completed"))))

          entry
          (fn [tid token]
            {:next-seq 0
             :events []
             :subscribers {}
             :current-turn tid
             :turn-order [tid]
             :turns {tid {:turn_id tid :status "running" :cancel-token token}}})]

      (try (swap! registry assoc sid-a (entry tid-a token-a) sid-b (entry tid-b token-b))
           (with-redefs-fn {#'state/turn-permits (delay semaphore)
                            #'state/SILENT_CANCEL_TERMINAL_GRACE_MS 100
                            #'state/TURN_STALL_TIMEOUT_MS 700
                            #'state/TURN_FIRST_OUTPUT_TIMEOUT_MS 700
                            #'state/TURN_LAUNCH_TIMEOUT_MS 700
                            #'state/append-event! (fn [& _]
                                                    nil)
                            #'state/run-turn! fake-run!
                            #'state/cancel-waiting-turn! (fn [sid tid _token & [before-land!]]
                                                           (when before-land! (before-land!))
                                                           (finish-test-turn! sid tid "cancelled"))
                            #'loop-env/condemn-env! (fn [_]
                                                      true)}
             (fn []
               (try (#'state/launch-turn-worker! sid-a tid-a "first" {:cancel-token token-a})
                    (expect (= true (deref entered-a 2000 false)))
                    (#'state/launch-turn-worker! sid-b tid-b "second" {:cancel-token token-b})
                    (expect (true? (await #(> @waiting waiting-before) 2000)))
                    (cancellation/cancel! token-a :test-stop)
                    (expect (= true (deref entered-b 2000 false)))
                    (expect (nil? (cancellation/cancel-reason token-b)))
                    (finally (deliver release-a true)
                             (when-not (realized? entered-b)
                               (cancellation/cancel! token-b :test-cleanup))
                             (expect (= true (deref returned-a 2000 false)))
                             (expect (true? (await #(= executing-before @executing) 2000)))
                             (expect (= 1 (.availablePermits semaphore)))))))
           (finally (swap! registry dissoc sid-a sid-b)
                    (#'state/release-turn-terminal-claim! sid-a tid-a)
                    (#'state/release-turn-terminal-claim! sid-b tid-b)))))
  (it "exports concurrency, replay, heap, GC, thread, and env-cache gauges"
      (let [snapshot (state/metrics-snapshot)]
        (doseq [k [:turns-executing :turns-waiting :turn-concurrency-limit :replay-events-retained
                   :jvm-heap-used-bytes :process-rss-bytes :jvm-gc-count-total :jvm-thread-count
                   :env-cache-size :auth-refresh]]
          (expect (contains? snapshot k))))))

(defdescribe
  running-turn-progress-working-test
  "The daemon lifecycle gate reads `:working` to tell a block that runs from a turn
   that nobody runs. A running block appends no event, so the event count alone made
   a managed daemon with no client stop a turn after 60 s inside one block."
  (it
    "counts a turn as working while its block runs, not while it waits for a person"
    (let [registry
          @#'state/registry

          sid
          (str "working-" (java.util.UUID/randomUUID))

          ghost-sid
          (str "ghost-" (java.util.UUID/randomUUID))

          tid
          "turn-1"

          token
          (cancellation/cancellation-token)

          entered
          (promise)

          release
          (promise)

          returned
          (promise)

          waiting?
          (atom false)

          working
          #(:working (state/running-turn-progress))

          before
          (working)

          entry
          (fn [turn]
            {:next-seq 0
             :events []
             :subscribers {}
             :current-turn tid
             :turn-order [tid]
             :turns {tid turn}})]

      (try (swap! registry assoc
             sid
             (entry {:turn_id tid :status "running" :cancel-token token})
             ;; A turn that no worker of this process runs.
             ghost-sid
             (entry {:turn_id tid :status "running"}))
           (with-redefs-fn {#'state/append-event! (fn [& _]
                                                    nil)
                            #'state/run-turn! (fn [_sid _tid _request {:keys [stall]}]
                                                (swap! stall #'state/advance-turn-stall-state
                                                  {:phase :running-block}
                                                  (System/currentTimeMillis))
                                                (deliver entered true)
                                                (deref release 5000 nil)
                                                (deliver returned true))
                            #'journal/waiting-requests (fn []
                                                     (if @waiting? {sid [{"id" "ask-1"}]} {}))}
             (fn []
               (try (#'state/launch-turn-worker! sid tid "first" {:cancel-token token})
                    (expect (= true (deref entered 2000 false)))
                    (expect (= (inc (long before)) (working)))
                    (reset! waiting? true)
                    (expect (= before (working)))
                    (finally (deliver release true)
                             (expect (= true (deref returned 2000 false)))))))
           (finally (swap! registry dissoc sid ghost-sid)
                    (#'state/release-turn-terminal-claim! sid tid))))))

(defdescribe
  queued-turn-correlation-id-test
  "ONE identity for a queued turn. The submitter's `idempotency_key` rides on the
   turn record AND on `turn.queued`, so a channel binds its optimistic \"Queued\"
   row to the gateway record by ID instead of guessing by request text (two
   identical prompts are indistinguishable by text)."
  (it
    "echoes the submitter's correlation id on the queued record and its event"
    (let [registry
          @#'state/registry

          sid
          (str "idem-" (java.util.UUID/randomUUID))

          events
          (atom [])]

      (try (swap! registry assoc sid {:next-seq 0 :current-turn "running-1"})
           (with-redefs-fn {#'state/append-event! (fn [_sid type payload & _]
                                                    (swap! events conj [type payload])
                                                    nil)
                            #'lp/by-id (fn [_]
                                         {:id sid})
                            #'scoped/values (constantly {})
                            #'state/session-model (fn [_]
                                                    nil)}
             (fn []
               (let [res
                     (state/submit-turn! sid {:request "hello" :idempotency-key "cid-1"})

                     queued
                     (->> @events
                          (filter (comp #{"turn.queued"} first))
                          first
                          second)]

                 (expect (= "queued" (get-in res [:turn "status"])))
                 (expect (= "cid-1" (get-in res [:turn "idempotency_key"])))
                 (expect (= "cid-1" (:idempotency_key queued)))
                 (expect (= (get-in res [:turn "turn_id"]) (:turn_id queued))))))
           (finally (swap! registry dissoc sid)))))
  (it
    "echoes the submitter's correlation id on turn.started"
    (let [registry
          @#'state/registry

          sid
          (str "started-idem-" (java.util.UUID/randomUUID))

          tid
          "turn-1"

          events
          (atom [])]

      (try (swap! registry assoc
             sid
             {:next-seq 0
              :turns {tid {:turn_id tid
                           :session_id sid
                           :status "running"
                           :started_at 123
                           :idempotency_key "cid-1"}}})
           (with-redefs-fn {#'state/append-event! (fn [_sid type payload & _]
                                                    (swap! events conj [type payload])
                                                    nil)
                            #'cancellation/worker-future (fn [& _]
                                                           nil)
                            #'cancellation/cancellation-set-future! (fn [& _]
                                                                      nil)}
             #(#'state/launch-turn-worker!
                sid
                tid
                "hello"
                {:cancel-token (cancellation/cancellation-token)}))
           (expect (= "cid-1"
                      (->> @events
                           (filter (comp #{"turn.started"} first))
                           first
                           second
                           :idempotency_key)))
           (finally (swap! registry dissoc sid)))))
  (it "marks the turn.started of a resumed launch"
      ;; A gateway restart announces the parked turn again. Clients keep its earlier
      ;; steps only when they can tell this re-announcement from a new turn.
      (let [registry
            @#'state/registry

            sid
            (str "started-resumed-" (java.util.UUID/randomUUID))

            tid
            "turn-1"

            events
            (atom [])]

        (try (swap! registry assoc
               sid
               {:next-seq 0 :turns {tid {:turn_id tid :session_id sid :status "running"}}})
             (with-redefs-fn {#'state/append-event! (fn [_sid type payload & _]
                                                      (swap! events conj [type payload])
                                                      nil)
                              #'cancellation/worker-future (fn [& _]
                                                             nil)
                              #'cancellation/cancellation-set-future! (fn [& _]
                                                                        nil)}
               #(doseq [engine-opts [{:resume {:turn-id tid :clean? true}} {}]]
                  (#'state/launch-turn-worker!
                   sid
                   tid
                   "hello"
                   {:cancel-token (cancellation/cancellation-token) :engine-opts engine-opts})))
             (expect (= [true nil]
                        (->> @events
                             (filter (comp #{"turn.started"} first))
                             (mapv (comp :resumed second)))))
             (finally (swap! registry dissoc sid)))))
  (it "always lands a terminal for a turn whose token is cancelled at launch"
      ;; The worker runs on a FutureTask: cancelling it BEFORE its thread enters
      ;; `run` skips the body entirely. `turn.started` is already on the wire by
      ;; then, so landing nothing pinned `:current-turn` to a turn nobody runs —
      ;; an empty assistant row forever and a queue that never drains again.
      (let [registry
            @#'state/registry

            sid
            (str "cancel-at-launch-" (java.util.UUID/randomUUID))

            tid
            "turn-1"

            token
            (cancellation/cancellation-token)

            landed
            (atom [])]

        (try (swap! registry assoc
               sid
               {:next-seq 0
                :current-turn tid
                :turns {tid {:turn_id tid :session_id sid :status "running" :started_at 123}}})
             (cancellation/cancel! token)
             (with-redefs-fn {#'state/append-event! (fn [& _]
                                                      nil)
                              #'state/cancel-waiting-turn! (fn [_sid t _token]
                                                             (swap! landed conj t)
                                                             nil)}
               #(do (#'state/launch-turn-worker! sid tid "hello" {:cancel-token token})
                    (loop [n 0]
                      (when (and (empty? @landed) (< n 200)) (Thread/sleep 10) (recur (inc n))))))
             (expect (= [tid] @landed))
             (finally (swap! registry dissoc sid)))))
  (it "echoes the submitter's correlation id on every terminal event"
      ;; A channel reconciles its optimistic bubble against the terminal event
      ;; INDEPENDENTLY of its blocking submit worker, and a tab whose submit ack is
      ;; still in flight knows only the correlation id it minted. A terminal without
      ;; that id left the spinner running until the stranded worker returned.
      (let [registry
            @#'state/registry

            sid
            (str "terminal-idem-" (java.util.UUID/randomUUID))

            tid
            "turn-1"

            prose
            (content/prose "full technical answer")

            spoken
            (content/speech "spoken" "The work is complete.")]

        (try (swap! registry assoc
               sid
               {:next-seq 0 :turns {tid {:turn_id tid :status "running" :idempotency_key "cid-1"}}})
             (expect
               (= [{:turn_id tid
                    :status "completed"
                    :idempotency_key "cid-1"
                    :request_kind "user"
                    :subagent false}
                   {:turn_id tid
                    :status "failed"
                    :idempotency_key "cid-1"
                    :request_kind "user"
                    :subagent false}
                   {:turn_id tid
                    :status "cancelled"
                    :idempotency_key "cid-1"
                    :request_kind "user"
                    :subagent false}]
                  (mapv #(#'state/turn-terminal-payload sid tid %)
                        ["completed" "failed" "cancelled"])))
             ;; A turn with no recorded key stays key-free instead of shipping an
             ;; explicit nil correlation id that would match another tab's nil.
             (expect (= {:turn_id "ghost" :status "failed" :request_kind "user" :subagent false}
                        (#'state/turn-terminal-payload sid "ghost" "failed")))
             ;; The terminal frame is the only answer guaranteed to reach a web
             ;; client whose throttled body deltas race completion. It carries
             ;; the visual answer and the secondary spoken projection together.
             (swap! registry assoc-in [sid :turns tid :content] [prose spoken])
             (expect (= [prose spoken]
                        (:content (#'state/turn-terminal-payload sid tid "completed"))))
             (finally (swap! registry dissoc sid))))))

(defdescribe presentation-terminal-payload-test
             ;; Regression: terminal filtering dropped hands-free records and triggered missing speech.
             (it "keeps typed answers, silence and presentation failures in terminal events"
                 (let [conversation
                       {"id" "answer" "type" "conversation" "phase" "answer" "text" "Ready."}

                       visual
                       {"id" "visual" "type" "visual" "markdown" "## Result"}

                       silence
                       {"id" "silence" "type" "silence" "reason" "user_requested"}

                       notice
                       {"id" "notice"
                        "type" "notice"
                        "code" "presentation_unavailable"
                        "message" "The work finished, but its presentation is unavailable."}]

                   (doseq [blocks [[conversation visual] [silence visual] [visual notice]]]
                     (expect (= blocks
                                (:content (#'state/turn-terminal-payload
                                           "presentation-terminal"
                                           "turn-1"
                                           "completed"
                                           {:content blocks}))))))))

(defdescribe
  queued-turn-attachment-preview-test
  "A queued message authored by dropping a screenshot must render as its image,
   not as the raw `/var/folders/…/clipboard-….png` the OS pasted. The gateway
   resolves that ONCE at submit time so every channel (TUI strip, companion
   tray) paints the same row instead of each re-deriving it."
  (it
    "puts byte-free image chips and path-free prose on the record and its event"
    (let
      [registry
       @#'state/registry

       sid
       (str "att-" (java.util.UUID/randomUUID))

       dir
       (.toFile (java.nio.file.Files/createTempDirectory
                  "vis-queued-attachment"
                  (make-array java.nio.file.attribute.FileAttribute 0)))

       png
       (let [f (io/file dir "clipboard-shot.png")]
         (io/copy
           (.decode
             (java.util.Base64/getDecoder)
             "iVBORw0KGgoAAAANSUhEUgAAAAEAAAABCAYAAAAfFcSJAAAADUlEQVR42mP8z8BQDwAEhQGAhKmMIQAAAABJRU5ErkJggg==")
           f)
         f)

       request
       (str (.getAbsolutePath png) "\nLOOK AT THIS")

       events
       (atom [])]

      (try (swap! registry assoc sid {:next-seq 0 :current-turn "running-1"})
           (with-redefs-fn {#'state/append-event! (fn [_sid type payload & _]
                                                    (swap! events conj [type payload])
                                                    nil)
                            #'lp/by-id (fn [_]
                                         {:id sid})
                            #'scoped/values (constantly {})
                            #'state/session-model (fn [_]
                                                    nil)}
             (fn []
               (let [res
                     (state/submit-turn! sid {:request request :display-request "LOOK AT THIS"})

                     queued
                     (->> @events
                          (filter (comp #{"turn.queued"} first))
                          first
                          second)

                     chips
                     (get-in res [:turn "attachment_previews"])]

                 (expect (= "queued" (get-in res [:turn "status"])))
                 ;; The raw request survives untouched — pulling the row back
                 ;; into a composer must re-attach the same file.
                 (expect (= request (get-in res [:turn "request"])))
                 ;; One chip, named, sized, and with NO pixel bytes on it.
                 (expect (= 1 (count chips)))
                 (expect (= "clipboard-shot.png" (get (first chips) "filename")))
                 (expect (= "image/png" (get (first chips) "media_type")))
                 (expect (string? (get (first chips) "size_label")))
                 (expect (not (contains? (first chips) "base64")))
                 ;; Prose the channel paints: chipped, path-free.
                 (expect (= "clipboard-shot.png LOOK AT THIS"
                            (get-in res [:turn "request_preview"])))
                 ;; The submitter's own pre-expansion text is no longer dropped.
                 (expect (= "LOOK AT THIS" (get-in res [:turn "display_request"])))
                 ;; …and the broadcast carries the same row, so a SIBLING channel
                 ;; that never saw the submission paints it identically.
                 (expect (= "clipboard-shot.png LOOK AT THIS" (:request_preview queued)))
                 (expect (= 1 (count (:attachment_previews queued)))))))
           (finally (swap! registry dissoc sid) (.delete png) (.delete dir))))))

;; Send now (`→`): a queued message marked `next_iteration` is delivered into the
;; running turn at its next step, in queue order; the default stays `turn_end`.
(defdescribe
  queue-send-now-test
  (it
    "marks one queued row for the next step, mirrors the whole row and unmarks it again"
    (let [registry
          @#'state/registry

          sid
          (str "send-now-mark-" (java.util.UUID/randomUUID))

          events
          (atom [])]

      (try (swap! registry assoc
             sid
             {:next-seq 0
              :current-turn "r0"
              :turns {"r0" {:turn_id "r0" :session_id sid :status "running" :request "run"}}
              :turn-order ["r0"]})
           (with-redefs-fn {#'state/append-event! (fn [_sid type payload & _]
                                                    (swap! events conj [type payload])
                                                    nil)
                            #'lp/by-id (fn [_]
                                         {:id sid})
                            #'scoped/values (constantly {})
                            #'state/session-model (fn [_]
                                                    nil)}
             (fn []
               (state/submit-turn! sid {:request "first queued"})
               (state/submit-turn! sid {:request "second queued"})
               (let [[q1 q2] (subvec (get-in @registry [sid :turn-order]) 1)]
                 ;; Nobody marked anything: both rows wait for the turn end.
                 (expect (= ["turn_end" "turn_end"]
                            (mapv #(get % "deliver") (state/list-queued-turns sid))))
                 (let [res (state/update-queued-turn! sid q1 {:deliver "next_iteration"})]
                   (expect (= "next_iteration" (get-in res [:turn "deliver"])))
                   (expect (= "queued" (get-in res [:turn "status"]))))
                 (expect (= ["next_iteration" "turn_end"]
                            (mapv #(get % "deliver") (state/list-queued-turns sid))))
                 ;; The mirror carries the WHOLE row, so a sibling channel merges nothing.
                 (let [updated (->> @events
                                    (filter (comp #{"turn.queued.updated"} first))
                                    (mapv second))]
                   (expect (= 1 (count updated)))
                   (expect (= {:turn_id q1 :request "first queued" :deliver "next_iteration"}
                              (select-keys (first updated) [:turn_id :request :deliver]))))
                 ;; A second press unmarks the row.
                 (state/update-queued-turn! sid q1 {:deliver "turn_end"})
                 (expect (= ["turn_end" "turn_end"]
                            (mapv #(get % "deliver") (state/list-queued-turns sid))))
                 (expect (= "second queued" (get-in @registry [sid :turns q2 :request]))))))
           (finally (swap! registry dissoc sid)))))
  (it
    "moves a queued turn to a new queue place and emits the new order"
    (let [registry
          @#'state/registry

          sid
          (str "queue-move-" (java.util.UUID/randomUUID))

          events
          (atom [])

          row
          (fn [tid]
            {:turn_id tid :session_id sid :status "queued" :request tid :deliver "turn_end"})]

      (try
        (swap! registry assoc
          sid
          {:next-seq 0
           :current-turn "r0"
           :turns {"r0" {:turn_id "r0" :session_id sid :status "running" :request "run"}
                   "qa" (row "qa")
                   "qb" (row "qb")
                   "qc" (row "qc")}
           :turn-order ["r0" "qa" "qb" "qc"]})
        (with-redefs-fn {#'state/append-event! (fn [_sid type payload & _]
                                                 (swap! events conj [type payload])
                                                 nil)}
          (fn []
            (expect (= "qc" (get-in (state/update-queued-turn! sid "qc" {:queue-position 1})
                                    [:turn "turn_id"])))
            (expect (= ["qc" "qa" "qb"] (mapv #(get % "turn_id") (state/list-queued-turns sid))))
            (expect (= ["r0" "qc" "qa" "qb"] (get-in @registry [sid :turn-order])))
            ;; A place past the end moves the turn to the end.
            (state/update-queued-turn! sid "qc" {:queue-position 9})
            (expect (= ["qa" "qb" "qc"] (mapv #(get % "turn_id") (state/list-queued-turns sid))))
            ;; The same place changes nothing and emits nothing.
            (state/update-queued-turn! sid "qc" {:queue-position 3})
            (expect (= [["turn.queued.moved" {:turn_id "qc" :queue ["qc" "qa" "qb"]}]
                        ["turn.queued.moved" {:turn_id "qc" :queue ["qa" "qb" "qc"]}]]
                       @events))
            (expect (= :invalid-request
                       (:error (state/update-queued-turn! sid "qa" {:queue-position 0}))))
            (expect (= :not-queued
                       (:error (state/update-queued-turn! sid "r0" {:queue-position 1}))))))
        (finally (swap! registry dissoc sid)))))
  (it
    "rejects an invalid deliver value and refuses to steer a command"
    (let [registry
          @#'state/registry

          sid
          (str "send-now-refuse-" (java.util.UUID/randomUUID))]

      (try
        (swap! registry assoc
          sid
          {:next-seq 0
           :current-turn "r0"
           :turns {"r0" {:turn_id "r0" :session_id sid :status "running" :request "run"}
                   "qc" {:turn_id "qc"
                         :session_id sid
                         :status "queued"
                         :request "/compact now"
                         :deliver "turn_end"
                         :queued_at 10}
                   "qb" {:turn_id "qb"
                         :session_id sid
                         :status "queued"
                         :request "!ls -la"
                         :deliver "turn_end"
                         :queued_at 11}}
           :turn-order ["r0" "qc" "qb"]})
        (with-redefs-fn {#'state/append-event! (fn [& _]
                                                 nil)}
          (fn []
            (expect (= :not-steerable
                       (:error (state/update-queued-turn! sid "qc" {:deliver "next_iteration"}))))
            (expect (= :not-steerable
                       (:error (state/update-queued-turn! sid "qb" {:deliver "next_iteration"}))))
            (expect (= :invalid-request
                       (:error (state/update-queued-turn! sid "qc" {:deliver "soon"}))))
            (expect (= :turn-not-found
                       (:error (state/update-queued-turn! sid "zz" {:deliver "next_iteration"}))))
            (expect (= ["turn_end" "turn_end"]
                       (mapv #(get % "deliver") (state/list-queued-turns sid))))
            ;; A marked row cannot be edited INTO a command: the resulting row is judged.
            (swap! registry assoc-in
              [sid :turns "qp"]
              {:turn_id "qp"
               :session_id sid
               :status "queued"
               :request "prose"
               :deliver "next_iteration"
               :queued_at 12})
            (swap! registry update-in [sid :turn-order] conj "qp")
            (expect (= :not-steerable
                       (:error (state/update-queued-turn! sid "qp" {:request "/goal finish it"}))))
            (expect (= :not-steerable
                       (:error (state/update-queued-turn! sid "qp" {:request "!make"}))))
            (expect (= :not-steerable
                       (:error (state/update-queued-turn! sid
                                                          "qp"
                                                          {:request "/goal finish it"
                                                           :deliver "next_iteration"}))))
            (expect (= "prose" (get-in @registry [sid :turns "qp" :request])))
            ;; Unmarking in the same patch makes the command edit legal again.
            (expect (= "/goal finish it"
                       (get-in (state/update-queued-turn! sid
                                                          "qp"
                                                          {:request "/goal finish it"
                                                           :deliver "turn_end"})
                               [:turn "request"])))
            (expect (= "turn_end" (get-in @registry [sid :turns "qp" :deliver])))
            ;; An unmarked row may hold a command; it runs as its own turn.
            (expect (= "/compact later"
                       (get-in (state/update-queued-turn! sid "qc" {:request "/compact later"})
                               [:turn "request"])))))
        (finally (swap! registry dissoc sid)))))
  (it
    "send-queue-now! marks every steerable row once and names what it skipped"
    (let [registry
          @#'state/registry

          sid
          (str "send-now-all-" (java.util.UUID/randomUUID))

          events
          (atom [])]

      (try
        (swap! registry assoc
          sid
          {:next-seq 0
           :current-turn "r0"
           :cancel-floor 1
           :turns {"r0" {:turn_id "r0" :session_id sid :status "running" :request "run"}
                   "q1" {:turn_id "q1"
                         :session_id sid
                         :status "queued"
                         :request "one"
                         :deliver "turn_end"
                         :queued_at 100
                         ::state/queue-epoch 1}
                   "q2" {:turn_id "q2"
                         :session_id sid
                         :status "queued"
                         :request "two"
                         :deliver "next_iteration"
                         :queued_at 101
                         ::state/queue-epoch 1}
                   "qc" {:turn_id "qc"
                         :session_id sid
                         :status "queued"
                         :request "/compact"
                         :deliver "turn_end"
                         :queued_at 102
                         ::state/queue-epoch 1}
                   "qh" {:turn_id "qh"
                         :session_id sid
                         :status "queued"
                         :request "held"
                         :deliver "turn_end"
                         :queued_at 20}}
           :turn-order ["r0" "q1" "q2" "qc" "qh"]})
        (with-redefs-fn {#'state/append-event! (fn [_sid type payload & _]
                                                 (swap! events conj [type payload])
                                                 nil)}
          (fn []
            (expect (= {:marked ["q1" "q2"]
                        :skipped [{:turn_id "qc" :reason "not_steerable"}
                                  {:turn_id "qh" :reason "held_by_cancel"}]}
                       (state/send-queue-now! sid)))
            ;; Only the row that CHANGED is mirrored; q2 was already marked.
            (expect (= [["turn.queued.updated" "q1"]]
                       (mapv (fn [[type payload]]
                               [type (:turn_id payload)])
                             @events)))
            (expect (= {"q1" "next_iteration" "q2" "next_iteration" "qc" "turn_end" "qh" "turn_end"}
                       (into {}
                             (map (juxt #(get % "turn_id") #(get % "deliver")))
                             (state/list-queued-turns sid))))))
        (finally (swap! registry dissoc sid)))))
  (it
    "take-marked-queued! delivers the marked rows into the running turn atomically"
    (let [registry
          @#'state/registry

          sid
          (str "send-now-take-" (java.util.UUID/randomUUID))

          events
          (atom [])]

      (try
        (swap! registry assoc
          sid
          {:next-seq 0
           :current-turn "r0"
           :turns {"r0" {:turn_id "r0" :session_id sid :status "running" :request "run"}
                   "q1" {:turn_id "q1"
                         :session_id sid
                         :status "queued"
                         :request "one"
                         :display_request "ONE"
                         :deliver "next_iteration"
                         :queued_at 100
                         :attachments [{:base64 "AAAA" :filename "a.png" :media-type "image/png"}]
                         :attachment_previews [{:filename "a.png" :media_type "image/png"}]}
                   "q2" {:turn_id "q2"
                         :session_id sid
                         :status "queued"
                         :request "two"
                         :deliver "turn_end"
                         :queued_at 101}
                   "q3" {:turn_id "q3"
                         :session_id sid
                         :status "queued"
                         :request "three"
                         :deliver "next_iteration"
                         :queued_at 102}}
           :turn-order ["r0" "q1" "q2" "q3"]
           :idempotency {"k1" "q1" "k2" "q2"}})
        (with-redefs-fn {#'state/append-event! (fn [_sid type payload & [opts]]
                                                 (swap! events conj [type payload opts])
                                                 nil)}
          (fn []
            (let [taken (#'state/take-marked-queued! sid "r0" 2 (constantly true))]
              ;; Queue order, with the full attachments for the engine.
              (expect (= [{:queued-turn-id "q1"
                           :request "one"
                           :display-request "ONE"
                           :attachments [{:base64 "AAAA" :filename "a.png" :media-type "image/png"}]
                           :attachment-previews [{:filename "a.png" :media_type "image/png"}]}
                          {:queued-turn-id "q3" :request "three"}]
                         taken))
              ;; The unmarked row stays in the queue. A taken row leaves the order but
              ;; keeps a terminal `sent` receipt and its idempotency key.
              (expect (= ["r0" "q2"] (get-in @registry [sid :turn-order])))
              (expect (= #{"r0" "q1" "q2" "q3"} (set (keys (get-in @registry [sid :turns])))))
              (expect (= {"k1" "q1" "k2" "q2"} (get-in @registry [sid :idempotency])))
              (expect (= ["q2"] (mapv #(get % "turn_id") (state/list-queued-turns sid))))
              (expect (= {"status" "sent" "into_turn_id" "r0" "iteration" 2}
                         (select-keys (state/get-turn sid "q1")
                                      ["status" "into_turn_id" "iteration"])))
              (expect (not (contains? (get-in @registry [sid :turns "q1"]) :attachments)))
              (expect (= [["turn.queued.sent" {:turn_id "q1" :into_turn_id "r0" :iteration 2} nil]
                          ["turn.queued.sent" {:turn_id "q3" :into_turn_id "r0" :iteration 2} nil]]
                         (filterv (comp #{"turn.queued.sent"} first) @events)))
              (let [[input] (filterv (comp #{"turn.input"} first) @events)]
                (expect (:store? (nth input 2)))
                (expect (= {:turn_id "r0"
                            :iteration 2
                            :messages [{:queued_turn_id "q1"
                                        :request "one"
                                        :display_request "ONE"
                                        :attachment_previews [{:filename "a.png"
                                                               :media_type "image/png"}]}
                                       {:queued_turn_id "q3" :request "three"}]}
                           (second input)))
                ;; No pixel bytes on the wire.
                (expect (not (str/includes? (pr-str (second input)) "AAAA")))))
            ;; Nothing marked: nothing taken, nothing emitted.
            (reset! events [])
            (expect (nil? (#'state/take-marked-queued! sid "r0" 3 (constantly true))))
            (expect (= [] @events))))
        (finally (swap! registry dissoc sid)))))
  (it "replays the sent receipt when no live subscriber got it"
      (let [sid (str (random-uuid))
            tid (str (random-uuid))
            registry (atom {sid {:next-seq 7
                                 :turns {tid {:turn_id tid :session_id sid :status "queued"
                                              :request "one" :deliver "next_iteration"
                                              :queued_at 100}}
                                 :turn-order [tid]}})]
        (with-redefs-fn {#'state/registry registry
                         #'journal/publish! (fn [& _])
                         #'event-store/write-event! identity
                         #'event-store/read-event identity
                         #'event-store/discard-replaced! (fn [& _])}
          (fn []
            (#'state/take-marked-queued! sid "r0" 2 (constantly true))
            (expect (= [["turn.queued.sent" tid "r0" 2]]
                       (->> (replay/events-since sid 7)
                            (filter #(= "turn.queued.sent" (get % "type")))
                            (mapv (juxt #(get % "type") #(get % "turn_id")
                                        #(get % "into_turn_id") #(get % "iteration"))))))))))
  (it "reads sent from storage after a restart even if event publication failed"
      (let [store (sqlite/db-open! :memory)]
        (try
          (let [sid (str (h/store-session! store {:channel :api}))
                other (str (h/store-session! store {:channel :api}))
                tid (str (random-uuid))
                into (str (random-uuid))
                registry (atom {})]
            (with-redefs-fn {#'state/registry registry
                             #'state/persisted-queues (atom {})
                             #'lp/db-info (constantly store)
                             #'state/append-event! (fn [& _] (throw (ex-info "journal down" {})))}
              (fn []
                (#'state/update-session! sid (constantly
                                               {:next-seq 7
                                                :turns {tid {:turn_id tid :session_id sid
                                                             :status "queued" :request "one"
                                                             :deliver "next_iteration"
                                                             :queued_at 100}}
                                                :turn-order [tid]}))
                (#'state/take-marked-queued! sid into 2 (constantly true))
                (reset! registry {})
                (expect (empty? (:turns (persistance/db-list-pending-turns store))))
                (let [receipt (state/stored-turn sid tid)]
                  (expect (contract/valid-json? "gateway" "turn" receipt))
                  (expect (= {"turn_id" tid "session_id" sid "status" "sent" "request" "one"
                              "request_kind" "user" "created_at" 100
                              "into_turn_id" into "iteration" 2}
                             (select-keys receipt ["turn_id" "session_id" "status" "request"
                                                   "request_kind" "created_at" "into_turn_id" "iteration"]))))
                (expect (nil? (state/stored-turn other tid))))))
          (finally (sqlite/db-close! store)))))
  (it "keeps the delivery when the event publication fails"
      ;; A failed publication costs the live mirror event, never the message: the
      ;; take is the one mutation, and the step record keeps the durable copy.
      (let [registry
            @#'state/registry

            sid
            (str "send-now-publish-" (java.util.UUID/randomUUID))]

        (try (swap! registry assoc
               sid
               {:next-seq 0
                :current-turn "r0"
                :turns {"r0" {:turn_id "r0" :session_id sid :status "running" :request "run"}
                        "q1" {:turn_id "q1"
                              :session_id sid
                              :status "queued"
                              :request "one"
                              :deliver "next_iteration"
                              :queued_at 100}}
                :turn-order ["r0" "q1"]})
             (with-redefs-fn {#'state/append-event! (fn [& _]
                                                      (throw (ex-info "journal down" {})))}
               (fn []
                 (expect (= [{:queued-turn-id "q1" :request "one"}]
                            (#'state/take-marked-queued! sid "r0" 2 (constantly true))))
                 (expect (= ["r0"] (get-in @registry [sid :turn-order])))
                 (expect (= "sent" (get (state/get-turn sid "q1") "status")))
                 (expect (empty? (state/list-queued-turns sid)))
                 ;; Taken once: the next step finds nothing to deliver again.
                 (expect (nil? (#'state/take-marked-queued! sid "r0" 3 (constantly true))))))
             (finally (swap! registry dissoc sid)))))
  (it
    "answers a replayed submit with the sent receipt instead of a second delivery"
    (let [registry
          @#'state/registry

          sid
          (str "send-now-idem-" (java.util.UUID/randomUUID))

          launched
          (atom [])]

      (try (swap! registry assoc
             sid
             {:next-seq 0
              :current-turn "r0"
              :turns {"r0" {:turn_id "r0" :session_id sid :status "running" :request "run"}}
              :turn-order ["r0"]})
           (with-redefs-fn {#'state/append-event! (fn [& _]
                                                    nil)
                            #'lp/by-id (fn [_]
                                         {:id sid})
                            #'scoped/values (constantly {})
                            #'state/session-model (fn [_]
                                                    nil)
                            #'state/launch-turn-worker! (fn [& args]
                                                          (swap! launched conj (vec args)))}
             (fn []
               (let [first-res
                     (state/submit-turn! sid {:request "hello" :idempotency-key "cid-1"})

                     tid
                     (get-in first-res [:turn "turn_id"])]

                 (expect (= "queued" (get-in first-res [:turn "status"])))
                 (state/update-queued-turn! sid tid {:deliver "next_iteration"})
                 (expect (= [tid] (mapv :queued-turn-id (#'state/take-marked-queued! sid "r0" 1 (constantly true)))))
                 (let [replay (state/submit-turn! sid {:request "hello" :idempotency-key "cid-1"})]
                   (expect (true? (:idempotent? replay)))
                   (expect (= tid (get-in replay [:turn "turn_id"])))
                   (expect (= "sent" (get-in replay [:turn "status"])))
                   (expect (= "r0" (get-in replay [:turn "into_turn_id"]))))
                 (expect (= [] (state/list-queued-turns sid)))
                 (expect (= [] @launched)))))
           (finally (swap! registry dissoc sid)))))
  (it
    "drains a marked row first when the turn ends before the next step"
    (let [registry
          @#'state/registry

          sid
          (str "send-now-drain-" (java.util.UUID/randomUUID))

          launched
          (atom [])]

      (try (swap! registry assoc
             sid
             {:next-seq 0
              :current-turn nil
              :turns {"q1" {:turn_id "q1"
                            :session_id sid
                            :status "queued"
                            :request "one"
                            :deliver "turn_end"
                            :queued_at 100
                            :messages [{:role "user" :content "one"}]}
                      "q2" {:turn_id "q2"
                            :session_id sid
                            :status "queued"
                            :request "two"
                            :deliver "next_iteration"
                            :queued_at 101
                            :messages [{:role "user" :content "two"}]}}
              :turn-order ["q1" "q2"]})
           (with-redefs-fn {#'state/append-event! (fn [& _]
                                                    nil)
                            #'lp/by-id (fn [_]
                                         {:id sid})
                            #'scoped/values (constantly {})
                            #'state/session-model (fn [_]
                                                    nil)
                            #'state/launch-turn-worker! (fn [& args]
                                                          (swap! launched conj (vec args)))}
             (fn []
               (state/drain-idle! sid)
               (expect (= ["q2"] (mapv second @launched)))
               ;; A started row is a plain turn again: the mark does not outlive the queue.
               (expect (nil? (get-in @registry [sid :turns "q2" :deliver])))
               (expect (= "turn_end" (get-in @registry [sid :turns "q1" :deliver])))))
           (finally (swap! registry dissoc sid))))))

(defdescribe
  concurrent-hydrate-test
  "`subscribe!` checks `:current-turn` and THEN hydrates. Two SSE clients
   attaching at once both read it unset, so both mirror the sibling's in-flight
   turn — every event ingested twice, re-sequenced, with no dedup downstream."
  (it
    "hydrates a sibling's in-flight turn exactly ONCE across concurrent subscribers"
    (let [tmp
          (java.nio.file.Files/createTempDirectory "hydrate-race"
                                                   (make-array java.nio.file.attribute.FileAttribute
                                                               0))

          sid
          (str "hydrate-race-" (java.util.UUID/randomUUID))

          reg
          @#'state/registry

          subs-n
          4]

      (with-redefs [journal/events-dir (fn []
                                     tmp)]
        (try (spit (#'journal/session-file sid)
                   (str/join (map #(str (wire/json-str %) "\n")
                                  [{:_producer (str (java.util.UUID/randomUUID))
                                    :_pid (journal/producer-pid) ; a LIVE producer
                                    :_store true
                                    :schema 1
                                    :seq 5
                                    :type "turn.started"
                                    :turn_id "T-race"
                                    :session_id sid
                                    :request "hi"}])))
             (let [barrier (java.util.concurrent.CyclicBarrier. subs-n)
                   attach (mapv (fn [i]
                                  (future (.await barrier)
                                          (state/subscribe! sid
                                                            (str "sub-" i)
                                                            (fn [_])
                                                            0)))
                                (range subs-n))]

               (run! deref attach))
             (expect
               (= 1 (count (filter #(= "turn.started" (get % "type")) (:events (get @reg sid))))))
             (expect (= "T-race" (:current-turn (get @reg sid))))
             (finally (swap! reg dissoc sid) (.delete (#'journal/session-file sid)))))))
  (it
    "does not mirror again a turn that the tailer delivered after the claim"
    (let [tmp
          (java.nio.file.Files/createTempDirectory "hydrate-tailer"
                                                   (make-array java.nio.file.attribute.FileAttribute
                                                               0))

          sid
          (str "hydrate-tailer-" (java.util.UUID/randomUUID))

          reg
          @#'state/registry]

      (with-redefs [journal/events-dir
                    (fn []
                      tmp)

                    ;; The step between the claim and `journal/hydrate!`: one tailer tick runs here.
                    state/resumable-parked-rows
                    (fn [_]
                      (#'journal/drain-file! sid (#'journal/session-file sid))
                      [])]

        (try (spit (#'journal/session-file sid)
                   (str (wire/json-str {:_producer (str (java.util.UUID/randomUUID))
                                        :_pid (journal/producer-pid)
                                        :_store true
                                        :schema 1
                                        :seq 5
                                        :type "turn.started"
                                        :turn_id "T-tailer"
                                        :session_id sid
                                        :request "hi"})
                        "\n"))
             (state/subscribe! sid
                               "sub"
                               (fn [_])
                               0)
             (expect
               (= 1 (count (filter #(= "turn.started" (get % "type")) (:events (get @reg sid))))))
             (expect (= "T-tailer" (:current-turn (get @reg sid))))
             (finally (swap! reg dissoc sid) (.delete (#'journal/session-file sid))))))))

(defdescribe transcript-byte-budget-test
             "Windowed transcript pages stay bounded even when individual turns are large."
             (it
               "caps a window by encoded size and advances from the returned offset"
               (let [sid
                     (java.util.UUID/randomUUID)

                     rows
                     (mapv (fn [n]
                             {:id (str "turn-" n) :position n})
                           (range 5))]

                 (with-redefs-fn {#'lp/db-info (constantly ::db)
                                  #'persistance/db-list-session-turns (fn [_ _]
                                                                        rows)
                                  #'persistance/db-session-turn-window (turn-window rows)
                                  #'persistance/db-read-session-turns (rows-by-id rows)
                                  #'persistance/db-list-turns-attachments (fn [_ ids]
                                                                            (zipmap ids
                                                                                    (repeat [])))
                                  (ns-resolve 'com.blockether.vis.internal.gateway.state
                                              'TRANSCRIPT_PAGE_MAX_BYTES)
                                  (delay 180)
                                  #'state/transcript-turn
                                  (fn [_db _att row]
                                    {:turn_id (:id row) :payload (apply str (repeat 100 "x"))})}
                   (fn []
                     (let [newest
                           (state/transcript-page sid {:limit 5})

                           earlier
                           (state/transcript-page sid {:offset 0 :limit (:offset newest)})]

                       ;; The row that BUSTS the budget is kept, not deferred: dropping it
                       ;; would make a single oversized turn (a big image attachment)
                       ;; unreachable on every page. Overshoot is bounded by one turn.
                       (expect (= ["turn-3" "turn-4"] (mapv #(get % "turn_id") (:turns newest))))
                       (expect (= 3 (:offset newest)))
                       (expect (:has-more newest))
                       (expect (= ["turn-1" "turn-2"] (mapv #(get % "turn_id") (:turns earlier))))
                       (expect (= 1 (:offset earlier)))
                       (expect (:has-more earlier))))))))

(defdescribe
  submit-turn-sync-terminal-isolation-test
  "`submit-turn-sync!` subscribes BEFORE it knows its own turn id. Treating an
   unknown id as \"mine\" hands a sibling turn's terminal to this caller, and a
   turn that settled at/just-before the cursor leaves the blocking deref
   parked forever (unlike `attach-turn-sync!`, which recovers from the record)."
  (it "ignores another turn's terminal that lands before the submit returns"
      (let [handler (promise)]
        (with-redefs [state/subscribe! (fn [_ _ h _]
                                         (deliver handler h)
                                         [])
                      state/unsubscribe! (fn [_ _]
                                           nil)
                      state/get-turn (fn [_ _]
                                       nil)
                      state/submit-turn! (fn [_ _]
                                           (@handler {"type" "turn.failed" "turn_id" "OTHER"})
                                           {:turn {"turn_id" "MINE"}})]

          (let [f (future (state/submit-turn-sync! "sid-iso" {}))]
            (expect (= ::pending (deref f 500 ::pending)))
            (@handler {"type" "turn.completed" "turn_id" "MINE"})
            (let [res (deref f 2000 ::pending)]
              (expect (not= ::pending res))
              (expect (nil? (get res "error")))
              (expect (= "MINE" (get res "session_turn_id"))))))))
  (it "returns on a CANCELLED terminal instead of parking on the turn forever"
      ;; Regression: only `turn.completed`/`turn.failed` counted as terminal, so a
      ;; user stop (`turn.cancelled`, what `run-turn!` appends for an Esc or a
      ;; stall force-cancel) left this blocking reader — and the SSE connection
      ;; behind it — alive for the rest of the session, while the queue happily
      ;; drained the next turn into the same channel.
      (let [handler (promise)]
        (with-redefs [state/subscribe! (fn [_ _ h _]
                                         (deliver handler h)
                                         [])
                      state/unsubscribe! (fn [_ _]
                                           nil)
                      state/get-turn (fn [_ _]
                                       nil)
                      state/submit-turn! (fn [_ _]
                                           {:turn {"turn_id" "MINE"}})]

          (let [f (future (state/submit-turn-sync! "sid-cancelled" {}))]
            (@handler {"type" "turn.cancelled" "turn_id" "MINE" "status" "cancelled"})
            (let [res (deref f 2000 ::pending)]
              (expect (not= ::pending res))
              (expect (= "MINE" (get res "session_turn_id"))))))))
  (it "recovers a terminal from the stored record instead of blocking forever"
      (let [handler (promise)]
        (with-redefs [state/subscribe! (fn [_ _ h _]
                                         (deliver handler h)
                                         [])
                      state/unsubscribe! (fn [_ _]
                                           nil)
                      state/get-turn (fn [_ _]
                                       {"turn_id" "MINE" "status" "completed"})
                      state/submit-turn! (fn [_ _]
                                           {:turn {"turn_id" "MINE"}})]

          (let [res (deref (future (state/submit-turn-sync! "sid-settled" {})) 2000 ::pending)]
            (expect (not= ::pending res))
            (expect (nil? (get res "error"))))))))

(defdescribe
  live-block-close-per-iteration-test
  "A live reasoning/prose block must be CLOSED at the iteration boundary that
   ended it, not held open until the turn's terminal flush. A 72-iteration turn
   used to stream 146 half-open blocks for ten minutes and close them all in a
   single burst right before `turn.completed`, so every consumer that paints an
   open reasoning block as live kept the LAST thinking on screen as if the work
   had never finished."
  (it
    "closes each iteration's block at its own iteration.completed"
    (let [sid
          (str (random-uuid))

          tid
          (str (random-uuid))

          seen-opts
          (atom nil)]

      (swap! @#'state/registry assoc
        sid
        {:next-seq 0
         :events []
         :subscribers {}
         :turns {tid {:turn_id tid :status "running"}}
         :turn-order [tid]
         :current-turn tid})
      (with-redefs [lp/send!
                    (fn [_ _ opts]
                      (reset! seen-opts opts)
                      (let [on-chunk (get-in opts [:hooks :on-chunk])]
                        (on-chunk {:phase :reasoning :iteration 1 :thinking "alpha."})
                        (on-chunk
                          {:phase :iteration-final :iteration 1 :thinking "alpha." :done? false})
                        (on-chunk {:phase :reasoning :iteration 2 :thinking "beta."})
                        (on-chunk
                          {:phase :iteration-final :iteration 2 :thinking "beta." :done? true}))
                      {:status :ok :answer nil})]
        (do (state/append-event! sid "turn.started" {:turn-id tid :request "Hi."})
            (#'state/run-turn! sid tid "hi" {}))
        (expect (= tid (:session-turn-id @seen-opts))))
      (let [types
            (mapv #(get % "type") (:events (get @@#'state/registry sid)))

            completed-idx
            (fn [iteration]
              (first (keep-indexed (fn [idx event]
                                     (when (and (= "content.block.completed" (get event "type"))
                                                (str/ends-with? (str (get event "block_id"))
                                                                (str ":" iteration)))
                                       idx))
                                   (replay/events-since sid 0))))

            idx-of
            (fn [type]
              (first (keep-indexed #(when (= type %2) %1) types)))

            started-idxs
            (keep-indexed #(when (= "content.block.started" %2) %1) types)

            terminal-idx
            (idx-of "turn.completed")]

        ;; Every started block is closed exactly once.
        (expect (= (count (filter #{"content.block.started"} types))
                   (count (filter #{"content.block.completed"} types))))
        ;; …and iteration 1's block closes BEFORE iteration 2 even starts,
        ;; instead of waiting for the terminal flush.
        (expect (< (long (completed-idx 1)) (long (second started-idxs))))
        (expect (< (long (completed-idx 2)) (long terminal-idx)))))))

(defn- run-speech-chunks!
  [features chunks]
  (let [sid
        (str (random-uuid))

        tid
        (str (random-uuid))

        before-terminal
        (atom [])]

    (swap! @#'state/registry assoc
      sid
      {:next-seq 0
       :events []
       :subscribers {}
       :turns {tid {:turn_id tid :status "running"}}
       :turn-order [tid]
       :current-turn tid})
    (try (with-redefs [lp/send! (fn [_ _ opts]
                                  (doseq [chunk chunks]
                                    ((get-in opts [:hooks :on-chunk]) chunk))
                                  (reset! before-terminal (replay/events-since sid 0))
                                  {:status :ok :answer "The full text answer remains available."})]
           (state/append-event! sid "turn.started" {:turn-id tid :request "Explain the test."})
           (#'state/run-turn! sid tid "Explain the test." {:turn-features features}))
         {:events (replay/events-since sid 0) :before-terminal @before-terminal}
         (finally (swap! @#'state/registry dissoc sid)))))

(defdescribe
  live-speech-commit-test
  ;; Regression: session a853a9c9-6296-42f9-ab32-67ee83447023 had prose but no spoken outcome.
  (it
    "commits complete conversation once and keeps rich visuals on screen"
    (let [record
          (str (wire/json-str {"type" "conversation" "phase" "answer" "text" "A verified result."})
               "\n")

          visual
          (wire/json-str {"type" "visual" "markdown" "```mermaid\ngraph LR; A-->B\n```"})

          raw
          (str record visual)

          chunks
          [{:phase :reasoning :iteration 1 :thinking "Private reasoning."}
           {:phase :tool-preview :iteration 1 :position 0 :code "print(1)"}
           {:phase :form-result :iteration 1 :position 0 :stdout "Tool output."}
           {:phase :content :iteration 1 :content (subs record 0 20)}
           {:phase :content :iteration 1 :content record}
           {:phase :content :iteration 1 :content record}
           {:phase :assistant-prose :iteration 1 :text raw}
           {:phase :iteration-final :iteration 1 :assistant-prose raw :done? true}]

          {:keys [events before-terminal]}
          (run-speech-chunks! {"voice_projection" true "voice_segments" true} chunks)

          committed
          (filter #(= "speech.committed" (get % "type")) before-terminal)

          blocks
          (keep #(when (= "content.block.started" (get % "type")) (get % "block")) events)

          typed
          (filter #(contains? #{"conversation" "visual"} (get % "type")) blocks)

          expected
          (content/presentation-content raw)]

      (expect (= 1 (count committed)))
      (expect (= "A verified result." (get (first committed) "text")))
      (expect (= (str "presentation:" (get-in expected [0 "id"])) (get (first committed) "source")))
      (expect (= expected (vec typed)))
      (expect (= ["answer"] (mapv #(get % "phase") committed)))
      (expect (not-any? #(= "prose" (get % "type")) blocks))
      (expect (not-any? #(get % "assistant_prose") events))
      (expect (not-any? #(= "turn.completed" (get % "type")) before-terminal))
      (expect (some #(= "turn.completed" (get % "type")) events))
      (expect (not-any? #(= "speech.committed" (get % "type"))
                        (:events (run-speech-chunks! {} chunks))))))
  ;; Regression: session 86ead08e-0717-48e4-9d1c-26170173e6c6 spoke its progress note 76 s late,
  ;; after the code of the iteration ran.
  (it "speaks the progress note before the code of its iteration runs"
      (let [note
            (wire/json-str
              {"type" "conversation" "phase" "progress" "text" "I'll check the store first."})

            {:keys [before-terminal]}
            (run-speech-chunks! {"voice_segments" true}
                                [{:phase :assistant-prose :iteration 1 :text note}])]

        (expect (= ["I'll check the store first."]
                   (mapv #(get % "text")
                         (filter #(= "speech.committed" (get % "type")) before-terminal))))))
  (it "suppresses further speech when a provider rewrites a committed record"
      (let [first
            (str (wire/json-str
                   {"type" "conversation" "phase" "progress" "text" "The first result."})
                 "\n")

            revised
            (str (wire/json-str {"type" "conversation" "phase" "answer" "text" "A revised claim."})
                 "\n")

            events
            (:events (run-speech-chunks! {"voice_segments" true}
                                         [{:phase :content :iteration 1 :content first}
                                          {:phase :content :iteration 1 :content revised}
                                          {:phase :content :iteration 2 :content revised}]))]

        (expect (= 1 (count (filter #(= "speech.committed" (get % "type")) events))))
        (expect (= 1 (count (filter #(= "speech.invalidated" (get % "type")) events))))))
  (it "rejects raw prose, fences and invalid records without narrating them"
      (let [update @#'state/speech-commit-update]
        (doseq [text ["An ordinary answer.\n" "```vis-speech\nDo not narrate this.\n```\n"
                      (str (wire/json-str {"type" "conversation"
                                           "phase" "answer"
                                           "text" "https://gateway.example.com"})
                           "\n")
                      (str (wire/json-str {"type" "conversation"
                                           "phase" "answer"
                                           "text" (apply str (repeat 401 "a"))})
                           "\n")]]
          (expect (empty? (:segments (update {} text false)))))
        (expect (:invalidated? (update {} (apply str (repeat 65537 "a")) false)))))
  (it "invalidates speech on a provider retry instead of replaying it"
      (let [record
            (str (wire/json-str
                   {"type" "conversation" "phase" "progress" "text" "The first result."})
                 "\n")

            events
            (:events (run-speech-chunks! {"voice_segments" true}
                                         [{:phase :content :iteration 1 :content record}
                                          {:phase :provider-retry-reset :iteration 1 :attempt 1}
                                          {:phase :content :iteration 1 :content record}]))]

        (expect (= 1 (count (filter #(= "speech.committed" (get % "type")) events))))
        (expect (= 1 (count (filter #(= "speech.invalidated" (get % "type")) events))))))
  (it "keeps explicit silence and visual-only records out of speech"
      (let [raw
            (str (wire/json-str {"type" "silence" "reason" "user_requested"})
                 "\n"
                 (wire/json-str {"type" "visual" "markdown" "## Visible only"}))

            events
            (:events (run-speech-chunks!
                       {"voice_segments" true}
                       [{:phase :iteration-final :iteration 1 :assistant-prose raw :done? true}]))]

        (expect (not-any? #(= "speech.committed" (get % "type")) events))
        (expect (= ["silence" "visual"]
                   (keep #(when (= "content.block.started" (get % "type"))
                            (get-in % ["block" "type"]))
                         events)))))
  (it "carries a presentation only on an iteration that has one"
      (let [payload #(#'state/iteration-final-payload
                       {:done? true :assistant-prose "Hello" :presentation-content %})]
        (expect (not (contains? (payload nil) :presentation-content)))
        (expect (= [] (:presentation-content (payload [])))))))

(defdescribe
  late-terminal-chunk-test
  (it
    "drops chunks from a worker after its terminal landed"
    (let [sid
          (str (random-uuid))

          tid
          (str (random-uuid))

          token
          (cancellation/cancellation-token)

          on-chunk
          (atom nil)

          registry
          @#'state/registry]

      (try (swap! registry assoc
             sid
             {:next-seq 0
              :events []
              :subscribers {}
              :turns {tid {:turn_id tid :status "running" :cancel-token token}}
              :turn-order [tid]
              :current-turn tid})
           (with-redefs [lp/send!
                         (fn [_ _ opts]
                           (reset! on-chunk (get-in opts [:hooks :on-chunk]))
                           (when-let [claim! (get-in opts [:hooks :claim-terminal!])]
                             (claim!))
                           {:status :ok :answer nil})

                         state/emit-context-updated!
                         (fn [_]
                           nil)

                         state/after-turn-terminal!
                         (fn [& _]
                           nil)]

             (#'state/run-turn! sid tid "hi" {:cancel-token token}))
           (let [before (:events (get @registry sid))]
             (@on-chunk {:phase :reasoning :iteration 2 :thinking "too late"})
             (expect (= before (:events (get @registry sid)))))
           (finally (swap! registry dissoc sid) (#'state/release-turn-terminal-claim! sid tid))))))

(defdescribe old-run-callback-test
  (it "drops a blocked callback after a new run takes the same turn id"
      (let [sid (str (random-uuid))
            tid (str (random-uuid))
            token (cancellation/cancellation-token)
            restored (cancellation/cancellation-token)
            entered (promise)
            release (promise)
            callback-done (promise)
            finish (promise)
            registry @#'state/registry]
        (try
          (swap! registry assoc sid {:next-seq 0 :events [] :current-turn tid
                                     :turns {tid {:turn_id tid :status "running" :cancel-token token}}})
          (state/append-event! sid "turn.started" {:turn-id tid :request "Start."})
          (with-redefs [state/store-resume-row! (constantly nil)
                        lp/send! (fn [_ _ opts]
                                   (let [callback (get-in opts [:hooks :on-chunk])]
                                     (future (try (callback {:phase :reasoning :iteration 2 :thinking "old"})
                                                   (finally (deliver callback-done true))))
                                     @finish
                                     {:status :parked}))]
            (let [worker (future (#'state/run-turn! sid tid "Start."
                                                   {:cancel-token token
                                                    :engine-opts {:hooks {:on-chunk (fn [_] (deliver entered true) @release)}}}))]
              (try
                (expect (deref entered 3000 false))
                (swap! registry assoc-in [sid :turns tid :cancel-token] restored)
                (state/append-event! sid "turn.started" {:turn-id tid :request "Resume."})
                (let [before (state/current-seq sid)]
                  (deliver release true)
                  (expect (deref callback-done 3000 false))
                  (expect (= before (state/current-seq sid))))
                (finally (deliver release true) (deliver finish true) (deref worker 3000 nil)))))
          (finally (#'state/drop-session! sid))))))

(defdescribe
  cancel-terminal-backstop-test
  "A cancelled turn ALWAYS lands a terminal, even when its worker cannot.

   `cancel!` only fires a token: a worker parked in uninterruptible code (the
   observed case: the between-turns Python GC blocked on a GIL held by another
   session's shell subprocess, inside `send!`'s `finally` — i.e. AFTER the engine
   unwound and BEFORE the terminal event) never reaches its own terminal append.
   The session then stays pinned to a turn nobody is running, the queued backlog
   never drains, and every channel shows 'Sending request to provider' forever.
   The backstop lands `turn.cancelled` for it, and the terminal claim guarantees
   the thawed worker cannot land a second one."
  (let [backstop
        @#'state/start-cancel-terminal-backstop!

        claim
        @#'state/claim-turn-terminal!

        registry
        @#'state/registry

        await-flag
        (fn [flag ms]
          (let [deadline (+ (System/currentTimeMillis) (long ms))]
            (loop []

              (cond @flag true
                    (>= (System/currentTimeMillis) deadline) false
                    :else (do (Thread/sleep 25) (recur))))))]

    (it "claims a turn's ONE terminal landing exactly once per run"
        (let [sid
              (str "claim-" (java.util.UUID/randomUUID))

              run
              (cancellation/cancellation-token)]

          (expect (true? (claim sid "t1" run)))
          (expect (false? (claim sid "t1" run)))
          ;; a different turn of the same session is untouched
          (expect (true? (claim sid "t2" run)))))
    (it "lands the terminal for a cancelled worker that never lands its own"
        (let [sid
              (str "backstop-" (java.util.UUID/randomUUID))

              tid
              "t1"

              token
              (cancellation/cancellation-token)

              landed
              (atom false)]

          (try (swap! registry assoc sid {:next-seq 0 :current-turn tid})
               (backstop sid
                         tid
                         token
                         150
                         (fn [& _]
                           (reset! landed true)))
               (expect (true? (await-flag landed 4000)))
               (finally (cancellation/cancel! token) (swap! registry dissoc sid)))))
    ;; Regression, session e8c9dbc9-388d-43a4-8264-9dd5adec4449: landing the
    ;; synthesized terminal freed the session ON PAPER while the wedged worker's
    ;; thread still owned the engine lock, so the very next turn started and then
    ;; parked on it forever — `turn.started` and nothing else, for the life of the
    ;; daemon. A backstop must condemn the engine it just gave up on.
    (it "condemns the session engine it just declared dead"
        (let [sid
              (str "backstop-" (java.util.UUID/randomUUID))

              token
              (cancellation/cancellation-token)

              condemned
              (atom nil)]

          (try (swap! registry assoc sid {:next-seq 0 :current-turn "t1"})
               (with-redefs-fn {#'loop-env/condemn-env! (fn [id]
                                                          (reset! condemned id)
                                                          true)}
                 (fn []
                   (backstop sid
                             "t1" token
                             150 (fn [_ _ _ before-land!]
                                   (before-land!)))
                   (expect (true? (await-flag condemned 4000)))
                   (expect (= sid @condemned))))
               (finally (cancellation/cancel! token) (swap! registry dissoc sid)))))
    (it "does not reland a completed turn but releases its abandoned capacity"
        (let [sid
              (str "backstop-" (java.util.UUID/randomUUID))

              token
              (cancellation/cancellation-token)

              landed
              (atom false)

              released
              (atom false)]

          (try
            ;; the worker DID land its terminal and the session moved on
            (swap! registry assoc sid {:next-seq 0 :current-turn "other"})
            (backstop sid
                      "t1"
                      token
                      150
                      (fn [& _]
                        (reset! landed true))
                      (fn []
                        (reset! released true)))
            (expect (true? (await-flag released 4000)))
            (expect (false? @landed))
            (finally (cancellation/cancel! token) (swap! registry dissoc sid)))))))

;; Regression: a cancelled turn whose engine had never produced a single chunk
;; still got the full 30s worker grace, so "Vis is cancelling" stayed on screen
;; for half a minute after the user pressed stop — observed on a turn that sat
;; 3m47s with 0 iterations and then took the whole backstop to settle.
(defdescribe
  cancel-terminal-grace-test
  "How long a cancelled worker keeps its own terminal depends on whether it ever
   produced output: a silent turn has nothing to flush and no block to close."
  (let [grace @#'state/cancel-terminal-grace-ms]
    (it "gives a silent turn the short grace and a streaming one the full grace"
        (expect (= (long @#'state/SILENT_CANCEL_TERMINAL_GRACE_MS) (grace nil)))
        (expect (= (long @#'state/SILENT_CANCEL_TERMINAL_GRACE_MS)
                   (grace (atom {:phase :provider}))))
        (expect (= (long @#'state/CANCEL_TERMINAL_GRACE_MS)
                   (grace (atom {:phase :provider :produced? true})))))))

(defdescribe
  append-event-stamp-test
  "`append-event!` canonicalizes the payload ONCE, OUTSIDE the `swap!`. There is
   a single process-wide `registry` atom, so concurrent appends collide and a
   `swap!` body re-runs from scratch on every CAS retry — with `wire/canonical`
   inside it, a megabyte-sized tool result was re-walked per retry (measured:
   15155 walks to append 2400 events, 84% of the work discarded). Hoisting it
   also makes the documented stamp rule absolute."
  (it "stamps identity over payload keys that merely CANONICALIZE onto it"
      (let [sid
            (java.util.UUID/randomUUID)

            registry
            @#'state/registry

            saved
            @registry]

        (try (with-redefs [journal/publish! (fn [& _]
                                          nil)]
               (let [event (state/append-event! sid
                                                "turn.delta"
                                                {:session-id "SOMEONE-ELSES-SESSION"
                                                 :seq 999999
                                                 :type "spoofed"
                                                 :schema 42
                                                 :text "hi"})]
                 (expect (= (str sid) (get event "session_id")))
                 (expect (= 1 (get event "seq")))
                 (expect (= "turn.delta" (get event "type")))
                 (expect (= 1 (get event "schema")))
                 (expect (= "hi" (get event "text")))))
             (finally (reset! registry saved)))))
  (it
    "walks each payload exactly once per append, even under CAS contention"
    (let [registry
          @#'state/registry

          saved
          @registry

          walks
          (atom 0)

          real
          wire/canonical

          ;; Only OUR payloads are counted: the canonical event that flows on to
          ;; fan-out carries string keys, so it can never be mistaken for one.
          payload
          {:bug9 true :rows (vec (repeat 200 {:a 1 :b "x" :nested {:c [1 2 3]}}))}]

      (try (with-redefs [journal/publish!
                         (fn [& _]
                           nil)

                         wire/canonical
                         (fn [p]
                           (when (and (map? p) (contains? p :bug9)) (swap! walks inc))
                           (real p))]

             (->> (range 8)
                  (mapv (fn [_]
                          (future (dotimes [_ 50]
                                    (state/append-event! (java.util.UUID/randomUUID)
                                                         "turn.delta"
                                                         payload)))))
                  (run! deref))
             (expect (= 400 @walks)))
           (finally (reset! registry saved))))))

(defdescribe
  list-turns-dedup-scale-test
  "Exact canonical ids keep hydration linear even with a long transcript."
  (it
    "replaces only the live row owned by a settled durable id"
    (let [sid
          (random-uuid)

          duplicate-id
          (str (random-uuid))

          live-only-id
          (str (random-uuid))

          registry
          @#'state/registry

          saved
          @registry

          live
          (fn [tid]
            {:turn_id tid
             :session_id (str sid)
             :status "completed"
             :content [{"id" "live" "type" "prose" "markdown" "hi"}]})

          persisted
          (conj (mapv (fn [i]
                        {:id (str "row-" i)
                         :status :success
                         :content []
                         :created-at (java.util.Date. (+ 1000 (long i)))})
                      (range 200))
                {:id duplicate-id
                 :status :success
                 :content [{"id" "stored" "type" "prose" "markdown" "hi"}]
                 :created-at (java.util.Date. 1500)})]

      (try (reset! registry {(str sid) {:next-seq 0
                                        :turn-order [duplicate-id live-only-id]
                                        :turns {duplicate-id (live duplicate-id)
                                                live-only-id (live live-only-id)}}})
           (with-redefs [persistance/db-list-session-turns
                         (fn [_ _]
                           persisted)

                         persistance/db-list-turns-attachments
                         (fn [_ _]
                           {})]

             (let [turns
                   (state/list-turns sid)

                   ids
                   (mapv #(get % "turn_id") turns)]

               (expect (= 202 (count turns)))
               (expect (= 1 (count (filter #{duplicate-id} ids))))
               (expect (some #{live-only-id} ids))))
           (finally (reset! registry saved))))))

(defdescribe
  cancel-source-test
  ;; A cancelled turn surfaces everywhere as a bare interrupt, and the daemon
  ;; used to record NOTHING about its origin: a stall force-cancel, the
  ;; shutdown sweep and a user stop were indistinguishable in a post mortem.
  ;; Each entry point now stamps itself on the turn's cancellation token.
  (it
    "stamps the origin of every cancel entry point on the token"
    (let [sid
          (str "cancel-source-" (java.util.UUID/randomUUID))

          token-a
          (cancellation/cancellation-token)

          token-b
          (cancellation/cancellation-token)

          token-c
          (cancellation/cancellation-token)

          registry
          (atom {sid {:current-turn "b"
                      :turns {"a" {:turn_id "a" :status "running" :cancel-token token-a}
                              "b" {:turn_id "b"
                                   :status "running"
                                   :idempotency_key "b-key"
                                   :cancel-token token-b}
                              "c" {:turn_id "c" :status "running" :cancel-token token-c}}}})]

      (with-redefs-fn {#'state/registry registry}
        (fn []
          ;; An id-addressed cancel stops exactly the turn it names.
          (expect (= {:status "cancelling"} (state/cancel-turn! sid "a")))
          (expect (= :client-cancel-turn (cancellation/cancel-reason token-a)))
          ;; A tid-less stop means "stop what this session is doing": it takes
          ;; the turn the caller owns AND every other turn still running here.
          ;; Cancelling only `:current-turn` left the rest burning — measured on
          ;; a live gateway, two of them for another 56 seconds and five more
          ;; provider requests.
          (let [stopped (state/cancel-current-turn! sid "b-key")]
            (expect (= "b" (:turn_id stopped)))
            (expect (= ["c"] (:also_cancelled stopped))))
          (expect (= :client-cancel-current (cancellation/cancel-reason token-b)))
          (expect (= :client-cancel-current (cancellation/cancel-reason token-c)))
          ;; The shutdown sweep still signals every running turn, and relabels
          ;; none of them: the FIRST cancel owns the attribution.
          (expect (= 3 (state/cancel-all-running!)))
          (expect (= :client-cancel-turn (cancellation/cancel-reason token-a)))
          (expect (= :client-cancel-current (cancellation/cancel-reason token-b)))
          (expect (= :client-cancel-current (cancellation/cancel-reason token-c))))))))

;; Regression: the tid-less cancel (`POST /v1/sessions/:sid/cancel-current`) fired
;; the cancel token of WHATEVER turn held `:current-turn`, with no proof the caller
;; had ever submitted it. A session is shared, so opening it in a second channel —
;; the TUI, started while the companion app was already working in that session —
;; let one client's Esc kill the OTHER client's running turn.
(defdescribe cancel-current-owner-test
             (it "cancels only the running turn the caller itself submitted"
                 (let [sid
                       (str "cancel-current-owner-" (java.util.UUID/randomUUID))

                       token
                       (cancellation/cancellation-token)

                       registry
                       (atom {sid {:current-turn "companion"
                                   :turns {"companion" {:turn_id "companion"
                                                        :status "running"
                                                        :idempotency_key "companion:1"
                                                        :cancel-token token}}}})]

                   (with-redefs-fn {#'state/registry registry}
                     (fn []
                       ;; A second channel's correlation id names a turn this session is not
                       ;; running: refuse, and leave the companion's turn alone.
                       (expect (= {:error :not-owner :turn_id "companion"}
                                  (state/cancel-current-turn! sid "tui:2")))
                       (expect (nil? (cancellation/cancel-reason token)))
                       ;; No correlation id at all is not a licence to cancel anything.
                       (expect (= {:error :not-owner :turn_id "companion"}
                                  (state/cancel-current-turn! sid nil)))
                       (expect (nil? (cancellation/cancel-reason token)))
                       ;; The submitter's own key still gets the tid-less cancel it needs.
                       (expect (= "companion"
                                  (:turn_id (state/cancel-current-turn! sid "companion:1"))))
                       (expect (= :client-cancel-current (cancellation/cancel-reason token))))))))

;; Regression: pressing Stop wrote a SETTLED durable turn row for the turn that
;; was still live on the wire — status :cancelled (persisted as "interrupted"),
;; 0 iterations, empty content — so every client that refetched the transcript
;; painted a finished "Cancelled by user." row NEXT TO the live bubble that was
;; still cancelling: the same request rendered twice, and a spinner outliving its
;; own answer. The sweep was not even scoped to the cancelled turn — it stamped
;; EVERY :running row of the session.
(defdescribe
  cancel-request-does-not-settle-turn-test
  "The cancel request only fires the token. Whichever terminal path wins the claim —
   worker, cancellation backstop, or startup sweep — settles the one canonical row."
  (it "does not race the terminal owner while the cancelled turn is still live"
      (let [sid
            (str "cancel-persist-" (java.util.UUID/randomUUID))

            registry
            @#'state/registry

            writes
            (atom [])

            token
            (cancellation/cancellation-token)]

        (try (swap! registry assoc
               sid
               {:current-turn "t1"
                :turns {"t1" {:turn_id "t1" :status "running" :cancel-token token}
                        "t2" {:turn_id "t2" :status "running"}}})
             (with-redefs-fn {(resolve 'com.blockether.vis.internal.loop/db-info) (constantly
                                                                                    {:fake-db true})
                              #'persistance/db-list-session-turns
                              (fn [_ _]
                                [{:id "row-1" :status :running :iteration-count 0 :duration-ms 0}
                                 {:id "row-2" :status :running :iteration-count 7 :duration-ms 42}])
                              #'persistance/db-update-session-turn! (fn [_ id patch]
                                                                      (swap! writes conj [id patch])
                                                                      nil)}
               #(expect (= {:status "cancelling"} (state/cancel-turn! sid "t1"))))
             (expect (= [] @writes))
             (finally (swap! registry dissoc sid))))))

(defdescribe
  delete-session-teardown-test
  ;; Regression: DELETE /v1/sessions/:id ran the ENTIRE live-session teardown on
  ;; the request thread — `resources/stop-all!` (background shells, managed
  ;; REPLs, each stop-fn free to block) and then `lp/close!` (up to 5s waiting on
  ;; the turn lock before disposing the Python session). Deleting a session the
  ;; user had just worked in held the HTTP response for seconds, and the
  ;; companion's non-dismissable "Deleting..." modal froze the whole sessions
  ;; screen behind it. The delete must cost the DB removal, nothing more.
  (it
    "returns once the session row is gone and tears the live runtime down off the request thread"
    (let [sid
          (str "delete-teardown-" (java.util.UUID/randomUUID))

          registry
          @#'state/registry

          deleted
          (atom [])

          notified
          (atom [])

          stopped
          (promise)

          closed
          (promise)

          release
          (promise)]

      (try (swap! registry assoc
             sid
             {:turns {}
              :subscribers {::deletion (fn [event]
                                         (swap! notified conj [@deleted event]))}})
           (with-redefs-fn {(requiring-resolve
                              'com.blockether.vis.internal.gateway.resources/stop-all!)
                            (fn [_sid]
                              ;; a slow stop-fn: a background shell that takes its time dying
                              (deref release 10000 :timeout)
                              (deliver stopped true))
                            #'lp/close! (fn [_sid]
                                          (deliver closed true))
                            #'state/fleet-sinks (atom {::deletion #(swap! notified conj
                                                                     [@deleted %])})
                            #'lp/db-info (constantly :db)
                            #'persistance/delete-session-tree-with-fence! (fn [_db id _]
                                                                    (swap! deleted conj id))}
             (fn []
               (let [started
                     (System/nanoTime)

                     fut
                     (state/close-session! sid)

                     elapsed-ms
                     (/ (- (System/nanoTime) started) 1e6)]

                 (expect (< elapsed-ms 2000) (str "close-session! blocked for " elapsed-ms "ms"))
                 ;; the row is already gone everywhere a client can look
                 (expect (= [sid] @deleted))
                 (expect (not (contains? @registry sid)))
                 ;; Both attached transcripts and lists see the successful deletion.
                 (expect (= [[sid] [sid]] (mapv first @notified)))
                 (expect (= ["session.deleted" "session.deleted"]
                            (mapv #(get (second %) "type") @notified)))
                 (expect (= [sid sid] (mapv #(get (second %) "session_id") @notified)))
                 (deliver release true)
                 (when (instance? java.util.concurrent.Future fut)
                   (.get ^java.util.concurrent.Future fut))
                 (expect (true? (deref stopped 5000 false)))
                 (expect (true? (deref closed 5000 false))))))
           (finally (deliver release true) (swap! registry dissoc sid)))))
  (it "removes Task receipts by session ID even without a live sandbox"
      (let [sid (str (random-uuid))
            id (get-in (task/start-manual! sid {:name "watch"} (fn [_])) [:row :id])]
        (try
          (task/sweep! sid :worker-death)
          (expect (= "worker_death" (get-in (task/status sid id true) [:task :cancel-reason])))
          (with-redefs [lp/db-info (constantly :db)
                        lp/close! (fn [_])
                        persistance/delete-session-tree-with-fence! (fn [_ _ _])]
            (.get ^java.util.concurrent.Future (state/close-session! sid)))
          (expect (nil? (task/status sid id true)))
          (finally (task/sweep! sid :session-close)))))
  ;; #347: spill files of a deleted session can hold 128 MiB, so the delete removes them.
  (it "deletes the sandbox snapshot after the live runtime is closed"
      (let [sid
            (str "delete-defs-" (java.util.UUID/randomUUID))

            closed
            (promise)

            deleted
            (promise)]

        (with-redefs-fn
          {(requiring-resolve 'com.blockether.vis.internal.gateway.resources/stop-all!) (fn [_sid]
                                                                                          nil)
           #'lp/close! (fn [_sid]
                         (deliver closed true))
           #'checkpoint/delete-session-state! (fn [id]
                                               (deliver deleted [id (realized? closed)]))}
          #(.get ^java.util.concurrent.Future (#'state/teardown-session-async! sid)))
        ;; After `lp/close!`, no block can write a new snapshot of the deleted session.
        (expect (= [sid true] (deref deleted 5000 nil))))))

(defdescribe scratch-session-deletion-test
             (it "removes the deleted session's scratch after teardown"
                 (let [home (test-temp/temp-dir "vis-scratch-delete")
                       sid (random-uuid)
                       scratch (io/file home "scratch" (str sid) "tmp")
                       note (io/file scratch "note")]
                   (io/make-parents note)
                   (spit note "scratch")
                   (with-redefs [paths/scratch-root (constantly (clojure.java.io/file home "scratch"))]
                     (.get ^java.util.concurrent.Future (#'state/teardown-session-async! sid)))
                   (expect (not (.exists scratch)))))
             (it "keeps scratch while a background resource could not stop"
                 (let [home (test-temp/temp-dir "vis-scratch-delete")
                       sid (random-uuid)
                       note (io/file home "scratch" (str sid) "tmp" "note")]
                   (io/make-parents note)
                   (spit note "scratch")
                   (with-redefs-fn
                     {#'paths/scratch-root (constantly (clojure.java.io/file home "scratch"))
                      (requiring-resolve 'com.blockether.vis.internal.gateway.resources/stop-all!)
                      (constantly [{:result :error}])}
                     #(.get ^java.util.concurrent.Future (#'state/teardown-session-async! sid)))
                   (expect (.exists note)))))

(defdescribe
  failed-session-deletion-test
  (it "keeps attached tabs when the database deletion fails"
      (let [sid
            (str "failed-delete-" (java.util.UUID/randomUUID))

            registry
            @#'state/registry

            notified
            (atom [])]

        (try
          (swap! registry assoc sid {:turns {} :subscribers {::deletion #(swap! notified conj %)}})
          (with-redefs-fn {#'state/fleet-sinks (atom {::deletion #(swap! notified conj %)})
                           #'lp/db-info (constantly :db)
                           #'persistance/delete-session-tree-with-fence!
                           (fn [& _]
                             (throw (ex-info "Database unavailable" {})))}
            #(expect (= "Database unavailable"
                        (try (state/close-session! sid)
                             :unexpected-success
                             (catch clojure.lang.ExceptionInfo t (ex-message t))))))
          (expect (= [] @notified))
          (expect (contains? @registry sid))
          (finally (swap! registry dissoc sid))))))

(defdescribe
  forced-terminal-persistence-test
  (it
    "creates and settles a missing row under the canonical turn id"
    (let [sid
          "forced-session"

          tid
          "forced-turn"

          registry
          @#'state/registry

          updates
          (atom [])

          stores
          (atom [])

          attachments
          [{:media-type "text/plain" :data "receipt"}]]

      (try (swap! registry assoc
             sid
             {:turns {tid {:turn_id tid
                           :status "running"
                           :request "stop this turn"
                           :attachments attachments}}})
           (with-redefs [lp/db-info
                         (constantly ::db)

                         persistance/db-update-session-turn!
                         (fn [db turn-id opts]
                           (swap! updates conj [db turn-id opts])
                           (= 2 (count @updates)))

                         persistance/db-store-session-turn!
                         (fn [db opts]
                           (swap! stores conj [db opts])
                           tid)]

             (expect (true? (#'state/persist-forced-terminal!
                             sid
                             tid
                             {:status :interrupted :content [] :prior-outcome :cancelled}))))
           (expect (= [[::db
                        {:parent-session-id sid
                         :session-turn-id tid
                         :user-request "stop this turn"
                         :request-kind :user
                         :council-entry-id nil
                         :status :running
                         :attachments attachments}]]
                      @stores))
           (expect (= [tid tid] (mapv second @updates)))
           (expect (= :interrupted (get-in @updates [1 2 :status])))
           (finally (swap! registry dissoc sid))))))

;; Wedged session: `turn.started` with no terminal (issue #105)

(defdescribe
  turn-launch-throw-lands-terminal-test
  ;; Regression, issue #105: `turn.started` was appended OUTSIDE the launch's
  ;; try/catch and the stall watchdog was armed only AFTER it, so any throw in
  ;; the announcement (or anywhere before the worker future existed) escaped
  ;; into an HTTP handler or a Throwable-swallowing daemon thread. The turn was
  ;; already PUBLIC and `:current-turn` already pointed at it, but nothing could
  ;; ever finish it: no worker, no watchdog, no terminal. The session showed an
  ;; empty assistant row forever, every later message queued behind it, and
  ;; re-sending the request just piled another turn onto the same dead pin.
  (it
    "arms the watchdog first and fails the turn when the launch itself throws"
    (let [sid
          (str "launch-throw-" (java.util.UUID/randomUUID))

          tid
          "wedged"

          registry
          @#'state/registry

          token
          (cancellation/cancellation-token)

          armed
          (atom [])

          events
          (atom [])

          persisted
          (atom [])]

      (try (swap! registry assoc
             sid
             {:current-turn tid :turns {tid {:turn_id tid :status "running" :cancel-token token}}})
           (with-redefs-fn {#'state/start-turn-stall-watchdog! (fn [_sid t _token _stall]
                                                                 (swap! armed conj t)
                                                                 nil)
                            #'state/append-event! (fn [_sid type _payload & _opts]
                                                    (swap! events conj type)
                                                    (when (= type "turn.started")
                                                      (throw (ex-info "wire fan-out blew up" {})))
                                                    nil)
                            #'state/persist-forced-terminal! (fn [s t opts]
                                                               (swap! persisted conj [s t opts])
                                                               true)
                            #'state/finish-turn! (fn [_sid _tid _patch]
                                                   nil)
                            #'state/emit-context-updated! (fn [_sid]
                                                            nil)
                            #'state/after-turn-terminal! (fn [_sid _tid _opts]
                                                           nil)}
             (fn []
               ;; the launch must never propagate: its callers swallow Throwables
               (expect (nil? (#'state/launch-turn-worker! sid tid "hello" {:cancel-token token})))))
           ;; armed BEFORE the turn was announced, so the orphan window is covered
           (expect (= [tid] @armed))
           ;; and the turn ends durably instead of pinning the session
           (expect (= [[sid tid :error]]
                      (mapv (fn [[s t opts]]
                              [s t (:status opts)])
                            @persisted)))
           (expect (= ["turn.started" "turn.failed"] @events))
           (finally (swap! registry dissoc sid) (#'state/release-turn-terminal-claim! sid tid))))))

(defdescribe
  cancel-turn-backstop-test
  ;; Regression, issue #105: `cancel-turn!` only fired the cancellation token.
  ;; A token reaches a turn ONLY through a hook the worker registered, so a turn
  ;; whose launch never got that far — or whose worker is parked in
  ;; uninterruptible native code — ignored the stop completely and kept
  ;; `:current-turn` forever. Esc did nothing, the session could not be freed by
  ;; hand, and the backlog never drained.
  (it
    "arms a terminal backstop so a stop always resolves the turn"
    (let [sid
          (str "cancel-backstop-" (java.util.UUID/randomUUID))

          tid
          "stuck"

          registry
          @#'state/registry

          token
          (cancellation/cancellation-token)

          armed
          (atom nil)

          persisted
          (atom [])]

      (try (swap! registry assoc
             sid
             {:current-turn tid :turns {tid {:turn_id tid :status "running" :cancel-token token}}})
           (with-redefs-fn {#'state/start-cancel-terminal-backstop!
                            (fn [s t tok grace-ms land!]
                              (reset! armed
                                {:sid s :tid t :token tok :grace-ms grace-ms :land land!})
                              nil)
                            #'state/persist-forced-terminal! (fn [s t opts]
                                                               (swap! persisted conj [s t opts])
                                                               true)
                            #'state/append-event! (fn [& _]
                                                    nil)
                            #'state/emit-context-updated! (fn [& _]
                                                            nil)
                            #'state/after-turn-terminal! (fn [& _]
                                                           nil)}
             (fn []
               (expect (= {:status "cancelling"} (state/cancel-turn! sid tid :test-stop)))
               ((:land @armed) sid tid token)))
           (expect (cancellation/cancelled? token))
           (expect (= sid (:sid @armed)))
           (expect (= tid (:tid @armed)))
           (expect (identical? token (:token @armed)))
           (expect (pos? (long (:grace-ms @armed))))
           (expect (ifn? (:land @armed)))
           (expect (= [[sid tid :interrupted]]
                      (mapv (fn [[s t opts]]
                              [s t (:status opts)])
                            @persisted)))
           (finally (swap! registry dissoc sid))))))

(defdescribe
  cancel-turn-backstop-order-test
  (it
    "arms the backstop before a cancellation callback can stall"
    (let [sid
          (str "cancel-order-" (java.util.UUID/randomUUID))

          tid
          "stuck-callback"

          token
          (cancellation/cancellation-token)

          registry
          @#'state/registry

          callback-entered
          (promise)

          release-callback
          (promise)

          armed
          (atom nil)]

      (cancellation/on-cancel! token #(do (deliver callback-entered true) @release-callback))
      (try (swap! registry assoc
             sid
             {:current-turn tid :turns {tid {:turn_id tid :status "running" :cancel-token token}}})
           (with-redefs-fn {#'state/start-cancel-terminal-backstop!
                            (fn [s t tok grace-ms land!]
                              (reset! armed
                                {:sid s :tid t :token tok :grace-ms grace-ms :land land!}))}
             (fn []
               (let [cancel-call (future (state/cancel-turn! sid tid :test-stop))]
                 (try (expect (true? (deref callback-entered 1000 false)))
                      (expect (= [sid tid] ((juxt :sid :tid) @armed)))
                      (finally (deliver release-callback true)))
                 (expect (= {:status "cancelling"} (deref cancel-call 1000 ::blocked))))))
           (finally (deliver release-callback true) (swap! registry dissoc sid))))))

(defdescribe
  stall-force-cancel-does-not-replay-test
  ;; Regression, issue #105: a watchdog cancellation used to mark the turn failed,
  ;; then re-queue and auto-resume that same user request. One provider failure
  ;; therefore appeared as a duplicate user bubble and triggered another provider
  ;; call without any new user action.
  (it
    "lands the stall once and holds later queued work without replaying it"
    (let [sid
          (str "stall-backstop-" (java.util.UUID/randomUUID))

          registry
          @#'state/registry

          token
          (cancellation/cancellation-token)

          events
          (atom [])

          launched
          (atom [])]

      (cancellation/cancel! token :stall-watchdog)
      (try (swap! registry assoc
             sid
             {:next-seq 0
              :current-turn "t1"
              :turn-order ["t1" "t2"]
              :turns {"t1" {:turn_id "t1" :status "running" :request "one" :cancel-token token}
                      "t2" {:turn_id "t2" :status "queued" :request "two" :queued_at 2}}})
           (with-redefs-fn {#'state/append-event! (fn [_sid type _payload & _opts]
                                                    (swap! events conj type)
                                                    nil)
                            #'state/emit-context-updated! (fn [_sid]
                                                            nil)
                            #'state/launch-turn-worker! (fn [_sid tid & _]
                                                          (swap! launched conj tid)
                                                          nil)}
             (fn []
               (#'state/cancel-waiting-turn! sid "t1" token)))
           ;; A watchdog force-cancel is one terminal failure, never a replay.
           (expect (= ["turn.failed" "queue.paused"] @events))
           (expect (= "failed" (get-in @registry [sid :turns "t1" :status])))
           (expect (= "one" (get (state/get-turn sid "t1") "request")))
           (expect (some? (get-in @registry [sid :queue-paused])))
           ;; The later, distinct request is held for an explicit resume.
           (expect (= [] @launched))
           (expect (= "queued" (get-in @registry [sid :turns "t2" :status])))
           (finally (swap! registry dissoc sid) (#'state/release-turn-terminal-claim! sid "t1"))))))

(defdescribe
  watchdog-terminal-persistence-test
  ;; Regression: session 86f0b252-41c2-4727-be85-733f139e2462 displayed only
  ;; cancellation after the gateway stopped a provider with no first output.
  (doseq [stalled? [true false]]
    (it
      (str "keeps the durable outcome consistent with the terminal event; stalled=" stalled?)
      (let [sid (str "watchdog-outcome-" (java.util.UUID/randomUUID))
            tid "turn-1"
            token (cancellation/cancellation-token)
            stall
            (atom
              {:started? true :phase :provider-call :provider :openai-codex :model "fixture-model"})
            registry @#'state/registry
            writes (atom [])
            events (atom [])
            environment {:db-info ::db
                         :session-id sid
                         :router {:providers [{:id :openai-codex
                                               :models [{:name "fixture-model"}]}]}}]

        (try
          (swap! registry assoc
            sid
            {:next-seq 0
             :current-turn tid
             :turn-order [tid]
             :turns {tid {:turn_id tid :status "running" :request "continue" :cancel-token token}}})
          (with-redefs-fn
            {#'lp/db-info (constantly ::db)
             #'persistance/db-store-session-turn! (fn [_ _]
                                                    tid)
             #'persistance/db-update-session-turn! (fn [_ _ opts]
                                                     (swap! writes conj opts)
                                                     true)
             #'transcript/session-turn-position (fn [_ _]
                                                  1)
             #'iteration/iteration-loop
             (fn [_ _ _]
               (when stalled?
                 (swap! stall assoc :stalled? true :stall-detail "no output for 127381ms"))
               (cancellation/cancel! token (if stalled? :stall-watchdog :user))
               {:status :cancelled :answer nil :trace [] :iteration-count 0 :duration-ms 0})
             #'lp/send! (fn [_ request opts]
                          (let [result (#'turn/run-normal-turn! environment request opts)]
                            (expect (= (if stalled? :rlm.status/error :rlm.status/cancelled)
                                       (:status-id result)))
                            result))
             #'state/append-event! (fn [_ type payload & _]
                                     (swap! events conj [type payload]))
             #'state/emit-context-updated! (fn [_]
                                             nil)
             #'state/record-metrics! (fn [_ _]
                                       nil)}
            (fn []
              (#'state/run-turn! sid tid "continue" {:cancel-token token :stall stall})))
          (let [written (last @writes)
                [event-type payload] (first (filter #(str/starts-with? (first %) "turn.") @events))
                card (first (:content written))]

            (expect (= 1 (count @writes)))
            (expect (= (if stalled? :error :cancelled) (:status written)))
            (expect (= (if stalled? :error :cancelled) (:prior-outcome written)))
            (expect (= (if stalled? "turn.failed" "turn.cancelled") event-type))
            (if stalled?
              (do (expect (= "provider_stream_stalled" (get card "code")))
                  (expect (= card (:error written)))
                  (expect (= (:content written) (:content payload))))
              (expect (empty? (:content written)))))
          (finally (swap! registry dissoc sid) (#'state/release-turn-terminal-claim! sid tid)))))))

(defdescribe
  worker-failure-terminal-persistence-test
  ;; Regression, issue #211: a worker that unwound out of the iteration loop (an
  ;; interrupted retry backoff) settled only the in-memory registry. The canonical
  ;; durable row stayed `running` until the next process start swept it, so a
  ;; reopened session showed a dead turn still spinning with no failure and no
  ;; answer.
  (doseq [user-cancel? [false true]]
    (it
      (str "settles the durable row when the worker throws; user-cancel=" user-cancel?)
      (let [sid (str "worker-throw-" (java.util.UUID/randomUUID))
            tid "turn-1"
            token (cancellation/cancellation-token)
            stall (atom {:started? true :phase :provider-call})
            registry @#'state/registry
            writes (atom [])
            events (atom [])
            environment {:db-info ::db
                         :session-id sid
                         :router {:providers [{:id :openai-codex
                                               :models [{:name "fixture-model"}]}]}}]

        (try
          (swap! registry assoc
            sid
            {:next-seq 0
             :current-turn tid
             :turn-order [tid]
             :turns
             {tid (cond-> {:turn_id tid :status "running" :request "continue" :cancel-token token}
                    user-cancel?
                    (assoc :cancelling_at 1))}})
          (with-redefs-fn {#'lp/db-info (constantly ::db)
                           #'persistance/db-store-session-turn! (fn [_ _]
                                                                  tid)
                           #'persistance/db-update-session-turn! (fn [_ _ opts]
                                                                   (swap! writes conj opts)
                                                                   true)
                           #'transcript/session-turn-position (fn [_ _]
                                                                1)
                           #'iteration/iteration-loop
                           (fn [_ _ _]
                             (when user-cancel? (cancellation/cancel! token :user))
                             ;; The retry backoff's `Thread/sleep` woken by a stale interrupt:
                             ;; the loop escapes before its own `persist-turn-outcome!`.
                             (throw (InterruptedException. "sleep interrupted")))
                           #'lp/send! (fn [_ request opts]
                                        (#'turn/run-normal-turn! environment request opts))
                           #'state/append-event! (fn [_ type payload & _]
                                                   (swap! events conj [type payload]))
                           #'state/emit-context-updated! (fn [_]
                                                           nil)
                           #'state/record-metrics! (fn [_ _]
                                                     nil)}
            (fn []
              (#'state/run-turn! sid tid "continue" {:cancel-token token :stall stall})))
          (let [written (last @writes)
                [event-type payload] (first (filter #(str/starts-with? (first %) "turn.") @events))
                card (first (:content written))]

            ;; Exactly one durable terminal, owned by the gateway catch.
            (expect (= 1 (count @writes)))
            (expect (= (if user-cancel? :interrupted :error) (:status written)))
            (expect (= (if user-cancel? :cancelled :error) (:prior-outcome written)))
            (expect (= (if user-cancel? "turn.cancelled" "turn.failed") event-type))
            (expect (= (if user-cancel? "cancelled" "failed")
                       (get-in @registry [sid :turns tid :status])))
            (expect (nil? (get-in @registry [sid :current-turn])))
            (if user-cancel?
              (expect (empty? (:content written)))
              (do (expect (= "turn_failed" (get card "code")))
                  (expect (= card (:error written)))
                  ;; The same concrete failure the channels render.
                  (expect (= (:content written) (:content payload))))))
          (finally (swap! registry dissoc sid) (#'state/release-turn-terminal-claim! sid tid)))))))

;; Regression, user report: a subagent turn that its leader stopped said "Cancelled by
;; user." in the TUI and the Companion, although no person stopped that session.
(defdescribe
  leader-cancel-notice-test
  (doseq [[source leader?]
          [[:agent-cancel true] [:parent-cancel true] [:parent-failed true] [:client-cancel-turn false]]

          path
          [:engine :worker-throw :backstop]]

    (it
      (str "names the leader only for a leader stop; source=" (name source) " path=" (name path))
      (let [sid
            (str "leader-cancel-" (java.util.UUID/randomUUID))

            tid
            "turn-1"

            token
            (cancellation/cancellation-token)

            registry
            @#'state/registry

            writes
            (atom [])

            events
            (atom [])

            environment
            {:db-info ::db
             :session-id sid
             :router {:providers [{:id :openai-codex :models [{:name "fixture-model"}]}]}}]

        (try (swap! registry assoc
               sid
               {:next-seq 0
                :current-turn tid
                :turn-order [tid]
                :turns {tid {:turn_id tid
                             :status "running"
                             :request "continue"
                             :cancel-token token
                             :cancelling_at 1}}})
             (with-redefs-fn
               {#'lp/db-info (constantly ::db)
                #'persistance/db-store-session-turn! (fn [_ _]
                                                       tid)
                #'persistance/db-update-session-turn! (fn [_ _ opts]
                                                        (swap! writes conj opts)
                                                        true)
                #'transcript/session-turn-position (fn [_ _]
                                                     1)
                #'iteration/iteration-loop
                (fn [_ _ _]
                  (cancellation/cancel! token source)
                  (if (= :worker-throw path)
                    (throw (InterruptedException. "sleep interrupted"))
                    {:status :cancelled :answer nil :trace [] :iteration-count 0 :duration-ms 0}))
                #'lp/send! (fn [_ request opts]
                             (#'turn/run-normal-turn! environment request opts))
                #'state/append-event! (fn [_ type payload & _]
                                        (swap! events conj [type payload]))
                #'state/emit-context-updated! (fn [_]
                                                nil)
                #'state/record-metrics! (fn [_ _]
                                          nil)}
               (fn []
                 (if (= :backstop path)
                   (do (cancellation/cancel! token source)
                       (#'state/cancel-waiting-turn! sid tid token))
                   (#'state/run-turn!
                    sid
                    tid
                    "continue"
                    {:cancel-token token :stall (atom {:started? true :phase :provider-call})}))))
             (let [stored
                   (:content (last @writes))

                   shown
                   (:content (second (first (filter #(= "turn.cancelled" (first %)) @events))))]

               (expect (= 1 (count @writes)))
               (expect (= (if leader? 1 0) (count (filter content/leader-cancel-notice? shown))))
               ;; A reopened session shows the same blocks as the live event.
               (expect (= (vec stored) (vec shown))))
             (finally (swap! registry dissoc sid)
                      (#'state/release-turn-terminal-claim! sid tid)))))))

(defdescribe
  cancelled-cold-turn-test
  (it
    "settles a cold turn without opening its environment again after cancellation (#498)"
    (let [sid (str (random-uuid))
          tid "turn-1"
          token (cancellation/cancellation-token)
          registry @#'state/registry
          opens (atom [])
          events (atom [])]

      (try
        (swap! registry assoc
          sid
          {:next-seq 0
           :current-turn tid
           :turn-order [tid]
           :turns {tid {:turn_id tid :status "running" :request "continue" :cancel-token token
                        :cancelling_at 1}}})
        (with-redefs-fn
          {#'lp/send! (fn [& _]
                        (cancellation/cancel! token :client-cancel-turn)
                        (throw (InterruptedException.)))
           #'lp/by-id (constantly {:id sid})
           #'lp/db-info (constantly ::db)
           #'loop-env/ensure-env! (fn [id]
                                   (swap! opens conj id)
                                   nil)
           #'persistance/db-update-session-turn! (constantly true)
           #'state/append-event! (fn [_ type _ & _] (swap! events conj type))}
          #(#'state/run-turn! sid tid "continue" {:cancel-token token}))
        (expect (= ["turn.cancelled"] (filter #(str/starts-with? % "turn.") @events)))
        (expect (nil? (get-in @registry [sid :current-turn])))
        (expect (empty? @opens))
        (expect (not-any? #{"context.updated"} @events))
        (finally (swap! registry dissoc sid) (#'state/release-turn-terminal-claim! sid tid))))))

(defdescribe
  worker-failure-diagnostics-test
  ;; #252: message-less startup failures must remain diagnosable after reconnect.
  (it
    "persists a diagnostic reference and logs a redacted cause chain and stack"
    (let [sid
          (str (random-uuid))

          tid
          "failure"

          token
          (cancellation/cancellation-token)

          registry
          @#'state/registry

          writes
          (atom [])

          events
          (atom [])

          cause
          (ex-info "startup failed token=fixture-secret" {:private "never-log-this"})

          failure
          (doto (InterruptedException.) (.initCause cause))]

      (try
        (swap! registry assoc
          sid
          {:next-seq 0
           :current-turn tid
           :turn-order [tid]
           :turns {tid {:turn_id tid :status "running" :cancel-token token}}})
        (let [{:keys [signals]}
              (tel/with-signals
                (with-redefs-fn {#'lp/send! (fn [& _]
                                              (throw failure))
                                 #'lp/db-info (constantly ::db)
                                 #'persistance/db-update-session-turn! (fn [_ _ opts]
                                                                         (swap! writes conj opts)
                                                                         true)
                                 #'state/append-event! (fn [_ type payload & _]
                                                         (swap! events conj [type payload]))
                                 #'state/emit-context-updated! (constantly nil)
                                 #'state/record-metrics! (constantly nil)}
                  #(#'state/run-turn! sid tid "continue" {:cancel-token token})))

              card
              (first (:content (last @writes)))

              signal
              (first (filter #(= :error (:level %)) signals))

              rendered-log
              ((tel/format-signal-fn) signal)

              diagnostic
              (:data signal)

              exception
              (:exception diagnostic)]

          (expect (= "turn_failed" (get card "code")))
          (expect (some? (:diagnostic-id diagnostic)))
          (expect (= (get card "id") (:diagnostic-id diagnostic)))
          (expect (str/includes? (str (get card "message")) (str (:diagnostic-id diagnostic))))
          (expect (= sid (:session-id diagnostic)))
          (expect (= tid (:turn-id diagnostic)))
          (expect (= "java.lang.InterruptedException" (:class (first exception))))
          (expect (= "clojure.lang.ExceptionInfo" (:class (second exception))))
          (expect (seq (:stack (first exception))))
          (expect (not (str/includes? (pr-str diagnostic) "fixture-secret")))
          (expect (not (str/includes? (pr-str diagnostic) "never-log-this")))
          (expect (str/includes? rendered-log (get card "id")))
          (expect (str/includes? rendered-log "clojure.lang.ExceptionInfo"))
          (expect (str/includes? rendered-log (first (:stack (first exception)))))
          (expect (not (str/includes? rendered-log "fixture-secret")))
          (expect (= (:content (last @writes))
                     (:content (second (first (filter #(= "turn.failed" (first %)) @events)))))))
        (finally (swap! registry dissoc sid) (#'state/release-turn-terminal-claim! sid tid))))))

(defdescribe worker-exception-diagnostic-bounds-test
             (it "bounds cyclic cause chains and redacts messages before clipping"
                 (let [a
                       (Exception. (str "token=fixture-secret " (apply str (repeat 5000 "x"))))

                       b
                       (Exception. "nested")

                       _
                       (.initCause a b)

                       _
                       (.initCause b a)

                       diagnostic
                       (#'state/worker-exception-diagnostic a)]

                   (expect (= 8 (count diagnostic)))
                   (expect (= 4096 (count (:message (first diagnostic)))))
                   (expect (every? #(<= (count (:stack %)) 64) diagnostic))
                   (expect (not (str/includes? (pr-str diagnostic) "fixture-secret"))))))

;; Recursive project delete. Until now DELETE of a project removed the row and
;; scattered its member sessions back to project-less, so there was no way at all
;; to remove a project AND its conversations — the one endpoint that sounded
;; right did the opposite of what a user asking to "remove the project" means.
(defdescribe
  recursive-project-delete-test
  (let [pid
        (java.util.UUID/randomUUID)

        a
        (java.util.UUID/randomUUID)

        b
        (java.util.UUID/randomUUID)

        exec
        (fn [opts]
          (let [log (atom [])]
            (with-redefs [lp/project-session-ids (fn [p]
                                                   (if (= pid p) [a b] []))
                          state/close-session! (fn [sid]
                                                 (swap! log conj [:session sid]))
                          lp/delete-project! (fn [p]
                                               (swap! log conj [:project p]))]

              {:result (state/delete-project! pid opts) :log @log})))]

    (it "keeps the scatter contract by default: the row goes, not one conversation"
        (let [{:keys [result log]} (exec nil)]
          (expect (= [[:project pid]] log))
          (expect (= 0 (:session_count result)))
          (expect (= [] (:deleted_session_ids result)))))
    (it "deletes every member session BEFORE the project row, and names the ids"
        ;; Sessions first: an interrupted teardown must leave a project
        ;; holding survivors, never orphaned sessions with a dead parent.
        (let [{:keys [result log]} (exec {:is-recursive true})]
          (expect (= [[:session a] [:session b] [:project pid]] log))
          (expect (= [(str a) (str b)] (:deleted_session_ids result)))
          (expect (= 2 (:session_count result)))
          (expect (= (str pid) (:project_id result)))))))

;; Regression, issue #105: a stalled provider turn was re-queued automatically,
;; and the blocking submit later received a bare `ERROR: turn failed` instead of
;; the styled failure. The terminal event must carry that content itself.
(defdescribe
  terminal-event-settled-failure-test
  (it
    "returns the settled failure card from the terminal turn"
    (let [sid
          (str "terminal-failure-" (java.util.UUID/randomUUID))

          tid
          "t-stalled"

          reason
          "Provider stopped responding: no response for 6m 0s. Vis stopped the turn."

          registry
          @#'state/registry]

      (try (swap! registry assoc
             sid
             {:next-seq 0
              :current-turn tid
              :turn-order [tid]
              :turns {tid {:turn_id tid :status "running" :role "assistant"}}})
           (#'state/finish-turn!
            sid
            tid
            {:status "failed"
             :role "assistant"
             :content [(content/error "provider_stalled" reason false)]
             :error reason
             :completed_at 1})
           (let [event
                 (wire/->wire (assoc (#'state/turn-terminal-payload sid tid "failed")
                                :type "turn.failed"
                                :session_id sid))

                 result
                 (#'state/terminal-event->result event tid)]

             (expect (= reason (get result "error")))
             (expect (= 1 (count (get result "content"))))
             (expect (= "failed" (:status (get-in @registry [sid :turns tid])))))
           (finally (swap! registry dissoc sid) (#'state/release-turn-terminal-claim! sid tid))))))

;; A subagent's background shells outlived its task and held the shared uv cache lock for hours.
;; Its detached Tasks, for example an MCP call, also ran on after its answer.
(defdescribe
  subagent-turn-end-stops-its-processes-test
  (it
    "stops the background resources and Tasks of a subagent when its turn ends, and keeps a leader's"
    (let [child
          (str "child-" (random-uuid))

          leader
          (str "leader-" (random-uuid))

          stopped
          (atom [])

          register!
          (requiring-resolve 'com.blockether.vis.internal.gateway.resources/register!)

          stop-all!
          (requiring-resolve 'com.blockether.vis.internal.gateway.resources/stop-all!)

          registry
          @#'state/registry]

      (try
        (doseq [sid [child leader]]
          (swap! registry assoc
            sid
            {:next-seq 0
             :current-turn "t1"
             :turn-order ["t1"]
             :turns {"t1" {:turn_id "t1" :status "running" :role "assistant"}}})
          (register! sid
                     {:id "sh-1" :kind :bash}
                     {:stop-fn #(swap! stopped conj sid) :alive-fn (constantly true)}))
        (let [rows (into {} (for [sid [child leader]]
                              [sid (:row (task/start-manual! sid {:kind :mcp :name "linear.list_issues"} (fn [_] nil)))]))]
          (with-redefs-fn {#'lp/db-info (constantly nil)
                         (requiring-resolve 'com.blockether.vis.internal.session.agents/info)
                         (fn [_db sid]
                           (when (= child (str sid)) {:session_id child :leader_id leader}))
                         (requiring-resolve 'com.blockether.vis.internal.session.agents/finish!)
                         (fn [& _]
                           nil)}
          (fn []
            (doseq [sid [child leader]]
              (#'state/finish-turn! sid "t1" {:status "completed" :role "assistant" :content []}))))
          (expect (= [child] @stopped))
          (expect (= :turn (:cancel-reason (task/state child (:id (rows child))))))
          (expect (nil? (:cancel-reason (task/state leader (:id (rows leader)))))))
        (finally (stop-all! leader)
                 (doseq [sid [child leader]] (task/sweep! sid :session-close))
                 (swap! registry dissoc child leader)
                 (doseq [sid [child leader]]
                   (#'state/release-turn-terminal-claim! sid "t1")))))))

;; Regression, user report: a leader's council.changed watch stayed in the Task panel for hours.
(defdescribe
  turn-end-cancels-council-watch-test
  (it
    "cancels the council.changed watch of a leader when its turn ends, also after a stop"
    (let [leader (str "leader-" (random-uuid))
          registry @#'state/registry]
      (try
        (swap! registry assoc
          leader
          {:next-seq 0
           :current-turn "t1"
           :turn-order ["t1"]
           :turns {"t1" {:turn_id "t1" :status "running" :role "assistant"}}})
        (with-redefs-fn {#'lp/db-info (constantly nil)
                         #'agents/info (constantly nil)
                         #'agents/active-children? (constantly true)}
          (fn []
            (let [watch (agents/watch-requests! nil leader nil)]
              (expect (= :running (:state (task/state leader (:id watch)))))
              (#'state/finish-turn! leader "t1" {:status "cancelled" :role "assistant" :content []})
              (expect (= :cancelled (:state (task/state leader (:id watch))))))))
        (finally (task/sweep! leader :session-close)
                 (swap! registry dissoc leader)
                 (#'state/release-turn-terminal-claim! leader "t1"))))))

(defdescribe
  attachment-listing-is-lean-and-filtered-test
  "Artifacts are DESCRIBED cheaply and FETCHED lazily. The list a human is shown
   is computed once — the descriptors number it, the byte endpoint indexes it,
   and history repeats it — and listing it never touches a byte of payload."
  ;; Regression: history disagreed with the live frame and with the byte
  ;; endpoint. `transcript-turn` numbered the RAW persisted rows, so a
  ;; model-only artifact reappeared in the transcript AND pushed every later
  ;; index off the artifact the endpoint serves at that index. And every one of
  ;; those listings read (and base64-encoded) every blob of the iteration just
  ;; to report metadata, so a 9-image gallery cost 81 image reads.
  (it "history drops model-only artifacts and renumbers, exactly like the byte endpoint"
      (let [rows
            [{:id "a" :filename "MODEL-ONLY.png" :audience "model" :size 1}
             {:id "b" :filename "SHOWN-1.png" :audience "both" :size 2}
             {:id "c" :filename "SHOWN-2.png" :audience "user" :size 3}]

            byte-lister-calls
            (atom 0)]

        (with-redefs-fn {#'persistance/db-list-session-turn-iterations (fn [_ _]
                                                                         [{:id "iter-1"}])
                         #'persistance/db-list-iterations-attachments (fn [_ _]
                                                                        (swap! byte-lister-calls
                                                                          inc)
                                                                        {"iter-1" rows})
                         #'persistance/db-list-iterations-attachments-meta (fn [_ _]
                                                                             {"iter-1" rows})}
          (fn []
            (let [turn
                  (#'state/transcript-turn ::db {} {:id "turn-1" :position 1})

                  atts
                  (:attachments (first (:iterations turn)))]

              (expect (= ["SHOWN-1.png" "SHOWN-2.png"] (mapv :filename atts)))
              (expect (= [0 1] (mapv :index atts)))
              ;; …and the page never asked for the bytes it does not ship.
              (expect (zero? @byte-lister-calls)))))))
  (it
    "lists metadata only and fetches ONE artifact's bytes, by its own id"
    (let [rows
          [{:id "a" :filename "hidden.png" :audience "model" :size 1 :has-bytes true}
           {:id "b" :filename "shown.png" :audience "both" :size 2 :has-bytes true}]

          meta-calls
          (atom 0)

          byte-lister-calls
          (atom 0)

          reads
          (atom [])]

      (with-redefs-fn {#'lp/db-info (constantly ::db)
                       #'persistance/db-list-iteration-attachments (fn [_ _]
                                                                     (swap! byte-lister-calls inc)
                                                                     rows)
                       #'persistance/db-list-iteration-attachments-meta (fn [_ _]
                                                                          (swap! meta-calls inc)
                                                                          rows)
                       #'persistance/db-read-attachment (fn [& _]
                                                           (throw (ex-info "Legacy envelope read" {})))
                        #'persistance/db-read-attachment-bytes (fn [_ id]
                                                                (swap! reads conj id)
                                                                (.getBytes "PNG" "UTF-8"))}
        (fn []
          (let [user (state/user-iteration-attachments "00000000-0000-0000-0000-0000000000ab")]
            (expect (= ["shown.png"] (mapv :filename user)))
            (expect (= 1 @meta-calls))
            (expect (zero? @byte-lister-calls))
            ;; Bytes arrive only when asked for, and only that row's own.
            (expect (= "PNG" (String. ^bytes (state/attachment-bytes (first user)) "UTF-8")))
            (expect (= ["b"] @reads))
            ;; TOTAL: a corrupt payload or a vanished row is a clean nil (404),
            ;; never a decoder exception thrown out of the byte endpoint.
            (expect (nil? (state/attachment-bytes {:base64 "!!! not base64 !!!"})))
            (expect (nil? (state/attachment-bytes {}))))))))
  ;; Regression: the turn trace shipped raw rows with base64 but without
  ;; `iteration_id` or `index`, so a client showed an earlier step's image as a
  ;; bare link. It also listed model-only rows and read every blob.
  (it
    "the turn trace ships the same lean descriptors as history"
    (let [iteration-id
          (random-uuid)

          rows
          [{:id "a" :filename "MODEL-ONLY.png" :audience "model" :size 1}
           {:id "b"
            :filename "SHOWN.png"
            :audience "both"
            :size 2
            :kind "image"
            :media-type "image/png"}]

          byte-lister-calls
          (atom 0)]

      (with-redefs-fn {#'lp/db-info (constantly ::db)
                       #'persistance/db-read-turn-trace (fn [_ _ _ _]
                                                          {:iterations [{:id iteration-id}]})
                       #'persistance/db-list-iterations-attachments (fn [_ _]
                                                                      (swap! byte-lister-calls inc)
                                                                      {(str iteration-id) rows})
                       #'persistance/db-list-iterations-attachments-meta (fn [_ _]
                                                                           {(str iteration-id)
                                                                            rows})}
        (fn []
          (let [atts (get-in (state/turn-trace (random-uuid) (random-uuid)) [0 "attachments"])]
            (expect (= ["SHOWN.png"] (mapv #(get % "filename") atts)))
            (expect (= [0] (mapv #(get % "index") atts)))
            (expect (= [(str iteration-id)] (mapv #(get % "iteration_id") atts)))
            (expect (= ["b"] (mapv #(get % "attachment_id") atts)))
            (expect (not-any? #(contains? % "base64") atts))
            (expect (zero? @byte-lister-calls))))))))

;; Regression, issue #112: a GitHub-Copilot stream went silent and the turn failed with
;; "Provider stream stalled: no output for 362142ms in phase :provider-call" — the error
;; block never said WHICH provider or model had gone quiet, so the TUI could only paint a
;; bare failed card while the log knew it was github-copilot / claude-opus-5.
(defdescribe stalled-turn-names-its-provider-test
             (let [advance @#'state/advance-turn-stall-state]
               (it "remembers the provider and model the call was dispatched to"
                   (let [dispatched (advance {}
                                             {:phase :provider-call
                                              :iteration 0
                                              :started-at-ms 1
                                              :provider "github-copilot"
                                              :model "claude-opus-5"}
                                             100)
                         ;; later chunks carry no attribution of their own and must not erase it
                         streaming (advance dispatched {:phase :content :delta "hi"} 200)]

                     (expect (= "github-copilot" (:provider dispatched)))
                     (expect (= "claude-opus-5" (:model dispatched)))
                     (expect (= "github-copilot" (:provider streaming)))
                     (expect (= "claude-opus-5" (:model streaming)))))))

;; #490: the watchdog stopped a model-free automation after six minutes of callback
;; work and told the reader that the provider stopped responding. The turn called no
;; provider, and the callback has its own deadline.
(defdescribe
  stalled-command-test
  (let [advance
        @#'state/advance-turn-stall-state

        decision
        @#'state/turn-stall-decision]

    (it "names the command of a stalled turn, never a provider, and gives no retry code"
        (let [running
              (advance {:started? true :phase :engine-start}
                       {:phase :slash :iteration 1 :slash "cleanup/sweep"}
                       0)

              stall
              (atom (assoc running
                      :stalled? true
                      :stall-detail "no new output for 6m 0s while the command ran"))

              text
              (#'state/stall-failure-text stall)]

          (expect (not (:produced? running)))
          (expect (str/includes? text "cleanup/sweep"))
          (expect (not (re-find #"(?i)provider|model" text)) text)
          (expect (= "command_stalled" (#'state/stall-failure-code stall)))))
    (it "leaves a live automation callback to its own deadline"
        (let [environment
              (loop-env/create-environment ::router {:db :memory})

              chunks
              (atom [])]

          (swap! (:extensions environment) conj
            {:ext/name "cleanup"
             :ext/description "Worktree cleanup."
             :ext/automations [{:key "sweep"
                                :run (fn [_ _]
                                       "Done.")}]})
          (try (turn/run-turn!
                 environment
                 "Automation ran"
                 {:hooks {:on-chunk #(swap! chunks conj %)}
                  :automation-run
                  {:extension "cleanup" :key "sweep" :timeout-ms 1800000 :payload {}}})
               (let [running (advance {:started? true :phase :engine-start} (first @chunks) 0)]
                 ;; The idle time of the incident, then a turn that outlives its callback deadline.
                 (expect (not (:tripped? (decision running 360631))))
                 (expect (not (:tripped? (decision running 1800000))))
                 (expect (:tripped? (decision running 2400000))))
               (finally (loop-env/dispose-environment! environment)))))))

;; Regression, issue #128: a session was keyed by whatever spelling the caller
;; held, so a producer with the id as a STRING (gateway.view reads it off
;; the request map)
;; appended under that spelling and opened a GHOST entry — its own seq counter,
;; its own replay ring and NO subscribers. `view.open` reached the
;; journal and never the SSE fan-out, so the OTP form was never drawn.
(defdescribe registry-sid-spelling-test
             (it "delivers an event appended under the STRING sid to a UUID subscriber"
                 (let [sid
                       (random-uuid)

                       seen
                       (atom [])]

                   (state/subscribe! sid "sub-1" #(swap! seen conj %) 0)
                   (try (state/append-event! (str sid) "session.title_updated" {:title "r1"})
                        (expect (= ["session.title_updated"] (mapv #(get % "type") @seen)))
                        (expect (= ["session.title_updated"]
                                   (mapv #(get % "type") (replay/events-since sid 0))))
                        (finally (state/unsubscribe! sid "sub-1")))))
             (it "reads one session's state under either spelling"
                 (let [sid
                       (random-uuid)

                       seen
                       (atom [])]

                   (state/subscribe! (str sid) "sub-2" #(swap! seen conj %) 0)
                   (try (state/append-event! sid "session.title_updated" {:title "r2"})
                        (expect (= ["session.title_updated"] (mapv #(get % "type") @seen)))
                        (expect (= (state/current-seq sid) (state/current-seq (str sid))))
                        (expect (= 1 (count (replay/events-since (str sid) 0))))
                        (finally (state/unsubscribe! (str sid) "sub-2"))))))

;; Regression, session e8c9dbc9-388d-43a4-8264-9dd5adec4449: the message typed into a
;; wedged session queued, TOOK its execution permit, then parked on that session's dead
;; engine lock — but the stall state still read `:awaiting-permit`, the stamp the worker
;; writes BEFORE it queues. So the turn kept the queueing exemption from the first-output
;; ceiling, sat six minutes on a spinner, and died as "Provider stream stalled: no output
;; for 360047ms in phase :awaiting-permit" — naming a provider it had never contacted and
;; a phase it had already left.
(defdescribe
  stall-before-the-provider-test
  (it "leaves :awaiting-permit behind the moment the permit is in hand"
      (let [registry
            @#'state/registry

            sid
            (str "engine-start-" (java.util.UUID/randomUUID))

            tid
            "turn-1"

            seen
            (promise)]

        (try (swap! registry assoc
               sid
               {:next-seq 0
                :current-turn tid
                :turns {tid {:turn_id tid :session_id sid :status "running" :started_at 123}}})
             (with-redefs-fn {#'state/append-event! (fn [& _]
                                                      nil)
                              #'state/run-turn! (fn [_sid _tid _request {:keys [stall]}]
                                                  (deliver seen (:phase @stall))
                                                  {:status :ok})}
               (fn []
                 (#'state/launch-turn-worker!
                  sid
                  tid
                  "hello"
                  {:cancel-token (cancellation/cancellation-token)})
                 (expect (= :engine-start (deref seen 4000 ::timeout)))))
             (finally (swap! registry dissoc sid))))))

(defdescribe
  cross-process-liveness-test
  "What `/v1/sessions` calls `live` has to describe the MACHINE, because that is
   what the question means to a client: this gateway is the one authority two apps
   share. `soul` therefore falls back to the bus's cross-process index for a turn
   this process is not running itself."
  ;; Regression: a desktop app and a phone reading the SAME gateway showed
  ;; different sets of live sessions. `live` came only from this process's
  ;; in-memory registry, which learns about a sibling process's turn just when
  ;; somebody SSE-subscribes to that session — so each app lit up exactly the
  ;; sessions it had happened to open, and neither ever saw the whole fleet.
  (it "reports a turn running in a SIBLING process, with nothing subscribed here"
      (with-redefs [lp/by-id
                    (constantly {:id "s-foreign" :channel :api :title "t"})

                    lp/db-info
                    (constantly nil)

                    persistance/db-session-turn-stats
                    (constantly nil)

                    ;; No subscriber, so this process's registry holds no entry for the
                    ;; session at all — the index is the only thing that knows.
                    journal/live-turns
                    (constantly {"s-foreign" "T-foreign"})]

        (let [row (state/soul "s-foreign")]
          (expect (true? (get row "live")))
          (expect (= "running" (get row "status")))
          (expect (= "T-foreign" (get row "current_turn_id"))))))
  (it "stays idle when no process on this machine is running the session"
      (with-redefs [lp/by-id
                    (constantly {:id "s-quiet" :channel :api :title "t"})

                    lp/db-info
                    (constantly nil)

                    persistance/db-session-turn-stats
                    (constantly nil)

                    journal/live-turns
                    (constantly {})]

        (let [row (state/soul "s-quiet")]
          (expect (false? (get row "live")))
          (expect (= "idle" (get row "status")))))))

(defdescribe
  silent-reasoning-opens-no-block-test
  "A reasoning block exists only when the provider actually said something.

   Vis used to open one per iteration on the first stream tick, empty or not:
   1009 of 1227 reasoning blocks in the session journals were
   `started -> \"\" delta -> completed` inside ~200ms — pure noise every consumer
   had to paint around. The first NON-BLANK tick opens the block and carries its
   text, so no consumer ever sees a delta for a block it was not told about."
  (it
    "opens no block for an iteration that only ticked empty reasoning"
    (let [sid
          (str (random-uuid))

          tid
          (str (random-uuid))]

      (swap! @#'state/registry assoc
        sid
        {:next-seq 0
         :events []
         :subscribers {}
         :turns {tid {:turn_id tid :status "running"}}
         :turn-order [tid]
         :current-turn tid})
      (with-redefs [lp/send!
                    (fn [_ _ opts]
                      (let [on-chunk (get-in opts [:hooks :on-chunk])]
                        ;; Iteration 1 thought nothing: empty ticks only.
                        (on-chunk {:phase :reasoning :iteration 1 :thinking ""})
                        (on-chunk {:phase :reasoning :iteration 1 :thinking "" :done? true})
                        (on-chunk {:phase :iteration-final :iteration 1 :thinking "" :done? false})
                        ;; Iteration 2 starts silent, then speaks.
                        (on-chunk {:phase :reasoning :iteration 2 :thinking ""})
                        (on-chunk {:phase :reasoning :iteration 2 :thinking "beta thought."})
                        (on-chunk {:phase :iteration-final
                                   :iteration 2
                                   :thinking "beta thought."
                                   :done? true}))
                      {:status :ok :answer nil})]
        (do (state/append-event! sid "turn.started" {:turn-id tid :request "Hi."})
            (#'state/run-turn! sid tid "hi" {})))
      (let [events
            (replay/events-since sid 0)

            of-type
            (fn [type]
              (filterv #(= type (get % "type")) events))

            started
            (of-type "content.block.started")

            deltas
            (of-type "content.block.delta")]

        ;; Iteration 1 never became a block, and neither did iteration 2's
        ;; silent lead-in.
        (expect (= 1 (count started)))
        (expect (str/ends-with? (str (get-in (first started) ["block" "id"])) ":reasoning:2"))
        ;; Every delta belongs to a block the consumer was told about, and none
        ;; of them is empty.
        (expect (seq deltas))
        (expect (= #{(get-in (first started) ["block" "id"])}
                   (set (map #(get % "block_id") deltas))))
        (expect (every? #(seq (str (get % "text"))) deltas))
        ;; …and the block that DID open still closes exactly once.
        (expect (= (count started) (count (of-type "content.block.completed"))))))))

;; A provider keepalive repeats the cumulative text, and a native tool call streams
;; only its arguments. Channels took the empty deltas for output and cleared the
;; provider wait notice on every keepalive.
(defdescribe
  provider-keepalive-publishes-nothing-test
  (it "publishes no delta for repeated text and no event for tool input or hidden thinking"
      (let [sid
            (str (random-uuid))

            tid
            (str (random-uuid))]

        (swap! @#'state/registry assoc
          sid
          {:next-seq 0
           :events []
           :subscribers {}
           :turns {tid {:turn_id tid :status "running"}}
           :turn-order [tid]
           :current-turn tid})
        (with-redefs [lp/send!
                      (fn [_ _ opts]
                        (let [on-chunk (get-in opts [:hooks :on-chunk])]
                          (on-chunk {:phase :reasoning :iteration 1 :thinking "alpha"})
                          (on-chunk {:phase :reasoning :iteration 1 :thinking "alpha"})
                          (on-chunk {:phase :tool-input :iteration 1 :chars 40})
                          (on-chunk {:phase :provider-thinking :iteration 1})
                          (on-chunk
                            {:phase :reasoning :iteration 1 :thinking "alpha beta" :done? true}))
                        {:status :ok :answer nil})]
          (do (state/append-event! sid "turn.started" {:turn-id tid :request "Hi."})
            (#'state/run-turn! sid tid "hi" {})))
        (let [events (replay/events-since sid 0)]
          (expect (= ["alpha" " beta"]
                     (mapv #(get % "text")
                           (filterv #(= "content.block.delta" (get % "type")) events))))
          (expect (not-any? #(re-find #"tool-input|provider-thinking" (pr-str %)) events))
          (expect (every? #(string? (get % "type")) events))))))

(defn- apply-block-delta
  "The client rule: keep the block text before `offset`, then append `text`."
  [block-text event]
  (str (subs block-text 0 (min (count block-text) (long (get event "offset")))) (get event "text")))

(defdescribe
  stream-delta-offset-test
  (it
    "sends each delta once with its block offset and restarts a rewritten block at 0"
    (let [sid
          (str (random-uuid))

          tid
          (str (random-uuid))]

      (swap! @#'state/registry assoc
        sid
        {:next-seq 0
         :events []
         :subscribers {}
         :turns {tid {:turn_id tid :status "running"}}
         :turn-order [tid]
         :current-turn tid})
      (with-redefs [lp/send!
                    (fn [_ _ opts]
                      (let [on-chunk (get-in opts [:hooks :on-chunk])]
                        (on-chunk {:phase :assistant-prose :iteration 1 :text "Hello."})
                        (on-chunk {:phase :assistant-prose :iteration 1 :text "Hello. World."})
                        ;; The provider rewrites its text to a shorter one.
                        (on-chunk {:phase :assistant-prose :iteration 1 :text "Bye." :done? true}))
                      {:status :ok :answer nil})]
        (do (state/append-event! sid "turn.started" {:turn-id tid :request "Hi."})
            (#'state/run-turn! sid tid "hi" {})))
      (let [deltas (filterv #(= "content.block.delta" (get % "type")) (replay/events-since sid 0))]
        (expect (= [[0 "Hello."] [6 " World."] [0 "Bye."]]
                   (mapv (juxt #(get % "offset") #(get % "text")) deltas)))
        (expect (not-any? #(contains? % "cumulative") deltas))
        ;; Replay from the ring rebuilds the block text, and a repeated frame is a no-op.
        (expect (= "Hello. World." (reduce apply-block-delta "" (take 2 deltas))))
        (expect (= "Hello. World."
                   (reduce apply-block-delta "" [(first deltas) (second deltas) (second deltas)])))
        (expect (= "Bye." (reduce apply-block-delta "" deltas)))))))

;; Regression: `iteration.completed` shipped the provider's CUT summary as the
;; iteration's thinking, so every surface painted a two-word stub — `So the
;; issue…` on an iteration where the model had spent 24.5s and 2056 tokens.
(defdescribe
  cut-summary-thinking-test
  (it "clips a settled summary at the last sentence it closed"
      (let [[type _ payload] (#'state/chunk->event
                              {:phase :iteration-final
                               :done? true
                               :iteration 1
                               :thinking "Checked the parser. I need…"})]
        (expect (= "iteration.completed" type))
        (expect (= "Checked the parser." (:thinking payload)))))
  (it "ships a punctuation-free Markdown heading as settled thinking"
      (let [[_ _ payload]
            (#'state/chunk->event
             {:phase :iteration-final :done? true :iteration 1 :thinking "**Planning**"})]
        (expect (= "**Planning**" (:thinking payload)))))
  (it "ships no thinking when the provider cut the summary mid-clause"
      (let [[_ _ payload]
            (#'state/chunk->event
             {:phase :iteration-final :done? true :iteration 1 :thinking "So the issue…"})]
        (expect (nil? (:thinking payload)))))
  (it "does the same on the iteration's error boundary"
      (let [[_ _ payload] (#'state/chunk->event
                           {:phase :iteration-error
                            :iteration 1
                            :thinking "I found…"
                            :error {:type :provider :message "boom"}})]
        (expect (nil? (:thinking payload))))))

;; Regression, user report (paraphrased: switching gateways flickered the project
;; list and then the numbers inside it): the counts were derived client-side from
;; downloaded session windows, so they settled page by page.
(defdescribe
  projects-overview-test
  "One gateway-owned answer for the navigator header: a project's counts must not
   be a client-side tally of a downloaded fleet."
  (it
    "groups the fleet by project root and counts sessions, live and awaiting"
    (let [roots {"s1" "/repo/a" "s2" "/repo/a" "s3" "/repo/b"}]
      (with-redefs-fn {#'lp/db-info (constantly ::db)
                       #'lp/projects (fn [_]
                                       [{:id "p-a" :name "Vis" :workspace-root "/repo/a"}])
                       #'persistance/db-listed-session-turn-stats
                       (fn [_]
                         {"s1" {:latest-turn-at 300 :turn-count 2}
                          "s2" {:latest-turn-at 100 :turn-count 1}
                          "s3" {:latest-turn-at 200 :turn-count 1}})
                       #'lp/by-channel (fn [_]
                                         [{:id "s1"} {:id "s2"} {:id "s3"}])
                       #'state/session-project-root (fn [_ sid]
                                                      (get roots (str sid)))
                       #'journal/live-turns (constantly {"s1" "t1"})
                       #'journal/waiting-requests (constantly {"s3" {}})}
        (fn []
          (let [overview (state/projects-overview)
                by-root (into {}
                              (map (fn [p]
                                     [(get p "root") p]))
                              (:projects overview))]

            ;; Stable root order; activity remains metadata.
            (expect (= ["/repo/a" "/repo/b"] (mapv #(get % "root") (:projects overview))))
            (expect (= "Vis" (get-in by-root ["/repo/a" "name"])))
            (expect (= "p-a" (get-in by-root ["/repo/a" "project_id"])))
            (expect (= 2 (get-in by-root ["/repo/a" "session_count"])))
            (expect (= 1 (get-in by-root ["/repo/a" "live_count"])))
            (expect (= 300 (get-in by-root ["/repo/a" "last_activity_ms"])))
            ;; A root nothing named still IS a project group; the folder is the
            ;; client's own fallback label.
            (expect (= "" (get-in by-root ["/repo/b" "name"])))
            (expect (= 1 (get-in by-root ["/repo/b" "awaiting_count"])))
            (expect (= {:project_count 2 :session_count 3 :live_count 1 :awaiting_count 1}
                       (select-keys overview
                                    [:project_count :session_count :live_count
                                     :awaiting_count]))))))))
  ;; Regression, same class as the read marks themselves: a client tallying NEW over
  ;; the window it downloaded reads it low, and a conversation in no window reads 0.
  (it "counts NEW per project from the reader's watermarks, never from a window"
      (let [roots {"s1" "/repo/a" "s2" "/repo/a" "s3" "/repo/b"}]
        (with-redefs-fn {#'lp/db-info (constantly ::db)
                         #'lp/projects (fn [_]
                                         [{:id "p-a" :name "Vis" :workspace-root "/repo/a"}])
                         #'persistance/db-listed-session-turn-stats
                         (fn [_]
                           {"s1" {:latest-turn-at 300 :turn-count 4 :answer-count 4}
                            "s2" {:latest-turn-at 100 :turn-count 1 :answer-count 1}
                            "s3" {:latest-turn-at 200 :turn-count 2 :answer-count 2}})
                         #'lp/by-channel (fn [_]
                                           [{:id "s1"} {:id "s2"} {:id "s3"}])
                         #'lp/session-read-marks (fn [_]
                                                   {"s1" 2 "s2" 1})
                         #'state/session-project-root (fn [_ sid]
                                                        (get roots (str sid)))
                         #'journal/live-turns (constantly {})
                         #'journal/waiting-requests (constantly {})}
          (fn []
            (let [overview (state/projects-overview)
                  by-root (into {}
                                (map (fn [p]
                                       [(get p "root") p]))
                                (:projects overview))]

              ;; s1 has answered twice since its watermark; s2 is caught up; s3 has
              ;; no mark at all, so it has never been shown and reads as READ.
              (expect (= 1 (get-in by-root ["/repo/a" "unread_count"])))
              (expect (= 0 (get-in by-root ["/repo/b" "unread_count"])))
              (expect (= 1 (:unread_count overview))))))))
  ;; Regression, user report (paraphrased: when Council notifications wake sessions,
  ;; the sessions that were new drop out of the project's count): a wake runs a council
  ;; turn, so the woken session is live and ranks first, and it still holds its NEW.
  (it "keeps counting a NEW conversation while a Council wake runs it"
      (with-redefs-fn {#'lp/db-info (constantly ::db)
                       #'lp/projects (constantly [])
                       ;; s1 and s3 were woken: their council turns are the newest turns
                       ;; anywhere, yet only settled human answers count toward NEW.
                       #'persistance/db-listed-session-turn-stats
                       (constantly {"s1" {:latest-turn-at 900 :turn-count 5 :answer-count 2}
                                    "s2" {:latest-turn-at 100 :turn-count 3 :answer-count 3}
                                    "s3" {:latest-turn-at 800 :turn-count 2 :answer-count 1}})
                       #'lp/by-channel (constantly [{:id "s1"} {:id "s2"} {:id "s3"}])
                       #'lp/session-read-marks (constantly {"s1" 1 "s2" 2 "s3" 1})
                       #'state/session-project-root (constantly "/repo/a")
                       #'journal/live-turns (constantly {"s1" "council" "s3" "council"})
                       #'journal/waiting-requests (constantly {})}
        (fn []
          (let [overview (state/projects-overview)]
            (expect (= 2 (:live_count overview)))
            (expect (= 2 (get (first (:projects overview)) "unread_count")))
            (expect (= 2 (:unread_count overview)))))))
  ;; Regression, user report (paraphrased: STOPPED is missing from the group and project
  ;; headers): a header counted a stopped conversation as NEW.
  (it "counts STOPPED as the part of NEW whose newest turn stopped"
      (let [stats
            (atom
              {"s1"
               {:latest-turn-at 400 :turn-count 2 :answer-count 2 :latest-turn-interrupted? true}
               "s2" {:latest-turn-at 300 :turn-count 2 :answer-count 2 :latest-turn-failed? true}
               "s3" {:latest-turn-at 200 :turn-count 2 :answer-count 2}
               "s4"
               {:latest-turn-at 100 :turn-count 1 :answer-count 1 :latest-turn-interrupted? true}})]
        (with-redefs-fn {#'lp/db-info (constantly ::db)
                         #'lp/projects (constantly [])
                         #'persistance/db-listed-session-turn-stats (fn [_]
                                                               @stats)
                         #'lp/by-channel (constantly [{:id "s1"} {:id "s2"} {:id "s3"} {:id "s4"}])
                         ;; s4 stopped too, but its reader is caught up: no news.
                         #'lp/session-read-marks (constantly {"s1" 1 "s2" 1 "s3" 1 "s4" 1})
                         #'state/session-project-root (constantly "/repo/a")
                         #'journal/live-turns (constantly {})
                         #'journal/waiting-requests (constantly {})}
          (fn []
            (let [overview (state/projects-overview)]
              (expect (= 3 (get (first (:projects overview)) "unread_count")))
              (expect (= 2 (get (first (:projects overview)) "stopped_count")))
              (expect (= 3 (:unread_count overview)))
              (expect (= 2 (:stopped_count overview))))
            ;; Only the stopped fact changes, so the cached answer must miss.
            (swap! stats update "s1" dissoc :latest-turn-interrupted?)
            (let [overview (state/projects-overview)]
              (expect (= 1 (get (first (:projects overview)) "stopped_count")))
              (expect (= 1 (:stopped_count overview))))))))
  ;; Regression: live updates must not move project headers.
  (it "keeps root order across activity, liveness and input-order changes"
      (let [stats
            (atom {"a" {:latest-turn-at 1 :turn-count 1} "b" {:latest-turn-at 900 :turn-count 1}})

            live
            (atom {"b" "turn"})

            rows
            (atom [{:id "b"} {:id "a"}])]

        (with-redefs-fn {#'lp/db-info (constantly ::db)
                         #'lp/projects (constantly [{:id "empty" :workspace-root "/repo/c"}])
                         #'persistance/db-listed-session-turn-stats (fn [_]
                                                               @stats)
                         #'lp/by-channel (fn [_]
                                           @rows)
                         #'state/session-project-root (fn [_ sid]
                                                        (str "/repo/" sid))
                         #'journal/live-turns (fn []
                                            @live)
                         #'journal/waiting-requests (constantly {})}
          (fn []
            (let [roots #(mapv (fn [p]
                                 (get p "root"))
                               (:projects (state/projects-overview)))]
              (expect (= ["/repo/a" "/repo/b" "/repo/c"] (roots)))
              (reset! stats {"a" {:latest-turn-at 999 :turn-count 1}
                             "b" {:latest-turn-at 900 :turn-count 1}})
              (reset! live {"a" "turn"})
              (swap! rows reverse)
              (expect (= ["/repo/a" "/repo/b" "/repo/c"] (roots))))))))
  ;; Regression, user report: `Use project` persisted an empty project, but the
  ;; overview omitted it until a session existed, so the companion could not show it.
  (it "keeps a persisted project visible before its first session"
      (with-redefs-fn {#'lp/db-info (constantly ::db)
                       #'lp/projects
                       (fn [_]
                         [{:id "p-empty" :name "Empty" :workspace-root "/repo/empty"}])
                       #'persistance/db-listed-session-turn-stats (constantly {})
                       #'lp/by-channel (constantly [])
                       #'journal/live-turns (constantly {})
                       #'journal/waiting-requests (constantly {})}
        (fn []
          (let [overview (state/projects-overview)]
            (expect (= 1 (:project_count overview)))
            (expect (= [{"root" "/repo/empty"
                         "project_id" "p-empty"
                         "name" "Empty"
                         "session_count" 0
                         "live_count" 0
                         "awaiting_count" 0
                         "unread_count" 0
                         "stopped_count" 0
                         "last_activity_ms" 0}]
                       (:projects overview)))))))
  (it "answers empty totals, never an exception, when nothing is persisted"
      (with-redefs-fn {#'lp/db-info (constantly nil)
                       #'lp/by-channel (constantly [])
                       #'journal/live-turns (constantly {})
                       #'journal/waiting-requests (constantly {})}
        (fn []
          (let [overview (state/projects-overview)]
            (expect (= [] (:projects overview)))
            (expect (= 0 (:session_count overview))))))))

;; Regression, reported in this Vis session: a session list learned that a run
;; started, parked on a human or ended ONLY by re-reading its whole window on a
;; timer — a full window per tick to discover that nothing had moved, and a stale
;; row until the next one.
(defdescribe
  fleet-status-deltas-test
  "The fleet feed's entire vocabulary: one frame per session whose state changed,
   and nothing at all while the busy fleet stands still."
  (it "reads the fleet from the machine's markers, never from this process's registry"
      (with-redefs-fn {#'journal/live-turns (constantly {"s1" "t1"})
                       #'journal/waiting-requests (constantly {"s2" [{"id" "r1"}]})}
        (fn []
          (let [snapshot (state/fleet-snapshot)]
            (expect (= {"is_live" true
                        "is_awaiting_input" false
                        "awaiting_input_count" 0
                        "current_turn_id" "t1"}
                       (get snapshot "s1")))
            (expect (= {"is_live" false
                        "is_awaiting_input" true
                        "awaiting_input_count" 1
                        "current_turn_id" nil}
                       (get snapshot "s2")))))))
  (it "says nothing at all while no session changed"
      (let [snapshot {"s1" {"is_live" true "is_awaiting_input" false "current_turn_id" "t1"}}]
        (expect (= [] (state/fleet-status-frames snapshot snapshot)))))
  (it "announces a session that started running"
      (expect (= [{"schema" 1
                   "type" "session.status"
                   "session_id" "s1"
                   "is_live" true
                   "is_awaiting_input" false
                   "awaiting_input_count" 0
                   "current_turn_id" "t1"}]
                 (state/fleet-status-frames {}
                                            {"s1" {"is_live" true
                                                   "is_awaiting_input" false
                                                   "awaiting_input_count" 0
                                                   "current_turn_id" "t1"}}))))
  (it "spells out the session that left both indexes, because absence cannot be painted"
      (expect (= [{"schema" 1
                   "type" "session.status"
                   "session_id" "s1"
                   "is_live" false
                   "is_awaiting_input" false
                   "awaiting_input_count" 0
                   "current_turn_id" nil}]
                 (state/fleet-status-frames {"s1" {"is_live" true
                                                   "is_awaiting_input" false
                                                   "awaiting_input_count" 0
                                                   "current_turn_id" "t1"}}
                                            {}))))
  (it "reports the run that parked on a human without repeating the sessions around it"
      (let [frames (state/fleet-status-frames {"s1" {"is_live" true
                                                     "is_awaiting_input" false
                                                     "awaiting_input_count" 0
                                                     "current_turn_id" "t1"}
                                               "s2" {"is_live" true
                                                     "is_awaiting_input" false
                                                     "awaiting_input_count" 0
                                                     "current_turn_id" "t2"}}
                                              {"s1" {"is_live" true
                                                     "is_awaiting_input" true
                                                     "awaiting_input_count" 1
                                                     "current_turn_id" "t1"}
                                               "s2" {"is_live" true
                                                     "is_awaiting_input" false
                                                     "awaiting_input_count" 0
                                                     "current_turn_id" "t2"}})]
        (expect (= 1 (count frames)))
        (expect (= "s1" (get (first frames) "session_id")))
        (expect (true? (get (first frames) "is_awaiting_input")))))
  (it "counts the open requests down as they are answered, not just the demand"
      ;; Two parked requests and one answered: the flag stays true, so a feed
      ;; carrying only the flag reported NOTHING and every badge kept reading
      ;; exactly as it had — the report this test pins.
      (let [frames (state/fleet-status-frames {"s1" {"is_live" true
                                                     "is_awaiting_input" true
                                                     "awaiting_input_count" 2
                                                     "current_turn_id" "t1"}}
                                              {"s1" {"is_live" true
                                                     "is_awaiting_input" true
                                                     "awaiting_input_count" 1
                                                     "current_turn_id" "t1"}})]
        (expect (= 1 (count frames)))
        (expect (true? (get (first frames) "is_awaiting_input")))
        (expect (= 1 (get (first frames) "awaiting_input_count"))))))

(defdescribe
  fleet-watch-initial-status-test
  (it
    "announces a goal turn already running at the first fleet tick"
    ;; A run starting after the cold list read must not disappear into the baseline.
    (let [previous
          @(var-get #'state/fleet-watcher)

          emitted
          (atom [])]

      (when (instance? Thread previous) (.interrupt ^Thread previous) (.join ^Thread previous 1000))
      (with-redefs-fn {#'state/fleet-sinks (atom {"watch" #(swap! emitted conj %)})
                       #'state/fleet-seq (atom 0)
                       #'state/fleet-snapshot (fn []
                                                ;; Exactly one tick, without a timer or a second snapshot to hide the gap.
                                                (.interrupt (Thread/currentThread))
                                                {"goal-session" {"is_live" true
                                                                 "is_awaiting_input" false
                                                                 "awaiting_input_count" 0
                                                                 "current_turn_id" "goal-turn"}})}
        (fn []
          (let [watcher (#'state/spawn-fleet-watch-thread!)]
            (try (.join ^Thread watcher 1000)
                 (expect (not (.isAlive ^Thread watcher)))
                 (expect (= [{"type" "session.status"
                              "session_id" "goal-session"
                              "is_live" true
                              "current_turn_id" "goal-turn"}]
                            (mapv #(select-keys % ["type" "session_id" "is_live" "current_turn_id"])
                                  @emitted)))
                 (finally (.interrupt ^Thread watcher) (.join ^Thread watcher 1000)))))))))

(defdescribe
  bounded-diagnostics-test
  "Diagnostic truncation must never emit half a UTF-16 surrogate pair."
  (it "steps back when a cut would split an emoji"
      (let [bounded-str
            (var-get (ns-resolve 'com.blockether.vis.internal.gateway.state 'bounded-str))

            s
            (str "okxxxxxxxxxx" "😀😀")

            utf8-clean?
            (fn [^String text]
              (= text (String. (.getBytes text "UTF-8") "UTF-8")))]

        (doseq [limit [11 12 13 14 15]]
          (expect (utf8-clean? (bounded-str s limit)) (str "lone surrogate at limit " limit)))))
  (it "clamps non-positive limits and leaves short values alone"
      (let [bounded-str
            (var-get (ns-resolve 'com.blockether.vis.internal.gateway.state 'bounded-str))

            bounded-json
            (var-get (ns-resolve 'com.blockether.vis.internal.gateway.state 'bounded-json))]

        (expect (= " …[truncated]" (bounded-str "abc" 0)))
        (expect (= " …[truncated]" (bounded-str "abc" -1)))
        (expect (= "abc" (bounded-str "abc" 10)))
        (expect (= {"line_number" 2} (wire/parse-json (bounded-json {:line-number 2} 100)))))))

(defdescribe provider-error-wire-projection-test
             (it "attaches the gateway-owned provider presentation to durable iteration errors"
                 (let [project
                       (var-get (ns-resolve 'com.blockether.vis.internal.gateway.state
                                            'with-display-iteration))

                       error
                       {:type :svar.core/http-error
                        :message "Exceptional status code: 429"
                        :data {:status 429 :body "rate limit"}}

                       info
                       (get-in (project {:thinking nil :error error})
                               [:error :provider-error-info])]

                   (expect (= :rate-limit (:kind info)))
                   (expect (some #{["HTTP" "429"]} (:facts info))))))

(defdescribe
  transcript-iteration-wire-test
  (it "stamps old inline receipts and replaces a stale headline when their form ends"
      (let [row {:id "old-1" :sequence 1 :presenter "observation" :signal "observation"
                 :summary "source" :resources [] :evidence []}
            counts {:running 0 :succeeded 0 :failed 0 :cancelled 0}
            iteration
            {:forms [{:success? true
                      :activity {:state "succeeded"
                                 :counts (assoc counts :succeeded 1)
                                 :rows [(assoc row :operation "grep" :state "succeeded")]}}
                     {:error {:message "Cannot read source"}
                      :activity {:state "running"
                                 :counts (assoc counts :running 1)
                                 :rows [(assoc row :operation "cat" :state "running"
                                                   :fallback {:headline "Reading"})]}}]}

            [done failed]
            (map :activity (:forms (#'state/with-display-iteration iteration)))]

        (expect (= {:headline "Searched" :object "source"} (get-in done [:rows 0 :fallback])))
        (expect (= "failed" (get-in failed [:rows 0 :state])))
        (expect (= (assoc counts :failed 1) (:counts failed)))
        (expect (= {:headline "Read failed" :object "source"}
                   (get-in failed [:rows 0 :fallback])))))
  (it "keeps typed history and removes provider prose, including an empty presentation"
      (doseq [blocks [[]
                      [{"id" "answer-1" "type" "conversation" "phase" "answer" "text" "Ready."}]]]
        (let [projected (#'state/with-display-iteration
                         {:id "iteration-1"
                          :assistant-prose "provider JSON"
                          :presentation-content blocks
                          :presentation-status :repaired})]
          (expect (= blocks (:presentation-content projected)))
          (expect (= :repaired (:presentation-status projected)))
          (expect (not (contains? projected :assistant-prose))))))
  (it "keeps ordinary assistant prose when typed output is absent"
      (expect (= "Ordinary reply."
                 (:assistant-prose (#'state/with-display-iteration
                                    {:assistant-prose "Ordinary reply."})))))
  (it "leaves request health out of the iteration a channel downloads"
      (let [project
            (var-get (ns-resolve 'com.blockether.vis.internal.gateway.state
                                 'with-display-iteration))

            projected
            (project {:id "iteration-1"
                      :thinking nil
                      :request-health {:parts [{:label "System instructions" :tokens 1200}]}})]

        (expect (= "iteration-1" (:id projected)))
        (expect (not (contains? projected :request-health))))))

;; Regression, this Vis session (paraphrased: "the phone and the terminal
;; disagree about what is NEW"): each surface counted answers against a
;; watermark of its own, and a session it had never listed had no watermark at
;; all - so a conversation filed in a group badged its whole history, or nothing.
;; The listing answers `is_unread` now, and stamps a first sight as it answers.
(defn- unread-fleet-window
  "One `list-sessions-page` answer over a fleet where the reader has read part of
   one conversation and has never met the other. `seeds` collects the first-sight
   watermarks the listing writes."
  [seeds opts]
  (with-redefs-fn {#'lp/db-info (constantly ::db)
                   #'lp/projects (constantly [])
                   #'persistance/db-listed-session-turn-stats
                   (constantly {"read1" {:turn-count 4 :answer-count 3 :latest-turn-failed? true}
                                "filed1" {:turn-count 2 :answer-count 2}})
                   #'lp/session-read-marks (constantly {"read1" 1})
                   #'lp/seed-session-read-marks! (fn [reader marks]
                                                   (swap! seeds conj [reader marks])
                                                   (vec (keys marks)))
                   #'lp/by-channel (constantly
                                     [{:id "read1" :title "One" :created-at 300}
                                      {:id "filed1" :title "Two" :created-at 100 :group-id "g1"}])
                   #'journal/live-turns (constantly {})
                   #'journal/waiting-requests (constantly {})
                   #'state/soul (fn [sid]
                                  {"id" (str sid)})}
    (fn []
      (state/list-sessions-page :all opts))))

(defdescribe gateway-owns-the-new-badge-test
             (it "counts the answers that landed after this reader last read"
                 (let [seeds
                       (atom [])

                       row
                       (first (filter (fn [s]
                                        (= "read1" (get s "id")))
                                      (:sessions (unread-fleet-window seeds {}))))]

                   (expect (= 3 (get row "answer_count")))
                   (expect (= 2 (get row "unread_answers")))
                   (expect (true? (get row "is_unread")))
                   (expect (true? (get row "was_failed")))
                   (expect (false? (get row "was_interrupted")))))
             (it "reads a conversation nobody has met as READ, and remembers the sight"
                 (let [seeds
                       (atom [])

                       got
                       (unread-fleet-window seeds {:limit 1 :grouped "aside"})

                       shelved
                       (first (:grouped got))]

                   ;; Deeper in the fleet than this window reaches: without a mark of its
                   ;; own, its whole history would badge as NEW the first time it is shown.
                   (expect (= "filed1" (get shelved "id")))
                   (expect (= 0 (get shelved "unread_answers")))
                   (expect (false? (get shelved "is_unread")))
                   ;; Only the row without a watermark is stamped, and at the count it
                   ;; carries right now - the read one keeps the position it had.
                   (expect (= [["local" {"filed1" 2}]] @seeds)))))

(defdescribe gateway-marks-a-conversation-read-test
             (it "reads ALL of it when the caller names no count"
                 (let [moved (atom [])]
                   (with-redefs-fn {#'lp/db-info (constantly ::db)
                                    #'persistance/db-session-turn-stats (fn [_ _]
                                                                          {:answer-count 5})
                                    #'lp/mark-session-read! (fn [reader sid seen]
                                                              (swap! moved conj
                                                                [reader (str sid) seen])
                                                              seen)}
                     (fn []
                       (let [receipt (state/mark-session-read! "sid-1")]
                         (expect (= [["local" "sid-1" 5]] @moved))
                         (expect (= "local" (:reader receipt)))
                         (expect (= 5 (:seen_answers receipt)))
                         (expect (false? (:is_unread receipt))))))))
             (it "answers with the position the STORE holds, not the one the caller sent"
                 ;; The watermark never moves backwards, so a surface reporting a stale
                 ;; count repaints from the gateway's answer instead of its own number.
                 (with-redefs-fn {#'lp/db-info (constantly ::db)
                                  #'persistance/db-session-turn-stats (fn [_ _]
                                                                        {:answer-count 5})
                                  #'lp/mark-session-read! (fn [_ _ _]
                                                            5)}
                   (fn []
                     (let [receipt (state/mark-session-read! "sid-1" {:seen-answers 2})]
                       (expect (= 5 (:seen_answers receipt)))
                       (expect (false? (:is_unread receipt)))))))
             (it "stays unread while answers sit beyond the position that was marked"
                 (with-redefs-fn {#'lp/db-info (constantly ::db)
                                  #'persistance/db-session-turn-stats (fn [_ _]
                                                                        {:answer-count 5})
                                  #'lp/mark-session-read! (fn [_ _ seen]
                                                            seen)}
                   (fn []
                     (let [receipt (state/mark-session-read! "sid-1" {:seen-answers 2})]
                       (expect (= 2 (:seen_answers receipt)))
                       (expect (true? (:is_unread receipt))))))))

;; #419: queued turns survive a gateway restart. The registry writes them to the
;; store, and the next gateway puts them back in order and starts the head.
(defn- queued-entry
  [sid]
  {:next-seq 0
   :current-turn "r1"
   :turns {"r1" {:turn_id "r1" :session_id sid :status "running" :request "busy"}
           "q1" {:turn_id "q1"
                 :session_id sid
                 :status "queued"
                 :request "hello"
                 :queued_at 1
                 :idempotency_key "key-1"
                 :cancel-token (cancellation/cancellation-token)
                 :engine-opts {:settings-snapshot {"a" "b"}
                               :callback (fn []
                                           nil)}}}
   :turn-order ["r1" "q1"]
   :idempotency {"key-1" "q1"}})

(defn- forget-session!
  "Drop `sid` from the registry like a stopped process: no store write."
  [sid]
  (swap! @#'state/registry dissoc sid)
  (swap! @#'state/persisted-queues dissoc sid))

(defdescribe
  durable-queue-test
  (it "stores queued turns and restores them in order after a restart"
      (let [store
            (sqlite/db-open! :memory)

            launched
            (atom [])]

        (try (let [sid (str (h/store-session! store {:channel :api}))]
               (with-redefs [lp/db-info (constantly store)
                             lp/by-id (constantly {:id sid})]

                 (#'state/update-session! sid (constantly (queued-entry sid)))
                 (let [[row] (:turns (persistance/db-list-pending-turns store))]
                   (expect (= ["q1" "queued" "hello"]
                              [(:turn-id row) (:kind row) (get-in row [:payload :request])]))
                   (expect (not (contains? (:payload row) :cancel-token)))
                   (expect (= {} (get-in row [:payload :engine-opts]))))
                 (forget-session! sid)
                 (with-redefs-fn {#'state/launch-turn-worker! (fn [& args]
                                                                (swap! launched conj
                                                                  (vec (take 2 args))))}
                   #(expect (= {:resumed 0 :queued 1 :sessions 1} (state/restore-pending-turns!))))
                 (expect (= [[sid "q1"]] @launched))
                 (expect (= "q1" (get-in (#'state/session-entry sid) [:idempotency "key-1"])))
                 (expect (= ["q1"] (mapv :turn-id (:turns (persistance/db-list-pending-turns store)))))
                 (persistance/db-store-session-turn! store {:parent-session-id sid
                                                            :session-turn-id "q1"
                                                            :user-request "hello"})
                 (expect (empty? (:turns (persistance/db-list-pending-turns store))))
                 (forget-session! sid)))
             (finally (sqlite/db-close! store)))))
  (it "does not launch a queued turn twice after a registry retry"
      (let [sid (str (random-uuid))
            registry @#'state/registry
            swap-vals swap-vals!
            injected? (atom false)
            launches (atom [])
            idle (dissoc (queued-entry sid) :current-turn)]
        (try
          (swap! registry assoc sid idle)
          (with-redefs-fn
            {#'state/launch-turn-worker! (fn [_ tid & _] (swap! launches conj tid))
             #'state/persist-queue! (constantly nil)
             #'state/append-event! (constantly nil)
             #'clojure.core/swap-vals!
             (fn [a f & args]
               (when (and (identical? registry a) (compare-and-set! injected? false true))
                 ;; Evaluate the losing candidate, then let a second drainer commit.
                 (apply f @a args)
                 (state/drain-idle! sid))
               (apply swap-vals a f args))}
            #(state/drain-idle! sid))
          (expect (= ["q1"] @launches))
          (finally (forget-session! sid)))))
  (it "recovers a claimed prompt if the gateway stops before the worker stores it"
      (let [store (sqlite/db-open! :memory)]
        (try
          (let [sid (str (h/store-session! store {:channel :api}))
                launches (atom [])]
            (try
              (with-redefs-fn
                {#'lp/db-info (constantly store)
                 #'lp/by-id (constantly {:id sid})
                 #'state/launch-turn-worker! (fn [_ tid request _]
                                              (swap! launches conj [tid request]))}
                (fn []
                  (#'state/update-session! sid (constantly (queued-entry sid)))
                  (#'state/update-session! sid #(dissoc % :current-turn))
                  (state/drain-idle! sid)
                  (forget-session! sid)
                  (reset! launches [])
                  (state/restore-pending-turns!)
                  (expect (= [["q1" "hello"]] @launches))))
              (finally (forget-session! sid))))
          (finally (sqlite/db-close! store)))))
  (it "holds a restored queue when the restart interrupted the turn before it"
      (let [store
            (sqlite/db-open! :memory)

            launched
            (atom [])]

        (try (let [sid (str (h/store-session! store {:channel :api}))]
               (persistance/db-store-session-turn! store
                                                   {:parent-session-id sid :user-request "busy"})
               (with-redefs [lp/db-info (constantly store)
                             lp/by-id (constantly {:id sid})]

                 (#'state/update-session! sid (constantly (queued-entry sid)))
                 (forget-session! sid)
                 (expect (= 1 (lp/db-sweep-orphaned-running-turns! store)))
                 (with-redefs-fn {#'state/launch-turn-worker! (fn [& args]
                                                                (swap! launched conj
                                                                  (vec (take 2 args))))}
                   #(state/restore-pending-turns!))
                 (expect (empty? @launched))
                 (expect (= "turn_interrupted" (:reason (state/queue-paused-info sid))))
                 (expect (= 1 (count (:turns (persistance/db-list-pending-turns store)))))
                 (forget-session! sid)))
             (finally (sqlite/db-close! store)))))
  (it "leaves the queued turns of a live gateway process with that process"
      (let [store
            (sqlite/db-open! :memory)

            parent
            (.get (.parent (java.lang.ProcessHandle/current)))

            owner
            {:owner_pid (.pid parent)
             :owner_started_at (some-> (.orElse (.startInstant (.info parent)) nil)
                                       .toEpochMilli)}]

        (try (let [sid (str (h/store-session! store {:channel :api}))]
               (persistance/db-replace-session-queue!
                 store
                 sid
                 {:turns [{:turn-id "q1" :payload {:request "hi"}}] :owner owner})
               (with-redefs [lp/db-info (constantly store)
                             lp/by-id (constantly {:id sid})]

                 (expect (= {:resumed 0 :queued 0 :sessions 0} (state/restore-pending-turns!))))
               (expect (= 1 (count (:turns (persistance/db-list-pending-turns store))))))
             (finally (sqlite/db-close! store))))))

;; #419: a drain parks the running turns for the next gateway, and that gateway
;; resumes them.
(defn- running-entry
  [sid token]
  {:next-seq 0
   :current-turn "r1"
   :turns {"r1"
           {:turn_id "r1" :session_id sid :status "running" :request "busy" :cancel-token token}}
   :turn-order ["r1"]})

(defn- hold-session!
  "Give `sid` a running turn `tid` that holds its slot and has no stored row."
  [sid tid]
  (#'state/update-session! sid
                           #(-> (or % (#'state/fresh-entry sid))
                                (assoc :current-turn tid)
                                (assoc-in [:turns tid] {:turn_id tid :session_id sid :status "running"}))))

(defn- parked-row
  "Store a parked row for `tid`. `extra` is merged into its payload, and
   `started-at` is the start time of its turn."
  ([store sid tid extra] (parked-row store sid tid extra nil))
  ([store sid tid extra started-at]
   (persistance/db-store-parked-turn! store
                                      sid
                                      {:turn-id tid
                                       :payload (merge {:turn (cond-> {:request "busy"
                                                                       :idempotency_key "k"}
                                                                started-at
                                                                (assoc :started_at started-at))
                                                        :launch {:request "busy" :engine-opts {}}
                                                        :clean? true}
                                                       extra)}
                                      {:owner_pid 1 :owner_started_at 1})))

(defn- restore-count
  "The `:resumed` count of a gateway start over one parked row with `extra` and
   `started-at`, and the rows that stay."
  [extra started-at]
  (let [store (sqlite/db-open! :memory)]
    (try (let [sid (str (h/store-session! store {:channel :api}))
               tid (str (persistance/db-store-session-turn! store
                                                            {:parent-session-id sid
                                                             :user-request "busy"}))]

           (parked-row store sid tid extra started-at)
           (with-redefs [lp/db-info (constantly store)
                         lp/by-id (constantly {:id sid})]

             (let [resumed (with-redefs-fn {#'state/launch-turn-worker! (fn [& _]
                                                                          nil)}
                             #(:resumed (state/restore-pending-turns!)))
                   rows (count (:turns (persistance/db-list-pending-turns store)))]

               (forget-session! sid)
               [resumed rows])))
         (finally (sqlite/db-close! store)))))

(defdescribe
  drain-test
  (it
    "parks a turn that the drain cancels and queues later requests"
    (let [store
          (sqlite/db-open! :memory)

          token
          (cancellation/cancellation-token)]

      (try
        (let [sid
              (str (h/store-session! store {:channel :api}))

              other
              (str (h/store-session! store {:channel :api}))]

          (with-redefs [lp/db-info
                        (constantly store)

                        lp/by-id
                        (constantly {:id sid})]

            (#'state/update-session! sid (constantly (running-entry sid token)))
            (state/append-event! sid "turn.started" {:turn-id "r1" :request "Busy."})
            (expect (some? (:open-step (#'state/session-entry sid))))
            ;; The worker parks where the drain cancels it.
            (cancellation/on-cancel! token
                                     #(#'state/park-turn!
                                        sid
                                        "r1"
                                        {:request "busy"
                                         :engine-opts {:settings-snapshot {"k" "v"}}}
                                        false))
            (expect (= {:parked 1 :forced 1 :running 0}
                       (state/drain! {:timeout-ms 0 :grace-ms 2000})))
            (expect (= :gateway-drain (cancellation/cancel-reason token)))
            (expect (nil? (:open-step (#'state/session-entry sid))))
            (expect (zero? (long (state/running-turn-count))))
            (expect (false? (#'state/claim-turn-terminal! sid "r1" token)))
            (let [[row] (:turns (persistance/db-list-pending-turns store))]
              (expect (= ["r1" "parked" false 0]
                         [(:turn-id row) (:kind row) (get-in row [:payload :clean?])
                          (get-in row [:payload :resumes])]))
              (expect (= {} (get-in row [:payload :launch :engine-opts]))))
            (let [tid (get-in (state/submit-turn! other {:request "later"}) [:turn "turn_id"])]
              (expect (= "queued" (get-in (#'state/session-entry other) [:turns tid :status])))
              (expect (nil? (:current-turn (#'state/session-entry other)))))
            (forget-session! sid)
            (forget-session! other)))
        (finally (reset! @#'state/drain-state nil) (sqlite/db-close! store)))))
  (it
    "resumes a parked turn when the next gateway starts"
    (let [store
          (sqlite/db-open! :memory)

          launched
          (atom [])]

      (try (let [sid
                 (str (h/store-session! store {:channel :api}))

                 tid
                 (str (persistance/db-store-session-turn! store
                                                          {:parent-session-id sid
                                                           :user-request "busy"}))]

             (parked-row store sid tid {:resumes 0})
             (expect
               (= 0 (lp/db-sweep-orphaned-running-turns! store (#'state/parked-turn-ids store))))
             (with-redefs [lp/db-info
                           (constantly store)

                           lp/by-id
                           (constantly {:id sid})]

               (with-redefs-fn {#'state/launch-turn-worker! (fn [& args]
                                                              (swap! launched conj (vec args)))}
                 #(expect (= {:resumed 1 :queued 0 :sessions 0} (state/restore-pending-turns!))))
               (let [[[launch-sid launch-tid request opts]] @launched]
                 (expect (= [sid tid "busy"] [launch-sid launch-tid request]))
                 (expect (= {:turn-id tid :clean? true} (get-in opts [:engine-opts :resume]))))
               (expect (= tid (:current-turn (#'state/session-entry sid))))
               (let [[row] (:turns (persistance/db-list-pending-turns store))]
                 (expect (= [false 1]
                            [(get-in row [:payload :clean?]) (get-in row [:payload :resumes])])))
               (forget-session! sid)))
           (finally (sqlite/db-close! store)))))
   (it "receives a Council ping that arrived before a gateway restart"
       (let [store (sqlite/db-open! :memory)
             sid (str (h/store-session! store {:channel :api}))
             from (str (h/store-session! store {:channel :api}))
             gid (str (:id (persistance/db-create-project! store {:name "Council restart"})))
             tid (str (persistance/db-store-session-turn! store {:parent-session-id sid
                                                                :user-request "busy"}))]
         (try
           (doseq [id [sid from]]
             (persistance/db-set-session-project! store id gid))
           (with-redefs [lp/db-info (constantly store)
                         lp/by-id (constantly {:id sid})
                         council/enabled? (constantly true)]
             (#'state/update-session! sid (constantly (running-entry sid (cancellation/cancellation-token))))
             (let [before (get (state/council-runtime store sid) sid)
                   published (council/publish! store
                                               #(state/council-runtime store nil)
                                               {:session-id from :activation-id "sender" :self-wake? true :source "host"}
                                               {:content "New facts" :ping [sid]})]
               (expect (seq (persistance/db-council-pending store sid (:activation-id before) gid 0 20)))
               (#'state/store-resume-row! sid tid {:request "busy" :engine-opts {}} false false)
               (forget-session! sid)
               (with-redefs-fn {#'state/launch-turn-worker! (fn [& _] nil)}
                 #(expect (= 1 (:resumed (state/restore-pending-turns!)))))
               (let [{:keys [activation-id input-state]} (get (state/council-runtime store sid) sid)
                     batch (council/prepare-input! store sid activation-id gid input-state [tid 0] 8192)]
                 (expect (= [(:entry_id published)] (mapv :entry_id (:entries batch)))))))
           (finally (forget-session! sid) (sqlite/db-close! store)))))
   (it "omits an out-of-bounds parked key from the start but keeps its exact stored value"
       (let [store (sqlite/db-open! :memory)
             sid (str (h/store-session! store {:channel :api}))
             tid (str (persistance/db-store-session-turn! store {:parent-session-id sid
                                                                :user-request "busy"}))
             old-key (apply str (repeat 1025 "x"))
             events (atom [])]
         (try
           (parked-row store sid tid {:turn {:request "busy" :idempotency_key old-key}})
           (with-redefs-fn {#'lp/db-info (constantly store)
                            #'lp/by-id (constantly {:id sid})
                            #'state/start-turn-stall-watchdog! (constantly nil)
                            #'state/run-turn! (constantly nil)
                            #'journal/publish! (constantly nil)
                            #'journal/sync-watching! (constantly nil)
                            #'state/team-subscribed! (constantly nil)}
             (fn []
               (state/subscribe-live! sid "restore-start" #(swap! events conj %))
               (expect (= 1 (:resumed (state/restore-pending-turns!))))
               (let [frame (first (filter #(= "turn.started" (get % "type")) @events))
                     payload (dissoc frame "schema" "seq" "ts" "session_id" "type")
                     entry (#'state/session-entry sid)]
                 (expect (= [tid true "busy"] (mapv payload ["turn_id" "resumed" "request"])))
                 (expect (contract/valid-json? "gateway" "turn_started_payload" payload))
                 (expect (not (contains? payload "idempotency_key")))
                 (expect (= old-key (get-in entry [:turns tid :idempotency_key])))
                 (expect (= tid (get-in entry [:idempotency old-key]))))))
           (finally (forget-session! sid) (sqlite/db-close! store)))))
  (it "interrupts a parked turn when a newer turn of its session ran"
      ;; Session 33ee41e0: a gateway resumed turn 3 after turns 4-7 ran. The later
      ;; fold ledger hid each new step, and the turn looped 1194 times.
      (let [store
            (sqlite/db-open! :memory)

            launched
            (atom [])]

        (try (let [sid
                   (str (h/store-session! store {:channel :api}))

                   tid
                   (str (persistance/db-store-session-turn! store
                                                            {:parent-session-id sid
                                                             :user-request "busy"}))]

               (persistance/db-store-session-turn! store {:parent-session-id sid :user-request "later"})
               (parked-row store sid tid {:resumes 0})
               (with-redefs [lp/db-info
                             (constantly store)

                             lp/by-id
                             (constantly {:id sid})]

                 (with-redefs-fn {#'state/launch-turn-worker! (fn [& args]
                                                                (swap! launched conj (vec args)))}
                   #(expect (= {:resumed 0 :queued 0 :sessions 0} (state/restore-pending-turns!))))
                 (expect (empty? @launched))
                 (expect (empty? (:turns (persistance/db-list-pending-turns store))))
                 (expect (= :interrupted (:status (persistance/db-read-session-turn store sid tid))))
                 (forget-session! sid)))
             (finally (sqlite/db-close! store)))))
  (it "interrupts a parked turn after a newer turn that held the session ends"
      ;; A gateway takes requests before it restores parked turns. A user turn held the
      ;; session before it stored its row, the restore saw no newer turn, and the parked
      ;; turn stayed running until the next restart (#514).
      (let [store
            (sqlite/db-open! :memory)

            launched
            (atom [])]

        (try (let [sid
                   (str (h/store-session! store {:channel :api}))

                   tid
                   (str (persistance/db-store-session-turn! store
                                                            {:parent-session-id sid
                                                             :user-request "busy"}))]

               (parked-row store sid tid {:resumes 0})
               (with-redefs [lp/db-info
                             (constantly store)

                             lp/by-id
                             (constantly {:id sid})]

                 (hold-session! sid "live")
                 (with-redefs-fn {#'state/launch-turn-worker! (fn [& args]
                                                                (swap! launched conj (vec args)))}
                   (fn []
                     (expect (= {:resumed 0 :queued 0 :sessions 0} (state/restore-pending-turns!)))
                     (expect (= 1 (count (:turns (persistance/db-list-pending-turns store)))))
                     ;; The user turn stores its row, runs and ends.
                     (persistance/db-store-session-turn! store
                                                         {:parent-session-id sid
                                                          :user-request "later"})
                     (#'state/archive-terminal-turn! sid "live" {:status "completed"})
                     (expect (util/poll (util/deadline-ms 5)
                                        20
                                        ;; The restore marks the turn, then drops its pending row.
                                        #(when (and (= :interrupted
                                                       (:status (persistance/db-read-session-turn
                                                                  store
                                                                  sid
                                                                  tid)))
                                                    (empty? (:turns (persistance/db-list-pending-turns
                                                                      store))))
                                           (reduced true))))))
                 (expect (empty? @launched))
                 (expect (empty? (:turns (persistance/db-list-pending-turns store))))
                 (forget-session! sid)))
             (finally (sqlite/db-close! store)))))
  (it "resumes a parked turn when the turn that held the session ends without a row"
      (let [store
            (sqlite/db-open! :memory)

            launched
            (promise)]

        (try (let [sid
                   (str (h/store-session! store {:channel :api}))

                   tid
                   (str (persistance/db-store-session-turn! store
                                                            {:parent-session-id sid
                                                             :user-request "busy"}))]

               (parked-row store sid tid {:resumes 0})
               (with-redefs [lp/db-info
                             (constantly store)

                             lp/by-id
                             (constantly {:id sid})]

                 (hold-session! sid "live")
                 (with-redefs-fn {#'state/launch-turn-worker! (fn [& args]
                                                                (deliver launched (vec (take 2 args))))}
                   (fn []
                     (expect (= {:resumed 0 :queued 0 :sessions 0} (state/restore-pending-turns!)))
                     ;; The user turn fails before it stores its row.
                     (#'state/archive-terminal-turn! sid "live" {:status "failed"})
                     (expect (= [sid tid] (deref launched 5000 nil)))))
                 (expect (= :running (:status (persistance/db-read-session-turn store sid tid))))
                 (forget-session! sid)))
             (finally (sqlite/db-close! store)))))
  (it "interrupts a parked turn when a newer turn ends before the restore claims the session"
      (let [store
            (sqlite/db-open! :memory)

            launched
            (atom [])

            reads
            (atom 0)

            list-meta
            persistance/db-list-session-turns-meta]

        (try (let [sid
                   (str (h/store-session! store {:channel :api}))

                   tid
                   (str (persistance/db-store-session-turn! store
                                                            {:parent-session-id sid
                                                             :user-request "busy"}))

                   later
                   (str (persistance/db-store-session-turn! store
                                                            {:parent-session-id sid
                                                             :user-request "later"}))]

               (parked-row store sid tid {:resumes 0})
               (with-redefs [lp/db-info
                             (constantly store)

                             lp/by-id
                             (constantly {:id sid})

                             ;; The first check runs before the newer turn stores its row.
                             persistance/db-list-session-turns-meta
                             (fn [& args]
                               (cond->> (apply list-meta args)
                                 (= 1 (swap! reads inc))
                                 (remove #(= later (str (:id %))))))]

                 ;; A request queued while the restore held the session.
                 (#'state/update-session! sid
                                          #(-> (or % (#'state/fresh-entry sid))
                                               (assoc-in [:turns "q"]
                                                         {:turn_id "q"
                                                          :session_id sid
                                                          :status "queued"
                                                          :request "next"})
                                               (update :turn-order (fnil conj []) "q")))
                 (with-redefs-fn {#'state/launch-turn-worker! (fn [& args]
                                                                (swap! launched conj (vec args)))}
                   #(expect (= 0 (:resumed (state/restore-pending-turns!)))))
                 (expect (= [[sid "q"]] (mapv #(vec (take 2 %)) @launched)))
                 (expect (= "q" (:current-turn (#'state/session-entry sid))))
                 (expect (= ["q"] (mapv :turn-id (:turns (persistance/db-list-pending-turns store)))))
                 (expect (= :interrupted (:status (persistance/db-read-session-turn store sid tid))))
                 (forget-session! sid)))
             (finally (sqlite/db-close! store)))))
  (it "resumes the parked turn of a live gateway when that gateway exits"
      ;; A stop answers before the old JVM exits, so the next gateway started while
      ;; the old one still owned its parked rows, and no gateway resumed them.
      (let [store
            (sqlite/db-open! :memory)

            launched
            (promise)

            child
            (.start (ProcessBuilder. ^java.util.List ["sleep" "30"]))

            owner
            {:owner_pid (.pid child)
             :owner_started_at (some-> (.orElse (.startInstant (.info child)) nil)
                                       .toEpochMilli)}]

        (try (let [sid
                   (str (h/store-session! store {:channel :api}))

                   tid
                   (str (persistance/db-store-session-turn! store
                                                            {:parent-session-id sid
                                                             :user-request "busy"}))]

               (persistance/db-store-parked-turn!
                 store
                 sid
                 {:turn-id tid
                  :payload {:turn {:request "busy" :idempotency_key "k"}
                            :launch {:request "busy" :engine-opts {}}
                            :clean? true}}
                 owner)
               (with-redefs [lp/db-info
                             (constantly store)

                             lp/by-id
                             (constantly {:id sid})]

                 (with-redefs-fn {#'state/launch-turn-worker! (fn [& args]
                                                                (deliver launched (vec (take 2 args))))}
                   (fn []
                     (expect (= {:resumed 0 :queued 0 :sessions 0} (state/restore-pending-turns!)))
                     (expect (not (realized? launched)))
                     (.waitFor (.destroyForcibly child))
                     (expect (= [sid tid] (deref launched 5000 :not-resumed)))))
                 (forget-session! sid)))
             (finally (.destroyForcibly child) (sqlite/db-close! store)))))
  (it "keeps the journal of a parked turn unreaped until the turn resumes"
      ;; A client that subscribed before `restore-pending-turns!` resumed the turn
      ;; hydrated the journal of the stopped gateway and reaped the turn as interrupted.
      ;; Clients ended the turn, then its resumed turn.started painted the request again.
      (let [store
            (sqlite/db-open! :memory)

            tmp
            (java.nio.file.Files/createTempDirectory
              "parked-hydrate"
              (make-array java.nio.file.attribute.FileAttribute 0))

            reg
            @#'state/registry]

        (try
          (let [sid
                (str (h/store-session! store {:channel :api}))

                tid
                (str (persistance/db-store-session-turn! store
                                                         {:parent-session-id sid
                                                          :user-request "busy"}))]

            (parked-row store sid tid {:resumes 0})
            (with-redefs [lp/db-info
                          (constantly store)

                          journal/events-dir
                          (fn []
                            tmp)]

              (spit (#'journal/session-file sid)
                    (str (wire/json-str {:_producer "stopped-gateway"
                                         :_pid 2147483646
                                         :_store true
                                         :schema 1
                                         :seq 5
                                         :type "turn.started"
                                         :turn_id tid
                                         :session_id sid
                                         :request "busy"})
                         "\n"))
              (state/subscribe! sid
                                "sub-1"
                                (fn [_])
                                0)
              (expect (= [] (mapv #(get % "type") (:events (get @reg sid)))))
              (forget-session! sid)))
          (finally (sqlite/db-close! store)))))
  (it "keeps a resume row while a fresh turn runs, so a crash does not lose the turn"
      ;; `kill -9` of the gateway during a fresh turn left no row, and the next
      ;; gateway marked the turn interrupted instead of continuing it.
      (let [store
            (sqlite/db-open! :memory)

            token
            (cancellation/cancellation-token)

            during
            (atom nil)]

        (try (let [sid (str (h/store-session! store {:channel :api}))]
               (with-redefs [lp/db-info (constantly store)
                             lp/by-id (constantly {:id sid})
                             lp/send! (fn [_ _ _]
                                        (reset! during (mapv (juxt :turn-id
                                                                   #(get-in % [:payload :clean?])
                                                                   #(get-in % [:payload :resumes]))
                                                             (:turns
                                                               (persistance/db-list-pending-turns
                                                                 store))))
                                        {:status :ok :answer nil})]

                 (#'state/update-session! sid (constantly (running-entry sid token)))
                 (#'state/run-turn! sid "r1" "busy" {:cancel-token token :engine-opts {}})
                 (expect (= [["r1" false 0]] @during))
                 (expect (empty? (:turns (persistance/db-list-pending-turns store))))
                 (forget-session! sid)))
             (finally (sqlite/db-close! store)))))
  (it
    "hydrates a session whose turn a live process runs"
    (let [store
          (sqlite/db-open! :memory)

          tmp
          (java.nio.file.Files/createTempDirectory "live-hydrate"
                                                   (make-array java.nio.file.attribute.FileAttribute
                                                               0))

          parent
          (.get (.parent (java.lang.ProcessHandle/current)))

          reg
          @#'state/registry]

      (try
        (let [sid
              (str (h/store-session! store {:channel :api}))

              tid
              (str (persistance/db-store-session-turn! store
                                                       {:parent-session-id sid
                                                        :user-request "busy"}))]

          (persistance/db-store-parked-turn!
            store
            sid
            {:turn-id tid
             :payload {:turn {:request "busy"} :launch {:request "busy"} :clean? false :resumes 0}}
            {:owner_pid (.pid parent)
             :owner_started_at (some-> (.orElse (.startInstant (.info parent)) nil)
                                       .toEpochMilli)})
          (with-redefs [lp/db-info
                        (constantly store)

                        journal/events-dir
                        (fn []
                          tmp)]

            (spit (#'journal/session-file sid)
                  (str (wire/json-str {:_producer "sibling"
                                       :_pid (.pid parent)
                                       :_store true
                                       :schema 1
                                       :seq 5
                                       :type "turn.started"
                                       :turn_id tid
                                       :session_id sid
                                       :request "busy"})
                       "\n"))
            (state/subscribe! sid
                              "sub-1"
                              (fn [_])
                              0)
            (expect (= ["turn.started"] (mapv #(get % "type") (:events (get @reg sid)))))
            (forget-session! sid)))
        (finally (sqlite/db-close! store)))))
  (it "lands no terminal for a turn that the engine parks"
      (let [store
            (sqlite/db-open! :memory)

            token
            (cancellation/cancellation-token)

            hooks
            (atom nil)]

        (try (let [sid (str (h/store-session! store {:channel :api}))]
               (with-redefs [state/registry (atom {})
                             lp/db-info (constantly store)
                             lp/by-id (constantly {:id sid})
                             lp/send! (fn [_ _ opts]
                                        (reset! hooks (:hooks opts))
                                        {:status :parked :park-clean? true})]

                 (#'state/update-session! sid (constantly (running-entry sid token)))
                 (#'state/run-turn! sid "r1" "busy" {:cancel-token token :engine-opts {}})
                 (expect (fn? (:park-requested? @hooks)))
                 (expect (= "running" (get-in (#'state/session-entry sid) [:turns "r1" :status])))
                 (expect (= "r1" (:current-turn (#'state/session-entry sid))))
                 (expect (zero? (long (state/running-turn-count))))
                 (let [[row] (:turns (persistance/db-list-pending-turns store))]
                   (expect (= ["r1" true true] [(:turn-id row)
                                                    (get-in row [:payload :clean?])
                                                    (get-in row [:payload :publisher-parked?])])))
                 (forget-session! sid)))
             (finally (sqlite/db-close! store)))))
  (it "resumes a drained turn any number of times inside the time limit"
      (let [hour (* 60 60 1000)]
        (expect (= [1 1] (restore-count {:resumes 40 :crashes 0} (- (util/now-ms) hour))))
        (expect (= [0 0] (restore-count {:resumes 2 :crashes 0} (- (util/now-ms) (* 9 hour)))))
        (binding [toggles/*overrides* {"turn_resume_limit" "no limit"}]
          (expect (= [1 1] (restore-count {:resumes 2 :crashes 0} (- (util/now-ms) (* 9 hour))))))))
  (it "interrupts a turn that stopped three gateways without a park"
      (let [store
            (sqlite/db-open! :memory)

            launched
            (atom [])]

        (try (let [sid
                   (str (h/store-session! store {:channel :api}))

                   tid
                   (str (persistance/db-store-session-turn! store
                                                            {:parent-session-id sid
                                                             :user-request "busy"}))]

               (parked-row store sid tid {:resumes 3 :crashes 3})
               (expect
                 (= 1 (lp/db-sweep-orphaned-running-turns! store (#'state/parked-turn-ids store))))
               (with-redefs [lp/db-info
                             (constantly store)

                             lp/by-id
                             (constantly {:id sid})]

                 (with-redefs-fn {#'state/launch-turn-worker! (fn [& args]
                                                                (swap! launched conj (vec args)))}
                   #(expect (= {:resumed 0 :queued 0 :sessions 0} (state/restore-pending-turns!))))
                 (expect (empty? @launched))
                 (expect (empty? (:turns (persistance/db-list-pending-turns store))))
                 (forget-session! sid)))
             (finally (sqlite/db-close! store))))))

;; A subagent question that only the person can decide: a leader whose latest turn ended suspended
;; asks the person, so the open question of its child keeps waiting.
(defdescribe agent-awaits-person-test
             (it "is true only when the latest turn of the parent ended suspended"
                 (doseq [[order expected] [[["a" "b"] true] [["b" "a"] false] [[] false]]]
                   (with-redefs-fn {#'state/registry (atom {"lead" {:turn-order order
                                                                    :turns
                                                                    {"a" {:status "completed"}
                                                                     "b" {:status "suspended"}}}})}
                     #(expect (= expected ((:awaits-person? state/agent-runtime) "lead")) order)))
                 (with-redefs-fn {#'state/registry (atom {})}
                   #(expect (false? ((:awaits-person? state/agent-runtime) "unknown"))))))

(defdescribe
  transcript-attachment-bytes-test
  ;; Session 475b983a-62be-400c-aaf7-ff7bb4822c88: one 32 MiB recording made each
  ;; `GET …/transcript` a 44.8 MB response, six times in eight minutes.
  (it
    "keeps the bytes of a large user attachment out of transcript rows"
    (let [store
          (sqlite/db-open! :memory)

          payload
          (fn [size]
            (.encodeToString (java.util.Base64/getEncoder) (byte-array (int size))))

          attachments-of
          (fn [turn]
            (mapv #(select-keys % ["filename" "size" "base64"]) (get turn "attachments")))

          lazy
          [{"filename" "small.txt" "size" 8 "base64" (payload 8)} {"filename" "large.txt" "size" 9}]

          full
          (assoc-in lazy [1 "base64"] (payload 9))]

      (try (let [sid
                 (str (h/store-session! store {:channel :api}))

                 tid
                 (str (persistance/db-store-session-turn!
                        store
                        {:parent-session-id sid
                         :user-request "listen"
                         :attachments
                         [{:media-type "text/plain" :base64 (payload 8) :filename "small.txt"}
                          {:media-type "text/plain" :base64 (payload 9) :filename "large.txt"}]}))]

             (with-redefs-fn {#'lp/db-info (constantly store)
                              #'state/TRANSCRIPT_INLINE_ATTACHMENT_BYTES 8}
               (fn []
                 (expect (= lazy (attachments-of (first (state/transcript sid)))))
                 (expect (= lazy
                            (attachments-of (first (:turns (state/transcript-page sid
                                                                                  {:limit 5}))))))
                 (let [page (state/transcript-page sid {:limit 5 :descriptors-only? true})
                       body {"turns" (:turns page) "total" (:total page)
                             "offset" (:offset page) "has_more" (:has-more page)}]
                   (expect (contract/valid-json? "gateway" "transcript" body))
                   (expect (= (mapv #(dissoc % "base64") lazy)
                              (attachments-of (first (:turns page))))))
                 (expect (= lazy (attachments-of (first (state/list-turns sid)))))
                 ;; The turn attachments route is where a client reads those bytes.
                 (expect (= full
                            (mapv #(select-keys % ["filename" "size" "base64"])
                                  (state/turn-attachments sid tid))))
                 ;; A standalone export has no gateway to ask, so it keeps each payload.
                 (expect (= full
                            (attachments-of (first (:turns (state/transcript-page
                                                             sid
                                                             {:full-attachments? true})))))))))
           (finally (sqlite/db-close! store))))))

(defdescribe
  turn-started-attachment-bytes-test
  ;; One 28.7 MB recording made `turn.started` a 38 MB frame: the journal stored it,
  ;; and each event subscriber got `event.elided` in its place.
  (it
    "announces a turn with attachment descriptors and no bytes"
    (let [events
          (atom [])

          attachments
          [{:filename "memo.m4a" :media-type "audio/mp4" :kind "file" :size 3 :base64 "QUJD"}]]

      (with-redefs-fn {#'state/turn-record (constantly nil)
                       #'state/start-turn-stall-watchdog! (fn [& _] nil)
                       #'state/fail-orphaned-turn! (fn [& _] nil)
                       #'state/append-event! (fn [_ type payload & _]
                                               (swap! events conj [type payload])
                                               (throw (ex-info "stop the launch" {})))}
        (fn []
          (#'state/launch-turn-worker! "s1"
                                       "t1"
                                       "listen"
                                       {:attachments attachments :cancel-token nil})
          (expect (= [["turn.started"
                       [{:filename "memo.m4a" :media-type "audio/mp4" :kind "file" :size 3}]]]
                     (mapv (fn [[type payload]] [type (:attachments payload)]) @events))))))))
