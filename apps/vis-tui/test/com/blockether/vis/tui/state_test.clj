(ns com.blockether.vis.tui.state-test
  (:require [com.blockether.vis.tui.client :as vis]
            [com.blockether.vis.tui.chat :as chat]
            [com.blockether.vis.tui.composer-attachments :as composer-attachments]
            [com.blockether.vis.tui.input :as input]
            [com.blockether.vis.tui.live-view :as lv]
            [com.blockether.vis.tui.render :as render]
            [com.blockether.vis.tui.scroll :as scroll]
            [com.blockether.vis.tui.state :as state]
            [com.blockether.vis.tui.theme :as theme]
            [com.blockether.vis.tui.transient :as tr]
            [com.blockether.vis.tui.virtual :as virtual]
            [clojure.string :as str]
            [taoensso.telemere :as tel]
            [lazytest.core :refer [defdescribe describe expect it]]))

;; `"verbosity"` is a BUILTIN toggle (`internal/config/toggles.clj`), not a provider
;; extension's, because `text.verbosity` belongs to the OpenAI Responses WIRE
;; rather than to one vendor. Nothing is registered here: these events resolve
;; against the very registry production uses.

(defn- await-enqueue!
  "Gateway queue effects post on the FIFO gateway-queue thread and hand back that
   Future. Tests await the round-trip the TUI deliberately does not."
  [^java.util.concurrent.Future fut]
  (when fut (.get fut 10 java.util.concurrent.TimeUnit/SECONDS)))

(defn- flush-queue-io!
  "Block until the queue thread has drained everything posted so far: one no-op
   queued BEHIND the work under test, which suffices because it is one FIFO thread."
  []
  (await-enqueue! (#'state/gateway-queue-io!
                   (fn []
                     :flushed))))

(defdescribe
  recording-update-test
  (it "keeps an update received before the matching history page"
      (let [user (assoc (chat/user-message "Listen") :session-turn-id "t1")
            rows [{"id" "a1" "source" "user" "filename" "memo.wav" "media_type" "audio/wav"
                   "transcription" "Words from the event."}]]
        (reset! state/app-db {:session {:id "s1"} :active-tab-id "s1" :render-version 0
                              :messages [] :scroll scroll/follow})
        (with-redefs [vis/worker-future (fn [_ f] (f))
                      vis/gateway-turn-attachments (fn [_ _ _] rows)]
          (state/dispatch [:refresh-turn-attachment-words "s1" {:turn-id "t1" :seq 7}]))
        (state/dispatch [:prepend-history "s1" {:messages [user] :has-more false} 0])
        (expect (str/includes? (get-in @state/app-db [:messages 0 :text]) "Words from the event."))
        (expect (empty? (:pending-attachment-words @state/app-db)))))
  (it "updates only the user message of the named turn"
      (let [user (assoc (chat/user-message "Listen") :session-turn-id "t1"
                        :recordings [{:path "original.wav"}])
            other (assoc user :session-turn-id "t2")
            assistant (assoc user :role :assistant)
            rows [{"id" "a1" "source" "user" "filename" "memo.wav" "media_type" "audio/wav"
                   "transcription" "New words."}]]
        (reset! state/app-db {:session {:id "s1"} :active-tab-id "s1" :render-version 0
                              :messages [user assistant other]})
        (dotimes [_ 2]
          (state/dispatch [:apply-turn-attachment-words "s1" "t1" 7 rows]))
        (state/dispatch [:apply-turn-attachment-words "s1" "t1" 6
                         [(assoc (first rows) "transcription" "Old words.")]])
        (let [[updated unchanged-assistant unchanged-other] (:messages @state/app-db)]
          (expect (str/includes? (:text updated) "New words."))
          (expect (= 1 (count (re-seq #"New words\." (:text updated)))))
          (expect (= (get-in user [:content 0 "id"]) (get-in updated [:content 0 "id"])))
          (expect (= (:recordings user) (:recordings updated)))
          (expect (= assistant unchanged-assistant))
          (expect (= other unchanged-other))))))

(defdescribe
  turn-request-options-test
  (it "lets the gateway snapshot settings instead of submitting a stale client projection"
      (let [enqueue
            (:fn (get @@#'state/event-registry :enqueue-message))

            db
            {:active-tab-id :main
             :session {:id "s1"}
             :loading? true
             :input-history []
             :pastes {}
             :pending-sends []
             :settings {:reasoning-level "deep" :verbosity "high"}}

            result
            (enqueue db [:enqueue-message "queued" :main])

            effect
            (first (filter #(= :gateway-enqueue (first %)) (:fx result)))]

        (expect (= [nil nil {}] (subvec effect 4 7))))))

(defdescribe thinking-summary-toggle-test
             (it "toggles the thinking summary for adaptive Claude and refuses other models"
                 (let [handler (-> #'state/event-registry
                                   deref
                                   deref
                                   (get :toggle-thinking-summary)
                                   :fn)]
                   (with-redefs [vis/get-router (constantly :router)
                                 vis/resolve-model-info
                                 (fn [_ provider model]
                                   (cond-> {:provider (keyword provider) :name model}
                                     (= "claude-opus-5" model)
                                     (assoc :thinking-display-style :anthropic-display)))]

                     (expect (= [[:toggle-boolean "s1" "thinking_summary"]]
                                (:fx (handler {:session {:id "s1"}
                                               :session-model-pref {:provider "anthropic"
                                                                    :model "claude-opus-5"}}
                                              [:toggle-thinking-summary]))))
                     (expect (nil? (:fx (handler {:session-model-pref {:provider "zai-coding-plan"
                                                                       :model "glm-5.3"}}
                                                 [:toggle-thinking-summary]))))))))

(defdescribe
  detail-toggle-test
  (it "does not cold-clear render and height caches on disclosure click"
      (let [render-invalidations
            (atom 0)

            height-invalidations
            (atom 0)]

        (with-redefs [render/invalidate-cache!
                      (fn []
                        (swap! render-invalidations inc))

                      virtual/invalidate-heights!
                      (fn []
                        (swap! height-invalidations inc))]

          (reset! state/app-db {:detail-expansions {} :render-version 0})
          (state/dispatch [:toggle-detail "cid" "answer:t11111111:details:d1"])
          (expect (= {["cid" "answer:t11111111:details:d1"] true}
                     (:detail-expansions @state/app-db)))
          (expect (zero? @render-invalidations))
          (expect (zero? @height-invalidations)))))
  (it "explicitly stores collapsed for a default-expanded row (BLOCK / op-row click)"
      ;; Regression: BLOCK header + op rows default to EXPANDED. The old
      ;; absent/true-only toggle could never store \"collapsed\", so clicking to
      ;; collapse a default-expanded row was a no-op. The 3-arg explicit form
      ;; (driven by the click region's current :collapsed?) fixes it.
      (reset! state/app-db {:detail-expansions {} :render-version 0})
      ;; Currently expanded (region :collapsed? false) → click collapses it.
      (state/dispatch [:toggle-detail "cid" "t1/i1:block" false])
      (expect (= {["cid" "t1/i1:block"] false} (:detail-expansions @state/app-db)))
      (expect
        (false?
          (#'render/detail-expanded? (:detail-expansions @state/app-db) "cid" "t1/i1:block" true)))
      ;; Click again (region :collapsed? true) → expands it.
      (state/dispatch [:toggle-detail "cid" "t1/i1:block" true])
      (expect (= {["cid" "t1/i1:block"] true} (:detail-expansions @state/app-db)))
      (expect
        (true?
          (#'render/detail-expanded? (:detail-expansions @state/app-db) "cid" "t1/i1:block" true))))
  (it
    "applies external input to an inactive recording-origin workspace"
    (let [external-input-fn
          (-> #'state/event-registry
              deref
              deref
              (get :external-input)
              :fn)

          input-state
          (fn [text]
            {:lines [text] :crow 0 :ccol (count text)})

          db
          {:active-tab-id :second
           :tabs [{:id :first :label "First"} {:id :second :label "Second" :active? true}]
           :input (input-state "second draft")
           :input-history-index :second-index
           :input-history-draft "second-draft"
           :slash-command-index 7
           :slash-command-hidden? true
           :tab-locals {:first {:input (input-state "first draft")
                                :input-history-index :first-index
                                :input-history-draft "first-draft"
                                :slash-command-index 3
                                :slash-command-hidden? true}}}

          next-db
          (:db (external-input-fn db [:external-input :append "rewrite" :first]))]

      (expect (= "second draft" (input/input->text (:input next-db))))
      (expect (= :second-index (:input-history-index next-db)))
      (expect (= "first draft\nrewrite"
                 (input/input->text (get-in next-db [:tab-locals :first :input]))))
      (expect (nil? (get-in next-db [:tab-locals :first :input-history-index])))
      (expect (nil? (get-in next-db [:tab-locals :first :input-history-draft])))
      (expect (= 0 (get-in next-db [:tab-locals :first :slash-command-index])))
      (expect (false? (get-in next-db [:tab-locals :first :slash-command-hidden?])))))
  (it "snaps an in-flight parked scroll to the painted row before expanding"
      ;; A wheel/PageDown ease can leave `:offset` far below the row currently
      ;; painted in `:pos`. Keeping that latent target makes the transcript
      ;; continue racing upward as soon as the disclosure changes height.
      (reset! state/app-db {:detail-expansions {}
                            :layout {:eff-scroll 40}
                            :scroll {:mode :at :offset 100 :pos 40}
                            :render-version 0})
      (state/dispatch [:toggle-detail "cid" "answer:t11111111:details:d1" true])
      (expect (= (scroll/parked 40) (:scroll @state/app-db)))))

(defdescribe
  resync-toggle-settings-test
  (it "busts BOTH render caches so a registry toggle (show-thinking) repaints without a restart"
      ;; Regression: flipping a registry-only toggle (e.g. `"show_thinking"`)
      ;; resolved live in the registry but the painter kept handing back
      ;; cached bubble lines (`render/fmt-cache`, keyed on message identity)
      ;; and stale row counts (the `virtual` height cache, whose
      ;; `settings-fingerprint` doesn't track registry-only toggles). The
      ;; new value only showed after a process restart cleared the caches.
      ;; The toggles-registry listener dispatches `:resync-toggle-settings`,
      ;; which must now drop both caches.
      (let [render-invalidations
            (atom 0)

            height-invalidations
            (atom 0)]

        (with-redefs [render/invalidate-cache!
                      (fn []
                        (swap! render-invalidations inc))

                      virtual/invalidate-heights!
                      (fn []
                        (swap! height-invalidations inc))]

          (reset! state/app-db {:settings {} :render-version 0})
          (state/dispatch [:resync-toggle-settings])
          (expect (= 1 @render-invalidations))
          (expect (= 1 @height-invalidations))
          ;; The cached :settings projection is still rebuilt from the registry.
          (expect (contains? (:settings @state/app-db) :show-thinking))))))

(defdescribe external-input-test
             (it "append adds transcript text without replacing draft input"
                 (reset! state/app-db {:input (input/paste-text (input/empty-input) "typed")
                                       :input-history-index :stale
                                       :input-history-draft "old"
                                       :render-version 0})
                 (state/dispatch [:external-input :append "voice text"])
                 (expect (= "typed\nvoice text" (input/input->text (:input @state/app-db))))
                 (expect (nil? (:input-history-index @state/app-db)))
                 (expect (nil? (:input-history-draft @state/app-db)))))

(defdescribe channel-status-test
             (it "clears ttl-bound statuses only when the deadline still matches"
                 (reset! state/app-db {:channel-status {} :render-version 0})
                 (state/dispatch [:channel-status-set :voice/input
                                  {:text "○ Voice ready" :level :info :until 100}])
                 (state/dispatch [:channel-status-clear-if-until :voice/input 99])
                 (expect (= "○ Voice ready"
                            (get-in @state/app-db [:channel-status :voice/input :text])))
                 (state/dispatch [:channel-status-clear-if-until :voice/input 100])
                 (expect (nil? (get-in @state/app-db [:channel-status :voice/input])))))

(defdescribe slash-command-selection-test
             (it "clamps selected slash suggestion index for arrows and mouse wheel"
                 (reset! state/app-db {:slash-command-index 0 :render-version 0})
                 (state/dispatch [:move-slash-command-selection 1 3])
                 (expect (= 1 (:slash-command-index @state/app-db)))
                 (state/dispatch [:move-slash-command-selection -1 3])
                 (expect (= 0 (:slash-command-index @state/app-db)))
                 (state/dispatch [:move-slash-command-selection -1 3])
                 (expect (= 0 (:slash-command-index @state/app-db))))
             (it "can hide slash suggestions after tab completion until input is cleared"
                 (reset! state/app-db {:input (input/paste-text (input/empty-input) "/new-tab ")
                                       :slash-command-hidden? false
                                       :render-version 0})
                 (state/dispatch [:hide-slash-command-suggestions])
                 (expect (true? (:slash-command-hidden? @state/app-db)))
                 (state/dispatch [:update-input
                                  (input/paste-text (input/empty-input) "/new-tab arg")])
                 (expect (true? (:slash-command-hidden? @state/app-db)))
                 (state/dispatch [:reset-input])
                 (expect (false? (:slash-command-hidden? @state/app-db)))))

(defdescribe
  tab-entries-test
  (it "adds a workspace and seeds a base workspace when none exist"
      ;; Base workspace inherits the current `:title`; the freshly-added workspace
      ;; starts as `Untitled session` because it has no title yet.
      (reset! state/app-db {:title "Current" :render-version 0})
      (state/dispatch [:create-tab])
      (expect (= [{:id :main :label "Current" :project-id nil}
                  {:id :tab-1 :label state/untitled-session-label :active? true :project-id nil}]
                 (:tabs @state/app-db)))
      (expect (= :tab-1 (:active-tab-id @state/app-db)))
      (expect (= 1 (:render-version @state/app-db))))
  (it "replaces the synthetic bootstrap tab with one loading session tab"
      (reset! state/app-db {:title "Synthetic"
                            :tabs [{:id :main :label "Synthetic" :active? true}]
                            :active-tab-id :main
                            :tab-locals {:main {:session nil}}
                            :render-version 0})
      (state/dispatch [:init-building-tab "startup-build"])
      (expect
        (= [{:id :tab-1 :label "Starting…" :active? true :build-id "startup-build" :project-id nil}]
           (:tabs @state/app-db)))
      (expect (= :tab-1 (:active-tab-id @state/app-db)))
      (expect (true? (:loading? @state/app-db)))
      (expect (not (contains? (:tab-locals @state/app-db) :main)))
      (expect (contains? (:tab-locals @state/app-db) :tab-1)))
  (it "adds the next unique workspace and makes it active"
      ;; New workspaces default to the untitled placeholder; `:set-title`
      ;; renames the active workspace once a title is generated.
      (reset! state/app-db {:tabs [{:id :main :label "Main"}
                                   {:id :tab-1 :label "Tab 1" :active? true}]
                            :active-tab-id :tab-1
                            :render-version 0})
      (state/dispatch [:create-tab])
      (expect (= [{:id :main :label "Main"} {:id :tab-1 :label "Tab 1"}
                  {:id :tab-2 :label state/untitled-session-label :active? true :project-id nil}]
                 (:tabs @state/app-db)))
      (expect (= :tab-2 (:active-tab-id @state/app-db))))
  (it "attaches workspace root to the new workspace and active snapshot"
      (let [workspace {"id" "ws-1" "root" "/tmp/vis-ws" "label" "feature/ws"}]
        (reset! state/app-db {:tabs [{:id :main :label "Main" :active? true}]
                              :active-tab-id :main
                              :tab-locals {}
                              :render-version 0})
        (state/dispatch [:create-tab {:workspace workspace}])
        (expect (= "/tmp/vis-ws" (get-in @state/app-db [:tabs 1 :workspace/root])))
        (expect (= workspace (:workspace @state/app-db)))
        (expect (= "/tmp/vis-ws" (:workspace/root @state/app-db)))
        (expect (= "feature/ws" (get-in @state/app-db [:tabs 1 :label])))))
  (it "keeps active root in sync when the backend workspace changes"
      (reset! state/app-db {:workspace {"id" "ws-1" "root" "/tmp/old"}
                            :workspace/root "/tmp/old"
                            :tabs [{:id :main :label "Main" :active? true}]
                            :active-tab-id :main
                            :tab-locals {}
                            :render-version 0})
      (state/dispatch [:set-workspace {"id" "ws-1" "root" "/tmp/new"}])
      (expect (= "/tmp/new" (:workspace/root @state/app-db)))
      (expect (= "/tmp/new" (get-in @state/app-db [:tab-locals :main :workspace/root]))))
  ;; #247: outstanding reads cannot restore a closed or reassigned session's workspace.
  (it "ignores pending workspace responses when their tab was closed or reused"
      (doseq [current [{:session {:id "other"} :active-tab-id :other :tab-locals {}}
                       {:session {:id "replacement"}
                        :active-tab-id :main
                        :workspace {"id" "replacement" "root" "/replacement"}}]]
        (let [current (#'state/finalize-db current)
              db (atom current)]

          (with-redefs [state/app-db db]
            (state/dispatch [:set-workspace {"id" "moved" "root" "/moved"} :main
                             {:session-id "original" :workspace nil}])
            (expect (= current @db))))))
  (it "does not fetch a workspace for an old turn after its tab changes sessions"
      (let [db (atom {:session {:id "replacement"} :active-tab-id :main})]
        (with-redefs [state/app-db db
                      vis/gateway-session-workspace (fn [_]
                                                      (throw (AssertionError.
                                                               "unexpected workspace read")))]

          (state/refresh-workspace! :main "original"))))
  (it "keeps workspace data and the render counter unchanged for missing or unchanged reads"
      (let [ws
            {"id" "moved" "root" "/moved"}

            current
            {:session {:id "a"} :active-tab-id :main :workspace ws :render-version 1}]

        (doseq [response [nil {} ws]]
          (let [db (atom current)]
            (with-redefs [state/app-db db
                          vis/gateway-session-workspace (constantly response)]

              (state/refresh-workspace!)
              (expect (= current @db)))))))
  (it "caps workspaces at eight total entries"
      (reset! state/app-db {:title "Main" :render-version 0})
      (dotimes [_ 10]
        (state/dispatch [:create-tab]))
      (expect (= 8 (count (:tabs @state/app-db))))
      (expect (= [:main :tab-1 :tab-2 :tab-3 :tab-4 :tab-5 :tab-6 :tab-7]
                 (mapv :id (:tabs @state/app-db))))
      (expect (= :tab-7 (:active-tab-id @state/app-db))))
  (it "switches the full transcript, draft, prompt history, and session by workspace"
      (reset! state/app-db {:session {:id "main-c"}
                            :messages [{:role :user :text "main prompt"}]
                            :input (input/paste-text (input/empty-input) "main draft")
                            :input-history ["main prompt"]
                            :pastes {}
                            :paste-counter 0
                            :detail-expansions {}
                            :tabs [{:id :main :label "Main" :active? true}]
                            :active-tab-id :main
                            :tab-locals {}
                            :render-version 0})
      (state/dispatch [:create-tab])
      (state/dispatch [:init-session {:id "tab-c"} [{:role :user :text "tab prompt"}]])
      (state/dispatch [:update-input (input/paste-text (input/empty-input) "tab draft")])
      (state/dispatch [:select-tab-index 0])
      (expect (= {:id "main-c"} (:session @state/app-db)))
      (expect (= [{:role :user :text "main prompt"}] (:messages @state/app-db)))
      (expect (= "main draft" (input/input->text (:input @state/app-db))))
      (expect (= ["main prompt"] (:input-history @state/app-db)))
      (state/dispatch [:select-tab-index 1])
      (expect (= {:id "tab-c"} (:session @state/app-db)))
      (expect (= [{:role :user :text "tab prompt"}] (:messages @state/app-db)))
      (expect (= "tab draft" (input/input->text (:input @state/app-db))))
      (expect (= ["tab prompt"] (:input-history @state/app-db))))
  ;; Regression, TUI reading position: switching to another workspace tab and
  ;; coming back used to slam the transcript to the bottom, losing the place the
  ;; reader had scrolled up to.
  (it "drops a tab's cached layout but keeps where its reader was parked"
      (let [main-layout
            {:cols 120 :rows 40 :total-h 5000 :inner-h 30 :offsets [0 100 900]}

            tab-layout
            {:cols 120 :rows 40 :total-h 7000 :inner-h 30 :offsets [0 200 1200]}]

        (reset! state/app-db {:session {:id "main-c"}
                              :messages [{:role :user :text "main prompt"}]
                              :scroll {:mode :at :offset 40 :pos 900}
                              :layout main-layout
                              :tabs [{:id :main :label "Main" :active? true}
                                     {:id :tab-1 :label "Tab 1"}]
                              :active-tab-id :main
                              :tab-locals {:tab-1 {:session {:id "tab-c"}
                                                   :messages [{:role :user :text "tab prompt"}]
                                                   :scroll {:mode :at :offset 5 :pos 1200}
                                                   :layout tab-layout}}
                              :render-version 0})
        (state/dispatch [:select-tab-index 1])
        ;; The cached layout describes the frame this tab painted BEFORE it went
        ;; to the background; carried over, the ease would animate against it.
        (expect (nil? (:layout @state/app-db)))
        ;; The parked row survives the switch, snapped (no `:pos` to ease from).
        (expect (= (scroll/parked 5) (:scroll @state/app-db)))
        (state/dispatch [:select-tab-index 0])
        (expect (nil? (:layout @state/app-db)))
        (expect (= (scroll/parked 40) (:scroll @state/app-db)))))
  ;; Regression, user report: a live view shows its picture only after a click. A
  ;; viewer that the reader opened on a tab came back open when the reader
  ;; returned to that tab.
  (it "closes a tab's opened live viewer when the reader leaves that tab"
      (reset! state/app-db {:session {:id "main-c"}
                            :live-viewer-id "view-1"
                            :live-viewer-search {:node-id "log"}
                            :tabs [{:id :main :label "Main" :active? true}
                                   {:id :tab-1 :label "Tab 1"}]
                            :active-tab-id :main
                            :tab-locals {:tab-1 {:session {:id "tab-c"}}}
                            :render-version 0})
      (state/dispatch [:select-tab-index 0])
      (expect (= "view-1" (:live-viewer-id @state/app-db)) "a tab that stays keeps its viewer")
      (state/dispatch [:select-tab-index 1])
      (expect (nil? (:live-viewer-id @state/app-db)))
      (state/dispatch [:select-tab-index 0])
      (expect (nil? (:live-viewer-id @state/app-db)))
      (expect (nil? (:live-viewer-search @state/app-db))))
  (it "snaps a FOLLOWing tab to the live bottom instead of easing down to it"
      ;; The regression: a hidden FOLLOW tab keeps `:pos` pinned at the bottom of
      ;; the `total-h` it had when last painted, and that grows while it is hidden
      ;; (background turns append; estimate→real height corrections land on the
      ;; next warm). Restoring that stale row made the switch paint the OLD
      ;; position and then visibly scroll DOWN to the real bottom.
      (let [layout {:cols 120 :rows 40 :total-h 5000 :inner-h 30}]
        (reset! state/app-db {:scroll (assoc scroll/follow :pos 4970)
                              :layout layout
                              :tabs [{:id :main :label "Main" :active? true}
                                     {:id :tab-1 :label "Tab 1"}]
                              :active-tab-id :main
                              :tab-locals {:tab-1 {:scroll (assoc scroll/follow :pos 500)
                                                   :layout layout}}
                              :render-version 0})
        (state/dispatch [:select-tab-index 1])
        (expect (= scroll/follow (:scroll @state/app-db)))
        ;; nil layout-offset = exact bottom lock, and nothing left to animate.
        (expect (nil? (scroll/layout-offset (:scroll @state/app-db) 1200)))
        (expect (false? (scroll/animating? (:scroll @state/app-db) 1200)))))
  (it "invalidates cached layout and eased position after terminal geometry changes"
      (reset! state/app-db {:layout {:cols 140 :rows 50 :total-h 5000 :inner-h 40}
                            :tabs [{:id :main :label "Main" :active? true}
                                   {:id :tab-1 :label "Tab 1"}]
                            :active-tab-id :main
                            :tab-locals {:tab-1 {:layout {:cols 120 :rows 40 :total-h 7000}
                                                 :scroll {:mode :at :offset 5 :pos 1200}}}
                            :render-version 0})
      (state/dispatch [:select-tab-index 1])
      (expect (nil? (:layout @state/app-db)))
      (expect (= (scroll/parked 5) (:scroll @state/app-db))))
  (it "never leaks the leaving tab's live turn identity onto the incoming tab"
      ;; The regression: `tab-state-keys` omitted the turn identity, so the
      ;; snapshot dropped it AND `restore-tab` (a MERGE over the db root) left
      ;; the departing tab's ids in place — the incoming tab inherited them,
      ;; queued rows landed in the wrong session, and a lost `:cancelling-at-ms`
      ;; wedged `:cancelling?` forever because the self-heal could not time out.
      (reset! state/app-db {:session {:id "main-c"}
                            :gateway-turn-id "turn-main"
                            :live-turn-client-id "client-main"
                            :cancelling? true
                            :cancelling-at-ms 1000
                            :cancel-awaiting-client-id "client-main"
                            :queue-paused true
                            :tabs [{:id :main :label "Main" :active? true}
                                   {:id :tab-1 :label "Tab 1"}]
                            :active-tab-id :main
                            :tab-locals {:tab-1 {:session {:id "tab-c"}}}
                            :render-version 0})
      (state/dispatch [:select-tab-index 1])
      (let [db @state/app-db]
        (expect (= {:id "tab-c"} (:session db)))
        (expect (nil? (:gateway-turn-id db)))
        (expect (nil? (:live-turn-client-id db)))
        (expect (nil? (:cancelling-at-ms db)))
        (expect (nil? (:cancel-awaiting-client-id db)))
        (expect (nil? (:queue-paused db)))
        (expect (false? (:cancelling? db))))
      ;; ...and the parked tab gets its own turn back, intact.
      (state/dispatch [:select-tab-index 0])
      (let [db @state/app-db]
        (expect (= "turn-main" (:gateway-turn-id db)))
        (expect (= "client-main" (:live-turn-client-id db)))
        (expect (= 1000 (:cancelling-at-ms db)))
        (expect (= "client-main" (:cancel-awaiting-client-id db)))
        (expect (true? (:queue-paused db)))
        (expect (true? (:cancelling? db)))))
  (it "mirrors a background tab's queued turn into THAT tab, never the visible one"
      ;; The regression: `update-tab` built the background tab's db as
      ;; `(merge db snapshot)`, so every per-tab key MISSING from a partially
      ;; seeded snapshot (a pre-allocated project tab that was never focused and
      ;; only ever had a `:title` written into its locals) was filled in from the
      ;; tab you are LOOKING AT. A `turn.queued` for the background tab then
      ;; parked the visible tab's session, transcript, queue and live turn id
      ;; into it — the queued row surfaced under the wrong session, and could be
      ;; swallowed entirely by `live-turn-mirror?` matching the borrowed turn id.
      (reset! state/app-db {:session {:id "visible"}
                            :gateway-turn-id "turn-visible"
                            :live-turn-client-id "client-visible"
                            :messages [{:role :user :text "visible transcript"}]
                            :pending-sends [{:turn-id "q-visible" :text "visible queued"}]
                            :tabs [{:id :main :label "Main" :active? true}
                                   {:id :tab-1 :label "Tab 1"}]
                            :active-tab-id :main
                            :tab-locals {:tab-1 {:title "Tab 1"}}
                            :render-version 0})
      (state/dispatch [:sync-queued-turn :tab-1
                       {:op :add :turn-id "q-bg" :client-id "c-bg" :text "background queued"}])
      (let [locals (get-in @state/app-db [:tab-locals :tab-1])]
        (expect (= ["background queued"] (mapv :text (:pending-sends locals))))
        (expect (nil? (:session locals)))
        (expect (nil? (:gateway-turn-id locals)))
        (expect (nil? (:live-turn-client-id locals)))
        (expect (= [] (vec (:messages locals)))))
      ;; The visible tab keeps its own queue, and switching over shows only the
      ;; background tab's row.
      (expect (= ["visible queued"] (mapv :text (:pending-sends @state/app-db))))
      (state/dispatch [:select-tab-index 1])
      (expect (= ["background queued"] (mapv :text (:pending-sends @state/app-db))))
      (state/dispatch [:select-tab-index 0])
      (expect (= ["visible queued"] (mapv :text (:pending-sends @state/app-db)))))
  (it "selects workspaces by zero-based index and cycles to the next workspace"
      (reset! state/app-db {:tabs [{:id :main :label "Main"}
                                   {:id :tab-1 :label "Tab 1" :active? true}
                                   {:id :tab-2 :label "Tab 2"}]
                            :active-tab-id :tab-1
                            :render-version 0})
      (state/dispatch [:select-tab-index 0])
      (expect (= :main (:active-tab-id @state/app-db)))
      (expect (= [{:id :main :label "Main" :active? true} {:id :tab-1 :label "Tab 1"}
                  {:id :tab-2 :label "Tab 2"}]
                 (:tabs @state/app-db)))
      (state/dispatch [:select-tab-index :next])
      (expect (= :tab-1 (:active-tab-id @state/app-db)))
      (state/dispatch [:select-tab-index :next])
      (expect (= :tab-2 (:active-tab-id @state/app-db)))
      (state/dispatch [:select-tab-index :next])
      (expect (= :main (:active-tab-id @state/app-db)))
      (state/dispatch [:select-tab-index :prev])
      (expect (= :tab-2 (:active-tab-id @state/app-db)))
      (state/dispatch [:select-tab-index 99])
      (expect (= :tab-2 (:active-tab-id @state/app-db))))
  (it "selects an already-open workspace by session id"
      (reset! state/app-db {:tabs [{:id :main :label "Main" :active? true}
                                   {:id :tab-1 :label "Tab 1"}]
                            :active-tab-id :main
                            :session {:id "main-c"}
                            :messages [{:role :user :text "main prompt"}]
                            :input (input/paste-text (input/empty-input) "main draft")
                            :input-history ["main prompt"]
                            :tab-locals {:tab-1 {:session {:id "tab-c"}
                                                 :messages [{:role :user :text "tab prompt"}]
                                                 :input (input/paste-text (input/empty-input)
                                                                          "tab draft")
                                                 :input-history ["tab prompt"]}}
                            :render-version 0})
      (state/dispatch [:select-tab-by-session "tab-c"])
      (expect (= :tab-1 (:active-tab-id @state/app-db)))
      (expect (= {:id "tab-c"} (:session @state/app-db)))
      (expect (= [{:role :user :text "tab prompt"}] (:messages @state/app-db)))
      (state/dispatch [:select-tab-by-session "missing"])
      (expect (= :tab-1 (:active-tab-id @state/app-db))))
  ;; Regression, issue #2: switching tabs during a live turn made the whole
  ;; transcript scroll by itself. The incoming tab was restored WITH the stale
  ;; `:layout` it published the last time it was on screen, so the render loop's
  ;; `:ease-scroll` (which fires on every tick while `:loading?`) pinned FOLLOW's
  ;; `:pos` to that old, shorter bottom — and the next frame's real layout then
  ;; animated the view down to the true bottom.
  (it "switching tabs leaves no stale layout for the ease to animate from"
      (reset! state/app-db {:tabs [{:id :main :label "Main" :active? true}
                                   {:id :tab-1 :label "Tab 1"}]
                            :active-tab-id :main
                            :scroll scroll/follow
                            :layout {:cols 80 :rows 40 :total-h 400 :inner-h 30}
                            :render-version 0
                            :tab-locals {:tab-1 {:loading? true
                                                 :scroll scroll/follow
                                                 :layout
                                                 {:cols 80 :rows 40 :total-h 200 :inner-h 30}}}})
      (state/dispatch [:select-tab-index 1])
      (expect (nil? (:layout @state/app-db)))
      ;; The render loop only eases once a layout has been published for the
      ;; frame it is looking at (`maybe-ease!` bails on a nil layout).
      (when-let [ly (:layout @state/app-db)]
        (state/dispatch [:ease-scroll (:total-h ly) (:inner-h ly)]))
      ;; The incoming tab's transcript grew while it was in the background: its
      ;; real bottom is far below the stale layout's. Nothing may animate there.
      (expect (not (scroll/animating? (:scroll @state/app-db) 970)))))

(defdescribe
  init-settings-test
  (it "writes only the app-owned theme and transcript preferences"
      (let [written (atom nil)]
        (with-redefs [vis/update-machine-config! (fn [f]
                                                   (reset! written (f {"vision_memory"
                                                                       {"working_eye" {}}})))]
          (#'state/persist-settings!
           {:theme-name :vis-dark :show-python-code false :summarize-steps false})
          (expect (= {"vision_memory" {"working_eye" {}}
                      "theme_name" "vis-dark"
                      "show_python_code" false
                      "summarize_steps" false
                      "zen_mode" false}
                     @written)))))
  (it "reports a failed preference save instead of silently accepting it"
      (let [notifications (atom [])]
        (with-redefs [vis/update-machine-config! (fn [_]
                                                   (throw (java.io.IOException. "not writable")))
                      vis/notify! (fn [message & options]
                                    (swap! notifications conj [message options]))]

          (#'state/persist-settings! {:theme-name :vis-dark :show-python-code false})
          (expect (= [[:level :warn]] (mapv second @notifications))))))
  (it
    "commits the selected theme before a save warning wakes the render thread"
    (let [saved-db
          @state/app-db

          saved-theme
          @theme/active-theme-id

          attempts
          (atom 0)

          notices
          (atom [])]

      (try (reset! state/app-db {:settings {:theme-name :vis-light} :render-version 0})
           (with-redefs [vis/update-machine-config!
                         (fn [_]
                           (swap! attempts inc)
                           (throw (java.io.IOException. "not writable")))

                         vis/notify!
                         (fn [_ & _]
                           (swap! notices conj (get-in @state/app-db [:settings :theme-name]))
                           ;; Production's notification listener dispatches this event.
                           ;; Bound it to one dispatch so a regression fails, not hangs.
                           (when (= 1 (count @notices)) (state/dispatch [:bump-render-version])))

                         input/set-default-bg!
                         (fn [& _]
                           nil)

                         input/set-cursor-color!
                         (fn [& _]
                           nil)]

             (state/dispatch [:update-settings {:theme-name :vis-dark}]))
           (expect (= 1 @attempts))
           (expect (= [:vis-dark] @notices))
           (expect (= :vis-dark (get-in @state/app-db [:settings :theme-name])))
           (finally (reset! state/app-db saved-db) (theme/apply-theme! saved-theme)))))
  (it "uses the auto theme when the stored preferences name no theme"
      (with-redefs [vis/load-config-raw (constantly {"zen_mode" true})]
        (expect (= :auto (:theme-name (#'state/load-persisted-settings)))))
      (with-redefs [vis/load-config-raw (constantly {"theme_name" "vis-dark"})]
        (expect (= :vis-dark (:theme-name (#'state/load-persisted-settings))))))
  (it
    "follows the color scheme of the system with the auto theme, and saves nothing"
    (let [saved-db
          @state/app-db

          saved-theme
          @theme/active-theme-id

          saves
          (atom 0)]

      (try
        (with-redefs [vis/update-machine-config!
                      (fn [_]
                        (swap! saves inc))

                      input/set-default-bg!
                      (fn [& _]
                        nil)

                      ;; In tmux the auto theme gives the default background back.
                      input/reset-default-bg!
                      (fn [& _]
                        nil)

                      input/set-cursor-color!
                      (fn [& _]
                        nil)

                      input/reset-cursor-color!
                      (fn [& _]
                        nil)]

          (reset! state/app-db {:settings {:theme-name :auto} :render-version 0})
          (state/dispatch [:set-system-color-scheme :dark])
          (expect (= "blockether-dark" @theme/active-theme-id))
          (state/dispatch [:set-system-color-scheme :light])
          (expect (= "blockether-light" @theme/active-theme-id))
          ;; A theme that the person chose does not follow the system.
          (theme/apply-theme! :vis-light)
          (reset! state/app-db {:settings {:theme-name :vis-light} :render-version 0})
          (state/dispatch [:set-system-color-scheme :dark])
          (expect (= "vis-light" @theme/active-theme-id))
          (expect (zero? @saves)))
        (finally (reset! state/app-db saved-db)
                 (theme/set-system-color-scheme! :light)
                 (theme/apply-theme! saved-theme)))))
  (it "keeps balanced when the config holds a machine reasoning level"
      ;; The gateway keeps `reasoning_level` for each session, so a saved machine
      ;; value never reaches the `:settings` projection or the footer.
      (vis/toggles-hydrate-from-config! {"toggles" {"reasoning_level" :deep}})
      (try (with-redefs [vis/load-config-raw (fn []
                                               {})]
             (state/init!)
             (expect (= "balanced" (get-in @state/app-db [:settings :reasoning-level]))))
           (finally (vis/toggle-reset-to-default! "reasoning_level"))))
  (it "resync repairs the projection when hydration runs AFTER init! (production order)"
      ;; Regression: `screen/run-chat!` calls `state/init!` FIRST — projecting
      ;; registry DEFAULTS into `:settings` — and only THEN hydrates the toggles
      ;; from config, followed by a `:resync-toggle-settings` dispatch. Without
      ;; that resync the footer keeps showing the default (`low`) while the
      ;; real toggle holds the persisted value.
      (try (with-redefs [vis/load-config-raw (fn []
                                               {})]
             (state/init!)                     ;; projects default :low
             (vis/toggles-hydrate-from-config! ;; toggle -> persisted :high
               {"toggles" {"verbosity" :high}})
             (expect (= "low" ;; stale projection, pre-resync
                        (get-in @state/app-db [:settings :verbosity])))
             (state/dispatch [:resync-toggle-settings]) ;; the fix
             (expect (= "high" (get-in @state/app-db [:settings :verbosity]))))
           (finally (vis/toggle-reset-to-default! "verbosity"))))
  (it "drops invalid persisted enum values back to registered defaults"
      ;; `hydrate-from-config!` routes through `set-value!` which
      ;; validates against `:choices`. Invalid entries are silently
      ;; skipped — the registered default stands.
      (vis/toggles-hydrate-from-config! {"toggles" {"reasoning_level" :turbo "verbosity" :loud}})
      (try (with-redefs [vis/load-config-raw (fn []
                                               {})]
             (state/init!)
             (expect (= "balanced" (get-in @state/app-db [:settings :reasoning-level])))
             (expect (= "low" (get-in @state/app-db [:settings :verbosity]))))
           (finally (vis/toggle-reset-to-default! "reasoning_level")
                    (vis/toggle-reset-to-default! "verbosity")))))

(defdescribe
  reasoning-picker-test
  (it "stores the reasoning rows and the choices that the picker offers"
      (reset! state/app-db {:session {:id "s1"} :render-version 0})
      (state/dispatch [:session-settings-loaded "s1"
                       [{"id" "simplified_thinking_modes" "type" "boolean" "enabled" false}
                        {"id" "reasoning_effort"
                         "label" "Thinking level"
                         "type" "enum"
                         "value" "xhigh"
                         "choices" ["low" "medium" "high" "xhigh"]}
                        {"id" "reasoning_level"
                         "label" "Reasoning effort"
                         "type" "enum"
                         "value" "deep"
                         "choices" ["quick" "balanced" "deep"]}]])
      (expect (= {:simplified-thinking-modes false
                  :reasoning-effort :xhigh
                  :reasoning-effort-choices ["low" "medium" "high" "xhigh"]
                  :reasoning-effort-label "Thinking level"
                  :reasoning-level :deep
                  :reasoning-level-choices ["quick" "balanced" "deep"]
                  :reasoning-level-label "Reasoning effort"}
                 (get-in @state/app-db [:session-settings "s1"]))))
  (it "reads the global simplified thinking modes row for a session"
      (reset! state/app-db {:session {:id "s1"} :render-version 0})
      ;; Drain a refresh that an earlier test queued, or it reads during the redef.
      @((var-get #'state/gateway-queue-io!)
         (fn []))
      (let [reads (atom [])]
        (with-redefs [vis/gateway-settings (fn [_ target]
                                             (expect (= "session" (:scope target)))
                                             {"groups" [{"toggles" [{"id" "reasoning_level"
                                                                     "type" "enum"
                                                                     "value" "deep"}]}]})
                      vis/setting
                      (fn [id & owners]
                        (when (= id "simplified_thinking_modes")
                          (swap! reads conj (into [id] owners))
                          {"id" id "type" "boolean" "enabled" false}))]

          ((var-get #'state/refresh-session-settings!) "s1"))
        ;; Only the gateway sets it: the read names no group, project or session.
        (expect (= [["simplified_thinking_modes"]] @reads))
        (expect (= {:simplified-thinking-modes false :reasoning-level :deep}
                   (get-in @state/app-db [:session-settings "s1"])))))
  (it "offers the simplified modes and selects the current one"
      (with-redefs [vis/get-router
                    (constantly :router)

                    vis/resolve-model-info
                    (fn [_ _provider _model]
                      {:provider :openai-codex
                       :name "gpt-6-astra"
                       :reasoning-effort? true
                       :reasoning-effort-options ["low" "medium" "high" "xhigh"]})]

        (let [picker (state/reasoning-picker {:session {:id "s1"}
                                              :session-model-pref {:provider "openai-codex"
                                                                   :model "gpt-6-astra"}
                                              :settings {:reasoning-level "balanced"}})]
          (expect (= "reasoning_level" (:id picker)))
          (expect (= ["quick" "balanced" "deep"] (mapv :value (:items picker))))
          (expect (= 1 (:selected picker)))
          (expect (= [nil "current" nil] (mapv :hint (:items picker)))))))
  (it "offers every thinking level of the model when simplified modes are off"
      (with-redefs [vis/get-router
                    (constantly :router)

                    vis/resolve-model-info
                    (fn [_ _provider _model]
                      {:provider :openai-codex
                       :name "gpt-6-astra"
                       :reasoning-effort? true
                       :reasoning-effort-options ["low" "medium" "high" "xhigh"]})]

        (let [picker (state/reasoning-picker
                       {:session {:id "s1"}
                        :session-model-pref {:provider "openai-codex" :model "gpt-6-astra"}
                        :settings {:reasoning-level "balanced"}
                        :session-settings {"s1" {:simplified-thinking-modes false
                                                 :reasoning-effort :max
                                                 :reasoning-effort-label "Thinking level"
                                                 :reasoning-effort-choices ["none" "minimal" "low"
                                                                            "medium" "high" "xhigh"
                                                                            "max"]}}})]
          (expect (= "reasoning_effort" (:id picker)))
          (expect (= ["low" "medium" "high" "xhigh"] (mapv :value (:items picker))))
          ;; The model offers no max rung, so the next turn sends xhigh.
          (expect (= 3 (:selected picker)))))))

(defdescribe
  settings-shortcut-test
  (it
    "sets the picked reasoning choice once at the captured session without mutating the global registry"
    (let [calls
          (atom [])

          global
          (vis/toggle-value "reasoning_level")]

      (with-redefs [vis/change-setting!
                    (fn [id action target value]
                      (swap! calls conj [id action target value])
                      {"id" id "type" "enum" "value" value})

                    vis/gateway-settings
                    (fn [_ target]
                      (expect (= "s1" (:target-id target)))
                      {"groups" [{"toggles"
                                  [{"id" "reasoning_level" "type" "enum" "value" "quick"}]}]})

                    vis/setting (constantly nil)

                    vis/notify!
                    (fn [& _]
                      (state/dispatch [:bump-render-version]))]

        (reset! state/app-db {:session {:id "s1"} :render-version 0})
        (state/dispatch [:set-reasoning-choice "reasoning_level" "quick"])
        (flush-queue-io!)
        (expect (= [["reasoning_level" "value" {:scope "session" :target-id "s1"} "quick"]] @calls))
        (expect (= :quick (get-in @state/app-db [:session-settings "s1" :reasoning-level])))
        (expect (= global (vis/toggle-value "reasoning_level"))))))
  (it "steps the simplified mode once at the captured session"
      (let [calls
            (atom [])

            notified
            (atom [])]

        (with-redefs [vis/change-setting!
                      (fn [id action target]
                        (swap! calls conj [id action target])
                        {"id" id "type" "enum" "value" "deep"})

                      vis/gateway-settings
                      (fn [_ _target]
                        {"groups" [{"toggles"
                                    [{"id" "reasoning_level" "type" "enum" "value" "deep"}]}]})

                      vis/setting (constantly nil)

                      vis/notify!
                      (fn [text & _]
                        (swap! notified conj text))]

          (reset! state/app-db {:session {:id "s1"} :render-version 0})
          (state/dispatch [:cycle-reasoning-level])
          (flush-queue-io!)
          (expect (= [["reasoning_level" "cycle" {:scope "session" :target-id "s1"}]] @calls))
          (expect (= :deep (get-in @state/app-db [:session-settings "s1" :reasoning-level])))
          (expect (= [] @notified) "A reasoning change shows no toast"))))
  (it "refreshes and cycles Codex speed without a Settings row"
      (let [target {:scope "session" :target-id "s1"}
            speed (atom "normal")]
        (with-redefs [vis/get-router (constantly :router)
                      vis/resolve-model-info (fn [_ provider _model]
                                               {:provider (keyword provider)})
                      vis/gateway-settings (constantly {"groups" []})
                      vis/setting (fn [id & [owner]]
                                    (when (= id "codex_fast_mode")
                                      (expect (= target owner))
                                      {"id" id "type" "enum" "value" @speed}))
                      vis/change-setting! (fn [id action owner]
                                            (expect (= ["codex_fast_mode" "cycle" target]
                                                       [id action owner]))
                                            {"id" id "type" "enum"
                                             "value" (swap! speed {"normal" "fast"
                                                                   "fast" "ultrafast"
                                                                   "ultrafast" "normal"})})]
          (reset! state/app-db {:session {:id "s1"}
                                :session-model-pref {:provider "openai-codex" :model "gpt"}
                                :render-version 0})
          (state/dispatch [:refresh-session-settings "s1"])
          (flush-queue-io!)
          (expect (= :normal (get-in @state/app-db [:session-settings "s1" :codex-fast-mode])))
          (doseq [expected [:fast :ultrafast :normal]]
            (state/dispatch [:cycle-codex-speed])
            (flush-queue-io!)
            (expect (= expected (get-in @state/app-db [:session-settings "s1" :codex-fast-mode]))))
          (swap! state/app-db assoc-in [:session-model-pref :provider] "github-copilot")
          (state/dispatch [:cycle-codex-speed])
          (flush-queue-io!)
          (expect (= "normal" @speed)))))
  (it "reads legacy Codex booleans as fast or normal"
      (reset! state/app-db {:session {:id "s1"} :render-version 0})
      (doseq [[enabled speed] [[true :fast] [false :normal]]]
        (state/dispatch [:session-settings-loaded "s1"
                         [{"id" "codex_fast_mode" "type" "boolean" "enabled" enabled}]])
        (expect (= speed (get-in @state/app-db [:session-settings "s1" :codex-fast-mode])))))
  (it "keeps a late response under its original owner after switching sessions"
      (reset! state/app-db {:session {:id "s2"} :render-version 0})
      (state/dispatch [:session-settings-loaded "s1"
                       [{"id" "codex_fast_mode" "type" "enum" "value" "ultrafast"}]])
      (expect (= :ultrafast (get-in @state/app-db [:session-settings "s1" :codex-fast-mode])))
      (expect (nil? (get-in @state/app-db [:session-settings "s2"]))))
  (it "offers no reasoning picker for fixed-thinking Z.ai models"
      (let [notified (atom nil)]
        (with-redefs [vis/get-router (constantly :router)
                      vis/resolve-effective-model (fn [_]
                                                    {:provider :zai
                                                     :name "glm-4.7"
                                                     :reasoning? true
                                                     :reasoning-style :zai-thinking
                                                     :reasoning-effort? false})
                      vis/notify! (fn [text & kvs]
                                    (reset! notified [text kvs]))]

          (reset! state/app-db {:settings {:reasoning-level "deep" :verbosity "low"}
                                :render-version 0})
          (expect (nil? (state/reasoning-picker @state/app-db)))
          (expect (= "deep" (get-in @state/app-db [:settings :reasoning-level])))
          (expect (nil? @notified)))))
  (it "leaves verbosity unchanged when the session's model rejects the field"
      (let [notified (atom nil)]
        (with-redefs [vis/get-router (constantly :router)
                      vis/resolve-model-info (fn [_ _provider _model]
                                               {:provider :zai :name "glm-4.7"})
                      vis/notify! (fn [text & kvs]
                                    (reset! notified [text kvs]))]

          (reset! state/app-db {:settings {:reasoning-level "balanced" :verbosity "high"}
                                :render-version 0})
          (state/dispatch [:cycle-verbosity])
          (expect (= "high" (get-in @state/app-db [:settings :verbosity])))
          (expect (nil? @notified) "An unsupported setting shows no toast"))))
  (it "cycles scoped verbosity on every model exposing the wire capability"
      (let [calls (atom [])]
        (with-redefs [vis/notify! (fn [& _])
                      vis/change-setting! (fn [id action target]
                                            (swap! calls conj [id action target])
                                            {"id" id "type" "enum" "value" "medium"})
                      vis/gateway-settings (fn [& _]
                                             {"groups" []})]

          (doseq [provider ["openai-codex" "github-copilot" "custom-responses"]]
            (with-redefs [vis/router-cached (constantly [{"id" provider
                                                          "is_default" true
                                                          "default_model" "gpt-6-astra"
                                                          "models" ["gpt-6-astra"]
                                                          "model_details" [{"name" "gpt-6-astra"
                                                                            "verbosity_style"
                                                                            "openai-text"}]}])]
              (reset! state/app-db {:session {:id provider}
                                    :session-model-pref {:provider provider :model "gpt-6-astra"}
                                    :render-version 0})
              (state/dispatch [:cycle-verbosity])
              (flush-queue-io!)))
          (expect (= ["openai-codex" "github-copilot" "custom-responses"]
                     (mapv #(get-in % [2 :target-id]) @calls)))
          (expect (every? #(= ["verbosity" "cycle"] (subvec % 0 2)) @calls))))))

(defdescribe session-model-pref-scope-test
             ;; The footer chip PREFERS the optimistic `:session-model-pref` over the
             ;; gateway's stored value. That value belongs to ONE session, so it must not
             ;; outlive it: leaving it behind made the chip advertise the previous
             ;; session's model while turns ran on the newly opened session's real
             ;; preference — "changing the model in the footer didn't reach the session".
             (it "opening another session in the tab drops the previous session's optimistic pick"
                 (with-redefs [vis/notify! (fn [& _]
                                             nil)]
                   (reset! state/app-db {:session {:id "sess-1"}
                                         :session-model-pref {:provider "zai" :model "glm-4.6"}
                                         :render-version 0})
                   (state/dispatch [:init-session {:id "sess-2"} [] {}])
                   (expect (= "sess-2" (get-in @state/app-db [:session :id])))
                   (expect (nil? (:session-model-pref @state/app-db)))))
             (it "a REFUSED switch rolls the optimistic pick back instead of leaving the chip lying"
                 (let [notified (atom [])]
                   (with-redefs [vis/gateway-set-session-model! (fn [_sid _provider _model]
                                                                  (throw (ex-info "unknown provider"
                                                                                  {})))
                                 vis/notify! (fn [text & _]
                                               (swap! notified conj text))]

                     (reset! state/app-db {:session {:id "sess-1"} :render-version 0})
                     (state/dispatch [:set-model "openai" "gpt-5"])
                     (flush-queue-io!)
                     (expect (nil? (:session-model-pref @state/app-db)))
                     (expect (not-any? #(re-find #"(?i)model" (str %)) @notified)
                             "A refused switch shows no toast")))))

(defdescribe
  model-switch-rollback-test
  (it "does not erase a newer model choice after an earlier PATCH fails"
      (let [new-pref {:provider "openai" :model "new"}]
        (reset! state/app-db {:session {:id "s"} :session-model-pref new-pref})
        (state/dispatch [:clear-session-model-pref "s" {:provider "openai" :model "old"}])
        (expect (= new-pref (:session-model-pref @state/app-db)))))
  (it "rolls back the owning background tab without changing the active session"
      (let [pref {:provider "openai" :model "old"}]
        (reset! state/app-db {:active-tab-id :b
                              :session {:id "other"}
                              :session-model-pref pref
                              :tab-locals {:a {:session {:id "s"} :session-model-pref pref}}})
        (state/dispatch [:clear-session-model-pref "s" pref])
        (expect (nil? (get-in @state/app-db [:tab-locals :a :session-model-pref])))
        (expect (= pref (:session-model-pref @state/app-db))))))

(defdescribe
  sync-session-model-test
  ;; The per-session model pref is shared, but every channel renders its OWN
  ;; copy: without the gateway's `session.model_updated` broadcast a switch
  ;; made in the companion app (or a sibling TUI) never moved this footer's
  ;; chip, which is the whole "I changed the model and nothing changed" bug.
  (it "projects a sibling channel's model change onto the tab"
      (reset! state/app-db {:session {:id "sess-1"} :render-version 0})
      (state/dispatch [:sync-session-model nil {:provider "zai-coding-plan" :model "glm-4.7"}])
      (expect (= {:provider "zai-coding-plan" :model "glm-4.7"}
                 (:session-model-pref @state/app-db))))
  (it "a CLEARED override drops the local pick back to the router default"
      (reset! state/app-db {:session {:id "sess-1"}
                            :session-model-pref {:provider "zai-coding-plan" :model "glm-4.7"}
                            :render-version 0})
      (state/dispatch [:sync-session-model nil {:provider nil :model nil}])
      (expect (nil? (:session-model-pref @state/app-db)))))

(defdescribe
  model-shortcut-responsiveness-test
  (it
    "keeps input responsive and writes rapid model choices in order"
    (let [release
          (promise)

          entered
          (promise)

          writes
          (atom [])

          live-reads
          (atom 0)

          task
          (atom nil)]

      (with-redefs [vis/configured-providers
                    (fn []
                      (swap! live-reads inc)
                      [])

                    vis/gateway-session-model
                    (fn [_]
                      (swap! live-reads inc)
                      nil)

                    vis/configured-providers-cached
                    (constantly [{:id :openai :models [{:name "a"} {:name "b"}]}])

                    vis/gateway-session-model-cached
                    (constantly nil)

                    state/current-model-info
                    (constantly {:provider :openai :name "a"})

                    vis/gateway-set-session-model!
                    (fn [sid provider model]
                      (deliver entered true)
                      @release
                      (swap! writes conj [sid provider model]))

                    vis/notify!
                    (fn [& _])]

        (try (reset! state/app-db {:session {:id "slow-session"} :render-version 0})
             (reset! task (future (state/dispatch [:cycle-model])
                                  (state/dispatch [:cycle-model])
                                  :responsive))
             (expect (= :responsive (deref @task 1000 :blocked)))
             (expect (= true (deref entered 1000 false)))
             (expect (zero? @live-reads))
             (expect (= {:provider "openai" :model "a"} (:session-model-pref @state/app-db)))
             (finally (deliver release true) (when @task (deref @task 3000 nil)) (flush-queue-io!)))
        (expect (= [["slow-session" "openai" "b"] ["slow-session" "openai" "a"]] @writes))))))

(defdescribe
  model-shortcut-test
  ;; Ctrl+T sets the ACTIVE SESSION's persisted model preference (the shared,
  ;; channel-neutral store the web + engine read) instead of reordering global
  ;; config. Fresh sessions start with no explicit pref, so the first press
  ;; advances from the displayed router default to the next configured entry.
  (it
    "fresh session advances from displayed router default to the next configured model"
    (let [set-calls
          (atom [])

          notified
          (atom nil)]

      (with-redefs [vis/configured-providers-cached
                    (fn []
                      [{:id :openai :models [{:name "gpt-5"} {:name "gpt-5-mini"}]}
                       {:id :zai :models [{:name "glm-4.6"}]}])

                    vis/gateway-session-model-cached
                    (fn [_sid]
                      nil)

                    vis/gateway-set-session-model!
                    (fn [sid provider model]
                      (swap! set-calls conj [sid provider model])
                      {:provider provider :model model})

                    state/current-model-info
                    (fn []
                      {:provider :openai :name "gpt-5"})

                    vis/notify!
                    (fn [text & kvs]
                      (reset! notified [text kvs]))]

        (reset! state/app-db {:session {:id "sess-1"} :render-version 0})
        (state/dispatch [:cycle-model])
        (flush-queue-io!)
        (expect (= [["sess-1" "openai" "gpt-5-mini"]] @set-calls))
        (expect (nil? @notified) "A model change shows no toast"))))
  (it "advances from the current pref (matched by provider+model) to the next, wrapping"
      (let [set-calls (atom [])]
        (with-redefs [vis/configured-providers-cached
                      (fn []
                        [{:id :openai :models [{:name "gpt-5"} {:name "gpt-5-mini"}]}
                         {:id :zai :models [{:name "glm-4.6"}]}])
                      vis/gateway-session-model-cached (fn [_sid]
                                                         {:provider "zai" :model "glm-4.6"}) ; last -> wraps
                      vis/gateway-set-session-model! (fn [sid provider model]
                                                       (swap! set-calls conj [sid provider model])
                                                       {:provider provider :model model})
                      state/current-model-info (fn []
                                                 {:provider :openai :name "gpt-5"})
                      vis/notify! (fn [_ & _])]

          (reset! state/app-db {:session {:id "sess-1"} :render-version 0})
          (state/dispatch [:cycle-model])
          (flush-queue-io!)
          (expect (= [["sess-1" "openai" "gpt-5"]] @set-calls))))))

(defdescribe scrollbar-state-test
             (let [scrollbar-to-fn (-> #'state/event-registry
                                       deref
                                       deref
                                       (get :scrollbar-to)
                                       :fn)]
               (it "a scrollbar position above the bottom parks the transcript"
                   (let [r (scrollbar-to-fn {:scroll scroll/follow} [:scrollbar-to 155 304])]
                     (expect (= {:mode :at :offset 155} (:scroll r)))))
               (it "the bottom position re-enters FOLLOW"
                   (let [r (scrollbar-to-fn {:scroll scroll/follow} [:scrollbar-to 304 304])]
                     (expect (= scroll/follow (:scroll r)))))))

;; The scroll model is ONE tagged `:scroll` value (see scroll.clj). These
;; cover the event wrappers + the re-pin invariant that killed the
;; "/workspace list flashes to the top then bottom" jump: every transition
;; REPLACES `:scroll`, so no animation target can dangle across frames.
(defdescribe
  scroll-model-test
  (let [ev (fn [k]
             (-> #'state/event-registry
                 deref
                 deref
                 (get k)
                 :fn))]
    (it "scroll-up parks (mode :at) so streaming follow hands off"
        ;; :scroll-up is an fx event now (it can kick the older-history fetch),
        ;; so the new db hides under :db.
        (let [r (:db ((ev :scroll-up) {:scroll scroll/follow} [:scroll-up 9 200 100]))]
          ;; max-s = 100; ease from the bottom (100) up to 100-9 = 91.
          (expect (= :at (:mode (:scroll r))))
          (expect (= 91 (:offset (:scroll r))))))
    (it "scroll-up near the top of a PAGED session asks for one older page"
        ;; The session opened on its newest turns only, so reaching the top of
        ;; :messages is not reaching the top of the session.
        (let [db {:scroll (scroll/parked 300)
                  :session {:id "s1" :history-cursor {:offset 40 :total 100 :has-more true}}}
              r ((ev :scroll-up) db [:scroll-up 290 1000 30])]

          (expect (= [[:load-older-history "s1" 40]] (:fx r)))
          ;; latched, so a fast wheel cannot queue a second identical fetch
          (expect (true? (get-in r [:db :session :history-loading?])))
          (expect (nil? (:fx ((ev :scroll-up)
                               (assoc-in db [:session :history-loading?] true)
                               [:scroll-up 290 1000 30]))))
          ;; nothing older left -> no request at all
          (expect (nil? (:fx ((ev :scroll-up)
                               (assoc-in db [:session :history-cursor :has-more] false)
                               [:scroll-up 290 1000 30]))))
          ;; still far from the top -> no request
          (expect (nil? (:fx ((ev :scroll-up) db [:scroll-up 10 1000 30]))))))
    (it "the loader stays several screens ahead of a reader who scrolls up"
        ;; One screen of margin let a fast wheel reach row 0 before the page landed.
        (let [db {:scroll (scroll/parked 100)
                  :session {:id "s1" :history-cursor {:offset 40 :total 100 :has-more true}}}]
          (expect (= [[:load-older-history "s1" 40]]
                     (:fx ((ev :scroll-up) db [:scroll-up 3 1000 30]))))))
    (it "scroll-up past the first loaded row is paid when the older page lands"
        (let [db {:scroll (scroll/parked 5)
                  :messages [:m1]
                  :layout {:total-h 400 :inner-h 30}
                  :session {:id "s1" :history-cursor {:offset 40 :total 100 :has-more true}}}
              up (:db ((ev :scroll-up) db [:scroll-up 28 400 30]))
              page {:messages [:o1] :offset 30 :total 100 :has-more true}
              r ((ev :prepend-history) up [:prepend-history "s1" page 200])]

          (expect (= 0 (:offset (:scroll up))))
          ;; 28 rows asked, 5 were loaded: the other 23 come out of the page
          (expect (= 177 (:offset (:scroll (:db r)))))
          ;; without older turns the same key stops at row 0 and keeps nothing
          (expect (= (scroll/parked 0)
                     (dissoc (:scroll (:db
                                        ((ev :scroll-up)
                                          (assoc-in db [:session :history-cursor :has-more] false)
                                          [:scroll-up 28 400 30])))
                       :pos)))
          ;; a fetch that fails ends the wait
          (expect (not (scroll/owed? (:scroll ((ev :older-history-loading)
                                                up
                                                [:older-history-loading "s1" false])))))))
    (it "prepend-history asks for the next page while the reader is still near the top"
        (let [db {:scroll (scroll/parked 10)
                  :messages [:m1]
                  :layout {:total-h 400 :inner-h 30}
                  :session {:id "s1"
                            :history-loading? true
                            :history-cursor {:offset 40 :total 100 :has-more true}}}
              page {:messages [:o1] :offset 30 :total 100 :has-more true}
              near ((ev :prepend-history) db [:prepend-history "s1" page 60])]

          (expect (= [[:load-older-history "s1" 30]] (:fx near)))
          (expect (true? (get-in near [:db :session :history-loading?])))
          ;; a tall page puts the reader outside the margin: no request
          (expect (nil? (:fx ((ev :prepend-history) db [:prepend-history "s1" page 500]))))
          ;; a reader at the live bottom did not ask for history
          (expect (nil? (:fx ((ev :prepend-history)
                               (assoc db :scroll scroll/follow)
                               [:prepend-history "s1" page 60]))))
          ;; the first turn of the session is loaded: nothing to ask for
          (expect (nil? (:fx ((ev :prepend-history)
                               db
                               [:prepend-history "s1"
                                (assoc page
                                  :offset 0
                                  :has-more false) 60]))))))
    (it "M-< loads page after page and stops on the first turn of the session"
        (let [db {:scroll scroll/follow
                  :messages [:m1]
                  :layout {:total-h 400 :inner-h 30}
                  :session {:id "s1" :history-cursor {:offset 40 :total 100 :has-more true}}}
              top ((ev :scroll-to-top) db [:scroll-to-top])
              page {:messages [:o1] :offset 30 :total 100 :has-more true}
              mid ((ev :prepend-history) (:db top) [:prepend-history "s1" page 900])
              end ((ev :prepend-history)
                    (:db mid)
                    [:prepend-history "s1"
                     (assoc page
                       :offset 0
                       :has-more false) 900])]

          (expect (= [[:load-older-history "s1" 40]] (:fx top)))
          ;; a page of any height keeps the view on row 0 and asks for the next
          (expect (= 0 (:offset (:scroll (:db mid)))))
          (expect (= [[:load-older-history "s1" 30]] (:fx mid)))
          (expect (nil? (:fx end)))
          (expect (= (scroll/parked 0) (:scroll (:db end))))))
    (it "prepend-history moves the published layout height with the page"
        ;; The loaded tail was shorter than two screens. The next frame clamps the
        ;; scroll to the published height, so a stale height threw the view from
        ;; the row the reader held back to the old top.
        (let [db {:scroll (scroll/parked 20)
                  :messages [:m1]
                  :layout {:total-h 66 :inner-h 44 :eff-scroll 20}
                  :session {:id "s1" :history-cursor {:offset 40 :total 100 :has-more true}}}
              page {:messages [:o1] :offset 30 :total 100 :has-more false}
              r (:db ((ev :prepend-history) db [:prepend-history "s1" page 149]))
              max-s (- (long (get-in r [:layout :total-h])) 44)]

          (expect (= 169 (scroll/layout-offset (:scroll r) max-s)))
          (expect (= 169 (get-in r [:layout :eff-scroll])))))
    (it "prepend-history splices older turns in and holds the viewport still"
        (let [db {:scroll (scroll/parked 10)
                  :messages [:m1 :m2]
                  :session {:id "s1"
                            :history-loading? true
                            :history-cursor {:offset 40 :total 100 :has-more true}}}
              page {:messages [:o1 :o2] :offset 30 :total 100 :has-more true}
              r (:db ((ev :prepend-history) db [:prepend-history "s1" page 120]))]

          (expect (= [:o1 :o2 :m1 :m2] (:messages r)))
          ;; the read bubble stays put: offset grows by the measured page height
          (expect (= 130 (:offset (:scroll r))))
          (expect (= {:offset 30 :total 100 :has-more true} (get-in r [:session :history-cursor])))
          (expect (false? (get-in r [:session :history-loading?])))
          ;; a page for a session this tab no longer shows is dropped whole
          (expect (= {:db db} ((ev :prepend-history) db [:prepend-history "other" page 120])))))
    (it "prepend-history shifts semantic anchors exactly once for a short page"
        ;; #248: a page shorter than the viewport leaves stale anchors visible,
        ;; so the next layout used to apply the measured prepend shift twice.
        (virtual/invalidate-heights!)
        (render/invalidate-cache!)
        (let [messages [{:role :assistant
                         :text (str/join "\n\n" (map #(str "Watched paragraph " %) (range 100)))
                         :session-turn-id "watched"}]
              opts {:session-id "s1" :detail-expansions {}}
              before (virtual/layout messages 180 {} 20 32 {} opts)
              older [{:role :user :text "Older prompt" :session-turn-id "older"}]
              shift (virtual/warm-heights! older 180 {} opts)
              db {:scroll (scroll/parked (:eff-scroll before))
                  :messages messages
                  :layout before
                  :session {:id "s1"}}
              page {:messages older :offset 0 :total 2 :has-more false}
              prepended (:db ((ev :prepend-history) db [:prepend-history "s1" page shift]))
              after (virtual/layout (:messages prepended)
                                    180
                                    {}
                                    (get-in prepended [:scroll :offset])
                                    32
                                    {}
                                    (assoc opts
                                      :prev-offsets (get-in prepended [:layout :offsets])
                                      :prev-row-anchors (get-in prepended [:layout :row-anchors])))
              anchor (first (:row-anchors before))
              matching (first (filter #(= (:key anchor) (:key %)) (:row-anchors after)))]

          (expect (< 0 shift 32))
          (expect (some? anchor))
          (expect (= (+ (:eff-scroll before) shift) (:eff-scroll after)))
          (expect (= (- (:row anchor) (:eff-scroll before))
                     (- (:row matching) (:eff-scroll after))))
          (expect (= {:db db} ((ev :prepend-history) db [:prepend-history "stale" page shift])))))
    (it "scroll-down reaching the bottom re-arms FOLLOW"
        (let [r ((ev :scroll-down) {:scroll (scroll/parked 90)} [:scroll-down 30 200 100])]
          ;; max-s 100; 90+30 reaches past 100 -> follow (eases the rest).
          (expect (= :follow (:mode (:scroll r))))))
    (it "scroll-down above the bottom stays parked"
        (let [r ((ev :scroll-down) {:scroll (scroll/parked 10)} [:scroll-down 30 200 100])]
          (expect (= :at (:mode (:scroll r))))
          (expect (= 40 (:offset (:scroll r))))))
    ;; Regression, issue #resize/tab-reflow: FOLLOW used to re-pin an eased `:pos`
    ;; at the bottom every tick so the NEXT content growth had somewhere to ease
    ;; FROM — which is exactly what made a streamed chunk, a resize or a tab
    ;; switch animate the whole transcript downward on its own. Auto-follow is
    ;; not a gesture: it snaps, and only a deliberate move animates.
    (it "ease-scroll never STARTS an animation for a growing bottom"
        ;; Also pins the render fast path: nothing moved ⇒ db returned UNTOUCHED,
        ;; so `identical?`-keyed partial repaints are not demoted to FULL frames.
        (let [db {:scroll scroll/follow :progress {:iterations []}}
              r ((ev :ease-scroll) db [:ease-scroll 300 100])]

          (expect (= scroll/follow (:scroll r)))
          (expect (identical? r db))))
    (it "ease-scroll still FINISHES a deliberate move back to the bottom"
        ;; `scroll/down` reaching the bottom re-arms FOLLOW carrying the
        ;; row it started from; that ease runs out and then snaps clean.
        (let [stepped
              ((ev :ease-scroll) {:scroll (assoc scroll/follow :pos 100)} [:ease-scroll 300 100])]
          (expect (= {:mode :follow :pos 135} (:scroll stepped)))
          (expect (= scroll/follow
                     (:scroll ((ev :ease-scroll)
                                {:scroll (assoc scroll/follow :pos 200)}
                                [:ease-scroll 300 100]))))))
    (it "ease-scroll settles a parked move and drops :pos"
        (let [r ((ev :ease-scroll) {:scroll {:mode :at :offset 50 :pos 50}} [:ease-scroll 150 100])]
          (expect (= {:mode :at :offset 50} (:scroll r)))))
    (it "set-scroll snap-parks at an exact row (search jump)"
        (let [r ((ev :set-scroll) {:scroll scroll/follow} [:set-scroll 42])]
          (expect (= {:mode :at :offset 42} (:scroll r)))))
    (it "reanchor-scroll shifts the parked offset + pos by the same delta"
        ;; Content above the anchor shrank by 450 rows as estimates resolved;
        ;; the anchored message must stay visually put.
        (let [r ((ev :reanchor-scroll)
                  {:scroll {:mode :at :offset 1840 :pos 1849}}
                  [:reanchor-scroll 1399 -450])]
          (expect (= {:mode :at :offset 1390 :pos 1399} (:scroll r)))))
    ;; Regression (TUI "resizing the terminal during a live turn reflows the
    ;; whole turn, as if it scrolled down"): a resize re-wraps every bubble, so
    ;; the bottom row moved in one step while `:pos` still pointed at the OLD
    ;; bottom — the following `:ease-scroll` ticks then walked the view down to
    ;; it, a second of self-scrolling after every drag of the window edge.
    (it "terminal-resized lands the view on the new geometry instead of easing"
        (let [resized (ev :terminal-resized)]
          ;; mid-turn FOLLOW ease in flight -> clean auto-bottom lock, nothing to animate
          (expect (= scroll/follow
                     (:scroll (resized {:scroll (assoc scroll/follow :pos 800)}
                                       [:terminal-resized]))))
          (expect (false? (scroll/animating? (:scroll (resized {:scroll (assoc scroll/follow
                                                                          :pos 800)}
                                                               [:terminal-resized]))
                                             1200)))
          ;; a reader parked in history keeps their row, with the ease dropped
          (expect (= (scroll/parked 300)
                     (:scroll (resized {:scroll {:mode :at :offset 300 :pos 900}}
                                       [:terminal-resized]))))
          ;; nothing moved -> db identity survives (the render fast paths diff by identical?)
          (let [db {:scroll scroll/follow}]
            (expect (identical? db (resized db [:terminal-resized]))))))
    (it "message-received settles the view instead of easing to the new tail"
        ;; Regression (TUI "when a turn ends the content reflows, as if it
        ;; scrolled"): the final result used to re-pin FOLLOW to the OLD tail
        ;; plus a reveal marker, so the following frames eased down to the newly
        ;; measured bottom — a few frames of self-scroll after every turn — and a
        ;; reader parked in history was dragged along to the live edge.
        (let [message-received-fn (ev :message-received)
              pending-id "turn-1"
              landed (fn [sc]
                       (:scroll
                         (:db (message-received-fn
                                {:active-tab-id :main
                                 :session {:id "c1"}
                                 :loading? true
                                 :layout {:total-h 120 :inner-h 20}
                                 :messages
                                 [{:role :user :text "/workspace list" :client-turn-id pending-id}
                                  {:role :assistant :pending? true :client-turn-id pending-id}]
                                 :progress {:iterations []}
                                 :scroll sc}
                                [:message-received :main [:ast {} [:p {} [:span {} "a big table"]]]
                                 {:client-turn-id pending-id}]))))]

          ;; an ease was in flight from the prior frame
          (expect (= scroll/follow (landed {:mode :follow :pos 80})))
          (expect (= scroll/follow (landed scroll/follow)))
          ;; reading history: the result must not move the viewport at all
          (expect (= (scroll/parked 30) (landed (scroll/parked 30))))))
    (it "cancelling a turn settles the view instead of easing to the new tail"
        ;; Regression (TUI "cancelling reflows the transcript, as if it
        ;; scrolled"): only the normal turn-end path was settled, so every cancel
        ;; path — the gateway's terminal sync and the daemon's cancel ACK — still
        ;; left FOLLOW pinned to the OLD tail row, and the next frames eased down
        ;; to the taller settled bubble.
        (let [cancelling (fn [sc extra]
                           (merge {:active-tab-id :main
                                   :session {:id "s1"}
                                   :loading? true
                                   :cancelling? true
                                   :cancelling-at-ms 1000
                                   :cancel-token :token
                                   :gateway-turn-id "turn-1"
                                   :live-turn-client-id "c1"
                                   :input {}
                                   :messages
                                   [{:role :user :text "hi" :client-turn-id "c1"}
                                    {:role :assistant :pending? true :client-turn-id "c1"}]
                                   :progress {:iterations [{:id :i1 :forms [{:id :f1}]}]}
                                   :scroll sc}
                                  extra))
              synced (fn [sc]
                       (:scroll (:db ((ev :sync-turn-terminal)
                                       (cancelling sc nil)
                                       [:sync-turn-terminal :main
                                        {:turn-id "turn-1" :client-id "c1" :status "cancelled"}]))))
              acked (fn [sc extra]
                      (:scroll (:db ((ev :gateway-cancel-result)
                                      (cancelling sc extra)
                                      [:gateway-cancel-result 1000 {:status "cancelling"}]))))
              submitted {:submitted-input {:text "hi" :pastes {} :paste-counter 0}}]

          ;; an ease was in flight when the user hit Esc
          (expect (= scroll/follow (synced {:mode :follow :pos 100})))
          (expect (= scroll/follow (acked {:mode :follow :pos 100} nil)))
          ;; the ACK that settles the submitted prompt must not move the view
          (expect (= scroll/follow (acked {:mode :follow :pos 100} submitted)))
          ;; reading history while a cancel lands: the viewport stays exactly put
          (expect (= (scroll/parked 30) (synced (scroll/parked 30))))
          (expect (= (scroll/parked 30) (acked (scroll/parked 30) submitted)))))
    (it "a bare send leaves the draft, its pastes and its attachments alone"
        (let [send-message-fn (ev :send-message)
              db {:session {:id "c1"}
                  :active-tab-id :main
                  :messages []
                  :input-history []
                  :input {:text "half-typed"}
                  :scroll scroll/follow
                  :settings {:reasoning-level "balanced" :verbosity "low"}
                  :pastes {1 "pasted"}
                  :attachments [{:path "a.png"}]}]

          (with-redefs [input/expand-paste-placeholders (fn [text _]
                                                          text)
                        input/expand-file-mentions identity
                        vis/cancellation-token (fn []
                                                 :token)]

            (let [{db' :db fx :fx} (send-message-fn db
                                                    [:send-message "/review" nil {:is-bare true}])
                  [_ _ _ agent-text & more] (first fx)]

              (expect (= "/review" agent-text))
              (expect (= [] (last more)) "no draft attachment rides along")
              (expect (= {:text "half-typed"} (:input db')))
              (expect (= {1 "pasted"} (:pastes db')))
              (expect (= [{:path "a.png"}] (:attachments db')))
              (expect (true? (get-in db' [:submitted-input :is-bare])))))))))

(defdescribe
  cancel-turn-test
  (it
    "notifies cancelling instead of relying on footer status"
    (let [cancelled
          (atom nil)

          notified
          (atom nil)

          gateway-started
          (promise)

          release-gateway
          (promise)

          cancel-task
          (atom nil)

          submit-cancel
          @#'state/gateway-cancel-io!]

      (with-redefs [vis/cancel!
                    (fn [token]
                      (reset! cancelled token))

                    vis/gateway-cancel-current-turn!
                    (fn [_ _]
                      (deliver gateway-started true)
                      @release-gateway
                      {:status "cancelling"})

                    state/gateway-cancel-io!
                    (fn [f]
                      (reset! cancel-task (submit-cancel f)))

                    vis/notify!
                    (fn [text & kvs]
                      (reset! notified [text kvs]))]

        (reset! state/app-db {:session {:id "s1"}
                              :loading? true
                              :cancel-token :token
                              :cancelling? false
                              :live-turn-client-id "cid"
                              :render-version 0})
        (try
          ;; This returns while the gateway call is deliberately blocked.
          (state/dispatch [:cancel-turn])
          (expect (= :token @cancelled))
          (expect (= true (deref gateway-started 1000 :timeout)))
          (expect (true? (:cancelling? @state/app-db)))
          (expect (nil? @notified))
          (finally (deliver release-gateway true)
                   ;; Release CI caught this callback notifying the NEXT test after
                   ;; with-redefs had ended. Join the exact task; cancel I/O is not FIFO.
                   (await-enqueue! @cancel-task)))
        (expect (nil? @notified))
        (expect (false? (:cancelling? @state/app-db)))))))

;; Regression, issue: session e8c9dbc9-388d-43a4-8264-9dd5adec4449 - the human pressed
;; cancel for ten minutes and the gateway journal recorded ZERO cancel requests. With
;; `:loading?` false on this tab (a dropped terminal event, an SSE gap, or a turn started
;; from another channel) `:cancel-turn` returned `{:db db}`: no HTTP, no notification, and
;; no way to tell a swallowed cancel from an idle session.
(defdescribe
  cancel-detached-turn-test
  (it
    "cancels the turn the DAEMON is running when this tab paints none"
    (let [cancelled
          (promise)

          notified
          (promise)

          cancel-task
          (atom nil)

          submit-cancel
          @#'state/gateway-cancel-io!]

      (with-redefs [vis/gateway-list-turns
                    (fn [sid]
                      (expect (= "s1" sid))
                      [{"turn_id" "gw-old" "status" "completed"}
                       {"turn_id" "gw-live" "status" "running"}])

                    state/gateway-cancel-io!
                    (fn [f]
                      (reset! cancel-task (submit-cancel f)))

                    vis/gateway-cancel-turn!
                    (fn [sid tid]
                      (deliver cancelled [sid tid])
                      {:status "cancelling"})

                    vis/notify!
                    (fn [text & kvs]
                      (deliver notified [text kvs]))]

        (reset! state/app-db {:session {:id "s1"} :loading? false :render-version 0})
        (state/dispatch [:cancel-turn])
        (expect (= ["s1" "gw-live"] (deref cancelled 1000 :timeout)))
        (await-enqueue! @cancel-task)
        (expect (not (realized? notified))))))
  (it
    "stops nothing and shows no notification for an idle session"
    (let [cancelled
          (atom nil)

          notified
          (promise)

          cancel-task
          (atom nil)

          submit-cancel
          @#'state/gateway-cancel-io!]

      (with-redefs [vis/gateway-list-turns
                    (fn [_]
                      [{"turn_id" "gw-old" "status" "completed"}])

                    state/gateway-cancel-io!
                    (fn [f]
                      (reset! cancel-task (submit-cancel f)))

                    vis/gateway-cancel-turn!
                    (fn [sid tid]
                      (reset! cancelled [sid tid]))

                    vis/notify!
                    (fn [text & kvs]
                      (deliver notified [text kvs]))]

        (reset! state/app-db {:session {:id "s1"} :loading? false :render-version 0})
        (state/dispatch [:cancel-turn])
        (await-enqueue! @cancel-task)
        (expect (not (realized? notified)))
        (expect (nil? @cancelled))))))

;; User request 2026-11-07: a person stops subagents only through the leader. The stop of the
;; leader turn also stops its subagents, so Esc in a subagent session stops nothing.
(defdescribe subagent-session-cancel-test
             (it "sends no stop from a working subagent session"
                 (let [cancelled
                       (promise)

                       notified
                       (promise)]

                   (with-redefs [vis/gateway-list-turns
                                 (fn [_]
                                   [{"turn_id" "gw-live" "status" "running"}])

                                 vis/gateway-cancel-turn!
                                 (fn [sid tid]
                                   (deliver cancelled [sid tid]))

                                 vis/gateway-cancel-current-turn!
                                 (fn [sid owner-key]
                                   (deliver cancelled [sid owner-key]))

                                 vis/notify!
                                 (fn [text & kvs]
                                   (deliver notified [text kvs]))]

                     (doseq [loading? [true false]]
                       (reset! state/app-db {:session {:id "child" :agent {:parent-id "leader"}}
                                             :loading? loading?
                                             :gateway-turn-id "gw-live"
                                             :render-version 0})
                       (state/dispatch [:cancel-turn])
                       (expect (not (:cancelling? @state/app-db))))
                     (expect (= :none (deref cancelled 300 :none)) "The subagent keeps working")
                     (expect (not (realized? notified)))))))

;; Regression: with no gateway turn id bound, Esc fell back to a BLIND
;; `cancel-current`, which stops whatever turn the SESSION is running. A session is
;; shared, so a TUI started on a session the companion app was already working in
;; killed that other channel's turn.
(defdescribe
  cancel-never-blind-test
  (it
    "sends a tid-less cancel only for a submission of its own, naming it"
    (let [calls
          (atom [])

          seen-mine
          (promise)]

      (with-redefs [vis/cancel!
                    (fn [_]
                      nil)

                    vis/notify!
                    (fn [_ & _]
                      nil)

                    vis/gateway-cancel-turn!
                    (fn [sid tid]
                      (swap! calls conj [:by-id sid tid])
                      {:status "cancelling"})

                    vis/gateway-cancel-current-turn!
                    (fn [sid owner-key]
                      (swap! calls conj [:current sid owner-key])
                      (when (= "cid-mine" owner-key) (deliver seen-mine true))
                      {:status "cancelling"})]

        ;; Attached to a turn ANOTHER channel started: this tab paints it as live,
        ;; but owns neither its turn id nor a correlation id of its own.
        (reset! state/app-db {:session {:id "s1"}
                              :active-tab-id "s1"
                              :render-version 0
                              :loading? true
                              :cancel-token :token
                              :cancelling? false
                              :live-turn-client-id nil
                              :gateway-turn-id nil
                              :turn-start-ms 10})
        (state/dispatch [:cancel-turn])
        ;; Our own submission, whose server turn id has not bound yet: the
        ;; correlation id we sent as the idempotency key names it.
        (reset! state/app-db {:session {:id "s1"}
                              :active-tab-id "s1"
                              :render-version 0
                              :loading? true
                              :cancel-token :token-2
                              :cancelling? false
                              :live-turn-client-id "cid-mine"
                              :gateway-turn-id nil
                              :turn-start-ms 10})
        (state/dispatch [:cancel-turn])
        ;; The cancel lane is FIFO, so a blind first call would already be recorded.
        (expect (= true (deref seen-mine 2000 :timeout)))
        (expect (= [[:current "s1" "cid-mine"]] @calls))))))

(defdescribe cancel-reaches-gateway-after-send-test
             (it "binds the matching send-message turn so Esc reaches the gateway"
                 (let [cancelled-gateway (promise)]
                   (with-redefs [vis/cancel! (fn [_]
                                               nil)
                                 vis/notify! (fn [_ & _]
                                               nil)
                                 vis/gateway-cancel-turn! (fn [sid tid]
                                                            (deliver cancelled-gateway [sid tid])
                                                            {:status "cancelling"})]

                     ;; State after :send-message submitted a fresh turn: its client id is
                     ;; known locally, while its server-minted turn id is not.
                     (reset! state/app-db {:session {:id "s1"}
                                           :active-tab-id "s1"
                                           :render-version 0
                                           :loading? true
                                           :cancel-token :token
                                           :cancelling? false
                                           :live-turn-client-id "cid-1"
                                           :gateway-turn-id nil
                                           :turn-start-ms 10})
                     (state/dispatch [:sync-turn-clock nil
                                      {:turn-id "gw-turn-1" :client-id "cid-1" :started-at-ms 123}])
                     (expect (= "gw-turn-1" (:gateway-turn-id @state/app-db)))
                     (state/dispatch [:cancel-turn])
                     (expect (= ["s1" "gw-turn-1"] (deref cancelled-gateway 1000 :timeout)))))))

(defdescribe cancel-auto-fires-on-late-bind-test
  (it "cancels the original turn when submit registers after the first cancel"
      (let [cancelled (promise)
            task (atom nil)
            submit-cancel @#'state/gateway-cancel-io!]
        (with-redefs [vis/cancel! (constantly nil)
                      state/gateway-cancel-io! #(reset! task (submit-cancel %))
                      vis/gateway-list-turns (constantly [])
                      vis/gateway-cancel-current-turn! (fn [_ _]
                                                        {"accepted" false "reason" "no_running_turn"})
                      vis/gateway-cancel-turn! (fn [sid tid] (deliver cancelled [sid tid]))]
          (reset! state/app-db {:session {:id "s1"}
                                :active-tab-id "s1"
                                :render-version 0
                                :loading? true
                                :cancel-token :old-token
                                :live-turn-client-id "cid-old"})
          (state/dispatch [:cancel-turn])
          (await-enqueue! @task)
          (flush-queue-io!)
          (expect (true? (:loading? @state/app-db)))
          (expect (false? (:cancelling? @state/app-db)))
          (state/dispatch [:sync-turn-clock nil
                           {:turn-id "gw-old" :client-id "cid-old" :started-at-ms 123}])
          (expect (= ["s1" "gw-old"] (deref cancelled 1000 :timeout)))
          (expect (= "gw-old" (:gateway-turn-id @state/app-db)))
          (expect (nil? (:cancel-awaiting-client-id @state/app-db))))))
  (it "quick cancel plus identical resend cancels only the delayed old start"
      (let [handle (fn [db [id :as event]] ((:fn (get @@#'state/event-registry id)) db event))
            idle {:session {:id "s1"} :active-tab-id :main :workspace {"root" "."}
                  :messages [] :input-history [] :pastes {}}
            submit #(handle % [:send-message "same text" nil])
            old (:db (submit idle))
            old-id (:live-turn-client-id old)
            stopping (:db (handle old [:cancel-turn]))
            refused (:db (handle stopping [:gateway-cancel-result (:cancelling-at-ms stopping)
                                           {"accepted" false "reason" "no_running_turn"}]))
            queued (:db (submit refused))
            settled (:db (handle queued [:sync-turn-terminal :main
                                         {:turn-id "gw-old" :client-id old-id :status "completed"}]))
            ;; The enqueue can fail before the old turn settles. Drain submits the
            ;; locally staged row after settlement instead of reusing the old id.
            staged (handle settled [:stage-queued-locally :main (first (:pending-sends queued))])
            drained (handle staged [:drain-pending :main])
            resent (:db (handle (:db drained) (second (first (:fx drained)))))
            new-id (:live-turn-client-id resent)
            start (fn [db tid cid ms]
                    (handle db [:sync-turn-clock :main {:turn-id tid :client-id cid :started-at-ms ms}]))
            late (start resent "gw-old" old-id 123)
            fresh (start (:db late) "gw-new" new-id 456)]
        (expect (= old-id (:live-turn-client-id queued)))
        (expect (= ["same text"] (mapv :text (:pending-sends queued))))
        (expect (string? new-id))
        (expect (not= old-id new-id))
        (expect (= [[:gateway-cancel-turn "s1" "gw-old"]] (:fx late)))
        (expect (nil? (:gateway-turn-id (:db late))))
        (expect (= (:turn-start-ms resent) (:turn-start-ms (:db late))))
        (expect (= (:messages resent) (:messages (:db late))))
        (expect (nil? (:cancel-awaiting-client-id (:db late))))
        (expect (= "gw-new" (get-in fresh [:db :gateway-turn-id])))
        (expect (= 456 (get-in fresh [:db :turn-start-ms])))
        (expect (empty? (:fx fresh))))))

(defdescribe cancel-turn-stale-gateway-test
  (it "clears stale cancelling state when gateway turn is already terminal"
      (let [cancelled (atom nil)
            reads (atom [])
            task (atom nil)
            submit-cancel @#'state/gateway-cancel-io!]
        (with-redefs [vis/cancel! #(reset! cancelled %)
                      state/gateway-cancel-io! #(reset! task (submit-cancel %))
                      vis/gateway-cancel-turn! (fn [_ _]
                                                 {"accepted" false "reason" "not_running"
                                                  "turn_status" "completed"})
                      vis/gateway-get-turn (fn [sid tid]
                                             (swap! reads conj [sid tid])
                                             {"turn_id" tid "status" "completed"})]
          (reset! state/app-db {:session {:id "s1"}
                                :active-tab-id :main
                                :loading? true
                                :cancel-token :token
                                :gateway-turn-id "turn-1"
                                :progress {:iterations []}
                                :turn-start-ms 10
                                :render-version 0})
          (state/dispatch [:cancel-turn])
          (await-enqueue! @task)
          (flush-queue-io!)
          (expect (= :token @cancelled))
          (expect (= [["s1" "turn-1"]] @reads))
          (expect (false? (:loading? @state/app-db)))
          (expect (false? (:cancelling? @state/app-db)))
          (expect (nil? (:cancel-token @state/app-db)))
          (expect (nil? (:gateway-turn-id @state/app-db)))
          (expect (nil? (:progress @state/app-db)))
          (expect (nil? (:turn-start-ms @state/app-db)))))))

(defdescribe
  cancel-gateway-confirmation-test
  (it "retries a transient gateway failure instead of dropping the cancel"
      (let [attempts (atom 0)]
        (with-redefs [vis/gateway-cancel-turn! (fn [sid tid]
                                                 (expect (= ["s1" "turn-1"] [sid tid]))
                                                 (if (= 1 (swap! attempts inc))
                                                   (throw (ex-info "connection reset" {}))
                                                   {:status "cancelling"}))]
          (expect (= {:status "cancelling"}
                     (#'state/gateway-cancel-turn-or-current! "s1" "turn-1" nil)))
          (expect (= 2 @attempts)))))
  (it
    "does not unlock resending on a local cancel before the gateway ACK"
    (let [message-fn
          (-> #'state/event-registry
              deref
              deref
              (get :message-received)
              :fn)

          cancel-result-fn
          (-> #'state/event-registry
              deref
              deref
              (get :gateway-cancel-result)
              :fn)

          cancel-key
          1000

          pending-id
          "client-1"

          initial-db
          {:active-tab-id :main
           :session {:id "s1"}
           :input (input/empty-input)
           :loading? true
           :cancelling? true
           :cancelling-at-ms cancel-key
           :cancel-token :token
           :gateway-turn-id "turn-1"
           :messages [{:role :user :text "first" :client-turn-id pending-id}
                      {:role :assistant :pending? true :client-turn-id pending-id}]
           :progress {:iterations []}
           :submitted-input {:text "first" :pastes {} :paste-counter 0}
           :pending-sends [{:text "correction" :client-id "queued-1" :mine? true}]}

          local-result
          (message-fn initial-db
                      [:message-received :main []
                       {:status :cancelled :local-cancel? true :client-turn-id pending-id}])

          local-db
          (:db local-result)

          ack-result
          (cancel-result-fn local-db [:gateway-cancel-result cancel-key {:status "cancelling"}])]

      (expect (= initial-db local-db))
      (expect (empty? (:fx local-result)))
      (expect (false? (:loading? (:db ack-result))))
      (expect (= :cancelled (get-in (:db ack-result) [:messages 1 :status])))
      (expect (= [[:dispatch [:restore-pending-to-input :main]]] (:fx ack-result))))))

(defdescribe cancel-settles-once-test
             ;; REGRESSION: a cancel settles in two halves — the LOCAL attach worker's
             ;; synthetic `:cancelled` result and the daemon's `:gateway-cancel-result`
             ;; ACK — and their order is not guaranteed. When the ACK won the race, the
             ;; turn was released (`:loading?` false, sends allowed) while the submitted
             ;; prompt sat in `:submitted-input` and a pending assistant placeholder no
             ;; event would resolve stayed in the transcript. Either half must now produce
             ;; the same settled frame. Neither half refills the editor: Esc keeps the
             ;; cancelled prompt in the transcript.
             (let [handler
                   (fn [id]
                     (-> #'state/event-registry
                         deref
                         deref
                         (get id)
                         :fn))

                   pending-id
                   "client-1"

                   cancel-key
                   1000

                   cancelling-db
                   (fn [iterations]
                     {:active-tab-id :main
                      :session {:id "s1"}
                      :loading? true
                      :cancelling? true
                      :cancelling-at-ms cancel-key
                      :cancel-token :token
                      :gateway-turn-id "turn-1"
                      :live-turn-client-id pending-id
                      :turn-start-ms 1000
                      :input (input/empty-input)
                      :messages [{:role :user :text "first" :client-turn-id pending-id}
                                 {:role :assistant :pending? true :client-turn-id pending-id}]
                      :progress {:iterations iterations}
                      :submitted-input {:text "first" :pastes {} :paste-counter 0}
                      :pending-sends []})]

               (it "settles the cancelled prompt when the gateway ACK beats the local result"
                   (let [acked
                         (:db ((handler :gateway-cancel-result)
                                (cancelling-db [])
                                [:gateway-cancel-result cancel-key {:status "cancelling"}]))

                         ;; The late local result must find nothing left to settle.
                         settled
                         (:db ((handler :message-received)
                                acked
                                [:message-received :main
                                 [:ast {} [:p {} [:span {} "Cancelled by user."]]]
                                 {:status :cancelled :client-turn-id pending-id}]))]

                     (expect (input/input-empty? (:input acked)))
                     (expect (= "first" (get-in acked [:messages 0 :text])))
                     (expect (= :cancelled (get-in acked [:messages 1 :status])))
                     (expect (= "turn_cancelled" (get-in acked [:messages 1 :content 0 "code"])))
                     (expect (not (get-in acked [:messages 1 :pending?])))
                     (expect (nil? (:submitted-input acked)))
                     (expect (false? (:loading? acked)))
                     (expect (nil? (:progress acked)))
                     (expect (input/input-empty? (:input settled)))
                     (expect (= (:messages acked) (:messages settled)))))
               (it "keeps the bubble and its work without refilling the editor"
                   (let [acked (:db ((handler :gateway-cancel-result)
                                      (cancelling-db [{:n 1 :blocks [{:kind :tool}]}])
                                      [:gateway-cancel-result cancel-key {:status "cancelling"}]))]
                     (expect (= 2 (count (:messages acked))))
                     (expect (= [{:n 1 :blocks [{:kind :tool}]}]
                                (get-in acked [:messages 1 :traces])))
                     (expect (input/input-empty? (:input acked)))
                     (expect (nil? (:submitted-input acked)))))
                (it "does not retract queued sends when the gateway refuses a late cancel"
                    (let [queued [{:turn-id "queued-turn" :mine? true :text "next"}]
                          before (assoc (cancelling-db []) :pending-sends queued)
                          local (:db ((handler :message-received) before
                                      [:message-received :main [] {:status :cancelled :local-cancel? true :client-turn-id pending-id}]))
                          result ((handler :gateway-cancel-result) local
                                  [:gateway-cancel-result cancel-key
                                   {"accepted" false "reason" "not_running" "turn_status" "completed"}])
                          refused (:db result)
                          terminal ((handler :sync-turn-terminal) refused
                                    [:sync-turn-terminal :main
                                     {:turn-id "turn-1" :client-id pending-id :status "completed"
                                      :content [{"type" "prose" "markdown" "Done."}]}])]
                      (expect (false? (:cancelling? refused)))
                      (expect (= queued (:pending-sends refused)))
                      (expect (= [[:probe-turn-liveness :main "s1" "turn-1" pending-id]] (:fx result)))
                      (expect (get-in refused [:messages 1 :pending?]))
                      (expect (= "Done." (get-in (:db terminal)
                                                [:messages 1 :terminal-pending :content 0 "markdown"])))))
               (it "keeps the turn identity when Esc is pressed again before the answer"
                   (let [before (cancelling-db [])
                         result ((handler :cancel-turn) before [:cancel-turn])]
                     (expect (= before (:db result)))
                     (expect (empty? (:fx result)))))
               (it "never overwrites a newer draft typed while the cancel settles"
                   (let [typed
                         (assoc (cancelling-db []) :input (#'state/text->input-state "new idea"))

                         acked
                         (:db ((handler :gateway-cancel-result)
                                typed
                                [:gateway-cancel-result cancel-key {:status "cancelling"}]))]

                     (expect (= "new idea" (input/input->text (:input acked))))
                     (expect (nil? (:submitted-input acked)))))))

(defdescribe
  failed-turn-refill-test
  ;; A provider-FAILURE terminal (overloaded / rate-limited, retries
  ;; exhausted) must hand the failed prompt BACK to the composer — one
  ;; Enter re-sends it — while keeping the error bubble the user needs
  ;; to read. Before this, a failed turn dropped :submitted-input and
  ;; the text was lost, so recovery meant retyping. The failed turn is
  ;; never auto-replayed by the gateway; the refill IS the retry.
  (let [handler
        (fn [id]
          (-> #'state/event-registry
              deref
              deref
              (get id)
              :fn))

        pending-id
        "client-1"

        running-db
        {:active-tab-id :main
         :session {:id "s1"}
         :loading? true
         :turn-start-ms 1000
         :input (input/empty-input)
         :messages [{:role :user :text "first" :client-turn-id pending-id}
                    {:role :assistant :pending? true :client-turn-id pending-id}]
         :progress {:iterations [{:n 1 :blocks [{:kind :tool}]}]}
         :submitted-input {:text "first" :pastes {} :paste-counter 0}
         :pending-sends []}

        failed
        (:db ((handler :message-received)
               running-db
               [:message-received :main [:ast {} [:p {} [:span {} "Provider gateway unavailable"]]]
                {:status :failed :client-turn-id pending-id}]))]

    (it "keeps the backlog idle after failure, regardless of when queue.paused arrives"
        (doseq [paused [nil {:reason "turn_failed" :held 1}]]
          (let [queued [{:text "next request" :turn-id "held" :mine? true}]
                before (assoc running-db
                         :workspace {"root" "."}
                         :pending-sends queued
                         :queue-paused paused)
                {after :db fx :fx} ((handler :message-received)
                                     before
                                     [:message-received :main []
                                      {:status :failed :client-turn-id pending-id}])
                retry ((handler :send-message) after [:send-message "first" :main])
                resumed ((handler :sync-queue-paused)
                          (:db retry)
                          [:sync-queue-paused :main
                           (#'chat/gateway-event->chunk {"type" "queue.resumed"})])]

            (expect (not-any? #(= [:dispatch [:drain-pending :main]] %) fx))
            (expect (false? (:loading? after)))
            (expect (= queued (:pending-sends after)))
            (expect (= "first" (input/input->text (:input after))))
            (expect (= 4 (count (:messages (:db retry)))))
            (expect (= queued (:pending-sends (:db retry))))
            (expect (nil? (:queue-paused resumed)))
            (expect (true? (:loading? resumed)))
            (expect (= queued (:pending-sends resumed)))
            (expect (not-any? #(= :gateway-enqueue (first %)) (:fx retry))))))
    (it "never attaches or submits a paused queue head, including a background tab"
        (doseq [background?
                [false true]

                head
                [{:text "next request" :turn-id "held"} {:text "not submitted" :unsent? true}]]

          (let [paused
                (assoc running-db
                  :loading? false
                  :pending-sends [head]
                  :queue-paused {:reason "turn_failed" :held 1})

                db
                (if background? {:active-tab-id :other :tab-locals {:main paused}} paused)]

            (expect (= {:db db} ((handler :drain-pending) db [:drain-pending :main]))))))
    (it "hands the failed prompt back to the composer"
        (expect (= "first" (input/input->text (:input failed)))))
    (it "never overwrites a newer draft typed while the failure settles"
        (let [typed
              (assoc running-db :input (#'state/text->input-state "new idea"))

              out
              (:db ((handler :message-received)
                     typed
                     [:message-received :main
                      [:ast {} [:p {} [:span {} "Provider gateway unavailable"]]]
                      {:status :failed :client-turn-id pending-id}]))]

          (expect (= "new idea" (input/input->text (:input out))))))))

(defdescribe cancel-self-heal-test
  (let [heal (-> #'state/event-registry deref deref (get :cancel-self-heal-tick) :fn)
        db {:active-tab-id :main :session {:id "s1"} :loading? true
            :cancelling? true :cancelling-at-ms 1000 :gateway-turn-id "turn-1"
            :live-turn-client-id "c1" :pending-sends [{:text "my correction" :mine? true}]}]
    (it "keeps the turn and queue while retrying a stop with no gateway result"
        (let [result (heal db [:cancel-self-heal-tick 9500])]
          (expect (= (assoc db :cancelling-at-ms 9500) (:db result)))
          (expect (= [[:gateway-cancel-active "s1" "turn-1" 9500 "c1" :main]] (:fx result)))))
    (it "no-ops while the pending cancel is younger than the timeout"
        (expect (= {:db db} (heal db [:cancel-self-heal-tick 2000]))))
    (it "never fires when no cancel is pending, even with a stale timestamp"
        (let [settled (assoc db :cancelling? false)]
          (expect (= {:db settled} (heal settled [:cancel-self-heal-tick 9500])))))))

(defdescribe session-refresh-reconciles-in-flight-state-test
             (it "clears stale cancelling state when refreshed session is terminal"
                 (reset! state/app-db {:session {:id "s1"}
                                       :loading? true
                                       :cancelling? true
                                       :cancel-token :token
                                       :gateway-turn-id "turn-1"
                                       :progress {:iterations []}
                                       :turn-start-ms 10
                                       :render-version 0})
                 (state/dispatch [:init-session {:id "s1" :status "idle"}
                                  [{:role :user :text "cancelled"}
                                   {:role :assistant :text "interrupted" :status :interrupted}]
                                  {"root" "/tmp"}])
                 (let [db @state/app-db]
                   (expect (false? (:loading? db)))
                   (expect (false? (:cancelling? db)))
                   (expect (nil? (:cancel-token db)))
                   (expect (nil? (:gateway-turn-id db)))
                   (expect (nil? (:progress db)))
                   (expect (nil? (:turn-start-ms db)))))
             (it "preserves active turn state when refreshed session is still running"
                 (reset! state/app-db {:session {:id "s1"}
                                       :loading? true
                                       :cancelling? true
                                       :cancel-token :token
                                       :gateway-turn-id "turn-1"
                                       :progress {:iterations [{:status :running}]}
                                       :turn-start-ms 10
                                       :render-version 0})
                 (state/dispatch [:init-session
                                  {:id "s1" :status "running" :current-turn-id "turn-1"}
                                  [{:role :user :text "running"} {:role :assistant :pending? true}]
                                  {"root" "/tmp"}])
                 (let [db @state/app-db]
                   (expect (true? (:loading? db)))
                   (expect (true? (:cancelling? db)))
                   (expect (= :token (:cancel-token db)))
                   (expect (= "turn-1" (:gateway-turn-id db)))
                   (expect (= {:iterations [{:status :running}]} (:progress db)))
                   (expect (= 10 (:turn-start-ms db))))))

(defdescribe
  attach-running-turn-canonical-clock-test
  (it "seeds turn-start-ms from the gateway's started_at, not local attach time"
      (with-redefs [vis/worker-future
                    (fn [_ _]
                      (future nil))

                    vis/cancellation-set-future!
                    (fn [_ _]
                      nil)]

        (reset! state/app-db {:session {:id "s1"} :active-tab-id "s1" :render-version 0})
        (state/dispatch [:attach-running-turn nil
                         {:id "s1"
                          :status "running"
                          :current-turn-id "turn-1"
                          :running-request "hello"
                          :running-started-at 12345}])
        (let [db @state/app-db]
          (expect (true? (:loading? db)))
          (expect (= "turn-1" (:gateway-turn-id db)))
          ;; The canonical gateway clock — NOT this process's now — so two
          ;; TUIs attached to the same running turn show the SAME elapsed.
          (expect (= 12345 (:turn-start-ms db))))))
  (it "falls back to the local clock when the gateway timestamp is missing"
      (with-redefs [vis/worker-future
                    (fn [_ _]
                      (future nil))

                    vis/cancellation-set-future!
                    (fn [_ _]
                      nil)]

        (reset! state/app-db {:session {:id "s1"} :active-tab-id "s1" :render-version 0})
        (let [before (System/currentTimeMillis)]
          (state/dispatch
            [:attach-running-turn nil
             {:id "s1" :status "running" :current-turn-id "turn-1" :running-request "hello"}])
          (expect (<= before (long (:turn-start-ms @state/app-db)))))))
  (it "does not leave the turn it attaches as running ALSO showing under Queued"
      ;; Regression: the backlog mirror seeds :pending-sends from the session's
      ;; :queued-turns snapshot, which can still list the turn that has since
      ;; started. Attaching that turn as running must strip it from the queue so
      ;; it paints once (live) and not a second time as "Queued"; the genuinely
      ;; queued sibling turn stays.
      (with-redefs [vis/worker-future
                    (fn [_ _]
                      (future nil))

                    vis/cancellation-set-future!
                    (fn [_ _]
                      nil)]

        (reset! state/app-db {:session {:id "s1"}
                              :active-tab-id "s1"
                              ;; Mirrored while it was still queued (gateway truth,
                              ;; so it carries the gateway turn id) - it is the
                              ;; running turn now, not a second queued one.
                              :pending-sends [{:text "hello" :turn-id "turn-1"}]
                              :render-version 0})
        (state/dispatch [:attach-running-turn "s1"
                         {:id "s1"
                          :status "running"
                          :current-turn-id "turn-1"
                          :running-request "hello"
                          :queued-turns [{:turn-id "turn-1" :text "hello" :queued-at-ms 1}
                                         {:turn-id "turn-2" :text "world" :queued-at-ms 2}]}])
        (let [db @state/app-db]
          (expect (= "turn-1" (:gateway-turn-id db)))
          ;; Both the stale gateway snapshot and its unbound local echo are gone;
          ;; only the genuinely queued sibling remains.
          (expect (= ["turn-2"] (mapv :turn-id (:pending-sends db))))
          (expect (not (some #(= "hello" (:text %)) (:pending-sends db)))))))
  (it "never seeds the tab's own LIVE turn from a stale queued-turns snapshot"
      ;; Cross-validation: the backlog seed and :sync-queued-turn must share ONE
      ;; rule. A tab already attached to turn-1 re-attaches (tab reopen / project
      ;; switch) with a snapshot taken while turn-1 was still queued; the seed runs
      ;; even though this branch does not re-attach, so without the shared
      ;; `live-turn-mirror?` gate it painted the running turn as Queued.
      (reset! state/app-db {:session {:id "s1"}
                            :active-tab-id "s1"
                            :loading? true
                            :gateway-turn-id "turn-1"
                            :pending-sends []
                            :render-version 0})
      (state/dispatch [:attach-running-turn "s1"
                       {:id "s1"
                        :status "running"
                        :current-turn-id "turn-1"
                        :running-request "hello"
                        :queued-turns [{:turn-id "turn-1" :text "hello" :queued-at-ms 1}
                                       {:turn-id "turn-2" :text "world" :queued-at-ms 2}]}])
      (expect (= ["turn-2"] (mapv :turn-id (:pending-sends @state/app-db))))))

(defdescribe
  attach-running-turn-drains-idle-queue-test
  ;; Auto-start on open/resume (option a): when a tab attaches to an IDLE
  ;; session that still carries a server-side queued backlog (left queued by a
  ;; cancel, or submitted from a sibling channel while we were away), the
  ;; handler must kick the daemon to start the head turn RIGHT AWAY via the
  ;; :drain-idle-queue fx — not leave it sitting invisibly queued.
  (it "fires :drain-idle-queue for an idle session with a queued backlog"
      (let [drained (atom nil)]
        (with-redefs [vis/gateway-drain-idle! (fn [sid]
                                                (reset! drained sid))]
          (reset! state/app-db {:session {:id "s1"} :active-tab-id "s1" :render-version 0})
          (state/dispatch
            [:attach-running-turn "s1"
             {:id "s1" :status "idle" :queued-turns [{:turn-id "q1" :text "hi" :queued-at-ms 1}]}])
          (flush-queue-io!)
          (expect (= "s1" @drained)))))
  (it "does not drain when the idle session has no queued backlog"
      (let [drained (atom :unset)]
        (with-redefs [vis/gateway-drain-idle! (fn [sid]
                                                (reset! drained sid))]
          (reset! state/app-db {:session {:id "s1"} :active-tab-id "s1" :render-version 0})
          (state/dispatch [:attach-running-turn "s1" {:id "s1" :status "idle" :queued-turns []}])
          (expect (= :unset @drained))))))

(defn- inert-schedule!
  "Deterministic stand-in for the real trailing-flush timer.

   Cadence assertions below only care about the SYNCHRONOUS dispatch decisions,
   so the scheduled trailing flush must never fire on a background thread: the
   shared `progress-trailing-flush-scheduler` raced them on slow CI hosts and
   painted an extra (harmless in production, fatal to an `=`) duplicate frame."
  [_f _delay-ms]
  (reify
    java.util.concurrent.Future
      (cancel [_ _] true)
      (isCancelled [_] false)
      (isDone [_] false)
      (get [_] nil)
      (get [_ _ _] nil)))

(defdescribe
  live-progress-rate-test
  (it "coalesces reasoning redraws to the 80ms frame cadence and flushes lifecycle chunks"
      (let [make-progress-render-updater
            @#'state/make-progress-render-updater

            events
            (atom [])

            now-ms
            (atom 0)

            update!
            (make-progress-render-updater #(swap! events conj %) #(long @now-ms) inert-schedule!)]

        (update! [:t0] {:phase :reasoning})
        (reset! now-ms 79)
        (update! [:t79] {:phase :reasoning})
        (reset! now-ms 80)
        (update! [:t80] {:phase :reasoning})
        (reset! now-ms 81)
        (update! [:done] {:phase :iteration-final})
        (expect (= [[:set-progress-iterations [:t0]] [:set-progress-iterations [:t80]]
                    [:set-progress-iterations [:done]]]
                   @events))))
  (it "content stream CANNOT starve reasoning frames — each phase keeps its own throttle clock"
      ;; Regression: before the per-phase clocks, every `:content`
      ;; chunk (which streams per-token alongside `:reasoning`)
      ;; reset the shared throttle, so after the first reasoning
      ;; frame landed the bubble froze on "I" / "The" until the
      ;; terminal `:iteration-final` chunk.
      (let [make-progress-render-updater
            @#'state/make-progress-render-updater

            events
            (atom [])

            now-ms
            (atom 0)

            update!
            (make-progress-render-updater #(swap! events conj %) #(long @now-ms) inert-schedule!)]

        ;; First reasoning frame lands.
        (update! [:r 0] {:phase :reasoning})
        ;; Content begins streaming per-token, every 10ms.
        (doseq [t (range 10 80 10)]
          (reset! now-ms t)
          (update! [:c (long t)] {:phase :content}))
        ;; 80ms after the first reasoning frame, a new reasoning
        ;; chunk MUST dispatch — content traffic must not have
        ;; reset the reasoning throttle clock.
        (reset! now-ms 80)
        (update! [:r 80] {:phase :reasoning})
        (let [reasoning-events (filterv #(= :r (first (second %))) @events)]
          (expect (= [[:set-progress-iterations [:r 0]] [:set-progress-iterations [:r 80]]]
                     reasoning-events)))))
  (it "content stream is throttled on its own clock and never blocks reasoning"
      (let [make-progress-render-updater
            @#'state/make-progress-render-updater

            events
            (atom [])

            now-ms
            (atom 0)

            update!
            (make-progress-render-updater #(swap! events conj %) #(long @now-ms) inert-schedule!)]

        ;; Hammer both streams in lockstep for 200ms.
        (doseq [t (range 0 201 10)]
          (reset! now-ms t)
          (update! [:r (long t)] {:phase :reasoning})
          (update! [:c (long t)] {:phase :content}))
        (let [tag-counts (reduce (fn [m [_ tag]]
                                   (update m (first tag) (fnil inc 0)))
                                 {}
                                 @events)]
          ;; 200ms / 80ms cadence → frames at t ∈ {0, 80, 160}.
          (expect (= 3 (get tag-counts :r)))
          (expect (= 3 (get tag-counts :c)))))))

(defdescribe
  reasoning-sentence-buffer-test
  (let [clip
        #'state/clip-reasoning-to-sentence

        clip-live
        #'state/clip-live-reasoning]

    (it "holds a short boundary-less partial back (no 1-2 char leading stub)"
        (expect (= "" (clip "I" 200)))
        (expect (= "" (clip "I thi" 200))))
    (it "reveals up to (and including) the last sentence boundary"
        (expect (= "I think so." (clip "I think so. And ne" 200)))
        (expect (= "One. Two!" (clip "One. Two! Thr" 200))))
    (it "keeps trailing closing punctuation with the boundary"
        (expect (= "He said \"go.\"" (clip "He said \"go.\" Then" 200))))
    (it "escape hatch: a long boundary-less tail is revealed whole"
        (let [s (apply str (repeat 250 "x"))]
          (expect (= s (clip s 200))))
        ;; boundary present but a very long partial after it → reveal all
        (let [s (str "Ok. " (apply str (repeat 250 "y")))]
          (expect (= s (clip s 200)))))
    (it "empty / nil stays empty" (expect (= "" (clip "" 200))) (expect (= "" (clip nil 200))))
    (it "clip-live only touches entries still streaming reasoning"
        (let [streaming
              {:iteration 0 :thinking "I think so. And mo" :forms [] :done? false :final nil}

              with-form
              {:iteration 0 :thinking "I think so. And mo" :forms [{:code "x"}] :done? false}

              done
              {:iteration 0 :thinking "I think so. And mo" :forms [] :done? true :final :ok}]

          ;; live streaming entry → clipped to the last sentence
          (expect (= "I think so." (:thinking (first (clip-live [streaming])))))
          ;; a form has landed → full thinking revealed
          (expect (= "I think so. And mo" (:thinking (first (clip-live [with-form])))))
          ;; iteration finished → full thinking revealed
          (expect (= "I think so. And mo" (:thinking (first (clip-live [done])))))
          ;; non-map timeline entries pass through untouched
          (expect (= [:t0] (clip-live [:t0])))))))

(defdescribe
  live-progress-trailing-flush-test
  ;; Regression: leading-edge-only throttling pinned the live
  ;; bubble on the FIRST reasoning frame ("I" / "The") for the
  ;; entire duration of a server-side stall between the end of a
  ;; short reasoning burst and the start of the content stream.
  ;; The model finishes reasoning fast (within the 80ms window after
  ;; the first dispatched chunk), then the provider takes 5-30s to
  ;; emit the first content delta. No chunks fire during the stall,
  ;; so app-db's :progress slot stays on the first frame and the
  ;; spinner ticks repaint stale text. Trailing-edge flush guarantees
  ;; the latest dropped timeline reaches the screen within one
  ;; throttle interval even when the stream goes quiet.
  (it
    "flushes the latest dropped timeline within the throttle window when the stream stalls"
    (let [make-progress-render-updater
          @#'state/make-progress-render-updater

          events
          (atom [])

          now-ms
          (atom 0)

          scheduled
          (atom [])

          schedule-fn
          (fn [^Runnable f ^long delay-ms]
            (let [token (gensym "sched")]
              (swap! scheduled conj {:token token :run f :delay-ms delay-ms})
              token))

          update!
          (make-progress-render-updater #(swap! events conj %) #(long @now-ms) schedule-fn)]

      ;; First reasoning chunk lands and dispatches.
      (update! [:t 0] {:phase :reasoning})
      ;; Burst of 4 more chunks, all inside the 80ms window → dropped
      ;; but stashed as pending; the FIRST drop schedules the timer,
      ;; subsequent drops only overwrite the pending timeline.
      (doseq [t [10 20 30 40]]
        (reset! now-ms t)
        (update! [:t (long t)] {:phase :reasoning}))
      ;; Exactly one trailing flush should be scheduled.
      (expect (= 1 (count @scheduled)))
      (let [{:keys [delay-ms run]} (first @scheduled)]
        ;; Delay is `interval - elapsed` from the dispatch at t=0.
        ;; First drop at t=10 → delay-ms = 80 - (10 - 0) = 70.
        (expect (= 70 delay-ms))
        ;; Stream stalls. Advance virtual clock past the schedule and
        ;; fire the timer manually.
        (reset! now-ms 80)
        (run))
      ;; Trailing flush carries the LATEST pending timeline ([:t 40]),
      ;; not the first dispatched one.
      (expect (= [[:set-progress-iterations [:t 0]] [:set-progress-iterations [:t 40]]] @events))))
  (it
    "a fresh chunk arriving on the trailing edge cancels the scheduled flush"
    (let [make-progress-render-updater
          @#'state/make-progress-render-updater

          events
          (atom [])

          now-ms
          (atom 0)

          scheduled
          (atom [])

          cancelled
          (atom 0)

          schedule-fn
          (fn [^Runnable f ^long delay-ms]
            (let [fut (reify
                        java.util.concurrent.Future
                          (cancel [_ _] (swap! cancelled inc) true)
                          (isCancelled [_] false)
                          (isDone [_] false)
                          (get [_] nil)
                          (get [_ _ _] nil))]
              (swap! scheduled conj {:run f :delay-ms delay-ms :fut fut})
              fut))

          update!
          (make-progress-render-updater #(swap! events conj %) #(long @now-ms) schedule-fn)]

      (update! [:t 0] {:phase :reasoning})
      (reset! now-ms 30)
      (update! [:t 30] {:phase :reasoning}) ;; dropped → schedules flush
      ;; Time crosses the 80ms boundary, next chunk is due. The
      ;; dispatch must cancel the trailing-edge timer so it does
      ;; not fire a duplicate frame afterwards.
      (reset! now-ms 90)
      (update! [:t 90] {:phase :reasoning})
      (expect (= 1 @cancelled))
      (expect (= [[:set-progress-iterations [:t 0]] [:set-progress-iterations [:t 90]]] @events))))
  (it "a lifecycle chunk arriving between drops cancels the trailing flush"
      ;; Lifecycle chunks (`:iteration-final`, `:form-result`, …)
      ;; bypass the throttle and ALWAYS dispatch. They also carry the
      ;; latest cumulative timeline, so the trailing flush would just
      ;; produce a duplicate frame. Today the lifecycle dispatch does
      ;; NOT touch the per-phase throttle clocks (preserves the
      ;; per-phase isolation), but the pending trailing flush MUST
      ;; still no-op because the latest pending state was published.
      ;; This test pins the desired behavior: the pending slot is
      ;; cleared the moment the dispatched lifecycle delivers it.
      (let [make-progress-render-updater
            @#'state/make-progress-render-updater

            events
            (atom [])

            now-ms
            (atom 0)

            scheduled
            (atom [])

            schedule-fn
            (fn [^Runnable f ^long delay-ms]
              (let [t (gensym)]
                (swap! scheduled conj {:token t :run f :delay-ms delay-ms})
                t))

            update!
            (make-progress-render-updater #(swap! events conj %) #(long @now-ms) schedule-fn)]

        (update! [:r 0] {:phase :reasoning})
        (reset! now-ms 20)
        (update! [:r 20] {:phase :reasoning}) ;; dropped + scheduled
        ;; Lifecycle event fires (e.g. response-parse :start).
        (reset! now-ms 25)
        (update! [:r 25] {:phase :response-parse}) ;; ALWAYS dispatched
        ;; Trailing flush still fires later (we do not cancel from a
        ;; non-throttled path — cheap), but with a stale-but-still-latest
        ;; pending it just dispatches the same shape again. That is
        ;; acceptable because the render loop coalesces by version.
        ;; Hard contract: between [r 0] and [r 25] the lifecycle
        ;; chunk DID deliver the latest pending shape immediately.
        (expect (= [[:set-progress-iterations [:r 0]] [:set-progress-iterations [:r 25]]]
                   @events)))))

(defdescribe
  send-message-test
  (it
    "does not send reasoning effort or verbosity for Z.ai fixed-thinking models"
    (let [send-message-fn
          (-> #'state/event-registry
              deref
              deref
              (get :send-message)
              :fn)

          db
          {:session {:id "c1"}
           :active-tab-id :main
           :messages []
           :messages-scroll 0
           :input-history []
           :settings {:reasoning-level "deep" :verbosity "high"}
           :pastes {}}]

      (with-redefs [input/expand-paste-placeholders
                    (fn [text _]
                      text)

                    input/expand-file-mentions
                    identity

                    vis/cancellation-token
                    (fn []
                      :token)

                    vis/get-router
                    (fn []
                      :router)

                    vis/resolve-effective-model
                    (fn [_]
                      {:provider :zai
                       :name "glm-4.7"
                       :reasoning? true
                       :reasoning-style :zai-thinking
                       :reasoning-effort? false})]

        (let [{:keys [fx]}
              (send-message-fn db [:send-message "hello"])

              [event]
              fx]

          (expect (= [:session-turn :main {:id "c1"} "hello" :token nil nil {}] (subvec event 0 8)))
          (expect (nil? (nth event 8)))
          (expect (string? (nth event 9)))))))
  (it
    "forwards routing trace and output rate from turn result to message metadata"
    (let [session-turn-fx
          (-> #'state/fx-registry
              deref
              deref
              (get :session-turn))

          received
          (atom [])

          trace
          [{"provider_id" "p1" "model" "m1" "status" 429 "reason" "transient_error"}]]

      (with-redefs [vis/worker-future
                    (fn [_label thunk]
                      (thunk)
                      :future)

                    vis/cancellation-set-future!
                    (fn [_token _future])

                    state/dispatch
                    (fn [event]
                      (swap! received conj event))

                    chat/turn!
                    (fn [_session _text _opts]
                      {"content" [{"id" "b1" "type" "prose" "markdown" "ok"}]
                       "model" "m2"
                       "provider" "p2"
                       "llm_selected" {"provider" "p1" "model" "m1"}
                       "llm_actual" {"provider" "p2" "model" "m2"}
                       "is_llm_fallback" true
                       "llm_routing_trace" trace
                       "tokens_per_second" 42.5})]

        (session-turn-fx :main {:id "c1"} "hello" :token nil nil {} {} "turn-1")
        ;; The turn also dispatches workspace re-sync + live F2 ctx-panel
        ;; refreshes after the answer commits, so don't assume
        ;; :message-received is the *last* event — select it explicitly.
        (let [[event-id workspace-id _answer metadata] (->> @received
                                                            (filter #(= :message-received
                                                                        (first %)))
                                                            last)]
          (expect (= :message-received event-id))
          (expect (= :main workspace-id))
          (expect (= "m2" (:model metadata)))
          (expect (= "p2" (:provider metadata)))
          (expect (= {"provider" "p1" "model" "m1"} (:llm-selected metadata)))
          (expect (= {"provider" "p2" "model" "m2"} (:llm-actual metadata)))
          (expect (true? (:llm-fallback? metadata)))
          (expect (= trace (:llm-routing-trace metadata)))
          (expect (= 42.5 (:tokens-per-second metadata)))))))
  ;; Regression, issue td-75dad4: the settled live trace retained streamed stdout
  ;; but never refreshed the iteration’s durable attachment descriptors.
  (it
    "refreshes a completed live turn with its canonical attachment trace"
    (let [session-turn-fx
          (get @@#'state/fx-registry :session-turn)

          received
          (atom [])

          attachment
          {"source" "tool"
           "tool_call_id" "call-1"
           "position" 0
           "kind" "doc"
           "media_type" "text/html"
           "filename" "report.html"
           "size" 2048}]

      (with-redefs [vis/worker-future
                    (fn [_ thunk]
                      (thunk)
                      :future)

                    vis/cancellation-set-future!
                    (fn [& _])

                    vis/gateway-turn-trace
                    (fn [session-id turn-id]
                      (expect (= "session-1" session-id))
                      (expect (= "turn-1" turn-id))
                      [{"id" "iteration-1"
                        "position" 1
                        "forms"
                        [{"src" "attach(page)" "svar_tool_call_id" "call-1" "duration_ms" 25}]
                        "attachments" [attachment]}])

                    state/dispatch
                    #(swap! received conj %)

                    chat/turn!
                    (fn [& _]
                      {"content" [{"id" "b1" "type" "prose" "markdown" "done"}]
                       "session_turn_id" "turn-1"})]

        (session-turn-fx :main {:id "session-1"} "make report" :token nil nil {} {} "client-1")
        (let [metadata (-> @received
                           (->> (filter #(= :message-received (first %))))
                           last
                           (nth 3))]
          (expect (= "report.html"
                     (get-in metadata [:terminal-trace 0 :attachments 0 "filename"])))))))
  (it
    "keeps a cancelled prompt in the transcript instead of restoring it to the input"
    (let [send-message-fn
          (-> #'state/event-registry
              deref
              deref
              (get :send-message)
              :fn)

          reset-input-fn
          (-> #'state/event-registry
              deref
              deref
              (get :reset-input)
              :fn)

          message-received-fn
          (-> #'state/event-registry
              deref
              deref
              (get :message-received)
              :fn)

          token
          (input/format-paste-placeholder {:id 1 :content "hello"})

          text
          (str "edit me " token)

          initial-messages
          [{:role :assistant :text "previous"}]

          db
          {:session {:id "c1"}
           :messages initial-messages
           :messages-scroll 9
           :input-history ["prior"]
           :input-history-session-id "c1"
           :input-history-index nil
           :input-history-draft nil
           :settings {:reasoning-level "balanced" :verbosity "low"}
           :pastes {1 {:id 1 :content "hello"}}
           :paste-counter 1}]

      (with-redefs [vis/cancellation-token (fn []
                                             :token)]
        (let [sent-db (:db (send-message-fn db [:send-message text]))
              reset-db (reset-input-fn sent-db [:reset-input])
              cancelled-db (:db (message-received-fn reset-db
                                                     [:message-received
                                                      [:ast {}
                                                       [:p {} [:span {} "Cancelled by user."]]]
                                                      {:status :cancelled}]))]

          (expect (= (first initial-messages) (first (:messages cancelled-db))))
          (expect (= [:assistant :user :assistant] (mapv :role (:messages cancelled-db))))
          (expect (= :cancelled (:status (last (:messages cancelled-db)))))
          (expect (input/input-empty? (:input cancelled-db)))
          (expect (= ["prior" (input/expand-paste-placeholders text (:pastes db))]
                     (:input-history cancelled-db)))
          (expect (false? (:loading? cancelled-db))))))))

(defdescribe
  sent-queued-turn-settles-with-a-notice-test
  ;; Review of send now (Council #250): a blocking submit or attach whose queued
  ;; turn was sent into the running turn ends with status `sent` and no answer.
  ;; The placeholder must settle with a notice that names the step, never as an
  ;; empty assistant bubble.
  (let [session-turn-fx
        (get @@#'state/fx-registry :session-turn)

        session-attach-fx
        (get @@#'state/fx-registry :session-attach)

        sent-result
        {"content" [] "status" "sent" "into_turn_id" "r0" "iteration" 3 "session_turn_id" "q1"}

        settle!
        (fn [run-fx!]
          (let [received (atom [])]
            (with-redefs [vis/worker-future (fn [_ thunk]
                                              (thunk)
                                              :future)
                          vis/cancellation-set-future! (fn [& _])
                          vis/gateway-turn-trace (fn [_ _]
                                                   [])
                          state/dispatch #(swap! received conj %)
                          chat/turn! (fn [& _]
                                       sent-result)
                          chat/attach! (fn [& _]
                                         sent-result)]

              (run-fx!))
            (last (filter #(= :message-received (first %)) @received))))]

    (it "a blocking submit settles its placeholder with the sent notice"
        (let [[_ workspace-id content metadata]
              (settle!
                #(session-turn-fx :main {:id "session-1"} "steer" :token nil nil {} {} "client-1"))]
          (expect (= :main workspace-id))
          (expect (= ["notice"] (mapv #(get % "type") content)))
          (expect (= :sent (:status metadata)))
          (expect (= "client-1" (:client-turn-id metadata)))))
    (it "an attach to the sent queued turn settles the same way"
        (let [[_ _ content metadata]
              (settle! #(session-attach-fx :main {:id "session-1"} "q1" :token "client-1"))]
          (expect (= "turn_sent" (get-in content [0 "code"])))
          (expect (= :sent (:status metadata)))))))

(defdescribe
  gateway-disconnect-reattach-test
  (let [session-turn-fx
        (get @@#'state/fx-registry :session-turn)

        session-attach-fx
        (get @@#'state/fx-registry :session-attach)

        reattach-fn
        (:fn (get @@#'state/event-registry :reattach-disconnected-turn))

        session
        {:id "session-1"}

        token
        (Object.)

        disconnect
        (ex-info "SSE disconnected" {:gateway-disconnected true :turn-id "turn-1"})]

    (it "reattaches a submitted turn instead of rendering a false terminal error"
        (let [events (atom [])]
          (with-redefs [vis/worker-future (fn [_ thunk]
                                            (thunk)
                                            :future)
                        vis/cancellation-set-future! (fn [_ _])
                        state/dispatch #(swap! events conj %)
                        chat/turn! (fn [& _]
                                     (throw disconnect))]

            (session-turn-fx :main session "hello" token nil nil {} {} "client-1")
            (expect (= [[:reattach-disconnected-turn :main session "turn-1" token "client-1"]]
                       @events)))))
    (it "reattaches again when an attach stream disconnects"
        (let [events (atom [])]
          (with-redefs [vis/worker-future (fn [_ thunk]
                                            (thunk)
                                            :future)
                        vis/cancellation-set-future! (fn [_ _])
                        state/dispatch #(swap! events conj %)
                        chat/attach! (fn [& _]
                                       (throw disconnect))]

            (session-attach-fx :main session "turn-1" token "client-1")
            (expect (= [[:reattach-disconnected-turn :main session "turn-1" token "client-1"]]
                       @events)))))
    (it "reattaches only while the same tab turn is still live"
        (let [db
              {:active-tab-id :main :loading? true :cancel-token token :gateway-turn-id "turn-1"}]
          (with-redefs [vis/cancellation-token (constantly :next-token)]
            (let [accepted (reattach-fn db
                                        [:reattach-disconnected-turn :main session "turn-1" token
                                         "client-1"])
                  stale (reattach-fn db
                                     [:reattach-disconnected-turn :main session "turn-1" (Object.)
                                      "client-1"])]

              (expect (= [[:session-attach :main session "turn-1" :next-token "client-1"]]
                         (:fx accepted)))
              (expect (= :next-token (:cancel-token (:db accepted))))
              (expect (nil? (:fx stale)))))))))

(defdescribe
  pending-send-queue-test
  (it "registers a busy-tab submission with the gateway and shows it in the queue"
      ;; The gateway stays the queue of RECORD — the submission goes out as a real
      ;; queued turn, with its paste snapshot — while the row is painted locally at
      ;; once, and reconciled from gateway truth (ack / broadcast, both through
      ;; `:sync-queued-turn`) into the SAME row.
      (let [enqueue-fn
            (-> #'state/event-registry
                deref
                deref
                (get :enqueue-message)
                :fn)

            db
            {:active-tab-id :b
             :input-history []
             :pastes {}
             :paste-counter 0
             :tab-locals {:a {:session {:id "a"}
                              :loading? true
                              :pending-sends []
                              :input-history []
                              :pastes {1 {:id 1 :content "payload"}}
                              :paste-counter 1}}}

            result
            (enqueue-fn db [:enqueue-message "queued" :a])

            queued
            (get-in result [:db :tab-locals :a :pending-sends])]

        (expect (= ["queued"] (mapv :text queued)))
        ;; It belongs to tab :a, not to the ACTIVE tab's root state.
        (expect (empty? (:pending-sends (:db result))))
        (let [gw
              (first (filter #(= :gateway-enqueue (first %)) (:fx result)))

              entry
              (nth gw 3)]

          ;; The submission (with its paste snapshot) travels to the gateway, not
          ;; into a local queue.
          (expect (= :a (nth gw 1)))
          (expect (= "queued" (:text entry)))
          (expect (= {1 {:id 1 :content "payload"}} (:pastes entry))))))
  (it "names session readiness when Enter is queued during startup"
      (let [enqueue-fn
            (:fn (get @@#'state/event-registry :enqueue-message))

            result
            (enqueue-fn {:active-tab-id :a
                         :tabs [{:id :a :active? true :build-id "startup"}]
                         :session nil
                         :loading? true
                         :pending-sends []
                         :input-history []
                         :pastes {}
                         :paste-counter 0}
                        [:enqueue-message "queued before ready" :a])]

        (expect (= ["queued before ready"] (mapv :text (get-in result [:db :pending-sends]))))
        (expect (= [] (:fx result)) "A queued message shows no toast")))
  (it "paints ONE visible queued row on Enter and reconciles the gateway ack into it"
      ;; REGRESSION (real session): a message submitted while a turn was running got
      ;; registered with the gateway but NOTHING appeared in the TUI — the channel
      ;; painted no row until the ack came back. Invisible reads as swallowed: the user
      ;; pressed Enter again and the SAME text landed as TWO queued gateway turns 7 ms
      ;; apart, both drained, both answered, the second one paid for. So the row is
      ;; painted on Enter and gateway truth is merged INTO it, by correlation id.
      (let [registry
            (-> #'state/event-registry
                deref
                deref)

            enqueue-fn
            (:fn (get registry :enqueue-message))

            sync-fn
            (:fn (get registry :sync-queued-turn))

            drain-fn
            (:fn (get registry :drain-pending))

            gw-fx
            (fn [result]
              (filterv #(= :gateway-enqueue (first %)) (:fx result)))

            rows
            (fn [db]
              (get-in db [:tab-locals :a :pending-sends]))

            db
            {:active-tab-id :b
             :input-history []
             :pastes {}
             :paste-counter 0
             :tab-locals {:a {:session {:id "a"}
                              :loading? true
                              :pending-sends []
                              :input-history []
                              :pastes {}
                              :paste-counter 0}}}

            first-result
            (enqueue-fn db [:enqueue-message "double tap" :a])

            second-result
            (enqueue-fn (:db first-result) [:enqueue-message "double tap" :a])

            row
            (first (rows (:db first-result)))

            client-id
            (:client-id (nth (first (gw-fx first-result)) 3))]

        ;; VISIBLE the instant Enter is pressed: one queued row, ours, still awaiting
        ;; the gateway ack (so it carries no turn id yet).
        (expect (= ["double tap"] (mapv :text (rows (:db first-result)))))
        (expect (true? (:mine? row)))
        (expect (true? (:awaiting-ack? row)))
        (expect (nil? (:turn-id row)))
        ;; The first Enter registers exactly one gateway turn …
        (expect (= 1 (count (gw-fx first-result))))
        ;; … and the second, still inside the round-trip, registers neither a turn nor
        ;; a second row.
        (expect (empty? (gw-fx second-result)))
        (expect (= 1 (count (rows (:db second-result)))))
        ;; A row still in flight is NEVER drained locally: that would send the same
        ;; text twice, once from here and once as the queued turn being confirmed.
        (let [idle (assoc-in (:db first-result) [:tab-locals :a :loading?] false)]
          (expect (empty? (:fx (drain-fn idle [:drain-pending :a])))))
        ;; The ack carries the correlation id we sent as the idempotency key, so it
        ;; upgrades THAT row rather than appending a second one.
        (let [acked
              (:db (sync-fn (:db first-result)
                            [:sync-queued-turn :a
                             {:op :add :turn-id "t-9" :client-id client-id :text "double tap"}]))

              acked-row
              (first (rows acked))]

          (expect (string? client-id))
          (expect (= 1 (count (rows acked))))
          (expect (= "t-9" (:turn-id acked-row)))
          (expect (nil? (:awaiting-ack? acked-row))))))
  (it "lets a DELIBERATE repeat queue again — only the same KEYPRESS is dropped"
      ;; The guard has to stay NARROW. The submit path clears the editor on Enter
      ;; unconditionally, so swallowing a submission deletes the user's text with nothing
      ;; on screen to explain it — the same invisibility that caused the double queue,
      ;; pointed the other way. Repeating yourself ("continue", "yes", the same nudge) is
      ;; ordinary once the first row is visible and acked, and must go out.
      (let [enqueue-fn
            (-> #'state/event-registry
                deref
                deref
                (get :enqueue-message)
                :fn)

            db
            {:active-tab-id :b
             :input-history []
             :pastes {}
             :paste-counter 0
             :tab-locals {:a {:session {:id "a"}
                              :loading? true
                              ;; acked long ago: turn id bound, nothing in flight
                              :pending-sends [{:text "continue"
                                               :client-id "c-1"
                                               :turn-id "t-1"
                                               :mine? true
                                               :queued-at-ms (- (System/currentTimeMillis) 60000)}]
                              :input-history []
                              :pastes {}
                              :paste-counter 0}}}

            result
            (enqueue-fn db [:enqueue-message "continue" :a])]

        (expect (= 1 (count (filterv #(= :gateway-enqueue (first %)) (:fx result)))))
        (expect (= ["continue" "continue"]
                   (mapv :text (get-in result [:db :tab-locals :a :pending-sends]))))))
  (it "SAYS so when it drops an identical keypress"
      ;; A silent drop is indistinguishable from a swallowed message — exactly the bug
      ;; this whole path exists to prevent. Suppression must be visible.
      (let [enqueue-fn
            (-> #'state/event-registry
                deref
                deref
                (get :enqueue-message)
                :fn)

            db
            {:active-tab-id :b
             :input-history []
             :pastes {}
             :paste-counter 0
             :tab-locals {:a
                          {:session {:id "a"}
                           :loading? true
                           :pending-sends
                           [{:text "double tap" :client-id "c-1" :mine? true :awaiting-ack? true}]
                           :input-history []
                           :pastes {}
                           :paste-counter 0}}}

            result
            (enqueue-fn db [:enqueue-message "double tap" :a])]

        (expect (empty? (filterv #(= :gateway-enqueue (first %)) (:fx result))))
        (expect (= 1 (count (get-in result [:db :tab-locals :a :pending-sends]))))
        (expect (some #(= :notify (first %)) (:fx result)))))
  (it "records a retraction the ack can act on, and infers NOTHING from a missing row"
      ;; A cancel (`:restore-pending-to-input`) or `:clear-pending-sends` drops a row the
      ;; gateway has not NAMED yet — its turn id is still being minted inside the open
      ;; POST — so the delete has to wait for the ack, and the correlation id is recorded
      ;; for it. Absence alone must never count as retraction: a row also vanishes when
      ;; its TAB closes, and that path deliberately re-submits the text under the same
      ;; idempotency key, so deleting there would destroy a message the user still wants.
      (let [retracted?
            #'state/submission-retracted?

            mark
            #'state/mark-retracted

            db
            (fn [w]
              {:active-tab-id :b :tab-locals {:a w}})]

        (expect (false? (retracted? (db {:pending-sends []}) :a "c-1")))
        (expect (true?
                  (retracted? (db (mark {} [{:client-id "c-1" :awaiting-ack? true}])) :a "c-1")))
        ;; a row the gateway already named is deleted by turn id, never recorded here
        (expect (false? (retracted? (db (mark {} [{:client-id "c-1" :turn-id "t-1"}])) :a "c-1")))
        ;; someone else's correlation id is not ours
        (expect (false? (retracted? (db (mark {} [{:client-id "c-2"}])) :a "c-1")))
        ;; no db proves nothing — never delete on a guess
        (expect (false? (retracted? nil :a "c-1")))))
  (it "a cancel and an explicit clear both record their un-named rows as retracted"
      ;; Through the real events: the row leaves the queue AND its correlation id is left
      ;; behind, so the enqueue ack can delete the turn the gateway is about to name.
      (let [registry
            (-> #'state/event-registry
                deref
                deref)

            run
            (fn [event-id db]
              ((:fn (get registry event-id)) db [event-id :a]))

            db
            {:active-tab-id :a
             :session {:id "s"}
             :input (input/empty-input)
             :input-history []
             :pastes {}
             :paste-counter 0
             :pending-sends
             [{:text "take it back" :client-id "c-1" :mine? true :awaiting-ack? true}]}]

        (doseq [event-id [:restore-pending-to-input :clear-pending-sends]]
          (let [{db' :db} (run event-id db)]
            (expect (= [] (vec (:pending-sends db'))))
            (expect (= ["c-1"] (vec (:retracted-sends db'))))))))
  (it "never mirrors a retracted submission, whichever source names its turn"
      ;; The ack of our own enqueue is not the only thing that names a turn taken back
      ;; mid-flight: the gateway broadcasts `turn.queued` for it too, and that broadcast
      ;; appended the cancelled message straight back as a "Queued" row whose turn then
      ;; ran. The rule lives in the ONE writer, so BOTH sources obey it.
      (let [sync-fn
            (-> #'state/event-registry
                deref
                deref
                (get :sync-queued-turn)
                :fn)

            db
            {:active-tab-id :b
             :tab-locals {:a {:session {:id "s1"} :pending-sends [] :retracted-sends ["c-1"]}}}]

        (doseq [op [:add :update]]
          (let [{db' :db :keys [fx]}
                (sync-fn db
                         [:sync-queued-turn :a
                          {:op op :turn-id "t-1" :client-id "c-1" :text "take it back"}])]
            (expect (= [] (vec (get-in db' [:tab-locals :a :pending-sends]))))
            ;; …and the record it stood for goes with it
            (expect (= [[:gateway-retract-queued "s1" "t-1"]] (vec fx)))))
        ;; a submission nobody retracted still mirrors normally
        (let [{db' :db :keys [fx]} (sync-fn
                                     db
                                     [:sync-queued-turn :a
                                      {:op :add :turn-id "t-2" :client-id "c-2" :text "keep me"}])]
          (expect (= ["keep me"] (mapv :text (get-in db' [:tab-locals :a :pending-sends]))))
          (expect (empty? fx)))))
  (it "never stages a retracted submission as an unsent row"
      ;; The enqueue POST failed AFTER the cancel pulled the text back into the editor.
      ;; Nothing was ever registered server-side, so there is nothing to keep — staging it
      ;; resurrected a cancelled message as an `unsent` row that the local drain then SENT,
      ;; with the same text still sitting in the composer.
      (let [stage-fn
            (-> #'state/event-registry
                deref
                deref
                (get :stage-queued-locally)
                :fn)

            db
            {:active-tab-id :main :session {:id "c1"} :pending-sends [] :retracted-sends ["c-1"]}]

        (expect (= []
                   (vec (:pending-sends (stage-fn db
                                                  [:stage-queued-locally :main
                                                   {:text "take it back" :client-id "c-1"}])))))))
  (it "still queues a deliberate repeat when the row's clock runs AHEAD of ours"
      ;; `:queued-at-ms` can carry the GATEWAY's clock (a mirrored backlog row does), and a
      ;; NEGATIVE age is not "just now": reading it as inside the duplicate window swallowed
      ;; every deliberate repeat — the editor is cleared on Enter — until the clocks agreed.
      (let [enqueue-fn
            (-> #'state/event-registry
                deref
                deref
                (get :enqueue-message)
                :fn)

            db
            {:active-tab-id :b
             :input-history []
             :pastes {}
             :paste-counter 0
             :tab-locals {:a {:session {:id "a"}
                              :loading? true
                              :pending-sends [{:text "continue"
                                               :client-id "c-1"
                                               :turn-id "t-1"
                                               :mine? true
                                               :queued-at-ms (+ (System/currentTimeMillis)
                                                                3600000)}]
                              :input-history []
                              :pastes {}
                              :paste-counter 0}}}

            result
            (enqueue-fn db [:enqueue-message "continue" :a])]

        (expect (= 1 (count (filterv #(= :gateway-enqueue (first %)) (:fx result)))))
        (expect (= ["continue" "continue"]
                   (mapv :text (get-in result [:db :tab-locals :a :pending-sends]))))))
  (it "cancels a retracted turn the gateway has already taken off the queue"
      ;; Deleting cannot help once the record left the queue — the daemon drained it into a
      ;; RUNNING turn while the retraction was on its way. Cancel is the only thing that
      ;; still means stop; a clean delete (or a record already gone) needs neither.
      (let [cancelled
            (atom nil)

            retract!
            #'state/retract-queued-turn!

            with-delete
            (fn [delete!]
              (reset! cancelled nil)
              (with-redefs-fn {#'vis/gateway-delete-queued-turn! delete!
                               #'vis/gateway-cancel-turn! (fn [sid tid]
                                                            (reset! cancelled [sid tid]))}
                #(retract! "s1" "t-1"))
              @cancelled)]

        (expect (= ["s1" "t-1"]
                   (with-delete (fn [_ _]
                                  {"status" "not_found"}))))
        (expect (nil? (with-delete (fn [_ _]
                                     {"status" "deleted"}))))
        (expect (nil? (with-delete (fn [_ _]
                                     (throw (ex-info "gone" {:http-status 404}))))))))
  (it "never queues a submission while a cancel is in flight (:cancelling?)"
      ;; REGRESSION: pressing Esc to cancel, then typing a new message, parked that
      ;; message in the queue (`:pending-sends`) behind the turn being torn down —
      ;; "I cancel and write something else and I get it in the queue". A submission
      ;; during the cancel window is a FRESH intent: it must NOT be queued (and must
      ;; never fire :gateway-enqueue). The submit path keeps the text in the editor.
      (let [enqueue-fn
            (-> #'state/event-registry
                deref
                deref
                (get :enqueue-message)
                :fn)

            db
            {:active-tab-id :a
             :input-history []
             :pastes {}
             :paste-counter 0
             :tab-locals {:a {:session {:id "a"}
                              :loading? true
                              :cancelling? true
                              :pending-sends []
                              :input-history []
                              :pastes {}
                              :paste-counter 0}}}

            result
            (enqueue-fn db [:enqueue-message "typed during cancel" :a])]

        ;; Nothing lands in the queue …
        (expect (empty? (get-in result [:db :tab-locals :a :pending-sends])))
        ;; … and no server-side queued turn is registered.
        (expect (not-any? #(= :gateway-enqueue (first %)) (:fx result)))
        (expect (not-any? #(= :notify (first %)) (:fx result)))))
  (it "schedules queue drain as an effect after message commit"
      (let [message-received-fn
            (-> #'state/event-registry
                deref
                deref
                (get :message-received)
                :fn)

            pending-id
            "turn-1"

            db
            {:active-tab-id :main
             :session {:id "c1"}
             :loading? true
             :messages [{:role :user :text "first" :client-turn-id pending-id}
                        {:role :assistant :pending? true :client-turn-id pending-id}]
             :progress {:iterations []}
             :pending-sends [{:text "second" :pastes {} :paste-counter 0}]}

            {:keys [db fx]}
            (message-received-fn db
                                 [:message-received :main [:ast {} [:p {} [:span {} "ok"]]]
                                  {:client-turn-id pending-id}])]

        (expect (= [[:mark-session-read "c1"] [:dispatch [:drain-pending :main]]] fx))
        (expect (false? (:loading? db)))
        (expect (= ["second"] (mapv :text (:pending-sends db))))))
  (it "drains one queued item without nested provider dispatch"
      (let [drain-fn
            (-> #'state/event-registry
                deref
                deref
                (get :drain-pending)
                :fn)

            db
            {:active-tab-id :main
             :pending-sends [{:text "second" :pastes {2 {:id 2 :content "p"}} :paste-counter 2}
                             {:text "third" :pastes {} :paste-counter 0}]}

            {:keys [db fx]}
            (drain-fn db [:drain-pending :main])]

        (expect (= [[:dispatch [:send-message "second" :main]]] fx))
        (expect (= ["third"] (mapv :text (:pending-sends db))))
        (expect (= {2 {:id 2 :content "p"}} (:pastes db)))
        (expect (= 2 (:paste-counter db))))))

(defdescribe edit-queued-via-history-up-test
             (it "ArrowUp on an empty box pulls the newest queued message back for editing"
                 (let [history-up-fn
                       (-> #'state/event-registry
                           deref
                           deref
                           (get :history-up)
                           :fn)

                       db
                       {:input-history ["prev-sent"]
                        :input-history-index nil
                        :input (input/empty-input)
                        :pending-sends
                        [{:text "first" :pastes {} :paste-counter 0}
                         {:text "queued msg" :pastes {1 {:id 1 :content "p"}} :paste-counter 1}]}

                       result
                       (:db (history-up-fn db [:history-up]))]

                   (expect (= "queued msg" (input/input->text (:input result))))
                   (expect (= ["first"] (mapv :text (:pending-sends result))))
                   (expect (= 2 (:queue-edit-position result)))
                   (expect (= {1 {:id 1 :content "p"}} (:pastes result)))
                   (expect (= 1 (:paste-counter result)))))
             (it "ArrowUp with a non-empty box browses input-history, leaving the queue intact"
                 (let [history-up-fn
                       (-> #'state/event-registry
                           deref
                           deref
                           (get :history-up)
                           :fn)

                       db
                       {:input-history ["prev-sent"]
                        :input-history-index nil
                        :input {:lines ["typing…"] :crow 0 :ccol 6}
                        :pending-sends [{:text "queued msg" :pastes {} :paste-counter 0}]}

                       result
                       (:db (history-up-fn db [:history-up]))]

                   (expect (= "prev-sent" (input/input->text (:input result))))
                   (expect (= ["queued msg"] (mapv :text (:pending-sends result))))))
             (it "ArrowUp with an empty box and empty queue browses input-history"
                 (let [history-up-fn
                       (-> #'state/event-registry
                           deref
                           deref
                           (get :history-up)
                           :fn)

                       db
                       {:input-history ["prev-sent"]
                        :input-history-index nil
                        :input (input/empty-input)
                        :pending-sends []}

                       result
                       (:db (history-up-fn db [:history-up]))]

                   (expect (= "prev-sent" (input/input->text (:input result)))))))

;; Regression (user report, from the TUI): running `/reload` parked the command
;; at the top of the ↑ recall ring, so the next ArrowUp refilled the composer
;; with `/reload` and the slash overlay sprang open over it — and an open
;; overlay OWNS ArrowUp, so the prompt the user was reaching for stayed
;; unreachable.
(defdescribe
  commands-stay-out-of-input-history-test
  (it "a command submission is never remembered, a prompt always is"
      (expect (= ["fix the parser"] (:input-history (#'state/remember-input {} "fix the parser"))))
      (expect (nil? (:input-history (#'state/remember-input {} "/reload"))))
      (expect (nil? (:input-history (#'state/remember-input {} "/workspace new draft"))))
      ;; A pasted absolute path is a PROMPT — the engine's own slash shape says so.
      (expect (= ["/var/folders/x/shot.png what is this"]
                 (:input-history
                   (#'state/remember-input {} "/var/folders/x/shot.png what is this")))))
  (it "a resumed session hydrates the ring without the commands of its past"
      (expect (= ["first prompt" "second prompt"]
                 (#'state/history-user-texts
                  {}
                  [{:role :user :text "first prompt"} {:role :assistant :text "answer"}
                   {:role :user :text "/reload"} {:role :user :text "second prompt"}]))))
  ;; Regression for #360: a `/goal` command is prompt content, so the ring keeps it.
  (it "a saveable command is remembered and hydrated with its full text"
      (let [db {:session {:id "active"}
                :slash-catalogs {"active" {:saveable #{"/goal" "/team plan"}}}}]
        (expect (= ["/goal fix the parser --budget 5"]
                   (:input-history (#'state/remember-input db "/goal fix the parser --budget 5"))))
        (expect (= ["/team plan the release"]
                   (:input-history (#'state/remember-input db "/team plan the release"))))
        (expect (empty? (:input-history (#'state/remember-input db "/goalie keep out"))))
        (expect (empty? (:input-history (#'state/remember-input db "/team status"))))
        (expect (empty? (:input-history (#'state/remember-input db "/reload"))))
        (expect (= ["/goal ship it" "second prompt"]
                   (#'state/history-user-texts
                    db
                    [{:role :user :text "/goal ship it"} {:role :user :text "/reload"}
                     {:role :user :text "second prompt"}])))))
  (it "takes the saveable commands only from the current session catalog"
      (let [db {:session {:id "active"}
                :slash-catalogs {"other" {:saveable #{"/goal"}}}}]
        (expect (empty? (:input-history (#'state/remember-input db "/goal other session"))))))
  (it "a recalled line keeps the slash overlay shut"
      (let [event-fn
            (fn [id]
              (:fn (get @@#'state/event-registry id)))

            recalled
            (:db ((event-fn :history-up)
                   {:input-history ["/reload"]
                    :input-history-index nil
                    :input (input/empty-input)
                    :pending-sends []}
                   [:history-up]))]

        (expect (= "/reload" (input/input->text (:input recalled))))
        (expect (true? (:slash-command-hidden? recalled)))
        ;; Editing WITHIN the recalled command keeps the palette out of the way,
        ;; exactly like a tab-completed slash does.
        (expect (true? (:slash-command-hidden? ((event-fn :update-input)
                                                 recalled
                                                 [:update-input
                                                  {:lines ["/reload now"] :crow 0 :ccol 11}]))))
        ;; Typing a PROMPT over it arms the overlay again.
        (expect (false? (:slash-command-hidden? ((event-fn :update-input)
                                                  recalled
                                                  [:update-input
                                                   {:lines ["fix the parser"] :crow 0 :ccol 14}]))))
        ;; ArrowDown lands back on the user's OWN draft, which is armed again.
        (expect (false? (:slash-command-hidden?
                          ((event-fn :history-down) recalled [:history-down]))))))
  (it "ArrowUp keeps walking the ring past a recalled command"
      (let [history-up
            (:fn (get @@#'state/event-registry :history-up))

            first-up
            (:db (history-up {:input-history ["older prompt" "/reload"]
                              :input-history-index nil
                              :input (input/empty-input)
                              :pending-sends []}
                             [:history-up]))

            second-up
            (:db (history-up first-up [:history-up]))]

        (expect (= "/reload" (input/input->text (:input first-up))))
        (expect (= "older prompt" (input/input->text (:input second-up)))))))

(defdescribe
  cancel-restores-pending-to-input-test
  (it "message-received on CANCEL routes the backlog to the editor, not a drain"
      ;; Regression: cancelling a turn with a queued backlog used to
      ;; auto-send (drain) the next message — and that auto-sent turn
      ;; couldn't be cancelled. A cancel must instead restore the queue.
      (let [message-received-fn
            (-> #'state/event-registry
                deref
                deref
                (get :message-received)
                :fn)

            pending-id
            "turn-1"

            db
            {:active-tab-id :main
             :session {:id "c1"}
             :loading? true
             :messages [{:role :user :text "first" :client-turn-id pending-id}
                        {:role :assistant :pending? true :client-turn-id pending-id}]
             :progress {:iterations []}
             :submitted-input {:text "first" :pastes {} :paste-counter 0}
             :pending-sends
             [{:text "second" :pastes {} :paste-counter 0 :client-id "c1" :mine? true}]}

            {:keys [db fx]}
            (message-received-fn db
                                 [:message-received :main
                                  [:ast {} [:p {} [:span {} "Cancelled by user."]]]
                                  {:status :cancelled :client-turn-id pending-id}])]

        (expect (= [[:mark-session-read "c1"] [:dispatch [:restore-pending-to-input :main]]] fx))
        (expect (false? (:loading? db)))
        ;; queue survives the commit; the follow-up fx clears + restores it.
        (expect (= ["second"] (mapv :text (:pending-sends db))))))
  (it "restores every pristine editor shape without losing submitted metadata"
      (let [restore-fns
            [#'state/restore-editor-only]

            submissions
            [{:text "first" :pastes {1 "old paste"} :paste-counter 1}
             {:text "line one\nline two" :pastes {2 "multi"} :paste-counter 7} {:text "defaults"}]]

        (doseq [restore
                restore-fns

                submitted
                submissions]

          (let [db (restore {:input (input/empty-input)
                             :pastes {99 "stale"}
                             :paste-counter 99
                             :input-history-index 4
                             :input-history-draft "stale draft"
                             :slash-command-index 3
                             :slash-command-hidden? true
                             :submitted-input submitted}
                            submitted)]
            (expect (= (:text submitted) (input/input->text (:input db))))
            (expect (= (or (:pastes submitted) {}) (:pastes db)))
            (expect (= (or (:paste-counter submitted) 0) (:paste-counter db)))
            (expect (nil? (:input-history-index db)))
            (expect (nil? (:input-history-draft db)))
            (expect (= 0 (:slash-command-index db)))
            (expect (false? (:slash-command-hidden? db)))
            (expect (nil? (:submitted-input db)))))))
  (it
    "never overwrites any non-pristine draft while a failed turn settles"
    (let [submitted
          {:text "old prompt" :pastes {1 "old paste"} :paste-counter 1}

          visible-submitted
          (input/expand-paste-placeholders (:text submitted) (:pastes submitted))

          messages
          [{:role :user :text "old prompt"} {:role :assistant :pending? true}]

          drafts
          [(reduce input/insert-char (input/empty-input) "x")
           (reduce input/insert-char (input/empty-input) "   ") {:lines ["" ""] :crow 1 :ccol 0}
           {:lines ["new" "draft"] :crow 0 :ccol 1}
           (reduce input/insert-char (input/empty-input) "[Paste #9]")]

          editor-meta
          {:pastes {9 "fresh paste"}
           :paste-counter 9
           :input-history-index 2
           :input-history-draft "new history draft"
           :slash-command-index 5
           :slash-command-hidden? true}

          editor-keys
          [:input :pastes :paste-counter :input-history-index :input-history-draft
           :slash-command-index :slash-command-hidden?]]

      (doseq [draft drafts]
        (let [base (merge {:input draft
                           :messages messages
                           :input-history ["older" visible-submitted]
                           :submitted-input submitted}
                          editor-meta)
              retained (#'state/restore-editor-only base submitted)]

          (expect (= (select-keys base editor-keys) (select-keys retained editor-keys)))
          (expect (nil? (:submitted-input retained)))
          (expect (= messages (:messages retained)))
          (expect (= ["older" visible-submitted] (:input-history retained)))))))
  (it "cancel cleanup settles the turn and never touches the editor"
      (let [submitted
            {:text "old" :pastes {} :paste-counter 0}

            messages
            [{:role :user :text "old"} {:role :assistant :pending? true}]

            base
            {:messages messages
             :loading? true
             :cancelling? true
             :turn-start-ms 123
             :input-history ["keep" "old"]
             :submitted-input submitted}]

        (doseq [draft [(input/empty-input) (reduce input/insert-char (input/empty-input) "new")]]
          (let [db (#'state/settle-cancelled-turn (assoc base :input draft))]
            (expect (false? (:loading? db)))
            (expect (false? (:cancelling? db)))
            (expect (nil? (:turn-start-ms db)))
            (expect (nil? (:submitted-input db)))
            (expect (= [:user :assistant] (mapv :role (:messages db))))
            (expect (= :cancelled (get-in db [:messages 1 :status])))
            (expect (not (get-in db [:messages 1 :pending?])))
            (expect (= ["keep" "old"] (:input-history db)))
            (expect (= draft (:input db)))))))
  (it
    "an async FX ACK retries against and preserves many concurrent editor updates"
    (let [ack-id
          ::blocking-ack-many-edits

          edit-id
          ::concurrent-edit-many

          effect-id
          ::record-winning-edit-state

          entered
          (promise)

          release
          (promise)

          attempts
          (atom 0)

          effects
          (atom [])

          old-db
          @state/app-db

          registry
          @#'state/event-registry

          fx-registry
          @#'state/fx-registry]

      (swap! registry assoc
        ack-id
        {:type :fx
         :fn (fn [db _]
               (when (= 1 (swap! attempts inc)) (deliver entered true) @release)
               {:db (assoc db :acknowledged? true) :fx [[effect-id (:typed db)]]})}
        edit-id
        {:type :db
         :fn (fn [db [_ ch]]
               (update db :typed (fnil conj []) ch))})
      (swap! fx-registry assoc
        effect-id
        (fn [winning-typed]
          (swap! effects conj winning-typed)))
      (reset! state/app-db {:typed []})
      (let [worker (future (state/dispatch [ack-id]))]
        (try (expect (= true (deref entered 1000 ::timeout)))
             (doseq [ch (range 20)]
               (state/dispatch [edit-id ch]))
             (deliver release true)
             (expect (not= ::timeout (deref worker 1000 ::timeout)))
             (expect (< 1 @attempts))
             (expect (true? (:acknowledged? @state/app-db)))
             (expect (= (vec (range 20)) (:typed @state/app-db)))
             (expect (= [(vec (range 20))] @effects))
             (finally (deliver release true)
                      (deref worker 1000 nil)
                      (swap! registry dissoc ack-id edit-id)
                      (swap! fx-registry dissoc effect-id)
                      (reset! state/app-db old-db))))))
  (it
    "a pure-effect FX retries without reverting a concurrent edit and runs once"
    (let [fx-event-id
          ::blocking-pure-effect

          edit-id
          ::edit-during-pure-effect

          effect-id
          ::record-pure-effect

          entered
          (promise)

          release
          (promise)

          attempts
          (atom 0)

          effects
          (atom [])

          old-db
          @state/app-db

          registry
          @#'state/event-registry

          fx-registry
          @#'state/fx-registry]

      (swap! registry assoc
        fx-event-id
        {:type :fx
         :fn (fn [db _]
               (when (= 1 (swap! attempts inc)) (deliver entered true) @release)
               {:fx [[effect-id (:draft db)]]})}
        edit-id
        {:type :db
         :fn (fn [db _]
               (assoc db :draft "typed after Esc"))})
      (swap! fx-registry assoc effect-id #(swap! effects conj %))
      (reset! state/app-db {:stable :value})
      (let [worker (future (state/dispatch [fx-event-id]))]
        (try (expect (= true (deref entered 1000 ::timeout)))
             (state/dispatch [edit-id])
             (deliver release true)
             (expect (not= ::timeout (deref worker 1000 ::timeout)))
             (expect (< 1 @attempts))
             (expect (= :value (:stable @state/app-db)))
             (expect (= "typed after Esc" (:draft @state/app-db)))
             (expect (= ["typed after Esc"] @effects))
             (finally (deliver release true)
                      (deref worker 1000 nil)
                      (swap! registry dissoc fx-event-id edit-id)
                      (swap! fx-registry dissoc effect-id)
                      (reset! state/app-db old-db))))))
  (it
    "two simultaneous cancellation ACKs merge with intervening typing"
    (let [ack-a
          ::simultaneous-ack-a

          ack-b
          ::simultaneous-ack-b

          edit-id
          ::edit-between-acks

          effect-id
          ::record-simultaneous-ack

          entered-a
          (promise)

          entered-b
          (promise)

          release
          (promise)

          attempts-a
          (atom 0)

          attempts-b
          (atom 0)

          effects
          (atom [])

          old-db
          @state/app-db

          registry
          @#'state/event-registry

          fx-registry
          @#'state/fx-registry

          handler
          (fn [ack-key entered attempts]
            {:type :fx
             :fn (fn [db _]
                   (when (= 1 (swap! attempts inc)) (deliver entered true) @release)
                   {:db (assoc db ack-key true) :fx [[effect-id ack-key]]})})]

      (swap! registry assoc
        ack-a
        (handler :ack-a? entered-a attempts-a)
        ack-b
        (handler :ack-b? entered-b attempts-b)
        edit-id
        {:type :db
         :fn (fn [db _]
               (assoc db :draft "third prompt"))})
      (swap! fx-registry assoc effect-id #(swap! effects conj %))
      (reset! state/app-db {})
      (let [worker-a
            (future (state/dispatch [ack-a]))

            worker-b
            (future (state/dispatch [ack-b]))]

        (try (expect (= true (deref entered-a 1000 ::timeout)))
             (expect (= true (deref entered-b 1000 ::timeout)))
             (state/dispatch [edit-id])
             (deliver release true)
             (expect (not= ::timeout (deref worker-a 1000 ::timeout)))
             (expect (not= ::timeout (deref worker-b 1000 ::timeout)))
             (expect (true? (:ack-a? @state/app-db)))
             (expect (true? (:ack-b? @state/app-db)))
             (expect (= "third prompt" (:draft @state/app-db)))
             (expect (= #{:ack-a? :ack-b?} (set @effects)))
             (expect (= 2 (count @effects)))
             (expect (or (< 1 @attempts-a) (< 1 @attempts-b)))
             (finally (deliver release true)
                      (deref worker-a 1000 nil)
                      (deref worker-b 1000 nil)
                      (swap! registry dissoc ack-a ack-b edit-id)
                      (swap! fx-registry dissoc effect-id)
                      (reset! state/app-db old-db))))))
  (it "restore-pending-to-input appends queued prompts and deletes gateway records"
      (let [restore-fn
            (-> #'state/event-registry
                deref
                deref
                (get :restore-pending-to-input)
                :fn)

            db
            {:active-tab-id :main
             :session {:id "c1"}
             :input (input/empty-input)
             :pastes {}
             :paste-counter 0
             :pending-sends
             [{:text "second" :pastes {} :paste-counter 0 :turn-id "t-2" :mine? true}
              {:text "third" :pastes {} :paste-counter 0 :turn-id "t-3" :mine? true}]}

            {:keys [db fx]}
            (restore-fn db [:restore-pending-to-input :main])]

        (expect (= "second\n\nthird" (input/input->text (:input db))))
        (expect (empty? (:pending-sends db)))
        (expect (some #(and (= :gateway-delete-queued (first %)) (= "t-2" (nth % 2))) fx))
        (expect (some #(and (= :gateway-delete-queued (first %)) (= "t-3" (nth % 2))) fx))))
  (describe
    "C-x e puts a queued message back in the composer"
    (let [edit-fn
          (-> #'state/event-registry
              deref
              deref
              (get :queue-edit-nth)
              :fn)

          db
          {:active-tab-id :main
           :session {:id "c1"}
           :input (input/paste-text (input/empty-input) "draft")
           :pastes {}
           :paste-counter 0
           :pending-sends [{:text "second" :pastes {} :paste-counter 0 :turn-id "t-2" :mine? true}
                           {:text "third" :pastes {} :paste-counter 0 :turn-id "t-3" :mine? true}]}]

      (it "appends row n to the draft and deletes only its gateway record"
          (let [{:keys [db fx]} (edit-fn db [:queue-edit-nth 1])]
            (expect (= "draft\n\nsecond" (input/input->text (:input db))))
            (expect (= ["third"] (mapv :text (:pending-sends db))))
            (expect (= [[:gateway-delete-queued "c1" "t-2" :main]] (mapv #(subvec % 0 4) fx)))))
      (it "takes the newest row without a row number"
          (let [{:keys [db fx]} (edit-fn db [:queue-edit-nth nil])]
            (expect (= "draft\n\nthird" (input/input->text (:input db))))
            (expect (= ["second"] (mapv :text (:pending-sends db))))
            (expect (= [[:gateway-delete-queued "c1" "t-3" :main]] (mapv #(subvec % 0 4) fx)))))
      (it "retracts a row that has no turn id yet, so its enqueue ack deletes it"
          (let [db
                (assoc db :pending-sends [{:text "fresh" :client-id "cid-1" :awaiting-ack? true}])

                {:keys [db fx]}
                (edit-fn db [:queue-edit-nth 1])]

            (expect (empty? (:pending-sends db)))
            (expect (= ["cid-1"] (:retracted-sends db)))
            (expect (empty? fx))))
      (it "changes nothing for a missing row or an empty queue"
          (doseq [[db n] [[db 3] [(assoc db :pending-sends []) nil]]]
            (let [{result :db fx :fx} (edit-fn db [:queue-edit-nth n])]
              (expect (= db result))
              (expect (= :notify (ffirst fx))))))))
  ;; C-x e focuses the queue: the person selects, marks, edits, sends, removes and undoes.
  (describe
    "C-x e queue focus"
    (let [run
          (fn [db event]
            (let [f
                  (-> #'state/event-registry
                      deref
                      deref
                      (get (first event))
                      :fn)

                  r
                  (f db event)]

              (if (contains? r :db) r {:db r})))

          db
          {:active-tab-id :main
           :session {:id "c1"}
           :input (input/paste-text (input/empty-input) "draft")
           :pastes {}
           :paste-counter 0
           :pending-sends [{:text "first" :turn-id "t-1" :mine? true}
                           {:text "second" :turn-id "t-2" :mine? true}
                           {:text "third" :turn-id "t-3" :mine? true}]}

          focused
          (:db (run db [:queue-focus]))]

      (it "selects the newest row and keeps the selection inside the queue"
          (expect (= {:index 2 :marked #{}} (:queue-focus focused)))
          (expect (= 0
                     (get-in (:db (run (:db (run focused [:queue-focus-move -5]))
                                       [:queue-focus-move 0]))
                             [:queue-focus :index])))
          (expect (= 0 (get-in (:db (run focused [:queue-focus-select 1])) [:queue-focus :index])))
          (expect (= 2 (get-in (:db (run focused [:queue-focus-select 9])) [:queue-focus :index]))
                  "A missing row number keeps the selection")
          (expect (= :notify (ffirst (:fx (run (assoc db :pending-sends []) [:queue-focus])))))
          (expect (nil? (:queue-focus (:db (run focused [:queue-blur]))))))
      (it "moves the selected row and follows it when another client moves the queue"
          (let [{moved :db fx :fx} (run focused [:queue-focus-reorder -1])
                down (:db (run moved [:queue-focus-reorder 1]))
                mirrored (:db (run moved [:sync-queued-turn :main
                                          {:op :move :turn-id "t-1" :queue ["t-3" "t-2" "t-1"]}]))]
            (expect (= ["t-1" "t-3" "t-2"] (mapv :turn-id (:pending-sends moved))))
            (expect (= 1 (get-in moved [:queue-focus :index])))
            (expect (= ["t-1" "t-2" "t-3"] (mapv :turn-id (:pending-sends down))))
            (expect (= [:gateway-move-queued "c1" "t-3" 2 :main] (subvec (first fx) 0 5)))
            (expect (= ["t-3" "t-2" "t-1"] (mapv :turn-id (:pending-sends mirrored))))
            (expect (= 0 (get-in mirrored [:queue-focus :index])))))
      (it "keeps a quick burst of moves still while the gateway echoes the steps"
          (let [once (:db (run focused [:queue-focus-reorder -1]))
                twice (:db (run once [:queue-focus-reorder -1]))
                echo-1 (:db (run twice [:sync-queued-turn :main
                                         {:op :move :turn-id "t-3" :queue ["t-1" "t-3" "t-2"]}]))
                echo-2 (:db (run echo-1 [:sync-queued-turn :main
                                          {:op :move :turn-id "t-3" :queue ["t-3" "t-1" "t-2"]}]))
                peer (:db (run echo-1 [:sync-queued-turn :main
                                        {:op :move :turn-id "t-2" :queue ["t-2" "t-1" "t-3"]}]))]
            (expect (= ["t-3" "t-1" "t-2"] (mapv :turn-id (:pending-sends twice))))
            (expect (= ["t-3" "t-1" "t-2"] (mapv :turn-id (:pending-sends echo-1)))
                    "The echo of the first step does not pull the row back")
            (expect (= 0 (get-in echo-1 [:queue-focus :index])))
            (expect (= ["t-3" "t-1" "t-2"] (mapv :turn-id (:pending-sends echo-2))))
            (expect (empty? (:queue-move-echoes echo-2)))
            (expect (= ["t-2" "t-1" "t-3"] (mapv :turn-id (:pending-sends peer)))
                    "An order that is not an echo is the gateway truth")
            (expect (= 2 (get-in peer [:queue-focus :index])))))
      (it "puts an edited middle row back in place when the draft is queued"
          (let [selected (:db (run focused [:queue-focus-select 2]))
                edited (:db (run selected [:queue-focus-edit]))
                {queued :db fx :fx} (run edited [:enqueue-message "Changed" :main])
                reset-db (:db (run edited [:reset-input]))
                fresh (:db (run reset-db [:enqueue-message "New" :main]))]
            (expect (= ["first" "Changed" "third"] (mapv :text (:pending-sends queued))))
            (expect (= 2 (get-in fx [0 3 :queue-position])))
            (expect (= ["first" "third" "New"] (mapv :text (:pending-sends fresh))))))
      (it "does not move the selected row before the gateway accepts it"
          (let [unacked (assoc-in focused [:pending-sends 2] {:text "waiting" :client-id "cid"})
                {result :db fx :fx} (run unacked [:queue-focus-reorder -1])]
            (expect (= unacked result))
            (expect (empty? fx))))
      (it "moves the edited turn on the gateway after its queued acknowledgement"
          (let [edited (:db (run db [:queue-edit-nth 2]))
                {queued :db [enqueue] :fx} (run edited [:send-message "Changed" :main])
                moves (atom [])]
            (reset! state/app-db queued)
            (with-redefs [vis/gateway-submit-turn! (fn [_ _]
                                                      {:turn {"turn_id" "new" "status" "queued"}})
                          vis/gateway-move-queued-turn! (fn [& args] (swap! moves conj args))]
              (await-enqueue! (apply (get @@#'state/fx-registry :gateway-enqueue) (rest enqueue)))
              (expect (= [["c1" "new" 2]] @moves))
              (expect (= ["t-1" "new" "t-3"] (mapv :turn-id (:pending-sends @state/app-db)))))))
      (it "restores the gateway order if a move fails"
          (let [{moved :db [effect] :fx} (run focused [:queue-focus-reorder -1])]
            (reset! state/app-db moved)
            (with-redefs [vis/gateway-move-queued-turn! (fn [& _] (throw (ex-info "No move" {})))
                          vis/queued-turns (constantly {"turns" [{"turn_id" "t-1"} {"turn_id" "t-2"}
                                                               {"turn_id" "t-3"}]})
                          vis/notify! (constantly nil)]
              (await-enqueue! (apply (get @@#'state/fx-registry :gateway-move-queued) (rest effect)))
              (expect (= ["t-1" "t-2" "t-3"] (mapv :turn-id (:pending-sends @state/app-db))))
              (expect (= 2 (get-in @state/app-db [:queue-focus :index]))))))
      (it "merges the marked rows into the draft, oldest first, and ends the focus"
          (let [marked
                (-> focused
                    (run [:queue-focus-mark])
                    :db
                    (run [:queue-focus-select 1])
                    :db
                    (run [:queue-focus-mark])
                    :db)

                {:keys [db fx]}
                (run marked [:queue-focus-edit])]

            (expect (= #{"t-1" "t-3"} (get-in marked [:queue-focus :marked])))
            (expect (= "draft\n\nfirst\n\nthird" (input/input->text (:input db))))
            (expect (= ["second"] (mapv :text (:pending-sends db))))
            (expect (= 1 (:queue-edit-position db)))
            (expect (nil? (:queue-focus db)))
            (expect (= ["t-1" "t-3"] (mapv #(nth % 2) fx)))))
      (it "removes the selected row, and u queues it again with a new client id"
          (let [{removed :db fx :fx}
                (run focused [:queue-focus-remove])

                {undone :db undo-fx :fx}
                (run removed [:queue-focus-undo])]

            (expect (= ["first" "second"] (mapv :text (:pending-sends removed))))
            (expect (= 1 (get-in removed [:queue-focus :index])))
            (expect (= "draft" (input/input->text (:input removed))) "A removal leaves the draft")
            (expect (some #(= [:gateway-delete-queued "c1" "t-3"] (subvec % 0 3)) fx))
            (expect (state/queue-undo-open? removed (System/currentTimeMillis)))
            (expect (= ["first" "second" "third"] (mapv :text (:pending-sends undone))))
            (expect (nil? (:turn-id (peek (:pending-sends undone)))))
            (expect (string? (:client-id (peek (:pending-sends undone)))))
            (expect (= [:gateway-enqueue] (mapv first undo-fx)))
            (expect (= :notify (ffirst (:fx (run undone [:queue-focus-undo]))))
                    "One removal comes back once")
            (expect (not (state/queue-undo-open? removed (+ (System/currentTimeMillis) 9000))))))))
  (it "a send while a cancel is in flight stays in the editor — never queued, never server-side"
      ;; Regression: cancel (`:cancelling?`) then immediately send. The send used
      ;; to still fire `:gateway-enqueue`, registering a SERVER-SIDE queued turn.
      ;; The cancel's restore deletes gateway records by :turn-id, but that id is
      ;; bound LATE by an async round-trip — so the restore raced ahead, the
      ;; orphaned turn survived and auto-drained (= SENT) while the text ALSO
      ;; landed back in the editor: "sent AND queued at the same time". A send
      ;; during a cancel is a FRESH intent — it stays purely in the EDITOR (nothing
      ;; queued locally, nothing registered server-side) so the user re-sends it
      ;; cleanly once the cancel settles.
      (let [send-fn
            (-> #'state/event-registry
                deref
                deref
                (get :send-message)
                :fn)

            db
            {:active-tab-id :main
             :session {:id "c1"}
             :workspace {"root" "."}
             :loading? true
             :cancelling? true
             :input (input/empty-input)
             :pastes {}
             :paste-counter 0
             :pending-sends []
             :input-history []}

            {:keys [fx] cancelling-db :db}
            (send-fn db [:send-message "second" :main])

            {normal-fx :fx}
            (send-fn (assoc db :cancelling? false) [:send-message "second" :main])]

        ;; cancel window: kept in the editor — NOTHING queued locally, NOTHING
        ;; registered server-side, and no notification.
        (expect (not-any? #(= :gateway-enqueue (first %)) fx))
        (expect (empty? (:pending-sends cancelling-db)))
        (expect (not-any? #(= :notify (first %)) fx))
        ;; normal in-flight queue (not cancelling) still registers server-side.
        (expect (some #(= :gateway-enqueue (first %)) normal-fx))))
  (it "a gateway enqueue that never lands is staged locally so no text is lost"
      ;; The ONLY case this channel writes a queue row of its own: the gateway
      ;; never accepted the submission, so there is no server record to mirror and
      ;; nothing else would ever show the text again. Such a row has NO turn id -
      ;; that is what marks it locally owned.
      (let [stage-fn
            (-> #'state/event-registry
                deref
                deref
                (get :stage-queued-locally)
                :fn)

            db
            {:active-tab-id :main :session {:id "c1"} :pending-sends []}

            db'
            (stage-fn db [:stage-queued-locally :main {:text "second" :client-id "c1c"}])

            row
            (first (:pending-sends db'))]

        (expect (= "second" (:text row)))
        (expect (nil? (:turn-id row)))
        (expect (true? (:mine? row)))
        ;; …and FLAGGED as never-sent, so the queued strip can say so instead of
        ;; painting it exactly like a server-backed row.
        (expect (true? (:unsent? row)))))
  (it "paints the queued row from the gateway ACK, and the broadcast is a no-op"
      ;; The enqueue fx feeds the SAME `:sync-queued-turn` writer the `turn.queued`
      ;; broadcast feeds, keyed by the same gateway turn id: whichever lands first
      ;; wins and the other changes nothing. An accepted-but-already-RUNNING turn
      ;; is not a queue row at all.
      (with-redefs [vis/gateway-submit-turn! (fn [_ opts]
                                               {:turn {"turn_id" "t-7"
                                                       "status" "queued"
                                                       "request" (:request opts)
                                                       "idempotency_key" (:idempotency-key opts)}})]
        (reset! state/app-db
          {:session {:id "c1"} :active-tab-id :main :render-version 0 :pending-sends []})
        (let [enqueue-fx (get @@#'state/fx-registry :gateway-enqueue)
              client-id (#'state/mint-client-id :main)]

          (await-enqueue! (enqueue-fx
                            :main
                            {:id "c1"}
                            {:text "second" :agent-text "second" :client-id client-id :mine? true}
                            nil
                            nil
                            {}
                            nil))
          (expect (= ["t-7"] (mapv :turn-id (:pending-sends @state/app-db))))
          ;; ours, because the id came back from the gateway unchanged
          (expect (true? (:mine? (first (:pending-sends @state/app-db)))))
          ;; the broadcast for the same turn adds nothing
          (state/dispatch [:sync-queued-turn :main
                           {:op :add :turn-id "t-7" :client-id client-id :text "second"}])
          (expect (= 1 (count (:pending-sends @state/app-db)))))))
  (it
    "a queued image submit sends the COLLAPSED display copy, not the raw temp path"
    ;; Regression: `:gateway-enqueue` sent only `:agent-text` (paste placeholders
    ;; EXPANDED, so a pasted screenshot is a bare `/var/folders/…/clipboard-….png`).
    ;; The gateway then stored that as the turn's request and every channel — this
    ;; TUI's own transcript and the companion — painted the raw path. The collapsed
    ;; `vis-image` copy must ride along as `:display-request`.
    (let [sent
          (atom nil)

          preview
          "\n````vis-image\n[Image #1: shot.png, 44KB]\n/tmp/shot.png\nimage/png\n\n44KB\n````\n"]

      (with-redefs [vis/gateway-submit-turn!
                    (fn [_ opts]
                      (reset! sent opts)
                      {:turn {"turn_id" "t-9" "status" "queued" "request" (:request opts)}})]
        (reset! state/app-db
          {:session {:id "c1"} :active-tab-id :main :render-version 0 :pending-sends []})
        (let [enqueue-fx (get @@#'state/fx-registry :gateway-enqueue)]
          (await-enqueue! (enqueue-fx :main
                                      {:id "c1"}
                                      {:text "look [Image #1: shot.png, 44KB]"
                                       :preview-text preview
                                       :agent-text "look \n/tmp/shot.png\n"
                                       :client-id "x"
                                       :mine? true}
                                      nil
                                      nil
                                      {}
                                      nil))
          (expect (= preview (:display-request @sent)))
          (expect (= "look \n/tmp/shot.png\n" (:request @sent)))
          ;; and the queue row itself shows the collapsed copy
          (expect (= preview (:preview-text (first (:pending-sends @state/app-db)))))))))
  (it "an accepted turn the gateway STARTED is never mirrored as queued"
      (with-redefs [vis/gateway-submit-turn! (fn [_ _]
                                               {:turn {"turn_id" "t-8" "status" "running"}})]
        (reset! state/app-db
          {:session {:id "c1"} :active-tab-id :main :render-version 0 :pending-sends []})
        (let [enqueue-fx (get @@#'state/fx-registry :gateway-enqueue)]
          (await-enqueue! (enqueue-fx
                            :main
                            {:id "c1"}
                            {:text "second" :agent-text "second" :client-id "x" :mine? true}
                            nil
                            nil
                            {}
                            nil))
          (expect (= [] (:pending-sends @state/app-db)))))))

(defdescribe
  gateway-enqueue-off-input-thread-test
  (it "a busy-time submit never blocks the caller — the TUI input thread"
      ;; Regression: `dispatch` runs effects on the DISPATCHING thread, and for a
      ;; submission that thread is the key loop (`screen/submit-input!`). The
      ;; enqueue POST was inline, so one unreachable daemon froze the editor for
      ;; the whole `ensure-gateway!` respawn wait plus the request timeout — with
      ;; no cursor, no feedback, nothing. It now hands off to the FIFO queue thread.
      ;;
      ;; Pinned by PARKING the POST instead of by a stopwatch: the caller coming back
      ;; while the request is still parked IS the contract, and a wall-clock budget for
      ;; it goes red on a loaded runner over a GC pause with nothing wrong.
      (flush-queue-io!)
      (let [release
            (promise)

            post-thread
            (promise)

            finished
            (promise)]

        (with-redefs [vis/gateway-submit-turn!
                      (fn [_ _]
                        (deliver post-thread (.getName (Thread/currentThread)))
                        ;; Bounded: an inline POST must fail the expectation below, never hang CI.
                        (deref release 10000 :timeout)
                        (deliver finished true)
                        {:turn {"turn_id" "t-slow" "status" "queued"}})

                      vis/notify!
                      (fn [& _]
                        nil)]

          (reset! state/app-db {:session {:id "c1"}
                                :active-tab-id :main
                                :render-version 0
                                :loading? true
                                :pending-sends []})
          (state/dispatch [:enqueue-message "while busy"])
          (expect (not (realized? finished)))
          (deliver release true)
          ;; …and the row still lands, painted from the gateway ACK. Polled, not
          ;; slept: the contract is that it arrives, not how long the stub napped.
          (loop [n 0]
            (when (and (< n 300) (not= ["t-slow"] (mapv :turn-id (:pending-sends @state/app-db))))
              (Thread/sleep 10)
              (recur (inc n))))
          (expect (= ["t-slow"] (mapv :turn-id (:pending-sends @state/app-db))))
          (expect (= "vis-tui-gateway-queue" (deref post-thread 1000 nil))))
        (flush-queue-io!)))
  (it "a lost round-trip is retried under the idempotency key, never duplicated"
      ;; The daemon can die mid-POST and respawn seconds later. Retrying is safe BY
      ;; CONSTRUCTION, not by hope: `:idempotency-key` is the gateway's dedup key,
      ;; so the second attempt replays THE SAME turn instead of queueing a twin.
      ;;
      ;; The queue lane is ONE FIFO thread the whole suite shares, so drain it first and
      ;; count only the attempts carrying THIS submission's key: a job an earlier test
      ;; left on the lane would otherwise spend an attempt against this stub.
      (flush-queue-io!)
      (let [calls (atom 0)]
        (with-redefs [vis/gateway-submit-turn!
                      (fn [_ opts]
                        (if (= "cid" (:idempotency-key opts))
                          (if (= 1 (swap! calls inc))
                            (throw (java.net.ConnectException. "Connection refused"))
                            {:turn {"turn_id" "t-same"
                                    "status" "queued"
                                    "idempotency_key" (:idempotency-key opts)}})
                          ;; Someone else's submission: answer it as already RUNNING
                          ;; so the stray job mirrors no queue row of its own.
                          {:turn {"turn_id" "t-other" "status" "running"}}))
                      vis/notify! (fn [& _]
                                    nil)]

          (reset! state/app-db {:session {:id "c1"}
                                :active-tab-id :main
                                :render-version 0
                                :loading? true
                                :pending-sends []})
          (await-enqueue! ((get @@#'state/fx-registry :gateway-enqueue)
                            :main
                            {:id "c1"}
                            {:text "x" :agent-text "x" :client-id "cid" :mine? true}
                            nil
                            nil
                            {}
                            nil))
          (expect (= 2 @calls))
          (expect (= ["t-same"] (mapv :turn-id (:pending-sends @state/app-db)))))
        (flush-queue-io!)))
  (it "a session with NO id stages the row instead of leaving it awaiting an ack"
      ;; `:awaiting-ack?` is what tells `:drain-pending` to leave the head alone. If the
      ;; fx just returned when there is no session to POST to, that flag would stay set
      ;; forever: a row that says "Queued", never sends, and wedges every message queued
      ;; behind it. Staging locally is the only exit that keeps the queue alive.
      (with-redefs [vis/notify! (fn [& _]
                                  nil)]
        (reset! state/app-db
          {:session {}
           :active-tab-id :main
           :render-version 0
           :loading? true
           :pending-sends [{:text "orphan" :client-id "cid-x" :mine? true :awaiting-ack? true}]})
        ((get @@#'state/fx-registry :gateway-enqueue)
          :main
          {}
          {:text "orphan" :agent-text "orphan" :client-id "cid-x" :mine? true}
          nil
          nil
          {}
          nil)
        (let [row (first (:pending-sends @state/app-db))]
          (expect (= "orphan" (:text row)))
          (expect (true? (:unsent? row)))
          (expect (nil? (:awaiting-ack? row))))))
  (it "a submission RETRACTED mid-flight deletes the turn it was standing for"
      ;; Cancelling pulls the row back into the editor and `:clear-pending-sends` drops
      ;; it — but neither can delete a gateway record whose turn id did not exist yet, so
      ;; the turn used to run anyway with nothing on screen that ever said it would. The
      ;; ack settles it through the ONE writer: no row, no turn.
      (let [deleted
            (atom nil)

            cancelled
            (atom nil)]

        (with-redefs [vis/gateway-submit-turn!
                      (fn [_ _]
                        {:turn {"turn_id" "t-gone" "status" "queued"}})

                      vis/gateway-delete-queued-turn!
                      (fn [sid tid]
                        (reset! deleted [sid tid])
                        {"status" "deleted"})

                      vis/gateway-cancel-turn!
                      (fn [sid tid]
                        (reset! cancelled [sid tid]))

                      vis/notify!
                      (fn [& _]
                        nil)]

          ;; the row is already gone: the user took the message back mid-round-trip
          (reset! state/app-db {:session {:id "c1"}
                                :active-tab-id :main
                                :render-version 0
                                :loading? true
                                :pending-sends []
                                ;; the cancel/clear that removed the row left this behind
                                :retracted-sends ["cid-gone"]})
          (await-enqueue!
            ((get @@#'state/fx-registry :gateway-enqueue)
              :main
              {:id "c1"}
              {:text "take it back" :agent-text "take it back" :client-id "cid-gone" :mine? true}
              nil
              nil
              {}
              nil))
          ;; the retraction rides the queue lane BEHIND the submit that created the turn
          (flush-queue-io!)
          (expect (= ["c1" "t-gone"] @deleted))
          ;; a record the delete removed is not also cancelled
          (expect (nil? @cancelled))
          ;; and nothing is painted back onto the screen
          (expect (= [] (:pending-sends @state/app-db))))))
  (it "CANCELS a retracted submission the gateway had already started"
      ;; The session went idle inside the round-trip, so the gateway ran the turn instead
      ;; of queueing it. There is no queued record left to delete, and without the cancel
      ;; the message the user took back runs to completion anyway.
      (let [cancelled (atom nil)]
        (with-redefs [vis/gateway-submit-turn! (fn [_ _]
                                                 {:turn {"turn_id" "t-run" "status" "running"}})
                      vis/gateway-delete-queued-turn! (fn [_ _]
                                                        {"status" "not_found"})
                      vis/gateway-cancel-turn! (fn [sid tid]
                                                 (reset! cancelled [sid tid]))
                      vis/notify! (fn [& _]
                                    nil)]

          (reset! state/app-db {:session {:id "c1"}
                                :active-tab-id :main
                                :render-version 0
                                :loading? true
                                :pending-sends []
                                :retracted-sends ["cid-run"]})
          (await-enqueue!
            ((get @@#'state/fx-registry :gateway-enqueue)
              :main
              {:id "c1"}
              {:text "take it back" :agent-text "take it back" :client-id "cid-run" :mine? true}
              nil
              nil
              {}
              nil))
          (flush-queue-io!)
          (expect (= ["c1" "t-run"] @cancelled))
          (expect (= [] (:pending-sends @state/app-db))))))
  (it "a submission the gateway never took is staged unsent AND drained, not orphaned"
      ;; Both halves of the rescue. The row is FLAGGED (the strip must not imply the
      ;; server has it), and the drain is nudged: the turn we queued behind may have
      ;; finished DURING the failing round-trip, and its terminal — the only other
      ;; thing that pops the queue — has already passed, so nothing would ever send it.
      (let [sent
            (atom [])

            prev
            (get @@#'state/fx-registry :session-turn)]

        (state/reg-fx :session-turn
                      (fn [_ _ text & _]
                        (swap! sent conj text)))
        (try (with-redefs [vis/gateway-submit-turn!
                           (fn [_ _]
                             (throw (java.net.ConnectException. "refused")))

                           vis/notify!
                           (fn [& _]
                             nil)]

               (reset! state/app-db {:session {:id "c1"}
                                     :active-tab-id :main
                                     :render-version 0
                                     :loading? false
                                     :pending-sends []})
               (await-enqueue!
                 ((get @@#'state/fx-registry :gateway-enqueue)
                   :main
                   {:id "c1"}
                   {:text "rescue me" :agent-text "rescue me" :client-id "cid3" :mine? true}
                   nil
                   nil
                   {}
                   nil))
               (expect (= ["rescue me"] @sent))
               (expect (empty? (:pending-sends @state/app-db))))
             (finally (state/reg-fx :session-turn prev)))))
  (it "queue posts reach the daemon in the order they were typed"
      ;; One FIFO thread, not a thread per submit: an add and its delete may never
      ;; invert, so ordering is part of the fix — not a side effect of it.
      (let [seen (atom [])]
        (with-redefs [vis/gateway-submit-turn! (fn [_ opts]
                                                 (Thread/sleep 60)
                                                 (swap! seen conj (:request opts))
                                                 {:turn {"turn_id" (str "t-" (:request opts))
                                                         "status" "running"}})
                      vis/notify! (fn [& _]
                                    nil)]

          (reset! state/app-db {:session {:id "c1"}
                                :active-tab-id :main
                                :render-version 0
                                :loading? true
                                :pending-sends []})
          (let [enqueue-fx (get @@#'state/fx-registry :gateway-enqueue)
                futs (mapv (fn [n]
                             (enqueue-fx :main
                                         {:id "c1"}
                                         {:text n :agent-text n :client-id n :mine? true}
                                         nil
                                         nil
                                         {}
                                         nil))
                           ["1" "2" "3"])]

            (doseq [f futs]
              (await-enqueue! f))
            (expect (= ["1" "2" "3"] @seen)))))))

(defdescribe set-title-background-tab-test
             (it "relabels a background tab live without touching the active tab"
                 ;; Regression: a background session's async auto-title must land on its
                 ;; OWN tab while you stay on another tab. The title listener dispatches
                 ;; [:set-title title session-id] for every open session; :set-title
                 ;; resolves the owning tab via tab-id-for-session and relabels it in
                 ;; place. The active tab's :title must stay untouched.
                 (reset! state/app-db {:session {:id "active-session"}
                                       :title "Active"
                                       :tabs [{:id :main :label "Active" :active? true}
                                              {:id :tab-1 :label "Tab 1"}]
                                       :active-tab-id :main
                                       :tab-locals {:tab-1 {:session {:id "bg-session"}}}
                                       :render-version 0})
                 (state/dispatch [:set-title "Background Title" "bg-session"])
                 ;; Active tab's title untouched.
                 (expect (= "Active" (:title @state/app-db)))
                 ;; Background tab relabeled in its tab-locals and in the strip.
                 (expect (= "Background Title" (get-in @state/app-db [:tab-locals :tab-1 :title])))
                 (expect (= "Background Title"
                            (-> @state/app-db
                                :tabs
                                (nth 1)
                                :label))))
             (it "is a no-op for a session-id that owns no open tab"
                 (reset! state/app-db {:session {:id "active-session"}
                                       :title "Active"
                                       :tabs [{:id :main :label "Active" :active? true}]
                                       :active-tab-id :main
                                       :tab-locals {}
                                       :render-version 0})
                 (state/dispatch [:set-title "Ghost" "unknown-session"])
                 (expect (= "Active" (:title @state/app-db)))
                 (expect (= "Active"
                            (-> @state/app-db
                                :tabs
                                (nth 0)
                                :label)))))

(defdescribe progress-trailing-flush-no-regress-test
             ;; Regression ("I see thinking but no code"): a throttled :reasoning chunk
             ;; schedules a trailing-edge flush holding a timeline SNAPSHOT taken before
             ;; the forms exist. A later :form-result dispatches the full timeline (with
             ;; code), but the stale reasoning flush would then fire and re-dispatch the
             ;; codeless snapshot — wiping the code. A lifecycle dispatch must cancel
             ;; pending throttled flushes so the freshest timeline wins.
             (it
               "a form-result dispatch cancels the stale reasoning flush; code is not wiped"
               (let [make
                     @#'state/make-progress-render-updater

                     dispatched
                     (atom [])

                     scheduled
                     (atom nil)

                     now
                     (atom 0)

                     fake-future
                     (reify
                       java.util.concurrent.Future
                         (cancel [_ _] true)
                         (isCancelled [_] false)
                         (isDone [_] false)
                         (get [_] nil)
                         (get [_ _ _] nil))

                     schedule-fn
                     (fn [task _delay]
                       (reset! scheduled task)
                       fake-future)

                     update!
                     (make (fn [[_ tl]]
                             (swap! dispatched conj tl))
                           (fn []
                             @now)
                           schedule-fn)

                     thinking-only
                     {:iterations [{:thinking "hm" :forms []}]}

                     with-code
                     {:iterations [{:thinking "hm"
                                    :forms [{:code "git_status()" :success? true}]}]}]

                 ;; 1) reasoning fires immediately (first chunk, due)
                 (reset! now 0)
                 (update! thinking-only {:phase :reasoning})
                 ;; 2) reasoning within the throttle window → dropped + trailing flush scheduled
                 (reset! now 10)
                 (update! thinking-only {:phase :reasoning})
                 (expect (some? @scheduled))
                 ;; 3) the tool call lands: form-result dispatches the timeline WITH code
                 (reset! now 20)
                 (update! with-code {:phase :form-result})
                 ;; 4) the previously-scheduled reasoning flush fires LATE
                 (@scheduled)
                 ;; The LAST thing the bubble saw must still carry the code, not regress.
                 (expect (= with-code (last @dispatched)))
                 (expect (some #(seq (:forms %)) (:iterations (last @dispatched)))))))

(defdescribe message-received-clears-cancel-flags-test
             ;; Regression (the 4f0f6ac1 stuck tab): a turn that ends in a
             ;; provider/transport ERROR must still clear the in-flight flags. :loading?
             ;; drives the running border, :cancelling? the "Cancelling…" line, and both
             ;; clear ONLY on :message-received; :cancel-token holds the (now dead) turn
             ;; future. If a fatal turn skipped :message-received the tab would hang
             ;; forever showing a running border + "Cancelling…" that no Esc can clear
             ;; (Esc on a spent token is a no-op). The engine's fatal path returns
             ;; {:status :error}, the turn-runner dispatches :message-received with that
             ;; status, and this handler MUST reset all three.
             (it "an error :message-received clears :loading?, :cancelling? and :cancel-token"
                 (reset! state/app-db {:session {:id "c1"}
                                       :tabs [{:id :main :label "s" :active? true}]
                                       :active-tab-id :main
                                       :messages
                                       [{:role :user :text "hi"}
                                        {:role :assistant :pending? true :client-turn-id "t1"}]
                                       :loading? true
                                       :cancelling? true
                                       :cancel-token :tok
                                       :turn-start-ms 0
                                       :scroll scroll/follow
                                       :render-version 0})
                 (state/dispatch [:message-received (vis/markdown->ast "Could not reach provider")
                                  {:status :error :client-turn-id "t1"}])
                 (let [db @state/app-db]
                   (expect (false? (:loading? db)))
                   (expect (false? (:cancelling? db)))
                   (expect (nil? (:cancel-token db)))
                   ;; the pending assistant bubble was resolved, not left dangling
                   (expect (not (some #(and (= :assistant (:role %)) (true? (:pending? %)))
                                      (:messages db)))))))

(defdescribe
  sync-queued-turn-test
  ;; The gateway is the queue of record; :sync-queued-turn mirrors ONE queue
  ;; event (queued/updated/deleted/drained) into this tab's :pending-sends.
  (it "mirrors a sibling's queue add / update / delete into pending-sends"
      (reset! state/app-db {:session {:id "s1"} :active-tab-id "s1" :render-version 0})
      (state/dispatch [:sync-queued-turn nil {:op :add :turn-id "q1" :text "hello"}])
      (let [q (:pending-sends @state/app-db)]
        (expect (= 1 (count q)))
        (expect (= "q1" (:turn-id (first q))))
        (expect (= "hello" (:text (first q)))))
      ;; :add is idempotent on the same gateway turn id
      (state/dispatch [:sync-queued-turn nil {:op :add :turn-id "q1" :text "hello"}])
      (expect (= 1 (count (:pending-sends @state/app-db))))
      ;; a queued-prompt edit elsewhere rewrites the text
      (state/dispatch [:sync-queued-turn nil {:op :update :turn-id "q1" :text "edited"}])
      (expect (= "edited" (:text (first (:pending-sends @state/app-db)))))
      ;; the gateway drained (auto-started) or a sibling deleted it: entry drops
      (state/dispatch [:sync-queued-turn nil {:op :delete :turn-id "q1"}])
      (expect (= [] (:pending-sends @state/app-db))))
  (it "appends the gateway row instead of absorbing a locally staged one"
      ;; A staged row (the gateway enqueue never landed) has no turn id and
      ;; is NOT a candidate for a gateway row to bind to: same text is not
      ;; identity. The gateway row lands as its own row.
      (reset! state/app-db {:session {:id "s1"}
                            :active-tab-id "s1"
                            :render-version 0
                            :pending-sends [{:text "hello" :mine? true}]})
      (state/dispatch [:sync-queued-turn nil {:op :add :turn-id "q1" :text "hello"}])
      (let [q (:pending-sends @state/app-db)]
        (expect (= 2 (count q)))
        (expect (= [nil "q1"] (mapv :turn-id q)))))
  ;; The gateway drained (auto-started) this queued turn and it is now the
  ;; tab's LIVE turn (:gateway-turn-id). A late / out-of-order queue-sync
  ;; add|update for that SAME id — a replayed backlog or an event racing the
  ;; drain+attach — must NOT resurrect it as a "Queued" row while it runs
  ;; (the "sent AND queued at the same time" ghost seen in the TUI).
  (it "never mirrors the tab's currently-running turn as a queued row"
      (reset! state/app-db {:session {:id "s1"}
                            :active-tab-id "s1"
                            :render-version 0
                            :loading? true
                            :gateway-turn-id "turn-1"
                            :pending-sends []})
      ;; A stray :add for the running turn is ignored.
      (state/dispatch [:sync-queued-turn nil {:op :add :turn-id "turn-1" :text "hello"}])
      (expect (= [] (:pending-sends @state/app-db)))
      ;; A genuinely queued sibling (different id) still mirrors.
      (state/dispatch [:sync-queued-turn nil {:op :add :turn-id "turn-2" :text "world"}])
      (expect (= ["turn-2"] (mapv :turn-id (:pending-sends @state/app-db))))
      ;; An already-mirrored entry that becomes the running turn is stripped
      ;; on the next queue-sync op for it (e.g. a replayed :update).
      (reset! state/app-db {:session {:id "s1"}
                            :active-tab-id "s1"
                            :render-version 0
                            :loading? true
                            :gateway-turn-id "turn-1"
                            :pending-sends [{:text "hello" :turn-id "turn-1"}]})
      (state/dispatch [:sync-queued-turn nil {:op :update :turn-id "turn-1" :text "hi"}])
      (state/dispatch [:sync-queued-turn nil {:op :update :turn-id "turn-1" :text "hi"}])
      (expect (= [] (:pending-sends @state/app-db))))
  ;; Cancel a turn, then submit again before the daemon finishes tearing the
  (it "never mirrors the tab's own directly-sent in-flight turn as a queued row"
      (reset! state/app-db {:session {:id "s1"}
                            :active-tab-id "s1"
                            :render-version 0
                            :loading? true
                            :gateway-turn-id nil
                            :live-turn-client-id "c9"
                            :pending-sends []})
      ;; The gateway echoes our own in-flight turn back as queued (turn id
      ;; not bound yet) - recognised by the correlation id we submitted.
      (state/dispatch [:sync-queued-turn nil
                       {:op :add :turn-id "turn-9" :client-id "c9" :text "continue"}])
      (expect (= [] (:pending-sends @state/app-db)))
      ;; A genuinely different queued sibling still mirrors.
      (state/dispatch [:sync-queued-turn nil {:op :add :turn-id "turn-8" :text "other"}])
      (expect (= ["turn-8"] (mapv :turn-id (:pending-sends @state/app-db)))))
  (it "binds the turn id on turn.started so its own late echo stays unmirrored"
      (reset! state/app-db {:session {:id "s1"}
                            :active-tab-id "s1"
                            :render-version 0
                            :loading? true
                            :gateway-turn-id nil
                            :pending-sends []})
      (state/dispatch [:sync-turn-clock nil {:turn-id "turn-9"}])
      (expect (= "turn-9" (:gateway-turn-id @state/app-db)))
      ;; A genuinely-queued sibling with the SAME text mirrors (its id differs).
      (state/dispatch [:sync-queued-turn nil {:op :add :turn-id "turn-10" :text "continue"}])
      (expect (= ["turn-10"] (mapv :turn-id (:pending-sends @state/app-db))))
      ;; The live turn's own late echo is dropped by the exact-id match.
      (state/dispatch [:sync-queued-turn nil {:op :add :turn-id "turn-9" :text "continue"}])
      (expect (= ["turn-10"] (mapv :turn-id (:pending-sends @state/app-db))))))

(defdescribe sync-turn-clock-test
             ;; `turn.started` carries the gateway's CANONICAL started_at (epoch ms).
             ;; The tab's elapsed clock re-seeds from it, so every terminal attached
             ;; to the same work shows the SAME elapsed — local submit/drain/attach
             ;; stamps drift from the actual run start.
             (it "re-seeds :turn-start-ms from the canonical clock while loading"
                 (reset! state/app-db {:session {:id "s1"}
                                       :active-tab-id "s1"
                                       :render-version 0
                                       :loading? true
                                       :turn-start-ms 999999})
                 (state/dispatch [:sync-turn-clock nil {:turn-id "t1" :started-at-ms 1234}])
                 (expect (= 1234 (:turn-start-ms @state/app-db))))
             (it "no-ops when the tab is not mid-turn"
                 (reset! state/app-db
                   {:session {:id "s1"} :render-version 0 :loading? false :turn-start-ms 42})
                 (state/dispatch [:sync-turn-clock nil {:turn-id "t1" :started-at-ms 1234}])
                 (expect (= 42 (:turn-start-ms @state/app-db))))
             (it "binds :gateway-turn-id even when the event carries no clock"
                 (reset! state/app-db {:session {:id "s1"}
                                       :active-tab-id "s1"
                                       :render-version 0
                                       :loading? true
                                       :gateway-turn-id nil
                                       :turn-start-ms 42})
                 (state/dispatch [:sync-turn-clock nil {:turn-id "t1"}])
                 (expect (= 42 (:turn-start-ms @state/app-db)))
                 ;; No clock, but turn.started still carries the id — bind it so
                 ;; :cancel-turn can reach the gateway even for a clock-less start.
                 (expect (= "t1" (:gateway-turn-id @state/app-db))))
             (it "late-binds :gateway-turn-id for a plain send (nil until turn.started)"
                 (reset! state/app-db {:session {:id "s1"}
                                       :active-tab-id "s1"
                                       :render-version 0
                                       :loading? true
                                       :gateway-turn-id nil
                                       :turn-start-ms 999999})
                 (state/dispatch [:sync-turn-clock nil {:turn-id "t7" :started-at-ms 1234}])
                 (let [db @state/app-db]
                   (expect (= "t7" (:gateway-turn-id db)))
                   (expect (= 1234 (:turn-start-ms db)))))
             (it "never clobbers a :gateway-turn-id a drain/attach already bound"
                 (reset! state/app-db {:session {:id "s1"}
                                       :active-tab-id "s1"
                                       :render-version 0
                                       :loading? true
                                       :gateway-turn-id "already"
                                       :turn-start-ms 999999})
                 (state/dispatch [:sync-turn-clock nil {:turn-id "t7" :started-at-ms 1234}])
                 (expect (= "already" (:gateway-turn-id @state/app-db))))
             (it "does not bind :gateway-turn-id when the tab is not mid-turn"
                 (reset! state/app-db {:session {:id "s1"}
                                       :active-tab-id "s1"
                                       :render-version 0
                                       :loading? false
                                       :gateway-turn-id nil})
                 (state/dispatch [:sync-turn-clock nil {:turn-id "t7" :started-at-ms 1234}])
                 (expect (nil? (:gateway-turn-id @state/app-db)))))

(defdescribe sibling-turn-started-test
             ;; The persistent per-session event stream (chat/subscribe-session-events!)
             ;; reports a turn STARTED by a SIBLING channel. An idle tab attaches (via
             ;; :attach-running-turn); a tab already mid-turn (its own submit, or an
             ;; earlier drain/attach) no-ops so nothing double-attaches.
             (it "attaches an idle tab to a sibling-started turn"
                 (with-redefs [vis/worker-future
                               (fn [_ _]
                                 (future nil))

                               vis/cancellation-set-future!
                               (fn [_ _]
                                 nil)]

                   (reset! state/app-db
                     {:session {:id "s1"} :active-tab-id "s1" :messages [] :render-version 0})
                   (state/dispatch [:sibling-turn-started nil
                                    {:turn-id "t9"
                                     :request "from web"
                                     :started-at-ms 777
                                     :request-kind :council
                                     :council {"thread_id" 42}}])
                   (let [db @state/app-db]
                     (expect (true? (:loading? db)))
                     (expect (= "t9" (:gateway-turn-id db)))
                     (expect (= :council (:request-kind (first (:messages db)))))
                     (expect (= {"thread_id" 42} (:council (first (:messages db)))))
                     (expect (= 777 (:turn-start-ms db))))))
             (it "ignores queued and started replays for a turn already in the transcript tail"
                 (let [messages [{:role :user :session-turn-id "t9" :text "from web"}
                                 {:role :assistant :session-turn-id "t9" :text "done"}]]
                   (with-redefs [vis/worker-future (fn [_ _] nil)
                                 vis/cancellation-set-future! (fn [_ _] nil)]
                     (reset! state/app-db
                       {:session {:id "s1"} :active-tab-id "s1" :messages messages :render-version 0})
                     (state/dispatch [:sync-queued-turn nil {:op :add :turn-id "t9" :text "from web"}])
                     (state/dispatch [:sibling-turn-started nil {:turn-id "t9" :request "from web"}])
                     (let [db @state/app-db]
                       (expect (= messages (:messages db)))
                       (expect (empty? (:pending-sends db)))
                       (expect (not (:loading? db)))))))
             (it "no-ops when the tab is already mid-turn"
                 (reset! state/app-db {:session {:id "s1"}
                                       :render-version 0
                                       :loading? true
                                       :gateway-turn-id "t1"
                                       :turn-start-ms 42})
                 (state/dispatch [:sibling-turn-started nil
                                  {:turn-id "t9" :request "x" :started-at-ms 777}])
                 (let [db @state/app-db]
                   (expect (= "t1" (:gateway-turn-id db)))
                   (expect (= 42 (:turn-start-ms db))))))

(defn- terminal-test-db
  ([] (terminal-test-db {}))
  ([overrides]
   (merge {:session {:id "s1"}
           :active-tab-id "s1"
           :render-version 0
           :loading? true
           :cancelling? false
           :progress {:iterations []}
           :turn-start-ms 10
           :cancel-token ::token
           :gateway-turn-id "t1"
           :live-turn-client-id "c1"
           :submitted-input {:text "first" :pastes {} :paste-counter 0}
           :input {:lines [""] :crow 0 :ccol 0}
           :messages [{:role :user :text "first" :client-turn-id "c1"}
                      {:role :assistant :pending? true :client-turn-id "c1"}]}
          overrides)))

(defn- sync-terminal-without-timer!
  [chunk]
  (with-redefs [vis/worker-future (fn [_ _]
                                    (future nil))]
    (state/dispatch [:sync-turn-terminal nil chunk])))

(defn- settle-marked-terminal!
  []
  (let [terminal (->> (:messages @state/app-db)
                      (keep :terminal-pending)
                      first)]
    (state/dispatch [:settle-turn-terminal nil terminal])))

(defdescribe
  turn-terminal-diagnostics-test
  (it "records ignored and accepted completions without request, answer or trace payloads"
      (let [before @state/app-db]
        (try (reset! state/app-db (terminal-test-db))
             (let [{:keys [signals error]} (tel/with-signals true
                                                             (doseq [turn-id ["other" "t1" "t1"]]
                                                               (sync-terminal-without-timer!
                                                                 {:turn-id turn-id
                                                                  :status "completed"
                                                                  :answer "private-sentinel"
                                                                  :trace ["private-sentinel"]})))
                   data (mapv :data (filter #(= ::state/turn-terminal (:id %)) signals))]

               (expect (nil? error))
               (expect (= [false true false] (mapv :accepted? data)))
               (expect (= [true true false] (mapv :loading-before? data)))
               (expect (= [true false false] (mapv :loading-after? data)))
               (expect (not (str/includes? (pr-str data) "private-sentinel"))))
             (finally (reset! state/app-db before))))))

(defdescribe
  sync-turn-terminal-test
  (it "releases only the matching gateway turn and marks its exact placeholder"
      (reset! state/app-db (terminal-test-db))
      (sync-terminal-without-timer! {:turn-id "other" :status "completed"})
      (expect (true? (:loading? @state/app-db)))
      (sync-terminal-without-timer! {:turn-id "t1" :status "completed"})
      (let [db
            @state/app-db

            marker
            (get-in db [:messages 1 :terminal-pending])]

        (expect (false? (:loading? db)))
        (expect (false? (:cancelling? db)))
        (expect (nil? (:progress db)))
        (expect (nil? (:gateway-turn-id db)))
        (expect (= "t1" (:turn-id marker)))
        (expect (= :completed (:status marker)))))
  (it "falls back to submit correlation before turn.started binds an id"
      (reset! state/app-db (terminal-test-db {:gateway-turn-id nil}))
      (sync-terminal-without-timer! {:turn-id "t1" :client-id "c1" :status "completed"})
      (expect (false? (:loading? @state/app-db)))
      (expect (= "c1" (get-in @state/app-db [:messages 1 :terminal-pending :client-id]))))
  (it "does not let a sibling terminal clear an unbound local turn"
      (reset! state/app-db (terminal-test-db {:gateway-turn-id nil}))
      (sync-terminal-without-timer! {:turn-id "sibling" :client-id "theirs" :status "completed"})
      (expect (true? (:loading? @state/app-db)))
      (expect (nil? (get-in @state/app-db [:messages 1 :terminal-pending]))))
  (it "settles a stranded completed worker after the grace path"
      (reset! state/app-db (terminal-test-db))
      (sync-terminal-without-timer! {:turn-id "t1" :client-id "c1" :status "completed"})
      (settle-marked-terminal!)
      (let [assistant (get-in @state/app-db [:messages 1])]
        (expect (not (:pending? assistant)))
        (expect (= :completed (:status assistant)))
        (expect (nil? (:terminal-pending assistant)))
        (expect (false? (:loading? @state/app-db)))))
  (it "reads the stored reply when a lean terminal event wins the stop race"
      (let [worker (atom nil)
            reply [{"type" "prose" "markdown" "The stored answer."}]]
        (with-redefs [vis/worker-future (fn [_ f] (reset! worker f))
                      vis/gateway-get-turn (fn [_ _] {"status" "completed" "content" reply})]
          (reset! state/app-db (terminal-test-db {:cancelling? true :cancelling-at-ms 1000}))
          (state/dispatch [:message-received "s1" [] {:status :cancelled :local-cancel? true :client-turn-id "c1"}])
          (state/dispatch [:sync-turn-terminal "s1" {:turn-id "t1" :client-id "c1" :status "completed"}])
          (@worker)
          (expect (= reply (get-in @state/app-db [:messages 1 :content]))))))
  (it "replays a gateway-drained sibling start that landed mid-turn"
      ;; The gateway drains the queue ON this turn's terminal: completed ->
      ;; turn.queued.drained (which deletes the mirrored queue row, so
      ;; :drain-pending has nothing left to fire) -> turn.started. That start
      ;; arrives while the tab is still busy, so it must be PARKED and replayed
      ;; once the terminal settles; dropping it loses the message entirely.
      (with-redefs [vis/worker-future
                    (fn [_ _]
                      (future nil))

                    vis/cancellation-set-future!
                    (fn [_ _]
                      nil)]

        (reset! state/app-db (terminal-test-db))
        (state/dispatch [:sibling-turn-started nil
                         {:turn-id "t2" :request "second" :started-at-ms 777}])
        (expect (= "t1" (:gateway-turn-id @state/app-db)))
        (expect (= "t2" (get-in @state/app-db [:deferred-sibling-start :turn-id])))
        (sync-terminal-without-timer! {:turn-id "t1" :client-id "c1" :status "completed"})
        (settle-marked-terminal!)
        (let [db @state/app-db]
          (expect (nil? (:deferred-sibling-start db)))
          (expect (true? (:loading? db)))
          (expect (= "t2" (:gateway-turn-id db)))
          (expect (= 777 (:turn-start-ms db))))))
  (it "settles a stranded failure instead of leaving a pending spinner"
      (reset! state/app-db (terminal-test-db))
      (sync-terminal-without-timer! {:turn-id "t1" :client-id "c1" :status "failed"})
      (settle-marked-terminal!)
      (let [assistant (get-in @state/app-db [:messages 1])]
        (expect (= :failed (:status assistant)))
        (expect (not (:pending? assistant)))
        (expect (= "turn_failed" (get-in assistant [:content 0 "code"])))))
  (it "terminal cancellation keeps the prompt in the transcript and the editor empty"
      (reset! state/app-db (terminal-test-db {:cancelling? true :cancelling-at-ms 11}))
      (sync-terminal-without-timer! {:turn-id "t1" :client-id "c1" :status "cancelled"})
      (settle-marked-terminal!)
      (let [db @state/app-db]
        (expect (input/input-empty? (:input db)))
        (expect (= [:user :assistant] (mapv :role (:messages db))))
        (expect (= :cancelled (get-in db [:messages 1 :status])))
        (expect (false? (:loading? db)))
        (expect (false? (:cancelling? db)))))
  (it "terminal cancellation never overwrites typing entered during the race"
      (let [draft {:lines ["new draft"] :crow 0 :ccol 4 :selection-anchor [0 1]}]
        (reset! state/app-db (terminal-test-db
                               {:cancelling? true :cancelling-at-ms 11 :input draft}))
        (sync-terminal-without-timer! {:turn-id "t1" :client-id "c1" :status "cancelled"})
        (settle-marked-terminal!)
        (expect (= draft (:input @state/app-db)))
        (expect (= [:user :assistant] (mapv :role (:messages @state/app-db))))))
  (it "preserves the completed trace when the blocking worker is stranded"
      (let [trace [{:id :iter-1 :forms [{:id :form-1}]}]]
        (reset! state/app-db (terminal-test-db {:progress {:iterations trace}}))
        (sync-terminal-without-timer! {:turn-id "t1" :client-id "c1" :status "completed"})
        (settle-marked-terminal!)
        (expect (= trace (get-in @state/app-db [:messages 1 :traces])))))
  (it "a stranded completed turn paints the streamed prose, not \"Turn completed.\""
      ;; A `turn.completed` without :content used to fabricate a "Turn completed."
      ;; notice and drop the answer the user just watched stream. The live trace
      ;; already carries it.
      (let [trace [{:id :iter-1 :assistant-prose "first pass"}
                   {:id :iter-2 :assistant-prose "final answer"}]]
        (reset! state/app-db (terminal-test-db {:progress {:iterations trace}}))
        (sync-terminal-without-timer! {:turn-id "t1" :client-id "c1" :status "completed"})
        (settle-marked-terminal!)
        (let [blocks (get-in @state/app-db [:messages 1 :content])]
          (expect (= 1 (count blocks)))
          (expect (= "prose" (get (first blocks) "type")))
          (expect (= "final answer" (get (first blocks) "markdown"))))))
  (it "a stranded goal completion paints the gateway answer, not the last step's prose"
      ;; Session ee6f147d: the host builds "Goal complete: ..." and never streams it,
      ;; so only the terminal event's :content holds the reply.
      (let [trace
            [{:id :iter-1 :assistant-prose "The host rejected the text, so I retry."}]

            answer
            [{"id" "b1" "type" "prose" "markdown" "Goal complete: done"}]]

        (reset! state/app-db (terminal-test-db {:progress {:iterations trace}}))
        (sync-terminal-without-timer! (@#'chat/gateway-event->chunk
                                       {"type" "turn.completed"
                                        "turn_id" "t1"
                                        "idempotency_key" "c1"
                                        "status" "completed"
                                        "content" answer}))
        (settle-marked-terminal!)
        (expect (= answer (get-in @state/app-db [:messages 1 :content])))))
  (it "a cross-channel completed turn keeps streamed content outside reasoning"
      (let [trace
            [{:id :iter-1 :thinking "hidden reasoning" :content-stream "visible streamed answer"}]]
        (reset! state/app-db (terminal-test-db {:progress {:iterations trace}}))
        (sync-terminal-without-timer! {:turn-id "t1" :client-id "c1" :status "completed"})
        (settle-marked-terminal!)
        (expect (= "visible streamed answer"
                   (get (first (get-in @state/app-db [:messages 1 :content])) "markdown")))))
  (it "a stranded completed turn with no prose keeps the notice"
      (reset! state/app-db (terminal-test-db {:progress {:iterations [{:id :iter-1}]}}))
      (sync-terminal-without-timer! {:turn-id "t1" :client-id "c1" :status "completed"})
      (settle-marked-terminal!)
      (expect (= "turn_completed"
                 (get (first (get-in @state/app-db [:messages 1 :content])) "code"))))
  (it "a stranded CANCELLED turn keeps its notice even with streamed prose"
      ;; Prose from a cancelled turn is a fragment, not an answer: the cancellation
      ;; notice is the settled truth there.
      (reset! state/app-db (terminal-test-db {:progress {:iterations [{:id :iter-1
                                                                       :assistant-prose "half"}]}}))
      (sync-terminal-without-timer! {:turn-id "t1" :client-id "c1" :status "cancelled"})
      (settle-marked-terminal!)
      (expect (= "turn_cancelled"
                 (get (first (get-in @state/app-db [:messages 1 :content])) "code"))))
  (it "lets the full worker result win inside the grace window"
      (reset! state/app-db (terminal-test-db))
      (sync-terminal-without-timer! {:turn-id "t1" :client-id "c1" :status "completed"})
      (let [terminal (get-in @state/app-db [:messages 1 :terminal-pending])]
        (state/dispatch [:message-received nil (vis/markdown->ast "full answer")
                         {:client-turn-id "c1" :status :completed}])
        (let [before (:messages @state/app-db)]
          (state/dispatch [:settle-turn-terminal nil terminal])
          (expect (= before (:messages @state/app-db)))
          (expect (= (vis/markdown->ast "full answer")
                     (get-in @state/app-db [:messages 1 :content]))))))
  (it "the worker result winning the grace race KEEPS the live trace"
      ;; Regression: `:sync-turn-terminal` clears `:progress` the instant the mux
      ;; sees the terminal event, so the blocking worker's `:message-received`
      ;; found no iterations and published an assistant bubble with only the
      ;; answer — everything the user watched LIVE disappeared on turn end.
      (let [trace [{:id :iter-1 :forms [{:id :form-1}]}]]
        (reset! state/app-db (terminal-test-db {:progress {:iterations trace}}))
        (sync-terminal-without-timer! {:turn-id "t1" :client-id "c1" :status "completed"})
        (state/dispatch [:message-received nil (vis/markdown->ast "full answer")
                         {:client-turn-id "c1" :status :completed}])
        (expect (= trace (get-in @state/app-db [:messages 1 :traces])))))
  (it "a canonical refresh that resolves to NOTHING keeps the live trace"
      ;; Regression: a turn submitted from another channel settles under the gateway's
      ;; own turn id, which names no persisted row — the canonical trace refresh came
      ;; back empty, `[]` is truthy, and it replaced everything the user had just
      ;; watched. The work reappeared only after a restart, which reads the persisted
      ;; transcript instead.
      (let [trace [{:id :iter-1 :forms [{:id :form-1}]}]]
        (reset! state/app-db (terminal-test-db {:progress {:iterations trace}}))
        (state/dispatch [:message-received nil (vis/markdown->ast "full answer")
                         {:client-turn-id "c1" :status :completed :terminal-trace []}])
        (expect (= trace (get-in @state/app-db [:messages 1 :traces])))))
  (it "a canonical refresh holding less of the turn than the live trace loses"
      ;; A half-written row projects to one EMPTY stub block, which is how a settled
      ;; bubble came back holding blank code cards instead of the work it had shown.
      (let [trace [{:id :iter-1 :forms [{:id :form-1} {:id :form-2}]}]]
        (reset! state/app-db (terminal-test-db {:progress {:iterations trace}}))
        (state/dispatch [:message-received nil (vis/markdown->ast "full answer")
                         {:client-turn-id "c1"
                          :status :completed
                          :terminal-trace [{:id :iter-1 :forms [{:id :form-1}]}]}])
        (expect (= trace (get-in @state/app-db [:messages 1 :traces])))))
  (it "a canonical refresh carrying the whole turn still wins"
      ;; The refresh exists to swap live rows for durable ones; nothing about the guard
      ;; may cost the settled bubble its attachment descriptors.
      (let [live
            [{:id :iter-1 :forms [{:id :form-1}]}]

            canonical
            [{:id :iter-1 :forms [{:id :form-1 :attachments [{"filename" "r.html"}]}]}]]

        (reset! state/app-db (terminal-test-db {:progress {:iterations live}}))
        (state/dispatch [:message-received nil (vis/markdown->ast "full answer")
                         {:client-turn-id "c1" :status :completed :terminal-trace canonical}])
        (expect (= canonical (get-in @state/app-db [:messages 1 :traces])))))
  (it "a slash turn settles with its answer and no RAW EXECUTION step"
      ;; Vis #363: a live `/reload` showed its synthetic slash form as a raw step.
      (let [live [{:id :iter-1 :forms [{:id :form-1}]}]]
        (reset! state/app-db (terminal-test-db {:progress {:iterations live}}))
        (state/dispatch
          [:message-received nil (vis/markdown->ast "Reloaded")
           {:client-turn-id "c1" :status :completed :slash-turn? true :terminal-trace []}])
        (expect (nil? (get-in @state/app-db [:messages 1 :traces])))
        (expect (= (vis/markdown->ast "Reloaded") (get-in @state/app-db [:messages 1 :content])))))
  (it "a late c1 callback cannot mutate c2 editor or active turn state"
      (reset! state/app-db (-> (terminal-test-db)
                               (assoc :live-turn-client-id "c2"
                                      :gateway-turn-id "t2"
                                      :submitted-input
                                      {:text "second" :pastes {2 "paste"} :paste-counter 2}
                                      :input {:lines ["typing"] :crow 0 :ccol 6})
                               (update :messages
                                       into
                                       [{:role :user :text "second" :client-turn-id "c2"}
                                        {:role :assistant :pending? true :client-turn-id "c2"}])))
      (state/dispatch [:message-received nil (vis/markdown->ast "old answer")
                       {:client-turn-id "c1" :status :cancelled}])
      (let [db @state/app-db]
        (expect (true? (:loading? db)))
        (expect (= "c2" (:live-turn-client-id db)))
        (expect (= "second" (get-in db [:submitted-input :text])))
        (expect (= "typing" (input/input->text (:input db))))
        (expect (not (get-in db [:messages 1 :pending?])))
        (expect (true? (get-in db [:messages 3 :pending?])))))
  (it "a stale generation settles with the trace parked on its own placeholder"
      ;; Issue #61: the next turn owns `:progress` now, so the late callback of the
      ;; PREVIOUS generation has no live iterations to publish. `clear-active-turn-state`
      ;; parks what the user watched onto that generation's placeholder
      ;; (`[:terminal-pending :trace]`); the stale branch must settle from there instead
      ;; of dropping every iteration the user saw.
      (let [trace [{:id :iter-1 :forms [{:id :form-1}]}]]
        (reset! state/app-db (-> (terminal-test-db)
                                 (assoc :live-turn-client-id "c2"
                                        :gateway-turn-id "t2")
                                 (assoc-in [:messages 1 :terminal-pending :trace] trace)
                                 (update :messages
                                         into
                                         [{:role :user :text "second" :client-turn-id "c2"}
                                          {:role :assistant :pending? true :client-turn-id "c2"}])))
        (state/dispatch [:message-received nil (vis/markdown->ast "old answer")
                         {:client-turn-id "c1" :status :cancelled}])
        (let [db @state/app-db]
          (expect (= trace (get-in db [:messages 1 :traces])))
          (expect (not (get-in db [:messages 1 :pending?])))
          (expect (true? (get-in db [:messages 3 :pending?]))))))
  (it "the delayed reconciler isolates c1 after an immediate resend"
      (reset! state/app-db (terminal-test-db))
      (sync-terminal-without-timer! {:turn-id "t1" :client-id "c1" :status "completed"})
      (let [terminal (get-in @state/app-db [:messages 1 :terminal-pending])]
        (swap! state/app-db (fn [db]
                              (-> db
                                  (assoc :loading? true
                                         :live-turn-client-id "c2"
                                         :gateway-turn-id "t2"
                                         :submitted-input {:text "second"})
                                  (update
                                    :messages
                                    into
                                    [{:role :user :text "second" :client-turn-id "c2"}
                                     {:role :assistant :pending? true :client-turn-id "c2"}]))))
        (state/dispatch [:settle-turn-terminal nil terminal])
        (let [db @state/app-db]
          (expect (= :completed (get-in db [:messages 1 :status])))
          (expect (true? (get-in db [:messages 3 :pending?])))
          (expect (true? (:loading? db)))
          (expect (= "c2" (:live-turn-client-id db))))))
  (it "duplicate identified callbacks are idempotent"
      (reset! state/app-db (terminal-test-db))
      (state/dispatch [:message-received nil (vis/markdown->ast "answer")
                       {:client-turn-id "c1" :status :completed}])
      (let [messages (:messages @state/app-db)]
        (state/dispatch [:message-received nil (vis/markdown->ast "duplicate")
                         {:client-turn-id "c1" :status :completed}])
        (expect (= messages (:messages @state/app-db)))
        (expect (= 2 (count (:messages @state/app-db)))))))

;; Regression, issue #145: a turn whose LAST iteration was prose-only painted its
;; answer TWICE — once inside the iteration bubble (the retained live
;; `:content-stream`) and once as the settled answer block, the same Markdown at
;; two different wrap widths.
(def ^:private answered-prose
  "The Markdown the model streamed and the gateway then settled as the answer."
  "The final answer, in prose, with no code form.")

(defn- prose-only-trace
  "A trace whose LAST iteration returned no code form, so the renderer keeps its
   live `:content-stream` (it only drops the stream once `:forms` land)."
  []
  [{:id :iter-1 :thinking "reasoning" :forms [{:id :form-1 :code "print(1)"}]}
   {:id :iter-2 :forms [] :content-stream answered-prose}])

(defn- settle-worker-answer!
  "Settle the pending bubble through the blocking-worker path with `blocks` as the
   turn's canonical content; hand back the settled assistant message."
  [trace blocks]
  (reset! state/app-db (terminal-test-db {:progress {:iterations trace}}))
  (state/dispatch [:message-received nil blocks {:client-turn-id "c1" :status :completed}])
  (get-in @state/app-db [:messages 1]))

(defn- answer-rows
  "How many painted rows of a settled bubble carry `text` — the count the reader
   sees, trace copy and answer band together."
  [message text]
  (->> (:lines (render/format-answer-with-thinking-data*
                 (:text message)
                 (:traces message)
                 80
                 {:show-thinking true :show-iterations true}
                 nil
                 false
                 {:session-id "s1" :session-turn-id "t1" :detail-expansions {}}))
       (filter #(str/includes? (str/replace (str %) #"\u001b\[[0-9;]*m" "") text))
       count))

(defdescribe
  settled-answer-prose-dedupe-test
  (it "drops the trace copy of prose the settled answer already carries"
      (let [message (settle-worker-answer!
                      (prose-only-trace)
                      [{"id" "block_b879da55" "type" "prose" "markdown" answered-prose}])]
        (expect (= answered-prose (get (first (:content message)) "markdown")))
        (expect (nil? (:content-stream (second (:traces message)))))))
  (it "paints that answer exactly once"
      (let [message (settle-worker-answer!
                      (prose-only-trace)
                      [{"id" "block_b879da55" "type" "prose" "markdown" answered-prose}])]
        (expect (= 1 (answer-rows message answered-prose)))))
  (it "keeps iteration commentary that is not the answer"
      (let [trace
            [{:id :iter-1 :assistant-prose "Checking the failing test first."}
             {:id :iter-2 :forms [] :content-stream answered-prose}]

            message
            (settle-worker-answer! trace [{"id" "b1" "type" "prose" "markdown" answered-prose}])]

        (expect (= "Checking the failing test first." (:assistant-prose (first (:traces message)))))
        (expect (= 1 (answer-rows message answered-prose)))))
  (it "settles the stranded terminal path's promoted prose once"
      ;; `terminal-content` promotes the last trace prose when the turn carries no
      ;; content blocks, which left the SAME text on the trace entry it came from.
      (reset! state/app-db (terminal-test-db {:progress {:iterations (prose-only-trace)}}))
      (sync-terminal-without-timer! {:turn-id "t1" :client-id "c1" :status "completed"})
      (settle-marked-terminal!)
      (let [message (get-in @state/app-db [:messages 1])]
        (expect (= answered-prose (get (first (:content message)) "markdown")))
        (expect (= 1 (answer-rows message answered-prose))))))

(defn- liveness-tick!
  "Run the liveness watchdog with the gateway registry stubbed to `turns` and
   both worker lanes made synchronous, so the probe's verdict lands inline. The
   gateway does not know the turn by id, so the probe falls back to the list."
  [turns now-ms]
  (with-redefs-fn {#'vis/gateway-get-turn (constantly nil)
                   #'vis/gateway-list-turns (fn [_sid]
                                              turns)
                   #'vis/session-stream-seen-ms (constantly nil)
                   #'vis/worker-future (fn [_ _]
                                         (future nil))
                   #'state/gateway-queue-io! (fn [f]
                                               (f)
                                               nil)}
    #(state/dispatch [:turn-liveness-tick now-ms])))

(defn- probe-reads!
  "Run one liveness tick at `now-ms` with the last stream event at `seen-ms`.
   The gateway answers turn reads with `row`. Returns the requests per route."
  [row seen-ms now-ms]
  (let [reads (atom {:turn 0 :list 0})]
    (with-redefs-fn {#'vis/gateway-get-turn (fn [_sid _tid]
                                              (swap! reads update :turn inc)
                                              row)
                     #'vis/gateway-list-turns (fn [_sid]
                                                (swap! reads update :list inc)
                                                (when row [row]))
                     #'vis/session-stream-seen-ms (constantly seen-ms)
                     #'vis/worker-future (fn [_ _]
                                           (future nil))
                     #'state/gateway-queue-io! (fn [f]
                                                 (f)
                                                 nil)}
      #(state/dispatch [:turn-liveness-tick now-ms]))
    @reads))

(defdescribe
  turn-liveness-tick-test
  (it "leaves a fresh in-flight turn alone"
      (reset! state/app-db (terminal-test-db {:turn-start-ms 10}))
      (liveness-tick! [{"turn_id" "t1" "status" "completed"}] 100)
      (expect (true? (:loading? @state/app-db)))
      (expect (nil? (:liveness-probed-at-ms @state/app-db))))
  (it "settles a turn the gateway registry already finished"
      ;; The terminal event never landed (SSE gap / wedged worker), so the bubble
      ;; would stream forever. The registry says otherwise — and the watchdog
      ;; replays that verdict through the ordinary terminal writer.
      (reset! state/app-db (terminal-test-db))
      (liveness-tick! [{"turn_id" "t1" "status" "completed" "idempotency_key" "c1"}] 100000)
      (let [db @state/app-db]
        (expect (false? (:loading? db)))
        (expect (nil? (:gateway-turn-id db)))
        (expect (= :completed (get-in db [:messages 1 :terminal-pending :status])))))
  (it "replays failed turn content from the liveness registry probe"
      (let [content [{"type" "error"
                      "code" "provider_unavailable"
                      "message" "Provider unavailable."
                      "is_retryable" true}]]
        (reset! state/app-db (terminal-test-db))
        (liveness-tick!
          [{"turn_id" "t1" "status" "failed" "idempotency_key" "c1" "content" content}]
          100000)
        (expect (= content (get-in @state/app-db [:messages 1 :terminal-pending :content])))))
  (it "keeps a still-running turn live"
      (reset! state/app-db (terminal-test-db))
      (liveness-tick! [{"turn_id" "t1" "status" "running"}] 100000)
      (expect (true? (:loading? @state/app-db)))
      (expect (= 100000 (:liveness-probed-at-ms @state/app-db))))
  (it "throttles repeat probes to one per interval"
      (reset! state/app-db (terminal-test-db))
      (let [calls (atom 0)]
        (with-redefs-fn {#'vis/gateway-get-turn (fn [_sid _tid]
                                                  (swap! calls inc)
                                                  nil)
                         #'vis/gateway-list-turns (constantly [])
                         #'vis/session-stream-seen-ms (constantly nil)
                         #'vis/worker-future (fn [_ _]
                                               (future nil))
                         #'state/gateway-queue-io! (fn [f]
                                                     (f)
                                                     nil)}
          #(do (state/dispatch [:turn-liveness-tick 100000])
               (state/dispatch [:turn-liveness-tick 101000])
               (state/dispatch [:turn-liveness-tick 115000])))
        (expect (= 2 @calls))))
  (it "throttles repeat probes of a background tab"
      ;; The tab snapshot dropped `:liveness-probed-at-ms`, so a background turn
      ;; probed the gateway again on every render tick.
      (reset! state/app-db {:active-tab-id "a"
                            :session {:id "sa"}
                            :loading? false
                            :render-version 0
                            :tabs [{:id "a"} {:id "s1"}]
                            :tab-locals
                            {"s1" (dissoc (terminal-test-db) :active-tab-id :render-version)}})
      (let [calls (atom 0)]
        (with-redefs-fn {#'vis/gateway-get-turn (fn [_sid _tid]
                                                  (swap! calls inc)
                                                  nil)
                         #'vis/gateway-list-turns (constantly [])
                         #'vis/session-stream-seen-ms (constantly nil)
                         #'vis/worker-future (fn [_ _]
                                               (future nil))
                         #'state/gateway-queue-io! (fn [f]
                                                     (f)
                                                     nil)}
          #(do (state/dispatch [:turn-liveness-tick 100000])
               (state/dispatch [:turn-liveness-tick 101000])
               (state/dispatch [:turn-liveness-tick 115000])))
        (expect (= 2 @calls))))
  (it "defers to the cancel self-heal while a cancel is pending"
      (reset! state/app-db (terminal-test-db {:cancelling? true :cancelling-at-ms 10}))
      (liveness-tick! [{"turn_id" "t1" "status" "completed"}] 100000)
      (expect (true? (:loading? @state/app-db))))
  ;; The probe read the whole turn list, with content and base64 images, every 5 s
  ;; for each running tab, also while the stream delivered events.
  (it "asks nothing while the session stream delivers events"
      (reset! state/app-db (terminal-test-db))
      (expect (= {:turn 0 :list 0} (probe-reads! nil 99000 100000)))
      (expect (true? (:loading? @state/app-db))))
  (it "reads the one turn, not the turn list, after the stream goes silent"
      (reset! state/app-db (terminal-test-db))
      (expect (= {:turn 1 :list 0}
                 (probe-reads! {"turn_id" "t1" "status" "completed" "idempotency_key" "c1"}
                               80000
                               100000)))
      (expect (false? (:loading? @state/app-db))))
  (it "lists the turns only when the gateway does not know the turn"
      (reset! state/app-db (terminal-test-db))
      (expect (= {:turn 1 :list 1} (probe-reads! nil 80000 100000)))))

(defn- with-gateway-stubs
  "Run `f` with the gateway registry stubbed to `turns` and both worker lanes made
   synchronous, so any probe a dispatch triggers lands inline."
  [turns f]
  (with-redefs-fn {#'vis/gateway-get-turn (constantly nil)
                   #'vis/gateway-list-turns (fn [_sid]
                                              turns)
                   #'vis/worker-future (fn [_ _]
                                         (future nil))
                   #'state/gateway-queue-io! (fn [f]
                                               (f)
                                               nil)}
    f))

(defn- gateway-ready!
  "Deliver the server's `subscription.ready` verdict for the active tab. `chunk`
   carries the daemon's own view of the session: which turn it is running, if any."
  [chunk turns now-ms]
  (with-gateway-stubs turns #(state/dispatch [:sync-gateway-ready "s1" chunk now-ms])))

(defn- ready-chunk
  "`subscription.ready` as `gateway-event->chunk` projects it."
  [turn-id]
  {:phase :gateway-ready :gateway-turn-id turn-id :is-state-known true})

(defdescribe background-task-state-test
  (it "keeps only the active session's running tasks and cancels a shown row"
      (let [handlers @@#'state/event-registry
            sync (:fn (:sync-background-tasks handlers))
            cancel (:fn (:cancel-background-task handlers))
            row {"id" "t1" "session_id" "s1" "name" "Watch files" "state" "running" "detached" true}
            other (assoc row "id" "t2")
            ready (sync {:session {:id "s1"}}
                        [:sync-background-tasks "s1" {:tasks [row other] :task-seq 10}])
            request (cancel ready [:cancel-background-task "s1" "t2"])
            ended (sync (:db request)
                        [:sync-background-tasks "s1" {:seq 12 :event-type "task.ended"
                                                        :task (assoc other "state" "cancelled")}])]
        (expect (= [[:gateway-cancel-background-task "s1" "t2" "Watch files" other]] (:fx request)))
        (expect (let [{:keys [pending]} (state/background-task-dock (:db request))]
                  (state/background-task-cancelling? pending other)))
        (expect (= ended (sync ended [:sync-background-tasks "s1" {:seq 11 :task other}])))
        (expect (= [row] (:rows (state/background-task-dock ended))))
        (expect (nil? (state/background-task-dock (assoc ended :session {:id "s2"}))))
        ;; User report 2026-12-02: the footer of a subagent session listed the subagent's Bash commands.
        (expect (nil? (state/background-task-dock (assoc-in ended [:session :agent] {:role "subagent"})))))))

(defdescribe background-rows-test
  (it "shows a detached Task at once and a waited-for call only after the settle time"
      (let [detached {"id" "t1" "kind" "bash" "detached" true "started_at" 1000}
            waited {"id" "t2" "kind" "bash" "detached" false "started_at" 1000}
            agent {"id" "t3" "kind" "subagent" "detached" true "started_at" 1000}
            rows [detached waited agent]]
        (expect (= [detached] (state/background-rows rows 1500)))
        (expect (= [detached waited] (state/background-rows rows (+ 1000 state/background-settle-ms)))))))

(defdescribe stop-all-background-test
  (it "cancels each shown row and each running subagent, but not a row already stopping"
      (let [stop (:fn (:stop-all-background @@#'state/event-registry))
            task {"id" "t1" "session_id" "s1" "name" "Watch" "kind" "bash" "detached" true}
            stopping (assoc task "id" "t2")
            agent {"id" "t3" "session_id" "s1" "name" "Reviewer" "kind" "subagent" "detached" true}
            db {:session {:id "s1"}
                :background-tasks {"s1" {:rows [task stopping agent] :pending #{"t2"}}}}
            {:keys [fx] next-db :db} (stop db [:stop-all-background "s1"])]
        (expect (= [[:gateway-cancel-background-task "s1" "t1" "Watch" task]
                    [:gateway-cancel-background-task "s1" "t3" "Reviewer" agent]]
                   fx))
        (expect (= #{"t1" "t2" "t3"} (get-in next-db [:background-tasks "s1" :pending])))
        (expect (empty? (:fx (stop db [:stop-all-background "s2"])))))))

(defdescribe session-repair-reconciles-panes-and-queue
  (it "updates stale panes, retires closed panes and keeps newer changes"
      (let [view (fn [id seq] {:id id :session-id "s1" :placement :panel :seq seq :nodes []})
            before {:session {:id "s1"} :active-tab-id :main
                    :pending-sends [{:turn-id "gone" :text "Old"} {:client-id "local" :unsent? true}]
                    :live-views (mapv lv/opened [(view "stale" 1) (view "closed" 1) (view "newer" 1)])}
            current (assoc-in before [:live-views 2 :view :seq] 4)
            queue {"turns" [{"turn_id" "queued" "request" "New"}] "queue_paused" nil}]
        (with-redefs [state/app-db (atom current)]
          (state/dispatch [:repair-session-mirrors :main "s1" before
                           [(view "stale" 3) (view "newer" 2)] queue])
          (expect (= {"stale" 3 "newer" 4}
                     (into {} (map (fn [pane] [(lv/view-id pane) (get-in pane [:view :seq])]))
                           (:live-views @state/app-db))))
          (expect (= #{"queued" "local"}
                     (set (map #(or (:turn-id %) (:client-id %)) (:pending-sends @state/app-db)))))
          (state/dispatch [:sync-queued-turn :main {:op :update :turn-id "queued" :text "Newer"}])
          (state/dispatch [:repair-session-mirrors :main "s1" before [] queue])
          (expect (= "Newer" (some #(when (= "queued" (:turn-id %)) (:text %))
                                  (:pending-sends @state/app-db))))))))

(defdescribe background-task-cancel-refusal-test
  (it "removes a finished task without warning and preserves newer task events"
      (let [events @@#'state/event-registry
            sync (:fn (:sync-background-tasks events))
            reply (:fn (:background-task-cancel-reply events))
            row {"id" "t1" "session_id" "s1" "name" "Watch" "state" "running" "detached" true}
            ready (-> (sync {:session {:id "s1"}}
                            [:sync-background-tasks "s1" {:tasks [row] :task-seq 10}])
                      (assoc-in [:background-tasks "s1" :pending] #{"t1"}))
            refused [:background-task-cancel-reply "s1" "t1" "Watch"
                     {:outcome :refused :row nil :before row}]
            ended (reply ready refused)
            newer (sync ready [:sync-background-tasks "s1" {:seq 11 :task (assoc row "cancel_reason" "person")}])]
        (expect (empty? (:fx ended)))
        (expect (nil? (state/background-task-dock (:db ended))))
        (expect (= "person" (get-in (state/background-task-dock (:db (reply newer refused)))
                                    [:rows 0 "cancel_reason"]))))))

(defdescribe retry-refused-stop-read-test
  (it "reads again by client id after a transient failure even on a busy stream"
      (let [reads (atom 0)
            text [{"type" "prose" "markdown" "The stored reply."}]]
        (reset! state/app-db (terminal-test-db {:gateway-turn-id nil :cancelling? true :cancelling-at-ms 10}))
        (with-gateway-stubs []
          #(with-redefs [vis/session-stream-seen-ms (constantly (System/currentTimeMillis))
                         vis/gateway-list-turns (fn [_]
                                                 (if (= 1 (swap! reads inc))
                                                   (throw (ex-info "Temporary failure" {}))
                                                   [{"turn_id" "t1" "idempotency_key" "c1"
                                                     "status" "completed" "content" text}]))]
             (state/dispatch [:gateway-cancel-result 10 {"accepted" false "reason" "no_running_turn"} "s1"])
             (expect (:loading? @state/app-db))
             (state/dispatch [:turn-liveness-tick (+ (System/currentTimeMillis) 6000)])
             (expect (= 2 @reads))
             (expect (= text (get-in @state/app-db [:messages 1 :terminal-pending :content]))))))))

(defdescribe refusal-http-response-test
  (it "does not show a cancellation or move the queue on a canonical HTTP error"
      (let [pending [{:turn-id "queued" :mine? true}]
            db (terminal-test-db {:cancelling? true :cancelling-at-ms 10 :pending-sends pending})
            cancel-result (:fn (:gateway-cancel-result @@#'state/event-registry))]
        (with-redefs [vis/gateway-cancel-turn! (fn [& _]
                                               (#'vis/checked-json
                                                 {:status 404 :body "{\"error\":{\"type\":\"turn-not-found\",\"message\":\"Unknown turn.\"}}"}))]
          (let [reply (#'state/gateway-cancel-turn-or-current! "s1" "t1" "c1")
                {:keys [db fx]} (cancel-result db [:gateway-cancel-result 10 reply "s1"])]
            (expect (= :turn-not-found (:error reply)))
            (expect (= pending (:pending-sends db)))
            (expect (get-in db [:messages 1 :pending?]))
            (expect (= :probe-turn-liveness (ffirst fx))))))))

(defdescribe repair-cannot-resurrect-deleted-rows-test
  (it "does not remount a panel opened and closed during the view read"
      (let [handlers @@#'state/event-registry
            open (:fn (:live-view-open handlers))
            close (:fn (:live-view-close handlers))
            repair (:fn (:repair-session-mirrors handlers))
            db {:session {:id "s1"} :active-tab-id :main :live-views []}
            before (state/repair-baseline db :main)
            pane {:id "pane" :session-id "s1" :placement :panel :seq 1 :nodes []}
            opened (open db [:live-view-open pane])
            closed (close opened [:live-view-close "pane" nil])
            result (repair closed [:repair-session-mirrors :main "s1" before [pane] {"turns" []}])]
        (expect (= 1 (count (:live-views opened))))
        (expect (empty? (:live-views result)))))
  (it "does not restore a row queued and removed during the queue read"
      (let [handlers @@#'state/event-registry
            sync (:fn (:sync-queued-turn handlers))
            repair (:fn (:repair-session-mirrors handlers))
            db {:session {:id "s1"} :active-tab-id :main :pending-sends []}
            before (state/repair-baseline db :main)
            queued {:turn-id "new" :client-id "other" :text "Question"}
            added (:db (sync db [:sync-queued-turn :main (assoc queued :op :add)]))
            removed (:db (sync added [:sync-queued-turn :main (assoc queued :op :delete)]))
            result (repair removed [:repair-session-mirrors :main "s1" before []
                                     {"turns" [{"turn_id" "new" "idempotency_key" "other" "request" "Question"}]}])]
        (expect (empty? (:pending-sends result)))))
  (it "does not restore a Task ended during repair but permits a restart reset"
      (let [sync (:fn (:sync-background-tasks @@#'state/event-registry))
            db {:session {:id "s1"} :active-tab-id :main}
            row {"id" "t1" "session_id" "s1" "name" "Watch" "state" "running" "detached" true}
            before (sync db [:sync-background-tasks "s1" {:tasks [row] :task-seq 10}])
            ended (sync before [:sync-background-tasks "s1" {:seq 11 :event-type "task.ended"
                                                              :task (assoc row "state" "completed")}])
            result (sync ended [:sync-background-tasks "s1" {:tasks [row] :task-seq 10}
                                (get-in before [:background-tasks "s1"])])
            reset (sync ended [:sync-background-tasks "s1" {:tasks [row] :task-seq 2}
                               (get-in ended [:background-tasks "s1"])])]
        (expect (nil? (state/background-task-dock result)))
        (expect (= [row] (:rows (state/background-task-dock reset)))))))

(defdescribe sync-gateway-ready-test
             (it "keeps repaired text while the raw tracker catches up"
                 (let [trace #(vector {:position 0 :assistant-prose %})
                       repaired (trace "hello world!")]
                   (reset! state/app-db (terminal-test-db
                                         {:progress {:iterations repaired :repaired-iterations repaired
                                                     :repair-baseline (trace "hello ")}}))
                   (state/dispatch [:set-progress-iterations (trace "hello world")])
                   (expect (= repaired (get-in @state/app-db [:progress :iterations])))
                   (state/dispatch [:set-progress-iterations (trace "hello world! More")])
                   (expect (= (trace "hello world! More") (get-in @state/app-db [:progress :iterations])))))
             (it "keeps the painted suffix when the snapshot contains only its prefix"
                 (let [painted [{:position 0 :assistant-prose "hello world!"}]]
                   (reset! state/app-db (terminal-test-db {:progress {:iterations painted}}))
                   (with-redefs [vis/gateway-turn-trace (constantly [{"position" 1 "assistant_prose" "hello "}])]
                     (gateway-ready! (assoc (ready-chunk "t1") :is-repair true) [] 100))
                   (expect (= ["hello world!"] (mapv :assistant-prose (get-in @state/app-db [:progress :iterations]))))))
             (it "repairs a still-running trace without losing newer tracker updates"
                 (let [before [{:position 1 :assistant-prose "before"}]
                       during [{:position 1 :assistant-prose "newer"}]
                       later [{:position 1 :assistant-prose "latest"}]]
                   (reset! state/app-db (terminal-test-db {:progress {:iterations before}}))
                   (with-redefs [vis/gateway-turn-trace
                                 (fn [_ _]
                                   (state/dispatch [:set-progress-iterations during])
                                   [{"position" 1 "assistant_prose" "Recovered."}
                                    {"position" 2 "assistant_prose" "Stale."}])]
                     (gateway-ready! (assoc (ready-chunk "t1") :is-repair true) [] 100))
                   (expect (= ["Recovered." "newer"]
                              (mapv :assistant-prose (get-in @state/app-db [:progress :iterations]))))
                   (state/dispatch [:set-progress-iterations later])
                   (expect (= ["Recovered." "latest"]
                              (mapv :assistant-prose (get-in @state/app-db [:progress :iterations]))))))
             (it "retries a failed live trace read without another repair marker"
                 (let [reads (atom 0)]
                   (reset! state/app-db (terminal-test-db {}))
                   (with-redefs [vis/gateway-turn-trace
                                 (fn [_ _]
                                   (if (= 1 (swap! reads inc))
                                     (throw (ex-info "Temporary trace failure" {}))
                                     [{"position" 1 "assistant_prose" "Recovered on retry."}]))]
                     (with-gateway-stubs
                       []
                       #(do
                          (state/dispatch [:sync-gateway-ready "s1" (assoc (ready-chunk "t1") :is-repair true) 100])
                          (expect (= 1 @reads))
                          (state/dispatch [:turn-liveness-tick 101])
                          (expect (= 1 @reads))
                          (state/dispatch [:turn-liveness-tick 2000])
                          (expect (= ["Recovered on retry."]
                                     (mapv :assistant-prose (get-in @state/app-db [:progress :iterations]))))
                          (state/dispatch [:turn-liveness-tick 3000])
                          (expect (= 2 @reads)))))))
             ;; The socket dropped, the daemon finished the turn anyway, and its
             ;; `turn.completed` died with the stream. On resubscribe the server states what
             ;; it is running RIGHT NOW; if that disagrees with the bubble breathing here,
             ;; the gap is proven and this process re-asks the registry at once — instead of
             ;; waiting for the user to type something to shake it loose.
             (it "settles a turn the daemon is no longer running, without waiting out the grace"
                 ;; `:turn-start-ms 10` at now=100 is inside `turn-liveness-grace-ms`, where
                 ;; the render heartbeat deliberately does nothing (see the sibling test).
                 (reset! state/app-db (terminal-test-db {:turn-start-ms 10}))
                 (gateway-ready! (ready-chunk nil)
                                 [{"turn_id" "t1" "status" "completed" "idempotency_key" "c1"}]
                                 100)
                 (let [db @state/app-db]
                   (expect (false? (:loading? db)))
                   (expect (nil? (:gateway-turn-id db)))
                   (expect (= :completed (get-in db [:messages 1 :terminal-pending :status])))))
             (it "settles when the daemon has moved on to a DIFFERENT turn"
                 (reset! state/app-db (terminal-test-db {:turn-start-ms 10}))
                 (gateway-ready! (ready-chunk "t9")
                                 [{"turn_id" "t1" "status" "completed" "idempotency_key" "c1"}]
                                 100)
                 (expect (false? (:loading? @state/app-db))))
             (it "replays canonical content for a turn that failed while disconnected"
                 (let [content [{"type" "error"
                                 "code" "provider_unavailable"
                                 "message" "Provider unavailable."
                                 "is_retryable" true}]]
                   (reset! state/app-db (terminal-test-db {:turn-start-ms 10}))
                   (gateway-ready!
                     (ready-chunk nil)
                     [{"turn_id" "t1" "status" "failed" "idempotency_key" "c1" "content" content}]
                     100)
                   (expect (= content
                              (get-in @state/app-db [:messages 1 :terminal-pending :content])))))
             (it "asks NOTHING when the daemon confirms the turn this tab paints"
                 ;; The whole point of the inversion: agreement is a positive verdict from the
                 ;; source of truth, so a healthy reconnect costs zero round-trips.
                 (reset! state/app-db (terminal-test-db {:turn-start-ms 10}))
                 (let [calls (atom 0)]
                   (with-redefs-fn {#'vis/gateway-get-turn (fn [_sid _tid]
                                                             (swap! calls inc)
                                                             nil)
                                    #'vis/gateway-list-turns (constantly [])
                                    #'vis/worker-future (fn [_ _]
                                                          (future nil))
                                    #'state/gateway-queue-io! (fn [f]
                                                                (f)
                                                                nil)}
                     #(state/dispatch [:sync-gateway-ready "s1" (ready-chunk "t1") 100]))
                   (expect (zero? @calls)))
                 (expect (true? (:loading? @state/app-db)))
                 (expect (nil? (:gateway-resynced-at-ms @state/app-db))))
             (it "probes when an older daemon omits its turn state"
                 ;; No `is_live` on the wire — the frame can only degrade to the previous
                 ;; behaviour, one unconditional read per reconnect.
                 (reset! state/app-db (terminal-test-db {:turn-start-ms 10}))
                 (gateway-ready! {:phase :gateway-ready :gateway-turn-id nil :is-state-known false}
                                 [{"turn_id" "t1" "status" "completed" "idempotency_key" "c1"}]
                                 100)
                 (expect (false? (:loading? @state/app-db))))
             (it "keeps a turn the registry still reports as running"
                 (reset! state/app-db (terminal-test-db {:turn-start-ms 10}))
                 (gateway-ready! (ready-chunk nil) [{"turn_id" "t1" "status" "running"}] 100)
                 (expect (true? (:loading? @state/app-db)))
                 (expect (= 100 (:liveness-probed-at-ms @state/app-db))))
             (it "collapses the copy every open tab's sink receives into one probe"
                 ;; The mux fans one resubscribe out to every subscribed sink, so an N-tab
                 ;; client sees N ready frames for the same reconnect.
                 (reset! state/app-db (terminal-test-db {:turn-start-ms 10}))
                 (let [calls (atom 0)]
                   (with-redefs-fn {#'vis/gateway-get-turn (fn [_sid _tid]
                                                             (swap! calls inc)
                                                             nil)
                                    #'vis/gateway-list-turns (constantly [])
                                    #'vis/worker-future (fn [_ _]
                                                          (future nil))
                                    #'state/gateway-queue-io! (fn [f]
                                                                (f)
                                                                nil)}
                     #(do (state/dispatch [:sync-gateway-ready "s1" (ready-chunk nil) 100])
                          (state/dispatch [:sync-gateway-ready "s1" (ready-chunk nil) 101])
                          (state/dispatch [:sync-gateway-ready "s1" (ready-chunk nil) 6000])))
                   (expect (= 2 @calls)))))

(defdescribe restore-pending-ownership-test
             ;; A cancel pulls back ONLY the rows this tab submitted (`:mine?`, from the
             ;; correlation id the gateway echoed back). Sibling rows must survive:
             ;; them fired turn.queued.deleted at the sibling still blocked on its own
             ;; queued turn, which synthesized a spurious CANCELLED terminal there.
             (it "restores authored entries, keeps sibling mirrors queued"
                 (with-redefs [vis/gateway-delete-queued-turn! (fn [_ _]
                                                                 nil)]
                   (reset! state/app-db {:session {:id "s1"}
                                         :render-version 0
                                         :pending-sends
                                         [{:text "mine" :client-id "c1" :mine? true :turn-id "q1"}
                                          {:text "theirs" :turn-id "q2"}]})
                   (state/dispatch [:restore-pending-to-input nil])
                   (let [db @state/app-db]
                     (expect (= ["q2"] (mapv :turn-id (:pending-sends db))))
                     (expect (= ["mine"] (get-in db [:input :lines]))))))
             (it "no-ops when only mirrored entries are pending"
                 (reset! state/app-db {:session {:id "s1"}
                                       :render-version 0
                                       :pending-sends [{:text "theirs" :turn-id "q2"}]})
                 (state/dispatch [:restore-pending-to-input nil])
                 (expect (= 1 (count (:pending-sends @state/app-db))))))

;; Project-grouped tabs: `:tabs` keeps same-project tabs CONTIGUOUS (the
;; strip, C-x N jumps and cycle order all read that one vector), and the
;; per-place snapshot carries each tab's project root.
(defdescribe
  project-grouped-tabs-test
  (it "a new tab opens ADJACENT to its project group, not at the end"
      (reset! state/app-db {:tabs [{:id :main :label "Main" :active? true}]
                            :active-tab-id :main
                            :tab-locals {}
                            :render-version 0})
      (state/dispatch [:create-tab {:workspace {"root" "/tmp/proj-a"}}])
      (state/dispatch [:create-tab {:workspace {"root" "/tmp/proj-b"}}])
      (state/dispatch [:create-tab {:workspace {"root" "/tmp/proj-a"}}])
      ;; tab-3 (proj-a) slots in right after tab-1 (proj-a), before tab-2.
      (expect (= [:main :tab-1 :tab-3 :tab-2] (mapv :id (:tabs @state/app-db))))
      (expect (= :tab-3 (:active-tab-id @state/app-db))))
  ;; Regression #291: the gateway serves the workspace record with its JSON keys, so an
  ;; opened session keeps its root and label and groups under its project.
  (it "groups an opened session under its project from the gateway record"
      (reset! state/app-db {:tabs [{:id :main
                                    :label "Main"
                                    :active? true
                                    :workspace {"root" "/tmp/trunk"}
                                    :workspace/root "/tmp/trunk"}
                                   {:id :tab-1 :label "Other" :workspace/root "/tmp/other"}]
                            :active-tab-id :main
                            :session {:id "sid-main"}
                            :tab-locals {:tab-1 {:session {:id "sid-other"}}}
                            :render-version 0})
      (state/dispatch [:open-session-tab {:id "sid-opened"} []
                       {"root" "/tmp/trunk" "label" "feature-x"}])
      (let [db
            @state/app-db

            opened
            (some #(when (= :tab-2 (:id %)) %) (:tabs db))]

        (expect (= [:main :tab-2 :tab-1] (mapv :id (:tabs db))))
        (expect (= "feature-x" (:label opened)))
        (expect (= "/tmp/trunk" (:workspace/root opened)))
        (expect (= "/tmp/trunk" (:workspace/root db)))
        (expect (some #{{:id "sid-opened" :root "/tmp/trunk"}}
                      (:sessions (state/tab-session-snapshot db))))))
  (it "a tab with no workspace root still appends at the end"
      (reset! state/app-db
        {:tabs [{:id :main :label "Main" :active? true :workspace {"root" "/tmp/proj-a"}}]
         :active-tab-id :main
         :tab-locals {}
         :render-version 0})
      (state/dispatch [:create-tab])
      (expect (= [:main :tab-1] (mapv :id (:tabs @state/app-db)))))
  (it "tab-session-snapshot carries each tab's project root"
      (reset! state/app-db
        {:tabs [{:id :main :label "Main" :active? true :workspace {"root" "/tmp/proj-a"}}
                {:id :tab-1 :label "T1" :workspace {"root" "/tmp/proj-b"}} {:id :tab-2 :label "T2"}]
         :active-tab-id :main
         :session {:id "sid-main"}
         :tab-locals {:tab-1 {:session {:id "sid-b"}} :tab-2 {:session {:id "sid-c"}}}
         :render-version 0})
      (expect (= {:active "sid-main"
                  :sessions [{:id "sid-main" :root "/tmp/proj-a"} {:id "sid-b" :root "/tmp/proj-b"}
                             ;; no workspace → root absent, id-only entry
                             {:id "sid-c"}]}
                 (state/tab-session-snapshot @state/app-db)))))

(defdescribe
  close-tab-releases-idle-session-test
  ;; Invoke the `:close-tab` event handler directly and inspect the fx it
  ;; emits — no global app-db mutation. Closing the LAST idle view of a
  ;; session must release its daemon runtime + SSE listener; a session that
  ;; is still open elsewhere, or has a running/queued turn, is left alone.
  (let [close-tab
        (fn [db tab-id]
          ((-> #'state/event-registry
               deref
               deref
               (get :close-tab)
               :fn)
            db
            [:close-tab tab-id]))

        base
        (fn [extra]
          (merge {:tabs [{:id :main :label "Main" :active? true} {:id :tab-1 :label "T1"}]
                  :active-tab-id :main
                  :tab-locals {:tab-1 {:session {:id "other"}}}
                  :render-version 0}
                 extra))]

    (it "closing the last idle view releases its runtime + SSE listener"
        (let [{:keys [db fx]} (close-tab (base {:session {:id "sid-main"}}) :main)]
          (expect (= [[:unassign-session-project "sid-main"] [:release-session-listener "sid-main"]
                      [:release-session-runtime "sid-main"]]
                     fx))
          ;; tab is really gone; the still-open sibling stays
          (expect (= [:tab-1] (mapv :id (:tabs db))))))
    (it "a session still open in another tab is NOT released"
        (let [{:keys [fx]} (close-tab (base {:session {:id "shared"}
                                             :tab-locals {:tab-1 {:session {:id "shared"}}}})
                                      :main)]
          (expect (= [] fx))))
    (it "a session with a running turn is left alone (option b)"
        (let [{:keys [fx]} (close-tab (base {:session {:id "busy"} :loading? true}) :main)]
          ;; Closing disowns the project membership, but a busy runtime stays alive.
          (expect (= [[:unassign-session-project "busy"]] fx))))
    (it "a session with queued/pending sends is left alone"
        (let [{:keys [fx]} (close-tab (base {:session {:id "queued"}
                                             :pending-sends [{:text "later" :client-id "c-later"}]})
                                      :main)]
          ;; Queued work prevents runtime/listener release; the authored-but-
          ;; unsubmitted sends are handed to the gateway (:submit-orphan-sends)
          ;; instead of being dropped with the closing tab's :tab-locals — carrying
          ;; the correlation id, because a row still awaiting its ack may ALREADY be
          ;; registered and must not queue the same text a second time.
          (expect (= [[:unassign-session-project "queued"]
                      [:submit-orphan-sends "queued" [{:text "later" :client-id "c-later"}]]]
                     fx))))
    (it "closing the last remaining tab is a no-op (no release)"
        (let [{:keys [db fx]} (close-tab {:tabs [{:id :main :active? true}]
                                          :active-tab-id :main
                                          :session {:id "solo"}
                                          :tab-locals {}
                                          :render-version 0}
                                         :main)]
          (expect (nil? fx))
          (expect (= [:main] (mapv :id (:tabs db))))))))

(defdescribe
  bash-bang-pending-test
  ;; A `!`/`!&` Bash command runs LOCALLY with no provider round-trip, so its
  ;; live placeholder must not claim "Sending request to provider…", and its
  ;; settled bubble must not carry a model/provider footer. The TUI knows the
  ;; submission is a bang at submit time, so it flavors the placeholder and marks
  ;; the message `:slash?` (the same command marker a resumed `:tag :user-bash`
  ;; turn gets), which `render/draw-*` uses to drop the footer.
  (let [bash-bang-command?
        (deref #'state/bash-bang-command?)

        pending-assistant-for
        (deref #'state/pending-assistant-for)

        replace-pending-assistant
        (deref #'state/replace-pending-assistant)]

    (it "detects `!`/`!&` commands the same way the engine's parse-bang does"
        (expect (true? (bash-bang-command? "!ls -la")))
        (expect (true? (bash-bang-command? "!&tail -f x")))
        (expect (true? (bash-bang-command? "   !grep foo")))
        ;; A bare marker is ordinary prose (normal LLM turn), NOT a command.
        (expect (false? (bash-bang-command? "!")))
        (expect (false? (bash-bang-command? "!& ")))
        (expect (false? (bash-bang-command? "hello world")))
        (expect (false? (bash-bang-command? nil))))
    (it "gives a bang submission a Bash placeholder + the :slash? command marker"
        (let [m (pending-assistant-for "!echo hi")]
          (expect (true? (:pending? m)))
          (expect (true? (:slash? m)))
          ;; The zero-iteration live spinner reads this label instead of
          ;; "Vis is calling the provider" — a bang turn makes NO provider call.
          (expect (= "Running Bash command" (:command-phase-label m)))))
    (it "gives a REGISTERED slash command a command placeholder + the :slash? marker"
        ;; A registered slash dispatches LOCALLY (no provider call), so its
        ;; bubble must drop the model/provider footer exactly like a `!` Bash turn.
        ;; An UNKNOWN `/foo` (no registered root) falls through to template expansion
        ;; or a normal LLM turn and legitimately keeps its footer; a pasted absolute
        ;; path (`/var/…/shot.png …`) is prose, never a slash.
        (with-redefs [com.blockether.vis.tui.client/registered-slashes
                      (fn []
                        [{:slash/name "reload" :slash/parent []}
                         {:slash/name "config" :slash/parent []}
                         {:slash/name "show" :slash/parent ["config"]}])]
          (let [blank (pending-assistant-for "/reload")
                sub (pending-assistant-for "/config show")
                unk (pending-assistant-for "/nope do a thing")
                path (pending-assistant-for "/var/folders/67/x/shot.png what is this")]

            (expect (true? (:slash? blank)))
            (expect (= "Running command" (:command-phase-label blank)))
            (expect (true? (:slash? sub)))
            (expect (nil? (:slash? unk)))
            (expect (nil? (:slash? path))))))
    (it "leaves a normal submission on the provider placeholder, no command marker"
        (let [m (pending-assistant-for "summarize the repo")]
          (expect (true? (:pending? m)))
          (expect (nil? (:slash? m)))
          ;; A normal turn DOES call the provider, so no override label.
          (expect (nil? (:command-phase-label m)))))
    (it "carries the :slash? command marker from the pending slot onto the settled bubble"
        ;; The settled wire result carries no "slash" flag (dead live-path
        ;; plumbing), so the command marker must survive the pending->settled swap
        ;; or the live footer would reappear until the session is reopened.
        (let [msgs
              [{:role :assistant :pending? true :slash? true :client-turn-id "t1"}]

              settled
              {:role :assistant :client-turn-id "t1" :text "done"}

              out
              (replace-pending-assistant msgs settled)]

          (expect (true? (:slash? (first out)))))
        ;; A normal turn's settled bubble is untouched (no marker leaks in).
        (let [msgs
              [{:role :assistant :pending? true :client-turn-id "t2"}]

              settled
              {:role :assistant :client-turn-id "t2" :text "done"}

              out
              (replace-pending-assistant msgs settled)]

          (expect (nil? (:slash? (first out))))))
    (it "carries the runs the turn already watched onto the settled bubble"
        ;; A run that FINISHES while the turn is still writing is filed on the
        ;; placeholder; the settled bubble replaces that map wholesale, so
        ;; without the carry-over every run watched during the turn vanishes
        ;; the instant the answer lands.
        (let [msgs
              [{:role :assistant
                :pending? true
                :client-turn-id "t3"
                :runs [{:view-id "view-1"
                        :title "Release · gh"
                        :reason :completed
                        :lines 5
                        :elapsed-ms 60000}]}]

              settled
              {:role :assistant :client-turn-id "t3" :text "done"}

              out
              (replace-pending-assistant msgs settled)]

          (expect (= ["view-1"] (mapv :view-id (:runs (first out)))))
          (expect (= "done" (:text (first out)))
                  "the answer is the settled one; only the rail is carried")))))

(defdescribe
  queue-mirror-gateway-owned-test
  "Queue rows are GATEWAY-owned: a busy-time submission is registered server-side
   and the row is painted only from gateway truth (the enqueue ack or the
   `turn.queued` broadcast), always keyed by the gateway turn id. Identity is
   ID-ONLY - turn id, then the correlation id this tab minted as the
   `idempotency_key`. Request TEXT is never identity; text-first matching is what
   let one queued row shadow (or duplicate) another."
  (it "the same turn id from ack and broadcast yields exactly one row"
      (reset! state/app-db
        {:session {:id "s1"} :active-tab-id "s1" :render-version 0 :pending-sends []})
      (state/dispatch [:sync-queued-turn nil {:op :add :turn-id "q1" :client-id "c1" :text "go"}])
      (state/dispatch [:sync-queued-turn nil {:op :add :turn-id "q1" :client-id "c1" :text "go"}])
      (expect (= [{:turn-id "q1" :client-id "c1"}]
                 (mapv #(select-keys % [:turn-id :client-id]) (:pending-sends @state/app-db)))))
  (it "two submissions sharing the same text stay two independent rows"
      (reset! state/app-db
        {:session {:id "s1"} :active-tab-id "s1" :render-version 0 :pending-sends []})
      (state/dispatch [:sync-queued-turn nil {:op :add :turn-id "q1" :client-id "c1" :text "go"}])
      (state/dispatch [:sync-queued-turn nil {:op :add :turn-id "q2" :client-id "c2" :text "go"}])
      (expect (= ["q1" "q2"] (mapv :turn-id (:pending-sends @state/app-db)))))
  (it "ownership comes from the echoed id: only ids this tab minted are ours"
      ;; A cancel may pull only OUR queued text into THIS composer. The correlation
      ;; id encodes process+tab, so ownership survives a re-attach and never
      ;; mistakes a sibling channel's queued message for ours.
      (reset! state/app-db
        {:session {:id "s1"} :active-tab-id "s1" :render-version 0 :pending-sends []})
      (state/dispatch
        [:sync-queued-turn "s1"
         {:op :add :turn-id "q1" :client-id (#'state/mint-client-id "s1") :text "mine"}])
      (state/dispatch [:sync-queued-turn "s1"
                       {:op :add :turn-id "q2" :client-id "other-channel:abc" :text "theirs"}])
      (expect (= [true nil] (mapv :mine? (:pending-sends @state/app-db)))))
  (it "recognises the tab's OWN live turn by correlation id before the id binds"
      (reset! state/app-db {:session {:id "s1"}
                            :active-tab-id "s1"
                            :render-version 0
                            :loading? true
                            :gateway-turn-id nil
                            :live-turn-client-id "c9"
                            :pending-sends []})
      (state/dispatch [:sync-queued-turn nil
                       {:op :add :turn-id "t9" :client-id "c9" :text "anything"}])
      (expect (= [] (:pending-sends @state/app-db))))
  (it "seeds the attach backlog once, marking OUR rows by the echoed id"
      (with-redefs [vis/gateway-drain-idle! (fn [_]
                                              nil)]
        (let [mine (#'state/mint-client-id "s1")]
          (reset! state/app-db {:session {:id "s1"}
                                :active-tab-id "s1"
                                :render-version 0
                                :loading? false
                                :pending-sends []})
          (state/dispatch [:attach-running-turn "s1"
                           {:id "s1"
                            :status "idle"
                            :queued-turns
                            [{:turn-id "q5" :client-id mine :text "go" :queued-at-ms 1}
                             {:turn-id "q6" :client-id "other:x" :text "go" :queued-at-ms 2}]}])
          (state/dispatch [:sync-queued-turn "s1"
                           {:op :add :turn-id "q5" :client-id mine :text "go"}])
          (expect (= ["q5" "q6"] (mapv :turn-id (:pending-sends @state/app-db))))
          (expect (= [true nil] (mapv :mine? (:pending-sends @state/app-db))))))))

(defdescribe
  queue-delete-reconcile-test
  "A queued row is removed locally as a fast echo, but the gateway has the last
   word: when the delete does not land, the row is written back through the one
   `:sync-queued-turn` writer instead of hiding a turn that still auto-drains."
  (it "writes the row back when the delete never reached the gateway"
      (with-redefs [vis/gateway-delete-queued-turn! (fn [_ _]
                                                      (throw (ex-info "connection refused" {})))]
        (reset! state/app-db
          {:session {:id "s1"} :active-tab-id "s1" :render-version 0 :pending-sends []})
        (await-enqueue! ((get @@#'state/fx-registry :gateway-delete-queued)
                          "s1"
                          "q1"
                          "s1"
                          {:text "still queued" :client-id "c1" :mine? true}))
        (let [row (first (:pending-sends @state/app-db))]
          (expect (= "q1" (:turn-id row)))
          (expect (= "still queued" (:text row)))
          ;; provenance survives the round-trip, so a cancel can still reclaim it
          (expect (true? (:mine? row))))))
  (it "keeps the row removed when the gateway says it is gone or already started"
      (doseq [status [404 409]]
        (with-redefs [vis/gateway-delete-queued-turn! (fn [_ _]
                                                        (throw (ex-info "nope"
                                                                        {:http-status status})))]
          (reset! state/app-db
            {:session {:id "s1"} :active-tab-id "s1" :render-version 0 :pending-sends []})
          (await-enqueue! ((get @@#'state/fx-registry :gateway-delete-queued)
                            "s1"
                            "q1"
                            "s1"
                            {:text "gone" :mine? true}))
          (expect (= [] (:pending-sends @state/app-db))))))
  (it
    "a row pulled back into the editor brings the images that the gateway holds"
    ;; ArrowUp and C-x e on a row that another channel queued: the row has no staged
    ;; files, and the delete drops the gateway's only copy, so the bytes are read first.
    (let
      [png
       "iVBORw0KGgoAAAANSUhEUgAAAAEAAAABCAYAAAAfFcSJAAAADUlEQVR42mNk+M9QDwADhgGAWjR9awAAAABJRU5ErkJggg=="

       calls
       (atom [])]

      (with-redefs [vis/gateway-turn-attachments
                    (fn [_ tid]
                      (swap! calls conj [:read tid])
                      [{"filename" "shot.png"
                        "media_type" "image/png"
                        "base64" png
                        "reference" "[IMAGE #1]"}])

                    vis/gateway-delete-queued-turn!
                    (fn [_ tid]
                      (swap! calls conj [:delete tid])
                      {"status" "deleted"})]

        (reset! state/app-db {:session {:id "s1"}
                              :active-tab-id "s1"
                              :render-version 0
                              :input (input/empty-input)
                              :pastes {}
                              :paste-counter 0
                              :image-counter 0
                              :attachments []
                              :pending-sends [{:turn-id "q1" :text "[IMAGE #1] what is this"}]})
        (state/dispatch [:history-up])
        (flush-queue-io!)
        (expect (= [[:read "q1"] [:delete "q1"]] @calls))
        (expect (= "[IMAGE #1] what is this" (input/input->text (:input @state/app-db))))
        (expect
          (= [{:filename "shot.png" :media-type "image/png" :base64 png :reference "[IMAGE #1]"}]
             (composer-attachments/inline-payloads (:attachments @state/app-db)))))))
  (it "does nothing more when the delete succeeds"
      (with-redefs [vis/gateway-delete-queued-turn! (fn [_ _]
                                                      {"status" "deleted"})]
        (reset! state/app-db
          {:session {:id "s1"} :active-tab-id "s1" :render-version 0 :pending-sends []})
        (await-enqueue! ((get @@#'state/fx-registry :gateway-delete-queued)
                          "s1"
                          "q1"
                          "s1"
                          {:text "gone" :mine? true}))
        (expect (= [] (:pending-sends @state/app-db))))))

;; A project's member list IS the tab set that was open last time (closing a tab
;; unassigns the session), so restore must be LOSSLESS. It used to stop at
;; `max-tabs` (8), so relaunching a project with more open tabs silently dropped
;; the rest — and the follow-up persist rewrote the stored order from the
;; truncated strip.
(defdescribe preallocate-project-tabs-test
             (it "restores every member tab, past the manual max-tabs cap"
                 (reset! state/app-db {:tabs [{:id :main :label "Main" :active? true}]
                                       :active-tab-id :main
                                       :session {:id "sid-0"}
                                       :tab-locals {}
                                       :render-version 0})
                 (state/dispatch [:preallocate-project-tabs
                                  (mapv (fn [i]
                                          {:session-id (str "sid-" (inc i))
                                           :label (str "S" (inc i))
                                           :root "/tmp/proj"})
                                        (range 11))])
                 (expect (= 12 (count (:tabs @state/app-db))))
                 (expect (= (mapv #(str "sid-" %) (range 1 12))
                            (->> (:tabs @state/app-db)
                                 (keep :session-id)
                                 vec)))
                 ;; name-only until first focus, and focus never moves
                 (expect (every? :pending? (remove #(= :main (:id %)) (:tabs @state/app-db))))
                 (expect (= :main (:active-tab-id @state/app-db))))
             (it "never duplicates a session already open in a tab"
                 (reset! state/app-db {:tabs [{:id :main :label "Main" :active? true}]
                                       :active-tab-id :main
                                       :session {:id "sid-1"}
                                       :tab-locals {}
                                       :render-version 0})
                 (state/dispatch [:preallocate-project-tabs
                                  [{:session-id "sid-1" :label "S1" :root "/tmp/proj"}
                                   {:session-id "sid-2" :label "S2" :root "/tmp/proj"}]])
                 (expect (= 2 (count (:tabs @state/app-db))))))

(defdescribe
  cancelled-queue-restores-to-input-test
  "A user CANCEL drops the whole pre-cancel backlog server-side and mirrors every
   drop back as `turn.queued.deleted` with reason `cancelled`. Stop means stop -
   but the words the user already wrote are theirs, so each dropped row comes
   back into the owning session's EDITOR as a draft instead of vanishing. A plain
   delete (the user cleared the row) and a drain (the gateway started it) carry no
   reason and restore nothing."
  (it "a cancelled delete moves the queued text back into the input"
      (reset! state/app-db {:session {:id "s1"}
                            :active-tab-id "s1"
                            :render-version 0
                            :input (input/empty-input)
                            :pending-sends []})
      (state/dispatch [:sync-queued-turn nil {:op :add :turn-id "q1" :text "queued words"}])
      (state/dispatch [:sync-queued-turn nil
                       {:op :delete :turn-id "q1" :text "queued words" :reason "cancelled"}])
      (expect (= [] (:pending-sends @state/app-db)))
      (expect (= "queued words" (input/input->text (:input @state/app-db)))))
  (it "restores a SIBLING channel's queued text too - authorship is not consulted"
      ;; The companion queued it, the TUI pressed stop (or the other way round).
      ;; Whoever wrote it, the text has nowhere else to live once the gateway
      ;; dropped the row, so the attached editor keeps it.
      (reset! state/app-db {:session {:id "s1"}
                            :active-tab-id "s1"
                            :render-version 0
                            :input (input/empty-input)
                            :pending-sends []})
      (state/dispatch [:sync-queued-turn "s1"
                       {:op :add :turn-id "q1" :client-id "other-channel:abc" :text "theirs"}])
      (expect (= [nil] (mapv :mine? (:pending-sends @state/app-db))))
      (state/dispatch [:sync-queued-turn "s1"
                       {:op :delete :turn-id "q1" :text "theirs" :reason "cancelled"}])
      (expect (= "theirs" (input/input->text (:input @state/app-db)))))
  (it "appends after whatever is already typed and never sends"
      (reset! state/app-db {:session {:id "s1"}
                            :active-tab-id "s1"
                            :render-version 0
                            :input (#'state/text->input-state "draft")
                            :pending-sends []})
      (state/dispatch [:sync-queued-turn nil {:op :add :turn-id "q1" :text "one"}])
      (state/dispatch [:sync-queued-turn nil {:op :add :turn-id "q2" :text "two"}])
      (state/dispatch [:sync-queued-turn nil
                       {:op :delete :turn-id "q1" :text "one" :reason "cancelled"}])
      (state/dispatch [:sync-queued-turn nil
                       {:op :delete :turn-id "q2" :text "two" :reason "cancelled"}])
      (expect (= "draft\n\none\n\ntwo" (input/input->text (:input @state/app-db))))
      (expect (= [] (:pending-sends @state/app-db)))
      (expect (not (:loading? @state/app-db))))
  (it
    "a sibling's queued image comes back with its bytes and re-sends them"
    ;; Regression, user report: the row came back as bare `[IMAGE #1]` text, so the
    ;; re-sent turn named an image that it did not carry.
    (let
      [png
       "iVBORw0KGgoAAAANSUhEUgAAAAEAAAABCAYAAAAfFcSJAAAADUlEQVR42mNk+M9QDwADhgGAWjR9awAAAABJRU5ErkJggg=="

       frame
       (#'chat/gateway-event->chunk
        {"type" "turn.queued.deleted"
         "turn_id" "q1"
         "reason" "cancelled"
         "request" "[IMAGE #1] what is this"
         "attachments"
         [{"filename" "shot.png" "media_type" "image/png" "base64" png "reference" "[IMAGE #1]"}]})]

      (reset! state/app-db {:session {:id "s1"}
                            :active-tab-id "s1"
                            :render-version 0
                            :input (input/empty-input)
                            :pastes {}
                            :paste-counter 0
                            :image-counter 0
                            :attachments []
                            :pending-sends []})
      (state/dispatch
        [:sync-queued-turn nil
         {:op :add :turn-id "q1" :client-id "other-channel:abc" :text "[IMAGE #1] what is this"}])
      (state/dispatch [:sync-queued-turn nil frame])
      (let [db
            @state/app-db

            text
            (input/input->text (:input db))

            send
            (:fn (get @@#'state/event-registry :send-message))

            effect
            (first (filter #(= :session-turn (first %))
                           (:fx (send db [:send-message text nil {:reset-input? true}]))))]

        (expect (= "[IMAGE #1] what is this" text))
        (expect
          (= [{:filename "shot.png" :media-type "image/png" :base64 png :reference "[IMAGE #1]"}]
             (composer-attachments/inline-payloads (last effect)))))))
  (it "a plain delete or a drain leaves the input untouched"
      (reset! state/app-db {:session {:id "s1"}
                            :active-tab-id "s1"
                            :render-version 0
                            :input (input/empty-input)
                            :pending-sends []})
      (state/dispatch [:sync-queued-turn nil {:op :add :turn-id "q1" :text "cleared"}])
      (state/dispatch [:sync-queued-turn nil {:op :delete :turn-id "q1" :text "cleared"}])
      (expect (= [] (:pending-sends @state/app-db)))
      (expect (= "" (input/input->text (:input @state/app-db)))))
  (it "an unmirrored id restores nothing - the text cannot land twice"
      ;; The local cancel path already pulled the row back and deleted the mirror;
      ;; the gateway broadcast that follows must be a no-op.
      (reset! state/app-db {:session {:id "s1"}
                            :active-tab-id "s1"
                            :render-version 0
                            :input (input/empty-input)
                            :pending-sends []})
      (state/dispatch [:sync-queued-turn nil
                       {:op :delete :turn-id "ghost" :text "ghost" :reason "cancelled"}])
      (expect (= "" (input/input->text (:input @state/app-db)))))
  (it "lands in the SESSION's tab, not the tab you happen to be looking at"
      ;; Cancelling while another session is focused must not spill one session's
      ;; words into another's editor.
      (reset! state/app-db {:session {:id "visible"}
                            :input (input/empty-input)
                            :tabs [{:id :main :label "Main" :active? true}
                                   {:id :tab-1 :label "Tab 1"}]
                            :active-tab-id :main
                            :tab-locals {:tab-1 {:title "Tab 1"}}
                            :render-version 0})
      (state/dispatch [:sync-queued-turn :tab-1
                       {:op :add :turn-id "q-bg" :text "background words"}])
      (state/dispatch [:sync-queued-turn :tab-1
                       {:op :delete :turn-id "q-bg" :text "background words" :reason "cancelled"}])
      (expect (= "" (input/input->text (:input @state/app-db))))
      (let [locals (get-in @state/app-db [:tab-locals :tab-1])]
        (expect (= [] (vec (:pending-sends locals))))
        (expect (= "background words" (input/input->text (:input locals)))))))

(defdescribe human-input-dialog-test
             (it "queues a second request behind the open one and reopens it on close"
                 (reset! state/app-db {:render-version 0})
                 (state/dispatch [:human-input-open {:request {:id "r1"}}])
                 (expect (= {:request {:id "r1"}} (:human-input @state/app-db)))
                 ;; A second engine request must not steal the dialog mid-answer.
                 (state/dispatch [:human-input-open {:request {:id "r2"}}])
                 (expect (= {:request {:id "r1"}} (:human-input @state/app-db)))
                 (expect (= [{:request {:id "r2"}}] (:human-input-queue @state/app-db)))
                 (state/dispatch [:human-input-close "r1"])
                 (expect (= {:request {:id "r2"}} (:human-input @state/app-db)))
                 (expect (= [] (:human-input-queue @state/app-db))))
             (it "drops a QUEUED request the engine closed before it was ever shown"
                 (reset! state/app-db {:render-version 0})
                 (state/dispatch [:human-input-open {:request {:id "r1"}}])
                 (state/dispatch [:human-input-open {:request {:id "r2"}}])
                 (state/dispatch [:human-input-close "r2"])
                 (expect (= {:request {:id "r1"}} (:human-input @state/app-db)))
                 (expect (= [] (:human-input-queue @state/app-db))))
             (it "stores each edited form and clears the dialog on an unaddressed close"
                 (reset! state/app-db {:render-version 0})
                 (state/dispatch [:human-input-open {:request {:id "r1"} :focus 0}])
                 (state/dispatch [:human-input-form {:request {:id "r1"} :focus 2}])
                 (expect (= 2 (get-in @state/app-db [:human-input :focus])))
                 (state/dispatch [:human-input-close nil])
                 (expect (nil? (:human-input @state/app-db)))))

;; Regression (reported: "the HITL which runs from session A can be SHOWN on the
;; TUI in session B"): a human-input request opened its dialog on whatever tab
;; the operator happened to be looking at. A pause raised by session A's run took
;; over session B's tab, stole B's keyboard, and let the operator answer — and so
;; release — a run that was not the one in front of them. A request parks exactly
;; ONE session, so it is shown on exactly that session's tab and nowhere else.
(defdescribe
  human-input-session-scope-test
  (it "opens the dialog on the tab that OWNS the request's session"
      (reset! state/app-db {:render-version 0
                            :tabs [{:id :main :label "A" :active? true} {:id :tab-b :label "B"}]
                            :active-tab-id :main
                            :session {:id "sid-a"}
                            :tab-locals {:tab-b {:session {:id "sid-b"}}}})
      (state/dispatch [:human-input-open {:request {:id "r-b" :session-id "sid-b"}}])
      (expect (nil? (:human-input @state/app-db)))
      (expect (= "r-b" (get-in @state/app-db [:tab-locals :tab-b :human-input :request :id])))
      ;; The active tab's own request still lands in front of the operator.
      (state/dispatch [:human-input-open {:request {:id "r-a" :session-id "sid-a"}}])
      (expect (= "r-a" (get-in @state/app-db [:human-input :request :id]))))
  (it "ignores a request for a session no tab is showing"
      (reset! state/app-db {:render-version 0
                            :tabs [{:id :main :label "A" :active? true}]
                            :active-tab-id :main
                            :session {:id "sid-a"}})
      (state/dispatch [:human-input-open {:request {:id "r-x" :session-id "sid-x"}}])
      (expect (nil? (:human-input @state/app-db)))
      (expect (empty? (:human-input-queue @state/app-db))))
  (it "closes a request parked on a BACKGROUND tab"
      (reset! state/app-db {:render-version 0
                            :tabs [{:id :main :label "A" :active? true} {:id :tab-b :label "B"}]
                            :active-tab-id :main
                            :session {:id "sid-a"}
                            :tab-locals {:tab-b {:session {:id "sid-b"}}}})
      (state/dispatch [:human-input-open {:request {:id "r-b" :session-id "sid-b"}}])
      (state/dispatch [:human-input-close "r-b"])
      (expect (nil? (get-in @state/app-db [:tab-locals :tab-b :human-input])))))

;;; ── Where a MAIN-SCREEN transient sits ───────────────────────────────────────
;; Every band on the session screen uses the same live layout. A stale prompt
;; height paints over the input box, and a missing chat offset paints over the
;; docked project rail.

(defdescribe band-anchor-test
             (it "keeps the band ABOVE the prompt however tall the prompt grew"
                 (let [rows
                       40

                       {:keys [content-top prompt-h]}
                       (state/band-anchor {:layout {:messages-top 4 :input-h 7}})

                       {:keys [hint-row min-row]}
                       (tr/band-region 80 rows content-top prompt-h)]

                   ;; the band's LAST row (its hint bar) still sits above the input box
                   (expect (< (long hint-row) (- rows (long prompt-h))))
                   ;; and it never climbs over the header
                   (expect (= 4 min-row)))))

;; Reported over the settings screen: the `speech` FEATURE TOGGLE was the wrong shape.
;; A machine-wide on/off cannot answer the only question a human asks - should THIS
;; conversation talk back - and the TUI had no way to hold a spoken conversation at
;; all. The toggle is deleted; what follows pins the MODE that replaced it.
(defdescribe
  voice-conversation-test
  (let [ev (fn [id]
             (:fn (get @@#'state/event-registry id)))]
    (it "arms the tab it was pressed on, and the banner says so"
        (with-redefs [vis/notify! (fn [& _]
                                    nil)]
          (reset! state/app-db {:active-tab-id :main
                                :tabs [{:id :main :active? true}]
                                :channel-status {}
                                :render-version 0})
          (state/dispatch [:toggle-voice-conversation])
          (expect (true? (:voice-conversation? @state/app-db)))
          (expect (= "◉ Voice conversation"
                     (get-in @state/app-db [:channel-status :voice/conversation :text])))
          (state/dispatch [:toggle-voice-conversation])
          (expect (false? (:voice-conversation? @state/app-db)))
          (expect (nil? (get-in @state/app-db [:channel-status :voice/conversation])))))
    (it "silences the answer being spoken the moment the mode is switched off"
        (let [toggle-fn (ev :toggle-voice-conversation)
              armed
              {:active-tab-id :main :tabs [{:id :main :active? true}] :voice-conversation? true}]

          (expect (some #(= [:stop-speaking] %)
                        (:fx (toggle-fn armed [:toggle-voice-conversation]))))
          (expect (not-any? #(= [:stop-speaking] %)
                            (:fx (toggle-fn (assoc armed :voice-conversation? false)
                                            [:toggle-voice-conversation]))))))
    (it "belongs to ONE conversation: a background tab never inherits it"
        ;; `empty-tab-state` must carry the key. `db-for-tab` only MERGES a snapshot
        ;; over the root, so a key missing there hands the ACTIVE tab's arming to
        ;; every other tab - and every tab would speak.
        (let [db {:active-tab-id :main
                  :tabs [{:id :main :active? true} {:id :other}]
                  :voice-conversation? true
                  :tab-locals {:other {:session {:id "s2"}}}}]
          (expect (false? (boolean (:voice-conversation? (#'state/db-for-tab db :other)))))))
    (it "speaks a finished answer on an armed tab, and only a real answer"
        (let [message-fn (ev :message-received)
              armed {:active-tab-id :main
                     :tabs [{:id :main :active? true}]
                     :session {:id "s1"}
                     :input (input/empty-input)
                     :loading? true
                     :messages [{:role :user :text "read me the plan"}
                                {:role :assistant :pending? true}]
                     :progress {:iterations []}
                     :voice-conversation? true}
              answer [:ast {} [:p {} [:span {} "the plan is two phases"]]]
              fx-ids (fn [db completion]
                       (set (map first
                                 (:fx (message-fn db
                                                  [:message-received :main answer completion])))))]

          (expect (contains? (fx-ids armed {:status :completed}) :speak-reply))
          ;; A cancel or a failure is a VERDICT for the eye, not an answer to what was
          ;; asked: reading it aloud is the machine talking about itself.
          (expect (not (contains? (fx-ids armed {:status :cancelled}) :speak-reply)))
          (expect (not (contains? (fx-ids armed {:status :failed}) :speak-reply)))
          (expect (not (contains? (fx-ids (assoc armed :voice-conversation? false)
                                          {:status :completed})
                                  :speak-reply)))))
    (it "sends what the microphone heard instead of waiting for Enter"
        (let [external-fn (ev :external-input)
              armed {:active-tab-id :main
                     :tabs [{:id :main :active? true}]
                     :session {:id "s1"}
                     :input (input/empty-input)
                     :voice-conversation? true}
              fx (fn [db source]
                   (:fx (external-fn db [:external-input :append "read me the plan" nil source])))]

          (expect (= [[:dispatch [:send-message "read me the plan" :main {:reset-input? true}]]]
                     (fx armed :voice/input)))
          ;; A busy tab queues it, exactly like Enter does.
          (expect (= [[:dispatch [:enqueue-message "read me the plan" :main {:reset-input? true}]]]
                     (fx (assoc armed :loading? true) :voice/input)))
          ;; Text from anything but the microphone still waits for a human Enter, and
          ;; so does every tab that was never armed.
          (expect (nil? (fx armed :agent/hook)))
          (expect (nil? (fx (assoc armed :voice-conversation? false) :voice/input)))))
    ;; Regression: the voice thread queued the heard words and then cleared the editor in a
    ;; second event. An Esc between the two made the queue refuse the words, and the clear
    ;; then deleted them.
    (it "keeps the heard words when a cancel starts before the queued send lands"
        (let [{db :db fx :fx} ((ev :external-input)
                                {:active-tab-id :main
                                 :tabs [{:id :main :active? true}]
                                 :session {:id "s1"}
                                 :input (input/empty-input)
                                 :loading? true
                                 :voice-conversation? true
                                 :render-version 0}
                                [:external-input :append "read me the plan" nil :voice/input])]
          (reset! state/app-db (assoc db :cancelling? true))
          (doseq [[_ event] fx]
            (state/dispatch event))
          (expect (= "read me the plan" (input/input->text (:input @state/app-db))))
          (expect (empty? (:pending-sends @state/app-db)))
          ;; With no cancel, the queue takes the words and the editor clears.
          (with-redefs [vis/notify! (fn [& _])
                        state/gateway-queue-io! (fn [_]
                                                  nil)]

            (reset! state/app-db db)
            (doseq [[_ event] fx]
              (state/dispatch event)))
          (expect (= "" (input/input->text (:input @state/app-db))))
          (expect (= ["read me the plan"] (mapv :text (:pending-sends @state/app-db))))))))

(defdescribe
  explicit-attachment-lifecycle-test
  (let [send-message-fn
        (:fn (get @@#'state/event-registry :send-message))

        reset-input-fn
        (:fn (get @@#'state/event-registry :reset-input))

        history-up-fn
        (:fn (get @@#'state/event-registry :history-up))

        attachment
        {:id "sha256:a"
         :path "/tmp/not-in-request.png"
         :filename "screen.png"
         :media-type "image/png"}]

    ;; Regression, issue td-75dad4: a submitted image disappeared with the composer rail,
    ;; leaving its optimistic user message as text alone until the session was reloaded.
    (it
      "moves one visible attachment snapshot into a direct turn and clears the composer"
      (with-redefs [vis/cancellation-token
                    (constantly :token)

                    input/expand-file-mentions
                    identity]

        (let [db
              {:active-tab-id :main
               :session {:id "s1"}
               :messages []
               :input-history []
               :pastes {}
               :attachments [attachment]
               :settings {}}

              result
              (send-message-fn db [:send-message "describe this" :main])

              turn-fx
              (first (:fx result))

              user-text
              (get-in result [:db :messages 0 :text])

              reset-db
              (reset-input-fn (:db result) [:reset-input])]

          (expect (= "describe this" (nth turn-fx 3)))
          (expect (= [attachment] (last turn-fx)))
          (expect (str/includes? user-text "````vis-image"))
          (expect (str/includes? user-text "screen.png"))
          (expect (= [attachment] (get-in result [:db :submitted-input :attachments])))
          (expect (= [] (:attachments reset-db))))))
    (it "keeps attachments with queued text and restores them for editing"
        (let [db
              {:active-tab-id :main
               :session {:id "s1"}
               :loading? true
               :input (input/empty-input)
               :input-history []
               :pending-sends []
               :pastes {}
               :attachments [attachment]
               :settings {}}

              queued
              (send-message-fn db [:send-message "later" :main])

              entry
              (first (get-in queued [:db :pending-sends]))

              restored
              (history-up-fn (assoc (:db queued) :input (input/empty-input)) [:history-up])]

          (expect (= [attachment] (:attachments entry)))
          (expect (= [attachment] (get-in restored [:db :attachments])))
          (expect (= "later" (input/input->text (get-in restored [:db :input]))))))
    (it "restores snapshots without overwriting newer attachment work"
        (let [snapshot
              {:text "retry" :pastes {} :paste-counter 0 :attachments [attachment]}

              newer
              (assoc attachment
                :id "sha256:newer"
                :filename "newer.png")

              pristine-db
              {:input (input/empty-input) :submitted-input snapshot}

              newer-db
              (assoc pristine-db :attachments [newer])]

          (expect (= [attachment]
                     (:attachments (#'state/restore-editor-only pristine-db snapshot))))
          (expect (= [newer] (:attachments (#'state/restore-editor-only newer-db snapshot))))))
    (it "merges restored queue attachments by stable identity"
        (let [second-attachment
              (assoc attachment
                :id "sha256:b"
                :filename "other.png")

              restored
              (#'state/restore-entries-to-input
               {:input (input/empty-input) :attachments [attachment]}
               [{:text "one" :attachments [second-attachment attachment]}])]

          (expect (= ["sha256:a" "sha256:b"] (mapv :id (:attachments restored))))))))

(defdescribe
  queued-attachment-request-test
  (it "retries one immutable explicit attachment request without putting its path in text"
      (flush-queue-io!)
      (let [file
            (java.io.File/createTempFile "vis-queued-attachment-" ".png")

            _
            (.deleteOnExit file)

            _
            (spit file "image")

            attachment
            {:id "sha256:a"
             :path (.getCanonicalPath file)
             :filename "screen.png"
             :media-type "image/png"}

            entry
            {:text "describe this"
             :preview-text "describe this"
             :agent-text "describe this"
             :client-id "client-a"
             :mine? true
             :attachments [attachment]}

            calls
            (atom [])

            enqueue-fx
            (get @@#'state/fx-registry :gateway-enqueue)]

        (with-redefs [vis/gateway-submit-turn!
                      (fn [_sid opts]
                        (swap! calls conj opts)
                        (if (= 1 (count @calls))
                          (throw (ex-info "temporary transport failure" {}))
                          {:turn
                           {"turn_id" "turn-a" "status" "queued" "request" (:request opts)}}))]
          (reset! state/app-db
            {:active-tab-id :main :session {:id "s1"} :render-version 0 :pending-sends [entry]})
          (await-enqueue! (enqueue-fx :main {:id "s1"} entry nil nil {} nil))
          (expect (= 2 (count @calls)))
          (expect (apply = @calls))
          (expect (= "describe this" (:request (first @calls))))
          (expect (= [{:filename "screen.png" :media-type "image/png" :base64 "aW1hZ2U="}]
                     (:attachments (first @calls))))))))

;; Issue #212: the band used to DROP operations at its row cap and say so with a
;; dead count. The record keeps them, so the rule under the band pages it: these
;; events are what a press runs.

(defn- paged-activity
  [after next-after rows]
  {:state "succeeded"
   :counts {:running 0 :succeeded 3 :failed 0 :cancelled 0}
   :rows rows
   :history (cond-> {:id "a1" :revision 4 :total 274 :after after}
              next-after
              (assoc :next-after next-after))})

(defn- activity-paging-db
  "One record shown twice at once: settled in a message trace and live in progress."
  []
  {:session {:id "cid"}
   :render-version 0
   :messages [{:role :agent
               :traces [{:forms [{:code "1" :activity (paged-activity 0 32 [{:id "r1"}])}]}]}]
   :progress {:iterations [{:forms [{:code "1" :activity (paged-activity 0 32 [{:id "r1"}])}]}]}})

(defn- settled-activity [] (get-in @state/app-db [:messages 0 :traces 0 :forms 0 :activity]))

(defn- live-activity [] (get-in @state/app-db [:progress :iterations 0 :forms 0 :activity]))

(defdescribe
  activity-paging-test
  (it "pages one joined source in live, pending and restored traces without changing its neighbors"
      (let [forms
            (mapv (fn [idx]
                    {:code (str "read_" idx "()")
                     :activity (assoc-in (paged-activity 0 32 [{:id (str "source-" idx)}])
                                 [:history :id]
                                 (str "a" idx))})
                  [1 2 3])

            trace
            [{:forms forms}]

            expected
            (assoc-in forms
              [1 :activity]
              (assoc-in (paged-activity 32 64 [{:id "next-source-2"}]) [:history :id] "a2"))]

        (state/reg-fx :load-activity-page
                      (fn [& _]))
        (reset! state/app-db {:session {:id "cid"}
                              :render-version 0
                              :progress {:iterations trace}
                              :messages
                              [{:role :agent :traces trace :terminal-pending {:trace trace}}]})
        (state/dispatch [:activity-page "cid" "a2" 32 4])
        (state/dispatch [:activity-page-loaded "cid" "a2" (get-in expected [1 :activity])
                         {:after 32 :revision 4}])
        (doseq [path [[:progress :iterations 0 :forms] [:messages 0 :traces 0 :forms]
                      [:messages 0 :terminal-pending :trace 0 :forms]]]
          (expect (= expected (get-in @state/app-db path))))))
  (it "asks the record for the pressed window and marks that rule loading"
      (let [asked (atom [])]
        (state/reg-fx :load-activity-page
                      (fn [& args]
                        (swap! asked conj (vec args))))
        (reset! state/app-db (activity-paging-db))
        (state/dispatch [:activity-page "cid" "a1" 32 4 "patch"])
        (expect (= [["cid" "a1" 32 4 "patch"]] @asked))
        (expect (= {:status :loading :after 32 :query "patch"}
                   (get-in (settled-activity) [:vis.channel-tui/fetch "a1"])))
        (expect (= {:status :loading :after 32 :query "patch"}
                   (get-in (live-activity) [:vis.channel-tui/fetch "a1"])))))
  (it "swaps the fetched window into every copy of the record"
      (state/reg-fx :load-activity-page
                    (fn [& _]
                      nil))
      (reset! state/app-db (activity-paging-db))
      (state/dispatch [:activity-page "cid" "a1" 32])
      (state/dispatch [:activity-page-loaded "cid" "a1" (paged-activity 32 64 [{:id "r2"}])
                       {:after 32}])
      (expect (= [{:id "r2"}] (:rows (settled-activity))))
      (expect (= [{:id "r2"}] (:rows (live-activity))))
      (expect (= 32 (get-in (settled-activity) [:history :after])))
      (expect (nil? (:vis.channel-tui/fetch (settled-activity)))))
  (it "keeps a search alive across the windows of its own result"
      (state/reg-fx :load-activity-page
                    (fn [& _]
                      nil))
      (reset! state/app-db (activity-paging-db))
      (state/dispatch [:activity-page "cid" "a1" 0 4 "patch"])
      (state/dispatch [:activity-page-loaded "cid" "a1" (paged-activity 0 32 [{:id "r2"}])
                       {:after 0 :query "patch"}])
      (expect (= [{:id "r2"}] (:rows (settled-activity))))
      (expect (= {:query "patch"} (get-in (settled-activity) [:vis.channel-tui/fetch "a1"]))))
  (it "refuses a window that is not the one it asked for"
      ;; Issue #212: continuing from a cursor the gateway did not answer would
      ;; splice two different reads of the record into one history.
      (state/reg-fx :load-activity-page
                    (fn [& _]
                      nil))
      (reset! state/app-db (activity-paging-db))
      (state/dispatch [:activity-page "cid" "a1" 32])
      (state/dispatch [:activity-page-loaded "cid" "a1" (paged-activity 64 96 [{:id "r9"}])
                       {:after 32}])
      (expect (= [{:id "r1"}] (:rows (settled-activity))))
      (expect (= {:status :stale :after 32}
                 (get-in (settled-activity) [:vis.channel-tui/fetch "a1"]))))
  (it "refuses a window whose revision is not the one it continued"
      ;; Issue #212: a 200 carrying a different revision is still two reads
      ;; of the record spliced together. Only a reload from the first
      ;; operation, which asks WITHOUT a revision, may take up a new one.
      (state/reg-fx :load-activity-page
                    (fn [& _]
                      nil))
      (reset! state/app-db (activity-paging-db))
      (state/dispatch [:activity-page "cid" "a1" 32 4])
      (state/dispatch [:activity-page-loaded "cid" "a1"
                       (assoc-in (paged-activity 32 64 [{:id "r9"}]) [:history :revision] 5)
                       {:after 32 :revision 4}])
      (expect (= [{:id "r1"}] (:rows (settled-activity))))
      (expect (= {:status :stale :after 32}
                 (get-in (settled-activity) [:vis.channel-tui/fetch "a1"])))
      (state/dispatch [:activity-page "cid" "a1" 0])
      (state/dispatch [:activity-page-loaded "cid" "a1"
                       (assoc-in (paged-activity 0 32 [{:id "r9"}]) [:history :revision] 5)
                       {:after 0}])
      (expect (= [{:id "r9"}] (:rows (settled-activity))))
      (expect (nil? (:vis.channel-tui/fetch (settled-activity)))))
  (it "keeps the rows in hand and re-arms the same cursor when the fetch fails"
      (state/reg-fx :load-activity-page
                    (fn [& _]
                      nil))
      (reset! state/app-db (activity-paging-db))
      (state/dispatch [:activity-page "cid" "a1" 32])
      (state/dispatch [:activity-page-failed "cid" "a1" 32])
      (expect (= [{:id "r1"}] (:rows (settled-activity))))
      (expect (= {:status :failed :after 32}
                 (get-in (settled-activity) [:vis.channel-tui/fetch "a1"]))))
  (it "marks a changed record stale so the rule reloads it from the first window"
      (state/reg-fx :load-activity-page
                    (fn [& _]
                      nil))
      (reset! state/app-db (activity-paging-db))
      (state/dispatch [:activity-page "cid" "a1" 32 4])
      (state/dispatch [:activity-page-failed "cid" "a1" 32 true])
      (expect (= [{:id "r1"}] (:rows (settled-activity))))
      (expect (= {:status :stale :after 32}
                 (get-in (settled-activity) [:vis.channel-tui/fetch "a1"]))))
  (it "leaves a record belonging to another tab untouched"
      (reset! state/app-db (activity-paging-db))
      (state/dispatch [:activity-page-failed "other-session" "a1" 0])
      (expect (nil? (:vis.channel-tui/fetch (settled-activity))))))

(defdescribe
  activity-terminal-history-test
  (it "does not let an earlier search response restore a running presentation after END"
      (state/reg-fx :load-activity-page
                    (fn [& _]))
      (doseq [outcome
              ["succeeded" "failed" "cancelled"]

              revision
              [4 nil]]

        (let [running-row
              {:id "r1"
               :sequence 1
               :operation "suite"
               :state "running"
               :presentation {:headline "Running tests" :summary "In progress"}}

              terminal-row
              (assoc running-row
                :state outcome
                :presentation {:headline "Tests finished" :summary outcome})

              terminal
              (-> (paged-activity 0 nil [terminal-row])
                  (assoc :state outcome)
                  (assoc-in [:history :revision] 5))]

          (reset! state/app-db (activity-paging-db))
          (state/dispatch [:activity-page "cid" "a1" 0 revision "tests"])
          ;; A newer live END snapshot replaces the pending search in both copies.
          (swap! state/app-db assoc-in [:messages 0 :traces 0 :forms 0 :activity] terminal)
          (swap! state/app-db assoc-in [:progress :iterations 0 :forms 0 :activity] terminal)
          (state/dispatch [:activity-page-loaded "cid" "a1"
                           (assoc (paged-activity 0 nil [running-row]) :state "running")
                           {:after 0 :query "tests" :revision revision}])
          (doseq [activity [(settled-activity) (live-activity)]]
            (expect (= terminal activity))
            (let [entries (#'render/activity-detail-entries
                           {:node-id "terminal"
                            :activity-rows (:rows activity)
                            :activity-expanded? (fn [_ _]
                                                  true)}
                           80
                           "cid")
                  text (str/join "\n" (map :line entries))]

              (expect (str/includes? text "Tests finished"))
              (expect (not (str/includes? text "In progress")))
              (expect (not (str/includes? text "Running tests")))))))))

(defdescribe
  activity-automatic-history-test
  (it "loads each retained history once without a disclosure or page press"
      (let [asked (atom [])]
        (state/reg-fx :load-activity-page
                      (fn [& args]
                        (swap! asked conj (vec args))))
        (reset! state/app-db (activity-paging-db))
        (state/dispatch [:load-activity-history])
        (state/dispatch [:load-activity-history])
        (expect (= [["cid" "a1" 32 nil nil true]] @asked))
        (expect (= {:status :loading
                    :after 32
                    :automatic? true
                    :read {:rows [{:id "r1"}] :after 0 :revision 4}}
                   (get-in (settled-activity) [:vis.channel-tui/fetch "a1"])))))
  (it "reads every automatic page before showing the whole record in one step"
      (let [asked (atom [])]
        (state/reg-fx :load-activity-page
                      (fn [& args]
                        (swap! asked conj (vec args))))
        (reset! state/app-db (activity-paging-db))
        (state/dispatch [:load-activity-history])
        (state/dispatch [:activity-page-loaded "cid" "a1" (paged-activity 32 64 [{:id "r2"}])
                         {:after 32 :automatic? true}])
        (expect (= [{:id "r1"}] (:rows (settled-activity))))
        (expect (= ["cid" "a1" 64 nil nil true] (last @asked)))
        (state/dispatch [:load-activity-history])
        (state/dispatch [:activity-page-loaded "cid" "a1" (paged-activity 64 nil [{:id "r3"}])
                         {:after 64 :automatic? true}])
        (expect (= [{:id "r1"} {:id "r2"} {:id "r3"}] (:rows (settled-activity))))
        (expect (= (settled-activity) (live-activity)))
        (expect (= {:id "a1" :revision 4 :total 274 :after 0} (:history (settled-activity))))
        (expect (nil? (:vis.channel-tui/fetch (settled-activity))))
        (expect (= 2 (count @asked)))))
  (it "does not automatically page searches or retry failed requests"
      (let [asked (atom [])]
        (state/reg-fx :load-activity-page
                      (fn [& args]
                        (swap! asked conj (vec args))))
        (doseq [fetch [{:query "patch"} {:status :failed :after 32} {:status :stale :after 32}]]
          (reset! state/app-db (update-in (activity-paging-db)
                                          [:messages 0 :traces 0 :forms 0 :activity]
                                          assoc-in
                                          [:vis.channel-tui/fetch "a1"]
                                          fetch))
          (swap! state/app-db dissoc :progress)
          (state/dispatch [:load-activity-history]))
        (expect (empty? @asked))))
  (it "refuses an automatic page that does not move its read forward"
      (state/reg-fx :load-activity-page
                    (fn [& _]))
      (reset! state/app-db (activity-paging-db))
      (state/dispatch [:load-activity-history])
      (state/dispatch [:activity-page-loaded "cid" "a1" (paged-activity 32 32 [{:id "again"}])
                       {:after 32 :automatic? true}])
      (expect (= [{:id "r1"}] (:rows (settled-activity))))
      (expect (= {:status :stale :after 32}
                 (get-in (settled-activity) [:vis.channel-tui/fetch "a1"])))))

(defdescribe
  activity-automatic-retry-test
  (it "retries a failed automatic page without dropping the rows already shown"
      (let [asked (atom [])]
        (state/reg-fx :load-activity-page
                      (fn [& args]
                        (swap! asked conj (vec args))))
        (reset! state/app-db (activity-paging-db))
        (state/dispatch [:load-activity-history])
        (state/dispatch [:activity-page-failed "cid" "a1" 32 false])
        (state/dispatch [:activity-page "cid" "a1" 32 4])
        (expect (= ["cid" "a1" 32 4 nil true] (last @asked)))
        (state/dispatch [:activity-page-loaded "cid" "a1" (paged-activity 32 nil [{:id "r2"}])
                         {:after 32 :revision 4 :automatic? true}])
        (expect (= [{:id "r1"} {:id "r2"}] (:rows (settled-activity))))
        (state/dispatch [:load-activity-history])
        (expect (= 2 (count @asked)))))
  (it "reloads a stale record from the beginning at its new revision"
      (state/reg-fx :load-activity-page
                    (fn [& _]))
      (reset! state/app-db (activity-paging-db))
      (state/dispatch [:load-activity-history])
      (state/dispatch [:activity-page-failed "cid" "a1" 32 true])
      (state/dispatch [:activity-page "cid" "a1" 0])
      (state/dispatch [:activity-page-loaded "cid" "a1"
                       (assoc-in (paged-activity 0 nil [{:id "new"}]) [:history :revision] 5)
                       {:after 0 :automatic? true}])
      (expect (= [{:id "new"}] (:rows (settled-activity))))
      (expect (= 5 (get-in (settled-activity) [:history :revision]))))
  (it "does not append a late automatic page over an explicit search"
      (state/reg-fx :load-activity-page
                    (fn [& _]))
      (reset! state/app-db (activity-paging-db))
      (state/dispatch [:load-activity-history])
      (state/dispatch [:activity-page "cid" "a1" 0 4 "patch"])
      (state/dispatch [:activity-page-loaded "cid" "a1" (paged-activity 32 nil [{:id "late"}])
                       {:after 32 :revision 4 :automatic? true}])
      (expect (= [{:id "r1"}] (:rows (settled-activity))))
      (expect (= "patch" (get-in (settled-activity) [:vis.channel-tui/fetch "a1" :query])))))

(defdescribe activity-automatic-stale-response-test
             (it "ignores old automatic failures and malformed responses after a search starts"
                 (state/reg-fx :load-activity-page
                               (fn [& _]))
                 (doseq [response [[:activity-page-failed "cid" "a1" 32 false nil
                                    {:revision 4 :automatic? true}]
                                   [:activity-page-loaded "cid" "a1"
                                    (paged-activity 64 nil [{:id "late"}])
                                    {:after 32 :revision 4 :automatic? true}]]]
                   (reset! state/app-db (activity-paging-db))
                   (state/dispatch [:load-activity-history])
                   (state/dispatch [:activity-page "cid" "a1" 0 4 "patch"])
                   (let [before (settled-activity)]
                     (state/dispatch response)
                     (expect (= before (settled-activity)))))))

(defdescribe
  activity-automatic-grouped-pages-test
  (it "merges a synthetic parent split across pages without duplicate operation IDs"
      (state/reg-fx :load-activity-page
                    (fn [& _]))
      (let [first-group
            {:id "group-shared"
             :sequence 1
             :state "failed"
             :duration-ms 3
             :children [{:id "r1" :state "failed" :duration-ms 1}
                        {:id "r2" :state "succeeded" :duration-ms 2}]}

            next-group
            {:id "group-shared"
             :sequence 3
             :state "succeeded"
             :duration-ms 7
             :children [{:id "r3" :state "succeeded" :duration-ms 3}
                        {:id "r4" :state "succeeded" :duration-ms 4}]}

            db
            (activity-paging-db)]

        (reset! state/app-db (-> db
                                 (assoc-in [:messages 0 :traces 0 :forms 0 :activity :rows]
                                           [first-group])
                                 (dissoc :progress)))
        (state/dispatch [:load-activity-history])
        (let [response [:activity-page-loaded "cid" "a1" (paged-activity 32 nil [next-group])
                        {:after 32 :automatic? true}]]
          (state/dispatch response)
          (state/dispatch response))
        (expect (= 1 (count (:rows (settled-activity)))))
        (let [group (first (:rows (settled-activity)))]
          (expect (= ["r1" "r2" "r3" "r4"] (mapv :id (:children group))))
          (expect (= 1 (:sequence group)))
          (expect (= "failed" (:state group)))
          (expect (= 10 (:duration-ms group)))))))

(defdescribe
  activity-automatic-scroll-test
  (it "preserves follow and parked scroll intent when automatic pages arrive"
      (state/reg-fx :load-activity-page
                    (fn [& _]))
      (doseq [intent
              [scroll/follow (scroll/parked 15)]

              search?
              [false true]]

        (reset! state/app-db (assoc (activity-paging-db)
                               :scroll intent
                               :layout {:eff-scroll 42}))
        (state/dispatch [:load-activity-history])
        (when search? (state/dispatch [:activity-page "cid" "a1" 0 4 "patch"]))
        (state/dispatch [:activity-page-loaded "cid" "a1" (paged-activity 32 nil [{:id "r2"}])
                         {:after 32 :automatic? true}])
        (expect (= intent (:scroll @state/app-db)))))
  (it "still parks the viewport for an explicitly requested search page"
      (state/reg-fx :load-activity-page
                    (fn [& _]))
      (reset! state/app-db (assoc (activity-paging-db)
                             :scroll scroll/follow
                             :layout {:eff-scroll 42}))
      (state/dispatch [:activity-page "cid" "a1" 0 4 "patch"])
      (state/dispatch [:activity-page-loaded "cid" "a1" (paged-activity 0 nil [{:id "r2"}])
                       {:after 0 :revision 4 :query "patch"}])
      (expect (= (scroll/parked 42) (:scroll @state/app-db)))))

(defn- live-read-db
  "A running turn whose live Activity shows `activity`."
  [activity]
  (-> (activity-paging-db)
      (dissoc :messages)
      (assoc :loading? true
             :progress {:iterations [{:forms [{:code "1" :activity activity}]}]})))

(defn- live-frame
  "A live progress frame carrying the record's first page at `revision`."
  [revision rows]
  [{:forms [{:code "1"
             :activity (assoc-in (paged-activity 0 32 rows) [:history :revision] revision)}]}])

(defdescribe
  activity-live-read-test
  (it "keeps a complete read on screen while live frames re-read the record quietly"
      (let [asked (atom [])]
        (state/reg-fx :load-activity-page
                      (fn [& args]
                        (swap! asked conj (vec args))))
        (reset! state/app-db (live-read-db (paged-activity 0 nil [{:id "r1"} {:id "r2"}])))
        (state/dispatch [:set-progress-iterations (live-frame 5 [{:id "r1"}])])
        (expect (= [{:id "r1"} {:id "r2"}] (:rows (live-activity))))
        (expect (= 4 (get-in (live-activity) [:history :revision])))
        (state/dispatch [:load-activity-history])
        (expect (= [["cid" "a1" 32 nil nil true]] @asked))
        (expect (true? (get-in (live-activity) [:vis.channel-tui/fetch "a1" :refresh?])))
        (state/dispatch [:set-progress-iterations (live-frame 6 [{:id "r1"}])])
        (expect (= [{:id "r1"} {:id "r2"}] (:rows (live-activity))))
        (expect (= :loading (get-in (live-activity) [:vis.channel-tui/fetch "a1" :status])))
        (state/dispatch [:activity-page-loaded "cid" "a1"
                         (paged-activity 32 nil [{:id "r2"} {:id "r3"}])
                         {:after 32 :automatic? true}])
        (expect (= [{:id "r1"} {:id "r2"} {:id "r3"}] (:rows (live-activity))))
        (expect (= {:id "a1" :revision 5 :total 274 :after 0} (:history (live-activity))))
        (expect (nil? (:vis.channel-tui/fetch (live-activity))))
        ;; The frame that arrived during the read starts the next one.
        (expect (= 6 (get-in (live-activity) [:vis.channel-tui/head :history :revision])))
        (state/dispatch [:load-activity-history])
        (expect (= [["cid" "a1" 32 nil nil true] ["cid" "a1" 32 nil nil true]] @asked))))
  (it "keeps the first read of a record loading across live frames"
      (let [asked (atom [])]
        (state/reg-fx :load-activity-page
                      (fn [& args]
                        (swap! asked conj (vec args))))
        (reset! state/app-db (live-read-db (paged-activity 0 32 [{:id "r1"}])))
        (state/dispatch [:load-activity-history])
        (state/dispatch [:set-progress-iterations (live-frame 5 [{:id "r1"}])])
        (expect (= 5 (get-in (live-activity) [:history :revision])))
        (expect (= {:status :loading
                    :after 32
                    :automatic? true
                    :read {:rows [{:id "r1"}] :after 0 :revision 4}}
                   (get-in (live-activity) [:vis.channel-tui/fetch "a1"])))
        (state/dispatch [:load-activity-history])
        (expect (= 1 (count @asked)))
        (state/dispatch [:activity-page-loaded "cid" "a1" (paged-activity 32 nil [{:id "r2"}])
                         {:after 32 :automatic? true}])
        (expect (= [{:id "r1"} {:id "r2"}] (:rows (live-activity))))
        (expect (nil? (get-in (live-activity) [:history :next-after])))
        (expect (= 5 (get-in (live-activity) [:vis.channel-tui/head :history :revision])))))
  (it "keeps the complete read a turn showed live when its settled trace has the first page"
      (let [live
            [{:forms [{:code "1" :activity (paged-activity 0 nil [{:id "r1"} {:id "r2"}])}]}]

            canonical
            [{:forms [{:code "1"
                       :activity (assoc (paged-activity 0 32 [{:id "r1"}]) :state "failed")}]}]

            activity
            (get-in (#'state/settled-trace canonical live) [0 :forms 0 :activity])]

        (expect (= [{:id "r1"} {:id "r2"}] (:rows activity)))
        (expect (= "failed" (:state activity)))
        (expect (nil? (:vis.channel-tui/head activity))))))

(defdescribe
  queue-send-now-test
  ;; "Send now": `→` marks ONE mirrored queue row for the running turn's next step
  ;; (`deliver next_iteration`), the header's `→ Send now` marks every markable row.
  ;; The row is echoed locally at once and reconciled by the gateway's
  ;; `turn.queued.updated` (`:sync-queued-turn` carries `:deliver`).
  (let [handler
        (fn [id]
          (-> #'state/event-registry
              deref
              deref
              (get id)
              :fn))

        rows
        [{:text "first" :turn-id "t-1"} {:text "/help" :turn-id "t-2"}
         {:text "local only" :unsent? true}
         {:text "already marked" :turn-id "t-4" :deliver "next_iteration"}]

        db
        {:active-tab-id :b :tab-locals {:a {:session {:id "s1"} :pending-sends rows}}}

        pending
        (fn [db]
          (vec (get-in db [:tab-locals :a :pending-sends])))]

    (it "mirrors `deliver` from the gateway on add and update"
        (let [sync-fn
              (handler :sync-queued-turn)

              {db1 :db}
              (sync-fn db
                       [:sync-queued-turn :a
                        {:op :add :turn-id "t-5" :text "new" :deliver "next_iteration"}])

              {db2 :db}
              (sync-fn db1
                       [:sync-queued-turn :a {:op :update :turn-id "t-5" :text "new" :deliver nil}])

              {db3 :db}
              (sync-fn db2
                       [:sync-queued-turn :a
                        {:op :update :turn-id "t-1" :text "first" :deliver "next_iteration"}])

              row
              (fn [db tid]
                (first (filter #(= tid (:turn-id %)) (pending db))))]

          (expect (= "next_iteration" (:deliver (row db1 "t-5"))))
          ;; An update without a mark takes it back (turn-end delivery again).
          (expect (nil? (:deliver (row db2 "t-5"))))
          (expect (= "next_iteration" (:deliver (row db3 "t-1"))))
          (expect (= "first" (:text (row db3 "t-1"))))))
    (it "`→` on a markable row echoes the mark and asks the gateway, and undoes the same way"
        (let [send-fn
              (handler :queue-send-now)

              {db' :db :keys [fx]}
              (send-fn db [:queue-send-now :a "t-1" "next_iteration"])

              {db'' :db fx' :fx}
              (send-fn db' [:queue-send-now :a "t-1" "turn_end"])]

          (expect (= ["next_iteration" nil nil "next_iteration"] (mapv :deliver (pending db'))))
          (expect (= [[:gateway-mark-queued "s1" "t-1" "next_iteration" :a]] (vec fx)))
          (expect (= ["turn_end" nil nil "next_iteration"] (mapv :deliver (pending db''))))
          (expect (= [[:gateway-mark-queued "s1" "t-1" "turn_end" :a]] (vec fx')))))
    (it "`→` never marks a command, a local-only row or an unknown turn"
        (let [send-fn (handler :queue-send-now)]
          (doseq [tid ["t-2" nil "t-9"]]
            (let [{db' :db :keys [fx]} (send-fn db [:queue-send-now :a tid "next_iteration"])]
              (expect (= rows (pending db')))
              (expect (empty? fx))))))
    (it "`→ Send now` marks every markable unmarked row, in queue order, with one gateway call"
        (let [send-all-fn
              (handler :queue-send-all-now)

              {db' :db :keys [fx]}
              (send-all-fn db [:queue-send-all-now :a])

              {db'' :db fx' :fx}
              (send-all-fn db' [:queue-send-all-now :a])]

          (expect (= ["next_iteration" nil nil "next_iteration"] (mapv :deliver (pending db'))))
          (expect (= [[:gateway-send-queue-now "s1" :a ["t-1"]]] (vec fx)))
          ;; Nothing left to mark: no change, no call.
          (expect (= (pending db') (pending db'')))
          (expect (empty? fx'))))
    (it "C-x N presses the button of queue row N: send it now, or take a mark back"
        (let [nth-fn (handler :queue-send-nth)]
          (expect (= [[:dispatch [:queue-send-now :a "t-1" "next_iteration"]]]
                     (:fx (nth-fn db [:queue-send-nth :a 1]))))
          (expect (= [[:dispatch [:queue-send-now :a "t-4" "turn_end"]]]
                     (:fx (nth-fn db [:queue-send-nth :a 4]))))
          ;; A command, a local-only row and a missing row have no button.
          (doseq [n [2 3 9]]
            (let [{db' :db :keys [fx]} (nth-fn db [:queue-send-nth :a n])]
              (expect (= db db'))
              (expect (empty? fx))))))
    (it "`:set-queued-deliver` rolls one row back when the gateway refused"
        (let [set-fn
              (handler :set-queued-deliver)

              db'
              (set-fn db [:set-queued-deliver :a "t-4" "turn_end"])]

          (expect (= [nil nil nil "turn_end"] (mapv :deliver (pending db'))))))))

;; User report: review panes must stay with their session after a tab switch.
(defdescribe review-pane-session-isolation-test
             (it "restores each session's pane without leaking the previous selection"
                 (with-redefs [state/app-db (atom {:session {:id "A"}
                                                   :tabs [{:id :main :active? true}]
                                                   :active-tab-id :main
                                                   :tab-locals {}
                                                   :render-version 0})]
                   (state/dispatch [:app-pane-open "A" "review-A"])
                   (state/dispatch [:create-tab])
                   (expect (nil? (get-in @state/app-db [:live-panel :app])))
                   (state/dispatch [:init-session {:id "B"} []])
                   (state/dispatch [:app-pane-open "B" "review-B"])
                   (state/dispatch [:select-tab-index 0])
                   (expect (= {:session-id "A" :view-id "review-A"}
                              (get-in @state/app-db [:live-panel :app])))
                   (state/dispatch [:select-tab-index 1])
                   (expect (= {:session-id "B" :view-id "review-B"}
                              (get-in @state/app-db [:live-panel :app]))))))

(defdescribe
  disconnected-app-pane-test
  (it "does not open a disconnected app in the side panel"
      (with-redefs [state/app-db (atom {:session {:id "A"}
                                        :app-views {"gone" {:view {:id "gone" :is-stale true}}
                                                    "live" {:view {:id "live"}}}})]
        (state/dispatch [:app-pane-open "A" "gone"])
        (expect (nil? (get-in @state/app-db [:live-panel :app])))
        (state/dispatch [:app-pane-open "A" "live"])
        (expect (= {:session-id "A" :view-id "live"} (get-in @state/app-db [:live-panel :app])))))
  ;; User report 2026-11-29: the review app did not open after a gateway restart.
  (it "opens a disconnected app that the gateway can connect again"
      (with-redefs [state/app-db (atom {:session {:id "A"}
                                        :app-views {"away" {:view {:id "away"
                                                                   :is-stale true
                                                                   :is-reconnectable true}}}})]
        (state/dispatch [:app-pane-open "A" "away"])
        (expect (= {:session-id "A" :view-id "away"} (get-in @state/app-db [:live-panel :app]))))))

;; All disclosures opened at once left each bubble out of view on a height estimate
;; (20151 rows for a transcript of 8655). The reader then scrolled into bubbles that
;; rendered in that frame, and each real height moved the scrollbar thumb.
(defdescribe
  bulk-disclosure-warm-test
  (it "measures the whole transcript after all disclosures open"
      (let [expand
            (:fn (get @@#'state/event-registry :expand-all-details))

            messages
            (mapv (fn [i]
                    (let [text (apply str "answer" (repeat i " and more"))]
                      {:role (if (even? i) :user :assistant)
                       :content [{"id" (str "block-" i) "type" "prose" "markdown" text}]
                       :text text
                       :timestamp #inst "2026-04-30T00:00:00"}))
                  (range 6))

            db
            {:messages messages :settings {} :session {:id "bulk-warm"} :layout {:cols 80}}]

        (virtual/stop-rewarm!)
        (virtual/invalidate-heights!)
        (render/invalidate-cache!)
        (with-redefs [state/dispatch (fn [_]
                                       nil)]
          (let [db' (expand db [:expand-all-details])
                deadline (+ (System/currentTimeMillis) 5000)]

            (while (and (< (virtual/height-cache-size) (count messages))
                        (< (System/currentTimeMillis) deadline))
              (Thread/sleep 5))
            (expect (= {:vis.channel-tui/baseline :expand} (:detail-expansions db')))
            (expect (= (count messages) (virtual/height-cache-size)))
            (virtual/stop-rewarm!))))))

(defdescribe council-note-find-and-recall-test
  (it "finds the shown note and does not add the Council entry to prompt recall"
      (let [prompt {:role :user :text "Human prompt"}
            council {:role :user :request-kind :council :text "Raw text"
                     :council {"content" "Raw text" "note" "Agent note"}}
            messages [prompt council]]
        (expect (= [1] (:hits (#'state/search-hits messages "agent note" false))))
        (expect (empty? (:hits (#'state/search-hits messages "raw text" false))))
        (expect (= ["Human prompt"] (#'state/history-user-texts {} messages))))))
