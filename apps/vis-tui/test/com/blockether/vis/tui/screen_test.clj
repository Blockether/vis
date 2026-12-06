(ns com.blockether.vis.tui.screen-test
  "Tests for the TUI channel entry point. The bulk of the namespace
   is Lanterna-bound and exercised by the integration smoke + render
   benchmark; this suite focuses on the pure helpers - currently the
   `--session-id` / `--resume` argument parser, where a silent
   accept of unknown flags previously masked typos like
   `--sessions-id`."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [com.blockether.vis.tui.agent-team :as agent-team]
            [com.blockether.vis.tui.app-surface :as app-surface]
            [com.blockether.vis.contract.document :as document]
            [com.blockether.vis.contract.gateway :as gateway-contract]
            [com.blockether.vis.tui.client :as vis]
            [com.blockether.vis.tui.artifact-inspector :as artifact-inspector]
            [com.blockether.vis.tui.capture :as cap]
            [com.blockether.vis.tui.chat :as chat]
            [com.blockether.vis.tui.chat-test :as chat-fixture]
            [com.blockether.vis.tui.attachment-intake-test :as intake-fixture]
            [com.blockether.vis.tui.dialogs :as dlg]
            [com.blockether.vis.tui.file-picker :as picker]
            [com.blockether.vis.tui.input :as input]
            [com.blockether.vis.tui.live-view :as lv]
            [com.blockether.vis.tui.live-view-test :as live-fixture]
            [com.blockether.vis.tui.notifications :as notifications]
            [com.blockether.vis.tui.interactions :as interactions]
            [com.blockether.vis.tui.keymap :as keymap]
            [com.blockether.vis.tui.markers :as m]
            [com.blockether.vis.tui.projects :as projects]
            [com.blockether.vis.tui.render :as render]
            [com.blockether.vis.tui.scroll :as scroll]
            [com.blockether.vis.tui.screen :as screen]
            [com.blockether.vis.tui.selection :as selection]
            [com.blockether.vis.tui.state :as state]
            [com.blockether.vis.tui.terminal-image :as timg]
            [com.blockether.vis.tui.terminals :as term]
            [com.blockether.vis.tui.theme :as theme]
            [com.blockether.vis.tui.virtual :as virtual]
            [com.blockether.vis.tui.workspace :as workspace]
            [com.blockether.vis.tui.external-opener :as opener]
            [taoensso.telemere :as tel]
            [lazytest.core :refer [defdescribe describe it expect]])
  (:import [com.googlecode.lanterna TerminalPosition TerminalSize]
           [com.googlecode.lanterna.screen TerminalScreen]
           [com.googlecode.lanterna.input KeyStroke KeyType MouseAction MouseActionType]
           [java.util.concurrent.locks ReentrantLock]
           [com.googlecode.lanterna.terminal.ansi ANSITerminal]
           [com.googlecode.lanterna.terminal.virtual DefaultVirtualTerminal]
           [java.io ByteArrayInputStream ByteArrayOutputStream]
           [java.nio.charset StandardCharsets]))

(defn- with-live-progress
  "Send live frames with a manual clock and timer."
  [check!]
  (let [sid "s1"
        tid "t1"
        db (atom {:session {:id sid} :active-tab-id :main :messages []})
        sink (atom nil)
        clock (atom 0)
        timers (atom [])
        dispatches (atom [])
        dispatch! state/dispatch
        frame! (fn [frame] (@sink (merge {"turn_id" tid "iteration" 1} frame)))
        snapshot! (fn [& frames]
                    (@sink {"type" "session.attached" "session_id" sid "epoch" "epoch"
                            "turn" {"turn_id" tid "iteration" 1
                                    "frames" (into [{"type" "turn.started" "turn_id" tid "request" "Review"}]
                                                   frames)}}))]
    (with-redefs-fn {#'state/app-db db
                     #'state/dispatch (fn [event] (swap! dispatches conj (first event)) (dispatch! event))
                     #'vis/subscribe-tab! (fn [_ f] (reset! sink f) (fn []))
                     #'vis/worker-future (fn [& _])
                     #'screen/progress-clock-ms #(long @clock)
                     #'screen/schedule-progress-flush!
                     (fn [task delay]
                       (let [future (java.util.concurrent.FutureTask. ^Runnable task nil)]
                         (swap! timers conj {:task task :delay delay :future future})
                         future))}
      (fn []
        (let [stop (#'screen/subscribe-session-live! sid)]
          (try
            (snapshot!)
            (reset! dispatches [])
            (check! {:frame! frame! :snapshot! snapshot! :clock clock :timers timers
                     :delta! (fn [block field offset text]
                               (frame! {"type" "content.block.delta" "block_id" block
                                        "field" field "offset" offset "text" text}))
                     :paints #(count @dispatches)
                     :progress #(first (get-in @db [:progress :iterations]))})
            (finally (stop))))))))

(defdescribe attach-snapshot-test
  (it "paints the open step and its progress from one frame"
      (let [frame (get-in (chat-fixture/attach-fixture) ["attaches" 0 "attached"])
            sid (get frame "session_id")
            sink (atom nil)
            reads (atom [])
            db (atom {:session {:id sid} :active-tab-id :main :messages []})]
        (with-redefs [state/app-db db
                      vis/subscribe-tab! (fn [_ f] (reset! sink f) (fn []))
                      vis/worker-future (fn [name _] (swap! reads conj name))
                      vis/refresh-session-model! (constantly nil)]
          (let [stop (#'screen/subscribe-session-live! sid)]
            (try
              (@sink frame)
              (expect (= (get-in frame ["turn" "turn_id"]) (:gateway-turn-id @db)))
              (expect (:loading? @db))
              (expect (= :running-block (get-in @db [:progress :stream-timeline 3 :activity])))
              (expect (= [2] (mapv :position (get-in @db [:progress :iterations]))))
              (expect (some #{"tui-read-queue"} @reads))
              (finally (stop)))))))
  (it "flushes the latest dropped timeline within the throttle window when the stream stalls"
      (with-live-progress
        (fn [{:keys [clock timers delta! paints progress]}]
          (delta! "reasoning" "text" 0 "Start.")
          (doseq [i (range 1 101)]
            (reset! clock (+ 10 (quot i 2)))
            (delta! "reasoning" "text" 6 (str " Thought " i "."))
            (delta! "content" "markdown" 0 (str "Answer " i)))
          (expect (= 1 (paints)))
          (expect (= [70] (mapv :delay @timers)))
          (reset! clock 80)
          ((:task (first @timers)))
          (expect (= 2 (paints)))
          (expect (= ["Start. Thought 100." "Answer 100"]
                     ((juxt :thinking :content-stream) (progress)))))))
  (it "a fresh chunk arriving on the trailing edge cancels the scheduled flush"
      (with-live-progress
        (fn [{:keys [clock timers delta! paints progress]}]
          (delta! "reasoning" "text" 0 "Start.")
          (reset! clock 30)
          (delta! "reasoning" "text" 6 " Wait.")
          (let [{:keys [task ^java.util.concurrent.Future future]} (first @timers)]
            (reset! clock 80)
            (delta! "reasoning" "text" 6 " Continue.")
            (expect (.isCancelled future))
            (task)
            (expect (= 2 (paints)))
            (expect (= "Start. Continue." (:thinking (progress))))))))
  (it "a lifecycle chunk arriving between drops cancels the trailing flush"
      (with-live-progress
        (fn [{:keys [timers delta! frame! paints progress]}]
          (delta! "reasoning" "text" 0 "Start.")
          (delta! "reasoning" "text" 6 " Finish.")
          (expect (= 1 (paints)))
          (frame! {"type" "block.started" "form_index" 0 "code" "print('ready')"})
          (expect (= "Start. Finish." (:thinking (progress))))
          (expect (= "print('ready')" (get-in (progress) [:forms 0 :code])))
          ((:task (first @timers)))
          (expect (= 2 (paints))))))
  (it "a form-result dispatch cancels the stale reasoning flush; code is not wiped"
      (with-live-progress
        (fn [{:keys [timers delta! frame! paints progress]}]
          (delta! "reasoning" "text" 0 "Start.")
          (delta! "reasoning" "text" 6 " Finish.")
          (frame! {"type" "block.output" "form_index" 0 "code" "print('ready')" "stdout" "ready"})
          (expect (= 2 (paints)))
          ((:task (first @timers)))
          (expect (= 2 (paints)))
          (expect (= "print('ready')" (get-in (progress) [:forms 0 :code]))))))
  (it "discards pending progress when a new snapshot arrives"
      (with-live-progress
        (fn [{:keys [timers delta! snapshot! paints progress]}]
          (delta! "reasoning" "text" 0 "Start.")
          (delta! "reasoning" "text" 6 " Old.")
          (snapshot! {"type" "content.block.delta" "turn_id" "t1" "iteration" 1
                      "block_id" "reasoning" "field" "text" "offset" 0 "text" "New snapshot."})
          (expect (= "New snapshot." (:thinking (progress))))
          ((:task (first @timers)))
          (expect (= 2 (paints)))
          (expect (= "New snapshot." (:thinking (progress)))))))
  (it "shows the newest text at a nonzero offset in a partial step"
      (doseq [[field column] [["markdown" :content-stream] ["text" :thinking]]]
        (let [sid "s1"
              db (atom {:session {:id sid} :active-tab-id :main :messages []})
              sink (atom nil)
              delta {"type" "content.block.delta" "turn_id" "t1" "iteration" 2
                     "block_id" "t1:content:2" "field" field "offset" 65536
                     "text" "Newest text"}
              seed {"type" "turn.started" "turn_id" "t1" "request" "Review"}
              step #(first (get-in @db [:progress :iterations]))]
          (with-redefs [state/app-db db
                        vis/subscribe-tab! (fn [_ f] (reset! sink f) (fn []))
                        vis/worker-future (fn [& _])]
            (let [stop (#'screen/subscribe-session-live! sid)]
              (try
                (@sink {"type" "session.attached" "session_id" sid "epoch" "epoch"
                        "turn" {"turn_id" "t1" "iteration" 2 "is_truncated" true
                                 "frames" [seed delta]}})
                (expect (= [1 true "Newest text"]
                           ((juxt :position :is-partial column) (step))) field)
                (@sink (assoc delta "offset" 65547 "text" " continues"))
                (expect (= [true "Newest text continues"]
                           ((juxt :is-partial column) (step))) field)
                (finally (stop))))))))
  (it "shows the running turn from a bounded seed and reads its full request"
      (let [{:strs [state log]} (some #(when (= "long request keeps a bounded start" (get % "name")) %)
                                      (get (chat-fixture/attach-fixture) "compactions"))
            {:strs [session_id turn_id request]} (first log)
            seed (get-in state ["frames" 0 "request"])
            db (atom {:session {:id session_id} :active-tab-id :main :messages []})
            sink (atom nil)
            read! (atom nil)
            calls (atom [])]
        (with-redefs [state/app-db db
                      vis/subscribe-tab! (fn [_ f] (reset! sink f) (fn []))
                      vis/worker-future (fn [name f]
                                          (when (= "tui-attach-request" name) (reset! read! f)))
                      vis/gateway-get-turn (fn [sid tid]
                                             (swap! calls conj [sid tid])
                                             {"turn_id" tid "request" request})
                      vis/gateway-turn-attachments (constantly [])]
          (let [stop (#'screen/subscribe-session-live! session_id)]
            (try
              (@sink {"type" "session.attached" "session_id" session_id "epoch" "epoch" "turn" state})
              (expect (not= request seed))
              (expect (= [true turn_id seed] [(:loading? @db) (:gateway-turn-id @db)
                                              (get-in @db [:messages 0 :text])]))
              (expect (= [{:position 0 :iteration 1 :is-partial true}] (get-in @db [:progress :iterations])))
              (@sink {"type" "turn.progress" "session_id" session_id "turn_id" turn_id
                      "iteration" 1 "progress" "running-block"})
              (expect (= :running-block (get-in @db [:progress :stream-timeline 1 :activity])))
              (expect (empty? @calls))
              (@read!)
              (expect (= [[session_id turn_id]] @calls))
              (expect (= request (get-in @db [:messages 0 :text])
                                 (get-in @db [:messages 0 :content 0 "markdown"])))
              (expect (= :running-block (get-in @db [:progress :stream-timeline 1 :activity])))
              (finally (stop)))))))
  (it "marks every truncated fixture step as partial"
      (let [cases (filter #(get-in % ["state" "is_truncated"])
                          (get (chat-fixture/attach-fixture) "compactions"))]
        (expect (seq cases))
        (doseq [{:strs [name state log]} cases]
          (let [sid (get (first log) "session_id")
                tid (get state "turn_id")
                iteration (get state "iteration")
                db (atom {:session {:id sid} :active-tab-id :main :messages []})
                sink (atom nil)
                workers (atom [])]
            (with-redefs [state/app-db db
                          vis/subscribe-tab! (fn [_ f] (reset! sink f) (fn []))
                          vis/worker-future (fn [name _] (swap! workers conj name))]
              (let [stop (#'screen/subscribe-session-live! sid)]
                (try
                  (@sink {"type" "session.attached" "session_id" sid "epoch" "epoch" "turn" state})
                  (expect (= tid (:gateway-turn-id @db)) name)
                  (expect (some #(and (= (dec iteration) (:position %)) (:is-partial %))
                                (get-in @db [:progress :iterations])) name)
                  (when (some #(= "event.elided" (get % "type")) (get state "frames"))
                    (expect (not-any? #{"tui-earlier-iterations"} @workers) name)
                    (@sink {"type" "iteration.completed" "turn_id" tid "session_id" sid "iteration" iteration})
                    (expect (some #{"tui-earlier-iterations"} @workers) name))
                  (finally (stop)))))))))
  (it "restores every attachment after a cut seed"
      (let [sid "s1"
            tid "t1"
            base "/v1/sessions/s1/turns/t1"
            request "Keep the full request text."
            row {"turn_id" tid "session_id" sid "status" "streaming" "created_at" 10
                 "request" request "request_kind" "user"}
            attachments [{"id" "picture" "source" "user" "filename" "chart.png" "media_type" "image/png"
                          "base64" "iVBORw0KGgoAAAANSUhEUgAAAAEAAAABCAQAAAC1HAwCAAAAC0lEQVR42mNk+A8AAQUBAScY42YAAAAASUVORK5CYII="}
                         {"id" "file" "source" "user" "filename" "report.pdf" "media_type" "application/pdf"}
                         {"id" "audio" "source" "user" "filename" "memo.wav" "media_type" "audio/wav"}]
            seed {"type" "turn.started" "turn_id" tid "request" request
                  "attachments" [(dissoc (first attachments) "base64")]}
            dir (.toFile (java.nio.file.Files/createTempDirectory
                           "vis-attach-files" (make-array java.nio.file.attribute.FileAttribute 0)))
            db (atom {:session {:id sid} :active-tab-id :main :messages []})
            sink (atom nil)
            read! (atom nil)
            calls (atom [])]
        (expect (document/valid-json? "gateway" "turn" row))
        (expect (document/valid-json? "gateway" "turn_attachments" {"attachments" attachments}))
        (try
          (with-redefs-fn {#'state/app-db db
                           #'vis/subscribe-tab! (fn [_ f] (reset! sink f) (fn []))
                           #'vis/worker-future (fn [name f]
                                                 (when (= "tui-attach-request" name) (reset! read! f)))
                           #'timg/attachment-cache-dir (constantly dir)
                           #'vis/send-json! (fn [method path]
                                              (swap! calls conj [method path])
                                              (cond (= base path) row
                                                    (= (str base "/attachments") path) {"attachments" attachments}))}
            (fn []
              (let [stop (#'screen/subscribe-session-live! sid)]
                (try
                  (@sink {"type" "session.attached" "session_id" sid "epoch" "epoch"
                          "turn" {"turn_id" tid "iteration" 1 "is_truncated" true "frames" [seed]}})
                  (expect (= request (get-in @db [:messages 0 :text])))
                  (@read!)
                  (expect (= [["GET" base] ["GET" (str base "/attachments")]] @calls))
                  (let [message (first (:messages @db))
                        text (:text message)
                        pictures (render/markdown-images text)]
                    (expect (str/starts-with? text request))
                    (expect (= ["chart.png"] (mapv :name pictures)))
                    (expect (every? #(.isFile (io/file (:path %))) pictures))
                    (expect (str/includes? text "report.pdf"))
                    (expect (str/includes? text "memo.wav"))
                    (expect (= ["memo.wav"] (mapv :filename (:recordings message)))))
                  (finally (stop))))))
          (finally (doseq [f (reverse (file-seq dir))] (io/delete-file f true))))))
  (it "restores all Council entries when the seed keeps only required keys"
      (let [cases (get (chat-fixture/attach-fixture) "compactions")
            snapshot (some #(when (= "seed fallback keeps the full identity and times" (get % "name"))
                              (get % "state"))
                           cases)
            sid (get-in snapshot ["frames" 0 "session_id"])
            tid (get snapshot "turn_id")
            entry {"entry_id" 1 "thread_id" 10 "author_session_id" "a" "source" "agent"
                   "content" "Check the first result."}
            entries [entry (assoc entry "entry_id" 2 "content" "Check the second result.")]
            request "Check the first result.\n\nCheck the second result."
            row {"turn_id" tid "session_id" sid "status" "streaming" "created_at" 10
                 "request" request "request_kind" "council" "council" (assoc entry "entries" entries)}
            db (atom {:session {:id sid} :active-tab-id :main :messages []})
            sink (atom nil)
            read! (atom nil)]
        (expect (document/valid-json? "gateway" "turn" row))
        (with-redefs [state/app-db db
                      vis/subscribe-tab! (fn [_ f] (reset! sink f) (fn []))
                      vis/worker-future (fn [name f]
                                          (when (= "tui-attach-request" name) (reset! read! f)))
                      vis/gateway-get-turn (constantly row)
                      vis/gateway-turn-attachments (constantly [])]
          (let [stop (#'screen/subscribe-session-live! sid)]
            (try
              (@sink {"type" "session.attached" "session_id" sid "epoch" "epoch" "turn" snapshot})
              (expect (= "" (get-in @db [:messages 0 :text])))
              (@read!)
              (let [message (first (:messages @db))
                    projected (virtual/project-message message 80 {})]
                (expect (= request (:text message) (:copy-source-text projected)))
                (expect (= :council (:request-kind message)))
                (expect (= entries (get-in message [:council "entries"]))))
              (finally (stop)))))))
  (it "keeps a Task ended after attach out of the new epoch detail"
      (let [row {"id" "job" "session_id" "s1" "state" "running" "detached" true}
            other (assoc row "id" "other")
            sink (atom nil)
            db (atom {:session {:id "s1"} :active-tab-id :main
                      :background-tasks {"s1" {:epoch "old" :seq 100 :rows []}}})]
        (with-redefs [state/app-db db
                      chat/subscribe-session-events! (fn [_ f] (reset! sink f) (fn []))
                      vis/worker-future (fn [& _])
                      vis/refresh-session-model! (constantly nil)
                      agent-team/stream-ready! (fn [& _])]
          (let [stop (#'screen/subscribe-session-live! "s1")]
            (try
              (@sink {:phase :session-attached :epoch "new" :reset? true})
              (@sink {:phase :task-sync :seq 6 :event-type "task.ended"
                      :task (assoc row "state" "completed")})
              (@sink {:phase :session-detail :task-seq 5 :tasks [row other]})
              (expect (= [other] (get-in @db [:background-tasks "s1" :rows])))
              (expect (= 6 (get-in @db [:background-tasks "s1" :seq])))
              (finally (stop))))))))

(defn- with-recovery-stream
  "Drive attach controls and wire frames through the tab reducers."
  [check!]
  (let [sid "s1"
        hub (atom {:sessions {} :remote {} :clock 0 :next-id 0 :max-sessions 1 :fleet {}})
        forms (volatile! {})
        db (atom {:session {:id sid} :active-tab-id :main :messages [] :pending-sends []})
        queue (atom [])
        reads (atom [])
        workers (atom {})
        run! (fn [name] (when-let [f (get @workers name)] (swap! workers dissoc name) (f)))
        read! (fn [frame] (#'vis/apply-attach-frame! hub forms (assoc frame "session_id" sid)))
        plan! (fn [] (let [[next control] (#'vis/attach-plan @hub)] (reset! hub next) control))
        reconnect! (fn []
                     (#'vis/attach-stream-lost! hub)
                     (swap! hub assoc :remote {} :next-id 0)
                     (plan!))
        snapshot! (fn [id seq tid]
                    (read! {"type" "session.attached" "attach_id" id "epoch" "epoch"
                            "seq" seq "reset" true
                            "turn" (when tid {"turn_id" tid "iteration" 1
                                               "frames" [{"type" "turn.started" "turn_id" tid
                                                          "request" (str "Request " tid)}]})}))]
    (with-redefs-fn {#'state/app-db db
                     #'vis/attach-hub hub
                     #'vis/ensure-attach-stream! (constantly nil)
                     #'vis/worker-future (fn [name f]
                                           (if (#{"tui-cold-attach" "tui-read-queue"} name) (f)
                                               (swap! workers assoc name f))
                                           nil)
                     #'state/gateway-queue-io! (fn [f] (f))
                     #'vis/refresh-session-model! (constantly nil)
                     #'vis/gateway-input-views (constantly [])
                     #'vis/gateway-live-views (constantly [])
                     #'vis/gateway-app-summaries (constantly [])
                     #'chat/history-page (constantly {:messages []})
                     #'vis/send-json! (fn [method path]
                                         (swap! reads conj [method path])
                                         (case path
                                           "/v1/sessions/s1/turns?status=queued" {"turns" @queue}
                                           "/v1/sessions/s1/turns/A" {"turn_id" "A" "status" "failed"
                                                                      "idempotency_key" "submitter-A"
                                                                      "content" [{"type" "error"
                                                                                  "message" "Stored failure."}]}
                                           (throw (ex-info "Unexpected request" {:path path}))))}
      (fn []
        (let [stop (#'screen/subscribe-session-live! sid)]
          (try
            (plan!)
            (check! {:db db :queue queue :reads reads :read! read! :plan! plan!
                     :reconnect! reconnect! :snapshot! snapshot! :run! run!})
            (finally (stop)))
          (expect (empty? (:sessions @hub))))))))

(defdescribe attach-recovery-test
  (it "shows a queued turn after its frame is elided"
      (with-recovery-stream
        (fn [{:keys [db queue reads read! plan! snapshot!]}]
          (snapshot! 1 1 "A")
          (reset! reads [])
          (reset! queue [{"turn_id" "B" "request" "Queued request"}])
          (read! {"type" "event.elided" "event_type" "turn.queued" "reason" "frame_size"
                  "seq" 2 "turn_id" "B"})
          (expect (= {:attach [] :detach []} (plan!)))
          (expect (= ["B"] (mapv :turn-id (:pending-sends @db))))
          (expect (= [["GET" "/v1/sessions/s1/turns?status=queued"]] @reads)))))
  (it "shows a running turn after its start frame is elided"
      (with-recovery-stream
        (fn [{:keys [db read! plan! snapshot!]}]
          (snapshot! 1 1 nil)
          (read! {"type" "event.elided" "event_type" "turn.started" "reason" "frame_size"
                  "seq" 2 "turn_id" "B"})
          (expect (= {:attach [{:session_id "s1" :attach_id 2}] :detach []} (plan!)))
          (expect (state/unresolved-elision? "s1"))
          (snapshot! 2 2 "B")
          (expect (not (state/unresolved-elision? "s1")))
          (expect (= [true "B" "Request B"]
                     [(:loading? @db) (:gateway-turn-id @db) (get-in @db [:messages 0 :text])])))))
  (it "settles a running turn from its stored result after an elided terminal frame"
      (with-recovery-stream
        (fn [{:keys [db reads read! plan! snapshot! run!]}]
          (snapshot! 1 1 "A")
          (expect (not= "submitter-A" (:live-turn-client-id @db)))
          (reset! reads [])
          (read! {"type" "event.elided" "event_type" "turn.failed" "reason" "frame_size"
                  "seq" 2 "turn_id" "A"})
          (expect (= [["GET" "/v1/sessions/s1/turns/A"]] @reads))
          (expect (not (state/unresolved-elision? "s1")))
          (expect (= {:attach [] :detach []} (plan!)))
          (expect (false? (:loading? @db)))
          (run! "vis-tui-terminal-result")
          (expect (= "Stored failure." (get-in @db [:messages 1 :content 0 "message"]))))))
  (it "settles a sibling turn when its terminal frame arrives on resume"
      (with-recovery-stream
        (fn [{:keys [db read! reconnect! snapshot! run!]}]
          (snapshot! 1 1 "A")
          (expect (not= "submitter-A" (:live-turn-client-id @db)))
          (expect (= {:attach [{:session_id "s1" :attach_id 1 :after 1 :epoch "epoch"}] :detach []}
                     (reconnect!)))
          (read! {"type" "session.attached" "attach_id" 1 "epoch" "epoch"
                  "seq" 12 "reset" false "turn" nil
                  "missed" [{"type" "turn.failed" "turn_id" "A" "idempotency_key" "submitter-A"
                             "seq" 12}]})
          (run! "vis-tui-terminal-result")
          (expect (false? (:loading? @db)))
          (expect (= "Stored failure." (get-in @db [:messages 1 :content 0 "message"]))))))
  (it "recovers an accepted running send even when another turn delivered progress"
      (with-recovery-stream
        (fn [{:keys [db reads read! plan! snapshot! run!]}]
          (snapshot! 1 1 "A")
          (reset! reads [])
          (with-redefs [vis/gateway-submit-turn!
                        (fn [_ _]
                          (read! {"type" "turn.progress" "turn_id" "A" "iteration" 1
                                  "progress" "running-block" "seq" 2})
                          {:turn {"turn_id" "B" "status" "running"}})]
            (state/dispatch [:send-message "Request B" :main]))
          (run! "tui-accepted-turn")
          (expect (= :running-block (get-in @db [:progress :stream-timeline 1 :activity])))
          (expect (= {:attach [{:session_id "s1" :attach_id 2}] :detach []} (plan!)))
          (expect (empty? @reads))
          (snapshot! 2 3 "B")
          (expect (= "B" (:gateway-turn-id @db))))))
  (it "shows a queued send from its acknowledgment without a stream frame"
      (with-recovery-stream
        (fn [{:keys [db read! plan! snapshot! run!]}]
          (snapshot! 1 1 "A")
          (with-redefs [vis/gateway-submit-turn!
                        (fn [_ _]
                          (read! {"type" "turn.progress" "turn_id" "A" "iteration" 1
                                  "progress" "running-block" "seq" 2})
                          {:turn {"turn_id" "B" "status" "queued" "request" "Request B"}})]
            (state/dispatch [:send-message "Request B" :main]))
          (run! "tui-accepted-turn")
          (expect (= {:attach [] :detach []} (plan!)))
          (expect (= ["B"] (mapv :turn-id (:pending-sends @db)))))))
  (it "shows a drained turn when its start frame does not arrive"
      (with-recovery-stream
        (fn [{:keys [db queue read! plan! snapshot! run!]}]
          (reset! queue [{"turn_id" "B" "request" "Request B"}])
          (snapshot! 1 1 "A")
          (expect (= ["B"] (mapv :turn-id (:pending-sends @db))))
          (reset! queue [])
          (read! {"type" "turn.queued.drained" "turn_id" "B" "seq" 2})
          (run! "tui-accepted-turn")
          (expect (= {:attach [{:session_id "s1" :attach_id 2}] :detach []} (plan!)))
          (snapshot! 2 3 "B")
          (expect (= ["B" []] [(:gateway-turn-id @db) (:pending-sends @db)])))))
  (it "restores progress for a direct send before its stored result is ready"
      (with-recovery-stream
        (fn [{:keys [db read! plan! snapshot! run!]}]
          (snapshot! 1 1 nil)
          (let [seen (atom nil)]
            (with-redefs [vis/gateway-submit-turn!
                          (fn [_ _] {:turn {"turn_id" "B" "status" "running"}})
                          vis/await-turn-result!
                          (fn [_ tid]
                            (run! "tui-accepted-turn")
                            (let [control (plan!)]
                              (read! {"type" "session.attached" "attach_id" 2 "epoch" "epoch"
                                      "seq" 3 "reset" true
                                      "turn" {"turn_id" tid "iteration" 1
                                              "frames" [{"type" "turn.started" "turn_id" tid
                                                         "request" "Request B"
                                                         "idempotency_key" (:live-turn-client-id @db)}
                                                        {"type" "turn.progress" "turn_id" tid
                                                         "iteration" 1 "progress" "running-block"}]}})
                              (reset! seen [control (:gateway-turn-id @db)
                                            (get-in @db [:progress :stream-timeline 1 :activity])
                                            (mapv :text (filter #(= :user (:role %)) (:messages @db)))]))
                            {"content" []})]
              (state/dispatch [:send-message "Request B" :main])
              (run! "vis-tui-turn"))
            (expect (= [{:attach [{:session_id "s1" :attach_id 2}] :detach []}
                        "B" :running-block ["Request B"]] @seen)))))))

(defn- elided-frame
  [seq type tid]
  {"type" "event.elided" "event_type" type "reason" "frame_size" "turn_id" tid "seq" seq})

(defn- check-direct-settlement!
  "Settle an elided start with history either before or after the submit worker."
  [history-first?]
  (with-recovery-stream
    (fn [{:keys [db read! plan! snapshot! run!]}]
      (snapshot! 1 1 nil)
      (let [answer [{"type" "prose" "markdown" "Stored answer."}]
            history [(assoc (chat/user-message "Request A") :session-turn-id "A")
                     (assoc (chat/assistant-message answer) :session-turn-id "A")]
            snapshot-empty! #(with-redefs [chat/history-page (constantly {:messages history})]
                               (snapshot! 2 3 nil))]
        (with-redefs [vis/gateway-submit-turn! (fn [_ _] {:turn {"turn_id" "A" "status" "running"}})
                      vis/await-turn-result!
                      (fn [_ _]
                        (read! (elided-frame 2 "turn.started" "A"))
                        (expect (= 2 (get-in (plan!) [:attach 0 :attach_id])))
                        (when history-first? (snapshot-empty!))
                        {"session_turn_id" "A" "status" "completed" "content" answer})]
          (state/dispatch [:send-message "Request A" :main])
          (run! "vis-tui-turn"))
        (when-not history-first? (snapshot-empty!))
        (expect (= [[:user "A"] [:assistant "A"]]
                   (mapv (juxt :role :session-turn-id) (:messages @db))))
        (expect (= answer (get-in @db [:messages 1 :content])))
        (expect (false? (:loading? @db)))
        (run! "tui-accepted-turn")
        (expect (empty? (:attach (plan!))))))))

(defdescribe attach-unresolved-test
  (it "opens cold after a queue read fails and restores the missing row"
      (with-recovery-stream
        (fn [{:keys [db queue read! reconnect! snapshot!]}]
          (snapshot! 1 10 "A")
          (with-redefs [vis/queued-turns (fn [_] (throw (ex-info "Queue read failed" {})))]
            (read! (elided-frame 11 "turn.queued" "B")))
          (expect (empty? (:pending-sends @db)))
          (expect (= [{:session_id "s1" :attach_id 1}] (:attach (reconnect!))))
          (reset! queue [{"turn_id" "B" "request" "Queued request"}])
          (snapshot! 1 12 "A")
          (expect (= ["B"] (mapv :turn-id (:pending-sends @db))))
          (expect (= [{:session_id "s1" :attach_id 1 :after 12 :epoch "epoch"}]
                     (:attach (reconnect!)))))))
  (it "opens cold after snapshots and stored reads do not prove an elided start"
      (with-recovery-stream
        (fn [{:keys [read! plan! reconnect! snapshot! run!]}]
          (snapshot! 1 10 nil)
          (with-redefs [vis/gateway-get-turn (constantly nil)]
            (read! (elided-frame 11 "turn.started" "B"))
            (expect (= 2 (get-in (plan!) [:attach 0 :attach_id])))
            (snapshot! 2 12 nil)
            (expect (empty? (:attach (plan!))))
            (run! "tui-retry-turn-attach")
            (expect (= 3 (get-in (plan!) [:attach 0 :attach_id])))
            (snapshot! 3 12 nil)
            (expect (= [{:session_id "s1" :attach_id 1}] (:attach (reconnect!))))))))
  (it "posts no acceptance recovery after cold history proves the turn"
      (with-recovery-stream
        (fn [{:keys [db plan! reconnect! snapshot! run!]}]
          (snapshot! 1 10 nil)
          (let [answer [{"type" "prose" "markdown" "Stored answer."}]
                history [(assoc (chat/user-message "Request B") :session-turn-id "B")
                         (assoc (chat/assistant-message answer) :session-turn-id "B")]]
            (with-redefs [vis/gateway-submit-turn! (fn [_ _] {:turn {"turn_id" "B" "status" "running"}})
                          vis/await-turn-result!
                          (fn [_ _]
                            (reconnect!)
                            (with-redefs [chat/history-page (constantly {:messages history})]
                              (snapshot! 1 12 nil))
                            (run! "tui-accepted-turn")
                            (expect (empty? (:attach (plan!))))
                            {"session_turn_id" "B" "status" "completed" "content" answer})]
              (state/dispatch [:send-message "Request B" :main])
              (run! "vis-tui-turn"))
            (expect (= ["B"] (keep chat/settled-turn-id (:messages @db))))))))
  (it "correlates a cold history row by its submission key before the reply"
      (let [history-page chat/history-page]
        (with-recovery-stream
          (fn [{:keys [db read! plan! snapshot! run!]}]
            (snapshot! 1 10 nil)
            (let [before-reply (atom nil)
                  answer [{"type" "prose" "markdown" "Stored answer."}]]
              (with-redefs [vis/gateway-submit-turn!
                            (fn [_ _]
                              (read! (elided-frame 11 "turn.started" "B"))
                              (let [control (plan!)]
                                (with-redefs [chat/history-page history-page
                                               vis/gateway-transcript-page
                                               (fn [& _]
                                                {"turns" [{"turn_id" "B" "status" "completed" "request" "Same request"
                                                           "content" answer "idempotency_key" "another-client"}
                                                          {"turn_id" "A" "status" "completed" "request" "Same request"
                                                           "content" answer "idempotency_key" (:live-turn-client-id @db)}]})]
                                  (snapshot! 2 12 nil))
                                (reset! before-reply [(get-in control [:attach 0 :attach_id])
                                                      (mapv :session-turn-id (filter #(= :user (:role %)) (:messages @db)))
                                                      (vec (keep chat/settled-turn-id (:messages @db)))]))
                              {:turn {"turn_id" "A" "status" "running"}})
                            vis/await-turn-result!
                            (fn [_ _] {"session_turn_id" "A" "status" "completed" "content" answer})]
                (state/dispatch [:send-message "Same request" :main])
                (run! "vis-tui-turn"))
              (expect (= [2 ["A" "B"] ["B"]] @before-reply))
              (expect (= #{"A" "B"} (into #{} (keep chat/settled-turn-id) (:messages @db))))
              (expect (false? (:loading? @db))))))))
  (it "skips a queued read when a live row proves the elision before the worker starts"
      (with-recovery-stream
        (fn [{:keys [db read! reads reconnect! snapshot!]}]
          (snapshot! 1 10 "A")
          (let [worker (atom nil)
                original vis/worker-future]
            (reset! reads [])
            (with-redefs [vis/worker-future (fn [name f]
                                             (if (= "tui-read-queue" name)
                                               (reset! worker f)
                                               (original name f)))]
              (read! (elided-frame 11 "turn.queued" "B"))
              (read! {"type" "turn.queued" "turn_id" "B" "seq" 12 "request" "Request B"})
              (@worker)
              (expect (empty? @reads))
              (expect (= ["B"] (mapv :turn-id (:pending-sends @db))))
              (expect (= [{:session_id "s1" :attach_id 1 :after 12 :epoch "epoch"}]
                         (:attach (reconnect!)))))))))
  (it "does not post a deferred recovery after the outstanding snapshot proves the turn"
      (with-recovery-stream
        (fn [{:keys [db plan! reconnect! snapshot! run!]}]
          (snapshot! 1 10 nil)
          (reconnect!)
          (state/dispatch [:expect-turn-frame :main "s1" "B" false])
          (run! "tui-accepted-turn")
          (expect (empty? (:attach (plan!))))
          (snapshot! 1 12 "B")
          (expect (= "B" (:gateway-turn-id @db)))
          (expect (empty? (:attach (plan!)))))))
  (it "cancels the retry timer when a live start proves the turn"
      (with-recovery-stream
        (fn [{:keys [read! plan! snapshot! run!]}]
          (snapshot! 1 10 nil)
          (read! (elided-frame 11 "turn.started" "B"))
          (expect (= 2 (get-in (plan!) [:attach 0 :attach_id])))
          (with-redefs [vis/gateway-get-turn (constantly nil)]
            (snapshot! 2 11 nil))
          (read! {"type" "turn.started" "turn_id" "B" "seq" 12 "request" "Request B"})
          (run! "tui-retry-turn-attach")
          (expect (empty? (:attach (plan!)))))))
  (it "starts a new recovery after proof cancels a deferred control"
      (with-recovery-stream
        (fn [{:keys [read! plan! reconnect! snapshot! run!]}]
          (snapshot! 1 10 nil)
          (with-redefs [vis/gateway-get-turn (constantly nil)]
            (read! (elided-frame 11 "turn.started" "A"))
            (expect (= 2 (get-in (plan!) [:attach 0 :attach_id])))
            (snapshot! 2 11 nil)
            (run! "tui-retry-turn-attach")
            (expect (= 3 (get-in (plan!) [:attach 0 :attach_id])))
            (snapshot! 3 11 nil)
            (reconnect!)
            (state/dispatch [:expect-turn-frame :main "s1" "B" false])
            (run! "tui-accepted-turn")
            (snapshot! 1 12 "B")
            (expect (empty? (:attach (plan!))))
            (read! (elided-frame 13 "turn.started" "C"))
            (expect (= 2 (get-in (plan!) [:attach 0 :attach_id]))))))))

(defn- check-proof-before-post!
  "Prove a missing start after the planner publishes its generation."
  [other-sessions?]
  (with-recovery-stream
    (fn [{:keys [db read! snapshot!]}]
      (let [original vis/worker-future
            posts (atom [])
            hub (var-get #'vis/attach-hub)
            forms (volatile! {})
            acquire-count (atom 0)
            changes (proxy [java.util.concurrent.Semaphore] [0]
                      (acquire [] (when (< 1 (swap! acquire-count inc)) (throw (InterruptedException.)))))
            stop (when other-sessions? (vis/subscribe-tab! "s2" (fn [_])))]
        (try
          (with-redefs-fn {#'vis/worker-future (fn [name f] (when-not (= name "tui-cold-attach") (original name f)))
                           #'vis/send-attach-control!
                           (fn [_ body]
                             (swap! posts conj body)
                             (doseq [{:keys [session_id attach_id]} (:attach body)]
                               (#'vis/apply-attach-frame! hub forms {"type" "session.attached" "session_id" session_id
                                                                    "attach_id" attach_id "reset" true "seq" 10 "epoch" "epoch"}))
                             {})}
            (fn []
              (snapshot! 1 10 nil)
              (let [token (get-in @db [:attach-read :token])
                    generation (get-in @hub [:sessions "s1" :generation])]
                (expect (some? token))
                (read! (elided-frame 11 "turn.started" "A"))
                (when other-sessions?
                  (vis/focus-session! "s1")
                  (swap! hub #(-> % (assoc :max-sessions 2) (assoc-in [:remote "old"] (Object.)))))
                (swap! hub assoc :changes changes)
                (add-watch hub :proof-after-plan
                           (fn [_ _ old new]
                             (when (and (= :attached (get-in old [:sessions "s1" :phase]))
                                        (get-in new [:sessions "s1" :pending-attach]))
                               (state/dispatch [:merge-transcript-tail :main "s1"
                                                [(assoc (chat/user-message "Request A") :session-turn-id "A")
                                                 (assoc (chat/assistant-message [{"type" "prose" "markdown" "Done"}])
                                                        :session-turn-id "A")] token]))))
                (try (#'vis/run-attach-controls! hub changes nil "test-stream")
                     (finally (remove-watch hub :proof-after-plan)))
                (expect (not (state/unresolved-elision? "s1")))
                (expect (= (if other-sessions? [{:attach [{:session_id "s2" :attach_id 3}] :detach ["old"]}] []) @posts))
                (expect (= {:phase :attached :attach-id 1 :generation generation}
                           (select-keys (get-in @hub [:sessions "s1"]) [:phase :attach-id :generation])))
                (read! {"type" "session.title_updated" "seq" 12 "title" "Still attached"})
                (expect (= 12 (get-in @hub [:sessions "s1" :applied-seq]))))))
          (finally (when stop (stop))))))))

(defdescribe attach-canonical-recovery-test
  (it "can resume after canonical history proves a production stream elision"
    (with-recovery-stream
      (fn [{:keys [db read! reconnect! snapshot!]}]
        (snapshot! 1 10 "A")
        (let [stub (gateway-contract/elided-event {"type" "block.output" "session_id" "s1" "turn_id" "A"
                                    "iteration" 1 "seq" 11} "frame_size")]
          (expect (not (contains? stub "iteration")))
          (read! stub)
          (expect (state/unresolved-elision? "s1"))
          (expect (= [{:session_id "s1" :attach_id 1}] (:attach (reconnect!))))
          (with-redefs [chat/history-page
                        (constantly {:messages [(assoc (chat/user-message "Request A") :session-turn-id "A")
                                                (assoc (chat/assistant-message [{"type" "prose" "markdown" "Done"}])
                                                       :session-turn-id "A" :traces [{:position 0}])]})]
            (snapshot! 1 12 nil)
            (expect (nil? (:attach-read @db)))
            (expect (false? (:loading? @db)))
            (expect (= 12 (get-in (reconnect!) [:attach 0 :after])))
            (snapshot! 1 12 nil)
            (expect (= 12 (get-in (reconnect!) [:attach 0 :after]))))))))
  (it "does not advance a stale queue past a production cancellation elision"
    (with-recovery-stream
      (fn [{:keys [db queue read! reconnect! snapshot!]}]
        (let [request (apply str (repeat 1200000 "x"))]
          (reset! queue [{"turn_id" "B" "idempotency_key" "submitter-B" "request" request}])
          (snapshot! 1 10 "A")
          (expect (= ["B"] (mapv :turn-id (:pending-sends @db))))
          (reset! queue [])
          (read! (gateway-contract/elided-event {"session_id" "s1" "seq" 11 "type" "turn.queued.deleted"
                                   "turn_id" "B" "reason" "cancelled" "request" request} "frame_size"))
          (expect (empty? (:pending-sends @db)))
          (expect (= 11 (get-in (reconnect!) [:attach 0 :after])))))))
  (it "permits resume when a complete cold snapshot replaces the elided live iteration"
      (with-recovery-stream
        (fn [{:keys [db read! reconnect! snapshot!]}]
          (snapshot! 1 10 "A")
          (read! (elided-frame 11 "block.output" "A"))
          (expect (state/unresolved-elision? "s1"))
          (expect (= [{:session_id "s1" :attach_id 1}] (:attach (reconnect!))))
          (read! {"type" "session.attached" "attach_id" 1 "epoch" "epoch" "seq" 12 "reset" true
                  "turn" {"turn_id" "A" "iteration" 1 "is_truncated" false
                          "frames" [{"type" "turn.started" "turn_id" "A" "request" "Request A"}
                                    {"type" "block.output" "turn_id" "A" "iteration" 1 "form_index" 0
                                     "seq" 11 "code" "print('ok')" "stdout" "ok"}]}})
          (expect (= "ok" (get-in @db [:progress :stream-timeline 1 :forms 0 :stdout])))
          (expect (not (state/unresolved-elision? "s1")))
          (expect (= 12 (get-in (reconnect!) [:attach 0 :after]))))))
  (it "removes a bound row when an elided drain is absent from the queue read"
    (with-recovery-stream
      (fn [{:keys [db queue read! reconnect! snapshot!]}]
        (let [row (fn [id] {"turn_id" id "request" (str "Request " id)})]
          (reset! queue [(row "B") (row "C") (row "D")])
          (snapshot! 1 10 "A")
          (reset! queue [(row "D") (row "C")])
          (read! (elided-frame 11 "turn.queued.drained" "B"))
          (expect (= ["D" "C"] (mapv :turn-id (:pending-sends @db))))
          (expect (= 11 (get-in (reconnect!) [:attach 0 :after])))))))
  (it "opens cold when an evicted tab with an elision gets a slot again"
    (with-recovery-stream
      (fn [{:keys [plan! read! snapshot!]}]
        (snapshot! 1 10 "A")
        (with-redefs [vis/queued-turns (fn [_] (throw (ex-info "No queue" {})))]
          (read! (elided-frame 11 "turn.queued" "B")))
        (let [stop (vis/subscribe-tab! "s2" (fn [_]))]
          (try
            (vis/focus-session! "s2")
            (expect (= {:attach [{:session_id "s2" :attach_id 2}] :detach ["s1"]} (plan!)))
            (expect (state/unresolved-elision? "s1"))
            (vis/focus-session! "s1")
            (expect (= {:attach [{:session_id "s1" :attach_id 3}] :detach ["s2"]} (plan!)))
            (finally (stop)))))))
  (it "suppresses a control when history proves the turn after planning but before POST"
    (check-proof-before-post! false))
  (it "keeps unrelated attaches and detaches when recovery is no longer needed"
    (check-proof-before-post! true))
  (it "keeps an optimistic row and live queue changes newer than a canonical read"
    (with-recovery-stream
      (fn [{:keys [db queue read! snapshot!]}]
        (reset! queue [{"turn_id" "B" "request" "Remove B"} {"turn_id" "C" "request" "Old C"}])
        (snapshot! 1 10 "A")
        (swap! db update :pending-sends conj {:client-id "local" :text "Local" :awaiting-ack? true})
        (with-redefs [vis/queued-turns
                      (fn [_]
                        (read! {"type" "turn.queued.updated" "turn_id" "C" "request" "New C" "seq" 12})
                        (read! {"type" "turn.queued" "turn_id" "D" "request" "New D" "seq" 13})
                        {"turns" [{"turn_id" "C" "request" "Old C"}]})]
          (read! (elided-frame 11 "turn.queued.deleted" "B")))
        (expect (= [["C" "New C"] [nil "Local"] ["D" "New D"]]
                   (mapv (juxt :turn-id :text) (:pending-sends @db))))
        (expect (not (state/unresolved-elision? "s1"))))))
  (it "does not clear a stream mark after a partial snapshot or a failed trace read"
    (with-recovery-stream
      (fn [{:keys [read! reconnect! snapshot! run!]}]
        (snapshot! 1 10 "A")
        (read! (elided-frame 11 "block.output" "A"))
        (expect (nil? (get-in (reconnect!) [:attach 0 :after])))
        (read! {"type" "session.attached" "attach_id" 1 "epoch" "epoch" "seq" 12 "reset" true
                "turn" {"turn_id" "A" "iteration" 1 "is_truncated" true
                        "frames" [{"type" "turn.started" "turn_id" "A" "request" "Request A"}
                                  {"type" "block.output" "turn_id" "A" "iteration" 1 "form_index" 0
                                   "seq" 11 "code" "print('ok')" "stdout" "ok"}]}})
        (expect (state/unresolved-elision? "s1"))
        (read! {"type" "iteration.completed" "turn_id" "A" "iteration" 1 "seq" 13})
        (with-redefs [vis/gateway-turn-trace (fn [_ _] (throw (ex-info "No trace" {})))]
          (run! "tui-earlier-iterations"))
        (expect (state/unresolved-elision? "s1"))
        (expect (nil? (get-in (reconnect!) [:attach 0 :after]))))))
  (it "resumes after the terminal read stores the whole trace without a stub iteration"
    (with-recovery-stream
      (fn [{:keys [db read! reconnect! snapshot! run!]}]
        (snapshot! 1 10 "A")
        (read! (elided-frame 11 "block.output" "A"))
        (read! {"type" "turn.failed" "turn_id" "A" "seq" 12})
        (expect (state/unresolved-elision? "s1"))
        (with-redefs [vis/gateway-turn-trace (constantly [{"id" "i1" "position" 1 "code" "1"}])]
          (run! "vis-tui-terminal-result"))
        (expect (= [0] (mapv :position (:traces (last (:messages @db))))))
        (expect (= 12 (get-in (reconnect!) [:attach 0 :after])))))))

(defn- recovery-queue-row [id]
  {"turn_id" id "request" (str "Request " id)})

(defn- recovery-stored [id]
  [(assoc (chat/user-message (str "Request " id)) :session-turn-id id)
   (assoc (chat/assistant-message [{"type" "prose" "markdown" "Done"}])
          :session-turn-id id :traces [{:position 0}] :iteration-count 1)])

(defn- old-stream-row [iterations]
  {"turn_id" "A" "status" "completed" "request" "Request A" "iteration_count" (count iterations)
   "content" [{"type" "prose" "markdown" "Done"}] "iterations" iterations})

(defdescribe attach-late-recovery-test
  (it "does not let the pending queued send reply resurrect a canonically removed row"
    (with-recovery-stream
      (fn [{:keys [db queue read! reconnect! snapshot!]}]
        (snapshot! 1 10 "A")
        (let [p (apply str (repeat 1200000 "q"))]
          (with-redefs-fn {#'state/submit-queued-turn!
                          (fn [_ req]
                            (let [k (:idempotency-key req)]
                              (reset! queue [{"turn_id" "B" "idempotency_key" k "request" p}])
                              (read! (gateway-contract/elided-event {"type" "turn.queued" "turn_id" "B"
                                                "idempotency_key" k "request" p "seq" 11} "frame_size"))
                              (expect (= ["B"] (mapv :turn-id (:pending-sends @db))))
                              (reset! queue [])
                              (read! (gateway-contract/elided-event {"type" "turn.queued.deleted"
                                                "turn_id" "B" "seq" 12 "request" p "reason" "cancelled"} "frame_size"))
                              (expect (empty? (:pending-sends @db)))
                              {:turn {"status" "queued" "turn_id" "B" "request" p}}))}
            (fn [] (state/dispatch [:send-message p :main])))
          (let [rows (mapv :turn-id (:pending-sends @db)) after (get-in (reconnect!) [:attach 0 :after])]
            (expect (= [[] 12] [rows after])))))))
  (it "does not let the pending queued send reply resurrect a normally deleted row"
    (with-recovery-stream
      (fn [{:keys [db queue read! reconnect! snapshot!]}]
        (snapshot! 1 10 "A")
        (let [p (apply str (repeat 1200000 "q"))]
          (with-redefs-fn {#'state/submit-queued-turn!
                          (fn [_ req]
                            (let [k (:idempotency-key req)]
                              (reset! queue [{"turn_id" "B" "idempotency_key" k "request" p}])
                              (read! (gateway-contract/elided-event {"type" "turn.queued" "turn_id" "B"
                                                "idempotency_key" k "request" p "seq" 11} "frame_size"))
                              (expect (= ["B"] (mapv :turn-id (:pending-sends @db))))
                              (reset! queue [])
                              (read! {"type" "turn.queued.deleted"
                                                "turn_id" "B" "seq" 12 "request" p "reason" "cancelled"})
                              (expect (empty? (:pending-sends @db)))
                              {:turn {"status" "queued" "turn_id" "B" "request" p}}))}
            (fn [] (state/dispatch [:send-message p :main])))
          (let [rows (mapv :turn-id (:pending-sends @db)) after (get-in (reconnect!) [:attach 0 :after])]
            (expect (= [[] 12] [rows after])))))))
  (it "recovers a held turn behind the transcript tail"
    (with-recovery-stream
      (fn [{:keys [db read! reconnect! snapshot!]}]
        (snapshot! 1 10 "A")
        (read! (gateway-contract/elided-event {"type" "block.output" "turn_id" "A" "iteration" 1 "seq" 11}
                                            "frame_size"))
        (expect (nil? (get-in (reconnect!) [:attach 0 :after])))
        (let [targeted (atom [])
              page {:messages (into [] (mapcat #(recovery-stored (str %))) (range 10)) :has-more true}
              row (old-stream-row [{"id" "i1" "position" 1 "code" "1"}])]
          (with-redefs [chat/history-page (constantly page)
                        vis/gateway-get-turn (fn [_ id] (swap! targeted conj id) (when (= id "A") row))
                        vis/gateway-turn-trace (fn [_ id] (swap! targeted conj id) (get row "iterations"))]
            (snapshot! 1 90 nil)
            (expect (= [["A" [0]]] (into [] (comp (filter #(= "A" (chat/settled-turn-id %)))
                                                   (map #(vector (:session-turn-id %) (mapv :position (:traces %)))))
                                           (:messages @db))))
            (let [next (reconnect!)
                  after-1 (get-in next [:attach 0 :after])]
              (snapshot! 1 90 nil)
              (let [after-2 (get-in (reconnect!) [:attach 0 :after])]
                (expect (= [90 90 ["A" "A"]] [after-1 after-2 @targeted])))))))))
  (it "keeps an old stream mark after a failed or incomplete trace read"
    (with-recovery-stream
      (fn [{:keys [read! reconnect! snapshot!]}]
        (snapshot! 1 10 "A")
        (read! (elided-frame 11 "block.output" "A"))
        (expect (nil? (get-in (reconnect!) [:attach 0 :after])))
        (let [rows [{"id" "i1" "position" 1} {"id" "i2" "position" 2}]
              row (old-stream-row rows)
              resume! #(read! {"type" "session.attached" "attach_id" 1 "epoch" "epoch" "seq" 90 "reset" false})]
          (with-redefs [vis/gateway-get-turn (constantly row)]
            (with-redefs [vis/gateway-turn-trace (fn [_ _] (throw (ex-info "No trace" {})))]
              (snapshot! 1 90 nil))
            (expect (state/unresolved-elision? "s1"))
            (expect (= 90 (get-in (reconnect!) [:attach 0 :after])))
            (with-redefs [vis/gateway-turn-trace (constantly (subvec rows 1))] (resume!))
            (expect (state/unresolved-elision? "s1"))
            (expect (= 90 (get-in (reconnect!) [:attach 0 :after])))
            (with-redefs [vis/gateway-turn-trace (constantly rows)] (resume!))
            (expect (not (state/unresolved-elision? "s1"))))))))
  (it "shares the old turn trace read across overlapping cold snapshots"
    (with-recovery-stream
      (fn [{:keys [read! reconnect! snapshot!]}]
        (snapshot! 1 10 "A")
        (read! (elided-frame 11 "block.output" "A"))
        (reconnect!)
        (let [calls (atom 0)
              rows [{"id" "i1" "position" 1}]]
          (with-redefs [vis/gateway-get-turn
                        (fn [_ _]
                          (when (= 1 (swap! calls inc))
                            (expect (nil? (get-in (reconnect!) [:attach 0 :after])))
                            (snapshot! 1 91 nil))
                          (old-stream-row rows))
                        vis/gateway-turn-trace (constantly rows)]
            (snapshot! 1 90 nil))
          (expect (= 1 @calls))
          (expect (= 91 (get-in (reconnect!) [:attach 0 :after])))))))
  (it "runs one trailing old trace read when the first cold read fails"
    (with-recovery-stream
      (fn [{:keys [read! reconnect! snapshot!]}]
        (snapshot! 1 10 "A")
        (read! (elided-frame 11 "block.output" "A"))
        (reconnect!)
        (let [calls (atom 0)
              rows [{"id" "i1" "position" 1}]]
          (with-redefs [vis/gateway-get-turn
                        (fn [_ _]
                          (case (swap! calls inc)
                            1 (do (reconnect!) (snapshot! 1 91 nil)
                                  (reconnect!) (snapshot! 1 92 nil)
                                  nil)
                            (old-stream-row rows)))
                        vis/gateway-turn-trace (constantly rows)]
            (snapshot! 1 90 nil))
          (expect (= 2 @calls))
          (expect (= 92 (get-in (reconnect!) [:attach 0 :after])))))))
  (it "uses an older history page as proof of the old turn trace"
    (with-recovery-stream
      (fn [{:keys [read! reconnect! snapshot!]}]
        (snapshot! 1 10 "A")
        (read! (elided-frame 11 "block.output" "A"))
        (reconnect!)
        (with-redefs [vis/gateway-get-turn (constantly nil)]
          (snapshot! 1 90 nil))
        (expect (state/unresolved-elision? "s1"))
        (state/dispatch [:prepend-history "s1" {:messages (recovery-stored "A")} 0])
        (expect (= 90 (get-in (reconnect!) [:attach 0 :after]))))))
  (it "clears a queued reorder with the canonical order and no reset"
    (with-recovery-stream
      (fn [{:keys [db queue read! reconnect! snapshot!]}]
        (reset! queue [(recovery-queue-row "B") (recovery-queue-row "C")])
        (snapshot! 1 10 "A")
        (reset! queue [(recovery-queue-row "C") (recovery-queue-row "B")])
        (read! (elided-frame 11 "turn.queued.moved" "B"))
        (expect (= ["C" "B"] (mapv :turn-id (:pending-sends @db))))
        (expect (= 11 (get-in (reconnect!) [:attach 0 :after])))))))

(defn- positioned-stored [id pos]
  [(assoc (chat/user-message (str "Request " id)) :session-turn-id id :turn-position pos)
   (assoc (chat/assistant-message [{"type" "prose" "markdown" "Done"}])
          :session-turn-id id :turn-position pos :traces [{:position 0}] :iteration-count 1)])

(defdescribe attach-window-order-test
  (it "keeps gateway history order when turn positions repeat or restart"
    (with-recovery-stream
      (fn [{:keys [db snapshot!]}]
        (let [c (positioned-stored "C" 2)]
          (with-redefs [chat/history-page (constantly {:messages (into c (positioned-stored "D" 1))})]
            (snapshot! 1 10 nil))
          (swap! db assoc :layout {:eff-scroll 0 :total-h 50 :inner-h 10
                                    :row-anchors [{:row 0 :key ["C" :user]}]})
          (state/dispatch [:prepend-history "s1" {:messages (into (positioned-stored "A" 6)
                                                                   (concat (positioned-stored "B" 2) c))}
                           {"A" 5 "B" 6 "C" 20}])
          (expect (= 11 (get-in @db [:layout :eff-scroll])))
          (expect (= ["A" "A" "B" "B" "C" "C" "D" "D"]
                     (mapv :session-turn-id (:messages @db))))))))
  (it "replaces a held answer in its existing slot, independent of position"
    (with-recovery-stream
      (fn [{:keys [db read! reconnect! snapshot!]}]
        (let [a (update (positioned-stored "A" 8) 1 #(-> % (dissoc :traces) (assoc :client-turn-id "key-A")))
              page {:messages (into (positioned-stored "B" 9) (concat a (positioned-stored "C" 2)))}
              rows [{"id" "i1" "position" 1 "code" "1"}]
              answer [{"type" "prose" "markdown" "Recovered"}]]
          (with-redefs [chat/history-page (constantly page)] (snapshot! 1 10 nil))
          (read! (elided-frame 11 "block.output" "A"))
          (reconnect!)
          (with-redefs [chat/history-page (constantly {:messages (positioned-stored "C" 2)})
                        vis/gateway-get-turn (constantly (assoc (old-stream-row rows) "position" 1 "content" answer))
                        vis/gateway-turn-trace (constantly rows)]
            (snapshot! 1 20 nil))
          (expect (= ["B" "B" "A" "A" "C" "C"] (mapv :session-turn-id (:messages @db))))
          (expect (= [answer "key-A" 8 [0]]
                     ((juxt :content :client-turn-id :turn-position #(mapv :position (:traces %)))
                      (get-in @db [:messages 3]))))
          (expect (not (state/unresolved-elision? "s1")))))))
  (it "voids off-window marks only after a fully successful cold open"
    (with-recovery-stream
      (fn [{:keys [db read! reconnect! snapshot!]}]
        (snapshot! 1 10 nil)
        (let [gets (atom [])]
          (with-redefs [chat/history-page (constantly {:messages (positioned-stored "B" 2)})
                        vis/gateway-get-turn (fn [_ id] (swap! gets conj id) (old-stream-row []))]
            (read! (elided-frame 11 "block.output" "A"))
            (read! (elided-frame 12 "turn.failed" "Z"))
            (expect (nil? (get-in (reconnect!) [:attach 0 :after])))
            (with-redefs [vis/gateway-app-summaries (fn [_] (throw (ex-info "No app list" {})))]
              (snapshot! 1 20 nil))
            (expect (= #{"A" "Z"} (into #{} (map :turn-id) (vals (:unresolved @db)))))
            (expect (nil? (get-in (reconnect!) [:attach 0 :after])))
            (snapshot! 1 20 nil))
          (expect (empty? @gets))
          (expect (not (state/unresolved-elision? "s1")))
          (expect (= ["B" "B"] (mapv :session-turn-id (:messages @db))))
          (state/dispatch [:prepend-history "s1" {:messages (positioned-stored "A" 7)} 0])
          (expect (= ["A" "A" "B" "B"] (mapv :session-turn-id (:messages @db))))
          (expect (= 20 (get-in (reconnect!) [:attach 0 :after]))))))))

(defdescribe attach-bounded-recovery-test
  (it "does not restore a removed queue row from a reply that follows a cold reset"
    (with-recovery-stream
      (fn [{:keys [db queue read! reconnect! snapshot!]}]
        (snapshot! 1 10 "A")
        (with-redefs-fn {#'state/submit-queued-turn!
                          (fn [_ req]
                            (let [k (:idempotency-key req)]
                              (reset! queue [{"turn_id" "B" "idempotency_key" k "request" "B"}])
                              (read! {"type" "turn.queued" "turn_id" "B" "idempotency_key" k "request" "B" "seq" 11})
                              (expect (= "B" (get-in @db [:queue-submits k :bound])))
                              (expect (= ["B"] (mapv :turn-id (:pending-sends @db))))
                              (expect (= 11 (get-in (reconnect!) [:attach 0 :after])))
                              (reset! queue [])
                              (snapshot! 1 100 "A")
                              (expect (empty? (:pending-sends @db)))
                              {:turn {"status" "queued" "turn_id" "B" "request" "B"}}))}
          (fn [] (state/dispatch [:send-message "B" :main])))
        (expect (empty? (:queue-submits @db)))
        (expect (= [[] 100] [(mapv :turn-id (:pending-sends @db)) (get-in (reconnect!) [:attach 0 :after])])))))
  (it "does not spend parked trace attempts on an automatic attach or retry"
    (with-recovery-stream
      (fn [{:keys [read! plan! snapshot! reconnect! run!]}]
        (let [page {:messages (update (positioned-stored "A" 1) 1 dissoc :traces)}
              rows [{"id" "i1" "position" 1 "code" "17"}]
              gets (atom 0)
              available? (atom false)]
          (with-redefs [chat/history-page (constantly page)
                        vis/gateway-get-turn (fn [_ id]
                                               (when (= id "A")
                                                 (swap! gets inc)
                                                 (when @available? (old-stream-row rows))))
                        vis/gateway-turn-trace (constantly rows)]
            (snapshot! 1 10 nil)
            (read! (elided-frame 11 "block.output" "A"))
            (reconnect!)
            (snapshot! 1 20 nil)
            (expect (= 1 @gets))
            (expect (not (state/resume-blocked-by-elision? "s1")))
            (read! (elided-frame 21 "turn.started" "B"))
            (expect (= 2 (get-in (plan!) [:attach 0 :attach_id])))
            (snapshot! 2 22 nil)
            (run! "tui-retry-turn-attach")
            (expect (= 3 (get-in (plan!) [:attach 0 :attach_id])))
            (snapshot! 3 22 nil)
            (let [before @gets]
              (reset! available? true)
              (reconnect!)
              (snapshot! 1 30 "B")
              (expect (= [1 2 false] [before @gets (state/unresolved-elision? "s1")]))))))))
  (it "reads new marks but skips parked marks in a trailing automatic batch"
    (with-recovery-stream
      (fn [{:keys [read! plan! snapshot! reconnect!]}]
        (let [page {:messages (into [] (map #(dissoc % :traces))
                                    (concat (positioned-stored "A" 1) (positioned-stored "C" 2)))}
              gets (atom [])
              worker (atom nil)
              start-worker vis/worker-future]
          (with-redefs [chat/history-page (constantly page)
                        vis/gateway-get-turn
                        (fn [_ id]
                          (when (= ["A" "A"] (swap! gets conj id))
                            (read! (elided-frame 21 "block.output" "C"))
                            (read! (elided-frame 22 "turn.started" "B"))
                            (expect (= 2 (get-in (plan!) [:attach 0 :attach_id])))
                            ;; A failed baseline keeps C eligible for this first read.
                            (with-redefs [vis/gateway-app-summaries (constantly nil)]
                              (snapshot! 2 23 nil)))
                          nil)]
            (snapshot! 1 10 nil)
            (read! (elided-frame 11 "block.output" "A"))
            (reconnect!)
            (snapshot! 1 20 nil)
            (expect (= ["A"] @gets))
            (expect (= 20 (get-in (reconnect!) [:attach 0 :after])))
            (with-redefs [vis/worker-future (fn [name f]
                                              (if (= "tui-cold-attach" name) (reset! worker f)
                                                  (start-worker name f)))]
              (read! {"type" "session.attached" "attach_id" 1 "epoch" "epoch" "seq" 20 "reset" false}))
            (@worker)
            (expect (= ["A" "A" "C"] @gets)))))))
  (it "does not resurrect a removed turn when the original queue elision never bound the optimistic row"
    (with-recovery-stream
      (fn [{:keys [db queue read! reconnect! snapshot!]}]
        (snapshot! 1 10 "A")
        (let [p (apply str (repeat 1200000 "q"))]
          (with-redefs-fn {#'state/submit-queued-turn!
                          (fn [_ req]
                            (let [k (:idempotency-key req)]
                              (reset! queue [])
                              (read! (gateway-contract/elided-event {"type" "turn.queued" "turn_id" "B"
                                                "idempotency_key" k "request" p "seq" 11} "frame_size"))
                              (expect (= [nil] (mapv :turn-id (:pending-sends @db))))
                              (read! (gateway-contract/elided-event {"type" "turn.queued.deleted"
                                                "turn_id" "B" "seq" 12 "request" p "reason" "cancelled"} "frame_size"))
                              (expect (= [nil] (mapv :turn-id (:pending-sends @db))))
                              {:turn {"status" "queued" "turn_id" "B" "request" p}}))}
            (fn [] (state/dispatch [:send-message p :main])))
          (expect (empty? (:queue-submits @db)))
          (expect (= [[] 12] [(mapv :turn-id (:pending-sends @db)) (get-in (reconnect!) [:attach 0 :after])]))))))
  (it "bounds missing turn reads and resumes without clearing their marks"
    (with-recovery-stream
      (fn [{:keys [db read! reconnect! snapshot!]}]
        (let [page {:messages (into [] (mapcat #(map (fn [row] (dissoc row :traces))
                                                      (positioned-stored (str %) %))) (range 20))}]
          (with-redefs [chat/history-page (constantly page)] (snapshot! 1 10 nil)))
        (doseq [i (range 20)] (read! (elided-frame (+ 11 i) "block.output" (str i))))
        (expect (nil? (get-in (reconnect!) [:attach 0 :after])))
        (let [gets (atom []) traces (atom [])]
          (with-redefs [vis/gateway-get-turn (fn [_ id] (swap! gets conj id) nil)
                        vis/gateway-turn-trace (fn [_ id] (swap! traces conj id) nil)]
            (snapshot! 1 90 nil)
            (expect (= 4 (count @gets)))
            (expect (empty? @traces))
            (expect (= 90 (get-in (reconnect!) [:attach 0 :after])))
            (read! {"type" "session.attached" "attach_id" 1 "epoch" "epoch" "seq" 90 "reset" false})
            (expect (= 8 (count (distinct @gets))))
            (expect (= 20 (count (:unresolved @db)))))))))
  (it "parks a missing terminal only after all cold domain reads succeed"
    (with-recovery-stream
      (fn [{:keys [read! reconnect! snapshot!]}]
        (snapshot! 1 10 "A")
        (with-redefs [vis/gateway-get-turn (constantly nil)]
          (read! (elided-frame 11 "turn.failed" "A"))
          (expect (nil? (get-in (reconnect!) [:attach 0 :after])))
          (with-redefs [vis/gateway-app-summaries (fn [_] (throw (ex-info "No app list" {})))]
            (snapshot! 1 12 nil))
          (expect (state/unresolved-elision? "s1"))
          (expect (nil? (get-in (reconnect!) [:attach 0 :after])))
          (snapshot! 1 12 nil)
          (expect (state/unresolved-elision? "s1"))
          (expect (= 12 (get-in (reconnect!) [:attach 0 :after])))))))
  (it "stops retrying a missing turn without claiming proof"
    (with-recovery-stream
      (fn [{:keys [read! reconnect! snapshot!]}]
        (snapshot! 1 10 "A")
        (read! (elided-frame 11 "block.output" "A"))
        (reconnect!)
        (let [gets (atom 0)]
          (with-redefs [vis/gateway-get-turn (fn [_ _] (swap! gets inc) nil)]
            (snapshot! 1 12 nil)
            (dotimes [_ 5]
              (expect (= 12 (get-in (reconnect!) [:attach 0 :after])))
              (read! {"type" "session.attached" "attach_id" 1 "epoch" "epoch" "seq" 12 "reset" false})))
          (expect (= 3 @gets))
          (expect (state/unresolved-elision? "s1"))))))
  (it "cleans up the flight after failure and honors a later same-key submit"
    (with-recovery-stream
      (fn [{:keys [db read! snapshot!]}]
        (snapshot! 1 10 "A")
        (let [submit! (get @(var-get #'state/fx-registry) :gateway-enqueue)
              entry {:client-id "stable" :text "Text" :agent-text "Text"}]
          (with-redefs-fn {#'state/submit-queued-turn! (fn [_ _] (throw (ex-info "no reply" {})))}
            (fn [] (submit! :main {:id "s1"} entry nil nil {} nil)))
          (expect (empty? (:queue-submits @db)))
          (with-redefs-fn {#'state/submit-queued-turn! (fn [_ _] {:turn {"turn_id" "B" "status" "queued"}})}
            (fn [] (submit! :main {:id "s1"} entry nil nil {} nil)))
          (expect (= ["B"] (mapv :turn-id (:pending-sends @db))))
          (expect (empty? (:queue-submits @db))))))))

(defdescribe attach-generation-queue-gap-test
  (it "restores the cancelled row's request after a superseded snapshot"
    (doseq [receipt [:queue-drain :accepted-send]]
      (with-recovery-stream
        (fn [{:keys [db queue read! plan! snapshot! run!]}]
          (reset! queue (cond-> [(recovery-queue-row "Q")]
                          (= :queue-drain receipt) (conj (recovery-queue-row "B"))))
          (snapshot! 1 (if (= :queue-drain receipt) 9 10) nil)
          (case receipt
            :queue-drain (read! {"type" "turn.queued.drained" "turn_id" "B" "seq" 10})
            :accepted-send (state/dispatch [:expect-turn-frame :main "s1" "B" false]))
          (run! "tui-accepted-turn")
          (expect (= ["Q"] (mapv :turn-id (:pending-sends @db))))
          (let [clock (atom 0)
                hub (var-get #'vis/attach-hub)
                cancelled {"type" "turn.queued.deleted" "session_id" "s1" "turn_id" "Q"
                           "seq" 11 "reason" "cancelled" "request" "Cancelled request"}
                title {"type" "session.title_updated" "session_id" "s1" "seq" 12 "title" "New title"}]
            (with-redefs-fn {#'vis/now-ms (fn ^long [] (long @clock))}
              (fn []
                (let [before @hub control (plan!)]
                  (expect (= [{:session_id "s1" :attach_id 2}] (:attach control)))
                  (locking hub
                    (#'vis/finish-attach-control! hub before control (java.io.IOException. "Response lost"))))
                (state/dispatch [:attach-turn-proof :main "s1" "B" :settled])
                (reset! clock 251)
                (expect (= [{:session_id "s1" :attach_id 3 :after 10 :epoch "epoch"}] (:attach (plan!))))
                (read! {"type" "session.attached" "attach_id" 2 "epoch" "epoch" "seq" 11
                        "reset" false "missed" [cancelled]})
                (read! title)
                (read! {"type" "session.attached" "attach_id" 3 "epoch" "epoch" "seq" 12
                        "reset" false "missed" [cancelled title]})
                (read! cancelled)
                (expect (empty? (:pending-sends @db)))
                (expect (= ["Request Q"] (get-in @db [:input :lines])))
                (expect (= 12 (get-in @hub [:sessions "s1" :applied-seq])))))))))))

(defdescribe attach-recovery-refusal-test
  (it "shows a tab as not connected until the matching snapshot applies"
    (with-recovery-stream
      (fn [{:keys [db read! snapshot! plan!]}]
        (snapshot! 1 10 "A")
        (read! (elided-frame 11 "turn.started" "B"))
        (let [hub (var-get #'vis/attach-hub)
              changes (java.util.concurrent.Semaphore. 1)
              posted? (atom false)]
          (swap! hub assoc :changes changes)
          (with-redefs-fn {#'vis/send-attach-control! (fn [_ _]
                                                        (reset! posted? true)
                                                        (throw (java.io.IOException. "Response lost")))
                           #'vis/await-attach-control-slot!
                           (fn [_ _] (when @posted? (throw (InterruptedException.))))}
            #(#'vis/run-attach-controls! hub changes nil "test"))
          (expect (true? (:attach-not-live? @db)))
          (expect (= "Not connected" (:text (#'com.blockether.vis.tui.header/latest-channel-status @db))))
          (read! {"type" "session.title_updated" "seq" 12 "title" "Prior frame"})
          (expect (= 12 (get-in @hub [:sessions "s1" :applied-seq])))
          (snapshot! 1 12 "A")
          (expect (true? (:attach-not-live? @db)))
          (snapshot! 2 13 "B")
          (expect (not (:attach-not-live? @db)))
          (expect (empty? (:attach (plan!))))))))
  (it "can retry a refused recovery without dropping the live registration"
    (with-recovery-stream
      (fn [{:keys [db read! snapshot! plan!]}]
        (snapshot! 1 10 "A")
        (read! (elided-frame 11 "turn.started" "B"))
        (let [hub (var-get #'vis/attach-hub)
              changes (proxy [java.util.concurrent.Semaphore] [1]
                        (acquire [] (when-not (.tryAcquire ^java.util.concurrent.Semaphore this)
                                      (throw (InterruptedException.)))))
              token (get-in @db [:turn-recovery :token])
              closed? (atom false)
              in (proxy [java.io.ByteArrayInputStream] [(byte-array 0)]
                   (close [] (reset! closed? true)))]
          (swap! hub assoc :changes changes)
          (with-redefs-fn {#'vis/send-attach-control!
                           (fn [_ _] (throw (ex-info "Control rejected" {:http-status 409})))
                           #'vis/await-attach-control-slot!
                           (fn [_ _] (when (get-in @hub [:sessions "s1" :attach-retry-at])
                                       (throw (InterruptedException.))))}
            #(#'vis/run-attach-controls! hub changes in "stream"))
          (read! {"type" "session.title_updated" "seq" 12 "title" "Still attached"})
          (expect (not @closed?))
          (expect (= 12 (get-in @hub [:sessions "s1" :applied-seq])))
          (expect (identical? token (get-in @db [:turn-recovery :token])))
          (expect (number? (get-in @hub [:sessions "s1" :attach-retry-at])))
          (swap! hub assoc-in [:sessions "s1" :attach-retry-at] 0)
          (expect (= {:session_id "s1" :attach_id 3} (get-in (plan!) [:attach 0])))
          (snapshot! 3 13 "B")
          (expect (nil? (:turn-recovery @db)))))))
  (it "keeps a newer recovery when the old control is rejected"
    (with-recovery-stream
      (fn [{:keys [db read! snapshot! plan!]}]
        (snapshot! 1 10 "A")
        (read! (elided-frame 11 "turn.started" "B"))
        (let [hub (var-get #'vis/attach-hub)
              changes (java.util.concurrent.Semaphore. 1)
              posted? (atom false)
              newer (atom nil)]
          (swap! hub assoc :changes changes)
          (with-redefs-fn {#'vis/send-attach-control!
                           (fn [_ _]
                             (reset! posted? true)
                             (read! {"type" "turn.started" "seq" 12 "turn_id" "B" "request" "Request B"})
                             (read! (elided-frame 13 "turn.started" "C"))
                             (reset! newer (get-in @db [:turn-recovery :token]))
                             (throw (ex-info "Control rejected" {:http-status 409})))
                           #'vis/await-attach-control-slot!
                           (fn [_ _] (when @posted? (throw (InterruptedException.))))}
            #(#'vis/run-attach-controls! hub changes nil "stream"))
          (expect (some? @newer))
          (expect (identical? @newer (get-in @db [:turn-recovery :token])))
          (swap! hub assoc-in [:sessions "s1" :attach-retry-at] 0)
          (expect (= {:session_id "s1" :attach_id 3} (get-in (plan!) [:attach 0]))))))))

(defdescribe attach-cold-baseline-test
  (it "requests a cold snapshot again after each failed baseline read"
    (doseq [reader [#'vis/queued-turns #'chat/history-page #'vis/gateway-input-views
                    #'vis/gateway-live-views #'vis/gateway-app-summaries]]
      (with-recovery-stream
        (fn [{:keys [db queue reconnect! snapshot! run!]}]
          (let [read @reader
                calls (atom 0)]
            (reset! queue [(recovery-queue-row "B")])
            (with-redefs-fn {reader (fn [& args]
                                      (if (= 1 (swap! calls inc))
                                        (throw (ex-info "Read failed" {}))
                                        (apply read args)))}
              (fn []
                (snapshot! 1 10 "A")
                (expect (= 1 @calls))
                (expect (not (state/unresolved-elision? "s1")))
                (expect (nil? (get-in (reconnect!) [:attach 0 :after])))
                (snapshot! 1 10 "A")
                (run! "tui-retry-cold-attach")
                (expect (= 2 @calls))
                (expect (= ["B"] (mapv :turn-id (:pending-sends @db))))
                (expect (= 10 (get-in (reconnect!) [:attach 0 :after]))))))))))
  (it "retires an older queue elision when the full updated row arrives"
    (with-recovery-stream
      (fn [{:keys [db read! reconnect! snapshot!]}]
        (snapshot! 1 10 "A")
        (with-redefs [vis/queued-turns (fn [_] (throw (ex-info "Queue read failed" {})))]
          (read! (elided-frame 11 "turn.queued" "B")))
        (expect (state/unresolved-elision? "s1"))
        (read! {"type" "turn.queued.updated" "turn_id" "B" "seq" 12 "request" "New request"})
        (expect (= [["B" "New request"]] (mapv (juxt :turn-id :text) (:pending-sends @db))))
        (expect (not (state/unresolved-elision? "s1")))
        (expect (= 12 (get-in (reconnect!) [:attach 0 :after]))))))
  (it "stops after three failed retries and reads again on reconnect"
    (with-recovery-stream
      (fn [{:keys [db reconnect! snapshot! run!]}]
        (let [calls (atom 0)
              history-calls (atom 0)]
          (with-redefs [vis/queued-turns (fn [_]
                                          (if (<= (swap! calls inc) 4)
                                            (throw (ex-info "Queue read failed" {}))
                                            {"turns" [(recovery-queue-row "B")]}))
                        chat/history-page (fn [& _] (swap! history-calls inc) {:messages []})]
            (snapshot! 1 10 "A")
            (dotimes [_ 5] (run! "tui-retry-cold-attach"))
            (expect (= [4 1] [@calls @history-calls]))
            (expect (nil? (:attach-read @db)))
            (expect (nil? (get-in (reconnect!) [:attach 0 :after])))
            (snapshot! 1 10 "A")
            (expect (= [5 2 ["B"]] [@calls @history-calls (mapv :turn-id (:pending-sends @db))]))
            (expect (= 10 (get-in (reconnect!) [:attach 0 :after]))))))))
  (it "retries only each failed baseline read on the same generation"
    (doseq [reader [#'vis/queued-turns #'chat/history-page #'vis/gateway-input-views
                    #'vis/gateway-live-views #'vis/gateway-app-summaries]]
      (with-recovery-stream
        (fn [{:keys [db queue reconnect! snapshot! run!]}]
          (let [read @reader
                calls (atom 0)]
            (reset! queue [(recovery-queue-row "B")])
            (with-redefs-fn {reader (fn [& args]
                                      (if (= 1 (swap! calls inc))
                                        (throw (ex-info "Read failed" {}))
                                        (apply read args)))}
              (fn []
                (snapshot! 1 10 "A")
                (run! "tui-retry-cold-attach")
                (expect (= 2 @calls))
                (expect (= ["B"] (mapv :turn-id (:pending-sends @db))))
                (expect (= 10 (get-in (reconnect!) [:attach 0 :after])))))))))))

(defdescribe attach-single-flight-test
  (it "merges a direct result once when history arrives first"
      (check-direct-settlement! true))
  (it "merges a direct result once when the result arrives first"
      (check-direct-settlement! false))
  (it "waits for the submit reply when cold history arrives before acknowledgment"
      (with-recovery-stream
        (fn [{:keys [db read! plan! snapshot! run!]}]
          (snapshot! 1 1 nil)
          (let [answer [{"type" "prose" "markdown" "Stored answer."}]
                history [(assoc (chat/user-message "Request A") :session-turn-id "A")
                         (assoc (chat/assistant-message answer) :session-turn-id "A")]]
            (with-redefs [vis/gateway-submit-turn!
                          (fn [_ _]
                            (read! (elided-frame 2 "turn.started" "A"))
                            (expect (= 2 (get-in (plan!) [:attach 0 :attach_id])))
                            (with-redefs [chat/history-page (constantly {:messages history})]
                              (snapshot! 2 3 nil))
                            (expect (= 2 (count (:messages @db))))
                            {:turn {"turn_id" "A" "status" "running"}})
                          vis/await-turn-result!
                          (fn [_ _] {"session_turn_id" "A" "status" "completed" "content" answer})]
              (state/dispatch [:send-message "Request A" :main])
              (run! "vis-tui-turn"))
            (expect (= [[:user "A"] [:assistant "A"]]
                       (mapv (juxt :role :session-turn-id) (:messages @db))))
            (expect (false? (:loading? @db)))))))
  (it "stops start recovery when the sender has the stored result"
      (with-recovery-stream
        (fn [{:keys [db read! plan! snapshot! run!]}]
          (snapshot! 1 1 nil)
          (let [seen (atom nil)]
            (with-redefs [vis/gateway-submit-turn! (fn [_ _] {:turn {"turn_id" "A" "status" "running"}})
                          vis/await-turn-result! (fn [_ _]
                                                   (read! (elided-frame 2 "turn.started" "A"))
                                                   (expect (= 2 (get-in (plan!) [:attach 0 :attach_id])))
                                                   {"session_turn_id" "A" "status" "completed" "content" []})
                          vis/gateway-turn-trace (fn [_ _]
                                                   (snapshot! 2 3 nil)
                                                   (run! "tui-accepted-turn")
                                                   (reset! seen (:attach (plan!)))
                                                   [])]
              (state/dispatch [:send-message "Request A" :main])
              (run! "vis-tui-turn"))
            (expect (= [] @seen))
            (expect (false? (:loading? @db)))))))
  (it "holds a start recovery claim until the matching snapshot arrives"
      (with-recovery-stream
        (fn [{:keys [read! plan! snapshot! run!]}]
          (snapshot! 1 1 nil)
          (state/dispatch [:expect-turn-frame :main "s1" "A" false])
          (read! (elided-frame 2 "turn.started" "A"))
          (expect (= [{:session_id "s1" :attach_id 2}] (:attach (plan!))))
          (run! "tui-accepted-turn")
          (expect (empty? (:attach (plan!))))
          (snapshot! 2 2 "A")
          (expect (empty? (:attach (plan!)))))))
  (it "retries an unproved start recovery only once"
      (with-recovery-stream
        (fn [{:keys [read! plan! snapshot! run!]}]
          (snapshot! 1 1 nil)
          (state/dispatch [:expect-turn-frame :main "s1" "A" false])
          (read! (elided-frame 2 "turn.started" "A"))
          (expect (= 2 (get-in (plan!) [:attach 0 :attach_id])))
          (with-redefs [vis/gateway-get-turn (constantly nil)]
            (snapshot! 2 2 nil)
            (run! "tui-retry-turn-attach")
            (expect (= 3 (get-in (plan!) [:attach 0 :attach_id])))
            (snapshot! 3 2 nil))
          (run! "tui-accepted-turn")
          (expect (empty? (:attach (plan!)))))))
  (it "shares the queue read with a cold snapshot and discards the old response"
      (with-recovery-stream
        (fn [{:keys [db queue read! reads plan! snapshot!]}]
          (snapshot! 1 1 "A")
          (reset! reads [])
          (let [workers (atom [])
                original vis/worker-future
                read-queue vis/queued-turns]
            (with-redefs [vis/worker-future (fn [name f]
                                             (if (= "tui-read-queue" name)
                                               (swap! workers conj f)
                                               (original name f)))]
              (read! (elided-frame 2 "turn.queued" "B"))
              (reset! queue [{"turn_id" "B" "request" "Stale row"}])
              (with-redefs [vis/queued-turns (fn [sid]
                                              (let [stale (read-queue sid)]
                                                (read! (elided-frame 3 "turn.started" "C"))
                                                (expect (= 2 (get-in (plan!) [:attach 0 :attach_id])))
                                                (snapshot! 2 3 "C")
                                                (expect (= 1 (count @workers)))
                                                stale))]
                ((first @workers)))
              (expect (empty? (:pending-sends @db)))
              (expect (= 2 (count @workers)))
              (reset! queue [{"turn_id" "D" "request" "Current row"}])
              ((second @workers))
              (expect (= ["D"] (mapv :turn-id (:pending-sends @db))))
              (expect (= (repeat 2 ["GET" "/v1/sessions/s1/turns?status=queued"]) @reads))
              (expect (empty? (:attach (plan!)))))))))
  (it "coalesces queued stubs into one queue read and one trailing queue read"
      (with-recovery-stream
        (fn [{:keys [db queue read! reads plan! snapshot!]}]
          (snapshot! 1 1 "A")
          (read! {"type" "turn.progress" "turn_id" "A" "iteration" 1 "progress" "running-block" "seq" 2})
          (let [progress (:progress @db)
                workers (atom [])
                original vis/worker-future
                controls (atom [])
                take-worker! (fn [] (let [[f & more] @workers] (reset! workers (vec more)) (f)))]
            (reset! reads [])
            (with-redefs [vis/worker-future (fn [name f]
                                             (if (#{"tui-cold-attach" "tui-read-queue"} name)
                                               (swap! workers conj f)
                                               (original name f)))]
              (doseq [n (range 3 9)]
                (read! (elided-frame n "turn.queued" (str "queued-" n)))
                (when-let [id (get-in (plan!) [:attach 0 :attach_id])]
                  (swap! controls conj id)
                  (snapshot! id n "A")))
              (expect (= 1 (count @workers)))
              (expect (empty? @controls))
              (expect (empty? @reads))
              (reset! queue [{"turn_id" "removed" "request" "Stale row"}])
              (read! {"type" "turn.queued.deleted" "turn_id" "removed" "seq" 9})
              (take-worker!)
              (expect (empty? (:pending-sends @db)))
              (expect (= 1 (count @workers)))
              (reset! queue [{"turn_id" "queued-8" "request" "New row"}])
              (take-worker!)
              (expect (empty? @workers))
              (expect (= (repeat 2 ["GET" "/v1/sessions/s1/turns?status=queued"]) @reads))
              (expect (= ["queued-8"] (mapv :turn-id (:pending-sends @db))))
              (expect (= progress (:progress @db)))))))))

(defn- partial-attach-capture
  [iterations sid]
  (let [cols 88
        {:keys [lines line-meta]}
        (render/format-answer-with-thinking-data*
          "" iterations (- cols 4) {:show-thinking true :show-iterations true} nil false
          {:session-id sid :detail-expansions {:vis.channel-tui/expand-all-details? true}})
        rows (+ 2 (count lines))]
    (cap/capture! {:cols cols :rows rows
                   :paint! (fn [{:keys [screen]}]
                             (let [^TerminalScreen screen screen
                                   g (.newTextGraphics screen)]
                               (doto g (.setBackgroundColor theme/terminal-bg)
                                       (.setForegroundColor theme/text-fg) (.fill \space))
                               (.beginFrame interactions/hit-map)
                               (render/draw-chat-bubble!
                                 g {:role :assistant :text "" :prewrapped-lines lines :line-meta line-meta}
                                 2 1 (- cols 4) {:viewport-h rows})
                               (.commitFrame interactions/hit-map)
                               (.refresh screen)))})))

(defdescribe partial-attach-render-test
  (it "shows when the snapshot cannot include all live details"
      (let [fixture (chat-fixture/attach-fixture)
            frame (get-in fixture ["attaches" 0 "attached"])
            partial (some (fn [{:strs [state]}]
                            (when (some #(= "event.elided" (get % "type")) (get state "frames"))
                              state))
                          (get fixture "compactions"))
            sid (get frame "session_id")
            sink (atom nil)
            db (atom {:session {:id sid} :active-tab-id :main :messages []})]
        (with-redefs [state/app-db db
                      vis/subscribe-tab! (fn [_ f] (reset! sink f) (fn []))
                      vis/worker-future (fn [& _])
                      vis/refresh-session-model! (constantly nil)]
          (let [stop (#'screen/subscribe-session-live! sid)]
            (try
              (@sink (assoc frame "turn" partial))
              (let [iterations (get-in @db [:progress :iterations])]
                (expect (str/includes? (cap/frame-text (partial-attach-capture iterations sid))
                                       "Some live details are not available."))
                (when-let [dir (System/getenv "VIS_TEST_ATTACH_SHOTS")]
                  (let [before @theme/active-theme-id]
                    (try
                      (doseq [id ["blockether-light" "blockether-dark"]]
                        (theme/apply-theme! id)
                        (let [capture (partial-attach-capture iterations sid)]
                          (when-let [error (:error capture)] (throw error))
                          (cap/shot! {:grid (last (:frames capture))
                                      :out (str (io/file dir (str "attach-partial-" id ".png")))
                                      :font-size 18})))
                      (finally (theme/apply-theme! before))))))
              (finally (stop))))))))

(defdescribe remaining-messages-jump-test
             (it
               "counts bubbles whose end still sits below the viewport, including a partial bubble"
               (let [remaining
                     (ns-resolve 'com.blockether.vis.tui.screen 'remaining-message-count)

                     layout
                     {:eff-scroll 0 :offsets [0 5 12 20]}]

                 (expect (= 2 (remaining layout 5)))
                 (expect (= 1 (remaining (assoc layout :eff-scroll 8) 5)))
                 (expect (= 0 (remaining (assoc layout :eff-scroll 15) 5)))
                 (expect (= 3 (remaining (assoc layout :offsets [0 5 12 20 24]) 5))))))

(defdescribe team-refresh-frame-test
             (it
               "forces one full frame, then restores fast paths without changing the debug override"
               (let [db
                     (atom {})

                     choose-frame-path
                     #'screen/choose-frame-path

                     frame-change-flags
                     #'screen/frame-change-flags]

                 (with-redefs [state/app-db db]
                   (state/dispatch [:bump-render-version :full-frame])
                   (let [refreshed @db
                         frame {:last-db {}
                                :db refreshed
                                :last-layout {:total-h 10 :inner-h 5}
                                :same-size? true
                                :cols 80}]

                     (with-redefs-fn {#'screen/force-full-frame? (delay false)
                                      #'screen/header-hover-only-change? (constantly true)}
                       #(do (expect (= :full (choose-frame-path (frame-change-flags frame))))
                            (expect (= :header-hover
                                       (choose-frame-path (frame-change-flags
                                                            (assoc frame :last-db refreshed)))))))
                     (with-redefs-fn {#'screen/force-full-frame? (delay true)
                                      #'screen/header-hover-only-change? (constantly true)}
                       #(expect (= :full
                                   (choose-frame-path (frame-change-flags
                                                        (assoc frame :last-db refreshed)))))))))))

;; Regression (user report): the agent dock blinked during a turn. The full frame never painted
;; the dock section, so each full frame erased the dock that a live tick had painted.
(defdescribe
  full-frame-agent-dock-test
  (it
    "paints the dock of a working team in a full frame"
    (let [db
          {:session {:id "dock-frame"}
           :workspace {}
           :messages []
           :scroll scroll/follow
           :input (input/empty-input)
           :settings {}
           :pending-sends []
           :detail-expansions {}
           :live-views []
           :loading? false
           :cancelling? false
           :progress nil
           :channel-status {}
           :tabs []
           :tab-locals {}
           :slash-command-index 0
           :render-version 0}

          team
          {:agents [{"session_id" "child"
                     "team_id" "turn-1"
                     "task" "Fix the parser"
                     "title" "Fix parser"
                     "role" "implement"
                     "status" "running"
                     "created_at" 0}]}]

      (virtual/invalidate-heights!)
      (render/invalidate-cache!)
      (let [{:keys [terminal screen]} (term/virtual-screen)]
        (with-open [^TerminalScreen terminal-screen screen]
          (with-redefs [state/app-db (atom db)
                        timg/images-protocol (constantly nil)
                        agent-team/summary (fn [sid]
                                             (when (= "dock-frame" sid) team))]

            (#'screen/render-frame! terminal-screen 80 30 @state/app-db 1000)
            (.refresh terminal-screen)
            (expect (some #(str/starts-with? (str/trim %) "│ ▸ TEAM") (term/grid terminal)))))))))

(defdescribe
  attachment-picker-gateway-test
  ;; Regression: /pick-file reported no supported files after the standalone TUI split.
  (it
    "lists and stages files from the active tab beyond the mention result limit"
    (let [dir
          (.toFile (java.nio.file.Files/createTempDirectory
                     "vis-picker"
                     (make-array java.nio.file.attribute.FileAttribute 0)))

          pdf
          (io/file dir "report.pdf")

          sid
          "11111111-1111-1111-1111-111111111111"

          rows
          (mapv (fn [name]
                  {"name" name "size" "9B" "age" "now" "status" "clean"})
                (concat (map #(str "source-" % ".clj") (range 25)) ["report.pdf"]))]

      (try
        (spit pdf "%PDF-1.7\n")
        (doseq [[keys expected-count] [[[:tab :enter] 1] [[:esc] 0]]]
          (let [db (atom {:session {:id sid}
                          :workspace {"root" (.getCanonicalPath dir)}
                          :workspace/root (.getCanonicalPath dir)
                          :attachment-capabilities intake-fixture/capabilities
                          :attachments []})
                requests (atom [])
                notices (atom [])]

            (with-redefs-fn {#'state/app-db db
                             #'vis/send-json! (fn [method path & _]
                                                (swap! requests conj [method path])
                                                (let [limit (or (some-> (re-find #"limit=(\d+)"
                                                                                 path)
                                                                        second
                                                                        parse-long)
                                                                20)]
                                                  (vec (take limit rows))))
                             #'vis/notify! (fn [& args]
                                             (swap! notices conj args))
                             #'screen/with-dialog-lock (fn [f]
                                                         (f))}
              (fn []
                (let [capture (cap/capture! {:cols 160
                                             :rows 12
                                             :keys keys
                                             :paint! (fn [{:keys [screen]}]
                                                       (#'screen/pick-attachments! screen))})]
                  (expect (nil? (:error capture)))
                  (expect (= [["GET" (str "/v1/sessions/" sid "/suggest?kind=file&q=&limit=1000")]]
                             @requests))
                  (expect (str/includes? (cap/frame-text capture) "Tab mark"))
                  (expect (str/includes? (cap/frame-text capture) "report.pdf"))
                  (expect (empty? @notices))
                  (expect (= expected-count (count (:attachments @db))))
                  (when (pos? expected-count)
                    (expect (= (.getCanonicalPath pdf) (get-in @db [:attachments 0 :path])))
                    (expect (= "application/pdf" (get-in @db [:attachments 0 :media-type])))))))))
        (finally (.delete pdf) (.delete dir)))))
  (it "uses each tab's session and converts gateway rows for @ mentions"
      (let [requests (atom [])]
        (with-redefs-fn {#'picker/index-warm? (constantly true)
                         #'vis/send-json!
                         (fn [method path & _]
                           (swap! requests conj [method path])
                           [{"name" "report.pdf" "size" "9B" "age" "now" "status" "modified"}])}
          (fn []
            (doseq [sid ["tab-a" "tab-b"]]
              (let [db {:session {:id sid}
                        :input (input/paste-text (input/empty-input) "@report")
                        :slash-command-index 0}
                    rows (#'screen/slash-suggestions-for-db nil db)]

                (expect (= ["report.pdf"] (mapv :file/path rows)))
                (expect (= "9B · now · M" (:label (first rows))))))
            (expect (= ["GET" "GET"] (mapv first @requests)))
            (expect (str/starts-with? (str (second (first @requests)))
                                      "/v1/sessions/tab-a/suggest?"))
            (expect (str/starts-with? (str (second (second @requests)))
                                      "/v1/sessions/tab-b/suggest?")))))))

(defn- await-pred
  [pred timeout-ms]
  (let [deadline (+ (System/currentTimeMillis) (long timeout-ms))]
    (loop []

      (cond (pred) true
            (< (System/currentTimeMillis) deadline) (do (Thread/sleep 10) (recur))
            :else false))))

(def ^:private parse-args (deref #'screen/parse-args))

(def ^:private quit-tui! (deref #'screen/quit-tui!))

(def ^:private release-workspace-sessions! (deref #'screen/release-workspace-sessions!))

(def ^:private live-progress-only-change? (deref #'screen/live-progress-only-change?))

(def ^:private partial-live-frame? (deref #'screen/partial-live-frame?))

(def ^:private input-only-change? (deref #'screen/input-only-change?))

(def ^:private coalesced-drag-scroll-amount (deref #'screen/coalesced-drag-scroll-amount))

(def ^:private live-view-wheel-event (deref #'screen/live-view-wheel-event))

(def ^:private smooth-wheel! (deref #'screen/smooth-wheel!))

(def ^:private release-wheel-momentum! (deref #'screen/release-wheel-momentum!))

(def ^:private activate-live-region! (deref #'screen/activate-live-region!))

(def ^:private header-hover-only-change? (deref #'screen/header-hover-only-change?))

(def ^:private handle-channel-event! (deref #'screen/handle-channel-event!))

(def ^:private submit-input! (deref #'screen/submit-input!))

(def ^:private registry-slash-commands (deref #'screen/registry-slash-commands))

(def ^:private start-deferred-gateway-slash-load!
  (deref #'screen/start-deferred-gateway-slash-load!))

(def ^:private slash-spec->menu-command (deref #'screen/slash-spec->menu-command))

(def ^:private slash-suggestions-for-db (deref #'screen/slash-suggestions-for-db))

(def ^:private copy-session-id! (deref #'screen/copy-session-id!))

(def ^:private copy-selection! (deref #'screen/copy-selection!))

(def ^:private copy-bubble! (deref #'screen/copy-bubble!))

(def ^:private copy-disclosure! (deref #'screen/copy-disclosure!))

(def ^:private prompt-activity-search! (deref #'screen/prompt-activity-search!))

(def ^:private open-click-target! (deref #'screen/open-click-target!))

(def ^:private choose-frame-path (deref #'screen/choose-frame-path))

(def ^:private frame-change-flags (deref #'screen/frame-change-flags))

(def ^:private park-wait-ms (deref #'screen/park-wait-ms))

(def ^:private spinner-tick-ms (deref #'screen/spinner-tick-ms))

(def ^:private bubble-selectable-ranges (deref #'screen/bubble-selectable-ranges))

(def ^:private bubble-copy-regions (deref #'screen/bubble-copy-regions))

(def ^:private disclosure-copy-regions (deref #'screen/disclosure-copy-regions))

(def ^:private bubble-copy-hit (deref #'screen/bubble-copy-hit))

(def ^:private selected-transcript-text (deref #'screen/selected-transcript-text))

(def ^:private release-selection-focus (deref #'screen/release-selection-focus))

(def ^:private selection-copy-payload (deref #'screen/selection-copy-payload))

(def ^:private input-selectable-ranges (deref #'screen/input-selectable-ranges))

(def ^:private session-summary (deref #'screen/session-summary))

(def ^:private latest-modified-first (deref #'screen/latest-modified-first))

(def ^:private session-sort-key (deref #'screen/session-sort-key))

(def ^:private pre-resolve-session-id! (deref #'screen/pre-resolve-session-id!))

(def ^:private terminal-interrupt-action (deref #'screen/terminal-interrupt-action))

(def ^:private handle-terminal-interrupt! (deref #'screen/handle-terminal-interrupt!))

(def ^:private print-session-id-on-exit! (deref #'screen/print-session-id-on-exit!))

(def ^:private authenticated-provider-config (deref #'screen/authenticated-provider-config))

(def ^:private enable-terminal-state! (deref #'screen/enable-terminal-state!))

(def ^:private disable-terminal-state! (deref #'screen/disable-terminal-state!))

(def ^:private probe-terminal-cell-size! (deref #'screen/probe-terminal-cell-size!))

(defn- user-error?
  "True when `f` throws an ex-info carrying the `:vis/user-error` flag -
   the contract the channel entry point relies on to print a clean
   `vis-agent: <msg>` line and exit 2 instead of a Java stack trace."
  [f]
  (try (f) false (catch clojure.lang.ExceptionInfo e (true? (:vis/user-error (ex-data e))))))

(defdescribe terminal-cell-size-probe-test
             ;; Regression, issue td-03018d: cmux's trailing CSI 18 t reply was typed into the composer.
             (it
               "drains separately delivered terminal-size replies after finding the cell dimensions"
               ;; A sleeping writer can wake after the probe's quiet window on macOS.
               ;; Bound each read to one reply instead: returning after the first parsed
               ;; dimensions must still leave the second reply unread and fail this test.
               (with-open [terminal-in
                           (proxy [java.io.ByteArrayInputStream]
                             [(.getBytes "\u001b[6;20;10t\u001b[8;76;132t" "UTF-8")]
                             (available [] (min 10 (proxy-super available))))

                           terminal-out
                           (java.io.ByteArrayOutputStream.)]

                 (let [dimensions (atom nil)]
                   (with-redefs [vis/tty-in (delay terminal-in)
                                 vis/tty-out (delay terminal-out)
                                 timg/graphical-terminal? (constantly true)
                                 timg/set-cell-dimensions! (fn [w h]
                                                             (reset! dimensions {:w w :h h}))]

                     (probe-terminal-cell-size!))
                   (expect (= {:w 10 :h 20} @dimensions))
                   (expect (zero? (.available terminal-in)))))))

(defdescribe
  render-heartbeat-test
  (it "classifies progress-only loading ticks for partial repaint"
      (let [base {:loading? true
                  :messages [{:role :assistant :text "live"}]
                  :input {:lines [""]}
                  :progress {:iterations []}
                  :render-version 1
                  :layout {:total-h 1}}]
        (expect (live-progress-only-change? base
                                            (assoc base
                                              :progress {:iterations [:new]}
                                              :render-version 2
                                              :layout {:total-h 2})))
        (expect (not (live-progress-only-change? base
                                                 (assoc base
                                                   :input {:lines ["typed"]}
                                                   :progress {:iterations [:new]}))))))
  (it "does not use partial live repaint for scroll changes during streaming"
      (let [base
            {:loading? true
             :scroll scroll/follow
             :messages [{:role :user :text "old"} {:role :assistant :text "live"}]
             :input {:lines [""]}
             :progress {:iterations []}
             :render-version 1
             :layout {:total-h 100}}

            scrolled
            (assoc base
              :scroll (scroll/parked 20)
              :render-version 2)]

        (expect (false? (live-progress-only-change? base scrolled)))
        (expect (false? (boolean (partial-live-frame? base scrolled true {:total-h 100}))))))
  (it "does not use partial live repaint while cancellation is in flight"
      (let [base
            {:loading? true
             :cancelling? true
             :messages [{:role :assistant :text "live"}]
             :input {:lines [""]}
             :progress {:iterations []}
             :render-version 1
             :layout {:total-h 10}}

            cancelling
            (assoc base
              :progress {:iterations [:new]}
              :render-version 2
              :layout {:total-h 12})]

        (expect (live-progress-only-change? base cancelling))
        (expect (false? (boolean (partial-live-frame? base cancelling true {:total-h 10}))))))
  (it "classifies header hover bumps as header-only repaints"
      (let [base
            {:loading? false
             :messages [{:role :assistant :text "stable body"}]
             :input {:lines [""]}
             :render-version 1
             :layout {:total-h 10}}

            bumped
            (assoc base
              :render-version 2
              :layout {:total-h 10})

            header-region
            {:kind :copy-id :bounds {:row 1 :col 60 :width 12}}

            body-region
            {:kind :url :bounds {:row 8 :col 4 :width 12}}]

        (expect (header-hover-only-change? base bumped nil header-region))
        (expect (header-hover-only-change? base bumped header-region nil))
        (expect (not (header-hover-only-change? base bumped nil body-region)))
        (expect (not (header-hover-only-change? base
                                                (assoc bumped :input {:lines ["typed"]})
                                                nil
                                                header-region))))))

;; Reported in Vis session 22b3489b-336f-42d0-9bc8-806dff2de86f: scrolling a live view
;; with a MacBook trackpad crawled at a third of the speed of the transcript beside it,
;; and the gesture's own inertia tail bounced the pane back against the reader.
(defdescribe live-view-wheel-physics-test
             (it "steps a tall pane by the shared notch and a compact one by one row"
                 (with-redefs-fn {(ns-resolve 'com.blockether.vis.tui.screen 'live-band-pane)
                                  (fn [_db _my]
                                    {:view {:id "view-1"} :visible 20})}
                   (fn []
                     (expect (= [:live-view-scroll "view-1" -6] (live-view-wheel-event {} 9 -2)))))
                 (with-redefs-fn {(ns-resolve 'com.blockether.vis.tui.screen 'live-band-pane)
                                  (fn [_db _my]
                                    {:view {:id "view-1"} :visible 4})}
                   (fn []
                     (expect (= [:live-view-scroll "view-1" -2] (live-view-wheel-event {} 9 -2))))))
             (it "absorbs an inertia tail reversal on the band's own momentum"
                 (let [mom
                       (volatile! 0)

                       at
                       (volatile! 0)]

                   (expect (= -3 (:eff (smooth-wheel! mom at -3))))
                   (expect (nil? (:eff (smooth-wheel! mom at 1))))
                   (expect (neg? (long @mom)))))
             (it "keeps the band's momentum and the transcript's apart"
                 (let [mom
                       (volatile! 0)

                       at
                       (volatile! 0)

                       live-mom
                       (volatile! 0)

                       live-at
                       (volatile! 0)]

                   (smooth-wheel! mom at -3)
                   (expect (zero? (long @live-mom)))
                   (smooth-wheel! live-mom live-at 2)
                   (expect (= -3 (long @mom)))
                   (expect (= 2 (long @live-mom)))))
             (it "releases a surface's directional lock only once the hold window expired"
                 (let [mom
                       (volatile! 5)

                       at
                       (volatile! (System/currentTimeMillis))]

                   (release-wheel-momentum! mom at :live-view)
                   (expect (= 5 (long @mom)))
                   (vreset! at
                            (- (System/currentTimeMillis)
                               (* 2 (long MouseAction/WHEEL_MOMENTUM_HOLD_MILLIS))))
                   (release-wheel-momentum! mom at :live-view)
                   (expect (zero? (long @mom))))))

;; Reported in https://github.com/Blockether/vis/issues/278 (Vis session
;; ea312aff-eb1d-4942-89c7-6377b39d7ffb): scrolling up through a long transcript, the
;; gesture's sign-flipped inertia tail braked the stored direction down to zero, and the
;; next tail tick then read as a fresh DOWNWARD gesture - re-arming follow and snapping
;; the viewport back to the bottom over and over.
(defdescribe wheel-momentum-lock-test
             (it "absorbs a whole sign-flipped inertia tail without spending the lock"
                 (let [mom
                       (volatile! 0)

                       at
                       (volatile! 0)]

                   (expect (= -3 (:eff (smooth-wheel! mom at -3))))
                   (expect (= (vec (repeat 8 nil))
                              (mapv (fn [_]
                                      (:eff (smooth-wheel! mom at 1)))
                                    (range 8))))
                   (expect (= -3 (long @mom)))))
             (it "keeps an absorbed tick from extending the hold window"
                 (let [mom
                       (volatile! 0)

                       at
                       (volatile! 0)]

                   (smooth-wheel! mom at -3)
                   (let [stale (- (System/currentTimeMillis)
                                  (quot (long MouseAction/WHEEL_MOMENTUM_HOLD_MILLIS) 2))]
                     (vreset! at stale)
                     (expect (nil? (:eff (smooth-wheel! mom at 1))))
                     (expect (= stale (long @at)))
                     ;; The stored momentum stays whole: a second absorbed tick must not decay it again.
                     (expect (= -3 (long @mom))))))
             (it "accepts a new direction once the hold window expired"
                 (let [mom
                       (volatile! 0)

                       at
                       (volatile! 0)]

                   (smooth-wheel! mom at -3)
                   (vreset! at
                            (- (System/currentTimeMillis)
                               (* 2 (long MouseAction/WHEEL_MOMENTUM_HOLD_MILLIS))))
                   (expect (= 1 (:eff (smooth-wheel! mom at 1))))
                   (expect (pos? (long @mom)))))
             (it "reverses at once on opposition beyond the stored momentum"
                 (let [mom
                       (volatile! 0)

                       at
                       (volatile! 0)]

                   (smooth-wheel! mom at -3)
                   (expect (= 7 (:eff (smooth-wheel! mom at 10))))
                   (expect (= 7 (long @mom))))))

;; Reported in Vis session a64d44c2-8228-455f-926e-b3381f19a93b: wheel input
;; accelerated when it crossed into the live table, its rows had no TUI action, and
;; the live transient had no minimize/restore action.
(defdescribe live-view-pointer-actions-test
             (it "keeps a coalesced live-table gesture at terminal row granularity"
                 (with-redefs-fn {(ns-resolve 'com.blockether.vis.tui.screen 'live-band-pane)
                                  (fn [_db _my]
                                    {:view {:id "view-1"}})}
                   (fn []
                     (expect (= [:live-view-scroll "view-1" -2] (live-view-wheel-event {} 9 -2))))))
             (it "returns wheel input over a compact status line to the transcript"
                 (with-redefs-fn {(ns-resolve 'com.blockether.vis.tui.screen 'live-band-pane)
                                  (fn [_db _my]
                                    {:view {:id "view-1"} :is-minimized true})}
                   (fn []
                     (expect (nil? (live-view-wheel-event {} 9 -2))))))
             (it "routes a clicked row through the gateway View action"
                 (let [called
                       (promise)

                       db
                       {:live-views [{:view {:id "view-1" :session-id "session-1"}}]}

                       hit
                       {:kind :live-select :view-id "view-1" :node-id "jobs" :item-id "macos"}]

                   (with-redefs [vis/gateway-view-action! (fn [& args]
                                                            (deliver called args))]
                     (expect (true? (activate-live-region! db hit)))
                     (expect (= ["session-1" "view-1"
                                 {:action :select :node-id "jobs" :item-ids ["macos"]}]
                                (deref called 1000 ::timed-out)))))))

(defdescribe drag-selection-auto-scroll-test
             (it "scales auto-scroll with Lanterna's bounded coalesced drag count"
                 (expect (= 4 (coalesced-drag-scroll-amount 4 1)))
                 (expect (= 12 (coalesced-drag-scroll-amount 4 3)))
                 ;; bounded by drag-autoscroll-max-coalesce-factor (= 8)
                 (expect (= 32 (coalesced-drag-scroll-amount 4 99)))))

(defdescribe
  slash-menu-test
  (it "slash-spec->menu-command adapts a top-level slash spec"
      ;; `:id` carries the full dot-separated path so the
      ;; `run-command!` dispatcher can detect a slash entry by its
      ;; `:slash/spec` key and resubmit through the engine slash registry.
      (let [adapted (slash-spec->menu-command {:slash/name "workspace" :slash/doc "Workspace ops"})]
        (expect (= :workspace (:id adapted)))
        (expect (= "/workspace" (:slash/text adapted)))
        (expect (= "Workspace ops" (:label adapted)))))
  (it "slash-spec->menu-command adapts a nested slash spec"
      (let [adapted (slash-spec->menu-command {:slash/name "new"
                                               :slash/parent ["workspace"]
                                               :slash/doc "Create workspace"})]
        (expect (= :workspace.new (:id adapted)))
        (expect (= "/workspace new" (:slash/text adapted)))
        (expect (= "Create workspace" (:label adapted)))
        (expect (= "workspace new" (:slash/name adapted)))))
  (it "registry-slash-commands lists children but hides their group root"
      (with-redefs [vis/registered-slashes
                    (constantly
                      [{:slash/name "workspace" :slash/doc "Workspace ops"}
                       {:slash/name "apply" :slash/parent ["workspace"] :slash/doc "Apply"}
                       {:slash/name "voice"
                        :slash/doc "Voice toggle"
                        :slash/availability-fn (fn [{ch :channel/id}]
                                                 (= :tui ch))}
                       {:slash/name "help"
                        :slash/doc "CLI help"
                        :slash/availability-fn (fn [{ch :channel/id}]
                                                 (= :cli ch))}
                       {:slash/name "start" :slash/doc "Hidden alias" :slash/hidden? true}
                       {:slash/name "broken"
                        :slash/doc "Broken availability"
                        :slash/availability-fn (fn [_ctx]
                                                 (throw (ex-info "boom" {})))}])]
        ;; `workspace` is a group root (parent of `apply`); its run-fn only
        ;; reprints the child list the palette already shows, so it is
        ;; suppressed. The child `workspace.apply` and the leaf `voice` stay.
        (let [ids (mapv :id (registry-slash-commands {}))]
          (expect (= #{:workspace.apply :voice} (set ids))))))
  ;; Regression, Vis session ae259fdd-2712-4591-8f12-e1cdff30b208: the TUI
  ;; constructed a second CPython runtime just to discover Python slash commands.
  (it
    "fetches the gateway slash catalog asynchronously"
    (let [db (atom {:session {:id "session-1"}})
          worker (atom nil)
          gateway-calls (atom [])
          events (atom [])]
      (with-redefs [state/app-db db
                    vis/worker-future (fn [name task]
                                        (reset! worker [name task])
                                        ::scheduled)
                    vis/gateway-session-slashes
                    (fn [session-id channel]
                      (swap! gateway-calls conj [session-id channel])
                      [{"name" "/voice" "doc" "Voice toggle"}
                       {"name" "/python-echo" "doc" "Echo" "saveable" true}])
                    vis/gateway-session-keybindings (constantly [])
                    vis/registered-slashes
                    (constantly [{:slash/name "voice"
                                  :slash/doc "Voice toggle"
                                  :slash/ui {:kind :navigator}}])
                    state/dispatch #(swap! events conj %)]
        (expect (= ::scheduled (start-deferred-gateway-slash-load! "session-1")))
        (expect (= "tui-gateway-slash-load" (first @worker)))
        (expect (empty? @gateway-calls))
        ((second @worker))
        (let [commands (registry-slash-commands @db)]
          (expect (= [["session-1" :tui]] @gateway-calls))
          (expect (= [:voice :python-echo] (mapv :id commands)))
          (expect (= :navigator (get-in (first commands) [:slash/spec :slash/ui :kind])))
          (expect (= [false true] (mapv :slash/saveable? commands)))
          (expect (= #{"/python-echo"} (get-in @db [:slash-catalogs "session-1" :saveable])))
          (expect (= [[:bump-render-version] [:bump-render-version]] @events)))))))

(defdescribe session-slash-catalog-test
  (it "does not consult the terminal workspace for completions"
      (let [reads (atom 0)]
        (with-redefs [state/app-db (atom {:session {:id "remote"}})
                      workspace/cwd (fn [] (swap! reads inc) "/tmp")
                      vis/registered-slashes (constantly [])]
          (#'screen/menu-commands nil)
          (expect (zero? @reads)))))
  (it "does not show a late catalog from another session"
      (let [db (atom {:session {:id "A"}})
            workers (atom [])
            calls (atom [])
            reply (atom (fn [sid] [{"name" "/same" "doc" sid "saveable" (= sid "A")}]))]
        (with-redefs [state/app-db db
                      vis/worker-future (fn [_ f] (swap! workers conj f))
                      vis/gateway-session-slashes (fn [sid _] (swap! calls conj sid) (@reply sid))
                      vis/gateway-session-keybindings (constantly [])
                      vis/refresh-cached-routers! (constantly nil)
                      vis/registered-slashes (constantly [])
                      state/dispatch (constantly nil)]
          (with-redefs-fn {#'screen/last-extensions-reload (atom nil)}
            #(do
               (add-watch db ::catalog #'screen/load-slashes-on-session-change!)
               (start-deferred-gateway-slash-load! "A")
               (swap! db assoc :session {:id "B"})
               (doseq [work (reverse @workers)] (work))
               (expect (= ["B"] (mapv :doc (registry-slash-commands @db))))
               (expect (empty? (get-in @db [:slash-catalogs "B" :saveable])))
               (swap! db assoc :session {:id "A"})
               (expect (= ["A"] (mapv :doc (registry-slash-commands @db))))
               (expect (= #{"/same"} (get-in @db [:slash-catalogs "A" :saveable])))
               (expect (= 2 (count @workers)))
               (reset! reply (constantly []))
               (#'screen/refresh-slash-commands-after-reload! "B" "reload")
               ((peek @workers))
               (expect (= [] (registry-slash-commands @db)))
               (expect (= #{} (get-in @db [:slash-catalogs "A" :saveable])))
               (expect (= ["B" "A" "A"] @calls)))))))
  (it "discards a response started before extension reload"
      (let [db (atom {:session {:id "A"}})
            refresh! #'screen/refresh-gateway-slash-commands!]
        (with-redefs [state/app-db db
                      vis/registered-slashes (constantly [])
                      state/dispatch (constantly nil)
                      vis/gateway-session-slashes
                      (fn [_ _]
                        (swap! db dissoc :slash-catalogs)
                        (with-redefs [vis/gateway-session-slashes (constantly [{"name" "/new"}])]
                          (refresh! "A"))
                        [{"name" "/old"}])]
          (refresh! "A")
          (expect (= ["/new"] (mapv :slash/text (registry-slash-commands @db))))))))

;; User request: a session export has a key and a menu, and no slash command. Typed
;; slash text offers the palette commands, so `/e` showed `/export-session`.
(defdescribe export-has-no-typed-slash-test
             (it "keeps the export out of the typed slash commands"
                 (let [old-db @state/app-db]
                   (try (reset! state/app-db {:messages [{:role :user}]})
                        (with-redefs-fn {#'screen/registry-slash-commands (constantly [])}
                          #(let [ids (set (map :id ((deref #'screen/menu-commands) nil)))]
                             (expect (contains? ids :fork-session)) (expect (not
                                                                              (contains?
                                                                                ids
                                                                                :export-session)))))
                        (finally (reset! state/app-db old-db))))))

;; Verifier finding: in a session without turns the band and the palette hid the
;; export, but the key still opened the menu and wrote a file with zero turns.
(defdescribe export-needs-a-turn-test
             (it "tells the person that a session without turns has nothing to export"
                 (let [calls (atom [])]
                   (with-redefs [vis/gateway-soul (fn [sid]
                                                    {"id" sid "turn_count" 0})
                                 dlg/select-dialog! (fn [& _]
                                                      (swap! calls conj :menu)
                                                      nil)
                                 vis/notify! (fn [text & _]
                                               (swap! calls conj text)
                                               nil)]

                     ((deref #'screen/export-session!) nil "s1")
                     (expect (= ["No turns to export yet"] @calls))))))

(defdescribe export-atif-test
             (it "saves the ATIF selected in the export menu as a JSON file"
                 (let [dir
                       (.toFile (java.nio.file.Files/createTempDirectory
                                  "vis-export-atif"
                                  (make-array java.nio.file.attribute.FileAttribute 0)))

                       file
                       (io/file dir "shop-12345678.json")

                       atif
                       "{\"schema_version\":\"ATIF-v1.8\"}"]

                   (try (with-redefs-fn
                          {#'screen/with-dialog-lock (fn [f]
                                                       (f))
                           #'dlg/select-dialog! (fn [_ _ items _]
                                                  (some #(when (= :atif (:id %)) %) items))
                           #'vis/gateway-soul (constantly {"title" "Shop" "turn_count" 1})
                           #'artifact-inspector/saved-artifacts-dir (constantly dir)
                           #'vis/worker-future (fn [_ f]
                                                 (f))
                           #'vis/session-export (fn [_ fmt]
                                                  (when (= :atif fmt)
                                                    (.getBytes atif StandardCharsets/UTF_8)))
                           #'vis/notify! (constantly nil)}
                          #((deref #'screen/export-session!) nil "123456789"))
                        (expect (and (.isFile file) (= atif (slurp file))))
                        (finally (.delete file) (.delete dir))))))

;; User request: import a session file into a group or into the sessions of a project.
(defdescribe
  import-session-test
  (let [run!
        (fn [typed place]
          (let [calls (atom [])]
            (with-redefs-fn {#'screen/with-dialog-lock (fn [f]
                                                         (f))
                             #'dlg/text-input-dialog! (fn [& _]
                                                        typed)
                             #'vis/worker-future (fn [_ f]
                                                   (f))
                             #'vis/import-session! (fn [file opts]
                                                     (swap! calls conj
                                                       [:import (.getName file) opts])
                                                     (when (= "/refused" (:root opts))
                                                       (throw (ex-info "Not a snapshot." {})))
                                                     {"id" "n1" "title" "Shop"})
                             #'vis/gateway-assign-project! (fn [sid pid]
                                                             (swap! calls conj [:project sid pid]))
                             #'vis/notify! (fn [text & _]
                                             (swap! calls conj [:notice text])
                                             nil)}
              #((deref #'screen/import-session!)
                  nil
                  place
                  (fn [sid]
                    (swap! calls conj [:open sid]))))
            @calls))

        file
        (doto (java.io.File/createTempFile "vis-import" ".vissnap")
          (.deleteOnExit)
          (spit "VISSNAP"))

        path
        (.getPath file)

        name
        (.getName file)]

    (it "imports into a group with the group id only, and opens the new session"
        (expect
          (= [[:import name {:group-id "g1"}] [:notice "Shop\nIn the group Release"] [:open "n1"]]
             (run! path {:project-id "p1" :root "/code" :group {"id" "g1" "name" "Release"}}))))
    (it "imports into the sessions of a project with its root, and files the session there"
        (expect (= [[:import name {:root "/code"}] [:project "n1" "p1"]
                    [:notice "Shop\nIn the sessions of the project"] [:open "n1"]]
                   (run! (str "  '" path "' ") {:project-id "p1" :root "/code"}))))
    (it "tells the person that the typed path has no file, and sends nothing"
        (expect (= [[:notice (str "No readable file at " path ".missing")]]
                   (run! (str path ".missing") {:project-id "p1" :root "/code"}))))
    (it "shows the gateway's message when it refuses the snapshot, and opens nothing"
        (expect (= [[:import name {:root "/refused"}]
                    [:notice "Could not import the session: Not a snapshot."]]
                   (run! path {:root "/refused"}))))))

(defdescribe channel-status-error-routing-test
             (it "routes error status events to the notification lane only"
                 (let [events
                       (atom [])

                       notified
                       (atom nil)]

                   (with-redefs [state/dispatch
                                 (fn [event]
                                   (swap! events conj event))

                                 vis/notify!
                                 (fn [text & kvs]
                                   (reset! notified [text kvs]))]

                     (handle-channel-event! {:op :status/set
                                             :id :voice/piper
                                             :text "Voice response failed: synthesize-file"
                                             :level :error})
                     (expect (= [[:channel-status-clear :voice/piper]] @events))
                     (expect (= ["Voice response failed: synthesize-file"
                                 [:level :error :ttl-ms 5000]]
                                @notified)))))
             (it "clears ready status events instead of storing them forever"
                 (let [events (atom [])]
                   (with-redefs [state/dispatch (fn [event]
                                                  (swap! events conj event))]
                     (handle-channel-event! {:op :status/set
                                             :id :voice/piper
                                             :text "Voice response complete 100%"
                                             :phase :ready
                                             :level :info})
                     (expect (= [[:channel-status-clear :voice/piper]] @events))))))

(defdescribe terminal-interrupt-test
             (it "clears a non-empty draft before quitting on terminal interrupts"
                 (expect (= :clear-input
                            (terminal-interrupt-action {:input (input/paste-text (input/empty-input)
                                                                                 "draft")})))
                 (expect (= :quit (terminal-interrupt-action {:input (input/empty-input)}))))
             (it "dispatches reset-input for the first interrupt and shutdown for the next"
                 (let [old-db
                       @state/app-db

                       events
                       (atom [])]

                   (try (with-redefs [state/dispatch (fn [event]
                                                       (swap! events conj event))]
                          (reset! state/app-db {:input (input/paste-text (input/empty-input)
                                                                         "draft")})
                          (handle-terminal-interrupt!)
                          (reset! state/app-db {:input (input/empty-input)})
                          (handle-terminal-interrupt!))
                        (expect (= [[:reset-input] [:shutdown]] @events))
                        (finally (reset! state/app-db old-db))))))

;; Regression, task td-bb06cc: quitting with gateway work in flight opened an
;; abort dialog and sent cancellation requests for active and background turns.
(defdescribe detach-only-quit-test
             (it "shuts down only the local UI while active and queued work remains gateway-owned"
                 (let [old-db
                       @state/app-db

                       events
                       (atom [])]

                   (try (reset! state/app-db {:input (input/empty-input)
                                              :loading? true
                                              :pending-sends [{:text "queued"}]
                                              :tab-locals {:background {:loading? true}}})
                        (with-redefs [state/dispatch #(swap! events conj %)]
                          (expect (nil? (quit-tui!)))
                          (expect (= [[:shutdown]] @events)))
                        (finally (reset! state/app-db old-db)))))
             (it "releases every unique TUI session view without a cancellation call"
                 (let [old-db
                       @state/app-db

                       released
                       (atom [])

                       sid-a
                       (java.util.UUID/randomUUID)

                       sid-b
                       (java.util.UUID/randomUUID)]

                   (try (reset! state/app-db {:session {:id sid-a}
                                              :loading? true
                                              :tab-locals
                                              {:same {:session {:id sid-a} :loading? true}
                                               :other {:session {:id sid-b} :loading? true}}})
                        (with-redefs [vis/gateway-release-session! #(swap! released conj %)]
                          (release-workspace-sessions!))
                        (expect (= #{sid-a sid-b} (set @released)))
                        (expect (= 2 (count @released)))
                        (finally (reset! state/app-db old-db))))))

(defdescribe
  channel-main-shutdown-agents-test
  (it
    "calls (shutdown-agents) on the success path so the JVM exits without
       the ~60s agent thread-pool keep-alive that looks like 'Ctrl+C froze
       vis'. Regression: TUI used to only call (vis/shutdown!) (Telemere
       handlers); the agent pool's non-daemon threads kept the JVM alive
       long after the screen was torn down. The CLI channel path
       has always called shutdown-agents - this test pins the same
       guarantee for the TUI channel."
    (let [calls (atom [])]
      (with-redefs [screen/redirect-stdio-to-log! (fn []
                                                    (swap! calls conj :redirect))
                    vis/init! (fn []
                                (swap! calls conj :init))
                    screen/run-chat! (fn [_opts]
                                       (swap! calls conj :run))
                    screen/print-session-id-on-exit! (fn []
                                                       (swap! calls conj :print-id))
                    vis/shutdown! (fn []
                                    (swap! calls conj :vis-shutdown))
                    clojure.core/shutdown-agents (fn []
                                                   (swap! calls conj :shutdown-agents))]

        (screen/channel-main []))
      ;; Order matters: print the resume id after the TUI exits, then stop
      ;; Telemere handlers, THEN drain the agent pool - the former may flush a
      ;; final log write that rides the agent pool, and shutdown-agents will
      ;; refuse new work.
      (expect (= [:redirect :init :run :print-id :vis-shutdown :shutdown-agents] @calls)))))

(defdescribe authenticated-provider-startup-config-test
             (it "uses authenticated OAuth presets when no persisted config exists"
                 (let [providers [{:id :openai-codex :models [{:name "gpt-5.5"}]}]]
                   (with-redefs [vis/authenticated-preset-providers (constantly providers)]
                     (expect (= {:providers providers} (authenticated-provider-config))))))
             (it "falls through to onboarding when no authenticated preset is available"
                 (with-redefs [vis/authenticated-preset-providers (constantly [])]
                   (expect (nil? (authenticated-provider-config))))))

(defn- assert-first-frame-before-startup-session!
  [opts overflowing? row-delta & [check-input!]]
  ;; A toast left by an earlier case would cover the transcript row that this case selects.
  (notifications/dismiss-all!)
  (let [old-db
        @state/app-db

        terminal
        (DefaultVirtualTerminal. (TerminalSize. 80 (if overflowing? 24 30)))

        gateway-entered
        (promise)

        release-gateway
        (promise)

        sent-text
        (promise)

        input-db
        (promise)

        mouse-input-db
        (promise)

        mouse-reader
        (promise)

        selection-copied
        (promise)

        ^ReentrantLock draw-lock
        @#'screen/draw-lock

        read-input!
        @#'screen/read-chat-input!

        runner-error
        (atom nil)

        session-id
        (java.util.UUID/randomUUID)

        config
        {:providers [{:id :openai-codex :models [{:name "gpt-5.5"}]}]}

        blocking-session
        (fn [& _]
          (deliver gateway-entered true)
          @release-gateway
          {:id session-id :history []})

        gateway-bindings
        (if (:session-id opts)
          {#'vis/gateway-reconcile-running-turns! (fn []
                                                    nil)
           #'chat/resume-session blocking-session}
          {#'chat/make-session blocking-session})

        bindings
        (merge
          {#'screen/read-chat-input! (fn [screen coalescer]
                                       (let [key (read-input! screen coalescer)]
                                         ;; A render can publish hit targets while input polling waits.
                                         ;; Model that publication at the read boundary, without a sleep.
                                         (when (= \h
                                                  (some-> ^KeyStroke key
                                                          .getCharacter))
                                           (swap! state/app-db assoc ::published-during-input true))
                                         (when (instance? MouseAction key)
                                           (deliver mouse-reader (Thread/currentThread)))
                                         key))
           #'screen/begin-input-timing! (fn [_ key db]
                                          (when (= \h
                                                   (some-> ^KeyStroke key
                                                           .getCharacter))
                                            (deliver input-db db))
                                          (when (instance? MouseAction key)
                                            (deliver mouse-input-db db)))
           #'screen/copy-selection! (fn [text & _]
                                      (deliver selection-copied text))
           #'screen/copy-bubble! (fn [_]
                                   nil)
           #'screen/create-terminal! (fn [_]
                                       terminal)
           #'screen/configure-terminal-input! (fn [_ _]
                                                nil)
           #'screen/probe-terminal-cell-size! (fn []
                                                nil)
           #'screen/register-terminal-interrupt-handlers! (fn []
                                                            nil)
           #'screen/enable-terminal-state! (fn [_]
                                             nil)
           #'screen/disable-terminal-state! (fn [_]
                                              nil)
           #'screen/install-ssh-passphrase-prompt! (fn [_]
                                                     nil)
           #'screen/start-provider-limits-thread! (fn []
                                                    nil)
           #'screen/start-workspace-refresh-thread! (fn []
                                                      nil)
           #'screen/start-projects-refresh! (constantly nil)
           #'screen/ensure-launch-project-id! (fn []
                                                nil)
           #'screen/latest-project-session-id (fn []
                                                nil)
           #'screen/session-workspace (fn [_]
                                        {"root" "/tmp"})
           #'screen/subscribe-session-live! (fn [& _]
                                              (fn []
                                                nil))
           #'screen/persist-tabs! (fn []
                                    nil)
           #'screen/release-workspace-sessions! (fn []
                                                  nil)
           #'screen/start-deferred-gateway-slash-load! (fn [_]
                                                         nil)
           #'chat/turn! (fn [_ text _]
                          (deliver sent-text text)
                          {"content" []})
           #'timg/images-protocol (fn []
                                    nil)
           #'vis/load-config (fn [& _]
                               config)
           #'vis/load-config-raw (fn []
                                   {})
           #'vis/reload-config! (fn []
                                  nil)
           #'vis/toggle-add-listener! (fn [_]
                                        (fn []
                                          nil))
           #'vis/watch-notifications! (fn [_ _]
                                        nil)
           #'vis/unwatch-notifications! (fn [_]
                                          nil)
           #'vis/add-channel-event-listener! (fn [_ _ _]
                                               nil)
           #'vis/remove-channel-event-listener! (fn [_ _]
                                                  nil)
           #'vis/gateway-release-session! (fn [_]
                                            nil)}
          gateway-bindings)

        runner
        (future (try (with-redefs-fn bindings #(screen/run-chat! opts))
                     (catch Throwable t (reset! runner-error t))))]

    (try
      ;; A real render publishes layout; the old blocking bootstrap could only
      ;; paint its isolated splash while the gateway call was stuck.
      (expect (true? (await-pred #(some? (:layout @state/app-db)) 5000)))
      (expect (= 1 (count (:tabs @state/app-db))))
      (expect (= true (deref gateway-entered 5000 ::timeout)))
      ;; A mouse event can arrive after terminal refresh but before layout publication.
      ;; Hold the same lock as the painter; ordinary typing must remain independent.
      (.lock draw-lock)
      (try (.addInput terminal (term/keystroke \h))
           (expect (true? (await-pred #(= ["h"] (get-in @state/app-db [:input :lines])) 2000)))
           (expect (true? (::published-during-input (deref input-db 2000 {})))
                   "Input handlers must use state published during the input read")
           (.addInput terminal (MouseAction. MouseActionType/MOVE 0 (TerminalPosition. 2 27)))
           (let [^Thread reader (deref mouse-reader 2000 nil)]
             (expect (some? reader) "Polling must not hold the drawing lock")
             (expect (true? (await-pred #(or (realized? mouse-input-db)
                                             (.hasQueuedThread draw-lock reader))
                                        2000)))
             (expect (not (realized? mouse-input-db))
                     "Mouse geometry must wait for the painter to publish its layout")
             (swap! state/app-db assoc ::published-before-mouse true))
           (finally (.unlock draw-lock)))
      (expect (true? (::published-before-mouse (deref mouse-input-db 2000 {}))))
      ;; A horizontal selection at a viewport edge must not start vertical scrolling.
      (swap! state/app-db assoc :messages
             (vec (repeat (if overflowing? 3 1) {:role :user :text "Copy: visible text"})))
      (state/dispatch [:bump-render-version])
      (expect (true? (await-pred
                       #(let [{:keys [total-h inner-h transcript-selectable-ranges]}
                              (:layout @state/app-db)] (and
                                                         (seq transcript-selectable-ranges)
                                                         ((if overflowing? > <) total-h inner-h)))
                       2000))
              (pr-str (select-keys (:layout @state/app-db)
                                   [:total-h :inner-h :eff-scroll :viewport-top])))
      (let [{:keys [total-h inner-h transcript-selectable-ranges]}
            (:layout @state/app-db)

            {:keys [row col]}
            (first transcript-selectable-ranges)]

        (expect ((if overflowing? > <) total-h inner-h))
        (doseq [[action x dy] [[MouseActionType/CLICK_DOWN col 0]
                               [MouseActionType/DRAG (+ col 3) row-delta]
                               [MouseActionType/CLICK_RELEASE (+ col 3) row-delta]]]
          (.addInput terminal
                     (MouseAction. action 1 (TerminalPosition. (int x) (int (+ row dy)))))))
      (let [copied (deref selection-copied 2000 ::timeout)]
        (expect (= (if (zero? row-delta) :follow :at) (get-in @state/app-db [:scroll :mode]))
                "Only a vertical drag may auto-scroll the transcript")
        (if (zero? row-delta)
          (expect (= "Copy" copied))
          (expect (and (string? copied) (not (str/blank? copied)) (not= "Copy" copied)))))
      (when check-input! (check-input! terminal))
      ;; Enter before the session exists is durable intent: it leaves the editor,
      ;; appears in the local queue, and cannot reach the model yet.
      (.addInput terminal (KeyStroke. KeyType/Enter))
      (expect (true? (await-pred #(= ["h"] (mapv :text (:pending-sends @state/app-db))) 2000)))
      (expect (= ::timeout (deref sent-text 100 ::timeout)))
      (deliver release-gateway true)
      (expect (true? (await-pred #(= session-id (get-in @state/app-db [:session :id])) 2000)))
      (expect (= "h" (deref sent-text 2000 ::timeout)))
      (finally (deliver release-gateway true)
               (await-pred #(= session-id (get-in @state/app-db [:session :id])) 2000)
               (state/dispatch [:shutdown])
               (.addInput terminal (term/keystroke \x))
               (deref runner 3000 nil)
               (reset! state/app-db old-db)))
    (expect (nil? @runner-error))))

(defdescribe startup-first-frame-test
             (it "paints the editor and queues input before a new gateway session is ready"
                 (assert-first-frame-before-startup-session! {} false 0))
             (it "paints before resolving an explicit --session-id through the gateway"
                 (assert-first-frame-before-startup-session! {:session-id "abcd1234"} false 0))
             (it "keeps horizontal drag-copy stable near an overflowing transcript edge"
                 (assert-first-frame-before-startup-session! {} true 0))
             (it "keeps vertical drag auto-scroll working for an overflowing transcript"
                 (assert-first-frame-before-startup-session! {} true -1)))

(defdescribe
  result-activity-disclosure-click-test
  (it
    "keeps Result clicks independent of Activity across redraws and rapid clicks"
    (let [db {:session {:id "click-session"}
              :messages
              [{:id "click-context" :role :user :text (str/join " " (repeat 200 "context"))}
               {:id "click-answer"
                :role :assistant
                :text "Done."
                :traces [{:forms [{:code "inspect_files()"
                                   :stdout "RESULT_BODY"
                                   :success? true
                                   :activity {:state "succeeded"
                                              :counts {:succeeded 1}
                                              :rows [{:id "search-1"
                                                      :operation "grep"
                                                      :summary "ACTIVITY_BODY"
                                                      :state "succeeded"
                                                      :presentation
                                                      {:headline "Searched"
                                                       :summary "7 hits · 1 file"
                                                       :content [{:type "text"
                                                                  :text
                                                                  "SEARCH_EVIDENCE_BODY"}]}}]}}]}]}]
              :scroll scroll/follow
              ;; Result and Activity live inside the open step digest.
              :detail-expansions {["click-session" "iteration:i1:digest"] true}
              :loading? false
              :progress nil}]
      (virtual/invalidate-heights!)
      (render/invalidate-cache!)
      (assert-first-frame-before-startup-session!
        {}
        false
        0
        (fn [^DefaultVirtualTerminal terminal]
          (let [saved @state/app-db
                read-input! @#'screen/read-chat-input!
                release-pending? (atom false)
                release-count (atom 0)
                before-release! (atom nil)
                region (fn [suffix]
                         (first (filter #(and (= :toggle-details (:kind %))
                                              (str/ends-with? (str (:node-id %)) suffix))
                                        (.current interactions/hit-map))))
                click!
                (fn [label suffix & [actions]]
                  (let [hit (region suffix)
                        {:keys [row col]} (:bounds hit)
                        node-key [(:session-id hit) (:node-id hit)]
                        expanded? (:collapsed? hit)
                        before (:detail-expansions @state/app-db)
                        released @release-count]

                    (expect (some? hit))
                    (expect (str/includes? (nth (term/grid terminal) row) label))
                    (doseq [action (or actions
                                       [MouseActionType/CLICK_DOWN MouseActionType/CLICK_RELEASE])]
                      (.addInput
                        terminal
                        (MouseAction. action 1 (TerminalPosition. (int (+ col 2)) (int row)))))
                    (expect (true? (await-pred #(< released @release-count) 2000))
                            (pr-str {:label label
                                     :pending? @release-pending?
                                     :released @release-count
                                     :folds (:detail-expansions @state/app-db)}))
                    (expect (= (assoc before node-key expanded?) (:detail-expansions @state/app-db))
                            (pr-str {:target node-key :folds (:detail-expansions @state/app-db)}))
                    (expect (true? (await-pred #(= (not expanded?) (:collapsed? (region suffix)))
                                               2000)))))]

            (with-redefs-fn {#'screen/read-chat-input!
                             (fn [screen coalescer]
                               ;; The next poll begins only after the previous input was handled.
                               (when (compare-and-set! release-pending? true false)
                                 (swap! release-count inc))
                               (let [key (read-input! screen coalescer)]
                                 (when (and (instance? MouseAction key)
                                            (= MouseActionType/CLICK_RELEASE
                                               (.getActionType ^MouseAction key)))
                                   (when-let [reflow! @before-release!]
                                     (reset! before-release! nil)
                                     (reflow!))
                                   (reset! release-pending? true))
                                 key))}
              (fn []
                (try
                  (.setTerminalSize terminal (TerminalSize. 80 30))
                  (swap! state/app-db merge db)
                  (state/dispatch [:bump-render-version])
                  (expect (true? (await-pred #(true? (:collapsed? (region ":code"))) 2000)))
                  (click! "ACTIVITY" ":#band")
                  (expect (true? (:collapsed? (region ":search-1"))))
                  (expect (not (some #(str/includes? % "SEARCH_EVIDENCE_BODY")
                                     (term/grid terminal))))
                  (click! "Searched" ":search-1")
                  (expect (some #(str/includes? % "SEARCH_EVIDENCE_BODY") (term/grid terminal)))
                  (click! "ACTIVITY" ":#band")
                  (click! "ACTIVITY" ":#band")
                  (expect (false? (:collapsed? (region ":search-1"))))
                  (expect (some #(str/includes? % "SEARCH_EVIDENCE_BODY") (term/grid terminal)))
                  (click! "Searched" ":search-1")
                  (click! "ACTIVITY" ":#band")
                  (click! "CODE" ":code")
                  (dotimes [_ 2]
                    (click! "RESULT" ":result"))
                  ;; Release-only terminals still toggle once; a drag starting on a
                  ;; disclosure must remain selection rather than another toggle.
                  (dotimes [_ 2]
                    (click! "RESULT" ":result" [MouseActionType/CLICK_RELEASE]))
                  (let [before (:detail-expansions @state/app-db)
                        released @release-count
                        {:keys [row col]} (:bounds (region ":result"))]

                    (doseq [[action dx] [[MouseActionType/CLICK_DOWN 2] [MouseActionType/DRAG 12]
                                         [MouseActionType/CLICK_RELEASE 12]]]
                      (.addInput
                        terminal
                        (MouseAction. action 1 (TerminalPosition. (int (+ col dx)) (int row)))))
                    (expect (true? (await-pred #(< released @release-count) 2000)))
                    (expect (= before (:detail-expansions @state/app-db))))
                  (swap! state/app-db assoc :scroll scroll/follow)
                  (state/dispatch [:bump-render-version])
                  (expect (true? (await-pred #(= 17 (get-in (region ":#band") [:bounds :row]))
                                             2000)))
                  (let [result-row (get-in (region ":result") [:bounds :row])]
                    ;; A resize can put Activity under a held Result click.
                    (reset! before-release! (fn []
                                              (.setTerminalSize terminal (TerminalSize. 80 28))
                                              (state/dispatch [:bump-render-version])
                                              (expect (true? (await-pred #(= result-row
                                                                             (get-in
                                                                               (region ":#band")
                                                                               [:bounds :row]))
                                                                         2000)))))
                    (click! "RESULT" ":result"))
                  (finally (.setTerminalSize terminal (TerminalSize. 80 30))
                           (reset! state/app-db saved)
                           (state/dispatch [:bump-render-version])))))))))))

(defdescribe startup-resume-test
             (it "--session-id reconciles orphaned running turns before rebuilding history"
                 ;; The sweep now goes through the gateway (`gateway-reconcile-running-turns!`)
                 ;; rather than poking the DB directly — but it must STILL run before the
                 ;; resume so the rebuilt history carries no stale :running turns.
                 (let [calls
                       (atom [])

                       resumed
                       {:id "c1" :history [{:role :assistant :text "interrupted"}]}]

                   (with-redefs [vis/gateway-reconcile-running-turns!
                                 (fn []
                                   (swap! calls conj :reconcile)
                                   1)

                                 chat/resume-session
                                 (fn [cid]
                                   (swap! calls conj [:resume cid])
                                   (expect (= "c1" cid))
                                   resumed)]

                     (expect (= resumed (pre-resolve-session-id! {:session-id "c1"})))
                     (expect (= [:reconcile [:resume "c1"]] @calls)))))
             (it "keeps a missing explicit session as a friendly user error after the first frame"
                 (with-redefs [vis/gateway-reconcile-running-turns!
                               (constantly nil)

                               chat/resume-session
                               (constantly nil)

                               vis/gateway-list-sessions
                               (constantly [])]

                   (let [error (try (pre-resolve-session-id! {:session-id "missing"})
                                    nil
                                    (catch clojure.lang.ExceptionInfo e e))]
                     (expect (true? (:vis/user-error (ex-data error))))
                     (expect (str/includes? (ex-message error) "Session not found: missing"))))))

(defdescribe
  session-switcher-data-test
  (it "reads the gateway's folded summary and never asks a session for its turns"
      ;; The picker holds a WINDOW of rows the gateway already summarized; a per-session
      ;; read here was one HTTP round trip per row and froze the switcher.
      (with-redefs [vis/gateway-list-turns
                    (fn [_]
                      (throw (ex-info "the picker must not read sessions one by one" {})))]
        (let [old-summary (session-summary {"id" "old"
                                            "turn_count" 1
                                            "created_at" #inst "2024-01-01T00:00:00.000-00:00"
                                            "modified_at" #inst "2024-01-04T00:00:00.000-00:00"})
              new-summary (session-summary {"id" "new"
                                            "turn_count" 2
                                            "created_at" #inst "2024-01-03T00:00:00.000-00:00"
                                            "modified_at" #inst "2024-01-08T00:00:00.000-00:00"})]

          (expect (= 1 (get old-summary "turn_count")))
          (expect (= 2 (get new-summary "turn_count")))
          (expect (= #inst "2024-01-08T00:00:00.000-00:00" (get new-summary "modified_at")))
          (expect (= ["new" "old"]
                     (mapv #(get % "id") (latest-modified-first [old-summary new-summary]))))))))

(defdescribe
  session-picker-loading-test
  ;; Regression #206: C-x s fetched a page before opening the dialog.
  (it
    "opens before any gateway request and supplies bounded page callbacks"
    (doseq [store-size [1 50 1000]]
      (let [requests (atom [])
            options (atom nil)
            db {:session {:id "0"}}]

        (with-redefs-fn {#'screen/with-dialog-lock (fn [f]
                                                     (f))
                         #'dlg/navigator-dialog! (fn [_ opts]
                                                   (expect (empty? @requests))
                                                   (reset! options opts)
                                                   {:action :new})
                         #'vis/gateway-search-sessions
                         (fn [query opts]
                           (swap! requests conj [query opts])
                           {:sessions (mapv (fn [i]
                                              {"id" (str i)
                                               "title" (str "Session " i)
                                               "turn_count" 1
                                               "workspace" {"root" "/workspace/project"}})
                                            (range (min store-size (or (:limit opts) 1))))
                            :next-cursor (when (> store-size 50) "next")})}
          (fn []
            (expect (= {:action :new} (#'screen/show-session-picker! nil "0" db)))
            (expect (= "0" (:active-session-id @options)))
            (expect (= db (:db @options)))
            (let [page ((:load-initial @options))]
              (expect (= (min 50 store-size) (count (:sessions page))))
              (expect (= "/workspace/project" (:work-dir (first (:sessions page)))))
              (expect (= (when (> store-size 50) "next") (:next-cursor page))))
            ((:load-more @options) "next" {:project-id "p1" :group-ids #{"g1" "g2"}})
            ;; Both windows use the gateway's recency cursor, without group shelves.
            (expect (= [["" {:limit 50}]
                        ["" {:limit 50 :after "next" :project-id "p1" :group-ids #{"g1" "g2"}}]]
                       @requests)))))))
  ;; Regression, user report (paraphrased: the search should start on the session I am in).
  ;; The current row must join the window without being pinned ahead of newer rows.
  ;; Fetching its soul also retains an empty current session the list would hide.
  (it "opens on the session in use when newer sessions pushed it out of the first page"
      (let [requests
            (atom [])

            options
            (atom nil)]

        (with-redefs-fn {#'screen/with-dialog-lock (fn [f]
                                                     (f))
                         #'dlg/navigator-dialog! (fn [_ opts]
                                                   (reset! options opts)
                                                   {:action :new})
                         #'vis/gateway-search-sessions
                         (fn [query opts]
                           (swap! requests conj [query opts])
                           {:sessions (mapv (fn [i]
                                              {"id" (str i) "title" (str "Session " i)})
                                            (range 50))
                            :next-cursor "next"})
                         #'vis/gateway-soul (fn [id]
                                              (swap! requests conj [:soul id])
                                              {"id" id "title" "In use"})}
          (fn []
            (#'screen/show-session-picker! nil "in-use" {})
            (let [page ((:load-initial @options))]
              (expect (= "in-use" (get (last (:sessions page)) "id")))
              (expect (= 51 (count (:sessions page))))
              (expect (= "next" (:next-cursor page))))
            (expect (= [["" {:limit 50}] [:soul "in-use"]] @requests))))))
  ;; C-x s painted "Loading sessions…" on every open: the next open paints the last read.
  (it
    "opens on the head page and catalog of the last read without a gateway request"
    (let [requests
          (atom [])

          options
          (atom nil)]

      (reset! @#'screen/picker-cache* {})
      (with-redefs-fn {#'screen/with-dialog-lock (fn [f]
                                                   (f))
                       #'dlg/navigator-dialog! (fn [_ opts]
                                                 (reset! options opts)
                                                 {:action :new})
                       #'vis/gateway-search-sessions (fn [query opts]
                                                       (swap! requests conj [query opts])
                                                       {:sessions [{"id" "a" "title" "Kept"}]
                                                        :next-cursor "next"})
                        #'vis/gateway-project-search-catalog (fn []
                                                                (swap! requests conj :projects)
                                                                {:projects [{"id" "p1" "name" "Project"}]})
                       #'vis/gateway-list-session-groups (fn [_]
                                                           (swap! requests conj :groups)
                                                           [{"id" "g1" "name" "Group"}])}
        (fn []
          (#'screen/show-session-picker! nil "a" {})
          (expect (empty? (:sessions @options)))
          ((:load-initial @options))
          ((:load-catalog @options))
          (reset! requests [])
          (#'screen/show-session-picker! nil "a" {})
          (expect (empty? @requests))
          (expect (= ["a"] (mapv #(get % "id") (:sessions @options))))
          (expect (= "next" (:next-cursor @options)))
          (expect (= ["p1"] (mapv #(get % "id") (:projects @options))))
          (expect (= ["g1"] (keys (:groups @options))))))))
  (it "reads the head page again after a picker action and forgets it when that read fails"
      (let [fail? (atom false)]
        (reset! @#'screen/picker-cache* {:page {:sessions [{"id" "deleted"}]}
                                         :catalog {:projects []}})
        (with-redefs-fn {#'vis/gateway-search-sessions
                         (fn [_ _]
                           (when @fail? (throw (ex-info "Gateway unavailable" {})))
                           {:sessions [{"id" "a"}] :next-cursor nil})}
          (fn []
            (#'screen/refresh-picker-after-change! "a")
            (expect (= ["a"]
                       (mapv #(get % "id") (get-in @@#'screen/picker-cache* [:page :sessions]))))
            (reset! fail? true)
            (#'screen/refresh-picker-after-change! "a")
            (expect (= {:catalog {:projects []}} @@#'screen/picker-cache*))))))
  (it "warms the kept rows off the UI thread, one read at a time"
      (let [release
            (promise)

            reads
            (atom 0)]

        (reset! @#'screen/picker-cache* {})
        (with-redefs-fn {#'vis/gateway-search-sessions (fn [_ _]
                                                         (swap! reads inc)
                                                         @release
                                                         {:sessions [{"id" "a"}] :next-cursor nil})
                         #'vis/gateway-project-search-catalog (constantly {:projects []})}
          (fn []
            (expect (true? (#'screen/warm-picker-cache! "a")))
            (expect (false? (#'screen/warm-picker-cache! "a")))
            (deliver release true)
            (loop [attempt 0]
              (when (and @@#'screen/picker-warming* (< attempt 100))
                (Thread/sleep 10)
                (recur (inc attempt))))
            (expect (= ["a"]
                       (mapv #(get % "id") (get-in @@#'screen/picker-cache* [:page :sessions]))))
            (expect (= {:projects [] :groups {}} (:catalog @@#'screen/picker-cache*)))
            (expect (= 1 @reads))))))
  (it
    "warms the kept rows on the first tick and on a session change, not on fleet deltas"
    (let [sink
          (atom nil)

          warms
          (atom [])

          db
          (atom {:session {:id "a"}})

          wait-for
          (fn [expected]
            (loop [attempt 0]
              (when (and (not= expected @warms) (< attempt 60))
                (Thread/sleep 50)
                (recur (inc attempt))))
            @warms)]

      (with-redefs-fn {#'state/app-db db
                       #'vis/gateway-fleet-subscribe! (fn [f]
                                                        (reset! sink f)
                                                        (fn []
                                                          nil))
                       #'screen/refresh-projects! (fn [_]
                                                    nil)
                       #'screen/warm-picker-cache! (fn [id]
                                                     (swap! warms conj id)
                                                     true)}
        (fn []
          (let [stop (#'screen/start-projects-refresh!)]
            (try (expect (= ["a"] (wait-for ["a"])))
                 (swap! db assoc-in [:session :id] "b")
                 (expect (= ["a" "b"] (wait-for ["a" "b"])))
                 ;; A fleet delta patches the kept rows; the picker open reads them again.
                 (@sink {"type" "session.title_updated" "session_id" "a" "title" "New"})
                 (Thread/sleep 1300)
                 (expect (= ["a" "b"] @warms))
                 (finally (swap! db assoc :shutdown? true) (stop))))))))
  ;; REGRESSION: the stop function interrupted only the 1s sleep, and the loop ran on.
  ;; On macOS CI it then sent a picker read into the stubs of a later test.
  (it "stops the loop when its stop function runs"
      (let [warms
            (atom [])

            db
            (atom {:session {:id "a"}})]

        (with-redefs-fn {#'state/app-db db
                         #'vis/gateway-fleet-subscribe! (fn [_]
                                                          (fn []
                                                            nil))
                         #'screen/refresh-projects! (fn [_]
                                                      nil)
                         #'screen/warm-picker-cache! (fn [id]
                                                       (swap! warms conj id)
                                                       true)}
          (fn []
            (let [stop (#'screen/start-projects-refresh!)]
              (loop [attempt 0]
                (when (and (empty? @warms) (< attempt 60)) (Thread/sleep 50) (recur (inc attempt))))
              (expect (= ["a"] @warms))
              (stop)
              (swap! db assoc-in [:session :id] "b")
              (Thread/sleep 1500)
              (expect (= ["a"] @warms)))))))
  ;; A search answers its hits WITH their rows, so a hit the picker's window does not
  ;; hold yet is painted without a second read.
  (it
    "answers a search with the hits and their rows in one gateway read"
    (let [calls
          (atom [])

          options
          (atom nil)]

      (with-redefs-fn
        {#'screen/with-dialog-lock (fn [f]
                                     (f))
         #'dlg/navigator-dialog! (fn [_ opts]
                                   (reset! options opts)
                                   {:action :new})
         #'vis/gateway-search-sessions
         (fn [q opts]
           (swap! calls conj [:search q opts])
           {:sessions
            [{"id" "far" "title" "Far away" "turn_count" 1 "workspace" {"root" "/workspace/far"}}]
            :matches [{:id "far" :rank 1 :in-request? true :request-snippet "…needle…" :hits []}]})}
        (fn []
          (#'screen/show-session-picker! nil "active" {})
          (expect (nil? (:fetch-sessions @options)))
          (let [answer
                ((:search-sessions @options) "needle" {:project-id "p1" :group-ids #{"g1" "g2"}})]
            (expect (= [[:search "needle"
                         {:limit 60 :archived :include :project-id "p1" :group-ids #{"g1" "g2"}}]]
                       @calls))
            (expect (= ["far"] (mapv #(get % "id") (:sessions answer))))
            (expect (= "/workspace/far" (:work-dir (first (:sessions answer)))))
            (expect
              (= {:rank 1 :kind :request :request-snippet "…needle…" :reply-snippet nil :hits []}
                 (get (:matches answer) "far"))))))))
  (it "loads archived and empty groups with the projects, without extra reads"
      (let [project {"id" "p1" "name" "Workbench"}
            group {"id" "g1" "name" "Planning" "project_id" "p1" "archived_at" "today"}
            reads (atom [])]
        (with-redefs-fn {#'vis/send-json!
                         (fn [_ path]
                           (swap! reads conj path)
                           (cond
                             (= path "/v1/projects?archived=include&include=groups")
                             {"projects" [project] "session_groups" [group]}
                             (str/starts-with? path "/v1/projects?") {"projects" [project]}
                             :else {"groups" []}))}
          (fn []
            (expect (= {:projects [project] :groups {"g1" group}}
                       (#'screen/fleet-search-catalog)))
            (expect (= ["/v1/projects?archived=include&include=groups"] @reads))))))
  ;; The gateway requires a project for a legacy group read.
  (it "reads groups by project when an older gateway only returns projects"
      (let [reads (atom [])]
        (with-redefs [vis/gateway-project-search-catalog
                      (constantly {:projects [{"id" "p1" "name" "Workbench"}]})
                      vis/gateway-list-session-groups
                      (fn [opts]
                        (swap! reads conj opts)
                        (if (:project-id opts)
                          [{"id" "g1" "name" "Planning" "project_id" "p1"}]
                          (throw (ex-info "project or root is required" {:http-status 400}))))]

          (expect (= {:projects [{"id" "p1" "name" "Workbench"}]
                      :groups {"g1" {"id" "g1" "name" "Planning" "project_id" "p1"}}}
                     (#'screen/fleet-search-catalog)))
          (expect (= [{:project-id "p1" :archived :include}] @reads)))))
  (it "does not turn a gateway failure into a successful empty page"
      (with-redefs [vis/gateway-search-sessions (fn [_ _]
                                                  (throw (ex-info "Unavailable" {})))]
        (expect (= "Unavailable"
                   (try (#'screen/tui-session-page {:limit 50})
                        (catch clojure.lang.ExceptionInfo e (ex-message e))))))))

(defdescribe
  submit-input-test
  (it "dispatches one send that clears the editor after it reads the pastes"
      (let [events
            (atom [])

            payload
            "therapy line 1
therapy line 2"

            token
            (input/format-paste-placeholder {:id 1 :content payload})

            input-state
            (input/paste-text (input/empty-input) (str "context " token))]

        (with-redefs [state/dispatch (fn [event]
                                       (swap! events conj event))]
          (submit-input! {:session {:id "c1"} :loading? false :active-tab-id :tab-a} input-state)
          ;; The submitting tab is pinned into the event so a tab
          ;; switch between Enter and the reduce cannot reroute it.
          (expect (= [[:send-message (str "context " token) :tab-a {:reset-input? true}]]
                     @events)))))
  (it "queues Enter on the startup tab before a gateway session exists"
      (let [events
            (atom [])

            input-state
            (input/paste-text (input/empty-input) "queued before ready")]

        (with-redefs [state/dispatch (fn [event]
                                       (swap! events conj event))]
          (submit-input! {:session nil
                          :loading? true
                          :active-tab-id :tab-1
                          :tabs [{:id :tab-1 :build-id "startup"}]}
                         input-state)
          (expect (= [[:enqueue-message "queued before ready" :tab-1 {:reset-input? true}]]
                     @events))))))

;; User request: a subagent session takes no input in the TUI and the Companion. Its leader
;; gives it work.
(defdescribe
  subagent-session-prompt-test
  (let [child {:session {:id "child" :agent {:role "subagent" :parent-id "lead" :leader-id "lead"}}
               :active-tab-id :tab-1
               :tabs [{:id :tab-1 :session-id "child" :active? true}]
               :input (input/empty-input)
               :attachments [{:id "a"}]
               :loading? false}]
    (it "gives the prompt and its attachment rail no rows"
        (let [geometry (#'screen/composer-geometry child 80 30)]
          (expect (= [0 0 0 0] (mapv geometry [:text-rows :input-box-h :rail-h :composer-h])))
          (expect (= 27 (:messages-bottom geometry)))))
    (it "keeps typing out of the draft"
        (let [handler (:fn (get @@#'state/event-registry :update-input))]
          (expect (= (input/empty-input)
                     (:input (handler child
                                      [:update-input
                                       (input/paste-text (input/empty-input) "hi")]))))))
    (it "sends nothing on Enter"
        (let [events (atom [])]
          (with-redefs [state/dispatch (fn [event]
                                         (swap! events conj event))]
            (submit-input! child (input/paste-text (input/empty-input) "hi")))
          (expect (= [] @events))))))

(defdescribe
  selectable-ranges-test
  (it
    "clips transcript selection to message content rows only"
    (expect
      (= [{:row 4 :col 2 :width 11 :line-id 0} {:row 5 :col 2 :width 11 :line-id 0}]
         (bubble-selectable-ranges
           {:visible
            [{:top -1 :height 4 :projected {:role :assistant :prewrapped-lines ["first" "second"]}}
             {:top 4 :height 3 :projected {:role :assistant :prewrapped-lines ["below viewport"]}}]}
           4
           5
           20))))
  (it "keeps assistant code selection one column inside and answers aligned with Vis"
      (expect (= [{:row 5 :col 3 :width 11 :line-id 0} {:row 6 :col 2 :width 11 :line-id 1}]
                 (bubble-selectable-ranges
                   {:visible [{:top 0
                               :height 3
                               :projected {:role :assistant
                                           :prewrapped-lines [(str m/MARKER_CODE "(+ 1 2)")
                                                              (str m/MARKER_ANSWER_TXT "done")]}}]}
                   4
                   6
                   20))))
  (it "does not mark role banners, padding, provider footers, or gap rows as selectable"
      (expect (= [{:row 6 :col 4 :width 11 :line-id 0}]
                 (bubble-selectable-ranges
                   {:visible [{:top 0 :height 5 :projected {:role :user :text "siema"}}]}
                   4
                   6
                   20))))
  ;; Regression (session 6b6f8d70): each scroll frame cleaned every viewport row of a
  ;; large Activity bubble again with several regular expressions.
  (it
    "cleans each row of a large bubble once while it scrolls"
    (let [layout
          {:visible [{:top -1000
                      :height 2002
                      :projected {:role :assistant
                                  :prewrapped-lines (mapv #(str "row " %) (range 2000))}}]}

          cleans
          (atom 0)

          real-clean
          selection/clean-copied-text

          ranges
          (fn []
            (with-redefs [selection/clean-copied-text (fn [s]
                                                        (swap! cleans inc)
                                                        (real-clean s))]
              (bubble-selectable-ranges layout 4 6 20)))

          first-frame
          (ranges)

          first-cleans
          @cleans

          next-frame
          (ranges)]

      (expect (= (range 4 10) (map :row first-frame)))
      (expect (= 6 first-cleans))
      (expect (= first-frame next-frame))
      (expect (= first-cleans @cleans) (str (- @cleans first-cleans) " rows cleaned again"))))
  (it "sorts sessions by real turns, latest modified time, then turn count by default"
      (let [old-with-turns
            {"id" :old
             "turn_count" 1
             "modified_at" #inst "2024-01-02T00:00:00.000-00:00"
             "created_at" #inst "2024-01-01T00:00:00.000-00:00"}

            latest-empty
            {"id" :empty
             "turn_count" 0
             "modified_at" #inst "2024-01-10T00:00:00.000-00:00"
             "created_at" #inst "2024-01-10T00:00:00.000-00:00"}

            latest-with-turns
            {"id" :latest
             "turn_count" 2
             "modified_at" #inst "2024-01-03T00:00:00.000-00:00"
             "created_at" #inst "2024-01-01T00:00:00.000-00:00"}

            same-latest-more-turns
            {"id" :more-turns
             "turn_count" 5
             "modified_at" #inst "2024-01-03T00:00:00.000-00:00"
             "created_at" #inst "2024-01-01T00:00:00.000-00:00"}]

        (expect (= [Long/MIN_VALUE 1 1704240000000 2] (session-sort-key latest-with-turns)))
        (expect (= [:more-turns :latest :old :empty]
                   (mapv #(get % "id")
                         (latest-modified-first [old-with-turns latest-empty latest-with-turns
                                                 same-latest-more-turns]))))))
  ;; The star is the one piece of ordering a human typed in themselves, and this
  ;; picker ignored it: a session pinned on top in the app sank here among cold rows.
  (it "pins starred sessions above everything else, oldest star first"
      (let [starred-late
            {"id" :starred-late
             "turn_count" 9
             "favorite_rank" 7
             "modified_at" #inst "2024-01-02T00:00:00.000-00:00"
             "created_at" #inst "2024-01-01T00:00:00.000-00:00"}

            starred-early
            {"id" :starred-early
             "turn_count" 0
             "favorite_rank" 2
             "modified_at" #inst "2024-01-01T00:00:00.000-00:00"
             "created_at" #inst "2024-01-01T00:00:00.000-00:00"}

            newest-plain
            {"id" :plain
             "turn_count" 4
             "modified_at" #inst "2024-06-01T00:00:00.000-00:00"
             "created_at" #inst "2024-06-01T00:00:00.000-00:00"}]

        (expect (= -2 (first (session-sort-key starred-early))))
        (expect (= Long/MIN_VALUE (first (session-sort-key newest-plain))))
        (expect (= [:starred-early :starred-late :plain]
                   (mapv #(get % "id")
                         (latest-modified-first [newest-plain starred-late starred-early]))))))
  (it
    "copies transcript content without role labels, answer separators, or model metadata"
    (let [ranges
          (bubble-selectable-ranges {:visible [{:top 0
                                                :height 6
                                                :projected
                                                {:role :assistant
                                                 :prewrapped-lines
                                                 ["(done (v/p \"hi\"))" (str m/MARKER_ANSWER_SEP "")
                                                  (str m/MARKER_ANSWER_TXT "hi there")]}}]}
                                    0
                                    6
                                    40)

          rows
          ["  Vis                                   " "  (done (v/p \"hi\"))          "
           "────────────────────────────────────────" "  hi there                              "
           "                    zai/glm / 1 iter    " "                                        "]]

      (expect (= "(done (v/p \"hi\"))\nhi there"
                 (selection/selected-text rows
                                          {:anchor (selection/point 0 0)
                                           :focus (selection/point 39 5)}
                                          ranges)))))
  (it "copies transcript selection from document rows after auto-scroll"
      (let [message
            {:role :assistant :prewrapped-lines ["line zero" "line one" "line two" "line three"]}

            layout
            {:total-h 6 :heights [6] :offsets [0 6]}

            sel
            {:anchor (selection/point 0 1) :focus (selection/point 39 4)}]

        (expect (= "line zero\nline one\nline two\nline three"
                   (selected-transcript-text [message] layout 40 {} {} sel)))))
  (it "strips the baked output indent from result rows and keeps highlight/copy columns aligned"
      ;; Regression: `render/->result` bakes `tool-output-indent` into MARKER_RESULT
      ;; op-card body rows. `selection-output-indent-markers` must list that marker so
      ;; the copy path drops the inset from the text AND shifts the selectable column
      ;; by the indent width — otherwise result-row copy keeps stray leading spaces and
      ;; the highlighted cells drift 2 columns left of the text the user sees.
      (let [result-line
            (str m/MARKER_RESULT "  the result body text")

            plain-line
            (str m/MARKER_RESULT "no-indent result")

            message
            {:role :assistant :prewrapped-lines [plain-line result-line]}

            layout
            {:total-h 4
             :heights [4]
             :offsets [0 4]
             :visible [{:top 0 :height 4 :idx 0 :projected message}]}

            ;; result row is document/screen row 2 (content-top = offset 0 + 1)
            sel
            {:anchor (selection/point 0 2) :focus (selection/point 200 2)}

            ranges
            (bubble-selectable-ranges layout 0 6 40)

            plain-col
            (:col (first (filter #(= 1 (:row %)) ranges)))

            result-col
            (:col (first (filter #(= 2 (:row %)) ranges)))]

        (expect (= "the result body text" (selected-transcript-text [message] layout 40 {} {} sel))
                "copied result text has no baked leading indent")
        (expect (= 2 (- (long result-col) (long plain-col)))
                "result row is selectable starting after the 2-col output indent")))
  ;; Regression, issue #119: a failed turn's error card is painted like a user
  ;; bubble - one pad row under the role label, text inset by the bubble's
  ;; horizontal padding - but selection geometry only made that adjustment for
  ;; `:user` messages. Every range on a provider/turn failure therefore named the
  ;; blank pad row ABOVE the sentence and started 2 columns left of it, so a drag
  ;; over the error copied an empty string and the reason could only be read out
  ;; of `~/.vis/vis.log`.
  (it
    "selects the failed-turn error card on the rows and columns it is painted on"
    (let [message
          {:role :assistant
           :status :failed
           :content
           [{"id" "e1" "type" "error" "code" "turn_failed" "message" "provider stream stalled"}]
           :prewrapped-lines [(str m/MARKER_ANSWER_TXT "turn_failed provider stream stalled")]}

          layout-of
          (fn [msg]
            {:total-h 6
             :heights [6]
             :offsets [0 6]
             :visible [{:idx 0 :top 0 :height 6 :projected msg}]})

          ;; The same bubble WITHOUT error blocks: a plain answer, painted flush
          ;; against the message column on the row right below the role label.
          plain-range
          (first (bubble-selectable-ranges (layout-of (dissoc message :content)) 0 10 60))

          error-range
          (first (bubble-selectable-ranges (layout-of message) 0 10 60))

          ;; Screen rows as `render/draw-chat-bubble!` paints the card: role label,
          ;; pad row, then the sentence inset by `h-pad`.
          rows
          (mapv #(format "%-60s" %)
                ["  Vis" ""
                 (str (apply str (repeat (+ (long render/MESSAGE_MARGIN_LEFT) 2) \space))
                      "turn_failed provider stream stalled") "" "" ""])]

      (expect (= (inc (long (:row plain-range))) (long (:row error-range)))
              "the card's pad row pushes its text one row down")
      (expect (= (+ 2 (long (:col plain-range))) (long (:col error-range)))
              "the card's text is inset by the bubble's horizontal padding")
      (expect (= "turn_failed provider stream stalled"
                 (selection/selected-text rows
                                          {:anchor (selection/point 0 0)
                                           :focus (selection/point 59 5)}
                                          (bubble-selectable-ranges (layout-of message) 0 10 60)))
              "dragging over the card copies the error sentence")))
  (it
    "copies a multi-bubble chunk that auto-scrolled off-screen while dragging"
    (let [messages
          [{:role :assistant :prewrapped-lines ["Line A0" "Line A1" "Line A2"]}
           {:role :assistant :prewrapped-lines ["Line B0" "Line B1"]}
           {:role :assistant :prewrapped-lines ["Line C0" "Line C1" "Line C2"]}
           {:role :assistant :prewrapped-lines ["Line D0" "Line D1"]}]

          ;; Viewport scrolled to the bottom: only the last bubble is on
          ;; screen, every earlier bubble has scrolled out of :visible.
          layout
          {:total-h 18
           :heights [5 4 5 4]
           :offsets [0 5 9 14 18]
           :visible [{:idx 3
                      :top 14
                      :height 4
                      :projected {:role :assistant :prewrapped-lines ["Line D0" "Line D1"]}}]}]

      ;; Whole-document drag still copies every off-screen row, not just
      ;; the one visible bubble.
      (expect
        (=
          "Line A0\nLine A1\nLine A2\nLine B0\nLine B1\nLine C0\nLine C1\nLine C2\nLine D0\nLine D1"
          (selected-transcript-text messages
                                    layout
                                    40
                                    {}
                                    {}
                                    {:anchor (selection/point 0 1)
                                     :focus (selection/point 39 16)})))
      ;; A partial chunk landing entirely off-screen also survives.
      (expect (= "Line B1\nLine C0\nLine C1"
                 (selected-transcript-text messages
                                           layout
                                           40
                                           {}
                                           {}
                                           {:anchor (selection/point 0 7)
                                            :focus (selection/point 39 11)})))
      ;; Reversed drag (focus above anchor) normalizes to the same chunk.
      (expect
        (=
          "Line A0\nLine A1\nLine A2\nLine B0\nLine B1\nLine C0\nLine C1\nLine C2\nLine D0\nLine D1"
          (selected-transcript-text messages
                                    layout
                                    40
                                    {}
                                    {}
                                    {:anchor (selection/point 39 16)
                                     :focus (selection/point 0 1)})))))
  (it
    "copies a very long off-screen drag spanning dozens of scrolled-out bubbles"
    (let [n-bubbles
          60

          lines-per
          5

          messages
          (vec (for [b (range n-bubbles)]
                 {:role :assistant
                  :prewrapped-lines (vec (for [l (range lines-per)]
                                           (format "B%02d-L%d" b l)))}))

          height-per
          (+ lines-per 2)

          heights
          (vec (repeat n-bubbles height-per))

          total-h
          (* n-bubbles height-per)

          offsets
          (vec (reductions + 0 heights))

          ;; Viewport scrolled to the very bottom: only the LAST bubble is
          ;; visible; 59 earlier bubbles (400+ rows) are scrolled off-screen.
          layout
          {:total-h total-h
           :heights heights
           :offsets offsets
           :visible [{:idx (dec n-bubbles)
                      :top (nth offsets (dec n-bubbles))
                      :height height-per
                      :projected (nth messages (dec n-bubbles))}]}

          all-lines
          (fn [from to]
            (str/join "\n"
                      (for [b
                            (range from to)

                            l
                            (range lines-per)]

                        (format "B%02d-L%d" b l))))]

      ;; Full-document drag from top to bottom copies all 300 content lines.
      (expect (= (all-lines 0 n-bubbles)
                 (selected-transcript-text messages
                                           layout
                                           40
                                           {}
                                           {}
                                           {:anchor (selection/point 0 1)
                                            :focus (selection/point 39 (- total-h 2))})))
      ;; Reversed long drag normalizes to the same full document.
      (expect (= (all-lines 0 n-bubbles)
                 (selected-transcript-text messages
                                           layout
                                           40
                                           {}
                                           {}
                                           {:anchor (selection/point 39 (- total-h 2))
                                            :focus (selection/point 0 1)})))
      ;; A long partial chunk entirely off-screen (bubbles 10..50) survives.
      (expect (= (all-lines 10 51)
                 (selected-transcript-text messages
                                           layout
                                           40
                                           {}
                                           {}
                                           {:anchor (selection/point 0 (+ (nth offsets 10) 1))
                                            :focus (selection/point 39 (+ (nth offsets 50) 5))})))))
  (it "copies scaled trace bubbles faithfully while scrolled through the REAL virtual layout"
      ;; The hand-crafted layouts above pin the copy math, but the height cache,
      ;; window slicing and projection all live in `virtual/layout`. This drives
      ;; the ACTUAL layout with 40 completed trace turns (user + assistant), each
      ;; carrying a DISTINCT identity (`:timestamp`) so message-content-fingerprint
      ;; keys never collide — the production invariant. Then it copies while the
      ;; viewport sits mid-document and asserts perfect fidelity: every answer, in
      ;; order, no duplicates, nothing dropped across the scroll boundary.
      (let [cols
            60

            n
            40

            messages
            (vec (mapcat (fn [i]
                           [{:role :user
                             :text (format "Q%d question mark" i)
                             :timestamp (java.util.Date. (+ 1000000 (* i 2)))}
                            {:role :assistant
                             :text (format "ANSWER-%02d prose body for turn %d." i i)
                             :traces [{:thinking (format "thinking %02d" i)
                                       :forms [{:code (format "(+ %d 1)" i)
                                                :stdout (str (inc i))
                                                :success? true
                                                :silent? false}]}]
                             :iteration-count 1
                             :timestamp (java.util.Date. (+ 1000001 (* i 2)))}])
                         (range n)))

            _
            (virtual/invalidate-heights!)

            vh
            12

            total-h
            (long (:total-h (virtual/layout messages cols {} nil vh {})))

            ;; Viewport parked in the middle of the document: dozens of bubbles
            ;; scrolled off both above and below the visible window.
            layout
            (virtual/layout messages cols {} (quot total-h 2) vh {})

            offsets
            (:offsets layout)

            answer-order
            (fn [text]
              (re-seq #"ANSWER-\d\d" text))

            ;; Whole-document drag from the first row to the last.
            full
            (selected-transcript-text messages
                                      layout
                                      cols
                                      {}
                                      {}
                                      {:anchor (selection/point 0 0)
                                       :focus (selection/point (dec cols) (dec total-h))})

            full-answers
            (answer-order full)

            ;; Off-screen partial chunk: assistant turns 10..25, sliced by their
            ;; real document offsets (assistant of turn k is messages index 2k+1).
            from-k
            10

            to-k
            25

            chunk
            (selected-transcript-text
              messages
              layout
              cols
              {}
              {}
              {:anchor (selection/point 0 (nth offsets (inc (* 2 from-k))))
               :focus (selection/point (dec cols) (dec (nth offsets (+ 2 (* 2 to-k)))))})]

        ;; Every answer present, in order, none duplicated.
        (expect (= (mapv #(format "ANSWER-%02d" %) (range n)) full-answers)
                "full-document scroll-copy keeps every answer in order")
        (expect (= (count full-answers) (count (distinct full-answers)))
                "no bubble is copied twice")
        (expect (= n (count (distinct (re-seq #"Q\d+ question mark" full))))
                "every user question is copied too")
        ;; Partial chunk copies exactly its span, nothing more, nothing less.
        (expect (= (mapv #(format "ANSWER-%02d" %) (range from-k (inc to-k))) (answer-order chunk))
                "a scrolled partial chunk copies exactly its spanned answers")))
  (it "copies visible live text for pending assistant drag selection"
      (let [message
            {:role :assistant :pending? true :text "Sending request to provider..."}

            layout
            {:total-h 4
             :heights [4]
             :offsets [0 4]
             :visible [{:idx 0
                        :top 0
                        :height 4
                        :projected {:role :assistant
                                    :text "live visible text"
                                    :prewrapped-lines ["live visible text"]}}]}

            sel
            {:anchor (selection/point 0 1) :focus (selection/point 39 1)}]

        (expect (= "live visible text" (selected-transcript-text [message] layout 40 {} {} sel)))))
  (it "copies the on-screen live view of a streaming bubble, not its off-screen transcript"
      ;; While a turn streams, `layout` renders the compact live PROGRESS view
      ;; (spinner + current activity). It is far shorter than the message's full
      ;; transcript projection and it is what SIZES the bubble's document rows.
      ;; Copy must read that on-screen paint, NOT re-project the full body — else
      ;; the off-screen transcript head overflows the compressed row span and the
      ;; copied text is misaligned garbage that never matches what the user sees.
      (let [live-msg
            {:role :assistant
             :text "Prose answer OFFSCREENANSWERMARK trailing."
             :traces (vec (repeat 6
                                  {:thinking "thinking line"
                                   :forms
                                   [{:code "(+ 1 2)" :stdout "3" :success? true :silent? false}
                                    {:code "(* 2 3)" :stdout "6" :success? true :silent? false}
                                    {:code "(dec 9)" :stdout "8" :success? true :silent? false}]}))
             :iteration-count 6
             :timestamp #inst "2026-04-30T00:00:00"}

            messages
            [{:role :user :text "the question"} live-msg]

            cols
            60

            ;; bottom-locked (scroll nil) + loading? true -> the live bubble is the
            ;; short progress view; the tall transcript stays off-screen/unrendered.
            layout
            (virtual/layout messages cols {} nil 12 {:loading? true})

            sel
            {:anchor (selection/point 0 0)
             :focus (selection/point (dec cols) (dec (long (:total-h layout))))}

            copied
            (selected-transcript-text messages layout cols {} {} sel)]

        ;; The user bubble above copies verbatim.
        (expect (str/includes? copied "the question"))
        ;; The live bubble copies exactly the rendered on-screen progress view.
        (expect (str/includes? copied "Vis is calling the provider")
                "streaming bubble copies its on-screen live view")
        ;; The full transcript body is NOT on screen while streaming, so a token
        ;; that lives only in the full projection must never leak into the copy.
        (expect (not (str/includes? copied "OFFSCREENANSWERMARK"))
                "off-screen transcript must not overflow into the copy")))
  (it "keeps a fully-visible pending bubble on its live paint (no head injection)"
      ;; `:top` >= 0 means nothing scrolled off; the canonical projection may
      ;; still be placeholder IR, so the live paint must be used verbatim.
      (let [message
            {:role :assistant :pending? true :text "Sending request to provider..."}

            layout
            {:total-h 4
             :heights [4]
             :offsets [0 4]
             :visible [{:idx 0
                        :top 0
                        :height 4
                        :projected {:role :assistant :prewrapped-lines ["live visible text"]}}]}

            sel
            {:anchor (selection/point 0 1) :focus (selection/point 39 3)}]

        (expect (= "live visible text" (selected-transcript-text [message] layout 40 {} {} sel)))))
  (it "copies a fully-visible multi-line streaming pending bubble with correct structure"
      ;; The live paint of a still-streaming answer holds several wrapped lines.
      ;; Dragging over the whole bubble must copy EVERY live line, in order,
      ;; newline-joined — not just the first/last or the placeholder IR text.
      (let [message
            {:role :assistant
             :pending? true
             :text "placeholder IR"
             :prewrapped-lines ["live line one" "live line two" "live line three" "live line four"]}

            layout
            {:total-h 6
             :heights [6]
             :offsets [0 6]
             :visible [{:idx 0
                        :top 0
                        :height 6
                        :projected {:role :assistant
                                    :prewrapped-lines ["live line one" "live line two"
                                                       "live line three" "live line four"]}}]}

            ;; whole-bubble drag spanning header/pad down past the last line
            sel-all
            {:anchor (selection/point 0 0) :focus (selection/point 39 5)}

            ;; partial mid drag over only the middle two live lines
            sel-mid
            {:anchor (selection/point 0 2) :focus (selection/point 39 3)}]

        (expect (= "live line one\nlive line two\nlive line three\nlive line four"
                   (selected-transcript-text [message] layout 40 {} {} sel-all))
                "whole streaming bubble copies all live lines in order")
        (expect (= "live line two\nlive line three"
                   (selected-transcript-text [message] layout 40 {} {} sel-mid))
                "partial drag copies exactly the spanned live lines")))
  (it "uses release viewport for drag-copy focus after scrolling beyond the first screen"
      (expect (= (selection/point 7 42)
                 (release-selection-focus (selection/point 3 10)
                                          (selection/point 7 18)
                                          false
                                          (selection/point 7 6)
                                          {:viewport-top 2 :eff-scroll 38}))))
  (it "keeps pre-expanded double-click line focus on release"
      (expect (= (selection/point 20 10)
                 (release-selection-focus (selection/point 3 10)
                                          (selection/point 20 10)
                                          true
                                          (selection/point 7 6)
                                          {:viewport-top 2 :eff-scroll 38}))))
  (it "keeps input selection inside the padded text area"
      (doseq [[cols left width] [[1 0 1] [2 0 1] [3 1 1] [4 1 1] [5 2 1] [20 2 16] [80 2 76]
                                 [220 2 216]]]
        (expect (= [{:row 11 :col left :width width} {:row 12 :col left :width width}]
                   (input-selectable-ranges 10 2 cols))))))

(defdescribe
  clipboard-copy-actions-test
  (it "copies the marked session id without a notification"
      (let [copied
            (promise)

            notified
            (atom [])]

        (with-redefs-fn {#'input/clipboard-copy! (fn [text]
                                                   (deliver copied text)
                                                   true)
                         #'vis/notify! (fn [text & _]
                                         (swap! notified conj text))}
          (fn []
            (let [done (copy-session-id! "123e4567-e89b-12d3-a456-426614174000")]
              ;; The MARKED id lands on the clipboard: a bare UUID pasted
              ;; anywhere else says nothing about what it addresses.
              (expect (= "vis_session_id#123e4567-e89b-12d3-a456-426614174000"
                         (deref copied 1000 ::timeout)))
              (expect (true? (deref done 1000 ::timeout)))
              ;; A successful copy shows no toast.
              (expect (= [] @notified)))))))
  (it "a transcript drag whose document rebuild comes back blank falls back to the painted cells"
      ;; Regression: an expanded / live disclosure bubble can desync the
      ;; virtual-document rebuild from the on-screen paint, so it returns blank
      ;; while the user sees a highlight. Without the fallback the release cond
      ;; silently no-ops — no copy, no notification. The visible cells must win.
      (expect (= "visible highlighted body"
                 (selection-copy-payload :transcript "" (constantly "visible highlighted body"))))
      (expect
        (= "visible highlighted body"
           (selection-copy-payload :transcript "   \n  " (constantly "visible highlighted body"))))
      ;; A non-blank rebuild is authoritative (survives auto-scroll off-screen rows).
      (expect (= "document rebuild"
                 (selection-copy-payload :transcript "document rebuild" (constantly "visible"))))
      ;; Non-transcript sources already extract from cells; pass the value through.
      (expect (= "" (selection-copy-payload :input "" (constantly "visible")))))
  (it "single-click bubble copy strips ANSI/control-picture artifacts"
      (let [copied
            (promise)

            notifications
            (atom [])]

        (with-redefs-fn {#'input/clipboard-copy! (fn [text]
                                                   (deliver copied text)
                                                   true)
                         #'vis/notify! (fn [& args]
                                         (swap! notifications conj args))}
          (fn []
            ;; Wait for the WHOLE worker, including notify!, before restoring
            ;; its Vars. Otherwise it can notify the following test's promise.
            (expect (true? (deref (copy-bubble! (str "\u001B[32m(def\u001B[0m x 1)\n"
                                                     "␛[31mok␛[0m"))
                                  1000
                                  ::timeout)))
            (expect (= "(def x 1)\nok" (deref copied 1000 ::timeout)))
            (expect (empty? @notifications))))))
  (it "file click targets open through the editor path, not the generic URL opener"
      (let [editor-opened
            (promise)

            url-opened
            (promise)]

        (with-redefs-fn {#'opener/open-file-in-editor! (fn [target]
                                                         (deliver editor-opened target)
                                                         {:status :ok})
                         #'opener/open! (fn [target]
                                          (deliver url-opened target)
                                          {:status :ok})}
          (fn []
            (open-click-target! {:kind :file :url "deps.edn#L42"})
            (expect (= "deps.edn#L42" (deref editor-opened 1000 ::timeout)))
            (expect (= ::timeout (deref url-opened 100 ::timeout)))))))
  ;; BLO-172: a path in the chronology opens in the operator's own editor. A press
  ;; that silently did nothing would read as a dead row, so a refusal is reported in
  ;; the machine's own words.
  (it "reports an editor that refused a pressed path, instead of pressing in silence"
      (let [notified (promise)]
        (with-redefs-fn {#'opener/open-file-in-editor! (fn [_]
                                                         {:status :failed
                                                          :error "no editor is configured"})
                         #'vis/notify! (fn [text & kvs]
                                         (deliver notified [text (apply hash-map kvs)]))}
          (fn []
            (open-click-target! {:kind :file :url "deps.edn"})
            (let [[text options] (deref notified 1000 ::timeout)]
              (expect (= "no editor is configured" text))
              (expect (= :warn (:level options))))))))
  ;; A `vis-doc` card is a HANDLE: a PDF or an HTML page has nothing a terminal
  ;; can paint, so the click must reach the OS viewer. The file lives in the
  ;; display cache OUTSIDE the workspace, which the cwd-confined `open!` refuses
  ;; — only `open-local!` can hand it to Preview / the browser.
  (it "document click targets open the host PDF/HTML in the system viewer"
      (let [local-opened
            (promise)

            url-opened
            (promise)]

        (with-redefs-fn {#'opener/open-local! (fn [target]
                                                (deliver local-opened target)
                                                {:status :ok})
                         #'opener/open! (fn [target]
                                          (deliver url-opened target)
                                          {:status :ok})}
          (fn []
            (open-click-target! {:kind :doc :url "/var/tmp/vis-display/doc-9f2.pdf"})
            (expect (= "/var/tmp/vis-display/doc-9f2.pdf" (deref local-opened 1000 ::timeout)))
            (expect (= ::timeout (deref url-opened 100 ::timeout)))))))
  (it "reports clipboard failure instead of claiming the selection was copied"
      (let [notified (promise)]
        (with-redefs-fn {#'input/clipboard-copy! (constantly false)
                         #'vis/notify! (fn [text & kvs]
                                         (deliver notified [text kvs]))}
          (fn []
            (copy-selection! "selected text")
            (expect (= :error
                       (:level (apply hash-map (second (deref notified 1000 ::timeout))))))))))
  ;; Regression for #327: on WSL the opener found no browser, and the click did
  ;; nothing. A refusal now shows a notice that names the URL.
  (it "reports a URL that no opener could open, with the URL"
      (let [notified (promise)]
        (with-redefs-fn
          {#'opener/open!
           (fn [_]
             {:status :spawn-failed
              :error "No working opener for https://example.com: xdg-open exited with code 3"})
           #'vis/notify! (fn [text & kvs]
                           (deliver notified [text (apply hash-map kvs)]))}
          (fn []
            (open-click-target! {:kind :url :url "https://example.com"})
            (let [[text options] (deref notified 1000 ::timeout)]
              (expect (str/includes? (str text) "https://example.com"))
              (expect (= :warn (:level options))))))))
  ;; #499: a click on a link with a refused scheme showed a "Rejected scheme" notice.
  (it "shows no notice for a link with a refused scheme"
      (let [notified (promise)]
        (with-redefs-fn {#'vis/notify! (fn [text & _] (deliver notified text))}
          (fn []
            @(open-click-target! {:kind :url :url "javascript:alert(1)"})
            (expect (not (realized? notified))))))))

(def ^:private linked-artifact-id "aaaaaaaa-aaaa-4aaa-8aaa-aaaaaaaaaaaa")

(def ^:private linked-artifact-url (str "attachment://" linked-artifact-id))

(defn- attachment-click-outcome
  [target opts]
  (let [{:keys [artifacts bytes session-id viewer-result]}
        (merge {:artifacts [{"attachment_id" linked-artifact-id
                             "filename" "vis-czapka.pdf"
                             "iteration_id" "iteration-old"
                             "index" 0}
                            {"attachment_id" "bbbbbbbb-bbbb-4bbb-8bbb-bbbbbbbbbbbb"
                             "filename" "vis-czapka.pdf"
                             "iteration_id" "iteration-new"
                             "index" 1}]
                :bytes "linked version"
                :session-id "session-1"
                :viewer-result {:status :ok}}
               opts)

        saved-dir
        (io/file (System/getProperty "java.io.tmpdir") (str "vis-saved-" (random-uuid)))

        requests
        (atom [])

        opened
        (atom nil)

        revealed
        (atom nil)

        urls
        (atom [])

        notifications
        (atom [])]

    (with-redefs [state/app-db
                  (atom {:session {:id session-id}})

                  vis/worker-future
                  (fn [_ run]
                    (delay (run)))

                  vis/gateway-session-artifacts
                  (fn [sid]
                    (swap! requests conj [:index sid])
                    artifacts)

                  vis/gateway-iteration-attachment-bytes
                  (fn [sid iid index]
                    (swap! requests conj [:bytes sid iid index])
                    (when bytes (.getBytes ^String bytes "UTF-8")))

                  opener/open-local!
                  (fn [file]
                    (try (reset! opened [(.getName ^java.io.File file) (slurp file)])
                         viewer-result
                         (finally (.delete ^java.io.File file)
                                  (.delete (.getParentFile ^java.io.File file)))))

                  artifact-inspector/saved-artifacts-dir
                  (fn []
                    saved-dir)

                  opener/reveal-local!
                  (fn [file]
                    (let [file (io/file file)]
                      (try (reset! revealed [(.getName file) (slurp file)
                                             (= saved-dir (.getParentFile (.getParentFile file)))])
                           {:status :ok}
                           (finally (.delete file)
                                    (.delete (.getParentFile file))
                                    (.delete saved-dir)))))

                  opener/open!
                  (fn [url]
                    (swap! urls conj url))

                  vis/notify!
                  (fn [message & kvs]
                    (swap! notifications conj [message (apply hash-map kvs)]))]

      (let [worker (open-click-target! target)]
        ;; Run only AFTER the user switches tabs, deterministically.
        (swap! state/app-db assoc-in [:session :id] "session-after-click")
        @worker)
      {:requests @requests
       :opened @opened
       :revealed @revealed
       :urls @urls
       :notifications @notifications})))

;; Regression: assistant attachment:// links looked clickable but the URL opener
;; silently rejected them. An id names one exact version, not the newest filename.
(defdescribe
  attachment-link-click-test
  (it "opens the exact linked version and captures the session before starting work"
      (doseq [url [linked-artifact-url (str/upper-case linked-artifact-url)]]
        (let [result (attachment-click-outcome {:kind :url :url url} {})]
          (expect (= [[:index "session-1"] [:bytes "session-1" "iteration-old" 0]]
                     (:requests result)))
          (expect (= ["vis-czapka.pdf" "linked version"] (:opened result)))
          (expect (empty? (:urls result)))
          (expect (empty? (:notifications result))))))
  ;; #499: a reply linked an attachment as sandbox:/mnt/data/<name>, and the click
  ;; showed a "Rejected scheme" error. The name opens the newest cut of this session.
  (it "opens the newest attachment with the filename of a sandbox: link"
      (let [result (attachment-click-outcome {:kind :url :url "sandbox:/mnt/data/vis-czapka.pdf"} {})]
        (expect (= [[:index "session-1"] [:bytes "session-1" "iteration-new" 1]] (:requests result)))
        (expect (= ["vis-czapka.pdf" "linked version"] (:opened result)))
        (expect (empty? (:urls result)))
        (expect (empty? (:notifications result)))))
  ;; Regression: ZIP support (848c57e31) saves an archive and shows it in the
  ;; file manager, because no viewer opens an archive.
  (it "saves a linked archive in the downloads folder and shows it there"
      (let [result (attachment-click-outcome {:kind :url :url linked-artifact-url}
                                             {:artifacts [{"attachment_id" linked-artifact-id
                                                           "filename" "vis-czapka.zip"
                                                           "iteration_id" "iteration-old"
                                                           "index" 0}]})]
        (expect (= [[:index "session-1"] [:bytes "session-1" "iteration-old" 0]]
                   (:requests result)))
        (expect (= ["vis-czapka.zip" "linked version" true] (:revealed result)))
        (expect (nil? (:opened result)))
        (expect (empty? (:urls result)))
        (expect (= 1 (count (:notifications result))))
        (expect (str/starts-with? (get-in result [:notifications 0 0]) "Saved to "))
        (expect (nil? (get-in result [:notifications 0 1 :level])))))
  (it "prefers a session carried by the click target to the active tab"
      (let [result (attachment-click-outcome
                     {:kind :url :url linked-artifact-url :session-id "clicked-session"}
                     {})]
        (expect (= [[:index "clicked-session"] [:bytes "clicked-session" "iteration-old" 0]]
                   (:requests result)))))
  (it "reports invalid or unavailable links without handing them to the OS"
      (doseq [[url opts requests] [["attachment://not-an-id" {} []] ["attachment://" {} []]
                                   [(str linked-artifact-url "?download=1") {} []]
                                   [linked-artifact-url {:session-id nil} []]
                                   [linked-artifact-url {:artifacts []} [[:index "session-1"]]]
                                   [linked-artifact-url {:artifacts nil} [[:index "session-1"]]]]]
        (let [result (attachment-click-outcome {:kind :url :url url} opts)]
          (expect (= requests (:requests result)))
          (expect (nil? (:opened result)))
          (expect (empty? (:urls result)))
          (expect (= 1 (count (:notifications result))))
          (expect (= :warn (get-in result [:notifications 0 1 :level]))))))
  (it "reports missing bytes and local viewer failures"
      (doseq [opts [{:bytes nil}
                    {:viewer-result {:status :spawn-failed :error "No system viewer available"}}]]
        (let [result (attachment-click-outcome {:kind :url :url linked-artifact-url} opts)]
          (expect (= [[:index "session-1"] [:bytes "session-1" "iteration-old" 0]]
                     (:requests result)))
          (expect (empty? (:urls result)))
          (expect (= 1 (count (:notifications result))))
          (expect (= :warn (get-in result [:notifications 0 1 :level])))
          (when-let [error (get-in opts [:viewer-result :error])]
            (expect (= error (get-in result [:notifications 0 0])))))))
  (it
    "opens the attachment from the actual painted Markdown link hit region"
    (let [rendered
          (render/format-answer-markdown-data (vis/markdown->ast
                                                (str "[Pobierz ZIP](" linked-artifact-url ")"))
                                              60
                                              nil)

          capture
          (cap/capture!
            {:cols 80
             :rows 8
             :paint! (fn [{:keys [g screen]}]
                       (try (.reset interactions/hit-map)
                            (.beginFrame interactions/hit-map)
                            (render/draw-chat-bubble! g
                                                      {:role :assistant
                                                       :text ""
                                                       :prewrapped-lines (:lines rendered)
                                                       :line-meta (:line-meta rendered)}
                                                      0 2
                                                      60 {:viewport-top 0 :viewport-h 8})
                            (.commitFrame interactions/hit-map)
                            (.refresh ^TerminalScreen screen)
                            (first (for [row
                                         (range 8)

                                         col
                                         (range 80)

                                         :let [hit
                                               (.lookup interactions/hit-map col row)]
                                         :when (= :url (:kind hit))]

                                     hit))
                            (finally (.stopScreen ^TerminalScreen screen)
                                     (.reset interactions/hit-map))))})

          hit
          (:ret capture)

          {:keys [row col width]}
          (:bounds hit)]

      (expect (nil? (:error capture)))
      (expect (= linked-artifact-url (:url hit)))
      (expect (= "Pobierz ZIP"
                 (subs (nth (str/split-lines (cap/frame-text capture)) row)
                       col
                       (+ (long col) (long width)))))
      (expect (= ["vis-czapka.pdf" "linked version"]
                 (:opened (attachment-click-outcome hit {})))))))

(defdescribe session-id-exit-print-test
             (it "prints the active session id after the TUI exits"
                 (let [bytes
                       (java.io.ByteArrayOutputStream.)

                       ps
                       (java.io.PrintStream. bytes true "UTF-8")]

                   (with-redefs-fn {#'screen/current-session-id (fn []
                                                                  "abc123")
                                    #'vis/original-stdout ps}
                     (fn []
                       (print-session-id-on-exit!)
                       (.flush ps)
                       (let [out (.toString bytes "UTF-8")]
                         (expect (= "\rResume with:\nvis-agent tui --session-id abc123\n"
                                    out))))))))

(defdescribe parse-args-test
             (it "--resume sets :resume true" (expect (= {:resume true} (parse-args ["--resume"]))))
             (it "--session-id captures the next token as the id"
                 (expect (= {:session-id "abc123"} (parse-args ["--session-id" "abc123"]))))
             (it "--session-id + --resume coexist (caller decides precedence)"
                 (expect (= {:session-id "abc123" :resume true}
                            (parse-args ["--session-id" "abc123" "--resume"]))))
             (it "unknown flag throws :vis/user-error (regression: typo silently swallowed)"
                 ;; `vis-agent tui --sessions-id <uuid>` used to succeed
                 ;; silently and start a fresh session. The user reported it
                 ;; explicitly: the flag with a stray "s" must blow up.
                 (expect (user-error? #(parse-args ["--sessions-id"
                                                    "d8aff512-d60d-42b6-a009-041f1bec3891"]))))
             (it "--session-id without a value -> :vis/user-error"
                 (expect (user-error? #(parse-args ["--session-id"]))))
             (it "--session-id followed by another flag -> :vis/user-error (no value)"
                 ;; Catches the case where the user types `--session-id --resume`
                 ;; and `--resume` would otherwise be silently treated as the id.
                 (expect (user-error? #(parse-args ["--session-id" "--resume"]))))
             (it "non-flag positional arg also errors (no positional API today)"
                 (expect (user-error? #(parse-args ["stray-positional"]))))
             (it "--vanilla turns off both configuration tiers"
                 (expect (= {:no-global true :no-project true} (parse-args ["--vanilla"]))))
             (it "--extensions captures the list and needs a value"
                 (expect (= {:extensions "gh,clj" :no-global true}
                            (parse-args ["--no-global" "--extensions" "gh,clj"])))
                 (expect (user-error? #(parse-args ["--extensions"]))))
             (it "--tools captures the list, takes a leading dash and needs a value"
                 (expect (= {:tools "-py.repl_stop"} (parse-args ["--tools" "-py.repl_stop"])))
                 (expect (user-error? #(parse-args ["--tools"]))))
             (it "--debug, --verbose and -v ask for debug logs and stop no launch"
                 (doseq [flag ["--debug" "--verbose" "-v"]]
                   (expect (= {:debug true :resume true} (parse-args [flag "--resume"]))))))

(def ^:private launch-session-options (deref #'screen/launch-session-options))

(defdescribe
  launch-session-options-test
  (describe "configuration tiers"
            (it "keeps every tier without flags or environment"
                (expect (= {} (launch-session-options {} {}))))
            (it "--no-global keeps only the project tier"
                (expect (= {:sources ["project"]} (launch-session-options {:no-global true} {}))))
            (it "--no-project keeps only the global tier"
                (expect (= {:sources ["global"]} (launch-session-options {:no-project true} {}))))
            (it "--vanilla keeps no tier"
                (expect (= {:sources []} (launch-session-options (parse-args ["--vanilla"]) {}))))
            (it "VIS_SOURCES applies without a flag, and a flag wins"
                (expect (= {:sources []} (launch-session-options {} {"VIS_SOURCES" "none"})))
                (expect (= {:sources ["project"]}
                           (launch-session-options {} {"VIS_SOURCES" "project"})))
                (expect (= {:sources ["global"]}
                           (launch-session-options {:no-project true} {"VIS_SOURCES" "project"})))))
  (describe
    "extensions"
    (it "splits the list, keeps exclusions and reads none as empty"
        (expect (= {:extensions ["gh" "clj"]} (launch-session-options {:extensions "gh, clj"} {})))
        (expect (= {:extensions ["-spel" "-uplink"]}
                   (launch-session-options {:extensions "-spel,-uplink"} {})))
        (expect (= {:extensions []} (launch-session-options {:extensions "none"} {}))))
    (it "VIS_EXTENSIONS applies without a flag"
        (expect (= {:extensions ["gh"]} (launch-session-options {} {"VIS_EXTENSIONS" "gh"})))))
  (describe "tools"
            (it "splits the list and keeps exclusions"
                (expect (= {:tools ["py.lint_code" "py.repl_*"]}
                           (launch-session-options {:tools "py.lint_code, py.repl_*"} {})))
                (expect (= {:tools ["-py.repl_stop"]}
                           (launch-session-options {:tools "-py.repl_stop"} {}))))
            (it "VIS_TOOLS applies without a flag, and a flag wins"
                (expect (= {:tools ["py.repl_eval"]}
                           (launch-session-options {} {"VIS_TOOLS" "py.repl_eval"})))
                (expect (= {:tools ["py.lint_code"]}
                           (launch-session-options {:tools "py.lint_code"}
                                                   {"VIS_TOOLS" "py.repl_eval"})))))
  (describe "existing sessions"
            (it "rejects the flags with --session-id, --resume or --continue"
                (expect (user-error? #(launch-session-options {:no-global true :continue true} {})))
                (expect (user-error? #(launch-session-options {:extensions "gh" :session-id "x"}
                                                              {}))))
            (it "takes --tools with a resume flag for new sessions and the first opened session"
                (expect (= {:tools ["-py.repl_stop"] :open-tools ["-py.repl_stop"]}
                           (launch-session-options {:tools "-py.repl_stop" :resume true} {})))
                (expect (= {:tools ["py.repl_eval"]}
                           (launch-session-options {:continue true} {"VIS_TOOLS" "py.repl_eval"}))))
            (it "accepts environment values with --continue, because only new sessions use them"
                (expect (= {:sources ["project"]}
                           (launch-session-options {:continue true} {"VIS_SOURCES" "project"}))))))

(defdescribe
  project-rail-repaint-path-test
  ;; Field logs of 2026-10-31: with the project rail open, all 8108 frames took the
  ;; full path, so each 80 ms background spinner tick repainted the whole screen.
  (let [db
        {:project-sidebar {:open? true}
         :tabs [{:id :t1} {:id :t2}]
         :active-tab-id :t1
         :tab-locals {:t2 {:loading? true}}
         :session {:id "s1"}}

        paint-path
        (fn [db cols painted]
          (with-redefs-fn {#'screen/painted-rail (atom painted)
                           #'screen/frame-trend-state (atom nil)
                           #'screen/render-header-hover-frame! (constantly nil)
                           #'screen/render-frame! (constantly :new-layout)}
            #(second (#'screen/paint-frame! nil :header-spinner cols 30 db 0 :old-layout))))]

    (it "keeps a cheap path beside a docked rail that paints the same rows"
        (expect (false? (paint-path db 140 (projects/paint-inputs db 140 30 0)))))
    (it "paints the full frame when a background run changes the rail"
        (expect (true? (paint-path (assoc-in db [:tab-locals :t2 :loading?] false)
                                   140
                                   (projects/paint-inputs db 140 30 0)))))
    (it "paints the full frame when the rail covers the chat on a narrow terminal"
        (expect (true? (paint-path db 90 (projects/paint-inputs db 90 30 0)))))
    (it "records the painted rail in a real full frame, so the next spinner tick stays cheap"
        (let [{:keys [screen]}
              (term/virtual-screen)

              db
              (assoc db
                :messages []
                :input (input/empty-input)
                :scroll scroll/follow)]

          (try (with-redefs-fn {#'screen/painted-rail (atom nil)
                                #'screen/frame-trend-state (atom nil)}
                 (fn []
                   (let [[layout full?]
                         (#'screen/paint-frame! screen :full 140 30 db 0 nil)

                         [_ cheap-full?]
                         (#'screen/paint-frame! screen :header-spinner 140 30 db 0 layout)]

                     (expect full?)
                     (expect (false? cheap-full?)))))
               (finally (.close ^TerminalScreen screen)))))))

(defdescribe
  typing-diagnostics-test
  (it
    "measures each repaint path once and keeps all six in the trend"
    (let [paths
          [:input :header-hover :header-spinner :partial-live :scroll :full]

          trend
          (atom nil)

          db
          {:session {:id "s1" :secret "private-sentinel"}
           :input {:lines ["private-sentinel"]}
           :progress {:iterations [{:content "private-sentinel"}]}
           :loading? true
           :scroll {:mode :follow :pos 5}
           :layout {:total-h 40 :inner-h 20}}

          paint
          (fn [& _]
            (#'screen/record-frame-phases! {:total-ms 0.0 :refresh-ms 0.0})
            :new-layout)

          {:keys [signals error value]}
          (with-redefs-fn {#'screen/slow-live-frame-threshold-ms 0
                           #'screen/frame-trend-state trend
                           #'screen/render-input-frame! paint
                           #'screen/render-header-hover-frame! paint
                           #'screen/render-live-bubble-frame! paint
                           #'screen/render-scroll-frame! paint
                           #'screen/render-frame! paint}
            #(tel/with-signals true
                               (mapv (fn [path]
                                       (#'screen/paint-frame! nil path 80 30 db 0 :old-layout))
                                     paths)))

          frames
          (filter #(= ::screen/slow-frame (:id %)) signals)]

      (expect (nil? error))
      (expect (= [[:old-layout false] [:old-layout false] [:old-layout false] [:new-layout true]
                  [:new-layout true] [:new-layout true]]
                 value))
      (expect (= (mapv name paths) (mapv #(get-in % [:data :path]) frames)))
      (expect (= (zipmap (map name paths) (repeat 1)) (:by-path @trend)))
      (expect (every? #(true? (get-in % [:data :loading?])) frames))
      (expect (every? #(true? (get-in % [:data :scroll-animating?])) frames))
      (expect (= 20 (get-in (first frames) [:data :scroll-desired])))
      (expect (not (str/includes? (pr-str (map :data frames)) "private-sentinel")))))
  (it "the real input painter separates setup, paint and refresh without laying out history"
      (let [{:keys [screen terminal]}
            (term/virtual-screen)

            db
            {:input (input/paste-text (input/empty-input) "private-sentinel")
             :messages []
             :loading? false
             :scroll scroll/follow}]

        (try (let [{:keys [error signals]}
                   (with-redefs-fn {#'screen/slow-live-frame-threshold-ms 0
                                    #'screen/frame-trend-state (atom nil)
                                    #'virtual/layout (fn [& _]
                                                       (throw (ex-info "unexpected layout" {})))}
                     #(tel/with-signals true (#'screen/paint-frame! screen :input 80 30 db 0 nil)))

                   data
                   (:data (first (filter #(= ::screen/slow-frame (:id %)) signals)))]

               (expect (nil? error))
               (expect (= "input" (:path data)))
               (expect (false? (:loading? data)))
               (expect (every? number? (map data [:total-ms :setup-ms :paint-ms :refresh-ms])))
               (expect (some #(str/includes? % "private-sentinel") (term/grid terminal)))
               (expect (not (str/includes? (pr-str data) "private-sentinel"))))
             (finally (.close ^TerminalScreen screen)))))
  (it "ordinary-key handling is measured, while idle waits and command dwell are excluded"
      (let [pending
            (volatile! nil)

            db
            {:input {:lines ["private-sentinel"]}}

            {:keys [signals error]}
            (tel/with-signals true
                              (do (#'screen/begin-input-timing! pending (term/keystroke \z) db)
                                  (expect (= "Character" (first @pending)))
                                  ;; Inject elapsed time instead of sleeping or depending on scheduler speed.
                                  (vreset! pending ["Character" (- (System/nanoTime) 150000000)])
                                  (#'screen/finish-input-timing! pending db)
                                  (#'screen/finish-input-timing! pending db)
                                  (doseq [key [nil (KeyStroke. KeyType/Enter)
                                               (KeyStroke. \x true false)]]
                                    (#'screen/begin-input-timing! pending key db)
                                    (expect (nil? @pending)))))]

        (expect (nil? error))
        (expect (= 1 (count signals)))
        (expect (= :handle (get-in (first signals) [:data :phase])))
        (expect (not (str/includes? (pr-str (map :data signals)) "private-sentinel")))))
  ;; Field logs showed 10-14 s "slow TUI input handle" warnings: `?` in the
  ;; focused sidebar opens a modal menu, and the human's reading time was timed.
  (it "a key for the focused sidebar starts no input timer"
      (let [pending (volatile! nil)]
        (#'screen/begin-input-timing!
         pending
         (term/keystroke \?)
         {:project-sidebar {:open? true :focused? true}})
        (expect (nil? @pending))))
  (it "polling logs no key payload and preserves the coalescer's actual event"
      (let [{:keys [screen terminal]}
            (term/virtual-screen)

            key
            (term/keystroke \z)]

        (try (.addInput ^DefaultVirtualTerminal terminal key)
             (let [{:keys [value signals error]}
                   (with-redefs-fn {#'screen/slow-input-threshold-ms 0}
                     #(tel/with-signals true
                                        (#'screen/read-chat-input!
                                         screen
                                         (com.googlecode.lanterna.input.InputCoalescer.))))]
               (expect (nil? error))
               (expect (= key value))
               (expect (= :poll (get-in (first signals) [:data :phase])))
               (expect (= "Character" (get-in (first signals) [:data :key-type])))
               (expect (not (contains? (:data (first signals)) :character))))
             (finally (.close ^TerminalScreen screen)))))
  (it "quiet frames do not log; a slow refresh does, and the trend is rate limited"
      (let [trend
            (atom nil)

            {:keys [signals error]}
            (with-redefs-fn {#'screen/frame-trend-state trend
                             #'screen/frame-trend-interval-ms Long/MAX_VALUE}
              #(tel/with-signals true
                                 (do (#'screen/log-slow-frame! {:total-ms 1 :refresh-ms 0} {})
                                     (#'screen/log-slow-frame! {:total-ms 25 :refresh-ms 25} {})
                                     (#'screen/record-frame! "input" 1 {})
                                     (#'screen/record-frame! "input" 2 {}))))]

        (expect (nil? error))
        (expect (= [::screen/slow-frame] (mapv :id signals)))
        (expect (= 2 (:frames @trend)))
        (swap! trend assoc :since-ms 0)
        (let [sig (with-redefs-fn {#'screen/frame-trend-state trend}
                    #(tel/with-signal true (#'screen/record-frame! "input" 3 {:loading? false})))]
          (expect (= ::screen/frame-trend (:id sig)))
          (expect (= 2 (get-in sig [:data :frames])))
          (expect (false? (get-in sig [:data :current-state :loading?])))))))

(defdescribe
  renderer-router-refresh-test
  (it
    "typing and scrolling repaint while the footer's gateway request is blocked"
    (let [{:keys [screen terminal]}
          (term/virtual-screen)

          entered
          (promise)

          release
          (promise)

          cache
          (atom {:at 0 :rows []})

          calls
          (atom 0)

          text
          (str/join "\n" (map #(str "history row " %) (range 60)))

          db
          {:input (input/empty-input)
           :messages
           [{:role :user :text text :content [{"id" "history" "type" "prose" "markdown" text}]}]
           :loading? false
           :scroll scroll/follow}]

      (try
        (with-redefs-fn {#'vis/router-cache* cache
                         #'vis/router (fn [& _]
                                        (swap! calls inc)
                                        (deliver entered true)
                                        @release
                                        [])
                         #'screen/slash-suggestions-for-db (constantly [])
                         #'state/app-db (atom db)}
          (fn []
            (let [painted (future (let [[layout _]
                                        (#'screen/paint-frame! screen :full 80 30 db 0 nil)
                                        typed (assoc db
                                                :layout layout
                                                :input (input/paste-text (input/empty-input)
                                                                         "typing fixture"))]

                                    (#'screen/paint-frame! screen :input 80 30 typed 0 layout)
                                    (let [[scrolled _] (#'screen/paint-frame!
                                                        screen
                                                        :scroll
                                                        80
                                                        30
                                                        (assoc typed :scroll (scroll/parked 0))
                                                        0
                                                        layout)]
                                      {:painted? true :offset (:eff-scroll scrolled)})))]
              (try (expect (= true (deref entered 5000 ::timeout)))
                   (expect (= {:painted? true :offset 0} (deref painted 2000 ::blocked)))
                   (expect (= 1 @calls))
                   (expect (not (realized? release)))
                   (expect (some #(str/includes? % "typing fixture") (term/grid terminal)))
                   (finally (deliver release true)
                            (deref painted 5000 ::timeout)
                            (expect (await-pred #(not (:refreshing? @cache)) 5000)))))))
        (finally (.close ^TerminalScreen screen))))))

(defdescribe
  input-only-fast-path-test
  (it "keeps a keystroke in a session view on the input-only frame"
      ;; Perf report: each chat keystroke painted a full frame (about 10 ms). The input
      ;; reducer rebuilt `:attachments`, and the draft mirror changed `:session-drafts`.
      (let [cols
            80

            type-into
            (fn [db text]
              (let [handler (:fn (get @@#'state/event-registry :update-input))]
                (#'state/finalize-db
                 (handler db [:update-input (input/paste-text (input/empty-input) text)]))))

            base
            (type-into {:active-tab-id :tab-1
                        :tabs [{:id :tab-1 :session-id "s" :active? true}]
                        :session {:id "s"}
                        :attachments []
                        :messages []
                        :loading? false}
                       "hel")

            typed
            (type-into base "hell")]

        (expect (= "hell" (get-in typed [:session-drafts "s" :input :lines 0])))
        (expect (true? (boolean (input-only-change? base typed cols))))
        (expect (false? (boolean (input-only-change? base
                                                     (assoc-in typed [:session-drafts "t"] {})
                                                     cols))))))
  (it "classifies a same-height input edit as an input-only frame"
      (let [cols
            80

            base
            {:input {:lines ["hello"]} :scroll nil :messages [] :loading? false}

            typed
            (assoc base :input {:lines ["hello world"]})]

        (expect (true? (boolean (input-only-change? base typed cols))))))
  (it "falls through around inline suggestion triggers so stale picker rows clear"
      (let [cols
            80

            base
            {:input {:lines ["open @src"]} :scroll nil :messages [] :loading? false}

            file-complete
            (assoc base :input {:lines ["open @src "]})

            slash-base
            {:input {:lines ["/new-tab"]} :scroll nil :messages [] :loading? false}

            slash-complete
            (assoc slash-base :input {:lines ["/new-tab "]})]

        (expect (false? (boolean (input-only-change? base file-complete cols))))
        (expect (false? (boolean (input-only-change? slash-base slash-complete cols))))))
  (it "falls through to the full painter when the input box height changes"
      ;; A keystroke that wraps the input to a new visual row resizes the
      ;; transcript band (input-box-h feeds inner-h), so the fast path MUST NOT
      ;; fire — the transcript needs a real re-layout.
      (let [cols
            80

            base
            {:input {:lines ["hi"]} :scroll nil :messages [] :loading? false}

            wrapped
            (assoc base :input {:lines [(apply str (repeat 400 "x"))]})]

        (expect (false? (boolean (input-only-change? base wrapped cols))))))
  (it "falls through when any non-input key differs"
      (let [cols
            80

            base
            {:input {:lines ["a"]} :scroll nil :messages [] :loading? false}

            edited
            (assoc base
              :input {:lines ["ab"]}
              :messages [{:role :user}])]

        (expect (false? (boolean (input-only-change? base edited cols))))))
  (it "falls through while loading (the live bubble grows)"
      (let [cols
            80

            base
            {:input {:lines ["a"]} :scroll nil :messages [] :loading? false}

            edited
            (assoc base
              :input {:lines ["ab"]}
              :loading? true)]

        (expect (false? (boolean (input-only-change? base edited cols))))))
  (it "falls through while a mouse selection / overlay / find bar is active"
      (let [cols
            80

            base
            {:input {:lines ["a"]} :scroll nil :messages [] :loading? false}

            edited
            {:input {:lines ["ab"]} :scroll nil :messages [] :loading? false}]

        (expect (false? (boolean
                          (input-only-change? base (assoc edited :mouse-selection {:x 1}) cols))))
        (expect (false? (boolean (input-only-change? base (assoc edited :tasks-open? true) cols))))
        (expect (false? (boolean (input-only-change? base (assoc edited :help-open? true) cols))))
        (expect (false? (boolean (input-only-change? base
                                                     (assoc-in edited [:search :active?] true)
                                                     cols))))))
  (it "needs a real input change and a previous frame"
      (let [cols
            80

            base
            {:input {:lines ["a"]} :scroll nil :messages [] :loading? false}]

        (expect (false? (boolean (input-only-change? base base cols))))
        (expect (false? (boolean (input-only-change? nil base cols)))))))

(defdescribe
  render-loop-decomposition-test
  "Pins the pure helpers extracted from `render-loop!` — the frame-path
   decision that caused the streaming CPU spin, now testable in isolation."
  (it "choose-frame-path picks the cheapest path; earlier (cheaper) paths win ties"
      (expect (= :full (choose-frame-path {})))
      (expect (= :header-hover (choose-frame-path {:header-hover-only? true :partial-live? true})))
      (expect (= :partial-live (choose-frame-path {:partial-live? true :scroll-frame? true})))
      (expect (= :header-spinner
                 (choose-frame-path {:header-spinner-only? true :scroll-frame? true})))
      (expect (= :scroll (choose-frame-path {:scroll-frame? true :input-only? true})))
      (expect (= :input (choose-frame-path {:input-only? true}))))
  (it "park-wait-ms drops to the spinner cadence while loading, idle cap otherwise"
      (expect (= spinner-tick-ms (park-wait-ms {} true 0)))
      (expect (= 250 (park-wait-ms {} false 0))))
  (it "park-wait-ms sleeps only the rest of the scroll ease tick"
      ;; User report: Evaluate Clojure rows scrolled slowly. A full 16 ms park
      ;; after each painted ease frame cut the ease from 60 to about 24 fps.
      (let [easing {:layout {:total-h 100 :inner-h 10} :scroll {:mode :at :offset 10 :pos 40}}]
        (expect (= 4 (park-wait-ms easing false 12)))
        ;; `.wait` with 0 never wakes, so an overdue tick parks for 1 ms.
        (expect (= 1 (park-wait-ms easing false 40)))))
  (it "frame-change-flags takes NO cheap path while recovering from a dialog block"
      (let [flags (frame-change-flags {:last-db {}
                                       :db {}
                                       :last-layout {:total-h 10 :inner-h 5}
                                       :last-hover nil
                                       :current-hover nil
                                       :cols 80
                                       :same-size? true
                                       :animate? false
                                       :loading? false
                                       :scroll-anim? false
                                       :overlay-open? false
                                       :was-blocked? true})]
        (expect (every? false? (map boolean (vals flags)))))))

(defdescribe tab-order-persistence-test
             (it "persists through one adopt-and-reorder call without listing or assigning tabs"
                 (let [pid
                       (random-uuid)

                       ids
                       [(random-uuid) (random-uuid)]

                       calls
                       (atom [])]

                   (with-redefs [vis/gateway-list-sessions
                                 (fn [& _]
                                   (swap! calls conj :list))

                                 vis/gateway-assign-project!
                                 (fn [& _]
                                   (swap! calls conj :assign))

                                 vis/gateway-reorder-project-sessions!
                                 (fn [actual-pid actual-ids]
                                   (swap! calls conj [:reorder actual-pid actual-ids]))]

                     ((deref #'screen/persist-tabs-order!) pid ids))
                   (expect (= [[:reorder pid ids]] @calls)))))

(defdescribe new-session-runtime-launch-test
  (it "applies the launch runtime only to new sessions"
      (expect (= {:runtime-id "fixture"}
                 (launch-session-options (parse-args ["--runtime" "fixture" "--resume"]) {})))
      (expect (= {:runtime-id "python"}
                 (launch-session-options {:runtime "python"} {"VIS_RUNTIME" "fixture"})))
      (expect (= {:runtime-id "fixture"}
                 (launch-session-options {} {"VIS_RUNTIME" "fixture"})))
      (expect (= {:runtime-id "local-runtime"}
                 (launch-session-options {:runtime "local-runtime"} {})))
      (expect (user-error? #(launch-session-options {:runtime "Local_runtime"} {})))))

;; Regression, this Vis session (paraphrased: a new session that the user starts from a
;; session in a project must open in that same project): Ctrl+N filed the new session in
;; the project that was active in the rail, not in the project of the session.
(defdescribe
  new-session-joins-source-project-test
  (let [db
        {:active-project-id "other"
         :active-tab-id :tab-1
         :tabs [{:id :tab-1 :project-id "other"}]
         :workspace/root "/work/source"
         :project-sidebar {:items [{"id" "p1" "workspace_root" "/work/p1"}]}}

        resolve
        (deref #'screen/new-session-place)]

    (it "files the session in the project of the session it started from"
        (let [calls (atom [])]
          (with-redefs [vis/gateway-soul (fn [sid]
                                           (swap! calls conj [:soul sid])
                                           {"id" sid "project_id" "p1"})
                        chat/make-session (fn [_ opts]
                                            (swap! calls conj [:create opts])
                                            {:id "new" :history []})
                        vis/gateway-assign-project! (fn [id pid]
                                                      (swap! calls conj [:assign id pid]))]

            (expect (= {:id "new" :history [] :group-id nil :project-id "p1"}
                       ((deref #'screen/create-tab-session!) {} db nil "source")))
            (expect (= [[:soul "source"] [:create {:root "/work/p1" :group-id nil}]
                        [:assign "new" "p1"]]
                       @calls)))))
    ;; Regression, this Vis session (paraphrased: C-x n in a session inside a group must
    ;; start the new session in that same group): the new session was filed loose.
    (it "starts the selected runtime in the group of the session it started from"
        (let [calls (atom [])]
          (with-redefs [vis/gateway-soul (fn [sid]
                                           (swap! calls conj [:soul sid])
                                           {"id" sid "project_id" "p1" "group_id" "g7"})
                        chat/make-session (fn [_ opts]
                                            (swap! calls conj [:create opts])
                                            {:id "new" :history []})
                        vis/gateway-assign-project! (fn [id pid]
                                                      (swap! calls conj [:assign id pid]))]

            (expect (= {:id "new" :history [] :group-id "g7" :project-id nil}
                       ((deref #'screen/create-tab-session!) {} db {:runtime-id "fixture"} "source")))
            (expect (= [[:soul "source"] [:create {:root "/work/source" :group-id "g7" :runtime-id "fixture"}]] @calls)
                    "The group carries its project, so nothing assigns one")
            (reset! calls [])
            (expect (= {:group-id nil :project-id "x"} (resolve db {:project-id "x"} "source")))
            (expect (= {:group-id nil :project-id "p1"} (resolve db {:root "/work/p1"} "source")))
            (expect (= [[:soul "source"]] @calls)
                    "An explicit project or root starts a loose session"))))
    (it "keeps a group's project, an explicit project and the tab fallback"
        (let [souls (atom [])]
          (with-redefs [vis/gateway-soul (fn [sid]
                                           (swap! souls conj sid)
                                           {"id" sid})]
            (expect (= {:group-id "g1" :project-id nil} (resolve db {:group-id "g1"} "source")))
            (expect (= {:group-id nil :project-id "x"} (resolve db {:project-id "x"} "source")))
            (expect (empty? @souls) "A group or an explicit project needs no lookup")
            (expect (= {:group-id nil :project-id "other"} (resolve db nil "source"))
                    "A session without a project keeps the tab's project"))))))

;; Regression, this Vis session (paraphrased: "the TUI should use the limit on the session
;; list too"): a project's tab set was found by downloading every session this gateway
;; holds and filtering the rows in this process.
(defdescribe project-tab-set-is-a-gateway-window-test
             (it "asks the gateway for one project instead of the fleet"
                 (let [pid
                       (random-uuid)

                       asked
                       (atom nil)]

                   (with-redefs [vis/gateway-list-sessions (fn [opts]
                                                             (reset! asked opts)
                                                             [{"id" "b" "project_position" 1}
                                                              {"id" "a" "project_position" 0}])]
                     (let [members ((deref #'screen/project-member-sessions) pid)]
                       (expect (= {:project-id (str pid)} @asked))
                       (expect (= ["a" "b"] (mapv #(get % "id") members))))))))

(defdescribe
  fitting-image-placements-test
  ;; Regression, this Vis session (paraphrased: "thumbnails shrink while I scroll; in a
  ;; table they must keep one width and height"): a picture that crosses an edge of the
  ;; transcript band keeps its box and shows only its visible rows.
  (let [fit
        (deref #'screen/fitting-image-placements)

        img
        {:id "turn/image/1" :path "/tmp/shot.png" :cols 40 :rows 40 :width 800 :height 800}

        band
        (fn band ([n first-idx row0] (band n first-idx row0 img)) ([n first-idx row0 img]
                                                                   (mapv (fn [i]
                                                                           {:row (+ (long row0) i)
                                                                            :col 2
                                                                            :img img
                                                                            :img-idx
                                                                            (+ (long first-idx) i)})
                                                                     (range n))))]

    (it "kitty: cuts a picture at the bottom edge and keeps its size"
        (with-redefs [timg/images-protocol (constantly :kitty)]
          (let [[{:keys [row img]}] (fit (band 10 0 5) 0 15)]
            (expect (= 5 row))
            (expect (= [40 40 0 30] ((juxt :rows :cols :crop-top :crop-bottom) img))))))
    (it "kitty: cuts a picture scrolled into at the top edge and keeps its size"
        (with-redefs [timg/images-protocol (constantly :kitty)]
          (let [[{:keys [row img]}] (fit (band 20 20 0) 0 30)]
            (expect (= 0 row))
            (expect (= [40 40 20 0] ((juxt :rows :cols :crop-top :crop-bottom) img))))))
    (it "iterm2: shows the visible rows as a source view at the same scale"
        (with-redefs [timg/images-protocol (constantly :iterm2)]
          (let [bottom (:img (first (fit (band 10 0 5) 0 15)))
                scrolled (:img (first (fit (band 20 20 0) 0 30)))]

            (expect (= [10 40 {:x 0 :y 0 :w 800 :h 200}] ((juxt :rows :cols :view) bottom)))
            (expect (= [20 40 {:x 0 :y 400 :w 800 :h 400}] ((juxt :rows :cols :view) scrolled)))
            (expect (not= (:id bottom) (:id scrolled)) "each slice is its own upload"))))
    (it "iterm2: cuts a cropped thumbnail inside its own view"
        (with-redefs [timg/images-protocol (constantly :iterm2)]
          (let [cropped (assoc img :view {:x 100 :y 0 :w 600 :h 800})]
            (expect (= {:x 100 :y 200 :w 600 :h 200}
                       (:view (:img (first (fit (band 10 10 0 cropped) 0 10)))))))))
    (it "drops a cut picture of unknown size until it is whole on screen"
        (with-redefs [timg/images-protocol (constantly :iterm2)]
          (expect (empty? (fit (band 10 0 5 (dissoc img :width :height)) 0 15)))))))

(defdescribe
  kitty-multiple-image-placement-test
  ;; #257: every rendered region needs independent placement ownership, including
  ;; two occurrences of the same file. Scrolling must remove only the old region.
  (it
    "places two regions independently and preserves the second while scrolling"
    (doseq [second-path ["/tmp/second.png" "/tmp/first.png"]]
      (let [image-state (atom {:transmits {} :order [] :placed #{} :next-id 1})
            first-region {:row 2
                          :col 3
                          :img {:id "turn/image/1"
                                :path "/tmp/first.png"
                                :mime "image/png"
                                :cols 10
                                :rows 6
                                :width 100
                                :height 120}}
            second-region {:row 10
                           :col 3
                           :img (assoc (:img first-region)
                                  :id "turn/image/2"
                                  :path second-path)}
            emit (fn [regions]
                   (let [sb (StringBuilder.)]
                     (#'screen/emit-kitty-images! sb regions)
                     (str sb)))
            placements (fn [s]
                         (mapv rest (re-seq #"a=p,i=(\d+),p=(\d+)" s)))]

        (with-redefs [screen/kitty-image-state image-state
                      timg/kitty-png-ready (fn [_ _ _ _]
                                             {:data "AAAA" :w 100 :h 120})]

          (let [initial (emit [first-region second-region])
                pairs (placements initial)
                [first-id first-placement] (first pairs)
                second-pair (second pairs)
                scrolled (emit [(assoc second-region :row 2)])
                returned (emit [first-region second-region])]

            (expect (= 2 (count pairs)))
            (expect (= 2 (count (set (map second pairs)))))
            (expect (= [second-pair] (placements scrolled)))
            (expect (str/includes? scrolled
                                   (str "a=d,d=i,i=" first-id ",p=" first-placement ",q=2")))
            (expect (not (str/includes? scrolled "a=t")))
            (expect (= pairs (placements returned)))
            (expect (not (str/includes? returned "a=t")))
            (with-redefs [screen/kitty-max-transmits 1]
              (expect (not (str/includes? (emit [first-region second-region]) "d=I")))
              (let [pruned (emit [second-region])]
                (expect (str/includes? pruned (str "a=d,d=I,i=" first-id ",q=2")))
                (expect (not (str/includes? pruned (str "a=d,d=I,i=" (first second-pair) ",q=2"))))
                (expect (= 1 (count (:transmits @image-state))))))))))))

;; A picture that came into view was decoded and scaled in the frame that showed it.
;; One large screenshot held a scroll frame for more than 100 ms.
(defdescribe
  kitty-picture-preparation-test
  (let [run (fn [png check]
              (let [region {:row 2
                            :col 3
                            :img {:id "turn/image/1"
                                  :path (str "/tmp/vis-prepare-" (random-uuid) ".png")
                                  :mime "image/png"
                                  :cols 10
                                  :rows 6
                                  :width 100
                                  :height 120}}
                    threads (atom [])
                    asked (promise)
                    dispatch state/dispatch
                    wire (java.io.ByteArrayOutputStream.)
                    paint (fn [row]
                            (.reset wire)
                            (#'screen/paint-terminal-images! [(assoc region :row row)])
                            (.toString wire "UTF-8"))
                    paint-modal (fn []
                                  (.reset wire)
                                  (with-redefs [screen/modal-images (atom {:kept [] :own [region]})]
                                    (#'screen/paint-modal-images!))
                                  (.toString wire "UTF-8"))
                    paint-band (fn [band-top]
                                 (.reset wire)
                                 (with-redefs [screen/last-image-regions (atom [region])]
                                   (#'screen/clip-terminal-images-to-band! band-top))
                                 (.toString wire "UTF-8"))]

                (with-redefs [screen/kitty-image-state
                              (atom {:transmits {} :order [] :placed #{} :next-id 1})
                              screen/image-paint-state (atom nil)
                              screen/last-image-regions (atom [])
                              vis/tty-out (delay wire)
                              timg/images-protocol (constantly :kitty)
                              timg/kitty-png (fn [_ _ _]
                                               (swap! threads conj (Thread/currentThread))
                                               png)
                              state/dispatch (fn [event]
                                               (deliver asked event))]

                  (check {:paint paint
                          :paint-modal paint-modal
                          :paint-band paint-band
                          :threads threads
                          :asked asked
                          :dispatch dispatch}))))]
    (it "prepares a new picture off the painting thread and uploads it in a later frame"
        (run {:data "AAAA" :w 100 :h 120}
             (fn [{:keys [paint threads asked]}]
               (let [first-frame (paint 2)
                     event (deref asked 5000 :no-frame)
                     second-frame (paint 2)]

                 (expect (not (str/includes? first-frame "a=t")))
                 (expect (= :bump-render-version (first event)))
                 (expect (= 1 (count @threads)))
                 (expect (not= (Thread/currentThread) (first @threads)))
                 (expect (str/includes? second-frame "a=t"))
                 (expect (str/includes? second-frame "a=p"))))))
    ;; Regression: while a turn ran, the frame that the worker asked for was a live tick.
    ;; A live tick paints no pictures, so the box stayed empty until the next scroll.
    (it "asks for a frame that paints pictures while a turn runs"
        (run {:data "AAAA" :w 100 :h 120}
             (fn [{:keys [paint asked dispatch]}]
               (paint 2)
               (let [event (deref asked 5000 :no-frame)
                     db (atom {})
                     path (fn [last-db]
                            (choose-frame-path (frame-change-flags {:last-db last-db
                                                                    :db @db
                                                                    :last-layout {:total-h 10
                                                                                  :inner-h 5}
                                                                    :same-size? true
                                                                    :cols 80})))]

                 (with-redefs [state/app-db db]
                   (dispatch event))
                 (with-redefs-fn {#'screen/force-full-frame? (delay false)
                                  #'screen/partial-live-frame? (constantly true)}
                   #(do (expect (= :full (path {}))) (expect (= :partial-live (path @db)))))))))
    (it "prepares a file without a picture one time while its box scrolls"
        (run nil
             (fn [{:keys [paint threads asked]}]
               (paint 2)
               ;; The worker asks for a frame after the failed request too.
               (deref asked 5000 :no-frame)
               (dotimes [row 5]
                 (paint (+ 3 row)))
               (expect (= 1 (count @threads))))))
    ;; No frame follows the paint of a modal, so a picture that is not ready stays away.
    (it "uploads the picture of a modal in the paint that shows it"
        (run {:data "AAAA" :w 100 :h 120}
             (fn [{:keys [paint-modal]}]
               (let [shown (paint-modal)]
                 (expect (str/includes? shown "a=t"))
                 (expect (str/includes? shown "a=p"))))))
    ;; The C-x band holds the draw lock while it is open, so no frame follows its paint.
    (it "uploads the picture above a band in the paint that opens the band"
        (run {:data "AAAA" :w 100 :h 120}
             (fn [{:keys [paint-band]}]
               (let [shown (paint-band 20)]
                 (expect (str/includes? shown "a=t"))
                 (expect (str/includes? shown "a=p"))))))))

;; Regression, reported bug: dropping a picture into a turn and letting the view
;; auto-scroll to the bottom tore the drawing off its frame — it kept the screen
;; row it already had, so it slid downward out of its box and over the chrome
;; below. The 80ms live tick repaints the WHOLE messages band whenever
;; auto-bottom follow shifts `eff-scroll`, but it never re-placed the terminal
;; graphics, which no cell repaint can move: every picture stayed pinned to the
;; row the last FULL frame gave it while its reserved box scrolled out from
;; under it.
(defdescribe
  live-frame-image-placement-test
  (let [fence
        (str "\n````vis-image\n" "[Image #1: shot.png]\n"
             "/tmp/shot.png\n" "image/png\n"
             "800x100\n" "12 kB\n````\n")

        db
        {:messages
         [{:role :user :text (str "look at this" fence) :timestamp (java.util.Date. 2000000)}
          {:role :assistant :text "streaming" :timestamp (java.util.Date. 2000001)}]
         :input {:lines [""] :crow 0 :ccol 0}
         :progress {:iterations [{:thinking "t"}]}
         :loading? true
         :settings {}
         :session {:id "s1"}}

        ;; One live tick against a real virtual terminal: what the tick
        ;; handed the graphics painter, and where the card's file row the
        ;; picture hangs under actually landed on screen.
        live-tick!
        (fn [previous-layout]
          (let [{terminal :terminal ^TerminalScreen scr :screen}
                (term/virtual-screen)

                painted
                (atom :never-called)]

            (virtual/invalidate-heights!)
            (with-redefs [timg/graphical-terminal?
                          (constantly true)

                          timg/images-protocol
                          (constantly :kitty)

                          screen/paint-terminal-images!
                          (fn [regions]
                            (reset! painted (vec regions)))]

              (let [layout
                    ((deref #'screen/render-live-bubble-frame!) scr 80 30 db 1000 previous-layout)]
                (.refresh scr)
                {:painted @painted
                 :layout layout
                 :caption-row (first (keep-indexed (fn [i line]
                                                     (when (str/includes? line "shot.png") i))
                                                   (term/grid terminal)))}))))]

    (it "a follow-mode tick re-places the picture on the rows it just painted"
        (let [{:keys [painted caption-row]}
              (live-tick! {:eff-scroll 99 :cols 80 :rows 30})

              placement
              (first painted)]

          (expect (some? caption-row))
          (expect (= 1 (count painted)))
          ;; The thumbnail opens on the row of its file name, as this very tick painted
          ;; it, not where the last full frame left it.
          (expect (= (long caption-row) (long (:row placement))))
          (expect (pos? (long (:rows (:img placement)))))
          (expect (= "/tmp/shot.png" (:path (:img placement))))))
    (it "a tick that did not shift the transcript leaves the graphics layer alone"
        ;; The cheap live-band path repaints no image row, so an empty
        ;; placement set there would delete every picture on screen.
        (let [settled
              (:layout (live-tick! {:eff-scroll 99 :cols 80 :rows 30}))

              {:keys [painted]}
              (live-tick! settled)]

          (expect (= :never-called painted))))))

;; Regression: pressing C-x made every inline image in the transcript disappear.
;; The C-x hydra went through the MODAL `with-dialog-lock`, which deletes the
;; whole Kitty graphics layer so a full-screen dialog is the top surface; a band
;; only ever covers the rows it paints.
(defdescribe
  images-above-band-test
  (let [above
        (deref #'screen/images-above-band)

        region
        (fn [row rows]
          {:row row :col 2 :img {:path "/tmp/shot.png" :cols 10 :rows rows}})]

    (it "keeps every picture whose box ends above the band's first row"
        (expect (= [(region 2 5)] (above [(region 2 5) (region 12 5)] 12))))
    (it "drops a picture that starts in the band, or that it cannot cut"
        (expect (= [] (above [(region 12 1) (region 13 4)] 12)))
        ;; Without a pixel size, another protocol cannot cut a picture.
        (with-redefs [timg/images-protocol (constantly :iterm2)]
          (expect (= [] (above [(region 10 4)] 12)))))
    ;; User report: the picture that the C-x band partly covered vanished
    ;; while the band was open. Its rows above the band stay on screen.
    (it "keeps the rows above the band of a picture that reaches into it"
        (with-redefs [timg/images-protocol (constantly :kitty)]
          (expect (= [{:row 10
                       :col 2
                       :img {:path "/tmp/shot.png" :cols 10 :rows 4 :crop-top 0 :crop-bottom 2}}]
                     (above [(region 10 4)] 12)))
          (expect (= [1 1]
                     (-> (above [(assoc-in (region 10 4) [:img :crop-top] 1)] 12)
                         first
                         :img
                         ((juxt :crop-top :crop-bottom))))))
        (with-redefs [timg/images-protocol (constantly :iterm2)]
          (let [[kept] (above [(update (region 10 4) :img assoc :width 40 :height 80)] 12)]
            (expect (= 2 (get-in kept [:img :rows])))
            (expect (= {:x 0 :y 0 :w 40 :h 40} (get-in kept [:img :view]))))))
    (it "every C-x band's top row leaves room for the transcript above it"
        (let [db {:layout {:cols 100 :rows 30 :messages-top 1 :input-h 3}
                  :messages [{:role :user}]
                  :codex-session? true
                  :has-images? true
                  :graphical-terminal? true}]
          ;; A band must not measure tall enough to reach the header and
          ;; swallow every picture on screen.
          (doseq [spec (cons (keymap/prefix-spec db)
                             (keep #(when (keymap/prefix-group-for (:key %))
                                      (keymap/prefix-spec db (:id %)))
                                   keymap/prefix-groups))]
            (let [top ((deref #'screen/band-top-row) db spec)]
              ;; The whole picture of rows 3 to 6 stays above the band.
              (expect (> (long top) 7) (:title spec))
              (expect (= [(region 3 4)] (above [(region 3 4)] top)) (:title spec))))))))

;; Regression: a modal hid every transcript picture, also a thumbnail far away from the
;; modal box. A modal now hides only the pictures that it covers.
(defdescribe
  modal-keeps-uncovered-images-test
  (let [clear
        {:row 2 :col 2 :img {:id "clear" :path "/tmp/clear.png" :cols 10 :rows 4}}

        covered
        {:row 28 :col 55 :img {:id "covered" :path "/tmp/covered.png" :cols 10 :rows 4}}

        ;; The graphics layer while the modal is open, and after it closed.
        layer-in-modal
        (fn [dialog!]
          (let [seen (atom :never)]
            (with-redefs [timg/images-protocol (constantly :html)]
              (reset! @#'screen/last-image-regions [clear covered])
              (let [capture (cap/capture! {:cols 120
                                           :rows 60
                                           :keys [\r :esc]
                                           :paint! (fn [{:keys [screen]}]
                                                     (#'screen/with-dialog-lock
                                                      #(dialog!
                                                         screen
                                                         (fn []
                                                           (reset! seen
                                                             @@#'screen/last-image-regions)))))})]
                {:error (:error capture)
                 :in-modal (mapv (comp :id :img) @seen)
                 :modal-images @@#'screen/modal-images}))))]

    (it "keeps a picture that the modal box does not cover"
        (let [{:keys [error in-modal modal-images]} (layer-in-modal (fn [screen seen!]
                                                                      (dlg/text-view-dialog!
                                                                        screen
                                                                        "Text" ["a" "b"]
                                                                        :refresh-fn (fn []
                                                                                      (seen!)
                                                                                      ["a" "b"]))))]
          (expect (nil? error))
          (expect (= ["clear"] in-modal))
          (expect (nil? modal-images) "closing the modal forgets its pictures")))
    (it "keeps every picture hidden under a modal that does not report its box"
        (let [{:keys [in-modal]} (layer-in-modal (fn [_ seen!]
                                                   (seen!)))]
          (expect (= [] in-modal))))
    (it "keeps the pictures hidden after a resize cleared the screen under the modal"
        (with-redefs [timg/images-protocol (constantly :html)]
          (reset! @#'screen/modal-images {:hidden [clear covered] :kept [] :own []})
          (#'screen/modal-footprints-changed! [[40 20 80 40]])
          (expect (= ["clear"] (mapv (comp :id :img) @@#'screen/last-image-regions)))
          (#'screen/modal-footprints-changed! :blank)
          (#'screen/modal-footprints-changed! [[40 20 80 40]])
          (expect (= [] @@#'screen/last-image-regions))
          (reset! @#'screen/modal-images nil)))
    (it "a box that touches one cell of a picture hides it"
        (let [clear-of (deref #'screen/images-clear-of)]
          (expect (= [] (clear-of [clear] [[11 5 20 9]])))
          (expect (= [clear] (clear-of [clear] [[12 5 20 9]])))
          (expect (= [clear] (clear-of [clear] [[2 6 20 9]])))))))

;; User report: rows of the slash menu stayed around Settings after `/settings`. The
;; dialog took the draw lock before the render thread painted the completed command.
(defdescribe
  dialog-opens-over-the-newest-frame-test
  (let [db
        {:session {:id "due-frame"}
         :workspace {}
         :messages []
         :scroll scroll/follow
         :input (#'screen/input-state-from-text "/set")
         :settings {}
         :pending-sends []
         :detail-expansions {}
         :live-views []
         :loading? false
         :cancelling? false
         :progress nil
         :channel-status {}
         :tabs []
         :tab-locals {}
         :slash-command-index 0
         :render-version 0}

        menu-row?
        (fn [grid]
          (boolean (some #(str/includes? % "Slash commands") grid)))

        ;; The screen rows before the command is complete, and under the dialog that
        ;; `open!` opens after it is complete.
        rows-under-dialog
        (fn [open!]
          (virtual/invalidate-heights!)
          (render/invalidate-cache!)
          (let [before
                (atom nil)

                under
                (atom nil)]

            (with-redefs [state/app-db
                          (atom db)

                          timg/images-protocol
                          (constantly nil)]

              (try (cap/capture!
                     {:cols 100
                      :rows 30
                      :paint! (fn [{:keys [terminal screen]}]
                                (let [grid! (fn []
                                              (.refresh ^TerminalScreen screen)
                                              (term/grid terminal))]
                                  ;; The render thread painted the menu of `/set`.
                                  (#'screen/render-frame! screen 100 30 @state/app-db 1000)
                                  (reset! @#'screen/painted-frame {:screen screen
                                                                   :version (:render-version
                                                                              @state/app-db)})
                                  (reset! before (grid!))
                                  ;; Enter completed the command: a frame without the menu is due.
                                  (state/dispatch [:update-input
                                                   (#'screen/input-state-from-text "/settings ")])
                                  (open! screen #(reset! under (grid!)))))})
                   (finally (reset! @#'screen/painted-frame nil))))
            {:before @before :under @under}))]

    (it "paints the frame that was due before the dialog opens"
        (let [{:keys [before under]} (rows-under-dialog (fn [_ seen!]
                                                          (#'screen/with-dialog-lock seen!)))]
          (expect (menu-row? before))
          (expect (some? under))
          (expect (not (menu-row? under)))))
    (it "keeps an open dialog under a dialog that opens from it"
        (let [{:keys [under]} (rows-under-dialog
                                (fn [^TerminalScreen screen seen!]
                                  (#'screen/with-dialog-lock
                                   (fn []
                                     (.putString (.newTextGraphics screen) 2 2 "OUTER DIALOG")
                                     (state/dispatch [:bump-render-version])
                                     (#'screen/with-dialog-lock seen!)))))]
          (expect (some #(str/includes? % "OUTER DIALOG") under))))))

(defdescribe
  provider-limits-active-provider-test
  "The background limits poller must resolve the SAME provider the footer
   renders. When it read the gateway's stored session model first, a session
   whose local pref had just been cycled to Codex got a report stamped
   `:anthropic-coding-plan`; `footer/report-for-current-provider` drops a
   foreign-provider report, so the usage row sat on \"limits: loading…\"
   forever while the poller kept refreshing the wrong plan."
  (it "prefers the local per-session model pref over the gateway session model"
      (let [active-provider-id
            (deref #'screen/active-provider-id)

            old-db
            @state/app-db]

        (try (with-redefs [vis/gateway-session-model-cached (fn [_]
                                                              {:provider "anthropic-coding-plan"
                                                               :model "claude-opus-5"})]
               (reset! state/app-db {:session {:id "s1"}
                                     :session-model-pref {:provider "openai-codex"
                                                          :model "gpt-5.6-terra"}})
               (expect (= :openai-codex (active-provider-id)))
               (swap! state/app-db dissoc :session-model-pref)
               (expect (= :anthropic-coding-plan (active-provider-id))))
             (finally (reset! state/app-db old-db)))))
  ;; The poller sent a blocking `GET /v1/sessions/:sid/model` each time a refresh was due.
  (it "reads the session model from the cache, not the gateway"
      (let [active-provider-id
            (deref #'screen/active-provider-id)

            old-db
            @state/app-db

            reads
            (atom 0)]

        (try (with-redefs [vis/gateway-session-model
                           (fn [_]
                             (swap! reads inc)
                             nil)

                           vis/gateway-session-model-cached
                           (constantly {:provider "zai" :model "glm"})]

               (reset! state/app-db {:session {:id "s1"}})
               (expect (= :zai (active-provider-id)))
               (expect (zero? @reads)))
             (finally (reset! state/app-db old-db))))))

(defn- painted-bubble-grid
  "Paint ONE chat bubble into a virtual terminal at `start-row` and return every
   screen row as text. The click geometry under test must agree with what this
   real paint puts on screen, not with a second copy of the layout arithmetic."
  [message ^long start-row]
  (let [vt
        (term/virtual-screen)

        ^TerminalScreen scr
        (:screen vt)]

    (render/draw-chat-bubble! (.newTextGraphics scr)
                              message
                              start-row
                              render/MESSAGE_MARGIN_LEFT
                              (- 80 (long render/MESSAGE_SIDE_PAD))
                              {:viewport-top 0 :viewport-h 0})
    (.refresh scr)
    (term/grid (:terminal vt))))

;; Regression, reported bug: with a live turn on screen, clicking an UNCOLLAPSED
;; disclosure to copy just that block copied the WHOLE assistant bubble instead.
;; `disclosure-copy-regions` mapped content line `i` to `text-top + top + i`,
;; but `render/draw-chat-bubble!` paints it one row lower - under the
;; role/timestamp row. Every per-block target therefore sat one row too high:
;; the summary row was claimed by the block below it and the block's LAST body
;; row was claimed by nobody, so a click there fell through to the whole-bubble
;; copy region. Short streaming blocks are mostly "last row", which is why a
;; live turn made it constant.
(defdescribe
  disclosure-copy-region-geometry-test
  (it
    "expanded-disclosure copy targets sit on the rows the painter draws"
    (let [text-top
          3

          top
          2

          node-id
          "thinking:i1:reasoning"

          block
          {:kind :copy-block-body :node-id node-id :text "why one\nwhy two"}

          message
          {:role :assistant
           :prewrapped-lines ["▾ REASONING" "why one" "why two"]
           :line-meta [nil block block]}

          grid
          (painted-bubble-grid message (+ text-top top))

          row-of
          (fn [needle]
            (first (keep-indexed (fn [i line]
                                   (when (str/includes? line needle) i))
                                 grid)))

          summary-row
          (row-of "REASONING")

          first-body-row
          (row-of "why one")

          last-body-row
          (row-of "why two")

          regions
          (disclosure-copy-regions {:visible [{:idx 0 :top top :height 6 :projected message}]}
                                   text-top
                                   12
                                   80)

          hit-at
          (fn [row]
            (:node-id (bubble-copy-hit {:row row :col (inc (long render/MESSAGE_MARGIN_LEFT))}
                                       regions)))]

      ;; The painter really does reserve chrome above the content, so the
      ;; naive `text-top + top + i` row is the wrong one.
      (expect (= [(+ text-top top 1) (+ text-top top 2) (+ text-top top 3)]
                 [summary-row first-body-row last-body-row]))
      ;; One copy target per PAINTED body row - no more, no less.
      (expect (= [first-body-row last-body-row] (mapv :row regions)))
      ;; Both body rows copy their own block, including the last one, which
      ;; used to miss and copy the entire bubble.
      (expect (= [node-id node-id] [(hit-at first-body-row) (hit-at last-body-row)]))
      ;; And the fix did not slide the targets down onto the summary row.
      (expect (nil? (hit-at summary-row))))))

;; Regression, Vis session 15315f1b-585f-4e78-97e9-71401915d092: a short
;; THINKING band had no per-block copy target. Its one visible reasoning row was
;; therefore almost always a whole-bubble hit, copying every iteration and the
;; final answer instead of the reasoning block the user clicked.
(defdescribe
  short-thinking-copy-region-test
  (it
    "gives a short thinking row precedence over whole-assistant-bubble copy"
    (let [text-top
          3

          top
          2

          first-thinking
          "Planning UX review and code inspection"

          second-thinking
          "Searching TUI and settings commands"

          raw-message
          {:id "turn-1"
           :role :assistant
           :text "Final answer"
           :traces [{:thinking first-thinking} {:thinking second-thinking}]}

          opts
          {:session-id "sid"
           :session-turn-id "turn-1"
           ;; Thinking alone folds under a THINKING digest row; open it to reach the rows.
           :detail-expansions (into {}
                                    (for [n (range 1 3)]
                                      [["sid"
                                        (#'render/detail-node-id
                                         {:session-turn-id "turn-1"
                                          :iteration-number n
                                          :section :iteration
                                          :kind :digest})] true]))}

          payload
          (render/format-answer-with-thinking-data (:text raw-message)
                                                   (:traces raw-message)
                                                   (- 80 (long render/MESSAGE_SIDE_PAD))
                                                   {:show-thinking true :show-iterations true}
                                                   nil
                                                   false
                                                   opts)

          projected
          (assoc raw-message
            :prewrapped-lines (:lines payload)
            :line-meta (:line-meta payload))

          layout
          {:visible [{:idx 0 :top top :height 50 :projected projected}]}

          grid
          (painted-bubble-grid projected (+ text-top top))

          thinking-row
          (first (keep-indexed (fn [i line]
                                 (when (str/includes? line first-thinking) i))
                               grid))

          point
          {:row thinking-row :col (inc (long render/MESSAGE_MARGIN_LEFT))}

          disclosure-hit
          (bubble-copy-hit point (disclosure-copy-regions layout text-top 80 80))

          whole-bubble-hit
          (bubble-copy-hit point
                           (bubble-copy-regions layout
                                                [raw-message]
                                                text-top
                                                80
                                                80
                                                {:show-thinking true :show-iterations true}
                                                opts))]

      (expect (= first-thinking (:text disclosure-hit)))
      ;; The broad fallback really is the complete turn pasted in the report; the
      ;; per-thinking hit above is what must win before it.
      (expect (str/includes? (force (:text whole-bubble-hit)) second-thinking)))))

;; Regression (user report, from the TUI): ArrowUp recalled `/reload` out of the
;; input history and the slash overlay opened over the composer — and while it
;; is up the overlay OWNS ArrowUp/Down, so the next press moved ITS selection
;; instead of walking further back through the ring.
(defdescribe
  recalled-line-paints-no-slash-overlay-test
  (it "a buffer the user TYPED offers the overlay; a RECALLED one does not"
      (let [buffer
            #(reduce input/insert-char (input/empty-input) (seq %))

            ;; What ArrowUp dropped in the box — `/reload` in the report, and any
            ;; slash line the palette can answer here (a unit-test JVM carries no
            ;; engine slash registry, so match a built-in: `Search in Session`).
            recalled
            (buffer "/s")]

        (expect (seq (slash-suggestions-for-db nil {:input recalled :slash-command-index 0})))
        ;; THIS is what used to spring open over the composer and, because an open
        ;; overlay owns ArrowUp, strand the user on the entry they just recalled.
        (expect (nil? (slash-suggestions-for-db
                        nil
                        {:input recalled :slash-command-index 0 :slash-command-hidden? true}))))))

(defdescribe
  long-answer-scroll-geometry-test
  ;; Regression #244: exercise the real event/easing/paint loop, not just layout.
  (it
    "keeps the viewport near the same lines when leaving the bottom of a long answer"
    (let [message
          (fn [id text]
            {:role :assistant
             :session-turn-id id
             :text text
             :content [{"id" id "type" "prose" "markdown" text}]})

          messages
          (conj (mapv (fn [i]
                        (assoc (message (str "scroll-history-" i) (str "Answer " i))
                          :traces [{:position 0
                                    :forms [{:position 0
                                             :code "print(output)"
                                             :stdout (if (#{4 8} i)
                                                       (apply str (repeat 40000 "x"))
                                                       "Small output")
                                             :success? true}]}]))
                      (range 12))
                (message "scroll-long-answer"
                         (str/join "\n\n"
                                   (map #(str "Paragraph " % " " (apply str (repeat 100 "word ")))
                                        (range 100)))))

          db
          {:session {:id "scroll-geometry"}
           :workspace {}
           :messages messages
           :scroll scroll/follow
           :input (input/empty-input)
           :settings {}
           :pending-sends []
           :detail-expansions {}
           :live-views []
           :loading? false
           :cancelling? false
           :progress nil
           :channel-status {}
           :tabs []
           :tab-locals {}
           :slash-command-index 0
           :render-version 0}

          width
          (- 80 render/MESSAGE_SIDE_PAD)]

      (virtual/invalidate-heights!)
      (render/invalidate-cache!)
      (with-open [^TerminalScreen terminal-screen (:screen (term/virtual-screen))]
        (with-redefs [state/app-db (atom db)
                      timg/images-protocol (constantly nil)]

          (let [bottom (#'screen/render-frame! terminal-screen 80 30 @state/app-db 1000)
                last-height (render/bubble-height (virtual/project-message (peek messages)
                                                                           width
                                                                           {}
                                                                           {:session-id
                                                                            "scroll-geometry"
                                                                            :detail-expansions {}})
                                                  width)
                expected-total (+ (long (nth (:offsets bottom) (dec (count messages))))
                                  (long last-height))]

            (state/dispatch [:set-layout bottom])
            (let [frames
                  (loop [previous bottom
                         out [bottom]
                         i 0]

                    (if (= i 24)
                      out
                      (do (state/dispatch [:scroll-up 3 (:total-h previous) (:inner-h previous)])
                          (state/dispatch [:ease-scroll (:total-h previous) (:inner-h previous)])
                          (let [[layout _] (#'screen/paint-frame!
                                            terminal-screen
                                            (if (even? i) :full :scroll)
                                            80
                                            30
                                            @state/app-db
                                            (+ 1000 (* 20 i))
                                            previous)]
                            (state/dispatch [:set-layout layout])
                            (recur layout (conj out layout) (inc i))))))]
              (expect (= expected-total (:total-h bottom)))
              (expect (every? #(= expected-total (:total-h %)) frames))
              (expect (every? (fn [[before after]]
                                (<= 1 (- (long (:eff-scroll before)) (long (:eff-scroll after))) 3))
                              (partition 2 1 frames))))))))))

;; Regression, td-2d89a0, td-20b238, and td-794deb: the expanded execution surface
;; detached during history scroll and lost its outer margin or tinted top padding.
(defdescribe
  activity-transcript-anchor-scroll-paint-test
  (it
    "follows the receipt through transcript layout, anchor lookup, and full-frame paint"
    (let [cols
          96

          rows
          40

          activity
          {:state "succeeded"
           :counts {:running 0 :succeeded 1 :failed 0 :cancelled 0}
           :rows
           [{:id "op-1" :operation "Inspect source" :summary "Polling the run" :state "succeeded"}]}

          db
          {:config nil
           :session {:id "anchor-scroll-session"}
           :title "Scroll proof"
           :messages [{:id "anchor-context"
                       :role :user
                       :text (str/join " " (map #(str "context" %) (range 200)))}
                      {:id "anchor-answer"
                       :role :assistant
                       ;; Short enough that the receipt AND the surface it opens both
                       ;; fit one 40-row frame: protocol 7 gives the form its own
                       ;; verdict row above PYTHON, so the block is three rows taller
                       ;; than the anchored-run layout this test was written against.
                       :text (str/join " " (map #(str "answer" %) (range 40)))
                       :traces [{:forms
                                 [{:code "grep({...})" :success? true :activity activity}]}]}]
           :scroll scroll/follow
           :input (input/empty-input)
           :settings {}
           :pending-sends []
           :detail-expansions {:vis.channel-tui/expand-all-details? true}
           :live-views []
           :loading? false
           :cancelling? false
           :progress nil
           :channel-status {}
           :tabs []
           :tab-locals {}
           :slash-command-index 0
           :render-version 0}

          old-db
          @state/app-db

          before-grid
          (atom nil)

          after-grid
          (atom nil)

          paint-shot!
          (fn [name grid]
            (cap/shot! {:cols cols
                        :rows rows
                        :font-size 14
                        :out name
                        :paint!
                        (fn [{:keys [terminal screen]}]
                          (with-redefs [timg/images-protocol (constantly nil)]
                            (let [layout
                                  (#'screen/render-frame! screen cols rows @state/app-db 1000)]
                              (reset! grid (term/grid terminal))
                              (swap! state/app-db assoc :layout layout)
                              layout)))}))

          row-containing
          (fn [grid needle]
            (first (keep-indexed (fn [row line]
                                   (when (str/includes? line needle) row))
                                 grid)))]

      (virtual/invalidate-heights!)
      (render/invalidate-cache!)
      (try
        (reset! state/app-db db)
        (let [before-png
              (paint-shot! "vis-activity-anchor-before-scroll" before-grid)

              before-layout
              (:layout @state/app-db)

              _
              (state/dispatch [:scroll-up 6 (:total-h before-layout) (:inner-h before-layout)])

              _
              (dotimes [_ 6]
                (state/dispatch [:ease-scroll (:total-h before-layout) (:inner-h before-layout)]))

              after-png
              (paint-shot! "vis-activity-anchor-after-scroll" after-grid)

              after-layout
              (:layout @state/app-db)

              before-receipt
              (row-containing @before-grid "Inspect source Polling the run")

              after-receipt
              (row-containing @after-grid "Inspect source Polling the run")

              before-surface
              (row-containing @before-grid "grep({...})")

              after-surface
              (row-containing @after-grid "grep({...})")]

          (expect (str/ends-with? before-png "vis-activity-anchor-before-scroll.png"))
          (expect (str/ends-with? after-png "vis-activity-anchor-after-scroll.png"))
          (expect (pos? (long (cap/ink before-png))))
          (expect (pos? (long (cap/ink after-png))))
          (expect (not= @before-grid @after-grid)
                  "the two screenshots carry distinct scroll states")
          (expect (= :at (get-in @state/app-db [:scroll :mode]))
                  "the history gesture went through the real scroll event")
          (expect (< (long (:eff-scroll after-layout)) (long (:eff-scroll before-layout))))
          ;; The Activity header now leaves one blank row before its first operation.
          (expect (= (- (long before-receipt) 4) (long before-surface))
                  "the expanded code and Activity header margin precede the operation")
          (expect (= (- (long after-receipt) 4) (long after-surface))
                  "scrolling preserves code before activity")
          (expect (= (- (long after-receipt) (long before-receipt))
                     (- (long after-surface) (long before-surface)))
                  "receipt and expanded surface move by the same terminal rows"))
        (finally (reset! state/app-db old-db))))))

(defdescribe input-padded-geometry-test
             (it "grows the composer only after text exceeds the padded width"
                 (doseq [cols
                         [20 80 220]

                         [length expected-rows]
                         [[(- cols 5) 1] [(- cols 4) 1] [(- cols 3) 2]]]

                   (let [geometry (#'screen/composer-geometry
                                   {:input
                                    {:lines [(apply str (repeat length "x"))] :crow 0 :ccol length}}
                                   cols
                                   30)]
                     (expect (= expected-rows (:text-rows geometry)))
                     (expect (= (+ expected-rows 2) (:input-box-h geometry)))))))

(defdescribe composer-attachment-geometry-test
             ;; #249: only item rows and the two borders belong above the prompt.
             (it "reserves compact attachment panels above the prompt on every render path"
                 (doseq [[attachments rail-h] [[[] 0] [[{:id "a"}] 3] [[{:id "a"} {:id "b"}] 4]]]
                   (let [geometry (#'screen/composer-geometry
                                   {:input (input/empty-input) :attachments attachments}
                                   80
                                   30)]
                     (expect (= {:text-rows 1
                                 :input-box-h 3
                                 :composer-h (+ 3 rail-h)
                                 :input-top 25
                                 ;; The rail touches the prompt; the echo row sits above the rail.
                                 :rail-top (- 25 rail-h)
                                 :rail-h rail-h
                                 :dock-top (- 24 rail-h)
                                 :dock-h 0
                                 :echo-row (- 24 rail-h)
                                 :messages-bottom (- 24 rail-h)
                                 :footer-row 28}
                                geometry))))))

(defdescribe
  compact-activity-copy-test
  (it
    "copies retained Activity, with a target separate from Code and the band disclosure"
    (doseq [expanded?
            [false true]

            status
            ["running" "succeeded" "failed" "cancelled"]]

      (let [result
            (str "Retained result " (apply str (repeat 120 "界")))

            payload
            (render/format-answer-with-thinking-data
              ""
              [{:forms [{:code "search()"
                         :success? true
                         :activity {:state status
                                    :counts {:running 0 :succeeded 1 :failed 0 :cancelled 0}
                                    :rows [{:id "search-1"
                                            :sequence 0
                                            :operation "grep"
                                            :state status
                                            :summary "source"
                                            :result-summary result}]}}]}]
              (- 80 (long render/MESSAGE_SIDE_PAD))
              {:show-thinking true :show-iterations true}
              nil
              false
              {:session-id "sid"
               :session-turn-id "turn"
               :detail-expansions {:vis.channel-tui/expand-all-details? expanded?
                                   ["sid" "iteration:tturn:i1:digest"] true}})

            message
            {:role :assistant :prewrapped-lines (:lines payload) :line-meta (:line-meta payload)}

            grid
            (painted-bubble-grid message 3)

            row
            (first (keep-indexed #(when (str/includes? %2 "ACTIVITY") %1) grid))

            col
            (.indexOf ^String (nth grid row) " COPY ")

            regions
            (disclosure-copy-regions {:visible [{:top 0 :projected message}]} 3 50 80)

            copy
            (first (filter #(str/ends-with? (:node-id %) ":#band") regions))]

        (expect (some? copy))
        (expect (= 6 (:width copy)))
        ;; The text is a delay that the copy action forces (#357).
        (expect (str/includes? (force (:text copy)) result))
        (expect (not (str/includes? (force (:text copy)) "omitted")))
        (expect (not (str/includes? (force (:text copy)) "search()")))
        (doseq [x (range col (+ col 6))]
          (expect (= (:text copy) (:text (bubble-copy-hit {:row row :col x} regions))))
          (expect (not= (:node-id copy) (:node-id (.lookup interactions/hit-map x row)))))
        (expect (nil? (bubble-copy-hit {:row row :col (dec col)} regions)))
        (expect (nil? (bubble-copy-hit {:row row :col (+ col 6)} regions)))))))

(defdescribe
  compact-code-copy-test
  (it
    "copies the complete program from the single painted Copy target"
    (let [code
          "first_call()\nsecond_call()"

          payload
          (render/format-answer-with-thinking-data ""
                                                   [{:forms [{:code code :success? true}]}]
                                                   (- 80 (long render/MESSAGE_SIDE_PAD))
                                                   {:show-thinking true :show-iterations true}
                                                   nil
                                                   false
                                                   {:session-id "sid"
                                                    :session-turn-id "turn"
                                                    :detail-expansions
                                                    {["sid" "iteration:tturn:i1:digest"] true}})

          message
          {:role :assistant :prewrapped-lines (:lines payload) :line-meta (:line-meta payload)}

          grid
          (painted-bubble-grid message 3)

          row
          (first (keep-indexed #(when (str/includes? %2 " COPY ") %1) grid))

          col
          (.indexOf ^String (nth grid row) " COPY ")

          regions
          (disclosure-copy-regions {:visible [{:top 0 :projected message}]} 3 50 80)]

      (expect (= 1 (count regions)))
      (expect (= 6 (:width (first regions))))
      (doseq [x (range col (+ col 6))]
        (expect (= code (:text (bubble-copy-hit {:row row :col x} regions)))))
      (doseq [x [(dec col) (+ col 6) (+ col 7)]]
        (expect (nil? (bubble-copy-hit {:row row :col x} regions))))
      (expect (nil? (bubble-copy-hit {:row row :col 4} regions))))))

(defdescribe
  recorded-live-artifact-click-test
  (it
    "loads the exact iteration record inside the TUI instead of the OS viewer"
    (let [events
          (atom [])

          requests
          (atom [])

          opened
          (atom [])]

      (with-redefs [vis/worker-future
                    (fn [_ task]
                      (task))

                    vis/notify!
                    (fn [& _])

                    vis/gateway-iteration-attachment-bytes
                    (fn [& request]
                      (swap! requests conj request)
                      (.getBytes ^String (live-fixture/recorded-ci-source) "UTF-8"))

                    state/dispatch
                    #(swap! events conj %)

                    opener/open-local!
                    #(swap! opened conj %)]

        (#'screen/open-produced-artifact!
         "s1"
         {:iteration-id "old-iteration"
          :index 2
          :filename "Release.live.ndjson"
          :media-type "application/vnd.vis.live+ndjson"})
        (expect (= [["s1" "old-iteration" 2]] @requests))
        (expect (empty? @opened))
        (expect (= [:live-record-open "s1"] (subvec (first @events) 0 2)))
        (expect (= "Release checks" (get-in (first @events) [2 :view :title])))))))

;; Issue #212: an Activity band paints ONE window of a record that keeps more,
;; so its COPY target must reach the record - the gateway's whole-history
;; export - instead of the thirty-two rows that happen to be on screen.
(defdescribe
  activity-history-copy-test
  (it
    "copies the exported record behind an Activity band"
    (let [payload
          (render/format-answer-with-thinking-data
            ""
            [{:forms [{:code "search()"
                       :success? true
                       :activity {:state "succeeded"
                                  :counts {:running 0 :succeeded 1 :failed 0 :cancelled 0}
                                  :rows [{:id "search-1"
                                          :sequence 1
                                          :operation "grep"
                                          :state "succeeded"
                                          :summary "source"
                                          :resources []
                                          :evidence []}]
                                  :history {:id "0f3f2a1e-0000-4000-8000-000000000001"
                                            :revision 4
                                            :total 274
                                            :after 0
                                            :next-after 32}}}]}]
            (- 80 (long render/MESSAGE_SIDE_PAD))
            {:show-thinking true :show-iterations true}
            nil
            false
            {:session-id "sid"
             :session-turn-id "turn"
             :detail-expansions {:vis.channel-tui/expand-all-details? true}})

          message
          {:role :assistant :prewrapped-lines (:lines payload) :line-meta (:line-meta payload)}

          copy
          (first (filter
                   #(str/ends-with? (str (:node-id %)) ":#band")
                   (disclosure-copy-regions {:visible [{:top 0 :projected message}]} 3 50 80)))

          copied
          (promise)

          notified
          (promise)]

      (expect (some? copy))
      (expect (= "sid" (:session-id copy)))
      (expect (= [{:id "0f3f2a1e-0000-4000-8000-000000000001" :revision 4 :total 274}]
                 (:history copy)))
      (with-redefs-fn {#'chat/activity-export
                       (fn [session-id activity-id revision]
                         {:text (str "export " session-id " " activity-id " r" revision)})
                       #'input/clipboard-copy! (fn [text]
                                                 (deliver copied text)
                                                 true)
                       #'vis/notify! (fn [text & kvs]
                                       (deliver notified [text kvs]))}
        (fn []
          (expect (true? (deref (copy-disclosure! copy) 1000 ::timeout)))
          (expect (= "export sid 0f3f2a1e-0000-4000-8000-000000000001 r4"
                     (deref copied 1000 ::timeout)))
          (expect (not (realized? notified)))))))
  (it
    "copies inline and retained sources together in their original order, or nothing on failure"
    (doseq [fail? [false true]]
      (let [form (fn [idx retained?]
                   {:code (str "read_" idx "()")
                    :success? true
                    :activity (cond-> {:state "succeeded"
                                       :counts {:succeeded 2}
                                       :rows [{:id "op-1"
                                               :sequence 1
                                               :operation "cat"
                                               :state "succeeded"
                                               :summary (str "source-" idx)
                                               :resources []
                                               :evidence []}]}
                                retained?
                                (assoc :history
                                  {:id (str "history-" idx) :revision 4 :total 2 :after 0}))})
            payload (render/format-answer-with-thinking-data
                      ""
                      [{:forms [(form 0 false) (form 1 true) (form 2 false) (form 3 true)]}]
                      76
                      {}
                      nil
                      false
                      {:session-id "sid"
                       :session-turn-id "turn"
                       :detail-expansions {["sid" "iteration:tturn:i1:digest"] true}})
            message
            {:role :assistant :prewrapped-lines (:lines payload) :line-meta (:line-meta payload)}
            copy (first
                   (filter
                     #(str/ends-with? (str (:node-id %)) ":#band")
                     (disclosure-copy-regions {:visible [{:top 0 :projected message}]} 3 50 80)))
            exports (atom [])
            copied (promise)]

        (with-redefs-fn {#'chat/activity-export (fn [session-id activity-id revision]
                                                  (swap! exports conj
                                                    [session-id activity-id revision])
                                                  (if (and fail? (= "history-3" activity-id))
                                                    {:failed true}
                                                    {:text (str "export " activity-id)}))
                         #'input/clipboard-copy! (fn [text]
                                                   (deliver copied text)
                                                   true)
                         #'vis/notify! (fn [& _])}
          (fn []
            (expect (= (not fail?) (deref (copy-disclosure! copy) 1000 ::timeout)))
            (expect (= [["sid" "history-1" 4] ["sid" "history-3" 4]] @exports))
            (if fail?
              (expect (not (realized? copied)))
              (let [text (deref copied 1000 ::timeout)]
                (expect (string? text))
                (expect (= ["source-0" "export history-1" "source-2" "export history-3"]
                           (re-seq #"source-[02]|export history-[13]" text))))))))))
  (it "never substitutes the painted window when the whole history cannot be had"
      (let [copied
            (promise)

            notified
            (promise)]

        (with-redefs-fn {#'chat/activity-export (fn [& _]
                                                  {:failed true})
                         #'input/clipboard-copy! (fn [text]
                                                   (deliver copied text)
                                                   true)
                         #'vis/notify! (fn [text & kvs]
                                         (deliver notified [text kvs]))}
          (fn []
            (expect (false? (deref (copy-disclosure! {:session-id "sid"
                                                      :history
                                                      [{:id "history-1" :revision 4 :total 274}]
                                                      :text "ACTIVITY window"})
                                   1000
                                   ::timeout)))
            (expect (= ::pristine (deref copied 100 ::pristine)))
            (let [[_ kvs] (deref notified 1000 ::timeout)]
              (expect (= :error (:level (apply hash-map kvs))))))))))

;; Issue #212: a reader who cannot find an operation in the painted window must be
;; able to search the WHOLE record from the band, and to leave it exactly as it was.
(defdescribe activity-search-prompt-test
             (it "reads the first window of the search the reader typed"
                 (let [events
                       (atom [])

                       asked
                       (atom nil)]

                   (with-redefs [state/dispatch
                                 #(swap! events conj %)

                                 dlg/text-input-dialog!
                                 (fn [_screen title label & opts]
                                   (reset! asked [title label (apply hash-map opts)])
                                   "patch")]

                     (prompt-activity-search! :screen {:session-id "sid" :history-id "history-1"})
                     (expect (= [[:activity-page "sid" "history-1" 0 nil "patch"]
                                 [:bump-render-version]]
                                @events)))))
             (it "leaves the band untouched when the reader cancels"
                 (let [events (atom [])]
                   (with-redefs [state/dispatch #(swap! events conj %)
                                 dlg/text-input-dialog! (fn [& _]
                                                          nil)]

                     (prompt-activity-search! :screen {:session-id "sid" :history-id "history-1"})
                     (expect (empty? @events))))))

(defdescribe
  workspace-refresh-record-test
  (it "refreshes a root change and a label change without a Git summary change"
      ;; #241/#247: a change of the record cannot be deduplicated by the Git counts.
      (let [db
            (atom {:session {:id "sid"}})

            git
            {"is_workspace" true "modified" 0}

            start
            {"root" "/start" "id" "ws" "git" git}

            moved
            {"root" "/moved" "id" "ws" "label" "first" "git" git}

            renamed
            (assoc moved "label" "renamed")

            snapshots
            [start moved moved renamed start]

            remaining
            (atom snapshots)

            events
            (atom [])

            dispatch
            state/dispatch

            done
            (promise)]

        (with-redefs-fn {#'state/app-db db
                         #'state/dispatch (fn [event]
                                            (swap! events conj (subvec event 0 2))
                                            (dispatch event))
                         #'screen/workspace-refresh-ms 1
                         #'vis/gateway-session-workspace
                         (fn [_]
                           (if-let [ws (first @remaining)]
                             (do (swap! remaining rest) ws)
                             (do (swap! db assoc :shutdown? true) (deliver done true) nil)))}
          (fn []
            (let [^Thread thread (#'screen/start-workspace-refresh-thread!)]
              (try (expect (= true (deref done 3000 :timed-out)))
                   (expect (= (mapv #(vector :set-workspace %) [start moved renamed start])
                              @events))
                   (finally (swap! db assoc :shutdown? true)
                            (.interrupt thread)
                            (.join thread 3000)))))))))

(defdescribe
  workspace-refresh-races-test
  ;; #247: a late poll must not restore an old record or cross session tabs.
  (it
    "keeps a response on its original tab when the reader switches sessions"
    (let [trunk
          {"id" "ws-a" "root" "/source-a"}

          moved
          {"id" "ws-a" "root" "/moved-a"}

          other
          {"id" "ws-b" "root" "/source-b"}

          db
          (atom {:session {:id "a"}
                 :active-tab-id :a
                 :workspace trunk
                 :workspace/root "/source-a"
                 :tabs [{:id :a} {:id :b}]
                 :tab-locals {:a {:session {:id "a"} :workspace trunk}
                              :b {:session {:id "b"} :workspace other}}})]

      (with-redefs-fn {#'state/app-db db
                       #'screen/workspace-refresh-ms 1
                       #'vis/gateway-session-workspace (fn [sid]
                                                         (expect (= "a" sid))
                                                         (swap! db assoc
                                                           :session {:id "b"}
                                                           :active-tab-id :b
                                                           :workspace other
                                                           :workspace/root "/source-b"
                                                           :shutdown? true)
                                                         moved)}
        (fn []
          (let [^Thread thread (#'screen/start-workspace-refresh-thread!)]
            (try (.join thread 3000)
                 (expect (not (.isAlive thread)))
                 (expect (= other (:workspace @db)))
                 (expect (= "/source-b" (:workspace/root @db)))
                 (expect (= moved (get-in @db [:tab-locals :a :workspace])))
                 (finally (swap! db assoc :shutdown? true)
                          (.interrupt thread)
                          (.join thread 3000))))))))
  (it "does not restore an old record when an older poll finishes after turn-end refresh"
      (let [old
            {"id" "ws" "root" "/old"}

            trunk
            {"id" "ws" "root" "/source"}

            db
            (atom {:session {:id "a"} :active-tab-id :a :workspace old})]

        (with-redefs-fn {#'state/app-db db
                         #'screen/workspace-refresh-ms 1
                         #'vis/gateway-session-workspace (fn [_]
                                                           (state/dispatch [:set-workspace trunk
                                                                            :a])
                                                           (swap! db assoc :shutdown? true)
                                                           old)}
          (fn []
            (let [^Thread thread (#'screen/start-workspace-refresh-thread!)]
              (try (.join thread 3000)
                   (expect (not (.isAlive thread)))
                   (expect (= trunk (:workspace @db)))
                   (finally (swap! db assoc :shutdown? true)
                            (.interrupt thread)
                            (.join thread 3000))))))))
  (it
    "repairs a stale local snapshot even when the gateway returns the previous poll's fact"
    (let [old
          {"id" "ws" "root" "/old"}

          trunk
          {"id" "ws" "root" "/source"}

          db
          (atom {:session {:id "a"} :active-tab-id :a :workspace old})

          requests
          (atom 0)

          dispatch
          state/dispatch]

      (with-redefs-fn {#'state/app-db db
                       #'screen/workspace-refresh-ms 1
                       #'state/dispatch (fn [event]
                                          (dispatch event)
                                          (when (= 1 @requests)
                                            ;; A delayed hydration restores the old snapshot.
                                            (swap! db assoc :workspace old)))
                       #'vis/gateway-session-workspace (fn [_]
                                                         (when (= 2 (swap! requests inc))
                                                           (swap! db assoc :shutdown? true))
                                                         trunk)}
        (fn []
          (let [^Thread thread (#'screen/start-workspace-refresh-thread!)]
            (try (.join thread 3000)
                 (expect (not (.isAlive thread)))
                 (expect (= trunk (:workspace @db)))
                 (finally (swap! db assoc :shutdown? true)
                          (.interrupt thread)
                          (.join thread 3000)))))))))

(defdescribe
  justified-prose-copy-test
  (it "copies source prose rather than visual line breaks and widened gaps"
      ;; The native PTY regression exposed layout-only spaces leaking into OSC 52.
      (let [source (str
                     "A quiet paragraph can become much more comfortable when its lines share "
                     "a reasonably even rhythm of spaces instead of alternating between very tight "
                     "and very loose arrangements.")]
        (doseq [role [:assistant :user]
                width [24 60 100]]

          (let [message {:id "prose" :role role :text source}
                projected (virtual/project-message message width {})
                layout {:visible [{:idx 0 :top 0 :height 16 :projected projected}]}
                regions (bubble-copy-regions layout
                                             [(assoc message :text "stale placeholder")]
                                             0
                                             30
                                             (+ width (long render/MESSAGE_SIDE_PAD))
                                             {}
                                             {})]

            (expect (= source (force (:text (first regions))))))))))

(defn- ansi-terminal-output
  "Configures an in-memory ANSI terminal like the TUI does, runs one private-mode
   session and returns what the terminal was sent on entry and on exit. The input
   holds the cursor position report a console host sends when win32-input-mode ends."
  [env]
  (let [out
        (ByteArrayOutputStream.)

        input
        (ByteArrayInputStream. (.getBytes "\u001b[5;10R" StandardCharsets/UTF_8))

        terminal
        (proxy [ANSITerminal] [input out StandardCharsets/UTF_8])]

    (#'screen/configure-terminal-input! terminal env)
    (.enterPrivateMode ^ANSITerminal terminal)
    (let [entered (.toString out "UTF-8")]
      (.reset out)
      (.exitPrivateMode ^ANSITerminal terminal)
      {:entered entered :exited (.toString out "UTF-8")})))

(defdescribe
  terminal-key-reporting-test
  (it "asks the terminal to report Shift+Enter and restores it before leaving the alternate screen"
      (let [{:keys [entered exited]}
            (ansi-terminal-output {})

            main-screen
            (str/index-of exited "\u001b[?1049l")]

        (expect (str/includes? entered "\u001b[?1003h"))
        (expect (str/includes? entered "\u001b[>4;1m"))
        (expect (str/includes? entered "\u001b[>5u"))
        (expect (not (str/includes? entered "\u001b[?9001h")))
        (expect (< (or (str/index-of exited "\u001b[<u") Long/MAX_VALUE) main-screen))
        (expect (< (or (str/index-of exited "\u001b[>4m") Long/MAX_VALUE) main-screen))))
  (it "detects terminal capabilities as opentui does before it enters the alternate screen"
      (let [{:keys [entered]}
            (ansi-terminal-output {})

            alternate-screen
            (str/index-of entered "\u001b[?1049h")]

        (doseq [query ["\u001b[>0q" "\u001b[?2027$p" "\u001b[c"]]
          (expect (< (or (str/index-of entered query) Long/MAX_VALUE) alternate-screen) query))))
  (it
    "uses win32-input-mode in Windows Terminal, so Shift+Enter reaches WSL and AltGr letters stay text"
    (let [{:keys [entered exited]}
          (ansi-terminal-output {"WT_SESSION" "0f9a8b7c-0000-4000-8000-000000000000"})

          main-screen
          (str/index-of exited "\u001b[?1049l")]

      (expect (str/includes? entered "\u001b[>4;1m"))
      (expect (str/includes? entered "\u001b[?9001h"))
      (expect (not (str/includes? entered "\u001b[>5u")))
      (expect (< (or (str/index-of exited "\u001b[?9001l") Long/MAX_VALUE) main-screen))))
  (it "leaves terminals without ANSI escape codes alone"
      (expect (nil? (#'screen/configure-terminal-input! (DefaultVirtualTerminal.) {})))))

(defdescribe settings-modal-session-refresh-test
             (it "reads the open session's settings again when Settings closes"
                 ;; A global Settings change, such as simplified thinking modes, must reach the
                 ;; footer of the open session without a session switch.
                 (let [events (atom [])]
                   (with-redefs-fn {#'state/app-db (atom {:session {:id "s1"} :settings {}})
                                    #'state/dispatch (fn [event]
                                                       (swap! events conj event))
                                    #'dlg/settings-dialog! (fn [& _]
                                                             nil)}
                     #(#'screen/open-settings-modal! nil))
                   (expect (= [[:refresh-session-settings "s1"]] @events)))))

;; User request: Zen mode hides the header and the footer, so the screen shows only
;; the transcript and the prompt. The echo row takes over the header's notification.
;; The turn summary line under each answer (model, tokens, speed, cost, time) is hidden.
;; The transcript and the prompt stay in a centred column: cols divided by the golden ratio.
(defdescribe
  zen-mode-frame-test
  (let [notices
        (atom [])

        frame
        (fn [cols settings path]
          (let [db {:session {:id "8c1f2a90-0000-4000-8000-000000000001"}
                    :title "Zen title"
                    :workspace {}
                    :messages [{:role :user :text "hello zen" :id "m1"}
                               {:role :assistant
                                :text "zen answer"
                                :id "m2"
                                :tokens {"input" 5700000 "output" 32100 "cached" 5600000}
                                :tokens-per-second 83.7
                                :cost 2.36
                                :duration-ms 705000
                                :model "claude-opus-5-5"
                                :provider "anthropic-coding-plan"}]
                    :scroll scroll/follow
                    :input (input/empty-input)
                    :settings settings
                    :pending-sends []
                    :detail-expansions {}
                    :live-views []
                    :loading? false
                    :cancelling? false
                    :progress nil
                    :channel-status {}
                    :tabs []
                    :tab-locals {}
                    :slash-command-index 0
                    :render-version 0}]
            (Thread/interrupted)
            (virtual/invalidate-heights!)
            (render/invalidate-cache!)
            (with-open [^TerminalScreen terminal-screen (doto (TerminalScreen.
                                                                (DefaultVirtualTerminal.
                                                                  (TerminalSize. (int cols) 30)))
                                                          (.startScreen))]
              (let [images (atom nil)]
                (with-redefs [state/app-db (atom db)
                              timg/images-protocol (constantly nil)
                              screen/paint-terminal-images! #(reset! images %)
                              vis/show-notifications!
                              (fn [_]
                                (let [page (fn [lane]
                                             (let [shown (filterv #(= lane (some? (:session-id %)))
                                                           @notices)]
                                               (when-let [entry (first shown)]
                                                 {:entry entry :index 0 :total (count shown)})))]
                                  {:global (page false) :session (page true)}))]

                  (let [full (#'screen/render-frame! terminal-screen cols 30 db 1000)
                        [layout _]
                        (if (= :full path)
                          [full]
                          (do (reset! images nil)
                              (#'screen/paint-frame! terminal-screen path cols 30 db 1020 full)))]

                    {:layout layout
                     :images @images
                     :rows (mapv (fn [row]
                                   (apply str
                                     (for [col (range cols)]
                                       (.getCharacterString
                                         (.getBackCharacter terminal-screen (int col) (int row))))))
                                 (range 30))}))))))

        row-of
        (fn [rows text]
          (first (keep-indexed #(when (str/includes? %2 text) %1) rows)))]

    (it "paints the header and the footer when Zen mode is off"
        (let [{:keys [rows layout]} (frame 80 {} :full)]
          (expect (= 1 (row-of rows "Zen title")))
          (expect (some? (row-of rows "Limits")))
          (expect (some? (row-of rows "anthropic-coding-plan/claude-opus-5-5")))
          (expect (= 4 (:messages-top layout)))
          (expect (= 2 (str/index-of (nth rows (row-of rows "hello zen")) "│ hello zen")))))
    (it "gives the header and footer rows to the transcript on every repaint path"
        (let [normal (:layout (frame 80 {} :full))]
          (doseq [path [:full :scroll :input :partial-live :header-hover :header-spinner]]
            (let [{:keys [rows layout]} (frame 80 {:zen-mode true} path)]
              (expect (nil? (row-of rows "Zen title")))
              (expect (nil? (row-of rows "Limits")))
              ;; The turn summary line under an answer is hidden as well.
              (expect (some? (row-of rows "zen answer")))
              (expect (nil? (row-of rows "claude-opus-5-5")))
              (expect (= 4 (row-of rows "hello zen")))
              (expect (= 1 (:messages-top layout)))
              (expect (= (+ 5 (long (:inner-h normal))) (:inner-h layout)))
              ;; The prompt box closes on the last row, where the footer was.
              (expect (str/includes? (peek rows) "────"))))))
    ;; User request: a notification shows as a toast at the top left of the session, also in
    ;; Zen mode, where the header is hidden.
    (it "paints a notification as a top-left toast on every repaint path"
        (reset! notices [{:id "n1" :text "Copied zen" :level :success :session-id "s"}])
        (try (doseq [settings
                     [{} {:zen-mode true}]

                     path
                     [:full :scroll :input :partial-live :header-hover :header-spinner]]

               (let [{:keys [rows layout]}
                     (frame 80 settings path)

                     row
                     (row-of rows "Copied zen")]

                 (expect (some? row))
                 (expect (<= (long (:messages-top layout)) (long row) 7))
                 ;; Zen mode places the card at the left edge of the centred column.
                 (expect (< (long (str/index-of (nth rows row) "Copied zen"))
                            (+ 8 (long (or (:chat-left layout) 0)))))))
             (finally (reset! notices []))))
    ;; User request: a global notice stands in the top-left corner of the whole window,
    ;; over the header, with the left margin of a session card, on every repaint path,
    ;; also in Zen mode.
    (it "paints a global notification in the top-left corner of the window on every repaint path"
        (reset! notices [{:id "g1" :text "Rate limit hit" :level :warn}])
        (try (doseq [settings
                     [{} {:zen-mode true}]

                     path
                     [:full :scroll :input :partial-live :header-hover :header-spinner]]

               (let [{:keys [rows]}
                     (frame 80 settings path)

                     row
                     (row-of rows "Rate limit hit")]

                 (expect (= 2 (str/index-of (first rows) "╭")))
                 (expect (some? row))
                 (expect (= 4 (str/index-of (nth rows row) "Rate limit hit")))))
             (finally (reset! notices []))))
    ;; 120 / 1.618 = 74.2: a 74-cell column with 23 blank cells at each side. A narrow
    ;; terminal keeps a 60-cell column.
    (it "centres the transcript and the prompt in the golden ratio column on every repaint path"
        (doseq [[cols left width]
                [[120 23 74] [80 10 60]]

                path
                [:full :scroll :input :partial-live :header-hover :header-spinner]]

          (let [{:keys [rows layout]}
                (frame cols {:zen-mode true} path)

                prompt-rule
                (peek rows)]

            (expect (= left (:chat-left layout)))
            (expect (= (+ left 2)
                       (str/index-of (nth rows (row-of rows "hello zen")) "│ hello zen")))
            (expect (= (apply str (repeat width "─")) (subs prompt-rule left (+ left width))))
            (expect (every? #(and (str/blank? (subs % 0 left)) (str/blank? (subs % (+ left width))))
                            rows)))))
    ;; User request: a terminal that shows images can show a picture at each side of the
    ;; Zen transcript. A repaint path that moves the transcript also keeps the pictures.
    (let [picture
          (doto (java.io.File/createTempFile "zen-margin" ".png") (.deleteOnExit))

          not-picture
          (doto (java.io.File/createTempFile "zen-margin" ".txt") (.deleteOnExit))]

      (io/copy
        (.decode
          (java.util.Base64/getDecoder)
          "iVBORw0KGgoAAAANSUhEUgAAAAEAAAABCAQAAAC1HAwCAAAAC0lEQVR42mNk+A8AAQUBAScY42YAAAAASUVORK5CYII=")
        picture)
      (spit not-picture "plain text")
      ;; 120 columns: the column is cells 23 to 96, so each margin has 23 cells.
      (it "places the Zen pictures inside the margins beside the column"
          (doseq [path [:full :scroll]]
            (let [{:keys [images]} (frame 120
                                          {:zen-mode true
                                           :zen-left-image (str picture)
                                           :zen-right-image (str picture)}
                                          path)
                  [left right] (sort-by :col images)]

              (expect (= 2 (count images)))
              (expect (= (.getAbsolutePath picture) (:path (:img left)) (:path (:img right))))
              (expect (<= 2 (:col left)))
              (expect (<= (+ (:col left) (:cols (:img left))) 21))
              (expect (<= 99 (:col right)))
              (expect (<= (+ (:col right) (:cols (:img right))) 118))
              (expect (every? #(and (<= 1 (:row %)) (<= (+ (:row %) (:rows (:img %))) 29)) images)))
            ;; Outside Zen mode no picture shows. A text file is ASCII art, not an image.
            (expect (empty? (:images (frame 120 {:zen-left-image (str picture)} :full))))
            (let [{:keys [images]} (frame 120
                                          {:zen-mode true
                                           :zen-left-image (str not-picture)
                                           :zen-right-image (str picture)}
                                          :full)]
              (expect (= 1 (count images)))
              (expect (<= 99 (:col (first images))))))))
    ;; User request: the Zen pictures can also be ASCII art, which every terminal shows.
    (let [art
          (doto (java.io.File/createTempFile "zen-art" ".txt") (.deleteOnExit))

          binary
          (doto (java.io.File/createTempFile "zen-art" ".bin") (.deleteOnExit))]

      (spit art
            (str "\n /\\_/\\\n( o.o )\r\n\u001b[31m~zen~\u001b[0m\u001b[2J\n"
                 (apply str (repeat 40 "="))
                 "\n\n"))
      (io/copy (byte-array [0 1 2 -1]) binary)
      ;; 120 columns: each margin has 23 cells, and its art box is 19 cells inside a
      ;; 2-cell border: cells 2 to 20 at the left and 99 to 117 at the right.
      (it "paints a text file as ASCII art inside each Zen margin on every repaint path"
          (doseq [path [:full :scroll]]
            (let [{:keys [rows images]}
                  (frame 120
                         {:zen-mode true :zen-left-image (str art) :zen-right-image (str art)}
                         path)
                  face (row-of rows "( o.o )")
                  wide (nth rows (+ face 2))]

              (expect (empty? images))
              (expect (some? face))
              (expect (<= 1 (row-of rows "/\\_/\\") face 27))
              (expect (= [2 99]
                         [(str/index-of (nth rows face) "(")
                          (str/last-index-of (nth rows face) "(")]))
              ;; Colour codes and a screen clear paint no cells.
              (expect (= 2 (count (re-seq #"~zen~" (nth rows (inc face))))))
              (expect (not-any? #(str/includes? % "[") rows))
              ;; A line wider than the box loses its right columns.
              (expect (= (apply str (repeat 19 "=")) (subs wide 2 21) (subs wide 99 118)))
              (expect (str/blank?
                        (str (subs wide 0 2) (subs wide 21 23) (subs wide 97 99) (subs wide 118))))
              ;; The transcript keeps its column.
              (expect (= 25 (str/index-of (nth rows (row-of rows "hello zen")) "│ hello zen")))))
          ;; A binary file leaves its margin blank. Outside Zen mode no art shows.
          (expect (every? #(str/blank? (subs % 0 23))
                          (:rows (frame 120 {:zen-mode true :zen-left-image (str binary)} :full))))
          (expect (nil? (row-of (:rows (frame 120 {:zen-left-image (str art)} :full)) "o.o")))))))

(defdescribe standalone-live-dialog
  (it "paints a live dialog and keeps focus and dismissal local to it"
      (let [node {:type :dialog :id "modal" :label "Details" :is-open true
                  :children [{:type :button :id "first" :label "First"}
                             {:type :button :id "second" :label "Second"}]}
            view {:id "live" :seq 1 :placement :inline
                  :nodes [{:type :button :id "background" :label "Background"} node]}
            db {:live-views [(lv/opened view)] :layout {:cols 80 :rows 28}}
            {:keys [state geom]} (#'screen/live-dialog-overlay db)
            shot (cap/capture! {:cols 80 :rows 28
                                :paint! (fn [{:keys [g]}] (app-surface/paint-dialog-overlay! g state geom))})
            text (str/join "\n" (map #(apply str (map :ch %)) (last (:frames shot))))
            actions (atom [])
            press (fn [st k] (app-surface/handle-key st (KeyStroke. k) geom
                                                    {:activate! #(swap! actions conj %)}))
            tabbed (press state KeyType/Tab)
            closed (press tabbed KeyType/Escape)
            pane (assoc (first (:live-views db)) :dialog-state closed)
            later (assoc-in pane [:view :seq] 2)
            owner-closed (#'state/retain-live-dialog-state (assoc-in later [:view :nodes 1 :is-open] false))
            owner-reopened (assoc-in owner-closed [:view :nodes 1 :is-open] true)]
        (expect (nil? (:error shot)))
        (doseq [label ["Details" "First" "Second"]]
          (expect (str/includes? text label)))
        (expect (not (str/includes? text "Background")))
        (expect (= "second" (:node-id (nth (:rows geom) (:selected tabbed)))))
        (expect (= [{:action :activate :node-id "modal"}] @actions))
        (expect (nil? (#'screen/live-dialog-overlay (assoc db :live-views [later]))))
        (expect (= "modal" (get-in (#'screen/live-dialog-overlay (assoc db :live-views [owner-reopened]))
                                   [:geom :dialog-id]))))))

(defdescribe switch-visible-history-media-test
  (it "starts the new session without waiting for an old read and does not read the next old image"
      (let [visible [{:idx 0}]
            image (fn [id] {"id" id "source" "user" "media_type" "image/png"})
            message (fn [tid & ids]
                      {:session-turn-id tid :text "offline" :history-media {:request "look" :attachments (mapv image ids)}})
            before (message "old-turn" "first" "second")
            after (message "new-turn" "third")
            workers (atom [])
            reads (atom [])
            updates (atom [])]
        (with-redefs [vis/worker-future (fn [_ f] (swap! workers conj f) nil)
                      state/dispatch #(swap! updates conj %)
                      timg/materialize-attachment (constantly nil)
                      timg/view-attachment! (fn [_ load!] (load!) nil)
                      vis/turn-attachment-bytes
                      (fn [sid _ aid]
                        (swap! reads conj [sid aid])
                        (when (= "first" aid)
                          (#'screen/load-visible-history-media! "new" [after] visible)
                          ;; The new worker can run while the old read is still in progress.
                          (when-let [f (second @workers)] (f))))]
          (#'screen/load-visible-history-media! "old" [before] visible)
          ((first @workers))
          (expect (= [["old" "first"] ["new" "third"]] @reads))
          (expect (= ["new"] (mapv second (filter #(= :history-media-loaded (first %)) @updates))))
          (#'screen/load-visible-history-media! nil [] [])))))

(defdescribe evicted-history-media-test
  (it "reads an evicted picture again when its message returns to the viewport"
      (let [dir (.toFile (java.nio.file.Files/createTempDirectory
                          "vis-history-cache" (make-array java.nio.file.attribute.FileAttribute 0)))
            image (fn [id] {"id" id "source" "user" "media_type" "image/png" "filename" (str id ".png")})
            turn (fn [id & ids] {"turn_id" id "status" "completed" "request" "look" "attachments" (mapv image ids)})
            png (.decode (java.util.Base64/getDecoder)
                         "iVBORw0KGgoAAAANSUhEUgAAAAEAAAABCAQAAAC1HAwCAAAAC0lEQVR42mNk+A8AAQUBAScY42YAAAAASUVORK5CYII=")
            reads (atom [])
            messages (atom [])
            show! (fn [idx] (#'screen/load-visible-history-media! "sid" @messages [{:idx idx}]))
            paths (fn [idx] (mapv :path (render/markdown-images (:text (get @messages idx)))))]
        (try
          (with-redefs-fn {#'timg/attachment-cache-dir (constantly dir)
                           #'timg/attachment-cache-max-bytes (alength png)
                           #'vis/worker-future (fn [_ f] (f) nil)
                           #'state/dispatch (fn [[event _ before after]]
                                              (when (= :history-media-loaded event)
                                                (swap! messages #(mapv (fn [m] (if (= m before) after m)) %))))
                           #'vis/turn-attachment-bytes (fn [_ _ aid] (swap! reads conj aid) png)
                           #'vis/gateway-transcript-page (fn [_ _]
                                                          {"turns" [(turn "t1" "a") (turn "t2" "b") (turn "t3" "c" "d")]})}
            (fn []
              (reset! messages (:messages (chat/history-page "sid" {:limit 10})))
              (show! 0)
              (expect (= 1 (count (paths 0))))
              (show! 2)
              (expect (not (.isFile (io/file dir "a.png"))))
              (show! 0)
              (expect (= ["a" "b" "a"] @reads))
              (expect (every? #(.isFile (io/file %)) (paths 0)))
              (show! 4)
              (expect (= ["a" "b" "a" "c" "d"] @reads))
              (expect (= 2 (count (paths 4))))
              (expect (every? #(.isFile (io/file %)) (paths 4)))
              (expect (not (.isFile (io/file dir "c.png"))))
              (show! 4)
              (expect (= ["a" "b" "a" "c" "d"] @reads))
              (#'screen/load-visible-history-media! "sid" @messages [])
              (expect (not-any? #(.isFile (io/file %)) (paths 4)))
              (expect (= ["d.png"] (mapv :name (#'screen/session-images @messages))))))
          (finally
            (#'screen/load-visible-history-media! nil [] [])
            (doseq [f (reverse (file-seq dir))] (io/delete-file f true))))))
  (it "reloads both visible pictures after the transcript tail read without scrolling"
      (let [sid "tail-read"
            dir (.toFile (java.nio.file.Files/createTempDirectory
                          "vis-history-tail-read" (make-array java.nio.file.attribute.FileAttribute 0)))
            png (.decode (java.util.Base64/getDecoder)
                         "iVBORw0KGgoAAAANSUhEUgAAAAEAAAABCAQAAAC1HAwCAAAAC0lEQVR42mNk+A8AAQUBAScY42YAAAAASUVORK5CYII=")
            turn {"turn_id" "t1" "status" "completed" "request" "look"
                  "attachments" (mapv (fn [id] {"id" id "source" "user" "media_type" "image/png"
                                                "filename" (str id ".png")}) ["a" "b"])}
            db (atom {:session {:id sid} :active-tab-id :main :render-version 0})
            reads (atom [])
            transcript #(-> (chat/history-page sid {:limit 10}) :messages)
            paint! #(#'screen/load-visible-history-media! sid (:messages @db) [{:idx 0}])
            paths #(mapv :path (render/markdown-images (get-in @db [:messages 0 :text])))]
        (try
          (with-redefs-fn {#'state/app-db db
                           #'timg/attachment-cache-dir (constantly dir)
                           #'timg/attachment-cache-max-bytes (alength png)
                           #'vis/worker-future (fn [_ f] (f) nil)
                           #'vis/turn-attachment-bytes (fn [_ _ aid] (swap! reads conj aid) png)
                           #'vis/gateway-transcript-page (fn [_ _] {"turns" [turn]})}
            (fn []
              (swap! db assoc :messages (transcript))
              (paint!)
              (let [before (paths)]
                (expect (= 2 (count before)))
                (expect (= ["a" "b"] @reads))
                (state/dispatch [:merge-transcript-tail :main sid (transcript)])
                (expect (= 1 (count (paths))))
                (let [stale (:messages @db)]
                  (paint!)
                  (#'screen/load-visible-history-media! sid stale [{:idx 0}]
                                                       #(identical? stale (:messages @db))))
                (expect (= ["a" "b" "a" "b"] @reads))
                (expect (= 2 (count (paths))))
                (expect (every? #(.isFile (io/file %)) (paths)))
                (expect (not-any? #(.isFile (io/file %)) before))
                (paint!)
                (expect (= ["a" "b" "a" "b"] @reads)))))
          (finally
            (#'screen/load-visible-history-media! nil [] [])
            (doseq [f (reverse (file-seq dir))] (io/delete-file f true)))))))
