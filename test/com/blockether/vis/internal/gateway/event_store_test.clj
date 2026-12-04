(ns com.blockether.vis.internal.gateway.event-store-test
  (:require [com.blockether.vis.contract.activity :as contract]
            [com.blockether.vis.contract.wire :as wire]
            [com.blockether.vis.internal.gateway.state :as state]
            [com.blockether.vis.internal.gateway.journal :as journal]
            [com.blockether.vis.internal.gateway.turn-archive :as archive]
            [com.blockether.vis.internal.gateway.event-store :as store]
            [com.blockether.vis.internal.storage-codec :as storage-codec]
            [lazytest.core :refer [defdescribe expect it]]))

(defn- with-replay
  [f]
  (let [sid
        (str (random-uuid))

        registry
        (atom {})]

    (with-redefs-fn {#'state/registry registry
                     #'state/EVENT_RING_MAX (delay 2)
                     #'journal/publish! (fn [& _])
                     #'journal/hydrate! (fn [& _])}
      (fn []
        (try (f sid registry) (finally (#'state/drop-session! sid)))))))

(defn- legacy-activity [summary]
  {"state" "running" "counts" {"running" 2 "succeeded" 0 "failed" 0 "cancelled" 0}
   "rows" (mapv (fn [n] {"id" (str "read-" n) "sequence" n "operation" "cat"
                         "presenter" "observation" "signal" "observation" "state" "running"
                         "summary" summary "resources" [] "evidence" []})
                 [1 2])
   "history" {"id" (str (random-uuid)) "revision" 1 "total" 2 "after" 0 "next_after" nil}})

(defn- append-legacy-activity! [sid receipt]
  (with-redefs-fn {#'state/with-activity-fallbacks identity}
    #(state/append-event! sid "block.activity" {"form_index" 0 "activity" receipt})))

(defdescribe legacy-activity-replay-bounds-test
  (it "keeps a valid two-row Activity page at the contract byte target decodable"
      (with-replay
        (fn [sid _]
          (let [base (legacy-activity "")
                left (- contract/page-byte-target (count (wire/json-str base)))
                receipt (assoc-in base ["rows" 0 "summary"] (apply str (repeat left \x)))]
            (expect (= contract/page-byte-target (count (wire/json-str receipt))))
            (expect (some? (contract/from-wire receipt)))
            (append-legacy-activity! sid receipt)
            (let [frame (first (:events (state/events-page sid 0 :full)))]
              (expect (= "block.activity" (get frame "type")))
              (expect (some? (contract/from-wire (get frame "activity"))))
              (expect (= (mapv #(get % "id") (get receipt "rows"))
                         (mapv #(get % "id") (get-in frame ["activity" "rows"])))))))))
  (it "does not grow a selected replay page beyond its stored byte budget"
      (with-replay
        (fn [sid _]
          (let [first-frame (append-legacy-activity! sid (legacy-activity "small"))
                second-frame (state/append-event! sid "block.output" {:output "end"})
                size #(count (storage-codec/json-document %))
                cap (+ (size first-frame) (size second-frame))
                {:keys [descriptors]} (state/subscribe-replay! sid "bounded" (fn [_]) 0 :full)]
            (binding [state/*replay-page-bytes* cap]
              (doseq [result [(state/read-replay-page! sid descriptors) (state/events-page sid 0 :full)]]
                (let [events (:events result)]
                  (expect (= ["block.activity" "block.output"] (mapv #(get % "type") events)))
                  (expect (<= (reduce + (map size events)) cap))
                  (expect (some? (contract/from-wire (get (first events) "activity"))))))))))))

(defdescribe
  activity-replay-fallback-test
  (it
    "stamps old journal and replay rows and replaces a running headline"
    (with-replay
      (fn [sid registry]
        (let [row
              (first (get (legacy-activity "source") "rows"))

              receipt
              (fn [r]
                {"state" (get r "state")
                 "counts" {"running" 1 "succeeded" 0 "failed" 0 "cancelled" 0}
                 "rows" [r]})

              headline
              (fn [frame]
                (get-in frame ["activity" "rows" 0 "fallback" "headline"]))]

          (binding [store/*inline-max-bytes* 0]
            (expect (= "Reading"
                       (headline (state/append-event! sid
                                                      "block.activity"
                                                      {:form-index 0 :activity (receipt row)}))))
            (let [descriptor (first (get-in @registry [sid :events]))
                  file (::store/file descriptor)
                  legacy
                  (update-in (store/read-event descriptor) ["activity" "rows" 0] dissoc "fallback")]

              (with-open [out (java.io.FileOutputStream. ^String file)]
                (.write out ^bytes (storage-codec/encode legacy)))
              (expect (= "Reading" (headline (first (state/events-since sid 0)))))
              (let [{:keys [descriptors]} (state/subscribe-replay! sid
                                                                   "activity" (fn [_])
                                                                   0 :full)]
                (expect (= "Reading"
                           (headline (first (:events (state/read-replay-page! sid descriptors)))))))
              (state/ingest-mirrored-event! sid
                                            true
                                            (-> legacy
                                                (assoc-in ["activity" "state"] "failed")
                                                (assoc-in ["activity" "rows" 0 "state"] "failed")
                                                (assoc-in ["activity" "rows" 0 "fallback"]
                                                          {"headline" "Reading"})))
              (expect (= "Read failed" (headline (last (state/events-since sid 0))))))))))))

(defdescribe reads-disk-and-deletes-rotated-files-test
             (it "reads disk and deletes rotated files"
                 (with-replay
                   (fn [sid registry]
                     (binding [store/*inline-max-bytes* 0]
                       (state/append-event! sid "block.output" {:output "original"})
                       (let [descriptor (first (get-in @registry [sid :events]))
                             file (::store/file descriptor)
                             altered (assoc (store/read-event descriptor) "output" "disk value")]

                         (with-open [out (java.io.FileOutputStream. ^String file)]
                           (.write out ^bytes (storage-codec/encode altered)))
                         (expect (= "disk value" (get (first (state/events-since sid 0)) "output")))
                         (state/append-event! sid "block.output" {:output "second"})
                         (state/append-event! sid "block.output" {:output "third"})
                         (expect (not (.exists (java.io.File. ^String file))))
                         (expect (= 1 (state/replay-floor sid)))
                         (expect (= [2 3] (mapv #(get % "seq") (state/events-since sid 1))))))))))

(defdescribe failures-declare-gaps-test
             (it "failures declare gaps"
                 (with-replay
                   (fn [sid registry]
                     (binding [store/*inline-max-bytes* 0]
                       (state/append-event! sid "block.output" {:output "first"})
                       (with-redefs [archive/write-frozen! (fn [_]
                                                      (throw (java.io.IOException. "disk full")))]
                         (state/append-event! sid "block.output" {:output "lost"}))
                       (expect (= 2 (state/replay-floor sid)))
                       (expect (empty? (state/events-since sid 0)))
                       (state/append-event! sid "block.output" {:output "third"})
                       (let [file (::store/file (first (get-in @registry [sid :events])))]
                         ;; A partial file must never turn into a silently shortened replay.
                         (spit file "partial")
                         (expect (try (state/events-since sid 2)
                                      false
                                      (catch clojure.lang.ExceptionInfo e
                                        (= ::state/replay-unavailable (:type (ex-data e))))))
                         (expect (= 3 (state/replay-floor sid)))
                         (expect (not (.exists (java.io.File. ^String file))))))))))

(defdescribe deleted-archive-directory-test
             ;; Regression: a script erased the temporary directory of the user. Each larger frame then
             ;; failed until the gateway restarted, and each failure emptied the replay ring.
             (it "stores a frame after another program deleted the archive directory"
                 (with-replay
                   (fn [sid registry]
                     (binding [store/*inline-max-bytes* 0]
                       (state/append-event! sid "block.output" {:output "first"})
                       (let [file (java.io.File.
                                    ^String (::store/file (first (get-in @registry [sid :events]))))
                             directory (.getParentFile file)]

                         (run! #(.delete ^java.io.File %) (.listFiles directory))
                         (.delete directory)
                         (state/append-event! sid "block.output" {:output "second"})
                         (expect (= ["second"]
                                    (mapv #(get % "output") (state/events-since sid 1))))))))))

(defdescribe
  inline-frames-test
  (it "replays a small frame without a file and releases its bytes when it rotates"
      (with-replay (fn [sid _]
                     (let [start (store/inline-total)]
                       (with-redefs [archive/write-frozen! (fn [_]
                                                      (throw (java.io.IOException. "no file")))]
                         (state/append-event! sid "block.output" {:output "first"}))
                       (expect (= ["first"] (mapv #(get % "output") (state/events-since sid 0))))
                       (expect (< start (store/inline-total)))
                       (state/append-event! sid "block.output" {:output "second"})
                       (state/append-event! sid "block.output" {:output "third"})
                       (#'state/drop-session! sid)
                       (expect (= start (store/inline-total)))))))
  (it "writes a file when the inline budget is full"
      (with-replay (fn [sid registry]
                     (binding [store/*inline-budget-bytes* 0]
                       (state/append-event! sid "block.output" {:output "first"}))
                     (let [descriptor (first (get-in @registry [sid :events]))]
                       (expect (some? (::store/file descriptor)))
                       (expect (nil? (::store/frozen descriptor)))
                       (expect (= "first" (get (store/read-event descriptor) "output"))))))))

(defdescribe byte-budget-and-live-handoff-test
             (it "byte budget and live handoff"
                 (with-replay (fn [sid registry]
                                (binding [store/*max-bytes* 1]
                                  (state/append-event! sid "block.output" {:output "too large"}))
                                (expect (= 1 (state/replay-floor sid)))
                                (expect (empty? (get-in @registry [sid :events])))
                                (state/append-event! sid "block.output" {:output "replayed"})
                                (let [observed
                                      (atom [])

                                      replay
                                      (state/subscribe! sid "sink" #(swap! observed conj %) 1)]

                                  (state/append-event! sid "block.output" {:output "live"})
                                  (expect (= [2 3] (mapv #(get % "seq") (concat replay @observed))))
                                  (expect (= "live"
                                             (get (last (state/events-since sid 1)) "output"))))))))

(defdescribe
  publication-waits-for-disk-and-subscription-handoff-test
  (it
    "publication waits for disk and subscription handoff"
    (with-replay
      (fn [sid _registry]
        (let [entered
              (promise)

              release
              (promise)

              started
              (promise)

              original
              store/write-event!

              observed
              (atom [])]

          (with-redefs [store/write-event! (fn [event]
                                             (deliver entered true)
                                             @release
                                             (original event))]
            (let [writer (future (state/append-event! sid "block.output" {:output "durable"}))]
              (try (expect (= true (deref entered 3000 :timeout)))
                   (expect (= 0 (state/current-seq sid)))
                   (let [subscriber (future
                                      (deliver started true)
                                      (state/subscribe! sid "sink" #(swap! observed conj %) 0))]
                     (try (expect (= true (deref started 3000 :timeout)))
                          (expect (= :blocked (deref subscriber 50 :blocked)))
                          (deliver release true)
                          (expect (map? (deref writer 3000 nil)))
                          (expect (= [1] (mapv #(get % "seq") (deref subscriber 3000 []))))
                          (expect (empty? @observed))
                          (state/append-event! sid "block.output" {:output "next"})
                          (expect (= [2] (mapv #(get % "seq") @observed)))
                          (finally (future-cancel subscriber))))
                   (finally (deliver release true) (future-cancel writer))))))))))

(defdescribe concurrent-producers-deliver-in-cursor-order-test
             (it "concurrent producers deliver in cursor order"
                 (with-replay
                   (fn [sid _registry]
                     (let [observed (atom [])]
                       (state/subscribe! sid "sink" #(swap! observed conj (get % "seq")) 0)
                       (let [writers (doall (repeatedly 4
                                                        #(future (dotimes [_ 10]
                                                                   (state/append-event!
                                                                     sid
                                                                     "block.output"
                                                                     {:output "value"})))))]
                         (try (doseq [writer writers]
                                (expect (not= :timeout (deref writer 5000 :timeout))))
                              (expect (= (vec (range 1 41)) @observed))
                              (finally (doseq [writer writers]
                                         (future-cancel writer))))))))))

(defdescribe subscription-reseeds-after-concurrent-forget-test
             (it "subscription reseeds after concurrent forget"
                 (with-replay
                   (fn [sid _registry]
                     (let [observed (atom [])]
                       ;; Forget can win between hydration and the locked replay/live handoff.
                       ;; Recreating the entry must preserve the durable journal's cursor floor.
                       (with-redefs [journal/journal-high-water-seq (constantly 40)
                                     journal/hydrate! (fn [_ _]
                                                    (#'state/drop-session! sid))]

                         (expect (empty? (state/subscribe! sid "sink" #(swap! observed conj %) 40)))
                         (expect (= 40 (state/current-seq sid)))
                         (state/append-event! sid "block.output" {:output "after forget"})
                         (expect (= [41] (mapv #(get % "seq") @observed)))))))))

(defdescribe event-observers-run-outside-replay-lock-test
             (it "event observers run outside replay lock"
                 (with-replay (fn [sid _registry]
                                (let [tap-id
                                      (keyword (str (random-uuid)))

                                      lock-held?
                                      (atom nil)]

                                  (try (state/add-event-tap! tap-id
                                                             (fn [event-sid _]
                                                               ;; Observers may read another session. Holding this session's lock
                                                               ;; across the callback permits cross-session lock inversion.
                                                               (reset! lock-held? (Thread/holdsLock
                                                                                    (store/lock-for
                                                                                      event-sid)))))
                                       (state/append-event! sid "block.output" {:output "observed"})
                                       (expect (false? @lock-held?))
                                       (finally (state/remove-event-tap! tap-id))))))))

(defdescribe
  settled-turn-replay-test
  (it
    "replays a settled turn without its stream only to a rendering client"
    (with-replay
      (fn [sid registry]
        (with-redefs-fn {#'state/EVENT_RING_MAX (delay 20)}
          (fn []
            (doseq [[type payload]
                    [["turn.started" {:turn_id "settled"}]
                     ["content.block.delta" {:turn_id "settled" :text "Seen" :offset 0}]
                     ["content.block.delta" {:turn_id "settled" :text ", then more" :offset 4}]
                     ["block.output" {:turn_id "settled" :output "form"}]
                     ["chunk.response-parse" {:turn_id "settled"}]
                     ["context.updated" {:turn_id "settled"}]
                     ["turn.completed" {:turn_id "settled"}] ["block.output" {:output "unscoped"}]
                     ["turn.started" {:turn_id "running"}]
                     ["content.block.delta" {:turn_id "running" :text "Live" :offset 0}]]]
              (state/append-event! sid type payload))
            (let [frames
                  #(mapv (juxt (fn [event]
                                 (get event "type"))
                               (fn [event]
                                 (get event "turn_id")))
                         %)

                  resumed
                  [["context.updated" "settled"] ["turn.completed" "settled"] ["block.output" nil]
                   ["turn.started" "running"] ["content.block.delta" "running"]]]

              ;; The client saw the turn start and its first delta, then left.
              (expect (= resumed (frames (state/events-since sid 2 :settled))))
              (expect (= resumed
                         (frames (state/subscribe! sid
                                                   "sink" (fn [_])
                                                   2 :settled))))
              (expect (= (into [["turn.started" "settled"]] resumed)
                         (frames (state/events-since sid 0 :settled))))
              ;; A cursor inside the running turn still gets every frame.
              (expect (= [["content.block.delta" "running"]]
                         (frames (state/events-since sid 9 :settled))))
              ;; A client that follows the stream, such as an SDK poll whose window holds
              ;; a turn's last frames and its terminal, gets every frame.
              (expect (= 8 (count (state/events-since sid 2))))
              (expect (= 8
                         (count (state/subscribe! sid
                                                  "follower" (fn [_])
                                                  2 :full))))
              ;; Only the read is filtered; the ring keeps every stored frame.
              (expect (= 10 (count (get-in @registry [sid :events])))))))))))

(defdescribe
  running-iteration-ring-flood-test
  (it "keeps the running iteration's prose and code when live view patches flood the ring"
      ;; Regression: a gh.watch form sent a view.patch about every 6 seconds for
      ;; 18 hours. The patches evicted the prose and code of the running iteration,
      ;; and a resumed app showed the previous iteration's prose as the latest one.
      (with-replay
        (fn [sid registry]
          (with-redefs-fn {#'state/EVENT_RING_MAX (delay 6)}
            (fn []
              (let [iteration-frames
                    (fn [iteration prose]
                      (let [block-id (str "t:assistant-prose:" iteration)]
                        [["content.block.started"
                          {:turn_id "t" :block {:id block-id :type "prose"}}]
                         ["content.block.delta"
                          {:turn_id "t"
                           :iteration iteration
                           :block_id block-id
                           :field "markdown"
                           :text prose
                           :offset 0}]
                         ["block.started"
                          {:turn_id "t" :iteration iteration :form_index 0 :code "watch()"}]]))

                    patch!
                    #(state/append-event! sid
                                          "view.patch"
                                          {:view_id "v" :kind "live" :patch {:seq %}})

                    frames
                    #(mapv (fn [event]
                             [(get event "type") (get event "iteration") (get event "text")])
                           (state/events-since sid 0))]

                (state/append-event! sid "turn.started" {:turn_id "t"})
                (swap! registry assoc-in [sid :current-turn] "t")
                (doseq [[type payload] (concat
                                         (iteration-frames 1 "Old note.")
                                         [["block.output"
                                           {:turn_id "t" :iteration 1 :form_index 0 :output "done"}]
                                          ["iteration.completed" {:turn_id "t" :iteration 1}]]
                                         (iteration-frames 2 "I watch it until it ends."))]
                  (state/append-event! sid type payload))
                (dotimes [i 20]
                  (patch! i))
                (expect (= [["content.block.started" nil nil]
                            ["content.block.delta" 2 "I watch it until it ends."]
                            ["block.started" 2 nil] ["view.patch" nil nil] ["view.patch" nil nil]
                            ["view.patch" nil nil]]
                           (frames)))
                ;; A resume below the floor rewinds and must find the kept frames.
                (expect (< 6 (state/replay-floor sid)))
                ;; A settled turn has nothing to keep: the plain bound applies again.
                (swap! registry assoc-in [sid :current-turn] nil)
                (dotimes [i 3]
                  (patch! i))
                (expect (= (repeat 6 "view.patch")
                           (mapv #(get % "type") (state/events-since sid 0)))))))))))

(defdescribe journal-receipt-handoff-test
  (it "allows same-session replay while the append waits for its journal receipt"
      (with-replay
        (fn [sid _]
          (let [receipt (promise)
                replayed (atom nil)]
            (with-redefs [journal/publish! (fn [& _] receipt)
                          journal/await-write! (fn [done]
                                                 (expect (identical? receipt done))
                                                 (expect (not (Thread/holdsLock (store/lock-for sid))))
                                                 (reset! replayed (state/events-page sid 0 :full))
                                                 true)]
              (state/append-event! sid "block.output" {:output "stored"}))
            (expect (= ["stored"] (mapv #(get % "output") (:events @replayed)))))))))

(defdescribe replay-cursor-property-test
  (it "returns complete pages or a repair marker for generated cursor histories"
      (with-replay
        (fn [sid _]
          (doseq [cap [2 4]
                  page-size [1 2]
                  cursor [0 1 3 9]
                  mode [:intact :failed-write :failed-read :reused-cursor]
                  sparse? [false true]
                  :when (or sparse? (not (#{1 3} cursor)))]
            (#'state/drop-session! sid)
            (with-redefs-fn {#'state/EVENT_RING_MAX (delay cap)
                             #'journal/journal-high-water-seq (constantly 0)}
              (fn []
                (let [ids (if sparse? [1 3 5 7] [1 2 3 4])
                      append! (fn [text]
                                (state/append-event! sid "block.output" {:output text}))]
                  (doseq [id (range 1 (inc (peek ids)))]
                    (if (some #{id} ids)
                      (append! "old")
                      (state/append-event! sid "notification" {} {:store? false})))
                  (let [lost (take (- (count ids) cap) ids)
                        floor (or (last lost) 0)
                        through (peek ids)
                        retained (vec (drop (count lost) ids))
                        load-ids (atom [])
                        read-event store/read-event
                        poll #(state/events-page sid % :full)]
                    (case mode
                      :failed-write
                      (with-redefs [store/write-event! #(assoc % ::store/missing? true)]
                        (append! "lost"))

                      :reused-cursor
                      (let [{:keys [descriptors through]}
                            (with-redefs [journal/hydrate! (fn [& _] (append! "at registration"))]
                              (state/subscribe-replay! sid "sink" (fn [_]) floor :full))]
                        (expect (= (inc (peek ids)) through))
                        (expect (= "at registration" (get (store/read-event (peek descriptors)) "output")))
                        (#'state/drop-session! sid)
                        (dotimes [_ through]
                          (append! "new"))
                        (expect (try (state/read-replay-page! sid descriptors)
                                     false
                                     (catch clojure.lang.ExceptionInfo e
                                       (= ::state/replay-unavailable (:type (ex-data e)))))))

                      nil)
                    (when-not (= mode :reused-cursor)
                      (binding [state/*replay-page-count* page-size]
                        (with-redefs [store/read-event (fn [d]
                                                         (swap! load-ids conj (get d "seq"))
                                                         (if (= mode :failed-read)
                                                           (throw (java.io.IOException. "unreadable"))
                                                           (read-event d)))]
                          (let [through (if (= mode :failed-write) (inc through) through)
                                floor (if (= mode :failed-write) through floor)]
                            (loop [at cursor]
                              (let [wanted (filterv #(< at %) retained)
                                    ahead? (> at through)
                                    below? (< at floor)
                                    page (vec (take page-size wanted))
                                    corrupt? (and (not ahead?) (not below?)
                                                  (= mode :failed-read) (seq page))
                                    gap (cond ahead? through below? floor corrupt? through)
                                    {:keys [events cursor]} (poll at)]
                                (if gap
                                  (do (expect (= [[gap "event.elided"]]
                                                 (mapv (juxt #(get % "seq") #(get % "type")) events)))
                                      (expect (= gap cursor))
                                      (expect (= (if corrupt? [(first page)] []) @load-ids)))
                                  (do (expect (= page (mapv #(get % "seq") events) @load-ids))
                                      (expect (= (if (< (count page) (count wanted))
                                                   (peek page) through)
                                                 cursor))
                                      (reset! load-ids [])
                                      (when (< cursor through)
                                        (recur cursor)))))))))))))))))))

(defdescribe idle-replay-poll-test
  (it "does not visit descriptors at the head or outside the retained range"
      (let [sid "idle-poll"
            scans (atom 0)
            entry (fn [_]
                    {:next-seq 2005 :evicted-through 5
                     :events (map (fn [n]
                                    (swap! scans inc)
                                    {"seq" n "type" "task.ended"})
                                  (range 6 2006))})]
        (with-redefs-fn {#'state/session-entry entry}
          (fn []
            (doseq [mode [:full :settled]]
              (expect (= {:events [] :cursor 2005} (state/events-page sid 2005 mode)))
              (doseq [[at reset-to] [[4 5] [2006 2005]]]
                (let [{:keys [events cursor]} (state/events-page sid at mode)]
                  (expect (= reset-to cursor (get (first events) "seq")))
                  (expect (= "event.elided" (get (first events) "type"))))))
            (expect (= {:events [] :cursor 2005} (state/task-events-since sid 2005)))
            (expect (nil? (state/task-events-since sid 4)))
            (expect (nil? (state/task-events-since sid 2006)))))
        (expect (zero? @scans)))))

(defdescribe bounded-replay-page-test
  (it "pages Task settlements by bytes and count before loading bodies"
      (with-replay
        (fn [sid _]
          (with-redefs-fn {#'state/EVENT_RING_MAX (delay 12)}
            (fn []
              (doseq [n (range 1 4)]
                (state/append-event! sid "task.ended" {:text (apply str (repeat 300 (str n)))})
                (state/append-event! sid "block.output" {:output "other"}))
              (let [loaded (atom [])
                    read-event store/read-event]
                (with-redefs [store/read-event (fn [descriptor]
                                                 (swap! loaded conj (get descriptor "seq"))
                                                 (read-event descriptor))]
                  (binding [state/*replay-page-count* 8 state/*replay-page-bytes* 600]
                    (let [{:keys [events cursor]} (state/task-events-since sid 0)]
                      (expect (= [1] (mapv #(get % "seq") events) @loaded))
                      (expect (= 1 cursor))))
                  (binding [state/*replay-page-count* 1 state/*replay-page-bytes* 4096]
                    (let [{:keys [events cursor]} (state/task-events-since sid 1)]
                      (expect (= [3] (mapv #(get % "seq") events)))
                      (expect (= [1 3] @loaded))
                      (expect (= 3 cursor))
                      (expect (= 6 (:cursor (state/task-events-since sid cursor)))))))))))))
  (it "marks a polling cursor from an earlier gateway as unproven"
      (with-replay
        (fn [sid _]
          (state/append-event! sid "block.output" {:output "one"})
          (let [{:keys [events cursor]} (state/events-page sid 99 :full)
                marker (first events)]
            (expect (= 1 cursor (get marker "cursor") (get marker "seq")))
            (expect (= "event.elided" (get marker "type")))
            (expect (= "replay_unavailable" (get marker "reason")))
            (expect (= {:events [] :cursor 1} (state/events-page sid cursor :full)))))))
  (it "selects replay pages before loading their bodies"
      (with-replay
        (fn [sid _]
          (with-redefs-fn {#'state/EVENT_RING_MAX (delay 8)}
            (fn []
              (doseq [text [(apply str (repeat 300 "a")) (apply str (repeat 300 "b")) "third"]]
                (state/append-event! sid "block.output" {:output text}))
              (let [loaded (atom [])
                    read-event store/read-event
                    {:keys [descriptors]} (state/subscribe-replay! sid "sink" (fn [_]) 0 :full)]
                (with-redefs [store/read-event (fn [descriptor]
                                                 (swap! loaded conj (get descriptor "seq"))
                                                 (read-event descriptor))]
                  (binding [state/*replay-page-count* 8 state/*replay-page-bytes* 550]
                    (let [{:keys [events remaining]} (state/read-replay-page! sid descriptors)]
                      (expect (= [1] (mapv #(get % "seq") events)))
                      (expect (= [1] @loaded))
                      (binding [state/*replay-page-count* 1 state/*replay-page-bytes* 4096]
                        (let [{:keys [events remaining]} (state/read-replay-page! sid remaining)]
                          (expect (= [2] (mapv #(get % "seq") events)))
                          (expect (= [1 2] @loaded))
                          (expect (= [3] (mapv #(get % "seq") remaining)))))))))))))))
