(ns com.blockether.vis.tui.golden.agent-team
  "Export the team dock, background popover and toast key walks."
  (:require [charred.api :as json]
            [clojure.java.io :as io]
            [com.blockether.vis.tui.agent-team :as team]
            [com.blockether.vis.tui.agent-team-test :as team-tests]
            [com.blockether.vis.tui.background-popover :as background]
            [com.blockether.vis.tui.background-popover-test :as background-tests]
            [com.blockether.vis.tui.capture :as cap]
            [com.blockether.vis.tui.clock :as clock]
            [com.blockether.vis.tui.golden.grid :as grid]
            [com.blockether.vis.tui.golden.gallery :as gallery]
            [com.blockether.vis.tui.keymap :as keymap]
            [com.blockether.vis.tui.notifications :as notice]
            [com.blockether.vis.tui.primitives :as p]
            [com.blockether.vis.tui.render :as render]
            [com.blockether.vis.tui.shared-theme :as shared-theme]
            [com.blockether.vis.tui.theme :as theme]
            [com.blockether.vis.tui.time-axis :as axis]
            [com.blockether.vis.tui.toasts :as toasts]
            [com.blockether.vis.tui.toasts-test :as toast-tests])
  (:import [com.googlecode.lanterna.input KeyStroke]))

(def ^:private sid "golden-leader")

(defn- fixture [id]
  (with-open [r (io/reader (io/resource (str "vis-contract/fixtures/" id ".json")))]
    (json/read-json r)))

(defn- chords []
  {:toggle_dock (keymap/label-for :toggle-agent-dock)
   :toggle_timeline (keymap/label-for :toggle-agent-timeline)
   :background_tasks (keymap/label-for :background-tasks)
   :background_stop_all (keymap/label-for :background-stop-all)
   :open_agents (mapv #(str (keymap/group-chord :agents) " " %) (range 1 10))})

(defn- dock-cases []
  (let [now @#'team-tests/now-ms
        leader {:start (- now 200000)
                :steps [{:assistant-prose "I **fixed** the `parser`."
                         :forms [{:started-at-ms (- now 120000)
                                  :activity {:rows [{:operation "council.wait" :duration-ms 30000}]}}
                                 {:started-at-ms (- now 30000)
                                  :activity {:rows [{:operation "council.wait" :state "running"}]}}]}]}
        clock {"turn_id" "turn-1" "worked_ms" 100000 "busy_since" (- now 12000)}
        every @#'team-tests/every-state
        base {:now now :agents every :running_turn "turn-1" :clocks [clock] :leader leader}]
    (mapv (fn [[id value]] (merge {:id id :surface "dock"} base value))
          [["folded" {:keys []}]
           ["table" {:keys ["toggle_dock"]}]
           ["timeline" {:keys ["toggle_dock" "toggle_timeline"]}]
           ["timeline-short" {:keys ["toggle_timeline"] :leader (dissoc leader :steps)}]
           ["scrolled" {:keys ["toggle_dock" "scroll" "scroll" "scroll"]}]
           ["fold-restores-timeline" {:keys ["toggle_timeline" "toggle_dock" "toggle_dock"]}]
           ["budget" {:keys ["toggle_dock"] :max_lines 8}]
           ["fold-for-budget" {:keys ["toggle_dock"] :max_lines 5}]
           ["pushed-team" {:keys ["toggle_timeline"] :agents (get (fixture "team-updated") "merged")
                           :now 12000 :running_turn "team-1" :leader nil :clocks []}]
           ["wake-team" {:keys ["toggle_dock"] :agents (get (fixture "council-wake") "agents")
                          :now 95000 :running_turn nil :leader nil :clocks []}]])))

(defn- paint-dock! [g {:keys [agents clocks running_turn keys cols now leader max_lines]}]
  (let [marks (atom {})]
    (with-redefs [team/summary (constantly {:agents agents :clocks (into {} (map (juxt #(get % "turn_id") identity)) clocks)})
                  axis/axis-marks (let [axis axis/axis-marks]
                                    (fn [ms] (let [ticks (axis ms)] (swap! marks assoc (str ms) ticks) ticks)))]
      (let [expanded @#'team/expanded-docks
            timelines @#'team/timeline-docks
            offsets @#'team/dock-offsets]
        (try
          (doseq [key keys]
            (case key
              "toggle_dock" (team/toggle-dock! sid)
              "toggle_timeline" (team/toggle-timeline! sid)
              "scroll" (team/scroll-dock! sid running_turn 1)))
          (let [lines (team/dock-lines sid running_turn cols leader max_lines)
                ctx (#'team/dock-context lines now)
                iw (#'team/dock-width cols)]
            (doseq [[y {:keys [line]}] (map-indexed vector lines)]
              (p/set-colors! g theme/code-block-fg theme/terminal-bg)
              (p/fill-rect! g 0 y cols 1)
              (#'team/paint-segments! g 1 y (#'team/line-segments line iw now ctx) theme/terminal-bg)))
          (finally
            (swap! expanded disj sid)
            (swap! timelines disj sid)
            (swap! offsets dissoc sid)))))
    @marks))

(defn- background-cases []
  (let [row (deref #'background-tests/task)
        two [(row 1) (row 2)]
        stage (fn [rows & [more]] (merge {:rows rows :now 100000} more))
        base {:surface "background" :footer 17 :stages [(stage two)]}]
    (mapv (fn [[id value]] (merge {:id id} base value))
          [["background-single" {:stages [(stage [(row 1)])]}]
           ["background-move" {:stages [(stage two {:keys ["down"]})]}]
           ["background-confirm" {:stages [(stage two {:keys ["stop_all"] :agent_count 2})]}]
           ["background-cancel-confirm" {:stages [(stage two {:keys ["stop_all" "escape"]})]}]
           ["background-changes" {:stages [(stage two {:keys ["down"]})
                                           (stage [(row 1) (row 3)] {:pending ["t3"] :now 101000})]}]
           ["background-idle" {:stages [(stage two) (stage [] {:now 101000})]}]
           ["background-opens-view" {:stages [(stage two {:live_view_ids ["v1"]})]}]
           ["background-log" {:stages [(stage [(get-in (fixture "agents-task") ["status" "task"])])]}]
           ["background-scrolled" {:footer 14 :stages [(stage (mapv row (range 12)) {:keys (vec (repeat 11 "down"))})]}]])))

(defn- background-keys [key]
  (case key
    "stop_all" [(KeyStroke. \x true false) (cap/key-stroke \b) (cap/key-stroke \s)]
    [(cap/key-stroke ({"down" :down "up" :up "escape" :esc} key))]))

(defn- paint-background! [g {:keys [cols footer stages]}]
  (let [reconcile (fn [st geom]
                    (merge st (select-keys geom [:held :sel :stop-all?])
                           (when (get-in geom [:dock :sid]) {:sid (get-in geom [:dock :sid])})))
        [st geom now]
        (reduce (fn [[st] {:keys [rows keys now agent_count live_view_ids pending]}]
                  (let [dock {:sid sid :rows rows :agents (vec (repeat (or agent_count 0) {}))
                              :live-view-ids (set live_view_ids) :pending (set pending)}
                        measure #(background/measure dock % cols footer now)
                        st (reconcile st (measure st))
                        st (reduce (fn [st key]
                                     (let [geom (measure st)]
                                       (:state (background/on-key st key geom))))
                                   st (mapcat background-keys keys))
                        geom (measure st)]
                    [(reconcile st geom) geom now]))
                [{}] stages)]
    (background/paint! g st geom now)
    nil))

(defn- toast-cases []
  (let [notice (fn [id text opts] (merge {:id id :text text :level "info"} opts))
        wrap-file "~/Downloads/Vis Artifacts/release-plan-for-the-acme-widgets-rollout-0f3f2a1e.html"
        global (notice "n1" @#'toast-tests/long-text {:title "Release" :source "forge" :level "warn" :ttl_ms 4000})
        file (notice "n2" wrap-file {:title "Exported as HTML" :level "success" :ttl_ms nil
                                      :links [{:text wrap-file :path "/Users/ada/export.html"}]})
        session (notice "n3" "Read https://example.com/notes first. 中 🚀 é ┌"
                        {:session_id sid :level "error" :ttl_ms nil})
        put (fn [n] {:op "push" :notice n})
        show {:op "show" :sid sid}
        base {:surface "toasts" :now 4000}]
    (mapv (fn [[id value]] (merge {:id id} base value))
          [["toast-lanes" {:actions [(put session) (put global) show]}]
           ["toast-progress" {:actions [(put global) show {:op "show" :sid sid :at 6000}] :now 6000}]
           ["toast-file-pager" {:actions [(put global) (put file) show]}]
           ["toast-next" {:actions [(put global) (put file) show {:op "next" :id "n2"} show]}]
           ["toast-dismiss" {:actions [(put global) (put file) show {:op "dismiss" :id "n2"} show]}]
           ["toast-expired" {:actions [(put global) (put session) show {:op "show" :sid sid :at 8000}] :now 8000}]
           ["toast-info" {:actions [(put (notice "n4" "Tool completed." {})) show]}]])))

(defn- paint-toasts! [g {:keys [cols rows actions]}]
  (let [clock (atom 4000)
        store @#'notice/store
        saved @store]
    (try
      (reset! store {:entries [] :pages {} :session nil})
      (with-redefs [clock/now-ms (fn ^long [] (long @clock))
                    notice/ensure-ticker! (constantly nil)]
        (let [pages (reduce (fn [pages {:keys [op at id sid notice]}]
                              (when at (reset! clock at))
                              (case op
                                "push" (do (notice/notify!
                                              (:text notice)
                                              (cond-> {:id (:id notice) :level (keyword (:level notice))
                                                       :title (:title notice) :source (:source notice)
                                                       :session-id (:session_id notice) :links (:links notice)}
                                                (contains? notice :ttl_ms) (assoc :ttl-ms (:ttl_ms notice)))) pages)
                                "next" (do (notice/page! id 1) pages)
                                "dismiss" (do (notice/dismiss! id) pages)
                                "show" (notice/show! sid)))
                            {} actions)
              cards (toasts/cards pages {:screen-cols cols :rows rows :chat-left 0 :cols cols
                                         :text-top 2 :messages-bottom rows})]
          (toasts/paint! g (:global cards) false)
          (toasts/paint! g (:session cards) false)))
      (finally (reset! store saved))))
  nil)

(defn- card-cases []
  (let [base {:surface "card" :team_id "turn-1" :now @#'team-tests/now-ms
              :agents @#'team-tests/every-state :clock {"turn_id" "turn-1" "worked_ms" 170000}}
        leader {:start (- (:now base) 200000) :end (- (:now base) 1000)
                :answer "# Answer\nFixed the **parser** and ran `cargo test`."}]
    [(assoc base :id "card-folded" :expanded false)
     (assoc base :id "card-open" :expanded true)
     (assoc base :id "card-leader" :expanded true :leader leader)]))

(defn- paint-card! [g {:keys [team_id agents leader clock expanded cols now]}]
  (let [card (assoc (team/card team_id agents leader) :clock clock :expanded? expanded)
        rows (:rows card)
        bg theme/terminal-bg]
    (p/set-colors! g theme/code-block-fg bg)
    (p/fill-rect! g 0 1 cols 1)
    (#'team/paint-head-segments! g 0 1 cols (team/card-head-segments card) bg)
    (when expanded
      (let [columns (team/table-columns rows cols)]
        (doseq [[y line] (map-indexed vector (team/table-lines rows))]
          (#'team/paint-table-line! g 0 (+ 2 y) cols line columns now bg)))))
  nil)

(defn- name-cases []
  (let [turn (first (get (fixture "council-wake") "turns"))]
    [{:id "name-assistant" :surface "speaker" :agent_name "A very long agent name with a title" :role "assistant"}
     {:id "name-queued" :surface "speaker" :agent_name "Ada" :role "user" :status "queued"}
     {:id "name-user" :surface "speaker" :agent_name "Ada" :role "user" :text "Council wake — literal user text"}
     {:id "name-council" :surface "speaker" :agent_name "Ada" :role "user"
      :request_kind (get turn "request_kind") :council (get turn "council")}]))

(defn- paint-speaker! [g {:keys [role status agent_name request_kind council cols text]}]
  (render/draw-chat-bubble! g (cond-> {:role (keyword role) :text (or text "Done.")}
                               status (assoc :status (keyword status))
                               request_kind (assoc :request-kind (keyword request_kind))
                               council (assoc :council council))
                            0 0 cols {:agent-name agent_name})
  nil)

(defn export!
  "Write the grids and the inputs used by the painters. Return the number of grids."
  [out-dir]
  (let [previous @theme/active-theme-id
        cases (concat (dock-cases) (background-cases) (toast-cases) (name-cases) (card-cases))
        ids (sort (keys shared-theme/built-in-themes))]
    (try
      (doseq [theme-id ids
              :let [palette (#'gallery/palette (theme/apply-theme! theme-id))]
              scenario cases
              cols (if (= "speaker" (:surface scenario)) [12 42] [42 120])
              :let [id (str (:id scenario) "-" cols)
                    input (assoc scenario :cols cols :rows (if (= "speaker" (:surface scenario)) 1 28) :chords (chords))
                    [paint renderer] (case (:surface scenario)
                                       "dock" [paint-dock! "com.blockether.vis.tui.agent-team/paint-segments!"]
                                       "background" [paint-background! "com.blockether.vis.tui.background-popover/paint!"]
                                       "toasts" [paint-toasts! "com.blockether.vis.tui.toasts/paint!"]
                                       "card" [paint-card! "com.blockether.vis.tui.agent-team/paint-table-line!"]
                                       "speaker" [paint-speaker! "com.blockether.vis.tui.render/draw-chat-bubble!"])
                    opts {:id (str "agent_team/" id "-" theme-id) :theme theme-id :palette palette
                          :source {:renderer renderer :input (str "golden/agent_team/inputs/" id ".json")}}
                    {:keys [frames ret]} (grid/capture! (assoc input :keys [] :paint! #(paint (:g %) input)) opts)
                    file (io/file out-dir "inputs" (str id ".json"))]]
        (when (= theme-id (first ids))
          (io/make-parents file)
          (spit file (str (json/write-json-str (cond-> input ret (assoc :axis_marks ret))) "\n")))
        (grid/write-grid! (io/file out-dir (str id "-" theme-id ".json")) (last frames)))
      (let [file (io/file out-dir "inputs" "widths.json")
            corpus ["é" "中" "🚀" "👩‍💻" "🇵🇱" "┌─┤│●" "中é🚀┌" "☀️" "⬆️"]]
        (spit file (str (json/write-json-str (zipmap corpus (map p/display-width corpus))) "\n")))
      (* 2 (count cases) (count ids))
      (finally (theme/apply-theme! previous)))))
