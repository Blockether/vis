(ns com.blockether.vis.tui.background-popover
  "The background list over the footer chip (C-x b b): what runs, how long it runs and a
   stop action for each row, and stop all (C-x b s) for these rows and the subagents.
   Enter opens the view of a row, else the output of its Task.
   Geometry and keys are pure functions of data; only `paint!` and `show!` touch the screen."
  (:require [clojure.string :as str]
            [com.blockether.vis.tui.dialogs :as dlg]
            [com.blockether.vis.tui.footer :as footer]
            [com.blockether.vis.tui.frame :as frame]
            [com.blockether.vis.tui.keymap :as keymap]
            [com.blockether.vis.tui.primitives :as p]
            [com.blockether.vis.tui.state :as state]
            [com.blockether.vis.tui.theme :as t])
  (:import [com.googlecode.lanterna.input KeyStroke KeyType MouseAction MouseActionType]
           [com.googlecode.lanterna.screen TerminalScreen]))

(def ^:private ^:const box-width 72)

(def ^:private ^:const min-cols
  "A narrower screen shows the chip only."
  40)

(def ^:private ^:const chrome-rows
  "Band, two separators, the key line and the border; the stop all row adds two rows."
  6)

(defn- stop-all-row?
  "Show the stop all row: it asks its question, or it stops more than one thing."
  [confirm? live agents]
  (or confirm? (> (+ (long live) (count agents)) 1)))

(defn label
  "What the row runs: the contract label, else the name without its turn prefix."
  [row]
  (or (not-empty (get row "label")) (str/replace (str (get row "name")) #"^t\d+\s+" "")))

(defn elapsed
  "Run time of `row` at `now`, as 9s or 2m 14s."
  [row now]
  (when-let [start (get row "started_at")]
    (let [s (max 0 (quot (- (long now) (long start)) 1000))]
      (if (< s 60) (str s "s") (format "%dm %02ds" (quot s 60) (mod s 60))))))

(defn scope
  "The stop all question: the rows and the running subagents that it stops."
  [{:keys [count agents]}]
  (let [n #(str %1 " " %2 (when (not= 1 %1) "s"))]
    (str "Stop " (n count "task") (when (seq agents) (str " and " (n (clojure.core/count agents) "agent"))) "?")))

(defn hold
  "The rows of the open list. A row keeps its place when it ends: it gets `:ended-at` and
   leaves only when the list hides. A new row goes on top, so the list grows up from the
   footer and the rows under it stay where they are. Each entry is {:row r :ended-at ms}."
  [held running now]
  (let [live (into {} (map (juxt #(get % "id") identity)) running)
        known (set (map #(get-in % [:row "id"]) held))
        kept (mapv (fn [{:keys [row ended-at] :as entry}]
                     (if-let [fresh (live (get row "id"))]
                       {:row fresh}
                       (assoc entry :ended-at (or ended-at now))))
                   held)
        added (->> running
                   (remove #(known (get % "id")))
                   (sort-by #(or (get % "started_at") Long/MAX_VALUE) >)
                   (mapv #(hash-map :row %)))]
    (into added kept)))

(defn measure
  "Where the list stands: its bottom on `footer-row`, at the right edge. `dock` gives the
   running rows (nil when none runs); the list holds the rows of `st` that ended.
   Nil when no row is held or the screen is too narrow."
  [dock {:keys [sel confirm?] :as st} cols footer-row now]
  (let [cols (long cols)
        held (hold (:held st) (:rows dock) now)
        ;; Once shown, the row stays until the list hides: the rows above it keep their lines.
        stop-all? (or (:stop-all? st) (stop-all-row? confirm? (count (remove :ended-at held)) (:agents dock)))
        chrome (+ (long chrome-rows) (if stop-all? 2 0))]
    (when (and (seq held) (>= cols (long min-cols)))
      (let [total (long (count held))
            w (long (min (long box-width) (- cols 2)))
            bottom (dec (long footer-row))
            n (long (max 1 (min total (- bottom chrome))))
            index (long (or (first (keep-indexed #(when (= sel (get-in %2 [:row "id"])) %1) held)) 0))
            first-row (long (max 0 (min (- total n) (- index (dec n)))))
            right (- cols 2)]
        {:dock {:sid (or (:sid dock) (:sid st))
                :count (count (remove :ended-at held))
                :agents (or (:agents dock) [])
                :pending (or (:pending dock) #{})
                :live-view-ids (or (:live-view-ids dock) #{})}
         :held held :sel (get-in held [index :row "id"]) :stop-all? stop-all?
         :index index :first first-row :n n :w w :h (+ chrome n)
         :left (- right w -1) :right right :top (- bottom (+ chrome n) -1) :inner (- w 2)}))))

(defn- row-y [{:keys [top first]} i] (+ (long top) 3 (- (long i) (long first))))

(defn- stop-text [cancelling?] (if cancelling? "stopping…" "stop"))

(defn- column-rules
  "Columns of the rules after KIND, COMMAND and TIME in a row."
  [{:keys [left right]}]
  [(+ (long left) 7) (- (long right) 22) (- (long right) 12)])

(defn- stop-x "First column of the stop action of a row." [geom] (+ 2 (long (peek (column-rules geom)))))

(defn- stop-all-span
  "Columns of the centred `stop all (C-x b s)` row: [x a b], where a is the link."
  [{:keys [left inner]}]
  (let [a "stop all" b (str " (" (keymap/label-for :background-stop-all) ")")]
    [(+ (long left) 1 (quot (- (long inner) (count a) (count b)) 2)) a b]))

(defn- chord-step
  "The C-x keys typed so far, after `key`."
  [chord ^KeyStroke key]
  (let [ctrl-x? (and (.isCtrlDown key) (= KeyType/Character (.getKeyType key)) (= \x (.getCharacter key)))]
    (cond ctrl-x? [:x]
          (and (seq chord) (= KeyType/Character (.getKeyType key))) (conj chord (.getCharacter key))
          :else [])))

(defn- idle?
  "Nothing that stop all can stop."
  [{:keys [count agents]}]
  (and (zero? (long count)) (empty? agents)))

(defn on-key
  "The next popover state and the effect of `key`: {:state s :do [effect ...]} or {:done v}.
   An effect is [:cancel sid id] or [:stop-all sid]; {:done [:open view-id]} opens a view and
   {:done [:log sid row]} shows the output of the Task of `row`. A row that ended keeps its
   place and cannot stop."
  [{:keys [confirm? chord] :as st} key {:keys [dock held index first n left right top h stop-all?] :as geom}]
  (let [{:keys [sid pending]} dock
        live? (fn [i] (and (get held i) (not (:ended-at (get held i)))))
        row (get-in held [index :row])
        at (fn [st i] (assoc st :sel (get-in held [i :row "id"])))
        stoppable? (fn [i] (and (live? i) (not (state/background-task-cancelling? pending (get-in held [i :row])))))
        keep #(hash-map :state (assoc %1 :chord []) :do (vec %2))]
    (cond
      (nil? geom) {:done nil}

      (instance? MouseAction key)
      (let [^MouseAction m key
            x (.getColumn (.getPosition m))
            y (.getRow (.getPosition m))
            [sx a] (stop-all-span geom)]
        (cond
          (not= MouseActionType/CLICK_DOWN (.getActionType m)) {:state st :do []}
          (or (< x (long left)) (> x (long right)) (< y (long top)) (>= y (+ (long top) (long h)))) {:done nil}
          confirm? {:state st :do []}
          (and stop-all? (= y (+ (long top) 4 (long n))) (<= (long sx) x (+ (long sx) (count a))))
          (keep (cond-> st (not (idle? dock)) (assoc :confirm? true)) [])
          :else
          (if-let [i (some #(when (= y (row-y geom %)) %) (range first (+ (long first) (long n))))]
            (let [r (get-in held [i :row]) s (stop-text (state/background-task-cancelling? pending r))]
              (if (and (<= (stop-x geom) x (+ (long (stop-x geom)) (count s))) (stoppable? i))
                (keep (at st i) [[:cancel sid (get r "id")]])
                (keep (at st i) [])))
            {:state st :do []})))

      (not (instance? KeyStroke key)) {:state st :do []}

      :else
      (let [^KeyStroke ks key
            k (.getKeyType ks)
            chord (chord-step chord ks)]
        (cond
          (= chord [:x \b \s]) (keep (cond-> st (not (idle? dock)) (assoc :confirm? true)) [])
          (= chord [:x \b \b]) {:done nil}
          (seq chord) {:state (assoc st :chord chord) :do []}
          confirm? (cond (= k KeyType/Enter) (keep (assoc st :confirm? false) [[:stop-all sid]])
                         (= k KeyType/Escape) (keep (assoc st :confirm? false) [])
                         :else (keep st []))
          (= k KeyType/Escape) {:done nil}
          (= k KeyType/ArrowUp) (keep (at st (mod (dec (long index)) (count held))) [])
          (= k KeyType/ArrowDown) (keep (at st (mod (inc (long index)) (count held))) [])
          (and (= k KeyType/Character) (= \x (.getCharacter ks)) (not (.isCtrlDown ks)))
          (keep st (when (stoppable? index) [[:cancel sid (get row "id")]]))
          (= k KeyType/Enter) (if-let [v (and (live? index) (some (:live-view-ids dock) (get row "view_ids")))]
                                {:done [:open v]}
                                (if row {:done [:log sid row]} (keep st [])))
          :else (keep st []))))))

(defn paint!
  "Draw the list for `geom`. `now` sets the run times."
  [g {:keys [confirm?]} {:keys [dock held index first n w h left right top inner stop-all?] :as geom} now]
  (when geom
    (let [{:keys [pending] running :count} dock
          sel-bg (t/mix-color t/dialog-bg t/header-active-tab-accent 0.12)
          bottom (+ (long top) (long h) -1)]
      (dlg/claim-modal-area! (frame/screen-column left) top (frame/screen-column right) bottom)
      (p/clear-styles! g)
      (p/set-colors! g t/dialog-fg t/dialog-bg)
      (p/fill-rect! g left top w h)
      (p/set-colors! g t/dialog-border t/dialog-bg)
      (p/draw-box! g left top w h)
      (let [y (inc (long top))]
        (p/set-colors! g t/dialog-fg t/header-active-tab-accent)
        (p/fill-rect! g (inc (long left)) y inner 1)
        (p/styled g [p/BOLD]
          (p/put-str! g (+ (long left) 2) y (str "Background · " running))
          (let [open (keymap/label-for :background-tasks)]
            (p/put-str! g (- (long right) 1 (count open)) y open))))
      (p/set-colors! g t/dialog-border t/dialog-bg)
      (p/draw-separator! g left right (+ (long top) 2))
      (doseq [i (range first (+ (long first) (long n)))
              :let [{:keys [row ended-at]} (get held i)
                    y (row-y geom i)
                    on? (and (not confirm?) (= i index))
                    bg (if on? sel-bg t/dialog-bg)
                    stop (if ended-at "ended" (stop-text (state/background-task-cancelling? pending row)))
                    age (or (elapsed row (or ended-at now)) "")]]
        (p/set-colors! g (if ended-at t/dialog-hint t/dialog-fg) bg)
        (p/fill-rect! g (inc (long left)) y inner 1)
        ;; A table, as the team table: KIND │ COMMAND │ TIME │ stop.
        (p/set-colors! g t/dialog-hint bg)
        (p/put-str! g (+ (long left) 2) y (str/upper-case (str (get row "kind"))))
        (p/set-colors! g t/dialog-border bg)
        (doseq [x (column-rules geom)] (p/put-str! g x y "│"))
        (p/set-colors! g (if ended-at t/dialog-hint t/dialog-fg) bg)
        (let [text (p/ellipsize (label row) (max 1 (- (long right) (long left) 33)))]
          (if on?
            (p/styled g [p/BOLD] (p/put-str! g (+ (long left) 9) y text))
            (p/put-str! g (+ (long left) 9) y text)))
        (p/set-colors! g t/dialog-hint bg)
        (p/put-str! g (- (long right) 20) y (p/pad-left age 7))
        (if (= stop "stop")
          (do (p/set-colors! g (if on? t/code-error-fg t/dialog-fg) bg)
              (p/styled g [p/UNDERLINE p/BOLD] (p/put-str! g (stop-x geom) y stop)))
          (do (p/set-colors! g t/dialog-hint bg)
              (p/put-str! g (stop-x geom) y stop))))
      (p/set-colors! g t/dialog-border t/dialog-bg)
      (p/draw-separator! g left right (+ (long top) 3 (long n)))
      (when stop-all?
        (let [y (+ (long top) 4 (long n))]
          (if confirm?
            (let [q (scope dock)]
              (p/set-colors! g t/code-error-fg t/dialog-bg)
              (p/styled g [p/BOLD] (p/put-str! g (+ (long left) 1 (quot (- (long inner) (count q)) 2)) y q)))
            (let [[x a b] (stop-all-span geom)]
              (if (idle? dock)
                (do (p/set-colors! g t/dialog-hint t/dialog-bg) (p/put-str! g x y a))
                (do (p/set-colors! g t/code-error-fg t/dialog-bg)
                    (p/styled g [p/UNDERLINE p/BOLD] (p/put-str! g x y a))))
              (p/set-colors! g t/dialog-hint t/dialog-bg)
              (p/put-str! g (+ (long x) (count a)) y b))))
        (p/set-colors! g t/dialog-border t/dialog-bg)
        (p/draw-separator! g left right (+ (long top) 5 (long n))))
      (dlg/draw-hint-bar! g left (+ (long top) (if stop-all? 6 4) (long n)) inner
                          (if confirm?
                            [["Enter" "yes"] ["Esc" "no"]]
                            (let [row (get-in held [index :row])
                                  view? (and (not (:ended-at (get held index)))
                                             (some (:live-view-ids dock) (get row "view_ids")))]
                              [["↑↓" "select"] ["x" "stop"] ["Enter" (if view? "open" "output")] ["Esc" "hide"]])))
      nil)))

(defn- run-effects! [effects]
  (doseq [[op sid id] effects]
    (case op
      :cancel (state/dispatch [:cancel-background-task sid id])
      :stop-all (state/dispatch [:stop-all-background sid]))))

(defn show!
  "Open the list over the footer chip; `confirm?` opens it on the stop all question. The
   list holds its rows and its place until Esc hides it: a row that ends stays as `ended`,
   and the bottom stays on the footer row of the open time until the screen size changes.
   Return [:open view-id], [:log sid row] or nil."
  [^TerminalScreen screen confirm?]
  (let [result (dlg/run-modal!
                 screen
                 {:init {:held [] :sel nil :confirm? (boolean confirm?) :chord []}
                  :measure (fn [st cols rows]
                             (let [db @state/app-db
                                   [pc pr pf] (:pin st)
                                   footer-row (if (and (= pc cols) (= pr rows))
                                                pf
                                                (- (long rows) (long (footer/rows db))))]
                               (some-> (measure (state/background-task-dock db) st cols footer-row
                                                (System/currentTimeMillis))
                                       (assoc :pin [cols rows footer-row]))))
                  :reconcile (fn [st geom]
                               (if geom
                                 (assoc st :held (:held geom) :sel (:sel geom) :pin (:pin geom)
                                        :stop-all? (:stop-all? geom)
                                        :sid (get-in geom [:dock :sid]))
                                 st))
                  ;; Repaint when a row, a stop request or a second of run time changes.
                  :paint-key (fn [st geom]
                               [st (:held geom) (some-> geom :dock (select-keys [:pending :agents]))
                                (quot (System/currentTimeMillis) 1000)])
                  :paint (fn [g st geom] (paint! g st geom (System/currentTimeMillis)))
                  :on-key (fn [st key geom]
                            (let [r (on-key st key geom)]
                              (if (contains? r :done)
                                {::dlg/done (:done r)}
                                (do (run-effects! (:do r)) (:state r)))))
                  :read-key (fn [screen]
                              (if (dlg/modal-input-pending? screen)
                                (dlg/read-modal-key! screen)
                                (do (Thread/sleep 100) nil)))})]
    (when (and (vector? result) (#{:open :log} (first result))) result)))
