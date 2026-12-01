(ns com.blockether.vis.tui.background-popover
  "The background list over the footer chip (C-x b b): what runs, how long it runs and a
   stop action for each row, and stop all (C-x b s) for these rows and the subagents.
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

(def ^:private ^:const box-width 62)

(def ^:private ^:const min-cols
  "A narrower screen shows the chip only."
  40)

(def ^:private ^:const chrome-rows
  "Band, two separators, the stop all row, a separator, the key line and the border."
  8)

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

(defn measure
  "Where the list stands for `dock`: on the footer at `footer-row`, at the right edge.
   Nil when there is no row or the screen is too narrow."
  [dock {:keys [index]} cols footer-row]
  (let [cols (long cols)
        chrome (long chrome-rows)]
    (when (and dock (>= cols (long min-cols)))
      (let [total (long (:count dock))
            w (long (min (long box-width) (- cols 2)))
            bottom (dec (long footer-row))
            n (long (max 1 (min total (- bottom chrome))))
            index (long (max 0 (min (long (or index 0)) (dec total))))
            first-row (long (max 0 (min (- total n) (- index (dec n)))))
            right (- cols 2)]
        {:dock dock :index index :first first-row :n n :w w :h (+ chrome n)
         :left (- right w -1) :right right :top (- bottom (+ chrome n) -1) :inner (- w 2)}))))

(defn- row-y [{:keys [top first]} i] (+ (long top) 3 (- (long i) (long first))))

(defn- stop-text [cancelling?] (if cancelling? "stopping…" "stop"))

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

(defn on-key
  "The next popover state and the effect of `key`: {:state s :do [effect ...]} or {:done v}.
   An effect is [:cancel sid id] or [:stop-all sid]; {:done [:open view-id]} opens a view."
  [{:keys [confirm? chord] :as st} key {:keys [dock index first n left right top h] :as geom}]
  (let [{:keys [sid rows pending]} dock
        row (get rows index)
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
          (and (= y (+ (long top) 4 (long n))) (<= (long sx) x (+ (long sx) (count a)))) (keep (assoc st :confirm? true) [])
          :else
          (if-let [i (some #(when (= y (row-y geom %)) %) (range first (+ (long first) (long n))))]
            (let [r (get rows i) s (stop-text (state/background-task-cancelling? pending r))]
              (if (and (>= x (- (long right) (count s))) (not (state/background-task-cancelling? pending r)))
                (keep (assoc st :index i) [[:cancel sid (get r "id")]])
                (keep (assoc st :index i) [])))
            {:state st :do []})))

      (not (instance? KeyStroke key)) {:state st :do []}

      :else
      (let [^KeyStroke ks key
            k (.getKeyType ks)
            chord (chord-step chord ks)]
        (cond
          (= chord [:x \b \s]) (keep (assoc st :confirm? true) [])
          (= chord [:x \b \b]) {:done nil}
          (seq chord) {:state (assoc st :chord chord) :do []}
          confirm? (cond (= k KeyType/Enter) (keep (assoc st :confirm? false) [[:stop-all sid]])
                         (= k KeyType/Escape) (keep (assoc st :confirm? false) [])
                         :else (keep st []))
          (= k KeyType/Escape) {:done nil}
          (= k KeyType/ArrowUp) (keep (assoc st :index (mod (dec (long index)) (count rows))) [])
          (= k KeyType/ArrowDown) (keep (assoc st :index (mod (inc (long index)) (count rows))) [])
          (and (= k KeyType/Character) (= \x (.getCharacter ks)) (not (.isCtrlDown ks)))
          (keep st (when-not (state/background-task-cancelling? pending row) [[:cancel sid (get row "id")]]))
          (= k KeyType/Enter) (if-let [v (some (:live-view-ids dock) (get row "view_ids"))]
                                {:done [:open v]}
                                (keep st []))
          :else (keep st []))))))

(defn paint!
  "Draw the list for `geom`. `now` sets the run times."
  [g {:keys [confirm?]} {:keys [dock index first n w h left right top inner] :as geom} now]
  (when geom
    (let [{:keys [rows pending count]} dock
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
          (p/put-str! g (+ (long left) 2) y (str "Background · " count))
          (let [open (keymap/label-for :background-tasks)]
            (p/put-str! g (- (long right) 1 (count open)) y open))))
      (p/set-colors! g t/dialog-border t/dialog-bg)
      (p/draw-separator! g left right (+ (long top) 2))
      (doseq [i (range first (+ (long first) (long n)))
              :let [row (get rows i)
                    y (row-y geom i)
                    on? (and (not confirm?) (= i index))
                    bg (if on? sel-bg t/dialog-bg)
                    stop (stop-text (state/background-task-cancelling? pending row))
                    age (or (elapsed row now) "")]]
        (p/set-colors! g t/dialog-fg bg)
        (p/fill-rect! g (inc (long left)) y inner 1)
        (let [text (p/ellipsize (label row) (- (long inner) 24))]
          (if on? (p/styled g [p/BOLD] (p/put-str! g (+ (long left) 2) y text)) (p/put-str! g (+ (long left) 2) y text)))
        (p/set-colors! g t/dialog-hint bg)
        (p/put-str! g (- (long right) 20) y (p/pad-left age 7))
        (p/set-colors! g t/dialog-border bg)
        (p/put-str! g (- (long right) 11) y "│")
        (if (= stop "stop")
          (do (p/set-colors! g (if on? t/code-error-fg t/dialog-fg) bg)
              (p/styled g [p/UNDERLINE p/BOLD] (p/put-str! g (- (long right) (count stop)) y stop)))
          (do (p/set-colors! g t/dialog-hint bg)
              (p/put-str! g (- (long right) (count stop)) y stop))))
      (p/set-colors! g t/dialog-border t/dialog-bg)
      (p/draw-separator! g left right (+ (long top) 3 (long n)))
      (let [y (+ (long top) 4 (long n))]
        (if confirm?
          (let [q (scope dock)]
            (p/set-colors! g t/code-error-fg t/dialog-bg)
            (p/styled g [p/BOLD] (p/put-str! g (+ (long left) 1 (quot (- (long inner) (count q)) 2)) y q)))
          (let [[x a b] (stop-all-span geom)]
            (p/set-colors! g t/code-error-fg t/dialog-bg)
            (p/styled g [p/UNDERLINE p/BOLD] (p/put-str! g x y a))
            (p/set-colors! g t/dialog-hint t/dialog-bg)
            (p/put-str! g (+ (long x) (count a)) y b))))
      (p/set-colors! g t/dialog-border t/dialog-bg)
      (p/draw-separator! g left right (+ (long top) 5 (long n)))
      (dlg/draw-hint-bar! g left (+ (long top) 6 (long n)) inner
                          (if confirm?
                            [["Enter" "yes"] ["Esc" "no"]]
                            [["↑↓" "select"] ["x" "stop"] ["Enter" "open"] ["Esc" "hide"]]))
      nil)))

(defn- run-effects! [effects]
  (doseq [[op sid id] effects]
    (case op
      :cancel (state/dispatch [:cancel-background-task sid id])
      :stop-all (state/dispatch [:stop-all-background sid]))))

(defn show!
  "Open the list over the footer chip; `confirm?` opens it on the stop all question. It
   follows the live rows and closes when no row is left. Return the view ID to open, or nil."
  [^TerminalScreen screen confirm?]
  (let [dock #(state/background-task-dock @state/app-db)
        result (dlg/run-modal!
                 screen
                 {:init {:index 0 :confirm? (boolean confirm?) :chord []}
                  :measure (fn [st cols rows]
                             (let [db @state/app-db]
                               (measure (state/background-task-dock db) st cols (- (long rows) (long (footer/rows db))))))
                  :reconcile (fn [st geom] (if geom (assoc st :index (:index geom)) st))
                  ;; Repaint when a row, a stop request or a second of run time changes.
                  :paint-key (fn [st geom]
                               [st (some-> geom :dock (select-keys [:rows :pending :agents]))
                                (quot (System/currentTimeMillis) 1000)])
                  :paint (fn [g st geom] (paint! g st geom (System/currentTimeMillis)))
                  :on-key (fn [st key geom]
                            (let [r (on-key st key geom)]
                              (if (contains? r :done)
                                {::dlg/done (:done r)}
                                (do (run-effects! (:do r)) (:state r)))))
                  :read-key (fn [screen]
                              (cond (nil? (dock)) (KeyStroke. KeyType/Escape)
                                    (dlg/modal-input-pending? screen) (dlg/read-modal-key! screen)
                                    :else (do (Thread/sleep 100) nil)))})]
    (when (and (vector? result) (= :open (first result))) (second result))))
