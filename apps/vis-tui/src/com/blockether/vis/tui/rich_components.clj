(ns com.blockether.vis.tui.rich-components
  "Shared rows and painters for Activity and Live View. Widths are terminal cells."
  (:require [clojure.string :as str]
            [com.blockether.vis.tui.ansi :as ansi]
            [com.blockether.vis.tui.client :as vis]
            [com.blockether.vis.tui.markdown-layout :as layout]
            [com.blockether.vis.tui.primitives :as p]
            [com.blockether.vis.tui.theme :as t]))

(set! *warn-on-reflection* true)

(def tone-glyph
  "One cell that says the tone WITHOUT colour, for a terminal that has none, a
   screenshot in review, and a human who does not see red."
  {:ok "✓" :error "✗" :warn "!" :running "▸" :idle "·"})

(defn tone-fg
  "The ink one tone wears. The vocabulary is the engine's own closed `live-tones`,
   so a colour the phone paints is a colour the terminal paints."
  ([tone] (tone-fg tone t/dialog-fg))
  ([tone default]
   (case tone
     :ok
     t/status-ok

     :warn
     t/footer-warning-fg

     :error
     t/footer-error-fg

     :running
     t/header-active-tab-accent

     :idle
     t/dialog-hint

     default)))

(defn flat-text
  "One cell's worth of text: a newline would eat the row under it and padding is
   the rail's job."
  [x]
  (-> (str x)
      (str/replace #"\s*\n\s*" " ")
      str/trim))

(def ^:private markdown-mark
  "What could START inline markdown. Text holding none of these cannot hold any
   and skips the walker entirely: a table repaints its whole window on every
   patch, so the ordinary cell — a host name, a count — must not pay for a parse
   it cannot need."
  #"[*_`\[]")

(defn md-runs
  "ONE line of styled runs: `text` read as INLINE markdown through the TUI's own
   markdown walker — the same one the transcript above the band paints through —
   so a `code span`, a **bold** word or a link inside a live node reads here
   exactly as it reads there.

   This is why the node vocabulary needs no `markdown` type and refuses one: the
   markup lives INSIDE the strings a node already carries, where every surface
   and the model's own document render it, instead of in a node whose shape only
   one surface could paint."
  [text]
  (let [flat (flat-text text)]
    (if (re-find markdown-mark flat)
      (into [] (comp (map :runs) cat) (layout/ast->lines (vis/markdown->ast flat) 4096))
      [{:text flat}])))

(defn runs-width
  "How many columns `runs` (or segments — both are `:text` carriers) put down."
  ^long [runs]
  (reduce (fn [^long w r]
            (+ w (long (p/display-width (str (:text r))))))
          0
          runs))

(defn runs-cut
  "`runs` cut to `w` display columns, the last run that still fits ellipsized —
   the styled twin of `primitives/ellipsize`, so a cell too long for its column
   says so with the same `…` the rest of the TUI uses. Every other key a run
   carries rides through the cut, so this trims painted SEGMENTS — ink, styles
   and all — as readily as markdown runs."
  [runs w]
  (loop [out
         []

         used
         0

         rs
         (seq runs)]

    (if (or (nil? rs) (>= (long used) (long w)))
      out
      (let [run
            (first rs)

            shown
            (p/ellipsize (str (:text run)) (- (long w) (long used)))]

        (recur (cond-> out
                 (seq shown)
                 (conj (assoc run :text shown)))
               (+ (long used) (long (p/display-width shown)))
               (next rs))))))

(defn run-segments
  "Styled markdown runs as [[paint-segments!]] segments over one base ink: a code
   span or a link takes the accent the transcript gives it, bold adds BOLD and
   italic adds ITALIC, and every other run wears the ink of the row it is on."
  [runs fg styles]
  (mapv (fn [{:keys [text style]}]
          {:text text
           :fg
           (if (or (contains? style :code) (contains? style :link)) t/header-active-tab-accent fg)
           :styles (cond-> (vec styles)
                     (contains? style :bold)
                     (conj p/BOLD)

                     (contains? style :italic)
                     (conj p/ITALIC))})
        runs))

(defn segment-line
  "The plain line a row of segments reads as — what a test, a screenshot and a
   copied screen all see, taken FROM the segments instead of measured twice."
  [segments]
  (apply str (map :text segments)))

(defn- spaces [n] (apply str (repeat n \space)))

(defn- segment-row [kind segments] {:kind kind :segments segments :text (segment-line segments)})

(defn- tone-ink
  ([tone] (tone-ink tone t/code-block-bg))
  ([tone bg] (t/legible-ink (tone-fg tone) bg)))

(defn- tint
  [tone]
  (when (#{:ok :error :warn} tone) (t/mix-color t/code-block-bg (tone-fg tone) 0.18)))

(defn- bar-widths
  "Fit proportional shares to cells, with one cell minimum for each share."
  [counts width]
  (let [sum
        (reduce +' counts)

        quotas
        (mapv #(/ (*' % width) sum) counts)

        initial
        (mapv #(max 1 (long %)) quotas)]

    (loop [cells
           initial

           delta
           (- width (reduce + initial))]

      (if (zero? delta)
        cells
        (let [add?
              (pos? delta)

              eligible
              (filter #(or add? (> (long (cells %)) 1)) (range (count cells)))

              score
              (if add? #(- (quotas %) (cells %)) #(- (cells %) (quotas %)))

              at
              (first (sort-by (comp - score) eligible))

              step
              (if add? 1 -1)]

          (recur (update cells at + step) (- delta step)))))))

(defn- pack
  "Fit each group to one line, then place groups from left to right."
  [groups width gap]
  (reduce (fn [rows group]
            (let [line
                  (peek rows)

                  group
                  (runs-cut group width)]

              (cond (nil? line) [group]
                    (> (+ (runs-width line) (long gap) (runs-width group)) (long width))
                    (conj rows group)
                    :else (conj (pop rows) (into (conj line {:text (spaces gap)}) group)))))
          []
          groups))

(defn- tally-rows
  "The bar takes the whole width; the counts follow on their own rows, as on the web."
  [{:keys [segments total]} width]
  (let [active
        (filterv #(pos? (:count %)) segments)

        seen
        (reduce +' 0 (map :count active))

        left
        (- (or total seen) seen)

        track
        {:count (max 1 left)}

        shares
        (vec (take width
                   (cond-> active
                     (or (pos? left) (empty? active))
                     (conj track))))

        counts
        (mapv (fn [{:keys [label count tone]}]
                [{:text (str count) :fg (tone-ink (keyword tone))}
                 {:text (str " " (p/expand-tabs (flat-text label))) :fg t/dialog-hint}])
              (if (seq active) active (take 1 segments)))

        groups
        (if total (into [[{:text (str seen " / " total) :fg t/code-result-fg}]] counts) counts)

        bar
        (mapv (fn [{:keys [tone]} cells]
                {:text (apply str (repeat cells \━))
                 :fg (if tone (tone-ink (keyword tone)) t/code-border-fg)})
              shares
              (bar-widths (mapv :count shares) width))]

    (into [(segment-row :rich-bar bar)]
          (map #(segment-row :rich-line %))
          (pack groups width 2))))

(defn- code-lines
  [text language]
  (str/split (layout/color-source (p/expand-tabs text) language) #"\r\n|\n|\r" -1))

(defn- source-row
  [segments body body-col bg]
  {:kind :rich-source
   :segments segments
   :body body
   :body-col body-col
   :bg bg
   :text (str (p/pad-right (segment-line segments) body-col)
              (str/replace body #"\u001b\[[0-9;]*m" ""))})

(defn- compare-rows
  [{:keys [rows]} width]
  (let [width
        (long width)

        labels
        (map (comp p/expand-tabs flat-text :label) rows)

        label-w
        (reduce max 0 (map p/display-width labels))

        aligned-w
        (- width label-w 1)

        stacked?
        (< aligned-w (max 16 label-w))

        body-col
        (if stacked? (min 2 (dec width)) (inc label-w))

        body-w
        (- width body-col)]

    (into []
          cat
          (map (fn [{:keys [text language tone]} label]
                 (let [bg
                       (tint (keyword tone))

                       label-rows
                       (when stacked?
                         (map #(segment-row :rich-line [{:text % :fg t/dialog-hint}])
                              (p/fold-cols label width)))

                       values
                       (mapcat #(p/ansi-fold-cols % body-w) (code-lines text language))]

                   (into (vec label-rows)
                         (map-indexed (fn [i body]
                                        (source-row (when (and (not stacked?) (zero? (long i)))
                                                      [{:text label :fg t/dialog-hint}])
                                                    body
                                                    body-col
                                                    bg)))
                         values)))
               rows
               labels))))

(defn numbered-code? [block] (or (:start-line block) (seq (:marks block))))

(defn shared?
  "True when `block` is a shared component. The web client uses the same test."
  [block]
  (case (some-> (:type block)
                name)
    ("tally" "compare" "steps" "badge")
    true

    "code"
    (boolean (numbered-code? block))

    false))

(defn- code-rows
  [{:keys [text language start-line marks]} width]
  (let [width
        (long width)

        lines
        (code-lines text language)

        first-line
        (long (or start-line 1))

        num-w
        (if start-line (count (str (+' first-line (dec (count lines))))) 0)

        gutter-w
        (if (and (pos? num-w) (< (+ num-w 4) width)) (+ num-w 3) 0)

        marked?
        (set marks)]

    (into []
          cat
          (map-indexed (fn [i line]
                         (let [number
                               (+' first-line (long i))

                               mark?
                               (marked? number)

                               bg
                               (when mark? (tint :error))

                               gutter
                               (when (pos? gutter-w)
                                 [{:text (p/pad-left (str number) num-w)
                                   :fg (if mark? (tone-ink :error bg) t/dialog-hint)
                                   :bg bg} {:text " │ " :fg t/dialog-hint :bg bg}])]

                           (map-indexed (fn [part body]
                                          (assoc (source-row (if (zero? (long part))
                                                               gutter
                                                               [{:text (spaces gutter-w) :bg bg}])
                                                             body
                                                             gutter-w
                                                             bg)
                                            :band-from (when mark? 0)))
                                        (p/ansi-fold-cols line (- width gutter-w)))))
                       lines))))

(defn- step-rows
  [steps width fresh]
  (mapv
    (fn [{:keys [id label detail value tone]}]
      (let [tone
            (keyword tone)

            fresh?
            (contains? fresh id)

            ink
            (tone-ink tone)

            styles
            (if fresh? [p/BOLD] [])

            mark
            (case tone
              :running
              "◉"

              :error
              "✕"

              (get tone-glyph tone "·"))

            said
            (into [{:text (str mark " ") :fg ink :styles styles}]
                  cat
                  [(run-segments (md-runs (p/expand-tabs label)) ink styles)
                   (when (seq (flat-text detail))
                     (into [{:text " — " :fg t/dialog-hint}]
                           (run-segments (md-runs (p/expand-tabs detail)) t/dialog-hint [])))])

            reported
            (when (seq (flat-text value))
              (runs-cut (run-segments (md-runs value) t/dialog-hint []) (max 0 (- (long width) 2))))

            fitted
            (runs-cut said (if (seq reported) (- (long width) 1 (runs-width reported)) width))

            segments
            (if (seq reported)
              (into (conj fitted
                          {:text (spaces
                                   (- (long width) (runs-width fitted) (runs-width reported)))})
                    reported)
              fitted)]

        (assoc (segment-row :step segments)
          :item-id id
          :tone tone
          :is-fresh fresh?)))
    steps))

(defn- badge-rows
  [badges width fresh]
  (let [chips (map (fn [{:keys [id label tone]}]
                     (let [tone (keyword tone)
                           ink (tone-fg tone)
                           bg (or (tint tone) (t/mix-color t/code-block-bg ink 0.14))
                           styles (if (contains? fresh id) [p/BOLD] [])]

                       [{:text (str " "
                                    (p/ellipsize (p/expand-tabs (flat-text label))
                                                 (max 0 (- (long width) 2)))
                                    " ")
                         :fg (tone-ink tone bg)
                         :bg bg
                         :styles styles}]))
                   badges)]
    (mapv #(segment-row :badge %) (pack chips width 1))))

(defn rows
  "The rows for a shared component. Nil means the caller owns this block."
  [block width fresh]
  (let [width (max 1 (long width))]
    (some->> (case (keyword (:type block))
               :tally
               (tally-rows block width)

               :compare
               (compare-rows block width)

               :code
               (when (numbered-code? block) (code-rows block width))

               :steps
               (step-rows (:steps block) width fresh)

               :badge
               (badge-rows (:badges block) width fresh)

               nil)
             (mapv #(assoc % :component-width width)))))

(defn rule
  "One edge line across `width`, as the web border between the sections of a rich row."
  [width]
  (let [width (max 1 (long width))]
    [(assoc (segment-row :rich-line [{:text (apply str (repeat width \─))
                                       ;; The web hairline: text ink at 18 % over the paper.
                                       :fg (t/mix-color t/code-block-bg t/dialog-fg 0.18)}])
       :component-width width)]))

(defn paint-segments!
  "Paint styled segments inside a measured span. Leave the rest of the row alone."
  [g col row width fg bg segments]
  (reduce (fn [^long used {text :text ink :fg fill :bg styles :styles}]
            (let [shown (p/ellipsize (p/expand-tabs text) (max 0 (- (long width) used)))]
              (when (seq shown)
                (p/set-colors! g (or ink fg) (or fill bg))
                (p/styled g (or styles []) (p/put-str! g (+ (long col) used) row shown)))
              (+ used (p/display-width shown))))
          0
          segments))

(defn paint-row!
  "Paint a component row in [col, col+width) with its own paper and ink."
  [g col row width {:keys [segments body body-col band-from component-width] tint-bg :bg}]
  (let [width
        (min (long width) (long (or component-width width)))

        col
        (long col)

        bg
        t/code-block-bg]

    (when (pos? width)
      (p/clear-styles! g)
      (p/set-colors! g t/dialog-fg bg)
      (p/fill-rect! g col row width 1)
      (when tint-bg
        (let [offset (min width (long (or band-from body-col 0)))]
          (p/set-colors! g t/dialog-fg tint-bg)
          (p/fill-rect! g (+ col offset) row (- width offset) 1)))
      (paint-segments! g col row width t/dialog-fg bg segments)
      (when (and body (< (long body-col) width))
        (ansi/paint-line! g
                          (+ col (long body-col))
                          row
                          (p/ansi-truncate-cols body (- width (long body-col)))
                          t/dialog-fg
                          (or tint-bg bg)
                          t/dialog-fg
                          (or tint-bg bg))))))
