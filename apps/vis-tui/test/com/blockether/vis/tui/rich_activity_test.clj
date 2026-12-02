(ns com.blockether.vis.tui.rich-activity-test
  (:require [charred.api :as json]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [com.blockether.vis.contract.activity :as activity]
            [com.blockether.vis.contract.view :as spec]
            [com.blockether.vis.contract.wire :as wire]
            [com.blockether.vis.tui.capture :as cap]
            [com.blockether.vis.tui.live-view :as lv]
            [com.blockether.vis.tui.primitives :as p]
            [com.blockether.vis.tui.render :as render]
            [com.blockether.vis.tui.theme :as t]
            [com.blockether.vis.tui.view-materializer :as materializer]
            [com.blockether.vis.tui.view-model :as model]
            [lazytest.core :refer [defdescribe expect it]])
  (:import [com.googlecode.lanterna TextColor TextColor$RGB]))

(def ^:private widths [40 60 80 120 200])

(defn- copy-receipt
  "The first row of the shared Activity copy case `case-name`."
  [case-name]
  (->> (io/resource "vis-contract/fixtures/activity-copy.json")
       slurp
       json/read-json
       (tree-seq coll? seq)
       (some #(when (= case-name (get % "name")) %))
       (#(get % "projection"))
       activity/from-wire
       :rows
       first))

(def ^:private test-receipt (copy-receipt "shared components in a test presentation"))

(def ^:private lint-receipt (copy-receipt "shared code marks in a lint finding"))

(def ^:private tally (get-in test-receipt [:presentation :content 0]))

(def ^:private steps (get-in test-receipt [:presentation :content 1]))

(def ^:private badges (get-in test-receipt [:presentation :content 2]))

(def ^:private comparison (get-in test-receipt [:presentation :sections 0 :content 0]))

(def ^:private code (get-in lint-receipt [:presentation :sections 0 :content 0]))

(defn- live-view
  [block]
  (model/live-view<-wire (wire/->wire
                           {:id "fixture" :title "Output" :nodes [(assoc block :id "component")]})))

(defn- glyphs [cells] (apply str (map :ch cells)))

(defn- rgb [^TextColor c] [(.getRed c) (.getGreen c) (.getBlue c)])

(defn- tint [ink] (rgb (t/mix-color t/code-block-bg ink 0.18)))

(defn- live-frame
  [block width]
  (let [rows
        (lv/plan (lv/opened (live-view block)) width)

        captured
        (cap/capture! {:cols (+ width 4)
                       :rows (count rows)
                       :paint! (fn [{:keys [g]}]
                                 (doseq [[y row] (map-indexed vector rows)]
                                   (lv/paint-plan-entry! g 0 y (+ width 3) "fixture" row)))})]

    (expect (nil? (:error captured)))
    (doseq [row rows]
      (expect (<= (p/display-width (:text row)) width)))
    (mapv #(subvec % 2 (+ 2 width)) (last (:frames captured)))))

(defn- activity-frame
  [block width]
  (let [entries
        (#'render/activity-content-entries [block] (+ width 4) 0 "s" false)

        captured
        (cap/capture!
          {:cols (+ width 4)
           :rows (count entries)
           :paint! (fn [{:keys [g]}]
                     (doseq [[y {:keys [line meta]}] (map-indexed vector entries)]
                       (#'render/draw-bubble-row!
                        g
                        {:answer-start 0
                         :bg-color t/terminal-bg
                         :btop 0
                         :bubble-w (+ width 2)
                         :bx 0
                         :fg-color t/dialog-fg
                         :h-pad 2
                         :line-meta [meta]
                         :lines [line]
                         :lines-offset y
                         :viewport-top 0
                         :zone-bg t/terminal-bg
                         :zone-fg t/dialog-fg}
                        y)))})]

    (expect (nil? (:error captured)))
    (let [frame (last (:frames captured))]
      (doseq [cells frame]
        (expect (every? #(= " " (:ch %)) (concat (take 2 cells) (drop (+ width 2) cells))))
        (expect (every? #(= (rgb t/terminal-bg) (:bg %)) (drop (+ width 2) cells))))
      (mapv #(subvec % 2 (+ 2 width)) frame))))

(defdescribe
  shared-painters
  (it "paints the same cells and colors in Live View and Activity"
      (doseq [width
              widths

              block
              [tally comparison code steps badges
               (assoc-in comparison [:rows 0 :label] "only in second argument")]]

        (expect (= (live-frame block width) (activity-frame block width)))))
  (it
    "puts the counts under a bar that fills the width, as the web does"
    (doseq [[width shares] [[39 [36 1 2]] [40 [37 1 2]] [60 [56 1 3]] [80 [74 2 4]] [120 [112 3 5]]
                            [200 [186 5 9]]]]
      (let [[row counts :as rows] (live-frame tally width)
            bar (vec (take-while #(= "━" (:ch %)) row))
            show (fn [cells]
                   (str/trim (glyphs cells)))]

        (expect (= (mapv vector
                         shares
                         (map rgb
                              [(t/legible-ink t/status-ok t/code-block-bg)
                               (t/legible-ink t/footer-error-fg t/code-block-bg) t/code-border-fg]))
                   (mapv (fn [xs]
                           [(count xs) (:fg (first xs))])
                         (partition-by :fg bar))))
        (expect (= width (count bar)))
        (expect (= 2 (count rows)))
        (expect (= "42 / 44  41 passed  1 failed" (show counts)))
        (expect (= rows
                   (live-frame (update tally :segments conj {:label "skipped" :count 0 :tone :idle})
                               width)))
        (let [[_ zero] (live-frame (assoc (dissoc tally :total)
                                   :segments [{:label "passed" :count 0 :tone :ok}
                                              {:label "failed" :count 0 :tone :error}])
                                 width)]
          (expect (= "0 passed" (show zero))))
        (let [[bar] (live-frame (dissoc (assoc-in tally [:segments 0 :count] 100000) :total) width)]
          (expect (= 1
                     (count (filter #(and (= "━" (:ch %))
                                          (= (rgb (t/legible-ink t/footer-error-fg t/code-block-bg))
                                             (:fg %)))
                                    bar))))))))
  (it "keeps every component tone legible in light and dark themes"
      (let [original
            @t/active-theme-id

            tones
            ["ok" "error" "warn" "idle" "running"]]

        (try (doseq [theme ["blockether-light" "blockether-dark"]]
               (t/apply-theme! theme)
               (let [check (fn [{:keys [fg bg]}]
                             (let [color (fn [[r g b]]
                                           (TextColor$RGB. (int r) (int g) (int b)))]
                               (expect (>= (t/contrast-ratio (color fg) (color bg)) 4.5))))
                     block {:type "steps" :steps (mapv #(hash-map :id % :label % :tone %) tones)}
                     chip {:type "badge" :badges (mapv #(hash-map :id % :label % :tone %) tones)}]

                 (doseq [row (live-frame block 40)]
                   (check (first row)))
                 (doseq [cell (first (live-frame chip 80))
                         :when (not= " " (:ch cell))]

                   (check cell))))
             (finally (t/apply-theme! original)))))
  (it "stacks labels above their values when the value rail is too narrow"
      (let [block
            (assoc comparison
              :rows [{:label "actual" :text "false" :tone "error"}
                     {:label "only in second argument" :text "abc" :tone "ok"}])

            width
            34

            rows
            (live-frame block width)]

        (expect (= ["actual" "  false" "only in second argument" "  abc"]
                   (mapv (comp str/trimr glyphs) rows)))
        (expect (every? #(= (tint t/footer-error-fg) (:bg %)) (subvec (second rows) 2)))))
  (it "aligns display-width labels, preserves lines, and tints only the values"
      (doseq [width widths]
        (let [block (assoc comparison
                      :rows [{:label "✓" :text "one\ntwo" :tone "ok"}
                             {:label "📁 file" :text "bad" :tone "error"}
                             {:label "warn" :text "check" :tone "warn"}
                             {:label "form" :text ":success" :language "clojure"}])
              frame (live-frame block width)
              col (inc (p/display-width "📁 file"))]

          (expect (= 5 (count frame)))
          (expect (= ["one" "two" "bad" "check" ":success"]
                     (mapv #(str/trimr (glyphs (subvec % col))) frame)))
          (expect (= (rgb t/dialog-hint) (:fg (ffirst frame))))
          (doseq [[row bg]
                  (map vector
                       frame
                       (map tint [t/status-ok t/status-ok t/footer-error-fg t/footer-warning-fg]))]
            (expect (every? #(= bg (:bg %)) (subvec row col)))
            (expect (every? #(= (rgb t/code-block-bg) (:bg %)) (subvec row 0 col))))
          (expect (= (rgb t/code-syntax-special-fg) (:fg (get-in frame [4 col])))))))
  (it
    "aligns source numbers, tints marked rows including continuation lines, and leaves plain code alone"
    (doseq [width widths]
      (let [long-line (apply str (repeat width "x"))
            [first-row marked continuation last-row] (live-frame (assoc code
                                                                   :start-line 9
                                                                   :marks [10]
                                                                   :text
                                                                   (str "one\n" long-line "\nlast"))
                                                                 width)
            [without-gutter marked-without] (live-frame (assoc (dissoc code :start-line) :marks [2])
                                                        width)
            plain (assoc (dissoc code :start-line :marks :language) :text "one\ntwo")]

        (expect (= " 9 │ one" (str/trimr (glyphs first-row))))
        (expect (= "10 │ " (glyphs (take 5 marked))))
        (expect (= "     " (glyphs (take 5 continuation))))
        (expect (= "11 │ last" (str/trimr (glyphs last-row))))
        (expect (= (rgb t/dialog-hint) (:fg (nth marked 3))))
        (expect (= (rgb (t/legible-ink t/footer-error-fg
                                       (t/mix-color t/code-block-bg t/footer-error-fg 0.18)))
                   (:fg (first marked))))
        (expect (every? #(= (tint t/footer-error-fg) (:bg %))
                        (concat marked continuation marked-without)))
        (expect (str/starts-with? (glyphs without-gutter) "(defn restore"))
        (expect (= ["one" "two"] (mapv (comp str/trimr glyphs) (live-frame plain width)))))))
  (it "draws step tones, a running mark, and spaced badge chips"
      (doseq [width widths]
        (let [steps (update steps
                            :steps
                            into
                            [{:id "failed" :label "Stop" :tone "error"}
                             {:id "wait" :label "Wait ✓ 📁" :tone "idle"}])
              rows (live-frame steps width)
              [badge-line] (live-frame badges width)]

          (expect (= ["✓ Compile — 18 s" "◉ Run" "✕ Stop" "· Wait ✓ 📁"]
                     (mapv #(str/replace (str/trimr (glyphs %)) "📁📁" "📁") rows)))
          (expect (= (mapv #(rgb (t/legible-ink % t/code-block-bg))
                           [t/status-ok t/header-active-tab-accent t/footer-error-fg t/dialog-hint])
                     (mapv (comp :fg first) rows)))
          (expect (= " needs postgres ×2   win32 only" (str/trimr (glyphs badge-line))))
          (expect (= (tint t/footer-warning-fg) (:bg (first badge-line))))
          (expect (= (rgb t/code-block-bg) (:bg (nth badge-line 19)))))))
  (it "retains new Live View fields on the wire and in an archived document"
      (doseq [block [tally comparison code]]
        (let [view (live-view block)
              text (materializer/->markdown view)]

          (expect (nil? (spec/live-view-error view)))
          (expect (= text (materializer/->markdown (:view (materializer/parse-markdown text)))))))))

(defn- row-containing [frame text] (some #(when (str/includes? (glyphs %) text) %) frame))

(defn- capture-full
  [width]
  (let [test-row
        (-> test-receipt
            (assoc :duration-ms 14200)
            (assoc-in [:presentation :headline] "Clojure tests")
            (assoc-in [:presentation :summary] "")
            (assoc-in [:presentation :aside] "lazytest")
            (assoc-in [:presentation :content] [tally])
            (assoc-in [:presentation :sections 0 :content 0 :rows 1 :text] ":success\n:ready"))

        build-row
        {:id "build"
         :sequence 2
         :operation "clj.build"
         :state "running"
         :summary "Build native"
         :duration-ms 102000
         :resources []
         :evidence []
         :presentation {:headline "Build native"
                        :summary ""
                        :aside "graalvm ce"
                        :content
                        [(update steps :steps into [{:id "link" :label "Link image" :tone "idle"}])
                         badges]}}

        entries
        (#'render/activity-detail-entries
         {:node-id "test"
          :activity-rows [test-row (assoc lint-receipt :sequence 2 :duration-ms 900) build-row]
          :activity-expanded? (constantly true)}
         (- width 2)
         "fixture")]

    (cap/capture! {:cols width
                   :rows (+ 3 (count entries))
                   :paint! (fn [{:keys [g]}]
                             (render/draw-chat-bubble! g
                                                       {:role :assistant
                                                        :prewrapped-lines (mapv :line entries)
                                                        :line-meta (mapv :meta entries)}
                                                       0
                                                       1
                                                       (- width 2)))})))

(defdescribe
  activity-boundaries
  (it
    "keeps an entire test Activity and build Activity inside the content rail"
    (doseq [width widths]
      (let [{:keys [error frames]} (capture-full width)
            frame (last frames)
            ;; Components end with the step rows, two columns before the bubble edge.
            end (- width 3)
            section (row-containing frame "committed files")
            expected (row-containing frame "expected")
            continuation (row-containing frame ":ready")
            actual (row-containing frame "actual")
            source (row-containing frame "41 │")
            trail (some->> section (.indexOf ^java.util.List frame) dec (nth frame))
            bar (row-containing frame "━━━")
            step (row-containing frame "◉ Run")
            badge (row-containing frame "needs postgres ×2")]

        (expect (nil? error))
        (expect (every? some? [section trail expected continuation actual source bar step badge]))
        (let [at (first (keep-indexed (fn [y row]
                                        (when (str/includes? (glyphs row) "Build native") y))
                                      frame))]
          (expect (str/blank? (glyphs (nth frame (dec (long at)))))))
        (let [at (first (keep-indexed (fn [y row]
                                        (when (= bar row) y))
                                      frame))]
          (expect (str/blank? (glyphs (nth frame (dec (long at)))))))
        (doseq [row frame]
          (expect (= " " (:ch (first row)) (:ch (last row))))
          (expect (= (rgb t/terminal-bg) (:bg (first row)) (:bg (last row)))))
        (doseq [[row start bg]
                [[expected 10 (tint t/status-ok)] [continuation 10 (tint t/status-ok)]
                 [actual 10 (tint t/footer-error-fg)] [source 1 (tint t/footer-error-fg)]]]
          (expect (= (set (range start end))
                     (into #{}
                           (keep-indexed (fn [x cell]
                                           (when (= bg (:bg cell)) x)))
                           row))))
        (expect (= (set (range 1 end))
                   (into #{}
                         (keep-indexed (fn [x cell]
                                         (when (= "━" (:ch cell)) x)))
                         bar)))
        ;; A rich row is one card: its body and sections keep the headline's left edge.
        (doseq [[row start glyph] [[bar 1 "━"] [step 1 "◉"] [badge 2 "n"] [source 1 "4"]
                                   [trail 1 nil] [section 1 nil]]]
          (expect (every? #(= " " (:ch %)) (take start row)))
          (expect (if glyph (= glyph (:ch (nth row start))) (not= " " (:ch (nth row start))))))
        (let [x (str/index-of (glyphs section) "committed files")]
          (expect (not-any? :bold (subvec section x (+ x 15)))))
        (when (>= width 60)
          (expect (str/ends-with? (str/trimr (glyphs trail)) "runtime_test.clj:103")))
        (expect (every? #(= (rgb t/dialog-hint) (:fg %)) (subvec trail 1 4)))
        (let [y (.indexOf ^java.util.List frame trail)]
          (expect (= (set (range 1 end))
                     (into #{}
                           (keep-indexed (fn [x cell] (when (= "─" (:ch cell)) x)))
                           (nth frame (dec y)))))))))
  (it "keeps the first tally under the headline of a closed row"
      (let [row
            (-> test-receipt
                (assoc-in [:presentation :content] [tally])
                (assoc-in [:presentation :headline] "Clojure tests")
                (assoc-in [:presentation :summary] "1 failed, 41 passed"))

            entries
            (#'render/activity-detail-entries
             {:node-id "test"
              :activity-rows [row]
              :activity-expanded? (fn [k _]
                                    (str/ends-with? (str k) "#band"))}
             78
             "fixture")

            lines
            (mapv :line entries)

            at
            (first (keep-indexed (fn [y line]
                                   (when (str/includes? line "━") y))
                                 lines))]

        (expect (some? at))
        (expect (str/blank? (str/replace (nth lines (dec (long at))) @#'render/activity-marker "")))
        (expect (not-any? #(str/includes? % "committed files") lines))
        ;; Regression, user report: the summary repeated the counts of the tally under it.
        (expect (not-any? #(str/includes? % "1 failed, 41 passed") lines))))
  (it "cuts the trail first, then keeps the end of the headline"
      (let [name-parts
            #'render/section-name-parts

            head
            "restores its committed files"

            trail
            ["runtime" "an extra long outer context" "run-turn!"]]

        (expect (= {:trail "… › run-turn! › " :headline head} (name-parts trail head 44)))
        (expect (= {:trail "" :headline "… committed files"} (name-parts trail head 18)))
        (expect (= {:trail "" :headline head}
                   (name-parts ["runtime-test" "extra long context"] head 39))))))

(defn write-captures!
  "Write the Activity test frames for review to `dir`."
  [dir]
  (mapv (fn [width]
          (let [{:keys [error frames]} (capture-full width)]
            (when error (throw error))
            (cap/shot! {:grid (last frames)
                        :trim false
                        :out (str (io/file dir (str "rich-activity-" width ".png")))})))
        [80 120]))
