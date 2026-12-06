(ns com.blockether.vis.tui.golden.text
  "Export terminal text layout with the reference painters."
  (:require [charred.api :as json]
            [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [com.blockether.vis.tui.ansi :as ansi]
            [com.blockether.vis.tui.columns :as columns]
            [com.blockether.vis.tui.format :as fmt]
            [com.blockether.vis.tui.markdown-layout :as md]
            [com.blockether.vis.tui.markers :as m]
            [com.blockether.vis.tui.presentation :as ir]
            [com.blockether.vis.tui.primitives :as p]
            [com.blockether.vis.tui.render :as render]
            [com.blockether.vis.tui.shared-theme :as shared]
            [com.blockether.vis.tui.table :as table]
            [com.blockether.vis.tui.theme :as t]
            [com.blockether.vis.tui.util :as util])
  (:import [com.googlecode.lanterna SGR TerminalSize TerminalTextUtils TextCharacter TextColor UnicodeWidth]
           [com.googlecode.lanterna.graphics BasicTextImage]
           [java.util Base64]
           [java.util.zip Inflater InflaterInputStream]))

(def ^:private widths [30 60 100])

(def ^:private width-inputs
  ["" "ASCII" "a\tb" "a\r\nb" "\r\n中" "\u007f" "\u0085" "\u001b[0m"
   "❤" "❤️" "中" "中文" "ｱｲ" "アイ" "ＡＢ" "𰻞" "𠮷" "한국어" "한" "á" "\u0301" " \u0301"
   "É" "é" "a̐éö̲" "น้ํา" "กำ" "ກຳ" "क" "कि" "क्त" "क्र" "ব্র" "ខ្មែរ"
   "─│┼╴╵▍▸…·" "·✓○●️" "א״ב" "لا" "🏳️‍🌈" "👩🏽‍💻" "👨‍👩‍👧‍👦" "👋🏿"
   "👩🏻‍❤️‍💋‍👨🏽" "🧑‍🚀" "🫨" "🦾" "🚄🚅" "✈" "✈︎" "✈️" "x️" "⌚︎"
   "🇵🇱🇺🇸" "🇵" "1⃣" "1️⃣" "©️" "☀" "☀️" "🛜" "\u200b" "\u200d" "\u2060" "\u00ad"
   "\ue110a\ue111" "\ue116👩‍💻\ue117" "\ue11b" "\t\u0301x" "\u001b\u0301x" "a\u0000😀"])

(defn- export-codepoint-widths! [dir]
  (spit (io/file dir "codepoint-widths.json")
        (json/write-json-str
          (loop [cp 0 previous -1 runs []]
            (if (< cp 0x110000)
              (let [w (UnicodeWidth/codePointWidth (int cp))]
                (recur (inc cp) w (if (= w previous) runs (conj runs [cp w]))))
              runs)))))

(defn- export-width! [dir]
  (spit (io/file dir "width.json")
        (json/write-json-str
          (mapv (fn [s]
                  {:text s
                   :width (p/display-width s)
                   :legacy-width (TerminalTextUtils/getColumnWidth s)
                   :budget (mapv (fn [n]
                                   {:columns n
                                    :prefix (subs s 0 (p/col-prefix-end s n))
                                    :truncate (p/truncate-cols s n)
                                    :middle (p/truncate-middle s n)
                                    :ellipsis (p/ellipsize s n)
                                    :fold (p/fold-cols s n)
                                    :wrap (p/word-wrap s n)})
                                 [0 1 2 4 8])
                   :tabs (p/expand-tabs s)})
                width-inputs))))

(defn- rgb-hex [^TextColor color]
  (format "#%02x%02x%02x" (.getRed color) (.getGreen color) (.getBlue color)))

(def ^:private roles
  [:answer-bg :answer-fg :md-h1-fg :md-h2-fg :md-h3-fg :dialog-hint
   :dialog-bg :dialog-fg :code-block-fg :code-block-bg :code-border-fg :code-ok-bg
   :code-err-bg :code-success-fg :code-error-fg :code-syntax-string-fg :warning-fg
   :code-syntax-number-fg :code-syntax-special-fg :code-syntax-keyword-fg :text-fg
   :code-syntax-comment-fg :result-highlight-fg])

(defn- palette []
  (into (sorted-map)
        (map (fn [role] [(name role) (rgb-hex (var-get (ns-resolve 'com.blockether.vis.tui.theme (symbol (name role)))))]))
        roles))

(def ^:private modifiers
  [[SGR/BOLD :bold] [SGR/ITALIC :italic] [SGR/UNDERLINE :underline]
   [SGR/REVERSE :reverse] [SGR/CROSSED_OUT :strike] [SGR/BLINK :blink]])

(defn- cell-style [^TextCharacter c]
  (let [mods (.getModifiers c)]
    (into {:fg (rgb-hex (.getForegroundColor c)) :bg (rgb-hex (.getBackgroundColor c))}
          (keep (fn [[modifier id]] (when (.contains mods modifier) [id true])))
          modifiers)))

(defn- read-grid [^BasicTextImage image cols rows]
  (let [styles (volatile! [])
        style-id (fn [s]
                   (let [prior (.indexOf ^java.util.List @styles s)]
                     (if (neg? prior) (let [id (count @styles)] (vswap! styles conj s) id) prior)))
        lines (mapv (fn [y]
                      (loop [x 0 out []]
                        (if (>= x cols)
                          out
                          (let [^TextCharacter c (.getCharacterAt image (int x) (int y))
                                w (if (.isDoubleWidth c) 2 1)
                                glyph (.getCharacterString c)
                                style (style-id (cell-style c))
                                out (if (= style (peek (peek out)))
                                      (conj (pop out) [(str (first (peek out)) glyph) style])
                                      (conj out [glyph style]))]
                            (recur (+ x w) out)))))
                    (range rows))]
    {:lines lines :styles @styles}))

(defn- markdown-rows [ast cols justify]
  (md/ast->entries ast cols {:mode :answer :justify? (some? justify) :full-justify? (= justify "full")}))

(defn- paint-markdown! [g y cols {:keys [line meta]}]
  (let [m (subs line 0 1)
        args {:bg-color t/answer-bg :fg-color t/answer-fg :zone-bg t/answer-bg
              :zone-fg t/answer-fg :in-answer? true :fbx 0 :x 0 :y y :viewport-top 0
              :iw cols :fill-iw cols :line line :meta meta}]
    (cond (contains? @#'render/answer-md-row-markers m)
          (#'render/paint-answer-md-row! g args)

          (contains? @#'render/md-block-row-markers m)
          (#'render/paint-md-block-row! g args)

          :else
          (p/paint-styled-line! g 0 y (subs line 1) t/answer-fg t/answer-bg t/code-block-fg t/code-block-bg))))

(defn- table-rows [{:keys [columns rows]} cols]
  (let [widths (table/column-widths columns (- cols 2))
        aligns (map :align columns)]
    (vec (concat [(table/boxed-border-line widths :top)
                  (table/boxed-row-line widths (map :label columns) aligns)
                  (table/boxed-border-line widths :middle)]
                 (map #(table/boxed-row-line widths % aligns) rows)
                 [(table/boxed-border-line widths :bottom)]))))

(defn- paint-grid [family input cols justify]
  (let [rows (case family
               "markdown" (markdown-rows input cols justify)
               "ansi" (str/split-lines input)
               "table" (table-rows input cols))
        n (count rows)
        img (BasicTextImage. (TerminalSize. (int cols) (int (max 1 n))))
        g (.newTextGraphics img)]
    (doseq [[y row] (map-indexed vector rows)]
      (p/clear-styles! g)
      (let [[fg bg] (case family
                      "ansi" [t/code-block-fg t/code-block-bg]
                      "table" [t/dialog-fg t/dialog-bg]
                      [t/answer-fg t/answer-bg])]
        (p/set-colors! g fg bg)
        (p/fill-rect! g 0 y cols 1)
        (case family
          "markdown" (paint-markdown! g y cols row)
          "ansi" (ansi/paint-line! g 0 y (p/ansi-truncate-cols row cols) fg bg)
          "table" (table/draw-line! g 0 y cols (= y 4) row))))
    (assoc (read-grid img cols n) :rows n)))

(defn- fixture [name] (json/read-json (slurp (io/resource (str "vis-contract/fixtures/" name)))))

(defn- transcript-answer []
  (let [data (fixture "transcript-export.json")
        chunk (get-in data ["export" "turns" 0 "iterations_chunk"])
        bytes (.decode (Base64/getDecoder) ^String (get-in data ["chunks" chunk]))
        inflater (Inflater. true)]
    (try
      (with-open [in (InflaterInputStream. (java.io.ByteArrayInputStream. bytes) inflater)]
        (get-in (json/read-json in) [0 "answer"]))
      (finally (.end inflater)))))

(defn- sources [dir]
  (let [inputs (io/file dir "inputs")
        from-file (fn [family id name] {:family family :id id :source (str "golden/text/inputs/" name)
                                        :input (slurp (io/file inputs name))})
        ast-path "resources/fixtures/bdc79ae9_markdown_ast.edn"
        contract (fn [id file part input family]
                   {:family family :id id :source (str "vis-contract/fixtures/" file "#" part) :input input})]
    [(from-file "markdown" "edges" "edges.md")
     (assoc (from-file "markdown" "justify-near" "justify.md") :justify "near")
     (assoc (from-file "markdown" "justify-full" "justify.md") :justify "full")
     (from-file "markdown" "fences" "fences.md")
     (assoc (from-file "markdown" "syntax" "syntax.md") :needs-syntax true)
     {:family "markdown" :id "readme" :source "README.md" :input (slurp "../../README.md")}
     {:family "markdown" :id "shortcuts" :source "resources/vis-docs/shortcuts.md"
      :input (slurp "../../resources/vis-docs/shortcuts.md")}
     {:family "markdown" :id "report" :source (str "apps/vis-tui/test/" ast-path)
      :input (ir/render (edn/read-string (slurp (io/resource ast-path))) :markdown)}
     (contract "answer" "transcript-export.json" "vis-chunk-1/0/answer" (transcript-answer) "markdown")
     (contract "shell" "activity-shell.json" "9/result/out" (get-in (fixture "activity-shell.json") [9 "result" "out"]) "ansi")
     (from-file "ansi" "sgr" "ansi.txt")
     (from-file "ansi" "git-show" "git-show.txt")
     (from-file "table" "fixed" "table.json")]))

(defn- parse-input [family input]
  (case family
    "markdown" (ir/markdown->ast input)
    "table" (update (json/read-json input :key-fn keyword) :columns
                    #(mapv (fn [col] (update col :align keyword)) %))
    input))

(defn- column-cases []
  (let [children [{:type :button :natural 14 :rows 1}
                  {:type :text :natural 20 :rows 3 :is-growing true}
                  {:type :badge :natural 11 :rows 2}
                  {:type :text :natural 6 :rows 1 :is-growing true}]
        plan (fn [node width]
               (with-meta (mapv (fn [i] {:kind :label :text (str (:natural node) "/" width "/" i)})
                                 (range (:rows node)))
                 {:stretch-row {:kind :label :text "stretch"} :natural (:natural node)}))
        measure (fn [width rows] (min width (:natural (meta rows))))
        blank {:kind :blank}]
    (vec (for [layout [{:type :flex :direction :row :gap :sm}
                       {:type :flex :direction :row :gap :xs :align :center :justify :between :is-wrapping true}
                       {:type :flex :direction :row :gap :none :align :end :justify :end}
                       {:type :flex :direction :column :gap :lg :align :center}
                       {:type :grid :min-width :xs :gap :sm :columns 3}
                       {:type :grid :min-width :lg :gap :xs}
                       {:type :stack :gap :none}]
               width [1 10 30 60 100 nil]
               :let [rows (columns/layout layout width children plan measure columns/zip-columns blank)]]
           {:layout layout :width width
            :rows (mapv (fn [row]
                          (case (:kind row)
                            :blank nil
                            :row-overflow "…"
                            :columns {:slots (:cell-slots row) :cells (mapv :text (:cells row))}
                            (:text row))) rows)
            :parts (mapv #(mapv :text %) (:parts (meta rows)))}))))

(defn- helper-cases []
  (let [csv "Name,Amount,Note\r\nPoland,\"$1,234.50\",\"City \"\"name\"\"\"\r\nJapan,9,\"Multi\nline\"\r\nFrance,\n中,12%"
        rows (table/parse-csv csv)
        retry {:event/type :llm.routing/provider-retry :status 503}
        fallback {:event/type :llm.routing/provider-fallback :status 429}
        moved {:event/type :llm.routing/provider-fallback :scope :session-pick :to-provider :other :to-model "org/new"}
        summary {:llm-selected {:provider :openai :model "org/start"}
                 :llm-actual {:provider :other :model "org/new"}
                 :llm-fallback? true :llm-routing-trace [retry fallback moved]
                 :tokens {"input" 11461 "output" 35 "cached" 4096}
                 :tokens-per-second 42.55 :cost {"total_cost" 0.007}
                 :duration-ms 1050.2}]
    {:columns (column-cases)
     :csv {:source csv :rows rows :natural (table/csv-natural-width rows)
           :asc (table/sort-csv-rows (rest rows) 1 :asc)
           :desc (table/sort-csv-rows (rest rows) 1 :desc)
           :sizes (mapv (fn [w] (let [widths (table/csv-widths rows w)]
                                 {:width w :widths widths :stretch (table/csv-stretch-widths widths w)
                                  :lines (table/csv-grid-lines rows w)})) [1 10 30 60 100])}
     :format {:facts (mapv (fn [v] [v (fmt/humanize-fact-key v)]) ["turn_8" "api_key" "vis--tool" "éclair" "  "])
              :bytes (mapv (fn [v] [v (fmt/format-bytes v " ")]) [0 -1 1024 1536 1152 10240 10752 1073741824])
              :durations (mapv (fn [v] [v (fmt/format-duration v)]) [-1 0 0.1 999 1050 1250 59999 60510 75000])
              :summary (fmt/meta-summary-line summary)
              :all (fmt/format-meta-line summary {:model false :prefix ["prefix"] :suffix ["suffix"]})}
     :util {:fences (mapv (fn [v] [v (util/fence-delimiter v) (util/fenced v "text")]) ["" "test" "```\n`````"])
            :trunc (mapv (fn [n] [n (util/truncate "a😀中" n)]) [-1 0 1 2 3 4 5])}}))

(defn export!
  "Write the grids and the width corpus. Return the number of grids."
  [out-dir]
  (let [dir (io/file out-dir)
        previous @t/active-theme-id
        cases (sources dir)]
    (export-width! dir)
    (export-codepoint-widths! dir)
    (spit (io/file dir "helpers.json") (json/write-json-str (helper-cases)))
    (spit (io/file dir "cases.json") (json/write-json-str cases))
    (try
      (count
        (for [theme (sort (keys shared/built-in-themes))
              :let [_ (t/apply-theme! theme) colors (palette)]
              {:keys [family id source input justify]} cases
              :let [parsed (parse-input family input)]
              cols widths
              :let [name (str family "-" id "-" cols "-" theme)]]
          (spit (io/file dir (str name ".json"))
                (json/write-json-str
                  (assoc (paint-grid family parsed cols justify)
                    :format "vis-tui-grid/1" :id name :cols cols :theme theme :palette colors
                    :source {:input source :renderer (case family
                                                       "ansi" "com.blockether.vis.tui.ansi/paint-line!"
                                                       "table" "com.blockether.vis.tui.table/draw-line!"
                                                       "com.blockether.vis.tui.markdown-layout/ast->entries")})))))
      (finally (t/apply-theme! previous)))))


(defn benchmark!
  "Time input parse and row layout without disk I/O or terminal drawing."
  [out-dir warmups iterations]
  (let [cases (sources (io/file out-dir))
        run (fn []
              (reduce +
                (for [{:keys [family input justify]} cases cols widths
                      :let [parsed (parse-input family input)]]
                  (count (case family
                           "markdown" (markdown-rows parsed cols justify)
                           "ansi" (mapv #(p/ansi-truncate-cols % cols) (str/split-lines parsed))
                           "table" (table-rows parsed cols))))))]
    (dotimes [_ warmups] (run))
    (let [start (System/nanoTime)
          rows (reduce (fn [acc _] (+ (long acc) (long (run)))) 0 (range iterations))]
      {:iterations iterations :layouts (* iterations (count cases) (count widths))
       :rows rows :elapsed-ms (/ (- (System/nanoTime) start) 1e6)})))
