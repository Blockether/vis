(ns com.blockether.vis.tui.golden.text
  "Export terminal text layout with the reference painters."
  (:require [charred.api :as json]
            [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [com.blockether.vis.tui.ansi :as ansi]
            [com.blockether.vis.tui.markdown-layout :as md]
            [com.blockether.vis.tui.markers :as m]
            [com.blockether.vis.tui.presentation :as ir]
            [com.blockether.vis.tui.primitives :as p]
            [com.blockether.vis.tui.render :as render]
            [com.blockether.vis.tui.shared-theme :as shared]
            [com.blockether.vis.tui.table :as table]
            [com.blockether.vis.tui.theme :as t])
  (:import [com.googlecode.lanterna SGR TerminalSize TerminalTextUtils TextCharacter TextColor]
           [com.googlecode.lanterna.graphics BasicTextImage]
           [java.util Base64]
           [java.util.zip Inflater InflaterInputStream]))

(def ^:private widths [30 60 100])

(def ^:private width-inputs
  ["" "ASCII" "a\tb" "a\r\nb" "\r\n中" "\u007f" "\u0085" "\u001b[0m"
   "中" "中文" "ｱｲ" "アイ" "ＡＢ" "𰻞" "𠮷" "한국어" "한" "á" "\u0301" " \u0301"
   "É" "é" "a̐éö̲" "น้ํา" "क" "कि" "क्त" "क्र" "ব্র" "ខ្មែរ"
   "─│┼╴╵▍▸…·" "·✓○●️" "א״ב" "لا" "🏳️‍🌈" "👩🏽‍💻" "👨‍👩‍👧‍👦" "👋🏿"
   "👩🏻‍❤️‍💋‍👨🏽" "🧑‍🚀" "🫨" "🦾" "🚄🚅" "✈" "✈︎" "✈️" "x️" "⌚︎"
   "🇵🇱🇺🇸" "🇵" "1⃣" "1️⃣" "©️" "☀" "☀️" "🛜" "\u200b" "\u200d" "\u2060" "\u00ad"
   "\ue110a\ue111" "\ue116👩‍💻\ue117" "\ue11b" "\t\u0301x" "\u001b\u0301x" "a\u0000😀"])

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

(defn- markdown-rows [ast cols]
  (md/ast->entries ast cols {:mode :answer :justify? false}))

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

(defn- paint-grid [family input cols]
  (let [rows (case family
               "markdown" (markdown-rows input cols)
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
     (from-file "table" "fixed" "table.json")]))

(defn- parse-input [family input]
  (case family
    "markdown" (ir/markdown->ast input)
    "table" (update (json/read-json input :key-fn keyword) :columns
                    #(mapv (fn [col] (update col :align keyword)) %))
    input))

(defn export!
  "Write the grids and the width corpus. Return the number of grids."
  [out-dir]
  (let [dir (io/file out-dir)
        previous @t/active-theme-id
        cases (sources dir)]
    (export-width! dir)
    (spit (io/file dir "cases.json") (json/write-json-str cases))
    (try
      (count
        (for [theme (sort (keys shared/built-in-themes))
              :let [_ (t/apply-theme! theme) colors (palette)]
              {:keys [family id source input]} cases
              :let [parsed (parse-input family input)]
              cols widths
              :let [name (str family "-" id "-" cols "-" theme)]]
          (spit (io/file dir (str name ".json"))
                (json/write-json-str
                  (assoc (paint-grid family parsed cols)
                    :format "vis-tui-grid/1" :id name :cols cols :theme theme :palette colors
                    :source {:input source :renderer (case family
                                                       "ansi" "com.blockether.vis.tui.ansi/paint-line!"
                                                       "table" "com.blockether.vis.tui.table/draw-line!"
                                                       "com.blockether.vis.tui.markdown-layout/ast->entries")})))))
      (finally (t/apply-theme! previous)))))
