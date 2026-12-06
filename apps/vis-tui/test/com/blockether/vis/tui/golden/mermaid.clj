(ns com.blockether.vis.tui.golden.mermaid
  "Export reference Mermaid diagrams as terminal cell grids."
  (:require [charred.api :as json]
            [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [com.blockether.vis.tui.ansi :as ansi]
            [com.blockether.vis.tui.mermaid :as mermaid]
            [com.blockether.vis.tui.mermaid.canvas :as canvas]
            [com.blockether.vis.tui.primitives :as p]
            [com.blockether.vis.tui.shared-theme :as shared-theme]
            [com.blockether.vis.tui.theme :as theme])
  (:import [com.googlecode.lanterna SGR TerminalSize TextCharacter TextColor]
           [com.googlecode.lanterna.graphics BasicTextImage]
           [java.io PushbackReader]
           [java.util Locale Locale$Category]))

(def ^:private widths [40 80 120])

(def ^:private fence-pattern
  #"(?im)^ {0,3}(`{3,}|~{3,})[ \t]*mermaid(?:[ \t]+[^\r\n]*)?\r?\n([\s\S]*?)^ {0,3}\1[ \t]*\r?$")

(defn- fences [text] (map #(nth % 2) (re-seq fence-pattern text)))

(defn- literal-text [form]
  (cond (string? form) form
        (and (seq? form) (= 'str (first form)))
        (let [parts (map literal-text (rest form))]
          (when (every? some? parts) (apply str parts)))))

(defn- test-sources []
  (let [forms (with-open [r (PushbackReader. (io/reader (io/resource
                                                        "com/blockether/vis/tui/mermaid_test.clj")))]
                (loop [out []]
                  (let [form (read {:eof ::end} r)]
                    (if (= ::end form) out (recur (conj out form))))))
        direct (for [form (tree-seq coll? seq forms)
                     :when (seq? form)
                     :let [head (first form)]
                     :when (#{'rows 'picture 'tones 'mermaid/draw} head)
                     :let [source (literal-text (second form))]
                     :when (some? source)]
                 source)
        bound-sources (for [form (tree-seq coll? seq forms)
                            :when (and (seq? form) (= 'let (first form)))
                            [sym value] (partition 2 (second form))
                            :when (= 'source sym)
                            :let [text (literal-text value)]
                            :when text]
                        text)
        definitions (for [form forms
                          :when (and (seq? form) (= 'def (first form)))
                          :let [source (literal-text (last form))]
                          :when source]
                      source)
        embedded (for [path ["markdown_layout_test.clj" "chat_test.clj"]
                       token (re-seq #"\"(?:[^\"\\]|\\[\s\S])*\""
                                     (slurp (io/resource (str "com/blockether/vis/tui/" path))))
                       :let [text (try (edn/read-string token) (catch RuntimeException _ nil))]
                       :when (string? text)
                       source (if (re-find #"(?i)^flowchart[^\r\n]*\r?\n" text) [text] (fences text))]
                   source)]
    (map-indexed (fn [i source] [(str "test-" i) source]) (concat direct bound-sources definitions embedded))))

(defn- docs-sources []
  (for [root ["../../resources/vis-docs" "../vis-docs"]
        file (sort (file-seq (io/file root)))
        :when (and (.isFile ^java.io.File file)
                   (re-find #"(?i)\.(?:md|mdx)$" (.getName ^java.io.File file))
                   (not-any? #{"node_modules" ".git" "dist"} (str/split (str file) #"/")))
        [i source] (map-indexed vector (fences (slurp file)))]
    [(str "docs-" (str/replace (str file) #"[^A-Za-z0-9]+" "-") "-" i) source]))

(defn- cases []
  (distinct
    (concat [["edge-cjk" "flowchart LR\nA[東京] --> B[火山]\n"]
             ["edge-graphemes" "mindmap\n  Café é\n    日本語 🌋\n    👩‍💻 test\n"]
             ["edge-long" (str "flowchart LR\nA[" (apply str (repeat 180 "界")) "] --> B[long]\n")]
             ["edge-cycle" "flowchart LR\nA --> B --> C --> A\n"]
             ["edge-empty" ""]
             ["edge-invalid" "flowchart TD\nA[One] -->\n"]
             ["edge-unknown" "made-up\nA --> B\n"]]
            (test-sources)
            (docs-sources)
            (for [{:keys [page at source]}
                  (edn/read-string (slurp (io/resource "resources/fixtures/mermaid_examples.edn")))]
              [(str "official-" (str/replace page #"\.md$" "") "-" at) source]))))

(defn- hex [^TextColor color]
  (format "#%02x%02x%02x" (.getRed color) (.getGreen color) (.getBlue color)))

(def ^:private theme-roles
  {:none :code-block-fg :chrome :code-syntax-comment-fg :red :code-error-fg
   :orange :code-syntax-string-fg :yellow :warning-fg :green :code-success-fg
   :cyan :code-syntax-keyword-fg :blue :code-syntax-number-fg
   :purple :code-syntax-special-fg :text :text-fg})

(defn- palette []
  (let [image (BasicTextImage. (TerminalSize. 1 1))
        graphics (.newTextGraphics image)]
    (into (sorted-map :code-block-bg (hex theme/code-block-bg))
          (for [[role code] canvas/tones]
            (do (ansi/paint-line! graphics 0 0 (canvas/paint code "x")
                                  theme/code-block-fg theme/code-block-bg)
                [(theme-roles role) (hex (.getForegroundColor (.getCharacterAt image 0 0)))])))))

(def ^:private modifiers
  {SGR/BOLD :bold SGR/ITALIC :italic SGR/UNDERLINE :underline SGR/REVERSE :reverse
   SGR/BLINK :blink SGR/CROSSED_OUT :strike})

(defn- cell-style [^TextCharacter cell colors]
  (let [fg (.getForegroundColor cell)
        bg (.getBackgroundColor cell)
        flags (into {} (keep #(when-let [key (get modifiers %)] [key true])) (.getModifiers cell))]
    (assoc flags :fg (or (get colors fg) (hex fg)) :bg (or (get colors bg) (hex bg)))))

(defn- grid [rows width]
  (let [base (TextCharacter. \space theme/code-block-fg theme/code-block-bg (make-array SGR 0))
        image (BasicTextImage. (TerminalSize. (int width) 1) base)
        graphics (.newTextGraphics image)
        colors (into {} (map (fn [color] [color (hex color)]))
                     [theme/code-block-bg theme/code-block-fg theme/text-fg theme/code-error-fg
                      theme/code-success-fg theme/code-syntax-comment-fg theme/code-syntax-number-fg
                      theme/code-syntax-special-fg theme/code-syntax-string-fg
                      theme/code-syntax-keyword-fg theme/warning-fg])
        styles (volatile! [])
        indices (volatile! {})
        style-index (fn [style]
                      (if-some [i (get @indices style)] i
                        (let [i (count @styles)]
                          (vswap! indices assoc style i)
                          (vswap! styles conj style)
                          i)))
        lines (mapv (fn [row]
                      (.setAll image base)
                      (ansi/paint-line! graphics 0 0 row theme/code-block-fg theme/code-block-bg)
                      (loop [col 0 out []]
                        (if (>= col width) out
                          (let [cell (.getCharacterAt image (int col) 0)
                                text (.getCharacterString cell)
                                step (if (and (.isDoubleWidth cell) (< (inc col) width)) 2 1)
                                text (if (and (= step 1) (.isDoubleWidth cell)) " " text)
                                i (style-index (cell-style cell colors))]
                            (recur (+ col step)
                                   (if (= i (second (peek out)))
                                     (conj (pop out) [(str (first (peek out)) text) i])
                                     (conj out [text i])))))))
                    rows)]
    {:rows (count rows) :styles @styles :lines lines}))

(defn- save! [file text]
  (io/make-parents file)
  (spit file text))

(defn- export-cases!
  [out-dir cases widths themes]
  (let [_ (doseq [[id source] cases] (save! (io/file out-dir "inputs" (str id ".mmd")) source))
        _ (mermaid/draw "flowchart LR\nA --> B" 40)
        start (System/nanoTime)
        format-locale (Locale/getDefault Locale$Category/FORMAT)
        drawings (try
                   (Locale/setDefault Locale$Category/FORMAT Locale/ROOT)
                   (vec (for [[id source] cases, cols widths]
                          [id cols (mermaid/draw source cols)]))
                   (finally (Locale/setDefault Locale$Category/FORMAT format-locale)))
        elapsed (/ (- (System/nanoTime) start) 1e6)
        original @theme/active-theme-id]
    (try
      (doseq [theme-id themes]
        (theme/apply-theme! theme-id)
        (let [colors (palette)]
          (doseq [[input cols {:keys [rows reason]}] drawings]
            (let [id (str input "-" cols "-" theme-id)
                  value (cond-> (merge {:format "vis-tui-grid/1" :id id :cols cols :theme theme-id
                                        :source {:renderer "com.blockether.vis.tui.mermaid/draw"
                                                 :input (str "golden/mermaid/inputs/" input ".mmd")}
                                        :palette colors}
                                       (grid rows cols))
                          reason (assoc :reason reason))]
              (save! (io/file out-dir (str id ".json")) (json/write-json-str value))))))
      (finally (theme/apply-theme! original)))
    (let [width-corpus ["" "ASCII" "café" "é" "́" "東京" "🌋" "👩‍💻" "🇵🇱" "❤" "❤️" "┌─┐" "●◉▶▼" "a\tb"]]
      (save! (io/file out-dir "inputs" "width.json")
             (json/write-json-str (mapv #(vector % (p/display-width %)) width-corpus))))
    (println (format "Clojure: %d diagrams x %d widths in %d ms (draw only)"
                     (count cases) (count widths) (Math/round elapsed)))
    (* (count drawings) (count themes))))

(defn export!
  "Write the full corpus and its inputs. Return the number of grids."
  [out-dir]
  (export-cases! out-dir (vec (cases)) widths (sort (keys shared-theme/built-in-themes))))

(defn export-smoke!
  "Write the checked-in smoke grids and their inputs."
  [out-dir]
  (let [ids (str/split-lines (slurp (io/file out-dir "smoke.txt")))
        by-id (into {} (cases))
        smoke (mapv (fn [id]
                      (assert (contains? by-id id) (str "Unknown Mermaid smoke case: " id))
                      [id (get by-id id)])
                    ids)]
    (export-cases! out-dir smoke [40 80 120] ["vis-dark" "vis-light"])))
