(ns com.blockether.vis.tui.golden.grid
  "Capture the raw terminal colors and cells of a production paint."
  (:require [charred.api :as json]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [com.blockether.vis.tui.capture :as cap])
  (:import [com.googlecode.lanterna SGR TerminalSize TextCharacter TextColor TextColor$ANSI
            TextColor$Indexed TextColor$RGB]
           [com.googlecode.lanterna.graphics TextGraphics]
           [com.googlecode.lanterna.screen Screen TerminalScreen]
           [com.googlecode.lanterna.terminal.virtual DefaultVirtualTerminal VirtualTerminalListener]
           [java.nio.charset StandardCharsets]))

(defn color
  "Return the wire color without resolving terminal defaults or ANSI indices."
  [^TextColor c]
  (cond (instance? TextColor$RGB c) (format "#%02x%02x%02x" (.getRed c) (.getGreen c) (.getBlue c))
        (= TextColor$ANSI/DEFAULT c) "default"
        (instance? TextColor$ANSI c) (let [n (.ordinal ^TextColor$ANSI c)]
                                       (str "ansi:" (if (< n 8) n (dec n))))
        ;; Indexed has no public index getter. Its SGR sequence carries the index.
        (instance? TextColor$Indexed c) (let [seq (String. (.getForegroundSGRSequence c)
                                                           StandardCharsets/US_ASCII)]
                                          (if-let [[_ n] (re-matches #"38;5;(\d+)" seq)]
                                            (str "ansi:" n)
                                            (throw (ex-info "Invalid indexed color" {:sgr seq}))))
        :else (throw (ex-info "Unknown terminal color" {:color c}))))

(def ^:private sgr-flags
  {"BOLD" :bold
   "ITALIC" :italic
   "UNDERLINE" :underline
   "REVERSE" :reverse
   "DIM" :dim
   "CROSSED_OUT" :strike
   "BLINK" :blink})

(defn- style
  [^TextCharacter c]
  (into (sorted-map :fg (color (.getForegroundColor c)) :bg (color (.getBackgroundColor c)))
        (keep (fn [^Enum modifier]
                (when-let [flag (sgr-flags (.name modifier))]
                  [flag true])))
        (.getModifiers c)))

(defn- raw-grid
  [^TerminalSize size at {:keys [id theme source palette]}]
  (let [cols
        (.getColumns size)

        rows
        (.getRows size)

        styles
        (volatile! [])

        indices
        (volatile! {})

        style-index
        (fn [style]
          (if-some [i (get @indices style)]
            i
            (let [i (count @styles)]
              (vswap! indices assoc style i)
              (vswap! styles conj style)
              i)))

        lines
        (mapv (fn [y]
                (loop [x
                       0

                       runs
                       []

                       last-index
                       nil]

                  (if (>= x cols)
                    runs
                    (let [^TextCharacter c
                          (at x y)

                          wide?
                          (.isDoubleWidth c)

                          i
                          (style-index (style c))

                          ;; A wide glyph clipped at the right edge cannot show.
                          text
                          (if (and wide? (= (inc x) cols)) " " (.getCharacterString c))

                          runs
                          (if (= i last-index)
                            (update-in runs [(dec (count runs)) 0] str text)
                            (conj runs [text i]))]

                      (recur (+ x (if wide? 2 1)) runs i)))))
              (range rows))]

    (cond-> (array-map :format "vis-tui-grid/1"
                       :id id
                       :cols cols
                       :rows rows
                       :theme theme
                       :source source
                       :styles @styles
                       :lines lines)
      (some? palette)
      (assoc :palette palette))))

(defn screen->grid
  "Read the screen back buffer, including changes without a refresh."
  [^Screen screen opts]
  (raw-grid (.getTerminalSize screen) #(.getBackCharacter screen (int %1) (int %2)) opts))

(defn terminal->grid
  "Read the last screen refresh from a virtual terminal."
  [^DefaultVirtualTerminal terminal opts]
  (raw-grid (.getTerminalSize terminal) #(.getCharacter terminal (int %1) (int %2)) opts))

(defn capture!
  "Run a test paint and collect raw grids at each refresh."
  [{:keys [cols rows keys paint!] :or {cols 120 rows 40}} opts]
  (let [terminal
        (DefaultVirtualTerminal. (TerminalSize. (int cols) (int rows)))

        screen
        (doto (TerminalScreen. terminal) (.startScreen))

        frames
        (atom [])]

    (.addVirtualTerminalListener terminal
                                 (reify
                                   VirtualTerminalListener
                                     (onFlush [_]
                                       (swap! frames conj (terminal->grid terminal opts)))
                                     (onBell [_])
                                     (onClose [_])
                                     (onResized [_ _ _])))
    (try (doseq [k keys]
           (.addInput terminal (cap/key-stroke k)))
         (let [ret (paint! {:terminal terminal :screen screen :g (.newTextGraphics screen)})]
           {:ret ret :frames (if (seq @frames) @frames [(screen->grid screen opts)])})
         (finally (.close terminal)))))

(defn- json-str [x] (json/write-json-str x :escape-slash false))

(defn write-grid!
  "Write one JSON line per screen row, with stable field and style order."
  [file grid]
  (let [file
        (io/file file)

        fields
        (keep (fn [k]
                (when (contains? grid k)
                  (str "  " (json-str (name k)) ": " (json-str (get grid k)))))
              [:format :id :cols :rows :theme :source :palette :styles])]

    (io/make-parents file)
    (spit file
          (str "{\n"
               (str/join ",\n" fields)
               ",\n  \"lines\": [\n"
               (str/join ",\n" (map #(str "    " (json-str %)) (:lines grid)))
               "\n  ]\n}\n"))
    file))

(def ^:private sample
  {:text "a中 é ┌ 🚀 🇵🇱 ☀️ A"
   :cols 24
   :rows 2
   :style {:fg "#a1240f"
           :bg "ansi:105"
           :bold true
           :italic true
           :underline true
           :reverse true
           :strike true
           :blink true}})

(defn export!
  "Export the raw cell test for terminal width, colors and modifiers."
  [out-dir]
  (let [renderer
        "com.googlecode.lanterna.graphics.TextGraphics/putString"

        input
        (io/file out-dir "inputs" "terminal-cells.json")

        opts
        {:id "grid/terminal-cells"
         :theme "blockether-dark"
         :source (array-map :renderer renderer :input "golden/grid/inputs/terminal-cells.json")}

        back
        (atom nil)

        grids
        (capture! {:cols (:cols sample)
                   :rows (:rows sample)
                   :paint! (fn [{:keys [^TextGraphics g ^TerminalScreen screen]}]
                             (doto g
                               (.setForegroundColor (TextColor$RGB. 161 36 15))
                               (.setBackgroundColor (TextColor$Indexed. 105))
                               (.enableModifiers (into-array SGR
                                                             [SGR/BOLD SGR/ITALIC SGR/UNDERLINE
                                                              SGR/REVERSE SGR/CROSSED_OUT
                                                              SGR/BLINK]))
                               (.putString 0 0 ^String (:text sample))
                               (.clearModifiers)
                               (.setForegroundColor TextColor$ANSI/WHITE_BRIGHT)
                               (.setBackgroundColor TextColor$ANSI/DEFAULT)
                               (.putString 0 1 "z"))
                             (reset! back (screen->grid screen opts))
                             (.refresh screen))}
                  opts)

        terminal
        (last (:frames grids))]

    (when-not (= @back terminal)
      (throw (ex-info "The screen and terminal cells differ" {:screen @back :terminal terminal})))
    (io/make-parents input)
    (spit input (str (json-str sample) "\n"))
    (write-grid! (io/file out-dir "terminal-cells.json") terminal)
    1))
