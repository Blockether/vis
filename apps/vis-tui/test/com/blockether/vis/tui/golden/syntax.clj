(ns com.blockether.vis.tui.golden.syntax
  "Export the reference syntax runs and the colors that the ANSI painter uses."
  (:require [charred.api :as json]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [com.blockether.vis.tui.ansi :as ansi]
            [com.blockether.vis.tui.markdown-layout :as md]
            [com.blockether.vis.tui.theme :as t])
  (:import (com.blockether.vis.clojure ClojureHighlighter)
           (com.blockether.vis.python PythonHighlighter)
           (com.googlecode.lanterna TextColor)
           (java.io File)
           (java.lang.reflect Constructor Field Method)
           (java.util.regex Matcher)))

(def ^:private role-vars
  {"code-block-fg" #'t/code-block-fg
   "code-block-bg" #'t/code-block-bg
   "code-syntax-string-fg" #'t/code-syntax-string-fg
   "code-success-fg" #'t/code-success-fg
   "warning-fg" #'t/warning-fg
   "code-syntax-number-fg" #'t/code-syntax-number-fg
   "code-syntax-special-fg" #'t/code-syntax-special-fg
   "code-syntax-keyword-fg" #'t/code-syntax-keyword-fg
   "text-fg" #'t/text-fg
   "code-syntax-comment-fg" #'t/code-syntax-comment-fg
   "code-error-fg" #'t/code-error-fg
   "result-highlight-fg" #'t/result-highlight-fg})

(defn- hex-color [^TextColor c] (format "#%02x%02x%02x" (.getRed c) (.getGreen c) (.getBlue c)))

(defn- palette
  []
  (into (sorted-map)
        (map (fn [[role v]]
               [role (hex-color @v)]))
        role-vars))

(def ^:private sgr-pattern #"\u001b\[([^m]*)m")

(defn- sgr-roles
  []
  ;; Ask the painter which theme role it uses, even for roles with equal RGB.
  (with-redefs-fn (into {}
                        (map (fn [[role v]]
                               [v role]))
                        role-vars)
    (fn []
      (into (sorted-map)
            (keep (fn [code]
                    (when-let [role (#'ansi/code->fg code nil "code-block-fg")]
                      [(str code) role])))
            (range 108)))))

(def ^:private paint-chunk #"\u001b\[([^\r\n]*?)m|[\r\n]+|[^\r\n\u001b]+|\u001b")

(defn- runs
  "Resolve painter colors in UTF-16 offsets after SGR removal.
   The runs have no width or wrapping policy. CR and LF reset the painter."
  [colored]
  (let [base
        t/code-block-fg

        bg
        (hex-color t/code-block-bg)]

    (:paint (reduce (fn [{:keys [fg at paint] :as state} [text codes]]
                      (cond (some? codes)
                            (assoc state :fg (#'ansi/codes->fg (#'ansi/parse-codes codes) fg base))
                            (re-matches #"[\r\n]+" text) (assoc state
                                                           :fg base
                                                           :at (+ at (count text)))
                            :else (let [end (+ at (count text))]
                                    (assoc state
                                      :at end
                                      :paint (conj paint [at end (hex-color fg) bg])))))
                    {:fg base :at 0 :paint []}
                    (re-seq paint-chunk colored)))))

(defn- sgr-spans
  [^String colored]
  (let [^Matcher sgr (re-matcher sgr-pattern colored)]
    (loop [pos 0
           offset 0
           code 0
           spans []]

      (let [more? (.find sgr)
            end (if more? (.start sgr) (.length colored))
            to (+ offset (- end pos))
            spans* (cond-> spans
                     (and (pos? (long code)) (< offset to))
                     (conj [offset to code]))]

        (if more? (recur (.end sgr) to (or (parse-long (.group sgr 1)) 0) spans*) spans*)))))

(def ^:private python-inspector
  (delay
    (let [class
          PythonHighlighter

          ctor
          (doto (.getDeclaredConstructor class (into-array Class [String])) (.setAccessible true))

          method
          (fn [n types]
            (doto (.getDeclaredMethod class n (into-array Class types)) (.setAccessible true)))

          field
          (fn [n]
            (doto (.getDeclaredField class n) (.setAccessible true)))]

      {:ctor ctor
       :code (method "code" [Integer/TYPE Boolean/TYPE Boolean/TYPE])
       :classify (method "classify" [])
       :count (field "count")
       :start (field "start")
       :end (field "end")
       :kind (field "kind")})))

(defn- python-tokens
  [^String source]
  (if (str/includes? source "\u001b")
    []
    (let [{:keys [^Constructor ctor ^Method code ^Method classify ^Field count ^Field start
                  ^Field end ^Field kind]}
          @python-inspector

          lexer
          (.newInstance ctor (object-array [source]))

          _
          (.invoke code lexer (object-array [(int 0) false false]))

          ^ints colors
          (.invoke classify lexer (object-array 0))

          ^ints starts
          (.get start lexer)

          ^ints ends
          (.get end lexer)

          ^ints kinds
          (.get kind lexer)]

      (mapv (fn [i]
              [(aget starts i) (aget ends i) (aget kinds i) (aget colors i)])
            (range (.getInt count lexer))))))

(defn- cases
  [root]
  (let [inputs (io/file root "inputs")]
    (->> (file-seq inputs)
         (filter #(.isFile ^File %))
         (sort-by #(.getPath ^File %))
         (mapv (fn [^File file]
                 (let [lang (.getName (.getParentFile file))
                       name (.getName file)
                       id (str/replace name #"\.[^.]+$" "")]

                   [lang id (str "inputs/" lang "/" name) (slurp file :encoding "UTF-8")]))))))

(defn export!
  "Write the syntax goldens. Return the number of cases."
  [out-dir]
  (let [cases
        (cases out-dir)

        theme
        @t/active-theme-id]

    (assert (seq cases) "No syntax inputs")
    (try (t/apply-theme! "tokyonight-night")
         (let [palette
               (palette)

               roles
               (sgr-roles)]

           (doseq [[lang id path source] cases]
             (let [colored (md/color-source source lang)
                   utf8? (= colored (String. (.getBytes ^String colored "UTF-8") "UTF-8"))
                   data (cond-> (sorted-map
                                  :format "vis-tui-syntax/1"
                                  :id (str lang "/" id)
                                  :source path
                                  :language lang
                                  :theme @t/active-theme-id
                                  :palette palette
                                  :sgr_roles roles
                                  :utf16 (.length ^String source)
                                  :spans (if (str/includes? source "\u001b") [] (sgr-spans colored))
                                  :paint (runs colored))
                          (= lang "python")
                          (assoc :tokens (python-tokens source))

                          ;; Unpaired surrogates in the Java output cannot be JSON strings.
                          (not utf8?)
                          (assoc :ansi_utf16 (mapv int (.toCharArray ^String colored)))

                          utf8?
                          (assoc :ansi colored))
                   file (io/file out-dir lang (str id ".json"))]

               (io/make-parents file)
               (spit file
                     (str (json/write-json-str data :escape-slash false) "\n")
                     :encoding
                     "UTF-8"))))
         (finally (t/apply-theme! theme)))
    (count cases)))

(defn benchmark!
  "Time Java ANSI generation on the same corpus as the Rust test."
  [root rounds]
  (let [inputs
        (mapv (fn [[lang _ _ source]]
                [(case lang
                   "python"
                   #(PythonHighlighter/highlight ^String %)

                   "clojure"
                   #(ClojureHighlighter/highlight ^String %)

                   identity) source])
              (cases root))

        run
        (fn [n]
          (loop [left
                 (long n)

                 chars
                 0]

            (if (zero? left)
              chars
              (recur (dec left)
                     (reduce (fn [sum [f source]]
                               (+ (long sum) (.length ^String (f source))))
                             chars
                             inputs)))))

        _
        (run rounds)

        start
        (System/nanoTime)

        chars
        (run rounds)

        ms
        (/ (- (System/nanoTime) start) 1e6)]

    (println (format "Java: %.3f ms, %d cases x %d runs, %d output UTF-16 units"
                     ms
                     (count inputs)
                     rounds
                     chars))))

(defn- unicode-flags
  [c]
  (let [cp (int c)]
    (bit-or (if (Character/isUnicodeIdentifierStart cp) 1 0)
            (if (Character/isUnicodeIdentifierPart cp) 2 0)
            (if (Character/isLetter cp) 4 0)
            (if (Character/isDigit cp) 8 0)
            (if (Character/isUpperCase cp) 16 0)
            (if (Character/isLowerCase cp) 32 0)
            (if (Character/isWhitespace cp) 64 0)
            (if (not (neg? (Character/digit cp 16))) 128 0))))

(defn export-unicode!
  "Write the Unicode range table. Run with the pinned GraalVM CE JDK."
  [path]
  (with-open [out (io/writer path)]
    (.write out "// Generated by golden.syntax/export-unicode! on GraalVM CE JDK 25.\n")
    (.write out "#[rustfmt::skip]\npub(super) static RANGES: &[(u32, u32, u8)] = &[\n")
    (loop [start 128
           c 129
           flags (unicode-flags 128)]

      (if (= c 0x110000)
        (when (pos? (long flags))
          (.write out (format "    (0x%x, 0x%x, %d),\n" start (dec c) flags)))
        (let [next (unicode-flags c)]
          (if (= flags next)
            (recur start (inc c) flags)
            (do (when (pos? (long flags))
                  (.write out (format "    (0x%x, 0x%x, %d),\n" start (dec c) flags)))
                (recur c (inc c) next))))))
    (.write out "];\n")))
