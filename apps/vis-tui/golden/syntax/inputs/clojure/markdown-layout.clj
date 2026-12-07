   set (`clojure`, `diff`, `python`, … unset) keeps verbatim layout
   so source / patch alignment survives."
  #{"text" "plain" "output" "log"})

(def ^:private ^com.blockether.vis.render.BoundedCache folded-code-cache
  "Bounded access-order cache for the ANSI-fold stage. Layout used to split and
   rescan every ANSI row on each projection; keeping the width-dependent string
   segments avoids that O(lines) pass."
  (BoundedCache. 128))

(defn- compute-folded-code-lines
  [^String content ^long budget]
  (->> (str/split-lines content)
       (mapcat #(p/ansi-fold-cols % budget))
       vec))

(defn- folded-code-lines
  "Rows of `content` char-folded to `budget`, re-opening the SGR active at each cut
   so color a producer already wrote survives the fold."
  [^String content ^long budget]
  (let [key [content budget]]
    (or (.get ^BoundedCache folded-code-cache key)
        (.put ^BoundedCache folded-code-cache key (compute-folded-code-lines content budget)))))

(defn- highlight-source
  "`content` colored for the fence language `lang` (`:python` or `:clojure`)."
  ^String [lang ^String content]
  (case lang
    :python
    (PythonHighlighter/highlight content)

    :clojure
    (ClojureHighlighter/highlight content)))

(defn- highlighted-code-lines
  "Rows of `content` colored for `lang` (see `highlight-source`), then folded and
   cached like `folded-code-lines`."
  [lang ^String content ^long budget]
  (let [key [content budget lang]]
    (or (.get ^BoundedCache folded-code-cache key)
        (.put ^BoundedCache folded-code-cache
              key
              (compute-folded-code-lines (highlight-source lang content) budget)))))

(def ^:private highlighted-langs
  "Fence `:lang` values, lower-cased, that get color from a highlighter."
  {"python" :python
   "py" :python
   "python3" :python
   "clojure" :clojure
   "clj" :clojure
   "cljs" :clojure
   "cljc" :clojure
   "edn" :clojure})

(defn color-source
  "Apply syntax colors to source in a supported fence language. Preserve each line."
  ^String [^String text language]
  (if-let [lang (highlighted-langs (some-> language name str/lower-case))]
    (highlight-source lang text)
    text))
