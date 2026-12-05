(ns com.blockether.vis.tui.markdown-layout
  "TUI layout walker over a transient parsed Markdown tree (`com.blockether.vis.tui.presentation/->ast`).

   Pure data: IR -> vector of lines. Each line is a vector of styled
   runs. The screen layer turns runs into ANSI / Lanterna cells.

   Why a dedicated walker (and not `ir/render :plain`):
   - We need styling metadata per character run (bold / italic / inline
     code background / link target) so the TUI can paint colours and
     attach click + selection regions.
   - We need word-wrap at an arbitrary terminal width with hanging
     indent inside lists and quotes.
   - We need stable per-node identifiers so selection / hover / click
     can map a glyph back to its IR node.

   Canonical-IR invariants we rely on (see internal.channel.render docstring):
   - text only inside `:span` / raw bodies of `:code` / `:c` / `:kbd`;
   - no '\\n' inside `:span`;
   - hard breaks are explicit `[:br {}]`;
   - attrs map present on every vector node.

   Run shape:
     {:text   String          ; never empty, never contains '\\n'
      :style  #{:bold :italic :code :dim :link :heading :marker :quote}
      :href   String?         ; present iff :link in style
      :node   any?}           ; opaque node identity for click/select

   Public API:
     (ast->lines ir width)             ; total walker
     (ast->lines ir width opts)
   Opts:
     :heading-prefix? bool   ; unused: H1/H2 get an underline rule and
                             ; H3-H6 a gutter mark (see `heading->lines`)
     :code-fence?     bool   ; render ``` lines around code blocks (default false)
     :max-lines       int    ; hard cap (default unlimited)"
  (:require [clojure.string :as str]
            [com.blockether.vis.tui.mermaid :as mermaid]
            [com.blockether.vis.tui.markers :as m]
            [com.blockether.vis.tui.primitives :as p]
            [com.blockether.vis.tui.presentation :as ir])
  (:import [com.blockether.vis.clojure ClojureHighlighter]
           [com.blockether.vis.python PythonHighlighter]
           [com.blockether.vis.render BoundedCache]
           [com.googlecode.lanterna.terminal.image TerminalImage]
           [com.googlecode.lanterna ParagraphLayout ParagraphLayout$Prepared ParagraphLayout$Line
            ParagraphLayout$Options UnicodeWidth]))

;; Helpers

(defn- node-tag [n] (when (vector? n) (first n)))

(defn- node-attrs [n] (if (and (vector? n) (map? (nth n 1 nil))) (nth n 1) {}))

(defn- node-children [n] (if (and (vector? n) (map? (nth n 1 nil))) (drop 2 n) (rest n)))

(defn- raw-body [n] (or (some #(when (string? %) %) (node-children n)) ""))

(defn- empty-line [] {:runs []})

(defn- run-width ^long [{:keys [text]}] (p/display-width (or text "")))

(defn- line-width ^long [line] (reduce + 0 (map run-width (:runs line))))

(defn- line-blank?
  [line]
  (every? (fn [{:keys [text]}]
            (str/blank? (or text "")))
          (:runs line)))

;; Inline → flat run sequence

;; Mutual recursion: `inline->runs` dispatches per-node, then for
;; nested inline tags (`:strong`/`:em`/`:a` etc.) calls back into
;; `inlines->runs`, which itself maps over children invoking
;; `inline->runs`. Two-way cycle — can't be sorted away.
(declare inlines->runs)

(defn- inline->runs
  "Canonicalize-friendly inline tag dispatch. `style` is a set of
   keywords accumulated from ancestors. `href` propagates from `:a`."
  [node style href]
  (let [tag
        (node-tag node)

        attrs
        (node-attrs node)

        children
        (node-children node)]

    (case tag
      :span
      [{:text (raw-body node) :style style :href href :node node}]

      :br
      [{:break? true :node node}]

      :c
      [{:text (raw-body node) :style (conj style :code) :href href :node node}]

      :kbd
      [{:text (raw-body node) :style (conj style :code) :href href :node node}]

      :code
      [{:text (raw-body node) :style (conj style :code) :href href :node node}]

      :strong
      (inlines->runs children (conj style :bold) href)

      :em
      (inlines->runs children (conj style :italic) href)

      :mark
      (inlines->runs children (conj style :bold) href)

      :sup
      (inlines->runs children style href)

      :sub
      (inlines->runs children style href)

      :a
      (inlines->runs children (conj style :link) (or (:href attrs) href))

      :img
      [{:text (str (or (:alt attrs) (:src attrs) "image"))
        :style (conj style :dim)
        :href (:src attrs)
        :node node}]

      ;; unknown inline: pass through children
      (inlines->runs children style href))))

(defn- inlines->runs
  "Flatten a sequence of inline children into runs."
  [children style href]
  (vec (mapcat #(inline->runs % style href) children)))

;; Word-wrap

(defn- atomize-run
  "Split one run's text into atoms preserving whitespace/word
   alternation. Each atom inherits the run's style/href/node."
  [{:keys [text style href node break?] :as run}]
  (cond break? [run]
        (str/blank? text) (when (seq text) [run])
        :else
        ;; Manual scan replaces `(re-seq #"[^\s]+|[ \t]+" text)`.
        ;; The regex allocates a `Matcher` + lazy result seq per run;
        ;; for prose with thousands of words per streaming chunk this is
        ;; ~20k Matcher objects/chunk. A single linear scan emitting atom
        ;; maps directly into a transient gives identical output (the
        ;; regex alternation is just "non-whitespace OR space-or-tab")
        ;; with one allocation per atom, no regex machinery. Behaviour:
        ;; consecutive non-ws chars form a word atom; consecutive
        ;; \u0020 / \u0009 chars form a whitespace atom; \n/\r/etc. were
        ;; already excluded by the regex `[^\s]+` arm and we exclude them
        ;; here too (the walker hands them off via `:break?` runs).
        (let [^String s
              text

              n
              (.length s)]

          ;; `atoms` carried through recur per the transient contract:
          ;; `conj!` returns a possibly-different handle, so we MUST
          ;; rebind it (else `persistent!` may miss the appended values
          ;; in larger transients). Pre-Phase-7 cleanup left the return
          ;; values dropped; lint flagged it; this restructure threads
          ;; the handle correctly without changing semantics.
          (loop [i
                 (long 0)

                 atoms
                 (transient [])]

            (if (>= i n)
              (persistent! atoms)
              (let [c (.charAt s i)]
                (cond
                  ;; space or tab → whitespace atom
                  (or (= c \space) (= c \tab))
                  (let [start i
                        j (long (loop [j (long (inc i))]
                                  (if (and (< j n)
                                           (let [c2 (.charAt s j)]
                                             (or (= c2 \space) (= c2 \tab))))
                                    (recur (unchecked-inc j))
                                    j)))]

                    (recur j
                           (conj!
                             atoms
                             {:text (.substring s start j) :style style :href href :node node})))
                  ;; treat any other whitespace (newline, etc.) as word
                  ;; boundary but skip it (matches old regex which only
                  ;; matched [ \t]+ for the ws arm and skipped \n via
                  ;; `[^\s]+` not consuming it; behaviour: drop the char).
                  (Character/isWhitespace c) (recur (unchecked-inc i) atoms)
                  ;; non-whitespace word
                  :else (let [start i
                              j (long (loop [j (long (inc i))]
                                        (if (and (< j n)
                                                 (let [c2 (.charAt s j)]
                                                   (not (Character/isWhitespace c2))))
                                          (recur (unchecked-inc j))
                                          j)))]

                          (recur j
                                 (conj! atoms
                                        {:text (.substring s start j)
                                         :style style
                                         :href href
                                         :node node}))))))))))

(defn- wrap-prefixes
  [prefix-runs]
  (cond (map? prefix-runs) {:initial (vec (:initial prefix-runs)) :cont (vec (:cont prefix-runs))}
        (sequential? prefix-runs) {:initial (vec prefix-runs) :cont (vec prefix-runs)}
        :else {:initial [] :cont []}))

(defn- wrap-runs
  "Greedy word-wrap. Returns a vector of lines; each line is `{:runs [...]}`.
   Drops leading whitespace on continuation lines. `:break?` atoms force
   a line flush.

   `prefix-runs` may be a vector (used as initial AND continuation) or a
   map `{:initial [...] :cont [...]}` for hanging-indent contexts."
  [runs width prefix-runs]
  (let [width
        (max 1 (long width))

        atoms
        (vec (mapcat atomize-run runs))

        {init-runs :initial cont-runs :cont}
        (wrap-prefixes prefix-runs)

        cont-w
        (long (reduce + 0 (map run-width cont-runs)))

        init-w
        (long (reduce + 0 (map run-width init-runs)))

        out
        (volatile! [])

        line
        (volatile! init-runs)

        lw
        (volatile! init-w)

        prefix-w
        (volatile! init-w)

        ;; false until the first flush — i.e. while we are still on the
        ;; ORIGINAL line, not a wrapped continuation segment. Leading
        ;; whitespace is meaningful indentation on the first line (source
        ;; code, the `cat` hash gutter's blank-anchor pad) and must
        ;; survive; only continuation segments drop it on reflow.
        cont?
        (volatile! false)

        ;; `soft?` marks a line flushed because the next word would
        ;; overflow `width` — a true word-wrap continuation point. Such
        ;; lines are full-justifiable downstream. A line flushed by a
        ;; `:break?` atom (hard break / paragraph end) is NOT soft, nor
        ;; is the trailing final line below — those are the natural,
        ;; ragged-right ends of a paragraph and must never be stretched.
        flush!
        (fn [soft?]
          (vswap! out
                  conj
                  (cond-> {:runs @line}
                    soft?
                    (assoc :wrap? true)))
          (vreset! line cont-runs)
          (vreset! lw cont-w)
          (vreset! prefix-w cont-w)
          (vreset! cont? true))

        push!
        (fn [a]
          (vswap! line conj a)
          (vswap! lw #(+ (long %) (run-width a))))]

    (doseq [a atoms]
      (cond (:break? a) (flush! false)
            (str/blank? (:text a))
            ;; whitespace atom — on a continuation segment, drop it when at
            ;; the start (reflowed text shouldn't carry indentation). On the
            ;; FIRST line keep leading whitespace: it is the original line's
            ;; own indentation (source columns / cat blank-gutter pad), whose
            ;; loss left-shifts the line and breaks column alignment.
            ;; Otherwise add it (might overflow; trailing ws collapses in render).
            (when (or (not @cont?) (> (long @lw) (long @prefix-w))) (push! a))
            :else (let [aw (run-width a)]
                    (cond
                      ;; fits on current line
                      (<= (+ (long @lw) aw) (long width)) (push! a)
                      ;; current line still has only the prefix → force-fit
                      (= @lw @prefix-w) (do (push! a) (flush! true))
                      :else (do (flush! true) (push! a))))))
    (when (> (line-width {:runs @line}) (long @prefix-w)) (vswap! out conj {:runs @line}))
    @out))

(def ^:private prepared-prose-limit
  "Paragraphs that keep their measurements. One long turn has hundreds of step notes, and
   a smaller bound measures each one again on every projection."
  4096)

(defonce ^:private ^com.blockether.vis.render.BoundedCache prepared-prose-cache
  (BoundedCache. prepared-prose-limit))

(defn- prepared-prose
  "Cache bounded, immutable cell measurements across viewport widths, never styled runs.
   A miss measures outside the lock, so layout on two threads does not wait."
  ^ParagraphLayout$Prepared [^String text]
  (or (.get ^BoundedCache prepared-prose-cache text)
      (.put ^BoundedCache prepared-prose-cache text (ParagraphLayout/prepare text))))

(def ^:private terminal-prose-options
  "Cells do not stretch, so a loose line shows holes between its words. A short last word
   on its own line costs less than holes in every line above it."
  (doto (ParagraphLayout$Options/terminal)
    (-> .widowPenalty (set! 0.0))))

(defn- source-run-ranges
  [runs]
  (second (reduce (fn [[offset ranges] run]
                    (let [end (+ (long offset) (count (:text run)))]
                      [end (conj ranges {:start offset :end end :run run})]))
                  [0 []]
                  runs)))

(defn- slice-source-runs
  "Copy an optimized UTF-16 source range without losing styles, links or node identity."
  [ranges ^long start ^long end]
  (into []
        (keep (fn [{run-start :start run-end :end :keys [run]}]
                (let [a
                      (max start (long run-start))

                      b
                      (min end (long run-end))]

                  (when (< a b)
                    (assoc run
                      :text (subs (:text run) (- a (long run-start)) (- b (long run-start))))))))
        ranges))

(defn- code-chars
  "True at each UTF-16 offset of the joined `ranges` text that belongs to inline code."
  ^booleans [ranges ^long n]
  (let [code? (boolean-array n)]
    (doseq [{:keys [start end run]} ranges
            :when (contains? (:style run) :code)]
      (java.util.Arrays/fill code? (int start) (int end) true))
    code?))

(defn- joins-previous?
  "True when the character at `i` belongs to the grapheme before it."
  [^String text ^long i]
  (let [c (.charAt text i)]
    (or (Character/isLowSurrogate c)
        (= \u200d c)
        (= \u200d (.charAt text (dec i)))
        (contains? #{Character/NON_SPACING_MARK Character/ENCLOSING_MARK
                     Character/COMBINING_SPACING_MARK}
                   (Character/getType c)))))

(defn- break-all-candidates
  "`[end next]` offsets where a line may end and the next one start: across a run of
   spaces, or between any two characters of inline code, like CSS `word-break: break-all`."
  [^String text ^booleans code?]
  (let [n (.length text)
        gap? #(Character/isWhitespace (.charAt text (long %)))]
    (loop [i 1
           out (transient [])]
      (if (>= i n)
        (persistent! out)
        (cond
          (and (gap? i) (not (gap? (dec i))))
          (let [j (long (loop [j (inc i)] (if (and (< j n) (gap? j)) (recur (inc j)) j)))]
            (recur j (cond-> out (< j n) (conj! [i j]))))

          (and (aget code? (dec i)) (aget code? i) (not (gap? (dec i))) (not (gap? i))
               (not (joins-previous? text i)))
          (recur (inc i) (conj! out [i i]))

          :else
          (recur (inc i) out))))))

(defn- break-all-lines
  "Wrap a paragraph with inline code greedily. Code breaks at any character, so each line
   fills its column and justification needs no wide holes beside long code."
  [^String text ranges initial cont initial-width cont-width]
  (let [n
        (.length text)

        fits?
        (fn [start end avail]
          (<= (p/display-width (subs text start end)) (long avail)))

        line
        (fn [i start end last?]
          (cond-> {:runs (into (if (zero? i) initial cont) (slice-source-runs ranges start end))}
            (not last?)
            (merge {:wrap? true :optimized? true})))]

    (loop [cands (break-all-candidates text (code-chars ranges n))
           start 0
           fit nil
           out []]
      (let [avail (if (empty? out) initial-width cont-width)
            [[end next] & more] cands]
        (cond
          (nil? end)
          (if (or (nil? fit) (fits? start n avail))
            (conj out (line (count out) start n true))
            (recur nil (long (second fit)) nil (conj out (line (count out) start (first fit) false))))

          (fits? start end avail)
          (recur more start [end next] out)

          fit
          (recur cands (long (second fit)) nil (conj out (line (count out) start (first fit) false)))

          :else
          (recur more (long next) nil (conj out (line (count out) start end false))))))))

(defn- prose-segment-lines
  [runs width initial cont]
  (let [text
        (apply str (map :text runs))

        ranges
        (source-run-ranges runs)

        initial-width
        (- width (reduce + 0 (map run-width initial)))

        cont-width
        (- width (reduce + 0 (map run-width cont)))

        code?
        (some #(contains? (:style %) :code) runs)

        optimized
        (when (and (pos? initial-width)
                   (pos? cont-width)
                   (not code?)
                   (not (str/blank? text))
                   (ParagraphLayout/isTerminalProse text)
                   ;; Layout must not normalize indentation or literal spacing.
                   (not (re-find #"^ | $|  |[\t\r\n\f]" text)))
          (let [prepared
                (prepared-prose text)

                widths
                (double-array
                  (if (= initial-width cont-width) [initial-width] [initial-width cont-width]))

                layout
                (ParagraphLayout/solve ^ParagraphLayout$Prepared prepared
                                       ^doubles widths
                                       ^ParagraphLayout$Options terminal-prose-options)]

            (when (every? (fn [^ParagraphLayout$Line line]
                            (<= (.natural line) (.width line)))
                          (.lines layout))
              (mapv (fn [i ^ParagraphLayout$Line line]
                      (let [runs (slice-source-runs ranges (.sourceStart line) (.sourceEnd line))]
                        (cond-> {:runs (into (if (zero? i) initial cont) runs)}
                          (not (.last line))
                          (merge {:wrap? true :optimized? true}))))
                    (range)
                    (.lines layout)))))]

    (cond (and code? (pos? initial-width) (pos? cont-width))
          (break-all-lines text ranges initial cont initial-width cont-width)

          (seq optimized)
          optimized

          :else
          (wrap-runs runs width {:initial initial :cont cont}))))

(defn- prose-wrap-runs
  "Optimize a paragraph globally in terminal cells; hard breaks stay ragged-right.
   A paragraph with inline code wraps greedily and breaks its code at any character.
   Unsupported scripts, literal spacing and oversized input keep the safe greedy path."
  [runs width prefix-runs]
  (let [{:keys [initial cont]}
        (wrap-prefixes prefix-runs)

        segments
        (reduce (fn [out run]
                  (if (:break? run) (conj out []) (update out (dec (count out)) conj run)))
                [[]]
                runs)]

    (into []
          (mapcat (fn [i segment]
                    (let [prefix (if (zero? i) initial cont)]
                      (if (seq segment)
                        (prose-segment-lines segment (max 1 (long width)) prefix cont)
                        (when (< i (dec (count segments))) [{:runs prefix}]))))
                  (range)
                  segments))))

(defn- trim-trailing-ws
  [line]
  (update line
          :runs
          (fn [runs]
            (loop [runs (vec runs)]
              (let [n (count runs)]
                (if (and (pos? n) (str/blank? (or (:text (nth runs (dec n))) "")))
                  (recur (subvec runs 0 (dec n)))
                  runs))))))

;; Block walker

;; Mutual recursion: `block->lines` (final dispatch) calls
;; `blocks->lines`/`list->lines`/`quote->lines` for nested children;
;; each of those calls back into `block->lines`. The cycle is structural
;; (markdown blocks nest), can't be sorted.
(declare block->lines)

(defonce ^:private ^com.blockether.vis.render.BoundedCache block-lines-cache
  ;; Lines of one top-level block at one width. A streaming answer grows only in its
  ;; last block, so every earlier block is laid out once instead of on each frame.
  ;; The render thread and the layout prewarm thread share it.
  (BoundedCache. 1024))

(def ^:private block-opt-keys
  "The options that the layout of one block reads. Callers also pass options for later
   stages and for their own use; those must not be part of the cache key of a block."
  [:code-fence? :code-spacing?])

(defn- cached-block-lines
  "Lines of `block`, cached by its value, `width`, the block options of `opts` and the
   active width method. The layout gets only those options, so the key holds each input."
  [block width opts]
  (let [opts
        (select-keys opts block-opt-keys)

        k
        [block width opts (UnicodeWidth/getWidthMethod)]]

    (or (.get ^BoundedCache block-lines-cache k)
        (.put ^BoundedCache block-lines-cache k (vec (block->lines block width opts))))))

(defn- blocks->lines
  "Walk a sequence of canonical blocks, concatenating their line
   outputs.

   When `(:max-lines opts)` is set, the reduce short-circuits as soon
   as the accumulator reaches `1.5 * limit` lines. The post-walk
   pipeline in `ast->lines` may collapse blank-runs and only ever
   shrinks the result, so walking N*1.5 lines and post-truncating to
   N produces the same final output as walking the entire body. The
   slack covers worst-case blank-collapse.

   Without `:max-lines` the lazy mapcat path runs - bench shows it
   is JIT-friendlier than transients for this small-vector recursive
   shape (see autoresearch B2 discard)."
  [children width opts]
  (if-let [limit (:max-lines opts)]
    (let [cap (long (quot (* 3 (long limit)) 2))] ; 1.5*limit
      (reduce (fn [acc child]
                (let [acc' (into acc (block->lines child width opts))]
                  (if (>= (count acc') cap) (reduced acc') acc')))
              []
              children))
    (vec (mapcat #(cached-block-lines % width opts) children))))

(defn- inline-block->lines
  "Render a block whose children are inline (`:p`, `:h`, `:th`, `:td`,
   `:quote`-paragraph). `style-prefix` is a set merged into every
   produced run."
  [children width _opts style-prefix prefix-runs]
  (let [runs (cond->> (inlines->runs children #{} nil)
               (seq style-prefix)
               (mapv (fn [r]
                       (if (:break? r) r (update r :style (fnil into #{}) style-prefix)))))]
    ((if (contains? style-prefix :heading) wrap-runs prose-wrap-runs) runs width prefix-runs)))

(def ^:private wrap-friendly-code-langs
  "Code-block `:lang` values whose body is plain prose / structured
   output (file dumps, search results, tool listings) — safe to soft
   wrap when a row exceeds the bubble width. Anything outside this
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

(def ^:private ^com.blockether.vis.render.BoundedCache mermaid-cache
  "Bounded access-order cache for rendered mermaid diagrams. A diagram costs a
   full rank / order / place pass, which must not repeat on every repaint; a
   `{:reason ...}` result caches the DECISION not to draw one, so an unsupported
   fence is parsed once."
  (BoundedCache. 64))

(defn- mermaid-drawing
  "`{:rows rows}` for a `mermaid` fence, or `{:reason text}` when the renderer
   does not own it and the source should be painted verbatim. The live cell
   shape is part of the key, because a pie disc is round only in its own cell."
  [^String content ^long budget]
  (let [aspect
        (/ (double (TerminalImage/cellHeight)) (double (max 1 (TerminalImage/cellWidth))))

        key
        [content budget aspect]

        hit
        (.get ^BoundedCache mermaid-cache key)]

    (or hit
        (let [drawing (update (mermaid/draw content budget {:cell-aspect aspect})
                              :rows
                              #(some-> %
                                       vec))]
          (.put ^BoundedCache mermaid-cache key drawing)))))

(defn- diagram-runs
  "One code run for a diagram row. The row keeps its ANSI tones; the code painter
   maps each SGR code to a colour of the active theme."
  [^String row node]
  [{:text row :style #{:code} :node node}])

(defn- code-block->lines
  "Code blocks preserve source indentation. A `mermaid` fence becomes a
   box-drawing diagram when the renderer understands it. Diff fences stay
   COMPACT: the unified patch is rendered as-is, one row per patch line,
   coloured by kind. Plain output may still soft-wrap. `:code-spacing? false`
   omits generated padding; source blank lines remain unchanged."
  [node width {:keys [code-fence? code-spacing?] :as _opts}]
  (let [src
        (raw-body node)

        attrs
        (node-attrs node)

        lang
        (:lang attrs)

        content
        ;; Expand hard TABs to spaces up front (per line, from col 0) so the
        ;; width measure / fold below and the painter agree: `putString`
        ;; expands tabs to 4-col stops at paint time while `fold-cols`
        ;; counts each as one column, which overflowed tab-separated tool
        ;; output (e.g. `gh issue list`) past the bubble's right edge.
        (let [raw (or src "")]
          (if (neg? (.indexOf ^String raw (int \tab)))
            raw
            (->> (str/split raw #"\n" -1)
                 (map p/expand-tabs)
                 (str/join "\n"))))

        budget
        (max 1 (long width))

        wrap?
        (contains? wrap-friendly-code-langs
                   (some-> lang
                           str/lower-case))

        ;; `:wrap?` on the node opts a single zone into SOFT WRAP regardless
        ;; of lang. Unlike the lang-set word-wrap above it CHAR-FOLDS (via
        ;; `p/fold-cols` → lanterna `foldColumns`): whitespace/indentation is
        ;; preserved exactly and only the over-wide rows fold, so a wide
        ;; `clj_eval` value / long tool-call arg stops overflowing while
        ;; verbatim structure survives.
        fold?
        (boolean (:wrap? attrs))

        diff?
        (= "diff"
           (some-> lang
                   str/lower-case))

        mermaid?
        (and (not fold?)
             (= "mermaid"
                (some-> lang
                        str/lower-case)))

        ;; A `mermaid` fence is a PICTURE: `mermaid/draw` paints any Mermaid diagram
        ;; type with box-drawing glyphs in theme tones. An open fence is still streaming, so
        ;; it is not drawn: each chunk would flip between a picture and the
        ;; source. It holds one constant placeholder row until its closing line.
        mermaid-open?
        (and mermaid? (boolean (:open? attrs)))

        ;; The renderer answers a reason for any fence it does not own (another
        ;; diagram type, a graph too wide for this bubble). The source is then
        ;; painted verbatim under one dim line with that reason.
        drawing
        (when (and mermaid? (not mermaid-open?)) (mermaid-drawing content budget))

        mermaid-rows
        (:rows drawing)

        mermaid-note
        (cond mermaid-open? "Mermaid diagram: waiting for the closing fence"
              (:reason drawing) (str "Mermaid diagram not drawn: " (:reason drawing)))

        note-rows
        (when mermaid-note
          (vec (wrap-runs [{:text mermaid-note :style #{:code :dim} :node node}] budget [])))

        ansi?
        (and (not fold?) (not diff?) (str/includes? content "\u001b["))

        ;; A Python or Clojure fence without color of its own gets its
        ;; highlighter's and then folds like source a producer already colored.
        highlighted
        (when (and (not fold?) (not ansi?))
          (highlighted-langs (some-> lang
                                     str/lower-case)))

        ansi-lines
        (cond ansi? (folded-code-lines content budget)
              highlighted (highlighted-code-lines highlighted content budget))

        ;; A `diff` fence (patch / write / format evidence) is colored by
        ;; wrapping each row in ANSI SGR: the `md-code` paint branch runs the row
        ;; through `ansi/paint-line!`, which translates the codes to Lanterna fg
        ;; (32→green add, 91→red del, 36→cyan hunk, 90→dim file header) — the SAME
        ;; mechanism that carries zprint syntax color on Clojure fences, so no
        ;; painter change is needed. Context rows stay base fg.
        ;; `ir/diff-line-kind` is the SHARED diff-line classifier, so a
        ;; diff fence colours consistently wherever it is rendered.
        kind->sgr
        {:meta "90" :hunk "36" :add "32" :del "91" :ctx nil}

        ansi-kind
        (fn [^String text kind]
          (let [code (kind->sgr kind)]
            (if (and code (not= "" text)) (str "\u001b[" code "m" text "\u001b[0m") text)))

        ansi-diff
        (fn [^String line]
          (ansi-kind line (ir/diff-line-kind line)))

        pad
        {:runs []}

        runs-of
        (fn [line]
          [{:text (cond diff? (ansi-diff line)
                        :else line)
            :style #{:code}
            :node node}])

        diff-line
        (fn [^String line]
          ;; A diff fence is COMPACT: the unified patch line itself, coloured by
          ;; its own kind, char-folded to the bubble width. A one-sided change
          ;; also tints the row's BACKGROUND band via `:meta`.
          (let [kind (ir/diff-line-kind line)]
            (mapv (fn [seg]
                    (cond-> {:runs (if (= "" seg)
                                     []
                                     [{:text (ansi-kind seg kind) :style #{:code} :node node}])}
                      (#{:add :del} kind)
                      (assoc :meta {:diff-kind kind})))
                  (if (= "" line) [""] (p/fold-cols line budget)))))

        wrap-line
        (fn [line]
          (if (= "" line)
            [{:runs []}]
            (let [wrapped (wrap-runs (runs-of line) budget [])]
              (if (seq wrapped)
                wrapped
                ;; Defensive: empty result from wrap means the input
                ;; was pure whitespace that got dropped; preserve the
                ;; row as blank rather than collapsing the line.
                [{:runs []}]))))

        fold-line
        (fn [line]
          (if (= "" line)
            [{:runs []}]
            (mapv (fn [seg]
                    {:runs (runs-of seg)})
                  (p/fold-cols line budget))))

        body
        (vec
          (cond mermaid-open? note-rows
                mermaid-rows (mapv (fn [row]
                                     {:runs (diagram-runs row node)})
                                   mermaid-rows)
                fold? (mapcat fold-line (str/split-lines content))
                wrap? (mapcat wrap-line (str/split-lines content))
                ;; Unified patches stay compact: one row per patch line.
                diff? (mapcat diff-line (str/split-lines content))
                ;; Colored source (zprint evidence, ANSI tool output, a Python
                ;; fence) ANSI-CHAR-FOLDS any over-wide row to the bubble width,
                ;; re-opening the SGR active at each cut so token color survives
                ;; the fold. Rows that already fit are one segment, untouched.
                ;; Without this a pathologically wide colorized line (a long JSON
                ;; row, a `javascript:` bookmarklet) overflowed off the right edge
                ;; with no wrap and no horizontal scroll, hiding its tail.
                ansi-lines (mapv (fn [line]
                                   {:runs (runs-of line)})
                                 ansi-lines)
                ;; A plain fence has no alignment contract, so CHAR-FOLD any
                ;; over-wide row too.
                :else (into (vec note-rows) (mapcat fold-line (str/split-lines content)))))

        body
        (if (and (not mermaid-open?) (str/ends-with? content "\n")) (conj body {:runs []}) body)

        body
        (if (false? code-spacing?) (vec body) (vec (concat [pad] body [pad])))]

    (if code-fence?
      (let [open
            {:runs [{:text (str "```" (or lang "")) :style #{:dim :code} :node node}]}

            close
            {:runs [{:text "```" :style #{:dim :code} :node node}]}]

        (into [open] (conj body close)))
      body)))

(defn- task-list-marker
  "Return a glyph marker for GFM-style task-list text prefixes.

   CommonMark keeps `- [x] item` / `- [ ] item` as ordinary list item
   paragraph text in our canonical IR, so the TUI walker renders the task
   marker here: checked items become `[✓]`, unchecked items become `[ ]`, and
   the literal `[x]` / `[ ]` prefix is stripped from the first run."
  [ordered? runs]
  (when-not ordered?
    (let [first-text (or (some-> runs
                                 first
                                 :text
                                 str)
                         "")]
      (cond (re-find #"^\[[xX]\]\s+" first-text) {:marker "[✓] " :prefix #"^\[[xX]\]\s+"}
            (re-find #"^\[ \]\s+" first-text) {:marker "[ ] " :prefix #"^\[ \]\s+"}))))

(defn- strip-task-list-marker
  [runs prefix]
  (if (and prefix (seq runs))
    (update-in (vec runs) [0 :text] #(str/replace-first (or % "") prefix ""))
    runs))

(defn- list->lines
  [tag node width opts]
  (let [ordered?
        (= :ol tag)

        ;; A numbered list that a fenced code block or a paragraph interrupts continues
        ;; in the source with `2.`, `3.`: CommonMark keeps that number on the list it
        ;; starts, so the markers count from it instead of restarting at 1.
        start
        (let [n (:start (node-attrs node))]
          (if (number? n) (long n) 1))

        children
        (node-children node)

        ;; Every item hangs off ONE column, the way the companion sizes its
        ;; `--marker-column` (index.css): the widest number the list reaches sizes it,
        ;; so "9." and "10." start their text in the same place.
        marker-column
        (+ 2 (count (str (+ start (max 0 (dec (count children)))))))]

    (vec
      (mapcat
        (fn [idx li]
          (let [kids
                (node-children li)

                first-p
                (first (filter #(and (vector? %) (= :p (node-tag %))) kids))

                first-runs
                (when first-p (inlines->runs (node-children first-p) #{} nil))

                task-marker
                (task-list-marker ordered? first-runs)

                marker
                (if ordered?
                  (p/pad-right (str (+ start (long idx)) ". ") marker-column)
                  (or (:marker task-marker) "- "))

                indent
                (apply str (repeat (p/display-width marker) " "))

                marker-run
                {:text marker :style #{:marker} :node li}

                ;; canonical :li children = either all blocks (post-canon
                ;; multi-paragraph) OR exactly one wrapping :p (post-canon
                ;; inline run). Both cases handled uniformly: lay out each
                ;; block, indent continuation, prefix the FIRST line of the
                ;; FIRST block with the marker.
                block-lines
                (loop [out
                       []

                       first?
                       true

                       bs
                       (seq kids)]

                  (if (nil? bs)
                    out
                    (let [b
                          (first bs)

                          ;; for :p produce inline-wrapped lines with
                          ;; hanging indent equal to marker width
                          lines
                          (cond
                            (and (vector? b) (= :p (node-tag b)))
                            (let [indent-run
                                  {:text indent :style #{} :node li}

                                  raw-inline-runs
                                  (inlines->runs (node-children b) #{} nil)

                                  inline-runs
                                  (if first?
                                    (strip-task-list-marker raw-inline-runs (:prefix task-marker))
                                    raw-inline-runs)

                                  prefix
                                  (if first?
                                    {:initial [marker-run] :cont [indent-run]}
                                    {:initial [indent-run] :cont [indent-run]})

                                  ls
                                  (prose-wrap-runs inline-runs width prefix)]

                              (if first? ls (concat [{:runs []}] ls)))
                            ;; nested block: recurse and indent each line
                            :else
                            (let [inner
                                  (block->lines b (max 1 (- (long width) (count indent))) opts)

                                  ;; A nested list ends where the next item starts. Its margin row
                                  ;; would carry the indent and escape the blank-row dedup.
                                  inner
                                  (cond-> (vec inner)
                                    (and (#{:ul :ol} (node-tag b))
                                         (= :outer-margin (:block-tag (peek (vec inner)))))
                                    pop)

                                  prefixed
                                  (mapv
                                    (fn [l]
                                      (cond-> (update l
                                                      :runs
                                                      (fn [rs]
                                                        (into [{:text indent :style #{} :node li}]
                                                              rs)))
                                        (= :code (:block-tag l))
                                        (assoc-in [:meta :list-nested-code?] true)

                                        (= :code (:block-tag l))
                                        (update-in [:meta :list-indent] (fnil + 0) (count indent))))
                                    inner)

                                  prefixed
                                  (if (and first? (seq prefixed))
                                    (let [first-line
                                          (first prefixed)

                                          new-runs
                                          (into [marker-run] (drop 1 (:runs first-line)))]

                                      (into [(assoc first-line :runs new-runs)] (rest prefixed)))
                                    prefixed)]

                              prefixed))]

                      (recur (into out lines) false (next bs)))))]

            block-lines))
        (range)
        children))))

(defn- quote->lines
  [children width opts]
  (let [inner
        (blocks->lines children (max 1 (- (long width) 2)) opts)

        margin?
        #(= :outer-margin (:block-tag %))

        ;; A blockquote paints as ONE solid bar, so the per-paragraph outer-margin
        ;; blanks the child block renderers append never become naked gaps: at the
        ;; head and tail they vanish (`node->lines` appends the breathing row after
        ;; the whole block), and BETWEEN two paragraphs they collapse to a single
        ;; bar-only row — the blank line the author actually wrote. A commit message
        ;; quoted into a card therefore keeps its subject/body split instead of
        ;; reading as one run-on paragraph.
        compact
        (->> inner
             (drop-while margin?)
             reverse
             (drop-while margin?)
             reverse
             (partition-by margin?)
             (mapcat (fn [run]
                       (if (margin? (first run)) [(first run)] run)))
             vec)

        bar
        {:text "│ " :style #{:quote} :node nil}]

    (mapv (fn [l]
            (update l :runs #(into [bar] %)))
          compact)))

(defn- inline-chars
  "Visible characters of inline `children`, each paired with the href of the
   link it belongs to (`nil` outside links): a vector of `[char href]`.
   Used by table cells, where the table grid painter owns the row style and
   cannot safely consume inline sentinels inside cells — the per-character
   href is what lets `table->lines` hand the painter link CLICK REGIONS
   instead. Hard breaks collapse to a space, whitespace runs collapse to a
   single space, and both ends are trimmed, so the joined characters
   (`chars->text`) are the cell's visible one-line text."
  [children]
  (let [ws?
        #{\space \tab \newline \formfeed \return (char 11)}

        pairs
        (into []
              (mapcat (fn [{:keys [text break? href style]}]
                        (let [s
                              (if break? " " (or text ""))

                              h
                              (when (and href (contains? style :link)) href)]

                          (map (fn [c]
                                 [c h])
                               s))))
              (inlines->runs children #{} nil))

        ;; `#"\s+" -> " "`: every whitespace run becomes ONE space keeping the
        ;; href of the run's first character.
        collapsed
        (:out (reduce (fn [{:keys [out ws-run?]} [c h]]
                        (cond (not (ws? c)) {:out (conj out [c h]) :ws-run? false}
                              ws-run? {:out out :ws-run? true}
                              :else {:out (conj out [\space h]) :ws-run? true}))
                      {:out [] :ws-run? false}
                      pairs))

        ;; `str/trim`: drop leading/trailing characters <= space.
        n
        (count collapsed)

        keep?
        (fn [i]
          (> (long (int (first (nth collapsed i)))) 32))

        start
        (long (or (first (filter keep? (range n))) n))

        end
        (long (or (first (filter keep? (range (dec n) (dec start) -1))) (dec start)))]

    (subvec collapsed start (inc end))))

(defn- chars->text
  "Visible one-line text of an `inline-chars` pair vector."
  ^String [pairs]
  (apply str (map first pairs)))

(defn- table-cell-chars [cell] (inline-chars (node-children cell)))

(defn- pad-right-cols
  ^String [s width]
  (let [width
        (max 0 (long width))

        s
        (p/truncate-cols (or s "") width)

        w
        (p/display-width s)]

    (str s (apply str (repeat (max 0 (- width w)) \space)))))

(defn- shrink-table-widths
  "Shrink natural cell widths to fit `cap` terminal columns, preserving
   at least one column per cell when possible. If the chrome alone is
   wider than `cap`, callers still truncate the final lines as a last
   resort."
  [widths cap]
  (let [widths
        (mapv #(max 1 (long %)) widths)

        cols
        (count widths)

        budget
        (- (long cap) (+ 1 (* 3 cols)))]

    (cond (empty? widths) widths
          (>= (long budget) (long (reduce + widths))) widths
          :else (loop [ws widths]
                  (if (or (<= (long (reduce + ws)) (long budget)) (every? #(<= (long %) 1) ws))
                    ws
                    (let [max-w (apply max ws)
                          idx (first (keep-indexed (fn [i w]
                                                     (when (= w max-w) i))
                                                   ws))]

                      (recur (update ws idx dec))))))))

(defn- table-border-line
  [left join right widths]
  (p/boxed-horiz-line (map #(+ 2 (long %)) widths) (first left) (first join) (first right)))

(defn- table-data-line
  [cells widths]
  (str "│"
       (apply str
         (map-indexed (fn [i w]
                        (str " " (pad-right-cols (nth cells i "") w) " │"))
                      widths))))

(defn- align-hrefs
  "Href of every character of a wrapped `line`, recovered by re-aligning it
   against the cell's `[char href]` `pairs` from cursor `i`. The wrap only
   DROPS the whitespace it broke on and never rewrites characters, so a
   forward scan that skips non-matching source characters restores the
   mapping. Returns `[hrefs next-i]`."
  [^String line pairs ^long i]
  (let [n (count pairs)]
    (loop [k 0
           i i
           hrefs []]

      (if (>= k (count line))
        [hrefs i]
        (let [c (.charAt line k)
              i (long (loop [i i]
                        (if (and (< i n) (not= c (first (nth pairs i)))) (recur (inc i)) i)))]

          (recur (inc k) (min n (inc i)) (conj hrefs (when (< i n) (second (nth pairs i))))))))))

(defn- href-spans
  "Group a wrapped line's per-character `hrefs` into `{:col :width :url}`
   display-column spans relative to the cell's first column, dropping and
   clipping anything past `width`. Columns come from the display width of
   the line's prefix, so wide glyphs land on the column the painter uses."
  [^String line hrefs ^long width]
  (let [n (count line)]
    (loop [k 0
           spans []]

      (if (>= k n)
        spans
        (let [h (nth hrefs k nil)]
          (if (nil? h)
            (recur (inc k) spans)
            (let [e (long (loop [e (inc k)]
                            (if (and (< e n) (= h (nth hrefs e nil))) (recur (inc e)) e)))
                  col (long (p/display-width (subs line 0 k)))
                  w (long (p/display-width (subs line k e)))]

              (recur e
                     (if (or (>= col width) (<= w 0))
                       spans
                       (conj spans {:col col :width (min w (- width col)) :url h}))))))))))

(defn- wrap-cell-lines
  "Word-wrap one table cell (`pairs`, from `inline-chars`) to `width` display
   columns, keeping its links. Returns a vector of
   `{:text s :links [{:col :width :url}]}` — one entry per physical grid row,
   with cell-relative link columns.

   The wrap is the ONE shared, grapheme/EAW-aware word-wrap in the lanterna
   fork (`p/word-wrap` -> `TerminalTextUtils/wordWrap`) — the same text-flow
   family the screen paints with, so table-cell wrap points match every other
   wrapped surface.

   Always returns at least one line (blank input -> one blank line) so empty
   cells keep their grid row. A token wider than the column hard-breaks at
   grapheme boundaries; a single glyph wider than the column (emoji in a
   width-1 column) lands alone on its own line, so the wrap always makes
   progress and the caller's `fit` clips the overflow."
  [pairs width]
  (let [width
        (max 1 (long width))

        lines
        (p/word-wrap (chars->text pairs) width)]

    (first (reduce (fn [[out i] line]
                     (let [line
                           (str line)

                           [hrefs i]
                           (align-hrefs line pairs (long i))]

                       [(conj out {:text line :links (href-spans line hrefs width)}) i]))
                   [[] 0]
                   lines))))

(defn- table->lines
  "Render canonical `:table` IR as TUI table rows. Unlike the old plain
   projection fallback, this emits semantic header/separator/body line
   tags so the existing bubble painter can draw muted grid chrome,
   bold headers, and answer/thinking-zone backgrounds. Repeated header rows
   separate table groups while sharing the same column widths.

   Cell text WRAPS inside its column: when natural column widths exceed
   the bubble width they are shrunk (`shrink-table-widths`) and each
   over-wide cell word-wraps across as many physical rows as its tallest
   sibling in the logical row needs. Nothing is silently truncated —
   `fit` only clips the pathological case where the grid chrome alone
   is wider than the bubble.

   Cells keep their LINKS. The grid painter owns the row style and cannot
   consume inline sentinels inside a cell, so a physical row is still one
   flat `:table` run; its clickable spans ride along as
   `:meta {:links [{:col :width :url}]}` in grid-relative display columns —
   exactly the shape `ast->entries` produces for prose links, which the
   painter turns into `:url` click regions."
  [node width _opts]
  (let [rows
        (vec (node-children node))

        header?
        (fn [row]
          (= :th
             (some-> row
                     node-children
                     first
                     node-tag)))

        raw-rows
        (mapv (fn [tr]
                (mapv table-cell-chars (node-children tr)))
              rows)

        cols
        (apply max 0 (map count raw-rows))

        norm-rows
        (mapv (fn [row]
                (mapv #(or (nth row % nil) []) (range cols)))
              raw-rows)

        ;; A cell may NAME A FILE: `[:td {:path "/abs/name"} "name"]`. The words
        ;; stay the cell's own; the span they occupy becomes the press that opens
        ;; that file, the way a link span becomes the press that opens a URL.
        norm-paths
        (mapv (fn [tr]
                (let [cells (vec (node-children tr))]
                  (mapv #(str (:path (node-attrs (nth cells % nil)))) (range cols))))
              rows)]

    (if (or (zero? (long cols)) (empty? norm-rows))
      []
      (let [natural-widths
            (vec (for [i (range cols)]
                   (apply max 1 (map #(p/display-width (chars->text (nth % i []))) norm-rows))))

            cap
            (max 1 (long width))

            widths
            (shrink-table-widths natural-widths cap)

            fit
            (fn [s]
              (p/truncate-cols s cap))

            sep-line
            (fn [s tag]
              {:runs [{:text (fit s) :style #{:table} :node node}] :block-tag tag})

            ;; First display column of each cell inside the grid: left border
            ;; plus its pad column, then every earlier column's width and its
            ;; " │ " chrome.
            offsets
            (vec (reductions (fn [o w]
                               (+ (long o) (long w) 3))
                             2
                             widths))

            ;; One LOGICAL row -> N physical grid rows: each cell wraps to
            ;; its column width, the row's height is its tallest cell, and
            ;; shorter cells pad with blank continuation lines.
            data-lines
            (fn [row tag paths]
              (let [cell-lines
                    (mapv wrap-cell-lines row widths)

                    height
                    (long (apply max 1 (map count cell-lines)))]

                (mapv
                  (fn [j]
                    (let [texts
                          (mapv (fn [lines]
                                  (or (:text (nth lines j nil)) ""))
                                cell-lines)

                          links
                          (into []
                                (comp (map-indexed
                                        (fn [i lines]
                                          (keep (fn [{:keys [col width url]}]
                                                  (let [c (+ (long (nth offsets i)) (long col))]
                                                    (when (< c cap)
                                                      {:col c
                                                       :width (min (long width) (- cap c))
                                                       :url url})))
                                                (:links (nth lines j nil)))))
                                      cat)
                                cell-lines)

                          ;; The FIRST physical line of a row carries the press: a
                          ;; wrapped cell keeps its continuation lines plain, so one
                          ;; row opens one file instead of two.
                          file-spans
                          (if (zero? (long j))
                            (into []
                                  (keep (fn [i]
                                          (let [path
                                                (str (nth paths i ""))

                                                c
                                                (long (nth offsets i))

                                                w
                                                (min (long (p/display-width (nth texts i "")))
                                                     (long (max 0 (- (long cap) c))))]

                                            (when (and (seq path) (pos? w) (< c (long cap)))
                                              {:col c :width w :path path}))))
                                  (range (count texts)))
                            [])]

                      (cond-> {:runs [{:text (fit (table-data-line texts widths))
                                       :style #{:table}
                                       :node node}]
                               :block-tag tag}
                        (or (seq links) (seq file-spans))
                        (assoc :meta
                          (cond-> {}
                            (seq links)
                            (assoc :links links)

                            (seq file-spans)
                            (assoc :paths file-spans))))))
                  (range height))))

            top
            (sep-line (table-border-line "┌" "┬" "┐" widths) :table-sep)

            mid
            (sep-line (table-border-line "├" "┼" "┤" widths) :table-sep)

            bottom
            (sep-line (table-border-line "└" "┴" "┘" widths) :table-sep)]

        (vec (concat [top]
                     (mapcat (fn [index row cells paths]
                               (if (header? row)
                                 (concat (when (and (pos? index)
                                                    (not (header? (nth rows (dec index)))))
                                           [mid])
                                         (data-lines cells :table-head paths)
                                         [mid])
                                 (data-lines cells :table-row paths)))
                             (range)
                             rows
                             norm-rows
                             norm-paths)
                     [bottom]))))))

(defn- tag-lines
  "Stamp every produced line with `:block-tag` so downstream adapters
   (sentinel-string emitter, click/select region builder) can map
   each rendered line back to its semantic source.  For headings we
   also propagate `:level` so adapters can pick H1/H2/H3 markers.

   Lines already tagged `:code` (a fenced code block nested inside a
   list / quote, tagged by the inner `block->lines` recursion) are left
   untouched so they keep their `MARKER_MD_CODE` row marker and still
   draw the code-block band, instead of being re-stamped to the
   enclosing `:ul`/`:ol`/`:quote` tag."
  [lines block-tag & {:keys [level]}]
  (mapv (fn [l]
          (if (= :code (:block-tag l))
            l
            (cond-> (assoc l :block-tag block-tag)
              level
              (assoc :block-level level))))
        lines))

(def ^:private heading-gutter
  "Leading gutter mark per heading level. H1/H2 stay flush-left and earn
   their rank from an underline rule; H3-H6 get a shrinking gutter mark.
   A terminal has ONE font size, so without this the whole ladder
   collapsed onto the slate colour ramp alone and `##` was
   indistinguishable from `###` (and H4-H6 from either)."
  {3 "\u258d " 4 "\u25b8 " 5 "\u00b7 " 6 "  \u00b7 "})

(def ^:private heading-rule-char
  "Underline glyph per heading level - heavy for H1, light for H2.
   H1 rules span the full text width (a document-level break); H2 rules
   stop at the heading text so nested sections stay subordinate."
  {1 \u2501 2 \u2500})

(defn- heading->lines
  "Lay out an `:h` node: gutter-marked, optionally rule-underlined lines
   plus the level they were rendered at (clamped to 1-6)."
  [node width opts]
  (let [level
        (min 6 (max 1 (long (or (:level (node-attrs node)) 1))))

        gutter
        (get heading-gutter level)

        prefix-runs
        (when gutter
          (let [pad (apply str (repeat (count gutter) \space))]
            {:initial [{:text gutter :style #{}}] :cont [{:text pad :style #{}}]}))

        ls
        (inline-block->lines (node-children node) width opts #{:bold :heading} prefix-runs)

        ls
        (if (seq ls) ls [(empty-line)])

        rule-char
        (get heading-rule-char level)

        rule-w
        (when rule-char
          (if (= 1 level)
            (long width)
            (min (long width) (long (reduce max 0 (map line-width ls))))))

        rule
        (when (and rule-w (pos? (long rule-w)))
          {:runs [{:text (apply str (repeat rule-w rule-char)) :style #{}}]})]

    [level
     (cond-> (vec ls)
       rule
       (conj rule))]))

(defn- block->lines
  "Render one block node into a vector of lines. Each line carries a
   `:block-tag` used by downstream adapters."
  [node width opts]
  (let [tag (node-tag node)]
    (case tag
      :p
      (let [ls (inline-block->lines (node-children node) width opts #{} nil)
            ls (if (seq ls) ls [(empty-line)])]

        (conj (vec (tag-lines ls :p)) (assoc (empty-line) :block-tag :outer-margin)))

      :h
      (let [[level ls] (heading->lines node width opts)]
        (conj (vec (tag-lines ls :h :level level)) (assoc (empty-line) :block-tag :outer-margin)))

      :code
      ;; Code blocks carry two kinds of blank rows:
      ;;   :outer-margin   bubble-bg spacer above/below the chip
      ;;   :code           inside padding above/below content (code bg)
      ;; The outer-margin leader/trailer matches what every other block
      ;; emits, so the dedup pass in `ast->lines` collapses adjacent
      ;; outer-margin blanks regardless of which sibling block produced
      ;; them. The inner :code padding is deliberately preserved.
      (let [body (tag-lines (code-block->lines node width opts) :code)]
        (if (false? (:code-spacing? opts))
          body
          (vec (concat [(assoc (empty-line) :block-tag :outer-margin)]
                       body
                       [(assoc (empty-line) :block-tag :outer-margin)]))))

      :ul
      (conj (vec (tag-lines (list->lines :ul node width opts) :ul))
            (assoc (empty-line) :block-tag :outer-margin))

      :ol
      (conj (vec (tag-lines (list->lines :ol node width opts) :ol))
            (assoc (empty-line) :block-tag :outer-margin))

      :quote
      ;; `quote->lines` strips per-paragraph outer-margin blanks so
      ;; the bar reads as one solid block. We DO append an outer-margin
      ;; AFTER the whole block here so follow-up content breathes the
      ;; same way it does after `:p` / `:ul` / `:table` blocks.
      (conj (vec (tag-lines (quote->lines (node-children node) width opts) :quote))
            (assoc (empty-line) :block-tag :outer-margin))

      :table
      (conj (vec (table->lines node width opts)) (assoc (empty-line) :block-tag :outer-margin))

      ;; unknown / leftover inline at block position
      [(assoc (empty-line) :block-tag :outer-margin)])))

;; Public API

(defn ast->lines
  "Walk canonical IR (or any input that `ir/->ast` accepts) at a given
   terminal `width` and return a vector of styled lines."
  ([input width] (ast->lines input width nil))
  ([input width opts]
   (let [ast
         (ir/->ast input)

         body
         (drop 2 ast)

         ; canonical: [:ast {} & blocks]
         lines
         (blocks->lines body width (or opts {}))

         lines
         (vec lines)

         ;; Collapse runs of duplicate blank lines. Every block emits
         ;; its trailing spacer with `:block-tag :outer-margin`, so two
         ;; adjacent outer-margin blanks (regardless of which sibling
         ;; produced them — `:p`, `:h`, `:ul`, …, or the `:code`
         ;; leader/trailer) merge into one. Inside-code padding keeps
         ;; the `:code` tag and is left untouched so fenced blocks
         ;; still draw their full chrome.
         lines
         (loop [out
                []

                prev-blank-tag
                nil

                ls
                (seq lines)]

           (if (nil? ls)
             out
             (let [l
                   (first ls)

                   blank?
                   (line-blank? l)

                   blank-tag
                   (when blank? (:block-tag l))]

               (recur (if (and blank? (= prev-blank-tag blank-tag)) out (conj out l))
                      blank-tag
                      (next ls)))))

         ;; Drop leading + trailing outer-margin blanks. Preserve
         ;; `:code` blanks because they are inside-code padding; the
         ;; bookend guard below re-adds neutral outer margin when a
         ;; code block touches the answer edge.
         lines
         (vec (drop-while #(and (line-blank? %) (not= :code (:block-tag %))) lines))

         lines
         (vec (reverse (drop-while #(and (line-blank? %) (not= :code (:block-tag %)))
                                   (reverse lines))))

         ;; Code-block bookend guard: when a `:code` block sits at the
         ;; very top or bottom of an answer, the trim above will have
         ;; removed every outer-margin spacer next to it, leaving the
         ;; code chip flush against the bubble edge. Re-insert a single
         ;; `:outer-margin` blank so the chip gets one row of bubble-bg
         ;; padding on each touching edge. Mirrors the `:code` leader/
         ;; trailer emission in `block->lines`.
         lines
         (cond->> lines
           (and (not (false? (:code-spacing? opts))) (= :code (:block-tag (first lines))))
           (into [(assoc (empty-line) :block-tag :outer-margin)]))

         lines
         (cond-> lines
           (and (not (false? (:code-spacing? opts))) (= :code (:block-tag (peek lines))))
           (conj (assoc (empty-line) :block-tag :outer-margin)))

         lines
         (mapv trim-trailing-ws lines)]

     (if-let [n (:max-lines opts)]
       (vec (take n lines))
       lines))))

(defn- ast-text-chars
  "Sum of all text-content character counts in an IR node tree. Cheap
   recursive walk - just counts string leaves. Used by
   `ast->lines-tail` as a per-block height estimator.

   Uses `.length` on Strings (direct char-array length, no Counted
   dispatch) and `.count` on the IPersistentVector node so neither
   goes through `clojure.core/count`'s reflective fast-path table."
  ^long [node]
  (cond (string? node) (long (.length ^String node))
        (vector? node) (let [^clojure.lang.IPersistentVector v
                             node

                             n
                             (long (.count v))]

                         (loop [i
                                (long 1)

                                acc
                                (long 0)]

                           (if (>= i n) acc (recur (inc i) (+ acc (ast-text-chars (.nth v i)))))))
        :else 0))

(defn ast->lines-tail
  "Render only the last `tail-n` styled lines of the IR.

   Walks the top-level blocks BACKWARD, accumulating a cheap
   per-block line estimate (text-chars / content-width), until
   accumulated estimate >= `tail-n * 2` (slack covers blank-collapse
   + per-block trailing blanks). Then renders ONLY those tail blocks
   via the normal `ast->lines` and `(take-last tail-n)`.

   Per-frame cost = O(visible-tail), independent of total body
   length. The semantically-correct path for an auto-scrolled
   tail-pinned bubble (vs the broken `:max-lines` cap which would
   give the FIRST tail-n).

   `tail-n` must be positive. If the body has fewer total estimated
   lines than the budget, this falls back to a full walk."
  ([input width tail-n] (ast->lines-tail input width tail-n nil))
  ([input width tail-n opts]
   (let [tail-n
         (long tail-n)

         ast
         (ir/->ast input)

         blocks
         (vec (drop 2 ast))

         nb
         (count blocks)

         content-w
         (max 1 (long width))

         ;; 2x slack covers post-walk blank collapse + estimator slop
         budget
         (long (* 2 tail-n))

         picked-from
         (loop [i
                (dec nb)

                accum
                0]

           (cond (neg? i) 0
                 (>= accum budget) (inc i)
                 :else (let [b
                             (nth blocks i)

                             est
                             (max 1
                                  (long (Math/ceil (/ (double (max 1 (ast-text-chars b)))
                                                      (double content-w)))))]

                         (recur (dec i) (+ accum est)))))

         tail-blocks
         (subvec blocks picked-from)

         synth-ir
         (into [:ast {}] tail-blocks)

         tail-lines
         (ast->lines synth-ir width opts)]

     (if (<= (count tail-lines) tail-n) tail-lines (vec (take-last tail-n tail-lines))))))

(defn ast->lines-window
  "Render only rows `[start, start+num)` of the IR.

   Internally walks blocks forward with `:max-lines (start + num +
   slack)` so the walker short-circuits via the A1 `blocks->lines`
   path - work is O(start + num), not O(body). Output is
   bit-identical to `(subvec (ast->lines ir w opts) start (+ start
   num))` when both are in range; result is clamped if the body has
   fewer lines.

   Use cases:
     - `start = 0`: equivalent to `(:max-lines num)` head-cap.
     - `start > 0`: scrolled into a long bubble; only render the
       window. Note: skipping is still done by the walker producing
       `start` lines then discarding them - true zero-cost prefix
       skip would require per-block estimate-based skipping which
       this fn does not do.

   `num` must be positive. `start` must be non-negative."
  ([input width start num] (ast->lines-window input width start num nil))
  ([input width start num opts]
   (let [start
         (max 0 (long start))

         num
         (max 1 (long num))

         ;; 50% slack covers post-walk blank-collapse (lines vec ends
         ;; up shorter than walker output). Without slack, a window
         ;; near the body bottom could return fewer than `num` lines.
         cap
         (long (+ start (* 3 num)))

         lines
         (ast->lines input width (assoc (or opts {}) :max-lines cap))

         have
         (count lines)]

     (if (>= start have) [] (vec (subvec lines start (min have (+ start num))))))))

;; Sentinel-string adapter — bridge to the existing bubble painter
;;
;; The pre-IR bubble painter consumes vectors of strings, where each
;; string starts with a block marker (`MARKER_MD_H1` / `MARKER_MD_BULLET`
;; / etc., see `markers.clj`) and embeds inline span sentinels
;; (`INLINE_BOLD_ON/OFF`, `INLINE_CODE_ON/OFF`, ...). This adapter
;; emits exactly that surface from canonical IR walker output, so
;; assistant-answer rendering can switch off the markdown→parse→wrap
;; pipeline without touching the painter.
;;
;; User-typed messages still go through `render/markdown->lines` for
;; now — they're plain strings, not IR — so the painter contract
;; stays bivalent.

(def ^:private answer-marker-set
  {:h1 m/MARKER_MD_H1
   :h2 m/MARKER_MD_H2
   :h3 m/MARKER_MD_H3
   :code m/MARKER_MD_CODE
   :bullet m/MARKER_MD_BULLET
   :quote m/MARKER_MD_QUOTE
   :table m/MARKER_MD_TABLE_ROW
   :table-head m/MARKER_MD_TABLE_HEAD
   :table-sep m/MARKER_MD_TABLE_SEP
   :table-row m/MARKER_MD_TABLE_ROW
   :plain m/MARKER_ANSWER_TXT})

(def ^:private thinking-marker-set
  {:h1 m/MARKER_TH_MD_H1
   :h2 m/MARKER_TH_MD_H2
   :h3 m/MARKER_TH_MD_H3
   :code m/MARKER_TH_MD_CODE
   :bullet m/MARKER_TH_MD_BULLET
   :quote m/MARKER_TH_MD_QUOTE
   :table m/MARKER_TH_MD_TABLE_ROW
   :table-head m/MARKER_TH_MD_TABLE_HEAD
   :table-sep m/MARKER_TH_MD_TABLE_SEP
   :table-row m/MARKER_TH_MD_TABLE_ROW
   :plain m/MARKER_THINKING})

(def ^:private channel-marker-set
  ;; Channel/tool IR renders in place inside the surrounding bubble.
  ;; Structural IR (headings, code, lists, tables) keeps explicit row
  ;; styling; plain paragraphs get no hidden answer/result background.
  {:h1 m/MARKER_MD_H1
   :h2 m/MARKER_MD_H2
   :h3 m/MARKER_MD_H3
   :code m/MARKER_MD_CODE
   :bullet m/MARKER_MD_BULLET
   :quote m/MARKER_MD_QUOTE
   :table m/MARKER_MD_TABLE_ROW
   :table-head m/MARKER_MD_TABLE_HEAD
   :table-sep m/MARKER_MD_TABLE_SEP
   :table-row m/MARKER_MD_TABLE_ROW
   :plain ""})

(defn- marker-set-for
  [mode]
  (case mode
    :thinking
    thinking-marker-set

    (:channel :tool)
    channel-marker-set

    answer-marker-set))

(defn- block-marker-for
  "Pick the block marker for a `:block-tag` (and optional heading
   `:level`) from the `mode` marker set (`:answer` or `:thinking`)."
  ^String [marker-set block-tag level]
  (case block-tag
    :h
    (case (long (or level 1))
      1
      (:h1 marker-set)

      2
      (:h2 marker-set)

      (:h3 marker-set))

    :code
    (:code marker-set)

    :ul
    (:bullet marker-set)

    :ol
    (:bullet marker-set)

    :li
    (:bullet marker-set)

    :quote
    (:quote marker-set)

    :table
    (:table marker-set)

    :table-head
    (:table-head marker-set)

    :table-sep
    (:table-sep marker-set)

    :table-row
    (:table-row marker-set)

    ;; :p, nil, anything else → plain text marker
    (:plain marker-set)))

(defn blank-entry
  "One blank row in the marker set of `(:mode opts)`: the row that stands between two blocks."
  [opts]
  {:line (block-marker-for (marker-set-for (:mode opts)) :p nil) :meta nil})

(defn- run->sentinel-segment
  "Wrap a run's text with the inline-span sentinels its style flags
   demand. Bold / italic / code / link each get an ON…OFF pair.

   One `StringBuilder` pass (not a `cond->` `str` chain, which reallocated the
   whole growing body up to 8x for a bold+code+link run — projection-miss hot
   path). Plain runs still return `text` by identity, so the gain is bounded to
   styled runs and scales with markup density. Nesting order is preserved
   byte-identical: outer→inner link, bold, italic, code."
  ^String [{:keys [text style]}]
  (let [text
        (or text "")

        code?
        (contains? style :code)

        ital?
        (contains? style :italic)

        bold?
        (contains? style :bold)

        link?
        (contains? style :link)]

    (if (or code? ital? bold? link?)
      (let [sb (StringBuilder.)]
        (when link? (.append sb ^String m/INLINE_LINK_ON))
        (when bold? (.append sb ^String m/INLINE_BOLD_ON))
        (when ital? (.append sb ^String m/INLINE_ITALIC_ON))
        (when code? (.append sb ^String m/INLINE_CODE_ON))
        (.append sb text)
        (when code? (.append sb ^String m/INLINE_CODE_OFF))
        (when ital? (.append sb ^String m/INLINE_ITALIC_OFF))
        (when bold? (.append sb ^String m/INLINE_BOLD_OFF))
        (when link? (.append sb ^String m/INLINE_LINK_OFF))
        (.toString sb))
      text)))

(defn- line-link-spans
  "Clickable inline-link spans for one walker line's runs. Returns a vec of
   `{:col C :width W :url U}` — the display-COLUMN offset from the visible
   body start, the terminal-column width, and the target href — one entry
   per CONTIGUOUS stretch of runs sharing the same href (a link whose label
   carries bold/italic splits into several runs but reads as one region).
   `nil` when the line has no link runs. Column offsets are body-relative;
   the painter adds the line's absolute `x`/`row`. Block/inline markers are
   zero-width, so this offset matches the painted column."
  [runs]
  ;; Most lines have no link, so skip measuring their runs.
  (when (some #(and (:href %) (contains? (:style %) :link)) runs)
    (not-empty
      (:spans
        (reduce (fn [{:keys [col spans]} {:keys [text href style]}]
                  (let [w
                        (p/display-width (or text ""))

                        link?
                        (and href (contains? style :link))

                        prev
                        (peek spans)]

                    {:col (+ (long col) w)
                     :spans (cond (not link?) spans
                                  ;; extend the previous span iff same href AND adjacent
                                  (and prev
                                       (= (:url prev) href)
                                       (= (+ (long (:col prev)) (long (:width prev))) (long col)))
                                  (conj (pop spans) (update prev :width + w))
                                  :else (conj spans {:col (long col) :width w :url href}))}))
                {:col 0 :spans []}
                runs)))))

(defn- line-body-sentinels
  "Inline-sentinel body string for one walker line's runs. A BLOCK code line
   (`:block-tag :code`) already paints a full-width code band via its marker,
   so its runs' inline `:code` flag is stripped — otherwise INLINE_CODE_ON/OFF
   would double-paint a narrow inline highlight (the `` look) and, since
   INLINE_CODE_ON forces code-fg/bg, clobber embedded diff/zprint ANSI colour.
   Inline `` `code` `` spans in prose keep theirs (block-tag is not `:code`)."
  ^String [block-tag runs]
  (let [runs (if (= block-tag :code)
               (mapv #(update %
                              :style
                              (fn [s]
                                (disj (or s #{}) :code)))
                     runs)
               runs)]
    (if (== 1 (count runs))
      (str (run->sentinel-segment (first runs)))
      (let [sb (StringBuilder.)]
        (run! #(.append sb (str (run->sentinel-segment %))) runs)
        (.toString sb)))))

(defn lines->sentinel-strings
  "Convert walker output (vector of `{:runs :block-tag :block-level?}`
   maps) into the painter's sentinel-prefixed string contract. Each
   line: `<block-marker><inline-sentinel-wrapped body>`. `:mode`
   selects the marker set (`:answer` default, `:thinking`, or `:channel`)."
  ([lines] (lines->sentinel-strings lines nil))
  ([lines opts]
   (let [ms (marker-set-for (:mode opts))]
     (mapv (fn [{:keys [runs block-tag block-level]}]
             (str (block-marker-for ms block-tag block-level) (line-body-sentinels block-tag runs)))
           lines))))

(defn ast->sentinel-strings
  "One-shot helper: canonical IR → vector of sentinel-prefixed strings
   ready for the existing bubble painter. Composes `ast->lines` with
   the sentinel adapter. `:mode` (`:answer`, `:thinking`, or `:channel`)
   selects the marker set."
  ([ir width] (ast->sentinel-strings ir width nil))
  ([ir width opts] (lines->sentinel-strings (ast->lines ir width opts) opts)))

(defn ast->inline-sentinel-string
  "Flatten a canonical IR into a single sentinel-wrapped inline string
   suitable for chrome-row labels. NO block markers — just inline
   sentinels (`INLINE_BOLD_ON/OFF`, `INLINE_CODE_ON/OFF`, etc.) wrapping
   styled runs. Hard breaks `[:br]` become spaces (single line
   contract). Used by chrome labels and other surfaces that previously
   ran through `markdown->inline`."
  ^String [ir]
  (let [;; pass huge width so walker never wraps; we want one flat run
        lines
        (ast->lines ir Integer/MAX_VALUE)

        ;; concat all runs across all lines, joining lines with single space
        line-strs
        (mapv (fn [{:keys [runs]}]
                (apply str (map run->sentinel-segment runs)))
              lines)]

    (str/replace (str/join " " (remove str/blank? line-strs)) #"\s+" " ")))

(def ^:private max-gap
  "A terminal gap grows by whole columns, so a loose line is justified only by holes between
   its words. A line whose gaps would average wider than this many columns keeps its natural
   spacing and ends ragged instead. At 2, list items in a narrow terminal mixed flush and
   ragged lines; at 5, they showed holes of 4 columns."
  3)

(defn- gap-char?
  "True for a character that the regex class `\\s` matches."
  [^long c]
  (or (== c 32) (and (<= 9 c) (<= c 13))))

(defn- gap-count
  "The number of whitespace runs in `text`."
  ^long [^String text]
  (let [n (.length text)]
    (loop [i 0
           in-gap? false
           gaps 0]

      (if (== i n)
        gaps
        (let [gap? (gap-char? (int (.charAt text i)))]
          (recur (inc i) gap? (if (and gap? (not in-gap?)) (inc gaps) gaps)))))))

(defn- gap-strings
  "The whitespace runs of `text`, in order."
  [^String text]
  (let [n (.length text)]
    (loop [i 0
           start -1
           out (transient [])]

      (cond (== i n) (persistent! (if (neg? start) out (conj! out (.substring text start n))))
            (gap-char? (int (.charAt text i))) (recur (inc i) (if (neg? start) i start) out)
            :else (recur (inc i) -1 (if (neg? start) out (conj! out (.substring text start i))))))))

(defn- gap-end
  "The index after the whitespace run of `text` that starts at `i`."
  ^long [^String text ^long i]
  (let [n (.length text)]
    (loop [j i]
      (if (and (< j n) (gap-char? (int (.charAt text j)))) (recur (inc j)) j))))

(defn- same-words?
  "True when `a` and `b` have the same words in the same order, with a whitespace run at
   the same places. The length of a whitespace run and whitespace at the end do not count.
   Equal to a compare of both texts split at whitespace runs."
  [^String a ^String b]
  (let [na
        (.length a)

        nb
        (.length b)]

    (loop [i
           0

           j
           0]

      (let [i2
            (gap-end a i)

            j2
            (gap-end b j)]

        (cond (and (== i2 na) (== j2 nb)) true
              (or (== i2 na) (== j2 nb)) false
              (not= (> i2 i) (> j2 j)) false
              (== (int (.charAt a i2)) (int (.charAt b j2))) (recur (inc i2) (inc j2))
              :else false)))))

(defn- starts-in-gap? [^String text] (and (pos? (.length text)) (gap-char? (int (.charAt text 0)))))

(defn- ends-in-gap?
  "True when the regex `\\s$` finds a match in `text`: `$` also matches before one line
   terminator at the end."
  [^String text]
  (let [n
        (.length text)

        gap-at?
        (fn [^long i]
          (and (>= i 0) (gap-char? (int (.charAt text i)))))]

    (or (gap-at? (dec n))
        (and (pos? n)
             (contains? #{0x85 0x2028 0x2029} (int (.charAt text (dec n))))
             (gap-at? (- n 2))))))

(defn- widen-gaps
  "`text` with each whitespace run replaced by the next string of `widened`. `gap-i` holds
   the count of strings already used. With `continued-gap?`, the first run continues the
   gap that ended the run before, so it is dropped."
  ^String [^String text widened ^longs gap-i continued-gap?]
  (let [n
        (.length text)

        sb
        (StringBuilder. (+ n 8))]

    (loop [i 0]
      (when (< i n)
        (let [j (gap-end text i)]
          (if (== j i)
            (do (.append sb (.charAt text i)) (recur (inc i)))
            (do (when-not (and (zero? i) continued-gap?)
                  (let [k (aget gap-i 0)]
                    (aset gap-i 0 (inc k))
                    (.append sb
                             ^String
                             (if (< k (count widened)) (nth widened k) (.substring text i j)))))
                (recur j))))))
    (.toString sb)))

(defn- content-text
  "The text of `runs` after the first `prefix-n` runs. Inline code is literal: its spaces
   become no-break spaces, so they belong to a word and never to a gap."
  ^String [runs ^long prefix-n]
  (let [sb (StringBuilder.)]
    (run! (fn [r]
            (let [text (str (:text r))]
              (.append sb
                       (if (contains? (:style r) :code) (str/replace text #"\s" "\u00a0") text))))
          (nthrest runs prefix-n))
    (.toString sb)))

(defn justify-line-runs
  "Full-justify ONE soft-wrapped walker line's `runs` to `width` display columns
   by widening the inter-word whitespace INSIDE its text runs. The styled twin
   of `primitives/justify-line`, run on the IR before the runs are flattened to
   inline sentinels (so PUA style markers can never be counted as text).

   The gap arithmetic is NOT re-implemented here. The line's content text is
   handed to lanterna's `TerminalTextUtils/justifyLine` (through
   `p/justify-line`) and the widened gaps it hands back are copied onto the runs
   in order, so the TUI justifies on the SAME grapheme/EAW-aware column engine
   that measured and wrapped the line — not on a second, subtly different one.

   Only CONTENT gaps stretch: leading structural runs — a list `:marker`
   (`- `, `• `, `1. `) or the pure-whitespace hanging indent of a continuation
   row — keep their exact width, else justification blows a hole right after
   the bullet (`-      foo`). So lanterna is only ever shown the content slice,
   justified to `width` MINUS that prefix.

   The runs come back untouched when there is nothing to stretch (no gap, or no
   slack because an over-wide atom was force-fit past `width`), when the line is
   not ALREADY near-full (at `slack >= gap-count` every single gap would grow by
   at least a column, which is the river, not justification — lanterna itself
   has no such cap, that policy is ours), and whenever the justified text is not
   word-for-word the text we sent. Inline code is literal: its spaces belong to a
   word, never to a gap, so they keep their exact width.

   `full?` lifts that near-full cap for a line that `prose-wrap-runs` broke:
   Justice stretches every such line flush to both margins, and user requests
   render with that policy, up to `max-gap` columns per gap on average.

   This is the ONE justifier in the TUI: `components` routes both its plain and
   its styled rows through it (a plain string is a single run), so no surface
   keeps a second copy of the gap arithmetic."
  ([runs ^long width] (justify-line-runs runs width false))
  ([runs ^long width full?]
   (let [prefix-n
         (count (take-while (fn [r]
                              (or (contains? (:style r) :marker)
                                  (contains? (:style r) :quote)
                                  (str/blank? (str (:text r)))))
                            runs))

         ;; Most lines have no slack, or too much of it. A large output has thousands of
         ;; lines, so find that before the text of the line is built.
         slack
         (- width
            (long (reduce (fn [^long acc r]
                            (+ acc (run-width r)))
                          0
                          runs)))

         text
         (when (pos? slack) (content-text runs prefix-n))

         gap-n
         (if text (gap-count text) 0)

         stretched
         (when (and (pos? gap-n)
                    (if full? (<= slack (* (dec (long max-gap)) gap-n)) (< slack gap-n)))
           (p/justify-line text (- width (long (reduce + 0 (map run-width (take prefix-n runs)))))))

         widened
         (when stretched (gap-strings stretched))]

     (if (or (nil? stretched) (not= (count widened) gap-n) (not (same-words? text stretched)))
       runs
       (let [gap-i
             (long-array 1)

             ^booleans previous-ended-in-gap?
             (boolean-array 1)]

         (into []
               (map-indexed
                 (fn [^long i r]
                   (cond (< i prefix-n) r
                         (contains? (:style r) :code) (do (aset previous-ended-in-gap? 0 false) r)
                         :else (let [^String t
                                     (str (:text r))

                                     widened-t
                                     (widen-gaps t
                                                 widened
                                                 gap-i
                                                 (and (aget previous-ended-in-gap? 0)
                                                      (starts-in-gap? t)))]

                                 (when (pos? (.length t))
                                   (aset previous-ended-in-gap? 0 (boolean (ends-in-gap? t))))
                                 (assoc r :text widened-t)))))
               runs))))))

(defn- fold-long-line
  [width {:keys [runs] :as line}]
  (let [text (apply str (map :text runs))
        parts (p/fold-cols text width)]
    (if (next parts)
      (let [ranges (source-run-ranges runs)
            ends (reductions + 0 (map count parts))]
        (map (fn [start end]
               (assoc (dissoc line :wrap? :optimized?) :runs (slice-source-runs ranges start end)))
             ends
             (rest ends)))
      [line])))

(defn ast->entries
  "Drop-in replacement for the legacy `render/markdown->entries`.
   Returns a vector of `{:line :meta}` maps where `:line` is the
   sentinel-prefixed string the bubble painter consumes, and `:meta`
   is per-line click-region metadata. `nil` `:meta` for ordinary content
   lines.

   `:mode` selects the marker set:
     `:answer`   (default) — answer-zone PUA chars (answer-bg paint)
     `:thinking` — thinking-zone PUA chars (iter-header-bg + italic)
     `:channel`  — in-place channel/tool IR; plain paragraphs use no
                   background marker, structural rows keep explicit styling

   `:justify?` defaults to true: near-full soft-wrapped prose lines gain restrained
   inter-word spacing. Set false to keep them ragged-right. Paragraph endings,
   explicit breaks, headings, tables and literal code are never stretched.

   `:full-justify? true` stretches every soft line the paragraph optimizer broke
   flush to both margins, the spacing Justice itself renders. Unoptimized
   fallback lines keep the near-full rule.

   `:window-start` / `:window-num` render a visible slice through the same
   justification path as the full projection.

   `:fold-long-lines? true` folds long rows at grapheme bounds.

   `:code-spacing? false` suppresses generated code margins and padding for
   content inside an existing band. Literal blank source lines are preserved.

   This is the IR-side analogue of `markdown->entries`. Every
   bubble rendering path that used to parse the rendered markdown
   back into entries should call this directly on the canonical IR
   — no markdown round-trip."
  ([ir width] (ast->entries ir width nil))
  ([ir width opts]
   (let [tail-n
         (:tail-lines opts)

         lines
         (cond
           (some? (:window-start opts))
           (ast->lines-window ir width (long (:window-start opts)) (long (:window-num opts)) opts)
           tail-n (ast->lines-tail ir width (long tail-n) opts)
           :else (ast->lines ir width opts))

         lines
         (if (:fold-long-lines? opts) (mapcat #(fold-long-line width %) lines) lines)

         justify?
         (not (false? (:justify? opts)))

         full-justify?
         (boolean (:full-justify? opts))

         ms
         (marker-set-for (:mode opts))]

     (mapv (fn [{:keys [runs block-tag block-level meta wrap? optimized?]}]
             (let [runs
                   (if (and justify? wrap? (contains? #{:p :ul :ol :quote} block-tag))
                     (justify-line-runs runs (long width) (boolean (and full-justify? optimized?)))
                     runs)

                   links
                   (line-link-spans runs)]

               {:line (str (block-marker-for ms block-tag block-level)
                           (line-body-sentinels block-tag runs))
                :meta (if links (assoc (or meta {}) :links links) meta)}))
           lines))))
