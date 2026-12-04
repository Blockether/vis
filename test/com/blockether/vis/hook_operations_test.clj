(ns com.blockether.vis.hook-operations-test
  "Every op hook in the shipped examples and the manual names an operation that can run."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [com.blockether.vis.internal.extension.core :as extension]
            [com.blockether.vis.internal.util :as util]
            [lazytest.core :refer [defdescribe expect it]]))

(def ^:private hook-call
  ;; `op="py3"`, `op=["py3" "bash"]` and `op=STEPS`, the shapes a declaration uses.
  #"ext\.hook\(\s*[^)]*?op\s*=\s*(\[[^\]]*\]|\"[^\"]*\"|[A-Za-z_][A-Za-z0-9_]*)")

(def ^:private constant-list
  ;; A module-level name that holds operation names: `STEPS = ["py3"]`.
  #"(?m)^([A-Za-z_][A-Za-z0-9_]*)\s*=\s*\[([^\]]*)\]")

(defn- quoted
  "The string literals of `text`, in order."
  [^String text]
  (mapv second (re-seq #"\"([^\"]*)\"" text)))

(defn- op-names
  "The operation names of every hook declaration in `text`. A name that the file
   assigns to a list resolves to that list, so one constant names every operation
   that the hooks of the file cover."
  [^String text]
  (let [constants (into {}
                        (for [[_ name body] (re-seq constant-list text)]
                          [name (quoted body)]))]
    (into []
          (mapcat (fn [[_ form]]
                    (cond (str/starts-with? form "\"") [(subs form 1 (dec (count form)))]
                          (str/starts-with? form "[") (quoted form)
                          (contains? constants form) (get constants form)
                          :else [form])))
          (re-seq hook-call text))))

(defn- reachable-ops
  "Every name that an op hook of `text` can match: a host operation, a gate, or a
   tool that the same file declares."
  [^String text]
  (let [unqualified (fn [op] (str/replace (str op) #"^:" ""))]
    (set (concat (map unqualified extension/host-operations)
                 (map unqualified (keys extension/gate-ops))
                 (vals extension/gate-ops)
                 (map second (re-seq #"@ext\.method[^\n]*\n\s*def\s+(\w+)" text))
                 (map second (re-seq #"ext\.tool\(\s*(\w+)" text))))))

(defn- door-pattern?
  "True when the engine's own validator takes `name` for a tool of a door or of a
   host operation, such as `linear.search`, `linear.*` or `*.watch`. That validator
   is `unmatched-op-hooks` (`extension/core.clj:3443`): it asks `util/glob-under?`
   of the first name of each handle (`handle?`, `extension/core.clj:3486`), and its
   `scoped?` (`extension/core.clj:3501`) bounds the shape of a name, so a leading
   wildcard is a pattern and a leading dot names nothing. The extensions that own
   the doors are not loaded here, so the root is the name's own first part."
  [^String name]
  (boolean
    (and (or (str/includes? name ".") (str/includes? name "*"))
         (re-matches #"[a-z*][a-z0-9_*]*(\..+)?" name)
         (util/glob-under? (str (first (str/split name #"[.*]" 2)) ".") name))))

(defn- documents
  "Every file a reader copies a hook declaration from: the examples and the manual."
  []
  (for [root ["examples" "resources/vis-docs"]
        ^java.io.File file (file-seq (io/file root))
        :when (and (.isFile file)
                   (or (str/ends-with? (.getName file) ".py")
                       (str/ends-with? (.getName file) ".md")))]
    file))

(defdescribe op-hook-operations-test
  (it "names an operation that a hook can receive"
      (let [hooks (into {}
                        (for [^java.io.File file (documents)
                              :let [text (slurp file)
                                    names (op-names text)]
                              :when (seq names)]
                          [file {:names names
                                 :ops (reachable-ops text)}]))]
        (expect (seq hooks) "no hook declaration was found, so nothing was checked")
        (doseq [[file {:keys [names ops]}] hooks
                name names]
          (expect (or (contains? ops name) (door-pattern? name))
                  (str file ": the hook names `" name "`, which is no operation")))))
  (it "reads a name from a list constant and accepts only a name the engine matches"
      ;; Regression: the check accepted any name with a dot, so a malformed
      ;; `STEPS = ["py3", "."]` passed, and a prefix guard then rejected the
      ;; leading wildcard that the engine runs (`extension/core_test.clj` `ptn.*`
      ;; and `*.watch`).
      (expect (= ["py3" "bash"]
                 (op-names
                   (str "STEPS = [\"py3\", \"bash\"]\n" "ext.hook(when=\"before\", op=STEPS)"))))
      (expect (door-pattern? "linear.search"))
      (expect (door-pattern? "linear.*"))
      (expect (door-pattern? "*.watch"))
      (expect (door-pattern? "li*"))
      (expect (not (door-pattern? ".")))
      (expect (not (door-pattern? ".search")))
      (expect (not (door-pattern? "linear.")))
      (expect (not (door-pattern? "py3")))))
