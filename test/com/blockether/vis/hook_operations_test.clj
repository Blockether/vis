(ns com.blockether.vis.hook-operations-test
  "Every op hook in the shipped examples and manual names an operation that can run."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [com.blockether.vis.internal.extension.core :as extension]
            [lazytest.core :refer [defdescribe expect it]]))

(def ^:private op-hook
  ;; `op="py3"` and `op=["patch", "py3"]`, the two shapes a hook declaration uses.
  #"op=\s*(?:\[([^\]]*)\]|\"([^\"]*)\")")

(def ^:private tool-declaration
  #"ext\.tool\(\s*(\w+)")

(defn- documents
  "Every file a reader copies a hook declaration from: the examples and the manual."
  []
  (for [root ["examples" "resources/vis-docs"]
        ^java.io.File file (file-seq (io/file root))
        :when (and (.isFile file)
                   (or (str/ends-with? (.getName file) ".py")
                       (str/ends-with? (.getName file) ".md")))]
    file))

(defn- op-names
  "The operation names of every hook declaration in `text`."
  [^String text]
  (for [[_ vector one] (re-seq op-hook text)
        name (if vector (re-seq #"\"([^\"]*)\"" vector) [nil one])
        :let [name (if (string? name) name (second name))]
        :when (not (str/blank? name))]
    (str/replace name ":" "")))

(defdescribe op-hook-operations-test
  (it "names an operation that a hook can receive"
      (let [host-ops (set (map #(str/replace (str %) ":" "") extension/host-operations))
            files (documents)
            hooks (into {} (for [^java.io.File file files
                                 :let [text (slurp file)
                                       names (vec (op-names text))]
                                 :when (seq names)]
                             [file {:names names
                                    :tools (set (map second (re-seq tool-declaration text)))}]))]
        (expect (seq hooks) "no hook declaration was found, so nothing was checked")
        (doseq [[file {:keys [names tools]}] hooks
                name names]
          ;; A hook matches either the Python block or a tool of the session, and
          ;; a name that matches nothing only gives a `doctor` warning.
          (expect (or (contains? host-ops name) (contains? tools name))
                  (str file ": the hook names `" name "`, which is no operation"))))))
