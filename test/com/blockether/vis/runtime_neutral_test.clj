(ns com.blockether.vis.runtime-neutral-test
  "Ratchet for the runtime-neutral rule. The gateway and the shared contract must not
   know a concrete runtime: that knowledge lives in the runtime. The baseline records
   the present debt. A count can go down, never up. A file named for a runtime is not
   counted, because it moves to its runtime as one unit, but no new one can appear."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [lazytest.core :refer [defdescribe expect it]])
  (:import [java.io File]))

(def ^:private baseline-file "test/resources/runtime-neutral-baseline.edn")

(def ^:private roots
  "The neutral code and data, with the file names that count."
  [["src/com/blockether/vis/internal" #"\.cljc?$"]
   ["packages/vis-contract/resources" #"\.json$"]
   ["packages/vis-contract/src" #"\.cljc?$"]])

(def ^:private runtime-word #"(?i)babashka|bb\.edn|python|pyproject")

(def ^:private runtime-name #"(?i)python|babashka")

(defn- scan
  "The files named for a runtime, and the word count of each other file."
  []
  (let [paths (for [[root suffix] roots
                    ^File file (file-seq (io/file root))
                    :when (and (.isFile file) (re-find suffix (.getName file)))]
                (str/replace (.getPath file) File/separator "/"))
        named (filter #(re-find runtime-name %) paths)]
    {:runtime-files (vec (sort named))
     :files (into (sorted-map)
                  (for [path (remove (set named) paths)
                        :let [n (count (re-seq runtime-word (slurp path :encoding "UTF-8")))]
                        :when (pos? n)]
                    [path n]))}))

(defn- baseline
  []
  (edn/read-string (slurp baseline-file :encoding "UTF-8")))

(defn- new-runtime-files
  [allowed present]
  (vec (remove (set allowed) present)))

(defn regenerate!
  "Record the present state after a move or a removal. Refuses a higher total and a
   new file named for a runtime."
  []
  (let [{:keys [runtime-files files]} (scan)
        total (reduce + (vals files))
        allowed (baseline)
        added (new-runtime-files (:runtime-files allowed) runtime-files)]
    (when (or (> total (:total allowed)) (seq added))
      (throw (ex-info "The runtime-neutral baseline cannot go up."
                      {:total total :allowed (:total allowed) :new-runtime-files added})))
    (spit baseline-file
          (str "{:total " total
               "\n :runtime-files\n [" (str/join "\n  " (map pr-str runtime-files)) "]"
               "\n :files\n {" (str/join "\n  " (map (fn [[path n]] (str (pr-str path) " " n)) files))
               "}}\n")
          :encoding "UTF-8")))

(def ^:private rule
  (str "Knowledge of one runtime lives in that runtime, not in the gateway or in "
       "packages/vis-contract. Use the neutral runtime interface. After a move or a "
       "removal inside these roots, run regenerate!.\n"))

(defdescribe runtime-neutral-ratchet-test
  (it "no gateway or contract file adds knowledge of a concrete runtime"
      (let [allowed (baseline)
            offenders (for [[path n] (:files (scan))
                            :let [limit (get-in allowed [:files path] 0)]
                            :when (> n limit)]
                        (str path ": " n " > " limit))]
        (expect (= (:total allowed) (reduce + (vals (:files allowed)))))
        (expect (empty? offenders) (str rule (str/join "\n" offenders)))))
  (it "no new gateway or contract file is named for a runtime"
      (let [added (new-runtime-files (:runtime-files (baseline)) (:runtime-files (scan)))]
        (expect (empty? added) (str rule (str/join "\n" added))))))
