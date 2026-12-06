(ns com.blockether.vis.tui.golden.e2e
  "Capture the production terminal client against recorded gateway worlds."
  (:require [clojure.java.io :as io]
            [clojure.java.shell :as shell]
            [clojure.string :as str])
  (:import [java.io File]
           [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]))

(defn- capture!
  "Run `capture` in an empty staging directory. Copy only the terminal frames."
  [out capture]
  (let [staging (.toFile (Files/createTempDirectory "tuidiff-export" (make-array FileAttribute 0)))]
    (try (capture (.getPath staging))
         (.mkdirs ^File out)
         (let [captures (filter #(re-find #"\.(json|txt)$" (.getName ^File %))
                                (.listFiles staging))]
           (doseq [file captures]
             (io/copy file (io/file out (.getName ^File file))))
           (count (filter #(str/ends-with? (.getName ^File %) ".json") captures)))
         (finally (doseq [file (reverse (file-seq staging))]
                    (io/delete-file file true))))))

(defn- require-success!
  [{:keys [exit] :as result} context]
  (when-not (zero? (long exit))
    (throw (ex-info "Reference capture failed" (merge result context)))))

(defn- baseline! [out theme]
  (capture! (io/file out theme)
            (fn [staging]
              (doseq [mode ["empty" "session"]]
                (require-success!
                  (shell/sh "../vis-tui-rs/e2e/reference.sh" mode theme staging)
                  {:mode mode :theme theme})))))

(defn- turn! [out theme cols rows scene]
  (let [size (str cols "-" rows)
        env (assoc (into {} (System/getenv))
                   "TUIDIFF_COLS" (str cols)
                   "TUIDIFF_ROWS" (str rows))]
    (capture! (io/file out "turn" size theme scene)
              (fn [staging]
                (require-success!
                  (shell/sh "../vis-tui-rs/e2e/turn.sh" "reference" scene theme staging :env env)
                  {:scene scene :size size :theme theme})))))

(defn export!
  "Capture the production TUI in both themes and the turn scenes in both sizes."
  [out-dir]
  (let [themes ["dark" "light"]]
    (+ (reduce + (map #(baseline! out-dir %) themes))
       (reduce + (for [[cols rows] [[120 40] [80 24]]
                       theme themes
                       scene ["turn-stream" "turn-stop" "turn-ctrl-c"]]
                   (turn! out-dir theme cols rows scene))))))
