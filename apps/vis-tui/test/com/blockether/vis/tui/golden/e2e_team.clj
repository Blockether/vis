(ns com.blockether.vis.tui.golden.e2e-team
  "Capture the production terminal client for the team and live view scenarios."
  (:require [clojure.java.io :as io]
            [clojure.java.shell :as shell]
            [clojure.string :as str])
  (:import [java.io File]
           [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]))

(defn- capture!
  [root mode theme size]
  (let [^File staging
        (.toFile (Files/createTempDirectory "tuidiff-team" (make-array FileAttribute 0)))

        [cols rows]
        (when size (str/split size #"x"))

        ^File out
        (cond-> (io/file root mode theme)
          size
          (io/file size))

        env
        (cond-> (into {} (System/getenv))
          size
          (assoc "TUIDIFF_COLS"
            cols "TUIDIFF_ROWS"
            rows))]

    (try (let [{:keys [exit] :as result}
               (shell/sh "../vis-tui-rs/e2e/reference.sh" mode theme (.getPath staging) :env env)]
           (when-not (zero? (long exit))
             (throw (ex-info "Reference capture failed"
                             (assoc result
                               :mode mode
                               :theme theme
                               :size size)))))
         (.mkdirs out)
         (let [captures (filter #(re-find #"\.(json|txt)$" (.getName ^File %))
                                (.listFiles staging))]
           (doseq [file captures]
             (io/copy file (io/file out (.getName ^File file))))
           (count (filter #(str/ends-with? (.getName ^File %) ".json") captures)))
         (finally (doseq [file (reverse (file-seq staging))]
                    (io/delete-file file true))))))

(defn export!
  "Export the team scenarios beside the baseline PTY captures. Run from apps/vis-tui."
  [out-dir]
  (let [root (io/file (.getParentFile (.getAbsoluteFile (io/file out-dir))) "e2e")]
    (reduce +
            (for [theme ["dark" "light"]
                  [mode size] [["team-dock" nil] ["live-canvas" nil] ["live-motion" nil]
                               ["team-navigation" "120x40"] ["team-navigation" "80x24"]]]

              (capture! root mode theme size)))))
