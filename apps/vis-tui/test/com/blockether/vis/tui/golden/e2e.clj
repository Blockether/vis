(ns com.blockether.vis.tui.golden.e2e
  "Capture the production terminal client against recorded gateway worlds."
  (:require [clojure.java.io :as io]
            [clojure.java.shell :as shell]
            [clojure.string :as str])
  (:import [java.io File]
           [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]))

(defn export!
  "Capture the production TUI in both themes."
  [out-dir]
  (transduce
    (map
      (fn [theme]
        (let [staging
              (.toFile (Files/createTempDirectory "tuidiff-export" (make-array FileAttribute 0)))

              out
              (io/file out-dir theme)]

          (try (doseq [mode ["empty" "session"]]
                 (let [{:keys [exit] :as result}
                       (shell/sh "../vis-tui-rs/e2e/reference.sh" mode theme (.getPath staging))]
                   (when-not (zero? (long exit))
                     (throw (ex-info "Reference capture failed"
                                     (assoc result
                                       :mode mode
                                       :theme theme))))))
               (.mkdirs out)
               (let [captures (filter #(re-find #"\.(json|txt)$" (.getName ^File %))
                                      (.listFiles staging))]
                 (doseq [file captures]
                   (io/copy file (io/file out (.getName file))))
                 (count (filter #(str/ends-with? (.getName ^File %) ".json") captures)))
               (finally (doseq [file (reverse (file-seq staging))]
                          (io/delete-file file true)))))))
    +
    ["dark" "light"]))
