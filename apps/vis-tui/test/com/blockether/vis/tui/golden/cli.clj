(ns com.blockether.vis.tui.golden.cli
  "Export the help text of the terminal client."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [com.blockether.vis.tui.main :as main]))

(defn export! [out-dir]
  (let [file (io/file out-dir "help.txt")]
    (io/make-parents file)
    (spit file (str (str/join "\n" @#'main/help-text) "\n")))
  1)
