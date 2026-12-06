(ns com.blockether.vis.tui.golden.theme
  (:require [charred.api :as json]
            [clojure.java.io :as io]
            [com.blockether.vis.tui.shared-theme :as theme]))

(defn- export-theme
  [value]
  (-> value
      (update :mode name)
      (update :palette (fn [palette]
                         (into (sorted-map)
                               (map (fn [[role rgb]] [(name role) (apply format "#%02x%02x%02x" rgb)]))
                               palette)))))

(defn export!
  "Write the full token table for each built-in theme. Return the number of tables."
  [out-dir]
  (doseq [[id value] theme/built-in-themes]
    (let [file (io/file out-dir (str id ".json"))]
      (io/make-parents file)
      (spit file (str (json/write-json-str (export-theme value)) "\n"))))
  (count theme/built-in-themes))
