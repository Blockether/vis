(ns com.blockether.vis.internal.extension.entry-files
  "Expand configured extension globs without reading or running source."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [com.blockether.vis.internal.paths :as paths])
  (:import [java.io File]))

(set! *warn-on-reflection* true)

(defn expand-entry-glob
  "Expand one glob `pattern` segment by segment (#399), in name order. A hidden name
   matches only a segment that starts with `.`, and `**` is refused. Returns the
   existing files and directories that match."
  [pattern]
  (let [file
        (io/file (paths/expand-home pattern))

        matcher-of
        (fn [segment]
          (when (str/includes? segment "**")
            (throw (ex-info
                     (str "Extension glob `" pattern "` uses `**`; name each directory level")
                     {:pattern pattern})))
          (.getPathMatcher (java.nio.file.FileSystems/getDefault) (str "glob:" segment)))]

    (reduce (fn [found segment]
              (if-not (re-find #"[*?\[]" segment)
                (filterv #(.exists ^File %) (map #(io/file ^File % ^String segment) found))
                (let [^java.nio.file.PathMatcher matcher
                      (matcher-of segment)

                      hidden?
                      (str/starts-with? segment ".")]

                  (vec (for [^File dir
                             found

                             :when (.isDirectory dir)
                             ^File child
                             (sort-by #(.getName ^File %) (.listFiles dir))

                             :let [n
                                   (.getName child)]
                             :when (and (or hidden? (not (str/starts-with? n ".")))
                                        (.matches matcher (.toPath (io/file n))))]

                         child)))))
            [(if (.isAbsolute file) (io/file "/") (io/file "."))]
            (remove str/blank? (str/split (.getPath file) #"/")))))
