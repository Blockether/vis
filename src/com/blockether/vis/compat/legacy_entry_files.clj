(ns com.blockether.vis.compat.legacy-entry-files
  "File names and glob expansion for the old extension catalog. Never read or run source."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [com.blockether.vis.internal.extension.entry-files :as entries])
  (:import [java.io File]))

(set! *warn-on-reflection* true)

(defn test-file?
  "A `test_*.py` or `*_test.py` module is not an extension entry."
  [^File f]
  (let [n (.getName f)]
    (and (str/ends-with? n ".py") (or (str/starts-with? n "test_") (str/ends-with? n "_test.py")))))

(defn loose-entry?
  "Return true for a loose source file name, not a test."
  [^File file]
  (and (str/ends-with? (.getName file) ".py") (not (test-file? file))))

(defn managed-entry
  "Find the source file under the active legacy directory."
  [directory name]
  (let [file (io/file directory name "current" "extension.py")]
    (when (.isFile file) file)))

(def ^:no-doc expand-entry-glob entries/expand-entry-glob)

(defn glob-entry-file
  "The extension entry of one glob match: a non-test `.py` file, the `extension.py`
   of a package directory, or the `current/extension.py` of an installed package."
  ^File [^File f]
  (cond (.isFile f) (when (loose-entry? f) f)
        (.isDirectory f) (some #(when (.isFile ^File %) %)
                               [(io/file f "extension.py") (io/file f "current" "extension.py")])
        :else nil))

(defn loose-files
  "List the top-level source files that the old catalog can see."
  [directory]
  (->> (.listFiles (io/file directory))
       (filter (fn [^File file]
                 (and (not (str/starts-with? (.getName file) "."))
                      (loose-entry? file)
                      (or (.isFile file)
                           (java.nio.file.Files/isSymbolicLink (.toPath file))))))
       (sort-by #(.getName ^File %))
       vec))

(defn glob-files
  "List the entry files that match one configured pattern."
  [source]
  (into [] (keep glob-entry-file) (expand-entry-glob source)))
