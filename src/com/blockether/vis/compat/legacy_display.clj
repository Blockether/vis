(ns com.blockether.vis.compat.legacy-display
  "Format old display rows without a block language. Cache the result because
   a row can appear in the live trace and again in a replay."
  (:require [clojure.core.memoize :as memo]
            [clojure.string :as str])
  (:import (com.blockether.vis.python PythonFormatter)))

(def ^:private format*
  ;; LRU-bounded so a long session's distinct code blocks can't grow unbounded.
  (memo/lru (fn [^String code]
              (PythonFormatter/format code))
            :lru/threshold
            1024))

(defn format-source
  "Format `code` the way `ruff format` does (cached). nil/blank -> \"\". Never
   throws — falls back to the verbatim source when the code can't be formatted."
  ^String [code]
  (let [s (str code)]
    (if (str/blank? s) "" (format* s))))
