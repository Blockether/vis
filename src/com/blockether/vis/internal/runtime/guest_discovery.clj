(ns com.blockether.vis.internal.runtime.guest-discovery
  "Presentation of discovery results."
  (:require [clojure.string :as str]))

(defn apropos-reply
  "Keep the ranked rows as data and add the text that the guest can display."
  [rows]
  (let [lines (mapv (fn [{:strs [kind name body]}]
                      (str kind " " name " — " body))
                    rows)]
    {"value" rows
     "row_displays" lines
     "__vis_display__" (if (seq lines) (str/join "\n" lines) "apropos: no matches")}))
