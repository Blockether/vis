(ns com.blockether.vis.internal.channel.header
  "Read Vis session IDs from text."
  (:require [clojure.string :as str]))

(def session-id-marker-prefix
  "Prefix that channels put before a session ID when they copy it."
  "vis_session_id#")

(defn unmark-session-id
  "Return the bare ID from a `vis_session_id#…` marker. Ignore case in the marker.
   Trim other strings and return non-string values unchanged."
  [value]
  (if (string? value)
    (let [trimmed (str/trim value)]
      (if (str/starts-with? (str/lower-case trimmed) session-id-marker-prefix)
        (subs trimmed (count session-id-marker-prefix))
        trimmed))
    value))
