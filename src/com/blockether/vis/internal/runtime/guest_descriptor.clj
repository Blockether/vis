(ns com.blockether.vis.internal.runtime.guest-descriptor
  "Read the JSON descriptors for guest languages."
  (:require [charred.api :as json]
            [clojure.java.io :as io]))

(defn- read-descriptor
  [language]
  (when-let [resource (and language (io/resource (str "vis-guest/" (name language) ".json")))]
    (json/read-json (slurp resource))))

(def descriptor
  "A language descriptor with string keys, or nil if it does not exist."
  (memoize read-descriptor))
