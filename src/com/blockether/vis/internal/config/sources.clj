(ns com.blockether.vis.internal.config.sources
  "The configuration tiers that a session can read."
  (:require [clojure.string :as str]))

(def config-sources
  "Configuration tiers a session can read: `~/.vis` (global) and the workspace (project)."
  #{"global" "project"})

(def ^:dynamic *config-sources*
  "Configuration tiers the current session reads, a subset of `config-sources`. Nil
   reads every tier. Bound from the session environment beside the workspace root.
   Provider and sign-in settings in `~/.vis` load in every case."
  nil)

(defn source-enabled?
  "True when the current session reads configuration tier `tier`."
  [tier]
  (or (nil? *config-sources*) (contains? *config-sources* tier)))

(defn normalize-config-sources
  "Validate a tier collection. Return nil for every tier, else the set of tiers.
   Throw a 400 error for an unknown tier."
  [sources]
  (when (some? sources)
    (let [chosen
          (set (map str sources))

          unknown
          (remove config-sources chosen)]

      (when (seq unknown)
        (throw (ex-info (str "Unknown configuration source: "
                             (str/join ", " (sort unknown))
                             ". Use global or project.")
                        {:status 400 :type :config/unknown-source :sources (vec (sort unknown))})))
      (when-not (= chosen config-sources) chosen))))
