(ns com.blockether.vis.internal.persistance.migration-progress
  "Report progress during the store open, without loading the backend in the gateway.")

(def ^:dynamic *report!*
  "Optional callback. Progress describes committed work only."
  (constantly nil))
