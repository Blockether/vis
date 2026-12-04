(ns com.blockether.vis.internal.foundation.shim-file
  (:require [com.blockether.vis.internal.extension.core :as extension]
            [com.blockether.vis.internal.runtime.guest-docs :as guest-docs]
            [com.blockether.vis.internal.runtime.guest-file :as guest-file]))

(defn- file-call
  [{:strs [tool args kwargs]}]
  (let [[path & values]
        (cond-> args
          kwargs
          (conj kwargs))

        env
        extension/*current-environment*]

    (try (case tool
           "show"
           (let [[start end opts] values]
             (if (map? start)
               (guest-file/show! env path (get start "start" 1) (get start "end") start)
               (guest-file/show! env path (if (seq values) start 1) end opts)))

           "edit"
           (let [[old new] values]
             (dissoc (guest-file/edit! env path old new) "__vis_print__"))

           (throw (ex-info "Unknown file operation." {})))
         (catch clojure.lang.ExceptionInfo e
           (let [{:keys [file/error-type file/error-reason]} (ex-data e)]
             (if error-type
               {"__vis_file_error__" (cond-> {"kind" error-type "message" (ex-message e)}
                                      error-reason (assoc "reason" error-reason))}
               (throw e)))))))

(def vis-extension
  (extension/extension
    {:ext/name "foundation-shim-file"
     :ext/description (str (guest-docs/shim-summary "show") " " (guest-docs/shim-summary "edit"))
     :ext/version "0.1.0"
     :ext/author "Blockether"
     :ext/owner "vis"
     :ext/license "Apache-2.0"
     :ext/kind "foundation"
     :ext/sandbox-shims
     [{:shim/name "file"
       :shim/globals ["show" "edit"]
       :shim/bindings {"__vis_file_call__" file-call}
       :shim/source "vis-host-python/file.py"}]}))

(defn register! [] (extension/register-extension! vis-extension))
