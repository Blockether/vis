(ns com.blockether.vis.internal.foundation.shim-file
  (:require [com.blockether.vis.internal.extension.core :as extension]
            [com.blockether.vis.internal.runtime.guest :as guest]
            [com.blockether.vis.internal.runtime.guest-docs :as guest-docs]))

(defn- file-call
  [{:strs [tool args kwargs]}]
  (when-not (#{"show" "edit"} tool)
    (throw (ex-info "Unknown file operation." {})))
  (apply (guest/handler {:environment extension/*current-environment*
                         :language :python} tool)
         (cond-> args kwargs (conj kwargs))))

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
