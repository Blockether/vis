(ns com.blockether.vis.internal.foundation.shim-file
  (:require [com.blockether.vis.internal.extension.core :as extension]))

(def vis-extension
  (extension/extension
    {:ext/name "foundation-shim-file"
     :ext/description "Show numbered file lines and edit exact text in the Python sandbox."
     :ext/version "0.1.0"
     :ext/author "Blockether"
     :ext/owner "vis"
     :ext/license "Apache-2.0"
     :ext/kind "foundation"
     :ext/sandbox-shims
     [{:shim/name "file" :shim/globals ["show" "edit"] :shim/source "vis-host-python/file.py"}]}))

(defn register! [] (extension/register-extension! vis-extension))
