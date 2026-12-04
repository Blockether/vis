;; Run from the Vis root. The runtime package ships the generated source.
(require '[com.blockether.vis.internal.runtime.guest-ui :as ui])

(spit "packages/vis-runtime-babashka/extension_ui.bb"
      (str ";; Generated from the view schema.\n"
           "(ns vis (:require [vis.extension :as extension] [cheshire.core]))\n"
           "(defn call [surface op opts] (if (= surface \"guest_media\") (extension/ui-media! op opts) (throw (ex-info \"Unknown UI operation.\" {}))))\n"
           (ui/clojure-source)))
