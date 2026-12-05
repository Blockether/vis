(ns com.blockether.vis.compat.compiled-extensions
  "Maintenance bridge for compiled extensions. N5s removes this bridge."
  (:require [com.blockether.vis.compat.guest-names :as guest-names]
            [com.blockether.vis.compat.legacy-display :as legacy-display]
            [com.blockether.vis.compat.legacy-entry-files :as legacy-files]
            [com.blockether.vis.internal.channel.form :as form]
            [com.blockether.vis.internal.foundation.mcp.core :as mcp]
            [com.blockether.vis.internal.extension.core :as extension]
            [com.blockether.vis.internal.python.env :as env]
            [com.blockether.vis.internal.python.extensions :as extensions]
            [com.blockether.vis.internal.python.host :as host]
            [com.blockether.vis.compat.extension-tests :as test-runner]
            [com.blockether.vis.internal.runtime.guest :as guest]
            [com.blockether.vis.internal.runtime.maintenance :as maintenance]
            [com.blockether.vis.internal.loop.environment :as environment]))

(defn install-maintenance!
  "Bind maintenance services for the compiled extension catalog."
  []
  (form/install-legacy-source-formatter! #'legacy-display/format-source)
  (mcp/install-reserved-server-names! guest-names/words)
  (extensions/add-change-listener! ::environment/reseat-legacy-extensions
    #'environment/reseat-legacy-extensions!)
  (maintenance/install!
    (merge (env/compatibility-services)
           {:evals #'extensions/evals-call
            :load-catalog #'extensions/ensure-python-extensions-loaded!
            :loaded #'extensions/loaded-python-extensions
            :load-failures #'extensions/load-failures
            :legacy-entry #'extensions/legacy-entry
             :legacy-loose-files #'legacy-files/loose-files
             :legacy-glob-files #'legacy-files/glob-files
            :catalog-prompt? (fn [ext]
                               (and (not (:ext/declared-prompt? ext))
                                     (some #{(-> #'extensions/legacy-entry meta :ns ns-name)}
                                           (extension/ext-source-nses ext))))
            :prepare-project #'extensions/prepare-project!
            :project-ready? #'extensions/project-ready?
            :drives-owned-view? #'extensions/drives-owned-view?
            :reload #'extensions/reload-python-extensions!})))

(defn install!
  "Bind maintenance services and connect the compiled extension callbacks."
  []
  (env/install-extension-hooks! {:net-probe-report #'extensions/net-probe-report
                                 :close-session-contexts! #'extensions/close-session-contexts!})
  (host/install-page-handlers! #'guest/python-page-result #'guest/python-page-call)
  (extensions/install-test-slash! #'test-runner/test-slash)
  (install-maintenance!))
