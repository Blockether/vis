(ns com.blockether.vis.tui.golden.tuidiff-keys-ask
  "Start an isolated gateway for the Ask keyboard checks."
  (:require [clojure.java.io :as io]
            [com.blockether.vis.internal.gateway.server :as gateway]
            [com.blockether.vis.internal.view.core :as view]
            [com.blockether.vis.tui.golden.tuidiff]))

(def ^:private sid "c55b6250-1526-4b99-88a5-45eb99d89f51")

(defn -main [port root]
  (when-not (seq (System/getenv "VIS_HOME"))
    (throw (ex-info "Set VIS_HOME to an empty temporary folder" {})))
  (@(requiring-resolve 'com.blockether.vis.tui.golden.tuidiff/seed!)
   (.getCanonicalPath (io/file root)))
  (let [{:keys [host port]} (gateway/start! {:port (parse-long port)})
        answer (view/start-input! {:id "require-report" :title "Prepare report"
                                   :session-id sid :timeout-ms 300000
                                   :nodes [{:id "subject" :type :plaintext :label "Subject"
                                            :is-required true}
                                           {:id "notes" :type :multiline :label "Notes"}]})]
    (println (str "Gateway ready at http://" host ":" port))
    (flush)
    (when (:is-submitted @(:promise answer))
      (view/start-input! {:id "optional-signoff" :title "Optional sign-off"
                          :session-id sid :timeout-ms 300000
                          :nodes [{:id "note" :type :plaintext :label "Note"}]}))
    @(promise)))
