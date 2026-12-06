(ns com.blockether.vis.tui.golden.tuidiff-keys-apps
  "Start an isolated gateway for the session app keyboard checks."
  (:require [clojure.java.io :as io]
            [com.blockether.vis.internal.gateway.server :as gateway]
            [com.blockether.vis.internal.view.core :as view]
            [com.blockether.vis.tui.golden.tuidiff]))

(def ^:private sid "c55b6250-1526-4b99-88a5-45eb99d89f51")

(defn- open-app! [title target nodes]
  (binding [view/*live-owner* {:extension "tuidiff-fixture"}]
    (view/open-live! {:title title :session-id sid :placement :attachment
                     :key (str "report-" target) :surfaces {:session target}
                     :nodes nodes})))

(defn -main [port root]
  (when-not (seq (System/getenv "VIS_HOME"))
    (throw (ex-info "Set VIS_HOME to an empty temporary folder" {})))
  (@(requiring-resolve 'com.blockether.vis.tui.golden.tuidiff/seed!)
   (.getCanonicalPath (io/file root)))
  (let [{:keys [host port]} (gateway/start! {:port (parse-long port)})
        {:keys [id]} (open-app! "Report board" "chat"
                               [{:id "board" :type :canvas
                                 :cards [{:id "plan" :title "Plan" :kind :frame}
                                         {:id "sample" :title "Read sample"
                                          :edges [{:from "plan" :label "next"}]}]}
                                {:id "tools" :type :menu :label "Report options"
                                 :children [{:id "read" :type :button :label "Read report"}
                                            {:id "more" :type :menu :label "More choices"
                                             :children [{:id "export" :type :button :label "Export report"}]}]}])]
    (view/patch-live! id [{:op :log :level :info :message "Read the sample report"}
                          {:op :log :level :warn :message "Check the report totals"
                           :detail "The two totals must match before the review."}])
    (open-app! "Side report" "sidebar"
               [{:id "body" :type :paragraph :text "The side report is ready."}])
    (open-app! "Hidden report" "off"
               [{:id "body" :type :paragraph :text "The hidden report is ready."}])
    (println (str "Gateway ready at http://" host ":" port))
    (flush)
    @(promise)))
