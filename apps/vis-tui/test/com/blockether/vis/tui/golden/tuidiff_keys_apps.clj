(ns com.blockether.vis.tui.golden.tuidiff-keys-apps
  "Start an isolated gateway for the session app keyboard checks."
  (:require [clojure.java.io :as io]
            [com.blockether.vis.internal.gateway.server :as gateway]
            [com.blockether.vis.internal.view.core :as view]
            [com.blockether.vis.tui.golden.tuidiff]))

(def ^:private sid "c55b6250-1526-4b99-88a5-45eb99d89f51")

(defn- open-app!
  [title target nodes & [shortcuts]]
  (binding [view/*live-owner* {:extension "tuidiff-fixture"}]
    (view/open-live! (cond-> {:title title
                              :session-id sid
                              :placement :attachment
                              :key (str "report-" target)
                              :surfaces {:session target}
                              :nodes nodes}
                       (seq shortcuts)
                       (assoc :shortcuts shortcuts)))))

(defn- watch-actions!
  [id]
  (loop [after 0]
    (let [{:keys [events cursor]} (view/live-events id after 300000)]
      (doseq [{:keys [type node-id]} events]
        (when-let [text (cond (= type :shortcut) "Report shortcut received."
                              (= node-id "export") "Report export received.")]
          (view/patch-live! id [{:op :set :node-id "receipt" :text text}])))
      (recur cursor))))

(defn- open-reports!
  [mode]
  (let [{:keys [id]}
        (open-app!
          "Report board"
          "chat"
          (cond-> [{:id "board"
                    :type :canvas
                    :cards
                    [{:id "plan" :title "Plan" :kind :frame}
                     {:id "sample" :title "Read sample" :edges [{:from "plan" :label "next"}]}]}
                   {:id "tools"
                    :type :menu
                    :label "Report options"
                    :children [{:id "read" :type :button :label "Read report"}
                               {:id "more"
                                :type :menu
                                :label "More choices"
                                :children [{:id "export" :type :button :label "Export report"}]}]}]
            (= mode "actions")
            (conj {:id "receipt" :type :paragraph :text "No report action yet."}))
          (when (= mode "actions") [{:key "k" :action "verify" :label "Verify report"}]))]

    (view/patch-live! id
                      [{:op :log :level :info :message "Read the sample report"}
                       {:op :log
                        :level :warn
                        :message "Check the report totals"
                        :detail "The two totals must match before the review."}])
    (open-app! "Side report"
               "sidebar"
               [{:id "body" :type :paragraph :text "The side report is ready."}])
    (open-app! "Hidden report"
               "off"
               [{:id "body" :type :paragraph :text "The hidden report is ready."}])
    id))

(defn -main
  [port mode-or-root & [arg]]
  (when-not (seq (System/getenv "VIS_HOME"))
    (throw (ex-info "Set VIS_HOME to an empty temporary folder" {})))
  (@(requiring-resolve 'com.blockether.vis.tui.golden.tuidiff/seed!)
   (.getCanonicalPath (io/file (or arg mode-or-root))))
  (let [mode (when arg mode-or-root)
        {:keys [host port]} (gateway/start! {:port (parse-long port)})
        id (if (= mode "contact")
             (:id (open-app! "Contact card" "chat"
                             [{:id "handle" :type :plaintext :label "Contact handle"}]))
             (open-reports! mode))]
    (println (str "Gateway ready at http://" host ":" port))
    (flush)
    (if (= mode "actions") (watch-actions! id) @(promise))))
