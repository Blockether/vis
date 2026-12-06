(ns com.blockether.vis.tui.golden.tuidiff-team
  "Start an isolated gateway for the team and live canvas PTY scenarios."
  (:require [clojure.java.io :as io]
            [com.blockether.vis.internal.gateway.server :as gateway]
            [com.blockether.vis.internal.loop :as loop]
            [com.blockether.vis.internal.persistance.sqlite.core :as db]
            [com.blockether.vis.internal.task :as task]
            [com.blockether.vis.internal.view.core :as view]))

(def ^:private leader "a43e2fd6-ecf0-4202-8aca-dbfc0e447496")

(defn- workspace! [store root title]
  (:id (db/db-workspace-insert! store {:repo-id (str "tuidiff-" title) :root root :state :active})))

(defn- session! [store root project title sid]
  (let [sid (str (db/db-store-session! store
                                      {:channel :tui
                                       :workspace-id (workspace! store root title)
                                       :title title
                                       :runtime-id "python"
                                       :session-id sid}))]
    (db/db-set-session-project! store sid project)
    sid))

(defn- turn! [store sid request markdown]
  (let [tid (db/db-store-session-turn! store {:parent-session-id sid :user-request request})]
    (db/db-update-session-turn! store tid {:status :done
                                          :content [{:type "prose" :markdown markdown}]
                                          :iteration-count 0 :duration-ms 1200})
    (str tid)))

(defn- child! [store root team title status ordinal]
  (str (db/db-fork-session-at-turn!
         store leader {:title title
                       :workspace-id (workspace! store root title)
                       :through-turn-id team
                       :agent (cond-> {:parent_id leader :leader_id leader :team_id team
                                       :task title :title title :role "implement" :status status
                                       :iteration_budget 8 :iterations_used 0
                                       :checkpoint [] :spawn_key (str "seed-" ordinal)
                                       :spawn_fingerprint (str "seed-" ordinal)}
                                (= status "completed") (assoc :result "The records agree.")
                                (= status "failed") (assoc :outcome "failed" :result "The file is missing."))})))

(defn- seed-team! [store root project]
  (doseq [n (range 1 43)]
    (session! store root project (format "Review set %02d" n) nil))
  (let [team (turn! store leader "Check the sample reports." "The sample reports are ready for review.")
        children (mapv (fn [n [title status]] (child! store root team title status n))
                       (range 1 5) [["Read the records" "running"] ["Check the limits" "running"]
                                    ["Check the totals" "completed"] ["Find the missing file" "failed"]])
        asker (nth children 1)]
    (turn! store (first children) "Read the records." "The record list has three rows.")
    ;; Put an open question on the same store the runtime uses. No worker or model is needed.
    (swap! @(requiring-resolve 'com.blockether.vis.internal.session.agents/questions)
           assoc asker {:entry_id 1 :recipient leader :question "Which limit applies?"}))
  (doseq [[name label] [["scan" "Scan the report index"] ["read" "Read the sample log"]]]
    (task/start-manual! leader {:kind :bash :name name :label label :logs (constantly ["Sample output"])}
                        (constantly nil))))

(defn- stable-tasks
  "Make the Tasks visible at once and hold the displayed elapsed time at zero."
  [snapshot sid cursor]
  (cond-> (snapshot sid cursor)
    (= leader (str sid))
    (update :tasks (fn [rows]
                     (mapv #(assoc % :detached true :started-at 4102444800000) rows)))))

(defn- canvas [stage]
  {:id "board" :type :canvas
   :cards [{:id "plan" :title "Plan" :kind :frame}
           {:id "step" :title stage :edges [{:from "plan" :label "next"}]}]})

(defn- play-canvas! []
  ;; Start the clock when the terminal subscribes, not when the JVM boots.
  (let [watched? (requiring-resolve 'com.blockether.vis.internal.gateway.state/client-watched?)]
    (while (not (watched? leader)) (Thread/sleep 50)))
  (Thread/sleep 1500)
  (let [id (:id (binding [view/*live-owner* {:extension "tuidiff-fixture"}]
                  (view/open-live! {:title "Report board" :session-id leader :placement :panel
                                    :key "report-board" :nodes [(canvas "Prepare sample")]})))]
    (doseq [stage ["Read sample" "Review sample"]]
      (Thread/sleep 5500)
      (view/patch-live! id [{:op :append :node-id "board" :cards [(last (:cards (canvas stage)))]}]))))

(defn- play-motion! []
  (let [watched? (requiring-resolve 'com.blockether.vis.internal.gateway.state/client-watched?)]
    (while (not (watched? leader)) (Thread/sleep 50)))
  (Thread/sleep 1000)
  (let [board {:id "moving-board" :type :canvas
               :cards [{:id "plan" :title "Plan" :kind :frame}
                       {:id "check" :title "Check the samples" :animation :pulse
                        :edges [{:from "plan" :label "next" :is-active true :animation :flow}]}]}
        progress {:id "ready" :type :progress :done 1 :total 4}
        spinner {:id "checking" :type :spinner :text "Checking the records"
                 :variant :braille :is-active true}
        id (:id (binding [view/*live-owner* {:extension "tuidiff-fixture"}]
                  (view/open-live! {:title "Sample progress" :session-id leader :placement :panel
                                    :key "moving-board" :nodes [spinner progress board]})))]
    (Thread/sleep 14000)
    (view/patch-live! id [{:op :set :node-id "ready" :done 3}])))

(defn- seed-key-board! []
  (let [board {:id "work" :type :board :is-selectable true :is-editable true
               :columns [{:id "todo" :title "To do"} {:id "done" :title "Done"}]
               :issues [{:id "report" :title "Check the report" :column "todo" :rank 0}]
               :selected-ids ["report"]}
        task-id (get-in (task/start-manual! leader {:kind :bash :name "board" :label "Open review board"}
                                            (constantly nil)) [:row :id])]
    (binding [task/*task* [leader task-id]
              view/*live-owner* {:extension "tuidiff-fixture"}]
      (view/open-live! {:title "Review board" :session-id leader :placement :inline
                        :key "review-board" :nodes [board]}))))

(defn- seed-motion! [store root]
  (let [team (turn! store leader "Open the board." "The report board is ready.")
        child (child! store root team "Check the samples" "running" 1)]
    (db/db-agent-update! store child {:started_at 1800000000000})))

(defn -main [port mode root]
  (when-not (seq (System/getenv "VIS_HOME"))
    (throw (ex-info "Set VIS_HOME to an empty temporary folder" {})))
  (let [root (.getCanonicalPath (io/file root))
        snapshot task/at-publication-cursor]
    (with-redefs [task/at-publication-cursor (partial stable-tasks snapshot)]
      (let [{:keys [host port]} (gateway/start! {:port (parse-long port)})
            store (loop/db-info)
            project (:id (db/db-create-project! store {:name "Sample project" :workspace-root root}))]
        (session! store root project "Report review" leader)
        (case mode
          ("team-dock" "team-navigation") (seed-team! store root project)
          "live-canvas" (turn! store leader "Open the board." "The report board is ready.")
          "key-board" (do (turn! store leader "Open the board." "The report board is ready.")
                          (seed-key-board!))
          "live-motion" (seed-motion! store root)
          (throw (ex-info "Unknown PTY fixture" {:mode mode})))
        (println (str "Gateway ready at http://" host ":" port))
        (flush)
        (case mode
          "live-canvas" (play-canvas!)
          "live-motion" (play-motion!)
          nil)
        @(promise)))))
