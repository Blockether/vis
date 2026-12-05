(ns com.blockether.vis.internal.runtime.session-council-tasks-test
  (:require [com.blockether.vis.internal.runtime.session-tasks :as tasks]
            [com.blockether.vis.internal.task :as task]
            [lazytest.core :refer [defdescribe expect it]]))

(defn- operate!
  [owner operation requests]
  (binding [tasks/*block* {:session owner :call "fixture-block"}]
    (tasks/operate-council! {"operation" operation "requests" requests})))

(defdescribe
  council-task-ownership-test
  (it
    "refuses a real task ID and token from another session"
    (let [owner
          (str (random-uuid))

          foreign
          (str (random-uuid))

          attempts
          (atom 0)

          {:keys [row]}
          (task/start-manual! owner
                              {:kind :subagent
                               :name "Fixture child"
                               :guest-data {:child-id "a1" :child-session-id "fixture-child"}
                               :snapshot (constantly {:status "running"})}
                              (fn [_]
                                (swap! attempts inc)))

          {:keys [id]}
          row

          token
          (:restore-key (task/guest-task owner id))

          request
          {"handle" {"id" id "token" token} "session" owner}]

      (try (expect (= [{:status "running"}] (operate! owner "record" [request])))
           (expect (= [nil] (operate! foreign "record" [request])))
           (expect (= [nil] (operate! foreign "restore" [request])))
           (expect (= [false] (operate! foreign "cancel" [request])))
           (expect (= [{"state" "missing"}] (operate! foreign "await" [request])))
           (expect (= [false]
                      (operate! owner "cancel" [(assoc-in request ["handle" "token"] "wrong")])))
           (expect (zero? @attempts))
           (finally (task/sweep! owner :session-close))))))

;; User report: the ticker named a finished bash command for an hour while the block waited for
;; subagents.
(defdescribe
  council-wait-ticker-test
  (it
    "names a foreground wait for subagents and ends it when a subagent settles"
    (let [owner
          (str (random-uuid))

          shown
          (atom [])

          {:keys [row complete!]}
          (task/start-manual! owner
                              {:kind :subagent
                               :name "Fixture child"
                               :guest-data {:child-id "a1" :child-session-id "fixture-child"}}
                              (fn [_]
                                nil))

          handle
          {"id" (:id row) "token" (:restore-key (task/guest-task owner (:id row)))}

          await!
          (fn [argument]
            (binding [tasks/*block*
                      {:session owner :call "fixture-block" :on-task-wait #(swap! shown conj %)}]
              (tasks/operate-council! {"operation" "await"
                                       "requests" [{"handle" handle "argument" argument}]})))]

      (try (await! {"token" 1})
           (await! {"token" 2 "observation" true})
           (expect (= ["waiting for a subagent"] @shown))
           (complete! (fn []
                        {:state :done :value "ok"}))
           (await! {"token" 1})
           (expect (= ["waiting for a subagent" nil] @shown))
           (finally (task/sweep! owner :session-close))))))
