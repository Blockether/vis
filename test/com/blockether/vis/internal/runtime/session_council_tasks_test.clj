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
