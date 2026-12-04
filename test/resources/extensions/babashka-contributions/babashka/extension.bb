(ns vis-bb-contributions
  (:require [vis.extension :as vis]
            [vis.ui :as ui]))

(defn- apps--review [{:strs [key session_id]}]
  (vis/live! (cond-> {:op "open"
                       :view (ui/app "Review" {:key key} (ui/button "go" "Go"))
                       :on-event :press-button
                       :hooks {"reload" (str "apps/" key)}}
               (nil? session_id) (assoc-in [:view :scope] "global"))))

(defn- app-actions--press-button [{:strs [event]}]
  (vis/live! {:op "patch" :view-id (get event "view_id")
              :nodes [(ui/button "done" "Done")]}))

(defn- automations--manual [{:strs [request workspace_root]}]
  (str request " in " workspace_root))

(defn- providers--bb-test--get-token-fn [_]
  {:token "test-token" :api-style "openai_responses"})

(defn- providers--bb-test--auth-fn [_]
  (vis/auth-print! "Sign in.")
  "ok")

(defn- network-filters--0 [{:strs [path status]}]
  (cond (= "/fail" path) (throw (ex-info "Filter failed." {}))
        (= 418 status) {:marker "block" :reason "Blocked response."}))

(defn- settings--current--read [_] (vis/state-get :current))
(defn- settings--current--write [{:strs [value]}] (vis/state-set! :current value))
(defn- settings--preference--on-change [{:strs [scope old new]}]
  (vis/state-set! :changed [scope old new]))
(defn- setting-state [] [(vis/setting :current) (vis/state-get :changed)])

(defn- apps--global-review [event] (apps--review event))
