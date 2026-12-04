(ns vis-bb-contributions
  (:require [vis.extension :as vis]
            [vis.ui :as ui]))

(defn- open-app [{:strs [key session_id]}]
  (vis/live! (cond-> {:op "open"
                       :view (ui/app "Review" {:key key} (ui/button "go" "Go"))
                       :on-event :press-button
                       :hooks {"reload" (str "apps/" key)}}
               (nil? session_id) (assoc-in [:view :scope] "global"))))

(defn- press [{:strs [event]}]
  (vis/live! {:op "patch" :view-id (get event "view_id")
              :nodes [(ui/button "done" "Done")]}))

(defn- automate [{:strs [request workspace_root]}]
  (str request " in " workspace_root))

(defn- credential [_]
  {:token "test-token" :api-style "openai_responses"})

(defn- auth [_]
  (vis/auth-print! "Sign in.")
  "ok")

(defn- network [{:strs [path status]}]
  (cond (= "/fail" path) (throw (ex-info "Filter failed." {}))
        (= 418 status) {:marker "block" :reason "Blocked response."}))

(defn- read-setting [_] (vis/state-get :current))
(defn- write-setting [{:strs [value]}] (vis/state-set! :current value))
(defn- change-setting [{:strs [scope old new]}]
  (vis/state-set! :changed [scope old new]))
(defn- setting-state [] [(vis/setting :current) (vis/state-get :changed)])

{:vis/extension
 {:name "bb-contributions" :version "1.0.0" :description "Test extension contributions."
  :category :tools
  :apps [{:placement :session :key "review" :title "Review" :fn #'open-app}
         {:placement :global :key "global-review" :title "Review" :fn #'open-app}]
  :app-actions [{:id :press-button :fn #'press}]
  :automations [{:key "manual" :name "Manual" :doc "Run the test automation."
                 :triggers [{:kind "every" :seconds 600}] :fn #'automate}]
  :providers [{:id :bb-test :label "Test" :callbacks {:get-token-fn #'credential :auth-fn #'auth}
               :preset {:base-url "https://example.com" :api-style "openai_responses"}}]
  :network-filters [{:fn #'network}]
  :settings [{:id :current :label "Current" :type :string :default "Default"
              :scopes ["project"] :read #'read-setting :write #'write-setting}
             {:id :preference :label "Preference" :type :string :default "Default"
              :on-change #'change-setting}]
  :tools [{:id :setting-state :doc "Read the test setting." :fn #'setting-state
           :parameters [] :result {:type "array"}}]}}
