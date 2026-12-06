(ns com.blockether.vis.tui.golden.settings
  "Capture Settings key walks and the session model picker."
  (:require [charred.api :as json]
            [clojure.java.io :as io]
            [com.blockether.vis.tui.client :as client]
            [com.blockether.vis.tui.dialogs :as dialogs]
            [com.blockether.vis.tui.frame :as frame]
            [com.blockether.vis.tui.golden.grid :as grid]
            [com.blockether.vis.tui.primitives :as primitives]
            [com.blockether.vis.tui.shared-theme :as shared]
            [com.blockether.vis.tui.theme :as theme])
  (:import [com.googlecode.lanterna TerminalSize]
           [com.googlecode.lanterna.screen Screen]))

(defn- fixture-row [file]
  (get (json/read-json (slurp (io/resource (str "vis-contract/fixtures/" file ".json")))) "row"))

(defn- groups []
  (into [{"id" "extension_engines" "title" "Extension engines"
          "toggles" (mapv (fn [label]
                            {"id" label "type" "enum" "choices" ["auto" "on" "off"]
                             "value" "auto" "label" label "source" "default"
                             "description" "Load this extension when its tools are needed."})
                          ["vis-lang-python" "einmal" "language-clojure" "vis-lang-clojure"])}
         {"id" "paths" "title" "Paths and access"
          "toggles" [{"id" "read_files" "type" "boolean" "enabled" false
                      "label" "Read filesystem" "description" "Allow filesystem reads."}]}
         {"id" "response" "title" "Response"
          "toggles" [{"id" "reasoning" "type" "boolean" "enabled" false "label" "Show reasoning"}]}
         {"id" "tools" "title" "Tools"
          "toggles" [{"id" "kb_url" "type" "string" "editor" "text" "label" "Knowledge base server"
                      "value" "http://127.0.0.1:7999/knowledge-base/team/projects/archive/2026" "source" "global"}
                     {"id" "kb_token" "type" "string" "editor" "secret" "label" "Knowledge base token"
                      "is_set" true "source" "global"}]}
         {"id" "models" "title" "Models and presets"
          "toggles" [(fixture-row "setting-models") (fixture-row "setting-presets")]}]
        (for [i (range 24)]
          {"id" (str "category_" i) "title" (str "Category " i)
           "toggles" [{"id" (str "setting_" i) "type" "boolean" "label" (str "Setting " i) "enabled" true}]})))

(defn- palette [id]
  (into (sorted-map)
        (map (fn [[role rgb]] [(name role) (apply format "#%02x%02x%02x" rgb)]))
        (get-in shared/built-in-themes [id :palette])))

(def ^:private fleet
  {"default_provider" "acme-llm" "default_model" "acme-1"
   "fallback_provider" "acme-llm" "fallback_model" "acme-2"
   "providers" [{"id" "acme-llm" "label" "acme-llm" "models" [{"name" "acme-1"} {"name" "acme-2"}]}
                {"id" "local-other" "label" "local-other" "models" [{"name" "tiny"}]}]})

(def ^:private servers
  {"servers" [{"name" "files" "transport" "stdio" "command" "npx files" "enabled" true
                "is_connected" true "is_managed" true "is_killed" false "tools" 7}
               {"name" "notion" "transport" "streamable_http" "url" "https://mcp.example.com/sse"
                "enabled" true "is_connected" false "is_managed" true "is_killed" false
                "is_authorized" false "tools" 0}
               {"name" "repo" "transport" "stdio" "command" "repo-mcp" "enabled" true
                "is_connected" true "is_managed" false "is_killed" true "tools" 2}]})

(def ^:private sample-agent {"id" "agent_name" "label" "Agent name" "type" "string" "value" "Vis"})

(defn- service-redefs [groups router]
  {#'dialogs/settings-inventory (atom {:status :ok :groups groups})
   #'dialogs/provider-inventory (atom {:status :ok
                                       :providers (mapv (fn [p]
                                                          (let [pid (get p "id")]
                                                            {:provider {:id (keyword pid)
                                                                        :models (mapv #(hash-map :name (get % "name")) (get p "models"))}
                                                             :auth :off
                                                             :default? (= pid (get router "default_provider"))
                                                             :default-model (get router "default_model")
                                                             :fallback? (= pid (get router "fallback_provider"))
                                                             :fallback-model (get router "fallback_model")}))
                                                        (get router "providers"))})
   #'dialogs/mcp-inventory (atom {:status :ok :servers (get servers "servers")})
   #'dialogs/agent-name-setting (atom sample-agent)
   #'dialogs/thinking-modes-setting (atom nil)
   #'dialogs/load-inventories! (fn []
                                 (swap! @#'dialogs/provider-inventory assoc :status :ok)
                                 (swap! @#'dialogs/mcp-inventory assoc :status :ok))})

(defn- capture! [cols rows groups focus actions opts router]
  (let [bounds (atom nil)
        grids (atom [])
        chrome dialogs/draw-dialog-chrome!
        refresh frame/refresh!]
    (grid/capture!
      {:cols cols :rows rows :keys (conj (vec actions) :esc :esc)
       :paint! (fn [{:keys [screen]}]
                 (with-redefs-fn (merge
                                   (if router
                                     (service-redefs groups router)
                                     {#'dialogs/settings-rows (constantly (#'dialogs/catalog-toggle-rows groups))
                                      #'dialogs/load-inventories! (constantly nil)})
                                   {#'dialogs/draw-dialog-chrome! (fn [g c r title w h]
                                                                 (let [area (chrome g c r title w h)]
                                                                   (reset! bounds area)
                                                                   area))
                                  #'frame/refresh! (fn [^Screen screen]
                                                     (when-let [{:keys [left inner-w] :as area} @bounds]
                                                       (let [{:keys [content-top content-h]} (dialogs/dialog-layout area)]
                                                         (swap! grids conj
                                                                (if (:full opts)
                                                                  (grid/screen->grid screen opts)
                                                                  (#'grid/raw-grid
                                                                  (TerminalSize. (int inner-w) (int content-h))
                                                                  #(.getBackCharacter screen (int (+ left 1 %1))
                                                                                            (int (+ content-top %2)))
                                                                  opts)))))
                                                     (refresh screen))})
                   #(dialogs/settings-dialog! screen
                                              (if router {:theme-name :auto :show-code true :summarize-steps true} {})
                                              {:focus-section focus})))}
      opts)
    ;; Initial paint, inventory repaint, then one paint per supplied key.
    (nth @grids (+ 1 (count actions)))))

(def ^:private walks
  [["initial" nil []]
   ["fold" "Paths and access" [:left]]
   ["reopen" "Paths and access" [:left :right :down]]
   ["search" nil (vec "reasoning")]
   ["empty" nil (vec "zz")]
   ["tools" "Tools" [:down]]
   ["models" "Models and presets" []]
   ["page" "Category 0" [:page-down]]
   ["providers" "Providers" [:down] fleet]
   ["no-provider" "Providers" [] {"providers" []}]
   ["servers" "MCP servers" [:down :down] fleet]
   ["reload" "Tools" [:left] fleet]])

(defn- export-settings!
  "Write the settings content, excluding the common dialog frame and footer."
  [out-dir]
  (let [before @theme/active-theme-id
        groups (groups)]
    (try
      (doseq [id (sort (keys shared/built-in-themes))
              [walk focus actions router] walks
              cols [40 100]
              :let [stem (str walk "-" cols "-" id)
                    input (io/file out-dir "inputs" (str stem ".json"))
                    rows 34
                    groups (if router (subvec groups 0 3) groups)]]
        (theme/apply-theme! id)
        (let [grid (capture! cols rows groups focus actions
                             {:id (str "settings/" stem) :theme id :palette (palette id)
                              :source {:renderer "com.blockether.vis.tui.dialogs/settings-dialog!"
                                       :input (str "golden/settings/inputs/" stem ".json")}}
                             router)]
          (io/make-parents input)
          (spit input (str (json/write-json-str {:focus focus :keys (mapv #(if (keyword? %) (name %) (str %)) actions)
                                                 :indent theme/settings-option-indent :groups groups
                                                 :router router :agent (when router sample-agent) :servers (when router servers)}) "\n"))
          (grid/write-grid! (io/file out-dir (str stem ".json")) grid)))
      (* 2 (count walks) (count shared/built-in-themes))
      (finally (theme/apply-theme! before)))))


(def ^:private model-router
  {"providers" [{"id" "test-provider" "label" "Test provider"
                 "models" ["model-alpha" "model-beta"]}]})

(def ^:private pinned {:provider "test-provider" :model "model-alpha"})

(def ^:private model-walks
  [["default" nil [] :enter]
   ["current" pinned [:down] :esc]
   ["filter" nil (vec "beta") :enter]
   ["clear" pinned [] :enter]])

(defn- export-session-model! [out-dir]
  (let [before @theme/active-theme-id]
    (try
      (doseq [id (sort (keys shared/built-in-themes))
              [walk current keys finish] model-walks
              cols [40 124]
              :let [stem (str walk "-" cols "-" id)
                    input (io/file out-dir "session-model" "inputs" (str stem ".json"))
                    offset (if (= cols 40) 0 24)
                    rows 34
                    opts {:id (str "settings/session-model/" stem) :theme id :palette (palette id)
                          :source {:renderer "com.blockether.vis.tui.dialogs/model-picker!"
                                   :input (str "golden/settings/session-model/inputs/" stem ".json")}}
                    frames (atom [])
                    refresh frame/refresh!]]
        (theme/apply-theme! id)
        (let [{choice :ret}
              (grid/capture!
                {:cols cols :rows rows :keys (conj keys finish)
                 :paint! (fn [{:keys [g ^Screen screen]}]
                           (when (pos? offset)
                             (dotimes [row rows]
                               (primitives/put-str! g 0 row (apply str (repeat offset \R)))))
                           (with-redefs [client/picker-fleet (constantly [{:id :test-provider
                                                                         :models ["model-alpha" "model-beta"]}])
                                         client/display-label (constantly "Test provider")
                                         frame/refresh! (fn [^Screen painted]
                                                          (let [cursor (.getCursorPosition painted)]
                                                            (swap! frames conj [(grid/screen->grid painted opts)
                                                                                (when cursor [(.getColumn cursor) (.getRow cursor)])]))
                                                          (refresh painted))]
                             (dialogs/model-picker! screen current {:column-offset (constantly offset)})))}
                opts)
              [grid cursor] (nth @frames (count keys))]
          (io/make-parents input)
          (spit input (str (json/write-json-str {:router model-router :answer {:model current}
                                                 :keys (mapv #(if (keyword? %) (name %) (str %)) keys)
                                                 :finish (name finish) :offset offset :cursor cursor
                                                 :choice (when choice (select-keys choice [:provider :model :reset?]))}) "\n"))
          (grid/write-grid! (io/file out-dir "session-model" (str stem ".json")) grid)))
      (* 2 (count model-walks) (count shared/built-in-themes))
      (finally (theme/apply-theme! before)))))

(defn- export-settings-host! [out-dir]
  (let [before @theme/active-theme-id
        groups (subvec (groups) 0 3)
        walkthroughs [["providers" "Providers" [:down] fleet]
                       ["no-provider" "Providers" [] {"providers" []}]
                       ["search" nil (vec "reasoning") fleet]]]
    (try
      (doseq [id (sort (keys shared/built-in-themes))
              [walk focus actions router] walkthroughs
              cols [40 100]
              :let [stem (str walk "-" cols "-" id)
                    input (io/file out-dir "host" "inputs" (str stem ".json"))
                    opts {:id (str "settings/host/" stem) :theme id :palette (palette id) :full true
                          :source {:renderer "com.blockether.vis.tui.dialogs/settings-dialog!"
                                   :input (str "golden/settings/host/inputs/" stem ".json")}}]]
        (theme/apply-theme! id)
        (let [grid (capture! cols 34 groups focus actions opts router)]
          (io/make-parents input)
          (spit input (str (json/write-json-str {:focus focus :keys (mapv #(if (keyword? %) (name %) (str %)) actions)
                                                 :indent theme/settings-option-indent :groups groups
                                                 :router router :agent sample-agent :servers servers}) "\n"))
          (grid/write-grid! (io/file out-dir "host" (str stem ".json")) grid)))
      (* 2 (count walkthroughs) (count shared/built-in-themes))
      (finally (theme/apply-theme! before)))))

(defn export!
  "Write the settings content and full dialog grids with their wire inputs."
  [out-dir]
  (+ (export-settings! out-dir) (export-session-model! out-dir) (export-settings-host! out-dir)))
