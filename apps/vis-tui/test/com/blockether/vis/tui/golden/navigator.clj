(ns com.blockether.vis.tui.golden.navigator
  "Capture the production project rail with the project test fixtures."
  (:require [charred.api :as json]
            [clojure.java.io :as io]
            [com.blockether.vis.contract.gateway :as contract]
            [com.blockether.vis.tui.capture :as cap]
            [com.blockether.vis.tui.golden.grid :as grid]
            [com.blockether.vis.tui.dialogs :as dialogs]
            [com.blockether.vis.tui.session-export :as transfer]
            [com.blockether.vis.tui.session-metrics-test :as metrics-test]
            [com.blockether.vis.tui.session-navigator-test :as navigator-test]
            [com.blockether.vis.tui.input :as input]
            [com.blockether.vis.tui.projects :as projects]
            [com.blockether.vis.tui.projects-test :as tests]
            [com.blockether.vis.tui.shared-theme :as shared]
            [com.blockether.vis.tui.theme :as theme])
  (:import [com.googlecode.lanterna TerminalSize]
           [com.googlecode.lanterna.input KeyStroke KeyType]
           [com.googlecode.lanterna.screen Screen]
           [java.util TimeZone]))

(defn- write-json! [file value]
  (io/make-parents file)
  (spit file (str (json/write-json-str value :escape-slash false) "\n")))

(defn- wire-input [db cols rows keys]
  (let [sidebar (:project-sidebar db)]
    {:cols cols :rows rows :keys (mapv name keys)
     :projects (:items sidebar)
     :groups (:groups sidebar)
     :pages (:pages sidebar)
     :open true :focused (:focused? sidebar) :index (:index sidebar)
     :folder (when-let [field (:adding sidebar)]
               {:field (select-keys field [:text :cursor]) :rows (:rows field)
                :base (:listing-path field) :index (:index field) :loading (boolean (:loading? field))})
     :expanded (vec (:expanded sidebar))
     :selected (update-vals (:selected sidebar {}) vec)
     :active_session (get-in db [:session :id])
     :active_project (:active-project-id db)
     :tabs (mapv (fn [tab]
                   (let [local (if (= (:id tab) (:active-tab-id db)) db
                                   (get-in db [:tab-locals (:id tab)]))]
                     {:project_id (:project-id tab)
                      :session_id (get-in local [:session :id])
                      :label (:label tab) :waiting (boolean (:human-input local))
                      :running (boolean (:loading? local))
                      :unread (boolean (:unread? tab))
                      :draft (input/input->text (:input local))}))
                 (:tabs db))}))

(defn- walk [db rows keys]
  (reduce (fn [db k]
            (let [[op a] (projects/key-action (assoc db :layout {:rows rows}) (cap/key-stroke (if (= k :space) \space k)))]
              (case op
                :move (update-in db [:project-sidebar :index]
                                 #(min (count (projects/sidebar-entries db)) (max 1 (+ % a))))
                :blur (assoc-in db [:project-sidebar :focused?] false)
                :adding (assoc-in db [:project-sidebar :adding] a)
                :toggle-project (update-in db [:project-sidebar :expanded]
                                           #(if (contains? % a) (disj % a) (conj % a)))
                :toggle-session (let [[_ pid sid] (projects/key-action db (cap/key-stroke (if (= k :space) \space k)))]
                                  (update-in db [:project-sidebar :selected pid]
                                             #(if (contains? % sid) (disj % sid) (conj (or % #{}) sid))))
                :noop db
                (throw (ex-info "Unexpected sidebar action" {:op op :key k})))))
          db keys))

(defn- palettes [id]
  (into (sorted-map)
        (map (fn [[role rgb]] [(name role) (apply format "#%02x%02x%02x" rgb)]))
        (:palette (shared/theme id))))

(defn- cases []
  (let [saved (-> (tests/fixture-db)
                  (assoc :session {:id "live-session"})
                  (assoc-in [:project-sidebar :expanded] #{"a"})
                  (assoc-in [:project-sidebar :groups "a"] [tests/group-release])
                  (assoc-in [:project-sidebar :pages "a"]
                            {:sessions [{"id" "live-session" "title" "Writing tests" "live" true
                                         "turn_count" 12 "favorite_rank" 1}
                                        {"id" "idle-session" "title" "Finished review" "turn_count" 7}]
                             :grouped []}))
        listing (fn [text entries]
                  (assoc-in (tests/fixture-db) [:project-sidebar :adding]
                            (assoc (projects/add-field-listing {:text text :cursor (count text)}
                                                               "/work/" entries)
                              :listing-path "/work")))]
    [["attention" (tests/news-fixture-db) [:down :down]]
     ["saved" saved [:down :down :down :down]]
     ["folded" saved [:left]]
     ["selected" saved [:down :down :down :down :down :space :escape]]
     ["folder-choices" (listing "/work/" (get tests/browse-listing "entries")) [:down :down]]
     ["folder-empty" (listing "/work/zz" []) []]]))

(defn- export-rail!
  "Write sidebar grids and their project, session and key input."
  [out-dir]
  (let [before @theme/active-theme-id
        cases (cases)
        sizes [[96 12] [168 36]]
        themes (shared/available-theme-ids)]
    (try
      (write-json! (io/file out-dir "inputs" "group-colors.json")
                   {:default contract/default-session-group-color :swatches contract/session-group-swatches})
      (doseq [[case-name db keys] cases [cols rows] sizes
              :let [stem (str case-name "-" cols)
                    input (str "inputs/" stem ".json")
                    final-db (walk db rows keys)
                    rail (:width (projects/geometry final-db cols rows))]]
        (write-json! (io/file out-dir input) (wire-input db cols rows keys))
        (doseq [id themes]
          (theme/apply-theme! id)
          (let [name (str stem "-" id)
                opts {:id (str "navigator/" name) :theme id
                      :source {:renderer "com.blockether.vis.tui.projects/paint!"
                               :input (str "golden/navigator/" input)}
                      :palette (palettes id)}
                result (grid/capture! {:cols rail :rows rows
                                       :paint! (fn [{:keys [g]}] (projects/paint! g final-db cols rows))}
                                      opts)]
            (grid/write-grid! (io/file out-dir (str name ".json")) (last (:frames result))))))
      (* (count themes) (count sizes) (count cases))
      (finally (theme/apply-theme! before)))))


(defn- crop [^Screen screen left top cols rows opts]
  (#'grid/raw-grid (TerminalSize. (int cols) (int rows))
                  (fn [x y] (.getBackCharacter screen (int (+ left x)) (int (+ top y))))
                  opts))

(defn- modal-grid [screen bounds layout opts]
  (crop screen (inc (:left bounds)) (:content-top layout) (:inner-w bounds) (:content-h layout) opts))

(defn- key-stroke [k]
  (if (= k "C-u")
    (KeyStroke. \u true false)
    (cap/key-stroke (if (= 1 (count k)) (first k) (keyword k)))))

(defn- browser-grid [input opts]
  (let [{:keys [cols rows keys sessions active projects groups]} input
        pending (atom (mapv key-stroke keys))
        frame (atom nil)
        chrome (atom nil)
        draw dialogs/draw-dialog-chrome!]
    (grid/capture!
      {:cols cols :rows rows
       :paint! (fn [{:keys [screen]}]
                 (with-redefs-fn
                   {#'dialogs/draw-dialog-chrome! (fn [& args]
                                                   (let [bounds (apply draw args)]
                                                     (reset! chrome bounds)
                                                     bounds))
                    #'dialogs/read-navigator-key! (fn [& _]
                                                    (let [bounds @chrome]
                                                      (reset! frame (modal-grid screen bounds (dialogs/dialog-layout bounds) opts)))
                                                    (if-let [k (first @pending)]
                                                      (do (swap! pending subvec 1) k)
                                                      (KeyStroke. KeyType/Escape)))}
                   #(dialogs/navigator-dialog! screen {:sessions sessions :active-session-id active
                                                       :projects projects :groups groups})))}
      opts)
    @frame))

(defn- metrics-grid [input opts]
  (let [{:keys [cols rows keys phase usage session]} input
        frame (atom nil)
        {:keys [init measure on-key reconcile paint]}
        (dialogs/session-metrics-component session {:phase (keyword phase) :usage usage})]
    (grid/capture!
      {:cols cols :rows rows
       :paint! (fn [{:keys [screen g]}]
                 (let [state (reduce (fn [state k]
                                       (let [layout (measure state cols rows)]
                                         (on-key (reconcile state layout) (key-stroke k) layout)))
                                     init keys)
                       layout (measure state cols rows)]
                   (paint g (reconcile state layout) layout)
                   (reset! frame (modal-grid screen (:bounds layout) layout opts))))}
      opts)
    @frame))

(defn- dialog-cases []
  (let [sessions (var-get #'navigator-test/sessions)
        input {:sessions sessions :active "current"}
        inventory (assoc input
                    :projects [{"id" "first" "name" "Workbench"} {"id" "second" "name" "Garden"}]
                    :groups {"group" {"id" "group" "project_id" "first" "name" "Planning"}}
                    :sessions (mapv #(assoc % "project_id" (subs (:work-dir %) 1)) sessions))
        usage {:phase "ready" :usage metrics-test/measured-usage}]
    [["browser-current" input [] browser-grid "navigator-dialog!"]
     ["browser-move" inventory ["up"] browser-grid "navigator-dialog!"]
     ["browser-filter" inventory ["s" "t" "a" "r"] browser-grid "navigator-dialog!"]
     ["browser-empty" {:sessions [{"id" "empty" "title" "Untitled session" "turn_count" 0}]}
      [] browser-grid "navigator-dialog!"]
     ["browser-show-empty" {:sessions [{"id" "empty" "title" "Untitled session" "turn_count" 0}]}
      ["C-u"] browser-grid "navigator-dialog!"]
     ["metrics-ready" usage [] metrics-grid "session-metrics-component"]
     ["metrics-details" usage ["b" "f"] metrics-grid "session-metrics-component"]
     ["metrics-end" usage ["b" "f" "end"] metrics-grid "session-metrics-component"]
     ["metrics-error" {:phase "error"} [] metrics-grid "session-metrics-component"]
     ["metrics-empty" {:phase "ready"} [] metrics-grid "session-metrics-component"]]))

(defn- export-dialogs! [out-dir]
  (let [before @theme/active-theme-id
        cases (dialog-cases)
        sizes [[96 26] [168 50]]
        themes (shared/available-theme-ids)]
    (try
      (doseq [[case-name data keys painter renderer] cases [cols rows] sizes
              :let [stem (str case-name "-" cols)
                    input-file (str "inputs/" stem ".json")
                    input (assoc data :keys keys :cols cols :rows rows)]]
        (write-json! (io/file out-dir input-file) input)
        (doseq [id themes]
          (theme/apply-theme! id)
          (let [name (str stem "-" id)
                opts {:id (str "navigator/" name) :theme id
                      :source {:renderer (str "com.blockether.vis.tui.dialogs/" renderer)
                               :input (str "golden/navigator/" input-file)}
                      :palette (palettes id)}]
            (grid/write-grid! (io/file out-dir (str name ".json")) (painter input opts)))))
      (* (count themes) (count sizes) (count cases))
      (finally (theme/apply-theme! before)))))

(defn- workflow-cases []
  (let [turns [{"turn_id" "turn-1" "position" 1 "request" "Review the changes"}
               {"turn_id" "turn-42" "position" 42 "request" "Check the change"}]]
    [["delete-cancel" {:title "Finished review" :keys [:right]}]
     ["export-format" {:session "0f3f2a1e-1111" :title "Fix a/b" :keys [:down :down]}]
     ["fork-filter" {:session "current" :turns turns :keys [\c \h \e]}]]))

(defn- workflow-grid [kind input opts]
  (let [{:keys [cols rows keys title turns]} input
        {:keys [frames]}
        (grid/capture!
          {:cols cols :rows rows :keys (conj keys :escape)
           :paint! (fn [{:keys [screen]}]
                     (case kind
                       "delete-cancel"
                       (dialogs/confirm-dialog! screen "Delete session"
                          (str "Permanently delete " title "? This cannot be undone."))
                       "export-format"
                       (dialogs/select-dialog! screen "Export session as…"
                          (mapv #(assoc % :hint (str (:key %))) transfer/formats)
                          {:height :content :enter-label "export"})
                       "fork-filter"
                       (dialogs/searchable-select! screen "Fork session at…"
                          (dialogs/fork-turn-items
                            (mapv (fn [t] {:id (get t "turn_id") :position (get t "position")
                                          :user-request (get t "request")}) turns))
                          {:placeholder "Filter turns…" :enter-label "fork here"})))}
          opts)]
    (nth frames (count keys))))

(defn- export-workflows! [out-dir]
  (let [before @theme/active-theme-id
        cases (workflow-cases)
        sizes [[96 26] [168 50]]
        themes (shared/available-theme-ids)]
    (try
      (doseq [[kind data] cases [cols rows] sizes
              :let [stem (str kind "-" cols)
                    input-file (str "inputs/" stem ".json")
                    input (assoc data :cols cols :rows rows)]]
        (write-json! (io/file out-dir input-file) (update input :keys (fn [keys] (mapv #(if (keyword? %) (name %) (str %)) keys))))
        (doseq [id themes]
          (theme/apply-theme! id)
          (let [name (str stem "-" id)
                renderer (case kind
                           "delete-cancel" "confirm-dialog!"
                           "export-format" "select-dialog!"
                           "fork-filter" "searchable-select!")
                opts {:id (str "navigator/" name) :theme id
                      :source {:renderer (str "com.blockether.vis.tui.dialogs/" renderer)
                               :input (str "golden/navigator/" input-file)}
                      :palette (palettes id)}]
            (grid/write-grid! (io/file out-dir (str name ".json"))
                              (workflow-grid kind input opts)))))
      (* (count themes) (count sizes) (count cases))
      (finally (theme/apply-theme! before)))))

(defn export!
  "Write project rail, session browser and session metrics grids."
  [out-dir]
  (let [zone (TimeZone/getDefault)]
    (try
      (TimeZone/setDefault (TimeZone/getTimeZone "UTC"))
      (+ (export-rail! out-dir) (export-dialogs! out-dir) (export-workflows! out-dir))
      (finally (TimeZone/setDefault zone)))))
