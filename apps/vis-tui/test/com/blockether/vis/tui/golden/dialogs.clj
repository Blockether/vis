(ns com.blockether.vis.tui.golden.dialogs
  "Capture the shared modal paints and key walks on a virtual terminal."
  (:require [charred.api :as json]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.set :as set]
            [com.blockether.vis.tui.components :as components]
            [com.blockether.vis.tui.dialog-background-test :as background]
            [com.blockether.vis.tui.dialogs :as dialogs]
            [com.blockether.vis.tui.frame :as frame]
            [com.blockether.vis.tui.golden.grid :as grid]
            [com.blockether.vis.tui.primitives :as p]
            [com.blockether.vis.tui.shared-theme :as shared]
            [com.blockether.vis.tui.theme :as theme]
            [com.blockether.vis.tui.transient :as transient]))

(def ^:private grouped
  [{:label "Session" :section true}
   {:id "open" :label "Open" :description "Switch session" :hint "C-x b"}
   {:id "new" :label "New" :description "Create session"}
   {:label "Tools" :section true}
   {:id "help" :label "Help" :description "Keyboard help" :hint "F1"}
   {:id "settings" :label "Settings" :description "Change options"}])

(def ^:private commands
  {:title "Press a key" :escape-label "back"
   :groups [{:title "Flags"
             :items [{:key "v" :type :switch :id "verbose" :label "Verbose" :arg "--verbose"}
                     {:key "n" :type :option :id "name" :label "Name" :arg "--name="
                      :prompt "Enter a name:"}]}
            {:title "Commands"
             :items [{:key "r" :type :action :id "run" :label "Run" :description "Run the command"}
                     {:key "q" :type :action :id "quit" :label "Quit"}]}]})

(def ^:private cases
  [{:id "list" :kind "list" :title "Items"
    :items (mapv #(hash-map :label (str "Item " %) :id %) (range 50))
    :filter true :content-height true :placeholder "Type to filter…"
    :keys [:page-down :page-up :end :home \4 :down :enter]}
   {:id "sections" :kind "list" :title "Commands" :items grouped
    :filter true :content-height true :placeholder "Type to search commands…" :enter-label "run"
    :keys [:down :down \h \e :backspace :enter]}
   {:id "mark" :kind "list" :title "Choose items" :items grouped
    :mode "mark" :filter true :content-height true :placeholder "Filter or mark"
    :keys [:tab :down :tab :esc]}
   {:id "empty" :kind "list" :title "No matches" :items grouped
    :filter true :content-height true :keys [\z :enter :esc]}
   {:id "check" :kind "check" :title "Choices"
    :items [{:id "alpha" :label "Alpha"} {:id "beta" :label "Alpha"}]
    :initial ["beta"] :keys [:down \space :up \space :enter]}
   {:id "text" :kind "text" :title "Text" :lines background/small-lines :keys [:esc]}
   {:id "refresh" :kind "text" :title "Text" :lines background/small-lines
    :fresh [background/large-lines background/small-lines] :keys [\r \r :esc]}
   {:id "nested" :kind "nested" :title "Parent" :lines background/small-lines
    :child background/large-lines :keys [\r :esc :esc]}
   {:id "pane" :kind "list" :title "Right pane" :pane true :filter true
    :content-height true :items [{:id "one" :label "One"} {:id "two" :label "Two"}]
    :keys [:down :esc]}
   {:id "viewer" :kind "viewer" :title "Text viewer" :lines background/large-lines
    :keys [:page-down :up :page-up :esc]}
   {:id "input" :kind "input" :title "Input" :label "Name"
    :body ["Use the name shown on the account."] :initial "Alice"
    :keys [:left :backspace \x :enter]}
   {:id "flat-input" :kind "input" :title "Input" :label "Name"
    :flat true :mask "*" :initial "example-only" :keys [:esc]}
   {:id "confirm" :kind "confirm" :title "Confirm" :message ["Continue?"]
    :keys [:right :tab :left :enter]}
   {:id "log" :kind "log" :title "Output"
    :lines (mapv #(str "line " % " \u001b[31mred\u001b[0m") (range 55))
    :keys [:up :home :page-down :end :esc]}
   {:id "markdown" :kind "markdown" :title "Notes"
    :lines ["# Heading" "" "A **bold** and *italic* line with `code`."
            "" "> A quote" "" "- First item" "- Second item"] :keys [:esc]}
   {:id "transient" :kind "transient" :title "Options" :body ["Set flags and choose a command."]
    :spec commands :keys [\v \n \a \b :left \c :enter \n :esc \r]}
   {:id "transient-cancel" :kind "transient" :title "Options"
    :spec (assoc commands :flow true) :keys [\n :esc :esc]}
   {:id "band" :kind "band" :title "Band" :spec commands :keys []}
   {:id "band-flow" :kind "band" :title "Band" :spec (assoc commands :flow true) :keys []}
   {:id "fields" :kind "fields" :title "Fields" :keys []}
   {:id "help" :kind "help" :title "Help" :scroll 12 :keys []}
   {:id "context" :kind "context" :title "Context" :keys []}
   {:id "find" :kind "find" :title "Find" :query "needle" :hits 3 :index 1 :total 4 :case true :keys []}
   {:id "buttons" :kind "buttons" :title "Buttons" :keys []}
   {:id "table" :kind "table" :title "Table"
    :csv "Name,Value\nOne,1\nThree,3\nTwo,2" :keys [:right :enter :enter :down :tab]}])

(defn- colors []
  (into (sorted-map)
        (keep (fn [[role var]]
                (when-let [value (var-get var)]
                  (let [color (grid/color value)]
                    (when (str/starts-with? color "#") [(name role) color])))))
        @(ns-resolve 'com.blockether.vis.tui.theme 'color-vars)))

(defn- backdrop! [g cols rows]
  (p/set-colors! g theme/dialog-hint theme/terminal-bg)
  (p/fill-rect! g 0 0 cols rows)
  (p/styled g [p/BOLD]
            (p/put-str! g 2 1 "Chat above the compact dialog")
            (p/put-str! g 2 (- rows 2) "Chat below the compact dialog")))

(defn- run-case! [screen g cols rows {:keys [kind title items filter content-height enter-label placeholder mode
                                         initial lines fresh label body flat mask message csv spec
                                         query hits index total case scroll child pane]}]
  (clojure.core/case kind
    "band" (do (transient/paint! (dialogs/transient-host screen g)
                                   {:left 2 :inner-w (- cols 6) :hint-row (- rows 6)
                                    :text-w (- cols 8) :min-row 3 :cols cols :is-sideless true}
                                   (set/rename-keys spec {:flow :flow?})
                                   {:switches #{"verbose"} :options {"name" "Ada"}})
               nil)
    "fields" (do (dialogs/draw-field-row! g 2 3 (- cols 8) false "Ada")
                  (dialogs/draw-toggle-row! g 2 5 (- cols 8) true "[✓] Include files")
                  (let [p (dialogs/draw-input-item! g 2 7 (- cols 8) true "" 0 "Name")]
                    [(.getColumn p) (.getRow p)]))
    "help" (select-keys (components/help-overlay! g cols rows scroll) [:scroll :max-scroll])
    "context" (select-keys (components/context-overlay! g cols rows {} 0 #{}) [:scroll :max-scroll])
    "find" (components/find-bar! g cols 3 {:active? true :query query :hits (repeat hits nil)
                                           :index index :total total :case? case})
    "buttons" (do (components/button! g 2 3 " Normal " :example {:register? false})
                  (components/button! g 12 3 " Accent " :example {:register? false :accent? true})
                  (components/button! g 22 3 " Warn " :example {:register? false :tint :warning})
                  (components/button! g 32 3 " Plain " :example {:register? false :plain? true})
                  (components/action-button! g 2 5 "Primary" {:variant :primary})
                  (components/action-button! g 14 5 "Focused" {:is-focused true})
                  (components/action-button! g 26 5 "Secondary")
                  nil)
    "transient" (some-> (dialogs/transient-dialog! screen title body (set/rename-keys spec {:flow :flow?}))
                        (update :switches #(vec (sort %))))
    "log" (dialogs/log-view-dialog! screen title lines :tail? true)
    "markdown" (dialogs/markdown-viewer-dialog! screen title (str/join "\n" lines))
    "list" (some-> (dialogs/list-dialog! screen title (mapv #(set/rename-keys % {:section :section?}) items)
                                        {:height (when content-height :content)
                                         :enter-label enter-label
                                         :placeholder placeholder
                                         :filter? filter :multi? (= "mark" mode)
                                         :column-offset (when pane (fn [n _] (quot n 4)))})
                   (#(if (map? %) (:id %) (mapv :id %))))
    "check" (dialogs/multi-select-dialog! screen title (mapv #(assoc % :value (:id %)) items) (set initial))
    "text" (let [remaining (atom fresh)]
             (dialogs/text-view-dialog! screen title lines
                                        :refresh-fn (when fresh
                                                      (fn [] (let [result (first @remaining)]
                                                               (swap! remaining next)
                                                               result)))))
    "nested" (dialogs/text-view-dialog! screen title lines
                                        :refresh-fn (fn [] (dialogs/text-view-dialog! screen "Child" child) lines))
    "viewer" (dialogs/text-viewer-dialog! screen title (str/join "\n" lines))
    "input" (dialogs/text-input-dialog! screen title label :initial (or initial "")
                                         :flat? flat :body body :mask (first mask))
    "confirm" (dialogs/confirm-dialog! screen title message)
    "table" (dialogs/table-view-dialog! screen {:title title :csv csv})))

(def ^:private renderers
  {"list" "dialogs/list-dialog!" "check" "dialogs/multi-select-dialog!"
   "text" "dialogs/text-view-dialog!" "nested" "dialogs/text-view-dialog!" "viewer" "dialogs/text-viewer-dialog!"
   "input" "dialogs/text-input-dialog!" "confirm" "dialogs/confirm-dialog!"
   "table" "dialogs/table-view-dialog!" "transient" "dialogs/transient-dialog!"
   "log" "dialogs/log-view-dialog!" "markdown" "dialogs/markdown-viewer-dialog!"
   "find" "components/find-bar!" "buttons" "components/button!"
   "band" "transient/paint!" "fields" "dialogs/draw-input-item!"
   "help" "components/help-overlay!" "context" "components/context-overlay!"})

(defn- export-case! [dir variant cols rows {:keys [id kind keys] :as data} palette]
  (let [base (str id "-" cols "-" variant)
        input (str id "-" cols ".json")
        input-file (io/file dir "inputs" input)
        {:keys [ret frames]}
        (grid/capture! {:cols cols :rows rows :keys keys
                        :paint! (fn [{:keys [g screen]}]
                                  (backdrop! g cols rows)
                                  (let [ret (run-case! screen g cols rows data)]
                                    (frame/refresh! screen)
                                    ret))}
                       {:id base :theme variant :palette palette
                        :source {:input (str "golden/dialogs/inputs/" input)
                                 :renderer (str "com.blockether.vis.tui." (renderers kind))}})]
    (io/make-parents input-file)
    (spit input-file (str (json/write-json-str
                            (assoc (cond-> data
                                     (= kind "help") (assoc :sections ((ns-resolve 'com.blockether.vis.tui.components
                                                                                    'help-sections))))
                                   :keys (mapv #(if (keyword? %) (name %) (str "char:" %)) keys)
                                   :cols cols :rows rows :frames (count frames) :result ret)) "\n"))
    (doseq [[i value] (map-indexed vector frames)]
      (let [name (str base "-" i)]
        (grid/write-grid! (io/file dir (str name ".json")) (assoc value :id name))))
    (count frames)))

(defn export!
  "Write the grids and their input data. Return the number of grids."
  [out-dir]
  (let [prior @theme/active-theme-id]
    (try
      (reduce + (for [variant (sort (keys shared/built-in-themes))
                      :let [_ (theme/apply-theme! variant) palette (colors)]
                      [cols rows] [[58 25] [110 42]]
                      data cases]
                  (export-case! (io/file out-dir) variant cols rows data palette)))
      (finally (theme/apply-theme! prior)))))
