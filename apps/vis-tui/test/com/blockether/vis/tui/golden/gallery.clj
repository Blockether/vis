(ns com.blockether.vis.tui.golden.gallery
  "Export the production paints used by the TUI gallery tests."
  (:require [charred.api :as json]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.walk :as walk]
            [com.blockether.vis.contract.wire :as wire]
            [com.blockether.vis.tui.cancelled-gallery-test :as cancelled]
            [com.blockether.vis.tui.capture :as cap]
            [com.blockether.vis.tui.components :as components]
            [com.blockether.vis.tui.dialogs :as dialogs]
            [com.blockether.vis.tui.dialogs-test :as dialog-tests]
            [com.blockether.vis.tui.docs-screenshots-test :as docs]
            [com.blockether.vis.tui.golden.grid :as grid]
            [com.blockether.vis.tui.human-input :as human-input]
            [com.blockether.vis.tui.interactions :as interactions]
            [com.blockether.vis.tui.live-view :as live-view]
            [com.blockether.vis.tui.live-view-fixture :as fixture]
            [com.blockether.vis.tui.live-view-test :as live-tests]
            [com.blockether.vis.tui.render :as render]
            [com.blockether.vis.tui.shared-theme :as shared-theme]
            [com.blockether.vis.tui.shell-gallery-test :as shell]
            [com.blockether.vis.tui.theme :as theme]))

(def ^:private draw-bubble "com.blockether.vis.tui.render/draw-chat-bubble!")

(def ^:private draw-live "com.blockether.vis.tui.live-view/paint!")

(def ^:private draw-form "com.blockether.vis.tui.human-input/paint!")

(def ^:private dialog-ns "com.blockether.vis.tui.dialogs/")

(def ^:private components-ns "com.blockether.vis.tui.components/")

(defn- activity-case
  [id capture renderer-input open?]
  {:id id
   :renderer draw-bubble
   :fixture (str "vis-contract/fixtures/" renderer-input ".json")
   :part (if open? "open" "closed")
   :paint #(capture open?)})

(defn- docs-cases
  []
  (concat (for [kind [:ask :live-running :live-stop]]
            {:id (str "docs-" (name kind))
             :renderer (if (= kind :ask) draw-form draw-live)
             :paint #(#'docs/capture-pane kind)})
          (for [[finding? id] [[true "nesting-finding"] [false "nesting-clear"]]]
            {:id id :renderer draw-bubble :paint #(#'docs/capture-nesting finding?)})))

(defn- live-cases
  []
  [{:id "live-ci-tail"
    :renderer draw-live
    :paint #(#'live-tests/paint-frames
              [(update (#'live-tests/pane :rows 20) :view assoc :created-at 0)]
              96
              26)}
   {:id "live-ci-short"
    :renderer draw-live
    :paint
    #(#'live-tests/paint-frames [(update (#'live-tests/pane) :view assoc :created-at 0)] 96 26)}
   {:id "live-progress"
    :renderer draw-live
    :paint #(#'live-tests/paint-frames
              [(live-view/opened (assoc (#'live-tests/mounted
                                         {}
                                         (fixture/progress "done"
                                                           {:label "Finished" :done 15 :total 18}))
                                   :created-at 0))]
              80
              20)}])

(defn- dialog-case
  [id renderer f input placement]
  (let [{:keys [cols rows region keys frame] :or {keys [:esc] frame first}}
        placement

        opts
        {:cols cols :rows rows :keys keys}

        region-binding
        (when-let [{:keys [width anchor-row]} region]
          {:width (constantly width) :anchor-row anchor-row})]

    {:id id
     :renderer (str dialog-ns renderer)
     :frame frame
     :input (merge input (dissoc placement :frame) {:keys keys})
     :paint #(cap/capture! (assoc opts
                             :paint! (fn [{:keys [screen g]}]
                                       (when-let [{:keys [text repeat-rows]} (:underlay placement)]
                                         (dotimes [row repeat-rows]
                                           (.putString
                                             ^com.googlecode.lanterna.graphics.TextGraphics g
                                             0
                                             (int row)
                                             ^String text)))
                                       (binding [dialogs/*dialog-region* region-binding]
                                         (f screen)))))}))

(defn- dialog-cases
  []
  (let [items
        (#'dialog-tests/numbered-items 3)

        list!
        #(dialogs/list-dialog! % "Items" items {})

        region
        {:width 40 :anchor-row 2}

        size
        {:cols 80 :rows 30}

        band
        (assoc size :region region)

        title
        "Delete session"

        question
        "Permanently delete Draft one alpha? This cannot be undone."

        menu-items
        [{:id :a :label "Rename"} {:id :b :label "Delete"}]

        sessions
        (mapv (fn [idx]
                {"id" (str idx) "title" (str "Session " idx) "turn_count" idx})
              (range 50))

        options
        (mapv #(str "Option " %) (range 50))

        choices
        {:type :select
         :label "Choices"
         :is-multiple true
         :value ["beta"]
         :options [{:value "alpha" :label "Alpha"} {:value "beta" :label "Alpha"}]}]

    [(dialog-case "dialog-list" "list-dialog!" list! {:title "Items" :items items :options {}} size)
     (dialog-case "dialog-list-in-band"
                  "list-dialog!"
                  list!
                  {:title "Items" :items items :options {}}
                  band)
     (dialog-case "dialog-confirm-in-band"
                  "confirm-dialog!"
                  #(dialogs/confirm-dialog! % title question)
                  {:title title :question question}
                  band)
     (dialog-case "dialog-select-shadow"
                  "select-dialog!"
                  #(dialogs/select-dialog! % "Menu" menu-items)
                  {:title "Menu" :items menu-items}
                  (assoc band
                    :cols 60
                    :underlay {:text (apply str (repeat 40 "x")) :repeat-rows 30}))
     (dialog-case "dialog-session-page"
                  "session-picker-dialog!"
                  #(dialogs/session-picker-dialog! % sessions nil)
                  {:sessions sessions}
                  (assoc size
                    :keys [:page-down :enter]
                    :frame last))
     (dialog-case "dialog-multi-select-page"
                  "multi-select-dialog!"
                  #(dialogs/multi-select-dialog! % "Options" options)
                  {:title "Options" :items options}
                  (assoc size
                    :keys [:page-down \space :enter]
                    :frame last))
     (dialog-case "dialog-live-choice"
                  "live-input-value!"
                  #(dialogs/live-input-value! % choices)
                  {:node choices}
                  (assoc size :keys [:enter]))]))

(defn- component-cases
  []
  (let [label
        " ↓ latest "

        state
        {:active? true :query "ab" :hits [] :index 0 :case? false :total 0}]

    [{:id "component-jump-bottom"
      :renderer (str components-ns "button!")
      :input {:column 148 :row 32 :label label :kind :jump-bottom}
      :paint #(cap/capture! {:cols 160
                             :rows 34
                             :paint! (fn [{:keys [g]}]
                                       (components/button! g 148 32 label :jump-bottom))})}
     {:id "component-find"
      :renderer (str components-ns "find-bar!")
      :input {:cols 120 :text-top 5 :search state}
      :paint #(cap/capture! {:cols 120
                             :rows 9
                             :paint! (fn [{:keys [g]}]
                                       (components/find-bar! g 120 5 state))})}]))

(defn- cases
  []
  (concat [(activity-case "shell-closed" #'shell/capture "activity-shell" false)
           (activity-case "shell-open" #'shell/capture "activity-shell" true)
           (activity-case "cancelled-closed" #'cancelled/capture "activity-cancelled" false)
           (activity-case "cancelled-open" #'cancelled/capture "activity-cancelled" true)]
          (docs-cases)
          (live-cases)
          (dialog-cases)
          (component-cases)))

(defn- capture-case
  [opts paint]
  (let [args
        (atom nil)

        original-format
        render/format-answer-with-thinking-data*

        original-form
        human-input/paint!

        original-live
        live-view/paint!

        original-bubble
        render/draw-chat-bubble!]

    (.beginFrame interactions/hit-map)
    (try
      (let [result
            (with-redefs [cap/capture! #(grid/capture! % opts)
                          render/format-answer-with-thinking-data*
                          (fn [& args*]
                            (swap! args assoc :format-activity-args args*)
                            (apply original-format args*))
                          render/draw-chat-bubble!
                          (fn [g bubble x y width paint-opts]
                            (swap! args assoc
                              :bubble
                              {:x x :y y :width width :options paint-opts :role (:role bubble)})
                            (original-bubble g bubble x y width paint-opts))
                          live-view/paint!
                          (fn [g cols rows panes top height & [now]]
                            (swap! args assoc
                              :live-view
                              {:cols cols
                               :rows rows
                               :panes panes
                               :content-top top
                               :prompt-h height
                               :now-ms (or now 12000)})
                            (original-live g cols rows panes top height (or now 12000)))
                          human-input/paint! (fn [g cols rows form & more]
                                               (when (= 3 (count more))
                                                 (let [[top height queued] more]
                                                   (swap! args assoc
                                                     :human-input
                                                     {:cols cols
                                                      :rows rows
                                                      :form form
                                                      :content-top top
                                                      :prompt-h height
                                                      :queued queued})))
                                               (apply original-form g cols rows form more))]

              (paint))]
        [result @args])
      (finally (.reset interactions/hit-map)))))

(defn- write-input!
  [file input]
  (let [ordered-sets
        (walk/prewalk #(if (set? %) (vec (sort-by pr-str %)) %) input)

        stable
        (walk/postwalk #(if (map? %) (into (sorted-map) %) %) (wire/->wire ordered-sets))]

    (io/make-parents file)
    (spit file
          (str (str/join "\n"
                         (map str/trimr
                              (str/split-lines
                                (json/write-json-str stable :indent-str "  " :escape-slash false))))
               "\n"))))

(defn- palette
  [theme-map]
  (into (sorted-map)
        (map (fn [[role rgb]]
               [role (apply format "#%02x%02x%02x" rgb)]))
        (:palette theme-map)))

(defn- export-case!
  [out-dir theme-id colors {:keys [id renderer fixture part paint frame input] :or {frame last}}]
  (let [grid-id
        (str theme-id "/" id)

        input-file
        (str "golden/gallery/inputs/" id ".json")

        source
        (array-map :renderer renderer :input (if fixture (str fixture "#" part) input-file))

        opts
        {:id grid-id :theme theme-id :source source :palette colors}

        [capture captured-input]
        (capture-case opts paint)]

    (when-not fixture
      (write-input! (io/file out-dir "inputs" (str id ".json")) (or input captured-input)))
    (grid/write-grid! (io/file out-dir theme-id (str id ".json")) (frame (:frames capture)))))

(defn export!
  "Write the gallery grids and return the number of grids."
  [out-dir]
  (let [previous
        @theme/active-theme-id

        cases
        (vec (cases))

        ids
        (sort (keys shared-theme/built-in-themes))]

    (try (doseq [id
                 ids

                 :let [colors
                       (palette (theme/apply-theme! id))]
                 case
                 cases]

           (export-case! out-dir id colors case))
         (* (count ids) (count cases))
         (finally (theme/apply-theme! previous)))))
