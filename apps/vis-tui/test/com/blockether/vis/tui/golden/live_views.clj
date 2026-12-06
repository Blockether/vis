(ns com.blockether.vis.tui.golden.live-views
  "Export live view and Ask grids from the reference painters."
  (:require [charred.api :as json]
            [clojure.java.io :as io]
            [clojure.walk :as walk]
            [com.blockether.vis.contract.wire :as wire]
            [com.blockether.vis.tui.active-live-test :as active]
            [com.blockether.vis.tui.golden.grid :as grid]
            [com.blockether.vis.tui.human-input :as ask]
            [com.blockether.vis.tui.human-input-test :as ask-test]
            [com.blockether.vis.tui.interactions :as hits]
            [com.blockether.vis.tui.primitives :as paint]
            [com.blockether.vis.tui.scene-raster :as raster]
            [com.blockether.vis.tui.scene-raster-test :as raster-test]
            [com.blockether.vis.tui.live-primitives-test :as primitives]
            [com.blockether.vis.tui.live-view :as live]
            [com.blockether.vis.tui.live-view-test :as live-test]
            [com.blockether.vis.tui.shared-theme :as shared]
            [com.blockether.vis.tui.theme :as theme])
  (:import [com.googlecode.lanterna.screen TerminalScreen]))

(defn- cases []
  (let [simple (active/review-pane)
        ;; The spinner uses the wall clock. Use paused spinners for a stable frame.
        fixture (walk/postwalk #(if (and (map? %) (= :spinner (:type %)))
                                  (assoc % :is-active false)
                                  %)
                               (primitives/fixture))
        complex (live/opened fixture)
        panel (live/opened (assoc fixture :placement :panel))
        single (fn [id]
                 (-> (assoc fixture :nodes (filterv #(= id (:id %)) (:nodes fixture)))
                     live/opened
                     (assoc :is-following false)))
        form (#'ask-test/otp-form)
        recording (live-test/recorded-ci-source)
        recorded (live/recorded-pane recording "s1")]
    [["active" {:surface :band :pane simple}]
     ["recorded" {:surface :band :pane recorded :recording recording}]
     ["inline" {:surface :inline :pane simple}]
     ["recorded-inline" {:surface :inline :pane recorded :recording recording}]
     ["primitives" {:surface :band :pane complex}]
     ["canvas" {:surface :band :pane (single "canvas")}]
     ["picture" {:surface :band :pane (single "logo-change")}]
     ["panel" {:surface :panel :pane panel}]
     ["otp" {:surface :ask :form form}]]))

(defn- stable-wire [input]
  (->> input
       (walk/prewalk #(if (set? %) (vec (sort-by pr-str %)) %))
       wire/->wire
       (walk/postwalk #(if (map? %) (into (sorted-map) %) %))))

(defn- scene-cases []
  (let [box @#'raster-test/box
        bar @#'raster-test/bar
        far (assoc box :id "far" :scale 3 :color "#00ff00" :is-emissive true)
        near (assoc box :id "near" :z 4 :color "#0000ff" :is-emissive true)
        tri (fn [faces] {:id "tri" :vertices [[-3 -3 0] [3 -3 0] [0 3 0]] :faces faces})
        front {:id "t" :mesh "tri" :x 5 :y 5 :color "#ffffff" :is-emissive true}]
    (mapv (fn [[id additions objects]]
            (let [scene (merge {:width 10 :height 10 :fov 0 :objects objects} additions)]
              {:id id :scene scene :cols 20 :rows 20
               :pixels (vec (:pixels (raster/raster scene 20 20)))}))
          [["shade" {} [(assoc box :color "#ff0000")]]
           ["emissive" {} [(assoc box :color "#123456" :is-emissive true)]]
           ["depth" {} [far near]]
           ["reverse-depth" {} [near far]]
           ["front" {:meshes [(tri [[0 1 2]])]} [front]]
           ["back" {:meshes [(tri [[0 2 1]])]} [front]]
           ["wrap" {:is-wrapping true} [(assoc box :x 15 :y 15 :scale 0.5)]]
           ["rotation" {:meshes [bar]} [(assoc box :mesh "bar" :scale 1 :rx 90 :ry 90)]]])))

(defn- write-input! [out-dir name input]
  (let [file (io/file out-dir "inputs" (str name ".json"))]
    (io/make-parents file)
    (spit file (str (json/write-json-str (stable-wire input) :escape-slash false) "\n"))))

(defn- paint! [{:keys [surface pane form cols rows now-ms]}]
  (fn [{:keys [g ^TerminalScreen screen]}]
    (.beginFrame hits/hit-map)
    (try
      (case surface
        :band (live/paint! g cols rows [pane] 1 3 now-ms)
        :panel (live/paint-panel! g 0 0 cols rows [pane] {} now-ms)
        :ask (ask/paint! g cols rows form 1 3)
        :inline (live/paint-inline-entry! g 2 4 (- cols 4) 0
                                         (:meta (first (live/inline-entries pane cols)))))
      (.commitFrame hits/hit-map)
      (.refresh screen)
      (finally (.reset hits/hit-map)))))

(defn export!
  "Write the grids and their inputs. Return the number of grids."
  [out-dir]
  (let [previous @theme/active-theme-id
        cases (vec (for [[name input] (cases), cols [44 96]]
                     [(str name "-" cols) (assoc input :cols cols :rows 30 :now-ms 1000)]))
        ids (sort (keys shared/built-in-themes))]
    (try
      (doseq [[name input] cases]
        (write-input! out-dir name input))
      (write-input! out-dir "scene-raster" (scene-cases))
      (write-input! out-dir "cell-width"
                    (mapv (fn [s] {:text s :width (paint/display-width s)})
                          ["x" "中" "여" "🚀" "👩‍💻" "é" "┌─┐" "a中b" "🇵🇱"]))
      (doseq [id ids
              :let [palette (into (sorted-map)
                                  (map (fn [[role rgb]] [role (apply format "#%02x%02x%02x" rgb)]))
                                  (:palette (theme/apply-theme! id)))]
              [name {:keys [cols rows surface] :as input}] cases]
        (let [renderer (case surface
                         :band "com.blockether.vis.tui.live-view/paint!"
                         :panel "com.blockether.vis.tui.live-view/paint-panel!"
                         :ask "com.blockether.vis.tui.human-input/paint!"
                         :inline "com.blockether.vis.tui.live-view/paint-inline-entry!")
              options {:id (str "live-views/" id "/" name) :theme id :palette palette
                       :source {:renderer renderer :input (str "golden/live_views/inputs/" name ".json")}}
              result (grid/capture! {:cols cols :rows rows :paint! (paint! input)} options)]
          (grid/write-grid! (io/file out-dir id (str name ".json")) (last (:frames result)))))
      (* (count ids) (count cases))
      (finally (theme/apply-theme! previous)))))
