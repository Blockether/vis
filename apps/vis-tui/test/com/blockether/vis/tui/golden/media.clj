(ns com.blockether.vis.tui.golden.media
  "Capture native media escapes and the media component paints."
  (:require [charred.api :as json]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.walk :as walk]
            [com.blockether.vis.tui.artifact-inspector :as inspector]
            [com.blockether.vis.tui.artifact-inspector-test :as fixtures]
            [com.blockether.vis.tui.golden.grid :as grid]
            [com.blockether.vis.tui.live-view :as live]
            [com.blockether.vis.tui.shared-theme :as shared]
            [com.blockether.vis.tui.terminal-image :as image]
            [com.blockether.vis.tui.theme :as theme]
            [com.blockether.vis.tui.video-test :as video-fixture])
  (:import [com.googlecode.lanterna TerminalSize]
           [com.googlecode.lanterna.screen Screen]
           [java.nio ByteBuffer]
           [java.nio.file Files]
           [java.util Base64]))

(defn- write-json! [out x]
  (io/make-parents out)
  (spit out (str (json/write-json-str x :escape-slash false) "\n")))

(defn- fixture [name]
  (json/read-json (slurp (io/resource (str "vis-contract/fixtures/" name ".json")))))

(defn- keys-as [from to value]
  (walk/postwalk (fn [x]
                  (if (map? x)
                    (into {} (map (fn [[k v]] [(keyword (str/replace (name k) from to)) v])) x)
                    x))
                value))

(defn- picture-input [before? decoded?]
  (let [pic (fn [name]
              (let [{:strs [picture width height]}
                    (first (filter #(= name (get % "name")) (get (fixture "app-pictures") "accepted")))]
                (cond-> (assoc picture "width" width "height" height)
                  (not decoded?) (assoc "data" "AA=="))))]
    (cond-> (merge (pic "png") {"id" "picture" "type" "image" "alt" "図 é ┌ 🚀 source screenshot"})
      before? (assoc "before" (pic "gif")))))

(defn- sub-grid [^Screen screen rect opts]
  (let [{:keys [x y width height]} rect]
    (#'grid/raw-grid (TerminalSize. (int width) (int height))
                    #(.getBackCharacter screen (int (+ x %1)) (int (+ y %2)))
                    opts)))

(defn- picture-grid [node cols opts]
  (let [entries (#'live/node-rows (-> (keys-as "_" "-" node) (assoc :type :image)) {:text-w cols})
        width (+ cols 3)
        rows (count entries)
        result (volatile! nil)]
    (grid/capture! {:cols (+ width 1) :rows rows
                    :paint! (fn [{:keys [g screen]}]
                              (doseq [[y entry] (map-indexed vector entries)]
                                (if (= :picture (:kind entry))
                                  (#'live/paint-picture! g 0 y width entry)
                                  (#'live/paint-plain! g 0 y width theme/dialog-hint (:text entry))))
                              (vreset! result (sub-grid screen {:x 1 :y 0 :width width :height rows} opts)))}
                   opts)
    @result))

(defn- inspector-input [mode]
  (if (= mode "empty")
    {:staged [] :sent [] :produced [] :error "Artifact index unavailable" :selected 0}
    {:staged (keys-as "-" "_" fixtures/staged)
     :sent [{:name "clipboard.png" :mime "image/png" :label "PNG · 940x1064"}]
     :produced (conj fixtures/produced {"filename" "図 ┌ 🚀 é.png" "media_type" "image/png"
                                      "size" 50962 "storage" "reference" "path" "/tmp/work/図 image.png"
                                      "version" 2 "iteration_id" "iteration-new" "index" 3})
     :selected (if (= mode "scroll") 3 0)
     :loading (= mode "loading")}))

(defn- inspector-grid [input cols rows opts]
  (let [result (volatile! nil)
        component (inspector/inspector-modal-component
                   (keys-as "_" "-" (:staged input)) (:sent input) (:produced input) (:error input)
                   (when (:loading input) {:thumbnail #(when (= :staged (:source %)) :loading)}))
        state (assoc (:init component) :selected (:selected input))
        geom ((:measure component) state cols rows)
        state ((:reconcile component) state geom)]
    (grid/capture! {:cols cols :rows rows
                    :paint! (fn [{:keys [g screen]}]
                              ((:paint component) g state geom)
                              (vreset! result (sub-grid screen {:x (inc (get-in geom [:bounds :left]))
                                                              :y (:content-top geom)
                                                              :width (get-in geom [:bounds :inner-w])
                                                              :height (:content-h geom)} opts)))}
                   opts)
    @result))

(defn- media-input [mode]
  (if (= mode "url")
    (let [case (first (filter #(= "media-url" (get % "name")) (get (fixture "ui-media") "cases")))]
      (merge (get-in case ["expect" "value"]) {"id" "media-url" "type" "media" "alt" "A recording from the web"}))
    (let [nodes (tree-seq #(seq (get % "children")) #(get % "children") {"children" (get (fixture "live-primitives") "nodes")})]
      (first (filter #(= "media" (get % "type")) nodes)))))

(defn- media-grid [node cols opts]
  (let [node (-> (keys-as "_" "-" node) (assoc :type :media) (update :kind keyword))
        entries (#'live/node-rows node {:text-w cols})
        width (+ cols 3)
        rows (count entries)
        result (volatile! nil)]
    (grid/capture! {:cols (+ width 1) :rows rows
                    :paint! (fn [{:keys [g screen]}]
                              (doseq [[y entry] (map-indexed vector entries)]
                                (#'live/paint-entry! g 0 y width (:id node) entry))
                              (vreset! result (sub-grid screen {:x 1 :y 0 :width width :height rows} opts)))}
                   opts)
    @result))

(defn- viewer-input [mode]
  {:images [{:name "Before ┌ é.png" :label "PNG · 940x1064" :width 940 :height 1064}
            {:name "Screenshot 🚀 without dimensions.png" :label "File on gateway"}]
   :selected (if (= mode "missing") 1 0)
   :zoom (if (= mode "zoom") 1.5 1.0)})

(defn- viewer-grid [input cols rows opts]
  (let [result (volatile! nil)
        component (inspector/image-viewer-component (:images input) (:selected input) {})
        state (assoc (:init component) :zoom (:zoom input))
        geom ((:measure component) state cols rows)]
    (grid/capture! {:cols cols :rows rows
                    :paint! (fn [{:keys [g screen]}]
                              ((:paint component) g state geom)
                              (vreset! result (sub-grid screen {:x (inc (get-in geom [:bounds :left]))
                                                              :y (:content-top geom)
                                                              :width (get-in geom [:bounds :inner-w])
                                                              :height (:content-h geom)} opts)))}
                   opts)
    @result))

(defn- export-escapes! [out]
  (let [ui (get (fixture "ui-media") "cases")
        pics (get (fixture "app-pictures") "accepted")
        inputs (concat (for [name ["png" "gif" "jpeg" "webp"]
                             :let [case (first (filter #(= name (get % "name")) ui))]]
                         [(str "ui-" name) (get-in case ["request" "data"])])
                       (for [name ["png" "jpeg" "gif" "webp lossless"]
                             :let [case (first (filter #(= name (get % "name")) pics))]]
                         [(str "app-" (str/replace name " " "-")) (get-in case ["picture" "data"])])
                       [["multi-chunk" (apply str (repeat 12000 \A))]])
        box {:cols 10 :rows 6 :crop-top 2 :crop-bottom 1 :img-w 100 :img-h 120}
        pos (assoc box :id 5 :placement-id 17)
        payloads (mapv (fn [[id b64]]
                         (let [b (.decode (Base64/getDecoder) ^String b64)]
                           {:id id :data b64 :kitty (image/encode-kitty b box)
                            :iterm2 (image/encode-iterm2 b box) :transmit (image/kitty-transmit b 5)}))
                       inputs)]
    (write-json! (io/file out "escapes.json")
                 {:payloads payloads :place (image/kitty-place pos)
                  :delete (image/kitty-delete-placement 5 17) :free (image/kitty-free-image 5)})
    1))

(defn- zero-mp4-dates!
  "Set both dates in the version-zero JCodec headers to the MP4 epoch."
  [^ByteBuffer bytes start end]
  (loop [at (long start)]
    (when (< at (long end))
      (let [size (Integer/toUnsignedLong (.getInt bytes (int at)))
            tag (.getInt bytes (int (+ at 4)))
            wide? (= size 1)
            next (+ at (if wide? (.getLong bytes (int (+ at 8))) size))
            body (+ at (if wide? 16 8))]
        (assert (<= body next (long end)) "Invalid atom in the reference clip")
        (cond
          ;; moov, trak, mdia
          (#{0x6d6f6f76 0x7472616b 0x6d646961} tag)
          (zero-mp4-dates! bytes body next)

          ;; mvhd, tkhd, mdhd: version and flags, creation date, modification date.
          (#{0x6d766864 0x746b6864 0x6d646864} tag)
          (do (assert (and (<= (+ body 12) next) (zero? (.get bytes (int body)))))
              (.putLong bytes (int (+ body 4)) 0)))
        (recur next)))))

(defn- export-clip! [out]
  (let [data (Files/readAllBytes (.toPath ^java.io.File (#'video-fixture/reference-clip)))]
    (zero-mp4-dates! (ByteBuffer/wrap data) 0 (alength data))
    (with-open [stream (io/output-stream out)]
      (.write ^java.io.OutputStream stream data))))

(defn export!
  "Write the media grids and escapes. Return the number of outputs."
  [out-dir]
  (let [previous @theme/active-theme-id
        cases (concat (for [cols [34 62] [mode before? decoded?] [["single" false true]
                                                                ["compare" true true]
                                                                ["placeholder" true false]]]
                        {:name (str "picture-" mode "-" cols) :renderer "com.blockether.vis.tui.live-view/paint-picture!"
                         :model {:kind "picture" :node (picture-input before? decoded?) :cols cols}})
                      (for [[cols rows] [[38 18] [96 40]] mode ["loading" "scroll" "empty"]]
                        {:name (str "inspector-" mode "-" cols) :renderer "com.blockether.vis.tui.artifact-inspector/inspector-modal-component"
                         :model {:kind "inspector" :input (inspector-input mode) :cols cols :rows rows}})
                      (for [cols [34 62] mode ["compare" "url"]]
                        {:name (str "media-" mode "-" cols) :renderer "com.blockether.vis.tui.live-view/paint-entry!"
                         :model {:kind "media" :node (media-input mode) :cols cols}})
                      (for [[cols rows] [[38 18] [96 40]] mode ["zoom" "missing"]]
                        {:name (str "viewer-" mode "-" cols) :renderer "com.blockether.vis.tui.artifact-inspector/image-viewer-component"
                         :model {:kind "viewer" :input (viewer-input mode) :cols cols :rows rows}}))
        ids (sort (keys shared/built-in-themes))]
    (try
      (doseq [{:keys [name model]} cases]
        (write-json! (io/file out-dir "inputs" (str name ".json")) model))
      (doseq [id ids
              :let [applied (theme/apply-theme! id)
                    palette (into (sorted-map)
                                  (map (fn [[role rgb]] [(clojure.core/name role) (apply format "#%02x%02x%02x" rgb)]))
                                  (:palette applied))]
              {:keys [name model renderer]} cases
              :let [opts {:id (str "media/" id "/" name) :theme id :palette palette
                          :source {:renderer renderer :input (str "golden/media/inputs/" name ".json")}}
                    captured (case (:kind model)
                               "picture" (picture-grid (:node model) (:cols model) opts)
                               "media" (media-grid (:node model) (:cols model) opts)
                               "viewer" (viewer-grid (:input model) (:cols model) (:rows model) opts)
                               "inspector" (inspector-grid (:input model) (:cols model) (:rows model) opts))]]
        (grid/write-grid! (io/file out-dir (str id "-" name ".json")) captured))
      (export-clip! (io/file out-dir "inputs" "moving-bar.mp4"))
      (+ 1 (* (count ids) (count cases)) (export-escapes! out-dir))
      (finally (theme/apply-theme! previous)))))
