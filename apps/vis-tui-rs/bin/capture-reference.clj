;; Run from apps/vis-tui in the pinned reference worktree. See docs/CAPTURE.md.
(require '[charred.api :as json]
         '[clojure.java.io :as io]
         '[clojure.string :as str]
         '[com.blockether.vis.tui.capture :as cap]
         '[com.blockether.vis.tui.golden.gallery :as gallery]
         '[com.blockether.vis.tui.theme :as theme])
(import '[com.googlecode.lanterna TextCharacter])

(defn export-grids! [out theme-id]
  (let [colors (#'gallery/palette (theme/apply-theme! theme-id))]
    (doseq [case (#'gallery/docs-cases)]
      (println (#'gallery/export-case! out theme-id colors case)))))

(defn rgb [value fallback]
  (let [value (if (= "default" value) fallback value)]
    (when-not (and value (re-matches #"#[0-9a-f]{6}" value))
      (throw (ex-info "Expected an RGB color in a documentation grid" {:color value})))
    (mapv #(Integer/parseInt (subs value % (+ % 2)) 16) [1 3 5])))

(defn raster-cells [{:keys [palette styles lines cols]}]
  (let [paper (:terminal-bg palette)
        ink (:text-fg palette)
        styles (mapv (fn [{:keys [fg bg reverse] :as style}]
                       (let [fg (rgb fg ink)
                             bg (rgb bg paper)]
                         (assoc style :fg (if reverse bg fg) :bg (if reverse fg bg))))
                     styles)]
    (mapv (fn [line]
            (let [row (into []
                            (mapcat (fn [[text index]]
                                      (let [style (nth styles index)]
                                        (for [^TextCharacter c (TextCharacter/fromString text)]
                                          (do (when (.isDoubleWidth c)
                                                (throw (ex-info "Wide cell in a documentation grid" {:text text})))
                                              (assoc style :ch (.getCharacterString c)))))))
                            line)]
              (when-not (= cols (count row))
                (throw (ex-info "Incorrect documentation grid width" {:cols cols :actual (count row)})))
              row))
          lines)))

(defn raster-grid! [out file]
  (let [{:keys [format theme] :as grid} (json/read-json (slurp file) :key-fn keyword)
        name (-> (io/file file) .getName (str/replace #"^docs-|\.json$" ""))]
    (when-not (= "vis-tui-grid/1" format)
      (throw (ex-info "Expected vis-tui-grid/1" {:file file})))
    (theme/apply-theme! theme)
    (println (cap/shot! {:grid (raster-cells grid) :out (io/file out (str name ".png"))}))))

(let [[command out & args] *command-line-args*]
  (case command
    "export" (doseq [theme-id args] (export-grids! out theme-id))
    "raster" (doseq [file args] (raster-grid! out file))
    (throw (ex-info "Expected export OUT THEME... or raster OUT GRID.json..." {}))))
(shutdown-agents)
