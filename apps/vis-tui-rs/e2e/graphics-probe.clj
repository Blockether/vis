;; Use the TUI graphics emitters with the same two image regions as the Rust probe.
(require '[com.blockether.vis.tui.screen :as screen]
         '[com.blockether.vis.tui.terminal-image :as image])

(let [path (first *command-line-args*)
      {:keys [w h]} (image/probe-dimensions path "image/png")
      region (fn [row crop-top]
               {:row row :col 3 :img {:id "picture" :path path :mime "image/png"
                                     :width w :height h :cols 8 :rows 4 :crop-top crop-top}})
      emit (case (image/images-protocol)
             :kitty #'screen/emit-kitty-images!
             :iterm2 #'screen/emit-iterm2-images!
             nil)]
  (when emit
    (with-bindings {#'screen/*wait-for-pictures* true}
      (let [out (StringBuilder.)]
        (doseq [regions [[(region 4 0)] [(region 2 1)] []]]
          (emit out regions))
        (print (.toString out))
        (flush)))))
