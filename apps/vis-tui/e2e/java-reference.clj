;; Run through java-reference.sh; this loads only the pinned Java renderer.
(require '[com.blockether.vis.tui.golden.transcript :as transcript]
         '[com.blockether.vis.tui.golden.gallery :as gallery]
         '[com.blockether.vis.tui.golden.grid :as grid]
         '[com.blockether.vis.tui.golden.composer :as composer]
         '[com.blockether.vis.tui.theme :as theme]
         '[clojure.java.io :as io])
(def out (first *command-line-args*))
(def reasoning (clojure.string/join "\n\n" (map #(str "Reasoning paragraph " % ": inspect the code and verify the result.") (range 1 9))))
(doseq [t ["vis-light" "vis-dark"] w [36 96]
        state [:closed :digest :open]
        :let [case {:id "reference" :role :assistant :text ""
                    :iterations [{:thinking reasoning :forms [{:code "print(2 + 2)" :stdout "4" :duration-ms 1200}]}]
                    :digest-open (= state :digest) :open (= state :open)}
              _ (theme/apply-theme! t)
              opts {:id (str "thinking-" (name state)) :theme t
                    :source {:renderer "Java/Clojure b300b622" :input "reference"}
                    :palette (#'gallery/palette (theme/apply-theme! t))}]]
  (grid/write-grid! (io/file out (str t "-" w "-" (name state) ".json"))
                    (#'transcript/paint case w opts)))
(doseq [t ["vis-light" "vis-dark"]
        case (#'composer/cases)
        :when (#{"queue-running" "queue-marked" "queue-focus" "queue-single"} (:id case))
        :let [_ (theme/apply-theme! t)
              name (str (:id case) "-130-" t)
              opts {:id name :theme t :palette (#'composer/palette)
                    :source {:renderer "Java/Clojure b300b622" :input (:id case)}}
              frame (first (:frames (grid/capture! {:cols 130 :rows 14
                        :paint! #(#'composer/paint! (:g %) case 130)} opts)))]]
  (grid/write-grid! (io/file out (str name ".json")) frame))
(shutdown-agents)
