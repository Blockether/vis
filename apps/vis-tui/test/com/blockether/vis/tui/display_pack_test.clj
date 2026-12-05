(ns com.blockether.vis.tui.display-pack-test
  (:require [charred.api :as json]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [com.blockether.vis.tui.markdown-layout :as layout]
            [com.blockether.vis.tui.render :as render]
            [lazytest.core :refer [defdescribe expect it]])
  (:import [java.util Locale]))

(defn- labels
  []
  (->> (-> "META-INF/vis-display-pack/registry.json"
           io/resource
           slurp
           json/read-json
           (get "languages"))
       (mapcat (fn [{:strs [id jvm]}]
                 (when jvm (concat [id] (get jvm "fence") (get jvm "execution")))))
       (into (sorted-set))))

(def ^:private source "value = \"long value\"\n(define value 42)\n")

(defn- cases
  []
  (let [ids
        (labels)

        spellings
        (concat ids
                (map #(str (.toUpperCase ^String (subs % 0 1) Locale/ROOT) (subs % 1)) ids)
                ["unlisted-provider" "" nil])]

    (for [id
          spellings

          text
          [source (str "\u001b[33m" source "\u001b[0m") "\tvalue = \"漢字 🐦\"\n"]]

      [id text])))

(defn- paint
  [[id text]]
  {:fence (mapv #(mapv :text (:runs %))
                (#'layout/code-block->lines [:code {:lang id} text] 12 {:code-spacing? false}))
   :rich (layout/color-source text id)
   :execution (#'render/folded-code-rows text id 12)})

(defn- paint-text
  []
  (str/replace (with-out-str (doseq [case (cases)]
                               (prn (paint case))))
               "\u001b"
               "\\u001b"))

(defn record!
  "Record the ANSI rows from the production renderers in case order."
  [path]
  (spit path (paint-text) :encoding "UTF-8"))

(defdescribe display-pack-paint-test
             (it "keeps the recorded fence, rich code, and execution text"
                 (let [expected
                       (slurp (io/resource "display-pack-paint.edn") :encoding "UTF-8")

                       actual
                       (paint-text)]

                   (expect (= expected actual)))))
