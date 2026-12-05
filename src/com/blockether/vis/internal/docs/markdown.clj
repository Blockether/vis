(ns com.blockether.vis.internal.docs.markdown
  "Markdown rendering and anchors shared by the manual pages."
  (:require [clojure.string :as str])
  (:import [org.commonmark.parser Parser]
           [org.commonmark.renderer.html HtmlRenderer]
           [org.commonmark.ext.gfm.tables TablesExtension]
           [org.commonmark.ext.gfm.strikethrough StrikethroughExtension]))

(set! *warn-on-reflection* true)

(def extensions [(TablesExtension/create) (StrikethroughExtension/create)])

(def ^Parser parser
  (-> (Parser/builder)
      (.extensions extensions)
      (.build)))

(def ^:private ^HtmlRenderer md-renderer
  (-> (HtmlRenderer/builder)
      (.extensions extensions)
      (.build)))

(defn md->html ^String [^String md] (.render ^HtmlRenderer md-renderer (.parse ^Parser parser md)))

(defn strip-tags
  ^String [^String s]
  (-> s
      (str/replace #"<[^>]+>" "")
      (str/replace "&amp;" "&")
      (str/replace "&lt;" "<")
      (str/replace "&gt;" ">")
      str/trim))

(defn- slugify
  [^String s]
  (-> (strip-tags s)
      str/lower-case
      (str/replace #"[^a-z0-9]+" "-")
      (str/replace #"^-+|-+$" "")))

(defn anchors+toc
  "Inject id= on h2/h3 and return [html-with-ids toc] where toc is
   [{:level 2|3 :id :text} …] — the right-rail 'on this page' index."
  [^String html]
  (let [toc
        (atom [])

        html'
        (str/replace html
                     #"<h([23])>(.*?)</h[23]>"
                     (fn [[_ lvl inner]]
                       (let [id (slugify inner)]
                         (swap! toc conj {:level (parse-long lvl) :id id :text (strip-tags inner)})
                         (str "<h"
                              lvl
                              " id=\""
                              id
                              "\">"
                              "<a class=\"anchor\" href=\"#"
                              id
                              "\">"
                              inner
                              "</a></h"
                              lvl
                              ">"))))]

    [html' @toc]))
