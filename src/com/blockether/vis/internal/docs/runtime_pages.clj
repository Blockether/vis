(ns com.blockether.vis.internal.docs.runtime-pages
  "Read manual pages from verified package releases. This reader starts no worker."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [com.blockether.vis.contract.document :as document]
            [com.blockether.vis.internal.docs.markdown :as md]
            [com.blockether.vis.internal.runtime.packages :as packages]
            [taoensso.telemere :as tel])
  (:import [java.net URI]
           [java.nio ByteBuffer]
           [java.nio.charset StandardCharsets]
           [java.nio.file Files LinkOption OpenOption Path]
           [org.commonmark.node BulletList Heading HtmlBlock HtmlInline Image Link
            LinkReferenceDefinition Node Paragraph StrongEmphasis]
           [org.commonmark.parser Parser]
           [org.commonmark.renderer.html HtmlRenderer]
           [org.commonmark.renderer.markdown MarkdownRenderer]))

(set! *warn-on-reflection* true)

(def ^:private page-limit (* 128 1024))

(def ^:private package-limit (* 2 1024 1024))

(def ^:private no-follow (into-array LinkOption [LinkOption/NOFOLLOW_LINKS]))

(def ^:private read-options (into-array OpenOption [LinkOption/NOFOLLOW_LINKS]))

(def ^:private ^Parser parser
  (-> (Parser/builder)
      (.extensions md/extensions)
      (.maxOpenBlockParsers 32)
      (.build)))

(def ^:private ^HtmlRenderer html-renderer
  (-> (HtmlRenderer/builder)
      (.extensions md/extensions)
      (.escapeHtml true)
      (.sanitizeUrls true)
      (.build)))

(def ^:private ^MarkdownRenderer markdown-renderer
  (-> (MarkdownRenderer/builder)
      (.extensions md/extensions)
      (.build)))

(defn- reject! [message] (throw (ex-info message {:type ::invalid-docs})))

(defn- read-page!
  [^Path root ^String path limit]
  (let [file (.resolve root path)]
    (when-not (.startsWith (.normalize file) root)
      (reject! "Keep each manual file inside the package."))
    (loop [dir (.getParent file)]
      (when-not (Files/isDirectory dir no-follow)
        (reject! "Use real directories for the manual, not links."))
      (when-not (= dir root) (recur (.getParent dir))))
    (when-not (Files/isRegularFile file no-follow)
      (reject! "Use regular Markdown files, not links."))
    (with-open [input (Files/newInputStream file read-options)]
      (let [bytes (.readNBytes input (inc (long limit)))
            size (alength bytes)]

        (when (> size (long limit))
          (reject! "Keep each page at or below 128 KiB and the manual at or below 2 MiB."))
        [size (str (.decode (.newDecoder StandardCharsets/UTF_8) (ByteBuffer/wrap bytes)))]))))

(defn- children
  [^Node node]
  (take-while some?
              (iterate (fn [^Node n]
                         (.getNext n))
                       (.getFirstChild node))))

(defn- nodes [root] (tree-seq (constantly true) children root))

(defn- section-nodes
  [^Node heading]
  (take-while #(not (instance? Heading %))
              (rest (take-while some?
                                (iterate (fn [^Node n]
                                           (.getNext n))
                                         heading)))))

(defn- canon!
  [title text ^Node root toc]
  (let [top
        (children root)

        headings
        (filter #(instance? Heading %) top)

        ids
        (mapv :id toc)

        problems
        (first (section-nodes (second headings)))

        see-also
        (section-nodes (last headings))]

    (when-not (and (= (str "# " title) (first (str/split-lines text)))
                   (= (first headings) (first top))
                   (instance? Paragraph (second top))
                   (= "when-to-use" (first ids))
                   (= "see-also" (last ids))
                   (= 2 (:level (first toc)) (:level (last toc)))
                   (not-any? str/blank? ids)
                   (apply distinct? ids)
                   (instance? BulletList problems)
                   (<= 2 (count (children problems)))
                   (every? (fn [^Node item]
                             (and (instance? StrongEmphasis
                                             (some-> item
                                                     .getFirstChild
                                                     .getFirstChild))
                                  (some #(instance? Link %) (nodes item))))
                           (children problems))
                   (<= 2 (count (filter #(instance? Link %) (mapcat nodes see-also)))))
      (reject! "Use the manual page format: title, lead, When to use, and See also."))))

(defn- parse-page!
  [row text]
  (let [root
        (.parse ^Parser parser ^String text)

        all
        (vec (nodes root))]

    (doseq [node all]
      (cond (or (instance? HtmlBlock node) (instance? HtmlInline node) (instance? Image node))
            (reject! "Do not use raw HTML or images in a runtime manual.")
            (instance? Heading node)
            (let [level (.getLevel ^Heading node)]
              (when-not (and (= root (.getParent ^Node node))
                             (if (= node (.getFirstChild root)) (= 1 level) (<= 2 level 3))
                             (not-any? #(instance? Link %) (nodes node)))
                (reject! "Use one title and level two or three headings without links.")))
            (instance? LinkReferenceDefinition node) (.unlink ^Node node)))
    (let [[_ toc] (md/anchors+toc (.render html-renderer root))]
      (canon! (get row "title") text root toc)
      (assoc row
        :root root
        :anchors (set (map :id toc))))))

(defn- read-pages!
  [{:keys [runtime-dir] :as descriptor} rows]
  (packages/verify! descriptor)
  (let [pages (loop [[row & more] rows
                     left package-limit
                     pages []]

                (if row
                  (let [[size text] (read-page! runtime-dir (get row "path") (min page-limit left))]
                    (recur more (- left size) (conj pages (parse-page! row text))))
                  pages))]
    (packages/verify! descriptor)
    pages))

(defn- https-link?
  [^String dest]
  (try (let [uri (URI. dest)]
         (and (= "https" (.getScheme uri)) (.getHost uri) (nil? (.getUserInfo uri))))
       (catch java.net.URISyntaxException _ false)))

(defn- rewrite-link!
  [^Link link local core current]
  (let [dest (.getDestination link)]
    (if-let [[_ name frag] (re-matches #"(?:([a-z][a-z0-9-]{0,62})\.md)?(?:#([a-z0-9-]+))?" dest)]
      (let [target (if name (or (get local name) (get core name)) current)]
        (when-not (and (or name frag) target (or (nil? frag) (contains? (:anchors target) frag)))
          (reject! "Link to a known manual page and anchor."))
        (.setDestination link
                         (str (when name (str (:handle target) ".md")) (when frag (str "#" frag)))))
      (when-not (https-link? dest)
        (reject! "Link to a manual page, an anchor, or an HTTPS address.")))))

(defn- render-page!
  [local core {:strs [title blurb label aliases] :keys [root handle] :as page} group]
  (doseq [node
          (nodes root)

          :when (instance? Link node)]

    (rewrite-link! node local core page))
  (let [[html toc] (md/anchors+toc (.render html-renderer root))]
    {:slug handle
     :title title
     :blurb blurb
     :label label
     :aliases aliases
     :section "Runtime manuals"
     :group group
     :intro? false
     :runtime? true
     :md (.render markdown-renderer root)
     :html html
     :toc toc}))

(defn- distinct-values? [values] (= (count values) (count (set values))))

(defn read-release!
  "Validate one release and return its rows in descriptor order. Throw on invalid docs."
  [{:strs [id version display_name docs] :as descriptor} core]
  (when docs
    (when-not (and (document/valid? "runtime-package" "runtime_id" id)
                   (document/valid? "runtime-package" "docs" docs))
      (reject! "Correct the manual navigation in the package descriptor."))
    (let [rows
          (get docs "pages")

          slugs
          (map #(get % "slug") rows)

          aliases
          (mapcat #(get % "aliases") rows)]

      (when-not (and (distinct-values? slugs) (distinct-values? aliases))
        (reject! "Use each manual page handle and alias once per package."))
      (let [pages
            (mapv #(assoc % :handle (str "runtime." id "." (get % "slug")))
                  (read-pages! descriptor rows))

            local
            (into {} (map (juxt #(get % "slug") identity)) pages)

            group
            (str display_name " (" id " " version ")")]

        (mapv #(render-page! local core % group) pages)))))

(def ^:dynamic *strict?* false)

(defonce ^:private releases (atom nil))

(defn with-pinned
  "Call f with only the packages staged by the distribution build. Fail on bad docs."
  [root f]
  (packages/with-isolated-registry
    (fn []
      (when root
        (let [path (if (instance? Path root) root (.toPath (io/file root)))]
          (when-not (Files/isDirectory path no-follow)
            (reject! "Stage the pinned runtime packages in a real directory."))
          (with-open [dirs (Files/newDirectoryStream path)]
            (let [entries (vec (take 65 (iterator-seq (.iterator dirs))))]
              (when (> (count entries) 64) (reject! "Stage no more than 64 runtime packages."))
              (reduce (fn [seen ^Path child]
                        (let [descriptor (packages/register! child)
                              id (get descriptor "id")]

                          (when (or (contains? seen id) (not= id (str (.getFileName child))))
                            (reject! "Stage one package directory per runtime ID."))
                          (conj seen id)))
                      #{}
                      entries)))))
      (binding [*strict?* true]
        (f)))))

(defn- read-release
  [descriptor core]
  (if *strict?*
    (read-release! descriptor core)
    (try (read-release! descriptor core)
         (catch Exception _
           (tel/log!
             {:level :warn
              :id ::omitted
              :data {:runtime-id (get descriptor "id") :version (get descriptor "version")}}
             "Runtime manual pages failed validation. No pages from this release are shown.")
           []))))

(defn- release-key [{:strs [id version] :keys [digest]}] [id version digest])

(defn snapshot
  "Return one ordered set of page rows and their unique aliases. Core pages take precedence."
  [descriptors core revision]
  (let [ids
        (frequencies (map #(get % "id") descriptors))

        _
        (when (and *strict?* (some #(> % 1) (vals ids)))
          (reject! "Use only one staged release per runtime ID."))

        active
        (filter #(= 1 (get ids (get % "id"))) descriptors)

        keys
        (mapv release-key active)

        old
        @releases

        known
        (when (and (not *strict?*) (= revision (:revision old))) (:by-key old))

        by-key
        (into {}
              (map (fn [key descriptor]
                     [key
                      (if (contains? known key) (get known key) (read-release descriptor @core))])
                   keys
                   active))

        pages
        (into [] (mapcat by-key) keys)

        aliases
        (->> pages
             (mapcat (fn [{:keys [aliases slug]}]
                       (map #(vector % slug) aliases)))
             (group-by first)
             (into {}
                   (keep (fn [[alias pairs]]
                           (when (and (= 1 (count pairs)) (not (contains? @core alias)))
                             (first pairs))))))]

    (when-not *strict?* (reset! releases {:revision revision :by-key by-key}))
    {:pages pages :aliases aliases}))
