(ns com.blockether.vis.internal.docs.core-test
  "Documentation rendering, navigation, supported features and Python examples."
  (:require [charred.api :as json]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [com.blockether.vis.internal.docs.core :as docs]
            [com.blockether.vis.internal.docs.corpus :as doc-corpus]
            [com.blockether.vis.test-prose :as prose]
            [lazytest.core :refer [defdescribe expect it]]))

(defdescribe
  python-presentation-test
  (it
    "resolves screenshot sources and full-size links in both modes"
    (let [{:keys [pages] :as site} (docs/collect)]
      (doseq [[slug image] [["human-input" "ask"] ["live-views" "live-running"]
                            ["live-views" "live-stop"] ["extension-design" "nesting-finding"]
                            ["extension-design" "nesting-clear"] ["index" "ios-conversation"]
                            ["index" "ios-sessions"] ["index" "ios-project"]
                            ["index" "desktop-conversation"] ["index" "desktop-settings"]
                            ["index" "desktop-release"] ["index" "tui-conversation"]
                            ["index" "tui-sessions"] ["index" "tui-settings"]]
              mode [:static :live]
              :let [page (first (filter #(= slug (:slug %)) pages))
                    html (docs/page-html site page mode)
                    path (str (when (= mode :live) "/docs/") "assets/screenshots/" image ".png")]]

        (expect (str/includes? html (str "src=\"" path "\"")))
        (expect (str/includes? html (str "href=\"" path "\"")))))))

(defdescribe
  dropdown-assets-test
  (it "copies and serves the shared dropdown modules with a JavaScript media type"
      (doseq [name
              ["select.js" "select-init.js"]

              :let [response
                    (docs/handle {:uri (str "/docs/assets/" name)})]]

        (expect (= (str "assets/" name) (get @#'docs/asset-files (str "vis-docs/assets/" name))))
        (expect (= 200 (:status response)))
        (expect (= "text/javascript; charset=utf-8" (get-in response [:headers "content-type"])))
        (when-let [body (:body response)]
          (with-open [in ^java.io.InputStream body]
            (expect (str/includes? (slurp in) "mountSelects")))))))

(defdescribe
  search-test
  (it
    "serves a live JSON index whose sections answer their page's own anchors"
    (let [{:keys [pages]}
          (docs/collect)

          anchors
          (into {} (map (juxt :slug #(set (map :id (:toc %))))) pages)

          {:keys [status headers body]}
          (docs/handle {:uri "/docs/assets/search.json" :headers {}})

          entries
          (:pages (json/read-json body :key-fn keyword))

          slug-of
          (fn [href]
            (-> href
                (str/replace #"^/docs/" "")
                (str/split #"#")
                first))]

      (expect (= 200 status))
      (expect (= "application/json; charset=utf-8" (get headers "content-type")))
      (expect (= (count pages) (count (distinct (map (comp slug-of :href) entries)))))
      (doseq [{:keys [slug]} pages]
        (expect (some #(and (= slug (slug-of (:href %))) (str/blank? (:heading %))) entries)
                (str slug " has no lead section in the search index")))
      (doseq [{:keys [href]}
              entries

              :let [frag
                    (second (str/split href #"#"))]
              :when frag]

        (expect (contains? (get anchors (slug-of href)) frag)
                (str href " points at no anchor on its page")))))
  (it "writes the static index beside the pages it searches"
      (let [dir (io/file (System/getProperty "java.io.tmpdir")
                         (str "vis-docs-search-" (java.util.UUID/randomUUID)))]
        (try (let [built (docs/build-site! dir {:public? true})
                   entries (:pages (json/read-json (slurp (io/file dir "assets" "search.json"))
                                                   :key-fn
                                                   keyword))]

               (expect (= (count (:pages built))
                          (count (distinct (map #(-> (:href %)
                                                     (str/split #"#")
                                                     first
                                                     (str/replace #".html$" ""))
                                                entries)))))
               (expect (some #(= "index.html" (:href %)) entries))
               ;; The home page links this file for clients in other languages.
               (let [published (json/read-json (slurp (io/file dir "openapi.json")))]
                 (expect (= "3.1.1" (get published "openapi")))
                 (expect (contains? (get published "paths") "/v1/sessions")))
               (doseq [{:keys [href]} entries]
                 (expect (re-find #"^[a-z0-9-]+\.html(#|$)" href)
                         (str href " is not a static page link"))))
             (finally (doseq [f (reverse (file-seq dir))]
                        (.delete f)))))))

(defdescribe
  screenshot-assets-test
  (it "serves every screenshot as a PNG and includes it in static assets"
      (doseq [name
              ["ask" "live-running" "live-stop" "nesting-finding" "nesting-clear" "ios-conversation"
               "ios-sessions" "ios-project" "desktop-conversation" "desktop-settings"
               "desktop-release" "tui-conversation" "tui-sessions" "tui-settings"]

              :let [rel
                    (str "screenshots/" name ".png")

                    response
                    (docs/handle {:uri (str "/docs/assets/" rel)})]]

        (expect (= (str "assets/" rel) (get @#'docs/asset-files (str "vis-docs/assets/" rel))))
        (expect (= 200 (:status response)))
        (expect (= "image/png" (get-in response [:headers "content-type"])))
        (with-open [body ^java.io.InputStream (:body response)]
          (expect (= [137 80 78 71 13 10 26 10] (vec (repeatedly 8 #(.read body)))))))))

(defdescribe
  council-diagrams-test
  (it
    "renders linked diagrams in both modes and serves their source assets"
    (let [{:keys [pages] :as site}
          (docs/collect)

          page
          (first (filter #(= "council" (:slug %)) pages))]

      (doseq [name
              ["council-messages" "council-modules"]

              ext
              ["svg" "mmd"]

              :let [rel
                    (str "diagrams/" name "." ext)

                    response
                    (docs/handle {:uri (str "/docs/assets/" rel)})]]

        (expect (= (str "assets/" rel) (get @#'docs/asset-files (str "vis-docs/assets/" rel))))
        (expect (= 200 (:status response)))
        (expect (= (if (= ext "svg") "image/svg+xml" "text/plain; charset=utf-8")
                   (get-in response [:headers "content-type"])))
        (with-open [body ^java.io.InputStream (:body response)]
          (let [text (slurp body)]
            (when (= ext "svg")
              (expect (str/includes? text "<svg"))
              (expect (not (str/includes? text "<script"))))))
        (doseq [mode
                [:static :live]

                :when (= ext "svg")
                :let [html
                      (docs/page-html site page mode)

                      path
                      (str (when (= mode :live) "/docs/") "assets/" rel)]]

          (expect (str/includes? html (str "href=\"" path "\"")))
          (expect (str/includes? html (str "src=\"" path "\""))))))))

(def ^:private rewrite-md-links @#'docs/rewrite-md-links)

(defdescribe rewrite-md-links-test
             (it "live mode: relative page.md -> /docs/page, fragment preserved"
                 (expect (= "<a href=\"/docs/skills\">x</a>"
                            (rewrite-md-links "<a href=\"skills.md\">x</a>" :live)))
                 (expect (= "<a href=\"/docs/configuration#router\">x</a>"
                            (rewrite-md-links "<a href=\"configuration.md#router\">x</a>" :live))))
             (it "static mode: relative page.md -> page.html"
                 (expect (= "<a href=\"skills.html\">x</a>"
                            (rewrite-md-links "<a href=\"skills.md\">x</a>" :static))))
             (it "absolute URLs and absolute paths pass through untouched"
                 (let [ext
                       "<a href=\"https://example.com/readme.md\">x</a>"

                       abs
                       "<a href=\"/raw/readme.md\">x</a>"]

                   (expect (= ext (rewrite-md-links ext :live)))
                   (expect (= abs (rewrite-md-links abs :live))))))

(defdescribe
  rendered-pages-test
  (it "no live page body carries a dangling .md href (regression: every cross-link resolves)"
      (let [{:keys [pages] :as site} (docs/collect)]
        (expect (seq pages))
        (doseq [page pages]
          (let [html (docs/page-html site page :live)]
            (expect (not (re-find #"href=\"[^\"/:][^\":]*\.md[\"#]" html))
                    (str "dangling .md link in live page " (:slug page))))))))

(defdescribe
  portable-store-buttons-test
  (it "serves and exports all mobile and desktop image buttons"
      (doseq [name ["testflight" "google-play" "windows" "macos" "linux"]]
        (let [rel (str "install-" name ".png")
              response (docs/handle {:uri (str "/docs/assets/" rel)})]

          (expect (= 200 (:status response)))
          (expect (= "image/png" (get-in response [:headers "content-type"])))
          (expect (= (str "assets/" rel) (get @#'docs/asset-files (str "vis-docs/assets/" rel))))
          (when-let [body (:body response)]
            (with-open [^java.io.InputStream in body]
              (expect (= [137 80 78 71 13 10 26 10] (vec (repeatedly 8 #(.read in)))))))))))

(defdescribe
  handle-md-redirect-test
  (it "GET /docs/<slug>.md permanent-redirects to /docs/<slug>"
      (let [resp (docs/handle {:uri "/docs/skills.md" :headers {}})]
        (expect (= 301 (:status resp)))
        (expect (= "/docs/skills" (get-in resp [:headers "location"])))))
  (it "redirects old app-guide URLs to getting started without replacing their fragments"
      (doseq [uri ["/docs/gateway" "/docs/gateway/" "/docs/gateway.md" "/docs/gateway.html"]]
        (expect (= {:status 301 :headers {"location" "/docs"} :body ""}
                   (docs/handle {:uri uri :headers {}}))
                uri)))
  (it "redirects merged session pages to Sessions without replacing their fragments"
      (doseq [page
              ["queue-and-cancel" "exporting-sessions"]

              suffix
              ["" "/" ".md" ".html"]

              :let [uri
                    (str "/docs/" page suffix)]]

        (expect (= {:status 301 :headers {"location" "/docs/sessions"} :body ""}
                   (docs/handle {:uri uri :headers {}}))
                uri)))
  (it "redirects renamed pages to their new slugs without replacing their fragments"
      (doseq [[page target]
              {"motivation" "/docs/rationale"
               "token-optimization" "/docs/context-management"
               "context-and-prompts" "/docs/project-instructions"}

              suffix
              ["" "/" ".md" ".html"]

              :let [uri
                    (str "/docs/" page suffix)]]

        (expect (= {:status 301 :headers {"location" target} :body ""}
                   (docs/handle {:uri uri :headers {}}))
                uri)))
  (it "redirects the removed JVM SDK and HTTP API guides to the home page"
      (doseq [page
              ["jvm-sdk" "http-api"]

              suffix
              ["" "/" ".md" ".html"]

              :let [uri
                    (str "/docs/" page suffix)]]

        (expect (= {:status 301 :headers {"location" "/docs"} :body ""}
                   (docs/handle {:uri uri :headers {}}))
                uri)))
  (it "redirects merged Python and HTTP pages to their API page"
      (doseq [topic
              ["automations" "configuration" "context-management" "council" "project-instructions"
               "sessions"]

              old
              ["python" "http"]

              suffix
              ["" "/" ".md" ".html"]

              :let [uri
                    (str "/docs/" old "-" topic suffix)

                    target
                    (str "/docs/" topic "-api")]]

        (expect (= {:status 301 :headers {"location" target} :body ""}
                   (docs/handle {:uri uri :headers {}}))
                uri)
        (expect (= 200 (:status (docs/handle {:uri (str "/docs/" topic "-api") :headers {}})))
                target)))
  (it "an unknown .md path still falls through as nil"
      (expect (nil? (docs/handle {:uri "/docs/nope-zzz.md" :headers {}})))))

(defdescribe
  collect-memoization-test
  "Every docs request and every corpus rebuild re-read and re-rendered every
   page, so serving `/docs` and asking `apropos` a question both paid ~8 ms of
   markdown rendering that nothing had invalidated."
  (it "renders the site once and answers the same value"
      (expect (identical? (docs/collect) (docs/collect))))
  (it "renders again once the corpus reads its sources again"
      ;; `/reload` forgets the corpus, so a page edited in a development JVM has to
      ;; reach the site too — otherwise the site served the old render until a restart.
      (let [before (docs/collect)]
        (try
          (doc-corpus/forget-records!)
          (let [after (docs/collect)]
            (expect (not (identical? before after)))
            (expect (= (mapv :slug (:pages before)) (mapv :slug (:pages after)))))
          (finally (doc-corpus/forget-records!))))))

;;; ── The page contract ───────────────────────────────────────────────────────
;; Every rule below is one the RENDERER already assumes (see the `docs` ns
;; docstring, which states the contract): a title that disagrees with the
;; sidebar, a heading too deep to be given an anchor, a `#fragment` pointing at
;; nothing and a page nothing links to are all invisible until a reader walks
;; into them.

(def ^:private fence-languages
  "Languages a fenced block may declare. ONE set, so the same kind of block is
   highlighted the same way on every page."
  #{"bash" "clojure" "edn" "ini" "java" "json" "markdown" "python" "text" "toml" "xml" "yaml"})

(defn- scan
  "PURE: `{:headings [[line level text] …] :fences [[line info] …]}` for `md`.
   Fenced blocks are skipped, so a `#` comment inside a shell example is not
   mistaken for a heading."
  [^String md]
  (loop [ls
         (str/split-lines md)

         n
         1

         in-fence?
         false

         acc
         {:headings [] :fences []}]

    (if-let [l (first ls)]
      (cond (str/starts-with? l "```")
            (recur (rest ls)
                   (inc n)
                   (not in-fence?)
                   (if in-fence? acc (update acc :fences conj [n (str/trim (subs l 3))])))
            in-fence? (recur (rest ls) (inc n) in-fence? acc)
            :else (if-let [[_ hashes text] (re-matches #"(#{1,6}) (.*)" l)]
                    (recur (rest ls)
                           (inc n)
                           in-fence?
                           (update acc :headings conj [n (count hashes) (str/trim text)]))
                    (recur (rest ls) (inc n) in-fence? acc)))
      acc)))

(defn- lead-paragraph
  "PURE: the prose between a page's H1 and its first `##`."
  [^String md]
  (->> (str/split-lines md)
       (drop-while #(not (str/starts-with? % "# ")))
       (drop 1)
       (take-while #(not (str/starts-with? % "## ")))
       (str/join "\n")
       str/trim))

(defn- see-also-links
  "PURE: the relative page links under a page's `## See also` heading."
  [^String md]
  (let [tail (second (str/split md #"(?m)^## See also$" 2))]
    (re-seq #"\]\(([A-Za-z0-9._-]+\.md)" (str tail))))

(defn- use-cases
  "PURE: the top-level list items under a page's `## When to use` heading, up to
   the next `##`: the problems the page says it solves."
  [^String md]
  (let [tail (second (str/split md #"(?m)^## When to use$" 2))]
    (re-seq #"(?m)^[-*+] " (first (str/split (str tail) #"(?m)^## " 2)))))

(defn- page-canon
  "PURE: every way `page` breaks the page contract, as reader-facing lines.
   `anchors` is `{slug #{anchor-id}}` for the whole site, so a cross-page
   fragment is checked against the toc of the page it points AT."
  [{:keys [slug title section intro? md blurb toc]} anchors]
  (let [home?
        (= "index" slug)

        {:keys [headings fences]}
        (scan md)

        h1s
        (filter (fn [[_ lvl _]]
                  (= 1 lvl))
                headings)

        h2-texts
        (keep (fn [[_ lvl text]]
                (when (= 2 lvl) text))
              headings)

        first-line
        (str/trim (str (first (remove str/blank? (str/split-lines md)))))

        ids
        (map :id toc)

        say
        (fn [& parts]
          (str slug ": " (apply str parts)))]

    (concat
      (if home?
        (when (seq h1s)
          [(say "the landing page carries no H1 of its own — the themed hero is its title")])
        (concat
          (when-not (= 1 (count h1s)) [(say "wants exactly one H1, has " (count h1s))])
          (when-not (= (str "# " title) first-line)
            [(say "opens with " (pr-str first-line)
                  ", not with its manifest title " (pr-str (str "# " title)))])
          (when (< (count (lead-paragraph md)) 60)
            [(say "has no lead paragraph between its H1 and the first `##`")])
          (when (and section (not intro?) (not= "When to use" (first h2-texts)))
            [(say "opens on `## "
                  (first h2-texts)
                  "` — a page outside the intro module starts with `## When to use`")])
          (when (and section (not intro?) (< (count (use-cases md)) 2))
            [(say "`When to use` names fewer than two problems the page solves")])
          (when-not (= "See also" (last h2-texts))
            [(say "ends on `## " (last h2-texts) "` — the last `##` of a page is `See also`")])
          (when (< (count (see-also-links md)) 2)
            [(say "`See also` names fewer than two sibling pages")])))
      (for [[line lvl text]
            headings

            :when (> (long lvl) 3)]

        (say "line " line " is an h" lvl " (" text ") — too deep to be given an anchor"))
      (->> headings
           (map (fn [[_ lvl _]]
                  lvl))
           (partition 2 1)
           (keep (fn [[a b]]
                   (when (> (long b) (inc (long a))) (say "a heading jumps h" a " → h" b)))))
      (for [[id n]
            (frequencies ids)

            :when (> (long n) 1)]

        (say "anchor #" id " is claimed " n " times"))
      (for [[line lang]
            fences

            :when (not (contains? fence-languages lang))]

        (say "the fence on line " line
             " declares " (if (str/blank? lang) "no language" (pr-str lang))))
      (map say (prose/breaks md))
      (when (str/blank? (str blurb)) [(say "has no `:blurb` in vis-docs/site.json")])
      (for [[_ target frag]
            (re-seq #"\]\((?!https?:|/|#)([A-Za-z0-9._-]+\.md)(#[A-Za-z0-9._-]+)?\)" md)

            :let [target-slug
                  (str/replace target #"\.md$" "")]
            :when (or (not (contains? anchors target-slug))
                      (and frag (not (contains? (get anchors target-slug) (subs frag 1)))))]

        (say "links to " target (str frag) ", which no page answers"))
      (for [[_ frag]
            (re-seq #"\]\((#[A-Za-z0-9._-]+)\)" md)

            :when (not (contains? (set ids) (subs frag 1)))]

        (say "links to " frag " on this page, which is not a heading here")))))

(defdescribe
  search-json-memo-test
  "The search index of the manual is one JSON document per serving `mode` — only the
   result hrefs differ — and it was kept in ONE slot, so a live request between two
   static writes threw the static answer away and the next static page rebuilt all of
   it. One entry per mode for the current corpus revision."
  (it "answers each mode from its own entry, and rebuilds only on a reload"
      (let [search-json (deref #'docs/search-json)
            real (deref #'docs/search-entries)
            builds (atom 0)]
        (doc-corpus/forget-records!)
        (try
          (with-redefs-fn {#'docs/search-entries (fn [site mode]
                                                   (swap! builds inc)
                                                   (real site mode))}
            (fn []
              (let [live (search-json :live)]
                (expect (string? live))
                (expect (= 1 @builds))
                (search-json :static)
                (expect (= 2 @builds))
                ;; Alternating modes: both answers are already there.
                (expect (= live (search-json :live)))
                (expect (= 2 @builds))
                (search-json :static)
                (expect (= 2 @builds)))
              ;; A reload re-reads the corpus, so both modes are built again.
              (doc-corpus/forget-records!)
              (search-json :live)
              (expect (= 3 @builds))))
          (finally (doc-corpus/forget-records!))))))

(defdescribe
  stale-revision-entry-test
  "A build that a `/reload` overtook must not land in the new revision's cache: an entry
   carries the revision it was built from, so it is neither served nor able to displace a
   current one."
  (it "serves the CURRENT site even when an older render sits in the cache"
      (let [rendered (deref #'docs/rendered)
            started (doc-corpus/revision)]
        (doc-corpus/forget-records!)
        (try
          (reset! rendered {:revision started :site {:pages [] :title "stale"}})
          (let [site (docs/collect)]
            (expect (not= "stale" (:title site)))
            (expect (seq (:pages site))))
          (expect (= (doc-corpus/revision) (:revision @rendered)))
          (finally (doc-corpus/forget-records!)))))
  (it "serves the CURRENT search index even when an older body sits in the cache"
      (let [memo (deref #'docs/search-json-memo)
            search-json (deref #'docs/search-json)
            started (doc-corpus/revision)]
        (doc-corpus/forget-records!)
        (try
          (reset! memo {:revision started :bodies {:static "{\"pages\":[]}"}})
          (let [body (search-json :static)]
            (expect (not= "{\"pages\":[]}" body))
            (expect (string? body))
            (expect (str/includes? body "\"href\"")))
          (expect (= (doc-corpus/revision) (:revision @memo)))
          (finally (doc-corpus/forget-records!))))))

(defdescribe
  docs-page-canon-test
  "One canonical page shape, so the pages read as ONE manual instead of sixteen
   documents: the contract is stated in the `docs` ns docstring and checked here."
  (it "every page keeps it"
      (let [{:keys [pages]}
            (docs/collect)

            anchors
            (into {} (map (juxt :slug #(set (map :id (:toc %))))) pages)

            broken
            (mapcat #(page-canon % anchors) pages)]

        (expect (seq pages))
        (expect (empty? broken)
                (str/join "\n" (cons "pages that break the docs page contract:" broken))))))

(defn- links-to?
  "True when `md` links the page `slug`."
  [md slug]
  (str/includes? md (str "(" slug ".md")))

(defdescribe
  docs-modules-test
  "The manual groups pages by reader task and client."
  (it "gives each concept that a program drives one API page"
      (let [{:keys [pages]}
            (docs/collect)

            concept-md
            (into {} (map (juxt :slug :md)) pages)

            api-pages
            (filter #(= "Feature APIs" (:group %)) pages)]

        (expect (seq api-pages))
        (doseq [{:keys [slug]}
                api-pages

                :let [concept
                      (str/replace slug #"-api$" "")]]

          (expect (str/ends-with? slug "-api") slug)
          (expect (links-to? (str (concept-md concept)) slug) concept)))))

(defdescribe page-answer-has-no-content-coding-test
             ;; Probe of a real gateway: `/docs` with `Accept-Encoding: gzip;q=0` got gzip, and
             ;; each compressed page had `Vary: Accept-Encoding` two times. The gateway is the
             ;; one writer of the content coding.
             (it "gives a page as text to a client that refuses gzip"
                 (let [{:keys [status headers body]}
                       (docs/handle {:uri "/docs" :headers {"accept-encoding" "gzip;q=0"}})]
                   (expect (= 200 status))
                   (expect (nil? (get headers "content-encoding")))
                   (expect (string? body)))))
