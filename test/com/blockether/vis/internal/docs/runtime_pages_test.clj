(ns com.blockether.vis.internal.docs.runtime-pages-test
  (:require [babashka.fs :as fs]
            [charred.api :as json]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [com.blockether.vis.contract.wire :as wire]
            [com.blockether.vis.internal.docs.core :as docs]
            [com.blockether.vis.internal.docs.corpus :as corpus]
            [com.blockether.vis.internal.docs.runtime-pages :as runtime-pages]
            [com.blockether.vis.internal.runtime.guest-discovery :as guest]
            [com.blockether.vis.internal.runtime.packages :as packages]
            [com.blockether.vis.runtime-fixture :as fixture]
            [lazytest.core :refer [around-each defdescribe expect it set-ns-context! throws?]])
  (:import [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]))

(def ^:dynamic *root* nil)

(set-ns-context! [(around-each [run]
                               (let [root (fs/create-temp-dir {:prefix "vis-runtime-manual-test-"})]
                                 (try (binding [*root* root]
                                        (packages/with-isolated-registry run))
                                      (finally (fs/delete-tree root)))))])

(defn- page-text [slug] (slurp (io/file "test/resources/runtime-docs" (str slug ".md"))))

(def ^:private rows
  [{"slug" "setup"
    "path" "manual/setup.md"
    "title" "Toy setup"
    "blurb" "Set the dial."
    "label" "Setup"
    "aliases" ["legacy-dial" "configuration"]}
   {"slug" "limits" "path" "manual/limits.md" "title" "Toy limits" "blurb" "Check the range."}])

(defn- write-package!
  [root id version pages]
  (fs/create-dirs (fs/path root "manual"))
  (let [entry (io/file (str root) "entry")]
    (spit entry "#!/bin/sh\nexit 99\n")
    (.setExecutable entry true))
  (doseq [slug ["setup" "limits"]]
    (spit (fs/file root "manual" (str slug ".md")) (page-text slug)))
  (spit (fs/file root "vis-runtime.json")
        (wire/json-str (cond-> {"descriptor_version" 1
                                "id" id
                                "version" version
                                "display_name" "Toy manual\""
                                "language" "example"
                                "protocol_version" 1
                                "roles" ["extension"]
                                "commands" {"extension" ["entry"] "package" ["entry"]}}
                         pages
                         (assoc "docs" {"pages" pages}))))
  root)

(defn- live [slug] (docs/handle {:uri (str "/docs/" slug)}))

(defn- search-hrefs [body] (map #(get % "href") (get (json/read-json body) "pages")))

(defn- manual-slugs [] (mapv :slug (filter :runtime? (:pages (docs/collect)))))

(defdescribe
  installed-manual-test
  (it
    "uses the same pages for discovery, nav, HTML, and search"
    (let [staged
          (fs/path *root* "staged")

          package
          (write-package! (fs/path staged "toy") "toy" "1.0.0" rows)

          out
          (fs/path *root* "html")

          slug
          "runtime.toy.setup"]

      (expect (empty? (manual-slugs)))
      (packages/register! package)
      (expect (= [slug "runtime.toy.limits"] (manual-slugs)))
      (expect (str/includes? (guest/doc {} "legacy-dial.md" {} false) (str "# " slug)))
      (expect (str/includes? (guest/doc {} "configuration" {} false) "# Configuration"))
      (expect (= [slug]
                 (mapv #(get % "name") (get (guest/apropos {} "toy calibration" false) "value"))))
      (expect (= [] (get (guest/apropos {} "legacy-dial" false) "value")))
      (expect (= {:status 301 :headers {"location" (str "/docs/" slug)} :body ""}
                 (live "legacy-dial.html")))
      (let [body (:body (live slug))]
        (expect (str/includes? body "href=\"/docs/runtime.toy.limits#check-the-range\""))
        (expect (str/includes? body "href=\"/docs/configuration#choose-the-session-runtime\""))
        (expect (str/includes? body "Toy manual\" (toy 1.0.0)")))
      (expect (some #{"/docs/runtime.toy.setup#set-the-dial"}
                    (search-hrefs (:body (live "assets/search.json")))))
      (let [built (docs/with-pinned staged #(docs/build-site! (str out) {:public? true}))]
        (expect (= slug (get-in built [:aliases "legacy-dial"])))
        (expect (str/includes? (slurp (fs/file out (str slug ".html")))
                               "href=\"runtime.toy.limits.html#check-the-range\""))
        (expect (some #{"runtime.toy.setup.html#set-the-dial"}
                      (search-hrefs (slurp (fs/file out "assets/search.json"))))))
      (expect (not-any? #{slug} (:pages (docs/build-site! (str out) {:public? true}))))))
  (it "does not allow a live source to claim a reserved handle"
      (let [slug
            "runtime.toy.setup"

            record
            {:name slug :kind "doc" :text "Not the installed page."}]

        (corpus/register-source! ::clash (constantly [record]))
        (try (expect (not-any? #{slug} (map :name (corpus/entries))))
             (packages/register! (write-package! (fs/path *root* "one") "toy" "1.0.0" rows))
             (expect (str/includes? (guest/doc {"docs" {slug "Live claim"}} slug {} false)
                                    "Toy setup"))
             (finally (corpus/register-source! ::clash (constantly []))))))
  (it "ignores ambiguous aliases and does not add a page when docs are absent"
      (doseq [[id pages] [["no-manual" nil] ["toy" rows] ["other" rows]]]
        (packages/register! (write-package! (fs/path *root* id) id "1.0.0" pages)))
      (expect (= 4 (count (manual-slugs))))
      (expect (nil? (corpus/runtime-alias-entry "legacy-dial")))
      (expect (nil? (live "legacy-dial")))
      (expect (= 200 (:status (live "configuration")))))
  (it "observes install, replacement, and removal without a gateway restart"
      (let [store
            (fs/path *root* "store")

            root
            (fs/path store "toy")

            rev
            (corpus/revision)]

        (write-package! (fs/path root "1.0.0") "toy" "1.0.0" rows)
        (packages/discover! store)
        (expect (not= rev (corpus/revision)))
        (expect (str/includes? (:body (live "runtime.toy.setup")) "first mark"))
        (let [replacement (write-package! (fs/path root "1.1.0") "toy" "1.1.0" rows)]
          (spit (fs/file replacement "manual/setup.md")
                (str/replace (page-text "setup") "first mark" "second mark")))
        (packages/discover! store)
        (expect (str/includes? (:body (live "runtime.toy.setup")) "second mark"))
        (expect (str/includes? (:body (live "assets/search.json")) "second mark"))
        (fs/delete-tree root)
        (packages/discover! store)
        (expect (= rev (corpus/revision)))
        (expect (nil? (live "runtime.toy.setup")))
        (expect (not (str/includes? (:body (live "assets/search.json")) "second mark"))))))

(defdescribe
  invalid-manual-test
  (it "omits a broken manual live but refuses it in a pinned build"
      (let [staged
            (fs/path *root* "staged")

            package
            (write-package! (fs/path staged "toy") "toy" "1.0.0" rows)]

        (spit (fs/file package "manual/limits.md") (page-text "bad"))
        (packages/register! package)
        (expect (empty? (manual-slugs)))
        (expect (throws? clojure.lang.ExceptionInfo #(docs/with-pinned staged docs/collect)))))
  (it "refuses duplicate slugs, duplicate aliases, and duplicate staged IDs"
      (doseq [[i pages] [[0 [(first rows) (first rows)]]
                         [1 [(first rows) (assoc (second rows) "aliases" ["legacy-dial"])]]]]
        (let [root (write-package! (fs/path *root* (str i)) "toy" "1.0.0" pages)]
          (expect (throws? clojure.lang.ExceptionInfo
                           #(runtime-pages/read-release! (packages/read-descriptor! root) {})))))
      (let [staged (fs/path *root* "staged")]
        (write-package! (fs/path staged "toy") "toy" "1.0.0" rows)
        (write-package! (fs/path staged "copy") "toy" "2.0.0" rows)
        (expect (throws? clojure.lang.ExceptionInfo #(docs/with-pinned staged docs/collect)))))
  (it "refuses traversal paths and changes from files or directories to links"
      (let [root (write-package! (fs/path *root* "invalid")
                                 "toy"
                                 "1.0.0"
                                 [(assoc (first rows) "path" "manual/../setup.md")])]
        (expect (throws? clojure.lang.ExceptionInfo #(packages/read-descriptor! root))))
      (doseq [[key nested] [["file" "manual/setup.md"] ["dir" "manual"]]]
        (let [root (write-package! (fs/path *root* key) key "1.0.0" rows)
              descriptor (packages/register! root)
              victim (fs/path root nested)
              outside (fs/path *root* (str key "-outside"))]

          (Files/move victim outside (make-array java.nio.file.CopyOption 0))
          (Files/createSymbolicLink victim outside (make-array FileAttribute 0))
          (expect (throws? clojure.lang.ExceptionInfo
                           #(runtime-pages/read-release! descriptor {}))))))
  (it "rejects malformed UTF-8, missing pages, bad anchors, and unsafe Markdown"
      (doseq [[i text] (map-indexed
                         vector
                         [nil (byte-array [(unchecked-byte 0xC3)])
                          (str/replace (page-text "limits") "#set-the-dial" "#missing")
                          (str/replace (page-text "limits")
                                       "https://example.org/dial"
                                       "javascript:alert%281%29")
                          (str/replace (page-text "limits") "[example dial]" "![example dial]")
                          (str (page-text "limits") "\n<script>bad</script>\n")])]
        (let [key (str "invalid-" i)
              root (write-package! (fs/path *root* key) key "1.0.0" rows)
              page (fs/path root "manual/limits.md")]

          (cond (nil? text) (Files/delete page)
                (string? text) (spit (fs/file page) text)
                :else (Files/write page ^bytes text (make-array java.nio.file.OpenOption 0)))
          (expect (throws? Exception
                           #(runtime-pages/read-release! (packages/register! root) {}))))))
  (it
    "bounds each file and the total input"
    (let [long-page
          (str (page-text "setup") "\n" (apply str (repeat (* 128 1024) "x")))

          root
          (write-package! (fs/path *root* "large") "large" "1.0.0" rows)]

      (spit (fs/file root "manual/setup.md") long-page)
      (expect (throws? clojure.lang.ExceptionInfo
                       #(runtime-pages/read-release! (packages/register! root) {}))))
    (let [rows
          (mapv #(hash-map "slug" (str "page-" %)
                           "path" (str "manual/page-" % ".md")
                           "title" "Toy setup"
                           "blurb" "Set the dial.")
                (range 18))

          root
          (write-package! (fs/path *root* "total") "total" "1.0.0" rows)

          body
          (str (page-text "setup") "\n```text\n" (apply str (repeat (* 120 1024) "x")) "\n```\n")]

      (doseq [row rows]
        (spit (fs/file root (get row "path")) body))
      (expect (throws? clojure.lang.ExceptionInfo
                       #(runtime-pages/read-release! (packages/register! root) {}))))))

(defdescribe
  staged-runtime-manual-test
  (it "serves each page declared by the staged acceptance runtime"
      (when-let [archive (fixture/pinned-archive)]
        (let [descriptor (packages/register! (fixture/unpack! archive (fs/file *root* "pinned")))
              id (get descriptor "id")
              handles (mapv #(str "runtime." id "." (get % "slug"))
                            (get-in descriptor ["docs" "pages"]))]

          (expect (= handles (manual-slugs)))
          (doseq [handle handles]
            (expect (= 200 (:status (live handle))))
            (expect (str/starts-with? (guest/doc {} handle {} false) (str "# " handle))))))))
