(ns com.blockether.vis.internal.docs.corpus-test
  "The corpus behind `apropos`/`doc`: one record per document, a usable first
   line, and one regular expression over names and page outlines."
  (:require [clojure.string :as str]
            [com.blockether.vis.internal.docs.corpus :as dc]
            [com.blockether.vis.internal.extension.manifest :as docs-manifest]
            [com.blockether.vis.internal.foundation.harness.discovery :as discovery]
            [lazytest.core :refer [defdescribe expect it throws?]]))

(defdescribe
  entry-shape-test
  "ONE record for every document, whatever seeded it: `name` + `text`, a `kind`
   from the closed vocabulary — what the document IS, which is how a reader
   decides whether to CALL it or read it — and `call` only when there is
   something to call."
  (it "carries exactly the specified keys"
      (let [es (dc/entries)]
        (expect (seq es))
        (doseq [e es]
          (expect (string? (:name e)))
          (expect (not (str/blank? (:name e))))
          (expect (string? (:text e)))
          (expect (not (str/blank? (:text e))))
          (expect (contains? dc/kinds (:kind e)) (str (:name e) " carries no kind"))
          (expect (empty? (dissoc e :name :text :call :params :kind)))))))

(defdescribe
  skill-entries-test
  "A skill's text IS its `SKILL.md`: the frontmatter summary, then the whole body
   verbatim. There is no second, shorter description anywhere to drift from it."
  (it "carries the whole body and no call — a skill is prose"
      (let [skill
            {:name "fixture-skill"
             :description "Fixture summary."
             :body "# Fixture

Whole skill body."}

            entries
            (with-redefs [discovery/skills (constantly [skill])]
              (#'dc/skill-entries))

            entry
            (first entries)]

        (expect (= "fixture-skill" (:name entry)))
        (expect (str/starts-with? (:text entry) "Fixture summary."))
        (expect (str/ends-with? (:text entry) (:body skill)))
        ;; No `call`: there is no skill verb. `doc(name)` IS the whole use.
        (expect (nil? (:call entry)))))
  (it "keeps package provenance and resources without altering the skill body"
      ;; #176: doc() must make resources in the admitted package usable.
      (let [skill
            {:name "vis-greeter/greeting"
             :description "Greet when requested."
             :body "# Greeting\nRead references/style.md.\n"
             :package {:name "vis-greeter" :version "1.0.0"}
             :dir "/fixture/greeter/skills/greeting"
             :resources ["references/style.md"]}

            entry
            (first (with-redefs [discovery/skills (constantly [skill])]
                     (#'dc/skill-entries)))]

        (expect (str/starts-with? (:text entry) (:description skill)))
        (expect (str/includes? (:text entry) "vis-greeter@1.0.0"))
        (expect (str/includes? (:text entry) (:dir skill)))
        (expect (str/includes? (:text entry) "references/style.md"))
        (expect (str/ends-with? (:text entry) (:body skill)))
        (expect (nil? (:call entry))))))

(def ^:private reviews-page
  (str/join "\n"
            ["# Reviews" "" "A review gives a session its own checklist." "" "## When to use" ""
             "- **You want to read the whole"
             "  diff first.** See [Review changes](#review-changes)." "" "## Review changes" ""
             "Approval happens after a matrix check." "" "```md" "## Fenced heading" "```"]))

(defdescribe
  search-test
  "`apropos` is one regular expression that ignores case: over every name, the
   outline of pages and skills and the opening a callable's row shows. Name
   matches come first, then the others, each in corpus order. It never reads the
   rest of a callable's contract or a page's body prose."
  (let [es [{:name "numpy" :kind "module" :text "Array module."}
            {:name "numpy.linalg.solve" :kind "function" :text "Solve a matrix equation."}
            {:name "pandas.read_csv" :kind "function" :text "Read comma-separated data."}
            {:name "shell" :kind "tool" :text "Runs a command."}
            {:name "reviews" :kind "doc" :text reviews-page}]]
    (it "matches names with a caller-supplied regular expression"
        (expect (= ["numpy" "numpy.linalg.solve"] (mapv :name (dc/search es #"numpy(?:\..*)?"))))
        (expect (= ["numpy.linalg.solve" "pandas.read_csv"] (mapv :name (dc/search es #"\.\w")))))
    (it "ignores case in a string pattern and keeps a compiled pattern's own flags"
        (expect (= ["pandas.read_csv"] (mapv :name (dc/search es "READ_CSV"))))
        (expect (empty? (dc/search es #"READ_CSV"))))
    (it "finds a page by its opening, headings and When to use problems"
        (doseq [pattern ["own checklist" "^reviews$" "review changes" "whole diff first"]]
          (expect (= ["reviews"] (mapv :name (dc/search es pattern))) pattern)))
    (it "reads a hyphenated name as words too"
        (let [pages [{:name "human-input" :kind "doc" :text "Ask for a value."}]]
          (expect (= ["human-input"] (mapv :name (dc/search pages "human input"))))
          (expect (= ["human-input"] (mapv :name (dc/search pages "HUMAN-INPUT"))))))
    (it "finds a callable by the opening its row shows"
        ;; #466: `apropos("github")` missed the tool that files GitHub issues.
        (let [tools [{:name "tickets.create"
                      :kind "tool"
                      :text "Create an issue in a GitHub repository.\n\nThe body is Markdown."}]]
          (expect (= ["tickets.create"] (mapv :name (dc/search tools "issue|github"))))
          (expect (= ["numpy.linalg.solve"] (mapv :name (dc/search es "matrix"))))))
    (it "never searches the rest of a callable's contract or a page's body prose"
        (let [tools [{:name "t" :kind "tool" :text (str (apply str (repeat 30 "word ")) "zebra.")}]]
          (expect (empty? (dc/search tools "zebra"))))
        (expect (empty? (dc/search (conj es {:name "t" :kind "tool" :text "Do it.\n\nUses LAPACK."})
                                   "lapack")))
        (expect (empty? (dc/search es "fenced heading"))))
    (it "lists name matches before opening matches, each in corpus order"
        (let [tools [{:name "notes.share" :kind "tool" :text "Post a note to GitHub."}
                     {:name "github.login" :kind "tool" :text "Sign in."}
                     {:name "vc.search" :kind "tool" :text "Search GitHub code."}
                     {:name "github.runs" :kind "tool" :text "List runs."}]]
          (expect (= ["github.login" "github.runs" "notes.share" "vc.search"]
                     (mapv :name (dc/search tools "github"))))))
    (it "treats a blank pattern as a listing"
        (expect (= (mapv :name es) (mapv :name (dc/search es "")))))
    (it "refuses an invalid regular expression"
        (expect (= java.util.regex.PatternSyntaxException
                   (try (dc/search es "[") nil (catch Throwable t (class t))))))))

(defdescribe
  outline-test
  "What a page or skill is found by besides its name: its opening, headings
   outside code and the problems its `When to use` list opens with, one line each."
  (it "reads a page's outline in document order"
      (expect (= ["A review gives a session its own checklist." "Reviews" "When to use"
                  "You want to read the whole diff first." "Review changes"]
                 (dc/outline {:name "reviews" :kind "doc" :text reviews-page})))))

(defdescribe
  outline-memo-test
  "The outline of an entry is a pure answer of its `:kind` and its `:text`, and it
   was recomputed for every entry a search's names did not match — 25 ms of a 27 ms
   `apropos` over the 820 KB corpus. It is now read once per entry body."
  (it "reads one body's outline once, however many searches ask for it"
      (let [calls (atom 0)
            body-text dc/body-text
            entry {:name "memo-probe" :kind "tool" :text "A probe that no other test uses."}]
        (with-redefs-fn {#'dc/body-text (fn [text] (swap! calls inc) (body-text text))}
          (fn []
            ;; A fresh corpus object per call, as `entries` builds one, so nothing but
            ;; the outline cache itself can answer the second ask.
            (expect (= (dc/outline entry) (dc/outline entry)))
            (expect (= 1 @calls))))))
  (it "reads a body again when the body changes"
      (let [calls (atom 0)
            body-text dc/body-text
            entry {:name "memo-probe" :kind "tool" :text "First body."}]
        (with-redefs-fn {#'dc/body-text (fn [text] (swap! calls inc) (body-text text))}
          (fn []
            (dc/outline entry)
            (expect (= ["Second body."] (dc/outline (assoc entry :text "Second body."))))
            (expect (= 2 @calls)))))))

(defdescribe
  miss-text-test
  "A miss names the handles whose name or outline contains the target, so a near
   miss costs one more `doc` call instead of a search."
  (let [es (into [{:name "reviews" :kind "doc" :text reviews-page}]
                 (map (fn [i]
                        {:name (str "tool-" i) :kind "tool" :text "A tool."}))
                 (range 7))]
    (it "suggests the handles that contain the target"
        (let [text (dc/miss-text es "Own Checklist")]
          (expect (str/includes? text "contains it: reviews."))))
    (it "lists name matches before outline matches"
        (expect (str/includes? (dc/miss-text
                                 (conj es {:name "checklist-tool" :kind "tool" :text "Checks."})
                                 "checklist")
                               "contains it: checklist-tool, reviews.")))
    (it "counts a hyphenated name read as words as a name match"
        (expect (str/includes? (dc/miss-text
                                 (conj es {:name "own-checklist" :kind "tool" :text "Checks."})
                                 "own checklist")
                               "contains it: own-checklist, reviews.")))
    (it "caps the suggestions and counts the rest"
        (expect (str/includes? (dc/miss-text es "tool")
                               "tool-0, tool-1, tool-2, tool-3, tool-4 and 2 more.")))
    (it "reads the target as literal text, not as a pattern"
        (expect (not (str/includes? (dc/miss-text es "tool.*") "contains it"))))))

(defdescribe
  reader-words-find-their-page-test
  "People search in their own words. Each phrase below missed its page while
   `apropos` read names only; the page's outline now carries it."
  (it "finds the page a reader means"
      (let [es (dc/entries)]
        (doseq [[words page]
                [["context window" "context-management"] ["tokens" "context-management"]
                 ["api key" "configuration"] ["iphone" "quickstart"] ["android" "quickstart"]
                 ["permissions" "jail"] ["log file" "logging"] ["crash" "logging"]
                 ["plugin" "extending"] ["custom tool" "extending"] ["transcript" "sessions"]
                 ["upgrade" "distributions"] ["graalvm" "jvm-native-image"]
                 ["password" "human-input"] ["llm provider" "provider-extensions"]
                 ["workflow" "skills"] ["stop" "sessions"] ["team" "council"] ["embed" "python-sdk"]
                 ["remote" "gateway-service"] ["keybindings" "keyboard-shortcuts"]
                 ["new line" "keyboard-shortcuts"] ["fork" "sessions"]]]
          (expect (some #{page} (map :name (dc/search es words))) (str words " -> " page))))))

(defdescribe
  skill-entries-memo-test
  "A skill's entry text is its whole `SKILL.md` body, joined on every corpus read:
   another 19 ms of the 27 ms an `apropos` cost. The parse is already cached by
   discovery, so this keeps the string building to one per discovered set."
  (it "builds the entries once while discovery answers the same skills"
      (let [skills (atom [{:name "memo-skill" :description "One." :body "Body one."}])
            builds (atom 0)
            build (deref #'dc/skill-entries*)]
        (with-redefs-fn {#'dc/skill-entries* (fn [given] (swap! builds inc) (build given))
                         #'discovery/skills (fn [] @skills)}
          (fn []
            (let [first-read (#'dc/skill-entries)]
              (expect (identical? first-read (#'dc/skill-entries)))
              (expect (= 1 @builds))
              (expect (str/ends-with? (:text (first first-read)) "Body one."))
              ;; A skill that changes is a different discovered value, so it is built.
              (reset! skills [{:name "memo-skill" :description "Two." :body "Body two."}])
              (let [second-read (#'dc/skill-entries)]
                (expect (not (identical? first-read second-read)))
                (expect (= 2 @builds))
                (expect (str/ends-with? (:text (first second-read)) "Body two."))))))))
  (it "builds again after the corpus is told to forget its sources"
      (let [skills (atom [{:name "memo-skill" :description "One." :body "Body one."}])
            builds (atom 0)
            build (deref #'dc/skill-entries*)]
        (with-redefs-fn {#'dc/skill-entries* (fn [given] (swap! builds inc) (build given))
                         #'discovery/skills (fn [] @skills)}
          (fn []
            (#'dc/skill-entries)
            (#'dc/skill-entries)
            (dc/forget-records!)
            (#'dc/skill-entries)
            (expect (= 2 @builds)))))))

(defdescribe
  in-flight-read-test
  "A `/reload` that lands while a corpus read is in flight must WIN. The read keeps its
   own answer for its own caller, but it stores nothing: the revision it captured is no
   longer the current one, so caching under it put the text the reload dropped straight
   back in front of the next ask — a reload could not be observed at all."
  (it "does not store a read that a forget-records! overtook"
      (let [source (atom [[{:name "probe-call" :kind "function" :text "Old contract."}]])
            reads (atom 0)
            text-of (fn [] (some #(when (= "probe-call" (:name %)) (:text %)) (dc/entries)))]
        (dc/forget-records!)
        (try
          (with-redefs-fn {#'docs-manifest/apropos-resource-paths (constantly ["probe-resource"])

                           #'docs-manifest/read-apropos-resources
                           (fn []
                             (let [read-no (swap! reads inc)
                                   stale @source]
                               (when (= 1 read-no)
                                 ;; The reload lands NOW, with this read already in flight.
                                 (reset! source
                                         [[{:name "probe-call" :kind "function" :text "New contract."}]])
                                 (dc/forget-records!))
                               stale))}
            (fn []
              (expect (= "Old contract." (text-of)))
              (expect (= "New contract." (text-of)))))
          (finally (dc/forget-records!))))))

(defdescribe
  late-store-test
  "A reader that sampled the revision BEFORE a reload and reaches the cache AFTER it
   would put the text the reload dropped back in front of the next ask, and nothing in
   the entry said which revision it came from. The entry is tagged now, so that write is
   simply not current."
  (it "never serves an entry stored under the revision a reload dropped"
      (let [cache (deref #'dc/cached-records)
            started (dc/revision)
            stale [{:name "probe-call" :kind "function" :text "Old contract."}]]
        (dc/forget-records!)
        (try
          ;; What the late writer stores: its own old records, under the revision it read.
          (reset! cache {:revision started :records stale})
          (expect (not= "probe-call"
                        (some #(when (= "probe-call" (:name %)) (:name %)) (dc/entries)))
                  "an entry of the dropped revision was served as the corpus")
          ;; And the cache holds a CURRENT entry afterwards, so the next ask is free.
          (expect (= (dc/revision) (:revision @cache)))
          (finally (dc/forget-records!))))))

(defdescribe
  revision-test
  "`revision` is the freshness token the docs site keys its one render on."
  (it "moves only when the corpus is told that its sources changed"
      (let [before (dc/revision)]
        (expect (= before (dc/revision)))
        (dc/forget-records!)
        (expect (= (inc before) (dc/revision))))))

(defdescribe index-text-test
             "`doc()` is CURATED: a hand-ordered short list that names where the rest is."
             (it "prints only curated names that exist, and points at apropos"
                 (let [es
                       [{:name "grep" :text "Search file content."}
                        {:name "zzz" :text "Not curated."}]

                       out
                       (dc/index-text es)]

                   (expect (str/includes? out "grep — Search file content."))
                   (expect (not (str/includes? out "zzz")))
                   (expect (str/includes? out "`apropos(pattern)`"))))
             (it "curates the file verbs that the sandbox binds"
                 ;; Regression: the index named `cat` and `patch` after the `file`
                 ;; shim replaced them. `index-text` keeps only the names that
                 ;; exist, so the whole file surface left `doc()`, and a reader of
                 ;; this list could not tell which rows were live.
                 (expect (contains? (set dc/curated) "show"))
                 (expect (contains? (set dc/curated) "edit"))
                 (doseq [retired ["cat" "patch"]]
                   (expect (not (contains? (set dc/curated) retired)) retired)))
             (it "names verbs the way the sandbox binds them"
                 ;; Regression: the index listed the MCP verb by its WIRE name,
                 ;; `mcp__call`. `index-text` keeps only curated names that exist
                 ;; and sandbox entries are keyed by the Python binding, so the
                 ;; whole MCP surface silently vanished from `doc()`. A block now
                 ;; calls a server by its name, so the index has the page `mcp`.
                 (expect (contains? (set dc/curated) "mcp"))
                 (doseq [nm dc/curated]
                   (expect (not (str/includes? nm "__")) nm))))

(defdescribe
  live-sources-test
  "Dynamic documents are plain functions. Reading them directly keeps the corpus
   current without a search index, generation stamp or invalidation protocol."
  (it "sees a source change on the next read"
      (let [value
            (atom "v1")

            runs
            (atom 0)]

        (try (dc/register-source!
               ::live
               (fn []
                 (swap! runs inc)
                 [{:name (str "live-" @value) :kind "function" :text "A live document."}]))
             (expect (some (comp #{"live-v1"} :name) (dc/entries)))
             (reset! value "v2")
             (expect (some (comp #{"live-v2"} :name) (dc/entries)))
             (expect (= 2 @runs))
             (finally (dc/register-source! ::live (constantly []))))))
  (it "keeps a throwing source out of the way of the others"
      (try (dc/register-source! ::throwing
                                (fn []
                                  (throw (ex-info "no entries" {}))))
           (expect (seq (dc/entries)))
           (finally (dc/register-source! ::throwing (constantly []))))))

(defdescribe
  body-text-test
  "What a search ROW shows: 100 characters of the symbol's own documentation, no
   more. The whole of it is one `doc(name)` away, so the row only has to prove the
   symbol is worth opening."
  (it "answers the opening of the document, whitespace collapsed"
      (expect (= "Read a CSV file into a DataFrame."
                 (dc/body-text "Read a CSV file into a DataFrame.\n\nIgnores `dtype`."))))
  (it "uses page prose rather than repeating its Markdown title"
      ;; #176: the new authoring guides must have useful apropos rows.
      (doseq [text ["# Extension design\n\nDesign typed tools from one tested package.\n\n## Next"
                    "# Extension design\r\n\r\nDesign typed tools from one tested package."]]
        (expect (= "Design typed tools from one tested package." (dc/body-text text))))
      (expect (= "Standalone title" (dc/body-text "# Standalone title"))))
  (it "stays bounded whatever the document weighs"
      (let [huge (apply str (repeat 4000 "screenshot everything everywhere. "))]
        (expect (<= (count (dc/body-text huge)) 100)))))

(defdescribe
  entry-text-test
  "What `doc(name)` prints for one entry: first the call, keys and raw-result
   lines, then the whole document."
  (it "puts the structure lines above the document, in that order"
      (expect (= (str "# grep  ·  callable\n\n"
                      "grep(*, query=...)\n" "Keys: query (REQUIRED)\n"
                      "Raw result: One row for each hit.\n\n" "Search file contents.")
                 (dc/entry-text {:name "grep"
                                 :call "grep(*, query=...)"
                                 :params "Keys: query (REQUIRED)"
                                 :result "Raw result: One row for each hit."
                                 :text "Search file contents.\n"}
                                "callable"))))
  (it "leaves out each structure line that the entry does not declare"
      (expect (= "# cat\n\ncat(path)\nRaw result: The lines.\n\nShow one file."
                 (dc/entry-text {:name "cat"
                                 :call "cat(path)"
                                 :result "Raw result: The lines."
                                 :text "Show one file."})))
      (expect (= "# guide\n\nRead this first."
                 (dc/entry-text {:name "guide" :text "Read this first."})))))

(defdescribe
  static-record-test
  "A static record is CHECKED where it is READ. The manifest declares which
   resources exist; `:vis.doc/record` declares what a record inside one has to be
   — before this, a catalogue with a typo contributed nothing to search and said
   nothing about it."
  (it "accepts the two shapes the store carries"
      (expect (dc/record? {:name "pandas.read_csv" :kind "function" :text "Read a CSV file."}))
      (expect (dc/record? {:name "index" :kind "doc" :resource "vis-docs/index.md"})))
  (it "refuses a record no reader could use, naming the resource it came from"
      (doseq [bad [{:kind "doc" :resource "vis-docs/index.md"} {:name "" :kind "function" :text "x"}
                   {:name "x" :kind "page" :text "x"} {:name "x" :kind "function"}
                   {:name "x" :kind "function" :text "x" :resource "vis-docs/index.md"}
                   ;; Site navigation is the docs site's own resource, never a record.
                   {:name "x" :kind "doc" :resource "vis-docs/index.md" :blurb "One sentence."}]]
        (expect (not (dc/record? bad)) (pr-str bad))
        (expect (throws? clojure.lang.ExceptionInfo #(#'dc/checked-record "test.edn" bad))
                (pr-str bad))))
  (it "refuses a page that carries prose instead of naming its file"
      ;; Refused at DECLARATION only: `:vis.doc/record` says what a READER receives,
      ;; and by then `resolved-record` has spent the address and slurped the file
      ;; into `:text`, so the resolved page carries no `:resource` at all.
      (let [inline {:name "x" :kind "doc" :text "inline"}]
        (expect (dc/record? inline))
        (expect (throws? clojure.lang.ExceptionInfo #(#'dc/checked-record "test.edn" inline)))))
  (it "reads every declared record once, spending the resource it named"
      (let [rs (#'dc/manifest-records)]
        (expect (seq rs))
        (doseq [r rs]
          (expect (contains? dc/kinds (:kind r)) (str (:name r) " carries no kind"))
          (expect (not (contains? r :resource)) (str (:name r) " still points at a resource"))
          (expect (not (str/blank? (:text r))) (str (:name r) " carries no text")))))
  (it "reads the resources on the FIRST ask and never bakes them into the Var"
      ;; A `def` here would be evaluated by `graal-build-time` inside the BUILDER, so
      ;; every parsed record would ship in the image heap of every process.
      (expect (fn? @#'dc/manifest-records))
      (let [before (#'dc/manifest-records)]
        (expect (seq before))
        ;; Read once, then answered from the cache.
        (expect (identical? before (#'dc/manifest-records)))
        (dc/forget-records!)
        (let [after (#'dc/manifest-records)]
          ;; Forgotten, so read from the resources AGAIN - same records, new value.
          (expect (not (identical? before after)))
          (expect (= before after))))))

(defdescribe normalize-name-test
             (it "unwraps the JSON-keyed doc() argument map"
                 ;; Issue #291: sandbox arguments arrive with JSON (string) keys only.
                 (expect (= "index" (dc/normalize-name {"name" "Index.md"})))
                 (expect (= "extending" (dc/normalize-name {"slug" " Extending "})))
                 (expect (= "readme" (dc/normalize-name "README.md")))))
