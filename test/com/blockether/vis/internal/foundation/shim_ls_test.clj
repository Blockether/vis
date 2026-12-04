(ns com.blockether.vis.internal.foundation.shim-ls-test
  "The `ls` sandbox SHIM: the directory listing as an ordinary Python call.

   The listing returns a printable Python string. Host failures remain catchable
   Python exceptions, and the `:fs/access` gate decides which trees may be seen."
  (:require [clojure.java.io :as io]
            [clojure.string :as string]
            [charred.api :as json]
            [com.blockether.vis.internal.python.env :as ep]
            [com.blockether.vis.internal.python.host :as python-host]
            [com.blockether.vis.internal.activity.core :as activity]
            [com.blockether.vis.internal.extension.core :as extension]
            [com.blockether.vis.internal.foundation.editing.core :as editing]
            ;; Registers the shim, exactly as the built-in loader does in production.
            [com.blockether.vis.internal.foundation.shim-ls :as shim-ls]
            [com.blockether.vis.test-python-context :as tpc]
            [lazytest.core :refer [defdescribe expect it]]))

(defn- sandbox
  "A sandbox context with the built-in shims installed and no filesystem
   confinement, so the repo's own tree is the fixture."
  []
  (:python-context (tpc/new-context {})))

(defn- list-fixture-files
  "The regular files of the `test/resources/list-fixture` fixture directory."
  []
  (filter #(.isFile ^java.io.File %) (.listFiles (io/file "test/resources/list-fixture"))))

(defn- out
  "Stdout of `code` run as ONE driven block."
  [ctx code]
  (let [r (ep/run-python-block ctx code "t1/i1")]
    (expect (nil? (:error r)))
    (:stdout r)))

(defn- fixture-out
  "Run a Python block with a fixed tree in place of each directory walk."
  [ctx code entries]
  (with-redefs [editing/list-directories (fn [_ {:strs [paths]}]
                                           (mapv (fn [spec]
                                                   {"path" (.getName (io/file (if (map? spec) (get spec "path") spec)))
                                                    "entries" entries})
                                                 paths))]
    (out ctx code)))

(defn- sample-file [name size] {"name" name "type" "file" "size" size})

(defn- sample-dir
  [name files]
  {"name" name "type" "dir" "children" (mapv #(sample-file % 1) files)})

(def ^:private sample-tree
  [(sample-dir "a" ["1.txt" "2.txt" "3.txt"]) (sample-dir "b" ["1.txt" "2.txt"])
   (sample-file "c.txt" 1)])

(defn- with-fs-gate!
  "Install `hook-fn` as the one `:fs/access` gate for `body`, then tear it down.
   The gate lives in the GLOBAL op-hook registry, so the sandbox helper asks the
   same boundary the native readers ask."
  [hook-fn body]
  (try (extension/register-op-hook! {:op :fs/access :owner :ext/test-ls-shim-gate :fn hook-fn})
       (body)
       (finally (extension/unregister-op-hooks-for-owner! :ext/test-ls-shim-gate))))

(def ^:private names-py
  "Python that defines `names(text)`: every entry name of a listing, without header or size.
   A directory shares one line among its entries, separated by two spaces."
  (str
    "def names(text):\n"
    "    return [x.split(' ')[0] for l in text.split('\\n')[1:] for x in l.strip().split('  ') if x]\n"))

(defdescribe
  ls-shim-listing-test
  "`ls` answers ONE compact tree string, in the documented order."
  (it "renders a header, then the files and closed directories of a directory on one line"
      (let [ctx
            (sandbox)

            code
            (str names-py
                 "text = ls(\"src/com/blockether/vis/internal/foundation\")\n"
                 "lines = text.split(\"\\n\")\n" "head, labels = lines[0], names(text)\n"
                 "dirs = [l for l in labels if l.endswith(\"/\")]\n"
                 "files = [l for l in labels if not l.endswith(\"/\")]\n"
                 "print(head.endswith(\"foundation\"),\n"
                 "      labels[:len(dirs)] == dirs, dirs == sorted(dirs),\n"
                 "      \"editing/\" in dirs, \"shim_ls.clj\" in files,\n"
                 "      len(lines) == 2, \"\\u251c\" not in text)")]

        (expect (= "True True True True True True True\n" (out ctx code)))))
  (it "batches a LIST of paths into one blank-line separated section per directory"
      (let
        [ctx
         (sandbox)

         code
         (str
           names-py
           "text = ls([\"test/resources/list-fixture\",\n"
           "           {\"path\": \"src/com/blockether/vis/internal/foundation\", \"depth\": 1}])\n"
           "first, second = text.split(\"\\n\\n\")\n"
           "print(first.split(\"\\n\")[0].split(\"  \")[0].endswith(\"list-fixture\"),\n"
           "      \"iris.txt\" in names(first), \"editing/\" in names(second),\n"
           "      \"iris.txt\" not in second)")]

        (expect (= "True True True True\n" (out ctx code)))))
  (it "indents children under a bare open directory line, and hides dotfiles"
      (let [ctx
            (sandbox)

            code
            (str names-py
                 "text = ls(\"src/com/blockether/vis/internal/foundation\", depth=2)\n"
                 "lines = text.split(\"\\n\")\n"
                 "nested = [l for l in text.split(\"\\n\") if l.startswith(\"  \")]\n"
                 "hidden = names(ls(\".\", is_hidden=True))\n" "plain = ls(\".\")\n"
                 "print(lines[lines.index(\"editing/\") + 1].startswith(\"  \"),\n"
                 "      any(\"core.clj\" in l.split() for l in nested),\n"
                 "      \".gitignore\" in hidden, \".gitignore\" in plain,\n"
                 "      \"target/\" in plain)")]

        ;; gitignored entries stay out of the default listing on either axis
        (expect (= "True True True False False\n" (out ctx code)))))
  (it "accepts hidden as a keyword alias, overriding is_hidden when supplied"
      (let [ctx
            (sandbox)

            code
            (str "plain = ls('.')\n" "shown = ls('.', is_hidden=True)\n"
                 "print(ls('.', hidden=True) == shown,\n" "      ls('.', hidden=False) == plain,\n"
                 "      ls('.', is_hidden=True, hidden=False) == plain,\n"
                 "      ls(['.'], hidden=True) == shown) \n")]

        (expect (= "True True True True\n" (out ctx code)))))
  ;; Regression: the optional pattern keyword previously raised TypeError.
  (it "filters basenames by optional glob, preserving matching descendants and batch overrides"
      (let [ctx
            (sandbox)

            code
            (str names-py
                 "from pathlib import Path\n"
                 "p = Path('test/resources/list-fixture')\n" "plain = ls(p)\n"
                 "filtered = ls(p, pattern='iri?.txt')\n"
                 "batch = ls([p, {'path': p, 'pattern': None}], pattern='iri?.txt').split('\\n\\n')\n"
                 "tree = ls('test/resources', depth=2, pattern='iris.txt')\n"
                 "print(ls(p, pattern=None) == plain, ls(p, pattern='*') == plain,\n"
                 "      filtered.split('\\n')[1:] == ['iris.txt'], 'iris.txt' in names(filtered),\n"
                 "      batch == [filtered, plain], 'list-fixture/\\n' in tree,\n"
                 "      'iris.txt' in names(tree), 'amber.txt' not in tree,\n"
                 "      ls(p, pattern='__no_match__').endswith('  empty'),\n"
                 "      '.gitignore' not in names(ls('.', pattern='.git*')),\n"
                 "      '.gitignore' in names(ls('.', pattern='.git*', hidden=True)))")]

        (expect (= "True True True True True True True True True True True\n" (out ctx code)))))
  (it "rejects malformed patterns and filters case-sensitively within the requested depth"
      (let [ctx
            (sandbox)

            code
            (str "def rejected(pattern):\n"
                 "    try:\n" "        ls('test/resources', pattern=pattern)\n"
                 "    except Exception as e:\n" "        return type(e).__name__\n"
                 "print(rejected(42), rejected('['),\n"
                 "      ls('test/resources/list-fixture', pattern='IRIS.TXT').endswith('  empty'),\n"
                 "      ls('test/resources', depth=1, pattern='iris.txt').endswith('  empty'),\n"
                 "      'list-fixture/' in ls('test/resources', pattern='list-fixture'))")]

        (expect (= "VisToolError VisToolError True True True\n" (out ctx code)))))
  (it "sizes only a file of 64k or more, in at most four characters, and quotes spaced names"
      (let [ctx
            (sandbox)

            code
            "print(repr(ls('d')))"

            entries
            [(sample-file "small.txt" 65535) (sample-file "big.json" 65536)
             (sample-file "huge.bin" (* 3 1024 1024 1024)) (sample-file "my notes.md" 3)]]

        (expect (= "'d\\nsmall.txt  big.json 64k  huge.bin 3.0G  \"my notes.md\"'\n"
                   (fixture-out ctx code entries)))))
  ;; Regression: `ls(Path("src/..."))` raised `TypeError: 'PosixPath' object is not iterable` —
  ;; one path-like argument was iterated as if it were a list of paths.
  (it
    "takes a pathlib.Path alone, in a batch, and inside a per-path spec"
    (let
      [ctx
       (sandbox)

       code
       (str
         "from pathlib import Path\n"
         "root = Path(\"src/com/blockether/vis/internal/foundation\")\n"
         "text = ls(root)\n"
         "batch = ls([Path(\"test/resources/list-fixture\"), {\"path\": root, \"depth\": 1}]).split(\"\\n\\n\")\n"
         "print(\"core.clj\" in text.split(), len(batch) == 2,\n"
         "      \"iris.txt\" in batch[0].split(), \"editing/\" in batch[1].split())")]

      (expect (= "True True True True\n" (out ctx code))))))

(defdescribe
  ls-shim-worker-test
  (it "keeps the legacy directory rows door available"
      (let
        [ctx
         (sandbox)

         code
         (str
           "import json\n" "d = 'test/resources/list-fixture'\n"
           "rows = json.loads(__vis_list_directories__(json.dumps({'paths': [d]})))\n"
           "print(rows[0]['path'] == d, any(e['name'] == 'iris.txt' for e in rows[0]['entries']))\n")]

        (expect (= "True True\n" (out ctx code)))))
  ;; Regression: the deployed session worker must return listing rows, not a
  ;; transport envelope that the Python shim attempts to parse as JSON.
  (it "lists pathlib paths through the confined session worker"
      (let [directory
            (.getCanonicalPath (java.io.File. (System/getProperty "user.dir")))

            roots-fn
            (constantly [directory])]

        (tpc/with-own
          [ctx {} roots-fn
           {:worker? true
            :worker-policy-fn (fn []
                                {:roots-fn roots-fn :net-enabled? false})
            :jail-enabled? true
            :enabled? false}]
          (expect (= "True True True True\n"
                     (out ctx
                          (str "from pathlib import Path\n"
                               "d = Path('test/resources/list-fixture')\n"
                               "text = ls(Path('.'))\n"
                               "tree = ls(d.parent, pattern='list-fixture')\n"
                               "batch = ls([d, "
                               "{'path': Path('src/com/blockether/vis/internal/foundation')}])\n"
                               "print('AGENTS.md' in text.split(), 'list-fixture/' in tree, "
                               "'iris.txt' in batch.split() and 'core.clj' in batch.split(), "
                               "ls(d, pattern='iris.txt').split('\\n')[1:] == ['iris.txt'])"))))))))

(defdescribe
  ls-page-rpc-test
  (it "reads a page list through one request in the confined worker"
      (let [roots (constantly [(System/getProperty "user.dir")])]
        (tpc/with-own
          [ctx {} roots {:worker? true :jail-enabled? true}]
          (let [calls (atom [])
                dispatch python-host/dispatch]

            (with-redefs [python-host/dispatch (fn [& args]
                                                 (when (= (first args) ctx)
                                                   (swap! calls conj (nth args (- (count args) 2))))
                                                 (apply dispatch args))]
              (expect (= "3 [1, 2, 3]\n"
                         (out ctx
                              (str "first = ls('test/resources/list-fixture', limit=1)\n"
                                   "pages = list(first.pages(3))\n"
                                   "print(len(pages), [p.next_offset for p in pages])"))))
              (expect (= ["__vis_ls_page__" "__vis_page_call__"]
                         (filterv #{"__vis_ls_page__" "__vis_page_call__"} @calls)))))))))

(defdescribe
  ls-shim-failure-test
  "A failure is a Python exception, not a sentence to parse."
  (it "maps refusal / missing / file / malformed onto catchable exceptions"
      (let [ctx
            (sandbox)

            code
            (str "def kind(f):\n"
                 "    try:\n" "        f()\n"
                 "        return \"none\"\n" "    except Exception as e:\n"
                 "        return type(e).__name__\n" "print(kind(lambda: ls(\"deps.edn\")),\n"
                 "      kind(lambda: ls(\"src/com/blockether/nope\")),\n"
                 "      kind(lambda: ls([])))")]

        (expect (= "VisToolError VisToolError VisToolError\n" (out ctx code)))))
  ;; Regression, issue #126: an invented address (a filesystem path assembled from
  ;; a language namespace) bounced with nothing but "no such path", so the next
  ;; call guessed again. The recovery has to survive the move into Python.
  (it "names the nearest existing directory in the host error"
      (let [ctx
            (sandbox)

            code
            (str "try:\n"
                 "    ls(\"src/com/blockether/nope\")\n" "except Exception as e:\n"
                 "    m = str(e)\n"
                 "print(\"list `src/com/blockether` first\" in m, \"namespace\" not in m)")]

        (expect (= "True True\n" (out ctx code)))))
  ;; Regression: an invalid bridge answer surfaced as a bare
  ;; JSONDecodeError underlining the caller's own `ls(...)` line, so a host
  ;; marshalling regression read as a mistake in the block that called it.
  (it "names the listing bridge when its reply is not a map or list"
      (let [ctx
            (sandbox)

            code
            (str "g = globals()\n" "saved = g[\"__vis_ls_page__\"]\n"
                 "g[\"__vis_ls_page__\"] = lambda *_a: \"[Ljava.lang.String;@1a\"\n" "try:\n"
                 "    ls(\".\")\n" "except Exception as e:\n"
                 "    m = str(e)\n"
                 "    print(type(e).__name__, \"listing bridge\" in m, \"Ljava\" in m)\n"
                 "finally:\n" "    g[\"__vis_ls_page__\"] = saved\n"
                 "d = \"test/resources/list-fixture\"\n" "print(ls(d).startswith(d))")]

        (expect (= "RuntimeError True True\nTrue\n" (out ctx code)))))
  (it
    "raises a host tool error when the `:fs/access` gate refuses the directory"
    (let
      [ctx
       (sandbox)

       hook
       (fn [_env _op ctx]
         (when (string/includes? (str (:path ctx)) "list-fixture")
           "the shim sources are sealed; ask their owner"))

       code
       (str
         "def kind(f):\n" "    try:\n"
         "        f()\n" "        return \"none\"\n"
         "    except Exception as e:\n"
         "        return type(e).__name__ + \":\" + (\"sealed\" in str(e) and \"said\" or \"mute\")\n"
         "print(kind(lambda: ls(\"test/resources/list-fixture\")),\n"
         "      kind(lambda: ls(\"src/com/blockether/vis/internal/foundation\")))")]

      ;; The gate's own sentence crosses the boundary verbatim, and a directory
      ;; it did not name stays readable.
      (expect (= "VisToolError:said none\n" (with-fs-gate! hook #(out ctx code))))))
  (it "omits a denied child from both text and flat paths"
      (let [ctx (sandbox)
            hook (fn [_env _op {:keys [path]}]
                   (when (string/ends-with? path "/test/resources/list-fixture/iris.txt")
                     "sealed"))
            code (str names-py "p = 'test/resources/list-fixture'\n"
                      "import json\n"
                      "rows = json.loads(__vis_list_directories__(json.dumps({'path': p})))\n"
                      "print('iris.txt' in names(ls(p)), 'fern.txt' in names(ls(p)), "
                      "p + '/iris.txt' in ls(p, as_paths=True), "
                      "any(row['name'] == 'iris.txt' for row in rows[0]['entries']))")]
        (expect (= "False True False False\n" (with-fs-gate! hook #(out ctx code)))))))

(defdescribe
  ls-shim-host-failure-test
  "Listing failures use the normal host-tool error boundary."
  ;; Regression, issue #126: a guessed path in a batch must name the real parent
  ;; without repeating the Python block, and retain the canonical failure identity.
  (it "reports one compact host error and stops a batch containing a missing directory"
      (tpc/with-own
        [ctx {}]
        (let [code
              (str "print('before')\n"
                   "paths = ['test/resources/list-fixture', 'resources/__vis_missing_ls__/nested']\n"
                   "ls(paths)\n" "print('after')")

              result
              (ep/run-python-block ctx code "t1/i1")

              {:keys [message data]}
              (:error result)]

          (expect (= "before\n" (:stdout result)))
          (expect
            (=
              "ls: no such directory `resources/__vis_missing_ls__/nested`; list `resources` first."
              message))
          (expect (= :python/host (:phase data)))
          (expect (= :vis/tool-failure (:type data)))
          (expect (= :ls (:symbol data)))
          (expect (= 3 (:line data))))))
  (it "keeps absolute missing-path diagnostics relative to the project"
      (tpc/with-own
        [ctx {}]
        (let [code
              (str "from pathlib import Path\n"
                   "ls(Path('resources/__vis_missing_ls__/nested').absolute())")

              result
              (ep/run-python-block ctx code "t1/i1")]

          (expect
            (=
              "ls: no such directory `resources/__vis_missing_ls__/nested`; list `resources` first."
              (get-in result [:error :message]))))))
  (it "keeps Python argument errors distinct from host failures"
      (tpc/with-own [ctx {}]
                    (let [result
                          (ep/run-python-block ctx "ls('test/resources', depth='deep')" "t1/i1")

                          {:keys [message data]}
                          (:error result)]

                      (expect (= :python/runtime (:phase data)))
                      (expect (string/starts-with? message "ValueError:"))
                      (expect (string/includes? message "ls('test/resources', depth='deep')"))))))

(defdescribe
  ls-symbol-content-test
  "Symbol-owned listing presentation."
  (it
    "shows only the final listing on the real shim invocation and preserves the returned tree"
    (let [ctx
          (sandbox)

          events
          (atom [])

          state
          (atom activity/empty-state)

          visible-counts
          (atom [])]

      (binding [extension/*tool-event-sink* (fn [event]
                                              (swap! events conj event)
                                              (swap! state activity/reduce-event event)
                                              (swap! visible-counts conj
                                                (count (:rows (activity/presentation @state)))))]
        (expect (string/includes? (out ctx "print(ls('test/resources/list-fixture'))") "iris.txt")))
      (let [projection
            (activity/presentation @state)

            row
            (first (:rows projection))]

        (expect (= :observation (:classification (first @events))))
        (expect (= "ls" (:operation row)))
        (expect (= "succeeded" (:state row)))
        (expect (= [0 0 1] @visible-counts))
        (expect (= [:start :content :terminal] (mapv :phase @events)))
        (expect (false? (:show-start (first @events))))
        (expect (= "Listed directory" (get-in row [:presentation "headline"])))
        (expect (string/includes? (get-in row [:presentation "summary"])
                                  "test/resources/list-fixture"))
        (expect (= @state (activity/replay @events)))
        (expect (string/includes? (get-in row [:presentation "summary"]) "files"))
        (expect (= "table" (get-in row [:presentation "content" 0 "type"])))
        (expect (some #(= "iris.txt" (first %)) (get-in row [:presentation "content" 0 "rows"]))))))
  (it
    "compacts absolute single and batched directory paths only in Activity"
    (let [project
          (str (System/getProperty "user.home") "/activity-project")

          path
          (str project "/src")

          other
          (str (System/getProperty "user.home") "/other-project/src")

          symbol
          (deref (ns-resolve 'com.blockether.vis.internal.foundation.shim-ls 'listing-symbol))]

      (doseq [paths [[path] [path other]]]
        (let [events (atom [])
              rows (mapv #(hash-map "path" % "entries" []) paths)
              result (with-redefs [editing/list-directories (fn [_ args]
                                                              (expect (= paths (get args "paths")))
                                                              rows)]
                       (binding [extension/*tool-event-sink* #(swap! events conj %)]
                         (extension/invoke-symbol-wrapper {:ext/name "foundation-shim-ls"}
                                                          symbol
                                                          [{"paths" paths}]
                                                          {:workspace/root project
                                                            :security-policy {:process-jail {:allow-read [other]}}})))
              view (get-in (activity/presentation (activity/replay @events))
                           [:rows 0 :presentation])]

          (expect (= rows result))
          (expect (not (string/includes? (get view "summary") project)))
          (if (= 1 (count paths))
            (expect (= "src · 0 directories · 0 files" (get view "summary")))
            (expect (= ["src" "~/other-project/src"]
                       (mapv #(get % "headline") (get view "sections")))))))))
  ;; Regression #285: filtered, empty listings must not look like empty directories.
  (it "shows the applied pattern, filtered counts and every section in an eight-directory batch"
      (let [ctx
            (sandbox)

            events
            (atom [])

            result
            (binding [extension/*tool-event-sink* #(swap! events conj %)]
              (out ctx "p = 'test/resources/list-fixture'\nprint(ls([p] * 8, pattern='AGENTS.md'))"))

            view
            (get-in (activity/presentation (activity/replay @events)) [:rows 0 :presentation])]

        (expect (= 8 (count (re-seq #"  empty" result))))
        (expect (= "Listed 8 directories" (get view "headline")))
        (expect (= "Pattern: AGENTS.md · 0 shown entries" (get view "summary")))
        (expect (= 8 (count (get view "sections"))))
        (expect (every? #(= "Pattern: AGENTS.md · 0 shown directories · 0 matching files"
                            (get % "summary"))
                        (get view "sections")))))
  (it "labels a per-path override as unfiltered rather than inheriting the shared pattern"
      (let [ctx
            (sandbox)

            events
            (atom [])

            result
            (binding [extension/*tool-event-sink* #(swap! events conj %)]
              (out ctx
                   (str "p = 'test/resources/list-fixture'\n"
                        "print(ls([p, {'path': p, 'pattern': None}], pattern='AGENTS.md'))")))

            view
            (get-in (activity/presentation (activity/replay @events)) [:rows 0 :presentation])]

        (expect (string/includes? result "iris.txt"))
        (expect (string/includes? (get view "summary") "Filters differ by directory"))
        (expect (= "Pattern: AGENTS.md · 0 shown directories · 0 matching files"
                   (get-in view ["sections" 0 "summary"])))
        (expect (= (str "Unfiltered · 0 directories · " (count (list-fixture-files)) " files")
                   (get-in view ["sections" 1 "summary"])))))
  (it
    "bounds batch content and reports omitted entries without losing nested paths"
    (let [entry
          {"name" "same.txt" "path" "root/nested/same.txt" "type" "file" "size" 42}

          directory
          {"path" "root" "entries" (vec (repeat 40 entry))}

          content
          (#'shim-ls/listing-presentation (repeat 5 directory))

          tables
          (mapcat #(get % "content") (get content "sections"))

          hostile
          (apply str (repeat 2000 (char 1)))

          bounded
          (#'shim-ls/listing-presentation
           (repeat 16
                   {"path" hostile
                    "pattern" "AGENTS.md"
                    "entries" (repeat 40 (assoc entry "path" hostile))}))

          overflow
          (#'shim-ls/listing-presentation (repeat 17 {"path" "empty" "entries" []}))]

      (expect (= "Listed 5 directories" (get content "headline")))
      (expect (= 5 (count (get content "sections"))))
      (expect (= [12 12 12 12 12] (mapv #(count (get % "rows")) tables)))
      (expect (= "nested/same.txt" (get-in content ["sections" 0 "content" 0 "rows" 0 0])))
      (expect (string/includes? (get-in content ["sections" 0 "summary"]) "12 of 40"))
      (expect (= 16 (count (get bounded "sections"))))
      (expect (string/includes? (get-in bounded ["sections" 15 "summary"]) "Pattern: AGENTS.md"))
      (expect (string/includes? (get-in bounded ["sections" 15 "summary"])
                                "entries omitted from Activity"))
      (expect (= 16 (count (get overflow "sections"))))
      (expect (string/includes? (get overflow "summary") "showing 16 of 17 directories"))
      (expect (< (alength (.getBytes ^String (json/write-json-str bounded) "UTF-8")) 32768))))
  (it "a listed FILE carries the path that opens it, a directory carries none"
      ;; BLO-172: the listing printed names the reader could not press. Every file
      ;; row now ships its absolute path; directories and relative entries ship "".
      (let [view
            (#'shim-ls/listing-presentation
             [{"path" "/w/src"
               "entries" [{"name" "core.clj" "path" "/w/src/core.clj" "type" "file" "size" 12}
                          {"name" "util" "path" "/w/src/util" "type" "dir"}
                          {"name" "loose.clj" "path" "loose.clj" "type" "file" "size" 3}]}])

            table
            (get-in view ["content" 0])]

        (expect (= ["core.clj" "util/" "loose.clj"] (mapv first (get table "rows"))))
        (expect (= ["/w/src/core.clj" "" ""] (get table "paths")))))
  (it "keeps failure truthful and catchable when Activity is enabled"
      (let [ctx
            (sandbox)

            events
            (atom [])]

        (binding [extension/*tool-event-sink* #(swap! events conj %)]
          (expect (= "caught\n"
                     (out ctx "try:\n    ls('deps.edn')\nexcept Exception:\n    print('caught')"))))
        (let [projection (-> @events
                             activity/replay
                             activity/presentation)]
          (expect (false? (:show-start (first @events))))
          (expect (= [:start :terminal] (mapv :phase @events)))
          (expect (= "List directories" (get-in projection [:rows 0 :presentation "headline"])))
          (expect (= "failed" (:state projection)))
          (expect (= 1 (get-in projection [:counts :failed])))
          (expect (= 1 (count (:rows projection))))))))

;; Regression, user report: feeding a listing to `cat` or `grep` meant parsing the
;; rendered tree back into paths, so sessions fell back to a hand-rolled `os.walk`.
;; User request: a long listing must not flood the context, and the reader must
;; be able to walk the rest of it the way a capped grep continues.
(defdescribe
  ls-shim-paging-test
  "`limit` caps a page level by level, and the page continues itself like grep."
  (it "keeps Python suffix counts and tie order through the host door"
      (let [ctx (sandbox)]
        (doseq [[names expected]
                [[["show" "😀." "x.😀"] "d  0d 3f  1-1 of 3\nshow  +2 more (1 ., 1 .😀)\n"]
                 [["show" "." ".." ".env" "a." "a.tar.gz" "😀.z"]
                  "d  0d 7f  1-1 of 7\nshow  +6 more (2 ., 2 other, 1 .gz, 1 .z)\n"]
                 [["show" "a.\n" "a.tar.gz\n" "z.\npart" "\na" "😀.z"]
                  "d  0d 6f  1-1 of 6\nshow  +5 more (1 .\n, 1 .\npart, 1 .gz\n, 1 .z, …)\n"]
                 [["show" "a.😀" "a.\ue000" "a.É" "a.Z" "a.a" "a.𐀀"]
                  "d  0d 7f  1-1 of 7\nshow  +6 more (1 .Z, 1 .a, 1 .É, 1 .\ue000, …)\n"]]]
          (expect (=
                    expected
                    (fixture-out ctx "print(ls('d', limit=1))" (mapv #(sample-file % 1) names)))))))
  (it
    "uses the complete request in the page envelope to read the next page"
    (let
      [ctx
       (sandbox)

       code
       (str
         "import json\n"
         "saved = __vis_ls_page__\n" "saved_page = __vis_page_call__\n"
         "cursor = {'door': 'page_next', 'replay': {'tool': 'ls', 'args': [['e']], 'kwargs': {'offset': [7]}}}\n"
         "def bridge(paths, args, opts):\n"
         "    assert paths == 'd' and args == () and opts == {}\n"
         "    return {'__vis_page__': {'text': 'first', 'next_offset': 1, 'next': cursor, 'data': {}}}\n"
         "def page_call(request):\n" "    assert request == cursor\n"
         "    return {'__vis_page__': {'text': 'second', 'next_offset': [None], 'next': None, 'data': {}}}\n"
         "globals()['__vis_ls_page__'] = bridge\n"
         "globals()['__vis_page_call__'] = page_call\n" "try:\n"
         "    first = ls('d')\n" "    second = next(first)\n"
         "    print(first, first.next_offset, second, second.next_offset, next(second, None))\n"
         "finally:\n"
         "    globals()['__vis_ls_page__'] = saved\n"
         "    globals()['__vis_page_call__'] = saved_page\n")]

      (expect (= "first 1 second [None] None\n" (out ctx code)))))
  (it
    "shows the page range in the header and walks every page exactly once"
    (let
      [ctx
       (sandbox)

       code
       (str
         "import pickle\n"
         "first = ls(\"d\", depth=2, limit=4)\n" "second = next(first)\n"
         "walked = [page.next_offset for page in first.pages()]\n" "print(repr(first))\n"
         "print(repr(second))\n"
         "print(first.next_offset, first.is_capped, second.next_offset, next(second, None))\n"
         "print(walked, first.all() == ls(\"d\", depth=2, limit=None), second == ls(\"d\", depth=2, limit=4, offset=4))\n"
         "print(pickle.loads(pickle.dumps(first)) == first, type(pickle.loads(pickle.dumps(first))).__name__)\n")]

      (expect
        (=
          "'d  2d 1f  1-4 of 8\\nb/ 2  c.txt\\na/\\n  1.txt  +2 more (2 .txt)'\n'd  2d 1f  5-8 of 8\\na/\\n  2.txt  3.txt\\nb/\\n  1.txt  2.txt'\n4 True None None\n[4, None] True True\nTrue str\n"
          (fixture-out ctx code sample-tree)))))
  (it
    "pages each directory of a batch on its own and refuses a bad window"
    (let [ctx
          (sandbox)

          code
          (str "def refused(**kw):\n"
               "    try:\n" "        ls(\"d\", **kw)\n"
               "    except ValueError as e:\n" "        return str(e)\n"
               "batch = ls([\"d\", {\"path\": \"e\", \"depth\": 1}], depth=2, limit=4)\n"
               "rest = next(batch)\n"
               "print(batch.next_offset, rest.next_offset, rest.split(\"\\n\")[0])\n"
               "print(ls(\"d\", offset=9))\n"
               "print(refused(limit=0))\n" "print(refused(offset=-1))\n")]

      (expect
        (=
          "[4, 4] [None, None] d  2d 1f  5-8 of 8\nd  2d 1f  · offset 9 is past the last entry (8)\nls: limit must be an int >= 1 or None, got 0\nls: offset must be an int >= 0, got -1\n"
          (fixture-out ctx code sample-tree)))))
  (it
    "answers the result probe and bounds a page walk as a grep page does"
    ;; Audit of the paging protocol: `page.get("op")` raised AttributeError,
    ;; `page.pages(None)` and `page.all(max_pages=2)` raised TypeError.
    (let
      [ctx
       (sandbox)

       code
       (str
         "page = ls(\"d\", limit=1)\n"
         "print(page.get(\"op\"), page.keys(), [len(list(page.pages(n))) for n in (None, 0, 12)])\n"
         "two, every = page.all(max_pages=2), page.all()\n"
         "print(two.startswith(ls(\"d\", limit=2) + \"\\n\"), two.split(\"\\n\")[-1])\n"
         "print(every == ls(\"d\", limit=None), page.all(max_pages=12) == every, type(every).__name__)\n")]

      (expect
        (=
          (str
            "None [] [10, 0, 12]\n"
            "True … stopped after 2 pages — more entries remain: ls(…, offset=2), a higher max_pages, or limit=None.\n"
            "True True __VisResultStr__\n")
          (fixture-out ctx code (mapv #(sample-file (format "%02d" %) 1) (range 12))))))))

;; `as_paths` answers the same walk as the flat list the next call actually needs.
(defdescribe
  ls-as-paths-options-test
  (it "rejects page options before walking when the result is a plain list"
      (let [ctx (sandbox)]
        (expect (= "page options refused\n"
                   (out ctx
                        (str "for options in ({'limit': 1}, {'limit': 250}, {'offset': 0}):\n"
                             "    try:\n        ls('not-a-directory', as_paths=True, **options)\n"
                             "    except ValueError as e:\n        assert 'as_paths' in str(e)\n"
                             "    else:\n        raise AssertionError('page option accepted')\n"
                             "print('page options refused')")))))))

(defdescribe
  ls-shim-as-paths-test
  "`as_paths=True` answers a flat list of full paths instead of the tree."
  (it
    "returns the requested path joined with each entry, in listing order"
    (let [ctx
          (sandbox)

          code
          (str "d = \"src/com/blockether/vis/internal/foundation\"\n" "tree = ls(d)\n"
               "paths = ls(d, as_paths=True)\n"
               "labels = [l.split(\" \")[0] for l in tree.split(\"\\n\")[1].split(\"  \")]\n"
               "names = [(p[:-1].split(\"/\")[-1] + \"/\") if p.endswith(\"/\")\n"
               "         else p.split(\"/\")[-1] for p in paths]\n"
               "print(isinstance(paths, list),\n"
               "      all(p.startswith(d + \"/\") for p in paths),\n"
               "      names == labels,\n" "      any(p.endswith(\"/editing/\") for p in paths))")]

      (expect (= "True True True True\n" (out ctx code)))))
  ;; Regression, user report: an absolute request inside the workspace came back
  ;; workspace-relative, so `Path(p).relative_to(directory)` raised ValueError.
  (it "keeps an absolute request absolute inside the workspace"
      (let [ctx
            (sandbox)

            d
            (str (System/getProperty "user.dir") "/src/com/blockether/vis/internal/foundation")

            code
            (str "from pathlib import Path\n"
                 "d = " (pr-str d)
                 "\n" "paths = ls(Path(d), as_paths=True)\n"
                 "rel = [Path(p).relative_to(d).as_posix() for p in paths]\n"
                 "print(all(p.startswith(d + \"/\") for p in paths), \"editing\" in rel)")]

        (expect (= "True True\n" (out ctx code)))))
  (it "joins entries to the requested path with `~` expanded, not the shown path"
      (let [ctx
            (sandbox)

            code
            (str "import os\n"
                 "paths = ls('~/project', as_paths=True)\n"
                 "print(paths == [os.path.expanduser('~/project/a.txt')])")]

        (with-redefs [editing/list-directories (constantly [{"path" "shown"
                                                             "entries" [(sample-file "a.txt" 0)]}])]
          (expect (= "True\n" (out ctx code))))))
  (it "descends with depth and flattens a BATCH into one list"
      (let [ctx
            (sandbox)

            code
            (str "paths = ls([\"test/resources/list-fixture\",\n"
                 "            \"src/com/blockether/vis/internal/foundation\"], depth=2,\n"
                 "           as_paths=True)\n"
                 "print(all(isinstance(p, str) for p in paths),\n"
                 "      any(p.endswith(\"test/resources/list-fixture/iris.txt\") for p in paths),\n"
                 "      any(p.endswith(\"/foundation/editing/core.clj\") for p in paths),\n"
                 "      not any(p.endswith(\"//\") for p in paths))")]

        (expect (= "True True True True\n" (out ctx code)))))
  (it "still hides dotfiles unless is_hidden asks for them"
      (let [ctx
            (sandbox)

            code
            (str "shown = ls(\".\", as_paths=True)\n"
                 "print(not any(p.split(\"/\")[-1].startswith(\".\") for p in shown),\n"
                 "      any(p.split(\"/\")[-1].startswith(\".\")\n"
                 "          for p in ls(\".\", as_paths=True, is_hidden=True)))")]

        (expect (= "True True\n" (out ctx code))))))

(defdescribe ls-shim-ignored-test
             "`is_ignored=True` lists gitignored entries; the default keeps them out."
             (it "lists a gitignored directory only when is_ignored asks for it"
                 (let [ctx
                       (sandbox)

                       code
                       (str names-py
                            "plain = ls('.', is_hidden=True)\n"
                            "wide = ls('.', is_hidden=True, is_ignored=True)\n"
                            "spec = ls([{'path': '.', 'is_ignored': True}], is_hidden=True)\n"
                            "flat = ls('.', is_hidden=True, is_ignored=True, as_paths=True)\n"
                            "print('.cpcache/' in names(plain), '.cpcache/' in names(wide),\n"
                            "      spec == wide, './.cpcache/' in flat,\n"
                            "      'is_ignored=False' in ls.__doc__)")]

                   (expect (= "False True True True True\n" (out ctx code)))))
             (it "applies the ignore files again when is_ignored is false"
                 (let
                   [ctx
                    (sandbox)

                    code
                    "print(ls('.', is_hidden=True, is_ignored=False) == ls('.', is_hidden=True))"]

                   (expect (= "True\n" (out ctx code))))))
