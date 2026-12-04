(ns com.blockether.vis.internal.apropos-resource-test
  "Harvest the Python shim packs that declare static apropos resources.

   For a pack with Python-owned pages, use one sandbox to collect its docstrings.
   Compare the flat records with the resource in its manifest entry. Shared guest
   verbs have host pages and no static copy. To update the Python-owned records:

     (require (quote com.blockether.vis.internal.apropos-resource-test) :reload)
     (com.blockether.vis.internal.apropos-resource-test/regenerate!)"
  (:require [charred.api :as json]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [com.blockether.vis.internal.docs.corpus :as corpus]
            [com.blockether.vis.internal.python.env :as ep]
            [com.blockether.vis.internal.python.worker :as worker]
            [com.blockether.vis.internal.extension.core :as extension]
            [com.blockether.vis.internal.extension.manifest :as manifest]
            [com.blockether.vis.internal.foundation.shim-file :as shim-file]
            [com.blockether.vis.internal.runtime.guest-discovery :as guest-discovery]
            [com.blockether.vis.internal.runtime.guest-docs :as guest-docs]
            [com.blockether.vis.test-python-context :as tpc]
            [lazytest.core :refer [defdescribe expect it]])
  (:import [java.io File]))

(defn- resource-file [path] (str "resources/" path))

(defn- shim-entries
  "Every manifest entry that lends sandbox shims, paired with what it lends.

   Which entry owns a shim is a FACT of the registration, never the spelling of a
   namespace: `vis/extension` stamps `:ext/source-nses` with the namespace that
   declared the extension, so a shim registered from anywhere at all is still found,
   and a pack that stops lending shims stops owning records."
  []
  (manifest/initialize!)
  (let [lends (into {}
                    (for [ext (extension/registered-extensions)
                          :let [shims (extension/ext-sandbox-shims ext)]
                          :when (seq shims)
                          ns-sym (extension/ext-source-nses ext)]

                      [ns-sym shims]))]
    (into []
          (keep (fn [entry]
                  (when-let [shims (get lends (symbol (namespace (:register entry))))]
                    (assoc entry :shims (vec shims)))))
          (manifest/entries))))

(defn- public-globals
  "The shim globals a person can look up. A `__name__` global is host state."
  [shims]
  (remove #(str/starts-with? % "__") (filter string? (mapcat :shim/globals shims))))

(defn- shim-names
  "Every module and global one pack's shims lend, in declaration order."
  [shims]
  (vec (distinct (concat (filter string? (mapcat :shim/imports shims))
                         (public-globals shims)))))

(defn- registered-shims [] (mapcat :shims (shim-entries)))

(def ^:private harvest-python
  "The harvester runs inside one throwaway sandbox context and answers JSON."
  "import builtins, inspect, json, types


def _own_doc(obj):
    if isinstance(obj, type):
        d = obj.__dict__.get('__doc__')
    else:
        d = getattr(obj, '__doc__', None)
    return d if isinstance(d, str) else ''


def _first_line(name, obj):
    for line in _own_doc(obj).splitlines():
        line = line.strip()
        if not line:
            continue
        if line.startswith(name + '('):
            return ''
        return line
    return ''


def _owned(mod, obj):
    if '__vis_install_' in str(getattr(obj, '__qualname__', '')):
        return True
    root = mod.__name__.split('.')[0]
    if isinstance(obj, types.ModuleType):
        return str(getattr(obj, '__name__', '')).split('.')[0] == root
    owner = getattr(obj, '__module__', None)
    if owner is None:
        return True
    return str(owner).split('.')[0] == root


def _kind(obj):
    if isinstance(obj, types.ModuleType):
        return 'module'
    if isinstance(obj, type):
        return 'class'
    if callable(obj):
        return 'function'
    return 'data'


def _sig(name, obj):
    if not callable(obj):
        return name
    try:
        return name + str(inspect.signature(obj))
    except Exception:
        return name + '(...)'


def _members(mod):
    out = []
    for name in sorted(dir(mod)):
        if name.startswith('_'):
            continue
        try:
            obj = getattr(mod, name)
        except Exception:
            continue
        if not _owned(mod, obj):
            continue
        kind = _kind(obj)
        row = {'name': name, 'kind': kind, 'sig': _sig(name, obj)}
        doc = '' if kind == 'data' else _first_line(name, obj)
        if doc:
            row['doc'] = doc
        out.append(row)
    return out


def __vis_harvest__(modules, names):
    out = {}
    for m in modules:
        try:
            mod = __import__(m)
            for part in m.split('.')[1:]:
                mod = getattr(mod, part)
        except Exception as exc:
            out[m] = {'error': '%s: %s' % (type(exc).__name__, exc)}
            continue
        out[m] = {'kind': 'module',
                  'sig': m,
                  'doc': inspect.cleandoc(_own_doc(mod)),
                  'names': _members(mod)}
    for n in names:
        obj = globals().get(n, None)
        if obj is None:
            obj = getattr(builtins, n, None)
        if obj is None:
            out[n] = {'error': 'not bound'}
            continue
        out[n] = {'kind': _kind(obj),
                  'sig': _sig(n, obj),
                  'doc': inspect.cleandoc(_own_doc(obj)),
                  'names': []}
    return json.dumps(out, sort_keys=True)")

(defn- py-list [xs] (str "[" (str/join ", " (map pr-str xs)) "]"))

(defn harvest!
  "Import every declared shim in one throwaway context."
  []
  (let [shims
        (mapcat :shims (filter :apropos (shim-entries)))

        modules
        (vec (distinct (filter string? (mapcat :shim/imports shims))))

        globals
        (vec (distinct (public-globals shims)))

        ctx
        (:python-context (tpc/new-context {}))

        code
        (str harvest-python
             "\nprint(__vis_harvest__("
             (py-list modules)
             ", "
             (py-list globals)
             "))")

        out
        (try (:stdout (ep/run-python-block ctx code)) (finally (ep/dispose-python-context! ctx)))]

    (into (sorted-map) (json/read-json (str/trim (str out)) :key-fn identity))))

(def ^:private kind-labels
  [["class" "Classes"] ["function" "Functions"] ["module" "Modules"] ["data" "Data"]])

(defn- member-line
  [{:strs [sig doc]}]
  (let [d (str/trim (str doc))]
    (if (str/blank? d) sig (str sig " — " (if (> (count d) 90) (str (subs d 0 88) "…") d)))))

(defn- page
  [nm {doc "doc" names "names"}]
  (let [by-kind
        (group-by #(get % "kind") names)

        section
        (fn [[kind label]]
          (when-let [members (seq (get by-kind kind))]
            (str label ":\n" (str/join "\n" (map #(str "  " (member-line %)) members)))))

        body
        (keep section kind-labels)]

    (str/trim (str/join
                "\n\n"
                (cond-> [(str/trim (str doc))]
                  (seq body)
                  (into body)

                  (seq names)
                  (conj
                    (str "Read one member: doc(\"" nm "." (get (first names) "name") "\")")))))))

(defn- member-entry
  [root member]
  (let [member-name
        (str (get member "name"))

        kind
        (str (get member "kind"))

        text
        (str/trim (str (get member "doc")))]

    (when (and (seq member-name) (seq text))
      (cond-> (array-map :name (if (str/starts-with? member-name (str root "."))
                                 member-name
                                 (str root "." member-name))
                         :kind (or (#{"function" "class" "module"} kind) "function")
                         :text text)
        (#{"function" "class"} kind)
        (assoc :call (str (get member "sig")))))))

(defn- apropos-entries
  [harvest]
  (into []
        (mapcat (fn [[nm entry]]
                  (let [kind
                        (str (get entry "kind"))

                        root
                        (cond-> (array-map :name nm :kind kind :text (page nm entry))
                          (#{"function" "class"} kind)
                          (assoc :call (str (get entry "sig"))))]

                    (cons root (keep #(member-entry nm %) (get entry "names"))))))
        harvest))

(defn- pack-harvest
  "The slice of one whole-distribution harvest that belongs to one pack, in the
   sorted order the resource is written in."
  [harvest shims]
  (into (sorted-map) (select-keys harvest (shim-names shims))))

(defn- stored-entries
  [path]
  (json/read-json (slurp (resource-file path) :encoding "UTF-8") :key-fn keyword))

(defn- json-text
  [entries]
  (str (json/write-json-str entries :indent-str "  " :escape-slash false :escape-unicode false)
       "\n"))

(defn regenerate!
  "Re-harvest and rewrite one apropos resource per shim pack. Returns
   `{resource record-count}`."
  []
  (let [harvest (harvest!)]
    (into (sorted-map)
          (for [{:keys [apropos shims]} (filter :apropos (shim-entries))
                :let [entries (apropos-entries (pack-harvest harvest shims))]]

            (do (spit (resource-file apropos) (json-text entries) :encoding "UTF-8")
                [apropos (count entries)])))))

(defn- shim-python-paths [^File root]
  (for [^File file (sort (file-seq root))
        :when (and (.isFile file) (str/ends-with? (.getName file) ".py"))]
    (str/replace (str (.relativize (.toPath root) (.toPath file))) "\\" "/")))

(defn- nested-shims [paths]
  (filter #(str/includes? % "/") paths))

(def ^:private sdk-entry "blockether/vis/__init__.py")

(def ^:private old-entrypaths
  ["blockether/vis/extension.py" "vis-host-python/extension.py"])

(defn- sdk-entrypath? [path]
  (or (= "extension.py" path)
      (re-find #"(?:^|/)blockether/vis/(?:__init__|extension)\.py$" path)))

(defn- staged-sdk-entries [sources]
  (into {}
        (filter (fn [[path resource]]
                  (or (sdk-entrypath? path)
                      (= sdk-entry resource)
                      (some #{resource} old-entrypaths))))
        sources))

(defdescribe shim-source-layout-test
  (it "keeps all host Python shims at the top level"
      (let [paths (shim-python-paths (io/file "resources/vis-host-python"))]
        (expect (seq paths))
        (expect (empty? (nested-shims paths))
                (str "Nested host shims: " (str/join ", " (nested-shims paths))))))
  (it "stages the SDK package entrypoint from its one source resource"
      (let [resource-urls (fn [path]
                            (vec (enumeration-seq (.getResources (clojure.lang.RT/baseLoader) path))))
            canonical (io/file "packages/vis-agent/src" sdk-entry)
            staged (str "vis_engine/" sdk-entry)
            staged-sources @@#'worker/guest-sources
            sdk-text (slurp canonical)]
        (expect (= [(.toURL (.toURI (.getCanonicalFile canonical)))] (resource-urls sdk-entry)))
        (doseq [path old-entrypaths]
          (expect (empty? (resource-urls path)) (str "Old SDK entrypoint: " path)))
        (expect (= {sdk-entry sdk-entry} (staged-sdk-entries worker/engine-sources)))
        (expect (= {staged sdk-text}
                   (into {} (filter (fn [[path text]] (or (sdk-entrypath? path) (= sdk-text text))))
                         staged-sources)))))
  (it "reports a nested shim but accepts a flat shim"
      (expect (= ["file/attach.py"] (nested-shims ["attach.py" "file/attach.py"]))))
  (it "reports duplicate staged entrypoints, not other SDK package modules"
      (expect (= {"vis_engine/blockether/vis/__init__.py" sdk-entry
                  "vis_engine/blockether/vis/extension.py" "blockether/vis/extension.py"
                  "copy.py" sdk-entry}
                 (staged-sdk-entries {"vis_engine/blockether/vis/__init__.py" sdk-entry
                                      "vis_engine/blockether/vis/extension.py" "blockether/vis/extension.py"
                                      "copy.py" sdk-entry
                                      "vis_engine/blockether/vis/aio/__init__.py" "blockether/vis/aio/__init__.py"})))))

(defdescribe python-shim-fallback
  (it "builds all eight Python help pages without session facts"
      (let [pages (guest-docs/python-shim-pages)
            names ["attach" "edit" "get_attachment" "list_attachments" "ls"
                   "read_attachment" "show" "show_attachment"]]
        (expect (= (set names) (set (keys pages))))
        (doseq [[name facts]
                {"attach" ["Vis refuses in-memory bytes above the same limit"
                           "A reference is for people only"
                           "Do not write `report_v2.png`"
                           "board with arrows"
                           "People can click the link to open it"
                           "Check for `window.vis` before calling `vis.setAgentNote(text)`"
                           "**aliases: '_AttachmentSource | None'"]
                 "edit" ["For a batch, give a list or tuple"]
                 "get_attachment" ["An ID or descriptor selects one exact version"]
                 "list_attachments" ["list of descriptor dicts" "or `[]`"]
                 "ls" ["fails the batch with a host tool error"
                       "Without a page cap, read this page and all later pages as one tree"
                       "If a page cap stops the tree early, it shows a notice"
                       "The tree page is a printable string"]
                 "read_attachment" ["This is the only attachment tool that gives you the bytes"]
                 "show" ["An explicit end selects the whole range without paging"]
                 "show_attachment" ["for the image now queued for the next request"]}
                fact facts]
          (expect (str/includes? (get-in pages [name :rendered]) fact) (str name ": " fact)))
        (let [records (into {} (map (juxt :name identity)) (corpus/entries))]
          (doseq [name names]
            (expect (= "function" (get-in records [name :kind])) name)
            (expect (= (get-in pages [name :call]) (get-in records [name :call])) name)
            (expect (= (get-in pages [name :params]) (get-in records [name :params])) name)))))
  (it "uses the shared file pages as the extension summary"
      (let [description (:ext/description shim-file/vis-extension)
            pages (guest-docs/python-shim-pages)]
        (expect (str/includes? description (first (str/split (get-in pages ["show" :text]) #"(?<=\.) " 2))))
        (expect (str/includes? description (first (str/split (get-in pages ["edit" :text]) #"(?<=\.) " 2))))))
  (it "reads listing help and searches attachments without live shim facts"
      (let [page (guest-discovery/doc {} "ls" nil true)
            rows (get (guest-discovery/apropos {} "^attach$" true) "value")]
        (expect (str/includes? page "ls(paths='.', depth=1"))
        (expect (str/includes? page "Do not set limit or offset"))
        (expect (str/includes? page "Raw result: One tree page"))
        (expect (= ["attach"] (mapv #(get % "name") rows)))
        (expect (str/includes? (get (first rows) "body") "Store an artifact as a durable attachment")))))

(defdescribe
  apropos-resource-test
  (it "initializes every shim namespace the tree carries"
      ;; A new `shim_*.clj` nobody listed is dead in the distribution, and nothing
      ;; else would say so: absence is not a red test anywhere in the build.
      (let [listed
            (set (map (comp symbol namespace :register) (shim-entries)))

            expected
            (->> (.listFiles (java.io.File. "src/com/blockether/vis/internal/foundation"))
                 (keep (fn [^java.io.File file]
                         (when-let [[_ stem] (re-matches #"(shim_.*)\.clj" (.getName file))]
                           (symbol (str "com.blockether.vis.internal.foundation."
                                        (str/replace stem "_" "-"))))))
                 set)]

        (expect (= 3 (count expected)))
        ;; A namespace of another name can lend a shim too, as the MCP client does.
        (expect (empty? (remove listed expected)))))
  (it "stores one unique flat record for every documented name"
      (let [entries
            (mapcat (comp stored-entries :apropos) (filter :apropos (shim-entries)))

            names
            (map :name entries)]

        (expect (= 4 (count (registered-shims))))
        (expect (= (set (guest-docs/python-shim-names))
                   (set (mapcat (comp shim-names :shims) (remove :apropos (shim-entries))))))
        (expect (not-any? (set (guest-docs/python-shim-names)) names))
        ;; Unique ACROSS packs, not merely within one: `apropos` answers the first
        ;; record to claim a name, so two packs claiming one name would hide a symbol.
        (expect (= (count names) (count (distinct names))))
        (expect (every? #(and (string? (:name %))
                              (not (str/blank? (:name %)))
                              (string? (:kind %))
                              (not (str/blank? (:text %))))
                        entries))))
  (it
    "matches one live harvest, pack by pack"
    (let [live-harvest
          (harvest!)

          entries
          (filter :apropos (shim-entries))

          failures
          (into {} (filter (comp #(contains? % "error") val)) live-harvest)

          missing-docs
          (for [[root entry]
                live-harvest

                :when (str/blank? (str (get entry "doc")))]

            root)

          bare-members
          (for [[root entry]
                live-harvest

                member
                (get entry "names")

                :when (and (not= "data" (get member "kind")) (str/blank? (str (get member "doc"))))]

            (str root "." (get member "name")))

          orphans
          (remove (set (mapcat (comp shim-names :shims) entries)) (keys live-harvest))]

      (expect (empty? failures) (str "shim imports failed: " (pr-str failures)))
      (expect (empty? missing-docs) (str "shim roots without docstrings: " (pr-str missing-docs)))
      (expect (empty? bare-members) (str "shim members without docstrings: " (pr-str bare-members)))
      (expect (empty? orphans) (str "harvested names no pack claims: " (pr-str orphans)))
      (doseq [{:keys [apropos shims]} entries]
        (expect (= (apropos-entries (pack-harvest live-harvest shims)) (stored-entries apropos))
                (str apropos " is stale; run apropos-resource-test/regenerate!"))))))
