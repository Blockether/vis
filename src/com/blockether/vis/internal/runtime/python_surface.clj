(ns com.blockether.vis.internal.runtime.python-surface
  "The bundled Python runtime's provider-facing contract."
  (:require [clojure.string :as str]
            [com.blockether.vis-python-runtime :as python]
            [com.blockether.vis.internal.extension.core :as extension]
            [com.blockether.vis.internal.python.env :as env-python]))

(def descriptor
  {:id "python" :display-name "Python" :language "python"
   :version python/version :guest-protocol 1 :tool-name "py3"
   :persistence "persistent" :available true})

(defn core-section [_interactive?]
  (str
    "`py3`, your only tool, runs Python in a sandbox. Names and variables stay across blocks and turns.\n"
    "\n## Calls\n"
    "- Parallel calls: `a, b = gather(show(p), grep(spec))`.\n"
    "- Read -> `show(path)` or `show(path, 40, 80)`, 1-based and inclusive. Change -> `edit(path, old, new)` or `edit(path, [(old, new), ...])`; it "
    "writes only when each `old` occurs once. New file -> `Path.write_text`.\n"
    "- Find -> `grep({\"query\": [...], \"paths\": [...]})` or `ls(path)`. Next page -> "
    "`page = grep(spec)`, then `page = next(page, None)`. Unknown name -> `apropos(regex)`, then `doc(name)`.\n"
    "- `defs()` lists named helpers.\n"
    "- Paths -> the prebound `Path` values `project_root_path` and each `name` of a `name = path` row in "
    "`session[\"workspace\"][\"filesystem_roots\"]`; join with `/`. A `~` path in `session` is display text.\n"
    "- The user asks, or `hint` shows -> `fold_session`.\n"))

(defn provider-tool
  "The engine-level `py3` tool schema — the ONLY tool the provider
   is given. It states what the tool runs and returns. Working rules live in the
   core prompt, the shell handle in the `sandbox-shims` block and the access
   policy in `session[\"access\"]`."
  []
  {:name "py3"
   :description
   "Run Python in the session sandbox. The block runs as a script. Each Vis capability is a plain Python name."
   :result
   "Only the `print(...)` output; an unprinted value does not come back. An error always shows, as a failed tool result."
   :schema {:type "object"
            :properties {"code" {:type "string" :description "Python source."}}
            :required ["code"]
            :additionalProperties false}})

(defn sandbox-section
  "Name the Python boundary and the globals that the active shims publish, in three
   lines. `doc(name)` gives each contract (`:shim/docs`), and the runtime says its own
   limits at the call site. The process line is `env-python/PROCESS_SURFACE`, the same
   text that `subprocess` raises: `ban` with the shell on, `off` with the shell off."
  [active-extensions]
  (let [shims
        (try (extension/sandbox-shims) (catch Throwable _ nil))

        shim-imports
        (->> shims
             (mapcat :shim/imports)
             distinct
             sort)

        shim-globals
        (->> shims
             (mapcat :shim/globals)
             ;; A `__name__` global is host state: protected, not offered to the model.
             (remove #(str/starts-with? % "__"))
             distinct
             sort)

        shell?
        (boolean (some (fn [ext]
                         (some #(and (= 'bash (:ext.symbol/symbol %))
                                     (extension/symbol-active? % nil))
                               (extension/ext-symbols ext)))
                       (or active-extensions [])))]

    (str "This is Vis Python, not project Python. Imports do not install packages. Use bound tools."
           (when (seq shim-globals)
             (str "\nPrebound globals (do not import): `" (str/join "`, `" shim-globals) "`."))
           (when (seq shim-imports)
             (str " Vis modules to import: `" (str/join "`, `" shim-imports) "`."))
           "\n" (get env-python/PROCESS_SURFACE (if shell? "ban" "off")))))
