(ns com.blockether.vis.internal.runtime.guest-docs
  "Build guest tool pages from the host declarations and language descriptors."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [com.blockether.vis.internal.docs.corpus :as corpus]
            [com.blockether.vis.internal.extension.core :as extension]
            [com.blockether.vis.internal.foundation.mpl-capture :as mpl]
            [com.blockether.vis.internal.runtime.guest-file :as guest-file]))

(set! *warn-on-reflection* true)

(defn- declaration
  [id call description & {:keys [params result]}]
  (merge {:guest/id id
          :guest/internal? false
          :guest/local? false
          :ext.symbol/fn identity
          :ext.symbol/description description
          :ext.symbol/result result
          :ext.symbol/params params}
         (if (vector? call) {:ext.symbol/arglists call} {:ext.symbol/call call})))

(def ^:private attachment-address
  [{:name "target" :required? true :note "Filename, ID or descriptor from this session."}
   {:name "version" :note "A filename selects the latest version by default. Give a version number, or a negative number to count back. An ID or descriptor selects one exact version."}])

(def ^:private file-size-note
  (str "The file limit is " (quot guest-file/max-text-bytes (* 1024 1024)) " MiB."))

(def shim-verbs
  "The shared file, listing and attachment declarations. The RPC table adds the handlers."
  (into {}
        (map (juxt :guest/id identity))
        [(declaration "show" '[[path] [path start] [path start end]]
                      (str "Read UTF-8 lines. Both line numbers count from 1 and are inclusive. " file-size-note)
                      :params [{:name "path" :required? true :note "File to read."}
                               {:name "start" :note "First line. The default is 1."}
                               {:name "end" :note "An explicit end selects the whole range without paging."}
                               {:name "limit" :note "Lines per page when there is no end. The default is 250."}]
                      :result "One page with the path and line range, followed by numbered lines.")
         (declaration "edit" {:pos ["path" "old"] :opt-pos ["new"]}
                      (str "Change an existing UTF-8 file. Give one old and new string or a nonempty batch of pairs. "
                           "Each old string must occur once in the original file. Matches cannot overlap. "
                           "A match error writes nothing. " file-size-note
                           " When the folder does not allow a temporary file, edit writes the file in place after the same checks. "
                           "It cannot detect a change that occurs between the last check and the write.")
                      :params [{:name "path" :required? true :note "File to change."}
                               {:name "old" :required? true :note "Old text or the batch of pairs."}
                               {:name "new" :note "New text, if old is text."}]
                      :result "A bounded preview of the changed lines.")
         (declaration "ls" {:opt-pos ["paths" "options"]}
                      (str "List directories as a compact tree. The host index skips hidden and ignored entries by default."
                           "\n\nThe files and closed directories of one directory share one line, with two spaces between names. "
                           "Directories come first, then files, each in alphabetical order. Each open directory follows on its own line as `name/`, "
                           "and its children have a two-space indent. A closed directory shows `name/ N` with its child count, or `name/` at the depth limit. "
                           "A file shows `name`, or `name 120k` for sizes from 64k. Quotes enclose names with whitespace."
                           "\n\nA page counts entries level by level and completes shallow levels first. `+K more (28 .md, 2 dirs)` ends a directory that continues on the next page. "
                           "The header shows the path and, if capped, the counts and range, for example `path  12d 613f  1-250 of 625`."
                           "\n\nWithout a page cap, read this page and all later pages as one tree. If a page cap stops the tree early, it shows a notice. "
                           "A next offset gives the start of the next page, with one value per directory in a batch."
                           "\n\nStart at a known parent and batch only known directories. One missing, protected or non-directory path fails the batch with a host tool error. "
                           "For a missing path, the error shows the nearest existing directory.")
                      :params [{:name "paths" :note "One path (default: current directory) or a batch in request order. Each section has its own page and a blank line separates sections. A batch entry can set its own path and override shared options."}
                               {:name "depth" :note "Depth of the walk. The default is 1."}
                               {:name "is_hidden" :note "Include hidden entries such as dotfiles."}
                               {:name "hidden" :note "Alias for is_hidden. A non-null value overrides is_hidden."}
                               {:name "is_ignored" :note "Include entries that .gitignore, .ignore and host cache rules exclude, such as build output. A batch entry can set it too."}
                               {:name "pattern" :note "Case-sensitive basename glob (*, ?, [abc], {a,b}), not a regex. It applies at every requested depth and keeps ancestors of matches. A batch entry can override it. A null value disables the filter."}
                               {:name "as_paths" :note "Join each entry to the requested path and return paths in tree order. A relative input gives relative paths; absolute or home-relative inputs give absolute paths. Directory paths end with /. Do not set limit or offset."}
                               {:name "limit" :note "Maximum entries per page. The default is 250. A null value lists all entries."}
                               {:name "offset" :note "Where to start the page. The default is 0."}]
                      :result "One tree page, or paths in a flat collection when as_paths is set.")
         (declaration "attach" {:pos ["source"] :opt-pos ["options"]}
                      (str "Store an artifact as a durable attachment or open a live app. Attachments survive restarts."
                           "\n\nUse the same filename for the next version of the same artifact. Do not write `report_v2.png` for the next version of `report.png`. A different name starts a different artifact. "
                           "Attach one or two artifacts per turn. Combine multiple images in one sheet."
                           "\n\nImages for the model replay to vision models. CSV and TSV appear as transcript tables without their rows in the model's context. "
                           "PDF and HTML are for people only and refuse a model-only audience. "
                           "In the Companion app, an HTML page can tell the model what it shows. Check for `window.vis` before calling `vis.setAgentNote(text)`."
                           "\n\nA file larger than " (quot mpl/max-capture-bytes (* 1024 1024))
                           " MiB stays on disk. Vis stores a reference, not the file bytes. People stream the file from its path. "
                           "A reference is for people only. It refuses a model-only audience. The attachment byte and image readers give an error with the path. Open the path instead. "
                           "Vis refuses in-memory bytes above the same limit. Write them to a file first."
                           "\n\nThe readers accept the descriptor in the same block. In a reply, use `[label](attachment://<id>)` to link an artifact. People can click the link to open it. "
                           "Links that use `sandbox:` or `/mnt/data` do not open the artifact."
                           "\n\nAn app stays in the session. Use UI components such as a diff and a thread for review, a scene for 3D shapes with positions and colors, or a canvas for a board with arrows that you can pan and zoom. "
                           "People can send comments and save drafts in the TUI and the Companion app. A Send starts a new turn that names the app and includes its receipt. "
                           "You can read and answer Send receipts, or change their status. "
                           "Pass the app row from the attachment list to get its handle again. "
                           "An app note tells the model the current state; an empty note removes it. "
                           "The newest note of each open app and HTML page reaches the model with each user message.")
                      :params [{:name "source" :required? true :note "Confined file path, bytes, app declaration or app row."}
                               {:name "filename" :note "Name the bytes or override the inferred filename."}
                               {:name "kind" :note "Override the inferred artifact kind."}
                               {:name "media_type" :note "Override the media type inferred from the payload."}
                               {:name "label" :note "One-line caption."}
                               {:name "audience" :note "both (default), user (people only) or model (context only)."}]
                      :result "A descriptor with id, filename, version, media_type, kind, size and audience. A reference also has storage set to reference, and path. An app gives a live handle.")
         (declaration "attachments" {:opt-pos ["filename"]}
                      "List artifacts in this session, including attachments from this block."
                      :params [{:name "filename" :note "Select the versions of one artifact, oldest first."}]
                      :result "Descriptors with id, filename, version, media_type, kind, size, audience, turn_id, is_pending and other fields. Empty if no artifact matches.")
         (declaration "attachment" {:pos ["target"] :opt-pos ["version"]}
                      "Get the descriptor of one artifact. All attachment readers use the same address rules."
                      :params attachment-address
                      :result "One descriptor without bytes. A missing target gives a catchable host error.")
         (declaration "read-attachment" {:pos ["target"] :opt-pos ["version"]}
                      "Read the raw bytes of an attachment. This is the only attachment tool that gives you the bytes."
                      :params attachment-address
                      :result "Bytes only. A reference gives an error with the file path.")
         (declaration "show-attachment" {:pos ["target"] :opt-pos ["version"]}
                      (str "Show a stored image to the model for only the next request. The image stays in storage and Vis does not store it again. "
                           "The request has an image budget. Use this tool to show an image that no longer fits in context. "
                           "If this block already attached the image for the model, this tool does nothing. Attach a local file before you show it.")
                      :params attachment-address
                      :result "A descriptor with id, filename, media_type and size for the image now queued for the next request. A reference gives an error with the file path.")]))

(defn shim-summary
  "The first sentence of the shared shim page."
  [id]
  (first (str/split (extension/symbol-doc-text (shim-verbs id)) #"(?<=\.) " 2)))

(defn- language-descriptor
  [language]
  (let [resource (when language (io/resource (str "vis-guest/" (name language) ".edn")))]
    (when-not resource (throw (ex-info (str "No guest descriptor for " (pr-str language) ".") {})))
    (edn/read-string (slurp resource))))

(def descriptor (memoize language-descriptor))

(defn qualified-name [{:keys [separator]} namespace member]
  (if (some? namespace) (str namespace separator member) member))

(defn id-parts
  [{:keys [id-separator]} ^String id]
  (let [at (.lastIndexOf id ^String id-separator)]
    (if (neg? at) [nil id] [(subs id 0 at) (subs id (+ at (count id-separator)))])))

(defn builtin-name
  [{:keys [default-namespace builtin-namespaces names member-replacements] :as naming} id]
  (or (get names id)
      (let [[namespace member] (id-parts naming id)]
        (qualified-name naming
                        (get builtin-namespaces namespace (or namespace default-namespace))
                        (reduce-kv str/replace member (or member-replacements {}))))))

(defn generic-call
  [{:keys [generic-call]} name signature]
  (when signature
    (str/replace generic-call #"\{(name|signature)\}"
                 (fn [[_ key]] (case key "name" name "signature" signature)))))

(defn tool-page
  "Build a page. An inspected signature, when present, takes the place of a call example."
  ([descriptor id entry name] (tool-page descriptor id entry name nil))
  ([{:keys [examples overlays signatures] :as descriptor} id entry name signature]
   (let [{:keys [notes extra-params param-names result-tail] :as overlay} (get overlays id)
         params (mapv #(update % :name (fn [key] (get param-names key key))) (:ext.symbol/params entry))]
     (merge {:text (not-empty (str/join "\n\n" (remove str/blank? [(extension/symbol-doc-text entry) notes])))
             :call (or (generic-call descriptor name (or signature (get signatures id)))
                       (get examples id)
                       (generic-call descriptor name (extension/symbol-signature entry)))
             :params (extension/symbol-keys-line (assoc entry :ext.symbol/params (into params extra-params)))
             :result (extension/symbol-result-line entry)}
            (dissoc overlay :notes :extra-params :param-names :result-tail)
            (when result-tail {:result (str (:result overlay) " " result-tail)})))))

(defn binding-row
  [id name local metadata page extra]
  (merge {"id" id "name" name "local" local "contract" metadata
          "doc" (when (some identity ((juxt :text :call :params :result) page))
                  (corpus/entry-text (assoc page :name name) "callable"))
          "body" (corpus/body-text (:text page))}
         extra))

(defn python-shim-names
  "The Python names for the documented shims."
  []
  (mapv (partial builtin-name (:naming (descriptor :python))) (keys shim-verbs)))

(defn python-shim-pages
  "Build Python pages. With live signatures, include only installed shims."
  ([] (python-shim-pages nil))
  ([signatures]
   (let [{:keys [naming] :as d} (descriptor :python)]
     (into {}
           (for [[id entry] shim-verbs
                 :let [name (builtin-name naming id)]
                 :when (or (nil? signatures) (contains? signatures name))]
             (let [page (tool-page d id entry name (get signatures name))]
               [name (assoc page :rendered (corpus/entry-text (assoc page :name name) "callable"))]))))))

(def ^:private python-shim-records
  (delay
    (mapv (fn [[name {:keys [text call params result]}]]
            ;; Corpus records have no result column. Keep the result in the text.
            {:name name :kind "function" :call call :params params
             :text (str text (when result (str "\n\n" result)))})
          (python-shim-pages))))

(corpus/register-source! :python-shim-pages #(deref python-shim-records))
