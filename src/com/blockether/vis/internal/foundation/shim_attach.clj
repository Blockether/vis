(ns com.blockether.vis.internal.foundation.shim-attach
  "Built-in sandbox SHIM: `attach` — the ONE way a block hands an artifact it
   produced to the engine. A tool running in `py3`
   writes any artifact (a PNG it rendered, a CSV/JSON/PDF/wav it built, whatever)
   and hands it to `attach(path)` (or `attach(data, filename)` for bytes it
   never wrote out), getting back the stored artifact's DESCRIPTOR; the
   engine then OWNS the bytes as a durable `session_iteration_attachment` row —
   surviving a web/TUI restart and (for image media-types) replayable to a
   vision model cross-turn.

   The sandbox sends a path or bytes in one request. The gateway checks file
   access, decides whether to keep a reference and detects the media type.
   The bridge appends the attachment map to the
   per-block `*attachment-sink*` (`mpl-capture/record-attachment!`). `run-python-block`
   drains that sink into the block outcome's `:attachments`; the loop stamps each with
   the producing block's tool-call-id and hands them to `db-store-iteration!`'s
   `:attachments`. The artifact's `:id` and `:version` are minted at the sink, so
   the block that produced it can address it immediately.

   Registered unconditionally as a foundation shim, alongside `ls`: its
   `:ext/sandbox-shims` entry autoloads `attach` into every sandbox."
  (:require [com.blockether.imaging :as imaging]
            [com.blockether.vis.contract.wire :as wire]
            [com.blockether.vis.internal.attachment.core :as attachments]
            [com.blockether.vis.internal.attachment.storage :as storage]
            [com.blockether.vis.internal.foundation.mpl-capture :as mpl-capture]
            [com.blockether.vis.internal.extension.core :as extension]
            [com.blockether.vis.internal.persistance.core :as db]
            [com.blockether.vis.internal.python.host :as python-host]
            [com.blockether.vis.internal.runtime.guest-access :as access]
            [com.blockether.vis.internal.runtime.guest-render :as guest-render]
            [com.blockether.vis.internal.view.core :as view]
            [charred.api :as json]
            [clojure.string :as str]
            [ring.util.mime-type :as mime])
  (:import (java.io File)
           (java.nio.channels Channels SeekableByteChannel)
           (java.nio.charset StandardCharsets)
           (java.nio.file Path)
           (java.util Base64)))

(defn- display-info
  "Write an attachment's decoded bytes to a HOST temp file and describe what a
   surface needs in order to SHOW it: `[abs-path width height]`.

   For an image the pixel dimensions are probed and the attach shim prints a
   `vis-image` display fence so a graphical TUI/web paints the picture inline.
   For a PDF or an HTML page ([[attachments/viewer-document-media-type?]]) there
   are no pixels to probe: the dimensions are 0 and the shim prints a `vis-doc`
   fence instead, which the TUI
   hands to the system viewer and the companion renders inside a sandboxed
   frame. Either way the bytes are written HOST-side, so display works even
   when the sandbox's own Python filesystem is denied.

   Returns nil for any other media-type — a CSV/TSV table prints its own
   `vis-table` fence from the shim and mints no display file — and for bytes that
   cannot be decoded as an image (an SVG, or a format `com.blockether/imaging`
   cannot probe). The caller then records the attachment with no inline fence and
   the renderer
   keeps its text placeholder. Never throws: a temp-file/decoding hiccup must
   not break `attach`."
  [^String media-type ^String b64]
  (try (let [mt (str/lower-case (str/trim (str media-type)))]
         (cond (attachments/viewer-document-media-type? mt)
               (let [bytes (.decode (java.util.Base64/getDecoder) b64)
                     ext (if (str/includes? mt "pdf") "pdf" "html")
                     f (mpl-capture/display-cache-file "doc-" ext bytes)]

                 [(.getAbsolutePath f) 0 0])
               (str/starts-with? mt "image/")
               (let [bytes (.decode (java.util.Base64/getDecoder) b64)
                     info
                     ;; imaging probes SVG too, but the inline fence is for RASTER bytes a
                     ;; viewer can paint as-is — an SVG stays a text placeholder.
                     (let [i (imaging/probe bytes)]
                       (when-not (= "svg"
                                    (some-> (:format i)
                                            name))
                         i))]

                 (when info
                   (let [w (:width info)
                         h (:height info)
                         ext (or (some-> mt
                                         (str/split #"/")
                                         second
                                         (str/replace #"[^a-z0-9]" ""))
                                 "img")
                         f (mpl-capture/display-cache-file "att-" ext bytes)]

                     [(.getAbsolutePath f) w h])))))
       (catch Throwable _ nil)))

(defn attachment-descriptor
  "One `session_attachment` row as the compact DESCRIPTOR `list_attachments()` and
   `get_attachment(id)` hand the model: identity, provenance and shape, and never
   any bytes.

   PROVENANCE STARTS AT THE TURN. Every row carries `session_turn_soul_id`, so
   every descriptor carries `:turn-id` — a user image and a tool artifact are
   placed the same way and a rail can be grouped by turn without a second
   lookup. `:iteration-id` / `:tool-call-id` are the FINER grain only a tool
   artifact has, so a user image omits both instead of carrying nils that say
   nothing.

   `:is-pending` is false here by construction: a stored row is stored. The
   sandbox reader answers the same key `true` for an artifact the RUNNING block
   just attached, which is not in the database yet."
  [a]
  (cond-> {:id (:id a)
           :source (:source a)
           :filename (:filename a)
           ;; VERSION: same filename in this session = one artifact
           ;; iterated. The rail is a set of version CHAINS, not loose files.
           :version (:version a)
           :media-type (:media-type a)
           :kind (:kind a)
           :size (:size a)
           :position (:position a)
           :turn-id (:turn-soul-id a)
           :is-pending false
           :audience (attachments/attachment-audience a)}
    (= :tool (:source a))
    (assoc :iteration-id
      (:iteration-id a) :tool-call-id
      (:tool-call-id a))

    (:view-id a)
    (assoc :view-id (:view-id a))

    ;; A file larger than the attachment limit stays on disk: the model reads its
    ;; path here and opens the file itself (#450).
    (storage/reference-path (:storage-uri a))
    (assoc :storage
      "reference" :path
      (storage/reference-path (:storage-uri a)))))

(defn session-reader
  "Build the attachment callbacks for one session. Check that the session owns each id before reading its bytes."
  [{:keys [db-info session-id]}]
  (when (and db-info session-id)
    (let [rows
          #(db/db-list-session-attachments-meta db-info session-id)

          read!
          (fn [id]
            (when (some #(= (str id) (str (:id %))) (rows))
              (storage/hydrate (db/db-read-attachment db-info id))))]

      {:list #(try (mapv attachment-descriptor (rows)) (catch Throwable _ []))
       :read read!
       :reinspect (fn [id]
                    (when-let [a (read! id)]
                      (when (and (str/starts-with? (str (:media-type a)) "image/")
                                 (not (str/blank? (:base64 a))))
                        (mpl-capture/queue-reinspection! a)
                        a)))})))

(defn- pending-descriptor
  "The [[attachment-descriptor]] shape for ONE artifact the RUNNING block has
   attached but the loop has not persisted yet. Same keys, same meaning, with
   `:is-pending true` — the row is real, addressable and already carries the id
   its database row will be inserted under; it simply is not in the database
   until this iteration is stored."
  [position att]
  (cond-> {:id (:id att)
           :source "tool"
           :filename (:filename att)
           :version (:version att)
           :media-type (:media-type att)
           :kind (:kind att)
           :size (:size att)
           :position position
           :is-pending true
           :audience (attachments/attachment-audience att)}
    (:view-id att)
    (assoc :view-id (:view-id att))

    (storage/reference-path (:storage-uri att))
    (assoc :storage
      "reference" :path
      (storage/reference-path (:storage-uri att)))))

(defn- pending-descriptors
  "Descriptors for everything the RUNNING block has attached so far, in call
   order — what `list_attachments()` must show ON TOP of the stored rows, so a
   producer never has to wait for the next iteration to see its own artifact."
  []
  (into [] (map-indexed pending-descriptor) (mpl-capture/pending-attachments)))

(defonce ^:private outside-sources
  ;; `{source-name source}`: attachments that another system owns.
  (atom (sorted-map)))

(defn register-outside-source!
  "Register `source` under `source-name`, the `:source` of its descriptors: the
   attachments that another system owns and that a session can read, such as the
   resources of its MCP servers. Nothing stores them in the session. `source` has:

   `:list`, a function of no arguments that gives the descriptors that the running
   session can read. Each has `:id`, `:source`, `:filename` and `:version` 1, and
   `:uri` when the attachment has an address. The doors add the other keys of a
   session descriptor; see [[outside-row]].

   `:locate`, a function of one target that gives the descriptor of an attachment
   that `:list` does not give, or nil.

   `:read`, a function of one descriptor that gives the attachment with its
   `:base64`, `:media-type` and `:size`.

   Registering a name again replaces its source."
  [source-name source]
  (swap! outside-sources assoc (str source-name) source)
  source-name)

(defn- outside-row
  "`row` of an outside source with each key of a session descriptor, so a block
   reads every row of `list_attachments` the same way. An unknown `:size` is nil.
   Nothing shows the row to the person, so its audience is `model`. `position` is
   its place among the outside rows, or nil for a row that no list has."
  [position row]
  (merge {:media-type nil
          :kind (if (str/starts-with? (str (:media-type row)) "image/") "image" "file")
          :size nil
          :audience "model"}
         row
         {:position position}))

(defn- outside-descriptors
  "The descriptors of every outside source."
  []
  (into []
        (comp (mapcat (fn [[_ source]]
                        ((:list source))))
              (map-indexed outside-row))
        @outside-sources))

(defn- locate-outside
  "The outside descriptor that `wanted` names by id, address or filename, or nil.
   A name of two attachments is an error that gives their ids."
  [caller wanted]
  (let [rows
        (outside-descriptors)

        named
        (filterv #(or (= wanted (:uri %)) (= wanted (:filename %))) rows)]

    (or (some #(when (= wanted (str (:id %))) %) rows)
        (when (< 1 (count named))
          (throw (ex-info (str caller
                               ": "
                               (wire/json-str wanted)
                               " names "
                               (count named)
                               " attachments. Use one id: "
                               (str/join ", " (map :id named))
                               ".")
                          {:type ::attachment-ambiguous :target wanted})))
        (first named)
        (some (fn [[_ source]]
                (when-let [locate (:locate source)]
                  (some->> (locate wanted)
                           (outside-row nil))))
              @outside-sources))))

(defn- read-outside
  "The attachment of the outside descriptor `row` with its bytes, or nil for a
   descriptor of the session."
  [row]
  (when-let [source (get @outside-sources (str (:source row)))]
    ((:read source) row)))

(defn- attachment-descriptors
  "Stored and pending descriptors, in attachment order."
  []
  (let [reader mpl-capture/*attachment-reader*]
    (when-not (or reader mpl-capture/*attachment-sink*)
      (throw (ex-info "list_attachments: call inside py3." {})))
    (into (vec (when reader (or ((:list reader)) []))) (pending-descriptors))))

(defn- exact-attachment
  "Return `row` if the supplied version agrees with this exact attachment."
  [caller row version]
  (let [actual (or (:version row) 1)]
    (when (and (some? version) (not= version actual))
      (throw (ex-info (str caller
                           ": attachment "
                           (wire/json-str (:id row))
                           " is version "
                           actual
                           ", not "
                           version
                           ". Use the filename to select another version.")
                      {:type ::attachment-not-found :target (:id row) :version version})))
    row))

(declare attachment-version)

(defn- locate-attachment
  "Resolve an id, filename or relative version against this session's descriptors."
  [caller target version]
  (let [rows
        (attachment-descriptors)

        wanted
        (str (if (map? target) (or (get target "id") (get target "filename")) target))

        version
        (some-> (attachment-version caller version)
                long)

        by-id
        (some #(when (= wanted (str (:id %))) %) rows)

        versions
        (sort-by #(long (or (:version %) 1)) (filter #(= wanted (:filename %)) rows))

        n
        (count versions)]

    (or (when by-id (exact-attachment caller by-id version))
        (when (pos? n)
          (cond (nil? version) (last versions)
                (<= (- n) version -1) (nth (vec versions) (+ n (long version)))
                :else (some #(when (= version (or (:version %) 1)) %) versions)))
        ;; An attachment of the session wins over an outside one of the same name.
        (when (zero? n)
          (when-let [row (locate-outside caller wanted)]
            (exact-attachment caller row version)))
        (throw (ex-info (if (zero? n)
                          (str caller
                               ": unknown id or filename "
                               (wire/json-str wanted)
                               (if (= caller "show_attachment")
                                 "; local image: show_attachment(attach(path))."
                                 "; use list_attachments()."))
                          (str caller
                               ": "
                               (wire/json-str wanted)
                               " has no version "
                               version
                               " (versions: "
                               (str/join ", " (map #(or (:version %) 1) versions))
                               ")."))
                        {:type ::attachment-not-found :target wanted :version version})))))

(defn- pending-by-id
  "The raw sink entry (BYTES included) this block recorded under `id`, or nil."
  [id]
  (first (filter #(= (str id) (str (:id %))) (mpl-capture/pending-attachments))))

(defn- reinspect-pending
  "`show_attachment` for an artifact the RUNNING block just attached. Its bytes
   are already in this iteration's sink, so nothing is re-stored and nothing is
   re-read: when the artifact's audience does not reach the model on its own
   (`audience=\"user\"`) it is queued for exactly the next request; otherwise it
   is on the wire already and this is a no-op. A non-image is refused exactly as
   the stored path refuses one."
  [att]
  (if-not (and (str/starts-with? (str (:media-type att)) "image/")
               (not (str/blank? (str (:base64 att)))))
    (throw (ex-info (str "show_attachment: " (wire/json-str (:filename att)) " is not an image.") {}))
    (do (when (= "user" (attachments/attachment-audience att))
          (mpl-capture/queue-reinspection! att))
        [(str (:id att)) (str (:filename att)) (str (:media-type att)) (long (or (:size att) 0))])))

(defn- limit-label
  "The attachment limit as people read it, for example `32 MiB`."
  []
  (let [limit
        (long mpl-capture/*attachment-limit-bytes*)

        mib
        (* 1024 1024)]

    (if (zero? (rem limit mib)) (str (quot limit mib) " MiB") (str limit " bytes"))))

(defn- refuse-reference!
  "Throw a clear error when `row` keeps a reference to a file instead of its bytes.
   The bytes stay on disk, so `caller` cannot read them; the model opens the path."
  [caller row]
  (when (= "reference" (:storage row))
    (throw (ex-info (str caller
                         ": " (wire/json-str (str (:filename row)))
                         " is a reference to " (:path row)
                         " (" (long (or (:size row) 0))
                         " bytes). The file is larger than the attachment limit, so Vis kept"
                         " no copy of its bytes. Open the path itself.")
                    {:type ::attachment-reference :path (:path row)}))))

(defn- blank->nil [v] (when-not (str/blank? (str (or v ""))) (str v)))

(defn- decide-attachment
  "The media type and the kind of an attachment, for each attach door. An explicit
   `media-type` or `kind` wins. Else `detect`, a function without arguments, asks
   [[attachments/attached-media-type]] or [[attachments/attached-file-media-type]],
   and the media type gives the kind. Refuses a viewer document for `audience`
   `model`."
  [kind media-type audience detect]
  (let [media-type (or (blank->nil media-type) (detect))]
    (when (and (= "model" (str/lower-case (str audience)))
               (attachments/viewer-document-media-type? media-type))
      (throw (ex-info (str "attach: documents require audience='user'; "
                           "read_attachment(target) returns their bytes.")
                      {})))
    {:media-type media-type
     :kind (or (blank->nil kind)
               (cond (str/starts-with? media-type "image/") "image"
                     (attachments/viewer-document-media-type? media-type) "doc"
                     :else "file"))}))

(defn- record-reference!
  [^File file size detect
   {kind "kind" media-type "media_type" filename "filename" audience "audience" label "label"}]
  (when (= "model" (str/lower-case (str audience)))
    (throw (ex-info (str "attach: a file larger than "
                         (limit-label)
                         " is kept as a reference for people, so audience='model' cannot see it.")
                    {})))
  (when-not mpl-capture/*attachment-sink* (throw (ex-info "attach: call inside py3." {})))
  (let [absolute
        (.getPath file)

        {:keys [kind media-type]}
        (decide-attachment kind media-type audience detect)

        recorded
        (mpl-capture/record-attachment! (cond-> {:kind kind
                                                 :media-type media-type
                                                 :storage-uri (storage/reference-uri absolute)
                                                 :size size
                                                 :audience "user"}
                                          (not (str/blank? (str filename)))
                                          (assoc :filename (str filename))

                                          (not (str/blank? (str label)))
                                          (assoc :label (str/trim (str label)))))]

    (dissoc (pending-descriptor 0 recorded) :position)))

(defn- file-head
  ^bytes [^java.io.InputStream source]
  ;; Two maximum-length ADTS frames and the next header.
  (.readNBytes source (+ 8191 8191 6)))

(defn- record-reference-call
  "Retain the extension reference door while an existing extension can call it."
  [{:strs [path media_type_hint filename] :as opts}]
  (access/with-regular-file extension/*current-environment*
                            path
                            "file-read"
                            (fn [{:keys [^SeekableByteChannel channel ^Path target verify!]}]
                              (let [file
                                    (.toFile target)

                                    head
                                    (file-head (Channels/newInputStream channel))

                                    size
                                    (.size channel)]

                                (verify!)
                                (record-reference! file
                                                   size
                                                   #(attachments/attached-media-type
                                                      head
                                                      media_type_hint
                                                      (or (blank->nil filename) (.getName file)))
                                                   opts)))))

(defn- record-attachment-call
  "Body of `__vis_record_attachment__`: validate the already-decided attachment
   fields, append the map to the active per-block artifact sink, and hand the
   shim back the stored artifact's descriptor.

   The image probe runs ONCE: its `[path w h]` rides that descriptor under
   `:display`, for the inline `vis-image` fence. Everything else is the identity
   `record-attachment!` minted — `:id` and `:version` — so `attach` returns a
   HANDLE to what it just stored and every read verb can address it inside the
   same block."
  [kind media-type b64 filename size audience label]
  (cond (str/blank? (str b64)) (throw (ex-info "attach: empty payload." {}))
        (str/blank? (str media-type)) (throw (ex-info "attach: missing media type" {}))
        (> (long (or size 0)) (long mpl-capture/*attachment-limit-bytes*))
        (throw (ex-info (str "attach: payload " (long (or size 0))
                             " bytes exceeds the " (limit-label)
                             " attachment limit. Write the bytes to a file and attach its path:"
                             " a larger file stays on disk as a reference.")
                        {}))
        (nil? mpl-capture/*attachment-sink*) (throw (ex-info "attach: call inside py3." {}))
        :else (let [info
                    (display-info (str media-type) (str b64))

                    recorded
                    (mpl-capture/record-attachment!
                      (cond-> {:kind (or (not-empty (str kind)) "file")
                               :media-type (str media-type)
                               :base64 (str b64)
                               :size (long (or size 0))
                               ;; One funnel: a PDF/HTML document is clamped to "user" by
                               ;; `attachment-audience` itself, so no caller can put a
                               ;; document on the wire as an image block.
                               :audience (attachments/attachment-audience
                                           {:media-type (str media-type) :audience audience})}
                        (not (str/blank? (str filename)))
                        (assoc :filename (str filename))

                        (not (str/blank? (str label)))
                        (assoc :label (str/trim (str label)))))]

                (cond-> (dissoc (pending-descriptor 0 recorded) :position)
                  (some? info)
                  (assoc :display (vec info))

                  (attachments/viewer-document-media-type? (str media-type))
                  (assoc :is-document true)))))

(defn- attach-call
  "Body of `attach` for each door: `py3` and `vis.attachments.create` of a Python
   extension send the same options map. It holds `base64` and the optional
   `filename`, `media_type`, `media_type_hint`, `kind`, `audience` and `label`.
   `kind` and `media_type` are the explicit choices of the caller, and the hint is
   the type that the filename suggests. [[decide-attachment]] fills the open
   fields, then [[record-attachment-call]] stores the artifact."
  [{b64 "base64"
    filename "filename"
    media-type "media_type"
    hint "media_type_hint"
    kind "kind"
    audience "audience"
    label "label"} reply]
  (let [b64
        (str (or b64 ""))

        data
        (try (.decode (java.util.Base64/getDecoder) b64)
             (catch IllegalArgumentException _
               (throw (ex-info "attach: the payload is not base64." {}))))

        audience
        (or (blank->nil audience) "both")

        {:keys [kind media-type]}
        (decide-attachment kind
                           media-type
                           audience
                           #(attachments/attached-media-type data hint filename))]

    (reply
      (record-attachment-call kind media-type b64 filename (alength ^bytes data) audience label)
      data)))

(defn record-view-media!
  "Store checked media bytes or a checked URL. A URL stays a link, not a download."
  [{:strs [data media_type url]}]
  (let [source (if url
                 {"base64" (.encodeToString (Base64/getEncoder)
                                          (.getBytes (str url "\r\n") StandardCharsets/UTF_8))
                  "media_type" "text/uri-list"}
                 {"base64" data "media_type" media_type})]
    (attach-call (assoc source "audience" "user") (fn [row _] (:id row)))))

(defn- guest-row
  [row]
  (into {}
        (map (fn [[k v]]
               [(str/replace (name k) "-" "_") v]))
        row))

(defn attach-print-reply
  "Record one payload or file reference. Return its descriptor and transcript text."
  [opts]
  (if (contains? opts "path")
    (guest-render/attachment-reference-reply (guest-row (record-reference-call opts)) opts)
    (attach-call opts
                 (fn [row data]
                   (guest-render/attachment-reply (guest-row row) data opts)))))

(def ^:private attach-keywords ["source" "filename" "kind" "media_type" "label" "audience"])

(def ^:private attach-aliases
  {"name" "filename" "file_name" "filename" "fname" "filename"
   "path" "source" "file" "source" "src" "source"
   "title" "label" "caption" "label" "description" "label" "alt" "label"
   "mime" "media_type" "mime_type" "media_type" "content_type" "media_type"
   "type" "kind"})

(defn- audience-value
  [raw]
  (let [audience (if (nil? raw) "both" (some-> (when (string? raw) raw) str/trim str/lower-case))]
    (when-not (#{"both" "user" "model"} audience)
      (throw (ex-info (str "attach: audience must be 'both', 'user' or 'model', got " (wire/json-str raw))
                      {:file/error-type "ValueError" :attachment/argument "audience"})))
    audience))

(defn validate-attach-options
  "Check caller options before reading the source. Fold aliases at the gateway."
  [opts source-given?]
  (when-not (or (nil? opts) (map? opts))
    (access/fail! "TypeError" "attach: options must be a map."))
  (let [opts (update-keys (or opts {}) #(if (string? %) (str/replace % "-" "_") %))
        canonical (select-keys opts attach-keywords)
        _ (when (and source-given? (some? (get canonical "source")))
            (access/fail! "TypeError" "attach: source named twice - pass one."))
        resolved (reduce (fn [given [spelled value]]
                           (if-let [k (get attach-aliases spelled)]
                             (do (when (or (some? (get given k)) (and (= k "source") source-given?))
                                   (access/fail! "TypeError"
                                                 (str "attach: " k " named twice, as '" spelled "' and as '" k
                                                      "' - pass one.")))
                                 (assoc given k value))
                             (access/fail! "TypeError"
                                           (str "attach: no keyword '" spelled "'. Keywords: "
                                                (str/join ", " attach-keywords) "."))))
                         canonical
                         (sort-by (comp str key) (apply dissoc opts attach-keywords)))]
    (doseq [k ["filename" "kind" "media_type" "label"]
            :let [v (get resolved k)]
            :when (and (some? v) (not (string? v)))]
      (access/fail! "TypeError" (str "attach: " k " must be a string.")))
    (cond-> resolved
      (contains? resolved "audience") (update "audience" audience-value))))

(defn- source-options
  [opts filename]
  (let [filename
        (or (blank->nil (get opts "filename")) (blank->nil filename) "artifact")

        audience
        (get opts "audience" "both")

        label
        (not-empty (str/trim (str/replace (str (get opts "label")) #"(?U)\s+" " ")))]

    (assoc opts
      "filename" filename
      "audience" audience
      "label" label
      "media_type_hint" (mime/ext-mime-type filename
                                            {"tsv" "text/tab-separated-values"
                                             "md" "text/markdown"
                                             "epub" "application/epub+zip"}))))

(defn- path-reply
  [{:keys [^SeekableByteChannel channel ^Path target verify!]} opts]
  (let [^File file
        (.toFile target)

        limit
        (long mpl-capture/*attachment-limit-bytes*)

        size
        (.size channel)

        opts
        (source-options opts (.getName file))

        source
        (Channels/newInputStream channel)

        reference
        (fn [size ^bytes head]
          (verify!)
          (guest-render/attachment-reference-reply (guest-row (record-reference!
                                                                file
                                                                size
                                                                #(attachments/attached-media-type
                                                                   head
                                                                   (get opts "media_type_hint")
                                                                   (get opts "filename"))
                                                                opts))
                                                   opts))]

    (if (> size limit)
      (reference size (file-head source))
      (let [data (.readNBytes source (int (inc limit)))]
        (if (> (alength data) limit)
          (do (.position channel 0) (reference (.size channel) (file-head source)))
          (do (verify!)
              (attach-print-reply (assoc (dissoc opts "path")
                                    "base64" (.encodeToString (Base64/getEncoder) data)))))))))

(defn attach-source
  "Record one checked file path or a byte payload; return its descriptor and display text."
  [source opts]
  (let [{:strs [path data base64 filename]} (if (bytes? source) {"data" source} source)]
    (cond (string? path)
          (do (when (str/blank? path) (access/fail! "ValueError" "attach: missing path."))
              (try (access/with-regular-file extension/*current-environment*
                                             path
                                             "file-read"
                                             #(path-reply % (merge {"filename" filename} opts)))
                   (catch clojure.lang.ExceptionInfo e
                     (case (:file/error-type (ex-data e))
                       "IsADirectoryError"
                       (access/fail! "IsADirectoryError"
                                     (str "attach: " path " is a directory - attach one file"))

                       "FileNotFoundError"
                       (access/fail! "FileNotFoundError" (str "attach: no such file: " path))

                       (throw e)))))
          (or (bytes? data) (string? base64))
          (attach-print-reply (-> (source-options opts filename)
                                  (dissoc "path")
                                  (assoc "base64" (if (bytes? data)
                                                    (.encodeToString (Base64/getEncoder)
                                                                     ^bytes data)
                                                    base64))))
          :else (throw (ex-info "attach: give a file path or bytes."
                                {:file/error-type "TypeError"})))))

(defn- attach-page
  [request]
  (let [source (select-keys request ["path" "data" "base64"])
        {:strs [app hooks]} request
        nested? (contains? request "options")
        raw (get request "options")
        flat (dissoc request "path" "data" "base64" "options" "app" "hooks")
        _ (when (and (some? raw) (not (map? raw)))
            (access/fail! "TypeError" "attach: options must be a map."))
        opts (validate-attach-options (if nested? (merge (dissoc flat "filename") raw) flat)
                                      (boolean (or app (some some? (vals source)))))
        alias (get opts "source")]
    (when-let [hook (first hooks)]
      (when-not (#{"on_event" "on_reload"} hook)
        (access/fail! "TypeError" "attach: unknown callback."))
      (access/fail! "TypeError" (str "attach: " hook (if app
                                                     " is only for an extension: the app door of py3 takes no callback."
                                                     " is only for an app"))))
    (if app
      (do (when (or (some #(some? (get opts %)) ["filename" "kind" "media_type" "label"])
                    (not= "both" (get opts "audience" "both")))
            (access/fail! "TypeError" "attach: an app takes no filename, kind, media_type, label or audience."))
          (when-not (#{"open" "state"} (get app "op"))
            (access/fail! "TypeError" "attach: give an app or its attachment row."))
          (when (and (= "state" (get app "op")) (str/blank? (get app "view_id")))
            (access/fail! "ValueError" "this app attachment row has no view_id"))
          {"__vis_print__" nil "value" (json/read-json (view/app-json! (wire/json-str app)))})
      (let [source (cond (map? alias) (select-keys alias ["base64" "filename"])
                         (some? alias) {"path" alias}
                         nested? (assoc source "filename" (get request "filename"))
                         :else source)]
        (when-not (some some? (vals (dissoc source "filename")))
          (access/fail! "TypeError" (str "attach: source is required - a confined path, bytes, an image "
                                        "or a figure object (path=/file= reach it too).")))
        (attach-source source (dissoc opts "source"))))))

(defn- attachment-version
  [caller version]
  (try (cond (nil? version) nil
             (true? version) 1
             (false? version) 0
             (integer? version) version
             (and (number? version) (= (bigdec version) (bigdec (bigint version)))) (bigint version)
             (string? version) (let [digits (str/trim version)]
                                 (when-not (re-matches #"(?U)[+-]?\d(?:_?\d)*+" digits)
                                   (throw (NumberFormatException.)))
                                 (bigint (str/replace digits "_" "")))
             :else (throw (IllegalArgumentException.)))
       (catch IllegalArgumentException _
         (throw (ex-info (str caller ": version must be an integer, got " (wire/json-str version))
                         {:file/error-type (if (or (number? version) (string? version))
                                             "ValueError"
                                             "TypeError")})))))

(defn- list-attachments
  [filename]
  (let [rows (into (attachment-descriptors) (outside-descriptors))]
    (if (nil? filename)
      rows
      (->> rows
           (filter #(= filename (:filename %)))
           (sort-by #(or (:version %) 1))
           vec))))

(defn- attachment-tool
  "Wrap an attachment operation with the standard error hook."
  [symbol tag f]
  (let [entry {:ext.symbol/symbol symbol
               :ext.symbol/tag tag
               :ext.symbol/on-error-fn extension/tool-failure-on-error
               :ext.symbol/fn (fn [& args]
                                (extension/success {:result (apply f args)}))}]
    (with-meta
      (fn [& args]
        ;; Attachment presentation already records descriptors. Do not duplicate raw
        ;; upload/download bytes in tool Activity when applying the error hook.
        (binding [extension/*tool-event-sink* nil]
          (extension/invoke-symbol-wrapper {:ext/name "foundation-shim-attach"}
                                           entry
                                           args
                                           extension/*current-environment*)))
      {:ext.symbol/tag tag})))

(def list-attachment-rows
  "Return the descriptors for FILENAME, or all descriptors if it is nil."
  (attachment-tool 'list_attachments :observation list-attachments))

(defn- attachment-read-tool
  "Allow a guest to request typed argument errors without changing other clients' replies."
  [symbol f]
  (attachment-tool symbol
                   :observation
                   (fn [target version & [typed-errors?]]
                     (try (f target version)
                          (catch clojure.lang.ExceptionInfo e
                            (if-let [kind (and typed-errors? (:file/error-type (ex-data e)))]
                              {"version_error" kind "message" (ex-message e)}
                              (throw e)))))))

(defn- validation-task!
  [view-id]
  (python-host/start-readiness-task! (view/app-validation-watch! view-id)))

(defn- start-app-watch!
  "Send buffered view edits and register readiness in the same call."
  [request]
  (let [{:strs [view_id patch_request after_seq judge] :as opts}
        (json/read-json (str request))

        patch
        (when patch_request
          (json/read-json (view/app-json! (json/write-json-str (assoc (select-keys patch_request
                                                                                   ["patch"
                                                                                    "validators"])
                                                                 "op" "patch"
                                                                 "view_id" view_id)))))

        opts
        (cond-> (dissoc opts "patch_request")
          (and (integer? after_seq) (= (get patch "seq") (inc (long after_seq))))
          (assoc "after_seq" (get patch "seq")))

        task
        (python-host/start-readiness-task! (view/app-watch! (json/write-json-str opts)))]

    (wire/json-str (cond-> task
                     patch (assoc "patch_result" patch)
                     (true? judge) (assoc "validation_task" (validation-task! view_id))))))

(defn- read-attachment
  [target version]
  (let [row
        (locate-attachment "read_attachment" target version)

        id
        (:id row)]

    (refuse-reference! "read_attachment" row)
    (if-let [attachment (or (pending-by-id id)
                            (read-outside row)
                            (when-let [reader mpl-capture/*attachment-reader*]
                              ((:read reader) (str id))))]
      (:base64 attachment)
      (throw (ex-info
               (str "read_attachment: bytes unavailable for " (wire/json-str (str target)) ".")
               {:type ::attachment-not-found})))))

(defn- show-attachment
  [target version]
  (let [row
        (locate-attachment "show_attachment" target version)

        id
        (:id row)]

    (refuse-reference! "show_attachment" row)
    (if-let [pending (or (pending-by-id id)
                         ;; An outside image is not on the wire: `user` queues it.
                         (some-> (read-outside row)
                                 (assoc :audience "user")))]
      (reinspect-pending pending)
      (if-let [a (when-let [reader mpl-capture/*attachment-reader*]
                   ((:reinspect reader) (str id)))]
        [(str (:id a)) (str (:filename a)) (str (:media-type a)) (long (or (:size a) 0))]
        (throw (ex-info
                 (str "show_attachment: " (wire/json-str (:filename row)) " is not an image.")
                 {:type ::not-an-image}))))))

(defn attachment-service
  "Read attachments owned by the active call, without a guest bridge."
  [op payload]
  (if (= "attachment-list" op)
    (list-attachments payload)
    (let [[target version] payload]
      (case op
        "attachment-get"
        (locate-attachment "get_attachment" target version)

        "attachment-read"
        (read-attachment target version)

        "attachment-show"
        (show-attachment target version)))))

(defn attach-bridge-bindings
  "Shared sandbox operations for attachments and apps. Failures use the standard tool error hook."
  []
  {"__vis_record_attachment__" (attachment-tool 'attach
                                                :mutation
                                                #(attach-call %
                                                              (fn [row _]
                                                                (json/write-json-str row))))
   "__vis_record_attachment_reference__"
   (attachment-tool 'attach :mutation #(json/write-json-str (record-reference-call %)))
   "__vis_attach_page__"
   (attachment-tool 'attach
                    :mutation
                    (fn [opts]
                      (json/write-json-str
                        (try (attach-page opts)
                             (catch clojure.lang.ExceptionInfo e
                               (if-let [kind (:file/error-type (ex-data e))]
                                 {"error" (cond-> {"kind" kind "message" (ex-message e)}
                                            (:attachment/argument (ex-data e))
                                            (assoc "argument" (:attachment/argument (ex-data e))))}
                                 (throw e)))))))
   "__vis_attach_reference_page__"
   (attachment-tool 'attach
                    :mutation
                    #(json/write-json-str (attach-print-reply (update % "path" identity))))
   "__vis_attachment_limit__" (fn []
                                (long mpl-capture/*attachment-limit-bytes*))
   "__vis_live_app__" (attachment-tool 'attach :mutation view/app-json!)
   "__vis_live_app_changed__" (attachment-tool 'attach :observation start-app-watch!)
   "__vis_live_app_validation__" (attachment-tool 'attach :observation #(wire/json-str (validation-task! %)))
   "__vis_list_attachments__"
   (with-meta (fn [& [filename]]
                (wire/json-str (list-attachment-rows (some-> filename str))))
              (meta list-attachment-rows))
   "__vis_get_attachment__" (attachment-read-tool
                              'get_attachment
                              (fn [target version]
                                (wire/json-str (locate-attachment "get_attachment" target version))))
   "__vis_read_attachment__" (attachment-read-tool 'read_attachment read-attachment)
   "__vis_reinspect_attachment__" (attachment-read-tool 'show_attachment show-attachment)})

(defn ^:no-doc extension-host-doors
  "Legacy SDK door names for the shared attachment operations.
   The doors use the calling block's attachment store."
  []
  (let [bridge (attach-bridge-bindings)]
    {"__vis_host_attach__" (bridge "__vis_record_attachment__")
     "__vis_host_attach_reference__" (bridge "__vis_record_attachment_reference__")
     "__vis_host_attachment_limit__" (bridge "__vis_attachment_limit__")
     "__vis_host_list_attachments__" (bridge "__vis_list_attachments__")
     "__vis_host_get_attachment__" (bridge "__vis_get_attachment__")
     "__vis_host_read_attachment__" (bridge "__vis_read_attachment__")
     "__vis_host_show_attachment__" (bridge "__vis_reinspect_attachment__")}))

(def vis-extension
  (extension/extension
    {:ext/name "foundation-shim-attach"
     :ext/description "Bind session attachment operations to Python."
     :ext/version "0.1.0"
     :ext/author "Blockether"
     :ext/owner "vis"
     :ext/license "Apache-2.0"
     :ext/kind "foundation"
     :ext/sandbox-shims
     [{:shim/name "attachments"
       :shim/globals ["attach" "list_attachments" "get_attachment" "read_attachment"
                      "show_attachment"]
       :shim/bindings attach-bridge-bindings
       :shim/source "vis-host-python/attach.py"}]}))

(defn register! [] (extension/register-extension! vis-extension))
