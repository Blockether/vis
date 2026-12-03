(ns com.blockether.vis.internal.foundation.shim-attach
  "Built-in sandbox SHIM: `attach` — the ONE way a block hands an artifact it
   produced to the engine. A tool running in `py3`
   writes any artifact (a PNG it rendered, a CSV/JSON/PDF/wav it built, whatever)
   and hands it to `attach(path)` (or `attach(data, filename)` for bytes it
   never wrote out), getting back the stored artifact's DESCRIPTOR; the
   engine then OWNS the bytes as a durable `session_iteration_attachment` row —
   surviving a web/TUI restart and (for image media-types) replayable to a
   vision model cross-turn.

   No parsing, no round-trip through the model-facing stdout: we control the whole
   boundary. One Python front serves `attach` in a block and `vis.attachments.create` in an
   extension: `_attachment_verbs` of the SDK (`blockether.vis._attachments`). It reads
   the file through the confined `open` of its process, so a path outside the roots
   raises the normal sandbox error. Then it calls the host bridge with one options
   map and the type that the filename suggests as a hint. Each operation has one
   body here behind two door names: a `__vis_record_attachment__` name for the
   sandbox and a `__vis_host_attach__` name for an extension
   ([[extension-host-doors]]). The engine decides the media type
   ([[decide-attachment]]). The bridge appends the attachment map to the
   per-block `*attachment-sink*` (`mpl-capture/record-attachment!`). `run-python-block`
   drains that sink into the block outcome's `:attachments`; the loop stamps each with
   the producing block's tool-call-id and hands them to `db-store-iteration!`'s
   `:attachments`. The artifact's `:id` and `:version` are minted at the sink, so
   the block that produced it can address it immediately.

   Registered unconditionally as a foundation shim, alongside `ls`: its
   `:ext/sandbox-shims` entry autoloads `attach` into every sandbox."
  (:require [com.blockether.imaging :as imaging]
            [com.blockether.vis.internal.attachment.core :as attachments]
            [com.blockether.vis.internal.attachment.storage :as storage]
            [com.blockether.vis.internal.foundation.mpl-capture :as mpl-capture]
            [com.blockether.vis.internal.extension.core :as extension]
            [com.blockether.vis.internal.persistance.core :as db]
            [com.blockether.vis.internal.python.host :as python-host]
            [com.blockether.vis.internal.runtime.guest-render :as guest-render]
            [com.blockether.vis.internal.view.core :as view]
            [com.blockether.vis.internal.workspace.read-gate :as read-gate]
            [charred.api :as json]
            [clojure.string :as str]))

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
                               (pr-str wanted)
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
                           (pr-str (:id row))
                           " is version "
                           actual
                           ", not "
                           version
                           ". Use the filename to select another version.")
                      {:type ::attachment-not-found :target (:id row) :version version})))
    row))

(defn- locate-attachment
  "Resolve an id, filename or relative version against this session's descriptors."
  [caller target version]
  (let [rows
        (attachment-descriptors)

        wanted
        (str target)

        by-id
        (some #(when (= wanted (str (:id %))) %) rows)

        versions
        (sort-by #(long (or (:version %) 1)) (filter #(= wanted (:filename %)) rows))

        n
        (count versions)]

    (or (when by-id (exact-attachment caller by-id version))
        (when (pos? n)
          (cond (nil? version) (last versions)
                (<= (- n) (long version) -1) (nth (vec versions) (+ n (long version)))
                :else (some #(when (= (long version) (long (or (:version %) 1))) %) versions)))
        ;; An attachment of the session wins over an outside one of the same name.
        (when (zero? n)
          (when-let [row (locate-outside caller wanted)]
            (exact-attachment caller row version)))
        (throw (ex-info (if (zero? n)
                          (str caller
                               ": unknown id or filename "
                               (pr-str wanted)
                               (if (= caller "show_attachment")
                                 "; local image: show_attachment(attach(path))."
                                 "; use list_attachments()."))
                          (str caller
                               ": "
                               (pr-str wanted)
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
    (throw (ex-info (str "show_attachment: " (pr-str (:filename att)) " is not an image.") {}))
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
                         ": " (pr-str (str (:filename row)))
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

(defn- record-reference-call
  "Body of `attach` for a file that is larger than the attachment limit, for each
   door: record a REFERENCE to its path on the gateway machine. No byte of the
   file is stored in the session database. The one options map holds `path` and
   the optional `filename`, `media_type`, `media_type_hint`, `kind`, `audience`
   and `label`. Without an explicit media type, the engine reads only the head of
   the file to name its type; the hint is the type that the filename suggests.

   The path goes through the same read gate as the file preview and the media stream
   of the gateway, so a block cannot reference a file that a client could not read.
   A reference is for people: its audience is always `user`, and its bytes never go
   into a model request."
  [{kind "kind"
    media-type "media_type"
    path "path"
    filename "filename"
    audience "audience"
    label "label"
    hint "media_type_hint"}]
  (let [env
        extension/*current-environment*

        root
        (read-gate/env-root env)]

    (cond (str/blank? (str path)) (throw (ex-info "attach: missing path." {}))
          (= "model" (str/lower-case (str audience)))
          (throw (ex-info (str "attach: a file larger than " (limit-label)
                               " is kept as a reference for people, so audience='model'"
                               " cannot see it.")
                          {}))
          (nil? mpl-capture/*attachment-sink*) (throw (ex-info "attach: call inside py3." {}))
          (nil? root) (throw (ex-info "attach: the session has no workspace to read the file from."
                                      {}))
          :else (let [{:keys [^java.io.File file refusal]}
                      (read-gate/readable-file env root (str path))]
                  (when refusal
                    (throw (ex-info (str "attach: "
                                         (:message refusal)
                                         (when-let [p (:path refusal)]
                                           (str ": " p)))
                                    {:type ::reference-refused :status (:status refusal)})))
                  (let [absolute (.getPath file)
                        {:keys [kind media-type]} (decide-attachment
                                                    kind
                                                    media-type
                                                    audience
                                                    #(attachments/attached-file-media-type
                                                       file
                                                       hint
                                                       (or (blank->nil filename) (.getName file))))
                        recorded (mpl-capture/record-attachment!
                                   (cond-> {:kind kind
                                            :media-type media-type
                                            :storage-uri (storage/reference-uri absolute)
                                            :size (.length file)
                                            :audience "user"}
                                     (not (str/blank? (str filename)))
                                     (assoc :filename (str filename))

                                     (not (str/blank? (str label)))
                                     (assoc :label (str/trim (str label)))))]

                    (dissoc (pending-descriptor 0 recorded) :position))))))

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
   (attachment-tool 'attach :mutation #(json/write-json-str (attach-print-reply (dissoc % "path"))))
   "__vis_attach_reference_page__"
   (attachment-tool 'attach
                    :mutation
                    #(json/write-json-str (attach-print-reply (update % "path" identity))))
   "__vis_attachment_limit__" (fn []
                                (long mpl-capture/*attachment-limit-bytes*))
   "__vis_live_app__" (attachment-tool 'attach :mutation view/app-json!)
   "__vis_live_app_changed__"
   (attachment-tool 'attach
                    :observation
                    #(json/write-json-str (python-host/start-readiness-task! (view/app-watch! %))))
   "__vis_list_attachments__" (attachment-tool 'list_attachments
                                               :observation
                                               #(json/write-json-str (into (attachment-descriptors)
                                                                           (outside-descriptors))))
   "__vis_get_attachment__"
   (attachment-tool 'get_attachment
                    :observation
                    (fn [target version]
                      (json/write-json-str (locate-attachment "get_attachment" target version))))
   "__vis_read_attachment__"
   (attachment-tool
     'read_attachment
     :observation
     (fn [target version]
       (let [row
             (doto (locate-attachment "read_attachment" target version)
               (->> (refuse-reference! "read_attachment")))

             id
             (:id row)

             attachment
             (or (pending-by-id id)
                 (read-outside row)
                 (when-let [reader mpl-capture/*attachment-reader*]
                   ((:read reader) (str id))))]

         (if attachment
           (:base64 attachment)
           (throw (ex-info (str "read_attachment: bytes unavailable for " (pr-str (str target)) ".")
                           {:type ::attachment-not-found}))))))
   "__vis_reinspect_attachment__"
   (attachment-tool
     'show_attachment
     :observation
     (fn [target version]
       (let [row
             (doto (locate-attachment "show_attachment" target version)
               (->> (refuse-reference! "show_attachment")))

             id
             (:id row)]

         (if-let [pending (or (pending-by-id id)
                              ;; An outside image is not on the wire: `user` queues it.
                              (some-> (read-outside row)
                                      (assoc :audience "user")))]
           (reinspect-pending pending)
           (if-let [a (when-let [reader mpl-capture/*attachment-reader*]
                        ((:reinspect reader) (str id)))]
             [(str (:id a)) (str (:filename a)) (str (:media-type a)) (long (or (:size a) 0))]
             (throw (ex-info (str "show_attachment: " (pr-str (:filename row)) " is not an image.")
                             {:type ::not-an-image})))))))})

(defn ^:no-doc extension-host-doors
  "The attachment doors of a Python extension, as `{guest-name fn}`. They are the
   doors of the sandbox `attach` verbs under the names of the SDK host. They use
   the bindings of the running `py3` block, so an extension tool
   stores and reads the same artifacts as the block that calls it."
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
     :ext/description
     (str
       "Sandbox `attach(source)` stores any artifact (image, CSV/TSV, JSON, PDF, wav) as a durable "
       "session attachment that survives a restart. The source is a confined path, in-memory bytes, "
       "an image or a figure object. `image/*` replays to vision models, and a CSV/TSV becomes a "
       "transcript table whose rows never reach the model. SAME DOCUMENT, SAME NAME: a revision goes "
       "back under its filename as the next VERSION, and a new name is a different document. "
       "`attach` returns the descriptor of the artifact. `list_attachments()`, `get_attachment` and "
       "`read_attachment` take the same target, the filename or a descriptor id, also for an "
       "artifact attached in the same block.")
     :ext/version "0.1.0"
     :ext/author "Blockether"
     :ext/owner "vis"
     :ext/license "Apache-2.0"
     :ext/kind "foundation"
     :ext/sandbox-shims
     [{:shim/name "attachments"
       :shim/globals ["attach" "list_attachments" "get_attachment" "read_attachment"
                      "show_attachment"]
       :shim/docs
       (str
         "`attach` stores artifacts (images, CSV/TSV tables, JSON, PDF, audio) as durable "
         "attachments of the iteration. The database owns them, sniffs their media types and "
         "keeps them across restarts. A file larger than 32 MiB stays on disk: the attachment "
         "keeps a reference to its path, and people stream it from there. SAME DOCUMENT, SAME NAME: a revision goes back under its "
         "OWN filename as the next VERSION of that artifact. Never put `report_v2.png` beside "
         "`report.png`, because a new name is a different document. `list_attachments(name)` "
         "walks the versions.\n\n"
         "Compose many images into one sheet per call. `audience='both'|'user'|'model'` sets who "
         "sees it.\n\n"
         "ONE ADDRESSING RULE applies on the read side. `get_attachment(target, version=None)`, "
         "`read_attachment` and `show_attachment` take the FILENAME or an `id` from a "
         "descriptor. A filename means the latest cut, unless you name a version. `attach` "
         "RETURNS that descriptor, and an artifact that this block attached is addressable at "
         "once. `read_attachment` is the only way to get the BYTES. `show_attachment` puts a "
         "stored image back in front of the MODEL for the next request.\n\n"
         "`attach(ui.app(title, *nodes))` opens an app: a live view that stays in the "
         "session. People use it in the TUI and the Companion app, and the block gets a "
         "`LiveAttachment` handle.\n\n" "The shim is native to Vis and uses no upstream library.")
       :shim/bindings attach-bridge-bindings
       :shim/source "vis-host-python/attach.py"}]}))

(defn register! [] (extension/register-extension! vis-extension))
