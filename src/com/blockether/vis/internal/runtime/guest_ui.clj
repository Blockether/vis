(ns com.blockether.vis.internal.runtime.guest-ui
  "Build guest UI source and inspect media on the host."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [com.blockether.vis.contract.document :as document]
            [com.blockether.vis.contract.view :as view])
  (:import [java.util Base64]))

(defn definitions
  "The definitions in the view schema."
  []
  (get (document/schema-document "view") "$defs"))

(defn components
  "The component branches in the view schema."
  []
  (get-in (definitions) ["component" "oneOf"]))

(defn builders
  "Read the builder declarations from the view schema."
  []
  (->> (concat (components) (vals (definitions)))
       (mapcat #(get % "x-vis-builder"))
       (sort-by #(get % "name"))
       vec))

(defn builder-notes
  "Read the optional builder notes from a guest language descriptor."
  [language]
  (when-let [resource (io/resource (str "vis-guest/" (name language) ".edn"))]
    (:builder-notes (edn/read-string (slurp resource)))))

(defn documented-builders
  "Append the language notes to the shared builder text."
  [language]
  (let [notes (builder-notes language)]
    (mapv (fn [row]
            (if-let [note (get notes (get row "name"))]
              (update row "doc" str "\n\n" note)
              row))
          (builders))))

(defn- byte-limit
  ^long [rule]
  (* 3 (quot (long (get-in (definitions) [rule "properties" "data" "maxLength"])) 4)))

(defn- media-types [rule] (get-in (definitions) [rule "properties" "media_type" "enum"]))

(defn- fail! [text] (throw (ex-info text {})))

(defn- picture-type
  [data]
  (some #(when (view/matches-media-magic? "picture" data %) %) (media-types "picture")))

(defn- check-type!
  [types media-type]
  (when (and (some? media-type) (not (some #{media-type} types)))
    (fail! (str "media_type must be one of " (str/join ", " types)))))

(defn- source-bytes!
  ^bytes [rule data]
  (let [picture?
        (= rule "picture")

        noun
        (if picture? "picture" "media")

        most
        (byte-limit rule)]

    (when-not (bytes? data)
      (fail! (if picture?
               "a picture is bytes or a file path"
               "media is bytes, a file path or a web address")))
    (when (> (alength ^bytes data) most)
      (fail! (str "the "
                  noun
                  " has "
                  (alength ^bytes data)
                  " bytes; "
                  (if picture? "an image" "a media")
                  " node holds at most "
                  most
                  " bytes")))
    data))

(defn- base64 [^bytes data] (.encodeToString (Base64/getEncoder) data))

(defn- picture-fields
  [picture]
  (let [{:strs [media_type data] declared-width "width" declared-height "height"}
        picture

        {:keys [error width height]}
        (view/read-picture {:media-type media_type :data data})]

    (when error
      (fail! (cond (str/starts-with? error "data ") (str "picture " error)
                   (str/starts-with? error "needs ") (str "a picture " error)
                   :else error)))
    (when (or (and (some? declared-width)
                   (not (== width (if (number? declared-width) declared-width -1))))
              (and (some? declared-height)
                   (not (== height (if (number? declared-height) declared-height -1)))))
      (fail! (str "the declared size " (or declared-width "None")
                  "x" (or declared-height "None")
                  " differs from the header size " width
                  "x" height)))
    (assoc picture
      "width" width
      "height" height)))

(defn- picture-reply
  [{:strs [data media_type type_only picture]}]
  (cond (some? picture) (picture-fields picture)
        type_only (when-let [found (picture-type (source-bytes! "picture" data))]
                    {"media_type" found})
        :else (let [data
                    (source-bytes! "picture" data)

                    types
                    (media-types "picture")

                    found
                    (picture-type data)]

                (check-type! types media_type)
                (when-not found
                  (fail! (str "the bytes are not a picture of type " (str/join ", " types))))
                (when (and media_type (not= found media_type))
                  (fail! (str "the bytes are " found ", not " media_type)))
                (picture-fields {"media_type" found "data" (base64 data)}))))

(defn- checked-canvas-picture
  [picture canvas]
  (let [value
        (merge picture (select-keys canvas ["alt" "fit"]))

        issues
        (document/explain "view" "canvas_picture_declaration" value)]

    (when issues
      (fail! (str "invalid view.canvas_picture_declaration contract: "
                  (document/explain-text issues value))))
    value))

(defn- kind-of [media-type] (when media-type (first (str/split media-type #"/"))))

(defn- first-matching
  [data types kind]
  (some #(when (and (= kind (kind-of %)) (view/matches-media-magic? "media" data %)) %) types))

(defn- sound-or-video-reply
  [{:strs [data url kind media_type]}]
  (let [types
        (media-types "media")

        kind
        (or kind (kind-of media_type))]

    (check-type! types media_type)
    (if (and (string? url) (re-find #"^https?://" url))
      (do (when-not kind (fail! "a media web address needs kind='audio' or kind='video'"))
          (cond-> {"kind" kind "url" url}
            media_type
            (assoc "media_type" media_type)))
      (let [data
            (source-bytes! "media" data)

            found
            (if media_type
              (do (when-not (view/matches-media-magic? "media" data media_type)
                    (fail! (str "the bytes are not " media_type " data")))
                  media_type)
              (let [matches (keep #(first-matching data types %)
                                  (if kind [kind] ["audio" "video"]))]
                (when (empty? matches)
                  (fail! (str "the bytes are not media of type " (str/join ", " types))))
                (when (next matches)
                  (fail! (str "the bytes can be " (str/join " or " matches) ": give kind=")))
                (first matches)))]

        (when (and kind (not= kind (kind-of found)))
          (fail! (str "the media type " found " is not of kind " kind)))
        {"kind" (kind-of found) "media_type" found "data" (base64 data)}))))

(defn media-reply
  "Read node fields from a picture or media request. The caller reads files."
  [rule request]
  (case rule
    "picture"
    (let [picture (picture-reply request)]
      (if-some [canvas (get request "canvas")]
        (checked-canvas-picture picture canvas)
        picture))

    "media"
    (sound-or-video-reply request)

    (fail! "Give the picture or media rule.")))

(defn- bounds
  []
  (into (sorted-map)
        (map (fn [{:strs [properties]}]
               [(get-in properties ["type" "const"])
                (into (sorted-map)
                      (keep (fn [[field rule]]
                              (when-let [limit (or (get rule "maxItems") (get rule "maxLength"))]
                                [field limit])))
                      properties)]))
        (components)))

(def ^:private guest-prelude
  '[(ns
     vis.ui
     "Build live app declarations. The engine validates node data."
     (:refer-clojure :exclude [compare])
     (:require [clojure.string :as str]))
    (defn- field-key [field] (keyword (str/replace (name field) "_" "-")))
    (defn- without-nils [m] (into {} (remove (comp nil? val)) m))
    (defn-
     coerce-field
     [mode value]
     (case
      mode
      "string"
      (str value)
      "vector"
      (some-> value vec)
      "cells"
      (mapv str value)
      "strings"
      (mapv str value)
      "float-vectors"
      (mapv #(mapv double %) value)
      "int-vectors"
      (mapv #(mapv long %) value)
      "toggle-options"
      (mapv #(if (string? %) {:label % :value %} %) value)
      "as-given"
      value))
    (defn-
     add-field
     [opts field mode value item-defaults]
     (if
      (= mode "shortcut-target")
      (if (map? value) (merge opts (update-keys value field-key)) (assoc opts field value))
      (let
       [value (coerce-field mode value)]
       (assoc
        opts
        field
        (if
         (and (seq item-defaults) value)
         (mapv #(merge item-defaults (update-keys % field-key)) value)
         value)))))
    (defn-
     build-fields
     [type primary copy-id defaults opts fields fixed option-coercions]
     (let
      [opts (update-keys opts field-key) primary-value (second (first primary)) defaults
       (reduce-kv (fn [m k v] (assoc m k (if (= v "$primary") primary-value v))) {} defaults) opts
       (reduce-kv
        (fn [m field mode] (if-some [v (get m field)] (assoc m field (coerce-field mode v)) m))
        (merge defaults opts)
        option-coercions) opts
       (reduce
        (fn
         [m [field mode value item-defaults]]
         (if
          (and (nil? value) (contains? defaults field))
          m
          (add-field m field mode value item-defaults)))
        opts
        fields) result (merge opts (into {} primary) (zipmap copy-id (repeat primary-value)) fixed)
       result (if (seq copy-id) (dissoc result :id) result)]
      (cond-> (if (seq copy-id) result (without-nils result)) type (assoc :type type))))
    (defn
     node
     "Build any node from its contract type, id and options."
     ([type id] (node type id {}))
     ([type id opts] (assoc opts :type (name type) :id (str id))))
    (defn-
     media-fields
     [rule source kind media-type]
     (let
      [request
       (if
        (and (= rule "media") (string? source) (re-find #"^https?://" source))
        {"url" source}
        {"data" (vis/source-bytes source (get media-limits rule))})]
      (update-keys
       (vis/call
        "guest.media"
        rule
        (cond-> request kind (assoc "kind" (name kind)) media-type (assoc "media_type" media-type)))
       field-key)))
    (defn-
     check-alt!
     [alt prefix limit]
     (when-not
      (and (string? alt) (not (str/blank? alt)) (<= (count (re-seq #"(?s)." alt)) limit))
      (throw (ex-info (str prefix " needs alt text of 1 to " limit " characters") {}))))
    (declare picture)
    (defn-
     before-picture
     [source]
     (if
      (map? source)
      (update-keys
       (vis/call
        "guest.media"
        "picture"
        {"picture" (update-keys source #(str/replace (name %) "-" "_"))})
       field-key)
      (picture source)))])

(def ^:private templates
  '{"vis.ui.app"
    [([title & nodes]
      (let
       [[opts nodes]
        (if
         (and (map? (first nodes)) (not (or (:type (first nodes)) (get (first nodes) "type"))))
         [(first nodes) (rest nodes)]
         [{} nodes]) {:as opts :keys [header]} (update-keys opts field-key) request
        (assoc (dissoc opts :header) :placement "attachment" :title (str title) :nodes (vec nodes))
        request
        (reduce
         (fn [m field] (if-some [v (get m field)] (assoc m field (str v)) m))
         request
         [:description :key :settings-name])]
       (if
        (nil? header)
        request
        (let
         [header
          (mapv
           (fn
            [node]
            (let
             [id (or (:id node) (get node "id") (:name node) (get node "name"))]
             (when-not
              (and (map? node) id (not= "" id))
              (throw (ex-info "each vis.ui.app header node needs an id" {})))
             (assoc (update-keys node field-key) :id (str id))))
           header)]
         (assoc request :nodes (into header nodes) :header (mapv :id header))))))]
    "vis.ui.scene"
    [([id width height] (scene id width height {}))
     ([id width height opts]
      (let
       [opts (update-keys opts field-key)]
       (node
        :scene
        id
        (without-nils
         (assoc
          opts
          :width
          width
          :height
          height
          :objects
          (vec (:objects opts))
          :meshes
          (vec (:meshes opts)))))))]
    "vis.ui.image"
    [([id source alt] (image id source alt {}))
     ([id source alt opts]
      (check-alt! alt "an image" (get-in node-bounds ["image" "alt"]))
      (let
       [{:as opts :keys [before media-type]} (update-keys opts field-key)]
       (node
        :image
        id
        (cond->
         (merge
          (without-nils (dissoc opts :before :media-type))
          (picture source {:media-type media-type})
          {:alt alt})
         (some? before)
         (assoc :before (before-picture before))))))]
    "vis.ui.media"
    [([id source alt] (media id source alt {}))
     ([id source alt opts]
      (check-alt! alt "a media node" (get-in node-bounds ["media" "alt"]))
      (let
       [{:as opts :keys [before kind media-type]} (update-keys opts field-key) fields
        (media-fields "media" source kind media-type)]
       (node
        :media
        id
        (cond->
         (merge (without-nils (dissoc opts :before :kind :media-type)) fields {:alt alt})
         (some? before)
         (assoc :before (dissoc (media-fields "media" before (:kind fields) nil) :kind))))))]
    "vis.ui.picture"
    [([source] (picture source {}))
     ([source opts] (media-fields "picture" source nil (:media-type (update-keys opts field-key))))]
    "vis.ui.canvas.picture"
    [([source alt] (picture source alt {}))
     ([source alt opts]
      (let
       [opts (update-keys opts @#'vis.ui/field-key) canvas
        (cond-> {"alt" alt} (some? (:fit opts)) (assoc "fit" (:fit opts))) request
        (cond->
         {"canvas" canvas "data" (vis/source-bytes source (get @#'vis.ui/media-limits "picture"))}
         (some? (:media-type opts))
         (assoc "media_type" (:media-type opts)))]
       (update-keys (vis/call "guest.media" "picture" request) @#'vis.ui/field-key)))]
    "vis.ui.picture.type"
    [([data]
      (let
       [bytes
        (cond
         (bytes? data)
         (byte-array (take 64 data))
         (sequential? data)
         (byte-array (map unchecked-byte (take 64 data)))
         :else
         data)]
       (get
        (vis/call "guest.media" "picture" {"data" (vis/source-bytes bytes 64) "type_only" true})
        "media_type")))]
    "vis.ui.canvas.card"
    [([id title] (card id title {}))
     ([id title opts]
      (let
       [{:as opts :keys [after]} (update-keys opts @#'vis.ui/field-key) _
        (when
         (and (some? after) (some? (:edges opts)))
         (throw (ex-info "use after or edges, not both" {}))) sources
        (cond
         (or (string? after) (map? after))
         [after]
         (coll? after)
         after
         (nil? after)
         []
         :else
         (throw (ex-info "after must be a collection" {}))) edges
        (mapv
         (fn
          [index source]
          (cond
           (map? source)
           source
           (string? source)
           (edge source)
           :else
           (throw (ex-info (str "after[" index "] must be an item ID or an arrow") {}))))
         (range)
         sources) [order found]
        (reduce
         (fn
          [[order found] entry]
          (let
           [from (or (:from entry) (get entry "from")) key
            (if
             (and (string? from) (not (clojure.string/blank? from)))
             (clojure.string/trim from)
             from)]
           [(cond-> order (not (contains? found key)) (conj key)) (assoc found key entry)]))
         [[] {}]
         edges) opts
        (cond->
         (dissoc opts :after)
         (some? after)
         (assoc :edges (when (seq edges) (if (every? string? order) (mapv found order) edges))))]
       (into {:id (str id) :title (str title)} (remove (comp nil? val)) opts)))]})

(def ^:private guest-limits
  '[(defn
     bound
     "Read the bound on item count or text length for a field."
     [node-type field]
     (let
      [type (name node-type) field (clojure.string/replace (name field) "-" "_")]
      (when-not
       (contains? @#'vis.ui/node-bounds type)
       (throw (ex-info (str "unknown node type '" type "'") {})))
      (or
       (get-in @#'vis.ui/node-bounds [type field])
       (throw (ex-info (str "a " type " node has no bound on '" field "'") {})))))
    (defn
     fit
     "Return [kept left] for the named field."
     [items node-type field]
     (let
      [items (vec items) kept (min (count items) (bound node-type field))]
      [(subvec items 0 kept) (- (count items) kept)]))])

(defn- field-key [field] (keyword (str/replace field "_" "-")))

(defn- field-keys [m] (update-keys (or m {}) field-key))

(defn- field-arg [field] (symbol (name (field-key (get field "arg" (get field "field"))))))

(defn- required-defaults
  [shape]
  (let [{:strs [required properties]} (get (definitions) shape)]
    (into {}
          (keep (fn [field]
                  (when-let [entry (find (get properties field) "default")]
                    [(field-key field) (val entry)])))
          required)))

(defn- builder-arity
  [{:strs [type primary copy_id defaults fixed delegate option_coercions] :as row} fields options?]
  (let [primary
        (or primary "id")

        primary-arg
        (symbol (get row "primary_arg" primary))

        primary-value
        (if (= "as-given" (get row "primary_coerce")) primary-arg (list 'str primary-arg))

        arglist
        (into [primary-arg]
              (mapcat #(cond-> [] (get % "rest") (conj '&) true (conj (field-arg %))))
              fields)

        arglist
        (cond-> arglist
          options?
          (conj 'opts))

        opts
        (if options? 'opts {})

        fixed
        (field-keys fixed)]

    (list arglist
          (if delegate
            (let [[_ ns part] (re-matches #"(.+)\.([^.]+)" delegate)]
              (list* (symbol ns part)
                     primary-arg
                     (concat (map field-arg fields) [(list 'merge opts fixed)])))
            (list '(var vis.ui/build-fields)
                  type
                  [[(field-key primary) primary-value]]
                  (mapv field-key copy_id)
                  (field-keys defaults)
                  opts
                  (mapv (fn [{:strs [field coerce item_defaults] :as descriptor}]
                          [(field-key field) coerce (field-arg descriptor)
                           (when item_defaults (required-defaults item_defaults))])
                        fields)
                  fixed
                  (field-keys option_coercions))))))

(defn- local-arities
  [{:strs [fields options] :as row}]
  (let [possible-fields (if (get (peek fields) "optional") [(pop fields) fields] [fields])]
    (concat (map #(builder-arity row % false) possible-fields)
            (when options [(builder-arity row fields true)]))))

(defn- builder-form
  [{:strs [name doc template] :as row}]
  (let [var-name (symbol (last (str/split name #"\.")))]
    (list* 'defn var-name doc (if template (get templates name) (local-arities row)))))

(defn- builder-ns [{:strs [name]}] (subs name 0 (str/last-index-of name ".")))

(defn- builder-order
  [{:strs [name delegate]}]
  ;; Source helpers must be defined before a builder that calls them.
  [(cond (#{"vis.ui.picture" "vis.ui.canvas.edge"} name) 0
         delegate 2
         :else 1) name])

(def ^:private source
  (delay
    (let [[declaration & prelude]
          guest-prelude

          groups
          (group-by builder-ns (documented-builders :clojure))

          base
          (concat [declaration (list 'def (with-meta 'node-bounds {:private true}) (bounds))
                   (list 'def
                         (with-meta 'media-limits {:private true})
                         (into {} (map #(vector % (byte-limit %))) ["picture" "media"]))]
                  prelude
                  (map builder-form (sort-by builder-order (get groups "vis.ui"))))

          parts
          (mapcat (fn [[ns rows]]
                    (cons (if (= ns "vis.ui.picture")
                            '(ns vis.ui.picture (:refer-clojure :exclude [type]))
                            (list 'ns (symbol ns)))
                          (map builder-form (sort-by builder-order rows))))
                  (sort-by key (dissoc groups "vis.ui")))

          forms
          (concat base parts ['(ns vis.ui.limit)] guest-limits ['(in-ns 'vis)])]

      (str (str/join "\n"
                     (map (fn [form]
                            (binding [*print-meta* (= 'def (first form))]
                              (pr-str form)))
                          forms))
           "\n"))))

(defn clojure-source "Return the Babashka source for the builders and field bounds." [] @source)
