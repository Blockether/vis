(ns com.blockether.vis.internal.runtime.guest-ui
  "Build guest UI source and inspect media on the host."
  (:require [clojure.string :as str]
            [clojure.walk :as walk]
            [com.blockether.vis.contract.document :as document]
            [com.blockether.vis.contract.view :as view]
            [com.blockether.vis.internal.runtime.guest-descriptor :as guest-descriptor])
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
  (get (guest-descriptor/descriptor language) "builder_notes"))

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

(defn- source-rule [rule] (get-in (definitions) [rule "x-vis-source"]))

(defn- media-error
  [code fields]
  (document/render (get-in (document/schema-document "view") ["x-vis-media-errors" code])
                   fields))

(defn- picture-type
  [data]
  (some #(when (view/matches-media-magic? "picture" data %) %) (media-types "picture")))

(defn- source-plan [name]
  (get-in (document/schema-document "view") ["x-vis-source-plans" name]))

(def ^:private source-plan-form
  '(defn- run-source-plan
     [plan inputs operations]
     (letfn [(value [fields term]
                 (cond
                   (and (string? term) (str/starts-with? term "$")) (get fields (subs term 1))
                   (map? term) (into {} (keep (fn [[key expression]]
                                                (when-some [field (value fields expression)]
                                                  [key field]))) term)
                   (vector? term)
                   (let [[op & args] term]
                     (case op
                       "if" (let [[condition yes no] args]
                              (value fields (if (value fields condition) yes no)))
                       "plan" (run fields args)
                       "present" (some? (value fields (first args)))
                       (apply (get operations op) (map #(value fields %) args))))
                   :else term))
               (run [fields rows]
                 (loop [fields fields rows (seq rows) result nil]
                   (if-let [[key expression] (first rows)]
                     (let [result (value fields expression)]
                       (recur (if (empty? key) fields (assoc fields key result)) (next rows) result))
                     result)))]
       (run inputs plan))))

(defmacro ^:private define-source-plan [] source-plan-form)

(declare ^:private run-source-plan)

(define-source-plan)

(defn- source-bytes!
  ^bytes [rule data]
  (let [options
        (source-rule rule)

        most
        (byte-limit rule)]
    (when-not (bytes? data)
      (throw (ex-info (get options "input_type") {:media-error "TypeError"})))
    (when (> (alength ^bytes data) most)
      (fail! (document/render (get options "bytes_limit")
                              {"size" (alength ^bytes data) "limit" most})))
    data))

(defn- base64 [^bytes data] (.encodeToString (Base64/getEncoder) data))

(defn- picture-fields
  [picture]
  (let [{:strs [media_type data] declared-width "width" declared-height "height"}
        picture

        {:keys [error width height]}
        (view/read-picture {:media-type media_type :data data}
                           (get (source-rule "picture") "error_subjects"))]

    (when error (fail! error))
    (when (or (and (some? declared-width)
                   (not (== width (if (number? declared-width) declared-width -1))))
              (and (some? declared-height)
                   (not (== height (if (number? declared-height) declared-height -1)))))
      (fail! (view/picture-error "declared_size"
                                 {"given_width" (or declared-width "None")
                                  "given_height" (or declared-height "None")
                                  "width" width
                                  "height" height})))
    (assoc picture
      "width" width
      "height" height)))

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

(defn- source-url
  [rule candidate]
  (when (and (string? candidate)
             (some-> (get (source-rule rule) "url_pattern") re-pattern (re-find candidate)))
    candidate))

(defn- matches
  [rule types data kind]
  (into []
        (keep (fn [group]
                (some #(when (and (= group (kind-of %))
                                  (view/matches-media-magic? rule data %))
                         %)
                      types)))
        (if (some? kind) [kind] (distinct (map kind-of types)))))

(defn- resolve-source
  [rule {:strs [url kind media_type]} read-data]
  (let [types (media-types rule)
        fault-fields {"rule" (get (source-rule rule) "error_name") "types" (str/join ", " types)}]
    (run-source-plan
      (source-plan rule) {"requested" media_type "kind" kind}
      {"read" #(read-data false)
       "url" #(source-url rule url)
       "valid_type" #(or (nil? %) (some #{%} types))
       "kind" kind-of
       "magic" #(view/matches-media-magic? rule %1 %2)
       "matches" #(matches rule types %1 %2)
       "compatible" #(or (nil? %1) (= %1 %2))
       "first" first
       "many" next
       "join" str/join
       "fault" (fn [code & [fields]] (fail! (media-error code (merge fault-fields fields))))
       "base64" base64
       "picture" picture-fields})))

(defn- picture-reply
  [{:strs [type_only picture] :as request} read-data]
  (cond (some? picture) (picture-fields picture)
        type_only (when-let [found (picture-type (read-data true))]
                    {"media_type" found})
        :else (resolve-source "picture" request read-data)))

(defn media-reply
  "Read node fields. read-path! must authorize the path and read at most the given limit.
   For a probe it reads only a prefix, regardless of the total file size."
  ([rule request] (media-reply rule request nil))
  ([rule {:strs [data path] :as request} read-path!]
   (when-not (contains? #{"picture" "media"} rule)
     (fail! "Give the picture or media rule."))
   (let [read-data (fn [probe?]
                     (let [limit (if probe? (get (source-rule rule) "probe_bytes") (byte-limit rule))
                           data (if (contains? request "path")
                                  (if (and (string? path) read-path!)
                                    (read-path! path limit probe?)
                                    (throw (ex-info (get (source-rule rule) "input_type") {:media-error "TypeError"})))
                                  data)
                           data (source-bytes! rule data)]
                       (if (and probe? (> (alength ^bytes data) (long limit)))
                         (java.util.Arrays/copyOf ^bytes data (int limit))
                         data)))]
     (case rule
       "picture" (let [picture (picture-reply request read-data)]
                   (if-some [canvas (get request "canvas")]
                     (checked-canvas-picture picture canvas)
                     picture))
       "media" (resolve-source "media" request read-data)))))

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

(defn- source-text
  []
  (into {}
        (keep (fn [{:strs [properties]}]
                (let [checks (into {}
                                   (keep (fn [[field rule]]
                                           (when-let [text (get rule "x-vis-source-text")]
                                             (let [minimum (get rule "minLength")
                                                   maximum (get rule "maxLength")]
                                               [field [minimum maximum
                                                       (document/render text {"min" minimum "max" maximum})]]))))
                                   properties)]
                  (when (seq checks) [(get-in properties ["type" "const"]) checks]))))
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
      "vector-or-empty"
      (vec value)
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
        (fn [m field mode]
          (let [v (get m field)]
            (if (or (some? v) (= mode "vector-or-empty"))
              (assoc m field (coerce-field mode v))
              m)))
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
    (defn- media-source [source]
      (if (string? source) {"path" source} {"data" source}))
    (defn-
     media-fields
     [rule source kind media-type]
     (let
      [request
       (if
        (and (string? source) (some-> (get-in source-rules [rule "url_pattern"]) re-pattern (re-find source)))
        {"url" source}
        (media-source source))]
      (update-keys
       (vis/call
        "guest_media"
        rule
        (cond-> request kind (assoc "kind" (name kind)) media-type (assoc "media_type" media-type)))
       field-key)))
    (defn-
     check-alt!
     [alt component field]
     (let [[minimum maximum message] (get-in source-text [component field])]
       (when-not (and (string? alt) (not (str/blank? alt))
                      (<= minimum (count (re-seq #"(?s)." alt)) maximum))
         (throw (ex-info message {})))))
    (defn- field-fault [shape code fields]
      (str/replace (get-in declaration-errors [shape code])
                   #"\{([a-z_]+)\}" (fn [[_ key]] (str (get fields key)))))
    (defn- last-by-text-key [items key]
      (let [field (keyword key)
            id #(or (get % field) (get % key))]
        (if (every? (comp string? id) items)
          (let [[order found]
                (reduce (fn [[order found] item]
                          (let [id (id item)
                                key (if (str/blank? id) id (str/trim id))]
                            [(cond-> order (not (contains? found key)) (conj key))
                             (assoc found key item)]))
                        [[] {}]
                        items)]
            (mapv found order))
          items)))
    (defn- expand-edges [sources explicit]
      (letfn [(fault [code fields]
                 (throw (ex-info (field-fault "canvas_card" code fields)
                                 {:media-error (if (= "exclusive" code) "ValueError" "TypeError")})))
              (items [values key argument]
                (mapv (fn [index source]
                        (cond (map? source) source
                              (string? source) {(keyword key) source}
                              :else (fault "item" {"argument" argument "index" index})))
                      (range) values))]
        (run-source-plan
          arrow-plan {"sources" sources "explicit" explicit "argument" "after" "field" "edges" "key" "from"}
          {"type" (fn [value & kinds]
                    (some #((case % "string" string? "object" map?) value) kinds))
           "one" vector
           "collection" (fn [value argument]
                          (if (coll? value) value (fault "collection" {"argument" argument})))
           "items" items
           "last_by_text_key" last-by-text-key
           "fault" fault})))
    (declare picture)
    (defn-
     before-picture
     [source]
     (if
      (map? source)
      (update-keys
       (vis/call
        "guest_media"
        "picture"
        {"picture" (update-keys source #(str/replace (name %) "-" "_"))})
       field-key)
      (picture source)))])

(def ^:private templates
  '{"app-nodes"
    [([title & nodes]
      (let
       [[opts nodes]
        (if
         (and (map? (first nodes)) (not (or (:type (first nodes)) (get (first nodes) "type"))))
         [(first nodes) (rest nodes)]
         [{} nodes]) {:as opts :keys [header]} (update-keys opts field-key) request
        (assoc (dissoc opts :header) :placement $placement :title (str title) :nodes (vec nodes))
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
              (throw (ex-info (get-in declaration-errors ["live_view" "header"]) {})))
             (assoc (update-keys node field-key) :id (str id))))
           header)]
         (assoc request :nodes (into header nodes) :header (mapv :id header))))))]
    "image-source"
    [([id source alt] (image id source alt {}))
     ([id source alt opts]
      (check-alt! alt "image" "alt")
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
    "media-source"
    [([id source alt] (media id source alt {}))
     ([id source alt opts]
      (check-alt! alt "media" "alt")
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
    "picture-source"
    [([source] (picture source {}))
     ([source opts] (media-fields "picture" source nil (:media-type (update-keys opts field-key))))]
    "canvas-picture"
    [([source alt] (picture source alt {}))
     ([source alt opts]
      (let
       [opts (update-keys opts @#'vis.ui/field-key) canvas
        (cond-> {"alt" alt} (some? (:fit opts)) (assoc "fit" (:fit opts))) request
        (cond->
         (assoc (@#'vis.ui/media-source source) "canvas" canvas)
         (some? (:media-type opts))
         (assoc "media_type" (:media-type opts)))]
       (update-keys (vis/call "guest_media" "picture" request) @#'vis.ui/field-key)))]
    "picture-probe"
    [([data]
      (let
       [limit (get-in @#'vis.ui/source-rules ["picture" "probe_bytes"])
        bytes
        (cond
         (bytes? data)
         (byte-array (take limit data))
         (sequential? data)
         (byte-array (map unchecked-byte (take limit data)))
         :else
         data)]
       (get
        (vis/call "guest_media" "picture" (assoc (@#'vis.ui/media-source bytes) "type_only" true))
        "media_type")))]
    "item-edges"
    [([id title] (card id title {}))
     ([id title opts]
      (let [{:as opts :keys [after edges]} (update-keys opts @#'vis.ui/field-key)
            result (@#'vis.ui/expand-edges after edges)
            opts (cond-> (dissoc opts :after)
                   (some? after) (assoc :edges (when (seq result) result)))]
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
  (let [var-name (symbol (last (str/split name #"\.")))
        arities (if template
                  (let [forms (or (get templates template)
                                  (throw (ex-info "Unknown builder template." {:name name :template template})))]
                    (walk/postwalk-replace {'$placement (get-in row ["fixed" "placement"])} forms))
                  (local-arities row))]
    (list* 'defn var-name doc arities)))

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
                   (list 'def (with-meta 'source-rules {:private true})
                         (into {} (map #(vector % (select-keys (source-rule %) ["url_pattern" "probe_bytes"])))
                               ["picture" "media"]))
                   (list 'def (with-meta 'source-text {:private true}) (source-text))
                   (list 'def (with-meta 'arrow-plan {:private true}) (source-plan "arrows"))
                   source-plan-form
                   (list 'def (with-meta 'declaration-errors {:private true})
                         (let [errors (get (document/schema-document "view") "x-vis-declaration-errors")]
                           {"live_view" (select-keys (get errors "live_view") ["header"])
                            "canvas_card" (get errors "canvas_card")}))]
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
