(ns com.blockether.vis.internal.runtime.guest-ui
  "Build guest UI source and inspect media on the host."
  (:require [charred.api :as json]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [com.blockether.vis.contract.document :as document]
            [com.blockether.vis.contract.view :as view]
            [com.blockether.vis.contract.wire :as wire]
            [com.blockether.vis.internal.runtime.guest-access :as access]
            [com.blockether.vis.internal.runtime.guest-descriptor :as guest-descriptor])
  (:import [java.nio.channels Channels SeekableByteChannel]
           [java.util Base64]))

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

(defn- read-guest-source
  [name]
  (slurp (io/resource (str "com/blockether/vis/internal/runtime/" name)) :encoding "UTF-8"))

(defmacro ^:private guest-source [name] (read-guest-source name))

(defmacro ^:private define-source-plan []
  (binding [*read-eval* false]
    (read-string (read-guest-source "guest_ui_plan.clj.txt"))))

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

(defn- read-media-path!
  [environment path limit probe?]
  (access/with-regular-file environment
                            path
                            "file-read"
                            (fn [{:keys [^SeekableByteChannel channel verify!]}]
                              (let [data (.readNBytes (Channels/newInputStream channel)
                                                      (int (if probe? limit (inc limit))))]
                                (verify!)
                                data))))

(defn session-media-reply
  "Read media fields with the confined path access of the active session."
  [environment rule request]
  (media-reply rule request (partial read-media-path! environment)))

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

(defn- builder-defaults
  []
  (into {}
        (keep (fn [[shape {:strs [required properties]}]]
                (let [defaults (into {}
                                     (keep (fn [field]
                                             (when-let [entry (find (get properties field) "default")]
                                               [field (val entry)])))
                                     required)]
                  (when (seq defaults) [shape defaults]))))
        (definitions)))

(def ^:private source
  (delay
    (let [errors (get (document/schema-document "view") "x-vis-declaration-errors")
          data {"item_defaults" (builder-defaults)
                "node_bounds" (bounds)
                "source_rules" (into {} (map #(vector % (select-keys (source-rule %) ["url_pattern" "probe_bytes"])))
                                     ["picture" "media"])
                "source_text" (source-text)
                "arrow_plan" (source-plan "arrows")
                "declaration_errors" {"live_view" (select-keys (get errors "live_view") ["header"])
                                      "canvas_card" (get errors "canvas_card")}
                "builders" (documented-builders :clojure)}
          literal (json/write-json-str (wire/json-str data) :escape-slash false)]
      (str (guest-source "guest_ui_ns.clj.txt")
           "(def ^:private sdk-data ((if (find-ns 'cheshire.core) "
           "(resolve 'cheshire.core/parse-string) (requiring-resolve 'charred.api/read-json)) " literal "))\n"
           (guest-source "guest_ui_plan.clj.txt")
           (guest-source "guest_ui_builders.clj.txt")))))

(defn clojure-source "Return the Babashka source and its JSON schema data." [] @source)
