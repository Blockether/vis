(ns com.blockether.vis.internal.runtime.guest-ui-python
  "Build the typed Python UI module from the view schema."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [com.blockether.vis.contract.document :as document]
            [com.blockether.vis.contract.wire :as wire]
            [com.blockether.vis.internal.runtime.guest-ui :as ui]))

(defn- row-schema
  [{:strs [type shape]}]
  (if type
    (some #(when (= type (get-in % ["properties" "type" "const"])) %) (ui/components))
    (get (ui/definitions) shape)))

(defn- resolved-schema
  [schema]
  (if-let [ref (get schema "$ref")]
    (let [[_ file path] (re-matches #"(?:(.*)\.json)?#/(.*)" ref)]
      (recur (get-in (document/schema-document (or file "view")) (str/split path #"/"))))
    schema))

(defn- python-value
  [value]
  (cond (nil? value) "None"
        (true? value) "True"
        (false? value) "False"
        :else (wire/json-str value)))

(defn- field-type
  [rule literal?]
  (let [{:strs [type enum oneOf]}
        (resolved-schema rule)

        values
        (or enum (not-empty (keep #(get % "const") oneOf)))]

    (if literal?
      (str "Literal[" (str/join ", " (map python-value values)) "]")
      (case type
        "string"
        "str"

        "integer"
        "int"

        "number"
        "float"

        "boolean"
        "bool"

        (if (and (seq values) (every? string? values))
          "str"
          (throw (ex-info "No Python type for the field." {:rule rule})))))))

(defn- type-source
  [mode rule]
  (if (str/ends-with? mode "?")
    (str (type-source (subs mode 0 (dec (count mode))) rule) " | None")
    (let [[outer inner] (str/split mode #":" 2)]
      (case outer
        "field"
        (field-type rule false)

        "literal"
        (field-type rule true)

        "text"
        "str"

        "integer"
        "int"

        "number"
        "float"

        "boolean"
        "bool"

        "any"
        "object"

        "json-input"
        "JSONInput"

        "json-value"
        "JSONValue"

        "media-input"
        "_MediaInput"

        "media-or-map"
        "_MediaInput | Mapping[str, JSONValue]"

        "byte-sequence"
        "bytes | bytearray | memoryview | Sequence[int]"

        "canvas-after"
        "_CanvasAfter"

        "canvas-card-options"
        "Unpack[CanvasCardFields]"

        "canvas-value"
        "CanvasValue"

        "object-dict"
        "dict[str, object]"

        "surface-dict"
        "dict[str, str | bool]"

        "map"
        "Mapping[str, object]"

        "json-map"
        "Mapping[str, JSONValue]"

        "json-dict"
        "dict[str, JSONValue]"

        "choice"
        "str | Mapping[str, JSONValue]"

        "child"
        "str | Mapping[str, object]"

        "board-issue-options"
        "Unpack[BoardIssueFields]"

        "canvas-item-options"
        "Unpack[CanvasItemOptions]"

        "iterable"
        (str "Iterable[" (type-source inner rule) "]")

        "sequence"
        (str "Sequence[" (type-source inner rule) "]")))))

(defn- parameter
  [{:strs [fields] :as row} kind [arg mode & extra]]
  (let [info
        (when (map? (last extra)) (last extra))

        default
        (if info (butlast extra) extra)

        field
        (get info "field" arg)

        rule
        (or (get-in (row-schema row) ["properties" field])
            (when (= field "icon") (get (ui/definitions) "command_icon")))

        shape
        (type-source mode rule)

        descriptor
        (some #(when (= field (get % "field")) %) fields)

        coerce
        (or (get info "coerce") (get descriptor "coerce") (get-in row ["option_coercions" field]))

        prefix
        (case kind
          "rest"
          "*"

          "options"
          "**"

          "")]

    {:arg arg
     :field field
     :coerce coerce
     :optional? (str/ends-with? mode "?")
     :text
     (str prefix arg ": " shape (when (seq default) (str " = " (python-value (first default)))))}))

(defn- params [row kind] (mapv #(parameter row kind %) (get-in row ["python_call" kind])))

(defn- fn-name
  [{:strs [name]}]
  (case name
    "vis.ui.select.option"
    "_ui_option"

    "vis.ui.toggle.option"
    "_toggle_option"

    "vis.ui.app.shortcut"
    "_ui_shortcut"

    (str "_ui_" (str/replace (subs name 7) "." "_"))))

(defn- comma-list
  [prefix items suffix]
  (let [line
        (str prefix (str/join ", " items) suffix)

        indent
        (re-find #"^ *" prefix)]

    (if (<= (count line) 88)
      line
      (str prefix "\n" (str/join "\n" (map #(str indent "    " % ",") items)) "\n" indent suffix))))

(defn- parameter-list
  [row]
  (let [positionals
        (params row "positional")

        rest
        (params row "rest")

        keywords
        (params row "keyword")

        options
        (params row "options")]

    (concat (map :text positionals)
            (map :text rest)
            (when (and (seq keywords) (empty? rest)) ["*"])
            (map :text keywords)
            (map :text options))))

(defn- text-lines
  [text]
  (->> (str/split (str/replace text #"\s*\n\s*" " ") #" +")
       (reduce (fn [lines word]
                 (let [line (peek lines)]
                   (if (<= (+ (count line) (count word) 1) 78)
                     (conj (pop lines) (if (empty? line) word (str line " " word)))
                     (conj lines word))))
               [""])))

(defn- doc-source
  [text]
  (let [paragraphs
        (str/split text #"\n\n")

        lines
        (mapcat #(cons "" (text-lines %)) paragraphs)]

    (if (and (= 2 (count lines)) (<= (count (second lines)) 78))
      (str "    \"\"\"" (second lines) "\"\"\"")
      (str "    \"\"\""
           (second lines)
           (apply str (map #(str "\n" (when (seq %) (str "    " %))) (drop 2 lines)))
           "\n    \"\"\""))))

(defn- member
  [{:keys [arg field coerce optional?]}]
  (let [coerce
        (or coerce "as-given")

        value
        (case coerce
          "string"
          (str "str(" arg ")")

          "boolean"
          (str "bool(" arg ")")

          "vector"
          (str "list(" arg ")")

          "vector-or-empty"
          (str "list(" arg " or [])")

          "canvas-list"
          (str "_vis.ui._canvas_list(" arg ", " (python-value arg) ")")

          "canvas-list-or-empty"
          (str "[] if " arg " is None else _vis.ui._canvas_list(" arg ", " (python-value arg) ")")

          "toggle-options"
          (str "_vis.ui._checked_toggle_options(" arg ")")

          "cells"
          (str "[_vis.ui._cell(cell) for cell in " arg "]")

          "as-given"
          arg)]

    [field
     (if (and optional? (#{"vector" "canvas-list"} coerce))
       (str "None if " arg " is None else " value)
       value)]))

(defn- spec-arg
  [row]
  (some-> (first (params row "options"))
          :arg))

(defn- check-source
  [row check]
  (case check
    "command-icon"
    (when (spec-arg row) "    _vis.ui._command_icon(spec.get(\"icon\"))")

    "flex-direction"
    "    _vis.ui._check_flex_direction(direction, is_wrapping, justify)"

    "button-variant"
    "    _vis.ui._check_button_variant(node_id, variant)"

    "timeline-lanes"
    "    lanes = _vis.ui._checked_timeline_lanes(node_id, lanes)"

    "table-columns"
    "    _vis.ui._check_table_columns(node_id, columns)"

    nil))

(defn- map-argument
  [indent spec fields]
  (if spec
    (if (empty? fields)
      spec
      (let [args (into [spec]
                       (map (fn [[field value]]
                              (str field "=" value)))
                       fields)]
        (if (and (= 1 (count fields)) (< (count (first (next args))) 39))
          (str "dict(" (str/join ", " args) ")")
          (str "dict(\n"
               (str/join "\n"
                         (map (fn [item]
                                (let [prefix (str indent "    ")]
                                  (str prefix
                                       (if (and (> (+ (count prefix) (count item) 1) 88)
                                                (str/includes? item " if "))
                                         (str/replace item #" (if|else) " (str "\n" prefix "$1 "))
                                         item)
                                       ",")))
                              args))
               "\n"
               indent
               ")"))))
    (let [items (mapv (fn [[k v]]
                        (str (python-value k) ": " v))
                      fields)]
      (comma-list "{" items "}"))))

(defn- call-result
  [prefix args]
  (let [end (last args)]
    (if (and (string? end) (str/includes? end "\n"))
      (str prefix
           "\n"
           (apply str (map #(str "        " % ",\n") (butlast args)))
           "        "
           end
           ",\n    )")
      (comma-list prefix args ")"))))

(defn- local-fields
  [row parameters]
  (->> parameters
       (mapv (fn [{:keys [field arg] :as parameter}]
               (if (and (= field "icon") (some #{"command-icon"} (get row "checks")))
                 [field (str "_vis.ui._command_icon(" arg ")")]
                 (member parameter))))))

(defn- simple-body
  [{:strs [type copy_id shape] :as row}]
  (let [[primary & positionals]
        (params row "positional")

        spec
        (spec-arg row)

        fields
        (local-fields row (concat positionals (params row "keyword")))

        target
        (cond (seq copy_id) "_node"
              type "_live_node"
              :else "_live_item")

        args
        (cond-> []
          type
          (conj (python-value type))

          true
          (conj (:arg primary)))

        checks
        (keep #(check-source row %) (get row "checks"))

        checked?
        (some #{"live-node" "canvas-node"} (get row "checks"))

        collection
        (map-argument "        " spec fields)

        prefix
        (str (if checked? "    node = " "    return ") "_vis.ui." target "(")]

    (str/join "\n"
              (concat checks
                      (when (and (= shape "board_issue") (get-in row ["option_coercions" "labels"]))
                        ["    if (labels := spec.get(\"labels\")) is not None:"
                         "        spec[\"labels\"] = [str(one) for one in labels]"])
                      (when (and (seq copy_id) (seq fields))
                        (case type
                          "datetime"
                          ["    if mode is not None:" "        spec[\"mode\"] = mode"]

                          "select"
                          ["    spec[\"options\"] = list(options)"
                           "    if is_multiple is not False:"
                           "        spec[\"is_multiple\"] = is_multiple"]

                          "toggle"
                          ["    spec[\"options\"] = _vis.ui._checked_toggle_options(options)"
                           "    spec[\"is_multiple\"] = is_multiple"]))
                      [(if (= shape "diff_preview")
                         "    return {\"path\": str(path), \"node\": node}"
                         (call-result prefix (conj args (if (seq copy_id) spec collection))))]
                      (when checked?
                        [(if (= type "canvas")
                           "    return _vis.ui._check_canvas_node(node)"
                           "    return _vis.ui._check_live_node(node)")])))))

(defn- container-body
  [{:strs [type] :as row}]
  (let [[primary text]
        (params row "positional")

        args
        (concat [(python-value type) (:arg (first (params row "rest")))]
                (when primary [(str "id=" (:arg primary))])
                (map (fn [[field value]]
                       (str field "=" value))
                     (local-fields row (concat (when text [text]) (params row "keyword")))))

        checks
        (keep #(check-source row %) (get row "checks"))]

    (str/join "\n" (concat checks [(comma-list "    return _vis.ui._container(" args ")")]))))

(defn- form-or-live-body
  [{:strs [type defaults]}]
  (str "    growth = {} if is_growing is None else {\"is_growing\": is_growing}\n"
       "    if live_text is not None:\n"
       (if (contains? defaults "level")
         (str "        return _vis.ui._live_node(\n"
              "            " (python-value type)
              ",\n" "            text,\n"
              "            dict(spec, **growth, text=str(live_text), level=spec.get(\"level\", "
              (get defaults "level")
              ")),\n" "        )\n")
         (str "        return _vis.ui._live_node(\n"
              "            " (python-value type)
              ", text, dict(spec, **growth, text=str(live_text))\n" "        )\n"))
       "    if spec:\n"
       "        raise TypeError(\"live "
       type
       " options require both id and text\")\n"
       "    return {\"type\": "
       (python-value type)
       ", \"text\": str(text), **growth}"))

(defn- option-body
  [{:strs [checks defaults]}]
  (if (contains? defaults "label")
    (str "    option: dict[str, object] = {\n"
         "        \"value\": value,\n"
         "        \"label\": value if label is None else label,\n"
         "    }\n"
         (when (some #{"command-icon"} checks)
           "    if icon is not None:\n        option[\"icon\"] = _vis.ui._command_icon(icon)\n")
         "    return option")
    "    return {\"value\": value} if label is None else {\"value\": value, \"label\": label}"))

(defn- builder-body
  [{:strs [delegate fixed] :as row}]
  (if delegate
    (let [[primary text] (map :arg (params row "positional"))]
      (str "    return _vis.ui."
           (fn-name {"name" delegate})
           "("
           primary
           ", "
           text
           ", kind="
           (python-value (get fixed "kind"))
           ", **"
           (spec-arg row)
           ")"))
    (case (get-in row ["python_call" "form"])
      "container"
      (container-body row)

      "form-or-live"
      (form-or-live-body row)

      "option"
      (option-body row)

      "shortcut"
      "    return _vis.ui._checked_shortcut(key, action, node_id=node_id, label=label)"

      "canvas-edge"
      "    return _vis.ui._checked_edge(source_id, spec)"

      "mesh"
      (str "    return {\n"
           "        \"id\": str(mesh_id),\n"
           "        \"vertices\": [[float(x), float(y), float(z)] for x, y, z in vertices],\n"
           "        \"faces\": [[int(a), int(b), int(c)] for a, b, c in faces],\n" "    }")

      (simple-body row))))

(defn- assembly-expr
  [row value]
  (cond (and (string? value) (str/starts-with? value "$"))
        (subs value 1)

        (and (map? value) (contains? value "fixed"))
        (python-value (get-in row ["fixed" (get value "fixed")]))

        (and (map? value) (contains? value "string"))
        (str "str(" (assembly-expr row (get value "string")) ")")

        (and (map? value) (contains? value "list"))
        (str "list(" (assembly-expr row (get value "list")) ")")

        (and (map? value) (contains? value "map"))
        (str "{"
             (str/join ", " (map (fn [[key operand]]
                                  (let [source (assembly-expr row operand)]
                                    (if (= key "**")
                                      (str "**" source)
                                      (str (python-value key) ": " source))))
                                (get value "map")))
             "}")

        (map? value)
        (throw (ex-info "Unknown builder assembly operand."
                        {:name (get row "name") :operand value}))

        :else (python-value value)))

(defn- assembly-lines
  [row last? [binding op & args]]
  (let [expr
        #(assembly-expr row %)

        [a b c d]
        (map expr args)

        prefix
        (cond last? "    return " (seq binding) (str "    " binding " = ") :else "    ")]
    (case op
      "request_fields"
      [(str "    " binding ": dict[str, Any] = {str(k): v for k, v in " a ".items()}")
       (let [head (str "    " binding ".update(")
             line (str head b ")")]
         (if (<= (count line) 88) line (str head "\n        " b "\n    )")))]

      "put_text"
      (mapcat (fn [[field value]]
                [(str "    if " (expr value) " is not None:")
                 (str "        " a "[" (python-value field) "] = str(" (expr value) ")")])
              (get (second args) "map"))

      "put_shortcuts"
      [(str "    if " c " is not None:")
       (str "        " a "[" b "] = _vis.ui._shortcut_list(" c ")")]

      "put_mapping"
      [(str "    if " c " is not None:")
       (str "        " a "[" b "] = _ops.checked_mapping(" b ", " c ", " d ")")]

      "live_node"
      [(comma-list (str prefix "_vis.ui._live_node(") [a b c] ")")]

      (if (str/starts-with? op "$")
        [(str prefix (expr op))]
        (do (when-not (get-in (document/schema-document "view") ["x-vis-builder-assembly" "operations" op])
              (throw (ex-info "Unknown builder assembly operation."
                              {:name (get row "name") :operation op})))
            [(comma-list (str prefix "_ops." op "(") (map expr args) ")")])))))

(defn- assembly-body
  [row steps]
  (str/join "\n" (mapcat (fn [index step]
                           (assembly-lines row (= index (dec (count steps))) step))
                         (range) steps)))

(defn- builder-source
  [{:strs [name doc delegate python_call] :as row}]
  (let [returns (cond (get python_call "returns") (type-source (get python_call "returns") nil)
                      (or delegate (= name "vis.ui.canvas.edge")) "CanvasValue"
                      :else "dict[str, Any]")]
    (str (comma-list (str "def " (fn-name row) "(") (parameter-list row) (str ") -> " returns ":"))
         "\n" (doc-source doc)
         "\n" (if-let [steps (get python_call "assembly")]
                  (assembly-body row steps)
                  (builder-body row)))))

(defn python-source
  "Return the Python module with the typed UI builders."
  []
  (let [rows (ui/documented-builders :python)]
    (str "\"\"\"Generated UI builders. Do not edit.\n\n"
         "These builders come from `vis-contract/schema/view.json`.\n"
         "Run `guest-ui-python-test/regenerate!` to write this file again.\n"
         "\"\"\"\n\n"
         "from __future__ import annotations\n\n"
         "from collections.abc import Iterable, Mapping, Sequence\n"
         "from typing import Any, Literal, Unpack\n\n"
         "import blockether.vis as _vis\n"
         "from blockether.vis import _ui_runtime as _ops\n"
         "from blockether.vis._ui_types import (\n"
         "    BoardIssueFields,\n    CanvasCardFields,\n    CanvasItemOptions,\n    CanvasValue,\n"
         "    _CanvasAfter,\n    _MediaInput,\n)\n"
         "from blockether.vis._wire import JSONInput, JSONValue\n\n"
         "\n"
         (str/join "\n\n\n" (map builder-source rows))
         "\n")))

(defn regenerate!
  "Write the generated Python builders to the SDK source tree."
  []
  (spit (io/file "packages/vis-agent/src/blockether/vis/_ui_generated.py") (python-source)))
