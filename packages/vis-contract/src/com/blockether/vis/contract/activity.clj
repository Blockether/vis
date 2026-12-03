(ns com.blockether.vis.contract.activity
  "Activity vocabulary, declarations and lossless history pages. Lifecycle stays in the engine."
  (:require [clojure.string :as str]
            [com.blockether.vis.contract.document :as document]
            [com.blockether.vis.contract.wire :as wire])
  (:import [java.nio.charset StandardCharsets]))

(def ^:private schema (document/schema-document "activity"))

(def presenters (set (map keyword (get-in schema ["$defs" "presenter" "enum"]))))

(def page-row-limit
  (get-in schema ["$defs" "projection" "properties" "history" "x-vis-max-page-rows"]))

(def page-byte-target
  (get-in schema ["$defs" "projection" "properties" "history" "x-vis-page-target-bytes"]))

(def resource-limit (get-in schema ["$defs" "row" "properties" "resources" "maxItems"]))

(def summary-byte-limit
  (get-in schema ["$defs" "section" "properties" "summary" "x-vis-max-bytes"]))

(def detail-byte-limit
  (get-in schema ["$defs" "evidence" "oneOf" 0 "properties" "text" "x-vis-truncate-bytes"]))

(def event-byte-limit (get-in schema ["$defs" "projection" "x-vis-max-event-bytes"]))

(def diff-line-byte-limit
  (get-in schema ["$defs" "diff_line" "properties" "text" "x-vis-truncate-bytes"]))

(defn valid-handle-id?
  "Opaque, bounded identity for receipts belonging to one live operation."
  [value]
  (and (document/valid-json? "activity" "handle_id" value)
       (<= (alength (.getBytes ^String value StandardCharsets/UTF_8))
           (long (get-in schema ["$defs" "handle_id" "x-vis-max-bytes"])))
       (not-any? #(or (< (int %) 32) (contains? #{127 8232 8233} (int %))) value)))

(defn- presentation-bounds?
  "The limits of a wire `value` that the presentation schema cannot express."
  [value]
  (let [sections
        (cons value (get value "sections"))

        blocks
        (mapcat #(get % "content") sections)

        bytes
        #(alength (.getBytes ^String % StandardCharsets/UTF_8))]

    (and (or (not (contains? value "handle_id")) (valid-handle-id? (get value "handle_id")))
         (every? #(<= (long (bytes %)) (long summary-byte-limit))
                 (concat (mapcat #(map % ["headline" "summary"]) sections)
                         (keep value ["outcome" "aside"])))
         (every? (fn [block]
                   (case (get block "type")
                     "progress"
                     (or (nil? (get block "value"))
                         (<= (double (get block "value")) (double (get block "total"))))

                     "table"
                     (and (every? #(= (count %) (count (get block "columns"))) (get block "rows"))
                          (let [paths (get block "paths")]
                            (or (nil? paths) (= (count paths) (count (get block "rows"))))))

                     "tally"
                     (or (nil? (get block "total"))
                         (<= (long (reduce + (map #(get % "count") (get block "segments"))))
                             (long (get block "total"))))

                     "code"
                     (let [start (long (get block "start_line" 1))
                           end (+ start 1 (count (filter #{\newline} (get block "text"))))]
                       (every? #(< (dec start) (long %) end) (get block "marks")))

                     true))
                 blocks))))

(defn fallback-object?
  "True when text can be sent as the fallback object."
  [text]
  (document/valid-json? "activity" "fallback/properties/object" text))

(defn valid-presentation?
  "Admit complete content and non-nested sections with brief headlines and summaries."
  [value]
  (let [value (wire/->wire value)]
    (and (document/valid-json? "activity" "presentation" value) (presentation-bounds? value))))

(defn- projection-bounds?
  "The limits of a wire projection that the projection schema cannot express. The schema
   already checked every row presentation, so only their bounds run here."
  [value]
  (let [children
        #(get % "children")

        rows
        (mapcat #(tree-seq (comp seq children) children %) (get value "rows"))

        ids
        (map #(get % "id") rows)]

    (and (= (count ids) (count (set ids)))
         (every? #(or (not (contains? % "handle_id")) (valid-handle-id? (get % "handle_id"))) rows)
         (every? #(or (not (contains? % "presentation"))
                      (presentation-bounds? (get % "presentation")))
                 rows)
         (or (nil? (get value "history"))
             (and (<= (count (filter #(empty? (children %)) rows)) (long page-row-limit))
                  (or (<= (count (filter #(empty? (children %)) rows)) 1)
                      (<= (alength (.getBytes ^String (wire/json-str value) StandardCharsets/UTF_8))
                          (long page-byte-target))))))))

(defn valid-projection?
  "Admit lossless projections; one indivisible invocation may exceed the page byte target."
  [value]
  (and (document/valid? "activity" "projection" value) (projection-bounds? (wire/->wire value))))

(defn from-wire
  "Valid projection in engine spelling, or nil. Never accepts retired owner/view keys."
  [value]
  ;; Perf pass 2026-10-31: one schema check, not three. Before, restoring 922 activities
  ;; of one session spent 760 ms here.
  (when (and (document/valid-json? "activity" "projection" value) (projection-bounds? value))
    (wire/->engine value)))

(defn- first-invocation-id
  [row]
  (:id (if (and (seq (:children row)) (or (:handle-id row) (= "bash" (:operation row))))
         (first (:children row))
         row)))

(defn argument-groups
  "Group exact operation and argument-key pairs within one block. Missing keys stay
   separate; displayed summaries never prove equality. Preserve all invocation evidence."
  [rows]
  (let [ordered
        (sort-by :sequence rows)

        group-key
        (fn [row]
          (if-let [key (:argument-key row)]
            [:arguments (:operation row) key]
            [:row (:id row)]))

        grouped
        (group-by group-key ordered)]

    (mapv (fn [key]
            (let [members (get grouped key)]
              {:id (first-invocation-id (first members)) :rows members}))
          (distinct (map group-key ordered)))))

(defn operation-label
  "Canonical label for a known operation; otherwise the first nonblank presentation
   headline among `rows` in the order given, falling back to the operation name."
  [operation rows]
  (or (get-in schema ["$defs" "row" "properties" "operation" "x-vis-group-labels" operation])
      (first (remove str/blank? (map (comp :headline :presentation) rows)))
      operation))

(defn- group-operation
  "The operation that names the group of `row`. A read of or an input to a command is a
   row of that command, so each row of the Bash presenter is in the group of `bash`."
  [row]
  (if (= "bash" (some-> (:presenter row) name)) "bash" (:operation row)))

(defn operation-groups
  "One group per operation across the block, ordered by first entry, labelled by
   `operation-label` in invocation order. Each row of the Bash presenter is in the group
   of `bash`; other rows group by exact operation. Preserve member order and shell
   evidence, with the first invocation as disclosure identity."
  [rows]
  (let [ordered
        (sort-by :sequence rows)

        grouped
        (group-by group-operation ordered)]

    (mapv (fn [operation]
            (let [members (get grouped operation)]
              {:id (first-invocation-id (first members))
               :label (operation-label operation members)
               :rows members}))
          (distinct (map group-operation ordered)))))

(defn- content-copy-text
  [{:keys [type text columns rows label value total attachment-id command lines omitted-lines
           segments steps badges]}]
  (case (name type)
    "tally"
    (str (str/join " · " (map #(str (:count %) " " (:label %)) segments))
         (when total (str " (" (reduce + (map :count segments)) " of " total ")")))

    "compare"
    (str/join "\n" (map #(str (:label %) ": " (:text %)) rows))

    "steps"
    (str/join "\n" (map #(str (:label %) ": " (name (:tone % "idle")) (when (:detail %) (str " · " (:detail %))))
                        steps))

    "badge"
    (str/join " · " (map :label badges))

    "table"
    (str/join "\n" (map #(str/join "\t" %) (cons columns rows)))

    "progress"
    (str label (when (some? value) (str ": " value "/" total)))

    "terminal"
    (str/join "\n"
              (concat [(str "$ " (str/join " " command))]
                      (when (pos? (long (or omitted-lines 0)))
                        [(str "… " omitted-lines " earlier lines")])
                      (map :text lines)))

    (or text (str (name type) ": " label " (" attachment-id ")"))))

(defn- row-copy-text
  [{:keys [operation state duration-ms summary result-summary error-summary resources evidence
           presentation is-truncated children]} depth]
  (let [indent
        (apply str (repeat depth "  "))

        detail
        (fn [text]
          (when-not (str/blank? text) (map #(str indent "  " %) (str/split text #"\n" -1))))

        evidence-text
        (fn [{:keys [kind text lines is-truncated is-redacted]}]
          (str/join "\n"
                    (concat [(str (name kind) ":\n" text)]
                            (when (= "diff" (name kind))
                              (concat (map (fn [{:keys [kind text]}]
                                             (str (case (name kind)
                                                    "addition"
                                                    "+"

                                                    "deletion"
                                                    "-"

                                                    "context"
                                                    " "

                                                    "")
                                                  text))
                                           lines)
                                      (when is-truncated ["Diff truncated"])
                                      (when is-redacted ["Diff redacted"]))))))

        sections
        (when presentation (cons presentation (:sections presentation)))

        details
        (concat [summary (when result-summary (str "Result: " result-summary))
                 (when error-summary (str "Error: " error-summary))]
                (map #(str (name (:type %)) ": " (:id %)) resources)
                (map evidence-text evidence)
                (mapcat (fn [{:keys [trail headline summary aside outcome content]}]
                          (concat [(str/join " › " (concat trail [headline])) summary aside
                                   (when outcome (str "→ " outcome))]
                                  (map content-copy-text content)))
                        sections)
                (when is-truncated ["Details truncated"]))]

    (str/join "\n"
              (concat [(str indent
                            operation
                            " [" (name state)
                            "]" (when (some? duration-ms) (str " (" duration-ms "ms)")))]
                      (mapcat detail details)
                      (mapcat #(vector "" (row-copy-text % (inc depth)))
                              (sort-by :sequence children))))))

(defn copy-text
  "Copy retained invocations from an engine-spelled projection, independent of grouping,
   disclosure and viewport. Include bounded evidence, never identity keys."
  [{:keys [rows]}]
  (str/join "\n\n" (concat ["ACTIVITY"] (map #(row-copy-text % 0) (sort-by :sequence rows)))))

;; A stream of `block.activity` events sends a form's receipt whole once. Each later
;; event of that form carries `row_ids`, every row id in order, and only the rows that
;; changed since the previous event of that form on the same stream. Both sides keep
;; the state per connection, so a reconnect starts again with whole receipts.

(def ^:private stream-form-limit
  "Forms one stream remembers. Past it the state resets and the next receipts go whole.
   Both sides apply the same rule to the same events, so their states reset together."
  256)

(defn- stream-form-key
  [event]
  [(get event "session_id") (get event "turn_id") (get event "iteration") (get event "form_index")])

(defn- forget-ended-turn
  "Drop the remembered forms of a turn that a terminal `event` ends."
  [forms event terminal-types]
  (if (contains? terminal-types (get event "type"))
    (let [turn [(get event "session_id") (get event "turn_id")]]
      (into {} (remove #(= turn (subvec (key %) 0 2))) forms))
    forms))

(defn- stream-rows
  "Row id -> row of a receipt with distinct string ids, or nil."
  [activity]
  (let [rows
        (get activity "rows")

        ids
        (map #(get % "id") rows)]

    (when (and (sequential? rows) (every? string? ids) (apply distinct? "" ids))
      (zipmap ids rows))))

(defn encode-stream-event
  "`[forms event]` for one outbound event. `forms` is this stream's state, initially
   `{}`. A receipt of a form the stream already sent keeps only the rows that changed
   and gains `row_ids`. `terminal-types` are the event types that end a turn."
  [forms event terminal-types]
  (let [activity (get event "activity")]
    (if (and (= "block.activity" (get event "type")) (map? activity))
      (let [form (stream-form-key event)
            rows (stream-rows activity)
            sent (get forms form)
            forms (if rows
                    (assoc (if (>= (count forms) (long stream-form-limit)) {} forms) form rows)
                    (dissoc forms form))]

        [forms
         (if (and rows sent)
           (assoc event
             "activity" (assoc activity
                          "rows" (filterv #(not= % (get sent (get % "id"))) (get activity "rows")))
             "row_ids" (mapv #(get % "id") (get activity "rows")))
           event)])
      [(forget-ended-turn forms event terminal-types) event])))

(defn decode-stream-event
  "`[forms event]` for one inbound event, the inverse of [[encode-stream-event]]: a
   receipt with `row_ids` becomes the whole receipt again, without `row_ids`. A row id
   that this stream never received is left out."
  [forms event terminal-types]
  (let [activity (get event "activity")]
    (if (and (= "block.activity" (get event "type")) (map? activity))
      (let [form (stream-form-key event)
            row-ids (get event "row_ids")
            changed (stream-rows activity)
            event (if (and (sequential? row-ids) changed)
                    (let [known (merge (get forms form) changed)]
                      (-> event
                          (dissoc "row_ids")
                          (assoc-in ["activity" "rows"] (into [] (keep known) row-ids))))
                    event)
            rows (stream-rows (get event "activity"))]

        [(if rows
           (assoc (if (>= (count forms) (long stream-form-limit)) {} forms) form rows)
           (dissoc forms form)) event])
      [(forget-ended-turn forms event terminal-types) event])))
