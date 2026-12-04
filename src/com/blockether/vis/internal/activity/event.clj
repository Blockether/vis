(ns com.blockether.vis.internal.activity.event
  "Bounded, ownerless lifecycle events for host-observed tool invocations.

   Events are presentation input, never operation control. Construction redacts
   before measuring, collectors reject broken lifecycle order, and a sink failure
   must never change the value or exception the Python caller observes."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [com.blockether.vis.contract.activity :as contract]
            [com.blockether.vis.internal.activity.presenter :as presenter]
            [com.blockether.vis.contract.wire :as wire]
            [com.blockether.vis.internal.paths :as paths]
            [com.blockether.vis.internal.util :as util]
            [taoensso.telemere :as tel])
  (:import [java.io File]
           [java.nio.charset StandardCharsets]
           [java.util UUID]
           [java.util.concurrent.atomic AtomicLong]))

(def max-event-bytes contract/event-byte-limit)

(def max-summary-bytes contract/summary-byte-limit)

(def max-detail-bytes contract/detail-byte-limit)

(def max-resources contract/resource-limit)

(def max-diff-line-bytes contract/diff-line-byte-limit)

(def ^:private max-summary-nodes 128)

(defn- callback-envelope?
  [value]
  (and (map? value)
       (= 1 (count value))
       (or (string? (get value "__vis_callable__")) (string? (get value "__vis_callback__")))))

(defn utf8-bytes ^long [x] (long (alength (.getBytes (str x) StandardCharsets/UTF_8))))

(defn bounded-text
  "UTF-8 truncate text to at most `limit` bytes, appending an omission marker.

   ONE cut, on a code-point boundary, over a prefix of at most `limit`
   CHARACTERS — UTF-8 spends at least one byte per character, so nothing past
   that prefix can survive the limit anyway. The walk this replaced moved the cut
   down ONE character at a time, re-`subs`ing and re-encoding the WHOLE string on
   every pass: quadratic, and event construction runs on the CALLING thread with
   no interrupt point in it, so one tool result carrying a 3.2 MB single line (a
   minified JSON blob under `cat`/`grep`) burned an hour of CPU — the block's
   timeout fired while that thread kept running and every later block queued
   behind it."
  [value limit]
  (let [s
        (str value)

        limit
        (long limit)

        char-count
        (long (count s))]

    ;; bytes >= chars in UTF-8, so a string longer than `limit` CHARS cannot fit
    ;; and never has to be encoded whole just to find that out.
    (if (and (<= char-count limit) (<= (utf8-bytes s) limit))
      s
      (let [marker
            "…"

            room
            (long (max 0 (- limit (utf8-bytes marker))))

            ^bytes head
            (.getBytes ^String (subs s 0 (int (min char-count room))) StandardCharsets/UTF_8)

            head-len
            (long (alength head))

            ;; step back over any UTF-8 continuation byte (0b10xxxxxx) so the cut
            ;; lands between code points and never splits one into U+FFFD
            end
            (loop [i (long (min head-len room))]
              (cond (not (pos? i)) 0
                    (>= i head-len) head-len
                    (= 0x80 (bit-and 0xC0 (aget head (int i)))) (recur (dec i))
                    :else i))]

        (str (String. head 0 (int end) StandardCharsets/UTF_8) marker)))))

(defn- compact-presentation
  [workspace-root presentation]
  (let [compact
        #(paths/compact-path-text workspace-root %)

        block
        (fn [block]
          (case (get block "type")
            ("text" "heading")
            (update block "text" compact)

            "table"
            (update block
                    "rows"
                    #(mapv (fn [row]
                             (mapv compact row))
                           %))

            block))]

    (cond-> (-> presentation
                (update "headline" compact)
                (update "summary" compact)
                (update "content" #(mapv block %)))
      (contains? presentation "sections")
      (update "sections" #(mapv (partial compact-presentation workspace-root) %)))))

(defn- metric-key
  [k]
  (when (or (string? k) (and (ident? k) (nil? (namespace k)))) (str/replace (name k) "-" "_")))

(defn- secret-entry?
  [k v]
  (and (util/secret-key? k)
       (not (or (and (number? v)
                     (contains? #{"input_tokens" "input_cache_read_tokens"
                                  "input_cache_write_tokens" "input_regular_tokens"
                                  "output_reasoning_tokens" "output_tokens" "total_tokens"}
                                (metric-key k)))
                (and (= "tokens" (metric-key k))
                     (map? v)
                     (= 6 (count v))
                     (= #{"input" "cached" "uncached" "cache_created" "output" "reasoning"}
                        (into #{} (map metric-key) (keys v)))
                     (every? number? (vals v)))))))

(defn redact
  "Remove credential-bearing values recursively before summaries or sizes exist."
  [value]
  (cond (callback-envelope? value) "[CALLBACK]"
        (map? value) (into (empty value)
                           (map (fn [[k v]]
                                  [k (if (secret-entry? k v) "[REDACTED]" (redact v))]))
                           value)
        (vector? value) (mapv redact value)
        (set? value) (into #{} (map redact) value)
        (sequential? value) (mapv redact value)
        (string? value) (util/redact-secret-text value)
        :else value))

(defn- redact-result
  "Retain complete finite result data for authored presentations, without transport handles,
   under the JSON member names presenters read."
  [value]
  (cond (callback-envelope? value) "[CALLBACK]"
        (map? value)
        (into {}
              (map (fn [[k v]]
                     [(wire/wire-key k) (if (secret-entry? k v) "[REDACTED]" (redact-result v))]))
              (if (and (string? (get value "__vis_object__")) (map? (get value "__vis_attrs__")))
                (get value "__vis_attrs__")
                value))
        (coll? value) (mapv redact-result value)
        (string? value) (util/redact-secret-text value)
        :else value))

(defn- bounded-redact-result
  "Redact a bounded public view, unwrapping Python transport objects before rendering."
  ([value] (bounded-redact-result value max-detail-bytes))
  ([value text-limit]
   (let [remaining
         (volatile! max-summary-nodes)

         truncated?
         (volatile! false)

         omitted
         "…"]

     (letfn
       [(visit [x]
          (if-not (pos? (long @remaining))
            (do (vreset! truncated? true) omitted)
            (do
              (vswap! remaining #(unchecked-dec (long %)))
              (cond (callback-envelope? x) "[CALLBACK]"
                    (map? x) (loop [entries
                                    (seq (if (and (string? (get x "__vis_object__"))
                                                  (map? (get x "__vis_attrs__")))
                                           (get x "__vis_attrs__")
                                           x))

                                    result
                                    (transient {})]

                               (cond (nil? entries) (persistent! result)
                                     (not (pos? (long @remaining)))
                                     (do (vreset! truncated? true)
                                         (persistent! (assoc! result omitted "omitted")))
                                     :else (let [[k v] (first entries)]
                                             (recur (next entries)
                                                    (assoc! result
                                                            k
                                                            (if (secret-entry? k v)
                                                              "[REDACTED]"
                                                              (visit v)))))))
                    (or (vector? x) (set? x) (sequential? x))
                    (loop [items
                           (seq x)

                           result
                           (transient [])]

                      (cond (nil? items) (persistent! result)
                            (not (pos? (long @remaining))) (do (vreset! truncated? true)
                                                               (persistent! (conj! result omitted)))
                            :else (recur (next items) (conj! result (visit (first items))))))
                    (string? x) (let [public
                                      (util/redact-secret-text x)

                                      text
                                      (bounded-text public text-limit)]

                                  (when (not= public text) (vreset! truncated? true))
                                  text)
                    :else x))))]
       {:value (visit value) :is-truncated @truncated?}))))

(defn- bounded-rendered
  [rendered limit]
  (let [bounded (bounded-text rendered limit)]
    {:text bounded :is-truncated (not= rendered bounded)}))

(defn- result-json
  [value]
  (try (wire/json-str value)
       (catch clojure.lang.ExceptionInfo e
         (when-not (= :wire/key-collision (:type (ex-data e))) (throw e))
         nil)))

(defn- quoted-json-preview
  [json limit]
  (loop [low
         3

         high
         (- (long limit) 2)

         best
         (wire/json-str "…")]

    (if (> low high)
      best
      (let [room
            (quot (+ low high) 2)

            preview
            (wire/json-str (bounded-text json room))]

        (if (<= (utf8-bytes preview) (long limit))
          (recur (inc room) high preview)
          (recur low (dec room) best))))))

(defn- bounded-result-summary
  [result limit]
  (let [{:keys [value is-truncated]} (bounded-redact-result result)]
    (if (string? value)
      (update (bounded-rendered value limit) :is-truncated #(or % is-truncated))
      (if-let [json (result-json value)]
        (if (<= (utf8-bytes json) (long limit))
          {:text json :is-truncated is-truncated}
          ;; Keep the preview valid JSON even when the value does not fit.
          {:text (quoted-json-preview json limit) :is-truncated true})
        {:text (wire/json-str "…") :is-truncated true}))))

(defn- argument-key
  "A block-scoped opaque identity for complete, bounded portable arguments.
   Map order is irrelevant; sequence order and value types are not. Never use a
   redacted or truncated preview as equality evidence. The private salt and raw
   arguments stay out of events; opaque values and exhausted budgets do not group."
  [ctx args]
  (when-let [salt (:argument-salt ctx)]
    (let [nodes (volatile! max-summary-nodes)
          bytes (volatile! (long max-detail-bytes))
          unsupported (Object.)]

      (letfn
        [(word [s]
           (if (> (count s) (long @bytes))
             unsupported
             (let [size (utf8-bytes s)]
               (vswap! bytes #(- (long %) size))
               (if (neg? (long @bytes)) unsupported s))))
         (collect [xs]
           (loop [remaining (seq xs)
                  result []]

             (if-not remaining
               result
               (let [item (visit (first remaining))]
                 (if (identical? unsupported item)
                   unsupported
                   (recur (next remaining) (conj result item)))))))
         (scalar [tag s]
           (let [text (word s)]
             (if (identical? unsupported text) unsupported [tag text])))
         (visit [value]
           (vswap! nodes #(unchecked-dec (long %)))
           (cond (neg? (long @nodes)) unsupported
                 (nil? value) ["nil"]
                 (boolean? value) ["boolean" value]
                 (string? value) (scalar "string" value)
                 (keyword? value) (scalar "keyword" (wire/->wire value))
                 (integer? value) (scalar "integer" (str value))
                 (ratio? value) (scalar "ratio" (str value))
                 (decimal? value) (scalar "decimal" (str value))
                 (and (number? value) (Double/isFinite (double value)))
                 (scalar (if (instance? Float value) "float" "number") (wire/json-str value))
                 (or (callback-envelope? value)
                     (and (map? value) (contains? value "__vis_object__")))
                 unsupported
                 (map? value) (let [entries (collect value)]
                                (if (identical? unsupported entries)
                                  unsupported
                                  ["map" (vec (sort-by util/canonical-json entries))]))
                 (sequential? value)
                 (let [items (collect value)]
                   (if (identical? unsupported items) unsupported ["sequence" items]))
                 :else unsupported))]
        (let [value (visit (or args []))]
          (when-not (identical? unsupported value)
            (util/sha256-hex (str salt "\u0000" (util/canonical-json value)))))))))

(defn- read-key
  "Identify a complete cat path within this block, independently of the requested range."
  [ctx operation args]
  (let [path (first args)]
    (when (and (= :cat operation)
               (string? path)
               (not (str/blank? path))
               (not (str/includes? path "\u0000")))
      (argument-key ctx [path]))))

(defn context
  "Create one concurrency-safe counter context for a single block's tool calls.

   Ownerless by contract: the form this block becomes is the snapshot's only
   identity, so no evaluation, iteration or form coordinate is carried here."
  []
  {:invocation-counter (AtomicLong. 0)
   :event-counter (AtomicLong. 0)
   :argument-salt (str (UUID/randomUUID))})

(defn invocation
  "Allocate stable identity and wrapper-entry sequence from `ctx`."
  [ctx parent-id]
  (let [sequence (.incrementAndGet ^AtomicLong (:invocation-counter ctx))]
    (cond-> {:invocation-id (str (UUID/randomUUID)) :invocation-sequence sequence}
      parent-id
      (assoc :parent-invocation-id (str parent-id)))))

(defn- valid-id? [x] (try (UUID/fromString (str x)) true (catch Throwable _ false)))

(defn- accepted-presentation?
  "Whether the contract accepts `presentation`; a check that cannot finish refuses it.

   The bounds walk casts a tally count to `long`, so a count past `long` makes the check
   throw before the tool runs. An unchecked presentation is a refused presentation."
  [presentation]
  (try (true? (contract/valid-presentation? presentation)) (catch Exception _ false)))

(defn- kept-presentation
  "A presentation the contract accepts, else nil with one warning.

   A terminal event already drops a presentation the contract refuses, so a presenter
   bug costs the picture and never the call. The start phase follows the same rule; the
   rest of the event is still validated and a broken one is still rejected."
  [presentation]
  (when presentation
    (if (accepted-presentation? presentation)
      presentation
      (do (tel/log! {:level :warn
                     :id ::refused-presentation
                     :msg "Activity start presentation dropped: the contract refused it"})
          nil))))

(defn- settled-presentation
  "Keep the authored presentation only when the contract accepts it."
  [event]
  (if-let [presentation (kept-presentation (:presentation event))]
    (assoc event :presentation presentation)
    (dissoc event :presentation)))

(defn event-error
  "Nil for a valid event, otherwise the lifecycle contract violation."
  [event]
  (let [required
        [:invocation-id :invocation-sequence :event-sequence :operation :presenter :phase
         :observed-at]

        terminal?
        (= :terminal (:phase event))

        outcomes
        (select-keys event [:succeeded :failed :cancelled])]

    (cond (some #(not (contains? event %)) required) "missing required event field"
          (not (valid-id? (:invocation-id event))) "malformed invocation id"
          (and (:parent-invocation-id event) (not (valid-id? (:parent-invocation-id event))))
          "malformed parent invocation id"
          (and (contains? event :argument-key)
               (not (and (string? (:argument-key event))
                         (re-matches #"[0-9a-f]{64}" (:argument-key event)))))
          "malformed argument key"
          (and (contains? event :read-key)
               (not (and (string? (:read-key event))
                         (re-matches #"[0-9a-f]{64}" (:read-key event)))))
          "malformed read key"
          (and (contains? event :handle-id) (not (contract/valid-handle-id? (:handle-id event))))
          "invalid Activity handle id"
          (and (contains? event :show-start) (not (boolean? (:show-start event))))
          "start visibility must be boolean"
          (not (contains? #{:start :content :terminal} (:phase event))) "unknown lifecycle phase"
          (and terminal? (not= 1 (count outcomes))) "terminal must have exactly one outcome"
          (and (not terminal?) (seq outcomes)) "start cannot carry an outcome"
          (and terminal? (not (number? (:duration-ms event)))) "terminal requires duration"
          (and (:presentation event) (not (contract/valid-presentation? (:presentation event))))
          "invalid presentation"
          (> (utf8-bytes (wire/json-str (dissoc event :presentation))) (long max-event-bytes))
          (str "event exceeds " (quot (long max-event-bytes) 1024) " KiB")
          :else nil)))

(defn checked
  [event]
  (if-let [reason (event-error event)]
    (throw (ex-info (str "Invalid Activity event: " reason)
                    {:type :activity/invalid-event :reason reason :event event}))
    event))

(defn- heaviest-diff-body
  "Index of the diff evidence whose lines weigh the most, nil when none carries any."
  [diffs]
  (->> (map-indexed vector diffs)
       (filter (fn [[_ d]]
                 (seq (:lines d))))
       (sort-by (fn [[_ d]]
                  (- (utf8-bytes (wire/json-str (:lines d))))))
       ffirst))

(defn fit-event
  "Bound the diagnostic envelope to `max-event-bytes`, retaining authored presentation content.

   A patch is evidence, and half of one is worse than none: a reader who meets a hunk
   that stops mid-file cannot tell the cut from the change. So the ceiling that keeps a
   pathological payload out of SSE and `/poll` replay is paid in whole bodies - the file
   keeps its name, its counts and `:is-truncated` - never in a partial diff. Everything
   else except the complete authored presentation is bounded where it is built."
  [event]
  (loop [event event]
    (if (<= (utf8-bytes (wire/json-str (dissoc event :presentation))) (long max-event-bytes))
      event
      (if-let [idx (heaviest-diff-body (:diff-evidence event))]
        (recur (update-in event [:diff-evidence idx] assoc :lines [] :is-truncated true))
        (dissoc event :diff-evidence)))))

(defn collector
  "Create a strict lifecycle collector. `accept!` returns each accepted event."
  []
  (atom {:starts #{} :terminals #{}}))

(defn accept!
  "Validate and append one event, rejecting duplicate or orphan lifecycle edges."
  [state event]
  (let [event
        (checked event)

        id
        (:invocation-id event)]

    (swap! state (fn [{:keys [starts terminals] :as current}]
                   (case (:phase event)
                     :start
                     (do (when (starts id)
                           (throw (ex-info "Duplicate Activity start"
                                           {:type :activity/duplicate-start :invocation-id id})))
                         (-> current
                             (update :starts conj id)))

                     :content
                     (do (when (or (not (starts id)) (terminals id))
                           (throw (ex-info "Activity content outside a running invocation"
                                           {:type :activity/orphan-content})))
                         current)

                     :terminal
                     (do (when-not (starts id)
                           (throw (ex-info "Activity terminal without start"
                                           {:type :activity/orphan-terminal :invocation-id id})))
                         (when (terminals id)
                           (throw (ex-info "Duplicate Activity terminal"
                                           {:type :activity/duplicate-terminal :invocation-id id})))
                         (-> current
                             (update :terminals conj id))))))
    event))

(defn- base-event
  [ctx invocation operation presenter phase]
  {:invocation-id (:invocation-id invocation)
   :invocation-sequence (:invocation-sequence invocation)
   :event-sequence (.incrementAndGet ^AtomicLong (:event-counter ctx))
   :operation operation
   :presenter presenter
   :phase phase
   :observed-at (util/now-ms)})

(defn visible-event?
  "Whether an internal event may publish progress. End-only calls still track every event."
  [event]
  (or (= :terminal (:phase event)) (not (false? (:show-start event)))))

(defn content-event
  "Validate an authored replacement; separate opaque handle identity from visible content."
  [ctx invocation {:keys [operation presenter activity workspace-root]} presentation]
  (when-not (accepted-presentation? presentation)
    (throw (ex-info "Invalid or oversized Activity presentation"
                    {:type :activity/invalid-content})))
  (let [public
        (compact-presentation workspace-root (redact (wire/->wire presentation)))

        handle-id
        (get public "handle_id")]

    (when-not (accepted-presentation? public)
      (throw (ex-info "Invalid or oversized Activity presentation"
                      {:type :activity/invalid-content})))
    (checked (cond-> (assoc (base-event ctx invocation operation presenter :content)
                       :presentation (dissoc public "handle_id"))
               handle-id
               (assoc :handle-id handle-id)

               (false? (:show-start activity))
               (assoc :show-start false)))))

(def ^:private sensitive-diff-text? util/secret-key?)

(defn- diff-line
  [line]
  (let [line
        (str line)

        kind
        (cond (str/starts-with? line "@@") :hunk
              (str/starts-with? line "--- (") :header
              (str/starts-with? line "+") :addition
              (str/starts-with? line "-") :deletion
              :else :context)

        text
        (if (and (contains? #{:addition :deletion :context} kind)
                 (contains? #{\+ \- \space} (first line)))
          (subs line 1)
          line)

        redacted?
        (sensitive-diff-text? text)]

    (cond-> {:kind kind :text (if redacted? "[REDACTED]" (bounded-text text max-diff-line-bytes))}
      redacted?
      (assoc :is-redacted true))))

(defn- diff-lines
  "EVERY line of the file's diff, in order.

   A patch is read whole or not at all: a receipt that stops in the middle of a hunk
   sends the reader to find the rest somewhere else, which is the one thing the
   receipt exists to spare them. Size is answered at the transport's own edge by
   `fit-event`, which drops a WHOLE body rather than half a patch; the only clamp
   here is `diff-line`'s, on a single monstrous line, in place."
  [source]
  (mapv diff-line (str/split-lines (str source))))

(defn- file-diff-evidence
  "ONE file's diff, named by that file and carried WHOLE."
  [unit]
  (let [lines
        (diff-lines (:diff unit))

        counts
        (:lines unit)

        target
        (:target unit)

        path
        (or (:resolved target) (:requested target))

        upstream-truncated?
        (some #(and (= :context (:kind %)) (str/includes? (:text %) "omitted")) lines)]

    {:kind :diff
     :text (str (or path "diff"))
     :lines lines
     :additions (long (or (get counts "added") 0))
     :deletions (long (or (get counts "removed") 0))
     :modifications (long (or (get counts "modified") 0))
     :is-truncated (boolean upstream-truncated?)
     :is-redacted (boolean (some :is-redacted lines))}))

(defn- result-diff-evidence
  "The diffs a row SHOWS, ONE PER FILE, for ANY result envelope carrying them. A file's diff
   is `{:diff … :lines … :target …}`: a tool that edits one file reports that map itself, a
   code block that wrote eleven files reports eleven of them under `:diffs`, and both arrive
   as the same evidence through the same renderer. A producer earns a diff by carrying that
   vocabulary, never by being a particular tool.

   Answers a VECTOR, one whole diff per file. Nothing is divided between them here:
   the transport's ceiling is answered once, at the event's own edge, by `fit-event`."
  [{:keys [result-envelope]}]
  (let [metadata
        (:metadata result-envelope)

        declared
        (:diffs metadata)

        carried
        (filterv #(util/non-blank-string? (:diff %))
          (if (sequential? declared) (vec declared) [metadata]))]

    (when (seq carried) (mapv file-diff-evidence carried))))

(defn- explicit-group-token
  [value]
  (let [token (when (map? value)
                (or (:activity/group-token value)
                    (get-in value [:metadata :activity/group-token])))]
    (when (some? token) (bounded-text token max-summary-bytes))))

(defn- declared-resources
  [result]
  (let [value (when (map? result)
                (or (:activity/resources result) (get-in result [:metadata :activity/resources])))]
    (when (sequential? value)
      (keep (fn [resource]
              (let [type (:type resource)
                    id (:id resource)]

                (when (and type id) {:type type :id (bounded-text id max-summary-bytes)})))
            value))))

(def ^:private activity-declaration-keys
  "Keys a caller puts in a result to DECLARE something to Activity instead of reporting a
   value: resources to name, a token to group by. `declared-resources` and
   `explicit-group-token` are their only readers."
  [:activity/resources :activity/group-token])

(defn- displayable-result
  "The part of a result a row can SHOW. A declaration is addressed to Activity, not to the
   reader, so a result made only of declarations summarizes to nothing — printing it back
   would put engine data structures where the row's own words belong."
  [result]
  (if (map? result) (not-empty (apply dissoc result activity-declaration-keys)) result))

(defn- shell-presenter? [operation declared] (= :bash (presenter/presenter-for operation declared)))

(defn- follow-up-shell-operation?
  [operation]
  (boolean (re-find #"bash[_./-](?:logs|wait|type|stop|send)$"
                    (str/lower-case (if-let [ns (namespace operation)]
                                      (str ns "/" (name operation))
                                      (name operation))))))

(defn- shell-id-from-args
  [operation args]
  (when (follow-up-shell-operation? operation)
    (let [first-arg
          (first args)

          id
          (if (map? first-arg) (get first-arg "id") first-arg)]

      (when (some? id) (bounded-text id max-summary-bytes)))))

(def ^:private runner-source-roots
  "Where a REPORTED test file sits when it is not next to the working directory:
   the directory itself first, then the conventional source trees a JVM or
   interpreter runner reports a classpath-relative or rootdir-relative file from."
  ["" "test" "tests" "src" "src/test/clojure" "src/main/clojure"])

(defn- runner-file
  "The absolute path of a file a runner reported, or nil when nothing is there.

   A reported location is worth carrying only when it can be OPENED, so a path
   that resolves to no readable file is dropped instead of becoming a handle
   that answers a press with an error."
  [dir file]
  (let [^File reported
        (File. (str file))

        candidates
        (if (.isAbsolute reported)
          [reported]
          (when-not (str/blank? (str dir))
            (map
              #(if (str/blank? %) (io/file (str dir) (str file)) (io/file (str dir) % (str file)))
              runner-source-roots)))]

    (some (fn [^File candidate]
            (when (and (.isFile candidate) (.canRead candidate)) (.getAbsolutePath candidate)))
          candidates)))

(defn- test-failure-refs
  "FAILING TESTS NAME FILES. A runner reports where each failure lives, and that
   file is the one the reader opens next, so every failure location that resolves
   joins the row's resources — pressable exactly like a file a tool edited.

   Locations that resolve to nothing stay out: the failure text still names them."
  [{:keys [operation presenter result workspace-root]}]
  (when (and (map? result) (= :tests (presenter/presenter-for operation presenter)))
    (let [failures
          (get result "failures")

          dir
          (or (not-empty (str (get result "cwd"))) workspace-root)]

      (when (sequential? failures)
        (->> failures
             (filter map?)
             (keep (fn [failure]
                     (let [file (get failure "file")]
                       (when (util/non-blank-string? file) (runner-file dir file)))))
             distinct
             (map (fn [path]
                    {:type :file :id (bounded-text path max-summary-bytes)})))))))

(defn- resource-refs
  [{:keys [operation presenter args result result-envelope] :as details}]
  (let [shell-id
        (when (shell-presenter? operation presenter)
          (or (get-in result ["__vis_shell_task__" "snapshot" "id"])
              (when (map? result) (get result "id"))
              (shell-id-from-args operation args)))

        refs
        (concat (declared-resources result)
                (declared-resources result-envelope)
                (test-failure-refs details)
                (when shell-id
                  [{:type :bash-handle :id (bounded-text shell-id max-summary-bytes)}]))]

    (->> refs
         distinct
         (take max-resources)
         vec
         not-empty)))

(defn- shell-handle-ref [refs] (some #(when (= :bash-handle (:type %)) (:id %)) refs))

(defn start-event
  [ctx invocation
   {:keys [operation presenter extension symbol label phrase args classification group-token
           group-head summary-format workspace-root]
    :as details}]
  (let [refs
        (resource-refs details)

        shell-handle
        (shell-handle-ref refs)

        token
        (or group-token (some explicit-group-token args))

        phrase
        (or phrase
            (when (and (shell-presenter? operation presenter)
                       (not (follow-up-shell-operation? operation))
                       (string? (first args)))
              (first args)))

        argument
        (when (and (seq args) (not (get-in details [:activity :summary-only])))
          (bounded-result-summary args max-summary-bytes))

        identity
        (argument-key ctx args)

        target-identity
        (read-key ctx operation args)

        ;; A built-in can name its running row from its arguments, as Bash names the command.
        ;; A presenter that throws costs the picture, never the call.
        start-presentation
        (when-let [start (get-in details [:activity :start])]
          (try (some->> (start details args)
                        wire/->wire
                        redact
                        (compact-presentation workspace-root))
               (catch Exception _
                 (tel/log! {:level :warn
                            :id ::presenter-failed
                            :msg "Activity start presenter failed: the row keeps its plain text"})
                 nil)))]

    (checked
      (settled-presentation
        (cond-> (merge (base-event ctx invocation operation presenter :start)
                       (select-keys invocation [:parent-invocation-id])
                       {:status :running})
          (false? (get-in details [:activity :show-start]))
          (assoc :show-start false)

          argument
          (assoc :argument-summary (:text argument))

          identity
          (assoc :argument-key identity)

          target-identity
          (assoc :read-key target-identity)

          extension
          (assoc :extension extension)

          symbol
          (assoc :symbol symbol)

          (get-in details [:activity :headline])
          (assoc :presentation
            {"headline" (bounded-text (paths/compact-path-text workspace-root
                                                               (util/redact-secret-text
                                                                 (get-in details
                                                                         [:activity :headline])))
                                      max-summary-bytes)
             "summary" (bounded-text (paths/compact-path-text workspace-root
                                                              (util/redact-secret-text (or label
                                                                                           "")))
                                     max-summary-bytes)
             "content" []})

          start-presentation
          (assoc :presentation start-presentation)

          label
          (assoc :label
            (bounded-text (paths/compact-path-text workspace-root (util/redact-secret-text label))
                          max-summary-bytes))

          phrase
          (assoc :phrase
            (bounded-text (paths/compact-path-text workspace-root (util/redact-secret-text phrase))
                          max-summary-bytes))

          classification
          (assoc :classification classification)

          token
          (assoc :group-token (bounded-text token max-summary-bytes))

          group-head
          (assoc :group-head (redact group-head))

          summary-format
          (assoc :summary-format summary-format)

          shell-handle
          (assoc :handle-id shell-handle)

          refs
          (assoc :resources refs)

          (:is-truncated argument)
          (assoc :argument-truncated true))))))

(defn- result-presentation
  "Render complete redacted result content; only the always-visible labels are summaries."
  [details]
  (let [value
        (redact-result (:result details))

        full
        (when-let [render (get-in details [:activity :render])]
          (compact-presentation (:workspace-root details)
                                (redact (wire/->wire (render details value)))))

        clip-line
        #(-> (str %)
             util/redact-secret-text
             (str/replace #"[\p{Cntrl}\u2028\u2029]+" " ")
             (bounded-text max-summary-bytes))

        presentation
        (-> full
            (update "headline" clip-line)
            (update "summary" clip-line))]

    (when (contract/valid-presentation? presentation) {:value presentation})))

(defn terminal-event
  [ctx invocation
   {:keys [operation presenter started-at-ms outcome result error classification group-token
           result-format]
    :as details}]
  (let [duration
        (max 0 (- (util/now-ms) (long started-at-ms)))

        error*
        (redact error)

        details*
        (assoc details
          :result result
          :error error*)

        refs
        (resource-refs details*)

        token
        (or group-token (explicit-group-token result))

        summary
        (if (= outcome :succeeded)
          (when-not (get-in details [:activity :summary-only])
            (some-> (displayable-result (or (get-in result ["__vis_shell_task__" "snapshot"])
                                            result))
                    (bounded-result-summary max-detail-bytes)))
          (bounded-rendered (paths/compact-path-text (:workspace-root details)
                                                     (util/redact-secret-text (or (some->
                                                                                    error*
                                                                                    ex-message)
                                                                                  (str error*))))
                            max-detail-bytes))

        presentation
        (when (and (= outcome :succeeded) (get-in details [:activity :render]))
          (try (result-presentation details) (catch Exception _ nil)))

        diff-evidence
        (when (= outcome :succeeded) (result-diff-evidence details))

        identity
        (argument-key ctx (:args details))

        target-identity
        (read-key ctx operation (:args details))

        handle-id
        (or (get-in presentation [:value "handle_id"]) (shell-handle-ref refs))]

    (checked
      (fit-event
        (cond-> (merge (base-event ctx invocation operation presenter :terminal)
                       (select-keys invocation [:parent-invocation-id])
                       {outcome true
                        :status (case outcome
                                  :succeeded
                                  :succeeded

                                  :cancelled
                                  :cancelled

                                  :failed)
                        :duration-ms duration})
          identity
          (assoc :argument-key identity)

          target-identity
          (assoc :read-key target-identity)

          handle-id
          (assoc :handle-id handle-id)

          presentation
          (assoc :presentation (dissoc (:value presentation) "handle_id"))

          (and (= outcome :succeeded) (:text summary))
          (assoc :result-summary (:text summary))

          (not= outcome :succeeded)
          (assoc :error-summary (:text summary))

          classification
          (assoc :classification classification)

          token
          (assoc :group-token (bounded-text token max-summary-bytes))

          result-format
          (assoc :result-format result-format)

          refs
          (assoc :resources refs)

          (seq diff-evidence)
          (assoc :diff-evidence diff-evidence)

          (if presentation (:is-truncated presentation) (:is-truncated summary))
          (assoc :result-truncated true))))))
