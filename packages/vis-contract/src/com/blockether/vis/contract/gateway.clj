(ns com.blockether.vis.contract.gateway
  "Gateway payload schemas and their HTTP transport metadata."
  (:require [clojure.string :as str]
            [com.blockether.vis.contract.document :as document]
            [com.blockether.vis.contract.wire :as wire]))

(def ^:private source (delay (document/schema-document "gateway")))

(def protocol-version
  "Wire protocol spoken by this schema."
  (get-in @source ["$defs" "handshake" "properties" "protocol" "const"]))

(def minimum-client-protocol
  "Oldest client protocol served by this gateway."
  (get-in @source ["$defs" "handshake" "properties" "min_client" "const"]))

(def minimum-gateway-protocol
  "Oldest gateway protocol accepted by this client."
  (get-in @source ["$defs" "handshake" "properties" "min_gateway" "const"]))

(def decision-precisions
  "Inference precision names from the gateway schema."
  (set (get-in @source ["$defs" "decision_precision" "enum"])))

(def default-decision-precision
  "Default precision for a pinned decision model."
  (get-in @source ["$defs" "decision_precision" "default"]))

(def max-decision-archive-bytes
  "Largest supported decision archive, in compressed bytes."
  (get-in @source ["$defs" "decision_archive_bytes" "maximum"]))

(def max-decision-expanded-bytes
  "Largest supported decision archive after extraction, in bytes."
  (get-in @source ["$defs" "decision_expanded_bytes" "maximum"]))

(def max-preview-image-bytes
  "Largest picture that one file preview answers, in bytes."
  (get-in @source ["$defs" "preview_image_bytes" "maximum"]))

(def agent-roles
  "The roles of the agent of a session."
  (set (get-in @source ["$defs" "session_agent" "properties" "role" "enum"])))

(def max-sse-frame-bytes
  "Maximum encoded size of one SSE frame, including framing."
  (get @source "x-vis-sse-frame-max-bytes"))

(def owner-turn-wait-max-ms
  "Maximum time one turn read can wait for the SDK owner."
  (get-in @source ["$defs" "owner_turn_wait_ms" "maximum"]))

(def client-lease
  "Remote lease lifetime and keepalive policy."
  (wire/->engine (get @source "x-vis-client-lease")))

(def route-table
  "Complete built-in gateway route table, one record per path."
  (mapv (fn [{:strs [path audience operations path_parameters]}]
          (cond-> {:path path
                   :audience (keyword audience)
                   :operations (into {}
                                     (map (fn [[method operation]]
                                            [(keyword method)
                                             (reduce (fn [result field]
                                                       (if-let [value (get operation field)]
                                                         (-> result (dissoc field)
                                                             (assoc (keyword (str/replace field "_" "-"))
                                                               (if (str/includes? value ".json") value (keyword value))))
                                                         result))
                                                     operation
                                                     ["request" "response" "request_schema"
                                                      "response_schema" "extension" "tag"])]))
                                     operations)}
            path_parameters (assoc :path-parameters path_parameters)))
        (get @source "x-vis-routes")))

(def ^:private route-matchers
  "Route records by segment count, compiled once. Within a count, a route with
   fewer parameters comes first, so a literal segment wins over a parameter."
  (delay (update-vals (group-by #(count (str/split (:path %) #"/" -1)) route-table)
                      (fn [routes]
                        (mapv (fn [{:keys [path] :as route}]
                                (let [segments
                                      (str/split path #"/" -1)

                                      parameter?
                                      #(str/starts-with? % ":")]

                                  [route
                                   (re-pattern (str/join "/"
                                                         (map #(if (parameter? %)
                                                                 "([^/]+)"
                                                                 (java.util.regex.Pattern/quote %))
                                                              segments)))
                                   (mapv #(keyword (subs % 1)) (filter parameter? segments))]))
                              (sort-by #(count (re-seq #"/:" (:path %))) routes))))))

(defn match-route
  "The built-in route that `uri` matches, as `[route params]`, or nil.
   `params` maps each path parameter keyword to its segment."
  [uri]
  (when (string? uri)
    (some (fn [[route pattern names]]
            (when-let [found (re-matches pattern uri)]
              [route (zipmap names (when (vector? found) (rest found)))]))
          (get @route-matchers (count (str/split uri #"/" -1))))))

(def route-operations
  "Complete `[method path]` to request/response transport declaration."
  (into {}
        (mapcat (fn [{:keys [path operations]}]
                  (map (fn [[method operation]]
                         [[method path] operation])
                       operations)))
        route-table))

(defn operation
  "Request/response transport declaration for built-in `method` and `path`, or nil."
  [method path]
  (get route-operations [method path]))

(defn observation?
  "True when the operation records no Activity. This does not grant access."
  [_method operation]
  (= :observation (:tag operation)))

(def session-goal-labels
  "Display titles of the canonical goal status schema alternatives."
  (into {}
        (map (juxt #(get % "const") #(get % "title")))
        (get-in @source ["$defs" "session_goal" "properties" "status" "oneOf"])))

(defn valid-session-goal?
  "True for a canonical wire goal. A session without a goal carries nil instead."
  [goal]
  (document/valid-json? "gateway" "session_goal" goal))

(defn shown-session-goal
  "The goal that a person or the model may see, or nil. A cleared goal was forgotten: it
   stays only so that `newer-session-goal` keeps its revision."
  [goal]
  (when-not (= "cleared" (get goal "status")) goal))

(defn newer-session-goal
  "Keep the highest valid session-wide revision across HTTP snapshots and event replay.
   Goal replacement increments revision too; invalid, absent and older snapshots cannot rewind it."
  [previous incoming]
  (let [previous (when (valid-session-goal? previous) previous)]
    (if (and (valid-session-goal? incoming)
             (> (long (get incoming "revision")) (long (get previous "revision" 0))))
      incoming
      previous)))

(def session-group-colors
  "Closed palette tokens a session group may be painted with, in
   the order a picker offers them. A channel maps a token to its own theme, so a
   group reads the same in the TUI, the companion app and the web UI."
  (vec (get-in @source ["$defs" "session_group_color" "enum"])))

(def default-session-group-color
  "Palette token a group takes when the client names none."
  (first session-group-colors))

(def session-group-swatches
  "The hue that each session-group palette token paints, as an RGB triple. A group
   stores the TOKEN, so every channel fills it from this one table. A group keeps
   its colour when the theme changes, so these hues belong to no theme palette.
   `clojure -X:companion-themes` ships them to the companion."
  {"slate" [124 135 152]
   "blue" [27 136 232]
   "green" [16 156 86]
   "amber" [186 116 2]
   "red" [217 84 69]
   "violet" [136 111 227]
   "cyan" [17 150 170]
   "pink" [205 83 149]})

(defn session-group-color?
  "True when `color` is one of the closed group palette tokens."
  [color]
  (contains? (set session-group-colors) color))

(def ^:private session-event-variants (get-in @source ["$defs" "session_event_type" "oneOf"]))

(def session-event-types
  "Closed built-in vocabulary carried by the session journal and multiplexed SSE stream."
  (set (map #(get % "const") session-event-variants)))

(def session-event-payloads
  "The `$defs` name of the payload schema of each session event type: the fields
   that the event has after its envelope."
  (into {} (map (juxt #(get % "const") #(get % "x-vis-payload"))) session-event-variants))

(def job-events
  "Directional event names carried by dedicated speech job streams."
  (into {}
        (map (juxt #(keyword (get % "x-vis-direction")) #(get % "const")))
        (get-in @source ["$defs" "job_event_type" "oneOf"])))

(def job-event-types "All dedicated job-stream event names." (set (vals job-events)))

(def turn-attachment-updated-event
  "Session event for an attachment metadata change."
  (get-in @source ["$defs" "capabilities" "properties" "attachment_update_event" "const"]))

(def voice-job-event "Transcription job stream event name." (:transcribe job-events))

(def ^:private notification-properties
  (get-in @source ["$defs" "notification_payload" "properties"]))

(def notification-levels
  "Levels of a `notification` toast, in schema order."
  (vec (get-in notification-properties ["level" "enum"])))

(def notification-scopes
  "Scopes of a `notification` toast: `session` shows in its session, `global` in every session."
  (set (get-in notification-properties ["scope" "enum"])))

(def notification-limits
  "Bounds of the optional `notification` toast fields: title and id length in
   characters, and the `[minimum maximum]` duration in milliseconds."
  {:title-max-chars (get-in notification-properties ["title" "maxLength"])
   :notice-id-max-chars (get-in notification-properties ["notice_id" "maxLength"])
   :duration-ms [(get-in notification-properties ["duration_ms" "minimum"])
                 (get-in notification-properties ["duration_ms" "maximum"])]})

(def bus-limits
  "Bounds of the signal bus: the topic and pattern regexes and their longest texts in
   characters, the largest data in UTF-8 bytes of JSON and the signals that can wait
   for one subscriber."
  {:topic (re-pattern (get-in @source ["$defs" "bus_topic" "pattern"]))
   :topic-max-chars (get-in @source ["$defs" "bus_topic" "maxLength"])
   :pattern (re-pattern (get-in @source ["$defs" "bus_pattern" "pattern"]))
   :pattern-max-chars (get-in @source ["$defs" "bus_pattern" "maxLength"])
   :data-max-bytes (get-in @source ["$defs" "bus_data_bytes" "maximum"])
   :backlog (get-in @source ["$defs" "bus_backlog" "maximum"])})

(def bus-scopes
  "The scopes of a signal: `global` reaches each subscriber of the extension, and
   `session` only the subscribers in the session of the publisher."
  (set (get-in @source ["$defs" "bus_scope" "enum"])))

(def speech-job-event "Speech synthesis job stream event name." (:synthesize job-events))

(def push-event-types
  "Event names used by relay push payloads."
  (set (get-in @source ["$defs" "push_event_type" "enum"])))

(def turn-terminal-event-types
  "Every built-in event type that ends a turn."
  (into #{}
        (comp (filter #(get % "x-vis-turn-terminal")) (map #(get % "const")))
        session-event-variants))

(def turn-execution-terminal-statuses
  "Turn record statuses that end model execution."
  (set (get-in @source ["$defs" "turn_execution_terminal_status" "enum"])))

(def turn-settled-statuses
  "Turn record statuses that end a wait, including delivery into another turn."
  (into turn-execution-terminal-statuses
        (mapcat #(get % "enum"))
        (get-in @source ["$defs" "turn_settled_status" "oneOf"])))

(def turn-wait-event-reasons
  "Wait end reasons for events that do not end model execution."
  (into {}
        (keep (fn [{event "const" reason "x-vis-turn-wait-end"}]
                (when reason [event reason])))
        session-event-variants))

(def turn-stream-event-types
  "Built-in event types that stream a running turn's body. The turn's transcript
   supersedes them once it settles."
  (into #{}
        (comp (filter #(get % "x-vis-turn-stream")) (map #(get % "const")))
        session-event-variants))

(def queue-mirror-event-types
  "Queue lifecycle events mirrored by attached channels."
  (into #{}
        (comp (filter #(get % "x-vis-queue-mirror")) (map #(get % "const")))
        session-event-variants))

(def queued-turn-deliver-values
  "Delivery modes of a queued turn. `turn_end` starts it as its own turn after the
   running turn ends; `next_iteration` delivers it into the running turn at its next
   step."
  #{"turn_end" "next_iteration"})

(def default-queued-turn-deliver "Delivery mode of a queued turn that nobody marked." "turn_end")

(def queued-turn-deliver-next-iteration
  "Delivery mode of a queued turn marked to send at the running turn's next step."
  "next_iteration")

(defn command-request?
  "True when `text` can run only as its own turn: a slash command (`/name …`) or a
   bang shell line (`!cmd`, `!&cmd`). The engine dispatches both at turn start, so a
   delivery into a running turn cannot run them. A bare `!` is prose."
  [text]
  (boolean (when (string? text)
             (let [t (str/triml text)]
               (or (some? (re-find #"^/[A-Za-z]" t))
                   (and (str/starts-with? t "!") (not (str/blank? (subs t 1)))))))))

(def view-events
  "Open, patch and close event names for both View kinds."
  (into {}
        (keep (fn [event]
                (when (str/starts-with? event "view.") [(keyword (subs event 5)) event])))
        session-event-types))

(def view-open-event "Session event that mounts either View kind." (:open view-events))

(def view-patch-event "Session event carrying accepted View operations." (:patch view-events))

(def view-close-event "Session event that ends either View kind." (:close view-events))

(def session-event-schema
  "Schema number stamped onto every session event."
  (get-in @source ["$defs" "session_event" "properties" "schema" "const"]))

(def turn-meta-keys
  "Wire fields copied from a settled turn into blocking submit/attach results."
  (vec (keys (get-in @source ["$defs" "turn_metadata" "properties"]))))

(defn settled-turn-event
  "Recover the end of a wait from its stored row when the event is not in the replay."
  [turn turn-id]
  (when (contains? turn-settled-statuses (get turn "status"))
    (with-meta (assoc (select-keys turn ["status" "into_turn_id" "iteration"])
                 "type" "turn.completed"
                 "turn_id" (str turn-id))
      {::settled-turn turn})))

(defn terminal-turn-result
  "Build the blocking submit/attach result for one terminal session event.

   Terminal events are lean, so `lookup-turn`, called with the event's session id
   and turn id (`fallback-turn-id` when the event names none), supplies the settled
   turn row that owns the content and meta; it may answer nil. Event-carried meta
   wins over the row, and the event's own content stands in when the row has none,
   so a failure still renders when the lookup races the terminal event. A suspended
   turn reports `needs_input`; a failed one carries `error` from its first error
   block, the event, or a generic message. A queued turn that was sent into the
   running turn reports `sent` with `into_turn_id` and `iteration`. A deleted
   queued turn has no row; it reports `deleted` instead."
  [event fallback-turn-id lookup-turn]
  (let [turn-id (or (get event "turn_id") fallback-turn-id)]
    (if (= "turn-deleted" (get turn-wait-event-reasons (get event "type")))
      {"status" "deleted" "session_turn_id" turn-id}
      (let [message
            (or (::settled-turn (meta event))
                (lookup-turn (get event "session_id") turn-id))

            status
            (get event "status")

            blocks
            (or (not-empty (get message "content")) (not-empty (get event "content")) [])]

        (cond-> (-> (merge (select-keys message turn-meta-keys)
                           (into {} (filter (comp some? val)) (select-keys event turn-meta-keys)))
                    (assoc "content" blocks
                           "iteration_count" (or (get message "iteration_count") 1)
                           "session_turn_id" turn-id))
          (= "suspended" status)
          (assoc "status" "needs_input")

          (= "cancelled" status)
          (assoc "status" "cancelled")

          ;; A queued turn delivered into the running turn (send now) never starts.
          (= "sent" status)
          (merge {"status" "sent"
                  "into_turn_id" (get event "into_turn_id")
                  "iteration" (get event "iteration")})

          (or (= "turn.failed" (get event "type")) (= "failed" status))
          (assoc "error"
            (or (some #(when (= "error" (get % "type")) (get % "message")) blocks)
                (get event "error")
                "turn failed")))))))

(defn handshake
  "Build the engine handshake from schema protocol numbers and runtime release identity."
  [{:keys [version build]}]
  {:protocol protocol-version
   :min-client minimum-client-protocol
   :min-gateway minimum-gateway-protocol
   :version version
   :build build})

(defn error-body
  "Build the canonical JSON error body; caller extras retain their existing override semantics."
  [type message extra]
  {"error" (merge {"type" (name type) "message" message} (wire/->wire extra))})

(defn stamp-session-event
  "Apply the schema identity stamp after `payload`, so payload keys cannot spoof it."
  [payload session-id sequence timestamp type]
  (assoc payload
    "schema" session-event-schema
    "seq" sequence
    "ts" timestamp
    "session_id" (str session-id)
    "type" type))

(defn elided-event
  "Keep the sequence and resource identity, never the omitted body."
  [event reason]
  (assoc (select-keys event ["session_id" "turn_id" "view_id" "scope" "cursor"])
    "schema" (get event "schema" 1)
    "seq" (or (get event "seq") (get event "cursor"))
    "ts" (or (get event "ts") (get event "server_time_ms") 0)
    "type" "event.elided"
    "event_type" (get event "type")
    "reason" reason))

(defn stamp-journal-line
  "Add private producer metadata to one already-stamped session event."
  [event producer pid store?]
  (assoc event
    "_producer" producer
    "_pid" pid
    "_store" (boolean store?)))

(defn journal-producer [event] (get event "_producer"))

(defn journal-pid [event] (get event "_pid"))

(defn journal-stored? [event] (boolean (get event "_store")))

(defn strip-journal-metadata
  "Remove private journal metadata before an event reaches a session consumer."
  [event]
  (apply dissoc event (keys (get-in @source ["$defs" "journal_metadata" "properties"]))))

(def ^:private session-metadata-audit-ms
  (get-in @source ["$defs" "subscription_ready_payload" "properties" "audit_after_ms" "const"]))

(defn subscription-ready-event
  "Build the canonical first frame for one session subscription."
  [{:keys [session-id cursor current-turn-id is-live server-time-ms latest-iteration goal agent-name
           agents team-clocks tasks tasks-seq]}]
  (cond-> {"type" (get-in @source ["$defs" "subscription_ready" "properties" "type" "const"])
           "session_id" (str session-id)
           "cursor" cursor
           "audit_after_ms" session-metadata-audit-ms
           "current_turn_id" (some-> current-turn-id
                                     str)
           "is_live" (boolean is-live)
           "server_time_ms" server-time-ms
           "goal" goal}
    (some? agent-name)
    (assoc "agent_name" agent-name)

    (some? latest-iteration)
    (assoc "latest_iteration" latest-iteration)

    (seq agents)
    (assoc "agents" (vec agents))

    (seq team-clocks)
    (assoc "team_clocks" (vec team-clocks))

    (some? tasks-seq)
    (assoc "tasks_seq"
      tasks-seq "tasks"
      (wire/->wire tasks))))

(def event-types
  "All event names on session, dedicated-job and relay-push streams."
  (into session-event-types (concat job-event-types push-event-types)))

(defn route-methods
  "Exact built-in `[method path]` pairs declared by the schema's HTTP metadata."
  []
  (set (keys route-operations)))

(defn session-event-type?
  "True when `event-type` belongs to the closed session-stream vocabulary."
  [event-type]
  (contains? session-event-types event-type))

(defn- ->protocol-number
  [x]
  (cond (integer? x) (long x)
        (number? x) (long x)
        (string? x) (try (Long/parseLong (str/trim x)) (catch Exception _ nil))
        :else nil))

(defn- version-parts
  "Numeric segments of a human release version, or nil when it carries no order at
   all (`dev`, a git sha, nil). Only the leading dotted digits count and any
   `-rc1`/`+build` suffix is dropped, so a prerelease ranks with the release it
   precedes rather than pretending to be a different number."
  [v]
  (when-let [head (some-> v
                          str
                          str/trim
                          not-empty
                          (str/split #"[-+]")
                          first)]
    (let [segs (str/split head #"\.")]
      (when (every? #(re-matches #"\d+" %) segs) (mapv #(Long/parseLong ^String %) segs)))))

(defn newer-release?
  "True when release `a` is STRICTLY newer than release `b`, compared segment by
   segment as numbers (`0.1.10` > `0.1.9`) with the shorter one zero-padded, so
   `0.2` and `0.2.0` are the same release rather than being ranked by length.

   A version without order - `dev`, a checkout, nil, anything [[version-parts]]
   cannot read - is neither newer nor older. That is deliberate: it makes the
   comparison one-directional and total, so a source build never decides that a
   released daemon is stale and two builds can never bounce each other in turn."
  [a b]
  (boolean (when-let [x (version-parts a)]
             (when-let [y (version-parts b)]
               (let [width (max (count x) (count y))
                     pad (fn [v]
                           (into v (repeat (- width (count v)) 0)))]

                 (pos? (compare (pad x) (pad y))))))))

(defn wire->handshake
  "Read a peer's advertised handshake from its canonical string-keyed wire map.
   Missing fields remain nil so [[verdict]] rejects an unversioned peer explicitly."
  [m]
  {:protocol (->protocol-number (get m "protocol"))
   :min-client (->protocol-number (get m "min_client"))
   :min-gateway (->protocol-number (get m "min_gateway"))
   :version (some-> (get m "version")
                    str
                    not-empty)
   :build (some-> (get m "build")
                  str
                  not-empty)})

(defn verdict
  "Pure compatibility verdict between a gateway and a client.

   Reasons are `ok`, `client-too-old`, `gateway-too-old`, or `unknown` when a peer
   did not advertise a protocol. `:upgrade` names the half that must be updated.

   `:behind` names the half running the OLDER release when both halves advertise an
   ordered version ([[newer-release?]]): a compatible pair where one side simply has
   not been updated yet, which is the only way either half learns that a newer Vis
   exists at all."
  [{:keys [gateway-protocol gateway-min-client gateway-version client-protocol client-min-gateway
           client-version client-name]}]
  (let [gp
        (->protocol-number gateway-protocol)

        cp
        (->protocol-number client-protocol)

        gmin
        (or (->protocol-number gateway-min-client) gp)

        cmin
        (or (->protocol-number client-min-gateway) cp)

        reason
        (cond (or (nil? gp) (nil? cp)) "unknown"
              (< (long cp) (long gmin)) "client-too-old"
              (< (long gp) (long cmin)) "gateway-too-old"
              :else "ok")

        behind
        (cond (newer-release? gateway-version client-version) "client"
              (newer-release? client-version gateway-version) "gateway"
              :else nil)]

    {:is-compatible (= "ok" reason)
     :reason reason
     :upgrade (case reason
                "client-too-old"
                "client"

                "gateway-too-old"
                "gateway"

                "unknown"
                (cond (nil? cp) "client"
                      (nil? gp) "gateway"
                      :else nil)

                nil)
     :behind behind
     :gateway-protocol gp
     :gateway-min-client gmin
     :gateway-version gateway-version
     :client-protocol cp
     :client-min-gateway cmin
     :client-version client-version
     :client-name (or client-name "client")}))
