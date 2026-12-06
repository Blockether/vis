(ns com.blockether.vis.contract.attach
  "Build the bounded state of an open turn step and the attachment snapshot."
  (:require [clojure.string :as str]
            [clojure.walk :as walk]
            [com.blockether.vis.contract.document :as document]
            [com.blockether.vis.contract.gateway :as gateway]
            [com.blockether.vis.contract.wire :as wire])
  (:import [java.nio.charset StandardCharsets]))

(def limits
  "Attachment limits from the gateway schema."
  (wire/->engine (get (document/schema-document "gateway") "x-vis-attach-limits")))

(defn json-bytes
  "Size of canonical data as UTF-8 JSON."
  ^long [value]
  (long (alength (.getBytes (wire/canonical-json-str value) StandardCharsets/UTF_8))))

(defn- frame-type
  [{:strs [type event_type]}]
  (if (= "event.elided" type) event_type type))

(defn stream-type?
  "Identify stream types, including debug chunks."
  [type]
  (or (contains? gateway/turn-stream-event-types type)
      (and (string? type) (str/starts-with? type "chunk."))))

(defn stream-frame?
  "Identify stream frames, including stubs for omitted frames."
  [event]
  (stream-type? (frame-type event)))

(defn clock-progress?
  "True for a live-only progress countdown."
  [frame]
  (and (= "turn.progress" (get frame "type"))
       (some #(contains? frame %) ["silent_ms" "busy_ms" "deadline_in_ms"])))

(defn- drop-key
  [state k]
  (-> state
      (update :bytes - (get-in state [:keys k :bytes] 0))
      (update :keys dissoc k)))

(defn- put-frame
  [state k frame size truncated?]
  (cond-> (-> (drop-key state k)
              (assoc-in [:keys k] {:frame frame :bytes size})
              (update :bytes + size))
    truncated? (assoc :is-truncated true)))

(defn- put-key
  [limits state k frame]
  (let [size (json-bytes frame)]
    (if (> size (long (:max-frame-bytes limits)))
      (let [stub (gateway/elided-event frame "frame_size")]
        (put-frame state k stub (json-bytes stub) true))
      (put-frame state k frame size false))))

(defn- utf8-width ^long [^long cp]
  (cond (< cp 128) 1 (< cp 2048) 2 (< cp 65536) 3 :else 4))

(defn- seed-string [value]
  (if (string? value)
    (let [^String text value]
      (loop [i 0 bytes 0]
        (if (= i (.length text)) text
          (let [cp (.codePointAt text i)
                next-bytes (+ bytes (utf8-width cp))]
            (if (> next-bytes 1024) (subs text 0 i)
              (recur (+ i (Character/charCount cp)) next-bytes))))))
    value))

(def ^:private preserved-start-keys
  ["schema" "seq" "ts" "session_id" "type" "turn_id" "created_at" "started_at"])

(defn valid-start-payload
  "Project a start payload to the wire. Keep stored optional data intact."
  [payload]
  (if (document/valid-json? "gateway" "turn_started_payload" payload) payload
    (let [required (select-keys payload (get-in (document/schema-document "gateway")
                                               ["$defs" "turn_started_payload" "required"]))]
      (into required
            (filter (fn [[k v]]
                      (document/valid-json? "gateway" "turn_started_payload" (assoc required k v))))
            payload))))

(defn- first-fit ^long [^long length fits?]
  (loop [lo 0 hi length]
    (if (>= lo hi) lo
      (let [i (quot (+ lo hi) 2)]
        (if (fits? i) (recur lo i) (recur (inc i) hi))))))

(defn- seed-text
  [frame path size min-length]
  (let [^String text (get-in frame path)
        n (.length text)
        end-at (fn [removed]
                 (let [end (- n (long removed))]
                   (if (and (< 0 end n) (Character/isLowSurrogate (.charAt text end))) (dec end) end)))
        removed (first-fit (- n (long min-length))
                           #(<= (json-bytes (assoc-in frame path (subs text 0 (end-at %)))) size))
        end (end-at removed)]
    (assoc-in frame path (subs text 0 end))))

(defn- bounded-seed
  [limits frame]
  (let [cap (long (:max-seed-bytes limits))
        size (json-bytes frame)]
    (if (<= size cap) [frame size false]
      (let [bare (cond-> frame
                   (contains? frame "attachments")
                   (update "attachments" #(mapv (fn [item] (dissoc item "base64" "data_url")) %)))
            bare (if (and (> (json-bytes bare) cap) (map? (get bare "council")))
                   (update bare "council" dissoc "entries") bare)
            short (reduce (fn [seed [path minimum]]
                            (let [text (get-in seed path)]
                              (if (and (> (json-bytes seed) cap) (string? text) (> (count text) (long minimum)))
                                (seed-text seed path cap minimum) seed)))
                          bare [[["council" "content"] 0] [["council" "title"] 0]
                                [["request"] 0] [["display_request"] 0]])
            ;; Descriptors alone must not exceed the seed cap.
            short (if (and (> (json-bytes short) cap) (seq (get short "attachments")))
                    (let [descriptors (get short "attachments")
                          n (count descriptors)
                          cut (first-fit n #(<= (json-bytes (assoc short "attachments" (subvec descriptors 0 (- n %)))) cap))]
                      (assoc short "attachments" (subvec descriptors 0 (- n cut))))
                    short)
            identity (select-keys frame preserved-start-keys)
            correlation (select-keys frame ["idempotency_key"])
            identity+key (merge identity correlation)
            opaque (concat preserved-start-keys ["idempotency_key" "council" "attachments"])
            short (if (> (json-bytes short) cap)
                    (merge (walk/postwalk seed-string (apply dissoc short opaque)) (select-keys short opaque))
                    short)
            seed (cond (<= (json-bytes short) cap) short
                       (<= (json-bytes identity+key) cap) identity+key
                       :else identity)]
        [seed (json-bytes seed) true]))))

(defn- within-step-bounds?
  [limits {:keys [bytes keys]}]
  (and (<= (long bytes) (long (:max-step-bytes limits)))
       (<= (count keys) (long (:max-step-keys limits)))))

(defn- trim-step
  [limits state]
  (if (within-step-bounds? limits state)
    state
    (reduce (fn [s [k _]]
              (if (within-step-bounds? limits s) (reduced s) (drop-key s k)))
            (assoc state :is-truncated true)
            (sort-by (comp #(get % "seq") :frame val)
                     (dissoc (:keys state) [:turn] [:progress])))))

(defn- escaped-width ^long [^long cp]
  ;; The canonical writer escapes slash and each non-ASCII UTF-16 unit.
  (cond (or (= cp 34) (= cp 47) (= cp 92) (= cp 8) (= cp 9) (= cp 10) (= cp 12) (= cp 13)) 2
        (< cp 32) 6
        (< cp 128) 1
        (< cp 65536) 6
        :else 12))

(defn- suffix-start ^long [^String text ^long text-cap ^long encoded-cap]
  (loop [i (.length text) bytes 0 encoded 0]
    (if (zero? i) 0
      (let [cp (.codePointBefore text i)
            bytes (+ bytes (utf8-width cp))
            encoded (+ encoded (escaped-width cp))]
        (if (or (> bytes text-cap) (> encoded encoded-cap)) i
          (recur (- i (Character/charCount cp)) bytes encoded))))))

(defn- apply-delta
  [limits state {:strs [block_id field offset text] :as event}]
  (let [k [:block block_id field]
        previous (get-in state [:keys k :frame])
        base (long (get previous "offset" offset))
        prior (get previous "text" "")
        at (- (long offset) base)
        within? (<= 0 at (count prior))
        text (if within? (str (subs prior 0 at) text) text)
        base (if within? base (long offset))
        ;; Reserve the largest offset width before scanning the text once.
        empty-frame (assoc event "offset" (+ base (count text)) "text" "")
        cut (suffix-start text (long (:max-delta-text-bytes limits))
                          (- (long (:max-frame-bytes limits)) (json-bytes empty-frame)))
        frame (assoc empty-frame "offset" (+ base cut) "text" (subs text cut))]
    (put-frame state k frame (json-bytes frame) (pos? cut))))

(defn- advance-step
  [state iteration]
  (let [{:keys [bytes] :as start} (get-in state [:keys [:turn]])]
    (assoc state :iteration iteration :keys {[:turn] start}
           :bytes bytes :is-truncated (:seed-truncated? state))))

(defn- stream-step
  [limits state {:strs [type block block_id form_index iteration seq] :as event}]
  (let [current (long (:iteration state))
        iteration (if (number? iteration) (long iteration) current)]
    (if (< iteration current)
      state
      (let [state (if (> iteration current) (advance-step state iteration) state)
            next-state
            (case type
              "content.block.delta" (apply-delta limits state event)
              "content.block.started" (put-key limits state [:block (get block "id") :started] event)
              "content.block.completed" (put-key limits state [:block block_id :completed] event)
              ("block.preview" "block.started" "block.output" "block.activity")
              (put-key limits state [:form iteration form_index type] event)
              ("iteration.completed" "iteration.error" "provider.retry")
              (put-key limits state [type iteration] event)
              "turn.progress" (put-key limits state [:progress] event)
              (put-key limits state [:raw seq] event))]
        (trim-step limits next-state)))))

(defn compact
  "Apply one canonical session event to the open step with the given limits."
  [limits state {:strs [type turn_id iteration] :as event}]
  (cond
    (= "turn.started" type)
    (let [[seed size cut?] (bounded-seed limits event)]
      (put-frame {:turn-id turn_id :iteration (or iteration 1) :bytes 0
                  :seed-truncated? cut? :is-truncated false :keys {}} [:turn] seed size cut?))

    (or (= "session.deleted" type)
        (and state (= turn_id (:turn-id state)) (contains? gateway/turn-terminal-event-types type))) nil

    (and state (= turn_id (:turn-id state))
         (contains? gateway/turn-stream-event-types (frame-type event))
         (not (clock-progress? event)))
    (stream-step limits state event)

    :else state))

(defn open-turn
  "Return the canonical wire snapshot of a compacted open step."
  [state]
  (when state
    {"turn_id" (:turn-id state)
     "iteration" (:iteration state)
     "is_truncated" (:is-truncated state)
     "frames" (->> (:keys state) vals (map :frame) (sort-by #(get % "seq")) vec)}))

(defn replay-range?
  "True when the cursor can resume in this epoch and replay range."
  [{:strs [epoch floor head]} request]
  (let [after (get request "after")]
    (and (integer? after) (= epoch (get request "epoch")) (<= floor after head))))

(defn- missed-events
  [limits events ^long after ^long head]
  (when (some? events)
    (loop [events (seq events) missed [] bytes 0]
      (if-let [event (first events)]
        (if (or (stream-frame? event) (let [n (long (get event "seq"))] (not (and (< after n) (<= n head)))))
          (recur (next events) missed bytes)
          (let [bytes (+ bytes (json-bytes event))]
            (when (and (< (count missed) (long (:max-missed-events limits)))
                       (<= bytes (long (:max-missed-bytes limits))))
              (recur (next events) (conj missed event) bytes))))
        (vec (sort-by #(get % "seq") missed))))))

(defn- fits-frame?
  [limits event server-time-ms]
  (<= (+ (count (str "id: " (get event "seq") "\nevent: session.attached\ndata: \n\n"))
         (json-bytes (assoc event "server_time_ms" (or server-time-ms Long/MAX_VALUE))))
      (long (:max-sse-frame-bytes limits gateway/max-sse-frame-bytes))))

(defn attached-frame
  "Build the snapshot without its clock. A nil stored range means unreadable."
  ([given request] (attached-frame limits given request))
  ([limits {:strs [epoch head stored state] :as given} {:strs [session_id attach_id after] :as request}]
   (let [snapshot {"type" "session.attached" "session_id" session_id "attach_id" attach_id
                  "epoch" epoch "seq" head "is_live" (some? state) "reset" true "turn" state}
        missed (when (replay-range? given request) (missed-events limits stored after head))
        resumed (when (some? missed) (assoc snapshot "reset" false "missed" missed))]
    (if (and resumed (fits-frame? limits resumed (get given "server_time_ms"))) resumed snapshot))))
