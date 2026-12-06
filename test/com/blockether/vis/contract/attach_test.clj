(ns com.blockether.vis.contract.attach-test
  (:require [clojure.java.io :as io]
            [com.blockether.vis.contract.attach :as attach]
            [com.blockether.vis.contract.document :as document]
            [com.blockether.vis.contract.gateway :as gateway]
            [com.blockether.vis.contract.wire :as wire]
            [lazytest.core :refer [defdescribe expect it]]))

(def ^:private fixture
  (delay (wire/parse-json (slurp (io/resource "vis-contract/fixtures/attach-stream.json")))))

(def ^:private debug-case-name "ignores a tool input debug chunk")

(defn- check-event!
  [{:strs [type seq] :as event}]
  (expect (document/valid-json? "gateway" "session_event" event) (pr-str [type seq]))
  (let [payload (dissoc event "type" "session_id" "schema" "seq" "ts")
        def-name (get gateway/session-event-payloads type)
        errors (document/explain-json "gateway" def-name payload)]
    (expect (nil? errors) (pr-str [type seq errors]))))

(defdescribe attach-fixture
  (it "compacts every recorded open step"
      (doseq [{:strs [name log state limits]} (get @fixture "compactions")]
        (doseq [event (concat (if (= debug-case-name name) (take 1 log) log)
                              (get state "frames"))]
          (check-event! event))
        (expect (= state (attach/open-turn (reduce (partial attach/compact (merge attach/limits (wire/->engine limits))) nil log))) name)))
  (it "keeps a debug chunk out of the open step and the missed events"
      (let [{:strs [log]} (some #(when (= debug-case-name (get % "name")) %)
                                (get @fixture "compactions"))
            [start debug] log
            step (attach/compact attach/limits nil start)
            request {"session_id" (get start "session_id") "attach_id" 1 "epoch" "e1" "after" 1}
            given {"epoch" "e1" "floor" 0 "head" 2 "stored" [debug] "state" (attach/open-turn step)}]
        (expect (= "chunk.tool-input" (get debug "type")))
        (expect (= {"iteration" 2 "chars" 42} (wire/parse-json (get debug "detail"))))
        (expect (= step (attach/compact attach/limits step debug)))
        (expect (= [] (get (attach/attached-frame given request) "missed")))))
  (it "builds every recorded attachment snapshot"
      (doseq [{:strs [name given request attached limits]} (get @fixture "attaches")]
        (expect (document/valid-json? "gateway" "attach_entry" request) name)
        (expect (document/valid-json? "gateway" "session_attached" (assoc attached "server_time_ms" 0))
                name)
        (doseq [event (concat (get given "stored") (get-in attached ["turn" "frames"])
                              (get attached "missed"))]
          (check-event! event))
        (expect (= attached (attach/attached-frame (merge attach/limits (wire/->engine limits)) given request)) name))))

(defdescribe attachment-production-size
  (it "uses a valid seed when a start has a 70000 character request kind"
      (let [start (get-in @fixture ["compactions" 0 "log" 0])
            value (assoc start "request_kind" (apply str (repeat 70000 "k")))
            {:strs [is_truncated frames]} (attach/open-turn (attach/compact attach/limits nil value))
            seed (first frames)]
        (expect (not (document/valid-json? "gateway" "turn_started_payload"
                                           (dissoc value "schema" "type" "session_id" "seq" "ts"))))
        (expect is_truncated)
        (expect (= (get start "turn_id") (get seed "turn_id")))
        (expect (<= (attach/json-bytes seed) (:max-seed-bytes attach/limits)))
        (check-event! seed)))
  (it "keeps the whole identity when an oversized Council author forces a seed cut"
      (let [start (get-in @fixture ["compactions" 0 "log" 0])
            value (assoc start "turn_id" (apply str (repeat 400 "😀"))
                         "council" {"entry_id" 1 "thread_id" 1 "source" "council" "content" "entry"
                                    "author_session_id" (apply str (repeat 80000 "a"))})
            step (attach/open-turn (attach/compact attach/limits nil value))
            seed (first (get step "frames"))]
        (expect (not (document/valid-json? "gateway" "turn_council" (get value "council"))))
        (expect (get step "is_truncated"))
        (expect (= (get value "turn_id") (get step "turn_id") (get seed "turn_id")))
        (expect (= (get start "created_at") (get seed "created_at")))
        (expect (= (get start "started_at") (get seed "started_at")))
        (expect (<= (attach/json-bytes seed) (:max-seed-bytes attach/limits)))
        (check-event! seed)))
  (it "fits a seed with required fields and the correlation key at their schema limits"
      (let [schema (get (document/schema-document "gateway") "$defs")
            fields (merge (get-in schema ["session_event" "properties"])
                          (get-in schema ["turn_started_payload" "properties"]))
            start (get-in @fixture ["compactions" 0 "log" 0])
            text (fn [k] (apply str (repeat (get-in fields [k "maxLength"]) "\u0000")))
            required (-> (select-keys start ["schema" "type"])
                         (assoc "seq" (get-in fields ["seq" "maximum"])
                                "ts" (get-in fields ["ts" "maximum"])
                                "session_id" (text "session_id")
                                "turn_id" (text "turn_id")
                                "idempotency_key" (text "idempotency_key")))
            value (assoc required "attachments" [{"name" (apply str (repeat 20000 "界"))}])
            seed (first (get (attach/open-turn (attach/compact attach/limits nil value)) "frames"))]
        (check-event! value)
        (expect (> (attach/json-bytes value) (:max-seed-bytes attach/limits)))
        (expect (= required (select-keys seed (keys required))))
        (expect (<= (attach/json-bytes seed) (:max-seed-bytes attach/limits)))
        (check-event! seed)))
  (it "cuts a long escaped delta without encoding any discarded text"
      (let [[start _ delta] (get-in @fixture ["compactions" 0 "log"])
            measure attach/json-bytes
            sizes (atom [])
            text (apply str (repeat 100000 "\u0000"))
            step (attach/compact attach/limits nil start)]
        (with-redefs [attach/json-bytes (fn ^long [value]
                                         (when (= "content.block.delta" (get value "type"))
                                           (swap! sizes conj (count (get value "text"))))
                                         (long (measure value)))]
          (let [state (attach/compact attach/limits step (assoc delta "text" text))
                tail (last (get (attach/open-turn state) "frames"))]
            (expect (:is-truncated state))
            (expect (<= 1 (count @sizes) 2))
            (expect (<= (apply max @sizes) (quot (:max-frame-bytes attach/limits) 6)))
            (expect (<= (measure tail) (:max-frame-bytes attach/limits)))
            (expect (= (count text) (+ (get tail "offset") (count (get tail "text")))))
            (check-event! tail)))))
  (it "keeps the UTF-8 tail without cutting a surrogate pair"
      (let [[start _ delta] (get-in @fixture ["compactions" 0 "log"])
            text (str "a" (apply str (repeat (inc (quot (:max-delta-text-bytes attach/limits) 4)) "😀")))
            step (reduce (partial attach/compact attach/limits) nil [start (assoc delta "text" text)])
            tail (last (get (attach/open-turn step) "frames"))]
        (expect (true? (:is-truncated step)))
        (expect (= 3 (get tail "offset")))
        (expect (= (subs text 3) (get tail "text")))
        (check-event! tail)))
  (it "keeps a valid start for a 300 KiB request and for an inline image"
      (let [start (get-in @fixture ["compactions" 0 "log" 0])
            large (apply str (repeat (* 300 1024) "a"))]
        (doseq [[frame descriptor] [[(assoc start "request" large "display_request" large) nil]
                                    [(assoc start "attachments" [{"name" "image.png" "mime" "image/png" "base64" large}])
                                     {"name" "image.png" "mime" "image/png"}]]]
          (let [{:strs [is_truncated frames]} (attach/open-turn (attach/compact attach/limits nil frame))
                seed (first frames)]
            (expect is_truncated)
            (expect (= "turn.started" (get seed "type")))
            (expect (<= (attach/json-bytes seed) (:max-seed-bytes attach/limits)))
            (expect (= descriptor (first (get seed "attachments"))))
            (check-event! seed))))))
