(ns com.blockether.vis.internal.gateway.server.transport.sse-property-test
  (:require [clojure.string :as str]
            [com.blockether.vis.contract.document :as document]
            [com.blockether.vis.contract.gateway :as gateway]
            [com.blockether.vis.contract.wire :as wire]
            [com.blockether.vis.internal.gateway.server.transport.sse :as sse]
            [lazytest.core :refer [defdescribe expect it]])
  (:import [java.nio.charset StandardCharsets]))

(defn- byte-size [^String s] (alength (.getBytes s StandardCharsets/UTF_8)))

(defn- frame-size [event]
  (byte-size (str "id: " (get event "seq") "\nevent: " (get event "type")
                  "\ndata: " (wire/canonical-json-str event) "\n\n")))

(defn- decode [event]
  (let [frame (sse/sse-frame event)
        [cursor type data] (str/split-lines frame)]
    [(byte-size frame) cursor type (wire/parse-json (subs data 6))]))

(defn- valid-payload? [event]
  (let [schema (get gateway/session-event-payloads (get event "type"))]
    (and schema (document/valid-json? "gateway" schema
                                     (apply dissoc event ["schema" "seq" "ts" "session_id" "type"])))))

(defdescribe session-frame-size
  (it "keeps the replay cursor and gives a repair marker only above the byte limit"
      (doseq [text ["a" "é" "界" "😀" "\n\t\""]
              offset [-1 0 1]]
        (let [event {"schema" 1 "seq" 42 "ts" 1 "type" "block.output"
                     "session_id" "s1" "turn_id" "t1" "form_index" 0 "stdout" ""}
              cap sse/max-frame-bytes
              available (- (+ cap offset) (frame-size event))
              unit (- (frame-size (assoc event "stdout" text)) (frame-size event))
              body (str (.repeat ^String text (int (quot available unit)))
                        (.repeat "x" (int (rem available unit))))
              event (assoc event "stdout" body)
              [size cursor type payload] (decode event)
              elided? (pos? offset)
              witness (pr-str {:text text :offset offset :bytes size :type type})]
          (expect (<= size cap) witness)
          (expect (= "id: 42" cursor) witness)
          (expect (= (if elided? "event: event.elided" "event: block.output") type) witness)
          (expect (valid-payload? payload) witness)
          (expect (= (select-keys event ["seq" "session_id" "turn_id"])
                     (select-keys payload ["seq" "session_id" "turn_id"])) witness)
          (if elided?
            (expect (= ["block.output" "frame_size" nil]
                       (mapv payload ["event_type" "reason" "stdout"])) witness)
            (expect (= event payload) witness)))))
  (it "keeps a session repair marker when optional resource IDs do not fit"
      (let [large (.repeat "界" (int sse/max-frame-bytes))
            event {"schema" 1 "seq" 43 "ts" 1 "type" "view.patch"
                   "session_id" "s1" "turn_id" large "view_id" large}
            [size cursor type payload] (decode event)]
        (expect (<= size sse/max-frame-bytes))
        (expect (= ["id: 43" "event: event.elided"] [cursor type]))
        (expect (= [43 "s1" "view.patch" nil nil]
                   (mapv payload ["seq" "session_id" "event_type" "turn_id" "view_id"])))
        (expect (valid-payload? payload)))))
