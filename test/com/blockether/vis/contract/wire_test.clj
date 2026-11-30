(ns com.blockether.vis.contract.wire-test
  "THE canonical-shape invariant. `wire/canonical` is DEFINED as what a remote
   client holds after `parse-json` ∘ `json-str`; this gate keeps the two in
   lockstep. Canonical map keys are snake_case STRINGS — never keywords, never
   kebab, never a trailing `?` (boolean-style keys become `is_*`)."
  (:require [charred.api :as json]
            [clojure.string :as str]
            [clojure.walk :as walk]
            [com.blockether.vis.contract.wire :as wire]
            [lazytest.core :refer [defdescribe expect it]]))

(def ^:private rich-fixture
  "One value exercising every wire conversion: kebab + namespaced keyword
   keys, `?` booleans, keyword/symbol/ratio/uuid/date values, string keys,
   nesting — including the string-keyed tokens/cost/utilization maps the
   engine now emits canonically at construction."
  [{:id #uuid "00000000-0000-0000-0000-000000000042"
    :user-request "hello"
    :answer-markdown "**hi**"
    :created-at (java.util.Date. 1700000000000)
    :status :completed
    :needs-input? false
    :duration-ms 812
    :tokens {"input" 11461 "output" 35 "cached" 4096 "cache_created" 12}
    :cost {"total_cost" 0.006954 "model" "gpt-4o" "provider" "openai"}
    :utilization {"last_request_tokens" 100 "saturation" 4 "headroom_tokens" 900}
    :iterations [{:thinking "t"
                  :llm-routing-trace [{:provider "x" :ok? true}]
                  :forms [{:scope "t1/i1/f1"
                           :tag :observation
                           :src "print('line one')"
                           :vis/tool-name "py3"
                           :stdout "line one
"
                           :activity {:rows [{:operation :print :summary "line one"}]}
                           :duration-ms 5}]}]}])

(defn- all-map-keys
  [x]
  (let [acc (atom [])]
    (walk/postwalk (fn [v]
                     (when (map? v) (swap! acc into (keys v)))
                     v)
                   x)
    @acc))

(defdescribe
  canonical-roundtrip-test
  (it "canonical == parse-json ∘ json-str for a rich engine value"
      (expect (= (wire/canonical rich-fixture) (wire/parse-json (wire/json-str rich-fixture)))))
  (it "namespaced keyword values keep their namespace across the wire"
      (expect (= {"status_code" "http/not-found"} (wire/canonical {:status-code :http/not-found}))))
  (it "map keys canonicalize to snake STRINGS, namespaces dropped, `?` -> `is_`"
      (expect (= {"tool_name" "rg" "duration_ms" 5 "is_llm_fallback" true}
                 (wire/canonical {:vis/tool-name "rg" :duration-ms 5 :llm-fallback? true}))))
  (it "boolean-style keyword keys become `is_*` (never a trailing `?`)"
      (expect (= {"is_starred" true "is_redacted" false "is_answer_present" true}
                 (wire/canonical {:starred? true :redacted? false :answer-present? true}))))
  (it "already-canonical string keys pass through untouched"
      (expect (= {"total_cost" 0.1 "cache_created" 2}
                 (wire/canonical {"total_cost" 0.1 "cache_created" 2})))))

(defdescribe
  canonical-key-test
  (it "every canonical map key is a snake_case string"
      (let [ks (all-map-keys (wire/canonical rich-fixture))]
        (expect (seq ks))
        (expect (every? string? ks))
        (expect (not-any? #(str/includes? % "-") ks))
        (expect (not-any? #(str/ends-with? % "?") ks))))
  (it
    "the string-keyed tokens/cost/utilization maps ride the wire IDENTICAL (no re-keying anywhere)"
    (let [m
          {:tokens {"input" 1 "cache_created" 2}
           :cost {"total_cost" 0.1 "model" "m"}
           :utilization {"saturation" 9 "headroom_tokens" 10}}

          c
          (wire/canonical m)]

      (expect (= (:tokens m) (get c "tokens")))
      (expect (= (:cost m) (get c "cost")))
      (expect (= (:utilization m) (get c "utilization"))))))

(defdescribe
  search-match-wire-test
  "Transcript-search matches carry a NESTED `hits` vector. Nesting is exactly
   where a hand-rolled encoder drifts back into keywords, so pin it."
  (it "encodes a match and its nested hits as snake_case STRING keys"
      (let [match
            {:session_id "abc"
             ;; The gateway's own relevance band travels with the match: clients
             ;; paint this order, they do not re-derive one from the flags.
             :rank 1
             :is_in_title false
             :is_in_request true
             :is_in_reply false
             :is_in_thinking false
             :request_snippet "…needle…"
             :reply_snippet nil
             :hits [{:side "request" :snippet "…needle…" :at 1700000000000}]}

            w
            (wire/canonical [match])

            hit
            (-> w
                first
                (get "hits")
                first)]

        (expect (= #{"session_id" "rank" "is_in_title" "is_in_request" "is_in_reply"
                     "is_in_thinking" "request_snippet" "reply_snippet" "hits"}
                   (set (keys (first w)))))
        (expect (= #{"side" "snippet" "at"} (set (keys hit))))
        ;; The SIDE tag is a plain string on the wire — a keyword here would
        ;; serialize as ":request" and every client would have to strip the colon.
        (expect (= "request" (get hit "side")))
        (expect (every? string? (all-map-keys w))))))

(defdescribe
  unencodable-value-test
  "Every canonical value MUST survive `json-str`. The encoder throws per FRAME
   at the transport, and `append-event!` stores the canonical event in the
   replay ring BEFORE anything encodes it — so one unencodable value inside a
   tool result silently kills the SSE connection and the `/poll` batch for the
   whole session, then again on every replay."
  (it "non-string map keys (decoded JSON / Python dicts) render as JSON keys"
      (expect (= {"1" "a" "2" "b"} (wire/canonical {1 :a 2 :b})))
      (expect (= {"null" 1 "true" 2 "2.5" 3} (wire/canonical {nil 1 true 2 2.5 3}))))
  (it "a non-finite double becomes null instead of throwing, like JSON.stringify"
      (expect (= {"v" nil} (wire/canonical {:v (/ 0.0 0.0)})))
      (expect (= {"v" nil} (wire/canonical {:v Double/POSITIVE_INFINITY})))
      (expect (= {"v" nil} (wire/canonical {:v Double/NEGATIVE_INFINITY}))))
  (it "a BigDecimal keeps the canonical == roundtrip invariant"
      (expect (= {"v" 1.5} (wire/canonical {:v 1.5M}))))
  (it "the invariant holds for every awkward scalar"
      (doseq [x [{1 :a} {nil 1} {true 1} {[1 2] :k} {:v 1.0M} {:v (/ 0.0 0.0)}
                 {:v Double/POSITIVE_INFINITY} {:v (float 0.5)} {:v (/ 1 3)} {:v (biginteger 10)}
                 {:v #{1 2}} {:v \c} {:v Long/MAX_VALUE}]]
        (expect (= (wire/canonical x) (wire/parse-json (wire/json-str x)))
                (str "roundtrip differs for " (pr-str x)))
        (let [canonical (wire/canonical x)]
          (expect (= (wire/json-str canonical) (wire/canonical-json-str canonical)))))))

(defdescribe
  wire-normalization-property-test
  (it "typed key conversion rejects ambiguity instead of overwriting a field"
      (doseq [[convert expected input]
              [[wire/->wire "1" {1 :numeric "1" :string}]
               [wire/->wire "tool_name" {:tool-name :typed "tool_name" :string}]
               [wire/->wire "id" {:left/id 1 :right/id 2}]
               [wire/->engine :a-b {"a-b" 1 "a_b" 2}]]]
        (let [error (try (convert [{:nested input}])
                         nil
                         (catch clojure.lang.ExceptionInfo e (ex-data e)))]
          (expect (= {:type :wire/key-collision :key expected} error)))))
  (it "canonical JSON retains opaque dictionary keys and round-trips numeric limits"
      (let [huge (bigint 1E10000M)
            infinite-ratio (/ (inc huge) 3)
            limits [[1E10000M nil] [-1E10000M nil] [infinite-ratio nil]
                    [(- infinite-ratio) nil] [Double/MAX_VALUE Double/MAX_VALUE]
                    [(float 0.1) 0.1]
                    [Float/MIN_VALUE 1.4E-45]
                    [Long/MIN_VALUE Long/MIN_VALUE] [Long/MAX_VALUE Long/MAX_VALUE]
                    [huge huge] [1/3 (double 1/3)]
                    [Double/NaN nil] [Float/POSITIVE_INFINITY nil]]]
        (doseq [[input value] limits
                wrap [identity vector (fn [x] {"a-b" [x] "a_b" x})]]
          (let [payload {:tool-result (wrap input)}
                canonical {"tool_result" (wrap value)}]
            (expect (= canonical (wire/canonical payload)))
            (expect (= canonical (wire/parse-json (wire/json-str payload)))))))))

(defdescribe
  json-writer-encoding-test
  (it "preserves Charred's default escaping for small and large gateway frames"
      (doseq [payload [nil rich-fixture {:text "Zażółć / \" \n \t \u2028 😀"}
                       {:text (apply str (repeat 10000 "Zażółć / 😀\n"))}]]
        (expect (= (json/write-json-str (wire/->wire payload)) (wire/json-str payload)))
        (expect (= (wire/json-str payload) (wire/canonical-json-str (wire/canonical payload))))
        (expect (= (wire/canonical payload) (wire/parse-json (wire/json-str payload)))))))

(defdescribe json-writer-allocation-test
             (it "small gateway frames do not allocate a redundant 16 KiB character buffer"
                 (let [^com.sun.management.ThreadMXBean bean
                       (java.lang.management.ManagementFactory/getThreadMXBean)

                       thread-id
                       (.getId (Thread/currentThread))

                       payload
                       {:type :iteration.completed :seq 1 :session-id "session"}]

                   (dotimes [_ 2000]
                     (wire/json-str payload))
                   (let [before (.getThreadAllocatedBytes bean thread-id)]
                     (dotimes [_ 1000]
                       (wire/json-str payload))
                     (expect (< (/ (- (.getThreadAllocatedBytes bean thread-id) before) 1000)
                                8192))))))
