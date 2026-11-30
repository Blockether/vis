(ns com.blockether.vis.contract.wire-property-test
  (:require [clojure.string :as str]
            [com.blockether.vis.contract.wire :as wire]
            [com.blockether.vis.internal.gateway.server.transport.sse :as sse]
            [lazytest.core :refer [defdescribe expect it]])
  (:import [java.time Instant]
           [java.util Date Random UUID]))

(def ^:private scalars
  [[nil nil] [true true] [false false] [9223372036854775807 9223372036854775807]
   [1/8 0.125] [1.25M 1.25] [(float 0.1) 0.1] [1E+309M nil] [-1E+309M nil] [Double/NaN nil] [Double/POSITIVE_INFINITY nil]
   [Float/NEGATIVE_INFINITY nil] ["界\n😀" "界\n😀"] [:n/value "n/value"]
   ['n/value "n/value"] [(Date. 123) 123] [(Instant/ofEpochMilli -123) -123]
   [(UUID. 0 42) "00000000-0000-0000-0000-00000000002a"]])

(defn- sample
  [^Random rng depth [value expected]]
  (if (zero? depth)
    [value expected]
    (let [extra (nth scalars (.nextInt rng (count scalars)))
          [a ea] (sample rng (dec depth) [value expected])
          [b eb] extra]
      (case (.nextInt rng 3)
        0 [[a b] [ea eb]]
        1 [{:ns/tool-name a 'ns/ready? b} {"tool_name" ea "is_ready" eb}]
        2 [{"keep-this" a 17 b} {"keep-this" ea "17" eb}]))))

(defdescribe wire-values
  (it "preserves supported data when it encodes a complete event"
      (let [seed 115
            rng (Random. seed)]
        (dotimes [i 256]
          (let [[value expected] (sample rng (inc (.nextInt rng 4))
                                        (nth scalars (mod i (count scalars))))
                canonical (wire/canonical value)
                witness (pr-str {:seed seed :trial i :value value})]
            (expect (= expected canonical) witness)
            (expect (= expected (wire/parse-json (wire/json-str value))) witness)
            (expect (= expected (wire/parse-json (wire/canonical-json-str canonical))) witness)))))
  (it "lets readers decode the next event after one with a non-finite number"
      (doseq [bad [Double/NaN Double/POSITIVE_INFINITY Float/NEGATIVE_INFINITY]]
        (let [events (mapv wire/canonical [{:seq 1 :type "probe" :v bad}
                                           {:seq 2 :type "probe" :v "next"}])
              stream (apply str (map sse/sse-frame events))
              bodies (into []
                           (comp (filter #(str/starts-with? % "data: "))
                                 (map #(wire/parse-json (subs % 6))))
                           (str/split-lines stream))]
          (expect (= [[1 nil] [2 "next"]] (mapv #(mapv % ["seq" "v"]) bodies)) (pr-str bad)))))
  (it "normalizes either spelling and rejects ambiguous boolean keys"
      (doseq [v [true false nil]]
        (expect (= {"is_ready" v} (wire/canonical {:ready? v})))
        (expect (= {"is_ready" v} (wire/canonical {:is-ready v})))
        (let [error (try (wire/canonical (array-map :ready? v :is-ready v)) nil
                         (catch clojure.lang.ExceptionInfo e (ex-data e)))]
          (expect (= {:type :wire/key-collision :key "is_ready"} error))))))
