(ns com.blockether.vis.internal.inference.tensors-test
  (:require [com.blockether.vis.internal.inference.runtime :as runtime]
            [lazytest.core :refer [defdescribe expect it]])
  (:import [ai.djl.huggingface.tokenizers HuggingFaceTokenizer]
           [ai.onnxruntime OrtEnvironment OrtSession$SessionOptions]
           [com.blockether.vis.inference InferenceMetrics Tensors TokenIds]
           [com.blockether.vis.inference.decisions DecisionRunner DecisionRunner$Row]
           [java.io ByteArrayInputStream]
           [java.nio.charset StandardCharsets]
           [java.util Base64]))

(def ^:private identity-model
  ;; ONNX opset 13: FP32 x[1] -> Identity -> y[1].
  (.decode (Base64/getDecoder)
           "CAg6PgoQCgF4EgF5IghJZGVudGl0eRIIaWRlbnRpdHlaDwoBeBIKCggIARIECgIIAWIPCgF5EgoKCAgBEgQKAggBQgIQDQ=="))

(defdescribe
  pinned-output-test
  (it "writes each run into the same output buffer without closing its tensor"
      (runtime/ensure-ort!)
      (let [env (OrtEnvironment/getEnvironment)
            in (Tensors/floats 1)
            out (Tensors/floats 1)
            before (InferenceMetrics/snapshot)]
        (with-open [options (OrtSession$SessionOptions.)
                    session (.createSession env ^bytes identity-model options)
                    x (Tensors/of env in (long-array [1]))
                    y (Tensors/of env out (long-array [1]))]
          (doseq [sample [-1.25 0.125]]
            (.put in (int 0) (float sample))
            (with-open [result (Tensors/run session {"x" x} #{} {"y" y} nil)]
              (expect (identical? y (.get result (int 0))))
              (expect (= sample (double (.get out (int 0)))))))
          (expect (not (.isClosed y))))
        (let [after (InferenceMetrics/snapshot)]
          (if (Boolean/getBoolean "vis.inference.metrics")
            (do (expect (= 2 (- (.sessionRuns after) (.sessionRuns before))))
                (expect (= 2 (- (.tensorCreations after) (.tensorCreations before))))
                (expect (= (.outputReads before) (.outputReads after))))
            (expect (= before after)))))))

(defdescribe
  batch-tokenizer-test
  (it "returns the same token IDs as separate calls, without padding shorter prompts"
      (runtime/ensure-ort!)
      (let [model (str "{\"version\":\"1.0\",\"truncation\":null,\"padding\":null,"
                       "\"pre_tokenizer\":{\"type\":\"Whitespace\"},"
                       "\"model\":{\"type\":\"WordLevel\",\"unk_token\":\"[UNK]\","
                       "\"vocab\":{\"[UNK]\":0,\"a\":1,\"b\":2}}}")
            prompts (into-array String ["b a" "a" "" "c a b"])]
        (with-open [input (ByteArrayInputStream. (.getBytes model StandardCharsets/UTF_8))
                    tokenizer (HuggingFaceTokenizer/newInstance input {"padding" "false"})]
          (let [expected (mapv #(vec (TokenIds/encode tokenizer %)) prompts)
                before (InferenceMetrics/snapshot)
                batch (mapv vec (TokenIds/batch tokenizer prompts))
                after (InferenceMetrics/snapshot)]
            (expect (= [[2 1] [1] [] [0 1 2]] expected batch))
            (when (Boolean/getBoolean "vis.inference.metrics")
              (expect (= 9 (- (.tokenizerCalls after) (.tokenizerCalls before))))))))))

(def ^:private causal-model
  ;; ONNX opset 11: sum the three INT64 inputs and return the sum as FP32 logits[1,1].
  (.decode (Base64/getDecoder)
           "CAg6uwIKJgoJaW5wdXRfaWRzEgF4IglSZWR1Y2VTdW0qCwoEYXhlc0ABoAEHCjAKE2NhbmRpZGF0ZV9wb3NpdGlvbnMSAXkiCVJlZHVjZVN1bSoLCgRheGVzQAGgAQcKEAoBeAoBeRIDc3VtIgNBZGQKIwoDc3VtCg9xdWVyeV9wb3NpdGlvbnMSBnJlc3VsdCIDQWRkCiEKBnJlc3VsdBIGbG9naXRzIgRDYXN0KgkKAnRvGAGgAQISBmNhdXNhbFocCglpbnB1dF9pZHMSDwoNCAcSCQoCCAEKAxIBblomChNjYW5kaWRhdGVfcG9zaXRpb25zEg8KDQgHEgkKAggBCgMSAW1aHQoPcXVlcnlfcG9zaXRpb25zEgoKCAgHEgQKAggBYhgKBmxvZ2l0cxIOCgwIARIICgIIAQoCCAFCBAoAEAs="))

(defdescribe
  causal-buffers-test
  (it "uses the current prompt, marker positions and query position in each row"
      (runtime/ensure-ort!)
      (let [env (OrtEnvironment/getEnvironment)
            rows [(DecisionRunner$Row. [1 2 3] [4 5] 6)
                  (DecisionRunner$Row. [4] [0] 2)
                  (DecisionRunner$Row. [2 3] [1 2 3] 8)]]
        (with-open [options (OrtSession$SessionOptions.)
                    session (.createSession env ^bytes causal-model options)]
          (let [before (InferenceMetrics/snapshot)
                logits (mapv vec (DecisionRunner/causal env session rows true))
                after (InferenceMetrics/snapshot)]
            (expect (= [[21.0] [6.0] [19.0]] logits))
            (when (Boolean/getBoolean "vis.inference.metrics")
              (expect (= 3 (- (.sessionRuns after) (.sessionRuns before))))
              (expect (= 7 (- (.tensorCreations after) (.tensorCreations before))))))))))
