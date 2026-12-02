(ns com.blockether.vis.internal.inference.qwen-runner-test
  (:require [clojure.java.io :as io]
            [clojure.java.shell :as shell]
            [com.blockether.vis.internal.inference.runtime :as runtime]
            [com.blockether.vis.test-temp :as test-temp]
            [lazytest.core :refer [defdescribe expect it]])
  (:import [ai.onnxruntime OrtEnvironment]
           [com.blockether.vis.inference InferenceMetrics]
           [com.blockether.vis.inference.qwen QwenGenerator QwenGraphs QwenPrompt$Prefill]
           [java.io File OutputStream]
           [java.util Base64]
           [java.util.function IntConsumer]))

(def ^:private eos-graph
  ;; ONNX opset 13: emit a single peaked logit row with EOS at index 1.
  (.decode (Base64/getDecoder)
           "CAg6kwMKLRIEYmVzdCIIQ29uc3RhbnQqGwoFdmFsdWUqDwgBCAEQBzoBAUIEYmVzdKABBAosEgV3aWR0aCIIQ29uc3RhbnQqGQoFdmFsdWUqDRAHOgKAGEIFd2lkdGigAQQKNhIGc2NvcmVzIghDb25zdGFudCoiCgV2YWx1ZSoWCAIQASIIAADIwgAAyEJCBnNjb3Jlc6ABBAolCgRiZXN0CgV3aWR0aAoGc2NvcmVzEgZsb2dpdHMiBk9uZUhvdAohCg1pbnB1dHNfZW1iZWRzEgZoaWRkZW4iCElkZW50aXR5Eghxd2VuLWVvc1okCg1pbnB1dHNfZW1iZWRzEhMKEQgBEg0KAggBCgIIAQoDCIAQWiIKDHBvc2l0aW9uX2lkcxISChAIBxIMCgIIAwoCCAEKAggBWiAKDmF0dGVudGlvbl9tYXNrEg4KDAgHEggKAggBCgIIAWIdCgZsb2dpdHMSEwoRCAESDQoCCAEKAggBCgMIgBhiHQoGaGlkZGVuEhMKEQgBEg0KAggBCgIIAQoDCIAQQgQKABAN"))

(defn- write-bundle!
  [root folder models]
  (let [^File dir (io/file root folder)]
    (.mkdir dir)
    (spit (io/file dir "config.json") "{}")
    ;; Only the talker runs. The other files let QwenGraphs open both bundles.
    (doseq [model models]
      (with-open [^OutputStream out (io/output-stream (io/file dir (str model ".onnx")))]
        (.write out ^bytes eos-graph)))
    (.toPath dir)))

(defn early-eos-counts
  "Run this probe in a fresh JVM with inference metrics on."
  []
  (runtime/ensure-ort!)
  (let [env (OrtEnvironment/getEnvironment)
        root (test-temp/temp-dir "vis-qwen-eos-")
        shared (write-bundle! root "shared" ["talker_cache" "text_embed" "codec_embed"
                                              "residual_embed" "code_predictor_loop" "tok_decoder"])
        base (write-bundle! root "base" ["codec_embed" "residual_embed" "speaker_encoder" "tok_encoder"])
        export (write-bundle! root "export" ["talker_cache" "text_embed" "code_predictor_step"
                                              "code_predictor_embed"])
        prompt (QwenPrompt$Prefill. (float-array 2048) 1 (float-array 2048))
        report (reify IntConsumer (accept [_ _] (throw (AssertionError. "Unexpected frame"))))]
    (mapv (fn [[dir exported]]
            (with-open [graphs (QwenGraphs/open env dir shared exported)]
              (let [noise (long-array [7])
                    before (InferenceMetrics/snapshot)
                    frames (QwenGenerator/generate graphs prompt 1 4 noise report nil)
                    after (InferenceMetrics/snapshot)]
                [(alength frames) (aget noise 0)
                 (- (.sessionRuns after) (.sessionRuns before))
                 (- (.tensorCreations after) (.tensorCreations before))])))
          [[shared nil] [base export]])))

(defdescribe early-eos-test
  (it "creates only the four talker tensors when the first draw is EOS"
      (let [{:keys [exit out err]}
            (shell/sh (str (io/file (System/getProperty "java.home") "bin" "java"))
                      "--enable-native-access=ALL-UNNAMED" "--enable-preview"
                      "-Dvis.inference.metrics=true"
                      (str "-Djava.io.tmpdir=" (System/getProperty "java.io.tmpdir"))
                      "-cp" (System/getProperty "java.class.path") "clojure.main"
                      "-e" (str "(require 'com.blockether.vis.internal.inference.qwen-runner-test)"
                                "(prn (com.blockether.vis.internal.inference.qwen-runner-test/early-eos-counts))"))]
        (expect (zero? exit) err)
        (expect (= (str "[[0 -7046029254386353124 1 4] [0 -7046029254386353124 1 4]]"
                        (System/lineSeparator))
                   out)))))
