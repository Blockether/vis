(ns com.blockether.vis.internal.speech.cli-test
  (:require [com.blockether.vis.internal.speech.cli :as speech]
            [com.blockether.vis.internal.config.core :as config]
            [com.blockether.vis.internal.gateway.client :as client]
            [com.blockether.vis.internal.gateway.discovery :as discovery]
            [lazytest.core :refer [defdescribe expect it]]))

 ;; Regression, user report: local speech required an AI provider to create a temporary session.
(defdescribe local-speech-without-a-session-test
             (it "synthesizes and transcribes without creating a conversation"
                 (let [calls
                       (atom [])

                       audio
                       (java.io.File/createTempFile "vis-speech-cli-test" ".wav")]

                   (try (with-redefs [config/init-cli!
                                      (fn [])

                                      client/create-session!
                                      (fn [_]
                                        (throw (ex-info "No AI provider" {})))

                                      client/synthesize-speech!
                                      (fn [sid text opts]
                                        (swap! calls conj [:say sid text opts])
                                        audio)

                                      client/transcribe-audio!
                                      (fn [sid path opts]
                                        (swap! calls conj [:transcribe sid path opts])
                                        "hello")]

                          (#'speech/speech-say-command {"text" "hello"} [])
                          (#'speech/speech-transcribe-command {"file" (str audio)} [])
                          (expect (= [[:say nil "hello" {:engine-id "piper-local" :voice-id nil}]
                                      [:transcribe nil (str audio) {}]]
                                     @calls)))
                        (finally (.delete audio))))))

(defdescribe
  speech-command-test
  (it "downloads every family it may fetch unless specific families were named"
      (expect (= [:parakeet :piper :pocket-tts] (#'speech/download-families {})))
      (expect (= [:parakeet :piper :pocket-tts] (#'speech/download-families {"all" true})))
      (expect (= [:pocket-tts] (#'speech/download-families {"pocket-tts" true})))
      ;; VibeVoice is 3.9 GB, so it comes only by name, also beside --all.
      (expect (= [:vibevoice :vibevoice-asr]
                 (#'speech/download-families {"vibevoice" true "vibevoice-asr" true})))
      (expect (= [:parakeet :piper :pocket-tts :vibevoice]
                 (#'speech/download-families {"all" true "vibevoice" true})))
      ;; Qwen3-TTS is 3.7 GB and also comes only by name.
      (expect (= [:qwen] (#'speech/download-families {"qwen" true}))))
  (it "does not start a gateway for speech diagnostics"
      (let [starts (atom 0)]
        (with-redefs [client/remote-gateway (constantly nil)
                      config/resolve-db-spec (constantly :memory)
                      discovery/read-registry (constantly nil)
                      client/ensure-gateway! (fn [] (swap! starts inc) (throw (ex-info "No gateway" {})))]
          (let [msgs (speech/doctor-fn {})]
            (expect (some #(re-find #"gateway unavailable" (:message %)) msgs))
            (expect (zero? @starts))))))
  (it "runs diagnostics from one gateway-owned model snapshot"
      (let [calls (atom 0)]
        (with-redefs [speech/model-status (fn [_]
                                            (swap! calls inc)
                                            {:parakeet {:state :ready :installed? true}
                                             :speech {:piper {:state :ready}
                                                      :pocket-tts {:state :ready}}})]
          (let [msgs (speech/doctor-fn {})]
            (expect (= 1 @calls))
            (expect (= [::speech/runtime ::speech/parakeet ::speech/speech ::speech/pocket-speech]
                       (mapv :check-id msgs)))
            (expect (every? #(= :info (:level %)) msgs))))))
  (it "warns for every absent gateway speech model"
      (with-redefs [speech/model-status (constantly {:parakeet {:state :ready :installed? true}
                                                     :speech {:piper {:state :absent}
                                                              :pocket-tts {:state :absent}}})]
        (let [by-id (into {} (map (juxt :check-id identity)) (speech/doctor-fn {}))]
          (expect (= :warn (:level (::speech/speech by-id))))
          (expect (re-find #"--piper" (:remediation (::speech/speech by-id))))
          (expect (= :warn (:level (::speech/pocket-speech by-id))))
          (expect (re-find #"--pocket-tts" (:remediation (::speech/pocket-speech by-id))))))))
