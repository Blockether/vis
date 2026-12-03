(ns com.blockether.vis.internal.gateway.server.decisions-test
  (:require [lazytest.core :refer [defdescribe expect it]]
            [com.blockether.vis.contract.document :as document]
            [com.blockether.vis.contract.wire :as wire]
            [com.blockether.vis.internal.decisions.assets :as assets]
            [com.blockether.vis.internal.decisions.core :as decisions]
            [com.blockether.vis.internal.gateway.server.decisions :as api])
  (:import [java.io ByteArrayInputStream]
           [java.nio.charset StandardCharsets]))

(defdescribe
  decision-input-limit-response
  (it "returns a distinct HTTP 400 with safe token counts"
      ;; #295: carry the encoder budget across the real gateway error envelope.
      (with-redefs [decisions/infer! (fn [_]
                                       (throw (ex-info
                                                "This exception has private input."
                                                {:type :decisions/input-too-long
                                                 :input-tokens 780
                                                 :max-input-tokens 512
                                                 :state "private state"})))]
        (let [response ((get api/handlers [:post "/v1/systemone"])
                         {:body (ByteArrayInputStream. (.getBytes "{}" StandardCharsets/UTF_8))})
              body (wire/parse-json (:body response))]

          (expect (= 400 (:status response)))
          (expect (= {"error" {"type" "input-too-long"
                               "message" (decisions/input-limit-message 780 512)
                               "is_public" true
                               "input_tokens" 780
                               "max_input_tokens" 512}}
                     body))
          (expect (document/valid-json? "gateway" "error_response" body))
          (expect (document/valid-json? "gateway" "decision_input_limit_error" (get body "error")))
          (expect (not (document/valid-json? "gateway"
                                             "error_response"
                                             (update body "error" dissoc "input_tokens"))))))))

(defdescribe
  decision-code-ownership
  (it "uses the configured wire code at the HTTP boundary"
      (with-redefs-fn {#'api/input-limit-code "schema-test-code"
                       #'decisions/infer! (fn [_]
                                            (throw (ex-info "Limit"
                                                            {:type :decisions/input-too-long
                                                             :input-tokens 2
                                                             :max-input-tokens 1})))}
        #(let [response
               ((get api/handlers [:post "/v1/systemone"])
                 {:body (ByteArrayInputStream. (.getBytes "{}" StandardCharsets/UTF_8))})]
           (expect (= "schema-test-code"
                      (get-in (wire/parse-json (:body response)) ["error" "type"])))))))

(defdescribe openai-provider-unavailable-response
             (it "returns HTTP 409 when an OpenAI decision model has no usable API key"
                 (with-redefs [decisions/infer!
                               (fn [_]
                                 (throw (ex-info "OpenAI decision models need an OpenAI API key."
                                                 {:type :decisions/provider-unavailable})))]
                   (let [response ((get api/handlers [:post "/v1/systemone"])
                                    {:body (ByteArrayInputStream.
                                             (.getBytes "{}" StandardCharsets/UTF_8))})
                         body (wire/parse-json (:body response))]

                     (expect (= 409 (:status response)))
                     (expect (= {"type" "error" "reason" "provider-unavailable" "is_public" true
                                 "message" "OpenAI decision models need an OpenAI API key."}
                                (get body "error")))
                     (expect (document/valid-json? "gateway" "error_response" body))))))

(defdescribe
  unavailable-precision-response
  (it "returns HTTP 409 when a pinned model has no INT8 archive"
      (let [model (update (assets/entry "gliner2.5-small") :artifacts dissoc :inference-int8)
            request (wire/json-str {"model" (:id model) "precision" "int8"
                                    "state" "hello" "questions" {}})]
        (with-redefs [assets/manifest (constantly [model])]
          (let [response ((get api/handlers [:post "/v1/systemone"])
                          {:body (ByteArrayInputStream.
                                   (.getBytes ^String request StandardCharsets/UTF_8))})
                body (wire/parse-json (:body response))]
            (expect (= 409 (:status response)))
            (expect (= {"type" "error" "reason" "unknown-artifact" "is_public" true
                        "message" "Select an available precision for the decision model."}
                       (get body "error")))
            (expect (document/valid-json? "gateway" "error_response" body)))))))
