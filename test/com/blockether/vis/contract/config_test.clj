(ns com.blockether.vis.contract.config-test
  (:require [clojure.java.io :as io]
            [com.blockether.vis.contract.wire :as wire]
            [com.blockether.vis.contract.config :as config]
            [com.blockether.vis.contract.document :as document]
            [lazytest.core :refer [defdescribe expect it]]))

(defdescribe runtime-config-schema-test
  (it "accepts open runtime IDs with the same bounds as the package store"
      (expect (not (contains? (get-in (document/schema-document "config")
                                      ["$defs" "config" "properties" "runtime"])
                              "default")))
      (doseq [id ["a" "local-runtime" (apply str (repeat 40 "a"))]]
        (expect (document/valid? "config" {"runtime" id}))
        (expect (= id (config/assert-runtime-id! id))))
      (doseq [id [nil "" "1-first" "bad_id" "bad\n" (apply str (repeat 41 "a"))]]
        (expect (not (document/valid? "config" {"runtime" id})))
        (expect (not (document/valid-json? "gateway" "session_create_request" {"runtime_id" id}))))))

(defdescribe schema-root-validates-configuration
             (it "schema root validates configuration"
                 (expect (document/valid? "config" {"titling" {"mode" "llm"}}))
                 (expect (not (document/valid? "config" {"titling" {"mode" "unknown"}})))
                 (expect (not (document/valid? "config" {"api_style_values" ["openai"]})))))

(defdescribe
  schema-root-validates-the-gateway-pairing-address
  (it "schema root validates the gateway pairing address"
      (expect (document/valid? "config" {"gateway" {"advertise" "10.0.0.5"}}))
      (expect (document/valid? "config" {"gateway" {"advertise" "https://gateway.example.com"}}))
      (expect (not (document/valid? "config" {"gateway" {"advertise" "   "}})))
      (expect (not (document/valid? "config" {"gateway" {"url" "http://10.0.0.5"}}))))
  (it "schema root validates the gateway proxy and refuses an open proxy"
      (expect (document/valid? "config"
                               {"gateway" {"proxy" {"allowed_domains" ["corp.internal" "*.acme.io"]
                                                    "denied_domains" ["vault.corp.internal"]
                                                    "ports" [443 8443]
                                                    "port" 7891}}}))
      (expect (not (document/valid? "config" {"gateway" {"proxy" {"allowed_domains" ["*"]}}})))
      (expect (not (document/valid? "config" {"gateway" {"proxy" {"allowed_domains" []}}})))
      (expect (not (document/valid? "config" {"gateway" {"proxy" {"ports" [443]}}})))
      (expect (not (document/valid? "config"
                                    {"gateway" {"proxy" {"allowed_domains" ["corp.internal"]
                                                         "mitm" true}}})))))

(defdescribe api-style-validation-and-normalization-share-the-schema
             (it "api style validation and normalization share the schema"
                 (expect (= ["anthropic" "openai" "openai-responses" "gemini"]
                            config/api-style-values))
                 (doseq [[runtime aliases]
                         {"anthropic" ["anthropic" "anthropic-messages" "anthropic_messages"
                                       "claude" "messages"]
                          "openai-compatible-chat"
                          ["openai" "openai-chat" "openai_chat" "openai-compatible"
                           "openai_compatible" "openai-compatible-chat" "openai_compatible_chat"
                           "chat" "chat-completions" "chat_completions"]
                          "openai-compatible-responses" ["openai-responses" "openai_responses"
                                                         "openai-compatible-responses"
                                                         "openai_compatible_responses" "responses"]
                          "gemini" ["gemini" "google" "google-gemini" "google_gemini"]}

                         alias
                         aliases]

                   (expect (= runtime (get config/api-style-aliases alias)) alias)
                   (expect (config/definition-valid? "apiStyle" alias) alias))
                 (expect (not (config/definition-valid? "apiStyle" "unknown")))))

(defdescribe
  selectors-derive-from-payload-constraints
  (it "selectors derive from payload constraints"
      (let [schema (document/schema-document "config")]
        (expect (= (set (get-in schema ["$defs" "workspaceEntry" "properties" "access" "enum"]))
                   config/workspace-access-values))
        (expect (= (set (get-in schema ["$defs" "workspaceOs" "enum"])) config/workspace-os-values))
        (doseq [os config/workspace-os-values]
          (expect (config/definition-valid? "workspaceWhen" {"os" os}))
          (expect (config/definition-valid? "workspaceWhen" {"os" [os]})))
        (expect (not (config/definition-valid? "workspaceWhen" {"os" ["unknown"]})))
        (expect (= (set (keys (get-in schema ["$defs" "jail" "properties"])))
                   (config/definition-property-names "jail"))))))

(defdescribe access-alias-contract-test
             (it "keeps access aliases and canonical choices in the configuration schema"
                 (doseq [definition ["workspaceEntry" "networkRule"]]
                   (let [property (get-in (document/schema-document "config")
                                          ["$defs" definition "properties" "access"])
                         accepted (set (get property "enum"))
                         aliases (get property "x-vis-enum-aliases")]

                     (expect (seq aliases))
                     (expect (every? accepted (keys aliases)))
                     (expect (every? accepted (vals aliases)))
                     (expect (not-any? aliases (vals aliases)))))))

(defdescribe opaque-runtime-settings-test
  (it "accepts opaque settings at the two runtime-owned locations"
      (let [fixture (wire/parse-json (slurp (io/resource "vis-contract/fixtures/runtime-config.json")))
            root (get-in fixture ["workspace" "filesystem" 0])]
        (expect (config/config-valid? fixture))
        (expect (config/definition-valid? "workspaceEntry" root))
        (doseq [value [{"not_an_id" {}} {"local-runtime" []} {"local-runtime" nil}]]
          (expect (not (config/config-valid? (assoc fixture "runtime_settings" value))))
          (expect (not (config/definition-valid? "workspaceEntry" (assoc root "runtime_settings" value)))))
        (expect (not (config/config-valid? (assoc fixture "python" {}))))
        (expect (not (config/definition-valid? "workspaceEntry" (assoc root "python_name" "x_path")))))))
