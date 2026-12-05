(ns com.blockether.vis.contract.runtime-protocol-test
  (:require [charred.api :as json]
            [clojure.java.io :as io]
            [com.blockether.vis.contract.document :as document]
            [lazytest.core :refer [defdescribe expect it]])
  (:import [java.io ByteArrayOutputStream]
           [java.nio.charset StandardCharsets]
           [java.util Base64]))

(defn- fixture
  "Read the shared cases for a schema."
  [schema-name]
  (-> (str "vis-contract/fixtures/" schema-name ".json") io/resource slurp json/read-json))

(defn- explain-case
  [schema-name {:strs [definition value]}]
  (if definition
    (document/explain schema-name definition value)
    (document/explain schema-name value)))

(defdescribe
  runtime-contract-fixtures-test
  (it "accepts each valid descriptor, package tool payload and worker frame"
      (doseq [schema-name ["runtime-package" "runtime-protocol"]]
        (let [cases (get (fixture schema-name) "valid")]
          (expect (seq cases))
          (doseq [[label {:strs [value] :as test-case}] cases]
            (expect (nil? (explain-case schema-name test-case)) label)
            (when (and (map? value) (or (contains? value "id") (contains? value "event")))
              (expect (nil? (document/explain schema-name value)) label))))))
  (it "rejects each invalid case for its named rule"
      (doseq [schema-name ["runtime-package" "runtime-protocol"]]
        (let [cases (get (fixture schema-name) "invalid")]
          (expect (seq cases))
          (doseq [[label {:strs [rule value] :as test-case}] cases]
            (let [explanation (explain-case schema-name test-case)]
              (expect (contains? (set (map :keyword (:errors explanation))) rule) label)
              (expect (seq (document/explain-text explanation value)) label)))))))

(defdescribe session-service-fixtures-test
             (it "validates the session service values independently of their worker frames"
                 (let [{:strs [valid invalid]} (fixture "session-services")]
                   (doseq [[label test-case] valid]
                     (expect (nil? (explain-case "session-services" test-case)) label))
                   (doseq [[label test-case] invalid]
                     (expect (some? (explain-case "session-services" test-case)) label)))))

(defdescribe
  runtime-contract-bounds-test
  (it "limits inline runtime text by its UTF-8 size"
      (let [session {"tool" {"name" "ex" "source_parameter" "code" "description" "Run example code."}
                     "state" {"ephemeral" "No saved state."}
                     "prompts" {"core" "Use example syntax." "capabilities" "Run code."}}]
        (doseq [[path limit] [[["tool" "description"] 4096]
                              [["prompts" "core"] 32768]
                              [["prompts" "capabilities"] 32768]]]
          (let [text (apply str (repeat (quot limit 2) "é"))
                explain #(document/explain "runtime-package" "session" (assoc-in session path %))]
            (expect (nil? (explain text)))
            (expect (= "x-vis-max-bytes" (-> (explain (str text "a")) :errors first :keyword)))
            (expect (= "maxLength" (-> (explain (apply str (repeat (inc limit) "a")))
                                        :errors first :keyword)))))))
  (it "bounds the snapshot line, fold template and guide text"
      (let [valid? #(document/valid? "runtime-package" "session_presentation" %)]
        (expect (valid? {"context_intro" (apply str (repeat 512 "a"))
                         "fold_call" "run({scope})"}))
        (doseq [presentation [{"context_intro" (apply str (repeat 513 "a"))}
                              {"context_intro" "First line.\nSecond line."}
                              {"context_intro" "First line.\u2028Second line."}
                              {"fold_call" "run()"}
                              {"fold_call" "run({scope}, {scope})"}
                              {"fold_call" "run({scope},\u2028{scope})"}
                              {"fold_call" (str (apply str (repeat 1024 "a")) "{scope}")}
                              {"guides" {"unknown" "Not a host capability."}}
                              {"guides" {"shell" (apply str (repeat 4097 "a"))}}]]
          (expect (not (valid? presentation)) (pr-str (keys presentation))))))
  (it "limits the number and length of command arguments"
      (let [long-argument (apply str (repeat 1024 "a"))]
        (expect (document/valid? "runtime-package" "argv" (vec (repeat 64 long-argument))))
        (expect (not (document/valid? "runtime-package" "argv" (vec (repeat 65 "a")))))
        (expect (not (document/valid? "runtime-package" "argv" [(str long-argument "a")])))))
  (it "limits the number and length of environment variable requests"
      (let [rows (mapv (fn [n] {"name" (str "EXAMPLE_" n)}) (range 16))
            long-name (apply str (repeat 64 "A"))]
        (expect (document/valid? "runtime-package" "sandbox" {"environment" rows}))
        (expect (not (document/valid? "runtime-package" "sandbox"
                                      {"environment" (conj rows {"name" "EXAMPLE_EXTRA"})})))
        (expect (document/valid? "runtime-package" "sandbox" {"environment" [{"name" long-name}]}))
        (expect (not (document/valid? "runtime-package" "sandbox"
                                      {"environment" [{"name" (str long-name "A")}]})))))
  (it "limits open runtime IDs to 40 characters"
      (let [long-id (apply str (repeat 40 "a"))]
        (expect (document/valid? "runtime-package" "runtime_id" long-id))
        (expect (not (document/valid? "runtime-package" "runtime_id" (str long-id "a"))))))
  (it "limits each part of an implementation to 1024 characters"
      (let [part (apply str (repeat 1024 "a"))]
        (expect (document/valid? "runtime-protocol" "implementation" part))
        (expect (document/valid? "runtime-protocol" "implementation" (str part "#" part)))
        (expect (not (document/valid? "runtime-protocol" "implementation" (str part "a#entry"))))
        (expect (not
                  (document/valid? "runtime-protocol" "implementation" (str "entry#" part "a"))))))
  (it "uses the source bound for a replacement and still accepts a check-only reply"
      (let [source (apply str (repeat 1048576 "a"))]
        (expect (document/valid? "runtime-protocol" "check_source_result" {"problems" []}))
        (expect (document/valid? "runtime-protocol"
                                 "check_source_result"
                                 {"problems" [] "source" source}))
        (expect (not (document/valid? "runtime-protocol"
                                      "check_source_result"
                                      {"problems" [] "source" (str source "a")})))))
  (it "publishes the bind prompt byte limit and rejects an overlong string"
      (let [limit
            (get-in (document/schema-document "runtime-protocol")
                    ["$defs" "bind_result" "properties" "prompt" "x-vis-max-bytes"])

            prompt
            (apply str (repeat limit "a"))]

        (expect (= 16384 limit))
        (expect (document/valid? "runtime-protocol" "bind_result" {"bound" [] "prompt" prompt}))
        (expect (not (document/valid? "runtime-protocol"
                                      "bind_result"
                                      {"bound" [] "prompt" (str prompt "a")}))))))


(defn- service-valid?
  [op phase value]
  (let [path (get-in (document/schema-document "extension-host") ["x-vis-services" op phase "$ref"])]
    (and path (document/valid? "extension-host" (subs path (count "#/$defs/")) value))))

(defdescribe gateway-stream-contract-test
  (it "validates negotiated v1 stream frames and their service data"
      (let [{:strs [hello exchanges]} (fixture "gateway-stream")]
        (expect (document/valid? "runtime-protocol" "hello_request" (get hello "host")))
        (expect (document/valid? "runtime-protocol" "hello_result" (get-in hello ["guest" "value"])))
        (doseq [[name steps] exchanges
                {:strs [guest host]} steps]
          (expect (document/valid? "runtime-protocol" guest) name)
          (when host (expect (document/valid? "runtime-protocol" host) name))
          (when-let [op (get guest "service")]
            (expect (= (not= "invalid_open" name) (service-valid? op "payload" (get guest "payload"))) name)
            (when (contains? host "value")
              (expect (= (get guest "id") (get host "id")) name)
              (expect (service-valid? op "result" (get host "value")) name))))))
  (it "keeps UTF-8 bytes intact across chunks"
      (let [steps (get-in (fixture "gateway-stream") ["exchanges" "clean_eof"])
            joined (ByteArrayOutputStream.)]
        (doseq [{:strs [host]} steps
                :let [data (get-in host ["value" "data"])]
                :when data]
          (.writeBytes joined (.decode (Base64/getDecoder) ^String data)))
        (expect (= "id: 7\nevent: update\ndata: {\"word\":\"café\"}\n\n"
                   (.toString joined StandardCharsets/UTF_8)))))
  (it "refuses a session selector, invalid cursor, and non-SSE headers"
      (doseq [payload [{"session_id" "another"} {"cursor" -1} {"cursor" 0.25}
                       {"cursor" 9007199254740992}]]
        (expect (not (service-valid? "gateway-stream-open" "payload" payload))))
      (expect (not (service-valid? "gateway-stream-open" "result"
                                  {"stream" 1 "status" 200 "headers" {"set-cookie" "blocked"}}))))
  (it "accepts at most 8192 decoded bytes and requires padded base64"
      (let [{:strs [repeat_byte decoded_size prefix]} (get (fixture "gateway-stream") "invalid_chunk")
            encoded (fn [n] (.encodeToString (Base64/getEncoder) (byte-array n (byte repeat_byte))))]
        (expect (service-valid? "gateway-stream-read" "result" (assoc prefix "data" (encoded (dec decoded_size)))))
        (expect (not (service-valid? "gateway-stream-read" "result" (assoc prefix "data" (encoded decoded_size)))))
        (doseq [value ["" "fA" "fA==\n" "=AAA"]]
          (expect (not (service-valid? "gateway-stream-read" "result" (assoc prefix "data" value))))))))
