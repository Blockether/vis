(ns com.blockether.vis.internal.loop.transcript-property-test
  (:require [clojure.string :as str]
            [com.blockether.vis.contract.wire :as wire]
            [com.blockether.vis.internal.loop.transcript :as transcript]
            [lazytest.core :refer [defdescribe expect it]]))

(defdescribe failed-block-output
  (it "returns every printed fragment once and in order before the block error"
      (doseq [fragments [[] ["hello"] ["first" "second"] ["é" "界" "😀" "last"]]
              phase [:guest :host]
              sep ["\n" "\t"]]
        (let [markers (mapv #(str "‹" % "›") fragments)
              message (str (name phase) " error marker")
              form {:scope "t1/i1/f1" :svar/tool-call-id "call"
                    :stdout (str/join sep markers)
                    :error {:message message :data {:phase phase}}}
              result (#'transcript/iteration-results-message
                      {:tool-calls [{:id "call" :name "py3"}] :forms-vec [form]})
              body (get-in result [:content 0 :content])
              tokens (vec (re-seq #"‹[^›]+›|(?:guest|host) error marker" body))]
          (expect (= (conj markers message) tokens)
                  (pr-str {:phase phase :fragments fragments :separator sep :observed tokens}))))))

(defdescribe llm-routing-cost
  (it "names the serving route once in the string-keyed cost map of a turn"
      (doseq [[selected actual] [[[:alpha "a-1"] [:alpha "a-1"]] [[:alpha "a-1"] [:beta "b-2"]]]]
        (let [cost {"total_cost" 0.5 "provider" (name (first selected)) "model" (second selected)}
              result (transcript/attach-llm-routing-summary
                      {:cost cost}
                      {:provider (first selected) :name (second selected)}
                      {:llm-provider (first actual) :llm-model (second actual)})]
          (expect (= {"total_cost" 0.5 "provider" (name (first actual)) "model" (second actual)}
                     (wire/canonical (:cost result))))))))
