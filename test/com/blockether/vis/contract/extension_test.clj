(ns com.blockether.vis.contract.extension-test
  (:require [charred.api :as json]
            [clojure.java.io :as io]
            [com.blockether.vis.contract.document :as document]
            [lazytest.core :refer [defdescribe expect it]]))

(def ^:private greeter
  (delay (json/read-json (slurp "apps/vis-docs/examples/vis-greeter/vis-extension.json"))))

(defdescribe
  extension-test
  (it "accepts the dual-runtime example" (expect (document/valid? "extension" @greeter)))
  (it "accepts the install guide example and matches its Python package metadata"
      (let [example
            (io/file "packages/vis-agent/examples/greeter")

            contract
            (json/read-json (slurp (io/file example "vis-extension.json")))

            [_ project]
            (re-find #"(?ms)^\[project\][ \t]*$(.*?)(?=^\[|\z)"
                     (slurp (io/file example "pyproject.toml")))

            fields
            (into {}
                  (map #(subvec % 1))
                  (re-seq #"(?m)^[ \t]*(name|version|description)[ \t]*=[ \t]*\"([^\"]+)\""
                          (or project "")))]

        (expect (document/valid? "extension" contract))
        (expect (= (select-keys contract ["name" "version" "description"]) fields))
        (doseq [[_ {entry "entry"}] (get contract "implementations")]
          (expect (.isFile (io/file example entry))))))
  (it "rejects invalid extension contracts"
      (let [cases (json/read-json (slurp (io/resource
                                           "vis-contract/fixtures/extension-invalid.json")))]
        (doseq [[label contract] cases]
          (expect (not (document/valid? "extension" contract)) label))))
  (it "accepts a tool with a shared result schema reference"
      (let [result {"$ref"
                    "https://vis.blockether.com/schema/language-result.json#/$defs/format_result"}]
        (expect (document/valid? "extension" (assoc-in @greeter ["tools" 0 "result"] result)))))
  (it "validates coverage inside a language test result"
      (let [result {:language "Python"
                    :total 1
                    :passed 1
                    :failed 0
                    :skipped 0
                    :duration_ms 5
                    :failures []
                    :coverage {:language "Python" :unit "lines" :covered 3 :total 4 :files []}}]
        (expect (document/valid? "language-result" "test_result" result))
        (expect (not (document/valid? "language-result"
                                      "test_result"
                                      (assoc-in result [:coverage :covered] -1)))))))
