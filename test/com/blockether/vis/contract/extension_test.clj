(ns com.blockether.vis.contract.extension-test
  (:require [charred.api :as json]
            [clojure.java.io :as io]
            [com.blockether.vis.contract.document :as document]
            [com.blockether.vis.internal.extension.babashka-declaration :as babashka]
            [com.blockether.vis.internal.extension.declaration :as declaration]
            [com.blockether.vis.internal.extension.implementation :as implementation]
            [com.blockether.vis.internal.python.declaration :as python]
            [lazytest.core :refer [defdescribe expect it]]))

(def ^:private greeter
  (delay (json/read-json (slurp "apps/vis-docs/examples/vis-greeter/vis-extension.json"))))

(defdescribe
  extension-test
  (it "accepts the dual-runtime example" (expect (document/valid? "extension" @greeter)))
  (it "accepts Babashka-only and Python-only version 2 descriptors"
      (let [fixture
            (json/read-json (slurp (io/resource "vis-contract/fixtures/extension-v2.json")))

            python-only
            (-> fixture
                (assoc "implementations" {"python" {"entry" "extension.py"}})
                (update "tools"
                        #(mapv (fn [tool]
                                 (dissoc tool "handler"))
                               %))
                (dissoc "groups"))]

        (expect (document/valid? "extension" fixture))
        (expect (document/valid? "extension" python-only))
        (expect (not (document/valid? "extension"
                                      (assoc-in fixture ["tools" 0 "parameters" 0 "keyword_only"] "yes"))))
        (expect (= fixture
                   (babashka/read-file!
                     (io/file "test/resources/extensions/babashka-v2/babashka/extension.bb"))))))
  (it "validates the same callback rows for both version 2 implementations"
      (let [fixture
            (babashka/read-file! (io/file "test/resources/extensions/babashka-callbacks.bb"))

            v1
            (json/read-json (slurp "test/resources/extensions/babashka-v1/vis-extension.json"))

            python-only
            (-> fixture
                (assoc "tools" []
                       "implementations" {"python" {"entry" "extension.py"}}))]

        (expect (document/valid? "extension" fixture))
        (expect (not (document/valid? "extension" (assoc v1 "context" (get fixture "context")))))
        (expect (document/valid? "extension" python-only))
        (expect (not (document/valid? "extension" (assoc-in fixture ["keybindings" 0 "run"] true))))
        (expect (not (document/valid? "extension" (assoc-in fixture ["hooks" 0 "ops"] []))))
        (expect (= fixture (implementation/validate! fixture)))
        (doseq [invalid [(update fixture "hooks" conj (first (get fixture "hooks")))
                         (assoc-in fixture ["hooks" 2 "is_async"] true)]]
          (expect (try (implementation/validate! invalid)
                       false
                       (catch clojure.lang.ExceptionInfo e (:vis/user-error (ex-data e))))))))
  (it "validates a Python declaration before binding its callbacks"
      (let [fixture
            (json/read-json (slurp (io/resource
                                     "vis-contract/fixtures/extension-declaration.json")))

            reg
            (python/registration fixture)]

        (expect (= fixture (declaration/validate! fixture)))
        (expect (= {"__vis_callable__" "guard"} (get-in reg ["op_hooks" 0 "fn"])))
        (expect (= {"__vis_callable__" "read"} (get-in reg ["settings" 0 "read"])))
        (expect (= {"__vis_callable__" "token"} (get-in reg ["providers" 0 "get_token_fn"])))
        (expect (= ":home" (get-in reg ["session_app" "open"])))
        (expect (try (python/registration (assoc-in fixture ["hooks" 0 "handler"] {"invalid" true}))
                     false
                     (catch clojure.lang.ExceptionInfo e (:vis/user-error (ex-data e)))))))
  (it "reads the authored declaration of the dual-runtime example"
      (expect (= @greeter
                 (implementation/read-source!
                   (.getCanonicalFile (io/file "apps/vis-docs/examples/vis-greeter"))))))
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
      (doseq [fixture
              ["extension-invalid.json" "extension-v2-invalid.json"]

              [label contract]
              (json/read-json (slurp (io/resource (str "vis-contract/fixtures/" fixture))))]

        (expect (not (document/valid? "extension" contract)) label)))
  (it "accepts package result definitions and refuses invalid or dangling definitions"
      (let [fixture (json/read-json (slurp (io/resource "vis-contract/fixtures/extension-definitions.json")))]
        (expect (document/valid? "extension" fixture))
        (expect (not (document/valid? "extension" (assoc fixture "$defs" {"bad/name" true}))))
        (expect (not (document/valid? "extension" (assoc-in fixture ["$defs" "UserName"] 12))))
        (let [limit (get-in (document/schema-document "extension")
                            ["properties" "$defs" "maxProperties"])
              defs (into {} (map #(vector (str "Result" %) true)) (range (inc limit)))]
          (expect (not (document/valid? "extension" (assoc fixture "tools" [] "$defs" defs)))))
        (doseq [[path owner ref]
                [[["tools" 0 "result"] "lookup" "#/$defs/Missing"]
                 [["$defs" "LookupResult" "properties" "user_name"] "LookupResult" "#/$defs/Absent"]]]
          (let [invalid (assoc-in fixture path {"$ref" ref})
                text (document/explain-text (document/explain "extension" invalid) invalid)]
            (expect (re-find (re-pattern owner) text))
            (expect (.contains ^String text ref))))))
  (it "projects package definitions from a Babashka terminal form"
      (let [source (str "(ns fixture.core) (defn- lookup [] {}) "
                        "{:vis/extension {:name \"vis-definitions\" :description \"Return a name.\" "
                        "\"$defs\" {\"UserName\" {\"type\" \"object\" \"properties\" {\"user-name\" true}}} "
                        ":tools [{:id :lookup :doc \"Return a name.\" :fn #'lookup :parameters [] "
                        ":result {\"$ref\" \"#/$defs/UserName\"}}]}}")
            descriptor (babashka/read-source! "extension.bb" source)]
        (expect (= {"UserName" {"type" "object" "properties" {"user-name" true}}}
                   (get descriptor "$defs")))))
  (it "refuses package reference cycles that do not descend into the result"
      (let [fixture (json/read-json (slurp (io/resource "vis-contract/fixtures/extension-definitions.json")))
            cycle (assoc fixture "$defs" {"LookupResult" {"allOf" [{"$ref" "#/$defs/UserName"}]}
                                           "UserName" {"$ref" "#/$defs/LookupResult"}})
            text (document/explain-text (document/explain "extension" cycle) cycle)]
        (expect (re-find #"cycle.*#/\$defs/" text))))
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
