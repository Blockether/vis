(ns com.blockether.vis.internal.extension.babashka-declaration-test
  (:require [clojure.java.io :as io]
            [com.blockether.vis.internal.extension.babashka-declaration :as declaration]
            [lazytest.core :refer [defdescribe expect it]]))

(def ^:private good
  (str "#!/usr/bin/env bb\n"
       "(ns fixture.core)\n" "; {:vis/extension {:description \"Not the export\"}}\n"
       "(throw (Exception. \"Never run this at install\"))\n"
       "(defn- helper \"Read the item.\" [item] (str item \"} #= #custom\"))\n"
       "{:vis/extension {:name \"vis-fixture\" :version \"1.0.0\" :category :tools\n"
       " :description \"Read items.\"\n"
       " :groups [{:namespace :items :methods [{:id :read-item :fn #'helper\n"
       "   :parameters [{:name :item :type :string :required true}]\n"
       "   :activity {:presenter :generic :show-start false}\n"
       "   :result {:type :object :properties {\"file-name\" {:type \"string\"}}\n"
       "            :required [\"file-name\"]}}]}]}}\n" "#_(prn :discarded) ; no more forms\n"))

(defn- read! [source] (declaration/read-source! "fixture/extension.bb" source))

(defn- read-error [source] (try (read! source) nil (catch clojure.lang.ExceptionInfo e e)))

(defdescribe
  read-export
  (it "reads an inert program and keeps JSON Schema spellings"
      (let [result
            (read! good)

            method
            (get-in result ["groups" 0 "methods" 0])]

        (expect (= 2 (get result "contract_version")))
        (expect (= {"entry" "babashka/extension.bb" "ns" "fixture.core"}
                   (get-in result ["implementations" "babashka"])))
        (expect (= "Read the item." (get method "doc")))
        (expect (= "read_item" (get method "id")))
        (expect (= "helper" (get method "handler")))
        (expect
          (= {"type" "object" "properties" {"file-name" {"type" "string"}} "required" ["file-name"]}
             (get method "result")))))
  (it "rejects nonterminal, computed, ambiguous, and invalid reader forms with a span"
      (doseq [[source reason]
              [[(str good "(println :too-late)") "last form"] [(str good good) "last form"]
               [(str "#=(System/exit 0)\n" good) "Read-eval"]
               [(str "#fixture/unknown []\n" good) "tag"]
               [(str "#_#fixture/unknown []\n" good) "tag"]
               [(str "#uuid \"a3e83f64-998a-4a46-9919-5a5bc5e70b9e\"\n" good) "tag"]
               [(str (apply str (repeat 96 "[")) "nil" (apply str (repeat 96 "]")) good) "nested"]
               [(.replace ^String good "#'helper" "(var helper)") "#'handler"]
               [(.replace ^String good "#'helper" "#'clojure.core/str") "local"]
               [(.replace ^String good ":type :object" ":type (str \"object\")") "literal"]
               [(.replace ^String good ":id :read-item" ":id :a :id :b") "duplicate"]]]
        (let [error (read-error source)
              {:keys [file line column end-line end-column]} (ex-data error)]

          (expect (some? error) reason)
          (expect (re-find (re-pattern (str "(?i)" (java.util.regex.Pattern/quote reason)))
                           (ex-message error)))
          (expect (= "fixture/extension.bb" file))
          (expect (every? pos-int? [line column end-line end-column])))))
  (it "bounds the file before parsing it"
      (let [error (read-error (str good (apply str (repeat (* 128 1024) \space))))]
        (expect (re-find #"128 KiB" (ex-message error)))))
  (it "reads the terminal declaration from a package file"
      (expect (= "vis-fixture"
                 (get (declaration/read-file!
                        (io/file "test/resources/extensions/babashka-v2/babashka/extension.bb"))
                      "name")))))
