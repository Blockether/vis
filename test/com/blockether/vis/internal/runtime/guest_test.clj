(ns com.blockether.vis.internal.runtime.guest-test
  (:require [clojure.string :as str]
            [com.blockether.vis.contract.document :as document]
            [com.blockether.vis.internal.extension.core :as extension]
            [com.blockether.vis.internal.runtime.guest :as guest]
            [com.blockether.vis.internal.runtime.guest-docs :as guest-docs]
            [lazytest.core :refer [defdescribe expect it]]))

(defdescribe guest-catalog
             (it "declares a callable contract, a tag and a door or local implementation"
                 (doseq [{:guest/keys [id names local?] :as entry} guest/verbs]
                   (let [contract (extension/symbol-contract entry (get names :clojure id))]
                     (expect (document/valid? "symbol" "callable" contract) (pr-str [id contract]))
                     (expect (some? (:ext.symbol/tag entry)) id)
                     (expect (or local? (fn? (guest/handler {} id))) id))))
             (it "declares host file bindings and builds protocol page and write replies"
                 (let [rows (into {} (map (juxt #(get % "id") identity)) (guest/catalog {} :clojure {}))
                       source {"__vis_file__" {"path" "/test/project/rows.txt"
                                              "name" "rows.txt"
                                              "state" "ok"
                                              "size" 4
                                              "data" {"__vis_bytes__" "YQpiCg=="}}}
                       show (guest/handler {} "show")
                       edit (guest/handler {} "edit")
                       page (show source {"limit" 1})
                       write (edit source "a" "new")]
                   (doseq [id ["show" "edit" "attach"]
                           :let [row (get rows id)]]
                     (expect (document/valid? "runtime" "binding_row" row) (pr-str row))
                     (expect (= [0] (get row "files")))
                     (expect (pos-int? (get row "file_limit")))
                     (expect (false? (get row "local"))))
                   (expect (= ["read" "write" nil] (mapv #(get-in rows [% "file_mode"]) ["show" "edit" "attach"])))
                   (expect (document/valid? "runtime" "file_envelope" source) (pr-str source))
                   (expect (document/valid? "runtime" "page_envelope" page) (pr-str page))
                   (expect (document/valid? "runtime" "write_envelope" write) (pr-str write))
                   (expect (= {"tool" "show" "args" [source 2 nil {"limit" 1}] "kwargs" nil}
                              (get-in page ["__vis_page__" "next" "replay"])))
                   (expect (= {"__vis_print__" nil "value" "1│ new"} (get write "value")))))
             (it "uses a second language descriptor for the whole catalog"
                 (let [rows (fn [language]
                              (into {} (map (juxt #(get % "id") identity))
                                    (guest/catalog {} language
                                                   {"fixture.echo" {:sym 'echo :signature "(value)"}})))
                       original (rows :clojure)
                       fixture {"naming" {"default_namespace" "agent"
                                          "separator" "."
                                          "id_separator" "."
                                          "builtin_namespaces" {"ui" "view"}}
                                "generic_call" "{name}{signature}"
                                "examples" {"show" "agent.show(path)"}
                                "overlays" {"edit" {"text" "One exact replacement."}}}]
                   (with-redefs-fn {#'guest-docs/descriptor (constantly fixture)}
                     (fn []
                       (let [other (rows :test-language)]
                         (expect (= (set (keys original)) (set (keys other))))
                         (expect (= "agent.show" (get-in other ["show" "name"])))
                         (expect (= "view.state" (get-in other ["ui.state" "name"])))
                         (expect (= "fixture.echo" (get-in other ["fixture.echo" "name"])))
                         (expect (str/includes? (get-in other ["show" "doc"]) "agent.show(path)"))
                         (expect (str/includes? (get-in other ["fixture.echo" "doc"]) "fixture.echo(value)"))
                         (expect (= "One exact replacement." (get-in other ["edit" "body"])))
                         (expect (not (contains? (get other "tools") "symbol_items"))))))))
             (it "gives a tool the namespace of its registered alias"
                 (let [implementation
                       (constantly "ok")

                       spec
                       {:ext/name "fixture"
                        :ext/engine {:ext.engine/alias 'fresh_alias
                                     :ext.engine/symbols [{:ext.symbol/symbol 'probe-value
                                                           :ext.symbol/fn implementation
                                                           :ext.symbol/call {:pos []}
                                                           :ext.symbol/tag :observation
                                                           :ext.symbol/description
                                                           "Read a value."}]}}

                       sym
                       'fresh_alias_probe_value

                       rows
                       (guest/catalog {:environment {:extensions (atom [spec])}}
                                      :clojure
                                      {(str sym) {:sym sym :val implementation}})]

                   (expect (= "fresh_alias/probe_value"
                              (some #(when (= (str sym) (get % "id")) (get % "name")) rows)))))
             (it "takes namespaced members from their wire ids"
                 (let [bound {"is_my_ns_file_ready" {:sym 'my-ns/file-ready?}
                              "my_ns_deep.path" {:sym 'my-ns/deep.path}}
                       rows (guest/catalog {} :clojure bound)
                       names (into {} (map (juxt #(get % "id") #(get % "name"))) rows)]
                   (expect (= "my-ns/is_file_ready" (get names "is_my_ns_file_ready")))
                   (expect (= "my-ns/deep.path" (get names "my_ns_deep.path")))))
             (it "decodes and encodes bytes nested in call data"
                 (let [tools
                       (atom {"byte_echo" {:val (fn [value]
                                                  {"echo" [(get value "data")]})}})

                       call
                       (guest/handler {:tools tools} "byte_echo")

                       encoded
                       {"__vis_bytes__" "YQ=="}]

                   (expect (= {"echo" [encoded]} (call {"data" encoded}))))))

(defdescribe python-tool-pages
  (it "names the supported edit batch type in each language"
      (let [page (fn [language]
                   (some #(when (= "edit" (get % "id")) (get % "doc"))
                         (guest/catalog {} language {})))]
        (expect (str/includes? (page :python) "For a batch, give a list or tuple"))
        (expect (str/includes? (page :clojure) "For a batch, give a sequence"))))
  (it "describes the Babashka grep window as one host read"
      (let [page (some #(when (= "grep" (get % "id")) (get % "doc")) (guest/catalog {} :clojure {}))]
        (expect (str/includes? page "`(vis/all page 5)` to read one text window of at most five pages."))))
  (it "uses the same facts in the Python and Babashka pages"
      (let [pages (fn [language]
                    (into {} (map (juxt #(get % "id") #(get % "doc")))
                          (guest/catalog {} language {})))
            python (pages :python)
            clojure (pages :clojure)]
        (doseq [[id facts]
                {"ls" ["two spaces" "+K more" "nearest existing directory" "override shared options"
                        "Case-sensitive basename glob" ".gitignore, .ignore" "Do not set limit or offset"]
                 "show" ["count from 1 and are inclusive" "An explicit end selects the whole range"
                          "followed by numbered lines"]
                 "edit" ["Each old string must occur once in the original file" "Matches cannot overlap"
                          "A match error writes nothing" "bounded preview" "writes the file in place after the same checks"
                          "cannot detect a change that occurs between the last check and the write"]
                 "attach" ["same filename for the next version" "32 MiB" "people only" "attachment://"
                            "id, filename, version, media_type, kind, size and audience"]
                 "attachments" ["oldest first" "Empty if no artifact matches"]
                 "attachment" ["negative number to count back" "without bytes"]
                 "read-attachment" ["Bytes only" "error with the file path"]
                 "show-attachment" ["only the next request" "image budget" "this tool does nothing"]}
                fact facts]
          (expect (str/includes? (get python id) fact) (str "Python " id ": " fact))
          (expect (str/includes? (get clojure id) fact) (str "Babashka " id ": " fact)))
        (doseq [[id python-text] {"ls" "r.all(max_pages=N)" "show" "next(page, None)"
                                 "edit" "Path.write_text" "attach" "app.submissions()"
                                 "attachments" "list_attachments" "attachment" "get_attachment"
                                 "read-attachment" "Python `bytes`" "show-attachment" "show_attachment(attach(path))"}]
          (expect (str/includes? (get python id) python-text))
          (expect (not (str/includes? (get clojure id) python-text)))))))
