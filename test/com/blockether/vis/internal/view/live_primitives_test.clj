(ns com.blockether.vis.internal.view.live-primitives-test
  (:require [charred.api :as json]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [com.blockether.vis.contract.app :as app]
            [com.blockether.vis.contract.view :as spec]
            [com.blockether.vis.contract.wire :as wire]
            [com.blockether.vis.internal.view.core :as engine]
            [com.blockether.vis.internal.view.materializer :as materializer]
            [com.blockether.vis.internal.view.sink :as sink]
            [lazytest.core :refer [defdescribe expect it throws?]]))

(defn- nodes [view] (mapcat #(tree-seq :children :children %) (:nodes view)))

(defn- node [view id] (first (filter #(= id (:id %)) (nodes view))))

(def ^:private presentation-nodes
  [{:id "title" :type "heading" :text "Build results" :level 1}
   {:id "intro" :type "paragraph" :text "A **live** paragraph"}
   {:id "source" :type "code" :text "  <button>\n" :language "html"}
   {:id "wait" :type "spinner" :text "Loading" :variant :dots}
   {:id "details"
    :type "collapsible"
    :label "Details"
    :children [{:id "refresh" :type "button" :label "Refresh"}
               {:id "disabled" :type "button" :label "Unavailable" :is-disabled true}
               {:id "a" :type "log" :lines ["retained"]}
               {:id "b" :type "log" :lines ["independent"] :default-expanded true}]}])

(defn- watching
  ([f] (watching presentation-nodes f))
  ([live-nodes f]
   (let [dir
         (io/file (System/getProperty "java.io.tmpdir") (str "vis-primitives-" (random-uuid)))

         views-dir
         (requiring-resolve 'com.blockether.vis.internal.view.sink/views-dir)]

     (with-redefs-fn {views-dir (constantly dir)}
       #(let [view
              (engine/open-live!
                {:title "Presentation" :session-id (str (random-uuid)) :nodes live-nodes})]
          (try (f view)
               (finally (engine/close-live! (:id view))
                        (doseq [file (reverse (file-seq dir))]
                          (io/delete-file file true)))))))))

(defdescribe
  all-primitives-contract-test
  (it
    "all primitives contract"
    (let [wire-view
          (json/read-json (slurp (io/resource "vis-contract/fixtures/live-primitives.json")))

          ;; Normalize the wire declaration before materializing the complete vocabulary.
          declared
          (update wire-view
                  "nodes"
                  (fn strip [items]
                    (mapv (fn [n]
                            (cond-> (dissoc n "clicks" "total_lines" "is_secret")
                              (get n "children")
                              (update "children" strip)))
                          items)))

          raw
          (select-keys declared ["title" "description" "nodes"])

          view
          (materializer/materialize (engine/normalize-live-view (engine/spec<-json raw)))]

      (expect (nil? (spec/live-view-error view)))
      (let [canvas
            (first (filter #(= "canvas" (get % "id"))
                           (tree-seq #(get % "children")
                                     #(get % "children")
                                     {"children" (get raw "nodes")})))

            picture
            (some :picture (:cards (node (:view (materializer/picture view)) "canvas")))

            data
            (some #(get-in % ["picture" "data"]) (get canvas "cards"))]

        (let [owner-authors (fn [n]
                              (update n
                                      "threads"
                                      #(mapv (fn [t]
                                               (update t
                                                       "messages"
                                                       (fn [ms]
                                                         (mapv (fn [m]
                                                                 (assoc m
                                                                   "author" {"kind" "agent"}))
                                                               ms))))
                                             %)))]
          (expect (= (owner-authors canvas) (wire/->wire (node view "canvas")))))
        (expect (= (spec/picture-byte-count data) (:bytes picture)))
        (expect (not (contains? picture :data)))
        (expect (not (str/includes? (materializer/->markdown view) data))))
      (let [types (set (map :type (nodes view)))]
        (expect (every? types (vals spec/live-node-types)))
        (expect (some types (vals spec/field-types))))
      (expect (= #{1 2 3 4 5 6} (set (map :level (filter #(= :heading (:type %)) (nodes view))))))
      (expect (= (set (vals spec/spinner-variants))
                 (set (map :variant (filter #(= :spinner (:type %)) (nodes view))))))
      (expect (= 0 (:clicks (node view "refresh"))))
      (expect (= "button" (get (wire/->wire (node view "refresh")) "type")))
      (expect (str/includes? (materializer/->markdown view) "<button> is literal text"))
      (let [markdown
            (materializer/->markdown view)

            parsed
            (materializer/parse-markdown markdown)]

        (expect (= markdown (materializer/->markdown (:view parsed))))))))

(defdescribe
  validation-test
  (it "refuses invalid live nodes"
      (doseq [bad [{:type :heading :id "x" :text "Heading" :level 0}
                   {:type :heading :id "x" :text "Heading" :level 7}
                   {:type :spinner :id "x" :text "Wait" :variant "unknown"}
                   {:type :button :id "x" :label "Go" :clicks 10}
                   {:type :log :id "x" :default-expanded "yes"} {:type :code :id "x" :text 4}]]
        (expect
          (try (engine/normalize-live-node bad) false (catch clojure.lang.ExceptionInfo _ true))))
      (expect (empty? (:text (engine/normalize-live-node {:id "empty" :type "code" :text ""})))))
  (it "keeps a declared button variant and names the allowed variants for a typo"
      ;; Issue #430: a button had no hierarchy, and a misspelled variant vanished silently.
      (expect (= :primary
                 (:variant (engine/normalize-live-node
                             {:id "save" :type "button" :label "Save" :variant "primary"}))))
      (expect (nil? (:variant (engine/normalize-live-node
                                {:id "save" :type "button" :label "Save"}))))
      (let [message (try (engine/normalize-live-node
                           {:id "drop" :type "button" :label "Drop" :variant "danger"})
                         nil
                         (catch clojure.lang.ExceptionInfo e (ex-message e)))]
        (expect (str/includes? (str message) "primary, secondary, destructive (enum)"))
        (expect (str/includes? (str message) "/variant")))))

(defdescribe
  live-primitives-lifecycle-test
  (it
    "live primitives lifecycle"
    (watching
      (fn [view]
        (let [id (:id view)]
          (expect (= :dots (:variant (node view "wait"))))
          (expect (false? (:is-accepted (engine/action! id
                                                        {:action :activate :node-id "disabled"}))))
          (expect (try (engine/action! id {:action :activate :node-id "a"})
                       false
                       (catch clojure.lang.ExceptionInfo _ true)))
          (let [presses (mapv (fn [_]
                                (future (engine/action! id {:action :activate :node-id "refresh"})))
                              (range 12))]
            (expect (every? :is-accepted (map deref presses))))
          (expect (= 12 (:clicks (node (engine/live-view id) "refresh"))))
          (engine/patch-live! id
                              [{:op :set :node-id "source" :text ""}
                               {:op :set :node-id "title" :text "Finished" :level 3}
                               {:op :set :node-id "intro" :text "Updated paragraph"}
                               {:op :set :node-id "wait" :variant :pulse :is-active false}
                               {:op :set :node-id "refresh" :is-disabled true}
                               {:op :append :node-id "a" :lines ["new line"]}])
          ;; Regression #189: visibility never clears either log's retained lines.
          (expect (= ["retained" "new line"] (:lines (node (engine/live-view id) "a"))))
          (expect (= ["independent"] (:lines (node (engine/live-view id) "b"))))
          (expect (false? (:is-accepted (engine/action! id
                                                        {:action :activate :node-id "refresh"}))))
          (let [result (engine/close-live! id)
                entries (sink/read-range (sink/view-file (:session-id view) id) 0 100)]

            (expect (:is-completed result))
            (expect (= 12 (:clicks (node (:view result) "refresh"))))
            (expect (nil? (spec/live-result-error result)))
            (expect (= 12 (count (filter #(some :clicks (get-in % [:patch :ops])) entries))))
            (expect (false? (:is-accepted
                              (engine/action! id {:action :activate :node-id "refresh"}))))))))))

(defdescribe
  dialog-test
  (it "closes an open dialog when the person closes it, and refuses a closed one"
      (watching [{:id "new-issue"
                  :type "dialog"
                  :label "New issue"
                  :children [{:id "title" :type "plaintext" :label "Title"}]}]
                (fn [view]
                  (let [id (:id view)]
                    (expect (= "closed"
                               (:reason (engine/action! id
                                                        {:action :activate :node-id "new-issue"}))))
                    (engine/patch-live! id [{:op :set :node-id "new-issue" :is-open true}])
                    (expect (true? (:is-open (node (engine/live-view id) "new-issue"))))
                    (expect (true? (:is-accepted
                                     (engine/action! id {:action :activate :node-id "new-issue"}))))
                    (expect (false? (:is-open (node (engine/live-view id) "new-issue")))))))))

(defdescribe
  toggle-change-test
  (it "stores a toggle change as a single value or a list"
      (watching [{:id "one" :type "toggle" :options [{:value "a" :label "A"}
                                                      {:value "b" :label "B"}]}
                 {:id "many" :type "toggle" :is-multiple true
                  :options [{:value "a" :label "A"} {:value "b" :label "B"}]}]
                (fn [view]
                  (let [id (:id view)]
                    (doseq [[node-id value] [["one" "b"] ["many" ["a" "b"]]]]
                      (expect (:is-accepted (engine/action! id {:action :change :node-id node-id
                                                               :value value})))
                      (expect (= value (:value (node (engine/live-view id) node-id))))))))))

(defdescribe
  nested-history-test
  (it "nested history"
      ;; Regression #189: nesting a log does not remove its opening lines from history.
      (watching
        (fn [view]
          (let [id
                (:id view)

                file
                (sink/view-file (:session-id view) id)

                lines
                (mapv #(str "line " %) (range 40))]

            (expect (= ["retained"] (:lines (sink/log-range file "a" 0 100))))
            (engine/patch-live! id [{:op :append :node-id "a" :lines lines}])
            (expect (= (into ["retained"] lines) (:lines (sink/log-range file "a" 0 100))))
            (engine/patch-live!
              id
              [{:op :add-node
                :node-spec {:id "late"
                            :type "collapsible"
                            :label "Added section"
                            :children [{:id "late-log" :type "log" :lines lines :window-lines 2}]}}
               {:op :append :node-id "late-log" :lines ["next"]}])
            (expect (= ["line 39" "next"] (:lines (node (engine/live-view id) "late-log"))))
            (expect (= (conj lines "next") (:lines (sink/log-range file "late-log" 0 100)))))))))

(defdescribe
  receipt-retains-disclosure-tree-test
  (it "receipt retains disclosure tree"
      ;; Regression #189: the human receipt is not the model's flattened picture.
      (watching
        (fn [view]
          (let [id
                (:id view)

                file
                (sink/view-file (:session-id view) id)

                _
                (engine/patch-live! id [{:op :append :node-id "a" :lines (mapv str (range 200))}])

                model
                (engine/close-live! id)

                receipt
                (:result (last (sink/read-range file 0 100)))]

            (expect (nil? (spec/live-result-error (update receipt :reason keyword))))
            (expect (not-any? #(spec/container? (:type %)) (get-in model [:view :nodes])))
            (expect (= "collapsible" (:type (node (:view receipt) "details"))))
            (expect (= 201 (count (:lines (node (:view receipt) "a")))))
            (expect (seq (:elided model)))
            (expect (nil? (:elided receipt))))))))

(defdescribe
  initial-history-exceeds-hot-window-test
  (it "initial history exceeds hot window"
      ;; Regression #189: the display window never limits the durable record.
      (watching
        (fn [view]
          (let [lines
                (mapv #(str "line " %) (range 40))

                declared
                {:title "Initial history"
                 :session-id (:session-id view)
                 :nodes [{:id "section"
                          :type "collapsible"
                          :label "Section"
                          :children [{:id "nested" :type "log" :lines lines :window-lines 2}]}]}

                opened
                (engine/open-live! declared)]

            (try
              (expect (= ["line 38" "line 39"] (:lines (node opened "nested"))))
              (expect (= 40 (:total-lines (node opened "nested"))))
              (engine/patch-live! (:id opened) [{:op :append :node-id "nested" :lines ["later"]}])
              (expect (= 2 (count (:lines (node (engine/live-view (:id opened)) "nested")))))
              (expect (= (conj lines "later")
                         (:lines (sink/log-range (sink/view-file (:session-id opened) (:id opened))
                                                 "nested"
                                                 0
                                                 100))))
              (engine/close-live! (:id opened))
              (expect (= (conj lines "later")
                         (:lines (sink/log-range (sink/view-file (:session-id opened) (:id opened))
                                                 "nested"
                                                 0
                                                 100))))
              (finally (engine/close-live! (:id opened)))))))))

(defdescribe literal-markdown-roundtrip-test
             (it "literal markdown roundtrip"
                 (doseq [type
                         [:paragraph :code]

                         text
                         ["**looks like status**"
                          "# literal\n\n<!-- vis:heading 1 -->\n# still literal\n```\n\n"]]

                   (let [view
                         {:title "Literal content" :nodes [{:id "text" :type type :text text}]}

                         markdown
                         (materializer/->markdown view)

                         parsed
                         (:view (materializer/parse-markdown markdown))]

                     (expect (= text (get-in parsed [:nodes 0 :text])))
                     (expect (= markdown (materializer/->markdown parsed)))))))

(defdescribe
  retained-log-search-test
  (it "retained log search"
      ;; #189: search the record, including nested logs, not just the painted window.
      (watching
        (fn [view]
          (let [id
                (:id view)

                file
                (sink/view-file (:session-id view) id)

                search
                #(sink/log-range file "a" %1 %2 %3)]

            (engine/patch-live!
              id
              [{:op :append :node-id "a" :lines ["ERROR [disk]" "ok" "error [disk] again" "ŁÓDŹ"]}])
            (expect (= {:node-id "a"
                        :from 1
                        :total 5
                        :matched 2
                        :lines ["error [disk] again"]
                        :line-numbers [4]}
                       (search 1 1 "[DISK]")))
            (expect (= [5] (:line-numbers (search 0 10 "łódź"))))
            (expect (= 0 (:matched (search 0 10 ".*"))))
            (expect (= 5 (:matched (search 0 10 ""))))
            (expect (= [] (:lines (search 8 2 "error"))))
            (engine/patch-live! id
                                [{:op :clear :node-id "a"}
                                 {:op :append :node-id "a" :lines ["ERROR fresh"]}])
            (expect (= [1] (:line-numbers (search 0 10 "error"))))
            (expect (= 1 (:total (search 0 10 "error"))))
            (engine/close-live! id)
            (expect (= ["ERROR fresh"] (:lines (search 0 10 "error")))))))))

(defdescribe
  retained-log-search-is-bounded-beyond-the-hot-window-test
  (it "retained log search is bounded beyond the hot window"
      (watching
        (fn [view]
          (let [id
                (:id view)

                lines
                (mapv #(str (if (even? %) "ERROR " "ok ") %) (range 2500))

                file
                (sink/view-file (:session-id view) id)]

            (doseq [chunk (partition-all 100 lines)]
              ;; #209: styling processes only arriving chunks, never the retained file.
              (engine/patch-live! id [{:op :append :node-id "a" :lines (vec chunk) :tone :error}]))
            (let [page (sink/log-range file "a" 0 2 "error")]
              (expect (= 2501 (:total page)))
              (expect (= 1250 (:matched page)))
              (expect (= ["ERROR 0" "ERROR 2"] (:lines page)))
              (expect (= [2 4] (:line-numbers page)))
              (expect (= ["error" "error"] (:line-tones page)))
              (expect (= 2000 (count (:line-tones (node (engine/live-view id) "a"))))))
            (engine/patch-live! id [{:op :set :node-id "wait" :text "Failed promptly"}])
            (expect (= "Failed promptly" (:text (node (engine/live-view id) "wait"))))
            (expect (:is-accepted (engine/action! id {:action :interrupt}))))))))

(defdescribe
  styled-output-history-test
  (it "styled output history"
      ;; #209: styles stay alongside complete text through appends, redaction and closure.
      (watching
        (fn [view]
          (let [id
                (:id view)

                file
                (sink/view-file (:session-id view) id)]

            (engine/patch-live!
              id
              [{:op :append
                :node-id "a"
                :lines ["WARN disk" "password=fixture-log-secret"]
                :tone :warn}
               {:op :append :node-id "a" :lines ["ERROR <script>literal</script>"] :tone :error}
               {:op :append :node-id "a" :lines ["last"]}])
            (let [log
                  (node (engine/live-view id) "a")

                  page
                  (sink/log-range file "a" 0 10)]

              (expect (= [nil :warn :warn :error nil] (:line-tones log)))
              (expect (= [nil "warn" "warn" "error" nil] (:line-tones page)))
              (expect (= (:lines log) (:lines page)))
              (expect (= "password=[REDACTED]" (nth (:lines log) 2)))
              (expect (= log
                         (node (engine/live-view<-wire (wire/->wire (engine/live-view id))) "a")))
              (expect (= [4] (:line-numbers (sink/log-range file "a" 0 2 "error"))))
              (expect (= ["error"] (:line-tones (sink/log-range file "a" 0 2 "error"))))
              (expect (not (str/includes? (slurp file) "fixture-log-secret")))
              (engine/close-live! id)
              (expect (= page (sink/log-range file "a" 0 10)))))))))

(defdescribe log-controls-and-tone-validation-test
             (it "log controls and tone validation"
                 (let [log
                       (engine/normalize-live-node
                         {:type :log :id "safe" :lines [(str "literal" (char 27) "[2J" (char 7))]})]
                   (expect (= ["literal\\u001b[2J\\u0007"] (:lines log))))
                 (doseq [tones [[:unknown] []]]
                   (expect (try (engine/normalize-live-node
                                  {:type :log :id "bad" :lines ["x"] :line-tones tones})
                                false
                                (catch clojure.lang.ExceptionInfo _ true))))))

(defdescribe
  divider-contract-test
  ;; #453: a stored view from before the button `action` default was dropped as unreadable.
  (it "reads a stored view whose button has no action, with the schema default"
      (let [view
            (materializer/materialize (engine/normalize-live-view
                                        {:title "Old"
                                         :nodes [{:id "go" :type "button" :label "Go"}]}))

            stored
            (update (wire/->wire view)
                    "nodes"
                    (fn [nodes]
                      (mapv #(dissoc % "action") nodes)))]

        (expect (= :activate
                   (some-> (engine/live-view<-wire stored)
                           :nodes
                           first
                           :action)))))
  ;; #453: one stored node that broke a node rule dropped the whole frame.
  (it "reads a stored node that breaks its own rules as its error card and keeps the rest"
      (let [view
            (materializer/materialize (engine/normalize-live-view
                                        {:title "Old"
                                         :nodes [{:id "p" :type "paragraph" :text "x"}
                                                 {:id "st" :type "stat" :stats []}]}))

            stored
            (assoc-in (wire/->wire view)
              ["nodes" 1 "stats"]
              (mapv #(hash-map "id" (str "s" %) "label" "L" "value_text" "1") (range 40)))

            read
            (engine/live-view<-wire stored)]

        (expect (= ["p" "st"] (mapv :id (:nodes read))))
        (expect (= "x" (:text (first (:nodes read)))))
        (expect (= [:status "node st /stats - the array has 40 items, the maximum is 32 (maxItems)"]
                   ((juxt :type :text) (second (:nodes read)))))))
  (it "divider contract"
      (let [divider
            (engine/normalize-live-node {:id "section-break" :type "divider"})

            view
            (materializer/materialize
              (engine/normalize-live-view
                {:title "Build sections"
                 :nodes [{:id "sections"
                          :type "flex"
                          :direction "column"
                          :children [{:id "before" :type "paragraph" :text "Build finished"} divider
                                     {:id "after" :type "paragraph" :text "Review results"}]}]}))

            markdown
            (materializer/->markdown view)]

        (expect (= {:id "section-break" :type :divider} divider))
        (expect (nil? (spec/live-node-error divider)))
        (expect (= {"id" "section-break" "type" "divider"} (wire/->wire divider)))
        (expect (= divider (node (engine/live-view<-wire (wire/->wire view)) "section-break")))
        (expect (str/includes? markdown "\n---\n"))
        (expect (= markdown
                   (materializer/->markdown (:view (materializer/parse-markdown markdown)))))
        (expect (= 1
                   (count (filter #(= :divider (:type %))
                                  (nodes (:view (materializer/parse-markdown markdown))))))))
      (doseq [[key value] [[:label "Section"] [:text "---"] [:tone :idle] [:level 2] [:children []]
                           [:style "dashed"]]]
        (expect (try (engine/normalize-live-node {:id "bad" :type :divider key value})
                     false
                     (catch clojure.lang.ExceptionInfo _ true)))
        (expect (some? (spec/live-node-error {:id "bad" :type :divider key value}))))))

(defdescribe
  timeline-validation-test
  (it "refuses a lane that ends before it starts, and a repeated lane id"
      (let [lane
            {:id "build" :label "Build" :tone "ok" :start 2000}

            refusal
            (fn [node]
              (try (engine/normalize-live-node node)
                   nil
                   (catch clojure.lang.ExceptionInfo e (ex-message e))))]

        (expect (nil? (refusal {:id "tl" :type "timeline" :lanes [(assoc lane :end 2000)]})))
        (expect (str/includes? (str (refusal
                                      {:id "tl" :type "timeline" :lanes [(assoc lane :end 1999)]}))
                               "node tl /lanes/0 - the lane ends before it starts (lane)"))
        (expect (str/includes? (str (refusal {:id "tl" :type "timeline" :lanes [lane lane]}))
                               "two items have the id \"build\""))))
  (it "refuses a timeline with more lanes than the contract allows"
      (let [bound
            (long (:max-lanes spec/lane-defaults))

            lanes
            (mapv #(hash-map :id (str "l" %) :label "Lane" :tone "idle" :start 0)
                  (range (inc bound)))]

        (expect (try (engine/normalize-live-node {:id "tl" :type "timeline" :lanes lanes})
                     false
                     (catch clojure.lang.ExceptionInfo _ true)))
        (expect (some? (engine/normalize-live-node
                         {:id "tl" :type "timeline" :lanes (pop lanes)}))))))

(defdescribe
  canvas-reference-test
  (it "keeps canvas references connected when an id has surrounding spaces"
      (let [view
            (materializer/materialize
              (engine/normalize-live-view
                {:title "Board"
                 :nodes
                 [{:id "board"
                   :type :canvas
                   :is-selectable true
                   :focus " child "
                   :selected-ids [" child "]
                   :cards
                   [{:id " frame " :title "Frame" :kind "frame"}
                    {:id " child " :title "Child" :parent " frame " :edges [{:from " frame "}]}]
                   :threads [{:id " talk " :item-id " child " :messages []}]}]}))

            canvas
            (node view "board")]

        (expect (= ["child" ["child"] "frame" "frame" "child"]
                   [(:focus canvas) (:selected-ids canvas) (get-in canvas [:cards 1 :parent])
                    (get-in canvas [:cards 1 :edges 0 :from])
                    (get-in canvas [:threads 0 :item-id])]))
        (let [patch
              (engine/landed-patch view [{:op :set :node-id "board" :selected-ids [" frame "]}])

              after
              (node (materializer/apply-patch view patch) "board")]

          (expect (= ["frame"] (:selected-ids after)))))))

(defdescribe
  canvas-owner-patch-test
  (it "does not restore the human draft when the owner removes and adds a thread in one patch"
      (let [view
            (materializer/materialize
              (engine/normalize-live-view
                {:title "Board"
                 :nodes [{:id "board"
                          :type :canvas
                          :cards [{:id "frame" :title "Frame"} {:id "child" :title "Child"}]
                          :threads [{:id "t" :item-id "frame" :messages []}]}]}))

            op
            (app/draft-op (node view "board") {:thread-id "t" :body "Check the frame"} "unused")

            with-draft
            (binding [engine/*host-patch* true]
              (materializer/apply-patch view (engine/landed-patch view [op])))

            patch
            (engine/landed-patch
              with-draft
              [{:op :remove :node-id "board" :item-ids ["t"]}
               {:op :thread :node-id "board" :thread {:id "t" :item-id "child" :messages []}}])

            after
            (materializer/apply-patch with-draft patch)]

        (expect (= "Check the frame" (:body (first (app/drafts (:nodes with-draft))))))
        (expect (= "child" (:item-id (app/find-thread (node after "board") "t"))))
        (expect (empty? (app/drafts (:nodes after))))))
  (it
    "refuses a new canvas picture with a blank description"
    (let [fixture
          (json/read-json (slurp (io/resource "vis-contract/fixtures/live-primitives.json")))

          canvas
          (first (filter #(= "canvas" (get % "type")) (get fixture "nodes")))

          picture
          (some #(get % "picture") (get canvas "cards"))

          picture
          {:alt "   " :media-type "image/png" :data (get picture "data")}

          cards
          [{:id "a" :title "Preview" :picture picture}]

          board
          {:id "board" :type :canvas :cards cards}

          view
          (materializer/materialize (engine/normalize-live-view {:title "Board"
                                                                 :nodes [(assoc board :cards [])]}))

          op
          {:op :append :node-id "board" :cards cards}

          legacy
          {:view-id (:id view) :seq (inc (:seq view)) :ops [op]}]

      (expect (throws? clojure.lang.ExceptionInfo #(engine/normalize-live-node board)))
      (expect (throws? clojure.lang.ExceptionInfo #(engine/landed-patch view [op])))
      (expect (= "   "
                 (get-in (node (materializer/apply-patch view legacy) "board")
                         [:cards 0 :picture :alt]))))))

(defdescribe
  shared-component-patch-test
  (it "takes set patches on tally, compare and code marks"
      (watching
        [{:id "t" :type "tally" :segments [{:label "passed" :count 1 :tone "ok"}] :total 3}
         {:id "c" :type "compare" :rows [{:label "expected" :text "1"}]}
         {:id "k" :type "code" :text "a\nb\nc" :start-line 10 :marks [11]}]
        (fn [view]
          (let [id (:id view)]
            (engine/patch-live!
              id
              [{:op :set :node-id "t" :segments [{:label "passed" :count 2 :tone "ok"}
                                                  {:label "failed" :count 1 :tone "error"}]}
               {:op :set :node-id "c" :rows [{:label "expected" :text "1" :tone "ok"}
                                             {:label "actual" :text "2" :tone "error"}]}
               {:op :set :node-id "k" :marks [10 12]}])
            (expect (= [:ok :error] (mapv :tone (:segments (node (engine/live-view id) "t")))))
            (expect (= 3 (:total (node (engine/live-view id) "t"))))
            (expect (= ["1" "2"] (mapv :text (:rows (node (engine/live-view id) "c")))))
            (expect (= [10 12] (:marks (node (engine/live-view id) "k"))))
            (expect (throws? Exception
                             #(engine/patch-live! id [{:op :set :node-id "k" :marks [13]}])))
            (expect (throws? Exception
                             #(engine/patch-live! id [{:op :set :node-id "t" :total 2}]))))))))
