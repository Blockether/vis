(ns com.blockether.vis.internal.runtime.guest-ui-test
  (:require [charred.api :as json]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [com.blockether.vis.contract.view :as view]
            [com.blockether.vis.internal.runtime.guest-ui :as ui]
            [com.blockether.vis.runtime-fixture :as runtime-fixture]
            [lazytest.core :refer [defdescribe expect it]])
  (:import [java.util Base64]))

(def ^:private expected-builders
  '{vis.ui #{app badge board button canvas card chart checkbox code collapsible compare datetime
             dialog diff divider flex grid heading image link listing media menu multiline node otp
             output paragraph password picture plaintext progress scene section select slider
             spinner stat status steps table tally thread timeline toggle}
    vis.ui.app #{shortcut}
    vis.ui.board #{column epic issue person}
    vis.ui.canvas #{card edge frame note picture shape text}
    vis.ui.diff #{preview}
    vis.ui.limit #{bound fit}
    vis.ui.picture #{type}
    vis.ui.scene #{mesh object}
    vis.ui.select #{option}
    vis.ui.table #{column group row}
    vis.ui.toggle #{option}})

(def ^:private host-app-verbs '#{state events changed patch close})

(defn- python-builder?
  [source path]
  (let [[domain part] (drop 2 (str/split path #"\."))]
    (if part
      (let [domain-class
            (second (re-find (re-pattern (str "(?m)^" domain ": Final\\[([^\\]]+)\\] = ")) source))
            classes (str/split source #"(?m)(?=^class )")
            class-source (some #(when (str/starts-with? % (str "class " domain-class ":")) %)
                               classes)]

        (and domain-class
             class-source
             (re-find (re-pattern (str "(?m)^    " part ": Final = staticmethod\\("))
                      class-source)))
      (re-find (re-pattern (str "(?m)^" domain ": Final")) source))))

(defn- eval-builders
  [checks]
  (let [prefix
        (str (gensym "guest-ui-"))

        rename-source
        #(-> %
             (str/replace #"(?<![a-z.-])vis(?=[./\s)])" prefix)
             (str/replace #"session-ui-(naming|port)" (str prefix ".$1"))
             (str/replace "cheshire.core" "charred.api")
             (str/replace "/parse-string" "/read-json"))]

    (try (load-string (rename-source
                        (slurp (runtime-fixture/source-file "babashka" "generated/session_ui.bb"))))
         (let [port (symbol (str prefix ".port"))]
           (with-bindings {(ns-resolve port '*request-media*) ui/media-reply}
             (load-string (rename-source (str "(ns " prefix ")\n" checks)))))
         (finally (doseq [one
                          (all-ns)

                          :when (str/starts-with? (str (ns-name one)) prefix)]

                    (remove-ns (ns-name one)))))))

(defdescribe
  generated-builders
  (it "names existing Python builders once"
      (let [rows
            (ui/builders)

            paths
            (map #(get % "name") rows)

            python
            (slurp (io/resource "blockether/vis/ui.py"))]

        (expect (= (count rows) (count (set paths))))
        (doseq [path paths]
          (expect (python-builder? python path) path))))
  (when (runtime-fixture/archive "babashka")
    (it
      "defines the builders and leaves the five live app verbs to the host"
      (let
        [actual
         (eval-builders
           "(let [prefix (str (ns-name *ns*))]
                  (into {} (for [n (all-ns) :let [name (str (ns-name n))]
                                :when (clojure.string/starts-with? name (str prefix \".ui\"))]
                             [(symbol (str \"vis\" (subs name (count prefix))))
                              (into {} (keep (fn [[sym v]]
                                  (when (:arglists (meta v)) [sym (select-keys (meta v) [:doc :arglists])])))
                                (ns-publics n))])))")]
        (expect (= expected-builders (update-vals actual (comp set keys))))
        (expect (not-any? (get actual 'vis.ui) host-app-verbs))
        (doseq [definitions (vals actual)
                {:keys [doc arglists]} (vals definitions)]

          (expect (and (string? doc) (not (str/blank? doc))))
          (expect (every? vector? arglists)))))))

(defdescribe
  generated-builder-results
  (when (runtime-fixture/archive "babashka")
    (it
      "uses schema defaults, preserves options and builds canvas edges"
      (expect
        (=
          [{:type "heading" :id "n1" :text "Text" :level 2 :is-growing true}
           {:type "toggle" :name "choice" :options [{:value "yes" :label "yes"}] :is-multiple false}
           {:id "card" :title "Note" :kind "note" :edges [{:from "n1" :label "Last"}]} 200]
          (eval-builders
            "[(vis.ui/heading \"n1\" \"Text\" {:is_growing true})
                     (vis.ui/toggle \"choice\" [\"yes\"])
                     (vis.ui.canvas/note \"card\" \"Note\" {:after [\"n1\" {:from \"n1\" :label \"Last\"}]})
                     (vis.ui.limit/bound :diff :threads)]"))))))

(defdescribe
  assembled-app-and-scene
  (when (runtime-fixture/archive "babashka")
    (it
      "puts app headers before the body and fills scene collections"
      (expect
        (=
          [{:placement "attachment"
            :title "Console"
            :description "2"
            :nodes [{:type "plaintext" :name "search" :id "search"}
                    {:type "paragraph" :id "body" :text "Text"}]
            :header ["search"]}
           {:type "scene" :id "world" :width 80 :height 40 :objects [] :meshes []}
           {:type "scene" :id "world" :width 80 :height 40 :objects [{:id "ball"}] :meshes []}]
          (eval-builders
            "[(vis.ui/app \"Console\" {:description 2 :header [{:type \"plaintext\" :name \"search\"}]}
                           {:type \"paragraph\" :id \"body\" :text \"Text\"})
                         (vis.ui/scene \"world\" 80 40)
                         (vis.ui/scene \"world\" 80 40 {:objects '({:id \"ball\"}) :meshes nil})]"))))))

(defn- refused
  [rule request]
  (try (ui/media-reply rule request) nil (catch clojure.lang.ExceptionInfo e (ex-message e))))

(def ^:private png
  "iVBORw0KGgoAAAANSUhEUgAAAAEAAAABCAYAAAAfFcSJAAAACklEQVR42mNgAAAAAgABSK+kcQAAAABJRU5ErkJggg==")

(def ^:private mp4 (byte-array [0 0 0 24 102 116 121 112 105 115 111 109]))

(defdescribe
  inspect-media
  (it "returns the PNG type, base64 data and dimensions"
      (let [data (.decode (Base64/getDecoder) ^String png)]
        (expect (= {"media_type" "image/png" "data" png "width" 1 "height" 1}
                   (ui/media-reply "picture" {"data" data})))
        (expect (= {"media_type" "image/png"}
                   (ui/media-reply "picture" {"data" data "type_only" true})))))
  (it "passes paths to the host reader for full reads and probes"
      (let [data
            (.decode (Base64/getDecoder) ^String png)

            calls
            (atom [])

            read-path!
            (fn [path limit probe?]
              (swap! calls conj [path limit probe?])
              data)]

        (expect (= "image/png"
                   (get (ui/media-reply "picture" {"path" "p.png"} read-path!) "media_type")))
        (expect (= {"media_type" "image/png"}
                   (ui/media-reply "picture" {"path" "p.png" "type_only" true} read-path!)))
        (expect (= [["p.png" false] ["p.png" true]] (mapv (juxt first last) @calls)))
        (expect (> (second (first @calls)) (second (second @calls))))))
  (it "uses the canvas picture schema for alt text and fit"
      (let [data (.decode (Base64/getDecoder) ^String png)]
        (expect (= "contain"
                   (get (ui/media-reply "picture"
                                        {"data" data "canvas" {"alt" "Example" "fit" "contain"}})
                        "fit")))
        (expect (str/starts-with? (refused "picture" {"data" data "canvas" {"alt" "   "}})
                                  "invalid view.canvas_picture_declaration contract:"))))
  (it "refuses bytes of a different kind"
      (expect (= "the media type audio/mp4 is not of kind video"
                 (refused "media" {"data" mp4 "media_type" "audio/mp4" "kind" "video"}))))
  (it "asks for a kind when a signature matches both"
      (expect (= "the bytes can be audio/mp4 or video/mp4: give kind="
                 (refused "media" {"data" mp4}))))
  (it "requires a kind for URLs unless the type supplies one"
      (let [url "https://example.test/a.mp3"]
        (expect (= "a media web address needs kind='audio' or kind='video'"
                   (refused "media" {"url" url})))
        (expect (= {"url" url "kind" "audio" "media_type" "audio/mpeg"}
                   (ui/media-reply "media" {"url" url "media_type" "audio/mpeg"})))))
  (it "refuses oversized bytes before it reads the header"
      (let [most (* 3 (quot (:data-chars view/picture-bounds) 4))]
        (expect
          (=
            (str "the picture has " (inc most) " bytes; an image node holds at most " most " bytes")
            (refused "picture" {"data" (byte-array (inc most))}))))))

(defn- media-request
  [{:strs [data repeat_bytes] :as request}]
  (cond-> (dissoc request "repeat_bytes")
    (string? data)
    (assoc "data" (.decode (Base64/getDecoder) ^String data))

    repeat_bytes
    (assoc "data" (byte-array repeat_bytes))))

(defdescribe
  media-contract-fixture
  (it "returns the same media fields and faults as the SDK"
      (let [{:strs [cases arrow_cases]}
            (json/read-json (slurp (io/resource "vis-contract/fixtures/ui-media.json")))]
        (doseq [{:strs [name rule request] expected "expect"} (concat cases arrow_cases)]
          (when (or (not= "arrows" rule) (runtime-fixture/archive "babashka"))
            (let [reply
                  (try {"value" (if (= "arrows" rule)
                                  (some->> (eval-builders
                                             (str "(:edges (vis.ui.canvas/card \"card\" \"Title\" "
                                                  (pr-str request)
                                                  "))"))
                                           (mapv #(update-keys % clojure.core/name)))
                                  (ui/media-reply rule (media-request request)))}
                       (catch Exception caught
                         (let [error (if (instance? clojure.lang.Compiler$CompilerException caught)
                                       (ex-cause caught)
                                       caught)]
                           (when-not (instance? clojure.lang.ExceptionInfo error) (throw caught))
                           {"error" {"type" (get (ex-data error) :media-error "ValueError")
                                     "message" (ex-message error)}})))]
              (if-let [prefix (get-in expected ["error" "message_prefix"])]
                (expect (and (= (get-in expected ["error" "type"]) (get-in reply ["error" "type"]))
                             (str/starts-with? (get-in reply ["error" "message"] "") prefix))
                        (str name ": " (pr-str reply)))
                (expect (= expected reply) (str name ": " (pr-str reply))))))))))
