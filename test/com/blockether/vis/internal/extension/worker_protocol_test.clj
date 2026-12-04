(ns com.blockether.vis.internal.extension.worker-protocol-test
  (:require [charred.api :as json]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [com.blockether.vis.contract.wire :as wire]
            [com.blockether.vis.internal.config.core :as config]
            [com.blockether.vis.internal.context.prompt :as prompt]
            [com.blockether.vis.internal.extension.install :as install]
            [com.blockether.vis.internal.extension.implementation :as implementation]
            [com.blockether.vis.internal.extension.worker :as worker]
            [com.blockether.vis.internal.extension.package-catalog :as catalog]
            [com.blockether.vis.internal.runtime.babashka :as babashka]
            [com.blockether.vis.internal.runtime.packages :as packages]
            [com.blockether.vis.internal.session.checkpoint :as checkpoint]
            [com.blockether.vis.internal.session.runtime :as runtime]
            [com.blockether.vis.runtime-fixture :as runtime-fixture]
            [lazytest.core :refer [defdescribe expect it]])
  (:import [java.io File]
           [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]))

(defn- executable []
  (if-let [archive (runtime-fixture/pinned-archive "babashka")]
    (let [adapter (runtime/new-variant babashka/adapter nil)]
      (io/file (runtime/install! adapter {:archive archive}) "bb"))
    (some (fn [dir]
            (let [file (io/file dir "bb")]
              (when (and (.isAbsolute file) (.canExecute file)) file)))
          (str/split (or (System/getenv "PATH") "") (re-pattern File/pathSeparator)))))

(defn- stage-runtime!
  [root binary]
  (let [dir (io/file root "runtime")]
    (.mkdir dir)
    (doseq [name ["bb.edn" "vis-runtime.json" "package_tool.clj"
                  "extension_worker.clj" "extension_bindings.clj"
                  "extension_sdk.bb" "extension_ui.bb"]]
      (io/copy (runtime-fixture/pinned-source-file "babashka"
                                              (case name
                                                "vis-runtime.json" name
                                                "extension_ui.bb" (str "generated/" name)
                                                (str "src/" name))) (io/file dir name)))
    (io/copy binary (io/file dir "bb"))
    (.setExecutable (io/file dir "bb") true true)
    (packages/register! dir)))

(defn- with-runtime
  [f]
  (when-let [binary (executable)]
    (let [root (.toFile (Files/createTempDirectory "vis-test-extension-" (make-array FileAttribute 0)))]
      (binding [packages/*registry* (atom {})]
        (with-redefs [runtime/descriptors (constantly [{:id "babashka" :available true}])]
          (try (stage-runtime! root binary) (f root)
               (finally (catalog/close!) (checkpoint/delete-tree! root))))))))

(defn- install!
  [source store]
  (install/install! {:source (str source) :directory store :runtime "babashka" :scope :project :trust true}))

(defn- fixture!
  [root]
  (let [source (io/file root "fixture")
        entry (io/file source "babashka/extension.bb")
        example (io/file "apps/vis-docs/examples/vis-greeter/vis-extension.json")
        contract (json/read-json (slurp example))]
    (io/make-parents entry)
    (spit (io/file source "babashka/bb.edn") "{:paths [\".\"]}")
    (spit (io/file source "vis-extension.json")
          (wire/json-str (-> contract
                             (assoc "implementations" {"babashka" "babashka/extension.bb#fixture.core"})
                             (assoc "prompt" "Use the declared tool."))))
    (spit entry "(ns fixture.core)\n(defn- greet [name] (str \"Hello, \" name \"!\"))\n")
    source))

(defdescribe extension-worker-protocol
  (it "installs Greeter and publishes a tool into a session extension scope"
      (with-runtime
        (fn [root]
          (let [store (doto (io/file root "store") .mkdir)
                installed (install! "apps/vis-docs/examples/vis-greeter" store)
                env {:runtime-id "babashka" :extension/package-scope :session}]
            (with-redefs [config/extension-package-scopes (constantly [{:scope "project" :directory store}])]
              (let [[spec] (catalog/session-extensions env)
                    symbol (first (get-in spec [:ext/engine :ext.engine/symbols]))]
                (expect (= "vis-greeter" (get installed "name")))
                (expect (= "vis-greeter" (:ext/name spec)))
                (expect (= 'greet (:ext.symbol/symbol symbol)))
                (expect (= "Hello, Ada!" (:result ((:ext.symbol/fn symbol) env "Ada"))))
                (let [session-text (:content (#'prompt/extensions-prompt-block env [spec] false))
                      other-text (:content (#'prompt/extensions-prompt-block (assoc env :runtime-id "toy") [spec] false))]
                  (expect (str/includes? session-text "Use the greeting tool to return a greeting.\n\nCall (greeter/greet \"Ada\")."))
                  (expect (str/includes? other-text "Use the greeting tool to return a greeting."))
                  (expect (not (str/includes? other-text "(greeter/greet"))))
                (catalog/stop! env)))))))
  (it "requires a JSON declaration and rejects unbound tools during install without loading code"
      (with-runtime
        (fn [root]
          (let [source (fixture! root)
                store (doto (io/file root "store") .mkdir)
                manifest (io/file source "vis-extension.json")]
            (spit (io/file source "babashka/extension.bb")
                  "(ns fixture.core)\n(throw (Exception. \"The install must not run this.\"))\n")
            (expect (try (install! source store) false
                         (catch Exception t (str/includes? (ex-message t) "Missing declared handler greet"))))
            (.delete manifest)
            (expect (try (install! source store) false
                         (catch Exception t (str/includes? (ex-message t) "Add a regular vis-extension.json")))))))))

(defdescribe callback-coverage
  (it "omits an unimplemented row from a session and names it for a single implementation"
      (with-runtime
        (fn [root]
          (let [source (fixture! root)
                manifest (io/file source "vis-extension.json")
                declaration (assoc (json/read-json (slurp manifest)) "context" {"handler" "context"})
                store (doto (io/file root "store") .mkdir)
                pool (worker/pool)
                env {:runtime-id "babashka" :extension/package-scope :session}]
            (binding [implementation/*bind-evidence* (atom {})]
              (try
                (spit manifest (wire/json-str declaration))
                (let [installed (install! source store)]
                  (expect (= ["context"]
                             (try (worker/register! pool {:scope :single :package-root (get installed "path")
                                                          :environment env :approved-install? true})
                                  (catch clojure.lang.ExceptionInfo e (:unbound-callbacks (ex-data e)))))))
                (spit manifest (wire/json-str (-> declaration
                                                (assoc "version" "1.0.1")
                                                (assoc-in ["implementations" "other"] "other.ext"))))
                (let [installed (install! source store)
                      entry (worker/register! pool {:scope :partial :package-root (get installed "path")
                                                    :environment env :approved-install? true})]
                  (expect (= ["greet"] (get @(:binding entry) "bound")))
                  (expect (nil? (get-in entry [:spec :ext/ctx-fn])))
                  (expect (= "Hello, Ada!" (worker/invoke! entry env "greet" ["Ada"]))))
                (finally (worker/close! pool))))))))

  (it "checks the union only after every implementation of the same installed source reports"
      (let [dir (.toFile (Files/createTempDirectory "vis-bind-coverage-" (make-array FileAttribute 0)))
            first-root (doto (io/file dir "first") .mkdir)
            second-root (doto (io/file dir "second") .mkdir)
            other-root (doto (io/file dir "other-source") .mkdir)
            declaration {"name" "vis-example" "version" "1.0.0"
                         "implementations" {"first" "first.ext" "second" "second.ext"}
                         "context" {"handler" "ctx"}
                         "hooks" [{"id" "review"}]}
            receipt (assoc (select-keys declaration ["name" "version"]) "source" "/test/source")
            report! #(implementation/check-callback-coverage! declaration %1 true %2 %3)]
        (try
          (doseq [[root data] [[first-root receipt] [second-root receipt]
                               [other-root (assoc receipt "source" "/test/other")]]]
            (spit (io/file root "receipt.json") (wire/json-str data)))
          (binding [implementation/*bind-evidence* (atom {})]
            (expect (nil? (report! first-root "first" #{"context"})))
            (expect (nil? (report! other-root "second" #{})))
            (expect (= ["hooks/review"]
                       (try (report! second-root "second" #{})
                            (catch clojure.lang.ExceptionInfo e (:unbound-callbacks (ex-data e))))))
            (expect (nil? (report! second-root "second" #{"hooks/review"}))))
          (finally (checkpoint/delete-tree! dir))))))
