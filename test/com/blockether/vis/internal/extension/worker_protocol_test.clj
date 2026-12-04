(ns com.blockether.vis.internal.extension.worker-protocol-test
  (:require [charred.api :as json]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [com.blockether.vis.contract.wire :as wire]
            [com.blockether.vis.internal.config.core :as config]
            [com.blockether.vis.internal.context.prompt :as prompt]
            [com.blockether.vis.internal.extension.install :as install]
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
  (if-let [archive (runtime-fixture/archive "babashka")]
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
      (io/copy (runtime-fixture/source-file "babashka" name) (io/file dir name)))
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
