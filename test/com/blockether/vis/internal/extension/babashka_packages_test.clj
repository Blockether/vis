;; End to end: an installed Babashka package in a Babashka session.
(ns com.blockether.vis.internal.extension.babashka-packages-test
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [com.blockether.svar.core :as svar]
            [com.blockether.vis.internal.config.toggles :as toggles]
            [com.blockether.vis.internal.context.loop :as ctx-loop]
            [com.blockether.vis.internal.channel.slash :as slash]
            [com.blockether.vis.internal.extension.babashka-packages :as babashka-packages]
            [com.blockether.vis.internal.extension.install :as install]
            [com.blockether.vis.internal.extension.registry :as registry]
            [com.blockether.vis.internal.loop.environment :as environment]
            [com.blockether.vis.internal.python.extensions :as python-extensions]
            [com.blockether.vis.internal.runtime.babashka :as babashka]
            [com.blockether.vis.internal.runtime.execution :as guest]
            [com.blockether.vis.internal.session.checkpoint :as checkpoint]
            [com.blockether.vis.internal.session.runtime :as runtime]
            [com.blockether.vis.internal.workspace.core :as workspace]
            [lazytest.core :refer [defdescribe expect it]])
  (:import [java.io File]
           [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]))

(defn- package-file
  []
  (let [os
        ({"Mac OS X" "macos" "Linux" "linux"} (System/getProperty "os.name"))

        arch
        ({"aarch64" "arm64" "amd64" "x64"} (System/getProperty "os.arch"))

        f
        (io/file "target" (str "vis-runtime-babashka-" os "-" arch ".tar.gz"))]

    (when (.isFile f) f)))

(defn- copy-tree!
  [^File from ^File to]
  (doseq [^File f
          (file-seq from)

          :when (.isFile f)
          :let [target
                (io/file to (str (.relativize (.toPath from) (.toPath f))))]]

    (io/make-parents target)
    (io/copy f target)))

(defn- block!
  [env code]
  (let [result (guest/run-block! env code nil)]
    (expect (nil? (:error result)) (pr-str {:source code :error (:error result)}))
    (:stdout result)))

(defn- owned-workers
  [scope]
  (filter (fn [[[owner _] _]]
            (= owner scope))
          @@@#'babashka-packages/workers))

(defn- install-package!
  [dir package]
  (with-bindings {#'install/*child-path* ""}
    (install/install! {:source (str package)
                       :directory (io/file dir ".vis" "extensions")
                       :scope :project
                       :runtime "babashka"
                       :trust true})))

(defdescribe
  babashka-session-packages
  (when-let [archive (package-file)]
    (it "publishes installed Babashka contributions before a session starts"
        (let [^File dir (.toFile (Files/createTempDirectory "vis-bb-catalog-"
                                                           (make-array FileAttribute 0)))
              package (io/file dir "source")
              entry (io/file package "babashka/extension.bb")
              root (.getCanonicalPath dir)]
          (binding [workspace/*workspace-root* root
                    runtime/*adapters* (atom {"babashka" babashka/adapter})]
            (try
              (io/make-parents entry)
              (io/copy (io/file "test/resources/extensions/babashka-contributions.bb") entry)
              (spit (io/file package "babashka/bb.edn") "{}")
              (runtime/install! babashka/adapter {:archive archive})
              (install-package! dir package)
              (let [rows (babashka-packages/sync-host-catalog! root)
                    provider (registry/provider-by-id :bb_test)
                    setting (toggles/target-toggle-spec root "current")]
                (expect (= ["bb-contributions"] (mapv :ext/name rows)))
                (expect (= "review" (:key (first (babashka-packages/app-catalog false)))))
                (expect (= "babashka" (babashka-packages/automation-runtime root "bb-contributions" "manual")))
                (expect (empty? (owned-workers [::babashka-packages/host root])))
                (expect (= "test-token" (:token ((:provider/get-token-fn provider)))))
                (expect (some #{"project"} (:scopes setting)))
                (expect (seq (owned-workers [::babashka-packages/host root]))))
              (finally (babashka-packages/close!)
                       (registry/set-babashka-providers! root [])
                       (toggles/set-babashka-toggles! root [])
                       (checkpoint/delete-tree! dir))))))
    (it
      "calls installed Babashka tools with shared resources, reloads them, and stops their workers"
      (let [^File dir (.toFile (Files/createTempDirectory "vis-bb-packages-"
                                                          (make-array FileAttribute 0)))
            package (io/file dir "vis-greeter")
            bb-only (io/file dir "vis-fixture")
            callbacks (io/file dir "vis-callbacks")
            router (svar/make-router [{:id :lmstudio
                                       :api-key "test"
                                       :base-url "http://127.0.0.1:1234/v1"
                                       :models [{:name "model"}]}])
            python! (fn [& _]
                      (throw (AssertionError. "A Babashka session must not load Python.")))]

        (copy-tree! (io/file "apps/vis-docs/examples/vis-greeter") package)
        (copy-tree! (io/file "test/resources/extensions/babashka-v2") bb-only)
        (let [resource (io/file bb-only "shared/salutation.txt")
              entry (io/file bb-only "babashka/extension.bb")]
          (io/make-parents resource)
          (spit resource "Greetings, ")
          (.mkdir (io/file bb-only "babashka/src"))
          (spit (io/file bb-only "babashka/bb.edn") "{:paths [\"src\" \"../shared\"]}")
          (spit entry (str/replace (slurp entry)
                                   "(str (public-helper name) punctuation)"
                                   "(str (slurp (clojure.java.io/resource \"salutation.txt\")) name punctuation)")))
        (let [entry (io/file callbacks "babashka/extension.bb")]
          (io/make-parents entry)
          (spit entry
                (str/replace (slurp "test/resources/extensions/babashka-callbacks.bb")
                             ":name \"vis-greeter\""
                             ":name \"vis-callbacks\""))
          (spit (io/file callbacks "babashka/bb.edn") "{}"))
        (try
          (binding [workspace/*workspace-root* (str dir)
                    runtime/*adapters* (atom {"babashka" babashka/adapter})]

            (runtime/install! babashka/adapter {:archive archive})
            (let [entry (io/file package "babashka/extension.bb")
                  marker (io/file dir "entry-loaded")]
              (spit entry (str "\n(spit " (pr-str (str marker)) " \"loaded\")\n") :append true))
            (with-redefs [python-extensions/ensure-python-extensions-loaded! python!
                          python-extensions/install-package! python!]

              (install-package! dir package)
              (expect (not (.exists (io/file dir "entry-loaded"))))
              (install-package! dir bb-only)
              (install-package! dir callbacks)
              (let [env (environment/create-environment router
                                                        {:runtime-id "babashka"
                                                         :db (str (io/file dir "session.db"))})
                    scope (:babashka/scope env)]

                (try
                  (ctx-loop/set-turn-state! env :session-turn-id (random-uuid))
                  (expect (= "Hello, Ada!\n" (block! env "(println (greeter/greet \"Ada\"))")))
                  (expect (= "loaded" (slurp (io/file dir "entry-loaded"))))
                  (expect (= "Greetings, Ada?\n"
                             (block! env "(println (hello/greet \"Ada\" {:mark \"?\"}))")))
                  (expect (= 3 (count (owned-workers scope))))
                  (let [binding (first (:ext/keybindings
                                         (first (filter #(= "vis-callbacks" (:ext/name %))
                                                        (babashka-packages/command-catalog)))))
                        live-env (assoc env :channel "tui")
                        result (slash/dispatch live-env
                                               {:channel/id :tui :session/id (:session-id live-env)}
                                               (:command binding))]

                    (expect (= "Hello, Ada!" (get-in result [:result :slash/title]))))
                  (let [blocked (guest/run-block! env "(println :blocked)" nil)]
                    (expect (= "The Babashka guard refused this block."
                               (get-in blocked [:error :message])))
                    (expect (nil? (:stdout blocked))))
                  (let [[_ entry] (first (filter #(= "vis-greeter" (second (key %)))
                                                 (owned-workers scope)))
                        sid (:session-id env)
                        block "(println (greeter/greet \"Ada\"))"]

                    (swap! environment/cache assoc sid (#'environment/new-cache-entry env))
                    (doseq [file ["vis-extension.json" "pyproject.toml"]]
                      (let [f (io/file package file)]
                        (spit f (str/replace (slurp f) "1.0.0" "1.0.1"))))
                    (let [f (io/file package "babashka/extension.bb")]
                      (spit f (str/replace (slurp f) "Hello" "Welcome")))
                    (install-package! dir package)
                    (expect (= "Hello, Ada!\n" (environment/with-turn-lock sid #(block! % block))))
                    (python-extensions/announce-reload!)
                    (expect (= "Welcome, Ada!\n"
                               (environment/with-turn-lock sid #(block! % block))))
                    (expect (true? @(:closed? entry)))
                    (let [current (mapv val (owned-workers scope))]
                      (environment/dispose-environment! env)
                      (expect (empty? (owned-workers scope)))
                      (expect (every? #(true? @(:closed? %)) current))))
                  (finally (swap! environment/cache dissoc (:session-id env))
                           (environment/dispose-environment! env)
                           (checkpoint/delete-tree! (checkpoint/snapshot-dir (:session-id
                                                                               env))))))))
          (finally (checkpoint/delete-tree! dir)))))))
