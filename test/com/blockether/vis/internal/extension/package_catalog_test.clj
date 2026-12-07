(ns com.blockether.vis.internal.extension.package-catalog-test
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [com.blockether.svar.core :as svar]
            [com.blockether.vis.internal.config.toggles :as toggles]
            [com.blockether.vis.internal.context.loop :as ctx-loop]
            [com.blockether.vis.internal.channel.slash :as slash]
            [com.blockether.vis.internal.extension.package-catalog :as package-catalog]
            [com.blockether.vis.internal.extension.install :as install]
            [com.blockether.vis.internal.extension.loose-catalog :as loose]
            [com.blockether.vis.internal.extension.worker :as worker]
            [com.blockether.vis.internal.extension.registry :as registry]
            [com.blockether.vis.internal.loop.environment :as environment]
            [com.blockether.vis.internal.python.extensions :as python-extensions]
            [com.blockether.vis.internal.runtime.execution :as guest]
            [com.blockether.vis.internal.runtime.packages :as packages]
            [com.blockether.vis.internal.extension.worker-protocol-test :as protocol-test]
            [com.blockether.vis.internal.session.checkpoint :as checkpoint]
            [com.blockether.vis.internal.session.runtime :as runtime]
            [com.blockether.vis.internal.workspace.core :as workspace]
            [com.blockether.vis.internal.view.core :as view]
            [com.blockether.vis.runtime-fixture :as runtime-fixture]
            [lazytest.core :refer [defdescribe expect it]])
  (:import [java.io File]
           [java.util.concurrent CountDownLatch TimeUnit]
           [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]))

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
          @@@#'package-catalog/workers))

(defdescribe
  package-worker-idle-test
  (it
    "keeps an idle session while its package worker owns a live view"
    (let [sid
          "package-worker-idle-test"

          scope
          [sid :current]

          env
          {:session-id sid :extension/package-scope scope}

          cache-entry
          (#'environment/new-cache-entry env)

          process
          (Object.)

          retired-process
          (Object.)

          pool
          (atom {[scope "panel"] {:worker (atom process)}
                 [[sid :retired] "panel"] {:worker (atom retired-process)}})

          viewed
          (atom process)

          stopped
          (atom [])

          evict!
          #(#'environment/evict-if-idle! sid 0 % str)]

      (swap! environment/cache assoc sid cache-entry)
      (try (with-redefs-fn {#'package-catalog/workers (atom pool)
                            #'view/owner-context-open? #(identical? @viewed %)
                            #'environment/dispose-environment! (fn [_ cause _]
                                                                 (swap! stopped conj cause))}
             (fn []
               (expect (false? (evict! :idle-timeout)))
               (expect (identical? cache-entry (get @environment/cache sid)))
               (expect (empty? @stopped))
               (expect (true? (evict! :session-limit)))
               (expect (= [:session-limit] @stopped))
               (swap! environment/cache assoc sid cache-entry)
               (reset! viewed retired-process)
               (expect (true? (evict! :idle-timeout)))
               (expect (= [:session-limit :idle-timeout] @stopped))))
           (finally (swap! environment/cache dissoc sid))))))

;; Each call waits until all `n` calls run. A serial caller times out on its first call.
(defn- all-at-once
  [n f]
  (let [arrived (CountDownLatch. n)]
    (fn [& args]
      (.countDown arrived)
      (if (.await arrived 10 TimeUnit/SECONDS)
        (apply f args)
        (throw (ex-info "The calls did not run at the same time." {}))))))

(defdescribe
  parallel-package-workers-test
  (it "starts the workers of a session's packages at the same time and keeps their order"
      (let [names ["alpha" "beta" "delta" "gamma"]
            rows (into (sorted-map) (map (fn [n] [n {:runtime-id "fixture" :source {:path n}}])) names)
            register! (all-at-once (count names)
                                   (fn [_ opts] {:spec {:ext/name (get-in opts [:source :path])}}))]
        (with-redefs [loose/resolve-rows (fn [_ _] {:rows rows :failures []})
                      package-catalog/installed-packages (fn [_ _] {})
                      worker/register! register!
                      worker/prune-scope! (fn [_ _ _] nil)]
          (let [specs (deref (future (package-catalog/session-extensions
                                       {:runtime-id "fixture" :extension/package-scope [:s :current]}
                                       nil))
                             20000 ::timeout)]
            (expect (not= ::timeout specs))
            (expect (= names (mapv :ext/name specs)))))))
  (it "discovers the loose extensions at the same time and keeps the last winner"
      (let [records [{:file "a.py" :source {:entry "a"} :descriptor {"id" "fixture"}}
                     {:file "b.py" :source {:entry "b"} :descriptor {"id" "fixture"}}
                     {:file "c.py" :source {:entry "c"} :descriptor {"id" "fixture"}}]
            discover! (all-at-once (count records)
                                   (fn [_ source] {"name" (if (= "c" (:entry source)) "a" (:entry source))}))]
        (with-redefs [worker/discover! discover!]
          (let [{:keys [rows failures]} (deref (future (loose/resolve-rows records (Object.)))
                                               20000 ::timeout)]
            (expect (empty? failures))
            (expect (= ["a" "b"] (keys rows)))
            ;; The later file wins the name, as in the serial loop.
            (expect (= "c" (get-in rows ["a" :source :entry]))))))))

(defn- install-package!
  [dir package]
  (with-bindings {#'install/*child-path* ""}
    (install/install! {:source (str package)
                       :directory (io/file dir ".vis" "extensions")
                       :scope :project
                       :runtime (runtime-fixture/pinned-id)
                       :trust true})))

(defdescribe
  pinned-session-extensions
  (when-let [archive (runtime-fixture/pinned-archive)]
    (it "binds installed package contributions before a session starts"
        (let [^File dir (.toFile (Files/createTempDirectory "vis-bb-catalog-"
                                                           (make-array FileAttribute 0)))
              package (io/file dir "source")
              root (.getCanonicalPath dir)]
          (binding [workspace/*workspace-root* root
                    runtime/*adapters* (atom {})
                    packages/*registry* (atom {})]
            (try
              (copy-tree! (runtime-fixture/extension-fixture "contributions") package)
              (#'protocol-test/stage-runtime! dir archive)
              (install-package! dir package)
              (let [rows (package-catalog/sync-host-catalog! root)
                    provider (registry/provider-by-id :bb_test)
                    setting (toggles/target-toggle-spec root "current")]
                (expect (= ["bb-contributions"] (mapv :ext/name rows)))
                (expect (= "review" (:key (first (package-catalog/app-catalog false)))))
                (expect (=
                             (runtime-fixture/pinned-id)
                             (package-catalog/automation-runtime root "bb-contributions" "manual")))
                (expect (seq (owned-workers [::package-catalog/host root])))
                (expect (= "test-token" (:token ((:provider/get-token-fn provider)))))
                (expect (some #{"project"} (:scopes setting))))
              (finally (package-catalog/close!)
                       (registry/set-package-providers! root [])
                       (toggles/set-package-toggles! root [])
                       (checkpoint/delete-tree! dir))))))
    (it
      "calls installed package tools with shared resources, reloads them, and stops their workers"
      (let [^File dir (.toFile (Files/createTempDirectory "vis-package-catalog-"
                                                          (make-array FileAttribute 0)))
            package (io/file dir "vis-greeter")
            single (io/file dir "vis-fixture")
            callbacks (io/file dir "vis-callbacks")
            router (svar/make-router [{:id :lmstudio
                                       :api-key "test"
                                       :base-url "http://127.0.0.1:1234/v1"
                                       :models [{:name "model"}]}])
            python! (fn [& _]
                      (throw (AssertionError. "This package session must not load Python.")))]

        (copy-tree! (runtime-fixture/extension-fixture "example") package)
        (copy-tree! (runtime-fixture/extension-fixture "single") single)
        (let [resource (io/file single "shared/salutation.txt")
              entry (io/file single (runtime-fixture/extension-entry single))
              {:keys [source-directory settings shared-paths]} (runtime-fixture/extension-paths)]
          (io/make-parents resource)
          (spit resource "Greetings, ")
          (.mkdir (io/file single source-directory))
          (spit (io/file single settings) shared-paths)
          (spit entry (runtime-fixture/source-text "session/greeting-resource.txt")))
        (copy-tree! (runtime-fixture/extension-fixture "callbacks") callbacks)
        (let [manifest (io/file callbacks "vis-extension.json")]
          (spit manifest (str/replace (slurp manifest) "\"vis-greeter\"" "\"vis-callbacks\"")))
        (try
          (binding [workspace/*workspace-root* (str dir)
                    runtime/*adapters* (atom {})
                    packages/*registry* (atom {})]

            (#'protocol-test/stage-runtime! dir archive)
            (with-redefs [python-extensions/ensure-python-extensions-loaded! python!]

              (install-package! dir package)
              (install-package! dir single)
              (install-package! dir callbacks)
              (let [env (environment/create-environment router
                                                        {:runtime-id (runtime-fixture/pinned-id)
                                                         :db (str (io/file dir "session.db"))})
                    scope (:extension/package-scope env)]

                (try
                  (ctx-loop/set-turn-state! env :session-turn-id (random-uuid))
                  (expect (= "Hello, Ada!\n" (block! env (runtime-fixture/source-text "session/catalog-greet.txt"))))
                  (expect (= "Greetings, Ada?\n"
                             (block! env (runtime-fixture/source-text "session/catalog-shared-greet.txt"))))
                  (expect (= 3 (count (owned-workers scope))))
                  (let [binding (first (:ext/keybindings
                                         (first (filter #(= "vis-callbacks" (:ext/name %))
                                                        (package-catalog/command-catalog)))))
                        live-env (assoc env :channel "tui")
                        result (slash/dispatch live-env
                                               {:channel/id :tui :session/id (:session-id live-env)}
                                               (:command binding))]

                    (expect (= "Hello, Ada!" (get-in result [:result :slash/title]))))
                  (let [blocked (guest/run-block! env (runtime-fixture/source-text "session/catalog-blocked.txt") nil)]
                    (expect (str/includes? (get-in blocked [:error :message])
                                           "guard refused this block"))
                    (expect (nil? (:stdout blocked))))
                  (let [[_ entry] (first (filter #(= "vis-greeter" (second (key %)))
                                                 (owned-workers scope)))
                        sid (:session-id env)
                        block (runtime-fixture/source-text "session/catalog-greet.txt")]

                    (swap! environment/cache assoc sid (#'environment/new-cache-entry env))
                    (doseq [file ["vis-extension.json" "pyproject.toml"]]
                      (let [f (io/file package file)]
                        (when (.isFile f) (spit f (str/replace (slurp f) "1.0.0" "1.0.1")))))
                    (let [f (io/file package (runtime-fixture/extension-entry package))]
                      (spit f (str/replace (slurp f) "Hello" "Welcome")))
                    (install-package! dir package)
                    (expect (= "Hello, Ada!\n" (environment/with-turn-lock sid #(block! % block))))
                    (package-catalog/complete-reload!)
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
