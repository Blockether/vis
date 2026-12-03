(ns com.blockether.vis.internal.session.runtime-test
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [com.blockether.svar.core :as svar]
            [com.blockether.vis.contract.document :as document]
            [com.blockether.vis.contract.wire :as wire]
            [com.blockether.vis.internal.context.prompt :as prompt]
            [com.blockether.vis.internal.loop.environment :as loop-env]
            [com.blockether.vis.internal.loop.turn :as turn]
            [com.blockether.vis.internal.persistance.core :as db]
            [com.blockether.vis.internal.runtime.activation :as activation]
            [com.blockether.vis.internal.runtime.artifact :as artifact]
            [com.blockether.vis.internal.runtime.execution :as guest]
            [com.blockether.vis.internal.runtime.python :as python]
            [com.blockether.vis.internal.session.checkpoint :as checkpoint]
            [com.blockether.vis.internal.session.runtime :as runtime]
            [com.blockether.vis.internal.util :as util]
            [lazytest.core :refer [defdescribe expect it]]))

(def format-id {"runtime_id" "fake" "format_id" "vis-fake" "format_version" 1})

(def fake
  ;; Deliberately not a Python parser. The two forms store helper source and
  ;; values separately, then the third form expands a helper with that value.
  (reify runtime/SessionRuntime
    (descriptor [_]
      {:id "fake" :display-name "Fake" :language "fake" :version "1.0.0"
       :guest-protocol 1 :tool-name "fake_block" :persistence "persistent" :available true})
    (install! [_ artifact] artifact)
    (start! [_ _] (atom {:helpers {} :values {}}))
    (probe [_ environment] (not (:closed? (some-> (runtime/context-if-built environment) deref))))
    (close! [_ environment]
      (when-let [context (runtime/context-if-built environment)] (swap! context assoc :closed? true)))
    (bind-tools! [_ context bindings removals]
      (swap! context update :tools (fn [tools] (into (apply dissoc tools removals)
                                                    (map (juxt :sym :val)) bindings))))
    (bind-data! [_ context sym value] (swap! context assoc-in [:data sym] value))
    (eval-block! [_ environment source _]
      (let [context (runtime/context environment)
            [operation key value] (str/split source #" " 3)]
        (merge {:duration-ms 0 :stdout "" :lru {}}
               (case operation
                 "def" (do (swap! context assoc-in [:helpers key] value) {})
                 "set" (do (swap! context assoc-in [:values key] value) {})
                 "emit" {:stdout (str (get-in @context [:helpers key]) " "
                                      (get-in @context [:values value]))}
                 {:error {:message "Invalid fake form"}}))))
    (cancel! [_ context _] (swap! context assoc :cancelled? true))
    (check-source [_ _ source] (when (str/blank? source) "Missing fake form"))
    (format-source [_ source] (str/trim source))
    (snapshot [_] format-id)
    (capture [_ context]
      (let [{:keys [helpers values]} @context]
        {:source-file "helpers.fake"
         :source (str/join "\n" (map (fn [[k v]] (str "def " k " " v)) (sort helpers)))
         :values (update-vals values util/utf8)
         :inventory (merge (zipmap (keys helpers) (repeat "helper"))
                           (zipmap (keys values) (repeat "value")))}))
    (restore! [_ context sid]
      (when-let [{:keys [source values]} (checkpoint/read-state sid format-id "helpers.fake")]
        (swap! context assoc
          :helpers (into {} (keep #(when-let [[_ name body] (re-matches #"def ([^ ]+) (.*)" %)] [name body]))
                         (str/split-lines source))
          :values (update-vals values #(String. ^bytes % java.nio.charset.StandardCharsets/UTF_8)))))
    (core-section [_ _] "Use the Fake rules.")
    (prompt-section [_ _ _] "Use a Fake form, not Python.")
    (provider-tool [_]
      {:name "fake_block" :description "Run a Fake form." :source-param "source"
       :schema {:type "object" :properties {"source" {:type "string"}} :required ["source"]}})))

(defn- router []
  (svar/make-router [{:id :lmstudio :api-key "test" :base-url "http://127.0.0.1:1234/v1"
                     :models [{:name "model"}]}]))

(defdescribe runtime-adapter-test
  (it "registers one immutable adapter and validates the wire catalog"
      (binding [runtime/*adapters* (atom {"python" python/adapter})]
        (expect (= ["python"] (mapv :id (runtime/descriptors))))
        (runtime/register! fake)
        (expect (= ["fake" "python"] (mapv :id (runtime/descriptors))))
        (expect (document/valid-json? "gateway" "runtime_list"
                                     (wire/->wire {:runtimes (runtime/descriptors)})))
        (expect (identical? fake (runtime/adapter {:runtime-id "fake"})))
        (expect (= "echo" (runtime/format-source fake " echo ")))))
  (it "runs a Fake turn with its own source parameter, then restores its committed files"
      (binding [runtime/*adapters* (atom {"python" python/adapter})]
        (runtime/register! fake)
        (let [environment (loop-env/create-environment (router) {:db :memory :runtime-id "fake"})
              sid (:session-id environment)
              requests (atom [])
              forms ["def say hello" "set name Vis" "emit say name"]]
          (try
            (let [result (with-redefs [svar/ask-code! (fn [_ opts]
                                                       (let [n (count (swap! requests conj opts))]
                                                         (if-let [source (get forms (dec n))]
                                                           {:stop-reason :tool-calls
                                                            :tool-calls [{:id (str "call-" n) :name "fake_block"
                                                                          :input {:source source}}]}
                                                           {:stop-reason :end :content "Done"})))]
                           (turn/run-turn! environment "Use your guest" {}))
                  first-req (first @requests)
                  text (prompt/stable-prompt-text (:messages first-req))
                  [_ rev] (checkpoint/read-live sid identity)
                  manifest (checkpoint/read-manifest sid rev format-id)
                  dir (checkpoint/revision-dir sid rev)]
              (expect (= {:answer "Done"} (:answer result)))
              (expect (= ["fake_block"] (mapv :name (:tools first-req))))
              (expect (= ["source"] (get-in first-req [:tools 0 :schema :required])))
              (expect (str/includes? text "Use a Fake form, not Python."))
              (expect (not (str/includes? text "`py3`, your only tool")))
              (expect (str/includes? (pr-str (:messages (last @requests))) "hello Vis"))
              (expect (= "fake" (:runtime-id environment)))
              (expect (= format-id (select-keys manifest (keys format-id))))
              (expect (= "def say hello" (slurp (io/file dir "helpers.fake"))))
              (expect (= {"say" "helper" "name" "value"} (get manifest "inventory")))
              (expect (= 3 (get-in manifest ["values" "name" "size"])))
              (let [fork (random-uuid)
                    fork-turn (random-uuid)
                    context (runtime/start! fake {})
                    reopened (assoc environment :session-id fork :runtime/guest (atom context) :grant-owner nil)]
                (try
                  (expect (checkpoint/fork! sid fork [[(:session-turn-id result) fork-turn]] true format-id))
                  (runtime/restore! fake context fork)
                  (expect (= "hello Vis" (:stdout (guest/run-block! reopened "emit say name" nil))))
                  (let [first (checkpoint/begin-snapshot! fork "run" "guest")
                        later (checkpoint/begin-snapshot! fork "run" "guest")
                        publish #(checkpoint/publish! fork fork-turn "guest" %1 %2 %3 (constantly true)
                                                       (fn [_] (throw (AssertionError. "Must not capture")))
                                                       (fn [] nil))]
                    (expect (= :unavailable (:status (publish first (fn [f] (f)) true))))
                    (expect (= :refused (:status (publish later (fn [f] (f)) false))))
                    (expect (= rev (second (checkpoint/read-live fork identity)))))
                  (finally (checkpoint/delete-tree! (checkpoint/snapshot-dir fork))))))
            (finally
              (loop-env/dispose-environment! environment)
              (checkpoint/delete-tree! (checkpoint/snapshot-dir sid))))))))

(defdescribe runtime-activation-test
  (it "does not activate changed package bytes or a package without a compiled adapter"
      (let [dir (.toFile (java.nio.file.Files/createTempDirectory
                           "vis-runtime-catalog-" (make-array java.nio.file.attribute.FileAttribute 0)))
            archive (io/file dir "babashka.tar.gz")
            catalog (io/file dir "catalog")
            failure #(binding [activation/*boot-view* (atom nil)]
                       (try (activation/activate! dir {})
                            (catch clojure.lang.ExceptionInfo e (ex-message e))))]
        (try
          (spit archive "package bytes")
          (spit catalog (str "babashka " (util/sha256-hex "different bytes") "\n"))
          (expect (= "Selected runtime package digest does not match" (failure)))
          (spit catalog (str "babashka " (util/sha256-hex "package bytes") "\n"))
          (expect (= "This build has no adapter for the selected runtime" (failure)))
          (finally (checkpoint/delete-tree! dir))))))

(defn- package! [parent label bytes]
  (let [dir (doto (io/file parent label) .mkdir)
        digest (util/sha256-hex bytes)]
    (spit (io/file dir "catalog") (str "babashka " digest "\n"))
    (spit (io/file dir "babashka.tar.gz") bytes)
    {:dir dir :digest digest}))

(defn- package-adapter [installed before-install]
  (let [before-install (or before-install (constantly nil))]
    (reify
      runtime/ArtifactVariants
      (new-variant [_ _] (package-adapter installed before-install))
      runtime/SessionRuntime
      (descriptor [_] {:id "babashka" :available true :tool-name "bb" :persistence "ephemeral"})
      (provider-tool [_] {:name "bb"})
      (snapshot [_] {:reason "Fixture."})
      (install! [_ {:keys [archive digest] :as ref}]
        (before-install ref)
        (swap! installed conj {:digest digest :bytes (slurp archive)}))
      (start! [_ {:keys [environment]}] (get-in environment [:runtime/artifact :digest]))
      (restore! [_ _ _] nil)
      (bind-tools! [_ _ _ _] nil)
      (bind-data! [_ _ _ _] nil)
      (probe [_ _] true)
      (close! [_ _] nil)
      (eval-block! [_ _ _ _] {})
      (cancel! [_ _ _] nil)
      (check-source [_ _ _] nil)
      (format-source [_ source] source)
      (capture [_ _] nil)
      (core-section [_ _] "")
      (prompt-section [_ _ _] ""))))

(defdescribe runtime-artifact-lifecycle-test
  (it "does not reclaim before boot settles or while the gateway owns a claim"
      (let [dir (.toFile (java.nio.file.Files/createTempDirectory
                           "vis-runtime-claims-" (make-array java.nio.file.attribute.FileAttribute 0)))
            store (io/file dir "store")
            {packages :dir :keys [digest]} (package! dir "packages" "package")
            started (promise)
            complete (promise)
            installed (atom [])
            adapter (package-adapter installed (fn [ref]
                                                 (deliver started ref)
                                                 (deref complete 5000 nil)
                                                 (throw (ex-info "Guest setup failed" {}))))]
        (try
          (binding [activation/*boot-view* (atom nil) runtime/*adapters* (atom {})]
            (let [boot (future (try (activation/activate! packages {"babashka" adapter} store)
                                      (catch clojure.lang.ExceptionInfo e (ex-message e))))]
                (try
                  (let [ref (deref started 5000 nil)]
                    (expect (= digest (:digest ref)))
                    (expect (= 0 (:deleted (artifact/collect! store))))
                    (expect (.isFile ^java.io.File (:archive ref))))
                  (finally (deliver complete true)))
                (expect (= "Guest setup failed" (deref boot 5000 nil)))
                (expect (nil? @activation/*boot-view*))
                (expect (nil? (runtime/adapter {:runtime-id "babashka"})))))
          (expect (= 1 (:deleted (artifact/collect! store))))
          (finally (checkpoint/delete-tree! dir)))))
  (it "collects after the last user releases an unpinned package"
      (let [dir (.toFile (java.nio.file.Files/createTempDirectory
                           "vis-runtime-users-" (make-array java.nio.file.attribute.FileAttribute 0)))
            store (io/file dir "store")
            {packages :dir :keys [digest]} (package! dir "packages" "package")
            one (artifact/claim! store "babashka" digest (io/file packages "babashka.tar.gz"))
            two (artifact/claim! store "babashka" digest nil)]
        (try
          (artifact/release! store one)
          (artifact/release! store one)
          (expect (= 0 (:deleted (artifact/collect! store))))
          (artifact/release! store two)
          (expect (= 1 (:deleted (artifact/collect! store))))
          (finally
            (artifact/release! store one)
            (artifact/release! store two)
            (checkpoint/delete-tree! dir)))))
  (it "recovers the claim of an exited process without consulting its PID"
      (let [dir (.toFile (java.nio.file.Files/createTempDirectory
                           "vis-runtime-crash-" (make-array java.nio.file.attribute.FileAttribute 0)))
            store (io/file dir "store")
            {packages :dir :keys [digest]} (package! dir "packages" "package")
            ready (io/file dir "ready")
            output (io/file dir "child.log")
            code (pr-str `(do (require 'com.blockether.vis.internal.runtime.artifact)
                              ((requiring-resolve 'com.blockether.vis.internal.runtime.artifact/claim!)
                               (clojure.java.io/file ~(.getPath store)) "babashka" ~digest
                               (clojure.java.io/file ~(.getPath (io/file packages "babashka.tar.gz"))))
                              (spit ~(.getPath ready) "ready")
                              @(promise)))
            child (.start (doto (ProcessBuilder.
                                  ^java.util.List [(str (io/file (System/getProperty "java.home") "bin" "java"))
                                                   "-cp" (System/getProperty "java.class.path")
                                                   "clojure.main" "-e" code])
                            (.redirectErrorStream true)
                            (.redirectOutput output)))]
        (try
          (loop [left 600]
            (when (and (pos? left) (.isAlive child) (not (.exists ready)))
              (Thread/sleep 50)
              (recur (dec left))))
          (expect (.exists ready) (slurp output))
          (expect (= 0 (:deleted (artifact/collect! store))))
          (.destroyForcibly child)
          (expect (.waitFor child 5 java.util.concurrent.TimeUnit/SECONDS))
          (expect (= 1 (:deleted (artifact/collect! store))))
          (finally
            (.destroyForcibly child)
            (.waitFor child 5 java.util.concurrent.TimeUnit/SECONDS)
            (checkpoint/delete-tree! dir)))))
  (it "keeps the boot selection and restores an older persisted ref without rebinding new sessions"
      (let [dir (.toFile (java.nio.file.Files/createTempDirectory
                           "vis-runtime-pins-" (make-array java.nio.file.attribute.FileAttribute 0)))
            store (io/file dir "store")
            first-package (package! dir "one" "one")
            second-package (package! dir "two" "two")
            installed (atom [])
            first-adapter (package-adapter installed nil)
            second-adapter (package-adapter installed nil)]
        (try
          (let [db-path (.getPath (io/file dir "sessions.db"))
                [sid binding-one]
                (binding [activation/*boot-view* (atom nil) runtime/*adapters* (atom {})]
                  (activation/activate! (:dir first-package) {"babashka" first-adapter} store)
                  (activation/activate! (:dir second-package) {"babashka" second-adapter} store)
                  (let [env (loop-env/create-environment (router) {:db db-path :runtime-id "babashka"})]
                    (try
                      (let [ref (activation/session-binding! "babashka" nil)
                            stored (:runtime-artifact-digest (db/db-get-session (:db-info env) (:session-id env)))]
                        (expect (= (:digest first-package) stored))
                        (expect (= stored (runtime/context env)))
                        [(:session-id env) ref])
                      (finally (loop-env/dispose-environment! env)))))]
            (expect (not (identical? first-adapter (:adapter binding-one))))
            (artifact/release! store binding-one)
            (expect (= 0 (:deleted (artifact/collect! store))))
            (binding [activation/*boot-view* (atom nil) runtime/*adapters* (atom {})]
              (activation/activate! (:dir second-package) {"babashka" second-adapter} store)
              (let [resumed (loop-env/create-environment (router) {:db db-path :session sid :runtime-id "python"})
                    fresh (activation/session-binding! "babashka" nil)]
                (try
                  (expect (= "babashka" (:runtime-id resumed)))
                   (expect (= (:digest binding-one) (runtime/context resumed)))
                  (expect (not (identical? second-adapter (runtime/adapter resumed))))
                  (expect (= (:digest second-package) (:digest fresh)))
                  (expect (not (identical? second-adapter (:adapter fresh))))
                  (expect (= ["one" "two" "one"] (mapv :bytes @installed)))
                  (finally
                    (loop-env/dispose-environment! resumed)
                    (artifact/release! store (:runtime/artifact resumed))
                    (artifact/release! store fresh)))))
            (binding [activation/*boot-view* (atom nil) runtime/*adapters* (atom {})]
              (activation/activate! nil {"babashka" second-adapter} store)
              (expect (= ["python"] (mapv :id (runtime/descriptors))))
              (let [pinned (activation/session-binding! "babashka" (:digest binding-one))]
                (try (expect (= (:digest first-package) (:digest pinned)))
                     (finally (artifact/release! store pinned))))))
          (finally (checkpoint/delete-tree! dir))))))
