(ns com.blockether.vis.internal.runtime.babashka-test
  (:require [com.blockether.vis.runtime-fixture :as runtime-fixture]
            [charred.api :as json]
            [clojure.java.io :as io]
            [clojure.java.shell :as sh]
            [clojure.string :as str]
            [com.blockether.svar.core :as svar]
            [com.blockether.vis.contract.document :as document]
            [com.blockether.vis.contract.wire :as wire]
            [com.blockether.vis.internal.attachment.fixtures :as fixtures]
            [com.blockether.vis.internal.channel.form :as form]
            [com.blockether.vis.internal.config.runtime-settings :as settings]
            [com.blockether.vis.internal.context.loop :as ctx-loop]
            [com.blockether.vis.internal.context.prompt :as prompt]
            [com.blockether.vis.internal.runtime.artifact :as artifact]
            [com.blockether.vis.internal.gateway.state :as gateway]
            [com.blockether.vis.internal.foundation.mpl-capture :as mpl-capture]
            [com.blockether.vis.internal.extension.core :as extension]
            [com.blockether.vis.internal.loop :as loop]
            [com.blockether.vis.internal.loop.environment :as environment]
            [com.blockether.vis.internal.loop.turn :as turn]
            [com.blockether.vis.internal.paths :as paths]
            [com.blockether.vis.internal.persistance.core :as db]
            [com.blockether.vis.internal.runtime.activation :as activation]
            [com.blockether.vis.internal.runtime.babashka :as babashka]
            [com.blockether.vis.internal.runtime.execution :as guest]
            [com.blockether.vis.internal.runtime.packages :as packages]
            [com.blockether.vis.test-direct-runtime :as direct]
            [com.blockether.vis.internal.sandbox.jail :as jail]
            [com.blockether.vis.internal.session.cancellation :as cancellation]
            [com.blockether.vis.internal.session.checkpoint :as checkpoint]
            [com.blockether.vis.internal.session.runtime :as runtime]
            [com.blockether.vis.internal.util :as util]
            [com.blockether.vis.internal.view.core :as view]
            [com.blockether.vis.internal.view.sink :as view-sink]
            [com.blockether.vis.internal.workspace.core :as workspace]
            [lazytest.core :refer [around-each defdescribe expect it]])
  (:import [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]
           [java.util.concurrent ExecutionException]))

(def ^:private compiled-id (:id (runtime/descriptor babashka/adapter)))

(defdescribe babashka-package-requirement
             (when (= "1" (System/getenv "VIS_REQUIRE_BABASHKA_E2E"))
               (it "has the staged Babashka package for this host"
                   (let [id compiled-id]
                     (expect (and (runtime-fixture/archive id) (runtime-fixture/pinned-archive id))
                             "Run bin/stage-runtime-packages --fixtures target/runtime-fixtures.")))))

(defn- router
  []
  (svar/make-router [{:id :lmstudio
                      :api-key "test"
                      :base-url "http://127.0.0.1:1234/v1"
                      :models [{:name "model"}]}]))

(defn- temp-dir
  []
  (.toFile (Files/createTempDirectory "vis-bb-test-" (make-array FileAttribute 0))))

(defn- denied-read-source
  [file]
  ;; Linux masks a denied file with an empty read. Seatbelt refuses the read.
  (str "(println (try (let [text (slurp " (pr-str (.getPath ^java.io.File file))
       ")] (if (empty? text) :denied text)) (catch Exception _ :denied))) "))

(defn- check-denied-show!
  [env ^java.io.File file]
  (let [path (.getCanonicalPath file)]
    (try
      (extension/register-op-hook! {:op :fs/access :owner ::deny-show
                                    :fn (fn [_ _ target]
                                          (when (= path (:path target)) "The gateway denied this read."))})
      (let [source (str "(try (vis/show " (pr-str path) ") "
                        "(catch Exception e (println (ex-message e))))")
            result (guest/run-block! env source nil)]
        (expect (nil? (:error result)) (pr-str result))
        (expect (= (str path ": The gateway denied this read.\n") (:stdout result))))
      (finally (extension/unregister-op-hooks-for-owner! ::deny-show)))))

(defn- run-turn!
  [env forms requests]
  (let [{:keys [name source-param]} (runtime/session-provider-tool env)]
    (with-redefs [svar/ask-code! (fn [_ opts]
                                 (let [n (count (swap! requests conj opts))]
                                   (if-let [source (get forms (dec n))]
                                     {:stop-reason :tool-calls
                                      :tool-calls
                                      [{:id (str "call-" n) :name name :input {source-param source}}]}
                                     {:stop-reason :end :content "Done"})))]
    (turn/run-turn! env "Run the supplied blocks." {}))))

(defn- with-worker-deadline
  [f]
  (let [work (cancellation/worker-future "vis-babashka-e2e" (bound-fn [] (f)) {:platform? true})]
    (try
      (when (= ::timeout (deref work 90000 ::timeout))
        (throw (ex-info "The Babashka test did not finish in 90 seconds." {})))
      (catch ExecutionException ex (throw (.getCause ex)))
      (finally (future-cancel work)))))

(defdescribe
  babashka-runtime
  (around-each [f] (with-worker-deadline f))
  ;; Optional runtime: the CI job stages the checksum-verified package first.
  (when-let [archive (runtime-fixture/pinned-archive "babashka")]
    (it
      "runs a jailed session, restores a new worker, and reads a fork without Python"
      (let [dir (temp-dir)
            fork (atom nil)
            denied (io/file dir "closed.txt")
            allowed (io/file dir "open.txt")
            db (.getPath (io/file dir "sessions.db"))
            contexts (atom [])
            sid (atom nil)
            descriptor (json/read-json (slurp (runtime-fixture/pinned-source-file "babashka" "vis-runtime.json")))
            package (io/file dir "runtimes" "babashka" (get descriptor "version"))
            policy jail/runtime-worker-policy]

        (binding [activation/*boot-view* (atom nil)
                  runtime/*adapters* (atom {"python" direct/adapter})]
          (try
            (spit denied "blocked test text")
            (spit allowed "open test text")
            (.mkdirs package)
            (let [unpack (sh/sh "tar" "-xzf" (str archive) "-C" (str package))]
              (expect (zero? (:exit unpack)) (:err unpack)))
            (with-bindings {#'packages/*registry* (atom {})}
              (with-redefs [paths/vis-home (constantly (str dir))]
                (#'activation/load-boot-catalog!)))
            (expect (document/valid-json? "gateway"
                                         "runtime_list"
                                         (wire/->wire {:runtimes (runtime/descriptors)})))
            ;; Add a fixture rule at the jail compiler. The real OS must enforce it.
            (with-redefs [jail/runtime-worker-policy
                          (fn [base manifest authority]
                            (policy (-> base
                                        (assoc :disabled? false
                                               :net-enabled? false)
                                        (update :allow-read conj (.getCanonicalPath allowed))
                                        (update :deny-read conj (.getCanonicalPath denied)))
                                    manifest
                                    authority))]
              (let
                [open! (fn [opts]
                         (let [env (environment/create-environment (router) (assoc opts :db db))]
                           (swap! contexts conj env)
                           env))
                 env (open! {:runtime-id "babashka"})
                 _ (reset! sid (:session-id env))
                 requests (atom [])
                 result
                 (run-turn!
                   env
                   ["(require '[clojure.string :as s]) (defn say [x] (s/upper-case x)) (def who \"Vis\")"
                    (str "(println (say who)) (println (vis/show "
                         (pr-str (.getPath allowed))
                         ")) "
                         (denied-read-source denied)
                         "(println (get-in (vis/wait (vis/bash \"printf bash-ok\") 30000) [\"value\" \"out\"]))")]
                   requests)
                 request (first @requests)
                 text (prompt/stable-prompt-text (:messages request))
                 format (runtime/snapshot babashka/adapter)
                 [_ rev] (checkpoint/read-live @sid identity)
                 manifest (checkpoint/read-manifest @sid rev format)
                 first-context (runtime/context env)
                 transcript (:stdout (guest/run-block!
                                       env
                                       (str "(println (say who)) (println (vis/show "
                                            (pr-str (.getPath allowed))
                                            ")) "
                                            (denied-read-source denied)
                                            "(println (get-in (vis/wait (vis/bash \"printf bash-ok\") 30000) [\"value\" \"out\"])) "
                                            "(println (get-in (vis/wait (vis/bash \"printf handle-ok\") 30000) [\"value\" \"out\"])) "
                                            "(println (if (resolve 'council/read) :council-ready :council-missing))")
                                       nil))]

                (expect (= {:answer "Done"} (:answer result)))
                (expect (= ["bb"] (mapv :name (:tools request))))
                (expect (str/includes? text "runs Babashka"))
                (expect (not (str/includes? text "`py3`, your only tool")))
                (expect (nil? (re-find #"\b(?:await|asyncio|Path)\b|print\(|```python" text)))
                (expect (str/includes? transcript "VIS"))
                (expect (str/includes? transcript "open test text"))
                (expect (str/includes? transcript ":denied"))
                (check-denied-show! env denied)
                (expect (not (str/includes? transcript "blocked test text")))
                (expect (str/includes? transcript "bash-ok"))
                (expect (str/includes? transcript "handle-ok"))
                (expect (str/includes? transcript ":council-ready"))
                (expect (= {"say" "helper" "who" "value"} (get manifest "inventory")))
                (expect (seq (get (wire/parse-json (slurp (io/file (checkpoint/revision-dir @sid rev)
                                                                  "helpers.clj")))
                                  "forms")))
                (runtime/close! (runtime/adapter env) env)
                (expect (not (runtime/enterable? env)))
                (let [reopened (open! {:session @sid})]
                  (expect (= "babashka" (:runtime-id reopened)))
                  (expect (= "VIS\n"
                             (:stdout (guest/run-block! reopened "(println (say who))" nil))))
                  (expect (not (identical? first-context (runtime/context reopened))))
                  (let [forked (with-redefs [loop/db-info (constantly (:db-info reopened))]
                                 (gateway/fork-session! @sid (:session-turn-id result)))
                        _ (reset! fork (get forked "id"))
                        child (open! {:session @fork})]

                    (expect (= "babashka" (:runtime-id child)))
                    (expect (= "VIS\n"
                               (:stdout (guest/run-block! child "(println (say who))" nil))))
                    (let [partial (guest/run-block! child "(def unknown (Object.))" nil)]
                      (expect (= :partial (get-in partial [:snapshot :status])))
                      (expect (str/includes? (:stdout partial) "missing unknown")))
                    (let [prior (second (checkpoint/read-live @fork identity))
                          timed (guest/run-block! child
                                                  "(def who \"Wrong\") (Thread/sleep 60000)"
                                                  {:timeout-ms 250})]

                      (expect (:timeout? timed))
                      (expect (= :refused (get-in timed [:snapshot :status])))
                      (expect (= prior (second (checkpoint/read-live @fork identity))))
                      (expect (runtime/enterable? child)))))))
            (finally (doseq [env (reverse @contexts)]
                       (environment/dispose-environment! env))
                     (when @sid (checkpoint/delete-tree! (checkpoint/snapshot-dir @sid)))
                     (when @fork (checkpoint/delete-tree! (checkpoint/snapshot-dir @fork)))
                     (checkpoint/delete-tree! dir))))))))

(defn- catalog!
  [dir bytes]
  (.mkdirs ^java.io.File dir)
  (Files/write (.toPath (io/file dir "babashka.tar.gz")) ^bytes bytes
               ^"[Ljava.nio.file.OpenOption;" (make-array java.nio.file.OpenOption 0))
  (let [digest (util/sha256-hex bytes)]
    (spit (io/file dir "catalog") (str "babashka " digest "\n"))
    digest))

(defn- with-runtime-store
  [f]
  (let [dir (temp-dir)
        contexts (atom [])
        store (io/file dir "runtime-artifacts")
        open! (fn [opts]
                (let [env (environment/create-environment
                            (router) (assoc opts :db (.getPath (io/file dir "sessions.db"))))]
                  (swap! contexts conj env)
                  env))
        claims (atom [])
        activate! (fn [catalog & [boot!]]
                    (let [view (if boot! (boot!)
                                   (activation/activate! catalog {"babashka" babashka/adapter} store))]
                      (swap! claims conj activation/*boot-view*)
                      view))]
    (try (f dir open! activate!)
         (finally
           (doseq [env (reverse @contexts)] (environment/dispose-environment! env))
           (doseq [sid (distinct (map :session-id @contexts))]
             (checkpoint/delete-tree! (checkpoint/snapshot-dir sid)))
           (doseq [view @claims
                   ref (concat (vals (:active @view)) (vals (:variants @view)))]
             (artifact/release! store ref))
           (checkpoint/delete-tree! dir)))))



(defn- install-session-package!
  [root id archive]
  (let [staged (runtime-fixture/unpack! archive (io/file root "staged"))
        version (get (packages/read-descriptor! staged) "version")
        target (io/file root "runtimes" id version)]
    (io/make-parents target)
    (when-not (.renameTo ^java.io.File staged target)
      (throw (ex-info "Cannot move the staged package into the runtime store." {})))))

(defn- boot-package!
  [dir activate! id archive]
  (install-session-package! dir id archive)
  (with-redefs [paths/vis-home (constantly (str dir))]
    (activate! nil #'activation/load-boot-catalog!)))

(defn- with-package-store
  [id archive f]
  (with-runtime-store
    (fn [dir open! activate!]
      (binding [activation/*boot-view* (atom nil)
                packages/*registry* (atom {})
                runtime/*adapters* (atom {})]
        (boot-package! dir activate! id archive)
        (f dir #(open! {:runtime-id id}))))))

(defn- hang-reports
  "hang.json files that the host saved for this Babashka worker process."
  [^Process process]
  (let [prefix (str "babashka-" (.pid process) "-")]
    (->> (.listFiles (io/file (paths/log-date-dir)))
         (filter #(str/starts-with? (.getName ^java.io.File %) prefix))
         (map #(io/file % "hang.json"))
         (filter #(.isFile ^java.io.File %)))))

(defdescribe package-session-lifecycle
  (around-each [f] (with-worker-deadline f))
  (let [id compiled-id]
    (when-let [archive (runtime-fixture/archive id)]
      (it "ends the turn without asking the provider when the runtime is closed"
          (with-package-store id archive
            (fn [_ open!]
              (let [env (open!)
                    requests (atom [])
                    cancel (atom false)]
                (runtime/context env)
                (runtime/close! (runtime/adapter env) env)
                (expect (not (runtime/enterable? env)))
                (let [result (with-redefs [svar/ask-code! (fn [_ opts]
                                                           (swap! requests conj opts)
                                                           {:stop-reason :end :content "Done"})]
                               (turn/run-turn! env "Run the supplied blocks."
                                 {:cancel-atom cancel
                                  ;; Stop a broken loop after the first retryable error.
                                  :hooks {:on-chunk (fn [{:keys [phase]}]
                                                      (when (= :iteration-error phase)
                                                        (reset! cancel true)))}}))]
                  (expect (= 1 (:iteration-count result)))
                  (expect (= "runtime_not_enterable" (get-in result [:answer 0 "code"])))
                  (expect (= :error (:status result)))
                  (expect (empty? @requests)))))))
      (it "uses the new jail grant before the next block"
          (with-package-store id archive
            (fn [dir open!]
              (let [allowed (io/file dir "grant.txt")
                    path (.getCanonicalPath allowed)
                    read-form (denied-read-source allowed)
                    policy jail/runtime-worker-policy]
                (spit allowed "allowed")
                (with-redefs [jail/runtime-worker-policy
                              (fn [base manifest authority]
                                (policy (-> base
                                            (assoc :disabled? false :net-enabled? false)
                                            (update :allow-read conj path))
                                        manifest authority))]
                  (let [env (open!)
                        sid (:session-id env)]
                    (expect (= "allowed\n" (:stdout (guest/run-block! env read-form nil))))
                    (let [first (runtime/context env)]
                      (jail/grant-jail! sid {:deny-read [path]})
                      (expect (= ":denied\n" (:stdout (guest/run-block! env read-form nil))))
                      (expect (not (identical? first (runtime/context env))))
                      (expect (.waitFor ^Process (:process first) 5 java.util.concurrent.TimeUnit/SECONDS))))))))))))

(defdescribe
  babashka-lifecycle
  (around-each [f] (with-worker-deadline f))
  (when-let [^java.io.File archive (runtime-fixture/pinned-archive "babashka")]
    (it "restores the checkpoint after a timeout and an error in the same turn"
      (with-runtime-store
        (fn [dir open! activate!]
          (binding [activation/*boot-view* (atom nil)
                    runtime/*adapters* (atom {"python" direct/adapter})]
            (catalog! dir (Files/readAllBytes (.toPath archive)))
            (activate! dir)
            (let [env (open! {:runtime-id "babashka"})
                  sid (:session-id env)
                  turn-id (random-uuid)]
              (ctx-loop/set-turn-state! env :session-turn-id turn-id)
              (expect (= :committed (get-in (guest/run-block! env "(def answer 42)" nil)
                                           [:snapshot :status])))
              (let [revision (second (checkpoint/read-live sid identity))]
                (doseq [[source timeout?] [["(def answer 7) (println :before-timeout) (Thread/sleep 60000)" true]
                                           ["(def answer 8) (println :before-error) (throw (ex-info \"bad\" {}))" false]]]
                  (let [first (runtime/context env)
                        r (guest/run-block! env source {:timeout-ms 1000})]
                    (expect (= timeout? (boolean (:timeout? r))))
                    (expect (str/includes? (get-in r [:error :message] "")
                                          "Vis discarded the changes of this block and restarted Babashka."))
                    (expect (str/includes? (:stdout r) (if timeout? ":before-timeout" ":before-error")))
                    (expect (= :refused (get-in r [:snapshot :status])))
                    (expect (= revision (second (checkpoint/read-live sid identity))))
                    (expect (= "42\n" (:stdout (guest/run-block! env "(println answer)" nil))))
                    (expect (not (identical? first (runtime/context env))))
                    ;; Only a worker that did not answer leaves hang evidence.
                    (let [reports (hang-reports (:process first))]
                      (if timeout?
                        (let [report (json/read-json (slurp (clojure.core/first reports)))]
                          (expect (= 1 (count reports)))
                          (expect (= {"runtime" "babashka" "schema_version" 1}
                                     (select-keys report ["runtime" "schema_version"])))
                          (expect (seq (get report "jvm_threads"))))
                        (expect (empty? reports))))))))))))
    (it "gives the model a restored worker after a failed block in the same turn"
      (with-runtime-store
        (fn [dir open! activate!]
          (binding [activation/*boot-view* (atom nil)
                    runtime/*adapters* (atom {"python" direct/adapter})]
            (catalog! dir (Files/readAllBytes (.toPath archive)))
            (activate! dir)
            (let [env (open! {:runtime-id "babashka"})
                  requests (atom [])
                  result (run-turn! env
                           ["(def answer 42)"
                            "(def answer 9) (throw (ex-info \"Block failed\" {}))"
                            "(println (str \"Answer: \" answer))"]
                           requests)
                  transcript (pr-str (:messages (last @requests)))]
              (expect (= "Done" (get-in result [:answer :answer])))
              (expect (str/includes? transcript "Vis discarded the changes of this block and restarted Babashka."))
              (expect (str/includes? transcript "Answer: 42")))))))
    (it "discards guest changes when Stop cancels a block"
      (with-runtime-store
        (fn [dir open! activate!]
          (binding [activation/*boot-view* (atom nil)
                    runtime/*adapters* (atom {"python" direct/adapter})]
            (catalog! dir (Files/readAllBytes (.toPath archive)))
            (activate! dir)
            (let [env (open! {:runtime-id "babashka"})
                  sid (:session-id env)
                  token (cancellation/cancellation-token)
                  started (promise)]
              (swap! (:state-atom env) assoc-in [:custom-bindings 'mark_started]
                     #(do (deliver started true) nil))
              (guest/run-block! env "(def answer 42)" nil)
              (let [prior (second (checkpoint/read-live sid identity))
                    worker (runtime/context env)
                    pending (future (guest/run-block! (assoc env :cancel-token token)
                                      "(def answer 9) (vis/mark_started) (Thread/sleep 60000)" nil))]
                (try (expect (= true (deref started 5000 :not-started)))
                     (finally (cancellation/cancel! token)))
                (let [result (deref pending 5000 {})]
                  (expect (= :vis/interrupted (get-in result [:error :type])))
                  (expect (= :refused (get-in result [:snapshot :status]))))
                (expect (= prior (second (checkpoint/read-live sid identity))))
                (expect (= "42\n" (:stdout (guest/run-block! env "(println answer)" nil))))
                (expect (not (identical? worker (runtime/context env))))
                (expect (empty? (hang-reports (:process worker))))))))))
    (it "opens an older JSON pin after a new boot selects another package"
      (with-runtime-store
        (fn [dir open! activate!]
          (let [first-dir (io/file dir "first")
                next-dir (io/file dir "next")
                bytes (Files/readAllBytes (.toPath archive))
                first-digest (catalog! first-dir bytes)
                _ (aset-byte bytes 4 (unchecked-byte (bit-xor (aget bytes 4) 1)))
                next-digest (catalog! next-dir bytes)
                sid (binding [activation/*boot-view* (atom nil)
                              runtime/*adapters* (atom {"python" direct/adapter})]
                      (activate! first-dir)
                      (let [env (open! {:runtime-id "babashka"})]
                        (expect (= first-digest (get-in env [:runtime/artifact :digest])))
                        (guest/run-block! env "(def answer 42)" nil)
                        (environment/dispose-environment! env)
                        (:session-id env)))]
            (binding [activation/*boot-view* (atom nil)
                      runtime/*adapters* (atom {"python" direct/adapter})]
              (activate! next-dir)
              (let [reopened (open! {:session sid})
                    current (open! {:runtime-id "babashka"})]
                (expect (= first-digest (get-in reopened [:runtime/artifact :digest])))
                (expect (= next-digest (get-in current [:runtime/artifact :digest])))
                (expect (not (identical? (runtime/adapter reopened) (runtime/adapter current))))
                (expect (= "42\n" (:stdout (guest/run-block! reopened "(println answer)" nil))))))
            (binding [activation/*boot-view* (atom nil)
                      runtime/*adapters* (atom {"python" direct/adapter})]
              (activate! nil)
              (let [reopened (open! {:session sid})]
                (expect (= first-digest (get-in reopened [:runtime/artifact :digest])))
                (expect (= "42\n" (:stdout (guest/run-block! reopened "(println answer)" nil))))))))))
))


(defn- cancel-block!
  [env]
  (let [token (cancellation/cancellation-token)
        started (promise)
        pending (future (guest/run-block! (assoc env :cancel-token token)
                          "(def answer 9) (println :started) (Thread/sleep 60000)"
                          {:output-fn (fn [_] (deliver started true))}))]
    (try (expect (true? (deref started 10000 false)))
         (finally (cancellation/cancel! token)))
    (let [result (deref pending 10000 {})]
      (expect (= :vis/interrupted (get-in result [:error :type])) (pr-str result)))))

(defdescribe bundled-session-cutover
  (around-each [f] (with-worker-deadline f))
  (let [id compiled-id
        old (runtime-fixture/pinned-archive id)
        current (runtime-fixture/archive id)]
    (when (and old current)
      (it "selects the installed session package and still opens the exact saved artifact"
          (with-runtime-store
            (fn [dir open! activate!]
              (with-bindings {#'packages/*registry* (atom {})}
                (let [old-pin (catalog! dir (Files/readAllBytes (.toPath old)))
                      old-sid (binding [activation/*boot-view* (atom nil)
                                        runtime/*adapters* (atom {})]
                                (activate! dir)
                                (let [env (open! {:runtime-id id})]
                                  (expect (= old-pin (get-in env [:runtime/artifact :digest])))
                                  (expect (= :committed
                                             (get-in (guest/run-block! env "(def answer 17)" nil)
                                                     [:snapshot :status])))
                                  (environment/dispose-environment! env)
                                  (:session-id env)))]
                  (binding [activation/*boot-view* (atom nil)
                            runtime/*adapters* (atom {})]
                    (boot-package! dir activate! id current)
                    (let [env (open! {:runtime-id id})
                          sid (:session-id env)
                          descriptor (packages/descriptor id)
                          pin (activation/stored-package-pin {:package descriptor
                                                              :digest (:digest descriptor)})
                          turn (run-turn! env ["(def answer 42)"] (atom []))
                          worker (runtime/context env)]
                      (expect (= pin (:runtime-artifact-digest (db/db-get-session (:db-info env) sid))))
                      (expect (not (satisfies? runtime/ArtifactVariants (runtime/adapter env))))
                      (expect (= "Done" (get-in turn [:answer :answer])))
                      (expect (some? (second (checkpoint/read-live sid identity))))
                      (environment/dispose-environment! env)
                      (let [fresh (open! {:session sid})
                            before (second (checkpoint/read-live sid identity))]
                        (expect (= "42\n" (:stdout (guest/run-block! fresh "(println answer)" nil))))
                        (expect (not (identical? worker (runtime/context fresh))))
                        (let [prior (second (checkpoint/read-live sid identity))]
                          (expect (some? before))
                          (cancel-block! fresh)
                          (expect (= prior (second (checkpoint/read-live sid identity)))))
                        (expect (= "42\n" (:stdout (guest/run-block! fresh "(println answer)" nil))))
                        (let [forked (with-redefs [loop/db-info (constantly (:db-info fresh))]
                                       (gateway/fork-session! sid (:session-turn-id turn)))
                              child (open! {:session (get forked "id")})]
                          (expect (= "42\n" (:stdout (guest/run-block! child "(println answer)" nil))))))
                    (let [old-env (open! {:session old-sid})]
                      (expect (satisfies? runtime/ArtifactVariants (runtime/adapter old-env)))
                      (expect (= old-pin (get-in old-env [:runtime/artifact :digest])))
                      (expect (= "17\n" (:stdout (guest/run-block! old-env "(println answer)" nil)))))))))))))))


(defn- with-jailed-session
  [id archive pinned? f]
  (let [run! (fn [dir open!]
               (let [policy jail/runtime-worker-policy]
                 (with-redefs [view-sink/views-dir (constantly (io/file dir "views"))
                               jail/runtime-worker-policy
                               (fn [base manifest authority]
                                 (policy (-> base
                                             (assoc :disabled? false :net-enabled? false)
                                             (update :allow-read conj (.getCanonicalPath ^java.io.File dir)))
                                         manifest authority))]
                   (binding [mpl-capture/*display-home* (.getPath (io/file dir "display"))
                             workspace/*workspace-root* (.getCanonicalPath ^java.io.File dir)]
                     (f dir (open!))))))]
    (if pinned?
      (with-runtime-store
        (fn [dir open! activate!]
          (binding [activation/*boot-view* (atom nil)
                    runtime/*adapters* (atom {})]
            (catalog! dir (Files/readAllBytes (.toPath ^java.io.File archive)))
            (activate! dir)
            (run! dir #(open! {:runtime-id id})))))
      (with-package-store id archive run!))))

(defdescribe package-session-artifacts
  (around-each [f] (with-worker-deadline f))
  (let [id compiled-id
        old (runtime-fixture/pinned-archive id)
        archive (runtime-fixture/archive id)]
    (when (and old archive)
    (it "refuses unknown and mistyped attachment options before opening a file"
      (with-jailed-session id archive false
        (fn [dir env]
          (spit (io/file dir "rows.txt") "Rows\n")
          (let [result (guest/run-block! env
                         "(doseq [opts [{:nonsense 1} {:filename 9} {:audience 9}]]
                            (try (vis/attach \"rows.txt\" opts)
                                 (catch Exception e (println (ex-message e)))))"
                         nil)
                stdout (:stdout result)]
            (expect (nil? (:error result)) (pr-str result))
            (expect (str/includes? stdout
                      "attach: no keyword 'nonsense'. Keywords: source, filename, kind, media_type, label, audience."))
            (expect (str/includes? stdout "attach: filename must be a string."))
            (expect (str/includes? stdout "attach: audience must be 'both', 'user' or 'model', got 9"))
            (expect (empty? (:attachments result)))))))
    (it "stores, renders, reads and shows an image through the session attachment store"
      (with-jailed-session id old true
        (fn [dir env]
          (let [file (io/file dir "tiny.png")
                requests (atom [])
                _ (with-open [out (io/output-stream file)] (.write out ^bytes fixtures/tiny-png-bytes))
                result (run-turn! env
                         [(str "(def image (vis/attach " (pr-str (.getPath file)) "))"
                               "(assert (= \"image/png\" (get image \"media_type\")))"
                               "(assert (= (get image \"id\") (get (vis/attachment image) \"id\")))"
                               "(assert (= 1 (count (vis/attachments \"tiny.png\"))))"
                               "(assert (java.util.Arrays/equals (vis/read-attachment image) "
                               "  (.decode (java.util.Base64/getDecoder) " (pr-str fixtures/tiny-png-b64) ")))"
                               "(println :pending-ok)")]
                         requests)
                rows (db/db-list-session-attachments-meta (:db-info env) (:session-id env))
                id (:id (first rows))
                read-back (guest/run-block! env
                            "(assert (false? (get (vis/attachment image) \"is_pending\")))
                             (println (get (vis/show-attachment image) \"id\"))"
                            nil)
                stdout (->> (db/db-list-session-turn-iterations (:db-info env) (:session-turn-id result))
                            (mapcat :forms)
                            (map :stdout)
                            (str/join "\n"))]
            (expect (= "Done" (get-in result [:answer :answer])))
            (expect (str/includes? stdout ":pending-ok") stdout)
            (expect (str/includes? (:body (form/stdout-display {:stdout stdout})) "````vis-image") stdout)
            (let [[_ path] (re-find #"````vis-image[^\n]*\n[^\n]*\n([^\n]+)" stdout)]
              (expect (some? path) stdout)
              (expect (java.util.Arrays/equals ^bytes fixtures/tiny-png-bytes
                                               (Files/readAllBytes (.toPath (io/file path))))))
            (expect (= ["tiny.png"] (mapv :filename rows)))
            (expect (= fixtures/tiny-png-b64 (:base64 (db/db-read-attachment (:db-info env) id))))
            (expect (nil? (:error read-back)) (pr-str read-back))
            (expect (= (str id "\n") (:stdout read-back)))
            (expect (= [id] (mapv :id (:reinspect-attachments read-back))))))))
    (it "keeps an oversized file on disk and stores its reference without bytes"
      (with-jailed-session id archive false
        (fn [dir env]
          (let [file (io/file dir "large.txt")
                requests (atom [])
                _ (spit file (apply str (repeat 400 "test")))
                result (binding [mpl-capture/*attachment-limit-bytes* 1024]
                         (run-turn! env
                           ["(let [artifact (vis/attach \"large.txt\")]
                               (assert (= \"reference\" (get artifact \"storage\")))
                               (assert (= \"user\" (get artifact \"audience\")))
                               (assert (= (get artifact \"path\") (get (vis/attachment artifact) \"path\")))
                               (assert (try (vis/read-attachment artifact) false
                                            (catch Exception _ true)))
                               (assert (try (vis/attach \"large.txt\" {:audience \"model\"}) false
                                            (catch Exception _ true)))
                               (assert (try (vis/attach (byte-array 1025) {:filename \"bytes\"}) false
                                            (catch Exception _ true)))
                               (println :reference-ok))"]
                           requests))
                [row :as rows] (db/db-list-session-attachments-meta (:db-info env) (:session-id env))
                stdout (->> (db/db-list-session-turn-iterations (:db-info env) (:session-turn-id result))
                            (mapcat :forms) (map :stdout) (str/join "\n"))]
            (expect (str/includes? stdout ":reference-ok") stdout)
            (expect (= 1 (count rows)))
            (expect (= "large.txt" (:filename row)))
            (expect (= 1600 (:size row)))
            (expect (nil? (:base64 (db/db-read-attachment (:db-info env) (:id row)))))))))
    (it "normalizes table previews, caps rows, and stays silent for model-only attachments"
      (with-jailed-session id old true
        (fn [dir env]
          (spit (io/file dir "preview.tsv")
                (str "Name\tCount\n\"a,b\"\t1\n" (apply str (repeat 500 "x\t2\n")) "last\t3\n"))
          (spit (io/file dir "preview.csv") "Name,Count\na,1\n")
          (let [result (guest/run-block! env
                         "(vis/attach \"preview.tsv\" {:label \"Preview label\"})
                          (vis/attach \"preview.csv\")
                          (vis/attach \"preview.csv\" {:audience \"model\" :filename \"hidden.csv\"})"
                         nil)
                stdout (:stdout result)]
            (expect (nil? (:error result)) (pr-str result))
            (expect (= 2 (count (re-seq #"````vis-table" stdout))) stdout)
            (expect (str/includes? stdout "502 rows × 2 cols") stdout)
            (expect (str/includes? stdout "\ntext/tab-separated-values\n") stdout)
            (expect (str/includes? stdout "\ntext/csv\n") stdout)
            (expect (str/includes? stdout "first 500 rows Preview label") stdout)
            (expect (str/includes? stdout "Name,Count\n\"a,b\",1") stdout)
            (expect (not (str/includes? stdout "last,3")))
            (expect (not (str/includes? stdout "hidden.csv")))))))
    (it "opens contract-checked nodes from the named builders"
      (with-jailed-session id old true
        (fn [dir env]
          (with-open [out (io/output-stream (io/file dir "sample.png"))]
            (.write out ^bytes fixtures/tiny-png-bytes))
          (let [result (guest/run-block! env
                         "(let [pic (vis.ui/picture \"sample.png\")
                                _ (assert (pos? (:width pic)))
                                app (vis/attach
                                      (vis.ui/app \"Builders\" {:shortcuts [(vis.ui.app/shortcut \"q\" \"quit\")]}
                                        (vis.ui/grid \"grid\" [(vis.ui/image \"image\" \"sample.png\" \"Sample\")])
                                        (vis.ui/media \"media\" \"https://example.test/a.mp3\" \"Audio\" {:kind :audio})
                                        (vis.ui/canvas \"canvas\" [(vis.ui.canvas/shape \"shape\" \"Start\")
                                                                    (vis.ui.canvas/note \"note\" \"Note\" {:after (vis.ui.canvas/edge \"shape\")})])
                                        (vis.ui/board \"board\" [(vis.ui.board/column \"todo\" \"To do\")]
                                          {:issues [(vis.ui.board/issue \"issue\" \"First\" \"todo\")]})
                                        (vis.ui/toggle \"choice\" [(vis.ui.toggle/option \"a\" \"A\") (vis.ui.toggle/option \"b\" \"B\")])
                                        (vis.ui/scene \"scene\" 50 50)))
                                state (vis.ui/state app)]
                            (assert (= [\"grid\" \"media\" \"canvas\" \"board\" \"toggle\" \"scene\"]
                                       (mapv #(get % \"type\") (get-in state [\"view\" \"nodes\"]))))
                            (assert (= 200 (vis.ui.limit/bound :diff :threads)))
                            (assert (= [\"vis.ui.board/issue\"] (mapv :name (vis/apropos \"^vis.ui.board/issue$\"))))
                            (vis.ui/close app)
                            (println :builders-ok))"
                         nil)]
            (expect (nil? (:error result)) (pr-str result))
            (expect (= ":builders-ok\n" (:stdout result)))))))
    (it "waits for a real app input beyond the evaluation wall and reads it once"
      (with-jailed-session id archive false
        (fn [_ env]
          (let [watch! view/app-watch!
                ready (promise)]
            (with-redefs [view/app-watch! (fn [envelope]
                                           (let [watch (watch! envelope)]
                                             (deliver ready (get (json/read-json envelope) "view_id"))
                                             watch))]
              (let [work (future (guest/run-block! env
                                   "(let [app (vis/attach (vis.ui/app \"Babashka input\" {:session-id \"another-session\"}
                                                            (vis.ui/plaintext \"name\" {:label \"Name\"})
                                                            (vis.ui/table \"values\" [(vis.ui.table/column \"n\" \"Name\")]
                                                              {:rows [(vis.ui.table/row \"r\" [\"ready\"])]})))
                                           watch (vis.ui/changed app)
                                           result (vis/result watch 9000)
                                           events (vis.ui/events app)]
                                      (assert (= \"event\" (get result \"readiness\")))
                                      (assert (= [[\"change\" \"name\" \"Vis\"]]
                                                 (mapv (juxt #(get % \"type\") #(get % \"node_id\") #(get % \"value\"))
                                                       (get events \"events\"))))
                                      (assert (empty? (get (vis.ui/events app {:after (get events \"cursor\")}) \"events\")))
                                      (vis.ui/close app)
                                      (println :input-ok))"
                                   {:timeout-ms settings/MIN_EVAL_TIMEOUT_MS}))]
                (try
                  (let [id (deref ready 6000 nil)]
                    (expect (some? id) (pr-str (deref work 0 :running)))
                    (let [app (:view (view/open-view id))
                          node (last (:nodes app))]
                      (expect (= (str (:session-id env)) (:session-id app)))
                      (expect (document/valid-json? "view" "component" (wire/->wire node)))
                      (expect (= ["ready"] (get-in node [:rows 0 :cells]))))
                    (Thread/sleep (+ settings/MIN_EVAL_TIMEOUT_MS 250))
                    (expect (not (realized? work)))
                    (expect (:is-accepted (view/action! id {:action :change :node-id "name" :value "Vis"})))
                    (let [out (deref work 6000 {:error :timeout})]
                      (expect (nil? (:error out)) (pr-str out))
                      (expect (= ":input-ok\n" (:stdout out)))
                      (expect (nil? (view/open-view id)))))
                  (finally
                    (when-let [id (deref ready 0 nil)] (view/close-live! id))
                    (future-cancel work)))))))))))
)
