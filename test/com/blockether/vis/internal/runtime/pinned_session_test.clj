(ns com.blockether.vis.internal.runtime.pinned-session-test
  (:require [com.blockether.vis.runtime-fixture :as runtime-fixture]
            [charred.api :as json]
            [clojure.java.io :as io]
            [clojure.java.shell :as sh]
            [clojure.string :as str]
            [com.blockether.svar.core :as svar]
            [com.blockether.vis.contract.document :as document]
            [com.blockether.vis.contract.wire :as wire]
            [com.blockether.vis.internal.attachment.fixtures :as fixtures]
            [com.blockether.vis.internal.channel.events :as events]
            [com.blockether.vis.internal.channel.form :as form]
            [com.blockether.vis.internal.config.runtime-settings :as settings]
            [com.blockether.vis.internal.context.loop :as ctx-loop]
            [com.blockether.vis.internal.context.prompt :as prompt]
            [com.blockether.vis.internal.gateway.state :as gateway]
            [com.blockether.vis.internal.foundation.mpl-capture :as mpl-capture]
            [com.blockether.vis.internal.extension.core :as extension]
            [com.blockether.vis.internal.loop :as loop]
            [com.blockether.vis.internal.loop.environment :as environment]
            [com.blockether.vis.internal.loop.turn :as turn]
            [com.blockether.vis.internal.paths :as paths]
            [com.blockether.vis.internal.persistance.core :as db]
            [com.blockether.vis.internal.runtime.activation :as activation]
            [com.blockether.vis.internal.runtime.execution :as guest]
            [com.blockether.vis.internal.runtime.packages :as packages]
            [com.blockether.vis.test-direct-runtime :as direct]
            [com.blockether.vis.internal.sandbox.jail :as jail]
            [com.blockether.vis.internal.session.cancellation :as cancellation]
            [com.blockether.vis.internal.session.checkpoint :as checkpoint]
            [com.blockether.vis.internal.session.runtime :as runtime]
            [com.blockether.vis.internal.view.core :as view]
            [com.blockether.vis.internal.view.sink :as view-sink]
            [com.blockether.vis.internal.workspace.core :as workspace]
            [lazytest.core :refer [around-each defdescribe expect it]])
  (:import [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]
           [java.util.concurrent ExecutionException]))

(def ^:private package-id (runtime-fixture/pinned-id))

(defdescribe pinned-package-requirement
             (when (runtime-fixture/required?)
               (it "has the staged session package for this host"
                   (let [id package-id]
                     (expect (runtime-fixture/archive id)
                             "Run bin/stage-runtime-packages --fixtures target/runtime-fixtures.")))))

(defn- router
  []
  (svar/make-router [{:id :lmstudio
                      :api-key "test"
                      :base-url "http://127.0.0.1:1234/v1"
                      :models [{:name "model"}]}]))

(defn- temp-dir
  []
  (.toFile (Files/createTempDirectory "vis-package-test-" (make-array FileAttribute 0))))

(defn- denied-read-source
  [file]
  ;; Linux masks a denied file with an empty read. Seatbelt refuses the read.
  (runtime-fixture/source-text "session/denied-read.txt" {"form-1" (pr-str (.getPath ^java.io.File file))}))

(defn- check-denied-show!
  [env ^java.io.File file]
  (let [path (.getCanonicalPath file)]
    (try
      (extension/register-op-hook! {:op :fs/access :owner ::deny-show
                                    :fn (fn [_ _ target]
                                          (when (= path (:path target)) "The gateway denied this read."))})
      (let [source (runtime-fixture/source-text "session/denied-host-show.txt" {"form-1" (pr-str path)})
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
  (let [work (cancellation/worker-future "vis-pinned-session-e2e" (bound-fn [] (f)) {:platform? true})]
    (try
      (when (= ::timeout (deref work 90000 ::timeout))
        (throw (ex-info "The package test did not finish in 90 seconds." {})))
      (catch ExecutionException ex (throw (.getCause ex)))
      (finally (future-cancel work)))))

(defdescribe
  pinned-session
  (around-each [f] (with-worker-deadline f))
  ;; Optional runtime: the CI job stages the checksum-verified package first.
  (when-let [archive (runtime-fixture/pinned-archive)]
    (it
      "runs a jailed session, restores a new worker, and reads a fork without Python"
      (let [dir (temp-dir)
            fork (atom nil)
            denied (io/file dir "closed.txt")
            allowed (io/file dir "open.txt")
            db (.getPath (io/file dir "sessions.db"))
            contexts (atom [])
            sid (atom nil)
            descriptor (runtime-fixture/pinned-descriptor)
            package (io/file dir "runtimes" (runtime-fixture/pinned-id) (get descriptor "version"))]

        (binding [activation/*boot-view* (atom nil)
                  packages/*registry* (atom {})
                  runtime/*adapters* (atom {"python" direct/adapter})]
          (try
            (spit denied "blocked test text")
            (spit allowed "open test text")
            (.mkdirs package)
            (let [unpack (sh/sh "tar" "-xzf" (str archive) "-C" (str package))]
              (expect (zero? (:exit unpack)) (:err unpack)))
            (with-redefs [paths/vis-home (constantly (str dir))]
              (#'activation/load-boot-catalog!))
            (expect (document/valid-json? "gateway"
                                         "runtime_list"
                                         (wire/->wire {:runtimes (runtime/descriptors)})))
              (let
                [open! (fn [opts]
                         (let [env (environment/create-environment (router) (assoc opts :db db))]
                           (swap! contexts conj env)
                           env))
                 env (open! {:runtime-id (runtime-fixture/pinned-id)})
                 _ (reset! sid (:session-id env))
                 _ (jail/grant-jail! @sid {:deny-read [(.getCanonicalPath denied)]})
                 requests (atom [])
                 result
                 (run-turn!
                   env
                   [(runtime-fixture/source-text "session/define-helper.txt")
                    (runtime-fixture/source-text "session/read-and-wait.txt" {"form-1" (pr-str (.getPath allowed)) "form-2" (denied-read-source denied)})]
                   requests)
                 request (first @requests)
                 text (prompt/stable-prompt-text (:messages request))
                 format (runtime/snapshot (runtime/adapter env))
                 [_ rev] (checkpoint/read-live @sid identity)
                 manifest (checkpoint/read-manifest @sid rev format)
                 first-context (runtime/context env)
                 transcript (:stdout (guest/run-block!
                                       env
                                       (runtime-fixture/source-text "session/turn-check.txt" {"form-1" (pr-str (.getPath allowed)) "form-2" (denied-read-source denied)})
                                       nil))]

                (expect (= {:answer "Done"} (:answer result)))
                (expect (= [(get-in descriptor ["session" "tool" "name"])] (mapv :name (:tools request))))
                (expect (str/includes? text (get-in descriptor ["session" "prompts" "core"])))
                (expect (not (str/includes? text "`py3`, your only tool")))
                (expect (nil? (re-find #"\b(?:await|asyncio|Path)\b|print\(|```python" text)))
                (expect (str/includes? transcript "VIS"))
                (expect (str/includes? transcript "open test text"))
                (expect (str/includes? transcript ":denied"))
                (check-denied-show! env allowed)
                (expect (not (str/includes? transcript "blocked test text")))
                (expect (str/includes? transcript "bash-ok"))
                (expect (str/includes? transcript "handle-ok"))
                (expect (str/includes? transcript ":council-ready"))
                (expect (= {"say" "helper" "who" "value"} (get manifest "inventory")))
                (expect (seq (:source (checkpoint/read-revision-state @sid rev format))))
                (runtime/close! (runtime/adapter env) env)
                (expect (not (runtime/enterable? env)))
                (let [reopened (open! {:session @sid})]
                  (expect (= (runtime-fixture/pinned-id) (:runtime-id reopened)))
                  (expect (= "VIS\n"
                             (:stdout (guest/run-block! reopened (runtime-fixture/source-text "session/show-definition.txt") nil))))
                  (expect (not (identical? first-context (runtime/context reopened))))
                  (let [forked (with-redefs [loop/db-info (constantly (:db-info reopened))]
                                 (gateway/fork-session! @sid (:session-turn-id result)))
                        _ (reset! fork (get forked "id"))
                        child (open! {:session @fork})]

                    (expect (= (runtime-fixture/pinned-id) (:runtime-id child)))
                    (expect (= "VIS\n"
                               (:stdout (guest/run-block! child (runtime-fixture/source-text "session/show-definition.txt") nil))))
                    (let [partial (guest/run-block! child (runtime-fixture/source-text "session/unsupported-value.txt") nil)]
                      (expect (= :partial (get-in partial [:snapshot :status])))
                      (expect (str/includes? (:stdout partial) "missing unknown")))
                    (let [prior (second (checkpoint/read-live @fork identity))
                          timed (guest/run-block! child
                                                  (runtime-fixture/source-text "session/cancelled-checkpoint.txt")
                                                  {:timeout-ms 250})]

                      (expect (:timeout? timed))
                      (expect (= :refused (get-in timed [:snapshot :status])))
                      (expect (= prior (second (checkpoint/read-live @fork identity))))
                      (expect (runtime/enterable? child))))))
            (finally (doseq [env (reverse @contexts)]
                       (environment/dispose-environment! env))
                     (when @sid (checkpoint/delete-tree! (checkpoint/snapshot-dir @sid)))
                     (when @fork (checkpoint/delete-tree! (checkpoint/snapshot-dir @fork)))
                     (checkpoint/delete-tree! dir))))))))

(defn- with-runtime-store
  [f]
  (let [dir (temp-dir)
        contexts (atom [])
        open! (fn [opts]
                (let [env (environment/create-environment
                            (router) (assoc opts :db (.getPath (io/file dir "sessions.db"))))]
                  (swap! contexts conj env)
                  env))]
    (try (f dir open!)
         (finally
           (doseq [env (reverse @contexts)] (environment/dispose-environment! env))
           (doseq [sid (distinct (map :session-id @contexts))]
             (checkpoint/delete-tree! (checkpoint/snapshot-dir sid)))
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
  [dir id archive]
  (install-session-package! dir id archive)
  (with-redefs [paths/vis-home (constantly (str dir))]
    (#'activation/load-boot-catalog!)))

(defn- with-package-store
  [id archive f]
  (with-runtime-store
    (fn [dir open!]
      (binding [activation/*boot-view* (atom nil)
                packages/*registry* (atom {})
                runtime/*adapters* (atom {})]
        (boot-package! dir id archive)
        (f dir #(open! {:runtime-id id}))))))

(defdescribe package-session-lifecycle
  (around-each [f] (with-worker-deadline f))
  (let [id package-id]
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
  pinned-session-lifecycle
  (around-each [f] (with-worker-deadline f))
  (when-let [archive (runtime-fixture/pinned-archive)]
    (it "restores the checkpoint after a timeout and an error in the same turn"
      (with-package-store
          (runtime-fixture/pinned-id)
          archive
        (fn [_ open!]
            (let [env (open!)
                  sid (:session-id env)
                  turn-id (random-uuid)]
              (ctx-loop/set-turn-state! env :session-turn-id turn-id)
              (expect (= :committed (get-in (guest/run-block! env (runtime-fixture/source-text "session/save-answer.txt") nil)
                                           [:snapshot :status])))
              (let [revision (second (checkpoint/read-live sid identity))]
                (doseq [[input timeout?] [["checkpoint-timeout" true] ["checkpoint-error" false]]]
                  (let [first (runtime/context env)
                        r (guest/run-block! env (runtime-fixture/source-text (str "session/" input ".txt"))
                                             {:timeout-ms 1000})]
                    (expect (= timeout? (boolean (:timeout? r))))
                    (expect (str/includes? (get-in r [:error :message] "")
                              "Vis discarded the changes of this block and restarted "))
                    (expect (str/includes? (:stdout r) (if timeout? ":before-timeout" ":before-error")))
                    (expect (= :refused (get-in r [:snapshot :status])))
                    (expect (= revision (second (checkpoint/read-live sid identity))))
                    (expect (= "42\n" (:stdout (guest/run-block! env (runtime-fixture/source-text "session/read-answer.txt") nil))))
                    (expect (not (identical? first (runtime/context env)))))))))))
    (it "gives the model a restored worker after a failed block in the same turn"
      (with-package-store
          (runtime-fixture/pinned-id)
          archive
        (fn [_ open!]
            (let [env (open!)
                  requests (atom [])
                  result (run-turn! env
                           [(runtime-fixture/source-text "session/save-answer.txt")
                            (runtime-fixture/source-text "session/throw-after-write.txt")
                            (runtime-fixture/source-text "session/print-answer-label.txt")]
                           requests)
                  transcript (pr-str (:messages (last @requests)))]
              (expect (= "Done" (get-in result [:answer :answer])))
              (expect (str/includes? transcript
                                     "Vis discarded the changes of this block and restarted "))
              (expect (str/includes? transcript "Answer: 42"))))))
    (it "discards guest changes when Stop cancels a block"
      (with-package-store
          (runtime-fixture/pinned-id)
          archive
        (fn [_ open!]
            (let [env (open!)
                  sid (:session-id env)
                  token (cancellation/cancellation-token)
                  started (promise)]
              (guest/run-block! env (runtime-fixture/source-text "session/save-answer.txt") nil)
              (let [prior (second (checkpoint/read-live sid identity))
                    worker (runtime/context env)
                    pending (future (guest/run-block! (assoc env :cancel-token token)
                                      (runtime-fixture/source-text "session/interrupt-write.txt")
                                      {:output-fn (fn [_] (deliver started true))}))]
                (try (expect (= true (deref started 5000 :not-started)))
                     (finally (cancellation/cancel! token)))
                (let [result (deref pending 5000 {})]
                  (expect (= :vis/interrupted (get-in result [:error :type])))
                  (expect (= :refused (get-in result [:snapshot :status]))))
                (expect (= prior (second (checkpoint/read-live sid identity))))
                (expect (= "42\n" (:stdout (guest/run-block! env (runtime-fixture/source-text "session/read-answer.txt") nil))))
                (expect (not (identical? worker (runtime/context env)))))))))
  ))

(defn- cancel-block!
  [env]
  (let [token (cancellation/cancellation-token)
        started (promise)
        pending (future (guest/run-block! (assoc env :cancel-token token)
                          (runtime-fixture/source-text "session/interrupt-write.txt")
                          {:output-fn (fn [_] (deliver started true))}))]
    (try (expect (true? (deref started 10000 false)))
         (finally (cancellation/cancel! token)))
    (let [result (deref pending 10000 {})]
      (expect (= :vis/interrupted (get-in result [:error :type])) (pr-str result)))))

(defdescribe bundled-session-cutover
  (around-each [f] (with-worker-deadline f))
  (when-let [archive (runtime-fixture/archive package-id)]
    (it "pins the installed session package and restores and forks its checkpoint"
        (with-runtime-store
          (fn [dir open!]
            (binding [activation/*boot-view* (atom nil)
                      packages/*registry* (atom {})
                      runtime/*adapters* (atom {})]
              (boot-package! dir package-id archive)
              (let [env (open! {:runtime-id package-id})
                    sid (:session-id env)
                    descriptor (packages/descriptor package-id)
                    pin (activation/stored-package-pin {:package descriptor :digest (:digest descriptor)})
                    turn (run-turn! env [(runtime-fixture/source-text "session/save-answer.txt")] (atom []))
                    worker (runtime/context env)]
                (expect (= pin (:runtime-artifact-digest (db/db-get-session (:db-info env) sid))))
                (expect (= "Done" (get-in turn [:answer :answer])))
                (environment/dispose-environment! env)
                (let [fresh (open! {:session sid})
                      prior (second (checkpoint/read-live sid identity))]
                  (expect (some? prior))
                  (expect (= "42\n" (:stdout (guest/run-block! fresh (runtime-fixture/source-text "session/read-answer.txt") nil))))
                  (expect (not (identical? worker (runtime/context fresh))))
                  (cancel-block! fresh)
                  (expect (= prior (second (checkpoint/read-live sid identity))))
                  (expect (= "42\n" (:stdout (guest/run-block! fresh (runtime-fixture/source-text "session/read-answer.txt") nil))))
                  (let [forked (with-redefs [loop/db-info (constantly (:db-info fresh))]
                                 (gateway/fork-session! sid (:session-turn-id turn)))
                        child (open! {:session (get forked "id")})]
                    (expect (= "42\n" (:stdout (guest/run-block! child (runtime-fixture/source-text "session/read-answer.txt") nil)))))))))))))

(defn- with-jailed-package-session
  [id archive f]
  (with-package-store id archive
    (fn [dir open!]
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
            (f dir (open!))))))))

(defdescribe package-session-artifacts
  (around-each [f] (with-worker-deadline f))
  (let [id package-id]
    (when-let [archive (runtime-fixture/archive id)]
    (it "refuses unknown and mistyped attachment options before opening a file"
      (with-jailed-package-session id archive
        (fn [dir env]
          (spit (io/file dir "rows.txt") "Rows\n")
          (let [result (guest/run-block! env
                         (runtime-fixture/source-text "session/bad-attachment-options.txt")
                         nil)
                stdout (:stdout result)]
            (expect (nil? (:error result)) (pr-str result))
            (expect (str/includes? stdout
                      "attach: no keyword 'nonsense'. Keywords: source, filename, kind, media_type, label, audience."))
            (expect (str/includes? stdout "attach: filename must be a string."))
            (expect (str/includes? stdout "attach: audience must be 'both', 'user' or 'model', got 9"))
            (expect (empty? (:attachments result)))))))
    (it "stores, renders, reads and shows an image through the session attachment store"
      (with-jailed-package-session id archive
        (fn [dir env]
          (let [file (io/file dir "tiny.png")
                requests (atom [])
                _ (with-open [out (io/output-stream file)] (.write out ^bytes fixtures/tiny-png-bytes))
                result (run-turn! env
                         [(runtime-fixture/source-text "session/attach-image.txt" {"form-1" (pr-str (.getPath file)) "form-2" (pr-str fixtures/tiny-png-b64)})]
                         requests)
                rows (db/db-list-session-attachments-meta (:db-info env) (:session-id env))
                id (:id (first rows))
                read-back (guest/run-block! env
                            (runtime-fixture/source-text "session/show-stored-image.txt")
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
      (with-jailed-package-session id archive
        (fn [dir env]
          (let [file (io/file dir "large.txt")
                requests (atom [])
                _ (spit file (apply str (repeat 400 "test")))
                result (binding [mpl-capture/*attachment-limit-bytes* 1024]
                         (run-turn! env
                           [(runtime-fixture/source-text "session/large-file-reference.txt")]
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
      (with-jailed-package-session id archive
        (fn [dir env]
          (spit (io/file dir "preview.tsv")
                (str "Name\tCount\n\"a,b\"\t1\n" (apply str (repeat 500 "x\t2\n")) "last\t3\n"))
          (spit (io/file dir "preview.csv") "Name,Count\na,1\n")
          (let [result (guest/run-block! env
                         (runtime-fixture/source-text "session/attachment-preview.txt")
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
      (with-jailed-package-session id archive
        (fn [dir env]
          (with-open [out (io/output-stream (io/file dir "sample.png"))]
            (.write out ^bytes fixtures/tiny-png-bytes))
          (let [result (guest/run-block! env
                         (runtime-fixture/source-text "session/view-builders.txt")
                         nil)]
            (expect (nil? (:error result)) (pr-str result))
            (expect (= ":builders-ok\n" (:stdout result)))))))
    (it "waits for a real app input beyond the evaluation wall and reads it once"
      (with-jailed-package-session id archive
        (fn [_ env]
          (let [watch! view/app-watch!
                ready (promise)]
            (with-redefs [view/app-watch! (fn [envelope]
                                           (let [watch (watch! envelope)]
                                             (deliver ready (get (json/read-json envelope) "view_id"))
                                             watch))]
              (let [work (future (guest/run-block! env
                       (runtime-fixture/source-text "session/wait-app-input.txt")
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

(defdescribe
  package-session-input
  (around-each [f] (with-worker-deadline f))
  (let [{:keys [id archive source] :as fixture} (runtime-fixture/for-source
                                                  "test/fixtures/session-input.txt")]
    (when (runtime-fixture/required?)
      (it "has the staged input fixture"
          (expect fixture "Run bin/stage-runtime-packages --fixtures target/runtime-fixtures.")))
    (when fixture
      (it "submits real input forms to synchronous and asynchronous calls"
          (with-jailed-package-session
            id
            archive
            (fn [_ env]
              (let [sid (str (:session-id env))
                    events (java.util.concurrent.LinkedBlockingQueue.)
                    listener (random-uuid)]

                (events/add-channel-event-listener! :tui
                                                    listener
                                                    (fn [event]
                                                      (when (and (= :view/open (:op event))
                                                                 (= :input (:kind event))
                                                                 (= sid (:session-id event)))
                                                        (.offer events event))))
                (let [work (future (guest/run-block! env (slurp source) {:timeout-ms 30000}))]
                  (try (doseq [title ["Confirm package input" "Confirm async package input"]]
                         (let [opened (.poll events 7 java.util.concurrent.TimeUnit/SECONDS)
                               form-id (:view-id opened)]

                           (expect (some? form-id) (pr-str (deref work 0 :running)))
                           (expect (= title (:title (view/pending-request form-id))))
                           (expect (:is-accepted (view/submit! form-id {"name" "Vis"})))
                           (expect (nil? (view/pending-request form-id)))))
                       (let [result (deref work 7000 {:error :timeout})]
                         (expect (nil? (:error result)) (pr-str result))
                         (expect (= "sync:Vis\nasync:Vis\n" (:stdout result))))
                       (finally (future-cancel work)
                                (events/remove-channel-event-listener! :tui listener)))))))))))
