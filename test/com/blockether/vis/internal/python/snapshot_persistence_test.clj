(ns com.blockether.vis.internal.python.snapshot-persistence-test
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [com.blockether.vis.internal.context.loop :as ctx-loop]
            [com.blockether.vis.test-direct-execution :as direct-exec]
            [com.blockether.vis.internal.paths :as paths]
            [com.blockether.vis.internal.sandbox.jail :as jail]
            [com.blockether.vis.test-direct-checkpoint :as direct-checkpoint]
            [com.blockether.vis.internal.python.env :as env]
            [com.blockether.vis.internal.session.cancellation :as cancellation]
            [com.blockether.vis.internal.session.checkpoint :as checkpoint]
            [com.blockether.vis.internal.util :as util]
            [com.blockether.vis.test-temp :as temp]
            [com.blockether.vis.test-python-context :as tpc]
            [lazytest.core :refer [around-each defdescribe expect it set-ns-context!]]
            [taoensso.telemere :as tel]))

(def ^:dynamic *dir* nil)

(set-ns-context!
  [(around-each [f]
     (let [dir (temp/temp-dir "vis-snapshot-test")]
       (binding [*dir* dir]
         (with-redefs [paths/sandbox-defs-dir (constantly (str dir))]
           (try (f) (finally (doseq [file (reverse (file-seq dir))]
                               (io/delete-file file true))))))))])

(defn- snapshot [revision]
  (let [raw (util/utf8 revision)]
    {:text (str "def helper(): return '" revision "'\n")
     :spill [{:name "blob" :kind "str" :size (alength raw) :digest (util/sha256-hex raw)}]}))

(defn- capture [revision]
  (fn [_ expr]
    (cond (str/includes? expr ".snapshot(") (snapshot revision)
          (str/includes? expr "__vis_split_snapshot__(")
          [{} {} (:text (snapshot revision)) [[1 1 "FunctionDef" ["helper"] false]]]
          (str/includes? expr ".spill_data(") (.encodeToString (java.util.Base64/getEncoder)
                                             (util/utf8 revision)))))

(defn- save! [sid revision]
  (with-redefs-fn {#'direct-checkpoint/snapshot-guest-value (capture revision) #'env/guest-value (capture revision)}
    #(direct-checkpoint/checkpoint-session-turn! (str sid "-worker") sid "turn")))

(defn- read-back! [sid worker on-source]
  (let [seen (atom {})]
    (with-redefs-fn
      {#'env/guest-value
       (fn [_ expr]
         (cond (str/starts-with? expr "__vis_restore_defs__(")
               (do (swap! seen assoc :source expr) (on-source) 1)
               (= expr "__vis_restore_report__") {:functions ["helper"] :lost {:blob "not saved"}}
               (str/includes? expr ".unspill(") (do (swap! seen assoc :value expr) true)))}
      #(direct-checkpoint/restore-session-defs! worker sid))
    @seen))

(defn- old-revision? [{:keys [source value]}]
  (and source value (str/includes? source "old") (str/includes? value "b2xk")))

(defn- fail-source-write! [f]
  (let [write! paths/spit-private!]
    (with-redefs [paths/spit-private!
                  (fn [file text & opts]
                    (when (str/ends-with? (str file) ".py")
                      (throw (java.io.IOException. "Source write failed")))
                    (apply write! file text opts))]
      (f))))

(defdescribe checkpoint-disposal-test
  (it "does not mark a context disposed while its catalog commit is in progress"
      (let [sid "dispose-during-commit"
            worker (str (random-uuid))
            owner (direct-checkpoint/begin-snapshot! worker sid "run")
            entered (promise)
            release (promise)
            disposer (promise)
            disposed-at-publish (atom nil)
            publish! checkpoint/publish-receipt!]
        (with-redefs-fn {#'direct-checkpoint/snapshot-guest-value (capture "new")
                         #'env/guest-value (capture "new")
                         #'env/py-close-session! (constantly nil)
                         #'checkpoint/publish-receipt!
                         (fn [sid catalog receipt]
                           (deliver entered true)
                           @release
                           (reset! disposed-at-publish (env/python-context-disposed? worker))
                           (publish! sid catalog receipt))}
          (fn []
            (let [save (future (direct-checkpoint/checkpoint-session-turn! worker sid "turn" owner (fn [f] (f)) true))]
              (try
                (expect (true? (deref entered 5000 false)))
                (let [dispose (future (deliver disposer (Thread/currentThread))
                                      (env/dispose-python-context! worker))
                      ^Thread thread (deref disposer 5000 nil)
                      deadline (+ (System/nanoTime) 5000000000)]
                  (expect (some? thread))
                  ;; Wait until disposal reaches the mark or waits for the commit.
                  (expect (loop []
                            (cond (env/python-context-disposed? worker) true
                                  (= Thread$State/BLOCKED (.getState thread)) true
                                  (> (System/nanoTime) deadline) false
                                  :else (do (Thread/onSpinWait) (recur)))))
                  (deliver release true)
                  (expect (= :committed (:status (deref save 5000 nil))))
                  (expect (nil? (deref dispose 5000 ::timeout)))
                  (expect (true? (env/python-context-disposed? worker)))
                  (expect (false? @disposed-at-publish)))
                (finally (deliver release true) (deref save 5000 nil))))))))

  (it "keeps the previous revision when disposal wins before publication"
      (let [sid "dispose-before-commit"
            worker (str (random-uuid))
            _ (save! sid "old")
            owner (direct-checkpoint/begin-snapshot! worker sid "run")
            capture! (capture "new")
            entered (promise)
            release (promise)]
        (with-redefs-fn {#'direct-checkpoint/snapshot-guest-value (fn [session expr]
                                            (when (str/includes? expr ".snapshot(")
                                              (deliver entered true)
                                              @release)
                                            (capture! session expr))
                         #'env/guest-value capture!
                         #'env/py-close-session! (constantly nil)}
          (fn []
            (let [save (future (direct-checkpoint/checkpoint-session-turn! worker sid "turn" owner (fn [f] (f)) true))]
              (try
                (expect (true? (deref entered 5000 false)))
                (expect (nil? (deref (future (env/dispose-python-context! worker)) 5000 ::timeout)))
                (finally (deliver release true)))
              (expect (= :refused (:status (deref save 5000 nil)))))))
        (expect (old-revision? (read-back! sid "resume-after-dispose" (constantly nil)))))))

(defdescribe snapshot-persistence-test
  (it "reports a settled error save as partial and refuses it if cancellation wins"
      (let [sid "settled-error"
            worker "settled-error-worker"
            owner (direct-checkpoint/begin-snapshot! worker sid "run")
            capture! (capture "kept")
            receipt (with-redefs-fn {#'direct-checkpoint/snapshot-guest-value capture! #'env/guest-value capture!}
                      #(direct-checkpoint/checkpoint-session-turn! worker sid "turn" owner (fn [f] (f)) :partial))
            token (cancellation/cancellation-token)
            next-owner (direct-checkpoint/begin-snapshot! worker sid "run")]
        (expect (= :partial (:status receipt)))
        (expect (empty? (:omissions receipt)))
        (expect (= "partial" (get (direct-checkpoint/snapshot-receipt sid owner) "status")))
        (let [capture-next! (capture "discarded")
              refused (with-redefs-fn {#'direct-checkpoint/snapshot-guest-value capture-next!}
                        #(direct-checkpoint/checkpoint-session-turn! worker sid "turn" next-owner
                                                       (fn [commit!]
                                                         (cancellation/cancel! token)
                                                         (cancellation/when-live! token commit!))
                                                       :partial))]
          (expect (= :refused (:status refused)))
          (expect (= (:revision receipt) (:revision refused))))))

  (it "keeps one live revision when the source write fails after spill capture"
      (save! "live" "old")
      (let [receipt (fail-source-write! #(save! "live" "new"))]
        (expect (old-revision? (read-back! "live" "restore-live" (constantly nil))))
        (expect (= :failed (:status receipt)))))

  (it "does not checkpoint a failed save or give its spills to a fork"
      (save! "source" "old")
      (fail-source-write! #(save! "source" "new"))
      (env/fork-session-defs! "source" "fork" [["turn" "copy"]] false)
      (expect (old-revision? (read-back! "fork" "restore-fork" (constantly nil)))))

  (it "pins the spill bytes before replay while a writer replaces the revision"
      (save! "pin" "old")
      (let [entered (promise)
            resume (promise)
            read-result
            (future (read-back! "pin" "restore-pin" #(do (deliver entered true)
                                                        (deref resume 5000 nil))))]
        (try (expect (= true (deref entered 5000 :not-entered)))
             (save! "pin" "new")
             (finally (deliver resume true)))
        (expect (old-revision? (deref read-result 5000 nil)))))

  (it "logs the cause when a worker sends more UTF-8 bytes than the cap"
      (save! "budget" "old")
      (let [signals (atom [])
            receipt (tel/with-handler ::budget-test (fn [signal] (swap! signals conj signal)) {:async? false}
                      (with-redefs-fn {#'direct-checkpoint/session-defs-max-bytes 128}
                        #(save! "budget" (apply str (repeat 50 "界")))))]
        (expect (= :failed (:status receipt)))
        (expect (= [{:session-id "budget" :status :failed :cause :snapshot-size-limit}]
                   (mapv :data (filter #(= ::checkpoint/snapshot-publication-failed (:id %)) @signals))))
        (expect (some? (:revision receipt)))
        (expect (old-revision? (read-back! "budget" "restore-budget" (constantly nil))))))

  (it "logs the class of a guest snapshot failure, not its text"
      (save! "guest-error" "old")
      (let [signals (atom [])
            receipt (tel/with-handler ::guest-error-test (fn [signal] (swap! signals conj signal)) {:async? false}
                      (with-redefs-fn {#'env/guest-value (capture "new")
                                       #'env/py-run (fn [_ _]
                                                      (throw (ex-info "vis-python: RecursionError: secret 42"
                                                                      {:type :vis/python-worker})))}
                        #(direct-checkpoint/checkpoint-session-turn! "guest-error-worker" "guest-error" "turn")))]
        (expect (= :failed (:status receipt)))
        (expect (= [{:error-class "clojure.lang.ExceptionInfo" :error-type :vis/python-worker
                     :guest-type "RecursionError"}]
                   (mapv :data (filter #(= ::direct-checkpoint/snapshot-guest-failed (:id %)) @signals))))
        (expect (not-any? #(str/includes? (pr-str (:data %)) "secret") @signals))
        (expect (old-revision? (read-back! "guest-error" "restore-guest-error" (constantly nil))))))

  (it "publishes a partial revision for an invalid module after a successful block"
      (let [sid "one-bad-value"]
        (tpc/with-own [ctx {} nil {:worker? false}]
          (expect (= "ready\n" (:stdout (env/run-python-block ctx
                                    (str "from types import ModuleType\n"
                                         "bad_module = ModuleType('not a module')\n"
                                         "def kept(): return 42\nprint('ready')")))))
          (let [receipt (direct-checkpoint/checkpoint-session-turn! ctx sid "turn")]
            (expect (= :partial (:status receipt)))
            (expect (str/includes? (get-in receipt [:omissions "bad_module"]) "cannot be imported"))))
        (tpc/with-own [fresh {} nil {:worker? false}]
          (direct-checkpoint/restore-session-defs! fresh sid)
          (expect (= "42\n" (:stdout (env/run-python-block fresh "print(kept())"))))
          (expect (str/includes? (get-in (env/run-python-block fresh "print(bad_module)") [:error :message])
                                 "did not come back")))))

  (it "omits only the pickle with an invalid transport"
      (let [sid "invalid-pickle"
            guest (capture "kept")
            capture! (fn [ctx expr]
                       (if (str/includes? expr "__vis_split_snapshot__(")
                         (assoc (guest ctx expr) 0 {:bad "?" :good "AAAA"})
                         (guest ctx expr)))
            receipt (with-redefs-fn {#'direct-checkpoint/snapshot-guest-value capture! #'env/guest-value guest}
                      #(direct-checkpoint/checkpoint-session-turn! "pickle-worker" sid "turn"))
            manifest (checkpoint/read-manifest sid (:revision receipt) env/snapshot-format)]
        (expect (= :partial (:status receipt)))
        (expect (= {"bad" "pickle transport was not valid base64"} (:omissions receipt)))
        (expect (= ["good"] (keys (get manifest "pickles"))))))

  (it "reports a missing native source without falling back"
      (save! "missing" "old")
      (doseq [file (file-seq *dir*) :when (str/ends-with? (str file) ".py")]
        (io/delete-file file))
      (expect (empty? (read-back! "missing" "restore-missing" (constantly nil))))
      (let [report (get @(var-get #'env/restore-reports) "restore-missing")]
        (expect (some? (:error report)))
        (expect (some? (get-in report [:lost "helper"])))
        (expect (some? (get-in report [:lost "blob"])))))

  (it "keeps a per-name report when a spill's bytes fail verification"
      (save! "damaged" "old")
      (doseq [file (file-seq *dir*) :when (str/ends-with? (str file) ".bin")]
        (spit file "bad"))
      (expect (nil? (:value (read-back! "damaged" "restore-damaged" (constantly nil)))))
      (expect (some? (get-in @(var-get #'env/restore-reports) ["restore-damaged" :lost "blob"]))))

  (it "does not recreate a destination after its delete fence"
      (save! "origin" "old")
      (checkpoint/delete-session-state! "dead")
      (try (env/fork-session-defs! "origin" "dead" [["turn" "copy"]] false)
           (catch clojure.lang.ExceptionInfo _ nil))
      (expect (empty? (read-back! "dead" "restore-dead" (constantly nil)))))

  (it "does not checkpoint a timed-out invocation even when the worker unwinds"
      (let [captures (atom 0)
            environment {:session-id "timeout" :turn-state-atom (atom {:session-turn-id "turn"})}
            redefs {#'env/python-context (constantly "worker")
                    #'env/sandbox-ns (constantly nil)
                    #'env/refresh-worker-grant! (constantly nil)
                    #'env/prune-turn-states! (constantly nil)
                    #'ctx-loop/session-snapshot (constantly nil)
                    #'jail/live-jail (constantly nil)
                    #'direct-exec/retire-python-context-once! (constantly nil)
                    #'env/renew-python-sandbox! (constantly nil)
                    #'direct-exec/run-python-code (constantly {:timeout? true :error {:type :timeout}})
                    #'direct-checkpoint/snapshot-guest-value (fn [sid expr] (swap! captures inc) ((capture "tainted") sid expr))}]
        (with-redefs-fn redefs #(expect (:timeout? (direct-exec/execute-code environment "pass"))))
        (expect (zero? @captures))))

  (it "reports a restore deleted while replay was in flight"
      (save! "delete-read" "old")
      (read-back! "delete-read" "restore-deleted" #(checkpoint/delete-session-state! "delete-read"))
      (expect (= :deleted (get-in @(var-get #'env/restore-reports) ["restore-deleted" :error]))))

  (it "reports failed snapshot copy instead of treating the fork as ready"
      (save! "copy-origin" "old")
      (let [out (with-redefs-fn {#'checkpoint/link-file! (fn [& _] (throw (java.io.IOException. "Copy failed")))}
                  #(try (env/fork-session-defs! "copy-origin" "copy-dest" [["turn" "copy"]] false)
                        (catch Exception _ :failed)))]
        (expect (= :failed out))))

  (it "refuses a stale invocation in the same worker and retains the successor receipt"
      (let [sid "owner"
            worker "owner-worker"
            old (direct-checkpoint/begin-snapshot! worker sid "run-1")
            current (direct-checkpoint/begin-snapshot! worker sid "run-2")
            publish! (fn [f] (f))]
        (with-redefs-fn {#'direct-checkpoint/snapshot-guest-value (capture "old") #'env/guest-value (capture "old")}
          #(do (expect (= :unavailable (:status (direct-checkpoint/checkpoint-session-turn!
                                                  worker sid "turn" old publish! true))))
               (let [receipt (direct-checkpoint/checkpoint-session-turn! worker sid "turn" current publish! true)]
                 (expect (= :committed (:status receipt)))
                 (expect (= (:revision receipt) (get (direct-checkpoint/snapshot-receipt sid current) "revision"))))))))

  (it "keeps both references when the catalog publish fails"
      (save! "cut" "old")
      (let [write! paths/spit-private!
            publish (atom false)]
        (with-redefs [paths/spit-private!
                      (fn [file text & opts]
                        (when (and (str/ends-with? (str file) "catalog.json") @publish)
                          (throw (java.io.IOException. "Injected commit failure")))
                        (apply write! file text opts))]
          (let [guest (capture "new")]
            (with-redefs-fn {#'direct-checkpoint/snapshot-guest-value (fn [sid expr]
                                              (reset! publish true)
                                              (guest sid expr))}
              #(expect (= :failed (:status (direct-checkpoint/checkpoint-session-turn!
                                             "cut-worker" "cut" "turn"))))))))
      (env/fork-session-defs! "cut" "cut-fork" [["turn" "copy"]] false)
      (expect (old-revision? (read-back! "cut" "cut-reader" (constantly nil))))
      (expect (old-revision? (read-back! "cut-fork" "cut-fork-reader" (constantly nil)))))

  (it "does not restore or convert old source files"
      (paths/spit-private! (paths/sandbox-defs-file "legacy") (:text (snapshot "old")))
      (expect (nil? (direct-checkpoint/restore-session-defs! "restore-legacy" "legacy")))
      (expect (nil? (get (checkpoint/read-catalog "legacy") "live")))))
