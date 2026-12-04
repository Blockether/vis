(ns com.blockether.vis.internal.python.extension-reload-test
  (:require [babashka.fs :as fs]
            [clojure.java.io :as io]
            [com.blockether.vis.internal.python.env :as env]
            [com.blockether.vis.internal.python.extensions :as pyx]
            [com.blockether.vis.internal.python.worker :as worker]
            [com.blockether.vis.internal.python.worker-peer :as peer]
            [lazytest.core :refer [around-each defdescribe expect it set-ns-context!]])
  (:import (java.io BufferedReader StringReader)
           (java.util.concurrent Executors)
           (java.util.concurrent.atomic AtomicLong)))

(def ^:private stop-worker! worker/stop-worker!)

(def ^:private fixture-declaration
  {"contract_version" 2
   "runtime" "python"
   "name" "fixture"
   "description" "Test snapshot retention."
   "tools" []
   "implementations" {"python" {"entry" "extension.py"}}})

(set-ns-context!
  [(around-each [f]
     (with-redefs-fn {#'pyx/session-contexts (atom {})
                      #'pyx/context-builds (atom {})
                      #'pyx/context-lifecycle (atom {})
                      #'pyx/live-contexts (atom #{})
                      #'pyx/context-workers (atom {})
                      #'pyx/loading-snapshots (atom #{})
                      #'pyx/loaded (atom {})
                      #'env/disposed-sessions (atom #{})
                      #'worker/closed-extension-sessions (atom #{})
                      #'worker/worker-live? (constantly true)
                      #'worker/stop-worker! (constantly nil)
                      #'worker/close-session! (constantly nil)
                      #'pyx/callable-site (constantly {:identity :fixture})
                      #'pyx/session-callable (constantly :fixture)
                      #'pyx/evaluate-extension! (constantly fixture-declaration)}
       f))])

(defn- with-entry
  "Set up a selected registration with one sibling file in its frozen root."
  [f]
  (let [dir (fs/create-temp-dir {:prefix "vis-extension-reload-"})
        root (.getCanonicalPath (io/file (str dir)))
        entry {:context ::source :ext-name "fixture" :snapshot root}]
    (try (spit (io/file root "sibling.py") "version = 1\n")
         (reset! @#'pyx/loaded {:fixture entry})
         (reset! @#'pyx/context-lifecycle {::source {:calls 0 :snapshot root}})
         (f entry)
         (finally (fs/delete-tree dir)))))

(defn- resolve-call
  "Resolve the session's callable without starting a Python process."
  []
  (try (#'pyx/session-call-target "fixture" {:python-context ::sandbox} ::source identity)
       (catch clojure.lang.ExceptionInfo e (or (:type (ex-data e)) (throw e)))))

(defn- retire-source!
  "Remove the old loader entry and retire its registration."
  []
  (reset! @#'pyx/loaded {})
  (pyx/close-context! ::source))

(defdescribe extension-reload-fences-test
  (it "refuses a build from a snapshot removed after selection"
    (with-entry
      (fn [entry]
        (let [opens (atom 0)]
          (with-redefs-fn {#'pyx/source-entry (fn [& _] (retire-source!) entry)
                           #'pyx/build-context (fn [& _] (swap! opens inc) ::local)}
            (fn []
              (expect (= ::pyx/context-retired (resolve-call)))
              (expect (zero? @opens))
              (expect (empty? @@#'pyx/session-contexts))))))))
  (doseq [release [:retirement :scan]]
    (it (str "retains the snapshot during namespace open through " (name release))
      (with-entry
        (fn [{:keys [snapshot]}]
          (let [sibling (io/file snapshot "sibling.py")
                available? (atom false)]
            (with-redefs [pyx/build-context
                          (fn [& _]
                            (case release
                              :retirement (retire-source!)
                              :scan (do (reset! @#'pyx/loaded {})
                                        (reset! @#'pyx/context-lifecycle {})
                                        (#'pyx/release-scan-snapshots! [] [snapshot])))
                            (reset! available? (.isFile sibling))
                            ::local)]
              (expect (= [::local :fixture] (resolve-call)))
              (expect (true? @available?))
              (pyx/close-session-contexts! ::sandbox)
              (expect (not (.exists sibling)))))))))
  (it "refuses a build when close finishes after the caller passes the liveness check"
    (with-entry
      (fn [entry]
        (let [opens (atom 0)]
          (with-redefs-fn {#'pyx/source-entry (fn [& _]
                                               (swap! @#'env/disposed-sessions conj ::sandbox)
                                               (pyx/close-session-contexts! ::sandbox)
                                               entry)
                           #'pyx/build-context (fn [& _] (swap! opens inc) ::local)}
            (fn []
              (expect (= ::pyx/session-closed (resolve-call)))
              (expect (zero? @opens))
              (expect (empty? @@#'pyx/session-contexts))
              (expect (empty? @@#'pyx/context-builds)))))))))

(defdescribe extension-context-disposal-test
  (it "does not install a context row after disposal marks the session"
    (let [checked (promise)
          release (promise)
          disposer (promise)
          rows @#'pyx/session-contexts
          cache-key [::sandbox :fixture]
          row {:context ::local}
          disposed-at-install (promise)
          disposed? env/python-context-disposed?]
      (add-watch rows ::installation
                 (fn [_ _ _ new]
                   (when (contains? new cache-key)
                     (deliver disposed-at-install (disposed? ::sandbox)))))
      (with-redefs-fn {#'env/python-context-disposed? (fn [session]
                                                      (let [marked? (disposed? session)]
                                                        (deliver checked true)
                                                        @release
                                                        marked?))
                       #'env/py-close-session! (constantly nil)
                       #'env/close-extension-contexts! pyx/close-session-contexts!
                       #'pyx/discard-context! (constantly nil)}
        (fn []
          (let [install (future (#'pyx/install-built-context! cache-key row))]
            (try
              (expect (true? (deref checked 5000 false)))
              (let [dispose (future (deliver disposer (Thread/currentThread))
                                    (env/dispose-python-context! ::sandbox))
                    ^Thread thread (deref disposer 5000 nil)
                    deadline (+ (System/nanoTime) 5000000000)]
                (try
                  (expect (some? thread))
                  ;; Disposal must reach the mark or wait for the publication lock.
                  (expect (loop []
                            (cond (disposed? ::sandbox) true
                                  (= Thread$State/BLOCKED (.getState thread)) true
                                  (> (System/nanoTime) deadline) false
                                  :else (do (Thread/onSpinWait) (recur)))))
                  (deliver release true)
                  (expect (= row (deref install 5000 ::timeout)))
                  (expect (false? (deref disposed-at-install 5000 ::timeout)))
                  (finally
                    (deliver release true)
                    (expect (nil? (deref dispose 5000 ::timeout))))))
              (expect (disposed? ::sandbox))
              (expect (empty? @rows))
              (finally
                (deliver release true)
                (deref install 5000 ::timeout)))))))))

(defn- call-worker
  [key]
  (try (worker/run key "fixture" "None")
       (catch clojure.lang.ExceptionInfo e (:type (ex-data e)))))

(defn- settle-stop!
  [{:keys [peer]}]
  (let [[pending _] (reset-vals! (:pending peer) {})]
    (doseq [[_ waiting] pending]
      (deliver waiting {"error" "fixture stop"}))))

(defdescribe extension-worker-admission-test
  (doseq [eof? [false true]]
    (it (if eof?
          "refuses pending registration on a selected peer after EOF"
          "refuses pending registration on a selected peer after stop settles pending calls")
      (let [key (worker/extension-worker-key ::sandbox)
            request! peer/request!
            executor (Executors/newSingleThreadExecutor)
            transport {:pending (atom {}) :rpc-state (atom {}) :seq (AtomicLong.)
                       :reader (BufferedReader. (StringReader. ""))
                       :workers executor :writes executor}
            writes (atom [])]
        (try (with-redefs-fn {#'worker/workers (atom {key {:peer transport}})
                              #'worker/alive? (constantly true)
                              #'worker/stop-worker! stop-worker!
                              #'worker/stop-state! settle-stop!
                              #'peer/request! (fn [selected message]
                                               (pyx/close-session-contexts! ::sandbox)
                                               (when eof? (peer/pump! selected nil (constantly "fixture EOF")))
                                               (request! selected message nil))
                              #'peer/send-line! (fn [selected _]
                                                 (swap! writes conj (count @(:pending selected)))
                                                 (throw (ex-info "fixture socket closed" {:type ::send-failed})))}
               (fn []
                 (expect (= :vis/python-extension-session-closed (call-worker key)))
                 (expect (empty? @writes))
                 (expect (empty? @(:pending transport)))))
             (finally (.shutdownNow executor))))))
  (it "refuses a new worker after stop returns and before context teardown finishes"
    (let [key (worker/extension-worker-key ::sandbox)
          old-peer {:pending (atom {}) :rpc-state (atom {}) :seq (AtomicLong.)}
          fresh-peer {:pending (atom {}) :rpc-state (atom {}) :seq (AtomicLong.)}
          starts (atom 0)
          writes (atom 0)
          result (atom nil)
          stop-trusted-worker! @#'pyx/stop-trusted-worker!]
      (with-redefs-fn {#'worker/workers (atom {key {:peer old-peer}})
                       #'worker/alive? (constantly true)
                       #'worker/stop-worker! stop-worker!
                       #'worker/stop-state! settle-stop!
                       #'worker/take-spare! (constantly nil)
                       #'worker/start! (fn [_] (swap! starts inc) {:peer fresh-peer})
                       #'worker/publish-worker! (fn [k state _]
                                                 (swap! @#'worker/workers assoc k state)
                                                 state)
                       #'pyx/stop-trusted-worker! (fn [k]
                                                    (stop-trusted-worker! k)
                                                    (reset! result (call-worker k)))
                       #'peer/send-line! (fn [selected message]
                                          (swap! writes inc)
                                          (let [id (get message "id")
                                                [pending _] (swap-vals! (:pending selected) dissoc id)]
                                            (deliver (get pending id) {"value" "fixture reply"})))}
        (fn []
          (pyx/close-session-contexts! ::sandbox)
          (expect (= :vis/python-extension-session-closed @result))
          (expect (zero? @starts))
          (expect (zero? @writes))))))
  (it "does not revoke a promise that registered before close marks the session"
    (let [key (worker/extension-worker-key ::sandbox)
          transport {:pending (atom {}) :rpc-state (atom {}) :seq (AtomicLong.)}]
      (with-redefs-fn {#'worker/workers (atom {key {:peer transport}})
                       #'worker/alive? (constantly true)
                       #'peer/send-line! (fn [selected message]
                                          (let [id (get message "id")
                                                waiting (get @(:pending selected) id)]
                                            (worker/close-extension-admission! ::sandbox)
                                            (swap! (:pending selected) dissoc id)
                                            (deliver waiting {"value" "fixture reply"})))}
        (fn []
          (expect (= "fixture reply" (call-worker key)))
          (expect (= :vis/python-extension-session-closed (call-worker key))))))))
