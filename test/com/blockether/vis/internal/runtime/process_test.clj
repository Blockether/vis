(ns com.blockether.vis.internal.runtime.process-test
  (:require [babashka.fs :as fs]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [com.blockether.svar.core :as svar]
            [com.blockether.vis.contract.document :as document]
            [com.blockether.vis.contract.wire :as wire]
            [com.blockether.vis.internal.config.runtime-settings :as settings]
            [com.blockether.vis.internal.loop.compaction :as compaction]
            [com.blockether.vis.internal.loop.environment :as loop-env]
            [com.blockether.vis.internal.loop.turn :as turn]
            [com.blockether.vis.internal.paths :as paths]
            [com.blockether.vis.internal.runtime.activation :as activation]
            [com.blockether.vis.internal.runtime.artifact :as artifact]
            [com.blockether.vis.internal.runtime.execution :as execution]
            [com.blockether.vis.internal.runtime.eval-park :as eval-park]
            [com.blockether.vis.internal.runtime.packages :as packages]
            [com.blockether.vis.internal.runtime.process :as process]
            [com.blockether.vis.internal.runtime.session-services :as services]
            [com.blockether.vis.internal.runtime.worker-lifecycle :as lifecycle]
            [com.blockether.vis.internal.sandbox.jail :as jail]
            [com.blockether.vis.internal.sandbox.package-process :as package-process]
            [com.blockether.vis.internal.runtime.toy-fixture :as toy]
            [com.blockether.vis.internal.session.cancellation :as cancellation]
            [com.blockether.vis.internal.session.checkpoint :as checkpoint]
            [com.blockether.vis.internal.session.runtime :as runtime]
            [com.blockether.vis.internal.util :as util]
            [com.blockether.vis.internal.workspace.core :as workspace]
            [lazytest.core :refer [around around-each defdescribe expect it set-ns-context!]])
  (:import [java.util Base64]))

(set! *warn-on-reflection* true)

(def ^:dynamic ^:private *root* nil)

(set-ns-context! [(around [run]
                          (let [dir (fs/create-temp-dir {:prefix "vis-session-package-"})]
                            (try (toy/install! (fs/file dir))
                                 (binding [*root* (fs/file dir)]
                                   (run))
                                 (finally (fs/delete-tree dir)))))
                  (around-each [run]
                               (binding [activation/*boot-view*
                                         (atom nil)

                                         runtime/*adapters*
                                         (atom {})]

                                 (with-bindings {#'packages/*registry* (atom {})} (run))))])

(defn- adapter! [] (packages/register! *root*) (:adapter (activation/session-binding! "toy" nil)))

(defn- environment!
  [adapter]
  {:runtime-id "toy"
   :runtime/adapter adapter
   :runtime/retired? (atom false)
   :runtime/guest (atom nil)
   :runtime/guest-factory #(runtime/start! adapter {})})

(defn- with-worker
  [f]
  (let [adapter
        (adapter!)

        environment
        (environment! adapter)]

    (try (f adapter environment (runtime/context environment))
         (finally (runtime/close! adapter environment)))))

(defn- result
  ([adapter environment source] (result adapter environment source {}))
  ([adapter environment source options]
   (runtime/eval-block! adapter
                        environment
                        source
                        (assoc options :timeout-ms (or (:timeout-ms options) 10000)))))

(defn- with-environment
  [f]
  (let [router (svar/make-router [{:id :lmstudio :api-key "test"
                                  :base-url "http://127.0.0.1:1234/v1" :models [{:name "model"}]}])]
    (packages/register! *root*)
    (let [environment (binding [workspace/*workspace-root* (str *root*)]
                        (loop-env/create-environment router {:db :memory :runtime-id "toy"}))]
      (try (f environment)
           (finally (loop-env/dispose-environment! environment)
                    (checkpoint/delete-tree! (checkpoint/snapshot-dir (:session-id environment))))))))

(defdescribe
  package-fold-accounting
  (it "counts a successful fold made by a package host call"
      (with-environment
        (fn [environment]
          (let [adapter (runtime/adapter environment)
                context (runtime/context environment)
                ctx (:ctx-atom environment)
                fold (get (compaction/compaction-verbs ctx) 'fold-session)]
            (swap! ctx assoc
              "session_turn" 1
              "engine_iter_universe" ["t1/i1" "t1/i2"]
              "engine_iter_weights" {"t1/i1" 100 "t1/i2" 50})
            (runtime/bind-tools! adapter context
                                 [{:id "probe" :handler (fn [_] (fold "t1/i1" "Evidence kept."))}]
                                 [])
            (let [result (execution/run-block! environment "tool" {})]
              (expect (:settled result))
              (expect (= 1 (:vis/fold-count result)))))))))

(defdescribe
  package-display-source
  (it "uses the package formatter in the block start event without changing the source"
      (with-environment
        (fn [environment]
          (let [events (atom [])
                requests (atom 0)
                source " format "]
            (with-redefs [svar/ask-code! (fn [_ _]
                                          (if (= 1 (swap! requests inc))
                                            {:stop-reason :tool-calls
                                             :tool-calls [{:id "display" :name "toy_block"
                                                           :input {:source source}}]}
                                            {:stop-reason :end :content "Done"}))]
              (turn/run-turn! environment "Run the supplied block."
                              {:hooks {:on-chunk #(swap! events conj %)}}))
            (let [started (first (filter #(= :form-start (:phase %)) @events))]
              (expect (= source (:code started)))
              (expect (= "formatted" (:display-code started)))))))))

(defdescribe
  package-worker-logging
  (it "writes private process output while the session worker is active"
      (when-not (fs/windows?)
        (let [logs (fs/create-temp-dir {:prefix "vis-worker-logs-"})]
          (try
            (with-redefs [paths/log-date-dir (fn [& _] (str logs))]
              (with-worker
                (fn [adapter environment context]
                  (runtime/bind-tools! adapter context
                    [{:id "probe"
                      :handler (fn [_]
                                 (loop [tries 100]
                                   (let [file (first (filter #(= "worker.log" (fs/file-name %))
                                                             (file-seq (fs/file logs))))]
                                     (cond
                                       (and file (re-find #"Worker stderr marker" (slurp file)))
                                       (java.nio.file.attribute.PosixFilePermissions/toString
                                         (fs/posix-file-permissions file))

                                       (pos? tries) (do (Thread/sleep 20) (recur (dec tries)))

                                       :else "No live worker log."))))}]
                    [])
                  (expect (= "rw-------" (:value (result adapter environment "worker-log")))))))
            (finally (fs/delete-tree logs)))))))

(defdescribe worker-lifecycle
  (it "keeps a package worker alive after its launch thread exits"
      (when (= "Linux" (System/getProperty "os.name"))
        (let [adapter (adapter!)
              environment (environment! adapter)
              started (promise)
              launcher (Thread. ^Runnable
                                (fn []
                                  (deliver started
                                    (try (runtime/context environment)
                                         (catch Throwable t t)))))]
          (try (.start launcher)
               (.join launcher 60000)
               (expect (not (.isAlive launcher)))
               (let [context (deref started 0 nil)]
                 (when (instance? Throwable context) (throw context))
                 (expect (some? context))
                 (expect (not (.waitFor ^Process (:process context) 1 java.util.concurrent.TimeUnit/SECONDS)))
                 (expect (:settled (result adapter environment "hello")))
                 (expect (identical? context (runtime/context environment))))
               (finally (runtime/close! adapter environment))))))
  (it "revokes an old block grant on a replacement connection"
      (when-not (fs/windows?)
        (with-environment
          (fn [environment]
            (let [sid (:session-id environment)
                  adapter (runtime/adapter environment)
                  old (runtime/context environment)
                  block (promise)
                  calls (atom 0)]
              (expect (:settled (execution/run-block! environment "hello"
                                  {:output-fn #(deliver block (get % "block"))})))
              (jail/grant-jail! sid {})
              (expect (:settled (execution/run-block! environment "hello" {})))
              (let [fresh (runtime/context environment)]
                (expect (not (identical? old fresh)))
                (expect (not (.isAlive ^Process (:process old))))
                (runtime/bind-tools! adapter fresh
                                     [{:id "probe" :handler (fn [_] (swap! calls inc) "accepted")}]
                                     [])
                (expect (= "accepted" (:value (result adapter environment "tool"))))
                (expect (= "tool_not_bound" (:value (result adapter environment (str "stale:" @block)))))
                (expect (= 1 @calls))
                (let [new-owner (Object.)]
                  (jail/own-grants! sid new-owner)
                  (try (expect (= :vis/runtime-retired
                                  (try (execution/run-block! environment "hello" {}) nil
                                       (catch clojure.lang.ExceptionInfo e (:type (ex-data e))))))
                       (finally (jail/release-grants! sid new-owner))))))))))
  (it "signals busy and clears it before the package block returns"
      (with-worker
        (fn [adapter environment _]
          (let [notices (atom [])
                ready (promise)
                monitor (promise)
                worker-future cancellation/worker-future
                on-busy (fn [notice]
                          (swap! notices conj notice)
                          (when (:busy-ms notice) (deliver ready true)))]
            (with-redefs [lifecycle/BUSY_NOTICE_MS 10
                          lifecycle/BUSY_POLL_MS 10
                          cancellation/worker-future
                          (fn [& args]
                            (when (= "vis-worker-monitor" (first args))
                              (deliver monitor (nth args 2)))
                            (apply worker-future args))]
              (expect (:settled (result adapter (assoc environment :runtime/on-busy on-busy) "hello"
                                  {:output-fn (fn [_] (deref ready 5000 nil))}))))
            (expect (= {:platform? true} (deref monitor 0 nil)))
            (expect (some #(>= (:busy-ms % 0) 10) @notices))
            (expect (= {} (peek @notices)))))))
  (it "captures state before RSS rollover and restores it from the pinned package"
      (with-environment
        (fn [environment]
          (let [old (runtime/context environment)
                pid (:worker-pid old)
                sampled (promise)
                sample-during-block? (atom false)
                first-sample? (atom true)
                next-root (fs/create-temp-dir {:prefix "vis-new-release-"})]
            (try
              (binding [lifecycle/*rss-limit-bytes* 1024]
                (with-redefs [lifecycle/BUSY_POLL_MS 10
                              lifecycle/resident-bytes
                              (fn [pids]
                                (if (and (= [pid] pids) (compare-and-set! first-sample? true false))
                                  (do (deliver sampled true) 2048)
                                  0))]
                  (expect (= :committed (get-in (execution/run-block! environment "set"
                                                  {:output-fn (fn [_]
                                                                (reset! sample-during-block?
                                                                        (deref sampled 5000 nil)))})
                                               [:snapshot :status])))))
              (expect (true? @sample-during-block?))
              (expect (nil? (runtime/context-if-built environment)))
              (expect (not (.isAlive ^Process (:process old))))
              (fs/copy-tree *root* next-root {:replace-existing true})
              (spit (fs/file next-root "vis-runtime.json")
                    (wire/json-str (assoc toy/descriptor "version" "2.0.0")))
              (packages/register! next-root)
              (expect (= "2.0.0" (get (packages/descriptor "toy") "version")))
              (expect (= "ChQe" (:value (execution/run-block! environment "get" {}))))
              (let [fresh (runtime/context environment)]
                (expect (not= pid (:worker-pid fresh)))
                (expect (= (:package-pin old) (:package-pin fresh)))
                (expect (= {:id "toy" :version "1.0.0"
                            :digest (get-in environment [:runtime/artifact :digest])}
                           (:package-pin fresh))))
              (finally (fs/delete-tree next-root)))))))
  (it "records the pid of the worker, not of its jail launcher"
      ;; On Linux, the jail launcher and Bubblewrap stay the parents of the worker.
      (with-environment
        (fn [environment]
          (expect (= (str (:worker-pid (runtime/context environment)))
                     (:value (execution/run-block! environment "pid" {}))))))))

(defn- with-park-worker
  [capable? handler f]
  (let [marker (io/file *root* "eval-park")]
    (try (when capable? (spit marker ""))
         (with-worker (fn [adapter environment context]
                        (expect (= capable? (contains? (:capabilities context) "eval_park")))
                        (runtime/bind-tools! adapter context [{:id "wait" :handler handler}] [])
                        (f adapter environment context)))
         (finally (when capable? (fs/delete marker))))))

(defdescribe
  eval-park-protocol
  (it "acknowledges the park and resume for a wait longer than the local timeout"
      (with-park-worker true
                        (fn [_]
                          (settings/park-blocking-wall #(Thread/sleep 1200))
                          "done")
                        (fn [adapter environment _]
                          (let [answer (result adapter environment "park-wait" {:timeout-ms 800})]
                            (expect (:settled answer))
                            (expect (= "resumed" (:value answer)))))))
  (it "does not pause the local timer of a worker without the capability"
      (with-park-worker false
                        (fn [_]
                          (settings/park-blocking-wall #(Thread/sleep 1200))
                          "done")
                        (fn [adapter environment _]
                          (let [answer (result adapter environment "park-wait" {:timeout-ms 800})]
                            (expect (:settled answer))
                            (expect (= "local_timeout" (:value answer)))))))
  (it "receives cancel while the worker is parked and reaps it"
      (let [parked
            (promise)

            hold
            (promise)]

        (with-park-worker true
                          (fn [_]
                            (settings/park-blocking-wall #(do (deliver parked true) @hold)))
                          (fn [adapter environment context]
                            (let [run (cancellation/worker-future
                                        "test-park-cancel"
                                        #(result adapter environment "park-wait"))]
                              (try (expect (true? (deref parked 5000 nil)))
                                   (runtime/cancel! adapter context false)
                                   (let [answer (deref run 5000 nil)]
                                     (expect (= :vis/interrupted (get-in answer [:error :type])))
                                     (expect (= "begin cancelled while parked" (:stdout answer)))
                                     (expect (not (.isAlive ^Process (:process context)))))
                                   (finally (deliver hold nil))))))))
  (it "does not run the wait when the park acknowledgement is missing"
      (let [entered? (atom false)]
        (with-park-worker true
                          (fn [_]
                            (settings/park-blocking-wall #(reset! entered? true)))
                          (fn [adapter environment context]
                            (expect (:timeout? (result adapter environment "park-no-ack")))
                            (expect (false? @entered?))
                            (expect (not (.isAlive ^Process (:process context))))))))
  (it "times out when the resume acknowledgement is missing"
      (with-park-worker true
                        (fn [_]
                          (settings/park-blocking-wall (constantly "done")))
                        (fn [adapter environment context]
                          (expect (:timeout? (result adapter environment "park-no-resume-ack")))
                          (expect (not (.isAlive ^Process (:process context)))))))
  (it "ends an acknowledged park when its budget runs out"
      (with-redefs-fn {#'eval-park/budget-ms 400}
        #(with-park-worker true
                           (fn [_]
                             (settings/park-blocking-wall (fn []
                                                            (Thread/sleep 5000))))
                           (fn [adapter environment context]
                             (let [answer
                                   (result adapter environment "park-wait" {:timeout-ms 10000})]
                               (expect (:timeout? answer))
                               (expect (< (:duration-ms answer) 5000))
                               (expect (not (.isAlive ^Process (:process context))))))))))

(defn- with-live-worker
  [f]
  (let [adapter (adapter!)
        sid (str (random-uuid))
        environment (assoc (environment! adapter) :session-id sid)
        environment (assoc environment :runtime/guest-factory #(runtime/start! adapter {:environment environment}))
        context (runtime/context environment)
        call (fn [service payload]
               (let [body (.encodeToString (Base64/getEncoder) (.getBytes ^String (wire/json-str payload) "UTF-8"))
                     result (result adapter environment (str "host-call:session." service ":" body))]
                 (expect (nil? (:error result)) (pr-str (:error result)))
                 (get-in result [:value "value"])))]
    (try
      (runtime/bind-tools! adapter context (services/bindings (constantly environment) [] "toy" nil) [])
      (f call)
      (finally (runtime/close! adapter environment)))))

(defn- open-app!
  [call]
  (get-in (call "attach" {"source" {"app" {"op" "open"
                                            "view" {"placement" "attachment" "title" "Example"
                                                    "nodes" [{"type" "heading" "id" "title" "text" "Before"}]}}}})
          ["value" "view_id"]))

(defn- app!
  [call id operation options]
  (call "app_operation" {"view_id" id "operation" operation "options" options}))

(defdescribe
  live-services
  (it "uses the app owner, observes a patch, then settles a second watch on close"
      (with-live-worker
        (fn [call]
          (let [id (open-app! call)
                watch (app! call id "watch" {})
                waits #(call "task_wait" {"mode" "one" "handles" [%] "timeout_ms" 0})
                known #(call "task_operation" {"operation" "snapshot" "handle" %})
                events #(app! call id "events" {"public_only" true})]
            (expect (string? id))
            (expect (document/valid-json? "session-services" "handle" watch) (pr-str watch))
            (let [answer (events)]
              (expect (document/valid-json? "session-services" "app_events_reply" answer) (pr-str answer))
              (expect (= [] (get answer "events")) (pr-str answer)))
            (expect (= "running" (get (known watch) "state")))
            (expect (= "ValueError"
                       (get-in (known (assoc watch "token" "stale")) ["__vis_file_error__" "kind"])))
            (let [cancelled (app! call id "watch" {})]
              (expect (true? (call "task_operation" {"operation" "cancel" "handle" cancelled})))
              (expect (= "cancelled" (get-in (waits cancelled) ["outcomes" 0 "state"]))))
            (expect (= [0] (get (waits watch) "pending")))
            (expect (= "ValueError"
                       (get-in (app! call id "events" {"timeout_ms" 100}) ["__vis_file_error__" "kind"])))
            (with-live-worker
              (fn [other]
                (expect (= "ValueError" (get-in (app! other id "events" {}) ["__vis_file_error__" "kind"])))
                (expect (= "ValueError" (get-in (other "task_operation" {"operation" "snapshot" "handle" watch})
                                                ["__vis_file_error__" "kind"])))))
            (let [patched (app! call id "patch" {"patch" {"ops" [{"op" "set" "node_id" "title" "text" "After"}]}})
                  second-watch (app! call id "watch" {"after_seq" (get patched "seq")})
                  mixed (call "task_wait" {"mode" "first" "handles" [second-watch watch] "timeout_ms" 0})
                  closed (app! call id "close" {"ending" {"reason" "completed" "summary" "Done"}})]
              (expect (document/valid-json? "session-services" "app_write_reply" patched) (pr-str patched))
              (expect (document/valid-json? "session-services" "task_wait_reply" mixed) (pr-str mixed))
              (expect (= 1 (get patched "seq")))
              (expect (= [1] (get mixed "done")))
              (expect (= [0] (get mixed "pending")))
              (expect (= "done" (get-in mixed ["outcomes" 0 "state"])))
              (expect (false? (get closed "is_open")))
              (expect (= "closed" (get-in (waits second-watch) ["outcomes" 0 "value" "readiness"])))
              (expect (false? (get (events) "is_open")))
              (let [closed-watch (app! call id "watch" {})]
                (expect (= "Done" (get-in (waits closed-watch) ["outcomes" 0 "value" "result" "summary"]))))
              (expect (false? (get (app! call id "patch" {"patch" {"ops" [{"op" "set" "node_id" "title" "text" "Denied"}]}})
                                   "is_open"))))))))
  (it "returns an attachment ID for local media and admits a URL without a host fetch"
      (with-live-worker
        (fn [call]
          (let [media #(call "view_media" {"operation" %1 "request" %2})
                b64 "iVBORw0KGgoAAAANSUhEUgAAAAEAAAABCAQAAAC1HAwCAAAAC0lEQVR42mP8/x8AAwMCAO+a0ioAAAAASUVORK5CYII="
                picture (media "picture" {"base64" b64})
                url "https://example.test/clip.mp4"]
            (expect (document/valid-json? "session-services" "view_media_reply" picture) (pr-str picture))
            (expect (string? (get picture "attachment_id")))
            (expect (= 1 (get-in picture ["fields" "width"])))
            (expect (= {"fields" {"media_type" "image/png"}}
                       (media "picture" {"base64" b64 "type_only" true})))
            (let [remote (media "media" {"kind" "video" "url" url})]
              (expect (= {"kind" "video" "url" url} (get remote "fields")))
              (expect (string? (get remote "attachment_id"))))
            (expect (= "ValueError" (get-in (media "media" {"kind" "video" "url" "file:///outside.mp4"})
                                            ["__vis_file_error__" "kind"])))
            (expect (map? (get (media "picture" {"path" "/etc/passwd"}) "__vis_file_error__"))))))))

(defdescribe
  worker-pid-lookup
  (it "skips a descendant that does not run the worker, as a jail launcher does"
      ;; The first descendant is a shell, like Bubblewrap below the jail launcher.
      (let [^java.util.List command ["sh" "-c" "sh -c 'sleep 30; :' & wait"]
            ^Process process (.start (ProcessBuilder. command))]
        (try
          (let [worker (loop [tries 0]
                         (let [found (with-open [stream (.descendants process)]
                                       (some #(when (str/ends-with?
                                                      (.orElse (.command (.info ^java.lang.ProcessHandle %)) "")
                                                      "/sleep")
                                                (.pid ^java.lang.ProcessHandle %))
                                             (vec (.toList stream))))]
                           (if (or found (< 200 tries)) found (do (Thread/sleep 10) (recur (inc tries))))))]
            (expect (some? worker) "The fixture did not start sleep.")
            (expect (= worker (#'process/worker-pid process "/bin/sleep"))))
          (finally
            (with-open [stream (.descendants process)]
              (run! #(.destroyForcibly ^java.lang.ProcessHandle %) (vec (.toList stream))))
            (.destroyForcibly process))))))

(defdescribe
  root-slots
  (it "keeps an explicit read-only root inside a writable parent"
      (let [^java.nio.file.Path parent
            (fs/absolutize "project")

            child
            (str (.resolve parent "library"))

            grants
            {:read-only-roots #{child} :write-roots [parent]}]

        (expect (= "read-only" (get (#'process/root-slot grants ["library_path" child]) "mode")))
        (expect (= "read-write"
                   (get (#'process/root-slot grants ["project_root_path" (str parent)]) "mode"))))))

(defdescribe
  network-request
  (it "uses the session proxy and does not grant a direct connection"
      (let [descriptor
            {"sandbox" {"network" {"session" "proxy"}}}

            base
            {:proxy-port 2345
             :worker-proxy-port 3456
             :proxy-token "example"
             :loopback-direct? true
             :inbound-ports [4567]}

            policy
            (#'process/launch-policy descriptor base)

            confinement
            (jail/runtime-policy policy)]

        (expect (= {:proxy 3456} (:network confinement)))
        (expect (empty? (:inbound confinement)))
        (expect (= {"http_proxy" "http://127.0.0.1:3456" "all_proxy" "http://127.0.0.1:3456"}
                   (select-keys (jail/proxy-env policy) ["http_proxy" "all_proxy"])))))
  (it "does not turn a host open-egress policy into a package worker grant"
      (doseq [mode ["none" "proxy" "policy"]]
        (let [descriptor {"sandbox" {"network" {"session" mode}} :runtime-dir "runtime"}
              base {:disabled? true :net-enabled? true :loopback-port 1234}
              policy (#'process/launch-policy descriptor base)
              confinement (jail/runtime-policy policy)]

          (expect (= :off (:network confinement)))
          (expect (empty? (:inbound confinement))))))
  (it "keeps a scoped proxy and grants direct loopback only in policy mode"
      (doseq [mode ["none" "proxy" "policy"]]
        (let [descriptor {"sandbox" {"network" {"session" mode}} :runtime-dir "runtime"}
              base {:net-enabled? true
                    :proxy-port 2345
                    :proxy-token "example"
                    :loopback-direct? true
                    :loopback-deny-ports [2345]
                    :ca-file "ca.pem"}
              policy (#'process/launch-policy descriptor base)]

          (expect (= (case mode
                       "none"
                       :off

                       "proxy"
                       {:proxy 2345}

                       "policy"
                       {:proxy 2345 :loopback? true :loopback-deny [2345]})
                     (:network (jail/runtime-policy policy))))
          (expect (= (not= "none" mode) (boolean (some #{"ca.pem"} (:allow-read policy)))))))))

(defdescribe
  session-worker
  (it "discovers both roles of a bundled package and registers its session adapter"
      (let [home
            (fs/create-temp-dir {:prefix "vis-boot-packages-"})

            dir
            (fs/path home "runtimes" "toy" "1.0.0")]

        (try (fs/create-dirs dir)
             (fs/copy-tree *root* dir {:replace-existing true})
             (spit (fs/file dir "vis-runtime.json")
                   (wire/json-str (-> toy/descriptor
                                      (assoc "roles" ["session" "extension"])
                                      (assoc-in ["commands" "package"] ["jre/bin/java"])
                                      (assoc-in ["commands" "extension"] ["jre/bin/java"])
                                      (assoc-in ["platforms" "windows-x64" "commands" "package"]
                                                ["ToyWorker.exe"])
                                      (assoc-in ["platforms" "windows-x64" "commands" "extension"]
                                                ["ToyWorker.exe"]))))
             (with-redefs [paths/vis-home (constantly (str home))]
               (#'activation/load-boot-catalog!)
               (expect (= ["session" "extension"] (get (packages/descriptor "toy") "roles")))
               (expect (= "toy"
                          (:id (runtime/descriptor (:adapter (activation/session-binding! "toy"
                                                                                          nil)))))))
             (finally (fs/delete-tree home)))))
  (it "resolves a registered session package and uses its tool and prompt text"
      (with-worker (fn [adapter environment context]
                     (expect (= "toy" (:id (runtime/descriptor adapter))))
                     (expect (runtime/probe adapter environment))
                     (expect (= "source" (:source-param (runtime/provider-tool adapter))))
                     (expect (= "Run one Toy block." (:description (runtime/provider-tool adapter))))
                     (expect (= "Use the Toy rules." (runtime/core-section adapter false)))
                     (expect (= "../capabilities.txt" (runtime/prompt-section adapter {} [])))
                     (expect (= "Live capabilities"
                                (runtime/prompt-section adapter environment [])))
                     (expect (= "formatted" (runtime/format-source adapter " format ")))
                     (expect (.exists (io/file (str (:scratch-dir context)) "scratch")))
                     (runtime/close! adapter environment)
                     (expect (not (.isAlive ^Process (:process context)))))))
  (it "starts the worker protocol deadline after the host launches the process"
      (let [spawn! package-process/spawn!]
        (with-redefs-fn {#'process/startup-ms 3000
                         #'package-process/spawn! (fn [& args]
                                                   (Thread/sleep 3100)
                                                   (apply spawn! args))}
          #(with-worker (fn [adapter environment _]
                          (expect (runtime/probe adapter environment)))))))
  (it "refuses a worker with a different protocol version"
      (let [marker (io/file *root* "mismatch")]
        (try (spit marker "")
             (let [adapter (adapter!)]
               (expect (= :runtime/protocol
                          (try (runtime/start! adapter {})
                               (catch clojure.lang.ExceptionInfo e (:type (ex-data e)))))))
             (finally (fs/delete marker)))))
  (it "evaluates a block, streams output and binds a data slot"
      (with-worker (fn [adapter environment context]
                     (let [seen
                           (atom [])

                           answer
                           (result adapter environment "hello" {:output-fn #(swap! seen conj %)})]

                       (expect (= {:stdout "hello" :value 42 :settled true}
                                  (select-keys answer [:stdout :value :settled])))
                       (expect (= [{"stream" "stdout" "data" "begin"}]
                                  (mapv #(dissoc % "event" "block") @seen))))
                     (runtime/bind-data! adapter context 'example "visible")
                     (expect (= "visible" (:value (result adapter environment "data")))))))
  (it "keeps block output above 64 KiB with whole characters"
      (with-worker (fn [adapter environment _]
                     (expect (= (apply str "begin" (repeat 16000 "żółw "))
                                (:stdout (result adapter environment "large-output")))))))
  (it "calls only the bound host tool and passes its result back to the same block"
      (with-worker
        (fn [adapter environment context]
          (let [calls (atom [])]
            (runtime/bind-tools! adapter
                                 context
                                 [{:id "greet"
                                   :handler (fn [payload]
                                              (swap! calls conj payload)
                                              "hello tool")
                                   :contract {}
                                   :summary "Say hello."}]
                                 [])
            (expect (= "" (:value (result adapter environment "unbound"))))
            (expect (= "" (:value (result adapter environment "wrong-call"))))
            (expect (= "hello tool" (:value (result adapter environment "tool"))))
            (expect (= [{"x" 7}] @calls))
            (runtime/bind-tools! adapter context [] ["greet"])
            (expect (= "" (:value (result adapter environment "unbound"))))
            (expect (= 1 (count @calls)))))))
  (it "normalizes each host result once and reports ambiguous keys as a tool fault"
      (with-worker
        (fn [adapter environment context]
          (let [value {:fixture-value {:item-name Double/POSITIVE_INFINITY
                                       "literal-key" [nil :fixture/ok]}}
                values (atom [])
                normalize wire/->wire]
            (runtime/bind-tools! adapter context [{:id "greet" :handler (constantly value)}] [])
            (with-redefs [wire/->wire (fn [x]
                                       (let [converted (normalize x)]
                                         (when (and (map? x) (or (contains? x :fixture-value)
                                                                 (contains? x "fixture_value")))
                                           (swap! values conj converted))
                                         converted))]
              (expect (nil? (:error (result adapter environment "tool"))))
              (expect (= [{"fixture_value" {"item_name" nil "literal-key" [nil "fixture/ok"]}}]
                         @values)))
            (runtime/bind-tools! adapter context
                                 [{:id "sample" :handler (constantly {:some-key 1 "some_key" 2})}]
                                 [])
            (expect (= "tool_failed" (:value (result adapter environment "tool-error"))))))))
  (it "passes only the admitted public contract and keeps typed host faults"
      (with-worker
        (fn [adapter environment context]
          (let [row {:id "sample"
                     :contract {"parameters" []}
                     :summary "Transport summary."
                     :handler (fn [_]
                                (throw (ex-info "A file argument is not valid."
                                                {:file/error-type "ValueError"})))}]
            (runtime/bind-tools! adapter
                                 context
                                 [(assoc row :public-contract {"description" "Public help."})]
                                 [])
            (expect (= "Public help." (:value (result adapter environment "public-contract"))))
            (expect (= "ValueError" (:value (result adapter environment "tool-error"))))
            (runtime/bind-tools! adapter context [row] [])
            (expect (= "" (:value (result adapter environment "public-contract"))))
            (runtime/bind-tools! adapter
                                 context
                                 [(assoc row
                                    :handler (fn [_]
                                               (throw (Exception. "Private detail."))))]
                                 [])
            (expect (= "tool_failed" (:value (result adapter environment "tool-error"))))))))
  (it "checks a block before sending eval to the worker"
      (with-worker
        (fn [_ environment _]
          (let [events
                (atom [])

                run!
                #(execution/run-block! environment
                                       %
                                       {:timeout-ms 10000
                                        :output-fn (fn [e]
                                                     (swap! events conj e))})

                refused
                (run! "invalid")]

            (expect (= ["Use a valid form."] (get-in refused [:error :data :problems])))
            (expect (empty? @events))
            (expect (not (contains? refused :snapshot)))
            (let [repaired (run! "repair")]
              (expect (= {:display-code "repair" :repaired-source "set" :auto-repaired true}
                         (select-keys repaired [:display-code :repaired-source :auto-repaired])))
              (expect (str/starts-with? (str (:stdout repaired))
                                        "Vis repaired this block before running it.\n"))
              (expect (nil? (:error repaired))))
            (expect (= "ChQe" (:value (run! "get"))))))))
  (it
    "restores opaque checkpoint bytes in a new worker"
    (with-worker
      (fn [adapter environment context]
        (expect (= {"runtime_id" "toy" "format_id" "toy/1" "format_version" 1}
                   (runtime/snapshot adapter)))
        (expect (:settled (result adapter environment "set")))
        (let [{:keys [source source-file values inventory omissions]}
              (runtime/capture adapter context)

              format
              (runtime/snapshot adapter)

              sid
              (random-uuid)

              generation
              "test-generation"

              other
              (environment! adapter)]

          (expect (= [10 20 30] (vec (get values "saved"))))
          (expect (= {"saved" "bytes"} inventory))
          (try (let [owner
                     (checkpoint/begin-snapshot! sid nil generation)

                     save
                     (checkpoint/publish!
                       sid
                       nil
                       generation
                       owner
                       (fn [f]
                         (f))
                       true
                       (constantly true)
                       (fn [prior]
                         (checkpoint/stage!
                           sid
                           prior
                           format
                           source-file
                           1024
                           (.getBytes ^String source "UTF-8")
                           (fn [dir previous _]
                             {"values" (update-vals values
                                                    #(checkpoint/stage-blob! dir previous 1024 %))
                              "inventory" inventory
                              "omissions" omissions})))
                       (fn []
                         nil))]

                 (expect (= :committed (:status save))))
               (runtime/restore! adapter (runtime/context other) sid)
               (expect (= "ChQe" (:value (result adapter other "get"))))
               (finally (runtime/close! adapter other)
                        (checkpoint/delete-tree! (checkpoint/snapshot-dir sid))))))))
  (it "accepts a checkpoint blob beyond the generic reply value limit"
      (when-not (fs/windows?)
        (with-worker (fn [adapter environment context]
                       (expect (:settled (result adapter environment "set-large")))
                       (let [raw (get-in (runtime/capture adapter context) [:values "saved"])]
                         (expect (= 1050000 (alength ^bytes raw)))
                         (expect (= 65 (aget ^bytes raw 1049999))))))))
  (it "waits for the eval reply and retains output from the cancel unwind"
      (when-not (fs/windows?)
        (with-worker
          (fn [adapter environment context]
            (let [ready
                  (promise)

                  worker
                  (cancellation/worker-future "test-graceful-cancel"
                                              #(result adapter
                                                       environment
                                                       "settle"
                                                       {:output-fn (fn [_]
                                                                     (deliver ready true))}))]

              (expect (true? (deref ready 5000 nil)))
              (runtime/cancel! adapter context false)
              (let [answer (deref worker 5000 nil)]
                (expect (:settled answer))
                (expect (= "begin unwind" (:stdout answer)))
                (expect (= :vis/interrupted (get-in answer [:error :type]))))
              (expect (not (.isAlive ^Process (:process context)))))))))
  (it "reports a worker deadline before the host deadline"
      (with-worker (fn [adapter environment _]
                     (let [answer (result adapter environment "worker-timeout")]
                       (expect (:timeout? answer))
                       (expect (= "partial" (:stdout answer)))
                       (expect (= "The block exceeded its time limit." (get-in answer [:error :message])))))))
  (it "kills and reaps a worker at the deadline"
      (with-worker (fn [adapter environment context]
                     (let [answer (result adapter environment "hang" {:timeout-ms 300})]
                       (expect (:timeout? answer))
                       (expect (= "begin" (:stdout answer)))
                       (expect (:error answer))
                       (expect (not (.isAlive ^Process (:process context))))))))
  (it "cancels the active block and reaps the worker before it returns"
      (with-worker (fn [adapter environment context]
                     (let [ready
                           (promise)

                           worker
                           (cancellation/worker-future "test-cancel"
                                                       #(result adapter
                                                                environment
                                                                "hang"
                                                                {:output-fn (fn [_]
                                                                              (deliver ready
                                                                                       true))}))]

                       (expect (true? (deref ready 5000 nil)))
                       (runtime/cancel! adapter context false)
                       (expect (= :vis/interrupted (get-in (deref worker 5000 nil) [:error :type])))
                       (expect (not (.isAlive ^Process (:process context))))))))
  (it "refuses invalid or over-limit frames and reports worker failure"
      (doseq [source ["crash" "garbage" "wrong-block" "large"]]
        (with-worker (fn [adapter environment context]
                       (let [answer (result adapter environment source)]
                         (expect (:error answer))
                         (expect (not (:timeout? answer)))
                         (expect (not (.isAlive ^Process (:process context)))))))))
  (it "evaluates a real package block through the session environment and execution gate"
      (with-environment
        (fn [environment]
          (let [answer (execution/run-block! environment "hello" {:timeout-ms 10000})]
            (expect (= "toy" (:runtime-id environment)))
            (expect (= "hello" (:stdout answer)))
            (expect (= 42 (:value answer)))
            (expect (nil? (:error answer))))))))

(defn- frame-stream
  ^com.blockether.vis.runtime.FrameReader [& frames]
  (com.blockether.vis.runtime.FrameReader.
   (java.io.ByteArrayInputStream. (.getBytes ^String (apply str (map #(str % "\n") frames))
                                             java.nio.charset.StandardCharsets/UTF_8))
   (int @#'process/frame-limit)))

(defn- padded-frame
  "Return the JSON object {\"x\" 1} padded with spaces to size bytes."
  [^long size]
  (str "{\"x\":" (apply str (repeat (- size 7) " ")) "1}"))

(defdescribe frame-reading
  (it "reads frames that cross the read chunk and keeps the next frame"
      (let [read! @#'process/read-frame!
            in (frame-stream (padded-frame 10000) "{\"y\":1}" "{\"z\":1}")]
        (expect (= {"x" 1} (read! in)))
        (expect (= {"y" 1} (read! in)))
        (expect (= {"z" 1} (read! in)))
        (expect (= :runtime/stopped
                   (try (read! in) (catch clojure.lang.ExceptionInfo e (:type (ex-data e))))))))
  (it "reads a frame of exactly the byte limit and refuses one byte more"
      (let [read! @#'process/read-frame!
            limit (long @#'process/frame-limit)]
        (expect (= {"x" 1} (read! (frame-stream (padded-frame limit)))))
        (expect (= :runtime/protocol
                   (try (read! (frame-stream (padded-frame (inc limit))))
                        (catch clojure.lang.ExceptionInfo e (:type (ex-data e)))))))))

(defdescribe state-request-deadline
             (it "gives sealed state more time by size without extending the transfer deadline"
                 (let [clock
                       (atom 0)

                       seal
                       {"seal" {"size" (* 16 1024 1024)}}]

                   (with-redefs-fn {#'util/now-ms (fn ^long []
                                                    @clock)
                                    #'process/request! (fn [_ _ _ _ timeout-ms _]
                                                         timeout-ms)}
                     (fn []
                       (let [request! (#'process/transfer-requests {} 120000)]
                         (expect (= 15000 (request! "state_chunk" {} nil)))
                         (expect (= 15000 (request! "migrate_state" {} nil)))
                         (expect (= 111000 (request! "migrate_state" seal nil)))
                         (expect (= 120000
                                    (request! "migrate_state"
                                              {"seal" {"size" checkpoint/migration-limit}}
                                              nil)))
                         (reset! clock 110000)
                         (expect (= 10000 (request! "restore_state" seal nil)))))))))

(def ^:private old-format {"runtime_id" "toy" "format_id" "old-toy" "format_version" 1})

(defn- old-revision!
  [sid value omissions]
  (get (checkpoint/stage! sid
                          nil
                          old-format
                          "helpers.old"
                          100
                          (util/utf8 value)
                          (fn [_ _ _]
                            {"inventory" {"value" "text"} "omissions" omissions}))
       "revision"))

(defdescribe
  checkpoint-migration
  (it
    "binds only the reviewed target after verifying the retained old artifact"
    (let [store
          (fs/file (fs/create-temp-dir {:prefix "vis-legacy-pin-"}))

          target
          (do (packages/register! *root*) (packages/descriptor "toy"))

          pin
          (str (get target "version") "/" (:digest target))

          archive
          (io/file store "original")

          raw
          (util/utf8 "old executable bytes")

          digest
          (util/sha256-hex raw)

          failure
          (fn [from to]
            (try (activation/reviewed-migration-binding! "toy" from to)
                 nil
                 (catch clojure.lang.ExceptionInfo e (:type (ex-data e)))))]

      (try
        (with-redefs [artifact/root (constantly store)]
          (spit archive "old executable bytes")
          (let [ref (artifact/claim! store "toy" digest archive)
                bind! #(activation/reviewed-migration-binding! "toy" % pin)]
            (artifact/pin! store ref)
            (artifact/release! store ref)
            (expect (= target (:package (bind! digest))))
            (expect (= target (:package (bind! (apply str (repeat 64 "0"))))))
            (expect (= :runtime-package-unavailable (failure "invalid" pin)))
            (expect (= :runtime-package-unavailable (failure digest (str "0.1.0/" (:digest target)))))
            (expect (= "old executable bytes" (slurp (:archive ref))))
            (spit (:archive ref) "tampered")
            (expect (= :runtime-package-unavailable (failure digest pin)))))
        (finally (fs/delete-tree store)))))
  (it "uses the verified manifest basename when formats already match"
      (with-worker
        (fn [adapter _ context]
          (let [sid
                (random-uuid)

                format
                (runtime/snapshot adapter)

                rev
                (get (checkpoint/stage! sid
                                        nil
                                        format
                                        "helpers.other"
                                        100
                                        (util/utf8 "same format")
                                        (fn [_ _ _]
                                          {"values" {}}))
                     "revision")

                catalog
                {"schema" 1 "epoch" 0 "live" rev}]

            (try (checkpoint/write-catalog! sid catalog)
                 (runtime/restore! adapter context sid)
                 (expect (= catalog (checkpoint/read-catalog sid)))
                 (finally (checkpoint/delete-tree! (checkpoint/snapshot-dir sid))))))))
  (it
    "migrates the live state and retained references once, without changing the old bytes"
    (with-worker
      (fn [adapter environment context]
        (let [sid
              (random-uuid)

              fork
              (random-uuid)]

          (try
            (let [first
                  (old-revision! sid "aGVsbG8=" {"missing" "Not saved."})

                  last
                  (old-revision! sid "d29ybGQ=" {})

                  old
                  (checkpoint/revision-dir sid first)

                  before
                  (slurp (io/file old "manifest.json"))]

              (checkpoint/write-catalog! sid
                                         {"schema" 1
                                          "epoch" 0
                                          "live" last
                                          "turns" {"first" first "last" last}
                                          "receipts" [{"revision" first}]})
              (let [owner (checkpoint/begin-snapshot! sid "old-run" "old-worker")]
                (runtime/restore! adapter context sid)
                (expect (= :unavailable
                           (:status (checkpoint/publish! sid
                                                         nil
                                                         "old-worker"
                                                         owner
                                                         (fn [f]
                                                           (f))
                                                         true
                                                         (constantly true)
                                                         (fn [_]
                                                           (throw (AssertionError.
                                                                    "Stale capture ran")))
                                                         (constantly nil))))))
              (let [catalog
                    (checkpoint/read-catalog sid)

                    format
                    (runtime/snapshot adapter)

                    migrated-first
                    (get-in catalog ["turns" "first"])]

                (expect (= 1 (get catalog "epoch")))
                (expect (= #{first last} (set (get catalog "migration_backups"))))
                (expect (= migrated-first (get-in catalog ["receipts" 0 "revision"])))
                (expect (= "restored:d29ybGQ=" (:stdout (result adapter environment "get"))))
                (runtime/restore! adapter context sid)
                (expect (= catalog (checkpoint/read-catalog sid)))
                (checkpoint/fork! sid fork [["first" "copy"]] false format)
                (runtime/restore! adapter context fork)
                (expect (= "restored:aGVsbG8=" (:stdout (result adapter environment "get"))))
                (expect (= {"missing" "Not saved."}
                           (get-in (checkpoint/read-state fork format "helpers.txt")
                                   [:manifest "omissions"])))
                (checkpoint/prune-turns! sid ["first" "last"] 1)
                (expect (= before (slurp (io/file old "manifest.json"))))
                (expect (= "aGVsbG8=" (slurp (io/file old "helpers.old"))))))
            (finally (doseq [id [sid fork]]
                       (checkpoint/delete-tree! (checkpoint/snapshot-dir id)))))))))
  (it "refuses an unknown old file and rolls back every staged revision"
      (with-worker
        (fn [adapter _ context]
          (let [sid (random-uuid)]
            (try
              (let [[first last] (sort [(old-revision! sid "aGVsbG8=" {})
                                        (old-revision! sid "d29ybGQ=" {})])
                    catalog {"schema" 1 "epoch" 0 "live" first "turns" {"other" last}}
                    extra (io/file (checkpoint/revision-dir sid last) "extra.bin")]

                (spit extra "keep this old artifact")
                (checkpoint/write-catalog! sid catalog)
                (expect (= "unknown_state_artifact"
                           (try (runtime/restore! adapter context sid)
                                nil
                                (catch clojure.lang.ExceptionInfo e
                                  (expect (= :runtime-state-migration (:type (ex-data e))))
                                  (:worker-code (ex-data (ex-cause e)))))))
                (expect (= catalog (checkpoint/read-catalog sid)))
                (expect (= #{first last}
                           (set (.list (io/file (checkpoint/snapshot-dir sid) "revisions")))))
                (expect (= "keep this old artifact" (slurp extra)))
                (expect (string? (:source (checkpoint/read-state sid old-format "helpers.old")))))
              (finally (checkpoint/delete-tree! (checkpoint/snapshot-dir sid))))))))
  (it "refuses a linked revision manifest before reading it"
      (when-not (fs/windows?)
        (with-worker
          (fn [adapter _ context]
            (let [sid
                  (random-uuid)

                  revision
                  (old-revision! sid "aGVsbG8=" {})

                  catalog
                  {"schema" 1 "epoch" 0 "live" revision}

                  manifest
                  (io/file (checkpoint/revision-dir sid revision) "manifest.json")

                  moved
                  (io/file (checkpoint/snapshot-dir sid) "old-manifest.json")]

              (try
                (checkpoint/write-catalog! sid catalog)
                (fs/move manifest moved)
                (fs/create-sym-link manifest moved)
                (expect (= :unknown-state-artifact
                           (try (runtime/restore! adapter context sid)
                                nil
                                (catch clojure.lang.ExceptionInfo e (:snapshot-error (ex-data e))))))
                (expect (= catalog (checkpoint/read-catalog sid)))
                (expect (= revision (get (wire/parse-json (slurp moved)) "revision")))
                (finally (checkpoint/delete-tree! (checkpoint/snapshot-dir sid))))))))))

(defn- publish-toy!
  [adapter context sid stage!]
  (let [generation "chunked-test"
        owner (checkpoint/begin-snapshot! sid nil generation)]
    (checkpoint/publish! sid nil generation owner (fn [f] (f)) true (constantly true)
                         (partial stage! adapter context sid) (fn [] nil))))

(defdescribe chunked-session
  (it "checks and evaluates a source of exactly four MiB"
      (when-not (fs/windows?)
        (with-worker
          (fn [adapter environment _]
            (let [source (.repeat "x" (* 4 1024 1024))]
              (expect (= 42 (:value (result adapter environment source)))))))))
  (it "captures source and value blobs above the old frame bounds"
      (when-not (fs/windows?)
        (with-worker
          (fn [adapter environment context]
            (let [sid (random-uuid)]
              (try
                (expect (:settled (result adapter environment "chunk-large")))
                (let [{:keys [status revision]} (publish-toy! adapter context sid @#'execution/stage!)
                      manifest (when revision (checkpoint/read-manifest sid revision (runtime/snapshot adapter)))]
                  (expect (= :committed status))
                  (expect (= (* 4 1024 1024) (get-in manifest ["source" "size"])))
                  (expect (= (* 128 1024 1024) (reduce + (map #(get % "size") (vals (get manifest "values")))))))
                (finally (checkpoint/delete-tree! (checkpoint/snapshot-dir sid)))))))))
  (it "restores verified large source and value blobs from a prior revision"
      (when-not (fs/windows?)
        (with-worker
          (fn [adapter environment context]
            (let [sid (random-uuid)
                  source (byte-array (* 4 1024 1024) (byte 120))
                  value (byte-array (* 16 1024 1024))]
              (try
                (let [save (publish-toy!
                             adapter context sid
                             (fn [adapter _ sid previous]
                               (checkpoint/stage! sid previous (runtime/snapshot adapter) "helpers.test"
                                                  (alength source) source
                                 (fn [dir prior _]
                                   {"values" {"saved" (checkpoint/stage-blob! dir prior (alength value) value)}
                                    "inventory" {"saved" "bytes"} "omissions" {}}))))]
                  (expect (= :committed (:status save))))
                (runtime/restore! adapter context sid)
                (expect (= 16777216 (:value (result adapter environment "chunk-restored"))))
                (finally (checkpoint/delete-tree! (checkpoint/snapshot-dir sid)))))))))
  (it "never publishes invalid chunks or an oversized archive directory"
      (when-not (fs/windows?)
        (doseq [kind ["missing" "reordered" "duplicate" "oversized" "directory"]]
          (with-worker
            (fn [adapter environment context]
              (let [sid (random-uuid)]
                (try
                  (let [before (publish-toy! adapter context sid @#'execution/stage!)]
                    (expect (= :committed (:status before)))
                    (expect (:settled (result adapter environment (str "chunk-" kind))))
                    (let [after (publish-toy! adapter context sid @#'execution/stage!)]
                      (expect (= :failed (:status after)) kind)
                      (expect (= (:revision before) (get (checkpoint/read-catalog sid) "live")) kind)))
                  (finally (checkpoint/delete-tree! (checkpoint/snapshot-dir sid)))))))))))
