(ns com.blockether.vis.internal.runtime.process-test
  (:require [babashka.fs :as fs]
            [clojure.java.io :as io]
            [com.blockether.svar.core :as svar]
            [com.blockether.vis.contract.wire :as wire]
            [com.blockether.vis.internal.loop.environment :as loop-env]
            [com.blockether.vis.internal.runtime.activation :as activation]
            [com.blockether.vis.internal.runtime.execution :as execution]
            [com.blockether.vis.internal.runtime.packages :as packages]
            [com.blockether.vis.internal.session.cancellation :as cancellation]
            [com.blockether.vis.internal.session.checkpoint :as checkpoint]
            [com.blockether.vis.internal.session.runtime :as runtime]
            [lazytest.core :refer [around around-each defdescribe expect it set-ns-context!]])
  (:import (java.util.spi ToolProvider)))

(set! *warn-on-reflection* true)

(def ^:dynamic ^:private *root* nil)

(def ^:private descriptor
  {"descriptor_version" 1
   "id" "toy"
   "version" "1.0.0"
   "display_name" "Toy"
   "language" "example"
   "protocol_version" 1
   "roles" ["session"]
   "commands" {"session" ["jre/bin/java" "-cp" "${runtime_dir}" "ToyWorker" "${control_socket}"
                          "${scratch_dir}" "${runtime_dir}"]}
   "sandbox" {"boot_read" ["."] "allocations" ["scratch"] "network" {"session" "none"}}
   "session" {"tool" {"name" "toy_block" "source_parameter" "source" "description" "tool.txt"}
              "state" {"format_id" "toy/1" "format_version" 1}
              "prompts" {"core" "core.txt" "capabilities" "capabilities.txt"}}})

(defn- jdk-tool!
  [name args]
  (let [^ToolProvider tool
        (.orElseThrow (ToolProvider/findFirst name))

        exit
        (.run tool System/out System/err ^"[Ljava.lang.String;" (into-array String args))]

    (when-not (zero? exit) (throw (ex-info (str name " failed") {:exit exit})))))

(defn- fixture!
  [dir]
  ;; Use this JVM's JDK. Copy only its base module into the package so no
  ;; link or boot path outside the package needs a jail grant.
  (jdk-tool! "jlink" ["--add-modules" "java.base" "--output" (str (io/file dir "jre"))])
  (jdk-tool! "javac" ["-d" (str dir) "test/resources/fixtures/runtime/ToyWorker.java"])
  (doseq [[path text] {"vis-runtime.json" (wire/json-str descriptor)
                       "tool.txt" "Run one Toy block."
                       "core.txt" "Use the Toy rules."
                       "capabilities.txt" "Static capabilities"}]
    (spit (io/file dir path) text :encoding "UTF-8")))

(set-ns-context! [(around [run]
                          (if (fs/windows?)
                            (run)
                            (let [dir (fs/create-temp-dir {:prefix "vis-session-package-"})]
                              (try (fixture! (fs/file dir))
                                   (binding [*root* (fs/file dir)]
                                     (run))
                                   (finally (fs/delete-tree dir))))))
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

(defdescribe
  session-worker
  (it "resolves a registered session package and uses its tool and prompt text"
      (when-not (fs/windows?)
        (with-worker (fn [adapter environment context]
                       (expect (= "toy" (:id (runtime/descriptor adapter))))
                       (expect (runtime/probe adapter environment))
                       (expect (= "source" (:source-param (runtime/provider-tool adapter))))
                       (expect (= "Use the Toy rules." (runtime/core-section adapter false)))
                       (expect (= "Live capabilities"
                                  (runtime/prompt-section adapter environment [])))
                       (expect (= "formatted" (runtime/format-source adapter " format ")))
                       (expect (.exists (io/file (str (:scratch-dir context)) "scratch")))
                       (runtime/close! adapter environment)
                       (expect (not (.isAlive ^Process (:process context))))))))
  (it "refuses a worker with a different protocol version"
      (when-not (fs/windows?)
        (let [adapter
              (adapter!)

              marker
              (io/file *root* "mismatch")]

          (try (spit marker "")
               (expect (= :runtime/protocol
                          (try (runtime/start! adapter {})
                               (catch clojure.lang.ExceptionInfo e (:type (ex-data e))))))
               (finally (fs/delete marker))))))
  (it "evaluates a block, streams output and binds a data slot"
      (when-not (fs/windows?)
        (with-worker
          (fn [adapter environment context]
            (let [seen
                  (atom [])

                  answer
                  (result adapter environment "hello" {:output-fn #(swap! seen conj %)})]

              (expect (= {:stdout "hello" :value 42 :settled true}
                         (select-keys answer [:stdout :value :settled])))
              (expect (= [{"stream" "stdout" "data" "begin"}]
                         (mapv #(dissoc % "event" "block") @seen))))
            (runtime/bind-data! adapter context 'example "visible")
            (expect (= "visible" (:value (result adapter environment "data"))))))))
  (it "calls only the bound host tool and passes its result back to the same block"
      (when-not (fs/windows?)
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
              (expect (= 1 (count @calls))))))))
  (it
    "returns source diagnostics and restores opaque checkpoint bytes in a new worker"
    (when-not (fs/windows?)
      (with-worker
        (fn [adapter environment context]
          (expect (= "Use a valid form." (runtime/check-source adapter environment "invalid")))
          (expect (nil? (runtime/check-source adapter environment "valid")))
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
                          (checkpoint/delete-tree! (checkpoint/snapshot-dir sid)))))))))
  (it "kills and reaps a worker at the deadline"
      (when-not (fs/windows?)
        (with-worker (fn [adapter environment context]
                       (let [answer (result adapter environment "hang" {:timeout-ms 300})]
                         (expect (:timeout? answer))
                         (expect (= "begin" (:stdout answer)))
                         (expect (:error answer))
                         (expect (not (.isAlive ^Process (:process context)))))))))
  (it "cancels the active block and reaps the worker before it returns"
      (when-not (fs/windows?)
        (with-worker
          (fn [adapter environment context]
            (let [ready
                  (promise)

                  worker
                  (cancellation/worker-future "test-cancel"
                                              #(result adapter
                                                       environment
                                                       "hang"
                                                       {:output-fn (fn [_]
                                                                     (deliver ready true))}))]

              (expect (true? (deref ready 5000 nil)))
              (runtime/cancel! adapter context false)
              (expect (= :vis/interrupted (get-in (deref worker 5000 nil) [:error :type])))
              (expect (not (.isAlive ^Process (:process context)))))))))
  (it "refuses invalid or over-limit frames and reports worker failure"
      (when-not (fs/windows?)
        (doseq [source ["crash" "garbage" "wrong-block" "large"]]
          (with-worker (fn [adapter environment context]
                         (let [answer (result adapter environment source)]
                           (expect (:error answer))
                           (expect (not (:timeout? answer)))
                           (expect (not (.isAlive ^Process (:process context))))))))))
  (it "evaluates a real package block through the session environment and execution gate"
      (when-not (fs/windows?)
        (let [router (svar/make-router [{:id :lmstudio
                                         :api-key "test"
                                         :base-url "http://127.0.0.1:1234/v1"
                                         :models [{:name "model"}]}])]
          (packages/register! *root*)
          (let [environment (loop-env/create-environment router {:db :memory :runtime-id "toy"})]
            (try (let [answer (execution/run-block! environment "hello" {:timeout-ms 10000})]
                   (expect (= "toy" (:runtime-id environment)))
                   (expect (= "hello" (:stdout answer)))
                   (expect (= 42 (:value answer)))
                   (expect (nil? (:error answer))))
                 (finally (loop-env/dispose-environment! environment)
                          (checkpoint/delete-tree! (checkpoint/snapshot-dir (:session-id
                                                                              environment))))))))))
