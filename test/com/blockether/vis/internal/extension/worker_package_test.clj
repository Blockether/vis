(ns com.blockether.vis.internal.extension.worker-package-test
  (:require [babashka.fs :as fs]
            [clojure.java.io :as io]
            [com.blockether.vis.contract.wire :as wire]
            [com.blockether.vis.internal.extension.worker :as worker]
            [com.blockether.vis.internal.runtime.packages :as packages]
            [com.blockether.vis.internal.runtime.process-package-test :as fixture]
            [lazytest.core :refer [defdescribe expect it]])
  (:import [java.net InetAddress ServerSocket]))

(set! *warn-on-reflection* true)

(def ^:private runtime-id "n6-package")

(defn- stage-runtime!
  [store]
  (let [manifest
        (wire/parse-json (slurp (io/resource "vis-session-package/vis-runtime.json")))

        root
        (io/file store runtime-id (get manifest "version"))]

    (fs/create-dirs root)
    (fixture/stage! root)
    (spit (io/file root "vis-runtime.json") (wire/json-str (assoc manifest "id" runtime-id)))
    (packages/discover! store)))

(defn- stage-extension!
  [root]
  (fs/create-dirs root)
  (doseq [name ["vis-extension.json" "greeter.py"]]
    (io/copy (io/file "test/resources/fixtures/runtime/package-greeter" name) (io/file root name)))
  root)

(defdescribe
  extension-worker-package
  (it
    "calls the declared tool in a confined interpreter and reaps it on stop"
    (when-not (fs/windows?)
      (let [root
            (fs/file (fs/create-temp-dir {:prefix "vis-extension-runtime-"}))

            pool
            (worker/pool)

            env
            {:runtime-id runtime-id}]

        (try (binding [packages/*registry* (atom {})]
               (stage-runtime! (io/file root "runtimes"))
               (let [package (stage-extension! (io/file root "snapshot"))
                     entry (worker/register!
                             pool
                             {:scope :test :package-root package :environment env :timeout-ms 5000})
                     ^Process process (:process @(:worker entry))
                     [tool] (get-in entry [:spec :ext/engine :ext.engine/symbols])
                     call! (partial (:ext.symbol/fn tool) env)]

                 (expect (= 'greet (:ext.symbol/symbol tool)))
                 (expect (= "Hello, Ada!" (:result (call! "Ada"))))
                 (expect (= "Hello, Ada." (:result (call! "Ada" {"suffix" "."}))))
                 (expect (= ::worker/invalid-result
                            (try (call! "bad-result")
                                 (catch clojure.lang.ExceptionInfo error (:type (ex-data error))))))
                 (expect (= ::worker/unknown-tool
                            (try (worker/invoke! entry env "hidden" [])
                                 (catch clojure.lang.ExceptionInfo error (:type (ex-data error))))))
                 (with-open [listener (ServerSocket. 0 1 (InetAddress/getByName "127.0.0.1"))]
                   (expect (= "Hello, Ada!"
                              (:result (call! "Ada" {"probe_port" (.getLocalPort listener)})))))
                 (expect (.isAlive process))
                 (worker/stop-scope! pool :test)
                 (expect (not (.isAlive process)))
                 (expect (empty? @pool))))
             (finally (worker/close! pool) (fs/delete-tree root)))))))
