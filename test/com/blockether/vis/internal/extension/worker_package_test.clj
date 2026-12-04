(ns com.blockether.vis.internal.extension.worker-package-test
  (:require [babashka.fs :as fs]
            [clojure.java.io :as io]
            [com.blockether.vis.contract.wire :as wire]
            [com.blockether.vis.internal.config.core :as config]
            [com.blockether.vis.internal.extension.install :as install]
            [com.blockether.vis.internal.extension.package-catalog :as catalog]
            [com.blockether.vis.internal.extension.worker :as worker]
            [com.blockether.vis.internal.paths :as paths]
            [com.blockether.vis.internal.runtime.packages :as packages]
            [com.blockether.vis.internal.runtime.process-package-test :as fixture]
            [com.blockether.vis.internal.runtime.toy-fixture :as toy]
            [lazytest.core :refer [defdescribe expect it]])
  (:import [java.net InetAddress ServerSocket]
           [java.nio.file Files]))

(set! *warn-on-reflection* true)

(def ^:private runtime-id "python")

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
  (let [file (io/file root "vis-extension.json")]
    (spit file
          (wire/json-str (assoc (wire/parse-json (slurp file))
                           "implementations" {runtime-id "greeter.py"}))))
  root)

(defn- install!
  [root id source version]
  (let [destination
        (io/file root "extensions")

        pointer
        (.toPath (io/file destination ".runtimes" id "package-greeter" "current"))

        seen
        (atom [])

        prior
        (when (Files/isSymbolicLink pointer) (str (Files/readSymbolicLink pointer)))

        tool!
        packages/tool!

        result
        (with-redefs [packages/tool! (fn [id op data options]
                                       (expect (= prior
                                                  (when (Files/isSymbolicLink pointer)
                                                    (str (Files/readSymbolicLink pointer)))))
                                       (swap! seen conj op)
                                       (tool! id op data options))]
          (install/install!
            {:source (str source) :directory destination :scope :project :runtime id :trust true}))]

    (expect (= [:inspect :files :prepare] @seen))
    (expect (= version (str (Files/readSymbolicLink pointer))))
    (expect (true? (get (install/approved-install id (first (install/installed id destination)))
                        "trust")))
    result))

(defdescribe
  extension-worker-package
  (it
    "calls the declared tool in a confined interpreter and reaps it on stop"
    (when-not (fs/windows?)
      (let [root
            (.getCanonicalFile (fs/file (fs/create-temp-dir {:prefix "vis-extension-runtime-"})))

            pool
            (worker/pool)

            env
            {:runtime-id runtime-id}]

        (try
          (binding [packages/*registry* (atom {})]
            (with-redefs [paths/extension-approvals-dir (constantly (str (io/file root
                                                                                  "receipts")))]
              (stage-runtime! (io/file root "runtimes"))
              (let [package (stage-extension! (io/file root "source"))
                    installed (install! root runtime-id package "1.0.0")
                    receipt (install/approved-install runtime-id installed)
                    entry (worker/register! pool
                                            {:scope :test
                                             :package-root (get installed "path")
                                             :environment env
                                             :approved-install? (boolean receipt)
                                             :timeout-ms 5000})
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
                (expect (empty? @pool)))))
          (finally (worker/close! pool) (fs/delete-tree root)))))))

(defdescribe
  third-runtime-install
  (it
    "installs and loads a third runtime and rejects changes without a new approval"
    (when-not (fs/windows?)
      (let [root
            (.getCanonicalFile (fs/file (fs/create-temp-dir {:prefix "vis-toy-install-"})))

            source
            (io/file root "source")

            store
            (io/file root "runtimes")

            destination
            (io/file root "extensions")

            scope
            (io/file destination ".runtimes/toy/package-greeter")

            pointer
            (.toPath (io/file scope "current"))

            manifest
            (io/file source "vis-extension.json")

            code
            (io/file source "greet.txt")

            env
            {:runtime-id "toy" :extension/package-scope :toy-test}]

        (try
          (binding [packages/*registry* (atom {})]
            (with-redefs [paths/extension-approvals-dir (constantly (str (io/file root "receipts")))
                          config/extension-package-scopes (constantly [{:scope "project"
                                                                        :directory destination}])]

              (toy/install-extension! (io/file store "toy/1.0.0"))
              (packages/discover! store)
              (io/make-parents manifest)
              (let [contract
                    (-> (wire/parse-json
                          (slurp
                            "test/resources/fixtures/runtime/package-greeter/vis-extension.json"))
                        (assoc "implementations" {"toy" "greet.txt"}))
                    opts {:source (str source)
                          :directory destination
                          :scope :project
                          :runtime "toy"
                          :trust true}]

                (spit manifest (wire/json-str contract))
                (spit code "Hello, Ada!")
                (let [installed (install! root "toy" source "1.0.0")
                      snapshot (io/file (get installed "path"))
                      receipt (install/approved-install "toy" installed)
                      [spec] (catalog/session-extensions env)
                      [tool] (get-in spec [:ext/engine :ext.engine/symbols])]

                  (expect (string? (get receipt "approved_by")))
                  (expect (= [] (get receipt "grants")))
                  (expect (= [(str snapshot)] (mapv :path (:ext/grants spec))))
                  (expect (= "Hello, Ada!" (:result ((:ext.symbol/fn tool) env "Ada"))))
                  (spit (io/file snapshot "greet.txt") "Not the approved bytes.")
                  (expect (nil? (install/approved-install "toy" installed)))
                  (expect (empty? (catalog/session-extensions env)))
                  (spit (io/file snapshot "greet.txt") "Hello, Ada!")
                  ;; A copy of the receipt next to the files is not installer approval.
                  (fs/delete-tree (paths/extension-approvals-dir))
                  (spit (io/file snapshot "receipt-copy.json") (wire/json-str receipt))
                  (expect (empty? (catalog/session-extensions env)))
                  (Files/delete (.toPath (io/file snapshot "receipt-copy.json")))
                  ;; Explicitly approve an old, unsigned snapshot only after rechecking it.
                  (expect (= "1.0.0" (get (install/install! opts) "version")))
                  (expect (install/approved-install "toy" installed)))
                (spit manifest (wire/json-str (assoc contract "version" "1.0.1")))
                (spit code "refuse")
                (expect (try (install/install! opts)
                             false
                             (catch clojure.lang.ExceptionInfo e (:vis/user-error (ex-data e)))))
                (expect (= "1.0.0" (str (Files/readSymbolicLink pointer))))
                (expect (not (.exists (io/file scope "1.0.1")))))))
          (finally (catalog/stop! env) (fs/delete-tree root)))))))
