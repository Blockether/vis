(ns com.blockether.vis.internal.sandbox.owner-recovery-test
  (:require [clojure.java.io :as io]
            [com.blockether.vis.internal.sandbox.jail-native :as jail-native]
            [com.blockether.vis.internal.sandbox.egress-proxy :as ep]
            [com.blockether.vis.internal.sandbox.gateway :as gs]
            [com.blockether.vis.internal.sandbox.jail :as jail]
            [lazytest.core :refer [around-each defdescribe expect it set-ns-context! throws?]])
  (:import (com.blockether.vis.jail JailException)
           (java.io File IOException)
           (java.lang ProcessHandle)
           (java.nio.file Files)
           (java.nio.file.attribute FileAttribute)))

(def ^:dynamic ^:private *root* nil)

(set-ns-context!
  [(around-each [run]
     (binding [*root* (.toFile (Files/createTempDirectory "vis-owner-recovery" (make-array FileAttribute 0)))]
       (try (with-redefs-fn {#'jail/owners-dir (constantly (io/file *root* "owners"))
                            #'jail/run-owner (atom nil)
                            #'gs/live-ports-dir (constantly (io/file *root* "ports"))
                            #'gs/proxy-state (atom nil)
                            #'gs/front-doors (atom nil)
                            #'gs/extra-reserved-ports (atom #{})
                            #'gs/registry (atom {})
                            #'jail-native/verify-library! (constantly nil)}
              run)
            (finally (doseq [file (reverse (file-seq *root*))]
                       (io/delete-file file true))))))])

(defn- record!
  [dirname owner data]
  (let [file (io/file *root* dirname owner)]
    (io/make-parents file)
    (spit file data)
    file))

(def ^:private ended "1-1")

(defdescribe claim-before-spawn
  (it "refuses a confined spawn when the owner record cannot be written"
    (let [spawned? (atom false)
          ^File dir (#'jail/owners-dir)]
      (spit dir "not a directory")
      (with-redefs [jail-native/jailed? (constantly false)
                    jail-native/spawn-process! (fn [& _] (reset! spawned? true) nil)]
        (expect (throws? IOException #(jail/spawn! ["unused"] nil {} {:environment {}})))
        (expect (not @spawned?))
        (expect (nil? @@#'jail/run-owner)))
      (io/delete-file dir)
      (expect (.isFile (io/file dir (jail/claim-owner!)))))))

(defdescribe sweep-keeps-discovery
  (it "keeps the record until a later sweep removes the remaining socket directory"
    (let [root (io/file *root* "task")
          leftover (doto (io/file root (str "vis-" ended "@fixture")) (.mkdirs))
          ^File record (record! "owners" ended (str root))]
      (with-redefs [jail-native/end-confined-processes! (constantly 0)]
        (expect (zero? (jail/start-owner-run!)))
        (expect (.isFile record)))
      (with-redefs [jail-native/end-confined-processes! (fn [_ _] (io/delete-file leftover) 0)]
        (expect (zero? (jail/start-owner-run!)))
        (expect (not (.exists record))))))
  (it "keeps the record when a scan fails and continues with the other owner"
    (let [records {ended (record! "owners" ended (str (io/file *root* "task")))
                   "1-2" (record! "owners" "1-2" (str (io/file *root* "task")))}
          scans (atom [])]
      (with-redefs [jail-native/end-confined-processes!
                    (fn [owner _]
                      (when (= 1 (count (swap! scans conj owner)))
                        (throw (JailException. "Incomplete scan" {"errno" 35})))
                      1)]
        (expect (= 1 (jail/start-owner-run!)))
        (expect (= (set (keys records)) (set @scans)))
        (let [[failed completed] @scans]
          (expect (.isFile ^File (records failed)))
          (expect (not (.exists ^File (records completed))))
          (expect (= 1 (jail/start-owner-run!)))
          (expect (not (.exists ^File (records failed))))))))
  (it "keeps an unreadable record instead of sweeping the default root"
    (let [^File record (record! "owners" ended (str (io/file *root* "task")))
          slurp-file slurp
          sweeps (atom [])]
      (with-redefs [slurp (fn [file] (if (= file record)
                                     (throw (IOException. "fixture read failure"))
                                     (slurp-file file)))
                    jail-native/end-confined-processes! (fn [& args] (swap! sweeps conj args) 0)]
        (expect (zero? (jail/start-owner-run!)))
        (expect (.isFile record))
        (expect (empty? @sweeps)))))
  (it "neither sweeps a live process with unknown start time nor removes its record"
    (let [self (#'jail/process-owner (ProcessHandle/current))
          ^File record (record! "owners" self "")
          swept (atom [])]
      (reset! @#'jail/run-owner ended)
      (with-redefs-fn {#'jail/process-owner (constantly nil)
                       #'jail-native/end-confined-processes! (fn [owner _] (swap! swept conj owner) 0)}
        (fn []
          (expect (zero? (jail/start-owner-run!)))
          (expect (.isFile record))
          (expect (empty? @swept)))))))

(defdescribe reserves-live-ports
  (it "includes the readable ports of a live process with unknown start time"
    (let [self (#'jail/process-owner (ProcessHandle/current))
          ^File record (record! "ports" self "[4711]")]
      (reset! @#'jail/run-owner ended)
      (with-redefs-fn {#'jail/process-owner (constantly nil)}
        (fn []
          (expect (= #{4711} (#'gs/other-process-ports)))
          (expect (.isFile record))))))
  (it "publishes the shared proxy port before it begins serving"
    (let [observed (atom nil)
          owner (jail/claim-owner!)
          file (io/file *root* "ports" owner)]
      (with-redefs [ep/start! (fn [{:keys [^java.net.ServerSocket server]}]
                                (reset! observed (when (.isFile ^File file) (slurp file)))
                                {:port (if server (.getLocalPort server) 4711)
                                 :stop! #(when server (.close server))})]
        (try (let [port (gs/ensure-proxy!)]
               (expect (= (pr-str [port]) @observed)))
             (finally (when-let [stop! (:stop! @@#'gs/proxy-state)] (stop!)))))))
  (it "does not start serving when the live-ports journal is unwritable"
    (let [started? (atom false)]
      (spit (#'gs/live-ports-dir) "not a directory")
      (with-redefs [ep/start! (fn [_] (reset! started? true) {:port 4711})]
        (expect (throws? IOException gs/ensure-proxy!))
        (expect (not @started?))
        (expect (nil? (gs/proxy-port))))))
  (it "denies a newly published peer port even with an older policy value"
    (let [self (#'jail/process-owner (ProcessHandle/current))]
      (reset! @#'jail/run-owner ended)
      (gs/register-session! "fixture" (constantly {}))
      (let [policy (gs/resolve-policy "fixture")]
        (record! "ports" self "[4711]")
        (expect (:blocked (ep/safe-upstream-address "127.0.0.1" 4711 policy)))))))
