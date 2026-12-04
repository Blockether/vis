(ns com.blockether.vis.internal.extension.implementation-test
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [com.blockether.vis.internal.extension.implementation :as implementation]
            [com.blockether.vis.internal.session.checkpoint :as checkpoint]
            [lazytest.core :refer [defdescribe expect it]])
  (:import [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]))

(defdescribe package-declaration
  (it "names the required file and does not read code in its place"
      (let [source (.getCanonicalFile (io/file "test/resources/extensions/babashka-v2/babashka"))]
        (expect (try (implementation/read-source! source) false
                     (catch Exception t (str/includes? (ex-message t) "Add a regular vis-extension.json"))))))
  (it "rejects malformed or oversized JSON"
      (let [root (.getCanonicalFile (.toFile (Files/createTempDirectory "vis-declaration-"
                                                                      (make-array FileAttribute 0))))
            manifest (io/file root "vis-extension.json")]
        (try (doseq [[data error] [["{" "not valid UTF-8 JSON"]
                                  [(apply str (repeat (inc (* 128 1024)) \space)) "exceeds 128 KiB"]]]
               (spit manifest data)
               (expect (try (implementation/read-source! root) false
                            (catch Exception t (str/includes? (ex-message t) error)))))
             (finally (checkpoint/delete-tree! root))))))
