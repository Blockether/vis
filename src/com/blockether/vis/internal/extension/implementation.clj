(ns com.blockether.vis.internal.extension.implementation
  "Read package contracts and select an implementation without loading it."
  (:require [charred.api :as json]
            [clojure.java.io :as io]
            [com.blockether.vis.contract.document :as document]
            [com.blockether.vis.contract.wire :as wire]
            [com.blockether.vis.internal.session.runtime :as runtime])
  (:import [java.io File InputStream]
           [java.nio ByteBuffer]
           [java.nio.charset StandardCharsets]
           [java.nio.file Files LinkOption Path]))

(set! *warn-on-reflection* true)

(def ^:private no-follow (into-array LinkOption [LinkOption/NOFOLLOW_LINKS]))

(defn refuse!
  [message data]
  (throw (ex-info message (assoc data :vis/user-error true))))

(defn check-runtime!
  [id]
  (try (runtime/require-available! id)
       (catch clojure.lang.ExceptionInfo e
         (refuse! (str "Runtime " (wire/json-str id) " is not available in this gateway.") (ex-data e)))))

(defn regular-file!
  "Return a regular file. Do not follow links inside the package."
  ^File [^File root path message]
  (let [^Path base (.toPath root)
        ^Path file (.resolve base ^String path)]
    (when-not (and (.startsWith (.normalize file) base)
                   (Files/isRegularFile file no-follow)
                   (= (.normalize file) (.toRealPath file (make-array LinkOption 0))))
      (refuse! message {:entry path}))
    (.toFile file)))

(defn- read-contract!
  [^File project]
  (let [file (regular-file! project "vis-extension.json" "Add a regular vis-extension.json file to the project.")]
    (with-open [^InputStream in (io/input-stream file)]
      (let [bytes (.readNBytes in (inc (* 128 1024)))]
        (when (> (alength bytes) (* 128 1024))
          (refuse! "vis-extension.json exceeds 128 KiB." {}))
        (try (let [decoder (.newDecoder StandardCharsets/UTF_8)]
               (json/read-json (str (.decode decoder (ByteBuffer/wrap bytes)))))
             (catch Exception _ (refuse! "vis-extension.json is not valid UTF-8 JSON." {})))))))

(defn select!
  "Read the contract and check the requested entry only. Never select another runtime."
  [directory id]
  (check-runtime! id)
  (let [project (.getCanonicalFile (io/file directory))
        contract (read-contract! project)
        implementation (get-in contract ["implementations" id])]
    (when-not implementation
      (refuse! (str "The package has no " id " implementation.") {:runtime-id id}))
    (when-not (try (document/valid? "extension" contract)
                   (catch StackOverflowError _ false))
      (refuse! "vis-extension.json does not match the extension schema." {}))
    {:contract contract
     :implementation implementation
     :entry (regular-file! project (get implementation "entry")
                           (str "The package has no " id " entry at " (get implementation "entry") "."))}))
