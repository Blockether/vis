(ns com.blockether.vis.runtime-fixture
  "Files from `bin/stage-runtime-packages --fixtures target/runtime-fixtures`."
  (:require [charred.api :as json]
            [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.java.shell :as shell]
            [clojure.string :as str]
            [com.blockether.vis.internal.runtime.packages :as packages]
            [com.blockether.vis.internal.runtime.process :as process])
  (:import [java.io File]))

(def ^:private directory (io/file "target/runtime-fixtures"))

(defn- find-archive ^File [dir id]
  (let [file (io/file dir id "package.tar.gz")]
    (when (.isFile file) file)))

(defn- find-source-file ^File [dir id name]
  (let [file (io/file dir id "source" name)]
    (when-not (.isFile file)
      (throw (ex-info "Run bin/stage-runtime-packages --fixtures target/runtime-fixtures."
                      {:file (str file)})))
    file))

(defn archive ^File [id] (find-archive directory id))

(defn source-file ^File [id name] (find-source-file directory id name))

(defn for-source
  "Find the one staged package whose checkout supplies this test input."
  [path]
  (let [matches (for [dir (.listFiles directory)
                      :let [id (.getName ^File dir)
                            source (io/file dir "source" path)
                            archive (archive id)]
                      :when (and (.isFile source) archive)]

                  {:id id :source source :archive archive})]
    (when (next matches)
      (throw (ex-info "More than one staged package supplies the test input." {:path path})))
    (first matches)))

(defn- acceptance-source
  [dir]
  (let [source
        (io/file dir "source")

        manifest
        (io/file source "vis-runtime.json")]

    (when (and (.isDirectory (io/file source "fixtures" "vis-acceptance"))
               (.isFile manifest)
               (.isFile (io/file dir "package.tar.gz")))
      (let [descriptor (json/read-json (slurp manifest))]
        (when-not (= (.getName ^File dir) (get descriptor "id"))
          (throw (ex-info "The staged package ID does not match its descriptor."
                          {:directory (str dir)})))
        descriptor))))

(def ^:private acceptance
  (delay (let [found (keep acceptance-source (.listFiles ^File directory))]
           (when (next found)
             (throw (ex-info "Stage only one package with these acceptance fixtures." {})))
           (first found))))

(defn pinned-descriptor
  "Return the descriptor of the staged runtime with these acceptance fixtures."
  []
  @acceptance)

(defn pinned-id [] (get (pinned-descriptor) "id"))

(defn pinned-archive
  []
  (some-> (pinned-id)
          archive))

(defn pinned-source [path] (source-file (pinned-id) path))

(defn acceptance-file
  "Resolve an acceptance input from the same pin as the worker under test."
  ^File [path]
  (let [file (io/file directory (pinned-id) "source" "fixtures" "vis-acceptance" path)]
    (when-not (.exists file)
      (throw (ex-info "The staged checkout does not have the acceptance input."
                      {:file (str file)})))
    file))

(defn source-text
  "Read guest source. Replace named fields with caller-supplied source forms."
  ([path] (slurp (acceptance-file path) :encoding "UTF-8"))
  ([path forms]
   (str/replace (source-text path) #"\{\{([a-z0-9-]+)\}\}"
                (fn [[_ key]]
                  (if (contains? forms key)
                    (str (get forms key))
                    (throw (ex-info "No source form for the fixture field." {:path path :key key})))))))

(defn extension-fixture ^File [name] (acceptance-file (str "extensions/" name)))

(defn extension-paths [] (edn/read-string (slurp (acceptance-file "extension-paths.edn"))))

(defn extension-entry
  "Read the runtime's implementation path from the fixture declaration."
  [root]
  (let [declaration
        (json/read-json (slurp (io/file root "vis-extension.json")))

        locator
        (get-in declaration ["implementations" (pinned-id)])]

    (first (.split ^String locator "#" 2))))

(defn required? [] (= "1" (System/getenv "VIS_REQUIRE_PINNED_RUNTIME_E2E")))

(defn unpack!
  "Extract a staged test package into a private directory."
  [archive ^File dir]
  (.mkdirs dir)
  (let [{:keys [exit err]} (shell/sh "tar" "-xzf" (str archive) "-C" (str dir))]
    (when-not (zero? (long exit))
      (throw (ex-info "Cannot unpack the staged runtime." {:error err}))))
  dir)

(defn package-adapter!
  "Unpack and register a staged session package in the caller's test registry."
  [archive dir]
  (process/make-adapter (packages/register! (unpack! archive dir))))
