(ns com.blockether.vis.internal.extension.legacy-store
  "Read old package links and remember the scopes that have moved to package workers."
  (:require [charred.api :as json]
            [clojure.java.io :as io]
            [com.blockether.vis.contract.document :as document]
            [com.blockether.vis.contract.wire :as wire]
            [com.blockether.vis.internal.paths :as paths]
            [com.blockether.vis.internal.util :as util])
  (:import [java.io File IOException InputStream]
           [java.nio.charset StandardCharsets]
           [java.nio.file Files LinkOption OpenOption Path]))

(set! *warn-on-reflection* true)

(def ^:private no-follow (into-array LinkOption [LinkOption/NOFOLLOW_LINKS]))

(def ^:private follow (make-array LinkOption 0))

(defn- read-object
  [^Path path ^long limit]
  (when (Files/isRegularFile path no-follow)
    (try (with-open [^InputStream in (Files/newInputStream
                                       path
                                       (into-array OpenOption [LinkOption/NOFOLLOW_LINKS]))]
           (let [data (.readNBytes in (int (inc limit)))]
             (when (<= (alength data) limit)
               (let [value (json/read-json (String. data StandardCharsets/UTF_8))]
                 (when (map? value) value)))))
         (catch Exception _ nil))))

(defn- marker-name
  [directory name]
  (str (util/sha256-hex (util/canonical-json [(.getCanonicalPath (io/file directory)) name]))
       ".migration"))

(defn migration
  "The host record of a completed cutover, even after the package is removed."
  [directory name]
  (let [root (.toPath (io/file (paths/extension-approvals-dir)))]
    (try (when (and (Files/isDirectory root no-follow) (= root (.toRealPath root follow)))
           (read-object (.resolve root ^String (marker-name directory name)) 4096))
         (catch IOException _ nil))))

(defn mark!
  "Publish the cutover atomically. Keep the legacy files for inspection."
  [directory name id project-path]
  (let [root
        (paths/ensure-extension-approvals-dir!)

        target
        (.resolve root ^String (marker-name directory name))]

    (when (Files/exists target no-follow)
      (throw (ex-info "A cutover record already exists. Review the extension approval store."
                      {:vis/user-error true})))
    (paths/spit-private! target
                         (wire/json-str {"runtime_id" id "project_path" project-path})
                         :atomic?
                         true)))

(defn records
  "Read legacy sync ownership. Nil means the receipt exists but is not valid."
  [directory]
  (let [path (.toPath (io/file directory ".sync.json"))]
    (if (Files/notExists path no-follow)
      {}
      (let [data (read-object path (* 1024 1024))]
        (when (and data (<= (count data) 128)) data)))))

(def ^:private name-pattern
  (delay (re-pattern (get-in (document/schema-document "extension")
                             ["$defs" "package_name" "pattern"]))))

(defn linked-names
  "Names with an old active link. Do not follow a link at the package container."
  [directory]
  (into #{}
        (keep (fn [^File child]
                (let [name (.getName child)]
                  (when (and (re-matches @name-pattern name)
                             (Files/isDirectory (.toPath child) no-follow)
                             (Files/isSymbolicLink (.toPath (io/file child "current"))))
                    name))))
        (.listFiles (io/file directory))))

(defn inventory-links
  "List old current paths, including paths the receipt reader will not accept."
  [directory]
  (into []
        (keep (fn [^File child]
                (let [name
                      (.getName child)

                      current
                      (.toPath (io/file child "current"))]

                  (when (and (not (.startsWith name "."))
                             (.isDirectory child)
                             (or (Files/isSymbolicLink current)
                                 (Files/isDirectory current no-follow)))
                    {:name name
                     :path (str current)
                     :receipt-link? (boolean (and (re-matches @name-pattern name)
                                                  (Files/isDirectory (.toPath child) no-follow)
                                                  (Files/isSymbolicLink current)))}))))
        (sort-by #(.getName ^File %) (.listFiles (io/file directory)))))

(defn link
  "Read one relative version link and its exact source identity. Do not infer a Git revision."
  [directory name]
  (when (re-matches @name-pattern name)
    (let [container
          (.toPath (io/file directory name))

          current
          (.resolve container "current")]

      (when (and (Files/isDirectory container no-follow) (Files/isSymbolicLink current))
        (let [version
              (Files/readSymbolicLink current)

              target
              (.resolve container version)]

          (when (and (= version (.getFileName version))
                     (re-matches #"[0-9][0-9A-Za-z.+!-]*" (str version)))
            (let [^Path snapshot (try (.toRealPath target follow) (catch IOException _ nil))]
              (when (and snapshot (Files/isDirectory snapshot no-follow))
                (cond (Files/isSymbolicLink target) {:version (str version)
                                                     :snapshot snapshot
                                                     :source (str snapshot)
                                                     :target (Files/readSymbolicLink target)}
                      (= snapshot target)
                      (let [receipt (read-object (.resolve snapshot "receipt.json") 16384)]
                        (when (and (= name (get receipt "name"))
                                   (= (str version) (get receipt "version")))
                          {:version (str version) :snapshot snapshot :receipt receipt})))))))))))

(defn moved-roots
  "Return the real source roots of links that must not enter the old scanner again."
  [directory]
  (into #{}
        (keep (fn [name]
                (when (migration directory name)
                  (try (let [^File root (.getCanonicalFile (io/file directory name "current"))]
                         (when (.isDirectory root) (.getPath root)))
                       (catch IOException _ nil)))))
        (linked-names directory)))
