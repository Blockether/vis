(ns com.blockether.vis.internal.python.sdk-payload
  "Build and check the Python SDK and schemas shipped with the native runtime."
  (:require [clojure.java.io :as io]
            [clojure.string :as str])
  (:import (java.io File)
           (java.net JarURLConnection URL)
           (java.nio.charset StandardCharsets)
           (java.nio.file Files LinkOption Path)
           (java.security MessageDigest)
           (java.util HexFormat)
           (java.util.jar JarEntry)))

(set! *warn-on-reflection* true)

(def directory "vis-engine-sdk")

(def digest-resource "vis/PYTHON_SDK_SHA256")

(defn- resource-tree
  "List resource paths under `prefix` on the build classpath."
  [resource prefix anchor]
  (let [^URL url (or (resource (str prefix anchor))
                     (throw (ex-info "Missing resource tree" {:prefix prefix :anchor anchor})))]
    (case (.getProtocol url)
      "file"
      (let [^File dir (.getParentFile (io/file (.toURI url)))
            ^Path base (.toPath dir)]

        (into []
              (comp (filter (fn [^File f]
                              (.isFile f)))
                    (map (fn [^File f]
                           (str prefix
                                (str/replace (str (.relativize base (.toPath f))) "\\" "/")))))
              (file-seq dir)))

      "jar"
      (let [^JarURLConnection connection (.openConnection url)]
        (.setUseCaches connection false)
        (with-open [jar (.getJarFile connection)]
          (into []
                (comp (map (fn [^JarEntry entry]
                             (.getName entry)))
                      (filter #(str/starts-with? % prefix)))
                (enumeration-seq (.entries jar)))))

      (throw (ex-info "Unsupported build classpath resource" {:url (str url)})))))

(defn source-map
  "Map payload paths to classpath resources. `resource` resolves a resource to a URL."
  [resource]
  (into (sorted-map)
        (concat (for [path
                      (resource-tree resource "blockether/vis/" "_contracts.py")

                      :when (or (str/ends-with? path ".py")
                                (= path "blockether/vis/_extension_services.json"))]

                  [path path])
                (for [path
                      (resource-tree resource "vis-contract/schema/" "gateway.json")

                      :when (str/ends-with? path ".json")]

                  [(str "blockether/vis/_data/schema/" (subs path (count "vis-contract/schema/")))
                   path]))))

(def ^:private no-follow (into-array LinkOption [LinkOption/NOFOLLOW_LINKS]))

(defn- digest
  "Hash the exact set of files and their contents. Refuse links and special files."
  [^File root paths]
  (let [base (.toPath root)]
    (when-not (Files/isDirectory base no-follow)
      (throw (ex-info "Missing Python SDK payload" {:path (str root)})))
    (with-open [tree (Files/walk base (make-array java.nio.file.FileVisitOption 0))]
      (let [files (into (sorted-map)
                        (comp (remove #(Files/isDirectory ^Path % no-follow))
                              (map (fn [^Path path]
                                     [(str/replace (str (.relativize base path)) "\\" "/") path])))
                        (iterator-seq (.iterator tree)))]
        (when-not (and (= (keys files) (sort paths))
                       (every? #(Files/isRegularFile ^Path % no-follow) (vals files)))
          (throw (ex-info "Invalid Python SDK payload files" {:path (str root)})))
        (let [md (MessageDigest/getInstance "SHA-256")
              file-md (MessageDigest/getInstance "SHA-256")]

          (doseq [[^String name ^Path path] files]
            (.update md (.getBytes name StandardCharsets/UTF_8))
            (.update md (byte 0))
            (.update md (.digest file-md (Files/readAllBytes path))))
          (.formatHex (HexFormat/of) (.digest md)))))))

(defn stage!
  "Copy the same source files used on the JVM and write their build identity."
  [sidecar ^File class-dir]
  (let [resource
        (fn [path]
          (let [file (io/file class-dir path)]
            (when (.isFile file) (.toURL (.toURI file)))))

        sources
        (source-map resource)

        root
        (io/file sidecar directory)

        stamp
        (io/file class-dir digest-resource)]

    (doseq [[name path] sources]
      (let [target (io/file root name)]
        (io/make-parents target)
        (io/copy (io/file class-dir path) target)))
    (let [checksum (digest root (keys sources))]
      (io/make-parents stamp)
      (spit stamp (str checksum "\n"))
      (spit (io/file sidecar (str directory ".sha256")) (str checksum "\n")))))

(defn checked-root
  "Check the payload beside this engine executable, never beside an interpreter override."
  [executable expected paths]
  (let [sidecar
        (io/file (.getParentFile (.getCanonicalFile (io/file executable))) "vis-agent-python")

        root
        (io/file sidecar directory)]

    (when-not (and (Files/isDirectory (.toPath sidecar) no-follow) (= expected (digest root paths)))
      (throw (ex-info "The Python SDK payload does not match this Vis build" {:path (str root)})))
    (.getCanonicalPath root)))
