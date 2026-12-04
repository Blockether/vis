(ns com.blockether.vis.internal.runtime.process-package-test
  (:require [babashka.fs :as fs]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [com.blockether.vis.contract.wire :as wire]
            [com.blockether.vis.internal.python.runtime :as python-runtime]
            [com.blockether.vis.internal.runtime.execution :as execution]
            [com.blockether.vis.internal.runtime.packages :as packages]
            [com.blockether.vis.internal.runtime.process :as process]
            [com.blockether.vis.internal.session.runtime :as runtime]
            [lazytest.core :refer [around-each defdescribe expect it set-ns-context!]])
  (:import (com.blockether.vispython Native Worker)
           (java.nio.file CopyOption FileVisitOption Files LinkOption Path StandardCopyOption)
           (java.util.spi ToolProvider)))

(set! *warn-on-reflection* true)

(defn- jdk-tool!
  [name & args]
  (let [^ToolProvider tool
        (.orElseThrow (ToolProvider/findFirst name))

        exit
        (.run tool System/out System/err ^"[Ljava.lang.String;" (into-array String args))]

    (when-not (zero? exit) (throw (ex-info (str name " failed") {:exit exit})))))

(defn- stage-interpreter!
  [root]
  (let [override
        (some-> (System/getenv Native/NATIVE_PATH_ENV)
                io/file)

        library
        (cond (nil? override) (io/file (python-runtime/ensure-library!))
              (.isDirectory override) (io/file override (Native/libraryName))
              :else override)

        dir
        (io/file (.getParentFile library) "python")

        source
        (.toRealPath (.toPath dir) (make-array LinkOption 0))

        target
        (.toPath (io/file root "native" "python"))

        ^"[Ljava.nio.file.CopyOption;" copy-attrs
        (into-array CopyOption [StandardCopyOption/COPY_ATTRIBUTES])]

    (fs/create-dirs (io/file root "native"))
    (Files/copy (.toPath library) (.toPath (io/file root "native" (Native/libraryName))) copy-attrs)
    (with-open [tree (Files/walk source (make-array FileVisitOption 0))]
      (doseq [^Path path (iterator-seq (.iterator tree))]
        (let [dest (.resolve target (.relativize source path))
              real (.toRealPath path (make-array LinkOption 0))]

          ;; Copy files behind internal links, but never copy a link out of the interpreter tree.
          (cond (not (.startsWith real source))
                (throw (ex-info "The interpreter link leaves its root." {:path path}))
                (fs/regular-file? real) (Files/copy real dest copy-attrs)
                (and (fs/directory? real) (= path real)) (fs/create-dirs dest)
                :else (throw (ex-info "The interpreter entry is not a directory or a regular file."
                                      {:path path}))))))))

(defn- stage!
  [root]
  (jdk-tool! "jlink" "--add-modules" "java.base" "--output" (str (io/file root "jre")))
  (let [classes
        (-> Worker
            .getProtectionDomain
            .getCodeSource
            .getLocation
            .toURI
            io/file)

        jar
        (io/file root "worker.jar")]

    (if (.isDirectory classes)
      (jdk-tool! "jar" "--create" "--file" (str jar) "-C" (str classes) ".")
      (io/copy classes jar)))
  (stage-interpreter! root)
  (doseq [path (str/split-lines (slurp (io/resource "vis-python-runtime/SOURCES")))]
    (let [target (io/file root path)]
      (io/make-parents target)
      (with-open [in (io/input-stream (io/resource path))]
        (io/copy in target))))
  (doseq [name ["vis-runtime.json" "tool.txt" "core.txt" "capabilities.txt"]]
    (spit (io/file root name)
          (slurp (io/resource (str "vis-session-package/" name)) :encoding "UTF-8")
          :encoding
          "UTF-8")))

(set-ns-context! [(around-each [run] (with-bindings {#'packages/*registry* (atom {})} (run)))])

(defdescribe
  real-session-package
  (it "runs a block in the staged Python package through the session loop"
      (when-not (fs/windows?)
        (let [root
              (fs/file (fs/create-temp-dir {:prefix "vis-real-runtime-"}))

              id
              (str "n5-" (random-uuid))]

          (try (stage! root)
               (expect (= "python" (get (packages/read-descriptor! root) "id")))
               (let [file (io/file root "vis-runtime.json")]
                 (spit file (wire/json-str (assoc (wire/parse-json (slurp file)) "id" id))))
               (let [adapter
                     (process/make-adapter (packages/register! root))

                     environment
                     ;; Start without host tools, as in process-test's worker fixture.
                     {:runtime-id id
                      :runtime/adapter adapter
                      :runtime/retired? (atom false)
                      :runtime/guest (atom nil)
                      :runtime/guest-factory #(runtime/start! adapter {})}]

                 (try (expect (= "ephemeral" (:persistence (runtime/descriptor adapter))))
                      (let [answer
                            (execution/run-block! environment "print(6 * 7)" {:timeout-ms 10000})]
                        (expect (= {:stdout "42\n" :settled true}
                                   (select-keys answer [:stdout :settled :error]))))
                      (finally (runtime/close! adapter environment))))
               (finally (fs/delete-tree root)))))))
