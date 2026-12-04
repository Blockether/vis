(ns com.blockether.vis.internal.runtime.process-package-test
  (:require [babashka.fs :as fs]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [com.blockether.svar.core :as svar]
            [com.blockether.vis.contract.wire :as wire]
            [com.blockether.vis.internal.loop.environment :as loop-env]
            [com.blockether.vis.internal.python.runtime :as python-runtime]
            [com.blockether.vis.internal.runtime.activation :as activation]
            [com.blockether.vis.internal.runtime.execution :as execution]
            [com.blockether.vis.internal.runtime.packages :as packages]
            [com.blockether.vis.internal.session.goals :as goals]
            [com.blockether.vis.internal.session.runtime :as runtime]
            [com.blockether.vis.internal.workspace.core :as workspace]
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

(set-ns-context! [(around-each [run]
                               (binding [activation/*boot-view*
                                         (atom nil)

                                         runtime/*adapters*
                                         (atom {})]

                                 (with-bindings {#'packages/*registry* (atom {})} (run))))])

(defdescribe
  real-session-package
  (it
    "starts a full session and calls its host tools from the staged package"
    (when-not (fs/windows?)
      (let [root
            (fs/file (fs/create-temp-dir {:prefix "vis-real-runtime-"}))

            work
            (fs/file (fs/create-temp-dir {:prefix "vis-real-workspace-"}))

            id
            (str "n5-" (random-uuid))

            router
            (svar/make-router [{:id :lmstudio
                                :api-key "test"
                                :base-url "http://127.0.0.1:1234/v1"
                                :models [{:name "fixture"}]}])]

        (try
          (stage! root)
          (expect (= "python" (get (packages/read-descriptor! root) "id")))
          (let [file (io/file root "vis-runtime.json")]
            (spit file (wire/json-str (assoc (wire/parse-json (slurp file)) "id" id))))
          (packages/register! root)
          (spit (io/file work "fixture.txt") "First package marker\nSecond package marker\n")
          (let [environment
                (binding [workspace/*workspace-root* (str work)]
                  (loop-env/create-environment router {:db :memory :runtime-id id}))

                adapter
                (runtime/adapter environment)

                run!
                #(execution/run-block! environment % {:timeout-ms 10000})]

            (try
              (expect (= id (:runtime-id environment)))
              (expect (= "ephemeral" (:persistence (runtime/descriptor adapter))))
              (goals/set-goal! (:db-info environment) (:session-id environment) "Test goal" 5)
              (let
                [answer
                 (run!
                   (str
                     "print(update_goal('complete')['goal_status'])\n"
                     "print(grep(query='package marker', paths=['fixture.txt'], limit=1, context=0))"))]
                (expect (:settled answer) (pr-str answer))
                (expect (nil? (:error answer)) (pr-str answer))
                (expect (str/starts-with? (:stdout answer) "complete\n") (pr-str answer))
                (expect (str/includes? (:stdout answer) "First package marker") (pr-str answer))
                (expect (not (str/includes? (:stdout answer) "Second package marker"))
                        (pr-str answer)))
              (let [fault (run! "update_goal('invalid')")]
                (expect (:settled fault) (pr-str fault))
                (expect (str/includes? (get-in fault [:error :message] "")
                                       "VisToolError: tool_failed:")
                        (pr-str fault)))
              (runtime/bind-data! adapter
                                  (runtime/context environment)
                                  'fixture_slot
                                  {"seen" ["bound data"]})
              (let [answer (run! "print(fixture_slot['seen'][0])")]
                (expect (= {:stdout "bound data\n" :settled true}
                           (select-keys answer [:stdout :settled :error]))))
              (let [answer (run! "print('bash' in globals(), 'attach' in globals())")]
                (expect (= {:stdout "False False\n" :settled true}
                           (select-keys answer [:stdout :settled :error]))))
              (finally (loop-env/dispose-environment! environment))))
          (finally (fs/delete-tree root) (fs/delete-tree work)))))))
