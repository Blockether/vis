(ns com.blockether.vis.native-extension-sync-test
  "Declarative package synchronization through the built CLI, without a gateway."
  (:require [charred.api :as json]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [com.blockether.vis.native-binary-test :as native]
            [lazytest.core :refer [defdescribe expect it]])
  (:import [java.nio.file Files]))

(defdescribe
  native-extension-sync-test
  (it
    "reconciles global and project packages and prunes only sync-owned links"
    (let [home
          (#'native/temp-dir "vis-native-sync")

          cwd
          (doto (io/file home "workspace") .mkdirs)

          global
          (io/file home ".vis")

          source
          (doto (io/file cwd "source") .mkdirs)

          manual
          (doto (io/file cwd "manual") .mkdirs)

          bin
          (#'native/require-binary)

          cli
          [(.getAbsolutePath bin) (str "-Duser.home=" home) "extension"]

          path
          "extensions/.runtimes/python/"

          project-link
          (io/file cwd ".vis" (str path "native-sync-example/current"))

          global-link
          (io/file global (str path "native-sync-example/current"))

          manual-link
          (io/file cwd ".vis" (str path "native-manual-example/current"))

          run
          (fn [args]
            (let [result (#'native/run-binary cwd (into cli args) 90)]
              (expect (= 0 (:exit result)) (:output result))
              (:output result)))]

      (try
        (doseq [[root name] [[source "native-sync-example"] [manual "native-manual-example"]]]
          (#'native/write-package-contract! root name "Native sync fixture")
          (spit (io/file root "extension.py") "raise RuntimeError('sync must not import code')\n"))
        (spit (io/file cwd "vis.yml") "extensions:\n  native-sync-example:\n    source: ./source\n")
        (spit (io/file global "vis.yml")
              "extensions:\n  native-sync-example:\n    source: ../workspace/source\n")
        (expect (= 2
                   (count (re-seq #"(?m)^(?:global|project)  native-sync-example  would-install"
                                  (run ["sync" "--dry-run"])))))
        (expect (not (.exists project-link)))
        (expect (not (.exists global-link)))
        (expect (not= 0 (:exit (#'native/run-binary cwd (conj cli "sync") 60))))
        (expect (= 2
                   (count (re-seq #"(?m)^(?:global|project)  native-sync-example  installed"
                                  (run ["sync" "--trust"])))))
        (run ["install" "./manual" "--project" "--trust"])
        (doseq [link [project-link global-link]]
          (expect (Files/isSymbolicLink (.toPath link)))
          (expect (= "1.0.0" (str (Files/readSymbolicLink (.toPath link)))))
          (expect (not= (.getCanonicalFile source) (.getCanonicalFile link)))
          (expect (= (.getCanonicalPath source)
                     (get (json/read-json (slurp (io/file link "receipt.json"))) "source"))))
        (expect (not (.exists (io/file source "uv.lock"))))
        (expect (not (.exists (io/file source ".venv"))))
        (let [receipt-before
              (slurp (io/file project-link "receipt.json"))

              output
              (run ["sync" "--trust"])]

          (expect
            (= 2 (count (re-seq #"(?m)^(?:global|project)  native-sync-example  current" output)))
            output)
          (expect (= receipt-before (slurp (io/file project-link "receipt.json")))))
        (spit (io/file cwd "vis.yml") "extensions: {}\n")
        (expect (str/includes? (run ["sync" "--project" "--prune" "--dry-run"]) "would-prune"))
        (expect (.exists project-link))
        (expect (str/includes? (run ["sync" "--project" "--prune" "--trust"]) "pruned"))
        (expect (not (.exists project-link)))
        (expect (.isFile (io/file source "extension.py")))
        (expect (.exists global-link))
        (expect (.exists manual-link))
        (finally (#'native/delete-tree! home))))))
