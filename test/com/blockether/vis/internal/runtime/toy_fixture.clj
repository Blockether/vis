(ns com.blockether.vis.internal.runtime.toy-fixture
  (:require [babashka.fs :as fs]
            [clojure.java.io :as io]
            [com.blockether.vis.contract.wire :as wire])
  (:import (java.util.spi ToolProvider)))

(set! *warn-on-reflection* true)

(def descriptor
  {"descriptor_version" 1
   "id" "toy"
   "version" "1.0.0"
   "display_name" "Toy"
   "language" "Toy"
   "protocol_version" 1
   "roles" ["session"]
   "commands" {"session" ["jre/bin/java" "-cp" "${runtime_dir}" "ToyWorker" "${control_socket}"
                          "${scratch_dir}" "${runtime_dir}"]}
   "platforms" {"windows-x64" {"commands" {"session" ["ToyWorker.exe" "${control_socket}"
                                                      "${scratch_dir}" "${runtime_dir}"]}}}
   "sandbox" {"boot_read" ["."] "allocations" ["scratch"] "network" {"session" "none"}}
   "session" {"tool" {"name" "toy_block" "source_parameter" "source" "description" "Run one Toy block."}
              "state" {"format_id" "toy/1" "format_version" 1}
              "prompts" {"core" "Use the Toy rules." "capabilities" "../capabilities.txt"}}})

(defn- jdk-tool!
  [name args]
  (let [^ToolProvider tool
        (.orElseThrow (ToolProvider/findFirst name))

        exit
        (.run tool System/out System/err ^"[Ljava.lang.String;" (into-array String args))]

    (when-not (zero? exit) (throw (ex-info (str name " failed") {:exit exit})))))

(defn install!
  "Write the Toy session package to `dir`."
  [dir]
  (io/make-parents (io/file dir "vis-runtime.json"))
  (if (fs/windows?)
    (let [built (System/getenv "VIS_TOY_WORKER_EXE")]
      (when-not (and built (fs/regular-file? built))
        (throw
          (ex-info
            "Build the Toy worker with scripts/build-toy-worker.ps1 and set VIS_TOY_WORKER_EXE."
            {})))
      (fs/copy built (io/file dir "ToyWorker.exe")))
    (do (jdk-tool! "jlink"
                   ["--disable-plugin" "dedup-legal-notices" "--add-modules" "java.base" "--output"
                    (str (io/file dir "jre"))])
        (jdk-tool! "javac" ["-d" (str dir) "test/resources/fixtures/runtime/ToyWorker.java"])))
  (spit (io/file dir "vis-runtime.json") (wire/json-str descriptor) :encoding "UTF-8"))

(defn install-extension!
  "Write the Toy package with both worker roles."
  [dir]
  (install! dir)
  (let [command ["jre/bin/java" "-cp" "${runtime_dir}" "ToyWorker"]]
    (spit (io/file dir "vis-runtime.json")
          (wire/json-str (-> descriptor
                             (update "roles" conj "extension")
                             (assoc "discovery" {"include" ["*.toy"]
                                                 "exclude" ["test_*.toy"]
                                                 "directory_entries" ["extension.toy"]})
                             (assoc-in ["commands" "package"] command)
                             (assoc-in ["commands" "extension"]
                                       (into command
                                             ["${control_socket}" "${scratch_dir}"
                                              "${runtime_dir}"])))))))

(defn install-cli!
  "Write the Toy session package with a command-line tool."
  [dir]
  (install! dir)
  (spit (io/file dir "vis-runtime.json")
        (wire/json-str (-> descriptor
                           (assoc "cli" {"operation" "cli" "help" "Print Toy arguments."})
                           (assoc-in ["commands" "package"]
                                     ["jre/bin/java" "-cp" "${runtime_dir}" "ToyWorker"])
                           (assoc-in ["platforms" "windows-x64" "commands" "package"]
                                     ["ToyWorker.exe"])))))
