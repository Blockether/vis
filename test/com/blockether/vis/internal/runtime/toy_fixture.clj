(ns com.blockether.vis.internal.runtime.toy-fixture
  (:require [clojure.java.io :as io]
            [com.blockether.vis.contract.wire :as wire])
  (:import (java.util.spi ToolProvider)))

(set! *warn-on-reflection* true)

(def descriptor
  {"descriptor_version" 1
   "id" "toy"
   "version" "1.0.0"
   "display_name" "Toy"
   "language" "example"
   "protocol_version" 1
   "roles" ["session"]
   "commands" {"session" ["jre/bin/java" "-cp" "${runtime_dir}" "ToyWorker" "${control_socket}"
                          "${scratch_dir}" "${runtime_dir}"]}
   "sandbox" {"boot_read" ["."] "allocations" ["scratch"] "network" {"session" "none"}}
   "session" {"tool" {"name" "toy_block" "source_parameter" "source" "description" "tool.txt"}
              "state" {"format_id" "toy/1" "format_version" 1}
              "prompts" {"core" "core.txt" "capabilities" "capabilities.txt"}}})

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
  ;; Use this JVM's JDK. Copy only its base module into the package so no
  ;; link or boot path outside the package needs a jail grant.
  (io/make-parents (io/file dir "vis-runtime.json"))
  (jdk-tool! "jlink" ["--add-modules" "java.base" "--output" (str (io/file dir "jre"))])
  (jdk-tool! "javac" ["-d" (str dir) "test/resources/fixtures/runtime/ToyWorker.java"])
  (doseq [[path text] {"vis-runtime.json" (wire/json-str descriptor)
                       "tool.txt" "Run one Toy block."
                       "core.txt" "Use the Toy rules."
                       "capabilities.txt" "Static capabilities"}]
    (spit (io/file dir path) text :encoding "UTF-8")))
