(ns com.blockether.vis.internal.extension.babashka-worker-test
  (:require [charred.api :as json]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [com.blockether.vis.internal.config.core :as config]
            [com.blockether.vis.internal.extension.babashka-worker :as worker]
            [com.blockether.vis.internal.extension.core :as extension]
            [com.blockether.vis.internal.foundation.mpl-capture :as capture]
            [com.blockether.vis.internal.foundation.shell :as shell]
            [com.blockether.vis.internal.runtime.babashka :as babashka]
            [com.blockether.vis.internal.session.checkpoint :as checkpoint]
            [com.blockether.vis.internal.session.runtime :as runtime]
            [lazytest.core :refer [around-each defdescribe expect it]])
  (:import [java.io File]
           [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]))

(def ^:private greeter (io/file "apps/vis-docs/examples/vis-greeter"))

(defn- test-binary
  []
  (let [os
        ({"Mac OS X" "macos" "Linux" "linux"} (System/getProperty "os.name"))

        arch
        ({"aarch64" "arm64" "amd64" "x64" "x86_64" "x64"} (System/getProperty "os.arch"))

        archive
        (io/file "target" (str "vis-runtime-babashka-" os "-" arch ".tar.gz"))

        name
        (if (str/starts-with? (System/getProperty "os.name") "Windows") "bb.exe" "bb")]

    (if (.isFile archive)
      (let [adapter (runtime/new-variant babashka/adapter nil)]
        (runtime/install! adapter {:archive archive})
        (worker/installed-executable {:runtime-id "babashka" :runtime/adapter adapter}))
      (some (fn [dir]
              (let [file (io/file dir name)]
                (when (and (.isAbsolute file) (.canExecute file)) file)))
            (str/split (or (System/getenv "PATH") "")
                       (re-pattern (java.util.regex.Pattern/quote File/pathSeparator)))))))

(def ^:private binary (delay (test-binary)))

(def ^:dynamic *pool* nil)

(def ^:dynamic *package* nil)

(defn- register!
  [& [opts]]
  (worker/register! *pool*
                    (merge {:executable @binary
                            :scope :test
                            :package-root *package*
                            :path-env ""
                            :state-dir (io/file *package* "state")}
                           opts)))

(defn- set-tool!
  [change source]
  (let [manifest
        (io/file *package* "vis-extension.json")

        contract
        (json/read-json (slurp manifest))]

    (spit manifest (json/write-json-str (change contract)))
    (spit (io/file *package* "babashka/src/vis_greeter/core.clj") source)))

(defn- error-of [f] (try (f) nil (catch clojure.lang.ExceptionInfo e e)))

(defdescribe
  babashka-worker
  (when (= "1" (System/getenv "VIS_REQUIRE_BABASHKA_E2E"))
    (it "has the staged Babashka binary" (expect (some? @binary))))
  (when @binary
    (around-each [f]
                 (let [tmp (.toFile (Files/createTempDirectory "vis-test-bb-ext-"
                                                               (make-array FileAttribute 0)))]
                   (binding [*pool* (worker/pool)
                             *package* tmp]

                     (try (doseq [path ["vis-extension.json" "babashka/bb.edn"
                                        "babashka/src/vis_greeter/core.clj"]]
                            (let [file (io/file tmp path)]
                              (io/make-parents file)
                              (io/copy (io/file greeter path) file)))
                          (f)
                          (finally (worker/close! *pool*) (checkpoint/delete-tree! tmp))))))
    (it "loads Greeter with no Python on PATH and derives registry tools from the contract"
        (let [{:keys [spec] :as entry}
              (register!)

              tool
              (first (extension/ext-symbols spec))]

          (expect (identical? entry (register!)))
          (expect (= 'greeter (extension/ext-alias-symbol spec)))
          (expect (= 'greet (:ext.symbol/symbol tool)))
          (expect (= "Return a greeting for a name." (:ext.symbol/doc tool)))
          (expect (= {"type" "string"} (:extension/result-schema tool)))
          (expect (= "Hello, Ada!" (worker/invoke! entry {} "greet" ["Ada"])))
          (expect (= "Hello, Ada!" (extension/invoke-symbol-wrapper spec tool ["Ada"] {})))))
    (it "reports a missing var before registration"
        (set-tool! identity "(ns vis-greeter.core) (defn- greet [name] name)")
        (let [e (error-of register!)]
          (expect (= ::worker/registration (:type (ex-data e))))
          (expect (str/includes? (ex-message e)
                                 "Missing public tool function vis-greeter.core/greet"))
          (expect (empty? @*pool*))))
    (it "reports the exception message as a tool error without replacing the worker"
        (set-tool! identity
                   "(ns vis-greeter.core) (defn greet [_] (throw (ex-info \"No greeting.\" {})))")
        (let [{:keys [worker] :as entry}
              (register!)

              process
              (:process @worker)

              e
              (error-of #(worker/invoke! entry {} "greet" ["Ada"]))]

          (expect (= ::worker/tool-error (:type (ex-data e))))
          (expect (= "No greeting." (ex-message e)))
          (expect (identical? process (:process @worker)))))
    (it "rejects a result outside the schema"
        (set-tool! identity "(ns vis-greeter.core) (defn greet [_] 42)")
        (let [entry
              (register!)

              e
              (error-of #(worker/invoke! entry {} "greet" ["Ada"]))]

          (expect (= ::worker/invalid-result (:type (ex-data e))))
          (expect (str/includes? (ex-message e) "result schema"))))
    (it
      "uses positional order and one keyword map, then validates a shared result schema"
      (set-tool!
        #(->
           %
           (assoc-in ["tools" 0 "id"] "format_source")
           (assoc-in
             ["tools" 0 "parameters"]
             [{"name" "language" "type" "string" "required" true}
              {"name" "run_count" "type" "integer" "required" false "default" 2 "aliases" ["runs"]}
              {"name" "source" "type" "string" "required" true}])
           (assoc-in
             ["tools" 0 "result"]
             {"$ref"
              "https://vis.blockether.com/schema/language-result.json#/$defs/format_result"}))
        (str
          "(ns vis-greeter.core) (defn format-source [lang source {:keys [run-count]}]"
          " (println \"not protocol\") {:language lang :source (apply str (repeat run-count source))"
          " :changed [] :unchanged []})"))
      (let [entry (register!)]
        (expect (= "abcabc"
                   (get (worker/invoke! entry {} "format_source" ["Clojure" "abc"]) "source")))
        (expect (= "abcabcabcabc"
                   (get (worker/invoke! entry {} "format_source" ["Clojure" "abc" {:runs 4}])
                        "source")))))
    (it "starts a replacement for the next call after a worker exits"
        (let [{:keys [worker] :as entry}
              (register!)

              ^Process process
              (:process @worker)]

          (.destroyForcibly process)
          (.waitFor process)
          (expect (= "Hello, Ada!" (worker/invoke! entry {} "greet" ["Ada"])))
          (expect (not (identical? process (:process @worker))))
          (let [^Process replacement (:process @worker)]
            (worker/stop-scope! *pool* :test)
            (expect (not (.isAlive replacement)))
            (expect (= ::worker/closed
                       (:type (ex-data (error-of #(worker/invoke! entry {} "greet" ["Ada"])))))))))
    (it "kills a worker that exceeds its call time limit without retrying that call"
        (set-tool! identity
                   (str "(ns vis-greeter.core) (defn greet [name]"
                        " (if (= name \"slow\") (Thread/sleep 60000) name))"))
        (let [{:keys [worker] :as entry}
              (register! {:timeout-ms 300})

              ^Process process
              (:process @worker)]

          (expect (= ::worker/timeout
                     (:type (ex-data (error-of #(worker/invoke! entry {} "greet" ["slow"]))))))
          (expect (not (.isAlive process)))
          (expect (= "Ada" (worker/invoke! entry {} "greet" ["Ada"])))))
    (it
      "reads only declared settings and env and passes process requests to the session jail"
      (set-tool!
        #(-> %
             (assoc "settings" [{"id" "hello" "label" "Hello" "type" "string" "default" "Hi"}]
                    "env" ["VIS_GREETER_TOKEN"])
             (assoc-in ["tools" 0 "result"] {"type" "object"}))
        (str
          "(ns vis-greeter.core (:require [vis.extension :as vis])) (defn greet [name]"
          " {:path (System/getenv \"PATH\") :hello (vis/setting :hello)"
          " :token (vis/getenv \"VIS_GREETER_TOKEN\") :other (vis/getenv \"VIS_OTHER\")"
          " :state (vis/state-dir) :child (vis/run-process! [\"greet\" name] {:timeout-secs 3})})"))
      (let [entry
            (register!)

            env
            {:jail-policy-fn (constantly {:allow-read ["/example"]})}

            seen
            (atom nil)

            result
            (with-redefs [config/extension-env-value
                          #(str "test-" %)

                          shell/run-argv
                          (fn [actual argv opts]
                            (reset! seen [((:jail-policy-fn actual)) argv opts])
                            {"exit" 0})]

              (worker/invoke! entry env "greet" ["Ada"]))]

        (expect (= "" (get result "path")))
        (expect (= "Hi" (get result "hello")))
        (expect (= "test-VIS_GREETER_TOKEN" (get result "token")))
        (expect (nil? (get result "other")))
        (expect (.isDirectory (io/file (get result "state"))))
        (expect (= [{:allow-read ["/example"]} ["greet" "Ada"] {"timeout_secs" 3}] @seen))))
    (it "attaches file data and bytes to the calling block"
        (let [file
              (io/file *package* "report.txt")

              env
              {:workspace/root (str *package*)}

              attachments
              (atom [])]

          (spit file "File")
          (set-tool!
            #(assoc-in % ["tools" 0 "result"] {"type" "array"})
            (str
              "(ns vis-greeter.core (:require [vis.extension :as vis])) (defn greet [file]"
              " [(vis/attach-file! file)"
              "  (vis/attach-bytes! (.getBytes \"Bytes\" \"UTF-8\") {:filename \"bytes.txt\"})])"))
          (binding [capture/*attachment-sink* attachments]
            (let [result (worker/invoke! (register!) env "greet" [(str file)])]
              (expect (= ["report.txt" "bytes.txt"] (mapv #(get % "filename") result)))
              (expect (= ["RmlsZQ==" "Qnl0ZXM="] (mapv :base64 @attachments)))))))
    (it "refuses a package with unprepared dependencies"
        (spit (io/file *package* "babashka/bb.edn")
              "{:paths [\"src\"] :deps {example/libs {:local/root \"missing\"}}}")
        (let [e (error-of register!)]
          (expect (= ::worker/registration (:type (ex-data e))))
          (expect (str/includes? (ex-message e) "Prepare the Babashka extension dependencies"))))
    (it "loads a prepared dependency from the JSON marker and rejects an external path"
        (let [dep-root
              (io/file *package* "prepared")

              lib
              (io/file dep-root "extdep.clj")

              marker
              (io/file *package* "classpath.json")]

          (io/make-parents lib)
          (spit lib "(ns extdep) (defn prefix [] \"Greetings\")")
          (spit (io/file *package* "babashka/bb.edn")
                "{:paths [\"src\"] :deps {example/libs {:local/root \"unused\"}}}")
          (set-tool! identity
                     (str "(ns vis-greeter.core (:require [extdep :as dep]))"
                          " (defn greet [name] (str (dep/prefix) \", \" name \"!\"))"))
          (spit marker (json/write-json-str [(.getCanonicalPath dep-root)]))
          (expect (= "Greetings, Ada!" (worker/invoke! (register!) {} "greet" ["Ada"])))
          (spit marker (json/write-json-str [(.getCanonicalPath (io/file *package* ".."))]))
          (expect (str/includes? (ex-message (error-of register!)) "leaves its package"))))
    (it "cancels a host service when the owner scope stops"
        (set-tool! identity
                   (str "(ns vis-greeter.core (:require [vis.extension :as vis]))"
                        " (defn greet [name] (vis/run-process! [\"greet\" name]) name)"))
        (let [entry
              (register!)

              env
              {:jail-policy-fn (constantly {:allow-read ["/example"]})}

              running
              (promise)

              cancelled
              (promise)]

          (with-redefs [shell/run-argv
                        (fn [& _]
                          (deliver running true)
                          (try (Thread/sleep 60000)
                               (catch InterruptedException e (deliver cancelled true) (throw e))))]
            (let [call (future (error-of #(worker/invoke! entry env "greet" ["Ada"])))]
              (try (expect (true? (deref running 5000 nil)))
                   (worker/stop-scope! *pool* :test)
                   (expect (true? (deref cancelled 5000 nil)))
                   (expect (= ::worker/closed (:type (ex-data (deref call 5000 nil)))))
                   (finally (future-cancel call)))))))))
