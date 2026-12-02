(ns com.blockether.vis.native-reachability-test
  "Reflective members the native image would otherwise refuse at RUN time.

   `graal-build-time` covers Clojure's own generated classes, but it cannot see a
   constructor that Clojure resolves through `clojure.lang.Reflector` — an
   interop form whose argument types are not known at compile time. In a JVM run
   those calls just work, so nothing in the test suite or the native BUILD fails;
   the image dies later, in a user's terminal, with
   `Cannot reflectively invoke constructor ...`.

   MEASURED regression (v0.1.25 binary): every YAML document containing a plain
   integer went through `yamlstar.numbers/parse-safe-integer`, which calls
   `(bigint value)` on the raw STRING. `clojure.core/bigint` ends in
   `(BigInteger. x)` with an untyped `x`, i.e. a reflective
   `java.math.BigInteger(java.lang.String)` — unregistered, so `vis-agent doctor`,
   `vis-agent sessions list`, `vis-agent providers status` and one-shot prompts aborted for
   every workspace. `clojure.tools.reader` (SCI/edamame) reaches the same
   constructor with a radix, `(BigInteger. n (int radix))`, for every integer
   literal it reads.

   MEASURED regression (v0.1.24 binary): a `~/.vis/config.yml` — any YAML at
   all — aborted every command with `Cannot reflectively invoke
   java.lang.Character.codePointAt(java.lang.CharSequence, int)`. yamlstar's
   scanner walks the document through that untyped interop form, so READING a
   config file at startup is what needed it.

   This test pins those registrations in the metadata that ships inside the
   image. Deleting one re-breaks the binary while every JVM test stays green."
  (:require [charred.api :as charred]
            [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [com.blockether.vis.internal.extension.manifest :as manifest]
            [lazytest.core :refer [defdescribe expect it]]))

(def ^:private metadata-file
  (io/file "resources" "META-INF"
           "native-image" "com.blockether"
           "vis" "reachability-metadata.json"))

(defn- reflection-entries
  "The `reflection` section of vis's own reachability metadata."
  []
  (get (charred/read-json (slurp metadata-file)) "reflection"))

(defn- registered-constructor?
  "True when `type` registers `<init>` with exactly `parameter-types`."
  [entries type parameter-types]
  (boolean (some (fn [entry]
                   (and (= type (get entry "type"))
                        (some (fn [m]
                                (and (= "<init>" (get m "name"))
                                     (= parameter-types (vec (get m "parameterTypes")))))
                              (get entry "methods"))))
                 entries)))

(defn- registered-method?
  "True when `type` registers `name` with exactly `parameter-types`."
  [entries type name parameter-types]
  (boolean (some (fn [entry]
                   (and (= type (get entry "type"))
                        (some (fn [m]
                                (and (= name (get m "name"))
                                     (= parameter-types (vec (get m "parameterTypes")))))
                              (get entry "methods"))))
                 entries)))

(defn- registered-type?
  "True when `type` is registered at all, so `Class/forName` can resolve it."
  [entries type]
  (boolean (some (fn [entry]
                   (= type (get entry "type")))
                 entries)))

(defdescribe
  native-reachability-test
  (it "registers HTTP and HTTPS URL handlers in both native apps"
      (let [tui-entries
            (get (charred/read-json
                   (slurp "apps/vis-tui/resources/META-INF/native-image/com.blockether/vis-tui/reachability-metadata.json"))
                 "reflection")]
        (doseq [entries [(reflection-entries) tui-entries]
                scheme ["http" "https"]]
          (expect (registered-constructor? entries (str "sun.net.www.protocol." scheme ".Handler") [])))))
  (it "registers Hikari configuration accessors used by disk-pool diagnostics"
      (let [entries
            (get
              (charred/read-json
                (slurp
                  "resources/META-INF/native-image/com.zaxxer/HikariCP/reachability-metadata.json"))
              "reflection")]
        (expect (some #(and (= "com.zaxxer.hikari.HikariConfig" (get % "type"))
                            (true? (get % "allPublicMethods")))
                      entries))))
  ;; Regression, CI run 33988584650: the native gateway could not
  ;; construct IncludeExcludeSet's concrete sets during HTTP startup.
  ;; CI run 33989745234 also exposed the PathSpecSet constructor.
  (it "registers the collection constructors used during gateway startup"
      (doseq [type ["java.util.HashSet" "org.eclipse.jetty.http.pathmap.PathSpecSet"
                    "org.eclipse.jetty.util.AsciiLowerCaseSet"]]
        (expect (registered-constructor? (reflection-entries) type []))))
  (it "registers BigInteger(String) — every YAML integer needs it"
      (expect
        (registered-constructor? (reflection-entries) "java.math.BigInteger" ["java.lang.String"])))
  (it "registers BigInteger(String,int) — every tools.reader integer literal needs it"
      (expect (registered-constructor? (reflection-entries)
                                       "java.math.BigInteger"
                                       ["java.lang.String" "int"])))
  (it "registers Character/codePointAt(CharSequence,int) — every YAML document needs it"
      (expect (registered-method? (reflection-entries)
                                  "java.lang.Character"
                                  "codePointAt"
                                  ["java.lang.CharSequence" "int"]))))

(defn- reflective-classes
  "AOT-compile `nses` into a temporary directory and name each class that calls
   `clojure.lang.Reflector`. The compiler does not warn for every such call."
  [nses]
  (let [dir (.toFile (java.nio.file.Files/createTempDirectory
                       "vis-reflection-"
                       (make-array java.nio.file.attribute.FileAttribute 0)))]
    (try (binding [*compile-path* (str dir)
                   *compile-files* true]

           (doseq [n nses]
             (require n :reload)))
         (vec (for [^java.io.File f (file-seq dir)
                    :when (str/ends-with? (.getName f) ".class")
                    :when (str/includes? (String. (java.nio.file.Files/readAllBytes (.toPath f))
                                                  "ISO-8859-1")
                                         "clojure/lang/Reflector")]

                (.getName f)))
         (finally (doseq [^java.io.File f (reverse (file-seq dir))]
                    (.delete f))))))

(defdescribe
  first-party-code-avoids-reflection-test
  ;; Native release run 38136265896: `(= c quote)` on a primitive char compiled to a
  ;; reflective Util/equiv call without a compiler warning. The image had no
  ;; reflection entry for clojure.lang.Util, so every shell Activity row failed.
  (it "compiles the shell presenter, extension saves and the stale sweep without Reflector"
      (expect (= []
                 (reflective-classes '[com.blockether.vis.internal.activity.presenter
                                       com.blockether.vis.internal.config.core
                                       com.blockether.vis.internal.foundation.housekeeping]))))
  ;; Perf pass 2026-11, native gateway log: `(File. dir ".git")` on an untyped ancestor
  ;; failed with "No matching ctor found for class java.io.File" in every context render,
  ;; so foundation-core dropped the session workspace block. The `ps` CPU sample of a busy
  ;; block failed the same way on its ProcessBuilder constructor.
  (it "compiles the git work tree lookup and the busy-block CPU sample without Reflector"
      (expect (= []
                 (reflective-classes '[com.blockether.vis.internal.workspace.git
                                       com.blockether.vis.internal.loop.python-exec])))))

(defdescribe
  onnx-runtime-jni-reachability-test
  ;; ORT constructs tensor values and their shape metadata through JNI callbacks.
  (it "makes the native constructors reachable from ORT JNI"
      (let [entries (reflection-entries)]
        (doseq [[type parameters]
                [["ai.onnxruntime.OnnxTensor" ["long" "long" "ai.onnxruntime.TensorInfo"]]
                 ["ai.onnxruntime.TensorInfo" ["long[]" "java.lang.String[]" "int"]]]]
          (expect (some #(and (= type (get % "type")) (true? (get % "jniAccessible"))) entries))
          (expect (registered-constructor? entries type parameters))))))

;; MEASURED regression (this working tree, before the registration below): the gateway
;; served every request on `ring.adapter.jetty9`, whose Jetty handler is a `:gen-class`
;; with gen-class's default `:load-impl-ns true`. Constructing it therefore runs
;; `(clojure.lang.RT/load "ring/adapter/jetty9/handlers/sync")`, which resolves the
;; namespace's AOT `__init` class through `Class/forName` — a name assembled at run
;; time, invisible to the analysis, so the class was left out of the image. Every JVM
;; test stayed green and the native BUILD stayed green; the binary died on `vis-agent
;; gateway start` with "Could not locate ring/adapter/jetty9/handlers/sync__init.class
;; ... on classpath" before it could bind a port.
(defdescribe the-http-adapters-gen-class-namespace-reaches-the-native-image-test
             (it "registers the handler's __init class, the only thing RT/load can resolve"
                 (expect (registered-type? (reflection-entries)
                                           "ring.adapter.jetty9.handlers.sync__init"))))

(def ^:private manifest-file (io/file "resources" "META-INF" "vis" "manifest.edn"))

(defn- manifest-initialization-nses
  "Namespaces derived from the ordered initializer symbols in the closed manifest,
   read through the SAME parser `build.clj` derives native reachability from, so a
   change of manifest shape reaches this gate instead of silently voiding it."
  []
  (->> (manifest/parse (str manifest-file) (slurp manifest-file))
       (map (comp symbol namespace :register))
       set))

(defn- first-party-source-dirs
  "Clojure source roots the build derives from root paths and local dependencies."
  []
  (let [deps
        (edn/read-string (slurp (io/file "deps.edn")))

        local-roots
        (keep :local/root (vals (:deps deps)))]

    (->> (concat (:paths deps) (map #(str % "/src") local-roots))
         (map io/file)
         (filter #(.isDirectory ^java.io.File %)))))

(defn- source-ns
  [file]
  (try (with-open [reader (java.io.PushbackReader. (io/reader file))]
         (binding [*read-eval* false]
           (let [form (read {:read-cond :allow :eof nil} reader)]
             (when (and (seq? form) (= 'ns (first form))) (first (filter symbol? (rest form)))))))
       (catch Throwable _ nil)))

(defn- first-party-source-nses
  "Every namespace in the first-party source closure consumed by the native build."
  []
  (->> (first-party-source-dirs)
       (mapcat file-seq)
       (filter (fn [^java.io.File file]
                 (and (.isFile file) (re-matches #".*\.cljc?$" (.getName file)))))
       (keep source-ns)
       set))

(defn- dependency-source-ns
  "The source file a declared dependency ships for `ns-sym`, when the classpath the
   native builder is handed carries it. A dependency-shipped extension lives in its
   own repository, so its registrar reaches the image through that classpath, not
   this source tree."
  [ns-sym]
  (let [base (-> (name ns-sym)
                 (str/replace "-" "_")
                 (str/replace "." "/"))]
    (some #(io/resource (str base %)) [".clj" ".cljc"])))

(defn- nses-loaded-by-name
  "Extension namespaces Vis resolves by name at runtime."
  []
  (->> (file-seq (io/file "extensions"))
       (filter (fn [^java.io.File file]
                 (and (.isFile file)
                      (str/ends-with? (str file) ".clj")
                      (str/includes? (str file) "/src/"))))
       (mapcat
         (fn [file]
           (let [src (slurp file)]
             (concat
               (map second
                    (re-seq
                      #"requiring-resolve\s+'(com\.blockether\.vis\.ext\.[A-Za-z0-9.*+!_?<>=-]+)/"
                      src))
               (map second
                    (re-seq
                      #":persistance/ns\s+'(com\.blockether\.vis\.ext\.[A-Za-z0-9.*+!_?<>=-]+)"
                      src))))))
       (map symbol)
       set))

;; Regression: native binaries cannot define a namespace when a lazy handler is
;; first selected, so every namespace the engine resolves BY NAME at runtime has to
;; belong to the first-party source closure the image is AOT-compiled from.
;;
;; Regression: once a manifest entry became a MAP, reading it as a bare symbol
;; threw ClassCastException here, so this gate stopped checking anything at all
;; while the native build kept deriving its roots from `:register`.
(defdescribe closed-manifest-namespaces-reach-the-native-image-test
             (it "derives native initializer roots from the one distribution manifest"
                 (let [initializers
                       (manifest-initialization-nses)

                       sources
                       (first-party-source-nses)]

                   (expect (seq initializers))
                   (expect (empty? (remove #(or (sources %) (dependency-source-ns %)) initializers))
                           (str
                             "every initializer namespace must reach the native image: "
                             "first-party source, or a dependency root on the build classpath"))))
             (it "keeps every namespace resolved by name inside the first-party source closure"
                 (let [missing (sort (remove (first-party-source-nses) (nses-loaded-by-name)))]
                   (expect (empty? missing)
                           (str "runtime-resolved namespaces missing from first-party source: "
                                (pr-str missing))))))

;; Regression, v0.1.39: the released binary was DEAD — every command aborted with
;; "Could not locate com/blockether/vis/core__init.class ... on classpath", and
;; the build that produced it was green. `all-source-roots` copied a hardcoded
;; ["src" "resources"] into the AOT class dir while the root deps.edn `:paths`
;; had grown a third entry, `packages/vis-agent/src`. Without it the image had no
;; `blockether/vis/__init__.py`, so `env-python` threw while `com.blockether.vis.core` was
;; initializing in the BUILDER, poisoning that class for the whole image.
(defdescribe
  aot-copies-every-root-classpath-root-test
  (it "keeps the distributable vis Python module on the classpath it is read from"
      (let [paths (:paths (edn/read-string (slurp (io/file "deps.edn"))))]
        (expect (some #{"packages/vis-agent/src"} paths)
                (str "the engine slurps `blockether/vis/__init__.py` off the classpath; its root "
                     "belongs in deps.edn :paths, which is also what the image copies"))
        (expect (some? (io/resource "blockether/vis/__init__.py"))
                "blockether/vis/__init__.py must resolve as a classpath resource"))))

;; Regression, this branch: once GraalPy was dropped, every command that initializes
;; the manifest died in the BINARY with "Required initializer failed:
;; com.blockether.vis.internal.foundation.core/register!" over "Could not locate
;; com/blockether/vis/internal/foundation/core__init.class on classpath" — while the
;; JVM suite and the native BUILD both stayed green. The engine resolves an
;; entrypoint with `requiring-resolve`, and an image contains only the namespaces the
;; BUILDER loaded; those were loaded by ACCIDENT, through a build-time preload chain
;; inside jars that left with GraalPy. `internal.extension.native-preload` loads them on
;; purpose, enabled by the application's native-image.properties.
(defdescribe
  dynamically-resolved-namespaces-reach-the-native-image-test
  (it "keeps the preload namespace outside every other namespace's load"
      ;; It requires the manifest and loads every entrypoint, and an entrypoint
      ;; requires the engine back: required from inside that graph it is a cyclic load.
      (let [requiring (->> (concat (file-seq (io/file "src")) (file-seq (io/file "extensions")))
                           (filter (fn [^java.io.File file]
                                     (and (.isFile file)
                                          (str/ends-with? (.getName file) ".clj")
                                          (not= "native_preload.clj" (.getName file)))))
                           (filter #(str/includes? (slurp %) "internal.extension.native-preload"))
                           (mapv str))]
        (expect (empty? requiring)
                (str "nothing may require the preload namespace: " (pr-str requiring))))))

(defdescribe native-extension-package-resources-test
             (it "keeps the SDK parser and host module on the classpath"
                 (doseq [resource ["blockether/vis/__init__.py"
                                   "blockether/vis/extension_package.py"]]
                   (expect (io/resource resource)))))

(defdescribe
  native-contract-json-resources-test
  ;; A native tool call completed its file edit, then failed to validate the tool
  ;; result because its schema was absent from the linked image.
  (it "ships only runtime resources, never fixtures, in the contract package's own metadata"
      (let [resource
            (io/resource
              "META-INF/native-image/com.blockether/vis-contract/reachability-metadata.json")]
        (expect resource "vis-contract must publish its runtime JSON resource metadata")
        (let [metadata (charred/read-json (slurp resource))
              globs (set (map #(get % "glob") (get metadata "resources")))]

          (expect (= #{"vis-contract/schema/*.json" "vis-contract/oauth/vis-logo.png"} globs))))))

(defdescribe
  native-live-websocket-listener-test
  ;; Jetty discovers even interface listeners with reflection before it binds method handles.
  ;; The native handshake succeeded without dispatching open or message callbacks.
  (it "registers every callback on the pinned Ring listener class"
      (let [listener
            ((requiring-resolve 'ring.adapter.jetty9.websocket/proxy-ws-adapter) {})

            listener-type
            (class listener)

            type-name
            (.getName ^Class listener-type)

            methods
            (filter #(str/starts-with? (.getName ^java.lang.reflect.Method %) "onWebSocket")
                    (.getDeclaredMethods ^Class listener-type))]

        (expect (= "ring.adapter.jetty9.websocket$proxy_ws_adapter$reify__522" type-name))
        (expect (= 7 (count methods)))
        (doseq [^java.lang.reflect.Method method methods]
          (expect (registered-method? (reflection-entries)
                                      type-name
                                      (.getName method)
                                      (mapv #(.getName ^Class %) (.getParameterTypes method))))))))

(defdescribe native-live-websocket-sinks-test
             ;; Jetty creates both sinks with Lookup.findConstructor before it calls the open listener.
             (it "registers the exact constructors used by the pinned Jetty message sinks"
                 (let [parameters
                       ["org.eclipse.jetty.websocket.core.CoreSession"
                        "org.eclipse.jetty.websocket.core.util.MethodHolder" "boolean"]

                       classes
                       (into-array Class
                                   [(Class/forName (first parameters))
                                    (Class/forName (second parameters)) Boolean/TYPE])]

                   (doseq [type
                           ["org.eclipse.jetty.websocket.core.messages.StringMessageSink"
                            "org.eclipse.jetty.websocket.common.internal.ByteBufferMessageSink"]]
                     (expect (.getConstructor (Class/forName type) classes))
                     (expect (registered-constructor? (reflection-entries) type parameters))))))
