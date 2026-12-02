(ns com.blockether.vis.internal.speech.sherpa-test
  (:require [clojure.data.json :as json]
            [clojure.java.io :as io]
            [clojure.set :as set]
            [clojure.string :as str]
            [com.blockether.vis.internal.inference.runtime :as runtime]
            [com.blockether.vis.internal.speech.sherpa :as sherpa]
            [com.blockether.vis.internal.speech.tts]
            [com.blockether.vis.test-network-guard :as network-guard]
            [lazytest.core :refer [defdescribe expect it]])
  (:import [ai.onnxruntime OrtEnvironment]
           [com.blockether.vis.internal.speech.tts GenerationCallback LiveGenerationCallback]
           [com.k2fsa.sherpa.onnx VersionInfo]
           [java.io File OutputStream]
           [java.nio.charset StandardCharsets]
           [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]
           [java.security MessageDigest]
           [java.util Arrays HexFormat]
           [java.util.jar JarEntry JarFile]))

(defn- refused
  "The ex-info a lookup throws, as data — a platform sherpa has no library for
   must be REFUSED by name, never guessed into a download that 404s."
  [f]
  (try (f) :not-thrown (catch clojure.lang.ExceptionInfo e (:type (ex-data e)))))

;; Issue #143: `deps.edn` used to depend on all five of sherpa's native jars, so
;; every machine downloaded 51 MB of libraries to load the 10 MB it can run, and
;; four foreign platforms' libraries sat on every classpath and in every uberjar.
(defdescribe platform-token-test
             (it "answers the directory name sherpa's own loader looks under"
                 (expect (= "osx-aarch64" (sherpa/platform-token "Mac OS X" "aarch64")))
                 (expect (= "osx-aarch64" (sherpa/platform-token "Darwin" "arm64")))
                 (expect (= "osx-x64" (sherpa/platform-token "Mac OS X" "x86_64")))
                 (expect (= "linux-x64" (sherpa/platform-token "Linux" "amd64")))
                 (expect (= "linux-aarch64" (sherpa/platform-token "Linux" "aarch64")))
                 (expect (= "win-x64" (sherpa/platform-token "Windows 11" "amd64"))))
             (it "keeps the ORDER of LibraryUtils.getOsArch(), which two arches depend on"
                 ;; x86_64 must match the x64 branch before the x86 one, and arm64 is
                 ;; win-arm64 on Windows but linux-aarch64 everywhere else.
                 (expect (= "linux-x86" (sherpa/platform-token "Linux" "x86")))
                 (expect (= "win-arm64" (sherpa/platform-token "Windows 11" "aarch64")))
                 (expect (= "linux-arm" (sherpa/platform-token "Linux" "armv7l"))))
             (it "refuses a platform it has no name for instead of guessing one"
                 (expect (= :speech/unsupported-platform
                            (refused #(sherpa/platform-token "Solaris" "sparc"))))
                 (expect (= :speech/unsupported-platform
                            (refused #(sherpa/platform-token "Linux" "riscv64"))))))

(defdescribe library-names-test
             (it "names both libraries the way sherpa maps them for this OS"
                 (let [[runtime jni] (sherpa/library-names)]
                   ;; the ONNX Runtime is FIRST because sherpa loads it before its own
                   ;; JNI, so a system copy cannot win
                   (expect (= (System/mapLibraryName "onnxruntime") runtime))
                   (expect (= (System/mapLibraryName "sherpa-onnx-jni") jni)))))

;; Regression: Linux x64 run 36358782219 linked Sherpa v1.13.8 against ORT 1.30
;; and failed because its sole versioned import was OrtGetApiBase@VERS_1.28.2.
(defn- synthetic-linux-jni
  "Small pinned version-reference fixture for both Linux staging paths."
  []
  (let [^bytes original
        (byte-array 48)

        old-version
        (.getBytes "VERS_1.28.2" StandardCharsets/US_ASCII)

        new-version
        (.getBytes "VERS_1.30.0" StandardCharsets/US_ASCII)

        old-hash
        (byte-array (map unchecked-byte [0x82 0xfe 0x7b 0x02]))

        new-hash
        (byte-array (map unchecked-byte [0x80 0xc6 0x7b 0x02]))]

    (System/arraycopy old-version 0 original 4 (alength old-version))
    (System/arraycopy old-hash 0 original 32 (alength old-hash))
    (let [^bytes expected (aclone original)]
      (System/arraycopy new-version 0 expected 4 (alength new-version))
      (System/arraycopy new-hash 0 expected 32 (alength new-hash))
      {:original original
       :expected expected
       :compat {:sha256 (.formatHex (HexFormat/of)
                                    (.digest (MessageDigest/getInstance "SHA-256") original))
                :version-offset 4
                :hash-offset 32}})))

(defdescribe
  linux-ort-symbol-patch-test
  (it "changes only the pinned symbol version and its GNU ELF hash"
      (let [{:keys [original expected compat]}
            (synthetic-linux-jni)

            ^bytes actual
            (aclone ^bytes original)

            ^bytes changed
            (aclone ^bytes original)]

        (expect (identical? actual (#'sherpa/compatible-linux-jni! "linux-x64" actual compat)))
        (expect (Arrays/equals ^bytes expected actual))
        (aset-byte changed 40 (unchecked-byte 1))
        (let [^bytes unchanged (aclone changed)]
          (expect (= :speech/native-incompatible
                     (try (#'sherpa/compatible-linux-jni! "linux-x64" changed compat)
                          nil
                          (catch clojure.lang.ExceptionInfo e (:type (ex-data e))))))
          (expect (Arrays/equals unchanged changed)))))
  (it "patches the native image's embedded Linux JNI before staging it"
      ;; Regression: Linux ARM64 native run 36363290772 embedded the unpatched JNI.
      (let [{:keys [original expected compat]}
            (synthetic-linux-jni)

            ^File upstream
            (File/createTempFile "vis-sherpa-embedded-" ".so")

            ^File dir
            (.toFile (Files/createTempDirectory "vis-sherpa-staging-" (make-array FileAttribute 0)))

            lib
            (second (sherpa/library-names))

            resource
            (str "sherpa-onnx/native/linux-x64/" lib)

            ^File staged
            (io/file dir lib)

            previous
            (System/getProperty sherpa/native-path-property)]

        (try (with-open [^OutputStream out (io/output-stream upstream)]
               (.write out ^bytes original))
             (with-redefs-fn {#'sherpa/linux-ort-symbol-patches {"linux-x64" compat}
                              #'sherpa/installed? (constantly false)
                              #'sherpa/embedded? (constantly true)
                              #'runtime/ensure-ort! (constantly {:dir (.getAbsolutePath dir)})
                              #'io/resource (fn [name]
                                              (when (= resource name) (.toURL (.toURI upstream))))}
               (fn []
                 (expect (= :embedded (:source (#'sherpa/provision! "linux-x64"))))))
             (expect (Arrays/equals ^bytes expected (Files/readAllBytes (.toPath staged))))
             (finally (if previous
                        (System/setProperty sherpa/native-path-property previous)
                        (System/clearProperty sherpa/native-path-property))
                      (.delete staged)
                      (.delete dir)
                      (.delete upstream))))))

(defdescribe
  ensure-native-test
  (it "provisions this platform's JNI beside ONNX Runtime Java 1.30"
      ;; First speech use intentionally downloads the upstream platform jar when
      ;; it is not already embedded or cached in this JVM.
      (binding [network-guard/*allow-network* true]
        (let [{:keys [source platform dir]} (sherpa/ensure-native!)]
          (expect (contains? #{:property :embedded :downloaded} source))
          (expect (= (sherpa/platform-token) platform))
          (when dir (expect (sherpa/installed? dir)))
          (expect (= sherpa/version (VersionInfo/getVersion)))
          (when (contains? runtime/shared-platforms platform)
            (expect (= dir (System/getProperty runtime/ort-native-path-property)))
            (expect (= dir (System/getProperty sherpa/native-path-property)))
            (expect (= runtime/ort-version (.getVersion (OrtEnvironment/getEnvironment))))))))
  (it "is idempotent — the pair is provisioned once per JVM"
      (binding [network-guard/*allow-network* true]
        (expect (= (sherpa/ensure-native!) (sherpa/ensure-native!)))))
  (it
    "shares a complete custom Java ONNX directory with Sherpa"
    (when (contains? runtime/shared-platforms (sherpa/platform-token))
      (let [chosen
            (str (io/file (System/getProperty "java.io.tmpdir") "vis-custom-onnx-runtime"))

            previous-ort
            (System/getProperty runtime/ort-native-path-property)

            previous-sherpa
            (System/getProperty sherpa/native-path-property)

            staged
            (atom [])]

        (try (System/setProperty runtime/ort-native-path-property chosen)
             (System/clearProperty sherpa/native-path-property)
             (with-redefs [sherpa/installed?
                           (constantly false)

                           sherpa/embedded?
                           (constantly true)

                           sherpa/native-dir
                           (constantly (str chosen "-default"))

                           runtime/ensure-ort!
                           (constantly {:source :property :dir chosen})

                           sherpa/install-embedded-jni!
                           (fn [token dir]
                             (swap! staged conj [token dir]))]

               (let [answer (#'sherpa/provision! (sherpa/platform-token))]
                 (expect (= chosen (:dir answer)))
                 (expect (= chosen (System/getProperty sherpa/native-path-property)))
                 (expect (= [[(sherpa/platform-token) chosen]] @staged))))
             (finally (if previous-ort
                        (System/setProperty runtime/ort-native-path-property previous-ort)
                        (System/clearProperty runtime/ort-native-path-property))
                      (if previous-sherpa
                        (System/setProperty sherpa/native-path-property previous-sherpa)
                        (System/clearProperty sherpa/native-path-property)))))))
  (it
    "turns off ONNX Runtime telemetry for a user-supplied Sherpa directory"
    ;; This branch does not call ensure-ort!. A telemetry thread that stays on
    ;; uploads usage data and can abort the process at exit.
    (let [previous (System/getProperty sherpa/native-path-property)
          calls (atom 0)]
      (try (System/setProperty sherpa/native-path-property "/user/sherpa")
           (with-redefs [sherpa/installed? (constantly true)
                         runtime/telemetry-off! #(swap! calls inc)]
             (expect (= :property (:source (#'sherpa/provision! (sherpa/platform-token)))))
             (expect (= 1 @calls)))
           (finally (if previous
                      (System/setProperty sherpa/native-path-property previous)
                      (System/clearProperty sherpa/native-path-property))))))
  (it "carries NO other platform's libraries"
      ;; the classpath is where the 51 MB used to sit: every foreign platform
      ;; must be absent from it, downloaded or not.
      (doseq [other (disj sherpa/published-platforms (sherpa/platform-token))]
        (expect (not (sherpa/embedded? other))))))

(defdescribe
  jar-url-test
  (it "fetches the native jar from its publisher and never from a Vis host"
      ;; espeak-ng is GPL-3 and compiled INTO libsherpa-onnx-jni - 10 `espeak_*`
      ;; symbols and its data paths are in the shipped library - so this jar is
      ;; the one artifact the voice pack must NOT mirror: the user gets it from
      ;; the project that published it.
      (let [url (sherpa/jar-url "osx-aarch64")]
        (expect (str/starts-with? url "https://jitpack.io/com/github/k2-fsa/sherpa-onnx/"))
        (expect (str/ends-with? url
                                (str "sherpa-onnx-native-lib-osx-aarch64-v" sherpa/version ".jar")))
        (expect (not (str/includes? url "Blockether"))))))

;; Regression, user report: voice failed with a linker error after the model was installed and
;; kept failing until Vis was restarted. The JVM caches a failed static initializer, so that
;; state is real - what was missing is a refusal that says so instead of a stack trace.
(defdescribe
  a-linker-failure-is-advice-test
  (it "asks for a restart only when the process really cannot recover"
      (let [linker
            (sherpa/native-failure (NoClassDefFoundError. "com/k2fsa/sherpa/onnx/OfflineTts"))

            other
            (sherpa/native-failure (java.io.IOException. "connection reset"))]

        (expect (true? (:is-restart-required (ex-data linker))))
        (expect (false? (:is-restart-required (ex-data other))))
        (expect (str/includes? (:remediation (ex-data other)) sherpa/native-dir-env))))
  (it "passes a working call straight through and only translates what it must"
      (with-redefs [sherpa/ensure-native! (constantly true)]
        (expect (= :spoken (sherpa/call-native (constantly :spoken))))
        (let [ordinary (try (sherpa/call-native
                              #(throw (ex-info "no such voice" {:type :speech-tts/unknown-voice})))
                            nil
                            (catch Throwable t t))]
          (expect (= :speech-tts/unknown-voice (:type (ex-data ordinary)))
                  "an engine's own refusal is not dressed up as a native failure")))))

;; ── the JNI's view of the API jar ────────────────────────────────────────────

(def ^:private metadata-resource
  "Where the native image build reads voice reachability metadata."
  "META-INF/native-image/com.blockether/vis-speech/reachability-metadata.json")

(defn- registered
  "Every type the metadata hands to the JNI, and the whole entry by type."
  []
  (let [url (io/resource metadata-resource)]
    (when-not url
      (throw (ex-info "Core voice ships no reachability metadata." {:resource metadata-resource})))
    (into {}
          (map (juxt :type identity))
          (:reflection (json/read-str (slurp url) :key-fn keyword)))))

(defn- sherpa-type?
  "Types of sherpa's own API, as opposed to the one class of OURS the JNI calls
   back into."
  [^String type-name]
  (str/starts-with? type-name "com.k2fsa.sherpa.onnx."))

(defn- api-types
  "Every class of sherpa's API jar, read from the jar `VersionInfo` came from.
   The JNI may ask for any of them BY NAME, so the metadata has to name them all."
  []
  (let [^Class api
        VersionInfo

        location
        (.. api getProtectionDomain getCodeSource getLocation)

        jar
        (io/file (.toURI location))]

    (if (.isDirectory jar)
      (throw (ex-info "sherpa is on the classpath as a directory, not its jar." {:path (str jar)}))
      (with-open [zip (JarFile. jar)]
        (into (sorted-set)
              (comp (map #(.getName ^JarEntry %))
                    (filter #(and (str/starts-with? % "com/k2fsa/sherpa/onnx/")
                                  (str/ends-with? % ".class")))
                    (map #(-> ^String %
                              (subs 0 (- (count %) 6))
                              (str/replace "/" "."))))
              (enumeration-seq (.entries zip)))))))

;; Regression, user report: speaking and listening failed in the SHIPPED BINARY
;; with the models already installed, and restarting Vis was the only cure
;; anyone found. sherpa's JNI reads its own Java API by name - GetFieldID
;; "model", FindClass "com/k2fsa/sherpa/onnx/WaveData" - and native-image keeps
;; no name it cannot see used, so the image linked and then could not speak.
(defdescribe
  jni-metadata-test
  (it "hands the JNI every type sherpa's API jar carries"
      (let [known
            (registered)

            api
            (api-types)]

        (expect (seq api) "no sherpa classes were found - the API jar is not on this classpath")
        (expect (= api (into (sorted-set) (filter sherpa-type?) (keys known)))
                (str "reachability-metadata.json no longer matches sherpa-onnx-jvm."
                     "\n  missing: " (pr-str (set/difference api (set (keys known))))
                     "\n  gone from the jar: "
                     (pr-str (set/difference (into #{} (filter sherpa-type?) (keys known)) api))))))
  (it "registers the class sherpa calls BACK into, under the name it really has"
      ;; Regression, same report: with every sherpa type registered the image
      ;; got as far as printing its config and then died inside the first
      ;; progress callback. sherpa asks for that method with GetMethodID on OUR
      ;; class, so the class needs a name a build cannot change and metadata of
      ;; its own - a `reify` had neither.
      (let [known (registered)]
        (doseq [callback (map #(.getName ^Class %) [GenerationCallback LiveGenerationCallback])]
          (expect (get known callback) (str callback " is not registered for JNI"))
          (expect (:jniAccessible (get known callback)))
          (expect (:allDeclaredMethods (get known callback)))
          (expect (some #(and (= "invoke" (:name %)) (= ["float[]"] (:parameterTypes %)))
                        (:methods (get known callback)))))))
  (it "asks for the members the JNI looks up, not merely for the class"
      ;; A type registered without its MEMBERS is the failure the user hit: the
      ;; class is in the image and `GetFieldID` still finds nothing, so the model
      ;; path arrives EMPTY and what follows is a segfault rather than a message.
      ;; These lists came from a tracing agent run over all three paths.
      (let [known
            (registered)

            thin
            (remove (fn [[type-name e]]
                      (or (not (sherpa-type? type-name))
                          (and (:jniAccessible e)
                               (:allDeclaredFields e)
                               (:allDeclaredMethods e)
                               (:allDeclaredConstructors e))))
              known)

            fields
            (fn [type-name]
              (into #{} (map :name) (:fields (get known type-name))))]

        (expect (empty? thin)
                (str "registered too thinly to speak through: " (pr-str (mapv key thin))))
        (expect (contains? (fields "com.k2fsa.sherpa.onnx.OfflineTtsModelConfig") "pocket")
                "the pocket-tts config is read off this field, by that name")
        (expect (set/subset? #{"lmFlow" "lmMain" "encoder" "decoder" "textConditioner" "vocabJson"
                               "tokenScoresJson"}
                             (fields "com.k2fsa.sherpa.onnx.OfflineTtsPocketModelConfig"))
                "every pocket-tts model path is read field by field")
        (expect (set/subset? #{"model" "tokens" "dataDir"}
                             (fields "com.k2fsa.sherpa.onnx.OfflineTtsVitsModelConfig")))
        (expect (set/subset? #{"referenceAudio" "referenceText" "extra"}
                             (fields "com.k2fsa.sherpa.onnx.GenerationConfig")))))
  (it "hands the JNI every class of the walk sherpa makes through `extra`"
      ;; sherpa iterates that map FROM C++ by the concrete class it finds: the
      ;; map, the entry set it answers with, the iterator, the entry. `tts` hands
      ;; it a LinkedHashMap because those four names are the same at any size.
      (let [known
            (registered)

            member
            (fn [type-name method]
              (some #(= method (:name %)) (:methods (get known type-name))))]

        (expect (member "java.util.LinkedHashMap" "entrySet"))
        (expect (member "java.util.LinkedHashMap$LinkedEntrySet" "iterator"))
        (expect (member "java.util.LinkedHashMap$LinkedHashIterator" "hasNext"))
        (expect (member "java.util.LinkedHashMap$LinkedEntryIterator" "next"))
        (expect (member "java.util.LinkedHashMap$Entry" "getKey"))
        (expect (member "java.util.LinkedHashMap$Entry" "getValue"))))
  (it "registers a whole class when the name the JNI asks for belongs to a bridge"
      ;; Regression, the same segfault one step further in: sherpa asks the iterator
      ;; for `next` with the signature ()Ljava/lang/Object;, and on LinkedEntryIterator
      ;; that is the BRIDGE the compiler writes beside the covariant ()Ljava/util/Map$Entry;.
      ;; A member entry names a method by name and parameter types, which resolves to the
      ;; covariant one alone, so GetMethodID answered null - and sherpa calls it anyway.
      (let [known
            (registered)

            hidden-bridges
            (fn [[type-name entry]]
              (when-not (:allDeclaredMethods entry)
                (when-let [^Class c (try (Class/forName type-name) (catch Throwable _ nil))]
                  (for [{member :name argument-types :parameterTypes} (:methods entry)
                        :let [same-shape (filter (fn [^java.lang.reflect.Method m]
                                                   (and (= member (.getName m))
                                                        (= (count argument-types)
                                                           (alength (.getParameterTypes m)))))
                                                 (.getDeclaredMethods c))]
                        :when (some (fn [^java.lang.reflect.Method m]
                                      (.isBridge m))
                                    same-shape)]

                    (str type-name "." member)))))

            hidden
            (vec (mapcat hidden-bridges known))]

        (expect (empty? hidden)
                (str "the JNI can ask for a bridge this file cannot name - register the whole"
                     " class with allDeclaredMethods: "
                     hidden))))
  (it "hands the JNI the JDK names sherpa's C++ asks for without checking"
      ;; Regression, same report: the callback returns an Integer and sherpa
      ;; calls `intValue` on it through a method id it never tests for null, so
      ;; an unregistered `java.lang.Integer` is not an error message but a
      ;; segfault inside the JNI call trampoline. `String` is the array a
      ;; transcript comes back in, and the throwables are how it reports.
      (let [known
            (registered)

            member
            (fn [type-name method]
              (some #(= method (:name %)) (:methods (get known type-name))))]

        (expect (member "java.lang.Integer" "intValue")
                "Integer.intValue is what the progress callback's answer is read with")
        (expect (:jniAccessible (get known "java.lang.String")))
        (doseq [thrown ["java.lang.Exception" "java.lang.NullPointerException"
                        "java.lang.RuntimeException"]]
          (expect (member thrown "<init>") (str thrown " cannot be thrown from the JNI"))))))
