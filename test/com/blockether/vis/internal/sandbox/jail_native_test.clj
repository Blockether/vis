(ns com.blockether.vis.internal.sandbox.jail-native-test
  (:require [charred.api :as json]
            [clojure.java.io :as io]
            [clojure.java.shell :as shell]
            [clojure.string :as str]
            [com.blockether.vis.internal.sandbox.jail-native :as jail]
            [com.blockether.vis.test-temp :as temp]
            [lazytest.core :refer [defdescribe expect it]])
  (:import [com.blockether.vis.jail Bubblewrap Jail JailException JailPolicy$Egress Seatbelt WindowsJail]
           [java.lang.foreign FunctionDescriptor ValueLayout]
           [java.nio.charset StandardCharsets]
           [java.nio.file Files Path]
           [java.security MessageDigest]
           [java.util HexFormat]
           [java.util.zip GZIPOutputStream]
           [org.apache.commons.compress.archivers.tar TarArchiveEntry TarArchiveOutputStream]))

(defn- release-fixture! [archive library]
  (with-open [tar (TarArchiveOutputStream. (GZIPOutputStream. (io/output-stream archive)))]
    (doseq [[name text] [["LICENSE" "Fixture license"] ["libvisjail.dylib" library]]]
      (let [data (.getBytes ^String text StandardCharsets/UTF_8)
            entry (doto (TarArchiveEntry. ^String name) (.setSize (alength data)))]
        (.putArchiveEntry tar entry)
        (.write tar data 0 (alength data))
        (.closeArchiveEntry tar)))))

(defdescribe release-verification
  (it "stages the pinned archive and refuses a different archive before replacing it"
    (let [root (temp/temp-dir "vis-jail-release-test-")
          pinned (io/file root "pinned.tar.gz")
          other (io/file root "other.tar.gz")
          staged (io/file root "classes")
          _ (release-fixture! pinned "Pinned library")
          _ (release-fixture! other "Different library")
          sha (.formatHex (HexFormat/of) (.digest (MessageDigest/getInstance "SHA-256")
                                                  (java.nio.file.Files/readAllBytes (.toPath pinned))))
          program
          `(do (load-file "build.clj")
               (let [var# (fn [name#] (ns-resolve (symbol "build") (symbol name#)))
                     lock# ((var# "jail-lock"))
                     stage# (var# "jail-prebuild")
                     compiled# (atom 0)]
                 (println "Pinned release:" (:tag lock#) (count (:sha256 lock#)))
                 (with-redefs-fn
                   {(var# "jail-classes") ~(str staged)
                    (var# "jail-platform") (constantly "darwin-arm64")
                    (var# "jail-lock") (constantly {:commit "0000000000000000000000000000000000000000"
                                                   :tag "v0.1.0" :sha256 {"darwin-arm64" ~sha}})
                    (var# "compile-jail!") (fn [_#] (swap! compiled# inc))}
                   (fn []
                     (stage# {:archive ~(str pinned)})
                     (stage# {:reuse true})
                     (println "Compile count:" @compiled#)
                     (try (stage# {:archive ~(str other)})
                          (catch clojure.lang.ExceptionInfo e#
                            (println (ex-message e#))))))))
          ;; A file, not `-e`: the Windows `clojure` launcher splits a quoted argument.
          script (doto (io/file root "stage.clj") (spit (pr-str program)))
          {:keys [exit out err]} (shell/sh "clojure" "-M:build" (str script))]
      (expect (zero? exit) (str out err))
      (expect (str/includes? out "Pinned release: v"))
      (expect (str/includes? out "Compile count: 2"))
      (expect (str/includes? out "Jail release archive failed SHA-256 verification."))
      (expect (= "Pinned library" (slurp (io/file staged "vis-jail/prebuilds/darwin-arm64/libvisjail.dylib")))))))

(defdescribe provider-negotiation
  (it "loads a verified provider and refuses an unknown field by name"
    (jail/verify-library!)
    (let [field "unsupported-test-field"
          refusal (try (Jail/requirePolicyFields (into-array String [field]))
                       nil
                       (catch JailException failure failure))]
      (expect (= field (some-> ^JailException refusal (.get "field"))))
      (expect (str/includes? (.getMessage ^JailException refusal) field)))))

(defdescribe policy-compilers
  (it "rejects an unknown policy field before compilation"
    (let [field :unsupported-field
          refusal (try (jail/jail-policy {field true})
                       nil
                       (catch clojure.lang.ExceptionInfo failure failure))]
      (expect (= field (:field (ex-data refusal))))))
  (it "turns policy into the respective network and owner settings"
    (let [policy (jail/jail-policy {:network {:proxy 4040} :inbound [4041] :owner "test-owner"})]
      (expect (= 4040 (Bubblewrap/proxyPort policy)))
      (expect (= 4041 (Bubblewrap/inboundPort policy)))
      (expect (str/includes? (Seatbelt/compile policy) "com.blockether.vis.jail.owner.test-owner")))
    (expect (= JailPolicy$Egress/OFF (.egress (jail/jail-policy {})))))
  (it "binds system libraries once and retains their loader alias"
      (let [alias (Path/of "/lib" (make-array String 0))]
        (when (and (= "Linux" (System/getProperty "os.name"))
                   (Files/isSymbolicLink alias)
                   (= "/usr/lib" (str (.toRealPath alias (make-array java.nio.file.LinkOption 0)))))
          (let [args (Bubblewrap/compile (jail/jail-policy {:exec-root "/tmp"}))]
            (expect (some #{["--symlink" "/usr/lib" "/lib"]} (partition 3 1 args)))
            (expect (some #(re-matches #"/usr/lib/.+\.so(?:\..+)?" %) args))
            (expect (not-any? #(str/starts-with? % "/lib/") args)))))))

(defn- descriptors [^Class owner field-name]
  (let [field (.getDeclaredField owner field-name)]
    (.setAccessible field true)
    (vals (.get field nil))))

(defn- shape [^FunctionDescriptor descriptor]
  (let [layout {ValueLayout/JAVA_INT "jint" ValueLayout/ADDRESS "void*"}]
    {"returnType" (layout (.orElseThrow (.returnLayout descriptor)))
     "parameterTypes" (mapv layout (.argumentLayouts descriptor))}))

(defdescribe native-metadata
  (it "registers every FFM descriptor used by the Vis jail"
    (let [metadata (json/read-json
                     (slurp (io/resource "META-INF/native-image/com.blockether/vis-jail/reachability-metadata.json")))
          declared (set (get-in metadata ["foreign" "downcalls"]))
          emitted (into #{} (map shape)
                        (concat (descriptors Jail "SIGNATURES")
                                (descriptors Jail "OPTIONAL_SIGNATURES")
                                (descriptors WindowsJail "SIGNATURES")
                                (descriptors (Class/forName "com.blockether.vis.jail.JailProvider") "SIGNATURES")
                                (descriptors (Class/forName "com.blockether.vis.jail.WindowsLibrary") "SIGNATURES")))]
      (expect (= declared emitted)))))
