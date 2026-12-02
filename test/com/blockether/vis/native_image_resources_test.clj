(ns com.blockether.vis.native-image-resources-test
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [com.blockether.vis.internal.inference.runtime :as runtime]
            [lazytest.core :refer [defdescribe expect it]])
  (:import [java.io PushbackReader]))

(defn- build-form
  "The top-level `defn-` form named `fn-name` in build.clj."
  [fn-name]
  (with-open [reader (PushbackReader. (io/reader "build.clj"))]
    (loop []

      (let [form (read {:eof ::eof} reader)]
        (cond (= ::eof form) (throw (ex-info "build.clj function is missing" {:name fn-name}))
              (and (seq? form) (= 'defn- (first form)) (= fn-name (second form))) form
              :else (recur))))))

(defn- native-image-flags
  "The literal resource flags supplied to both native build entrypoints."
  []
  (filter string? (tree-seq coll? seq (build-form 'native-image-args))))

(defn- host-jni-entry
  "build.clj `host-jni-entry?`, evaluated without the build classpath."
  []
  (binding [*ns* (create-ns 'native-image-resources-test.build)]
    (refer-clojure)
    (alias 'str 'clojure.string)
    (eval (build-form 'host-jni-entry?))))

(defdescribe
  native-image-resources-test
  (it
    "excludes ONNX debug symbols while keeping the platform JNI libraries"
    (let [flags
          (native-image-flags)

          exclude
          (some #(when (str/starts-with? % "-H:ExcludeResources=ai/onnxruntime/native/")
                   (subs % (count "-H:ExcludeResources=")))
                flags)]

      (expect (some #(str/starts-with? % "-H:IncludeResources=ai/onnxruntime/native/") flags))
      (expect (string? exclude))
      (when exclude
        (let [pattern (re-pattern exclude)]
          (expect
            (re-matches
              pattern
              "ai/onnxruntime/native/osx-aarch64/libonnxruntime.dylib.dSYM/Contents/Resources/DWARF/libonnxruntime.dylib"))
          (expect (re-matches
                    pattern
                    "ai/onnxruntime/native/osx-x64/libonnxruntime.dylib.dSYM/Contents/Info.plist"))
          (expect (not (re-matches pattern
                                   "ai/onnxruntime/native/osx-aarch64/libonnxruntime.dylib")))
          (expect (not (re-matches pattern
                                   "ai/onnxruntime/native/linux-x64/libonnxruntime.so")))))))
  (it
    "excludes only Sherpa's redundant runtime on shared release platforms"
    (let [exclusions
          (keep #(when (str/starts-with? % "-H:ExcludeResources=")
                   (subs % (count "-H:ExcludeResources=")))
                (native-image-flags))

          sherpa-pattern
          (some #(when (str/starts-with? % "sherpa-onnx/native/") (re-pattern %)) exclusions)]

      (expect sherpa-pattern)
      (when sherpa-pattern
        (doseq [token runtime/shared-platforms]
          (expect (re-matches sherpa-pattern
                              (str "sherpa-onnx/native/" token
                                   "/libonnxruntime."
                                   (if (str/starts-with? token "osx") "dylib" "so")))))
        (doseq [[token library] [["osx-x64" "libonnxruntime.dylib"] ["win-x64" "onnxruntime.dll"]]]
          (expect (not (re-matches sherpa-pattern (str "sherpa-onnx/native/" token "/" library)))))
        (expect (not (re-matches sherpa-pattern
                                 "sherpa-onnx/native/osx-aarch64/libsherpa-onnx-jni.dylib"))))))
  (it
    "strips the macOS Sherpa JNI but keeps the Linux one that sherpa.clj checks by SHA-256"
    (let [host? @(host-jni-entry)]
      (expect (host? "osx-aarch64" "osx-aarch64" "sherpa-onnx/native/osx-aarch64/libsherpa-onnx-jni.dylib"))
      (doseq [tok ["linux-x64" "linux-aarch64"]]
        (expect (not (host? tok tok (str "sherpa-onnx/native/" tok "/libsherpa-onnx-jni.so"))))
        (expect (host? tok tok (str "ai/onnxruntime/native/" tok "/libonnxruntime.so"))))
      (expect (host? "linux-x64" "linux-x86_64" "native/lib/linux-x86_64/cpu/libtokenizers.so"))
      (expect (not (host? "osx-aarch64" "osx-aarch64"
                          "ai/onnxruntime/native/osx-aarch64/libonnxruntime.dylib.dSYM/Contents/Resources/DWARF/libonnxruntime.dylib")))
      (expect (not (host? "osx-aarch64" "osx-aarch64" "ai/onnxruntime/native/linux-x64/libonnxruntime.so"))))))
