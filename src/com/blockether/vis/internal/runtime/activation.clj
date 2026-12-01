(ns com.blockether.vis.internal.runtime.activation
  "Claim the package selection of this gateway's immutable release directory.
   The installer retains retired release directories while a gateway can use them."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [com.blockether.vis.internal.session.runtime :as runtime]
            [com.blockether.vis.internal.util :as util])
  (:import [java.io File InputStream]
           [java.security DigestInputStream MessageDigest]))

(defn- verified-archive
  [^File dir [_ id digest]]
  (let [archive (io/file dir (str id ".tar.gz"))
        ^MessageDigest sha (util/sha256-digest)]
    (when-not (.isFile archive)
      (throw (ex-info "Selected runtime package is missing" {:runtime-id id})))
    (with-open [^InputStream in (DigestInputStream. (io/input-stream archive) sha)]
      (.transferTo in (java.io.OutputStream/nullOutputStream)))
    (when-not (= digest (util/bytes->hex (.digest sha)))
      (throw (ex-info "Selected runtime package digest does not match" {:runtime-id id})))
    {:runtime-id id :digest digest :archive archive}))

(defn activate!
  "Verify the next boot catalog and install its compiled-in guest adapter. A
   release without an optional adapter refuses the package instead of loading code
   or prompts from an unrecognized runtime. An absent catalog selects Python only."
  [package-dir adapters]
  (let [catalog (some-> package-dir (io/file "catalog"))]
    (when (and catalog (.isFile ^File catalog))
      (when (> (.length ^File catalog) 100)
        (throw (ex-info "Runtime package catalog is too large" {})))
      (if-let [row (re-matches #"(babashka) ([0-9a-f]{64})" (str/trim (slurp catalog :encoding "UTF-8")))]
        (let [{:keys [runtime-id] :as artifact} (verified-archive (io/file package-dir) row)
              adapter (get adapters runtime-id)]
          (when-not (and adapter (= runtime-id (:id (runtime/descriptor adapter))))
            (throw (ex-info "This build has no adapter for the selected runtime" {:runtime-id runtime-id})))
          (runtime/install! adapter artifact)
          (runtime/register! adapter))
        (throw (ex-info "Invalid runtime package catalog" {}))))))

(def ^:private boot-catalog
  ;; Optional adapter code is part of the engine, never found in a package.
  (delay (activate! (System/getenv "VIS_RUNTIME_PACKAGE_DIR") {})))

(defn activate-boot-catalog! [] @boot-catalog)
