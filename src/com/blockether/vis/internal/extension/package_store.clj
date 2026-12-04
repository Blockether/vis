(ns com.blockether.vis.internal.extension.package-store
  "Prepare the shared gateway directory for installed extension packages."
  (:require [clojure.java.io :as io]
            [clojure.string :as str])
  (:import [java.nio.charset StandardCharsets]
           [java.nio.file Files LinkOption OpenOption StandardOpenOption]
           [java.nio.file.attribute FileAttribute]))

(def ^:private ignore-rules "# Installed packages and private installer state.\n/*/\n/.*\n")
(defonce ^:private prepare-lock (Object.))

(defn prepare-directory!
  "Create the package store and append Git ignore rules without replacing existing rules."
  [directory]
  (locking prepare-lock
    (let [root (.toPath (io/file directory))
          ignore (.resolve root ".gitignore")]
      (Files/createDirectories root (make-array FileAttribute 0))
      (when (Files/isSymbolicLink ignore)
        (throw (ex-info "Extension ignore rules must not be a symlink." {:path (str ignore)})))
      (let [existing (if (Files/exists ignore (make-array LinkOption 0))
                       (Files/readString ignore StandardCharsets/UTF_8)
                       "")]
        (when-not (str/ends-with? existing ignore-rules)
          (Files/writeString ignore
                             (str (when (and (seq existing) (not (str/ends-with? existing "\n"))) "\n")
                                  ignore-rules)
                             StandardCharsets/UTF_8
                             (into-array OpenOption [StandardOpenOption/CREATE StandardOpenOption/APPEND
                                                     LinkOption/NOFOLLOW_LINKS]))))))
  nil)
