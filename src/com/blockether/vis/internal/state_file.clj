(ns com.blockether.vis.internal.state-file
  "Read and atomically replace JSON state files."
  (:require [charred.api :as json]
            [clojure.java.io :as io]
            [com.blockether.vis.contract.wire :as wire]
            [com.blockether.vis.internal.paths :as paths])
  (:import [java.io File]
           [java.nio.channels FileChannel]
           [java.nio.file CopyOption Files LinkOption OpenOption StandardCopyOption
            StandardOpenOption]
           [java.nio.file.attribute FileAttribute]))

(defn read-json
  "Read JSON with string keys. Return nil when the file is absent."
  [^File file]
  (when (.isFile file) (json/read-json (slurp file :encoding "UTF-8"))))

(defn write-with-mode!
  "Atomically write JSON with the mode of `mode-source`, or 0600 for a secret."
  [^File file value private? ^File mode-source]
  (let [text (wire/json-str value)]
    (if private?
      (paths/spit-private! file text :atomic? true)
      (do (io/make-parents file)
          (let [tmp (Files/createTempFile (.toPath (.getParentFile (.getAbsoluteFile file)))
                                          ".state-"
                                          ".tmp"
                                          (make-array FileAttribute 0))]
            (try (spit (.toFile tmp) text :encoding "UTF-8")
                 (when (not= file mode-source)
                   (with-open [channel (FileChannel/open tmp
                                                         (into-array OpenOption
                                                                     [StandardOpenOption/WRITE]))]
                     (.force channel true)))
                 (when (and mode-source (.isFile mode-source))
                   (try (Files/setPosixFilePermissions tmp
                                                       (Files/getPosixFilePermissions
                                                         (.toPath mode-source)
                                                         (make-array LinkOption 0)))
                        (catch UnsupportedOperationException _ nil)))
                 (Files/move tmp
                             (.toPath file)
                             (into-array CopyOption
                                         [StandardCopyOption/ATOMIC_MOVE
                                          StandardCopyOption/REPLACE_EXISTING]))
                 nil
                 (finally (Files/deleteIfExists tmp))))))))

(defn write!
  "Atomically replace a JSON state file. Keep its mode, or use 0600 for a secret."
  ([file value] (write! file value false))
  ([file value private?] (write-with-mode! file value private? file)))

(defn delete!
  "Remove a JSON state file. Return true when the file existed."
  [^File file]
  (Files/deleteIfExists (.toPath file)))
