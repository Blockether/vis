(ns com.blockether.vis.internal.session.checkpoint-test
  (:require [clojure.java.io :as io]
            [com.blockether.vis.internal.paths :as paths]
            [com.blockether.vis.internal.session.checkpoint :as checkpoint]
            [com.blockether.vis.test-temp :as temp]
            [lazytest.core :refer [defdescribe expect it]])
  (:import [java.net URI]
           [java.nio.file FileSystems Files LinkOption]
           [java.nio.file.attribute AclEntry AclEntryType AclFileAttributeView
            PosixFilePermissions]))

(defn- owner-only?
  [^java.io.File file mode]
  (let [path
        (.toPath file)

        opts
        (make-array LinkOption 0)]

    (if (.supportsFileAttributeView (Files/getFileStore path) "posix")
      (= mode (PosixFilePermissions/toString (Files/getPosixFilePermissions path opts)))
      (let [^AclFileAttributeView view (Files/getFileAttributeView path AclFileAttributeView opts)]
        (= [[(.lookupPrincipalByName (.getUserPrincipalLookupService (.getFileSystem path))
                                     (System/getProperty "user.name")) AclEntryType/ALLOW]]
           (mapv (fn [^AclEntry entry]
                   [(.principal entry) (.type entry)])
                 (.getAcl view)))))))

(defdescribe checkpoint-privacy
             (it "creates the catalog, lock and missing parent directories for the owner only"
                 (let [base
                       (io/file (temp/temp-dir "vis-checkpoint-") "state" "checkpoints")

                       id
                       (str (random-uuid))]

                   (with-redefs [paths/sandbox-defs-dir (constantly (str base))]
                     (let [owner (checkpoint/begin-snapshot! id "turn" "worker")
                           snapshot (checkpoint/snapshot-dir id)]

                       (expect (some? owner))
                       (expect (= owner (get (checkpoint/read-catalog id) "owner")))
                       (doseq [dir [(.getParentFile base) base snapshot]]
                         (expect (owner-only? dir "rwx------")))
                       (doseq [file [(checkpoint/snapshot-catalog-file id)
                                     (io/file snapshot "lock")]]
                         (expect (owner-only? file "rw-------"))))))))

(defdescribe unsupported-private-storage
             (it "refuses to create private paths on a file system without access controls"
                 (let [archive (io/file (temp/temp-dir "vis-checkpoint-") "storage.zip")]
                   (with-open [store (FileSystems/newFileSystem (URI/create (str "jar:"
                                                                                 (.toURI archive)))
                                                                {"create" "true"})]
                     (let [path (.getPath store "/state" (make-array String 0))
                           failure (try (paths/create-private-dirs! path)
                                        (catch clojure.lang.ExceptionInfo e (ex-data e)))]

                       (expect (= :vis/private-attributes-unavailable (:type failure)))
                       (expect (not (Files/exists path (make-array LinkOption 0)))))))))
