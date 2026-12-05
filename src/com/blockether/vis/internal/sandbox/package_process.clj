(ns com.blockether.vis.internal.sandbox.package-process
  "Confine a runtime package with private scratch and an optional control socket."
  (:require [clojure.string :as str]
            [com.blockether.vis.internal.sandbox.jail :as jail]
            [com.blockether.vis.internal.sandbox.jail-native :as native])
  (:import (com.blockether.vis.jail WindowsJail)
           (java.nio.file Files LinkOption Path)
           (java.nio.file.attribute BasicFileAttributes PosixFilePermissions)))

(set! *warn-on-reflection* true)

(def ^:private ^"[Ljava.nio.file.LinkOption;" no-follow
  (into-array LinkOption [LinkOption/NOFOLLOW_LINKS]))

(def ^:private user-only
  (into-array [(PosixFilePermissions/asFileAttribute (PosixFilePermissions/fromString
                                                       "rwx------"))]))

(defn- refuse!
  ([reason] (refuse! reason nil))
  ([reason cause]
   (throw (ex-info (str "Cannot confine the runtime package: " reason)
                   {:type :runtime/confinement :vis/user-error true}
                   cause))))

(defn- windows? [] (str/starts-with? (System/getProperty "os.name") "Windows"))

(defn- delete-tree!
  [^Path dir]
  (when (and dir (Files/exists dir no-follow))
    ;; A Windows junction reports both isDirectory and isOther. Inspect entries
    ;; before opening them so cleanup does not follow a worker-created junction.
    (let [^BasicFileAttributes attributes (Files/readAttributes dir BasicFileAttributes no-follow)]
      (when (and (.isDirectory attributes) (not (.isOther attributes)))
        (with-open [entries (Files/newDirectoryStream dir)]
          (run! delete-tree! entries))))
    (Files/deleteIfExists dir)))

(defn- path ^Path [value] (Path/of (str value) (make-array String 0)))

(defn- close-windows! [^WindowsJail jail] (.close jail) (delete-tree! (.directory jail)))

(defn- prepare-windows!
  [root control? policy]
  (when (some identity
              ((juxt :net-enabled? :proxy-port :worker-proxy-port :loopback-port :keychain?)
                policy))
    (refuse! "Windows does not support network or credential grants for runtime packages."))
  (when (seq (:inbound-ports policy))
    (refuse! "Windows does not support inbound ports for runtime packages."))
  (when (some
          seq
          ((juxt :allow-read :allow-read-write :unix-connect :deny-read :deny-exec :deny-read-rules)
            policy))
    (refuse! "Windows requires private copies instead of host path grants."))
  (let [jail (native/windows-jail (System/getProperty "java.io.tmpdir"))]
    (try (let [scratch (.workDirectory jail)]
           {:windows-jail jail
            :root (path (native/stage-windows-jail! jail root "runtime"))
            :scratch-dir scratch
            :control-socket (when control? (.resolve scratch "ctl"))
            :policy policy
            :close! #(close-windows! jail)})
         (catch Throwable t
           (try (close-windows! jail) (catch Throwable cleanup (.addSuppressed t cleanup)))
           (throw t)))))

(defn- prepare-unix!
  [root control? policy]
  (let [scratch (Files/createTempDirectory "vis-runtime-" user-only)]
    (try (let [socket-dir (when control? (Files/createTempDirectory (path "/tmp") "vrc-" user-only))
               socket (when socket-dir (.resolve socket-dir "ctl"))]

           {:root root
            :scratch-dir scratch
            :control-socket socket
            :policy (cond-> policy
                      true
                      (update :allow-read (fnil conj []) (str root))

                      true
                      (update :deny-write (fnil conj []) (str root))

                      true
                      (update :allow-read-write (fnil conj []) (str scratch))

                      socket
                      (update :allow-read conj (str socket-dir))

                      socket
                      (update :deny-write conj (str socket-dir))

                      socket
                      (assoc :unix-connect [(str socket)]))
            :close! #(try (delete-tree! socket-dir) (finally (delete-tree! scratch)))})
         (catch Throwable t
           (try (delete-tree! scratch) (catch Throwable cleanup (.addSuppressed t cleanup)))
           (throw t)))))

(defn prepare!
  "Prepare `root` for a confined worker. Use the returned :root, :scratch-dir,
   and optional :control-socket in the child's inputs. Call :close! after use."
  [root {:keys [control? policy]}]
  (when (native/jailed?) (refuse! "An inherited jail cannot apply the package policy."))
  (try (if (windows?)
         (prepare-windows! root control? (dissoc policy :disabled?))
         (prepare-unix! root control? (dissoc policy :disabled?)))
       (catch Exception e (if (:vis/user-error (ex-data e)) (throw e) (refuse! (ex-message e) e)))))

(defn worker-limits
  "Return the prepared filesystem and network grants as session worker data."
  [{:keys [windows-jail policy]}]
  (if windows-jail
    {}
    (let [{:keys [read-only read-write network]} (jail/runtime-policy policy)]
      {"filesystem" {"read" (vec (distinct (map str read-only)))
                     "write" (vec (distinct (map str read-write)))}
       "proxy" (boolean (:proxy network))})))

(defn spawn!
  "Start `argv` in the prepared jail. Use :work? for private scratch. Only a host
   path grant can supply :directory. An exact :environment replaces ambient values."
  [{:keys [windows-jail root scratch-dir policy control-socket]} argv
   {:keys [work? directory environment extra-environment pty? rows columns]}]
  (when (and windows-jail directory)
    (refuse! "Windows does not support a host working directory for runtime packages."))
  (let [options (cond-> {:pty? pty? :rows rows :columns columns}
                  environment
                  (assoc :environment (assoc environment "TMPDIR" (str scratch-dir)))

                  (not environment)
                  (assoc :extra-environment
                    (merge {"TMPDIR" (str scratch-dir)} extra-environment)))]
    (try (if windows-jail
           (native/spawn-windows-process! windows-jail
                                          argv
                                          (assoc (select-keys options [:pty? :rows :columns])
                                            :environment (or (:environment options)
                                                             (merge (jail/declared-env policy)
                                                                    (:extra-environment options)))))
           ((if control-socket jail/spawn-worker! jail/spawn!)
             argv (or directory (if work? scratch-dir root)) policy options))
         (catch InterruptedException e (throw e))
         (catch Exception e (refuse! (ex-message e) e)))))
