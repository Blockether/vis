(ns com.blockether.vis.internal.runtime.guest-access
  "Filesystem admission for guest RPC. The session, not the request, supplies the policy."
  (:require [clojure.string :as str]
            [com.blockether.vis.internal.extension.core :as extension]
            [com.blockether.vis.internal.paths :as paths]
            [com.blockether.vis.internal.sandbox.jail :as jail]
            [com.blockether.vis.internal.workspace.core :as workspace])
  (:import [java.io IOException]
           [java.nio.channels SeekableByteChannel]
           [java.nio.file AccessDeniedException FileSystemException Files InvalidPathException
            LinkOption NoSuchFileException NotDirectoryException Path Paths SecureDirectoryStream
            StandardOpenOption]
           [java.nio.file.attribute BasicFileAttributeView BasicFileAttributes FileAttribute]))

(set! *warn-on-reflection* true)

(def ^:dynamic *scoped-search?*
  "Use session filesystem access for a guest grep, not the host-tool search policy."
  false)

(defn fail!
  ([kind text] (throw (ex-info text {:file/error-type kind})))
  ([kind reason text] (throw (ex-info text {:file/error-type kind :file/error-reason reason}))))

(defn home [env] (or (get-in env [:security-policy :home]) (System/getProperty "user.home")))

(defn expand-home
  "Expand the session home only. The guest cannot supply a different home."
  [env path]
  (if-let [[prefix user] (and (string? path) (re-find #"^(?:\./+)*(~[^/]*)(?=/|$)" path))]
    (if (= "~" user)
      (str (home env) (subs path (count prefix)))
      (fail! "RuntimeError" (str "Could not determine home directory for " user)))
    path))

(defn- path ^Path [x] (Paths/get (str x) (make-array String 0)))

(defn- root [env] (or (workspace/workspace-root env) (workspace/cwd-root)))

(defn- covered? [roots ^Path target] (some #(when % (.startsWith target (path %))) roots))

(defn- scoped-roots
  [env op process-policy]
  (let [built
        (:security-policy env)

        write?
        (= op "file-write")

        automatic?
        #(some-> (get (:path-descriptions process-policy) %)
                 (str/includes? "(automatic, process read-only)"))]

    (if (or (nil? env) (false? (:jail-enabled built)) (true? (:disabled? process-policy)))
      [(str (.getRoot (path (root env))))]
      (concat [(root env) (:session/scratch env)]
              (:allow-read-write process-policy)
              (when-not write? (remove automatic? (:allow-read process-policy)))
              (when-not write? (vals (:project-paths built)))))))

(defn- held?
  [^Path target]
  (or (paths/held-file? target)
      ;; A hard link can also name an inode with a process-owned lock.
      (some (fn [locked]
              (try (Files/isSameFile target (path locked)) (catch NoSuchFileException _ false)))
            (paths/held-files))))

(defn refusal
  "Explain why the resolved path cannot be used for OP, or return nil."
  [env op ^Path target]
  (let [process-policy (jail/live-jail (:session-id env)
                                       (get-in env [:security-policy :process-jail]))]
    (or (when-not (covered? (scoped-roots env op process-policy) target)
          "Path escapes the allowed workspace roots")
        (when (held? target)
          "This Vis process keeps the file locked; opening it would release that lock")
        (jail/deny-refusal env op (str target))
        (when (extension/gate-hooked? :fs/access)
          (:reason (extension/run-gate-hooks :fs/access env {:operation op :path (str target)}))))))

(defn- authorize!
  [env op target]
  (when-let [reason (refusal env op target)]
    (fail! "PermissionError" (str target ": " reason))))

(def ^:private ^"[Ljava.nio.file.LinkOption;" follow (make-array LinkOption 0))

(def ^:private ^"[Ljava.nio.file.LinkOption;" nofollow
  (into-array LinkOption [LinkOption/NOFOLLOW_LINKS]))

(defn- real-path ^Path [^Path source] (.toRealPath source follow))

(defn- real-or-missing
  ^Path [^Path source]
  (try (real-path source)
       (catch NoSuchFileException e
         (if-let [parent (.getParent source)]
           (.normalize (.resolve (real-or-missing parent) (.getFileName source)))
           (throw e)))))

(defn resolve-target!
  "Resolve and authorize REQUESTED. Does not open anything or authorize a later open.
   Returns the requested absolute and canonical paths (the latter can be missing)."
  [env requested op]
  (when-not (string? requested) (fail! "TypeError" "invalid_path" "Give a file path string."))
  (let [source
        (.resolve (path (root env)) (path (expand-home env requested)))

        target
        (real-or-missing source)]

    (authorize! env op target)
    {:requested source :target target}))

(defn file-errors
  "Map filesystem failures to portable file error kinds."
  [input f]
  (try (f)
       (catch NoSuchFileException e
         (fail! "FileNotFoundError"
                (str "[Errno 2] No such file or directory: '" (or (.getFile e) input) "'")))
       (catch NotDirectoryException _
         (fail! "NotADirectoryError" (str "[Errno 20] Not a directory: '" input "'")))
       (catch AccessDeniedException e
         (fail! "PermissionError" (str "[Errno 13] Permission denied: '" (.getFile e) "'")))
       (catch InvalidPathException e (fail! "ValueError" (ex-message e)))
       (catch FileSystemException e
         (fail! (if (= "Not a directory" (.getReason e)) "NotADirectoryError" "OSError")
                (ex-message e)))
       (catch IOException e (fail! "OSError" (ex-message e)))))

(defn- with-directory
  [^Path target f]
  (with-open [directory (Files/newDirectoryStream (.getRoot target))]
    (when-not (instance? SecureDirectoryStream directory)
      (fail! "OSError" "This filesystem does not support safe relative opens."))
    (letfn [(descend [^SecureDirectoryStream parent parts]
              (if-let [^Path part (first parts)]
                (with-open [child (.newDirectoryStream parent part nofollow)]
                  (descend child (next parts)))
                (f parent)))]
      (descend directory (seq target)))))

(defn- relative-attrs
  ^BasicFileAttributes [^SecureDirectoryStream dir ^Path name]
  (.readAttributes ^BasicFileAttributeView
                   (.getFileAttributeView dir name BasicFileAttributeView nofollow)))

(defn- file-key
  [^BasicFileAttributes attrs]
  (or (.fileKey attrs) (fail! "OSError" "This filesystem does not supply file identities.")))

(defn changed!
  [target]
  (fail! "RuntimeError" (str target ": file changed during the call; no edit was written.")))

(defn- named?
  [^Path source ^Path target ^SecureDirectoryStream dir name key parent-key]
  (try (and (= target (real-path source))
            (= key (file-key (relative-attrs dir name)))
            (= key (file-key (Files/readAttributes target BasicFileAttributes ^"[Ljava.nio.file.LinkOption;" nofollow)))
            (= parent-key
               (file-key (Files/readAttributes (.getParent target) BasicFileAttributes ^"[Ljava.nio.file.LinkOption;" nofollow))))
       (catch IOException _ false)))

(defn with-regular-file
  "Open a file under live session policy. F gets :channel, :target, :directory, :name, :file-key,
   and :verify! (checks the named identity and live policy). F must not retain handles."
  [env requested op f]
  (file-errors
    requested
    (fn []
      (let [{^Path source :requested ^Path target :target}
            (resolve-target! env requested op)

            display
            (expand-home env requested)

            write?
            (= "file-write" op)

            parent
            (.getParent target)]

        (when write? (authorize! env "file-read" target))
        (when-not parent
          (fail! "IsADirectoryError" (str "[Errno 21] Is a directory: '" source "'")))
        (let [^BasicFileAttributes named-attrs
              (try (Files/readAttributes target BasicFileAttributes ^"[Ljava.nio.file.LinkOption;" nofollow)
                   (catch NoSuchFileException _ (throw (NoSuchFileException. (str source)))))
              expected (file-key named-attrs)]
          (with-directory parent
            (fn [^SecureDirectoryStream directory]
              (let [name (.getFileName target)
                    ^BasicFileAttributes attrs (relative-attrs directory name)
                    key (file-key attrs)
                    parent-key (file-key (.readAttributes ^BasicFileAttributeView
                                                          (.getFileAttributeView directory BasicFileAttributeView)))
                    verify! (fn []
                              (when-not (named? source target directory name key parent-key)
                                (changed! display))
                              (authorize! env op target)
                              (when write? (authorize! env "file-read" target)))
                    opts (cond-> #{StandardOpenOption/READ LinkOption/NOFOLLOW_LINKS}
                           write? (conj StandardOpenOption/WRITE))]
                (when-not (= expected key) (changed! display))
                (when (.isDirectory attrs)
                  (fail! "IsADirectoryError" (str "[Errno 21] Is a directory: '" source "'")))
                (when-not (.isRegularFile attrs)
                  (fail! "OSError" (str source ": not a regular file.")))
                (verify!)
                (with-open [^SeekableByteChannel channel (try (.newByteChannel directory name opts (make-array FileAttribute 0))
                                         (catch AccessDeniedException _ (throw (AccessDeniedException. (str source)))))]
                  (verify!)
                  (f {:channel channel :target target :directory directory :name name :file-key key :verify! verify!}))))))))))
