(ns com.blockether.vis.internal.gateway.server.sdk-fs
  "File operations in a session workspace for a named SDK caller."
  (:require [clojure.java.io :as io]
            [com.blockether.vis.internal.extension.core :as extension]
            [com.blockether.vis.internal.gateway.server.http :as http]
            [com.blockether.vis.internal.gateway.server.sdk :as sdk]
            [com.blockether.vis.internal.loop :as lp]
            [com.blockether.vis.internal.sandbox.jail :as jail]
            [com.blockether.vis.internal.workspace.core :as workspace]
            [com.blockether.vis.internal.workspace.read-gate :as read-gate])
  (:import [java.io IOException]
           [java.nio.charset Charset StandardCharsets]
           [java.nio.file AccessDeniedException CopyOption Files LinkOption NoSuchFileException
            OpenOption Path StandardCopyOption StandardOpenOption]
           [java.nio.file.attribute FileAttribute BasicFileAttributes]
           [java.util Base64]))

(defn- path-in
  ^Path [env ^Path root requested operation]
  (let [target (.normalize (.resolve root ^String requested))]
    (when-not (.startsWith target root) (sdk/refuse! 403 :permission-denied))
    ;; Do not operate through a symlink, even if its current target is in the workspace.
    (loop [path target]
      (when (not= path root)
        (when (Files/isSymbolicLink path) (sdk/refuse! 403 :permission-denied))
        (recur (.getParent path))))
    (let [file (binding [workspace/*workspace-root* (str root)
                         workspace/*filesystem-roots* []]
                 (try (workspace/resolve-file-path (str target))
                      (catch clojure.lang.ExceptionInfo _ (sdk/refuse! 403 :permission-denied))))
          path (.toPath ^java.io.File file)
          spelling (str path)]
      (when (or (not (.startsWith path root))
                (and (= operation "file-write") (= path root))
                (jail/deny-refusal env operation spelling)
                (and (extension/gate-hooked? :fs/access)
                     (extension/run-gate-hooks :fs/access env {:operation operation :path spelling})))
        (sdk/refuse! 403 :permission-denied))
      path)))

(def ^:private ^"[Ljava.nio.file.LinkOption;" no-follow (into-array LinkOption [LinkOption/NOFOLLOW_LINKS]))
(def ^:private ^"[Ljava.nio.file.CopyOption;" replace-file
  (into-array CopyOption [StandardCopyOption/REPLACE_EXISTING]))
(def ^:private max-read-bytes (* 16 1024 1024))

(defn- bytes-of ^bytes [^Path path]
  (when-not (Files/isRegularFile path no-follow) (sdk/refuse! 404 :not-a-file))
  (with-open [stream (Files/newInputStream path (into-array OpenOption [LinkOption/NOFOLLOW_LINKS]))]
    (let [value (.readNBytes stream (inc (int max-read-bytes)))]
      (when (> (alength value) max-read-bytes) (sdk/refuse! 413 :payload-too-large))
      value)))

(defn- metadata [^Path path]
  (try
    (let [^BasicFileAttributes attrs (Files/readAttributes path BasicFileAttributes no-follow)]
      {:kind (cond (.isRegularFile attrs) "file" (.isDirectory attrs) "directory" :else "other")
       :size (.size attrs)
       :mtime (/ (.toMillis (.lastModifiedTime attrs)) 1000.0)})
    (catch NoSuchFileException _ nil)))

(defn- fs-handler [op schema]
  (sdk/with-caller schema
    (fn [request _ {:strs [path src dst data encoding append]}]
      (let [sid (sdk/session (get-in request [:path-params :sid]))
            env (lp/env-for sid)
            root (some-> (read-gate/env-root env) io/file .toPath)]
        (when-not root (sdk/refuse! 409 :workspace-unavailable))
        (let [read-path #(path-in env root % "file-read")
              write-path #(path-in env root % "file-write")]
          (try
            (http/json-response
              {:value (case op
                        :read (.encodeToString (Base64/getEncoder) (bytes-of (read-path path)))
                        :read-text (String. (bytes-of (read-path path))
                                            (Charset/forName (or encoding "UTF-8")))
                        :write (let [^bytes bytes (if (= "base64" encoding)
                                                  (.decode (Base64/getDecoder) ^String data)
                                                  (.getBytes ^String data StandardCharsets/UTF_8))]
                                 (Files/write ^Path (write-path path) bytes
                                              ^"[Ljava.nio.file.OpenOption;" (into-array OpenOption
                                                          [StandardOpenOption/CREATE StandardOpenOption/WRITE
                                                           LinkOption/NOFOLLOW_LINKS
                                                           (if append StandardOpenOption/APPEND
                                                               StandardOpenOption/TRUNCATE_EXISTING)]))
                                 (alength bytes))
                        :list (with-open [entries (Files/newDirectoryStream (read-path path))]
                                (mapv (fn [^Path p] (str (.getFileName p))) entries))
                        :copy (let [^Path source (read-path src)
                                    ^Path target (write-path dst)]
                                (when-not (Files/isRegularFile source no-follow) (sdk/refuse! 404 :not-a-file))
                                (Files/copy source target replace-file)
                                (Files/size target))
                        :move (let [^Path source (write-path src)
                                    ^Path target (write-path dst)]
                                (Files/move source target replace-file)
                                nil)
                        :remove (Files/deleteIfExists (write-path path))
                        :mkdir (let [^Path target (write-path path)]
                                 (if (Files/isDirectory target no-follow)
                                   false
                                   (do (Files/createDirectories target (make-array FileAttribute 0)) true)))
                        :stat (metadata (read-path path))
                        :exists (some? (metadata (read-path path))))})
            (catch AccessDeniedException _ (sdk/refuse! 403 :permission-denied))
            (catch NoSuchFileException _ (sdk/refuse! 404 :file-not-found))
            (catch IOException _ (sdk/refuse! 409 :file-operation-failed))))))))

(def handlers
  {[:post "/v1/sessions/:sid/fs/actions/read"] (fs-handler :read "sdk_fs_path")
   [:post "/v1/sessions/:sid/fs/actions/read_text"] (fs-handler :read-text "sdk_fs_text_path")
   [:post "/v1/sessions/:sid/fs/actions/write"] (fs-handler :write "sdk_fs_write")
   [:post "/v1/sessions/:sid/fs/actions/list"] (fs-handler :list "sdk_fs_path")
   [:post "/v1/sessions/:sid/fs/actions/copy"] (fs-handler :copy "sdk_fs_pair")
   [:post "/v1/sessions/:sid/fs/actions/move"] (fs-handler :move "sdk_fs_pair")
   [:post "/v1/sessions/:sid/fs/actions/remove"] (fs-handler :remove "sdk_fs_path")
   [:post "/v1/sessions/:sid/fs/actions/mkdir"] (fs-handler :mkdir "sdk_fs_path")
   [:post "/v1/sessions/:sid/fs/actions/stat"] (fs-handler :stat "sdk_fs_path")
   [:post "/v1/sessions/:sid/fs/actions/exists"] (fs-handler :exists "sdk_fs_path")})
