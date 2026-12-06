(ns com.blockether.vis.internal.extension.worker-transport
  "Start and frame a confined extension worker."
  (:require [charred.api :as json]
            [clojure.java.io :as io]
            [com.blockether.vis.contract.wire :as wire]
            [com.blockether.vis.internal.extension.approval :as approval]
            [com.blockether.vis.internal.foundation.shell :as shell]
            [com.blockether.vis.internal.gateway.runtime :as build]
            [com.blockether.vis.internal.paths :as paths]
            [com.blockether.vis.internal.session.checkpoint :as checkpoint]
            [com.blockether.vis.internal.runtime.packages :as packages]
            [com.blockether.vis.internal.sandbox.gateway :as sandbox]
            [com.blockether.vis.internal.sandbox.jail :as jail]
            [com.blockether.vis.internal.sandbox.jail-native :as native]
            [com.blockether.vis.internal.sandbox.policy :as security]
            [com.blockether.vis.internal.workspace.core :as workspace])
  (:import [java.io BufferedReader File IOException InputStream OutputStream Writer]
           [java.net StandardProtocolFamily UnixDomainSocketAddress]
           [java.nio ByteBuffer]
           [java.nio.channels ServerSocketChannel SocketChannel]
           [java.nio.file Files Path]
           [java.nio.file.attribute FileAttribute PosixFilePermissions]))

(set! *warn-on-reflection* true)

(def ^:private ^:const max-line (* 48 1024 1024))

(defn read-frame!
  ([input] (read-frame! input nil))
  ([^BufferedReader input byte-limit]
   (let [limit
         (long (or byte-limit max-line))

         buffer
         (StringBuilder.)]

     (loop []

       (let [ch (.read input)]
         (cond (= -1 ch) (throw (ex-info "The extension worker exited." {:type ::worker-exit}))
               (= 10 ch) (let [text (.toString buffer)]
                           (when (and byte-limit
                                      (> (alength
                                           (.getBytes text java.nio.charset.StandardCharsets/UTF_8))
                                         limit))
                             (throw (ex-info "The extension frame exceeds the limit." {})))
                           (json/read-json text))
               (>= (.length buffer) limit) (throw (ex-info "The extension frame exceeds the limit."
                                                           {}))
               :else (do (.append buffer (char ch)) (recur))))))))

(defn write-frame!
  [^Writer out frame]
  (let [text (wire/json-str frame)]
    (when (> (count text) max-line) (throw (ex-info "The extension frame exceeds the limit." {})))
    (locking out
      (.write out ^String text)
      (.write out (int 10))
      (.flush out))))

(defn- socket-input
  ^InputStream [^SocketChannel channel]
  (proxy [InputStream] []
    (read
      ([] (let [data (byte-array 1)]
            (if (neg? (.read channel (ByteBuffer/wrap data))) -1 (bit-and (aget data 0) 255))))
      ([data] (.read channel (ByteBuffer/wrap data)))
      ([data offset length] (.read channel (ByteBuffer/wrap data offset length))))))

(defn- socket-output
  ^OutputStream [^SocketChannel channel]
  (let [send (fn [^ByteBuffer bytes]
               (while (.hasRemaining bytes) (.write channel bytes)))]
    (proxy [OutputStream] []
      (write
        ([data] (send (ByteBuffer/wrap (if (bytes? data) data (byte-array [(unchecked-byte data)])))))
        ([data offset length] (send (ByteBuffer/wrap data offset length)))))))

(defn- accept!
  ^SocketChannel [^ServerSocketChannel server ^Process process timeout-ms]
  (.configureBlocking server false)
  (let [end (+ (System/nanoTime) (* 1000000 (long timeout-ms)))]
    (loop []
      (or (.accept server)
          (if (and (.isAlive process) (< (System/nanoTime) end))
            (do (Thread/sleep 10) (recur))
            (throw (ex-info "The extension worker did not connect." {})))))))

(defn- clean!
  [^Path dir]
  (try (checkpoint/delete-tree! (.toFile dir)) (catch IOException _ nil)))

(defn- workspace-directory
  [name path]
  (when (some? path)
    (let [^File file (io/file path)]
      (when (and (.isAbsolute file) (.isDirectory file) (= (.getPath file) (.getCanonicalPath file)))
        (try (:path (security/extension-grant name
                                              {"path" (.getPath file) "mode" "read" "reason" "Workspace root."}
                                              {:home (System/getProperty "user.home") :vis-home (paths/vis-home)}))
             (catch clojure.lang.ExceptionInfo t
               (when-not (= ::security/bad-grant (:type (ex-data t))) (throw t))))))))

(defn workspace-access
  "Resolve an approved workspace grant against the session's current directory and jail limits."
  [{:keys [workspace-mode workspace-env declaration root]}]
  (when (and workspace-mode (approval/active-snapshot? (.toPath ^File root)))
    (let [name (get declaration "name")]
      (when-let [cwd (workspace-directory name (workspace/workspace-root workspace-env))]
        (let [session (:security-policy workspace-env)
              policy (jail/live-jail (:session-id workspace-env) (:process-jail session))
              configured (into [] (comp (keep (partial workspace-directory name)) (distinct))
                               (:workspace-roots session))
              roots (into [cwd] (remove #{cwd}) configured)
              write? (and (= "read_write" workspace-mode)
                          (not (:write-limited? policy))
                          (empty? (:write-rules policy)))
              writable (when write?
                         (let [permitted (cond-> (set (:allow-read-write policy))
                                           (not (some #{cwd} (:allow-read policy))) (conj cwd))]
                           (into [] (filter permitted) roots)))
              read-only (remove (set writable) roots)
              ;; A read-only root can be inside a writable root. Keep its writes closed.
              protected (when (seq writable)
                          (concat read-only (map #(str (io/file % ".vis")) writable)))]
          {:cwd cwd
           :policy (-> (select-keys policy [:deny-read :deny-write :deny-read-rules :deny-write-rules :deny-exec])
                       (assoc :allow-read (vec read-only) :allow-read-write writable)
                       (update :deny-write #(into (vec %) protected)))})))))

(defn- program-path!
  [^Path dir programs]
  (when (seq programs)
    (let [bin (Files/createDirectory (.resolve dir "bin") (make-array FileAttribute 0))]
      (doseq [[name path] programs]
        (Files/createSymbolicLink (.resolve bin ^String name)
                                  (.toPath (io/file path))
                                  (make-array FileAttribute 0)))
      (str bin))))

(defn start!
  "Launch the registered extension command with the verified package and one private socket."
  [{:keys [descriptor root declaration startup-timeout-ms workspace-access source-dir loose-access
           destination-policy-fn]}]
  (when-let [reason (or (when (native/jailed?)
                          "An inherited jail cannot apply the extension worker policy.")
                        (jail/unenforceable-reason))]
    (throw (ex-info reason {:type :runtime/confinement :vis/user-error true})))
  (packages/verify! descriptor)
  (let [source-directory
        (when source-dir
          (or (workspace-directory (get declaration "name" "Loose source") source-dir)
              (throw (ex-info "Use a confined directory for the loose extension source."
                              {:path source-dir}))))

        programs
        (or (:programs loose-access)
            (approval/executable-paths! descriptor (.toPath ^java.io.File root) declaration)
            {})

        base
        (.toPath (.getCanonicalFile (io/file "/tmp")))

        attrs
        (into-array FileAttribute
                    [(PosixFilePermissions/asFileAttribute (PosixFilePermissions/fromString
                                                             "rwx------"))])

        dir
        (Files/createTempDirectory base "vis-ext-" attrs)

        socket
        (.resolve dir "control")

        process
        (volatile! nil)

        proxy-token
        (when (and destination-policy-fn (not (:direct-network? loose-access)))
          (str (random-uuid)))]

    (try
      (with-open [server (ServerSocketChannel/open StandardProtocolFamily/UNIX)]
        (.bind server (UnixDomainSocketAddress/of socket))
        (let [scratch (Files/createDirectory (.resolve dir "scratch") (make-array FileAttribute 0))
               boot (cond-> [(str (:runtime-dir descriptor)) (str root)]
                     source-directory
                     (conj source-directory))
              locations
              {:run-directory (str dir) :control-socket (str socket) :boot-read-paths boot}
              argv (packages/expand-command
                     descriptor
                     :extension
                     {:control_socket socket :package_dir root :scratch_dir scratch})
              files (vec (vals programs))
              base-policy (-> (:policy workspace-access)
                              (update :allow-read #(into boot %))
                              (update :allow-read-write #(into (vec %) (:write-paths loose-access)))
                              (update :deny-write #(into boot %))
                              (assoc :exec-files files
                                     :env-values (when destination-policy-fn
                                                   (assoc (:environment loose-access) "PATH" ""))
                                     :exec-root (str (:runtime-dir descriptor))
                                     :net-enabled? (true? (:direct-network? loose-access))))
              base-policy (cond-> base-policy
                            proxy-token
                            (assoc :proxy-port
                              (sandbox/ensure-proxy!) :proxy-token
                              (sandbox/register-session! proxy-token
                                                         (constantly {:destination-policy-fn
                                                                      destination-policy-fn}))))
              policy (jail/runtime-worker-policy base-policy locations locations)
              environment (cond-> (merge (:environment loose-access)
                                          {"PATH" (or (when loose-access (program-path! dir programs)) "")
                                           "VIS_EXTENSION_EXECUTABLES" (wire/json-str programs)
                                           "TMPDIR" (str scratch)})
                            source-directory
                            (assoc "VIS_HOST_BUILD"
                              (wire/json-str {:version (build/release-version)
                                              :revision (build/release-sha)
                                              :sdk_version (build/sdk-version)})))
              child (jail/spawn-worker! argv
                                 (or (:cwd workspace-access) (:runtime-dir descriptor))
                                 policy
                                 {:merge-stderr? true :extra-environment environment})]

          (vreset! process child)
          (doto (Thread. ^Runnable
                         (fn []
                           (try (with-open [in (.getInputStream ^Process child)]
                                  (.transferTo in (OutputStream/nullOutputStream)))
                                (catch IOException _ nil)))
                         "vis-extension-output")
            (.setDaemon true)
            (.start))
          (let [channel (accept! server child startup-timeout-ms)]
            (Files/deleteIfExists socket)
            {:process child
             :channel channel
             :dir dir
             :scratch scratch
             :launch-policy policy
             :proxy-token proxy-token
             :in (io/reader (socket-input channel) :encoding "UTF-8")
             :out (io/writer (socket-output channel) :encoding "UTF-8")
             :ids (atom 0)
             :active (atom nil)
             :subscriptions (atom {})
             :inputs (atom {})})))
      (catch Throwable t
        (sandbox/unregister-session! proxy-token)
        (when-let [child @process]
          (shell/kill-tree! child))
        (clean! dir)
        (throw t)))))

(defn stop!
  [{:keys [process channel dir proxy-token]}]
  (sandbox/unregister-session! proxy-token)
  (try (when process (shell/kill-tree! process))
       (finally (when channel (try (.close ^SocketChannel channel) (catch IOException _ nil)))
                (when dir (clean! dir)))))
