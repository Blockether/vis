(ns com.blockether.vis.internal.extension.worker-transport
  "Start and frame a confined extension worker."
  (:require [charred.api :as json]
            [clojure.java.io :as io]
            [com.blockether.vis.contract.wire :as wire]
            [com.blockether.vis.internal.extension.approval :as approval]
            [com.blockether.vis.internal.foundation.shell :as shell]
            [com.blockether.vis.internal.session.checkpoint :as checkpoint]
            [com.blockether.vis.internal.runtime.packages :as packages]
            [com.blockether.vis.internal.sandbox.jail :as jail]
            [com.blockether.vis.internal.sandbox.jail-native :as native])
  (:import [java.io BufferedReader IOException InputStream OutputStream Writer]
           [java.net StandardProtocolFamily UnixDomainSocketAddress]
           [java.nio ByteBuffer]
           [java.nio.channels ServerSocketChannel SocketChannel]
           [java.nio.file Files Path]
           [java.nio.file.attribute FileAttribute PosixFilePermissions]))

(set! *warn-on-reflection* true)

(def ^:private ^:const max-line (* 48 1024 1024))

(defn read-frame!
  [^BufferedReader input]
  (let [buffer (StringBuilder.)]
    (loop []
      (let [ch (.read input)]
        (cond (= -1 ch) (throw (ex-info "The extension worker exited." {:type ::worker-exit}))
              (= 10 ch) (json/read-json (.toString buffer))
              (>= (.length buffer) max-line) (throw (ex-info "The extension frame exceeds the limit." {}))
              :else (do (.append buffer (char ch)) (recur)))))))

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

(defn start!
  "Launch the registered extension command with the verified package and one private socket."
  [{:keys [descriptor root declaration startup-timeout-ms]}]
  (when-let [reason (or (when (native/jailed?)
                          "An inherited jail cannot apply the extension worker policy.")
                        (jail/unenforceable-reason))]
    (throw (ex-info reason {:type :runtime/confinement :vis/user-error true})))
  (packages/verify! descriptor)
  (let [programs
        (or (approval/executable-paths! descriptor (.toPath ^java.io.File root) declaration) {})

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
        (volatile! nil)]

    (try
      (with-open [server (ServerSocketChannel/open StandardProtocolFamily/UNIX)]
        (.bind server (UnixDomainSocketAddress/of socket))
        (let [boot [(str (:runtime-dir descriptor)) (str root)]
              locations
              {:run-directory (str dir) :control-socket (str socket) :boot-read-paths boot}
              argv (packages/expand-command
                     descriptor
                     :extension
                     {:control_socket socket :package_dir root :scratch_dir dir})
              files (vec (vals programs))
              policy (jail/runtime-worker-policy {:allow-read boot
                                                  :deny-write boot
                                                  :exec-files files
                                                  :exec-root (str (:runtime-dir descriptor))
                                                  :net-enabled? false}
                                                 locations
                                                 locations)
              environment
              {"PATH" "" "VIS_EXTENSION_EXECUTABLES" (wire/json-str programs) "TMPDIR" (str dir)}
              child (jail/spawn! argv
                                 (:runtime-dir descriptor)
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
             :in (io/reader (socket-input channel) :encoding "UTF-8")
             :out (io/writer (socket-output channel) :encoding "UTF-8")
             :ids (atom 0)
             :active (atom nil)
             :subscriptions (atom {})
             :inputs (atom {})})))
      (catch Throwable t
        (when-let [child @process]
          (shell/kill-tree! child))
        (clean! dir)
        (throw t)))))

(defn stop!
  [{:keys [process channel dir]}]
  (try (when process (shell/kill-tree! process))
       (finally (when channel (try (.close ^SocketChannel channel) (catch IOException _ nil)))
                (when dir (clean! dir)))))
