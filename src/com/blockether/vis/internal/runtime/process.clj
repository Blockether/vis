(ns com.blockether.vis.internal.runtime.process
  "Confined session workers that speak the runtime protocol."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [com.blockether.vis.contract.document :as document]
            [com.blockether.vis.contract.wire :as wire]
            [com.blockether.vis.internal.config.runtime-settings :as settings]
            [com.blockether.vis.internal.extension.core :as extension]
            [com.blockether.vis.internal.runtime.packages :as packages]
            [com.blockether.vis.internal.sandbox.jail :as jail]
            [com.blockether.vis.internal.sandbox.jail-native :as jail-native]
            [com.blockether.vis.internal.session.cancellation :as cancellation]
            [com.blockether.vis.internal.session.checkpoint :as checkpoint]
            [com.blockether.vis.internal.session.runtime :as runtime]
            [com.blockether.vis.internal.util :as util])
  (:import (java.io BufferedInputStream
                    ByteArrayOutputStream
                    Closeable
                    IOException
                    InputStream
                    OutputStream)
           (java.net StandardProtocolFamily UnixDomainSocketAddress)
           (java.nio ByteBuffer)
           (java.nio.channels Channels ServerSocketChannel SocketChannel)
           (java.nio.charset StandardCharsets)
           (java.nio.file Files FileVisitResult LinkOption OpenOption Path SimpleFileVisitor)
           (java.nio.file.attribute PosixFilePermissions)
           (java.util Base64)
           (java.util.concurrent ExecutionException Future)))

(set! *warn-on-reflection* true)

(def ^:private frame-limit (* 20 1024 1024))

(def ^:private output-limit (* 64 1024))

(def ^:private startup-ms 10000)

(def ^:private request-ms 5000)

(def ^:private source-file "helpers.txt")

(def ^:private user-only
  (into-array [(PosixFilePermissions/asFileAttribute (PosixFilePermissions/fromString
                                                       "rwx------"))]))

(def ^:private no-follow (into-array LinkOption [LinkOption/NOFOLLOW_LINKS]))

(defn- fail! [type message] (throw (ex-info message {:type type :vis/user-error true})))

(defn- validate!
  [definition value]
  (when-not (document/valid-json? "runtime-protocol" definition value)
    (fail! :runtime/protocol (str "Invalid runtime protocol frame: " definition ".")))
  value)

(defn- read-frame!
  [^InputStream in]
  (let [out (ByteArrayOutputStream.)]
    (loop []

      (let [b (.read in)]
        (cond (= -1 b) (fail! :runtime/stopped "The runtime worker closed its control connection.")
              (= 10 b) (packages/read-object! (.toByteArray out) "Invalid runtime protocol JSON.")
              (= frame-limit (.size out)) (fail! :runtime/protocol
                                                 "The runtime frame exceeds the byte limit.")
              :else (do (.write out b) (recur)))))))

(defn- send!
  [{:keys [^SocketChannel socket write-lock]} definition frame]
  (validate! definition frame)
  (let [bytes
        (.getBytes (str (wire/json-str frame) "\n") StandardCharsets/UTF_8)

        buffer
        (ByteBuffer/wrap bytes)]

    (when (> (dec (alength bytes)) frame-limit)
      (fail! :runtime/protocol "The runtime frame exceeds the byte limit."))
    (locking write-lock (while (.hasRemaining buffer) (.write socket buffer)))))

(defn- wait-for!
  [worker timeout-ms]
  (let [finished (try (deref worker timeout-ms ::timed-out)
                      (catch ExecutionException e (throw (.getCause e))))]
    (when (= ::timed-out finished)
      (fail! :runtime/timeout "The runtime worker did not reply before its deadline."))
    finished))

(defn- close-channel!
  [^Closeable channel]
  (when channel (try (.close channel) (catch IOException _ nil))))

(defn- delete-private-tree!
  [^Path dir]
  ;; The worker can create a link in scratch. Do not follow it during cleanup.
  (when (Files/exists dir no-follow)
    (Files/walkFileTree
      dir
      (proxy [SimpleFileVisitor] []
        (visitFile [^Path file _] (Files/deleteIfExists file) FileVisitResult/CONTINUE)
        (postVisitDirectory [^Path directory error]
          (when error (throw error))
          (Files/deleteIfExists directory)
          FileVisitResult/CONTINUE)))))

(defn- finish!
  [{:keys [^Process process socket socket-dir scratch-dir stop-reason stop-lock serial active
           request-worker tools]
    :as context} reason]
  (locking stop-lock
    (when (compare-and-set! stop-reason nil reason)
      (try
        (when (and socket (.isAlive process) (#{:cancelled :closed} reason))
          ;; Give the worker a short chance to receive the control frame. It need not reply.
          (let [block
                @active

                cancel?
                (and (= reason :cancelled) block)

                op
                (if cancel? "cancel" "stop")

                write
                (cancellation/worker-future "runtime-stop"
                                            #(send! context
                                                    (str op "_request")
                                                    (cond-> {"id" (swap! serial inc) "op" op}
                                                      cancel?
                                                      (assoc "call" block))))]

            (try (wait-for! write 75)
                 (catch Exception _ nil)
                 (finally (.cancel ^Future write true)))))
        (finally (close-channel! socket)
                 (when-let [^Future worker @request-worker]
                   (.cancel worker true))
                 (try (when (.isAlive process) (.destroyForcibly process))
                      (.join (.onExit process))
                      (finally (reset! tools {})
                               (close-channel! (.getOutputStream process))
                               (close-channel! (.getInputStream process))
                               (close-channel! (.getErrorStream process))
                               (delete-private-tree! socket-dir)
                               (delete-private-tree! scratch-dir))))))))

(defn- host-result
  [{:keys [stop-reason tools]} {:keys [block token]} {:strs [call service payload]}]
  (let [handler (and (= block call)
                     (not @stop-reason)
                     (not (cancellation/cancelled? token))
                     (get @tools service))]
    (if-not handler
      {"error" {"code" "tool_not_bound" "message" "The tool is not bound to this block."}}
      (try (let [value (wire/->wire (handler payload))]
             (validate! "json_value" value)
             {"value" value})
           (catch InterruptedException e (throw e))
           (catch Exception _
             {"error" {"code" "tool_failed" "message" "The host tool call failed."}})))))

(defn- reply!
  [{:keys [in reverse-id] :as context} id result-definition {:keys [block output!] :as evaluation}]
  (loop [messages 0]
    (when (= 4096 messages)
      (fail! :runtime/protocol "The runtime sent too many frames for one request."))
    (let [frame (read-frame! in)]
      (cond (contains? frame "event")
            (do (validate! "output_event" frame)
                (when-not (= block (get frame "block"))
                  (fail! :runtime/protocol "The runtime output does not match the active block."))
                (output! frame)
                (recur (inc messages)))
            (contains? frame "op")
            (let [{call-id "id" :as call} (validate! "host_call_request" frame)]
              (when-not (and block (> call-id @reverse-id))
                (fail! :runtime/protocol
                       "The runtime host call does not match the active request."))
              (reset! reverse-id call-id)
              (let [result (host-result context evaluation call)]
                (send! context
                       (if (contains? result "error") "error" "reply")
                       (assoc result "id" call-id)))
              (recur (inc messages)))
            :else (let [fault? (contains? frame "error")]
                    (validate! (if fault? "error" "reply") frame)
                    (when-not (= id (get frame "id"))
                      (fail! :runtime/protocol "The runtime reply does not match the request."))
                    (if fault?
                      (throw (ex-info (util/redact-secret-text (get-in frame ["error" "message"]))
                                      {:type :runtime/worker-error :vis/user-error true}))
                      (let [value (get frame "value")]
                        (if result-definition (validate! result-definition value) value))))))))

(defn- request!
  [{:keys [lock stop-reason serial active request-worker] :as context} op fields result-definition
   timeout-ms evaluation]
  (locking lock
    (when @stop-reason (fail! :runtime/stopped "The runtime worker is not running."))
    (let [id
          (swap! serial inc)

          _
          (reset! active (:block evaluation))

          worker
          (cancellation/worker-future "runtime-request"
                                      (bound-fn []
                                                (send! context
                                                       (str op "_request")
                                                       (assoc fields
                                                         "id" id
                                                         "op" op))
                                                (reply! context id result-definition evaluation)))]

      (reset! request-worker worker)
      (when @stop-reason (.cancel ^Future worker true))
      (try (wait-for! worker timeout-ms)
           (catch Exception e
             (when-not (= :runtime/worker-error (:type (ex-data e))) (finish! context :failed))
             (throw e))
           (finally (reset! request-worker nil) (reset! active nil))))))

(defn- request-default!
  [context op fields result-definition]
  (request! context op fields result-definition request-ms nil))

(defn- confined-file!
  ^Path [^Path root ^String relative]
  (let [file (.normalize (.resolve root relative))]
    (when-not (and (.startsWith file root)
                   (not-any? #(Files/isSymbolicLink ^Path %)
                             (reductions (fn [^Path dir ^Path part]
                                           (.resolve dir part))
                                         root
                                         (.relativize root file)))
                   (Files/isRegularFile file no-follow))
      (fail! :runtime/package "Use a regular text file inside the runtime package."))
    file))

(defn- package-text
  [root relative limit]
  (with-open [in (Files/newInputStream (confined-file! root relative)
                                       (into-array OpenOption no-follow))]
    (let [bytes (.readNBytes in (inc (* 4 (int limit))))
          text (str (.decode (.newDecoder StandardCharsets/UTF_8) (ByteBuffer/wrap bytes)))]

      (when (> (.codePointCount text 0 (.length text)) limit)
        (fail! :runtime/package "The runtime package text exceeds its size limit."))
      text)))

(defn- launch-policy
  [descriptor base socket-dir socket scratch-dir]
  (let [root
        (str (:runtime-dir descriptor))

        network
        (get-in descriptor ["sandbox" "network" "session"])

        proxy-port
        (when (#{"proxy" "policy"} network) (:proxy-port base))]

    (-> (cond-> (dissoc base :disabled? :net-enabled?)
          (not (and proxy-port (= "policy" network)))
          (dissoc :inbound-ports :loopback-port :loopback-direct? :loopback-deny-ports)

          (not proxy-port)
          (dissoc :proxy-port :worker-proxy-port :proxy-token :ca-file :java-proxy? :java-trust?
                  :java-trust-store :java-trust-store-password)

          proxy-port
          (update :allow-read (fnil into [])
                  (keep base [:ca-file :java-trust-store])))
        (update :allow-read (fnil into []) [root (str socket-dir)])
        (update :deny-write (fnil into []) [root (str socket-dir)])
        (update :allow-read-write (fnil conj []) (str scratch-dir))
        (assoc :unix-connect [(str socket)]))))

(defn- drain!
  [^InputStream stream]
  (cancellation/worker-future "runtime-drain"
                              #(with-open [in stream] (.transferTo in
                                                                   (OutputStream/nullOutputStream)))
                              {:platform? true}))

(defn- accept!
  ^SocketChannel [^ServerSocketChannel listener ^Process process deadline]
  (.configureBlocking listener false)
  (loop []

    (or (.accept listener)
        (cond (not (.isAlive process)) (fail! :runtime/stopped
                                              "The runtime worker exited before it connected.")
              (>= (System/nanoTime) deadline)
              (fail! :runtime/timeout "The runtime worker did not connect before its deadline.")
              :else (do (Thread/sleep 10) (recur))))))

(defn- launch!
  [{:keys [runtime-dir] :as descriptor} environment]
  ;; An inherited jail cannot apply the package's narrower policy.
  (when (jail-native/jailed?)
    (fail! :runtime/confinement "Cannot start the runtime worker inside an inherited jail."))
  (let [socket-dir
        (Files/createTempDirectory (.toPath (io/file "/tmp")) "vrc-" user-only)

        scratch-dir
        (volatile! nil)

        resources
        (volatile! nil)]

    (try
      (with-open [listener (ServerSocketChannel/open StandardProtocolFamily/UNIX)]
        (let [socket-path (.resolve socket-dir "ctl")
              scratch (vreset! scratch-dir (Files/createTempDirectory "vis-runtime-" user-only))
              policy (launch-policy descriptor
                                    (some-> (:jail-policy-fn environment)
                                            (apply []))
                                    socket-dir
                                    socket-path
                                    scratch)
              argv (packages/expand-command
                     descriptor
                     :session
                     {:control_socket socket-path :scratch_dir scratch :package_dir runtime-dir})
              _ (.bind listener (UnixDomainSocketAddress/of socket-path))
              deadline (+ (System/nanoTime) (* startup-ms 1000000))
              ^Process process
              (jail/spawn! argv scratch policy {:extra-environment {"TMPDIR" (str scratch)}})
              context (vreset! resources
                               {:process process
                                :socket-dir socket-dir
                                :scratch-dir scratch
                                :serial (atom 0)
                                :reverse-id (atom 0)
                                :active (atom nil)
                                :tools (atom {})
                                :request-worker (atom nil)
                                :stop-reason (atom nil)
                                :lock (Object.)
                                :write-lock (Object.)
                                :stop-lock (Object.)})]

          (close-channel! (.getOutputStream process))
          (drain! (.getInputStream process))
          (drain! (.getErrorStream process))
          (let [socket (accept! listener process deadline)
                context (vreset! resources (assoc context :socket socket))
                in (BufferedInputStream. (Channels/newInputStream socket))
                context (assoc context :in in)
                reply (request!
                        context
                        "hello"
                        {"protocol_version" 1 "role" "session" "limits" {"frame_bytes" frame-limit}}
                        "hello_result"
                        (max 0 (quot (- deadline (System/nanoTime)) 1000000))
                        nil)]

            ;; Set a finite lifetime even if a worker exits between blocks.
            (.thenRun (.onExit process) ^Runnable #(finish! context :exited))
            (assoc context :capabilities (set (get reply "capabilities"))))))
      (catch Throwable t
        (if-let [context @resources]
          (finish! context :failed)
          (do (delete-private-tree! socket-dir)
              (when-let [^Path scratch @scratch-dir]
                (delete-private-tree! scratch))))
        (throw t)))))

(defn- tool-row
  [{:keys [id sym handler val contract summary doc]}]
  (when-let [invoke (or handler
                        (when (fn? val)
                          (fn [payload]
                            (if (vector? payload) (apply val payload) (val payload)))))]
    (let [id (str (or id sym))]
      [{"tool" id
        "contract" (wire/->wire (or contract {}))
        "summary" (apply str (take 4096 (or summary doc "")))} invoke])))

(defn- bind-tools!
  [{:keys [lock tools declared-only?] :as context} bindings removals]
  (locking lock
    (let [rows
          ;; Host functions without a package contract can depend on local state or handles.
          (into [] (keep tool-row) (if declared-only? (filter :handler bindings) bindings))

          remove
          (vec (distinct (map str removals)))]

      (when (or (seq rows) (seq remove))
        (request-default! context "bind_tools" {"add" (mapv first rows) "remove" remove} nil)
        (swap! tools #(into (apply dissoc % remove)
                            (map (fn [[row invoke]]
                                   [(get row "tool") invoke]))
                            rows))))))

(defn- save-output!
  [^ByteArrayOutputStream out {:strs [stream data]}]
  (when (= "stdout" stream)
    (let [bytes (util/utf8 data)]
      (locking out (.write out bytes 0 (min (alength bytes) (- output-limit (.size out))))))))

(defn- block-error
  [context e]
  (let [reason
        @(:stop-reason context)

        type
        (:type (ex-data e))]

    (cond (= :runtime/timeout type) {:message "The runtime block timed out."}
          (or (= :cancelled reason) (instance? InterruptedException e))
          {:message "The runtime block was cancelled." :type :vis/interrupted}
          (= :runtime/worker-error type) {:message (ex-message e)}
          :else {:message "The runtime worker stopped or sent an invalid frame."})))

(defn- eval-block!
  [environment source {:keys [timeout-ms output-fn tool-event-fn] admitted :runtime/context}]
  (let [start
        (System/nanoTime)

        block
        (str (random-uuid))

        timeout
        (max 1 (min settings/MAX_EVAL_TIMEOUT_MS (or timeout-ms settings/*eval-timeout-ms*)))

        out
        (ByteArrayOutputStream.)

        context
        (or admitted (runtime/context environment))

        result
        #(hash-map :duration-ms (quot (- (System/nanoTime) start) 1000000) :lru {})]

    (binding [extension/*tool-event-sink* tool-event-fn]
      (try (let [{:strs [stdout error value settled] :as reply}
                 (request! context
                           "eval"
                           {"block" block "source" source "limits" {"timeout_ms" timeout}}
                           "eval_result"
                           timeout
                           {:block block
                            :token (:cancel-token environment)
                            :output! (fn [event]
                                       (save-output! out event)
                                       (when output-fn (output-fn event)))})]
             (cond-> (assoc (result)
                       :stdout stdout
                       :settled settled)
               (contains? reply "value")
               (assoc :value value)

               error
               (assoc :error {:message (util/redact-secret-text (get error "message"))})

               (and (not settled) (not error))
               (assoc :error {:message "The runtime did not settle the block."})))
           (catch Exception e
             (when (instance? InterruptedException e) (.interrupt (Thread/currentThread)))
             (cond-> (assoc (result)
                       :stdout (locking out (.toString out StandardCharsets/UTF_8))
                       :error (block-error context e)
                       :settled false)
               (= :runtime/timeout (:type (ex-data e)))
               (assoc :timeout? true)))))))

(defn- capture!
  [context]
  (let [{:strs [source values inventory omissions]}
        (request-default! context "capture" {} "capture_result")]
    (try {:source (or source "")
          :source-file source-file
          :inventory inventory
          :omissions omissions
          :values (update-vals values #(.decode (Base64/getDecoder) ^String %))}
         (catch IllegalArgumentException _
           (finish! context :failed)
           (fail! :runtime/protocol "The runtime checkpoint contains invalid base64.")))))

(defn- restore-state!
  [context {:keys [source values]}]
  (request-default! context
                    "restore"
                    (cond-> {"values" (update-vals values
                                                   #(.encodeToString (Base64/getEncoder) ^bytes %))}
                      (some? source)
                      (assoc "source" source))
                    nil))

(defn- prompt-sections!
  [context facts]
  (request-default! context "prompt_sections" {"facts" facts} "prompt_sections_result"))

(defn- alive? [{:keys [stop-reason ^Process process]}] (and (not @stop-reason) (.isAlive process)))

(defn make-adapter
  "Make a session adapter from one registered package descriptor."
  [{:strs [id roles display_name language version protocol_version session] :as descriptor}]
  (when-not (and (some #{"session"} roles) (= descriptor (packages/descriptor id)))
    (fail! :runtime/package "Register a runtime package with the session role first."))
  (let [{:strs [tool state prompts]}
        session

        root
        (:runtime-dir descriptor)

        {:strs [name source_parameter description]}
        tool

        persistence
        (if (contains? state "ephemeral") "ephemeral" "persistent")

        format
        (if-let [reason (get state "ephemeral")]
          {:reason reason}
          (assoc state "runtime_id" id))

        tool-description
        (package-text root description 4096)

        core
        (package-text root (get prompts "core") 32768)

        capabilities
        (package-text root (get prompts "capabilities") 32768)]

    (reify
      runtime/SessionRuntime
        (descriptor [_]
          {:id id
           :display-name display_name
           :language language
           :version version
           :guest-protocol protocol_version
           :tool-name name
           :persistence persistence
           :available true})
        (install! [_ _] descriptor)
        (start! [_ {:keys [environment bindings package-bindings]}]
          (let [context (cond-> (launch! descriptor environment)
                          package-bindings (assoc :declared-only? true))]
            (try (bind-tools! context
                              (if package-bindings
                                (package-bindings)
                                (map (fn [[sym val]] {:sym sym :val val}) bindings))
                              [])
                 context
                 (catch Throwable t (finish! context :failed) (throw t)))))
        (probe [_ environment]
          (if-let [context (runtime/context-if-built environment)]
            (alive? context)
            true))
        (close! [_ environment]
          (when-let [retired (:runtime/retired? environment)]
            (reset! retired true))
          (when-let [guest (:runtime/guest environment)]
            (locking guest
              (when-let [context (first (reset-vals! guest nil))]
                (finish! context :closed)))))
        (bind-tools! [_ context bindings removals] (bind-tools! context bindings removals))
        (bind-data! [_ context name value]
          (request-default! context "bind_data" {"slots" {(str name) (wire/->wire value)}} nil))
        (eval-block! [_ environment source options] (eval-block! environment source options))
        (cancel! [_ context _] (finish! context :cancelled))
        (check-source [_ environment source]
          (let [context (runtime/context environment)]
            (when (contains? (:capabilities context) "check_source")
              (when-let [problems (seq (get (request-default! context
                                                              "check_source"
                                                              {"source" source}
                                                              "check_source_result")
                                            "problems"))]
                (util/redact-secret-text
                  (str/join "\n" (map #(if (string? %) % (get % "message")) problems)))))))
        (format-source [adapter source]
          ;; Display formatting has no session argument. Run it with no session grants.
          (try (let [context (runtime/start! adapter {})]
                 (try (if (contains? (:capabilities context) "format_source")
                        (get (request-default! context
                                               "format_source"
                                               {"source" source}
                                               "format_source_result")
                             "source")
                        source)
                      (finally (finish! context :closed))))
               (catch Exception _ source)))
        (snapshot [_] format)
        (capture [_ context] (capture! context))
        (restore! [_ context sid]
          (when (contains? format "format_id")
            (when-let [saved (checkpoint/read-state sid format source-file)]
              (restore-state! context saved))))
        (core-section [_ _] core)
        (prompt-section [_ environment _]
          (or (when-let [context (runtime/context-if-built environment)]
                (when (and (alive? context) (contains? (:capabilities context) "prompt_sections"))
                  (try (get (prompt-sections! context {}) "capabilities") (catch Exception _ nil))))
              capabilities))
        (provider-tool [_]
          {:name name
           :source-param source_parameter
           :description tool-description
           :schema {:type "object"
                    :properties {source_parameter {:type "string"}}
                    :required [source_parameter]
                    :additionalProperties false}}))))
