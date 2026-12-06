(ns com.blockether.vis.internal.runtime.process
  "Confined session workers that speak the runtime protocol."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.walk :as walk]
            [com.blockether.vis.contract.document :as document]
            [com.blockether.vis.contract.wire :as wire]
            [com.blockether.vis.internal.config.runtime-settings :as settings]
            [com.blockether.vis.internal.context.loop :as ctx-loop]
            [com.blockether.vis.internal.context.renderer :as renderer]
            [com.blockether.vis.internal.extension.core :as extension]
            [com.blockether.vis.internal.paths :as paths]
            [com.blockether.vis.internal.runtime.block-execution :as block-execution]
            [com.blockether.vis.internal.runtime.checkpoint-bundle :as bundle]
            [com.blockether.vis.internal.runtime.eval-park :as eval-park]
            [com.blockether.vis.internal.runtime.packages :as packages]
            [com.blockether.vis.internal.runtime.session-tasks :as session-tasks]
            [com.blockether.vis.internal.runtime.state-transfer :as state-transfer]
            [com.blockether.vis.internal.runtime.worker-lifecycle :as lifecycle]
            [com.blockether.vis.internal.runtime.worker-settings :as worker-settings]
            [com.blockether.vis.internal.task :as task]
            [com.blockether.vis.internal.sandbox.package-process :as package-process]
            [com.blockether.vis.internal.session.cancellation :as cancellation]
            [com.blockether.vis.internal.session.checkpoint :as checkpoint]
            [com.blockether.vis.internal.session.runtime :as runtime]
            [com.blockether.vis.internal.session.state-migration :as state-migration]
            [com.blockether.vis.internal.util :as util]
            [com.blockether.vis.internal.workspace.core :as workspace])
  (:import (com.blockether.vis.runtime FrameReader FrameReader$TooLargeException)
           (java.io ByteArrayOutputStream
                    Closeable
                    IOException
                    InputStream
                    OutputStream)
           (java.net StandardProtocolFamily UnixDomainSocketAddress)
           (java.nio ByteBuffer)
           (java.nio.channels Channels ServerSocketChannel SocketChannel)
           (java.nio.charset StandardCharsets)
           (java.nio.file Path)
           (java.util Arrays Base64)
           (java.util.concurrent ExecutionException Future)))

(set! *warn-on-reflection* true)

(def ^:private frame-limit (bundle/limit "worker_frame_bytes"))

(def ^:private output-limit (* 64 1024))

;; Same as the block output limit of the package workers.
(def ^:private block-output-limit (* 8 1024 1024))

(def ^:private startup-ms 10000)

(def ^:private request-ms 5000)

(def ^:private state-ms 15000)

(def ^:private transfer-ms 120000)

(def ^:private cancel-ms 250)

(def ^:private hang-evidence-ms 500)

(def ^:private source-file "helpers.txt")

(defn- fail! [type message] (throw (ex-info message {:type type :vis/user-error true})))

(defn- validate!
  [definition value]
  (when-not (document/valid-json? "runtime-protocol" definition value)
    (fail! :runtime/protocol (str "Invalid runtime protocol frame: " definition ".")))
  value)

(defn- read-frame!
  "Read one newline-terminated frame through the connection's FrameReader."
  [^FrameReader in]
  (let [frame (try (.next in)
                   (catch FrameReader$TooLargeException _
                     (fail! :runtime/protocol "The runtime frame exceeds the byte limit.")))]
    (when-not frame (fail! :runtime/stopped "The runtime worker closed its control connection."))
    (packages/read-object! frame "Invalid runtime protocol JSON.")))

(defn- send!
  [{:keys [^SocketChannel socket write-lock]} definition frame]
  (validate! definition frame)
  (let [bytes
        (.getBytes (str (wire/canonical-json-str frame) "\n") StandardCharsets/UTF_8)

        buffer
        (ByteBuffer/wrap bytes)]

    (when (> (dec (alength bytes)) frame-limit)
      (fail! :runtime/protocol "The runtime frame exceeds the byte limit."))
    (locking write-lock (while (.hasRemaining buffer) (.write socket buffer)))))

(defn- wait-for!
  [worker timeout-ms]
  (let [finished
        (try (if timeout-ms (deref worker timeout-ms ::timed-out) @worker)
             (catch ExecutionException e (throw (.getCause e))))]

    (when (= ::timed-out finished)
      (fail! :runtime/timeout "The runtime worker did not reply before its deadline."))
    finished))

(defn- close-channel!
  [^Closeable channel]
  (when channel (try (.close channel) (catch IOException _ nil))))

(defn- finish!
  ([context reason] (finish! context reason (:block @(:active context))))
  ([{:keys [^Process process socket close! stop-reason stop-lock serial request-worker tools
            task-owner]
     :as context} reason block]
   (locking stop-lock
     (when (compare-and-set! stop-reason nil reason)
       (when task-owner
         (let [admission
               (session-tasks/task-admission task-owner)

               sid
               (session-tasks/task-session task-owner)]

           (task/close-admission! admission)
           (if block
             (task/discard-block! sid block admission)
             (task/sweep! sid :worker-death
                          (session-tasks/prior-shells task-owner) admission))
           (session-tasks/forget-owner! task-owner)))
       (try (when (and socket (.isAlive process) (#{:closed :replaced} reason))
              (let [write (cancellation/worker-future
                            "runtime-stop"
                            #(send! context "stop_request" {"id" (swap! serial inc) "op" "stop"}))]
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
                                   (close!)))))))))

(defn- capture-hang!
  [{:keys [capabilities serial logs worker-pid package-pin] :as context}
   {:keys [sent diagnostic request-id]}]
  (when (contains? capabilities "stack_diagnostics")
    (let [id
          (swap! serial inc)

          result
          (promise)

          _
          (reset! diagnostic {:id id :result result})

          capture
          (cancellation/worker-future
            "runtime-hang-diagnostic"
            (fn []
              @sent
              (send! context "dump_stacks_request" {"id" id "op" "dump_stacks"})
              (let [sample
                    (get (deref result (quot hang-evidence-ms 2) nil) "sample")

                    stacks
                    (io/file logs "runtime-stacks.txt")

                    threads
                    (Thread/getAllStackTraces)]

                (when sample (paths/spit-private! stacks sample :fsync? false))
                (paths/spit-private! (io/file logs "hang.json")
                                     (wire/json-str
                                       {:schema-version 1
                                        :recorded-ms (util/now-ms)
                                        :pid worker-pid
                                        :runtime (:id package-pin)
                                        :reason "eval-timeout"
                                        :rpc {:outbound {:active [{:id request-id :op "eval"}]}}
                                        :runtime-stacks (if sample
                                                          {:status "written"
                                                           :path (.getAbsolutePath stacks)}
                                                          {:status "unavailable"})
                                        :jvm-threads (mapv (fn [[^Thread thread frames]]
                                                             {:id (.threadId thread)
                                                              :name (.getName thread)
                                                              :state (str (.getState thread))
                                                              :stack (mapv str (take 64 frames))})
                                                           (take 128 threads))})
                                     :fsync?
                                     false)))
            {:platform? true})]

      (try (deref capture hang-evidence-ms nil)
           (catch InterruptedException _ (.interrupt (Thread/currentThread)))
           (catch Exception _ nil)
           (finally (.cancel ^Future capture true))))))

(defn- cancel-block!
  ([context] (cancel-block! context :cancelled))
  ([{:keys [active serial stop-reason] :as context} reason]
   (if-let [{:keys [block sent worker-ready cancel-id pending] :as evaluation} @active]
     (locking cancel-id
       (when-not @stop-reason
         (let [id (reset! cancel-id (swap! serial inc))
               unwind (cancellation/worker-future
                        "runtime-cancel"
                        #(do @sent
                             (send! context "cancel_request" {"id" id "op" "cancel" "call" block})
                             @@worker-ready))]

           ;; Give in-flight host calls time to reply before retiring the worker.
           (try (wait-for! unwind (if (some #(not (.isDone ^Future %)) @pending) 1000 cancel-ms))
                (catch InterruptedException _ (.interrupt (Thread/currentThread)))
                (catch Exception e
                  (when (and (= :timeout reason) (= :runtime/timeout (:type (ex-data e))))
                    (capture-hang! context evaluation)))
                ;; Even a settled cancel can have changed globals. Retire the worker.
                (finally (.cancel ^Future unwind true) (finish! context reason block))))))
     (finish! context reason))))

(defn- host-result
  [{:keys [active stop-reason tools task-owner task-admission]}
   {:keys [block token cancel-id origin on-task-wait] :as evaluation}
   {:strs [call service payload]}]
  (let [closed? (reify clojure.lang.IDeref
                  (deref [_] (or @stop-reason
                                 (not (identical? evaluation @active))
                                 (some-> cancel-id deref)
                                 (cancellation/cancelled? token))))
        handler (when (lifecycle/live-grant? (not @closed?) #{block} call)
                  (get-in @tools [service :invoke]))]
    (if-not handler
      {"error" {"code" "tool_not_bound" "message" "The tool is not bound to this block."}}
      (try (let [value (binding [session-tasks/*block* {:session (session-tasks/task-session
                                                                   task-owner)
                                                        :call block
                                                        :cancel-token token
                                                        :closed? closed?
                                                        :on-task-wait on-task-wait}
                                 session-tasks/*origin* origin
                                 task/*admission* task-admission]

                      (wire/->wire (handler payload)))]
          (validate! "json_value" value)
          {"value" value})
        (catch InterruptedException e (throw e))
        (catch Exception e
          (let [{:keys [type file/error-type]} (ex-data e)]
            (cond
              (#{:tool/disabled :extension/disabled} type)
              {"error" {"code" "tool_disabled" "message" "The tool is not active in this session."}}
              error-type
              {"error" {"code" error-type
                        "message" (apply str (take 4096 (util/redact-secret-text (ex-message e))))}}
              :else {"error" {"code" "tool_failed" "message" "The host tool call failed."}})))))))

(defn- send-host-reply!
  [context evaluation {:strs [id] :as call}]
  (let [invoke
        #(host-result context evaluation call)

        result
        (if-let [park (:park evaluation)]
          (eval-park/with-call! park invoke)
          (invoke))]

    (send! context (if (contains? result "error") "error" "reply") (assoc result "id" id))))

(defn- dispatch-host-call!
  [{:keys [tools] :as context} {:keys [pending park serial-call] :as evaluation}
   {:strs [service] :as call}]
  (let [parallel? (get-in @tools [service :parallel?])]
    (if (or park parallel?)
      (let [live (swap! pending #(filterv (fn [^Future f] (not (.isDone f))) %))]
        (when (>= (count live) 8) (fail! :runtime/protocol "Too many concurrent host calls."))
        ;; A park needs the reader for acknowledgements. Keep non-parallel calls
        ;; in order on a separate lane while the reader continues to pump frames.
        (let [prior (when-not parallel? @serial-call)
              worker (cancellation/worker-future "runtime-host-call"
                                                 (bound-fn []
                                                           (when prior @prior)
                                                           (send-host-reply! context evaluation call)))]
          (swap! pending conj worker)
          (when-not parallel? (reset! serial-call worker))))
      (send-host-reply! context evaluation call))))

(defn- reply!
  [{:keys [in reverse-id] :as context} id result-definition
   {:keys [block output! cancel-id park diagnostic] :as evaluation}]
  (loop [messages 0]
    (when (= 4096 messages)
      (fail! :runtime/protocol "The runtime sent too many frames for one request."))
    (let [frame (read-frame! in)
          {diagnostic-id :id diagnostic-result :result} (some-> diagnostic
                                                                deref)]

      (cond (contains? frame "event")
            (do (validate! "output_event" frame)
                (when-not (= block (get frame "block"))
                  (fail! :runtime/protocol "The runtime output does not match the active block."))
                (output! frame)
                (recur (inc messages)))
            (contains? frame "op")
            (let [{call-id "id" :as call} (validate! "host_call_request" frame)]
              (when-not (and block (> (long call-id) (long @reverse-id)))
                (fail! :runtime/protocol
                       "The runtime host call does not match the active request."))
              (reset! reverse-id call-id)
              (dispatch-host-call! context evaluation call)
              (recur (inc messages)))
            (eval-park/acknowledge! park frame) (recur (inc messages))
            (and diagnostic-id (= diagnostic-id (get frame "id")))
            (do (if (contains? frame "error")
                  (do (validate! "error" frame) (deliver diagnostic-result nil))
                  (do (validate! "reply" (update frame "value" (constantly nil)))
                      (deliver diagnostic-result (validate! "dump_stacks_result" (get frame "value")))))
                (recur (inc messages)))
            (and cancel-id (= @cancel-id (get frame "id")) (some? @cancel-id))
            (do (validate! (if (contains? frame "error") "error" "reply") frame)
                (recur (inc messages)))
            :else (let [fault? (contains? frame "error")]
                    ;; An operation-specific schema can allow larger values than a generic reply.
                    (validate! (if fault? "error" "reply")
                               (if (and result-definition (not fault?) (contains? frame "value"))
                                 (assoc frame "value" nil)
                                 frame))
                    (when-not (= id (get frame "id"))
                      (fail! :runtime/protocol "The runtime reply does not match the request."))
                    (if fault?
                      (throw (ex-info (util/redact-secret-text (get-in frame ["error" "message"]))
                                      {:type :runtime/worker-error
                                       :vis/user-error true
                                       :worker-code (get-in frame ["error" "code"])}))
                      (let [value (get frame "value")]
                        (if result-definition (validate! result-definition value) value))))))))

(defn- request!
  [{:keys [lock stop-reason serial active request-worker] :as context} op fields result-definition
   timeout-ms evaluation]
  (locking lock
    (when @stop-reason (fail! :runtime/stopped "The runtime worker is not running."))
    (let [id
          (swap! serial inc)

          sent
          (promise)

          worker-ready
          (promise)

          evaluation
          (when evaluation
            (assoc evaluation
              :pending (atom [])
              :serial-call (when (:park evaluation) (atom nil))
              :sent sent
              :request-id id
              :diagnostic (atom nil)
              :worker-ready worker-ready))

          _
          (reset! active evaluation)

          worker
          (cancellation/worker-future "runtime-request"
                                      (bound-fn []
                                                (send! context
                                                       (str op "_request")
                                                       (assoc fields
                                                         "id" id
                                                         "op" op))
                                                (deliver sent true)
                                                (reply! context id result-definition evaluation)))]

      (reset! request-worker worker)
      (deliver worker-ready worker)
      (when @stop-reason (.cancel ^Future worker true))
      (try (wait-for! worker timeout-ms)
           (catch InterruptedException e (cancel-block! context) (throw e))
           (catch Exception e
             (when-not (= :runtime/worker-error (:type (ex-data e))) (finish! context :failed))
             (throw e))
           (finally (reset! active nil)
                    (when-let [pending (:pending evaluation)]
                      (doseq [^Future f @pending]
                        (.cancel f true)))
                    (reset! request-worker nil)
                    (when-let [block (:block evaluation)]
                      (task/leave-block! (session-tasks/task-session (:task-owner context)) block)))))))

(defn- request-default!
  [context op fields result-definition]
  (request! context op fields result-definition request-ms nil))

(defn- launch-policy
  [descriptor base]
  (let [network
        (get-in descriptor ["sandbox" "network" "session"])

        proxy-port
        (when (and (not (:disabled? base)) (#{"proxy" "policy"} network))
          (or (when (= "proxy" network) (:worker-proxy-port base)) (:proxy-port base)))]

    (cond-> (dissoc base :disabled? :net-enabled?)
      ;; A disabled host jail lists ambient workspace paths, not package grants.
      ;; The Windows worker uses its private copy and never needs those paths.
      (and (:disabled? base) (str/starts-with? (System/getProperty "os.name") "Windows"))
      (dissoc :allow-read :allow-read-write)

      (not (:write-limited? base))
      (update :deny-write (fnil into []) (:allow-read base))

      proxy-port
      (assoc :proxy-port
        proxy-port :all-proxy-http?
        true)

      (and proxy-port (= proxy-port (:worker-proxy-port base)))
      (dissoc :proxy-token)

      (not (and proxy-port (= "policy" network)))
      (dissoc :inbound-ports :loopback-port :loopback-direct? :loopback-deny-ports)

      (not proxy-port)
      (dissoc :proxy-port
        :worker-proxy-port
        :proxy-token
        :ca-file
        :java-proxy?
        :java-trust?
        :java-trust-store
        :java-trust-store-password)

      proxy-port
      (update :allow-read (fnil into []) (keep base [:ca-file :java-trust-store])))))

(defn- copy-worker-log!
  [^InputStream in file]
  (let [buffer (byte-array 4096)
        n (.read in buffer)]
    (when (pos? n)
      (paths/spit-private! file (Arrays/copyOf buffer n) :fsync? false)
      (with-open [out (io/output-stream file :append true)]
        (loop [left (- output-limit n)]
          (when (pos? left)
            (let [n (.read in buffer 0 (int (min left (alength buffer))))]
              (when (pos? n)
                (.write out buffer 0 n)
                (recur (- left n))))))))))

(defn- drain!
  [^InputStream stream file]
  (cancellation/worker-future
    "runtime-drain"
    #(with-open [in stream]
       (try (copy-worker-log! in file) (catch Exception _ nil))
       ;; Drain after the cap or a log write failure so the worker can still reply.
       (try (.transferTo in (OutputStream/nullOutputStream)) (catch IOException _ nil)))
    {:platform? true}))

(defn- accept!
  ^SocketChannel [^ServerSocketChannel listener ^Process process deadline]
  (.configureBlocking listener false)
  (loop []

    (or (.accept listener)
        (cond (not (.isAlive process)) (fail! :runtime/stopped
                                              "The runtime worker exited before it connected.")
              (>= (System/nanoTime) (long deadline))
              (fail! :runtime/timeout "The runtime worker did not connect before its deadline.")
              :else (do (Thread/sleep 10) (recur))))))

(defn- worker-pid
  "Pid of the worker itself. On Linux, the jail launcher and Bubblewrap stay the
   parents of the worker: find the descendant that runs the `executable` file."
  [^Process process executable]
  (let [name (.getName (io/file (str executable)))
        ;; A jailed child can hide its executable; its command line stays readable.
        named? (fn [^java.lang.ProcessHandle handle]
                 (let [info (.info handle)
                       line (first (str/split (.orElse (.commandLine info) "") #" " 2))]
                   (boolean (some #(= name (.getName (io/file ^String %)))
                                  [(.orElse (.command info) "") line]))))]
    ;; On Linux the launcher and Bubblewrap are forks of this process without an exec,
    ;; so they can share the worker's file name. Before its first block, the worker is
    ;; the named descendant without children.
    (or (with-open [stream (.descendants process)]
          (some (fn [^java.lang.ProcessHandle handle]
                  (when (and (named? handle)
                             (with-open [children (.children handle)] (zero? (.count children))))
                    (.pid handle)))
                (.toList stream)))
        (.pid process))))

(defn- launch!
  [{:keys [runtime-dir] :as descriptor} environment]
  (packages/verify! descriptor)
  (let [base
        (when-let [policy-fn (:jail-policy-fn environment)]
          (policy-fn))

        roots
        (if (:disabled? base)
          (keep identity [(workspace/workspace-root environment)])
          (when-let [roots-fn (:roots-fn base)]
            (roots-fn)))

        policy
        (launch-policy descriptor (assoc base :roots-fn (constantly (vec roots))))

        {:keys [root control-socket scratch-dir close!] :as prepared}
        (package-process/prepare! runtime-dir {:control? true :policy policy})

        resources
        (volatile! nil)

        task-owner
        (when (:session-id environment) (Object.))]

    (try
      (with-open [listener (ServerSocketChannel/open StandardProtocolFamily/UNIX)]
        (let [limits (assoc (package-process/worker-limits prepared) "frame_bytes" frame-limit)
              argv (packages/expand-command
                     (assoc descriptor :runtime-dir root)
                     :session
                     {:control_socket control-socket :scratch_dir scratch-dir :package_dir root})
              _ (.bind listener (UnixDomainSocketAddress/of ^Path control-socket))
              ^Process process (package-process/spawn! prepared argv {:work? true})
              deadline (+ (System/nanoTime) (* startup-ms 1000000))
              _ (when task-owner (session-tasks/own-tasks! task-owner (:session-id environment)))
              logs (io/file (paths/log-date-dir) (str "runtime-" (random-uuid)))
              context (vreset! resources
                               {:process process
                                :logs logs
                                :worker-pid (.pid process)
                                :package-pin {:id (get descriptor "id")
                                              :version (get descriptor "version")
                                              :digest (:digest descriptor)}
                                :close! close!
                                :task-owner task-owner
                                :task-admission (session-tasks/task-admission task-owner)
                                :scratch-dir scratch-dir
                                :serial (atom 0)
                                :reverse-id (atom 0)
                                :active (atom nil)
                                :tools (atom {})
                                :request-worker (atom nil)
                                :stop-reason (atom nil)
                                :lock (Object.)
                                :write-lock (Object.)
                                :stop-lock (Object.)})]

          (lifecycle/track-process! process)
          (close-channel! (.getOutputStream process))
          (drain! (.getInputStream process) (io/file logs "worker-stdout.log"))
          (drain! (.getErrorStream process) (io/file logs "worker.log"))
          (let [socket (accept! listener process deadline)
                context (vreset! resources (assoc context :socket socket))
                in (FrameReader. (Channels/newInputStream socket) (int frame-limit))
                context (assoc context :in in)
                reply (request! context
                                "hello"
                                {"protocol_version" 1
                                 "role" "session"
                                 "limits" (worker-settings/hello-limits limits descriptor)}
                                "hello_result"
                                (max 0 (quot (- deadline (System/nanoTime)) 1000000))
                                nil)]

            ;; Set a finite lifetime even if a worker exits between blocks.
            (.thenRun (.onExit process) ^Runnable #(finish! context :exited))
            (assoc context
              :worker-pid (worker-pid process (first argv))
              :capabilities (set (get reply "capabilities"))
              :read-only-roots (set (get-in limits ["filesystem" "read"]))
              :write-roots (mapv #(Path/of ^String % (make-array String 0))
                                 (get-in limits ["filesystem" "write"]))))))
      (catch Throwable t
        (if-let [context @resources]
          (finish! context :failed)
          (close!))
        (throw t)))))

(defn- tool-row
  [{:keys [id sym handler val contract public-contract summary doc parallel?]}]
  (when-let [invoke (or handler
                        (when (fn? val)
                          (fn [payload]
                            (if (vector? payload) (apply val payload) (val payload)))))]
    (let [id (str (or id sym))]
      [(cond-> {"tool" id
                "contract" (wire/->wire (or contract {}))
                "summary" (apply str (take 4096 (or summary doc "")))}
         public-contract
         (assoc "public_contract" (wire/->wire public-contract)))
       {:invoke invoke :parallel? parallel?}])))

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

(defn- root-slot
  [{:keys [read-only-roots write-roots]} [name path]]
  (let [absolute
        (Path/of ^String path (make-array String 0))

        writable?
        (if (contains? read-only-roots path)
          (some #{absolute} write-roots)
          (some #(.startsWith absolute ^Path %) write-roots))]

    {"name" name "path" path "mode" (if writable? "read-write" "read-only")}))

(defn- bind-context!
  [{:keys [capabilities] :as context} environment]
  (when (contains? capabilities "session_context")
    (when-let [snapshot (ctx-loop/session-snapshot environment)]
      (let [session (renderer/project-ctx snapshot)
            roots (workspace/path-bindings (get session "workspace")
                                           (or (workspace/workspace-root environment)
                                               (workspace/cwd))
                                           (System/getProperty "user.home"))]

        (request-default! context
                          "bind_data"
                          {"slots" {"session_context" {"session" (wire/->wire session)
                                                       "filesystem_roots"
                                                       (mapv (partial root-slot context)
                                                             roots)}}}
                          nil)))))

(defn- save-output!
  [^ByteArrayOutputStream out {:strs [data]}]
  (let [^bytes bytes (util/utf8 data)]
    (locking out
      (let [room (max 0 (- block-output-limit (.size out)))
            ;; Do not keep part of a character.
            n (loop [n (min (alength bytes) room)]
                (if (and (< n (alength bytes)) (pos? n) (= 0x80 (bit-and (aget bytes n) 0xC0)))
                  (recur (dec n))
                  n))]
        (.write out bytes 0 (int n))))))

(defn- block-error
  [context cancel-id e]
  (let [reason
        @(:stop-reason context)

        type
        (:type (ex-data e))]

    (cond (or (= :runtime/timeout type) (= :park-timeout reason)) {:message
                                                                   "The runtime block timed out."}
          (or @cancel-id (= :cancelled reason) (instance? InterruptedException e))
          block-execution/interrupted-error
          (= :runtime/worker-error type) {:message (ex-message e)}
          :else {:message "The runtime worker stopped or sent an invalid frame."})))

(defn- source-error
  [problems]
  (let [problems (walk/postwalk #(if (string? %) (util/redact-secret-text %) %) problems)]
    {:message (str/join "\n" (map #(if (string? %) % (get % "message")) problems))
     :data {:problems problems}}))

(defn- state-request-ms
  [op fields]
  (let [size (get-in fields ["seal" "size"])]
    (if (and (contains? #{"migrate_state" "restore_state"} op)
             (integer? size)
             (<= 1 size checkpoint/migration-limit))
      ;; A sealed request reads and checks the full input, not one chunk.
      ;; Allow 6 seconds per MiB, without changing the transfer deadline.
      (+ state-ms (quot (* size 6000) (* 1024 1024)))
      state-ms)))

(defn- transfer-requests
  [context timeout-ms]
  (let [deadline (+ (util/now-ms) timeout-ms)]
    (fn [op fields definition]
      (let [left (- deadline (util/now-ms))]
        (when (<= left 0) (fail! :runtime/timeout "The runtime transfer exceeded its deadline."))
        (request! context op fields definition (min left (state-request-ms op fields)) nil)))))

(defn- chunked? [context] (contains? (:capabilities context) "chunked_session"))

(defn- source-request!
  [{:keys [lock] :as context} op source fields definition timeout evaluation]
  (locking lock
    (let [supported?
          (chunked? context)

          maximum
          (bundle/limit "checkpoint_source_bytes")

          _
          (when (and supported? (> (count source) maximum))
            (fail! :runtime/protocol "The block source exceeds the byte limit."))

          bytes
          (when supported? (util/utf8 source))

          exchange!
          (transfer-requests context timeout)

          inline-limit
          (get-in (document/schema-document "runtime-protocol") ["$defs" "source" "maxLength"])

          _
          (when (and bytes (> (alength bytes) maximum))
            (fail! :runtime/protocol "The block source exceeds the byte limit."))

          chunk-source?
          (and bytes (> (alength bytes) inline-limit))]
      (try (let [input (if chunk-source?
                           {"source_ref" (state-transfer/upload! exchange! bytes)}
                           {"source" source})
                   {{:strs [size digest]} "source_ref" :as reply}
                   (request! context op (merge fields input) definition (when-not evaluation timeout) evaluation)]

               (if size
                 (do (when-not (chunked? context)
                       (fail! :runtime/protocol "The runtime did not negotiate source transfer."))
                     (let [raw (state-transfer/download! exchange! size digest)
                           text (str (.decode (.newDecoder StandardCharsets/UTF_8)
                                              (ByteBuffer/wrap raw)))]

                       (assoc (dissoc reply "source_ref") "source" text)))
                 reply))
             (catch Exception e
               (when (or chunk-source? (not= :runtime/worker-error (:type (ex-data e))))
                 (finish! context :failed))
               (throw e))))))

(defn- eval-source!
  [context source timeout {:keys [block cancel-id] :as evaluation} ^ByteArrayOutputStream out]
  (let [{:strs [stdout error value settled] :as reply}
        (source-request! context
                         "eval"
                         source
                         {"block" block "limits" {"timeout_ms" timeout}}
                         "eval_result"
                         timeout
                         evaluation)]
    (cond-> {:stdout (if (empty? stdout) (.toString out StandardCharsets/UTF_8) stdout)
             :settled settled}
      (contains? reply "value")
      (assoc :value value)

      (and error (not @cancel-id))
      (assoc :error {:message (util/redact-secret-text (get error "message"))})

      (and (not settled) (not @cancel-id) (= "timeout" (get error "code")))
      (assoc :timeout? true)

      @cancel-id
      (assoc :error block-execution/interrupted-error)

      (and (not settled) (not error) (not @cancel-id))
      (assoc :error {:message "The runtime did not settle the block."}))))

(defn- repair-note
  "The line that opens the output of a block the runtime repaired, so the model
   knows that other source ran and can write complete code next time."
  [source replacement]
  (str "Vis repaired this block before running it."
       (when (str/starts-with? replacement source)
         (str " It added `" (str/trim (subs replacement (count source))) "` at the end."))
       "\n"))

(defn- prepare-source!
  [context environment source timeout]
  (bind-context! context environment)
  (when (contains? (:capabilities context) "session_services")
    (when-let [slots-fn (:runtime/block-slots-fn environment)]
      (request-default! context "bind_data" {"slots" (wire/->wire (slots-fn environment))} nil)))
  (when (contains? (:capabilities context) "check_source")
    (source-request! context "check_source" source {} "check_source_result" timeout nil)))

(defn- eval-block!
  [environment source
   {:keys [timeout-ms output-fn tool-event-fn]
    admitted :runtime/context
    breached? :runtime/rss-breached?}]
  (let [start
        (util/now-ms)

        block
        (str (random-uuid))

        timeout
        (max 1 (min settings/MAX_EVAL_TIMEOUT_MS (or timeout-ms settings/*eval-timeout-ms*)))

        out
        (ByteArrayOutputStream.)

        cancel-id
        (atom nil)

        context
        (or admitted (runtime/context environment))

        park-deadline
        (when (contains? (:capabilities context) "eval_park") (atom nil))

        failure
        (fn [e]
          (cond-> {:lru {}
                   :stdout (locking out (.toString out StandardCharsets/UTF_8))
                   :error (block-error context cancel-id e)
                   :settled false}
            (or (= :runtime/timeout (:type (ex-data e))) (= :park-timeout @(:stop-reason context)))
            (assoc :timeout? true)))]

    (try
      (let [{replacement "source" problems "problems"}
            (prepare-source! context environment source timeout)]
        (block-execution/run-block!
          environment
          {:worker-name "runtime-eval"
           :timeout-ms timeout
           :park-deadline park-deadline
           :watch! #(let [pid (:worker-pid context)] (lifecycle/watch-block! (:runtime/on-busy
                                                                               environment)
                                                                             pid
                                                                             pid
                                                                             %
                                                                             timeout
                                                                             breached?))
           :tool-event-fn tool-event-fn
           :attachment-reader (when-let [reader-fn (:runtime/attachment-reader-fn environment)]
                                (reader-fn environment))
           :evaluate
           (fn []
             (let [outcome
                   (if (seq problems)
                     {:settled true :source-rejected? true :error (source-error problems)}
                     (eval-source!
                       context
                       (or replacement source)
                       timeout
                       {:block block
                        :origin (assoc (select-keys extension/*op-hook-context* [:turn :iteration])
                                  :block block)
                        :cancel-id cancel-id
                        :token (:cancel-token environment)
                        :on-task-wait (:runtime/on-task-wait environment)
                        :park (when park-deadline
                                (eval-park/state
                                  park-deadline
                                  {:block block
                                   :next-id #(swap! (:serial context) inc)
                                   :closed? #(or @cancel-id
                                                 @(:stop-reason context)
                                                 (not= block (:block @(:active context))))
                                   :send! #(send! context %1 %2)
                                   :fail! (fn [reason]
                                            (finish! context reason block)
                                            (fail!
                                              :runtime/protocol
                                              "The runtime did not acknowledge the eval park."))}))
                        :output! (fn [event]
                                   (save-output! out event)
                                   (when output-fn (output-fn event)))}
                       out))]
               (cond-> (assoc outcome :lru {})
                 (or (seq problems)
                     replacement
                     (not (contains? (:capabilities context) "format_source")))
                 (assoc :display-code source)

                 (and replacement (not= source replacement))
                 (-> (assoc :auto-repaired true :repaired-source replacement)
                     (update :stdout #(str (repair-note source replacement) %))))))
           :on-error (fn [_ cause]
                       ;; The request already stops on protocol faults. A wait interrupted
                       ;; by the turn must unwind the running evaluation instead.
                       (when (instance? InterruptedException cause) (cancel-block! context))
                       (failure cause))
           :on-timeout (fn [_]
                         ;; Only a worker with stack diagnostics leaves evidence of a failed
                         ;; interrupt. Retire any other worker at once.
                         (if (contains? (:capabilities context) "stack_diagnostics")
                           (cancel-block! context :timeout)
                           (finish! context :failed block))
                         (failure (ex-info "The runtime block timed out."
                                           {:type :runtime/timeout})))}))
      (catch Exception e
        (when (instance? InterruptedException e) (.interrupt (Thread/currentThread)))
        (assoc (failure e) :duration-ms (- (util/now-ms) start))))))

(defn- capture!
  [context]
  (let [{:strs [source values inventory omissions]}
        (request! context "capture" {} "capture_result" state-ms nil)]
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
  (request! context
            "restore"
            (cond-> {"values" (update-vals values #(.encodeToString (Base64/getEncoder) ^bytes %))}
              (some? source)
              (assoc "source" source))
            nil
            state-ms
            nil))

(defn- stage-state!
  [{:keys [lock] :as context} sid previous format]
  (locking lock
    (try (bundle/with-file! (fn [archive]
                              (let [request!
                                    (transfer-requests context transfer-ms)

                                    {:strs [size digest]}
                                    (request! "capture_state" {} "state_seal")]

                                (with-open [out (io/output-stream archive)]
                                  (state-transfer/download! request! size digest out))
                                (bundle/stage! archive sid previous format))))
         (catch Exception e (finish! context :failed) (throw e)))))

(defn- restore-checkpoint!
  [context sid format]
  (try
    (bundle/with-file!
      (fn [archive]
        (let [request (transfer-requests context transfer-ms)]
          (state-migration/restore!
            sid format source-file
            (partial state-transfer/migrate! context request)
            (fn [{:keys [transfer bundle] :as saved}]
              (cond
                transfer (state-transfer/restore! context request transfer)
                bundle (with-open [in (io/input-stream bundle)]
                         (request "restore_state" {"seal" (state-transfer/upload-stream! request in)} nil))
                :else (restore-state! context saved)))
            (fn [rev]
              (when rev
                (let [manifest (checkpoint/read-manifest sid rev format)
                      transfer (get manifest "transfer")]
                  (cond
                    (and transfer (contains? (:capabilities context) "migrate_state"))
                    (bundle/export-transfer! archive sid rev transfer)

                    (and (not transfer) (chunked? context))
                    (bundle/export-revision! archive sid rev format)

                    :else (checkpoint/read-revision-state sid rev format)))))))))
    (catch Exception e (finish! context :failed) (throw e))))

(defn- prompt-sections!
  [{:keys [lock tools] :as context}]
  (locking lock
    (let [ids (keys @tools)
          facts (if (<= (count ids) 1024) {"bound_tools" (vec (sort ids))} {})]
      (request-default! context "prompt_sections" {"facts" facts} "prompt_sections_result"))))

(defn- alive? [{:keys [stop-reason ^Process process]}] (and (not @stop-reason) (.isAlive process)))

(defn- format-display!
  [context source]
  (let [maximum (get-in (document/schema-document "runtime-protocol") ["$defs" "source" "maxLength"])]
    (if (and (contains? (:capabilities context) "format_source")
             (string? source)
             (<= (count source) maximum))
      (get (request-default! context "format_source" {"source" source} "format_source_result")
           "source")
      source)))

(defn make-adapter
  "Make a session adapter from one registered package descriptor."
  [{:strs [id roles display_name language version protocol_version session] :as descriptor}]
  (when-not (and (some #{"session"} roles)
                 (= descriptor (packages/descriptor id version (:digest descriptor))))
    (fail! :runtime/package "Register a runtime package with the session role first."))
  (packages/require-operation! descriptor :session)
  (let [{:strs [tool state prompts presentation]}
        session

        {:strs [name source_parameter description]}
        tool

        persistence
        (if (contains? state "ephemeral") "ephemeral" "persistent")

        format
        (if-let [reason (get state "ephemeral")]
          {:reason reason}
          (assoc (select-keys state ["format_id" "format_version"]) "runtime_id" id))

        {:strs [core capabilities]}
        prompts]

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
                          package-bindings
                          (assoc :declared-only? true))]
            (try (bind-tools! context
                              (if package-bindings
                                (package-bindings (:capabilities context))
                                (map (fn [[sym val]]
                                       {:sym sym :val val})
                                     bindings))
                              [])
                 (bind-context! context environment)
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
                (finish! context :closed nil))))
          (when-let [sid (:session-id environment)]
            (task/sweep-retired! sid)))
        (bind-tools! [_ context bindings removals] (bind-tools! context bindings removals))
        (bind-data! [_ context name value]
          (request-default! context "bind_data" {"slots" {(str name) (wire/->wire value)}} nil))
        (eval-block! [_ environment source options] (eval-block! environment source options))
        (cancel! [_ context _] (cancel-block! context))
        ;; Check on the admitted connection, immediately before eval.
        (check-source [_ _ _] nil)
        (format-source [adapter source]
          (try (let [context (runtime/start! adapter {})]
                 (try (format-display! context source)
                      (finally (finish! context :closed))))
               (catch Exception _ source)))
        (snapshot [_] format)
        (capture [_ context] (capture! context))
        (restore! [_ context sid]
          (when (contains? format "format_id") (restore-checkpoint! context sid format)))
        (core-section [_ _] core)
        (prompt-section [_ environment _]
          (or (when-let [context (runtime/context-if-built environment)]
                (when (and (alive? context) (contains? (:capabilities context) "prompt_sections"))
                  (try (get (prompt-sections! context) "capabilities") (catch Exception _ nil))))
              capabilities))
        (provider-tool [_]
          {:name name
           :source-param source_parameter
           :description description
           :schema {:type "object"
                    :properties {source_parameter {:type "string"}}
                    :required [source_parameter]
                    :additionalProperties false}})
      runtime/SessionPresentation
        (presentation [_] presentation)
      runtime/SessionSourceFormatting
        (format-block-source [_ environment source]
          ;; The turn already admitted its worker. Do not start a formatter process.
          (try (format-display! (runtime/context-if-built environment) source)
               (catch InterruptedException e (throw e))
               (catch Exception _ source)))
      runtime/StagedCheckpoint
        (stage-checkpoint! [_ context sid previous legacy!]
          (if (chunked? context) (stage-state! context sid previous format) (legacy!)))
      runtime/WorkerLifecycle
        (retire-worker! [_ context]
          (session-tasks/note-prior-shells! (:task-owner context))
          (finish! context :replaced nil)))))
