;; The worker copies this resource as sdk.clj. The .bb suffix keeps it out of JVM AOT.
#_{:clj-kondo/ignore [:namespace-name-mismatch]}

(ns vis.extension
  "Host services for trusted Babashka extension tools."
  (:require [clojure.java.io :as io]
            [clojure.string :as str])
  (:import [java.nio.file CopyOption Files LinkOption OpenOption StandardCopyOption]
           [java.nio.file.attribute FileAttribute PosixFilePermissions]
           [java.util Base64]))

(def ^:dynamic ^:no-doc *host-call* nil)

(defn- call!
  [op payload]
  (if *host-call*
    (*host-call* op payload)
    (throw (ex-info "Use Vis extension services inside a tool call." {}))))

(def ^:dynamic ^:no-doc *setting-readers* {})
(def ^:dynamic ^:no-doc *settings-reading* #{})

(defn setting
  "Read a setting declared by this extension."
  [id]
  (let [id (name id)
        reader (get *setting-readers* id)]
    (if (and reader (not (contains? *settings-reading* id)))
      (let [root (call! :setting-root nil)
            value (binding [*settings-reading* (conj *settings-reading* id)]
                    (reader {"root" root}))]
        (call! :setting {"id" id "default" value}))
      (call! :setting id))))

(defn live!
  "Open or control a view. Give an app action ID in :on-event when opening it."
  [envelope]
  (call! :live (cond-> envelope
                 (keyword? (:on-event envelope)) (update :on-event #(str/replace (name %) "-" "_")))))

(defn auth-print!
  "Show one instruction during a provider sign-in callback."
  [line]
  (call! :provider-auth-print (str line)))

(defn ^:no-doc ui-media!
  [rule opts]
  (call! :ui-media [rule opts]))

(defn getenv "Read an environment variable declared by this extension." [name] (call! :env name))

(defn host-env
  "Read a declared name from the host process, not from the workspace."
  [name]
  (call! :host-env name))

(defn config
  "Read python.environment or python.dependency_sync from the effective Vis config."
  [key]
  (call! :config key))

(defn hook-env
  "Return the per-call environment delta and the session scratch variables."
  []
  (call! :hook-env nil))

(defn state-dir
  "Return the absolute path to this extension's state directory."
  []
  (call! :state-dir nil))

(defn attach-file!
  "Attach a file to this tool call. Give an absolute path."
  ([path] (attach-file! path {}))
  ([path opts] (call! :attach (assoc opts :path (str path)))))

(defn attach-bytes!
  "Attach bytes to this tool call. Give :filename or :media-type in opts."
  [^bytes data opts]
  (call! :attach (assoc opts :base64 (.encodeToString (Base64/getEncoder) data))))

(defn caller
  "Return the session ID, turn number, and whether the caller is a child session."
  []
  (let [row (call! :caller nil)]
    {:session-id (get row "session_id") :turn (get row "turn") :is-child (get row "is_child")}))

(defn workspace-root
  "Return the absolute workspace path for the calling session."
  []
  (call! :workspace-root nil))

(defn temp-dir "Return a writable scratch directory for this tool call." [] (call! :temp-dir nil))

(defn ask!
  "Ask for text or confirmation. Set :is-masked for a secret or :is-confirmation for Continue/Stop."
  [opts]
  (let [row (call! :ask opts)]
    {:status (keyword (get row "status")) :value (get row "value")}))

(defn run-process!
  "Run an argument vector in the session jail with merged output."
  ([argv] (run-process! argv {}))
  ([argv opts] (call! :process [argv opts])))

(defn- shell-handle
  [row]
  (when row
    {:id (get row "id")
     :exit (get row "exit")
     :out (get row "out")
     :status (keyword (get row "status"))
     :command (get row "command")
     :cwd (get row "cwd")
     :pid (get row "pid")}))

(defn shell!
  "Start a jailed shell. Give absolute paths in :read-only and :read-write.
   :timeout-secs is the initial wait, not a process deadline."
  ([command] (shell! command {}))
  ([command opts] (shell-handle (call! :shell [command opts]))))

(defn shell-wait
  "Wait up to timeout-secs for an owned shell. Use 0 to poll without waiting."
  [id timeout-secs]
  (shell-handle (call! :shell-wait [id timeout-secs])))

(defn shell-attach
  "Attach to a live shell that this extension owns, or return nil."
  [shell-id]
  (shell-handle (call! :shell-attach shell-id)))

(defn shell-cancel!
  "Request that Vis stop an owned shell and its descendants."
  [id]
  (call! :shell-cancel id))

(defn- speech-value
  [value]
  (cond (map? value) (into {}
                           (map (fn [[k v]]
                                  [(keyword (str/replace k "_" "-")) (speech-value v)]))
                           value)
        (vector? value) (mapv speech-value value)
        :else value))

(defn speech!
  "Call :voices, :speak, :transcribe, :add-voice, :update-voice, or :remove-voice.
   Audio enters and leaves as :base64 strings."
  [op payload]
  (speech-value (call! :speech [(name op) payload])))

(defn publish-activity!
  "Replace the presentation on the current Activity row. Returns false outside an observed call."
  [presentation]
  (call! :activity-publish presentation))

(defn calling-provider
  "Return the provider that made this tool call, or nil if no model called it."
  []
  (call! :context-provider nil))

(defn detached?
  "Return true when the current Task is detached from its caller."
  []
  (call! :context-detached nil))

(defn bus-publish!
  "Publish JSON data on a topic in :session or :global scope. Return the number of subscribers."
  ([topic data] (bus-publish! topic data :session))
  ([topic data scope]
   (get (call! :bus-publish {:topic topic :data data :scope scope}) "delivered")))

(defn bus-subscribe!
  "Open a pollable stream for a topic pattern. Scope defaults to :session; use :global or nil for both."
  ([pattern] (bus-subscribe! pattern :session))
  ([pattern scope]
   (get (call! :bus-subscribe
               (cond-> {:op :open :pattern pattern}
                 scope
                 (assoc :scope scope)))
        "id")))

(defn bus-poll!
  "Read the next signal from a subscription. Wait at most wait-ms, or return nil."
  ([id] (bus-poll! id 0))
  ([id wait-ms]
   (when-let [signal (get (call! :bus-subscribe {:op :poll :id id :wait-ms wait-ms}) "signal")]
     {:topic (get signal "topic")
      :scope (keyword (get signal "scope"))
      :data (get signal "data")
      :published-at-ms (get signal "published_at_ms")})))

(defn bus-close!
  "Close a subscription that this worker opened in this session."
  [id]
  (get (call! :bus-subscribe {:op :close :id id}) "is_closed"))

(defn gateway-request!
  "Call an extension SDK route with a method and a literal path. Options are :query
   (an encoded query string without '?'), :body (JSON data), or :content (bytes).
   Return :status, :headers, and :content (response bytes), including on HTTP errors."
  ([method route] (gateway-request! method route {}))
  ([method route opts]
   (let [frame
         (cond-> (assoc opts
                   :method (name method)
                   :route route)
           (:content opts)
           (update :content #(.encodeToString (Base64/getEncoder) ^bytes %)))

         row
         (call! :gateway-request frame)]

     {:status (get row "status")
      :headers (get row "headers")
      :content (.decode (Base64/getDecoder) ^String (get row "content"))})))

(defn list-models!
  "Read the gateway model catalog. Filter by :provider or :is-available."
  ([] (list-models! {}))
  ([opts] (speech-value (call! :model-list opts))))

(defn- job-events
  [poll previous]
  (lazy-seq (let [job (loop []

                        (let [snapshot (speech-value (poll))]
                          (if (= snapshot previous) (do (Thread/sleep 150) (recur)) snapshot)))]
              (cons job (when-not (:is-done job) (job-events poll job))))))

(defn speech-events
  "Return a lazy sequence of changed synthesis job snapshots through completion.
   Read the sequence on the tool thread; it uses the job's current state, not a replay log."
  [job-id]
  (job-events #(call! :speech-events {:job-id job-id}) nil))

(defn transcription-events
  "Return a lazy sequence of changed transcription job snapshots through completion."
  [job-id]
  (job-events #(call! :speech-transcription-events {:job-id job-id}) nil))

(defn speech-model!
  "Read the state of a speech model. Set :prepare true to start preparing the model."
  ([] (speech-model! {}))
  ([opts] (speech-value (call! :speech-model opts))))

(defn voice-sample!
  "Read the audio sample for a voice. Give an optional engine ID. Returns bytes."
  ([voice-id] (voice-sample! voice-id nil))
  ([voice-id engine]
   (let [row (call! :voice-sample
                    (cond-> {:voice-id voice-id}
                      engine
                      (assoc :engine engine)))]
     (.decode (Base64/getDecoder) ^String (get row "base64")))))

(defn notify!
  "Send a session notice. Options include :level, :title, and :duration-ms."
  ([text] (notify! text {}))
  ([text opts] (call! :notify (assoc opts :text text))))

(defn workspace-files
  "List absolute paths in the workspace that Git tracks or does not ignore."
  []
  (call! :workspace-files nil))

(defn project-root
  "Return the absolute path to the extension's project in the calling workspace."
  []
  (call! :project-root nil))

(defn python-runtime
  "Return the paths and launcher arguments for the Python runtime that Vis uses."
  []
  (speech-value (call! :python-runtime nil)))

(defn state-get
  "Read a value from the extension's persistent store, or return default."
  ([key] (state-get key nil))
  ([key default]
   (let [value (call! :state-get {:key (name key)})]
     (if (nil? value) default value))))

(defn state-set!
  "Set a JSON value in the extension's persistent store."
  [key value]
  (call! :state-set {:key (name key) :value value}))

(defn state-delete!
  "Remove a key from the extension's persistent store."
  [key]
  (call! :state-delete {:key (name key)}))

(defn state-pop!
  "Remove a key and return its value, or return default if the key is absent."
  ([key] (state-pop! key nil))
  ([key default]
   (let [value (call! :state-pop {:key (name key)})]
     (if (nil? value) default value))))

(defn state-keys "List the keys in the extension's persistent store." [] (call! :state-keys nil))

(defn state-items
  "List key and value pairs in the extension's persistent store."
  []
  (call! :state-items nil))

(defn state-clear!
  "Remove all values from the extension's persistent store."
  []
  (call! :state-clear nil))

(defn state-update!
  "Store the given key and value pairs in the extension's persistent store."
  [values]
  (call! :state-update
         {:values (into {}
                        (map (fn [[k v]]
                               [(name k) v]))
                        values)}))

(defn- input-answer
  [row]
  (when row
    {:is-submitted (get row "is_submitted")
     :reason (keyword (get row "reason"))
     :request-id (get row "request_id")
     :values (get row "values")}))

(defn start-input!
  "Open a form without waiting and return its handle. Takes the options of ask-form!."
  [opts]
  (get (call! :input-cancel {:op :open :request opts}) "id"))

(defn poll-input!
  "Take the answer to an open form, or return nil. Use wait-ms to wait for an answer.
   A finished answer can only be taken once."
  ([id] (poll-input! id 0))
  ([id wait-ms] (input-answer (call! :input-cancel {:op :poll :id id :wait-ms wait-ms}))))

(defn cancel-input!
  "Cancel a dismissable form opened by this worker in the current session."
  [id]
  (get (call! :input-cancel {:op :cancel :id id}) "is_cancelled"))

(defn ask-form!
  "Ask the caller to fill a form. Give :title and :nodes, and optional :timeout-ms.
   Returns :is-submitted, :reason, :request-id and :values. Field IDs stay strings.
   Password and one-time code fields return secret handles, not plaintext."
  [opts]
  (input-answer (call! :ask-form opts)))

(defn reveal-secret
  "Read the plaintext behind an opaque handle, or nil if it is gone. Do not log it."
  [handle]
  (call! :secret-reveal handle))

(defn forget-secret!
  "Remove an opaque handle from the Vis secret cache."
  [handle]
  (call! :secret-forget handle))

(defn- private-directory!
  [path links]
  (when (and path (not (Files/exists path links)))
    (private-directory! (.getParent path) links)
    (Files/createDirectory path
                           (into-array FileAttribute
                                       [(PosixFilePermissions/asFileAttribute
                                          (PosixFilePermissions/fromString "rwx------"))]))))

(defn write-secret-file!
  "Replace a file with secret text. Only the owner can read the new file.
   Requires a filesystem that supports POSIX permissions."
  [path text]
  (let [links
        (make-array LinkOption 0)

        path
        (.toAbsolutePath (.toPath (io/file path)))

        target
        (if (Files/isSymbolicLink path) (.toRealPath path links) path)

        dir
        (.getParent target)]

    (private-directory! dir links)
    (let [tmp (Files/createTempFile dir
                                    ".vis-secret-"
                                    ".tmp"
                                    (into-array FileAttribute
                                                [(PosixFilePermissions/asFileAttribute
                                                   (PosixFilePermissions/fromString
                                                     "rw-------"))]))]
      (try (Files/writeString tmp text (make-array OpenOption 0))
           (Files/move tmp
                       target
                       (into-array CopyOption
                                   [StandardCopyOption/ATOMIC_MOVE
                                    StandardCopyOption/REPLACE_EXISTING]))
           nil
           (finally (Files/deleteIfExists tmp))))))

(defn call-tool!
  "Call an active tool in the current session by symbol or name, with args and optional options.
   Returns its wire value. Calls can nest, up to the worker call depth limit."
  ([tool args] (call-tool! tool args {}))
  ([tool args opts]
   (call! :tool-call [(if (keyword? tool) (subs (str tool) 1) (str tool)) args opts])))

(defn- attachment-value
  [row]
  (cond-> (speech-value row)
    (get row "kind")
    (update :kind keyword)

    (get row "audience")
    (update :audience keyword)))

(defn publish-attachment!
  "Publish bytes or a file path and return a descriptor map. Options include
   :filename, :media-type, :kind, :label and :audience."
  ([source] (publish-attachment! source {}))
  ([source opts]
   (attachment-value (if (bytes? source) (attach-bytes! source opts) (attach-file! source opts)))))

(defn upload-attachment!
  "Stage bytes for use in a later turn in the calling session. Returns the upload ID and size."
  [^bytes data {:keys [filename media-type]}]
  (speech-value (call! :attachment-upload
                       {:base64 (.encodeToString (Base64/getEncoder) data)
                        :filename filename
                        :media-type media-type})))

(defn list-attachments
  "List the descriptors for attachments in this session, optionally with one filename."
  ([] (list-attachments nil))
  ([filename] (mapv attachment-value (call! :attachment-list filename))))

(defn get-attachment
  "Read an attachment descriptor by ID or filename, with an optional version."
  ([target] (get-attachment target nil))
  ([target version] (attachment-value (call! :attachment-get [target version]))))

(defn read-attachment
  "Read the bytes of an attachment by ID or filename, with an optional version."
  ([target] (read-attachment target nil))
  ([target version]
   (.decode (Base64/getDecoder) ^String (call! :attachment-read [target version]))))

(defn show-attachment!
  "Show an image attachment again in the current output."
  ([target] (show-attachment! target nil))
  ([target version]
   (let [[id filename media-type size] (call! :attachment-show [target version])]
     {:id id :filename filename :media-type media-type :size size})))

(defn shell-list
  "List the shells this extension owns in the current session."
  []
  (mapv shell-handle (call! :shell-list nil)))

(defn shell-logs
  "Read one page of output from an owned shell. Set :offset, :lines, or :limit.
   Use :next-offset from the result to read the next page."
  ([id] (shell-logs id {}))
  ([id opts] (speech-value (call! :shell-logs [id opts]))))

(defn shell-send!
  "Send text to the input of an owned shell. Start the shell with :stdin :tty."
  [id text]
  (speech-value (call! :shell-send [id {:text text}])))
