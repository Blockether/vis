(ns com.blockether.vis.internal.extension.client
  "Ephemeral, session-owned callbacks into a live SDK application. No code is uploaded.
   Registration outlives environment recycling, but never its owning client lease."
  (:require [clojure.string :as str]
            [com.blockether.vis.contract.document :as contract]
            [com.blockether.vis.contract.wire :as wire]
            [com.blockether.vis.internal.extension.core :as extension]
            [com.blockether.vis.internal.foundation.mpl-capture :as mpl-capture]
            [com.blockether.vis.internal.extension.callbacks :as callbacks]
            [com.blockether.vis.internal.util :as util])
  (:import [java.io InputStream]
           [java.nio.charset StandardCharsets]
           [java.util UUID]))

(defonce ^:private registrations (atom {}))

(def ^:dynamic *call-timeout-ms* 300000)

(def ^:private result-max-bytes
  (get-in (contract/schema-document "gateway") ["$defs" "client_call_result" "x-vis-max-bytes"]))

(defn- refuse! [status code message] (throw (ex-info message {:status status :code code})))

(defn- validate!
  [definition value]
  (when-not (contract/valid-json? "gateway" definition value)
    (refuse! 400 :invalid_client_extension "Invalid client extension payload")))

(defn- owned
  [sid owner]
  (let [registration (get @registrations (str sid))]
    (when-not (and registration (= owner (:owner registration)) ((:live? registration)))
      (refuse! 403 :client_extension_owner "The client does not own these session extensions"))
    registration))

(defn detach!
  "Forget a session's callbacks and wake pending calls. Existing adapters fail closed."
  [sid]
  (locking registrations
    (when-let [registration (get @registrations (str sid))]
      (swap! registrations dissoc (str sid))
      (doseq [wake (:waiters registration)] (deliver wake true))
      (doseq [[_ {:keys [signal]}] (:calls registration)
              :when signal]
        (deliver signal ::detached))))
  nil)

(defn detach-owner!
  "Release every registration held by a disconnected client."
  [owner]
  (locking registrations
    (doseq [[sid registration]
            @registrations

            :when (= owner (:owner registration))]

      (detach! sid)))
  nil)

(defn detach-owned!
  "Refuse cross-owner detach; repeated detach by a live owner is harmless."
  [sid owner]
  (locking registrations (when (get @registrations (str sid)) (owned sid owner) (detach! sid)))
  {})

(defn extensions-for
  "Live declarations for a newly created or recycled session environment."
  [sid]
  (when-let [registration (get @registrations (str sid))]
    (when ((:live? registration)) (:extensions registration))))

(defn- prune-completed
  [calls]
  (let [completed (sort-by (comp :finished val) (filter (comp :finished val) calls))]
    (reduce dissoc calls (map key (take (max 0 (- (count completed) 256)) completed)))))

(defn- invoke!
  [sid owner generation tool args]
  (let [id
        (str (UUID/randomUUID))

        kwargs?
        (callbacks/keyword-arguments? (peek args))

        call
        {:wire
         {:id id :name tool :args (if kwargs? (pop args) args) :kwargs (if kwargs? (peek args) {})}
         :signal (promise)
         :activity (atom nil)}

        deadline
        (+ (System/nanoTime) (* (long *call-timeout-ms*) 1000000))]

    (locking registrations
      (let [registration (owned sid owner)]
        (when-not (= generation (:generation registration))
          (refuse! 410 :client_call_gone "Application registration has been detached"))
        (when (>= (count (remove (comp :finished val) (:calls registration))) 64)
          (refuse! 429 :client_call_limit "Too many pending application calls"))
        (swap! registrations assoc-in [(str sid) :calls id] call)
        (doseq [wake (:waiters registration)] (deliver wake true))))
    (try (loop []

           (when (Thread/interrupted) (throw (InterruptedException. "Application call cancelled")))
           (owned sid owner)
           (when-let [presentation (first (reset-vals! (:activity call) nil))]
             (extension/publish-activity! presentation))
           (let [result (deref (:signal call) 50 ::waiting)]
             (cond (= result ::detached) (refuse! 410 :client_call_gone "Application disconnected")
                   (= result ::waiting)
                   (if (< (System/nanoTime) deadline)
                     (recur)
                     (refuse! 410 :client_call_gone "Application call timed out"))
                   :else (do (when-let [presentation (first (reset-vals! (:activity call) nil))]
                               (extension/publish-activity! presentation))
                             (doseq [attachment (:attachments result)]
                               (mpl-capture/record-attachment! attachment))
                             (let [result (:payload result)]
                               (if (= "success" (get result "status"))
                                 (extension/success {:result (get result "result")})
                                 (extension/failure
                                   {:result nil
                                    :throwable (ex-info (str (get-in result ["error" "type"])
                                                             ": "
                                                             (get-in result ["error" "message"]))
                                                        {})})))))))
         (finally (locking registrations
                    (when (get-in @registrations [(str sid) :calls id])
                      (swap! registrations update-in
                        [(str sid) :calls]
                        (fn [calls]
                          (if (:response (get calls id))
                            (prune-completed (assoc-in calls [id :finished] (System/nanoTime)))
                            (dissoc calls id))))))))))

(defn- gate-answer
  "The refusal of a client gate answer, or nil to allow. Only JSON null allows and
   only text is a reason: any other answer, a failure or a lost call refuses."
  [gate-name result]
  (let [answer (:result result)]
    (cond (not (:success? result)) {:reason (str "the client gate " gate-name
                                                 " failed, and a gate fails closed: "
                                                 (get-in result [:error :message]))}
          (nil? answer) nil
          (and (string? answer) (not (str/blank? answer))) {:reason answer}
          :else {:reason (str
                           "the client gate "
                           gate-name
                           " gave an answer that is not null or text, and a gate fails closed")})))

(defn- gate-hook
  "A host :gate hook that asks the client callable `symbol` about one operation."
  [sid owner generation {op "op" gate-name "symbol"}]
  {:op (keyword op)
   :phase :gate
   :fn (fn [_env op-kw ctx]
         (gate-answer gate-name
                      (try (invoke! sid
                                    owner
                                    generation
                                    gate-name
                                    [(wire/->wire (merge {:op (subs (str op-kw) 1)} ctx))])
                           (catch clojure.lang.ExceptionInfo e
                             (extension/failure {:result nil :throwable e})))))})

(defn- extension-declaration
  [sid owner generation spec]
  (let [active?
        (fn [_]
          (let [registration (get @registrations (str sid))]
            (boolean (and registration
                          (= owner (:owner registration))
                          (= generation (:generation registration))
                          ((:live? registration))))))

        symbols
        (mapv (fn [tool]
                (let [tool-name (get tool "name")]
                  (extension/python-symbol-entry
                    (symbol tool-name)
                    tool
                    (fn [& args]
                      (invoke! sid owner generation tool-name (vec args))))))
              (get spec "symbols"))]

    (extension/build-extension (cond-> {:ext/name (get spec "name")
                                        :ext/description (get spec "description")
                                        :ext/kind (get spec "kind" "python")
                                        :ext/activation-fn active?
                                        :ext/engine {:ext.engine/alias (symbol (get spec "alias"))
                                                     :ext.engine/exact-symbol-names? true
                                                     :ext.engine/symbols symbols}}
                                 (get spec "prompt")
                                 (assoc (extension/prompt-key (get spec "prompt_audience"))
                                   (get spec "prompt"))

                                 (seq (get spec "gates"))
                                 (assoc :ext/op-hooks
                                   (mapv #(gate-hook sid owner generation %) (get spec "gates")))

                                 (get spec "version")
                                 (assoc :ext/version (get spec "version"))))))

(defn- public-names
  [ext]
  (map (fn [entry]
         (let [n
               (str (:ext.symbol/symbol entry))

               alias
               (extension/ext-alias-symbol ext)]

           (if (and alias (not (extension/ext-exact-symbol-names? ext)))
             (str (name alias) "_" (str/replace n "-" "_"))
             (str/replace n "-" "_"))))
       (extension/ext-symbols ext)))

(defn- names-conflict?
  [a b]
  (or (= a b) (str/starts-with? a (str b ".")) (str/starts-with? b (str a "."))))

(defn- same-except-prompt? [a b] (= (dissoc a "prompt") (dissoc b "prompt")))

(defn- broad-gate?
  "True when the gate operation `op` is a pattern that can match every operation.
   The text before the first `*` must name a family, such as `linear.` or `app/`."
  [op]
  (and (string? op)
       (str/includes? op "*")
       (not (re-find #"^[A-Za-z][A-Za-z0-9_-]*[./]" (subs op 0 (str/index-of op "*"))))))

(defn- manifest-field
  "Find a schema-owned field name, not a value or an unknown property name."
  [problems]
  (let [allowed (set (get-in (contract/schema-document "gateway")
                             ["$defs" "error_response" "properties" "error"
                              "properties" "manifest_field" "enum"]))]
    (some (fn [{:keys [instanceLocation params]}]
            (some allowed (concat [(:additionalProperty params) (:missingProperty params)]
                                  (reverse (str/split (str instanceLocation) #"/")))))
          (:errors problems))))

(defn- validate-gates!
  "Refuse a gate that can match every operation, and a gate callable that is also a
   tool: the model must never call a gate. One callable can guard many operations."
  [payload]
  (let [specs
        (when (sequential? (get payload "extensions")) (get payload "extensions"))

        gates
        (for [spec
              specs

              :when (map? spec)
              gate
              (let [gates (get spec "gates")]
                (when (sequential? gates) gates))

              :when (map? gate)]

          gate)]

    (when (some (comp broad-gate? #(get % "op")) gates)
      (refuse! 400
               :client_gate_too_broad
               "A client gate must name an operation or a narrow pattern, such as linear.*"))
    (when-let [problems (contract/explain-json "gateway" "client_extensions" payload)]
      (throw (ex-info (contract/joined-lines (contract/explain-lines problems payload))
                      {:status 400
                       :code :invalid_client_extension
                       :manifest-field (manifest-field problems)})))
    (let [tools (for [spec specs
                      symbol (get spec "symbols")]

                  (get symbol "name"))]
      (when (some (fn [gate]
                    (some #(names-conflict? (get gate "symbol") %) tools))
                  gates)
        (refuse! 400
                 :invalid_client_gate
                 "A gate callable must have its own name, not the name of a tool")))))

(defn register!
  "Validate an append-only declaration set against an idle session's loaded tools.
   An existing declaration can change only its static prompt.
   The caller holds its turn lock through installation. live? checks the actual lease."
  [sid owner payload live? environment]
  (validate-gates! payload)
  ;; A new session can need worker discovery. Do not do it under the registry lock.
  (when (delay? (:extensions environment))
    (when-not (and (util/non-blank-string? owner) (live?))
      (refuse! 403 :client_extension_owner "A live client lease is required"))
    @(:extensions environment))
  (locking registrations
    (when-not (and (util/non-blank-string? owner) (live?))
      (refuse! 403 :client_extension_owner "A live client lease is required"))
    (let [sid
          (str sid)

          before
          (get @registrations sid)

          specs
          (get payload "extensions")

          previous
          (into {} (map (juxt #(get % "name") identity) (:specs before)))

          by-name
          (into {} (map (juxt #(get % "name") identity) specs))]

      (when (and before (not= owner (:owner before)))
        (refuse! 403 :client_extension_owner "Another client owns these session extensions"))
      (when (or (not= (count specs) (count by-name))
                (not-every? (fn [[k v]]
                              (some->> (get by-name k)
                                       (same-except-prompt? v)))
                            previous))
        (refuse! 409
                 :client_extension_conflict
                 "Existing declarations can change only their prompt"))
      (let [generation
            (or (:generation before) (str (UUID/randomUUID)))

            existing
            (remove #(contains? previous (:ext/name %)) @(:extensions environment))

            previous-extensions
            (into {} (map (juxt :ext/name identity) (:extensions before)))

            declarations
            (mapv #(if (= % (get previous (get % "name")))
                     (get previous-extensions (get % "name"))
                     (extension-declaration sid owner generation %))
                  specs)

            names
            (vec (mapcat public-names declarations))

            installed-names
            (mapcat public-names existing)]

        (when (or (some #(contains? by-name (:ext/name %)) existing)
                  (not= (count specs) (count (set (map #(get % "alias") specs))))
                  (some (fn [[i a]]
                          (some #(names-conflict? a %) (subvec names (inc i))))
                        (map-indexed vector names))
                  (some (fn [a]
                          (some #(names-conflict? a %) installed-names))
                        names))
          (refuse! 409 :client_extension_conflict "Extension or symbol name already exists"))
        (swap! registrations assoc
          sid
          {:owner owner
           :generation generation
           :live? live?
           :specs specs
           :extensions declarations
           :calls (or (:calls before) {})
           :waiters (:waiters before #{})})
        declarations))))

(defn pending
  "Read pending invocations for exactly one live owning client, without consuming them."
  [sid owner]
  (locking registrations
    {:calls (mapv :wire (remove :response (vals (:calls (owned sid owner)))))}))

(defn with-waiter
  "Wake the caller when a new invocation arrives or the registration is lost."
  [sid owner wake f]
  (let [sid (str sid)
        generation (locking registrations
                     (let [registration (owned sid owner)]
                       (swap! registrations update-in [sid :waiters] conj wake)
                       (:generation registration)))]
    (try (f)
         (finally
           (locking registrations
             (when (= generation (get-in @registrations [sid :generation]))
               (swap! registrations update-in [sid :waiters] disj wake)))))))

(defn- check-result-size!
  [^bytes bytes]
  (when (> (alength bytes) (long result-max-bytes))
    (refuse! 413
             :client_call_result_limit
             (str "Application result exceeds " result-max-bytes " bytes"))))

(defn- accept-result!
  [sid owner id payload resolve-attachments]
  (validate! "client_call_result" payload)
  (locking registrations
    (let [call (get-in (owned sid owner) [:calls id])]
      (when-not call (refuse! 410 :client_call_gone "Application call is no longer pending"))
      (if-let [response (:response call)]
        (when (not= payload response)
          (refuse! 409 :client_call_conflict "Application call already has a different result"))
        (let [ids (get payload "attachments")
              rows (when (seq ids)
                     (if resolve-attachments
                       (resolve-attachments ids)
                       (refuse! 400 :invalid_client_extension "Attachment uploads are not available")))]
          (swap! registrations assoc-in [(str sid) :calls id]
                 (-> call (assoc :response payload) (dissoc :signal)))
          (deliver (:signal call) {:payload payload :attachments rows})))))
  {})

(defn complete!
  "Deliver a result from an in-process caller."
  ([sid owner id payload] (complete! sid owner id payload nil))
  ([sid owner id payload resolve-attachments]
   (check-result-size! (.getBytes ^String (wire/json-str payload) StandardCharsets/UTF_8))
   (accept-result! sid owner id payload resolve-attachments)))

(defn complete-request!
  "Check the decompressed byte count before decoding the result."
  [sid owner id ^InputStream body resolve-attachments]
  (let [bytes (if body
                (with-open [in body]
                  (.readNBytes in (int (inc (long result-max-bytes)))))
                (byte-array 0))]
    (check-result-size! bytes)
    (accept-result! sid owner id
                    (wire/parse-json (String. ^bytes bytes StandardCharsets/UTF_8))
                    resolve-attachments)))

(defn activity!
  "Publish presentation data; lifecycle and invocation identity remain host-owned."
  [sid owner id presentation]
  (when-not (contract/valid-json? "activity" "presentation" presentation)
    (refuse! 400 :invalid_client_activity "Invalid Activity presentation"))
  (locking registrations
    (let [call (get-in (owned sid owner) [:calls id])]
      (when (or (nil? call) (:response call))
        (refuse! 410 :client_call_gone "Application call is no longer pending"))
      (reset! (:activity call) presentation)))
  {})
