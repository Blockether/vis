(ns vis
  "Transport and local operations for the Vis guest."
  (:import [java.util Base64]))

(def ^:dynamic ^:no-doc *invoke* nil)

(def ^:dynamic ^:no-doc *definitions* nil)

(def ^:dynamic ^:no-doc *typed-handles* false)

(def ^:dynamic session nil)

(def ^:dynamic roots {})

(def ^:private registry (atom {}))

(declare ^:private bind-tool! unbind-tool! send-request)

(defrecord Page [text next-offset is-capped]
  Object
    (toString [_] text))

(defmethod print-method Page [page out] (.write ^java.io.Writer out ^String (:text page)))

(defn- page
  [text offset resume window walk]
  (with-meta (->Page text offset (some? resume)) {::resume resume ::window window ::walk walk}))

(defn- encode
  [value]
  (cond (bytes? value) {"__vis_bytes__" (.encodeToString (Base64/getEncoder) ^bytes value)}
        (and *typed-handles* (::handle (meta value)) (not (contains? value "__vis_shell_task__"))) {"__vis_handle__" (::handle (meta value))}
        (map? value) (into {}
                           (map (fn [[k v]]
                                  [(if (keyword? k) (name k) k) (encode v)]))
                           value)
        (coll? value) (mapv encode value)
        (or (symbol? value) (keyword? value)) (str (if (keyword? value) (name value) value))
        :else value))

(defn- page-request
  [request]
  {"tool" "__vis_page_call__" "args" [request] "kwargs" nil})

(defn- decode-bytes ^bytes [^String data]
  (.decode (Base64/getDecoder) data))

(defn- task-handle [value id]
  (with-meta value {:vis/task true ::handle {"kind" "task" "id" id}}))

(defn- decode
  [value]
  (cond (vector? value) (mapv decode value)
        (not (map? value)) value
        (contains? value "__vis_bytes__") (decode-bytes (get value "__vis_bytes__"))
        (contains? value "__vis_display__")
        (let [result (decode (get value "value"))]
          (if (map? result) (vary-meta result assoc :vis/display (get value "__vis_display__")) result))
        (contains? value "__vis_file_error__")
        (let [{:strs [kind message]} (get value "__vis_file_error__")]
          (throw (ex-info message {:file/error-type kind})))
        (contains? value "__vis_page__")
        (let [{:strs [text next_offset next all data]}
              (get value "__vis_page__")

              resume
              (when next (fn [] (send-request (page-request next))))

              window
              (when all (fn [count-arg] (send-request (page-request (merge all count-arg)))))

              walk
              (when all (fn [n] (send-request (page-request (assoc all "door" "page.pages" "max_pages" (encode n))))))]

          (into (page text next_offset resume window walk) (update-vals (or data {}) decode)))
        (contains? value "__vis_print__") (do (when-some [text (get value "__vis_print__")]
                                                (println text))
                                              (decode (get value "value")))
        (contains? value "__vis_bind__") (let [{:strs [tools remove]} (get value "__vis_bind__")]
                                           (doseq [id remove]
                                             (unbind-tool! id))
                                           (doseq [row tools]
                                             (bind-tool! row))
                                           (decode (get value "value")))
        (contains? value "__vis_host_task__") (let [row (get value "__vis_host_task__")]
                                               (task-handle row (get row "id")))
        (contains? value "__vis_subagent_tasks__") (mapv #(task-handle % (get % "id"))
                                                          (get value "__vis_subagent_tasks__"))
        (contains? value "__vis_shell_task__") (task-handle value (get-in value ["__vis_shell_task__" "id"]))
        :else (update-vals value decode)))

(defn- send-request
  [{:strs [tool args kwargs]}]
  (when-not *invoke* (throw (ex-info "No Vis block is active." {})))
  (decode (*invoke* tool args kwargs)))

(defn- rpc [tool args kwargs]
  (send-request {"tool" tool "args" (mapv encode args) "kwargs" (when kwargs (encode kwargs))}))

(defn ^:no-doc call [tool & args] (rpc tool args nil))

(defn ^:no-doc unbind-tool!
  [id]
  (locking registry
    (when-let [{:keys [qualified interned?]} (get @registry id)]
      (when interned? (ns-unmap (symbol (namespace qualified)) (symbol (name qualified))))
      (swap! registry dissoc id))))

(defn ^:no-doc bind-tool!
  [{:strs [id name doc contract local prefix keywords keyword_result keyword_items symbol_items]}]
  (locking registry
    (unbind-tool! id)
    (when name
      (let [qualified
            (symbol name)

            space
            (symbol (namespace qualified))

            member
            (symbol (clojure.core/name qualified))

            ns
            (or (find-ns space) (create-ns space))

            existing
            (get (ns-interns ns) member)

            interned?
            (and (not local) (not existing))

            v
            (if interned?
              (intern ns
                      member
                      (fn [& args]
                        (let [args
                              (vec args)

                              tail
                              (peek args)

                              kwargs?
                              (and keywords (map? tail) (seq tail) (every? keyword? (keys tail)))

                              result
                              (rpc (or (first prefix) id)
                                   (into (vec (rest prefix)) (if kwargs? (pop args) args))
                                   (when kwargs? tail))]

                          (cond keyword_result (update-keys result keyword)
                                keyword_items (mapv #(update-keys % keyword) result)
                                symbol_items (mapv symbol result)
                                :else result))))
              existing)]

        (when (or local interned?)
          (when-not v (throw (ex-info (str "Missing local guest binding: " name) {})))
          (alter-meta! v assoc :doc doc :contract contract)
          (swap! registry assoc id {:qualified qualified :interned? interned?}))))))

(defn wait-first
  [handles & [millis]]
  (let [result (rpc "wait-first" [handles millis] nil)]
    {:done (mapv handles (get result "done"))
     :pending (mapv handles (get result "pending"))}))

(defn defs
  ([] (defs nil))
  ([target] (when *definitions* (*definitions* target))))

(defn next-page
  [page]
  (when-let [resume (::resume (meta page))]
    (resume)))

(defn pages
  ([first-page] (pages first-page nil))
  ([first-page max-pages]
   (let [walk (or (::walk (meta first-page))
                  (throw (ex-info "The host did not supply a walk for this page." {})))
         rest-pages (walk max-pages)]
     (if (= 0 max-pages) [] (into [first-page] rest-pages)))))

(defn- page-window [page count-arg]
  (if-let [window (::window (meta page))]
    (window count-arg)
    (throw (ex-info "The host did not supply a window for this page." {}))))

(defn all
  ([page] (page-window page nil))
  ([page max-pages] (page-window page {"max_pages" (encode max-pages)})))

(defn gather
  [& thunks]
  (let [tasks
        (mapv #(future (try {:value (%)} (catch Throwable t {:error t}))) thunks)

        results
        (mapv deref tasks)]

    (when-let [[slot failure] (first (keep-indexed (fn [i r]
                                                     (when-let [e (:error r)]
                                                       [i e]))
                                                   results))]
      (throw (ex-info (str "Gather call " (inc slot) " failed: " (ex-message failure))
                      {:slot slot}
                      failure)))
    (mapv :value results)))
