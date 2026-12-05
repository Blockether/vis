(ns com.blockether.vis.internal.extension.loose-access
  "Review extra access for a bound loose source. Pending requests grant nothing."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [com.blockether.vis.internal.config.core :as config]
            [com.blockether.vis.internal.extension.approval :as approval]
            [com.blockether.vis.internal.extension.loose-source :as loose]
            [com.blockether.vis.internal.paths :as paths]
            [com.blockether.vis.internal.runtime.packages :as packages]
            [com.blockether.vis.internal.sandbox.jail :as jail]
            [com.blockether.vis.internal.sandbox.policy :as policy]
            [com.blockether.vis.internal.util :as util])
  (:import [java.io File]))

(set! *warn-on-reflection* true)

(def ^:private ^:const max-requests 256)

(defn identity-for
  "Get the approval identity from checked host records, not from a service payload."
  [descriptor source declaration]
  {"path" (:path source)
   "source_digest" (:digest source)
   "runtime_id" (get descriptor "id")
   "runtime_digest" (:digest descriptor)
   "extension" (get declaration "name")})

(defn- source-key [identity] (select-keys identity ["path" "runtime_id"]))

(defn- refuse! [message] (throw (ex-info message {:vis/user-error true})))

(defn- env-name?
  [name]
  (and (re-matches #"[A-Za-z_][A-Za-z0-9_]{0,127}" name)
       (not (re-find #"(?i)^(?:VIS_|PATH$|HOME$|USER$|SHELL$|TMPDIR$|PWD$)" name))
       (contains? (jail/declared-env {:env-values {name "test"}}) name)))

(defn- endpoint?
  [name]
  (when-let [[_ port] (re-matches #"(?:[a-z0-9][a-z0-9.-]{0,252}|\[[0-9a-f:.]{2,45}\]):([0-9]{1,5})"
                                  name)]
    (<= 1 (parse-long port) 65535)))

(defn- write-path!
  [{:strs [path extension]} name]
  (let [^File file
        (io/file name)

        vis-home
        (io/file (paths/vis-home))

        source-dir
        (.getParentFile (io/file path))]

    (when-not (and (.isAbsolute file)
                   (.exists file)
                   (= file (.getCanonicalFile file))
                   (not (.startsWith (.toPath file) (.toPath (.getCanonicalFile vis-home))))
                   (not (.startsWith (.toPath file) (.toPath source-dir)))
                   (not (.startsWith (.toPath source-dir) (.toPath file))))
      (refuse! "Use an existing, canonical path outside the source directory and Vis home."))
    (:path (policy/extension-grant
             extension
             {"path" name "mode" "read_write" "reason" "Loose extension write request."}
             {:home (System/getProperty "user.home") :vis-home (str vis-home)}))))

(defn- checked-request
  [identity kind name]
  (when-not (and (string? name)
                 (<= 1 (count name) 1024)
                 (not (re-find #"\p{Cntrl}" name))
                 (case kind
                   "env"
                   (env-name? name)

                   "exec"
                   (re-matches #"[A-Za-z0-9_][A-Za-z0-9_.+-]{0,127}" name)

                   ("network" "proxy")
                   (endpoint? name)

                   "write"
                   (write-path! identity name)

                   false))
    (refuse! "Invalid loose extension access request."))
  [kind name])

(defn- declared-requests
  [identity {:strs [env executables grants]}]
  (into (sorted-set)
        (keep (fn [[kind name]]
                (try (checked-request identity kind name) (catch Exception _ nil))))
        (concat (map #(vector "env" %) env)
                (map #(vector "exec" (get % "name")) executables)
                (keep #(when (= "read_write" (get % "mode")) ["write" (get % "path")]) grants))))

(defn- review-id [identity requests] (util/sha256-hex (util/canonical-json [identity requests])))

(defn- with-requests
  [identity prior requests]
  (let [requests
        (vec (into (sorted-set) (concat (get prior "requests") requests)))

        id
        (review-id identity requests)]

    (when (> (long (count requests)) (long max-requests))
      (refuse! "The loose extension access request limit was reached."))
    (cond-> {"identity" identity "requests" requests "id" id}
      (= id (get prior "id"))
      (merge (select-keys prior ["approval"])))))

(defn- source-current?
  [{:strs [path source_digest]}]
  (try (= source_digest (:digest (loose/read! (io/file path)))) (catch Exception _ false)))

(defn- current-review?
  [{:strs [runtime_id runtime_digest] :as identity}]
  (and (source-current? identity)
       (= runtime_digest (:digest (packages/descriptor runtime_id)))))

(defn seed!
  "Record access declared by SDK registration before an extension is called."
  [identity declaration]
  (let [requests
        (declared-requests identity declaration)

        key
        (source-key identity)

        row
        (approval/loose-receipt key)]

    (when (or (not= identity (get row "identity"))
              (not-every? (set (get row "requests")) requests))
      (approval/update-loose!
        key
        (fn [prior]
          (cond (= identity (get prior "identity")) (with-requests identity prior requests)
                (current-review? identity) (with-requests identity nil requests)
                :else prior))))
    nil))

(defn receipt
  "Read approval for this exact source and runtime revision only."
  [identity]
  (let [row (approval/loose-receipt (source-key identity))]
    (when (= identity (get row "identity")) row)))

(defn- exec-declaration
  [requests]
  {"executables" (into []
                       (keep (fn [[kind name]]
                               (when (= "exec" kind)
                                 {"name" name "reason" "Loose extension access."})))
                       requests)})

(defn launch-access
  "Verify the reviewed access that the next worker can enforce."
  [identity row]
  (when-let [review (get row "approval")]
    (let [requests (get row "requests")]
      {:id (get row "id")
       :grants (set requests)
       :direct-network? (true? (get review "direct_network"))
       :programs (approval/verified-executables! review (exec-declaration requests))
       :write-paths (into []
                          (keep (fn [[kind name]]
                                  (when (= "write" kind) (write-path! identity name))))
                          requests)
       :environment (jail/declared-env {:env-values
                                        (into {}
                                              (keep (fn [[kind name]]
                                                      (when (= "env" kind)
                                                        [name (config/extension-env-value name)])))
                                              requests)})})))

(defn request!
  "Check the current process grant or record a pending request for the bound source."
  [identity access rate declared-env {:strs [kind name]}]
  (let [now
        (System/nanoTime)

        attempts
        (swap! rate (fn [[start n]]
                      (if (and start (< (- now ^long start) 1000000000))
                        [start (inc ^long n)]
                        [now 1])))]

    (when (> (long (second attempts)) 64)
      (refuse! "The loose extension access request rate limit was reached."))
    (when (and (= "env" kind) (not (contains? declared-env name)))
      (refuse! "Declare the environment name in the loose extension before requesting access."))
    (let [request (checked-request identity kind name)]
      (if (contains? (:grants access) request)
        {:is_approved true}
        (do
          (when-not (some #{request} (get (receipt identity) "requests"))
            (approval/update-loose!
              (source-key identity)
              (fn [prior]
                (when (and (not= identity (get prior "identity")) (not (current-review? identity)))
                  (refuse! "The loose extension changed. Reload it before requesting access."))
                (with-requests identity (when (= identity (get prior "identity")) prior) [request]))))
          {:is_approved false})))))

(defn proxy-destination-policy
  "Gate one worker's proxy requests before resolver I/O. The proxy token identifies the worker."
  [identity access rate bound? host port]
  (try (let [host
             (str/lower-case (str host))

             host
             (if (and (str/includes? host ":") (not (str/starts-with? host "[")))
               (str "[" host "]")
               host)

             name
             (str host ":" port)]

         (if (and @bound?
                  (:is_approved (request! identity access rate #{} {"kind" "proxy" "name" name})))
           {:allow? true}
           {:allow? false
            :reason (str "Approve network "
                         name
                         " for "
                         (get identity "extension")
                         ": vis extension requests")}))
       (catch Exception _ {:allow? false :reason "The loose extension proxy request is denied."})))

(defn pending-summary
  "Return the settings notice for this source, if its request set is pending."
  [identity]
  (let [row (receipt identity)]
    (when (and (seq (get row "requests")) (not (get row "approval")))
      {:id (get row "id") :count (count (get row "requests"))})))

(defn pending
  "Read pending reviews. No source code runs."
  []
  (sort-by (juxt #(get-in % ["identity" "extension"]) #(get-in % ["identity" "path"]))
           (filter #(and (seq (get % "requests")) (not (get % "approval")))
                   (approval/loose-receipts))))

(defn stage-direct!
  "Start an operator-requested direct network review for a previously bound loose file."
  [extension endpoint source]
  (when-not extension (refuse! "Name the loose extension for this direct network request."))
  (let [source (when source (.getCanonicalPath (io/file source)))
        matches (filter (fn [{:strs [identity]}]
                          (and (= extension (get identity "extension"))
                               (or (nil? source) (= source (get identity "path")))
                               (current-review? identity)))
                        (approval/loose-receipts))]
    (case (count matches)
      0 (refuse! "No current loose extension matches. Load it and try again.")
      1 (let [identity (get (first matches) "identity")]
          (request! identity nil (atom nil) #{} {"kind" "network" "name" endpoint}))
      (refuse! "More than one loose file matches. Use --source to select the file."))))

(defn approve!
  "Approve the exact review the operator selected. A stale review cannot grant access."
  ([id] (approve! id false))
  ([id direct-network?]
   (if-let [{:strs [identity]} (some #(when (= id (get % "id")) %) (pending))]
     (approval/update-loose!
       (source-key identity)
       (fn [{:strs [requests] :as row}]
         (when-not (and (= id (get row "id"))
                        (not (get row "approval"))
                        (current-review? identity))
           (refuse! "The review changed. Reload the extension and list its requests again."))
         (let [network? (boolean (some #(= "network" (first %)) requests))]
           (when-not (= network? (true? direct-network?))
             (refuse!
               (if network?
                 "Review direct network to all hosts and pass --direct-network. No access changed."
                 "This review does not request direct network. Omit --direct-network.")))
           (assoc row
             "approval" (approval/review-grants! {"approved_by" (System/getProperty "user.name")
                                                  "direct_network" network?}
                                                 (exec-declaration requests))))))
     (refuse! "No pending review has this ID. List the current extension requests."))))

(defn message
  "Describe a denied request without including command arguments or environment values."
  [identity kind name]
  (let [extension (get identity "extension")]
    (str "Approve " kind " " name " for " extension ": vis extension requests")))
