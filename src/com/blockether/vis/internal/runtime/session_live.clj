(ns com.blockether.vis.internal.runtime.session-live
  "App, media, and Task services of the session worker."
  (:require [charred.api :as json]
            [com.blockether.vis.contract.document :as document]
            [com.blockether.vis.contract.wire :as wire]
            [com.blockether.vis.internal.extension.core :as extension]
            [com.blockether.vis.internal.foundation.shell :as shell]
            [com.blockether.vis.internal.foundation.shim-attach :as attach]
            [com.blockether.vis.internal.runtime.guest-ui :as ui]
            [com.blockether.vis.internal.runtime.session-tasks :as tasks]
            [com.blockether.vis.internal.task :as task]
            [com.blockether.vis.internal.view.core :as view])
  (:import [java.net URI URISyntaxException]
           [java.util Base64]))

(defn- fail! [message] (throw (ex-info message {:file/error-type "ValueError"})))

(defn- check!
  [rule value]
  (when-not (document/valid? "session-services" rule value)
    (fail! "The session service received invalid data."))
  value)

(defn- capability!
  [env {:strs [id token]}]
  (let [sid
        (:session tasks/*block*)

        entry
        (task/guest-task sid id)

        shell
        (when (and (= :bash (:kind entry)) (shell/shell-enabled? env))
          (tasks/shell-capability sid id))

        expected
        (if (= :bash (:kind entry)) (:token shell) (:restore-key entry))]

    (tasks/check-cancel! tasks/*block*)
    (when-not (and entry (= token expected))
      (fail! "The Task does not belong to this session or has expired."))
    (assoc entry :shell shell)))

(defn- outcome
  [sid {:keys [id shell]} answer]
  (let [result
        (tasks/task-reply answer)

        snapshot
        (or (:snapshot answer)
            (when shell (shell/sdk-task-op shell "snapshot" {}))
            (when (#{:running :detached} (:state answer))
              (let [{:keys [task record]} (task/status sid id true)]
                (or record task))))]

    (cond-> result
      snapshot
      (assoc "snapshot" snapshot))))

(defn- task-operation!
  [env! {:strs [handle operation] :as payload}]
  (check! "task_operation_request" payload)
  (let [{:keys [id] :as entry}
        (capability! (env!) handle)

        sid
        (:session tasks/*block*)]

    (case operation
      "snapshot"
      (outcome sid entry (or (task/await! sid id {}) {:state :missing}))

      "cancel"
      (boolean (task/cancel! sid id :agent)))))

(defn- task-wait!
  [env! {:strs [handles timeout_ms mode] :as payload}]
  (check! "task_wait_request" payload)
  (let [{:keys [session] :as ctx}
        tasks/*block*

        env
        (env!)

        entries
        (mapv #(capability! env %) handles)]

    (when (and (nil? timeout_ms) (some :shell entries))
      (fail! "A shell Task wait needs a time limit."))
    (if (= "one" mode)
      (let [entry
            (first entries)

            id
            (:id entry)

            answer
            (tasks/await-task! ctx id timeout_ms)]

        (if (= :running (:state answer))
          {"done" [] "pending" [0] "outcomes" []}
          (do (task/observed! session id)
              {"done" [0] "pending" [] "outcomes" [(outcome session entry answer)]})))
      (let [{:keys [done pending]} (tasks/observe-first! ctx (mapv :id entries) timeout_ms)]
        {"done" done
         "pending" pending
         "outcomes" (mapv (fn [index]
                            (let [{:keys [id] :as entry} (entries index)
                                  answer (or (task/await! session id {}) {:state :missing})]

                              (task/observed! session id)
                              (outcome session entry answer)))
                          done)}))))

(defn- app-operation!
  [env! {:strs [view_id operation options] :as payload}]
  (check! "app_operation_request" payload)
  (let [{:keys [session] :as ctx} tasks/*block*]
    (tasks/check-cancel! ctx)
    (extension/with-context
      {:env (env!)}
      (when-not (and session (view/owned-live-in? session nil view_id))
        (fail! "The app does not belong to this session."))
      (let [request (wire/json-str (cond-> (assoc options "view_id" view_id "op" operation)
                                     (= "events" operation) (assoc "public_only" true)))]
        (try (if (= "watch" operation)
               (let [{:keys [id restore-key]}
                     (tasks/start-readiness-task! session tasks/*origin* (view/app-watch! request))]
                 {"id" id "token" restore-key})
               (json/read-json (view/app-json! request)))
             (catch clojure.lang.ExceptionInfo e (fail! (ex-message e))))))))

(defn- check-media-url!
  [url]
  (let [^URI uri (try (URI. ^String url) (catch URISyntaxException _ nil))]
    (when-not (and uri (#{"http" "https"} (.getScheme uri))
                   (.getHost uri) (nil? (.getUserInfo uri)))
      (fail! "Give an HTTP or HTTPS media URL without credentials."))))

(defn- view-media!
  [env! {:strs [operation request] :as payload}]
  (check! "view_media_request" payload)
  (tasks/check-cancel! tasks/*block*)
  (when-some [url (get request "url")] (check-media-url! url))
  (let [env
        (env!)

        request
        (if-some [encoded (get request "base64")]
          (assoc (dissoc request "base64")
            "data" (try (.decode (Base64/getDecoder) ^String encoded)
                        (catch IllegalArgumentException _ (fail! "The media data is not base64."))))
          request)

        fields
        (try (ui/session-media-reply env operation request)
             (catch clojure.lang.ExceptionInfo e
               (throw (ex-info (ex-message e)
                               {:file/error-type (or (:file/error-type (ex-data e))
                                                     (:media-error (ex-data e))
                                                     "ValueError")}))))

        reply
        (check! "view_media_reply" {"fields" fields})]

    (extension/with-context {:env env}
                            (cond-> reply
                              (or (get fields "data") (get fields "url"))
                              (assoc "attachment_id" (attach/record-view-media! fields))))))

(defn bindings
  "The live app, media, and Task services of a session runtime."
  [service env!]
  [(service "app_operation"
            "Read events, watch, patch or close an app of this session."
            ["view_id" "operation"]
            ["options"]
            (partial app-operation! env!))
   (service "task_operation"
            "Read or cancel a Task of this session."
            ["handle" "operation"]
            []
            (partial task-operation! env!))
   (assoc (service "task_wait"
                   "Wait for a Task or the first of a group of Tasks."
                   ["handles" "mode"]
                   ["timeout_ms"]
                   (partial task-wait! env!))
     :parallel? true)
   (service "view_media"
            "Read and admit media for a view."
            ["operation" "request"]
            []
            (partial view-media! env!))])
