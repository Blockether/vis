(ns com.blockether.vis.internal.gateway.server.transcripts
  "Transcript routes: a session's transcript as JSON, Markdown or HTML, its
   artifacts, and its activity pages and exports."
  (:require [clojure.string :as str]
            [com.blockether.vis.contract.activity :as activity-contract]
            [com.blockether.vis.contract.wire :as wire]
            [com.blockether.vis.internal.extension.core :as extension]
            [com.blockether.vis.internal.foundation.introspection :as introspection]
            [com.blockether.vis.internal.gateway.server.http :as http]
            [com.blockether.vis.internal.gateway.state :as state]
            [com.blockether.vis.internal.gateway.transcript-export :as transcript-export]
            [com.blockether.vis.internal.loop :as lp]
            [com.blockether.vis.internal.persistance.core :as persistance]
            [com.blockether.vis.internal.util :as util]
            [ring.core.protocols :as ring-protocols])
  (:import [java.io OutputStream]))

(defn- transcript-handler
  "Transcript rows for a session, optionally WINDOWED: `?limit=` (window size,
  defaulting to the NEWEST rows) and `?offset=` (0-based start in the
  oldest-first list). Without them the whole transcript is returned, so an older
  client is unaffected. The window is sliced BEFORE hydration, so a page costs
  page-sized work instead of session-sized work, and it is ALSO capped in bytes
  (turn count does not bound bytes: one real session's newest 24 turns encode to
  9.5 MB). The reply's `offset` can therefore be HIGHER than the one asked for —
  page from the RETURNED offset, never from your own arithmetic.

  A window param that is PRESENT but unparsable is a 400, never a silent
  fallback: falling back would answer garbage with the whole (40 MB on a big
  session) transcript — the exact cost this endpoint exists to avoid. In-range
  policy is `state/transcript-page`'s: it clamps, so `?limit=0` honestly means
  zero rows."
  [request]
  (if-let [sid (http/path-sid request)]
    (let [given? (fn [k]
                   (some? (get-in request [:query-params k])))
          limit (http/query-long request "limit")
          offset (http/query-long request "offset")
          iteration-limit (http/query-long request "iteration_limit")]

      (if (or (and (given? "limit") (nil? limit))
              (and (given? "offset") (nil? offset))
              (and (given? "iteration_limit")
                   (or (nil? iteration-limit) (not (pos? (long iteration-limit))))))
        (http/error-response 400
                             :invalid-window
                             "limit and offset must be integers; iteration_limit must be positive")
        (let [page (state/transcript-page sid
                                          (cond-> {:limit limit :offset offset :retain-json? true
                                                   :descriptors-only?
                                                   (= "descriptors" (get-in request [:query-params "attachments"]))}
                                            iteration-limit
                                            (assoc :iteration-limit iteration-limit)))
              envelope {"total" (:total page) "offset" (:offset page) "has_more" (:has-more page)}]
          (if-let [rows (:turns-json page)]
            (let [meta-json (wire/canonical-json-str envelope)]
              {:status 200
               :headers {"Content-Type" "application/json"}
               :body (str "{\"turns\":[" (str/join "," rows) "]," (subs meta-json 1))})
            (http/canonical-json-response (assoc envelope "turns" (:turns page)))))))
    (http/session-404 (get-in request [:path-params :sid]))))

(def ^:private inspect-positions #{"turn" "iteration" "block" "offset" "limit"})

(defn- inspect-session-handler
  "Read one session view without starting its sandbox."
  [request]
  (let [sid-str (get-in request [:path-params :sid])]
    (if-let [sid (http/path-sid request)]
      (let [params (:query-params request)]
        (if-let [key (first (sort (remove (conj inspect-positions "view" "search") (keys params))))]
          (if (state/session-exists? sid)
            (http/error-response 400 :invalid-request (str "Unknown session selector: " key))
            (http/session-404 sid-str))
          (let [opts (cond-> (into {} (keep (fn [key]
                                             (when-let [raw (get params key)]
                                               [key (or (http/query-long request key) raw)])))
                                   inspect-positions)
                       (contains? params "view") (assoc "view" (or (http/query-str request "view") ""))
                       (contains? params "search") (assoc "search" (or (http/query-str request "search") "")))
                env (assoc (lp/live-env-for sid) :session-id sid :db-info (lp/db-info))
                answer (-> (introspection/read-session env sid opts)
                           extension/stamp-public-result-op
                           :result)]
            (cond (nil? (get answer "session")) (http/session-404 sid-str)
                  (get answer "error") (http/error-response 400 :invalid-request (get answer "error"))
                  :else (http/json-response answer)))))
      (http/session-404 sid-str))))

(defn- session-artifacts-handler
  "GET /v1/sessions/:sid/artifacts — `{\"artifacts\": [descriptor, …]}` for the
   WHOLE session, oldest turn first, metadata only. A gallery asks this once
   instead of deriving itself from the transcript page it happens to hold, which
   listed only what the reader had already scrolled back to."
  [request]
  (if-let [sid (http/path-sid request)]
    (http/json-response {:artifacts (state/session-artifacts sid)})
    (http/session-404 (get-in request [:path-params :sid]))))

(defn- transcript-md-handler
  "Render a session as the Markdown export (`transcript-export/md`): each turn as the Compact
   mode of the session screen shows it. Every surface (CLI, TUI, Companion) exports
   through it, so a channel can show it without its own transcript renderer."
  [request]
  (if-let [body (some-> (http/path-sid request)
                        transcript-export/md)]
    {:status 200 :headers {"Content-Type" "text/markdown; charset=utf-8"} :body body}
    (http/session-404 (get-in request [:path-params :sid]))))

(defn- transcript-html-handler
  "Render a session as the standalone HTML export: the Companion's own transcript
   page with the session's rows in it (`transcript-export/html`). Every surface (CLI,
   TUI, Companion, SDK) exports through it. A gateway without the web app answers 503."
  [request]
  (if-let [sid (http/path-sid request)]
    (try (if-let [html (transcript-export/html sid)]
           {:status 200 :headers {"Content-Type" "text/html; charset=utf-8"} :body html}
           (http/session-404 (get-in request [:path-params :sid])))
         (catch clojure.lang.ExceptionInfo error
           (if (= :transcript-export/no-template (:type (ex-data error)))
             (http/public-error-response
               503 "web_app_missing"
               "HTML export needs the Vis web app. Export Markdown or a snapshot.")
             (throw error))))
    (http/session-404 (get-in request [:path-params :sid]))))

(defn- activity-page-request
  [request export?]
  (let [params
        (:query-params request)

        integer-param
        (fn [key default]
          (if-let [value (get params key)]
            (or (parse-long value)
                (throw (ex-info "Activity page parameters must be integers"
                                {:type :activity/invalid-page})))
            default))

        sid
        (http/path-sid request)

        aid
        (some-> (get-in request [:path-params :aid])
                parse-uuid)

        page
        (when (and sid aid)
          (persistance/db-activity-page (lp/db-info)
                                        sid
                                        (str aid)
                                        (if export?
                                          {}
                                          {:after (integer-param "after" 0)
                                           :limit (integer-param "limit"
                                                                 activity-contract/page-row-limit)
                                           :q (get params "q")})))

        revision
        (integer-param "revision" nil)]

    (when (and page revision (not= revision (get-in page [:history :revision])))
      (throw (ex-info "Activity changed; reload the history and retry"
                      {:type :activity/revision-conflict})))
    {:sid sid :aid (str aid) :page page}))

(defn- activity-error-response
  [error]
  (case (:type (ex-data error))
    :activity/invalid-page
    (http/public-error-response 400 "invalid_activity_page" (ex-message error))

    :activity/revision-conflict
    (http/public-error-response 409 "activity_changed" (ex-message error))

    :activity/invalid-projection
    (http/error-response 500 "invalid_activity_projection" (ex-message error))

    (throw error)))

(defn- activity-page-handler
  [request]
  (try
    (if-let [page (:page (activity-page-request request false))]
      (http/json-response page)
      (http/error-response 404 "activity_not_found" "Activity history not found in this session"))
    (catch clojure.lang.ExceptionInfo error (activity-error-response error))))

(defn- export-projection [page aid after]
  (when-let [{:keys [history] :as projection} (activity-contract/from-wire (wire/->wire page))]
    (let [{:keys [id next-after]} history]
      (when (and (= aid id) (= after (:after history)) (or (nil? next-after) (> next-after after)))
        projection))))

(defn- abort-activity-export!
  [^OutputStream output message]
  ;; Clients reject a marked stream even if an adapter closes it without an error.
  (.write output (util/utf8 "\n\nINCOMPLETE EXPORT: Activity changed. Reload and retry.\n"))
  (throw (java.io.IOException. ^String message)))

(defn- write-activity-export!
  [^OutputStream output sid aid revision projection]
  (loop [current projection
         first? true]
    (let [text (activity-contract/copy-text current)
          chunk (if first? text (subs text (count "ACTIVITY")))]
      (.write output (util/utf8 chunk)))
    (.flush output)
    (when-let [after (get-in current [:history :next-after])]
      (let [page (try (persistance/db-activity-page (lp/db-info) sid aid {:after after})
                      (catch Exception _
                        (abort-activity-export! output "Activity history could not be read")))]
        (when-not (= revision (get-in page [:history :revision]))
          (abort-activity-export! output "Activity changed during export"))
        (recur (or (export-projection page aid after)
                   (abort-activity-export! output "Activity history could not be read"))
               false)))))

(defn- activity-export-handler
  "Stream complete redacted history one page at a time. Never mix revisions or build
   the full export in gateway memory; an interrupted export must be retried."
  [request]
  (try
    (let [{:keys [sid aid page]} (activity-page-request request true)]
      (if page
        (let [projection (or (export-projection page aid 0)
                             (throw (ex-info "Activity history could not be read"
                                             {:type :activity/invalid-projection})))
              revision (get-in projection [:history :revision])]
          {:status 200
           :headers {"Content-Type" "text/plain; charset=utf-8"
                     "Content-Disposition" (str "attachment; filename=\"activity-" aid ".txt\"")
                     "X-Vis-Activity-Revision" (str revision)}
           :body (reify
                   ring-protocols/StreamableResponseBody
                     (write-body-to-stream [_ _ output]
                       (write-activity-export! output sid aid revision projection)))})
        (http/error-response 404 "activity_not_found" "Activity history not found in this session")))
    (catch clojure.lang.ExceptionInfo error (activity-error-response error))))

(def handlers
  "Handlers for this namespace's routes, keyed by the gateway contract's `[method path]`."
  {[:get "/v1/sessions/:sid/transcript"] transcript-handler
   [:get "/v1/sessions/:sid/inspect"] inspect-session-handler
   [:get "/v1/sessions/:sid/artifacts"] session-artifacts-handler
   [:get "/v1/sessions/:sid/transcript.md"] transcript-md-handler
   [:get "/v1/sessions/:sid/transcript.html"] transcript-html-handler
   [:get "/v1/sessions/:sid/activity/:aid"] activity-page-handler
   [:get "/v1/sessions/:sid/activity/:aid/export"] activity-export-handler})
