(ns com.blockether.vis.contract.sdk-conformance-test
  "Check the gateway exchanges that SDK tests replay."
  (:require [clojure.java.io :as io]
            [clojure.set :as set]
            [clojure.string :as str]
            [com.blockether.vis.contract.document :as document]
            [com.blockether.vis.contract.gateway :as gateway]
            [com.blockether.vis.contract.openapi :as openapi]
            [com.blockether.vis.contract.wire :as wire]
            [lazytest.core :refer [defdescribe expect it]])
  (:import [java.util Base64]))

(defn- read-fixture
  [name]
  (wire/parse-json (slurp (io/resource (str "vis-contract/fixtures/" name ".json")))))

(def ^:private suite (delay (read-fixture "sdk-exchanges")))

(def ^:private gateway-answers (delay (get (read-fixture "gateway-answers") "answers")))

(defn- operation
  [route]
  (let [[method path] (str/split route #" " 2)]
    (gateway/operation (keyword (str/lower-case method)) path)))

(defn- schema-address
  [ref]
  (when ref
    (if-let [[_ schema definition] (re-matches #"(.+)\.json#/\$defs/(.+)" (name ref))]
      [schema definition]
      ["gateway" (name ref)])))

(defn- response-ref
  [{:keys [response-schema] :strs [statuses]} status]
  (or (get-in statuses [(str status) "schema"])
      (if (>= (long status) 400) "error_response" response-schema)))

(defn- assert-schema!
  [ref body message]
  (let [[doc definition] (schema-address ref)]
    (expect (some? ref) message)
    (when-let [errors (document/explain-json doc definition body)]
      (expect (nil? errors) (str message ": " (pr-str errors))))))

(defn- assert-body!
  [data message]
  (when data
    (expect (map? data) message)
    (expect (= 1 (count data)) message)
    (let [[kind value] (first data)]
      (case kind
        "json"
        nil

        "text"
        (expect (string? value) message)

        "base64"
        (expect (pos? (alength (.decode (Base64/getDecoder) ^String value))) message)

        "events"
        (expect (and (vector? value) (seq value)) message)

        (expect false message)))))

(defn- assert-event!
  [{:strs [event data]} route]
  (let [ref (case event
              "signal"
              "bus_signal"

              "view.event"
              "sdk_view_event"

              "subscription.ready"
              "subscription_ready"

               "stream.ready" "stream_ready"
               "session.attached" "session_attached"
               "session.detail" "session_detail"

               (if (gateway/job-event-types event) "job_event_payload" "session_event"))]
    (assert-schema! ref data (str route " event " event))
    (when (= ref "session_event")
      (expect (= event (get data "type")) route)
      (when-let [payload (get gateway/session-event-payloads event)]
        (assert-schema! payload
                        (dissoc data "schema" "seq" "ts" "session_id" "type")
                        (str route " payload " event))))))

(defn- assert-exchange!
  [route {:strs [request response]}]
  (let [[_ template]
        (str/split route #" " 2)

        uri
        (get request "path")

        [{path :path}]
        (gateway/match-route uri)

        {:keys [request-schema] :as op}
        (operation route)

        {:strs [status]}
        response

        req
        (get request "body")

        res
        (get response "body")]

    (expect (if-let [prefix (and (nil? path) (second (re-matches #"(.+/)\*[^/]+" template)))]
              (and (str/starts-with? uri prefix) (< (count prefix) (count uri)))
              (= template path))
            route)
    (expect (and (integer? status) (or (= 101 status) (<= 200 status 499))) route)
    (expect (every? map? (map #(get % "headers") [request response])) route)
    (assert-body! req route)
    (assert-body! res route)
    (case (:request op)
      :none
      (expect (nil? req) route)

      :json
      (if (and (nil? req) (= false (get op "body_required")))
        nil
        (do (expect (contains? req "json") route)
            (when request-schema (assert-schema! request-schema (get req "json") route))))

      :binary
      (expect (contains? req "base64") route)

      (expect false route))
    (cond (contains? res "json") (assert-schema! (response-ref op status) (get res "json") route)
          (contains? res "events") (doseq [event (get res "events")]
                                     (assert-event! event route))
          (= 101 status) (do (expect (= :websocket (:response op)) route) (expect (nil? res) route))
          (#{204 304} status) (do (expect (nil? res) route)
                                  (when-let [ref (get-in op ["statuses" (str status) "schema"])]
                                    (assert-schema! ref nil route)))
          (= :json (:response op)) (expect (seq (get-in op ["statuses" (str status) "media"]))
                                           route)
          :else (expect (some? res) route))))

(defn- sdk-routes
  []
  (let [{:strs [operations low_level_routes]} (get (document/schema-document "sdk") "x-vis-sdk")]
    (into (set low_level_routes)
          (comp (mapcat (fn [{:strs [route script_session_route related_routes]}]
                          (concat [route script_session_route] related_routes)))
                (remove nil?))
          operations)))

(defn- response-types
  []
  (let [typed (fn [[_ {:keys [response-schema] :strs [statuses]}]]
                (keep schema-address
                      (cons response-schema (keep #(get % "schema") (vals statuses)))))]
    (into #{} (mapcat typed) gateway/route-operations)))

(defn- recorded-types
  [exchanges]
  (into (into #{}
              (keep (fn [route]
                      (some-> (:response-schema (operation route))
                              schema-address)))
              (keys @gateway-answers))
        (keep (fn [[route {:strs [response]}]]
                (let [{:strs [status body]}
                      response

                      op
                      (operation route)]

                  (cond (contains? body "json") (schema-address (response-ref op status))
                        (contains? body "events") (schema-address (:response-schema op))
                        (nil? body) (schema-address (get-in op
                                                            ["statuses" (str status) "schema"]))))))
        (for [[route rows]
              exchanges

              row
              rows]

          [route row])))

(defn gaps
  "Report SDK routes without an exchange and gateway answer types without a fixture."
  [exchanges]
  (let [successes (into #{}
                        (keep (fn [[route rows]]
                                (when (some #(let [status (get-in % ["response" "status"])]
                                               (or (= 101 status) (<= 200 status 299)))
                                            rows)
                                  route)))
                        exchanges)]
    {:routes (set/difference (sdk-routes) successes)
     :types (set/difference (response-types) (recorded-types exchanges))}))

(defdescribe sdk-conformance
             (it "validates each recorded request, response, and event"
                 (let [{:strs [version exchanges]} @suite]
                   (expect (= 1 version))
                   (expect (map? exchanges))
                   (doseq [[route cases] exchanges]
                     (expect (operation route) route)
                     (expect (and (vector? cases) (seq cases)) route)
                     (doseq [exchange cases]
                       (assert-exchange! route exchange)))))
             (it "records the session create schemas that SDK clients see"
                 (let [recorded (get-in @suite ["exchanges" "GET /openapi.json" 0 "response" "body" "json"])
                       current (wire/parse-json (wire/json-str (openapi/document)))]
                   (doseq [definition ["session_create_request" "session_launch_selection"]
                           :let [path ["components" "schemas" definition]]]
                     (expect (= (get-in current path) (get-in recorded path))))))
             (it "checks that no SDK route or gateway answer type loses its fixture"
                 (let [missing (gaps (get @suite "exchanges"))]
                   (expect (= {:routes #{} :types #{}} missing) (pr-str missing)))))
