(ns vis.session
  "Bind an explicit gateway client to the existing SDK tool namespace."
  (:require [vis :as vis]
            [vis.internal.context :as context]))

(defn with-tools
  "Run f with vis/call-tool! bound to this session. Keep extension grants separate."
  [client sid f]
  (when (or (not (string? sid)) (not (re-matches #"[A-Za-z0-9_-]+" sid))
            (::context/invoke context/*context*))
    (throw (ex-info "Expected an unbound client and a session id" {})))
  (let [path (str "/v1/sessions/" sid "/tools")
        invoke (fn [service [tool args kwargs]]
                 (when-not (= :tool-call service)
                   (throw (ex-info "Only session tools are bound" {:service service})))
                 (let [reply (vis/gateway-request! client :post path
                                                   {:body {:name tool :args args :kwargs kwargs}})
                       data (vis/response-data reply)]
                   (if (and (= 200 (:status reply)) (= "success" (get data "status")))
                     (get data "result")
                     (throw (ex-info (or (get-in data ["error" "message"]) "Tool call failed")
                                     {:status (:status reply) :tool tool})))))]
    (binding [context/*context* {::context/session-id sid ::context/invoke invoke}]
      (f))))
