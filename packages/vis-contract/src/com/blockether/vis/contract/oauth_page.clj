(ns com.blockether.vis.contract.oauth-page
  "The page that a Vis OAuth loopback receiver shows in the browser. The engine and
   TUI receivers both write it, so the browser sees one design. The page shows no
   request values. `label` and `message` come from Vis and are escaped."
  (:require [clojure.java.io :as io]
            [clojure.string :as str])
  (:import [com.sun.net.httpserver HttpExchange]
           [java.io InputStream]
           [java.nio.charset StandardCharsets]
           [java.security MessageDigest]
           [java.util Base64]))

(set! *unchecked-math* :warn-on-boxed)

(def outcome-wait-ms
  "How long a receiver holds the browser response for the sign-in verdict."
  15000)

(def ^:private ^String style
  (str
    ":root{color-scheme:dark;--bg:#07090f;--fg:#f4f6fb;--dim:#9aa3b5;--ok:#2fd4a3;--bad:#ff6b6b}"
    "*{box-sizing:border-box}"
    "body{margin:0;min-height:100vh;display:grid;place-items:center;padding:24px;"
    "background:radial-gradient(600px 380px at 50% 38%,rgba(25,179,166,.16),transparent 70%),var(--bg);"
    "color:var(--fg);font-family:ui-sans-serif,system-ui,-apple-system,BlinkMacSystemFont,\"Segoe UI\",sans-serif;"
    "text-align:center;-webkit-font-smoothing:antialiased}"
    "main{max-width:520px;display:flex;flex-direction:column;align-items:center}"
    ".mark{position:relative;width:112px;margin-bottom:28px}"
    ".mark img{width:112px;display:block;filter:drop-shadow(0 10px 30px rgba(25,179,166,.35))}"
    ".badge{position:absolute;right:-4px;bottom:2px;width:32px;height:32px;border-radius:50%;display:grid;"
    "place-items:center;color:#07090f;box-shadow:0 0 0 4px var(--bg)}"
    ".ok{background:var(--ok)}.error{background:var(--bad)}"
    "h1{margin:0 0 10px;font-size:30px;font-weight:650;letter-spacing:-.02em}"
    "p{margin:0;color:var(--dim);font-size:15.5px;line-height:1.65}"))

(def ^:private csp
  (delay (str "default-src 'none'; img-src data:; style-src 'sha256-"
              (.encodeToString (Base64/getEncoder)
                               (.digest (MessageDigest/getInstance "SHA-256")
                                        (.getBytes style StandardCharsets/UTF_8)))
              "'; frame-ancestors 'none'")))

(def ^:private logo
  (delay (with-open [in ^InputStream (io/input-stream (io/resource "vis-contract/oauth/vis-logo.png"))]
           (str "data:image/png;base64," (.encodeToString (Base64/getEncoder) (.readAllBytes in))))))

(def ^:private badges
  {:ok "<path d=\"m6 12.5 4 4 8-9\"/>" :error "<path d=\"m7 7 10 10M17 7 7 17\"/>"})

(defn- escape
  [s]
  (str/escape (str s) {\& "&amp;" \< "&lt;" \> "&gt;" \" "&quot;" \' "&#39;"}))

(defn- page
  [badge title text]
  (str "<!doctype html><html lang=en><meta charset=utf-8>"
       "<meta name=viewport content=\"width=device-width,initial-scale=1\">"
       "<title>" (escape title) " · Vis</title><style>" style "</style>"
       "<main><div class=mark><img src=\"" @logo "\" alt=\"Vis\">"
       (when badge
         (str "<span class=\"badge " (name badge) "\"><svg viewBox=\"0 0 24 24\" width=16 height=16"
              " fill=none stroke=currentColor stroke-width=2.6 stroke-linecap=round"
              " stroke-linejoin=round>" (badges badge) "</svg></span>"))
       "</div><h1>" (escape title) "</h1><p>" (escape text) "</p></main></html>"))

(defn- response
  "Status and HTML for a receiver state: `:rejected`, `:duplicate`, a verdict
   `{:ok? true :label}` or `{:ok? false :message}`, or nil when no verdict came."
  [state]
  (cond (= :rejected state)
        [400 (page :error "This link does not match" "It does not belong to a pending Vis sign-in. Start sign-in again in Vis.")]
        (= :duplicate state)
        [409 (page nil "Already received" "Vis already has this callback. Go back to Vis.")]
        (and (map? state) (:ok? state))
        [200 (page :ok
                   (if (str/blank? (:label state)) "Signed in" (str "Connected to " (:label state)))
                   "Vis is signed in. You can close this tab and go back to Vis.")]
        (and (map? state) (not (str/blank? (:message state))))
        [200 (page :error "Sign-in failed" (:message state))]
        :else
        [200 (page nil "Finishing sign-in" "Vis received the callback. Go back to Vis to see the result.")]))

(defn write!
  "Send the page for `state` (see `response`) on `exchange`."
  [^HttpExchange exchange state]
  (let [[status ^String html]
        (response state)

        body
        (.getBytes html StandardCharsets/UTF_8)

        headers
        (.getResponseHeaders exchange)]

    (doseq [[k v] {"Content-Type" "text/html; charset=utf-8"
                   "Cache-Control" "no-store"
                   "Referrer-Policy" "no-referrer"
                   "Content-Security-Policy" @csp
                   "X-Content-Type-Options" "nosniff"}]
      (.set headers k v))
    (.sendResponseHeaders exchange (int status) (long (alength body)))
    (with-open [out (.getResponseBody exchange)]
      (.write out body))))
