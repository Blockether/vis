(ns com.blockether.vis.tui.oauth
  "Browser sign-in for the thin TUI. A remote gateway cannot receive this
   machine's localhost redirect, so receive it here and forward only the matched
   callback over the already-paired gateway client. PKCE and tokens stay there.
   Providers and MCP use the same waiting/cancellation interaction."
  (:require [clojure.string :as str]
            [com.blockether.vis.contract.oauth-page :as oauth-page]
            [com.blockether.vis.tui.external-opener :as opener])
  (:import [com.sun.net.httpserver HttpHandler HttpServer]
           [java.net BindException InetSocketAddress URI URLDecoder]
           [java.nio.charset StandardCharsets]))

(set! *unchecked-math* :warn-on-boxed)

(defn- query
  [raw]
  (when (and (string? raw) (<= (count raw) 8192))
    (try (reduce (fn [m part]
                   (let [[k v]
                         (str/split part #"=" 2)

                         k
                         (URLDecoder/decode ^String k StandardCharsets/UTF_8)

                         v
                         (URLDecoder/decode (str (or v "")) StandardCharsets/UTF_8)]

                     (if (contains? m k) (reduced nil) (assoc m k v))))
                 {}
                 (str/split raw #"&"))
         (catch IllegalArgumentException _ nil))))

(defn- destination
  [flow]
  (try (let [q
             (query (.getRawQuery (URI. ^String (get flow "url"))))

             redirect
             (or (get flow "redirect_uri") (get q "redirect_uri"))

             uri
             (URI. ^String redirect)]

         (when (and (= "http" (.getScheme uri))
                    (contains? #{"localhost" "127.0.0.1"} (.getHost uri))
                    (<= 1 (.getPort uri) 65535)
                    (nil? (.getRawUserInfo uri))
                    (nil? (.getRawQuery uri))
                    (nil? (.getRawFragment uri))
                    (not (str/blank? (.getRawPath uri)))
                    (not (str/blank? (get q "state"))))
           {:uri uri :redirect redirect :state (get q "state")}))
       (catch Exception _ nil)))

(defn- listen!
  [{:keys [^URI uri redirect state]}]
  (try
    (let [server
          (HttpServer/create (InetSocketAddress. "127.0.0.1" (.getPort uri)) 0)

          result
          (promise)

          outcome
          (promise)

          stopped?
          (atom false)

          path
          (.getRawPath uri)]

      (try (.createContext
             server
             path
             (reify
               HttpHandler
                 (handle [_ exchange]
                   (try (let [request-uri
                              (.getRequestURI exchange)

                              q
                              (query (.getRawQuery request-uri))

                              valid?
                              (and (= "GET" (.getRequestMethod exchange))
                                   (= (.getRawAuthority uri)
                                      (.getFirst (.getRequestHeaders exchange) "Host"))
                                   (= path (.getRawPath request-uri))
                                   (= state (get q "state"))
                                   (not= (str/blank? (get q "code")) (str/blank? (get q "error"))))

                              claimed?
                              (and valid?
                                   (not (realized? result))
                                   (deliver result (str redirect "?" (.getRawQuery request-uri))))]

                          (oauth-page/write! exchange
                                             (cond (not valid?) :rejected
                                                   (not claimed?) :duplicate
                                                   :else (deref outcome
                                                                oauth-page/outcome-wait-ms
                                                                nil))))
                        (catch Exception _ nil)
                        (finally (.close exchange))))))
           (.setExecutor server nil)
           (.start server)
           ;; `(stop! verdict)` lets a waiting browser response show the verdict first.
           {:result result
            :stop! (fn [verdict]
                     (deliver outcome verdict)
                     (when (compare-and-set! stopped? false true) (.stop server 1)))}
           (catch Throwable t (.stop server 0) (throw t))))
    ;; On the gateway's own machine its receiver already owns the port; poll it.
    (catch BindException _ nil)))

(defn login!
  "Open a browser and hold `q`'s band until completion or Escape. `complete!`
   takes the matched URL; `poll!` and `cancel!` take no arguments. Each closure
   pins the original gateway and flow. Returns the wire verdict or nil on cancel.
   Browser flows without a loopback destination retain explicit manual input.
   A device flow without a URL is a provider's own sign-in on the gateway: the
   band shows the `instructions` lines that its polls return."
  [q label flow complete! poll! cancel!]
  (let [target
        (destination flow)

        receiver
        (try (when target (listen! target)) (catch Throwable t (cancel!) (throw t)))

        ttl
        (min 900000
             (max 1
                  (- (long (or (get flow "expires_at")
                               (get flow "expires_at_ms")
                               (+ (System/currentTimeMillis) 900000)))
                     (System/currentTimeMillis))))

        deadline
        (+ (System/currentTimeMillis) ttl)

        worker
        (atom nil)

        completed?
        (atom false)

        url
        (or (get flow "url") (get flow "verification_uri"))

        ;; A flow with no URL is a provider's own sign-in on the gateway. The lines
        ;; it prints, such as a fallback sign-in URL, come back with each poll.
        printed
        (atom [])]

    (try
      (when url (opener/open! url))
      (let [verdict
            (if (or target (= "device" (get flow "kind")))
              (let [result
                    (future (loop []

                              (if (>= (System/currentTimeMillis) deadline)
                                {"status" "error" "message" "Authorization timed out. Start again."}
                                (if-let [input (some-> (:result receiver)
                                                       (deref 0 nil))]
                                  (let [v (complete! input)]
                                    ((:stop! receiver)
                                     (case (get v "status")
                                       "ok" {:ok? true :label label}
                                       "error" {:ok? false :message (get v "message")}
                                       nil))
                                    v)
                                  (let [v (poll!)]
                                    (when-let [lines (and (nil? url) (seq (get v "instructions")))]
                                      (reset! printed (vec lines)))
                                    (if (= "pending" (get v "status"))
                                      (do (Thread/sleep
                                            (max 500 (long (or (get flow "interval_ms") 500))))
                                          (recur))
                                      v))))))]
                (reset! worker result)
                (when ((:wait! q)
                        (str label " — waiting for authorization")
                        (fn []
                          (cond (get flow "user_code") (str "Enter "
                                                            (get flow "user_code")
                                                            " at "
                                                            url
                                                            " · Waiting for approval. Esc cancels.")
                                (seq @printed) (conj @printed "Waiting for sign-in. Esc cancels.")
                                :else
                                "Finish sign-in in the browser. Vis will finish automatically."))
                        #(realized? result))
                  @result))
              (when-let [input ((:read! q)
                                 (str label " — paste the final browser URL:")
                                 {:placeholder (get flow "url")})]
                (when-not (str/blank? input) (complete! (str/trim input)))))]
        (reset! completed? (= "ok" (get verdict "status")))
        verdict)
      (finally (when-let [f @worker]
                 (future-cancel f))
               (when-let [stop! (:stop! receiver)]
                 (stop! nil))
               (when-not @completed? (cancel!))))))
