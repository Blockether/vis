(require '[clojure.java.shell :as sh]
         '[clojure.string :as str]
         '[com.blockether.vis.contract.wire :as wire]
         '[com.blockether.vis.internal.gateway.client :as gateway])

(import '[java.net InetAddress ServerSocket])

(let [budget (parse-long (first *command-line-args*))
      port (with-open [socket (ServerSocket. 0 1 (InetAddress/getByName "127.0.0.1"))]
             (.getLocalPort socket))]
  (try
    (let [{:keys [pid]} (gateway/ensure-gateway! {:host "127.0.0.1" :port port})]
      (Thread/sleep 3000)
      (let [{:keys [exit out err]} (sh/sh "jcmd" (str pid) "Thread.print")
            threads (count (re-seq #"(?m)^\"" out))]
        (when (or (not (zero? exit)) (zero? threads))
          (throw (ex-info "Cannot count gateway threads" {:exit exit :err err :out out})))
        (println "Idle gateway threads:" threads "(budget:" (str budget ")"))
        (when (> threads budget)
          (let [names (frequencies (map #(str/replace (second %) #"\d+" "N")
                                        (re-seq #"(?m)^\"([^\"]*)\"" out)))]
            (throw (ex-info (str "Gateway exceeds the idle thread budget. Threads: " (wire/json-str names))
                            {:threads threads :budget budget}))))))
    (finally
      (try (gateway/stop-daemon!) (finally (shutdown-agents))))))
