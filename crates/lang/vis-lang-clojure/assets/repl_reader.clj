(do
  (require '[clojure.string :as str]
           '[com.blockether.parinferish :as parinfer]
           '[com.blockether.parinferish.balance :as balance]
           '[com.blockether.vis.lang.clojure.cli :as cli])
  (def vis-reader-resolver
    (reify
      clojure.lang.LispReader$Resolver
        (currentNS [_] 'user)
        (resolveClass [_ _] nil)
        (resolveAlias [_ alias] alias)
        (resolveVar [_ _] nil)))
  (defn vis-read-problem
    [source]
    (let [reader
          (clojure.lang.LineNumberingPushbackReader. (java.io.StringReader. source))

          eof
          (Object.)]

      (binding [*read-eval*
                false

                *reader-resolver*
                vis-reader-resolver

                *data-readers*
                {}

                *default-data-reader-fn*
                tagged-literal]

        (try (loop []

               (when-not (identical? eof
                                     (read {:eof eof :read-cond :allow :features #{:clj}} reader))
                 (recur)))
             (catch StackOverflowError _ nil)
             (catch clojure.lang.LispReader$ReaderException e
               (let [line
                     (.getLineNumber reader)

                     column
                     (.getColumnNumber reader)

                     lines
                     (str/split source #"\r?\n")

                     end
                     (count lines)]

                 (if (and (pos? end) (> line end))
                   {:line end :column (inc (count (peek lines))) :message (ex-message (ex-cause e))}
                   {:line line :column column :message (ex-message (ex-cause e))})))))))
  (defn vis-check-source
    [source]
    (let [{:keys [message] :as problem} (vis-read-problem source)]
      (if (or (str/starts-with? (str message) "EOF while reading")
              (str/starts-with? (str message) "Unmatched delimiter"))
        (let [repair (balance/rebalance {:source source
                                         :spans [[1 (inc (count (filter #{\newline} source)))]]
                                         :parses-clean? (comp nil? vis-read-problem)
                                         :balancer #(parinfer/repair % {:mode :indent})
                                         :subject "in this code"})]
          (if (:ok? repair)
            {:code (:content repair) :repairs (:notes repair)}
            {:code source
             :problem (assoc problem :why (or (:why repair) "no delimiter repair was found"))}))
        {:code source})))
  ;; Reuse the released JSON-lines protocol and its REPL lifecycle. This
  ;; private reading verb neither formats code nor executes any of its forms.
  (let [handle cli/handle]
    (with-redefs [cli/handle (fn [request]
                               (if (= "repl-check" (get request "verb"))
                                 (try {"id" (get request "id")
                                       "ok" true
                                       "result" (vis-check-source (get-in request ["arg" "code"]))}
                                      (catch Exception e
                                        {"id" (get request "id")
                                         "ok" false
                                         "error" {"message" (ex-message e)}}))
                                 (handle request)))]
      (cli/-main))))
