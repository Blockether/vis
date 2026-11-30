(ns com.blockether.vis.internal.commandline-test
  (:require [clojure.string :as str]
            [com.blockether.vis.internal.commandline :as commandline]
            [lazytest.core :refer [defdescribe expect it]]))

(defn- sample-root
  []
  {:cmd/name "vis-agent"
   :cmd/doc "root"
   :cmd/subcommands [{:cmd/name "providers"
                      :cmd/doc "providers"
                      :cmd/subcommands [{:cmd/name "list"
                                         :cmd/doc "list providers"
                                         :cmd/run-fn (fn [_ _]
                                                       :listed)}]}]})

(defdescribe dispatch-help-test
             (it "reports unknown nested subcommands before rendering parent help"
                 (let [printed
                       (atom nil)

                       result
                       (commandline/dispatch! (sample-root)
                                              ["vis-agent" "providers" "missing" "--help"]
                                              {:print-fn #(reset! printed %)})]

                   (expect (= :error (:status result)))
                   (expect (str/includes? @printed "USAGE"))))
             (it "keeps known leaf help working"
                 (let [printed
                       (atom nil)

                       result
                       (commandline/dispatch! (sample-root)
                                              ["vis-agent" "providers" "list" "--help"]
                                              {:print-fn #(reset! printed %)})]

                   (expect (= :help (:status result)))
                   (expect (str/includes? @printed "vis-agent providers list")))))

(defdescribe
  dispatch-refusal-test
  (it "refuses a word under a parent that has no run-fn"
      (doseq [args [["vis-agent" "providers" "missing"] ["vis-agent" "channels" "nope"]]]
        (let [root (update (sample-root)
                           :cmd/subcommands
                           conj
                           {:cmd/name "channels" :cmd/doc "channels" :cmd/subcommands []})
              result (commandline/dispatch! root args {:print-fn nil})]

          (expect (= :error (:status result)) (pr-str args))
          (expect (str/starts-with? (:error result) "Unknown command:")))))
  (it "refuses a flag that a command without flags does not declare"
      (let [result (commandline/dispatch! (sample-root)
                                          ["vis-agent" "providers" "list" "--json"]
                                          {:print-fn nil})]
        (expect (= :error (:status result)))
        (expect (str/starts-with? (:error result) "Unknown flag: --json"))))
  (it "passes every token to a raw-args command"
      (let [root
            {:cmd/name "vis-agent"
             :cmd/doc "root"
             :cmd/subcommands [{:cmd/name "python"
                                :cmd/doc "python"
                                :cmd/raw-args? true
                                :cmd/run-fn (fn [_ residual]
                                              residual)}]}

            result
            (commandline/dispatch! root ["vis-agent" "python" "-c" "x" "--any"] {:print-fn nil})]

        (expect (= :ok (:status result)))
        (expect (= ["-c" "x" "--any"] (vec (:result result))))))
  (it "refuses a word after the declared positionals"
      (let [root
            {:cmd/name "vis-agent"
             :cmd/doc "root"
             :cmd/subcommands [{:cmd/name "show"
                                :cmd/doc "show"
                                :cmd/args [{:name "id" :kind :positional :type :string}
                                           {:name "out" :kind :flag :type :string}]
                                :cmd/run-fn (fn [parsed _]
                                              parsed)}]}

            result
            (commandline/dispatch! root ["vis-agent" "show" "a" "--out" "f" "b"] {:print-fn nil})]

        (expect (= :error (:status result)))
        (expect (= "Unexpected argument: b" (:error result)))))
  (it "gives every word to a variadic positional"
      (let [root
            {:cmd/name "vis-agent"
             :cmd/doc "root"
             :cmd/subcommands [{:cmd/name "say"
                                :cmd/doc "say"
                                :cmd/args [{:name "text" :kind :positional :variadic true}
                                           {:name "voice" :kind :flag :type :string}]
                                :cmd/run-fn (fn [parsed _]
                                              parsed)}]}

            result
            (commandline/dispatch! root
                                   ["vis-agent" "say" "hello" "--voice" "v" "big" "world"]
                                   {:print-fn nil})]

        (expect (= :ok (:status result)))
        (expect (= {"text" "hello big world" "voice" "v"} (:result result))))))

(defdescribe
  render-command-grouping-test
  (it "supports :cmd/extra-sections as a 0-arg fn (deferred discovery)"
      (binding [commandline/*color-enabled?* false]
        (let [calls (atom 0)
              cmd {:cmd/name "x"
                   :cmd/doc "x"
                   :cmd/extra-sections (fn []
                                         (swap! calls inc)
                                         [{:title "DYNAMIC" :body "  body line"}])}
              out (commandline/render-command cmd ["vis" "x"])]

          (expect (= 1 @calls))
          (expect (str/includes? out "DYNAMIC"))
          (expect (str/includes? out "body line"))))))

;; render-tree -- the root doc owns its own layout.
