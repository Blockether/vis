(ns vis-greeter.callbacks)

(def ^:private last-event (atom nil))

(defn- activation [env] (= "tui" (get env "channel")))
(defn- prompt [env] (str "Use this workspace: " (get env "workspace_root")))
(defn- context [env] {:sdk-context {:seen-session (get env "session_id")}})
(defn- slash-commands--bbsdk-greet [event]
  (let [[person] (get event "args")]
    (case person
      "fail" (throw (ex-info "Command failed." {}))
      "slow" (Thread/sleep 60000)
      {:title (str "Hello, " person "!") :data (select-keys event ["raw" "channel"])})))
(defn- hooks--syntax [{[code] "args"}]
  (case code
    "error" (throw (ex-info "Guard failed." {}))
    "block" {:marker :block :reason "Invalid syntax."}
    {:marker :env :env {"VIS_SYNTAX_CHECKED" "yes"}}))
(defn- hooks--bb-syntax [{[{code "code"}] "args"}]
  (when (= "(println :blocked)" code)
    {:marker :block :reason "The Babashka guard refused this block."}))
(defn- hooks--fs [{path "path"}]
  (case path
    "/blocked" {:marker :block :reason "Path is blocked."}
    "/broken" (throw (ex-info "Gate failed." {}))
    nil))
(defn- hooks--remember [event] (reset! last-event event))
(defn- last-run [] @last-event)
(defn- hooks--answer
  "Check the final answer."
  [event]
  (when (= "missing" (get-in event ["answer" "answer"]))
    {:reject true :message "Add the requested result."}))
(defn- hooks--kickoff [{provider "provider"}]
  {:llm-headers {"X-Vis-Test" (get provider "id")}})
