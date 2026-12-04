(ns vis-greeter.callbacks)

(def ^:private last-event (atom nil))

(defn- active [env] (= "tui" (get env "channel")))
(defn- prompt-text [env] (str "Use this workspace: " (get env "workspace_root")))
(defn- context-data [env] {:sdk-context {:seen-session (get env "session_id")}})
(defn- greet-command [event]
  (let [[person] (get event "args")]
    (case person
      "fail" (throw (ex-info "Command failed." {}))
      "slow" (Thread/sleep 60000)
      {:title (str "Hello, " person "!") :data (select-keys event ["raw" "channel"])})))
(defn- syntax-guard [{[code] "args"}]
  (case code
    "error" (throw (ex-info "Guard failed." {}))
    "block" {:marker :block :reason "Invalid syntax."}
    {:marker :env :env {"VIS_SYNTAX_CHECKED" "yes"}}))
(defn- bb-guard [{[{code "code"}] "args"}]
  (when (= "(println :blocked)" code)
    {:marker :block :reason "The Babashka guard refused this block."}))
(defn- fs-gate [{path "path"}]
  (case path
    "/blocked" {:marker :block :reason "Path is blocked."}
    "/broken" (throw (ex-info "Gate failed." {}))
    nil))
(defn- after-block [event] (reset! last-event event))
(defn- read-last-run [] @last-event)
(defn- check-answer
  "Check the final answer."
  [event]
  (when (= "missing" (get-in event ["answer" "answer"]))
    {:reject true :message "Add the requested result."}))
(defn- kickoff [{provider "provider"}]
  {:llm-headers {"X-Vis-Test" (get provider "id")}})

{:vis/extension
 {:name "vis-greeter"
  :version "2.0.0"
  :description "Test extension callbacks."
  :category :tools
  :activation {:fn #'active}
  :prompt {:fn #'prompt-text :audience :leader}
  :context {:fn #'context-data}
  :slash-commands [{:name :bbsdk-greet :fn #'greet-command :saveable true :usage "NAME"}]
  :keybindings [{:key "g" :label "Say hello" :command "/bbsdk-greet Ada"}]
  :hooks [{:id :syntax :phase :before :ops [:py3] :fn #'syntax-guard}
          {:id :bb-syntax :phase :before :ops [:bb] :fn #'bb-guard}
          {:id :fs :phase :before :ops [:fs/access] :fn #'fs-gate}
          {:id :remember :phase :after :ops [:py3] :async? true :fn #'after-block}
          {:id :answer :phase :turn.answer/validate :fn #'check-answer}
          {:id :kickoff :phase :session_provider_kickoff :fn #'kickoff :doc "Add a header."}]
  :tools [{:id :last-run :fn #'read-last-run :doc "Read the last operation." :parameters [] :result {}}]}}
