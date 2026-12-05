(ns com.blockether.vis.internal.runtime.cli
  "Command-line access to verified runtime packages."
  (:refer-clojure :exclude [alias run!])
  (:require [charred.api :as json]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [com.blockether.vis.contract.wire :as wire]
            [com.blockether.vis.compat.standalone-cli :as compat]
            [com.blockether.vis.internal.commandline :as commandline]
            [com.blockether.vis.internal.config.core :as config]
            [com.blockether.vis.internal.paths :as paths]
            [com.blockether.vis.internal.runtime.packages :as packages])
  (:import (java.lang ProcessBuilder$Redirect)))

(set! *warn-on-reflection* true)

(def ^:private distribution
  (delay (some-> (io/resource "META-INF/vis/distribution.json")
                 slurp
                 json/read-json)))

(defn alias
  "Return the distribution alias for a command name."
  [command]
  (get-in @distribution ["runtime_cli_aliases" command]))

(defn- discover!
  []
  (let [root (io/file (paths/vis-home) "runtimes")]
    (when (.isDirectory root) (packages/discover! root))))

(defn help-rows
  "Return a command and help text for each installed runtime CLI."
  []
  (discover!)
  (into []
        (keep (fn [{:strs [id cli]}]
                (when cli [(str "vis-agent runtime " id) (get cli "help")])))
        (packages/descriptors)))

(defn- installed!
  [id]
  (discover!)
  (or (packages/descriptor id)
      (throw (ex-info (str "Install runtime " id " first.") {:vis/user-error true}))))

(defn- stty
  [& args]
  (let [builder
        (doto (ProcessBuilder. ^java.util.List (into ["/bin/stty"] args))
          (.redirectInput ProcessBuilder$Redirect/INHERIT)
          (.redirectError ProcessBuilder$Redirect/DISCARD))

        _
        (.clear (.environment builder))

        process
        (.start builder)

        output
        (str/trim (slurp (.getInputStream process)))]

    (when (zero? (.waitFor process)) output)))

(defn- with-terminal
  [descriptor run]
  (let [size
        (when (and (System/console)
                   (.canExecute (io/file "/bin/stty"))
                   (true? (get-in descriptor ["cli" "grants" "stdin"]))
                   (packages/cli-grants-approved? (packages/verify! descriptor)))
          (some->> (stty "size")
                   (re-matches #"([1-9][0-9]{0,3}) ([1-9][0-9]{0,3})")))

        saved
        (when size (stty "-g"))]

    (if saved
      (try (let [[_ rows columns] size]
             (run (when (some? (stty "raw" "-echo"))
                    {:rows (parse-long rows) :columns (parse-long columns)})))
           (finally (stty saved)))
      (run nil))))

(defn- invoke!
  [descriptor args]
  (with-terminal descriptor
                 (fn [terminal]
                   (packages/cli!
                     descriptor
                     args
                     config/original-stdout
                     config/original-stderr
                     {:cwd (System/getProperty "user.dir") :stdin System/in :terminal terminal}))))

(defn- run-package! [id args] (invoke! (installed! id) args))

(defn- review!
  [id digest approved?]
  (let [descriptor (packages/verify! (installed! id))]
    (if approved?
      (do (packages/approve-cli-grants! descriptor digest)
          (commandline/stdout! "The CLI grants are approved for this package."))
      (commandline/stdout! (wire/json-str {"id" id
                                           "version" (get descriptor "version")
                                           "digest" (:digest descriptor)
                                           "grants" (get-in descriptor ["cli" "grants"] {})
                                           "approved" (packages/cli-grants-approved? descriptor)})))
    0))

(defn- package-selector?
  [{:strs [switches value_options package_selectors]} args]
  (when (seq package_selectors)
    (loop [[arg & more] args]
      (when arg
        (let [[flag inline] (str/split arg #"=" 2)]
          (cond (some #{arg} switches) (recur more)
                (some #{flag} value_options) (recur (if inline more (next more)))
                :else (some #{arg} package_selectors)))))))

(defn- installed-cli
  [id]
  (discover!)
  (let [descriptor (packages/descriptor id)]
    (when (get descriptor "cli") descriptor)))

(defn- run-runtime!
  [[id & args]]
  (cond (nil? id)
        (do (commandline/stderr!
              "Use vis-agent runtime <list | --review ID | --approve ID DIGEST | ID [ARGS...]>.")
            2)
        (and (= "list" id) (empty? args))
        (do (discover!)
            (doseq [{:strs [id version display_name]} (packages/descriptors)]
              (commandline/stdout! (str/join "\t" [id version display_name])))
            0)
        (= "--review" id) (if (= 1 (count args))
                            (review! (first args) nil false)
                            (do (commandline/stderr! "Use vis-agent runtime --review ID.") 2))
        (= "--approve" id) (if (= 2 (count args))
                             (review! (first args) (second args) true)
                             (do (commandline/stderr! "Use vis-agent runtime --approve ID DIGEST.")
                                 2))
        :else (run-package! id args)))

(defn- legacy-entry!
  [entry]
  (or (get compat/entries entry)
      (throw (ex-info "The distribution runtime alias has no compatibility entry."
                      {:entry entry :vis/user-error true}))))

(defn early-alias-exit
  "Run a compatibility command that needs no interpreter startup."
  [[command & args]]
  (let [{:strs [prefix legacy]} (alias command)]
    (when-let [entry (get legacy "early_exit")]
      ((legacy-entry! entry) (into (vec prefix) args)))))

(defn command?
  "True when the command owns the arguments that follow it."
  [name]
  (or (= "runtime" name) (some? (alias name))))

(defn run!
  "Dispatch a runtime command. Return its exit code."
  [[command & args]]
  (if (= "runtime" command)
    (run-runtime! args)
    (let [{:strs [id prefix legacy]}
          (alias command)

          args
          (into (vec prefix) args)]

      (if-let [entry (get legacy "dispatch")]
        (if-let [descriptor (when (package-selector? legacy args) (installed-cli id))]
          (packages/cli! descriptor args config/original-stdout config/original-stderr)
          ((legacy-entry! entry) args))
        (run-package! id args)))))

(defn command-specs
  "Build help and dispatch specs for the group and its distribution aliases."
  [exit!]
  (let [spec (fn [name {:strs [help usage legacy examples]}]
               {:cmd/name name
                :cmd/doc help
                :cmd/usage (or usage (str "vis-agent " name " [ARGS...]"))
                :cmd/examples (or examples [])
                :cmd/raw-args? true
                :cmd/owns-tty? (boolean legacy)
                :cmd/run-fn (fn [_ args]
                              (exit! (run! (cons name args))))})]
    (into [(spec "runtime"
                 {"help" "List runtimes or run a command from a runtime package."
                  "usage"
                  "vis-agent runtime <list | --review ID | --approve ID DIGEST | ID [ARGS...]>"})]
          (map (fn [[name data]]
                 (spec name data)))
          (get @distribution "runtime_cli_aliases"))))
