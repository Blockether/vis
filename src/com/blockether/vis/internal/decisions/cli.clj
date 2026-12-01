(ns com.blockether.vis.internal.decisions.cli
  "Install pinned decision models into the gateway's persistent model store."
  (:require [com.blockether.vis.internal.config.core :as config]
            [com.blockether.vis.internal.decisions.assets :as assets]))

(defn- cli-out! [s] (.println ^java.io.PrintStream config/original-stdout (str s)))

(defn- download-command
  [parsed _residual]
  (config/init-cli!)
  (let [id
        (get parsed "model")

        training?
        (boolean (get parsed "training"))

        installed
        (assets/download-model! id training? (get parsed "precision"))]

    (doseq [[kind dir] installed]
      (cli-out! (str (name kind) ": " dir)))
    (when training? (cli-out! "Training runtime: https://github.com/Blockether/vis-decisions"))))

(defn- status-command
  [_parsed _residual]
  (config/init-cli!)
  (doseq [model (assets/manifest)
          kind [:inference :inference-int8]
          :let [inference (get-in model [:artifacts kind])]
          :when inference]
    (cli-out! (str (:id model)
                   "@" (:revision model)
                   (when (= kind :inference-int8) " (int8)")
                   ": " (if (assets/installed? inference (assets/install-dir model kind))
                          "installed" "not installed")))))

(def command
  {:cmd/name "decisions"
   :cmd/doc "Install and inspect pinned decision models."
   :cmd/usage "vis-agent decisions models <download|status>"
   :cmd/subcommands
   [{:cmd/name "models"
     :cmd/doc "Manage local decision model assets."
     :cmd/usage "vis-agent decisions models <download|status>"
     :cmd/subcommands
     [{:cmd/name "download"
       :cmd/doc "Download an inference bundle and optionally its complete training checkpoint."
       :cmd/usage "vis-agent decisions models download --model NAME [--precision PRECISION] [--training]"
       :cmd/args [{:name "model"
                   :kind :flag
                   :type :string
                   :required true
                   :doc "Exact model name from the pinned catalog."}
                  {:name "precision"
                   :kind :flag
                   :type :string
                   :doc "Inference precision. The default is FP32 unless configured otherwise."}
                  {:name "training"
                   :kind :flag
                   :type :boolean
                   :doc "Also download the complete training checkpoint, not Python dependencies."}]
       :cmd/run-fn #'download-command}
      {:cmd/name "status"
       :cmd/doc "List pinned models and their installed inference bundles."
       :cmd/usage "vis-agent decisions models status"
       :cmd/run-fn #'status-command}]}]})
