;; Copy through the production helper and TTY fallback, not an encoder stub.
(require '[com.blockether.vis.tui.input :as input])

(let [text (first *command-line-args*)]
  (dotimes [_ 2]
    (assert (input/clipboard-copy! text))))

(shutdown-agents)
