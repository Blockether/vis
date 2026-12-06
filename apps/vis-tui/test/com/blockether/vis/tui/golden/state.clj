(ns com.blockether.vis.tui.golden.state
  "Export the reference state values that do not depend on a terminal."
  (:require [charred.api :as json]
            [clojure.java.io :as io]
            [com.blockether.vis.tui.chat :as chat]
            [com.blockether.vis.tui.iteration :as iteration]
            [com.blockether.vis.tui.progress :as progress]))

(defn- live-entry [events]
  (let [{:keys [on-chunk get-timeline]} (progress/make-progress-tracker)]
    (doseq [event events]
      (when-let [chunk (chat/gateway-event->chunk event)]
        (on-chunk chunk)))
    (first (get-timeline))))

(defn- resumed-entry [row]
  (first (chat/iteration-rows->trace [row] false)))

(defn- projection [entry]
  {:entry (iteration/parity-entry entry)
   :forms (mapv #(select-keys % [:scope :code :stdout :duration-ms :display-code :display-language])
                (:forms entry))
   :has-activity (mapv #(some? (:activity %)) (:forms entry))})

(defn- fence-case []
  (let [source "(git/status)\n(git/add \".\")"
        prose "Staging the tree after a status check."
        stdout "STATUS  clean\nADD  ."
        scope "t7/i3/f1"
        activity (json/read-json (slurp (io/resource "vis-contract/fixtures/activity.json")))
        form {"code" source "scope" scope "stdout" stdout "duration_ms" 812 "activity" activity}
        block {"iteration" 1 "form_index" 0}
        block-id "state:fence:assistant-prose:1"]
    {:id "iteration-fence"
     :events [{"type" "content.block.delta" "iteration" 1 "block_id" block-id "offset" 0
               "field" "markdown" "text" prose}
              {"type" "content.block.completed" "iteration" 1 "block_id" block-id}
              (merge block {"type" "block.started" "code" source "scope" scope})
              (merge block {"type" "block.activity" "activity" activity})
              (merge block (dissoc form "activity") {"type" "block.output"})]
     :row {"id" "it-1" "position" 1 "code" source "duration_ms" 812
           "assistant_prose" prose "forms" [form]}}))

(defn- duration-case [durations]
  (let [forms (mapv (fn [index duration]
                      (cond-> {"code" (str "operation_" index "()")}
                        (some? duration) (assoc "duration_ms" duration)))
                    (range) durations)]
    {:id (str "duration-" (apply str (map #(if (nil? %) "x" %) durations)))
     :events (mapv #(merge %1 {"type" "block.output" "iteration" 1 "form_index" %2}) forms (range))
     :row {"id" "it-durations" "position" 1 "forms" forms}}))

(defn- display-case [override]
  (let [source "await bash(\"ls\")"
        block {"iteration" 1 "form_index" 0 "code" source}]
    {:id (if override "formatted-output-override" "formatted-output-retained")
     :events [(merge block {"type" "block.started" "display_code" "ls" "display_language" "bash"})
              (cond-> (merge block {"type" "block.output" "stdout" "ok"})
                override (assoc "display_code" "ls -l" "display_language" "bash"))]}))

(defn export!
  "Write the state inputs and reference values. Return the number of cases."
  [out-dir]
  (let [dir (io/file out-dir)
        inputs (io/file dir "inputs")
        cases (into [(fence-case) (display-case false) (display-case true)]
                    (map duration-case [[500 700] [0 0] [nil nil] [500 nil]]))]
    (.mkdirs inputs)
    (doseq [{:keys [id events row]} cases]
      (let [file (str id ".json")]
        (spit (io/file inputs file) (json/write-json-str {:events events :row row}))
        (spit (io/file dir file)
              (json/write-json-str {:id id
                                    :input (str "inputs/" file)
                                    :live (projection (live-entry events))
                                    :resume (when row (projection (resumed-entry row)))}))))
    (count cases)))
