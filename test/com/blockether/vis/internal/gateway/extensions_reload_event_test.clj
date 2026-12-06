(ns com.blockether.vis.internal.gateway.extensions-reload-event-test
  (:require [com.blockether.vis.internal.gateway.replay-helpers :as replay]
            [com.blockether.vis.internal.extension.package-catalog :as package-catalog]
            [com.blockether.vis.internal.gateway.event-check :as event-check]
            [com.blockether.vis.internal.gateway.journal :as journal]
            [com.blockether.vis.internal.gateway.server :as server]
            [com.blockether.vis.internal.gateway.state :as state]
            [com.blockether.vis.internal.gateway.wiring :as wiring]
            [lazytest.core :refer [around-each defdescribe expect it set-ns-context!]]))

;; Each published event payload must match its payload schema (#487).
(set-ns-context! [(around-each [f] (event-check/checked f))])

(defdescribe
  extensions-reload-event-test
  ;; Issue #393: a reload from one client must reach every other client.
  (it "sends one reload id to the fleet feed and to each registered session stream"
      (let [registry (atom {"active" {:next-seq 0} "idle" {:next-seq 0}})
            frames (atom [])
            refreshed (atom [])]
        (with-redefs-fn {#'state/registry registry
                         #'state/fleet-sinks (atom {"watch" #(swap! frames conj [% @refreshed])})
                         #'journal/publish! (fn [& _])
                         #'wiring/sync-host-extensions! #(swap! refreshed conj [:host %])
                         #'server/prepare-known-projects! #(swap! refreshed conj [:projects])
                         #'package-catalog/reload-handler (atom nil)}
          (fn []
            (package-catalog/set-reload-handler! #'server/finish-extension-reload!)
            (let [reload-id (package-catalog/complete-reload!)]
              (expect (string? reload-id))
              ;; A client can read the catalog as soon as it receives the frame.
              (expect (= [[[:host nil] [:projects]]] (mapv second @frames)))
              (expect (= [["extensions.reloaded" reload-id]]
                         (mapv (fn [[frame]] [(get frame "type") (get frame "reload_id")]) @frames)))
              (doseq [sid ["active" "idle"]]
                (let [events (replay/events-since sid 0)
                      event (first events)]
                  (expect (= 1 (count events)))
                  (expect (= "extensions.reloaded" (get event "type")))
                  (expect (= reload-id (get event "reload_id")))
                  (expect (= sid (get event "session_id")))))))))))
