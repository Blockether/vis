(ns com.blockether.vis.test-session
  "A package session for tests of host behavior."
  (:require [babashka.fs :as fs]
            [charred.api :as json]
            [com.blockether.vis.contract.wire :as wire]
            [com.blockether.vis.internal.loop.environment :as environment]
            [com.blockether.vis.internal.paths :as paths]
            [com.blockether.vis.internal.runtime.activation :as activation]
            [com.blockether.vis.internal.runtime.execution :as execution]
            [com.blockether.vis.internal.runtime.packages :as packages]
            [com.blockether.vis.internal.runtime.toy-fixture :as toy]
            [com.blockether.vis.internal.session.runtime :as runtime]
            [com.blockether.vis.internal.util :as util]
            [lazytest.core :refer [around around-each]])
  (:import [java.util Base64]))

(def ^:dynamic ^:private *package* nil)

(def contexts
  "Build one package per suite. Keep the package registry and state separate per test."
  [(around [run]
           (let [{:strs [id version]}
                 toy/descriptor

                 root
                 (fs/create-temp-dir {:prefix "vis-test-package-"})]

             (try (binding [*package* (delay (let [dir (fs/file root id version)]
                                               (toy/install! dir)
                                                (spit (fs/file dir "session-services") "")
                                               dir))]
                    (run))
                  (finally (fs/delete-tree root)))))
   (around-each [run]
                (let [home (fs/create-temp-dir {:prefix "vis-test-session-"})]
                  (try (binding [activation/*boot-view* (atom nil)
                                 runtime/*adapters* (atom {})]

                         (with-bindings {#'packages/*registry* (atom {})}
                           (with-redefs [paths/vis-home (constantly (str home))]
                             (run))))
                       (finally (fs/delete-tree home)))))])

(defn create-environment
  "Open a session on the fixture package. Dispose the environment before the test ends.
   The worker starts on first use, as it does in a normal session."
  [router opts]
  (packages/register! @*package*)
  (environment/create-environment router (assoc opts :runtime-id (get toy/descriptor "id"))))

(defn tool-call
  "Build a provider call for the package's block tool."
  [id source]
  (let [{:strs [name source_parameter]} (get-in toy/descriptor ["session" "tool"])]
    {:id id :name name :input {source_parameter source}}))

(defn call-service!
  "Run a fixture block with one host service call. Return the protocol reply."
  ([environment service payload]
   (call-service! environment service payload nil))
  ([environment service payload options]
   (let [encoded (.encodeToString (Base64/getEncoder) (util/utf8 (wire/json-str payload)))
         result (execution/run-block! environment (str "host-call:" service ":" encoded) options)]
     (if-let [reply (:value result)]
       (if (map? reply) reply (json/read-json reply))
       (throw (ex-info "The fixture block did not return a service reply." result))))))
