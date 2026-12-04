(ns com.blockether.vis.test-session
  "A package session for tests of host behavior."
  (:require [babashka.fs :as fs]
            [com.blockether.vis.internal.loop.environment :as environment]
            [com.blockether.vis.internal.paths :as paths]
            [com.blockether.vis.internal.runtime.activation :as activation]
            [com.blockether.vis.internal.runtime.packages :as packages]
            [com.blockether.vis.internal.runtime.toy-fixture :as toy]
            [com.blockether.vis.internal.session.runtime :as runtime]
            [lazytest.core :refer [around around-each]]))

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
