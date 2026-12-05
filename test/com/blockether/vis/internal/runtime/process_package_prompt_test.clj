(ns com.blockether.vis.internal.runtime.process-package-prompt-test
  (:require [babashka.fs :as fs]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [com.blockether.vis.contract.wire :as wire]
            [com.blockether.vis.internal.context.prompt :as prompt]
            [com.blockether.vis.internal.extension.core :as extension]
            [com.blockether.vis.internal.loop.transcript :as transcript]
            [com.blockether.vis.internal.paths :as paths]
            [com.blockether.vis.internal.runtime.packages :as packages]
            [com.blockether.vis.internal.runtime.process :as process]
            [com.blockether.vis.internal.runtime.process-package-test :as fixture]
            [com.blockether.vis.internal.session.runtime :as runtime]
            [lazytest.core :refer [defdescribe expect it]]))

(defn- parts
  [audit tag]
  (some #(when (= tag (get % "tag")) (get % "parts")) (get audit "messages")))

(defn- content-of [owner rows] (mapv #(get % "content") (filter #(= owner (get % "owner")) rows)))

(defdescribe no-runtime-metadata-test
             (it "does not supply metadata for an unregistered runtime"
                 (binding [runtime/*adapters* (atom {})]
                   (let [environment {:runtime-id "unregistered"}]
                     (expect (nil? (runtime/session-descriptor environment)))
                     (expect (nil? (runtime/session-provider-tool environment)))
                     (expect (nil? (runtime/session-core-section environment true)))
                     (expect (nil? (runtime/session-prompt-section environment [])))))))

(defdescribe
  package-session-prompt
  (it
    "keeps the compiled rules and marks the package text as runtime-owned"
    (when-not (fs/windows?)
      (let [temp
            (fs/file (fs/create-temp-dir {:prefix "vis-prompt-package-"}))

            root
            (io/file temp "package")

            workspace
            (io/file temp "workspace")]

        (try (fs/create-dirs root)
             (fs/create-dirs workspace)
             (fixture/stage! root)
             (let [file (io/file root "vis-runtime.json")]
               (spit file (wire/json-str (assoc (wire/parse-json (slurp file)) "id" "n5-prompt"))))
             (binding [packages/*registry* (atom {})]
               (let [adapter (process/make-adapter (packages/register! root))
                     compiled {:workspace {:root (str workspace)}}
                     packaged (assoc compiled
                                :runtime-id "n5-prompt"
                                :runtime/adapter adapter
                                :runtime/guest (atom nil)
                                :runtime/retired? (atom false)
                                :runtime/guest-factory #(runtime/start! adapter {}))]

                 (try
                   (with-redefs [paths/vis-home (constantly (str (io/file temp "vis-home")))
                                 prompt/active-extensions (constantly [])
                                 extension/sandbox-shims (constantly [{:shim/globals ["attach"]}])]

                     (expect (str/includes? (runtime/session-prompt-section packaged [])
                                            "if it is bound"))
                     (expect (nil? (runtime/context-if-built packaged)))
                     (runtime/bind-tools! adapter
                                          (runtime/context packaged)
                                          [{:id "session.attach" :handler identity}]
                                          [])
                     (doseq [interactive? [true false]]
                       (let [opts {:interactive? interactive?}
                             before (prompt/prompt-map compiled opts)
                             after (prompt/prompt-map packaged opts)
                             compiled-system (parts before "system-prompt")
                             package-system (parts after "system-prompt")
                             compiled-turn (parts before "turn-system-context")
                             package-turn (parts after "turn-system-context")]

                         (expect (= 2 (count (content-of "vis" package-system))))
                         (expect (= (content-of "vis" compiled-system)
                                    (content-of "vis" package-system)))
                         (expect (= 1 (count (content-of "runtime:n5-prompt" package-system))))
                         (expect (= (content-of "runtime:python" compiled-system)
                                    (content-of "runtime:n5-prompt" package-system)))
                         (expect (= 1 (count (content-of "runtime:n5-prompt" package-turn))))
                         (expect (= (mapv #(str/replace-first % "SANDBOX-SHIMS" "SESSION-RUNTIME")
                                          (content-of "runtime:python" compiled-turn))
                                    (content-of "runtime:n5-prompt" package-turn)))))
                     (expect (= (:description (first (transcript/model-facing-tools compiled)))
                                (:description (first (transcript/model-facing-tools packaged))))))
                   (finally (runtime/close! adapter packaged)))))
             (finally (fs/delete-tree temp)))))))
