(ns com.blockether.vis.internal.runtime.babashka-test
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [com.blockether.svar.core :as svar]
            [com.blockether.vis.contract.document :as document]
            [com.blockether.vis.contract.wire :as wire]
            [com.blockether.vis.internal.context.prompt :as prompt]
            [com.blockether.vis.internal.gateway.state :as gateway]
            [com.blockether.vis.internal.loop :as loop]
            [com.blockether.vis.internal.loop.environment :as environment]
            [com.blockether.vis.internal.loop.turn :as turn]
            [com.blockether.vis.internal.runtime.activation :as activation]
            [com.blockether.vis.internal.runtime.babashka :as babashka]
            [com.blockether.vis.internal.runtime.execution :as guest]
            [com.blockether.vis.internal.runtime.python :as python]
            [com.blockether.vis.internal.sandbox.jail :as jail]
            [com.blockether.vis.internal.session.checkpoint :as checkpoint]
            [com.blockether.vis.internal.session.runtime :as runtime]
            [com.blockether.vis.internal.util :as util]
            [lazytest.core :refer [defdescribe expect it]])
  (:import [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]))

(defn- package-file
  []
  (let [os
        (case (System/getProperty "os.name")
          "Mac OS X"
          "macos"

          "Linux"
          "linux"

          nil)

        arch
        ({"aarch64" "arm64" "amd64" "x64" "x86_64" "x64"} (System/getProperty "os.arch"))

        file
        (io/file "target" (str "vis-runtime-babashka-" os "-" arch ".tar.gz"))]

    (when (.isFile file) file)))

(defdescribe babashka-package-requirement
             (when (= "1" (System/getenv "VIS_REQUIRE_BABASHKA_E2E"))
               (it "has the staged Babashka package for this host"
                   (expect (some? (package-file))
                           "Run bin/stage-babashka-package before the Babashka tests."))))

(defn- router
  []
  (svar/make-router [{:id :lmstudio
                      :api-key "test"
                      :base-url "http://127.0.0.1:1234/v1"
                      :models [{:name "model"}]}]))

(defn- temp-dir
  []
  (.toFile (Files/createTempDirectory "vis-bb-test-" (make-array FileAttribute 0))))

(defn- denied-read-source
  [file]
  ;; Linux masks a denied file with an empty read. Seatbelt refuses the read.
  (str "(println (try (let [text (slurp " (pr-str (.getPath ^java.io.File file))
       ")] (if (empty? text) :denied text)) (catch Exception _ :denied))) "))

(defn- run-turn!
  [env forms requests]
  (with-redefs [svar/ask-code! (fn [_ opts]
                                 (let [n (count (swap! requests conj opts))]
                                   (if-let [source (get forms (dec n))]
                                     {:stop-reason :tool-calls
                                      :tool-calls
                                      [{:id (str "call-" n) :name "bb" :input {:code source}}]}
                                     {:stop-reason :end :content "Done"})))]
    (turn/run-turn! env "Use Babashka" {})))

(defdescribe
  babashka-runtime
  ;; Optional runtime: the CI job stages the checksum-verified package first.
  (when-let [archive (package-file)]
    (it
      "runs a jailed session, restores a new worker, and reads a fork without Python"
      (let [dir (temp-dir)
            fork (atom nil)
            denied (io/file dir "closed.txt")
            allowed (io/file dir "open.txt")
            db (.getPath (io/file dir "sessions.db"))
            contexts (atom [])
            sid (atom nil)
            policy jail/runtime-worker-policy]

        (binding [runtime/*adapters* (atom {"python" python/adapter})]
          (try
            (spit denied "blocked test text")
            (spit allowed "open test text")
            (io/copy archive (io/file dir "babashka.tar.gz"))
            (spit (io/file dir "catalog")
                  (str "babashka "
                       (util/sha256-hex (Files/readAllBytes (.toPath ^java.io.File archive)))
                       "\n"))
            (activation/activate! dir {"babashka" babashka/adapter})
            (expect (document/valid-json? "gateway"
                                          "runtime_list"
                                          (wire/->wire {:runtimes (runtime/descriptors)})))
            ;; Add a fixture rule at the jail compiler. The real OS must enforce it.
            (with-redefs [jail/runtime-worker-policy
                          (fn [base manifest authority]
                            (policy (-> base
                                        (assoc :disabled? false
                                               :net-enabled? false)
                                        (update :allow-read conj (.getCanonicalPath allowed))
                                        (update :deny-read conj (.getCanonicalPath denied)))
                                    manifest
                                    authority))]
              (let
                [open! (fn [opts]
                         (let [env (environment/create-environment (router) (assoc opts :db db))]
                           (swap! contexts conj env)
                           env))
                 env (open! {:runtime-id "babashka"})
                 _ (reset! sid (:session-id env))
                 requests (atom [])
                 result
                 (run-turn!
                   env
                   ["(require '[clojure.string :as s]) (defn say [x] (s/upper-case x)) (def who \"Vis\")"
                    (str "(println (say who)) (println (vis/show "
                         (pr-str (.getPath allowed))
                         ")) "
                         (denied-read-source denied)
                         "(println (get (vis/run \"printf shell-ok\") \"out\"))")]
                   requests)
                 request (first @requests)
                 text (prompt/stable-prompt-text (:messages request))
                 format (runtime/snapshot babashka/adapter)
                 [_ rev] (checkpoint/read-live @sid identity)
                 manifest (checkpoint/read-manifest @sid rev format)
                 first-context (runtime/context env)
                 transcript (:stdout (guest/run-block!
                                       env
                                       (str "(println (say who)) (println (vis/show "
                                            (pr-str (.getPath allowed))
                                            ")) "
                                            (denied-read-source denied)
                                            "(println (get (vis/run \"printf shell-ok\") \"out\")) "
                                            "(println (get-in (vis/wait (vis/shell \"printf handle-ok\")) [\"value\" \"out\"])) "
                                            "(println (if (resolve 'council/read) :council-ready :council-missing))")
                                       nil))]

                (expect (= {:answer "Done"} (:answer result)))
                (expect (= ["bb"] (mapv :name (:tools request))))
                (expect (str/includes? text "runs Babashka"))
                (expect (not (str/includes? text "`py3`, your only tool")))
                (expect (str/includes? transcript "VIS"))
                (expect (str/includes? transcript "open test text"))
                (expect (str/includes? transcript ":denied"))
                (expect (not (str/includes? transcript "blocked test text")))
                (expect (str/includes? transcript "shell-ok"))
                (expect (str/includes? transcript "handle-ok"))
                (expect (str/includes? transcript ":council-ready"))
                (expect (= {"say" "helper" "who" "value"} (get manifest "inventory")))
                (expect (str/includes? (slurp (io/file (checkpoint/revision-dir @sid rev)
                                                       "helpers.clj"))
                                       "defn say"))
                (runtime/close! babashka/adapter env)
                (expect (not (runtime/probe babashka/adapter env)))
                (let [reopened (open! {:session @sid})]
                  (expect (= "babashka" (:runtime-id reopened)))
                  (expect (= "VIS\n"
                             (:stdout (guest/run-block! reopened "(println (say who))" nil))))
                  (expect (not (identical? first-context (runtime/context reopened))))
                  (let [forked (with-redefs [loop/db-info (constantly (:db-info reopened))]
                                 (gateway/fork-session! @sid (:session-turn-id result)))
                        _ (reset! fork (get forked "id"))
                        child (open! {:session @fork})]

                    (expect (= "babashka" (:runtime-id child)))
                    (expect (= "VIS\n"
                               (:stdout (guest/run-block! child "(println (say who))" nil))))
                    (let [partial (guest/run-block! child "(def unknown (Object.))" nil)]
                      (expect (= :partial (get-in partial [:snapshot :status])))
                      (expect (str/includes? (:stdout partial) "missing unknown")))
                    (let [prior (second (checkpoint/read-live @fork identity))
                          timed (guest/run-block! child
                                                  "(def who \"Wrong\") (Thread/sleep 60000)"
                                                  {:timeout-ms 250})]

                      (expect (:timeout? timed))
                      (expect (= :refused (get-in timed [:snapshot :status])))
                      (expect (= prior (second (checkpoint/read-live @fork identity))))
                      (expect (not (runtime/probe babashka/adapter child))))))))
            (finally (doseq [env (reverse @contexts)]
                       (environment/dispose-environment! env))
                     (when @sid (checkpoint/delete-tree! (checkpoint/snapshot-dir @sid)))
                     (when @fork (checkpoint/delete-tree! (checkpoint/snapshot-dir @fork)))
                     (checkpoint/delete-tree! dir))))))))
