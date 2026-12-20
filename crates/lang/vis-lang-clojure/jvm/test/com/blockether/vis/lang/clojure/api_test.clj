(ns com.blockether.vis.lang.clojure.api-test
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [com.blockether.vis.lang.clojure.api :as api]
            [com.blockether.vis.lang.clojure.nrepl-client :as nc]
            [com.blockether.vis.lang.clojure.repl-manager :as repl-manager]
            [lazytest.core :refer [defdescribe expect it]]
            [nrepl.server :as server])
  (:import (java.nio.file Files LinkOption)
           (java.nio.file.attribute FileAttribute PosixFilePermissions)))

(defn- temp-dir
  "A fresh empty directory, so a file test never touches the repository."
  ^java.io.File []
  (.toFile (Files/createTempDirectory "vis-lang-clojure-api" (into-array FileAttribute []))))

(defn- result
  "The `:result` of a successful envelope, or a failure the test can read."
  [envelope]
  (expect (:success? envelope) (pr-str envelope))
  (:result envelope))

(defdescribe
  refresh-test
  (it "follows transitive dependents without expanding to unrelated libraries"
      (let [deps {"app" #{"mid" "other"} "mid" #{"base"} "base" #{} "other" #{}}]
        (expect (= #{"app" "mid" "base"} (#'api/with-dependents deps #{"base"})))))
  (it
    "routes refresh to the session JVM and keeps the original nREPL eval history"
    (let [srv
          (server/start-server :port 0)

          port
          (:port srv)

          eval!
          #(get (nc/eval! {:port port :code %}) "value")

          env
          {:workspace/root "." :session-id "refresh-test"}

          ns-name
          "com.blockether.vis.lang.clojure.refresh-fixture"

          source
          (str (.getCanonicalFile (io/file
                                    "test/com/blockether/vis/lang/clojure/refresh_fixture.clj")))

          dependent
          "com.blockether.vis.lang.clojure.refresh-dependent"

          consumer
          (str/replace source "fixture.clj" "dependent.clj")

          changes
          (fn [paths]
            {"changes" {"complete" true "paths" paths "revision" "test-revision"}})]

      (try
        (with-redefs [repl-manager/live-repl-for-dir (constantly {:port port})]
          (expect (= "42"
                     (eval! (str "(do (require '"
                                 ns-name
                                 ") (def user-refresh-value 42) user-refresh-value)"))))
          (alter-var-root (ns-resolve (symbol ns-name) 'observed) (constantly :stale))
          (expect (try (api/repl-start-fn env "refresh" (changes [source (str source ".deleted")]))
                       false
                       (catch clojure.lang.ExceptionInfo _ true)))
          (expect (= :stale (var-get (ns-resolve (symbol ns-name) 'observed))))
          (require (symbol dependent))
          (let [obsolete (intern (symbol ns-name) 'obsolete 1)]
            (alter-meta! obsolete
                         assoc
                         :file
                         (:file (meta (ns-resolve (symbol ns-name) 'observed))))
            (let [answer (result (api/repl-start-fn env "refresh" (changes [consumer source])))]
              (expect (= :fresh (var-get (ns-resolve (symbol dependent) 'snapshot))))
              (expect (nil? (ns-resolve (symbol ns-name) 'obsolete)))
              (expect (= [ns-name dependent] (:reloaded answer)))
              (expect (= []
                         (:reloaded (result
                                      (api/repl-start-fn env "refresh" (changes ["README.md"]))))))
              (expect (= "test-revision" (:revision answer)))))
          (alter-var-root (ns-resolve (symbol dependent) 'snapshot) (constantly :stale))
          (let [answer (result (api/repl-start-fn env "refresh" (changes [source])))]
            (expect (= [ns-name dependent] (:reloaded answer)))
            (expect (= :fresh (var-get (ns-resolve (symbol dependent) 'snapshot)))))
          (expect (= "[42 42]" (eval! "[*1 user-refresh-value]")))
          (expect (= :fresh (var-get (ns-resolve (symbol ns-name) 'observed)))))
        (finally (nc/close-all!) (server/stop-server srv))))))

;; A code string is formatted in memory: the caller gets the formatted TEXT
;; back, because nothing was written for it to read.
(defdescribe
  clj-format-fn-test
  (it "answers the formatted text of a code string"
      (let [r (result (api/clj-format-fn {:workspace/root "."} {"code" "(defn f [x]\n(* x 2))"}))]
        (expect (true? (get r "changed")))
        (expect (str/starts-with? (get r "text") "(defn f [x]"))
        (expect (str/includes? (get r "text") "(* x 2)"))
        (expect (not= "(defn f [x]\n(* x 2))" (get r "text")))
        (expect (nil? (get r "path")))))
  (it "formats empty source in memory"
      (let [r (result (api/clj-format-fn {:workspace/root "."} {"code" ""}))]
        (expect (= "" (get r "text")))
        (expect (not (contains? r "wrote")))))
  (it "rejects invalid JVM requests before writing any file"
      (let [dir
            (temp-dir)

            file
            (io/file dir "sample.clj")

            code
            "(defn f [x]\n(* x 2))"

            env
            {:workspace/root (str dir)}]

        (spit file code)
        (doseq [arg [{} {"paths" []} {"paths" ["sample.clj" " "]}
                     {"paths" ["sample.clj" "missing.clj"]} {"code" "" "paths" []}
                     {"code" "" "paths" ["sample.clj"]} {"paths" ["sample.clj"] "write" "false"}
                     {"paths" ["sample.clj"] "is_written" false}]]
          (expect (try (api/clj-format-fn env arg) false (catch clojure.lang.ExceptionInfo _ true))
                  (pr-str arg))
          (expect (= code (slurp file))))))
  (it "leaves missing delimiters for the repair hook, not the formatter"
      (let [code
            "(defn f [x]\n(* x 2)"

            r
            (result (api/clj-format-fn {:workspace/root "."} {"code" code}))]

        (expect (= code (get r "text")))
        (expect (false? (get r "changed")))
        (expect (not (contains? r "repaired")))
        (expect (not (contains? r "repairs")))))
  (it "does not repair broken files in a directory"
      (let [dir
            (temp-dir)

            file
            (io/file dir "broken.clj")

            code
            "(defn f [x]\n  (inc x)\n"]

        (spit file code)
        (let [r (result (api/clj-format-fn {:workspace/root (str dir)} {"paths" ["."]}))]
          (expect (= code (slurp file)))
          (expect (= 0 (get r "changed"))))))
  (it "formats a file in place, reporting the path instead of its text"
      (let [dir
            (temp-dir)

            file
            (io/file dir "sample.clj")]

        (spit file "(defn f [x]\n(* x 2))")
        (let [r (result (api/clj-format-fn {:workspace/root (str dir)} {"path" "sample.clj"}))]
          (expect (= "sample.clj" (get r "path")))
          (expect (true? (get r "wrote")))
          (expect (nil? (get r "text")))
          (expect (str/includes? (slurp file) "\n  (* x 2))")))))
  (it "hands back the text of each file a batch changed, before and after"
      (let [dir (temp-dir)]
        (spit (io/file dir "a.clj") "(defn f [x]\n(* x 2))\n")
        (spit (io/file dir "b.clj") "(defn g [x]\n  (* x 3))\n")
        (let [batch (result (api/clj-format-fn {:workspace/root (str dir)} {"paths" ["."]}))
              files (into {} (map (juxt #(get % "path") identity)) (get batch "files"))]

          (expect (= 1 (get batch "changed")))
          (expect (= "(defn f [x]\n(* x 2))\n" (get-in files ["a.clj" "before"])))
          (expect (= (slurp (io/file dir "a.clj")) (get-in files ["a.clj" "after"])))
          (expect (not-any? #(contains? (get files "b.clj") %) ["before" "after"])))))
  ;; Blockether/vis#321: a format check reports what would change and writes nothing.
  (it "previews a batch without writing in dry mode"
      (let [dir
            (temp-dir)

            file
            (io/file dir "a.clj")

            code
            "(defn f [x]\n(* x 2))\n"]

        (spit file code)
        (let [batch
              (result (api/clj-format-fn {:workspace/root (str dir)} {"paths" ["."] "write" false}))

              one
              (first (get batch "files"))]

          (expect (= 1 (get batch "changed")))
          (expect (= "a.clj" (get one "path")))
          (expect (false? (get one "wrote")))
          (expect (str/includes? (get one "after") "\n  (* x 2))"))
          (expect (= code (slurp file))))))
  (it "previews one file without writing in dry mode"
      (let [dir
            (temp-dir)

            file
            (io/file dir "sample.clj")]

        (spit file "(defn f [x]\n(* x 2))")
        (let [r (result (api/clj-format-fn {:workspace/root (str dir)}
                                           {"path" "sample.clj" "write" false}))]
          (expect (true? (get r "changed")))
          (expect (false? (get r "wrote")))
          (expect (= "(defn f [x]\n(* x 2))" (slurp file)))))))

;; A format replaces a file in one step, because a lint or a test run can read the
;; file at the same time.
(defdescribe
  format-write-test
  (it "writes the file that a symbolic link points to, and keeps the link"
      (let [dir
            (temp-dir)

            file
            (io/file dir "sample.clj")

            link
            (io/file dir "link.clj")]

        (spit file "(defn f [x]\n(* x 2))")
        (Files/createSymbolicLink (.toPath link) (.toPath file) (into-array FileAttribute []))
        (result (api/clj-format-fn {:workspace/root (str dir)} {"path" "link.clj"}))
        (expect (Files/isSymbolicLink (.toPath link)))
        (expect (str/includes? (slurp file) "\n  (* x 2))"))))
  (it "keeps the permissions of the file"
      (let [dir
            (temp-dir)

            file
            (io/file dir "sample.clj")

            permissions
            (PosixFilePermissions/fromString "rwxr-x---")]

        (spit file "(defn f [x]\n(* x 2))")
        (Files/setPosixFilePermissions (.toPath file) permissions)
        (result (api/clj-format-fn {:workspace/root (str dir)} {"path" "sample.clj"}))
        (expect (= permissions
                   (Files/getPosixFilePermissions (.toPath file) (make-array LinkOption 0))))))
  (it "leaves no temporary file in the directory"
      (let [dir (temp-dir)]
        (spit (io/file dir "sample.clj") "(defn f [x]\n(* x 2))")
        (result (api/clj-format-fn {:workspace/root (str dir)} {"paths" ["."]}))
        (expect (= ["sample.clj"] (sort (.list dir)))))))

(defdescribe clj-lint-fn-test
             (it "reports a finding with its level, location and provider"
                 (let [r
                       (result (api/clj-lint-fn {:workspace/root "."}
                                                {"code" "(defn f [x] (inc x))\n(f 1 2)"}))

                       finding
                       (first (get r "findings"))]

                   (expect (= 1 (get r "error")))
                   (expect (= "clojure" (get r "language")))
                   (expect (= ["clj-kondo" "general"] (get r "providers")))
                   (expect (= "<stdin>" (get finding "file")))
                   (expect (= 2 (get finding "row")))
                   (expect (= "error" (get finding "level")))
                   (expect (= "clj-kondo" (get finding "provider")))
                   (expect (str/includes? (get finding "message") "expects 1"))))
             (it "refuses a target that does not exist instead of reporting it clean"
                 (let [envelope (api/clj-lint-fn {:workspace/root "."} {"paths" ["no/such/dir"]})]
                   (expect (false? (:success? envelope)))
                   (expect (str/includes? (get-in envelope [:error :message]) "no/such/dir")))))
