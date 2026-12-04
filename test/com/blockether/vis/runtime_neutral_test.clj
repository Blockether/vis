(ns com.blockether.vis.runtime-neutral-test
  "Ratchets for the runtime-neutral rule. Knowledge of a runtime lives in that
   runtime. The baselines record the present debt. Counts can go down, not up."
  (:require [charred.api :as charred]
            [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.java.shell :as shell]
            [clojure.string :as str]
            [lazytest.core :refer [defdescribe expect it throws?]])
  (:import [java.io File]
           [java.nio ByteBuffer]
           [java.nio.charset CharacterCodingException StandardCharsets]
           [java.nio.file Files]))

(def ^:private baseline-file "test/resources/runtime-neutral-baseline.edn")

(def ^:private repository-baseline-file "test/resources/runtime-neutral-repository-baseline.edn")

(def ^:private roots
  "The neutral code and data, with the file names that count."
  [["src/com/blockether/vis/internal" #"\.cljc?$"] ["packages/vis-contract/resources" #"\.json$"]
   ["packages/vis-contract/src" #"\.cljc?$"]])

(def ^:private runtime-word #"(?i)babashka|bb\.edn|python|pyproject")

(def ^:private repository-exempt-paths
  #{"runtimes.lock" "audit/README.md" "CHANGELOG.md" baseline-file repository-baseline-file})

;; These exact namespaces and dependency coordinates name host libraries, not a runtime.
(def ^:private host-library
  #"(?x) (?<![\w./-])
     (?: babashka\.(?:fs|process|http-client)(?![\w-]|\.[\w./-])
       | (?:babashka/(?:fs|process)|org\.babashka/http-client)(?![\w/-]|\.[\w./-]))")

(defn- word-count [text] (count (re-seq runtime-word (str/replace text host-library ""))))

(def ^:private distribution-file "resources/META-INF/vis/distribution.json")

(defn- content-count
  [path text]
  (if (= path distribution-file)
    (let [data (charred/read-json text)]
      ;; Only the default ID is distribution data. Count all other values and keys.
      (word-count (charred/write-json-str
                    (if (string? (get data "runtime")) (assoc data "runtime" nil) data))))
    (word-count text)))

(defn- text-content
  "Read UTF-8 text. Skip binary content and do not follow symbolic links."
  [path]
  (let [^File file
        (io/file path)

        nio-path
        (.toPath file)]

    (cond (Files/isSymbolicLink nio-path) (str (Files/readSymbolicLink nio-path))
          (.isFile file) (try (let [text (str (.decode (.newDecoder StandardCharsets/UTF_8)
                                                       (ByteBuffer/wrap (Files/readAllBytes
                                                                          nio-path))))]
                                (when (neg? (.indexOf text (int 0))) text))
                              (catch CharacterCodingException _ nil)))))

(defn- record-debt
  [paths count-named?]
  (let [named (filter #(re-find runtime-word %) paths)]
    {:runtime-files (vec (sort named))
     :files (into (sorted-map)
                  (for [path (if count-named? paths (remove (set named) paths))
                        :let [text (text-content path)
                              n (if text (content-count path text) 0)]
                        :when (pos? n)]

                    [path n]))}))

(defn- in-neutral-roots?
  [path]
  (some (fn [[root suffix]]
          (and (str/starts-with? path (str root "/")) (re-find suffix path)))
        roots))

(defn- tracked-paths
  []
  (let [{:keys [exit out err]}
        (shell/sh "git" "ls-files" "-z" "--cached" "--others" "--exclude-standard")]
    (when-not (zero? (long exit))
      (throw (ex-info "Cannot list the tracked files." {:exit exit :error err})))
    (remove empty? (distinct (str/split out #"\u0000")))))

(defn- scan
  "The runtime names and word counts in the gateway and contract."
  []
  (record-debt (filter in-neutral-roots? (tracked-paths)) false))

(defn- scan-repository
  "The runtime names and word counts in the other tracked files."
  []
  (record-debt (remove #(or (repository-exempt-paths %) (in-neutral-roots? %)) (tracked-paths))
               true))

(defn- baseline [path] (edn/read-string (slurp path :encoding "UTF-8")))

(defn- new-runtime-files [allowed present] (vec (remove (set allowed) present)))

(defn- higher-counts
  [allowed present]
  (vec (for [[path n]
             present

             :let [limit
                   (get allowed path 0)]
             :when (> (long n) (long limit))]

         (str path ": " n " > " limit))))

(defn- write-baseline!
  [path {:keys [runtime-files files]}]
  (spit path
        (str "{:total "
             (reduce + (vals files))
             "\n :runtime-files\n ["
             (str/join "\n  " (map pr-str runtime-files))
             "]"
             "\n :files\n {"
             (str/join "\n  "
                       (map (fn [[file n]]
                              (str (pr-str file) " " n))
                            files))
             "}}\n")
        :encoding
        "UTF-8"))

(defn- check-baseline!
  [allowed present limit]
  (let [added
        (new-runtime-files (:runtime-files allowed) (:runtime-files present))

        total
        (reduce + (vals (:files present)))]

    (when (or (> (long total) (long limit)) (seq added))
      (throw (ex-info "The runtime-neutral baseline cannot go up."
                      {:total total :allowed limit :new-runtime-files added})))))

(defn- lower-baseline!
  [path present]
  (let [allowed (baseline path)]
    (check-baseline! allowed present (:total allowed))
    (write-baseline! path present)))

(defn- refresh-baselines!
  [neutral-path other-path neutral other]
  (let [neutral-limit
        (baseline neutral-path)

        other-limit
        (baseline other-path)

        total
        (+ (long (:total neutral-limit)) (long (:total other-limit)))

        neutral-total
        (reduce + (vals (:files neutral)))]

    (check-baseline! neutral-limit neutral (:total neutral-limit))
    (check-baseline! other-limit other (- total (long neutral-total)))
    (write-baseline! neutral-path neutral)
    (write-baseline! other-path other)))

(defn regenerate!
  "Record a move or a removal without more debt in the gateway and contract."
  ([] (regenerate! {}))
  ([_] (lower-baseline! baseline-file (scan))))

(defn regenerate-repository!
  "Record a move or a removal without more debt outside the gateway and contract."
  ([] (regenerate-repository! {}))
  ([_] (lower-baseline! repository-baseline-file (scan-repository))))

(defn regenerate-all!
  "Record a move or a removal without more debt across both scopes."
  ([] (regenerate-all! {}))
  ([_] (refresh-baselines! baseline-file repository-baseline-file (scan) (scan-repository))))

(defn- failure-message
  [offenders]
  (str "Knowledge of a runtime lives in that runtime. Use the neutral runtime interface.\n"
       "After a move or a removal, run "
       "clojure -X:test com.blockether.vis.runtime-neutral-test/regenerate-all!.\n"
       (str/join "\n" offenders)))

(defdescribe runtime-neutral-ratchet-test
             (it "no gateway or contract file adds knowledge of a concrete runtime"
                 (let [allowed
                       (baseline baseline-file)

                       offenders
                       (higher-counts (:files allowed) (:files (scan)))]

                   (expect (= (:total allowed) (reduce + (vals (:files allowed)))))
                   (expect (empty? offenders) (failure-message offenders))))
             (it "no new gateway or contract file is named for a runtime"
                 (let [added (new-runtime-files (:runtime-files (baseline baseline-file))
                                                (:runtime-files (scan)))]
                   (expect (empty? added) (failure-message added)))))

(defdescribe
  repository-runtime-neutral-ratchet-test
  (it "no other tracked file adds knowledge of a concrete runtime or has a new runtime name"
      (let [allowed
            (baseline repository-baseline-file)

            {:keys [files runtime-files]}
            (scan-repository)

            offenders
            (higher-counts (:files allowed) files)

            added
            (new-runtime-files (:runtime-files allowed) runtime-files)

            violations
            (into offenders added)]

        (expect (= (:total allowed) (reduce + (vals (:files allowed)))))
        (expect (empty? violations) (failure-message violations)))))

(defdescribe
  host-library-test
  (it "does not count the exact host namespaces or coordinates"
      (expect (zero? (word-count "babashka.fs, babashka.process, babashka.http-client.")))
      (expect (zero? (word-count
                       "babashka.fs/file babashka/fs babashka/process org.babashka/http-client"))))
  (it "counts a runtime name even when it is similar to a host library name"
      (expect
        (= 5
           (word-count
             "Babashka babashka.fsw org.babashka.fs babashka.process.extra babashka/fs-extra")))))

(defdescribe regenerate-baseline-test
             (it "records a move but refuses more debt"
                 (let [file
                       (File/createTempFile "runtime-neutral-" ".edn")

                       moved
                       {:runtime-files [] :files {"moved.txt" 1}}]

                   (try (write-baseline! file {:runtime-files [] :files {"old.txt" 1}})
                        (lower-baseline! file moved)
                        (expect (= (assoc moved :total 1) (baseline file)))
                        (expect (throws?
                                  clojure.lang.ExceptionInfo
                                  #(lower-baseline! file (assoc-in moved [:files "moved.txt"] 2))))
                        (expect (= (assoc moved :total 1) (baseline file)))
                        (finally (Files/delete (.toPath file)))))))

(defdescribe
  distribution-data-test
  (it "does not count the default ID but counts other values and keys"
      (expect (= 2
                 (content-count
                   distribution-file
                   "{\"runtime\":\"python\",\"alias\":{\"runtime\":\"python\"},\"python\":0}")))))

(defdescribe
  regenerate-all-test
  (it "records a move out of the gateway and contract but refuses the reverse"
      (let [neutral
            (File/createTempFile "runtime-neutral-" ".edn")

            other
            (File/createTempFile "runtime-neutral-other-" ".edn")

            empty-scan
            {:files {} :runtime-files []}

            one-word
            (assoc-in empty-scan [:files "probe.txt"] 1)]

        (try (write-baseline! neutral one-word)
             (write-baseline! other empty-scan)
             (refresh-baselines! neutral other empty-scan one-word)
             (expect (= (assoc empty-scan :total 0) (baseline neutral)))
             (expect (= (assoc one-word :total 1) (baseline other)))
             (expect (throws? clojure.lang.ExceptionInfo
                              #(refresh-baselines! neutral
                                                   other
                                                   empty-scan
                                                   (assoc-in one-word [:files "probe.txt"] 2))))
             (expect (throws? clojure.lang.ExceptionInfo
                              #(refresh-baselines! neutral other one-word empty-scan)))
             (expect (= (assoc empty-scan :total 0) (baseline neutral)))
             (expect (= (assoc one-word :total 1) (baseline other)))
             (finally (Files/delete (.toPath neutral)) (Files/delete (.toPath other)))))))
