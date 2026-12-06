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
           [java.nio.file Files NoSuchFileException]
           [java.security MessageDigest]
           [java.util HexFormat]))

(def ^:private baseline-file "test/resources/runtime-neutral-baseline.edn")

(def ^:private repository-baseline-file "test/resources/runtime-neutral-repository-baseline.edn")

(def ^:private history-file "test/resources/runtime-neutral-history.edn")

(def ^:private history-paths
  (sorted-set "CHANGELOG.md" "apps/vis-companion/CHANGELOG.md"
              "audit/SECURITY-FINDINGS.md" "audit/README.md"))

(def ^:private roots
  "The neutral code and data, with the file names that count."
  [["src/com/blockether/vis/internal" #"\.cljc?$"] ["packages/vis-contract/resources" #"\.json$"]
   ["packages/vis-contract/src" #"\.cljc?$"]])

(def ^:private runtime-word #"(?i)babashka|bb\.edn|python|pyproject")

(def ^:private recorded-paths
  "Answers recorded from a running gateway. They quote runtime manuals and tool catalogs as data."
  #{"packages/vis-contract/resources/vis-contract/fixtures/sdk-exchanges.json"})

(def ^:private terminal-data-roots
  "The recorded terminal data and source-language syntax used to paint it.
   The gallery and grid captures are under golden."
  #{"apps/vis-tui-rs/golden" "apps/vis-tui-rs/fixtures" "apps/vis-tui-rs/e2e/worlds"
    "apps/vis-tui-rs/crates/vis-tui-syntax/src" "apps/vis-tui-rs/crates/vis-tui-syntax/tests"})

(defn- terminal-data-path? [path] (some #(str/starts-with? path (str % "/")) terminal-data-roots))

(def ^:private repository-exempt-paths
  #{"runtimes.lock" baseline-file repository-baseline-file history-file})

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
    (remove #(or (empty? %) (recorded-paths %)) (distinct (str/split out #"\u0000")))))

(defn- scan
  "The runtime names and word counts in the gateway and contract."
  []
  (record-debt (filter in-neutral-roots? (tracked-paths)) false))

(defn- scan-repository
  "The runtime names and word counts in the other tracked files."
  []
  (record-debt (remove #(or (repository-exempt-paths %)
                            (history-paths %)
                            (terminal-data-path? %)
                            (in-neutral-roots? %))
                 (tracked-paths))
               true))

(defn- baseline [path] (edn/read-string (slurp path :encoding "UTF-8")))

(defn- history-line
  [path line]
  (if (= "audit/README.md" path)
    (str/replace line #"^(\| `[^`| ]+/[^`| ]+` \| `git:)[0-9a-f]{40}(` \| [^|]+ \| [^|]+ \| [^|]+ \|)$"
                 "$1<sha>$2")
    line))

(defn- history-fingerprint
  [path ^String line ^MessageDigest digest ^HexFormat hex]
  (let [^String canonical (history-line path line)
        fingerprint (.formatHex hex (.digest digest (.getBytes canonical StandardCharsets/UTF_8)) 0 8)]
    (if (= line canonical) fingerprint (str "git:" fingerprint))))

(defn- history-entry
  [path text]
  (let [digest
        (MessageDigest/getInstance "SHA-256")

        hex
        (HexFormat/of)]

    (reduce
      (fn [entry ^String line]
        (let [n (word-count line)]
          (if (pos? n)
            (-> entry
                (update :words + n)
                (update
                  :lines
                  conj
                  (history-fingerprint path line digest hex)))
            entry)))
      {:words 0 :lines []}
      (str/split (or text "") #"\n"))))

(defn- history-text
  [path]
  (let [file (.toPath (io/file path))]
    (when (Files/isSymbolicLink file)
      (throw (ex-info "A history file must not be a symbolic link." {:path path})))
    (try (Files/readString file StandardCharsets/UTF_8) (catch NoSuchFileException _ nil))))

(defn- scan-history
  []
  (into (sorted-map)
        (map (fn [path]
               [path (update (history-entry path (history-text path)) :lines #(vec (sort %)))])
             history-paths)))

(defn- history-violations
  [allowed present]
  (vec (for [[path {:keys [words lines]}]
             present

             :let [old
                   (get allowed path)

                   limits
                   (frequencies (:lines old))]
             :when (or (> words (get old :words 0))
                       (some (fn [[line n]]
                               (> n (get limits line 0)))
                             (frequencies lines)))]

         path)))

(defn- check-history!
  [allowed present]
  (let [paths (history-violations allowed present)]
    (when (seq paths)
      (throw (ex-info (str "History has new lines with runtime names: " (str/join ", " paths))
                      {:paths paths})))))

(defn- write-history!
  [path record]
  (spit path
        (str "{"
             (str/join "\n "
                       (for [[file {:keys [words lines]}] record]
                         (str (pr-str file)
                              "\n {:words "
                              words
                              "\n  :lines ["
                              (str/join "\n          " (map pr-str lines))
                              "]}")))
             "}\n")
        :encoding
        "UTF-8"))

(defn- lower-history!
  [path present]
  (check-history! (baseline path) present)
  (write-history! path present))

(defn regenerate-history!
  "Record removed history lines. This cannot record new or changed lines."
  ([] (regenerate-history! {}))
  ([_] (lower-history! history-file (scan-history))))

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
  ([_]
   (check-history! (baseline history-file) (scan-history))
   (refresh-baselines! baseline-file repository-baseline-file (scan) (scan-repository))))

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
  (it
    "no other tracked file adds knowledge of a concrete runtime or has a new runtime name"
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
      (expect (empty? violations) (failure-message violations))
      (doseq [root terminal-data-roots]
        (expect (.isDirectory (io/file root)) root))
      (let [source
            "apps/vis-tui-rs/crates/vis-tui/src/probe.rs"

            neighbor
            "apps/vis-tui-rs/golden-extra/probe.rs"

            record
            "apps/vis-tui-rs/golden/probe.json"]

        (with-redefs [tracked-paths
                      (constantly [source neighbor record])

                      text-content
                      (constantly "python")]

          (expect (= [(str source ": 1 > 0") (str neighbor ": 1 > 0")]
                     (higher-counts {} (:files (scan-repository))))))))))

(defdescribe runtime-neutral-history-test
             (it "does not add lines with runtime names to the history files"
                 (let [present (scan-history)]
                   (println (str "Runtime-neutral history (not product debt): "
                                 (reduce + (map :words (vals present)))
                                 " words on "
                                 (reduce + (map (comp count :lines) (vals present)))
                                 " lines."))
                   (check-history! (baseline history-file) present))))

(def ^:private runtime-example "python")

(defn- history-example
  [& labels]
  {"CHANGELOG.md" (history-entry "CHANGELOG.md" (str/join "\n" (map #(str % " " runtime-example) labels)))})

(defdescribe
  history-check-test
  (it "rejects an added line with a runtime name"
      (expect (= ["CHANGELOG.md"]
                 (history-violations (history-example "Old line")
                                     (history-example "Old line" "New line")))))
  (it "rejects a new line even when an old line goes away"
      (expect (= ["CHANGELOG.md"]
                 (history-violations (history-example "Old line") (history-example "New line")))))
  (it "rejects a second copy of an allowed line"
      (expect (= ["CHANGELOG.md"]
                 (history-violations (history-example "First line" "Second line")
                                     (history-example "First line" "First line")))))
  (it "allows line removal or a missing file"
      (let [old (history-example "First line" "Second line")]
        (expect (empty? (history-violations old (history-example "First line"))))
        (expect (empty? (history-violations old (history-example))))))
  (it "allows only a Git SHA change in an existing audit dependency row"
      (let [path "audit/README.md"
            sha (apply str (repeat 40 "a"))
            row (str "| `example/" runtime-example "` | `git:" sha
                     "` | MIT | source checkout | Blockether (in-house) |")
            changed (str/replace row sha (apply str (repeat 40 "b")))
            scan (fn [path line] {path (history-entry path line)})
            original (scan path row)]
        (expect (empty? (history-violations original (scan path changed))))
        (expect (= [path] (history-violations original (scan path (str/replace row sha "<sha>")))))
        (expect (= [path] (history-violations original (scan path (str/replace changed "example/" "other/")))))
        (expect (= [path] (history-violations original (scan path (str/replace changed "MIT" "BSD")))))
        (expect (= ["CHANGELOG.md"] (history-violations (scan "CHANGELOG.md" row)
                                                       (scan "CHANGELOG.md" changed))))))
  (it "does not apply the history record to files outside the exact path list"
      (let [copy "audit/old/README.md"]
        (with-redefs [tracked-paths (constantly ["audit/README.md" copy])
                      text-content (constantly runtime-example)
                      history-text (constantly runtime-example)]

          (expect (= {copy 1} (:files (scan-repository))))
          (expect (not (contains? (scan-history) copy))))))
  (it "rejects a renamed history file as new product debt"
      (let [old-path
            "audit/SECURITY-FINDINGS.md"

            new-path
            "audit/OLD-FINDINGS.md"]

        (with-redefs [tracked-paths
                      (constantly [new-path])

                      text-content
                      {new-path runtime-example}

                      history-text
                      (constantly nil)]

          (expect (empty? (history-violations {old-path (history-entry old-path runtime-example)}
                                              (scan-history))))
          (expect (= [(str new-path ": 1 > 0")] (higher-counts {} (:files (scan-repository))))))))
  (it "can lower the history record but cannot add a line again"
      (let [file
            (File/createTempFile "runtime-neutral-history-" ".edn")

            old
            (history-example "First line" "Second line")

            smaller
            (history-example "First line")]

        (try (write-history! file old)
             (lower-history! file smaller)
             (expect (= smaller (baseline file)))
             (expect (throws? clojure.lang.ExceptionInfo #(lower-history! file old)))
             (expect (= smaller (baseline file)))
             (finally (Files/delete (.toPath file)))))))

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

(defdescribe distribution-data-test
             (it "does not count the default ID but counts other values and keys"
                 (expect (= 2
                            (content-count distribution-file
                                           (charred/write-json-str {"runtime" runtime-example
                                                                    "alias" {"runtime" "python"}
                                                                    "python" 0}))))))

(defdescribe
  regenerate-all-test
  (it
    "records a move out of the gateway and contract but refuses the reverse"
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
           (expect (throws? clojure.lang.ExceptionInfo
                            #(refresh-baselines! neutral
                                                 other
                                                 empty-scan
                                                 (assoc one-word
                                                   :runtime-files [(str runtime-example ".txt")]))))
           (expect (= (assoc empty-scan :total 0) (baseline neutral)))
           (expect (= (assoc one-word :total 1) (baseline other)))
           (finally (Files/delete (.toPath neutral)) (Files/delete (.toPath other)))))))
