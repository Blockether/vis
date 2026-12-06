(ns com.blockether.vis.internal.activity.presenter
  "Closed semantic presenter registry for Activity rows. Presenters return data,
   never channel markup, and never inspect Python source."
  (:require [clojure.string :as str]
            [com.blockether.vis.contract.activity :as contract]
            [com.blockether.vis.internal.paths :as paths]
            [com.blockether.vis.internal.util :as util]))

(def presenters contract/presenters)

(defn presenter-for
  "The explicitly declared presenter, or the bounded generic fallback."
  [_operation declared]
  (if (contains? presenters declared) declared :generic))

(defn classification
  "The symbol entry's explicit tag, or generic when no declaration exists."
  [event]
  (or (:classification event) :generic))

(def ^:private fallback-verbs
  {"grep" ["Searching" "Searched" "Search failed"]
   "ls" ["Listing" "Listed" "List failed"]
   "cat" ["Reading" "Read" "Read failed"]
   "patch" ["Patching" "Patched" "Patch refused"]
   "bash" ["Running" "Ran" "Command failed"]
   "powershell" ["Running" "Ran" "Command failed"]
   "change" ["Changing" "Changed" "Change failed"]
   "mkdir" ["Creating" "Created" "Create failed"]
   "write" ["Writing" "Wrote" "Write failed"]
   "copy" ["Copying" "Copied" "Copy failed"]
   "move" ["Moving" "Moved" "Move failed"]
   "link" ["Linking" "Linked" "Link failed"]
   "delete" ["Deleting" "Deleted" "Delete failed"]})

(defn fallback
  "Write the headline and object when a row has no presentation."
  [operation presenter state summary]
  (let [op
        (str/lower-case operation)

        verbs
        (get fallback-verbs op)

        text
        (str/trim (str summary))

        object
        (if (and (or (= "bash" op) (= "bash" presenter)) (str/starts-with? text "running: "))
          (subs text (count "running: "))
          text)]

    (cond-> {:headline (cond
                         (= "cancelled" state) "Cancelled"
                         verbs (nth verbs (case state "failed" 2 "succeeded" 1 0))
                         :else operation)}
      (and (not= op (str/lower-case object)) (contract/fallback-object? object))
      (assoc :object object))))

(defn row-summary
  "Bounded already-redacted summary selected from semantic event fields. Use the
   declared headline instead of the live ticker phrase. Shell phrases describe
   a command; strip `running: ` from the spawn phrase."
  [{:keys [operation phrase] :as event}]
  (if (and (= :bash operation) (string? phrase) (str/starts-with? phrase "running: "))
    (paths/compact-path-text nil (subs phrase (count "running: ")))
    (or (when (and phrase (not (contains? #{:bash :_bash-logs :_bash-wait :_bash-type :_bash-stop}
                                         operation)))
          (get-in event [:presentation "headline"]))
        phrase
        (:label event)
        (:result-summary event)
        (:error-summary event)
        (some-> operation name))))

;; Presentation primitives shared with compiled-in packs. `vis.core` re-exports
;; them under `activity-*` names so a library that owns a tool binding builds the
;; same evidence shapes as a built-in, without reaching into this namespace.
(defn field [m k] (when (map? m) (get m k)))

(defn label
  [value]
  (-> (if (keyword? value) (name value) (str value))
      (str/replace #"[_-]" " ")
      str/capitalize))

(defn scalar
  [value]
  (cond (nil? value) "None"
        (keyword? value) (name value)
        :else (str value)))

(defn- text-block
  [key text]
  {"type"
   (cond (contains? #{"content" "body" "description" "documentation" "message"} key) "markdown"
         (contains? #{"out" "err" "stdout" "stderr" "output" "code" "source" "log_tail"} key) "code"
         :else "text")
   "text" text})

(defn visible-result
  [value]
  (cond (map? value) (into {}
                           (keep (fn [[k v]]
                                   (let [key-name
                                         (str/replace (scalar k) "-" "_")

                                         clean
                                         (visible-result v)]

                                     (when-not (or (contains? #{"op" "id" "is_pass" "log_path"
                                                                "argument_key" "source_ref"
                                                                "idempotency_key"}
                                                              key-name)
                                                   (str/ends-with? key-name "_id")
                                                   (str/ends-with? key-name "_ids")
                                                   (nil? clean)
                                                   (and (coll? clean) (empty? clean)))
                                       [k clean]))))
                           value)
        (sequential? value) (vec (keep visible-result value))
        (and (string? value) (re-matches #"(?i)[0-9a-f]{8}(?:-[0-9a-f]{4}){3}-[0-9a-f]{12}" value))
        nil
        :else value))

(defn counted-label [n singular] (str n " " singular (when (not= n 1) "s")))

(defn session-preview
  [value limit]
  (let [limit
        (long limit)

        lines
        (str/split (str/trim (str value)) #"\R" 2)

        ^String text
        (str/replace (or (first lines) "") #"\s+" " ")

        characters
        (.codePointCount text 0 (.length text))]

    (str (subs text 0 (.offsetByCodePoints text 0 (int (min characters limit))))
         (when (or (> characters limit) (next lines)) "…"))))

(defn summary-line [parts] (str/join " · " (remove str/blank? parts)))

(def ^:private shell-command-chars
  "The longest command that a shell headline shows before it shortens the command."
  80)

(def ^:private terminal-line-limit
  "The most output lines that one terminal block keeps. It keeps the end of the output."
  200)

(def ^:private terminal-text-chars
  "The most characters in one command stage or output line in a terminal block."
  4096)

(defn- control-escape
  "Show a control character as a hexadecimal escape."
  [^String text]
  (let [code (int (.charAt text 0))]
    (format (if (< code 256) "\\x%02x" "\\u%04x") code)))

(defn- display-shell-text
  "Remove secrets before control escapes can change where a word starts."
  [text control-pattern]
  (str/replace (util/redact-secret-text text) control-pattern control-escape))

(defn- display-command
  "Show command control characters as text. Keep tabs and newlines."
  [text]
  (display-shell-text text #"[\u0000-\u0008\u000b-\u001f\u007f\u2028\u2029]"))

(def ^:private terminal-escape-re
  "ANSI and VT escape sequences: CSI, OSC and two-character escapes."
  #"\u001b(?:\[[0-?]*[ -/]*[@-~]|\][^\u0007\u001b]*(?:\u0007|\u001b\\)|[@-Z\\-_])")

(defn- clip-code-points
  "TEXT with at most LIMIT code points; a shortened text ends with an ellipsis."
  [^String text limit]
  (let [limit (long limit)]
    (if (<= (.codePointCount text 0 (.length text)) limit)
      text
      (str (subs text 0 (.offsetByCodePoints text 0 (int (dec limit)))) "…"))))

(defn- terminal-lines
  "Visible lines of terminal output, without escapes, control characters and trailing blank
   lines. A carriage-return redraw keeps its last visible text."
  [text]
  (if (str/blank? text)
    []
    (->> (str/split (str/replace (str text) terminal-escape-re "") #"\r?\n" -1)
         (mapv (fn [line]
                 (-> (or (last (str/split line #"\r")) "")
                     (str/replace #"[\u0000-\u0008\u000b-\u001f\u007f\u2028\u2029]" "")
                     (clip-code-points terminal-text-chars))))
         (reverse)
         (drop-while str/blank?)
         (reverse)
         vec)))

(defn- command-stages
  "Split a shell command at top-level `&&`, `||`, `|` and `;`. Each later stage starts with
   its operator. Quotes, escapes and parentheses keep their text inside one stage."
  [^String command]
  (let [n
        (.length command)

        stage
        (fn [stages operator start end]
          (let [text (str/trim (subs command start end))]
            (cond (and (str/blank? text) (or (nil? operator) (= ";" operator))) stages
                  operator (conj stages (str/trim (str operator " " text)))
                  :else (conj stages text))))]

    (loop [i
           0

           start
           0

           operator
           nil

           quote
           nil

           depth
           0

           stages
           []]

      (if (>= i n)
        (stage stages operator start n)
        (let [c
              (.charAt command i)

              pair
              (when (< (inc i) n) (subs command i (+ i 2)))]

          (cond (and quote (= c \\) (not= quote \'))
                (recur (+ i 2) start operator quote depth stages)
                quote
                (recur (inc i) start operator (when-not (= c (char quote)) quote) depth stages)
                (= c \\) (recur (+ i 2) start operator quote depth stages)
                (contains? #{\' \" \`} c) (recur (inc i) start operator c depth stages)
                (= c \() (recur (inc i) start operator quote (inc depth) stages)
                (= c \)) (recur (inc i) start operator quote (max 0 (dec depth)) stages)
                (pos? depth) (recur (inc i) start operator quote depth stages)
                (contains? #{"&&" "||"} pair)
                (recur (+ i 2) (+ i 2) pair nil 0 (stage stages operator start i))
                (and (= c \|) (not (and (pos? i) (= \> (.charAt command (dec i))))))
                (recur (inc i) (inc i) "|" nil 0 (stage stages operator start i))
                (= c \;) (recur (inc i) (inc i) ";" nil 0 (stage stages operator start i))
                :else (recur (inc i) start operator quote depth stages)))))))

(defn- join-stages
  "One command line from STAGES. A `;` stage attaches to the stage before it."
  [stages]
  (reduce (fn [line stage]
            (if (str/starts-with? stage ";") (str line stage) (str line " " stage)))
          (first stages)
          (rest stages)))

(defn- home-path
  "PATH with the home directory written as `~`."
  [path]
  (let [home (System/getProperty "user.home")]
    (cond (str/blank? home) path
          (= path home) "~"
          (str/starts-with? path (str home "/")) (str "~" (subs path (count home)))
          :else path)))

(defn- change-directory
  "The directory that `cd DIR` reaches from CWD, for display."
  [cwd dir]
  (let [dir (str/replace dir #"^(['\"])(.*)\1$" "$2")]
    (cond (or (str/starts-with? dir "/") (str/starts-with? dir "~") (str/blank? cwd)) dir
          :else (str (.normalize (java.nio.file.Paths/get ^String cwd
                                                          (into-array String [dir])))))))

(defn- leading-directory
  "Move each leading `cd DIR &&` stage into the working directory, for display."
  [cwd stages]
  (loop [cwd
         cwd

         stages
         stages]

    (let [[first-stage second-stage]
          stages

          [_ dir]
          (some->> first-stage
                   (re-matches #"cd\s+('[^']*'|\"[^\"]*\"|[^\s'\";&|]+)"))]

      (if (and dir second-stage (str/starts-with? second-stage "&& "))
        (recur (change-directory cwd dir) (into [(subs second-stage 3)] (drop 2 stages)))
        [cwd stages]))))

(defn- shell-state
  "A state that the verdict mark cannot say: stopped, timed out, failed to start, or started
   and left to run. The exit code stays in the terminal block. A running call has none."
  [status timed-out?]
  (cond (= "stopped" status) (if (true? timed-out?) "timed out" "stopped")
        (= "failed" status) "failed"
        (= "started" status) "started"))

(defn- shell-result
  "The result of one finished call. A command that runs after its call returns was only
   started: a later call on its handle gives the verdict."
  [value]
  (cond-> value
    (= "running" (field value "status"))
    (assoc "status" "started")))

(defn- shell-directory
  "The working directory for display, or nil at the workspace root. A directory in the
   workspace shows its path from the root; another directory writes the home directory as `~`."
  [workspace-root cwd]
  (let [root (some-> workspace-root str (str/replace #"/+$" "") not-empty)]
    (cond (str/blank? cwd) nil
          (= cwd root) nil
          (and root (str/starts-with? cwd (str root "/"))) (subs cwd (inc (count root)))
          :else (home-path cwd))))

(defn- shell-aside
  "Muted row context: a working directory other than the workspace root and an end state that
   the mark cannot say."
  [workspace-root cwd state]
  (let [cwd
        (shell-directory workspace-root cwd)

        cwd
        (when cwd
          (let [text (display-shell-text cwd #"[\u0000-\u001f\u007f\u2028\u2029]")]
            (if (> (count text) 64) (str "…" (subs text (- (count text) 63))) text)))]

    (not-empty (summary-line [cwd state]))))

(def ^:private plumbing-stage-re
  "A later stage that only shapes the output for the reader: a pager, a cut or an echo of the
   exit code. The terminal block keeps it; the headline does not."
  #"^(?:\|\s*(?:head|tail)(?:\s+-n)?(?:\s+-?\d+)?|\|\s*cat|[;&|]+\s*echo\s+['\"]?[A-Za-z_]*=?\$(?:\?|\{PIPESTATUS\[\d+\]\})['\"]?)$")

(def ^:private echoed-exit-re
  "A last stage that prints the exit code as `NAME=$?` or `NAME=${PIPESTATUS[N]}`."
  #"^;\s*echo\s+['\"]?([A-Za-z_]+)=\$(?:\?|\{PIPESTATUS\[\d+\]\})['\"]?$")

(defn- command-headline
  "The command that the agent ran, without output plumbing: leading environment assignments,
   stream redirections, pagers, cuts and an echo of the exit code."
  [stages]
  (let [stages
        (into [] (remove #(re-matches plumbing-stage-re %)) stages)

        strip
        (fn [stage]
          (-> stage
              (str/replace #"\s*(?:[12&]?>>?\s*/dev/null|[12]>&[12])(?=\s|$)" "")
              str/trim))

        stages
        (into [] (comp (map strip) (remove str/blank?)) stages)

        stages
        (if-let [first-stage (first stages)]
          (let [bare (str/replace first-stage #"^(?:[A-Za-z_][A-Za-z0-9_]*=\S*\s+)+" "")]
            (assoc stages 0 (if (str/blank? bare) first-stage bare)))
          stages)]

    (when (seq stages) (join-stages stages))))

(defn- echoed-exit
  "The exit code that the command echoed as its last stdout line, or nil."
  [stages lines]
  (when-let [[_ name] (some->> (peek stages) (re-matches echoed-exit-re))]
    (let [prefix (str name "=")
          line (some #(when (= "stdout" (get % "stream")) %) (rseq lines))
          text (some-> (get line "text") str/trim)]
      (when (and text (str/starts-with? text prefix))
        (some->> (subs text (count prefix)) (re-matches #"-?[0-9]{1,9}") parse-long)))))

(defn- shell-outcome
  "What the reader must know before the row opens, or nil. A failure names its first error
   line, or says that there is no output. A success shows its output only when that is one
   line: the mark already says that the command passed, and a count of lines says nothing."
  [lines omitted failed?]
  (let [texts
        (into [] (comp (map #(assoc % "text" (str/trim (get % "text"))))
                       (remove #(str/blank? (get % "text"))))
              lines)

        stderr
        (filter #(= "stderr" (get % "stream")) texts)

        error-line
        (some #(when (re-find #"(?i)\b(?:error|fatal|failed|denied|not found|no such|refused|cannot)\b"
                              (get % "text"))
                 %)
              texts)

        total
        (+ (count texts) (long omitted))]

    (cond failed? (get (or (first stderr) error-line (peek texts)) "text" "no output")
          (= 1 total) (get (first texts) "text"))))

(defn- shell-presentation
  "One command as one row: the command without output plumbing as headline, the directory and
   a stop at the edge, a verdict, a one-line outcome and one terminal block on
   request. An exit code that the command echoes as its last line is its verdict. Every call on
   a handle uses the same headline, so a wait or a read is never a new command."
  [workspace-root value]
  (let [command
        (paths/compact-path-text nil (str/trim (str (or (field value "command") ""))))

        [cwd stages]
        (leading-directory (field value "cwd")
                           (if (str/blank? command) [] (command-stages command)))

        stages
        (if (> (count stages) 32)
          (conj (subvec stages 0 31) (str/join " " (subvec stages 31)))
          stages)

        shown-command
        (join-stages stages)

        exit
        (field value "exit")

        running?
        (= "running" (field value "status"))

        lines
        (into (mapv #(hash-map "text" (paths/compact-path-text nil %) "stream" "stdout")
                    (mapcat terminal-lines (keep #(not-empty (field value %)) ["out" "stdout"])))
              (map #(hash-map "text" (paths/compact-path-text nil %) "stream" "stderr"))
              (mapcat terminal-lines (keep #(not-empty (field value %)) ["err" "stderr"])))

        dropped
        (max 0 (- (count lines) terminal-line-limit))

        omitted
        (+ (long (or (field value "omitted_lines") 0)) dropped)

        lines
        (subvec lines dropped)

        echoed
        (when (integer? exit) (echoed-exit stages lines))

        ;; The exit code that the command reports; an echoed code is the last stdout line.
        reported-exit
        (if (some? echoed) echoed exit)

        state
        (shell-state (field value "status") (field value "timed_out"))

        ;; A stop by a person is neither passed nor failed.
        failed?
        (boolean (or (contains? #{"failed" "timed out"} state)
                     (and (not= "stopped" state)
                          (integer? reported-exit)
                          (not (zero? (long reported-exit))))))

        outcome
        (when (and (not running?) (or (integer? reported-exit) (seq lines)))
          (some-> (shell-outcome (cond-> lines (some? echoed) (subvec 0 (dec (count lines))))
                                 (if (some? echoed) 0 omitted)
                                 failed?)
                  (session-preview 120)
                  not-empty))

        headline
        (or (command-headline stages) shown-command)

        aside
        (shell-aside workspace-root cwd state)]

    (cond-> {"headline" (if (seq stages)
                          (session-preview (display-command headline) shell-command-chars)
                          "Shell command")
             "summary" ""
             "content"
             (cond (seq stages) [(cond-> {"type" "terminal"
                                          "command" (mapv #(clip-code-points (display-command %)
                                                                             terminal-text-chars)
                                                          stages)
                                          "lines" lines}
                                   (pos? omitted)
                                   (assoc "omitted_lines" omitted)

                                   (integer? exit)
                                   (assoc "exit" exit))]
                   (seq lines) [{"type" "code" "text" (str/join "\n" (map #(get % "text") lines))}]
                   :else [])}
      aside
      (assoc "aside" aside)

      outcome
      (assoc "outcome" outcome)

      (and failed? (not running?))
      (assoc "verdict" "failed")

      (and (not failed?) (not running?) (integer? reported-exit) (not= "stopped" state))
      (assoc "verdict" "passed"))))

(defn- shell-overlap
  "Length of the suffix of `left` that is a prefix of `right`, in linear time."
  ^long [^String left ^String right]
  (let [length
        (.length right)

        prefix
        (int-array length)]

    (loop [i
           1

           j
           0]

      (when (< i length)
        (let [j
              (loop [n j]
                (if (and (pos? n) (not= (.charAt right i) (.charAt right n)))
                  (recur (aget prefix (dec n)))
                  n))

              next-j
              (if (= (.charAt right i) (.charAt right j)) (inc j) j)]

          (aset-int prefix i next-j)
          (recur (inc i) next-j))))
    (loop [i
           (max 0 (- (.length left) length))

           j
           0]

      (if (= i (.length left))
        j
        (let [j (loop [n j]
                  (if (and (pos? n) (or (= n length) (not= (.charAt left i) (.charAt right n))))
                    (recur (aget prefix (dec n)))
                    n))]
          (recur (inc i) (if (= (.charAt left i) (.charAt right j)) (inc j) j)))))))

(defn- merge-shell-output
  [^String old ^String new]
  (cond (or (nil? old) (empty? old)) new
        (or (nil? new) (empty? new)) old
        (str/includes? new old) new
        (str/includes? old new) old
        :else (let [overlap (shell-overlap old new)]
                (str old
                     (when (and (zero? overlap)
                                (not (str/ends-with? old "\n"))
                                (not (str/starts-with? new "\n")))
                       "\n")
                     (subs new overlap)))))

(defn- shell-content-fields
  "Read back the shell presenter's own terminal block and aside, never arbitrary tool text."
  [presentation]
  (let [terminal
        (some #(when (= "terminal" (get % "type")) %) (get presentation "content"))

        stages
        (get terminal "command")

        aside
        (get presentation "aside" "")

        ;; A stored row can also end in `exit N`, which this presenter wrote before.
        cwd
        (not-empty (str/replace aside #"(?:^| · )(?:stopped|timed out|failed|started|exit -?\d+)$" ""))

        stream-text
        (fn [stream]
          (not-empty (str/join "\n"
                               (keep #(when (= stream (get % "stream")) (get % "text"))
                                     (get terminal "lines")))))]

    (cond-> {"command" (when (seq stages) (join-stages stages))
             "out" (stream-text "stdout")
             "err" (stream-text "stderr")}
      cwd
      (assoc "cwd" cwd)

      (get terminal "omitted_lines")
      (assoc "omitted_lines" (get terminal "omitted_lines"))

      (integer? (get terminal "exit"))
      (assoc "exit" (get terminal "exit")))))

(defn shell-receipt-presentation
  "One current shell outcome from ordered handle receipts, retaining distinct output and errors."
  [children]
  (let [current
        (last children)

        presentations
        (keep :presentation children)

        fields
        (reduce (fn [fields presentation]
                  (let [next-fields (shell-content-fields presentation)]
                    (-> fields
                        (merge (into {}
                                     (remove (comp nil? val))
                                     (dissoc next-fields "out" "err" "omitted_lines")))
                        (update "omitted_lines" (fnil max 0) (get next-fields "omitted_lines" 0))
                        (update "out" merge-shell-output (get next-fields "out"))
                        (update "err" merge-shell-output (get next-fields "err")))))
                {}
                presentations)

        command
        (or (not-empty (get fields "command")) (:summary (first children)))

        current-error
        (:error-summary current)

        errors
        (distinct (keep :error-summary children))]

    (when (or (seq presentations) (seq errors))
      (let [value (cond-> (assoc fields "command" command)
                    (= :failed (:state current))
                    (dissoc "exit")

                    (= :running (:state current))
                    (assoc "status" "running")

                    ;; Only the last call says that the command still runs.
                    (and (not= :running (:state current))
                         (re-find #"(?:^| · )started$" (get (last presentations) "aside" "")))
                    (assoc "status" "started"))]
        ;; The directory of a receipt is already in its display form.
        (cond-> (shell-presentation nil value)
          (seq errors)
          (assoc "sections"
            (mapv (fn [error]
                    {"headline" (if (= error current-error) "Error" "Earlier error")
                     "summary" (session-preview error shell-command-chars)
                     "content" [{"type" "text" "text" error}]})
                  errors)))))))

(defn result-blocks
  "Keep metadata in readable text; tables are reserved for comparable records."
  [value]
  (cond (or (nil? value) (and (coll? value) (empty? value))) []
        (map? value)
        (let [entries
              (sort-by (comp str key) (dissoc value :op "op"))

              short?
              (fn [[k v]]
                (and (not (contains? #{"content" "body" "description" "documentation" "message"
                                       "out" "err" "stdout" "stderr" "output" "code" "source"
                                       "log_tail"}
                                     (scalar k)))
                     (not (coll? v))
                     (<= (count (scalar v)) 256)
                     (not (str/includes? (scalar v) "\n"))))

              fields
              (filter short? entries)

              bodies
              (remove short? entries)]

          (into (if (seq fields)
                  [{"type" "text"
                    "text" (str/join " · "
                                     (map (fn [[k v]]
                                            (str (label k) ": " (scalar v)))
                                          fields))}]
                  [])
                (mapcat (fn [[k v]]
                          (cons {"type" "heading" "text" (label k)}
                                (if (string? v) [(text-block (scalar k) v)] (result-blocks v))))
                        bodies)))
        (sequential? value) (if (every? #(not (coll? %)) value)
                              [{"type" "text" "text" (str/join "\n" (map scalar value))}]
                              (vec (mapcat result-blocks value)))
        (string? value) [{"type" "text" "text" value}]
        :else [{"type" "text" "text" (scalar value)}]))

(def ^:private summary-only-results
  "Built-ins whose successful Activity carries only a summary, not argument or result bodies."
  #{"cat" "grep"})

(def ^:private tool-headlines
  "Each built-in owns its start headline, settled headline and start visibility."
  {"cat" ["Read file" "Read" false]
   "patch" ["Patch file" "Patched" false]
   "grep" ["Search files" "Searched" true]
   "doc" ["Read documentation" "Read documentation" false]
   "apropos" ["Find symbols" "Found symbols" false]
   "defs" ["Read definitions" "Read definitions" false]
   "bash" ["Run command" "Started command" true]
   "_bash-logs" ["Read command output" "Read command output" false]
   "_bash-wait" ["Wait for command" "Command finished" true]
   "_bash-type" ["Send command input" "Sent command input" false]
   "_bash-stop" ["Stop command" "Stopped command" true]
   "council.publish" ["Publish Council message" "Published Council message" false]
   "council.read" ["Read thread" "Read thread" false]
   "council.get" ["Read Council message" "Read Council message" false]
   "council.threads" ["List threads" "Listed threads" false]
   "council.members" ["List members" "Listed members" false]
   "council.run" ["Start subagents" "Started subagents" false]
   "council.wait" ["Wait for subagents" "Waited for subagents" true]
   "council.changed" ["Watch child requests" "Watched child requests" false]
   "council.cancel" ["Cancel subagent" "Cancelled subagent" false]
   "council.resume" ["Resume subagent" "Resumed subagent" true]
   "council.extend" ["Extend subagent budget" "Extended subagent budget" false]
   "council.deny" ["Deny subagent request" "Denied subagent request" false]
   "council.grant" ["Grant subagent files" "Granted subagent files" false]
   "council.ask" ["Ask parent" "Asked parent" true]
   "council.ask_budget" ["Ask parent for iterations" "Asked parent for iterations" true]
   "council.ask_files" ["Ask parent for files" "Asked parent for files" true]
   "council.result" ["Report result" "Reported result" false]
   "automations.list" ["List automations" "Listed automations" false]
   "automations.get" ["Read automation" "Read automation" false]
   "automations.create" ["Create automation" "Created automation" false]
   "automations.update" ["Update automation" "Updated automation" false]
   "automations.delete" ["Delete automation" "Deleted automation" false]
   "automations.run" ["Run automation" "Started automation run" false]
   "automations.runs" ["List automation runs" "Listed automation runs" false]
   "main_agent_instructions" ["Read agent instructions" "Read agent instructions" false]
   "update_goal" ["Update goal" "Updated goal" false]
   "mcp__call" ["Call MCP tool" "Called MCP tool" true]})

(def ^:private result-fields
  {"mcp__call" ["content" "tools" "methods" "resources" "resourceTemplates" "contents" "prompts"
                "messages"]})

(defn select-result
  [fields value]
  (cond (map? value) (into {}
                           (keep (fn [key]
                                   (when-some [v (field value key)]
                                     [key v])))
                           fields)
        (sequential? value) (mapv #(select-result fields %) value)
        :else value))

(defn- council-body
  [value key]
  (if-let [text (not-empty (field value key))]
    [{"type" "markdown" "text" text}]
    []))

(defn- council-replies
  [value]
  (when-let [states (seq (frequencies (keep #(field % "state") (field value "replies"))))]
    (str "Replies: "
         (str/join " · "
                   (map (fn [[state n]]
                          (str n
                               " "
                               (if (= "replied" (scalar state))
                                 "received"
                                 (str/replace (scalar state) "_" " "))))
                        (sort-by (comp scalar key) states))))))

(defn- council-reference
  [value]
  (str/join " · "
            (remove str/blank?
              [(when-let [id (field value "entry_id")]
                 (str "Message " id))
               (when-let [id (field value "thread_id")]
                 (str "Thread " id))])))

(defn- council-message
  [value]
  {"headline" (session-preview (or (not-empty (field value "title"))
                                   (when (field value "reply_to") "Reply")
                                   "Message")
                               96)
   "summary" (str/join " · "
                       (remove str/blank? [(council-reference value) (council-replies value)]))
   "content" (council-body value "content")})

(defn- council-record
  "One line for each agent. Its answer stays in the agent's own session."
  [value]
  {"headline" (session-preview (or (not-empty (field value "question")) "Subagent") 96)
   "summary" (str/join " · "
                       (remove str/blank?
                         [(label (field value "status"))
                          (when-let [request (field value "budget_request")]
                            (str "asks for "
                                 (counted-label (field request "iterations") "iteration")))
                          (when-let [used (field value "iterations_used")]
                            (if-let [budget (field value "iteration_budget")]
                              (str used " of " (counted-label budget "iteration"))
                              (counted-label used "iteration")))]))
   "content" []})

(defn- council-control
  "One line for a control of one agent. The team rows in the turn show the agent itself."
  [op value]
  (let [budget (field value "iteration_budget")]
    (if-not value
      "No subagent"
      (case op
        "council.cancel"
        (label (field value "status"))

        "council.extend"
        (if budget (str "Budget now " (counted-label budget "iteration")) "Budget extended")

        "council.deny"
        "Request denied"

        "council.grant"
        (if-let [rules (seq (field value "files"))]
          (str "Grant now "
               (str/join
                 " · "
                 (for [[k paths] (sort-by (comp str key) rules)]
                   (str (str/replace (name k) "_" " ") " " (counted-label (count paths) "rule")))))
          "Files granted")))))

(defn- council-presentation
  "Show messages and outcomes, not Council's storage and delivery envelopes."
  [op value]
  (let [headline (second (get tool-headlines op))]
    (case op
      ("council.publish" "council.get")
      {"headline" headline
       "summary" (str/join " · "
                           (remove str/blank?
                             [(council-reference value)
                              (when-not (not-empty (field value "content")) "No message content")]))
       "content" (council-body value "content")}

      ("council.read" "council.threads" "council.members")
      (let [items
            (if (contains? #{"council.read" "council.threads"} op) (field value "entries") value)
            noun ({"council.read" "message" "council.threads" "thread" "council.members" "member"}
                  op)
            sections? (= op "council.read")]

        (cond-> {"headline" headline
                 "summary" (str (if (seq items)
                                  (counted-label (count items) noun)
                                  (str "No " (when (= op "council.members") "active ") noun "s"))
                                (when (field value "has_more") " · more available"))
                 "content" (if (and (seq items) (not sections?))
                             [{"type" "table"
                               "columns" (if (= op "council.members") ["Member" "State"] ["Thread"])
                               "rows" (mapv (fn [item]
                                              (cond-> [(or (not-empty (field item "title"))
                                                           (label noun))]
                                                (= op "council.members")
                                                (conj (label (field item "state")))))
                                            items)}]
                             [])}
          sections?
          (assoc "sections" (mapv council-message items))))

      ("council.cancel" "council.extend" "council.deny" "council.grant")
      {"headline" headline "summary" (council-control op (first value)) "content" []}

      "council.run"
      {"headline" headline
       "summary" (if (seq value) (counted-label (count value) "subagent") "No subagents")
       "content" []}

      ("council.wait" "council.resume")
      {"headline" headline
       "summary" (if (seq value)
                   (str/join " · "
                             (for [[status n]
                                   (sort-by key (frequencies (map #(field % "status") value)))]
                               (str n " " (str/lower-case (label status)))))
                   "No subagents")
       "content" []
       "sections" (mapv council-record value)}

      "council.ask"
      {"headline" headline
       "summary" (if (util/non-blank-string? value) "Parent replied" "No reply")
       "content" (if (string? value) (council-body {"content" value} "content") [])}

      "council.ask_files"
      {"headline" headline
       "summary" (let [missing (count (field value "missing"))]
                   (cond (true? (field value "granted")) "Files granted"
                         (not (util/non-blank-string? (field value "reply"))) "No reply"
                         (= 1 missing) "1 file not granted"
                         (pos? missing) (str missing " files not granted")
                         :else "No files granted"))
       "content"
       (if (util/non-blank-string? (field value "reply")) (council-body value "reply") [])}

      "council.result"
      {"headline" headline
       "summary" (str (case (field value "outcome")
                        "passed"
                        "Passed · "

                        "failed"
                        "Failed · "

                        "")
                      (field value "text"))
       "content" []}

      "council.ask_budget"
      (let [granted (field value "granted")]
        {"headline" headline
         "summary" (cond (and (number? granted) (pos? (long granted)))
                         (str "Granted " (counted-label granted "iteration"))
                         (util/non-blank-string? (field value "reply")) "No iterations granted"
                         :else "No reply")
         "content"
         (if (util/non-blank-string? (field value "reply")) (council-body value "reply") [])}))))

(defn- automation-state [value] (if (true? (field value "enabled")) "On" "Paused"))

(defn- automation-presentation
  "Names, states, run statuses and counts. Automation results never hold a secret."
  [op value]
  (let [headline (second (get tool-headlines op))]
    (case op
      "automations.list"
      (let [items (field value "automations")]
        {"headline" headline
         "summary" (if (seq items) (counted-label (count items) "automation") "No automations")
         "content" (if (seq items)
                     [{"type" "table"
                       "columns" ["Automation" "State"]
                       "rows" (mapv (fn [item]
                                      [(str (field item "name")) (automation-state item)])
                                    items)}]
                     [])})

      "automations.runs"
      (let [items (field value "runs")]
        {"headline" headline
         "summary" (if (seq items) (counted-label (count items) "run") "No runs")
         "content" (if (seq items)
                     [{"type" "table"
                       "columns" ["Automation" "Status"]
                       "rows" (mapv (fn [item]
                                      [(str (field item "automation_name"))
                                       (label (field item "status"))])
                                    items)}]
                     [])})

      "automations.run"
      {"headline" headline
       "summary" (summary-line [(field value "automation_name") (label (field value "status"))])
       "content" []}

      "automations.delete"
      {"headline" headline "summary" (str (field value "name")) "content" []}

      {"headline" headline
       "summary" (summary-line [(field value "name") (automation-state value)])
       "content" []})))

(defn result-presentation
  "Result view selected explicitly by a built-in binding. Unknown tools have no
   default view. Evidence is public, redacted and bounded by the event owner.
   Displayed paths and all body text come from the bounded public value."
  [{:keys [operation] :as details} value]
  (when (contains? tool-headlines (name operation))
    (let [op
          (name operation)

          text
          (when (string? value) value)

          path
          (or (:label details) "")

          read-lines
          (when (and (= op "cat") text) (map second (re-seq #"(?m)^(\d+):[0-9a-f]+│" text)))

          headline
          (second (get tool-headlines op))

          summary
          (cond (= op "cat") (str path
                                  (when (seq read-lines)
                                    (str " · lines " (first read-lines) "–" (last read-lines))))
                (contains? #{"doc" "defs" "patch" "bash"} op) path
                (= op "grep") (or (first (str/split-lines (or text ""))) "")
                (= op "update_goal") (if-let [status (field value "goal_status")]
                                       (label status)
                                       "No goal result")
                (= op "mcp__call") (summary-line [(field value "server")
                                                  (or (field value "tool") (field value "method"))
                                                  (when (true? (field value "is_error"))
                                                    "Tool reported an error")])
                :else (str (or (field value "summary") (field value "title") "")))

          content
          (cond (contains? summary-only-results op) []
                (contains? #{"patch" "update_goal"} op) []
                (str/starts-with? op "council.") []
                (str/starts-with? op "automations.") []
                (and (contains? #{"doc" "main_agent_instructions"} op) text) [{"type" "markdown"
                                                                               "text" text}]
                (and (= op "defs") text) [{"type" "code" "language" "python" "text" text}]
                :else (result-blocks (visible-result
                                       (let [public
                                             (if (map? value)
                                               (dissoc value :title "title" :summary "summary")
                                               value)]
                                         (if-let [fields (get result-fields op)]
                                           (select-result fields public)
                                           public)))))]

      (cond (str/starts-with? op "council.") (council-presentation op value)
            (str/starts-with? op "automations.") (automation-presentation op value)
            (or (= op "bash") (str/starts-with? op "_bash-")) (shell-presentation (:workspace-root details)
                                                                                       (shell-result
                                                                                         (or (get-in value ["__vis_shell_task__" "snapshot"]) value)))
            :else {"headline" headline "summary" summary "content" content}))))

(defn for-tool
  "Declare a built-in's presentation at its binding. Unknown operations are refused."
  [operation]
  (let [op (name operation)]
    (when-not (contains? tool-headlines op)
      (throw (ex-info "Missing built-in Activity presentation" {:operation operation})))
    (cond-> {:headline (first (get tool-headlines op))
             :show-start (nth (get tool-headlines op) 2)
             :render (fn [details value]
                       (result-presentation (assoc details :operation operation) value))}
      (contains? summary-only-results op)
      (assoc :summary-only true)

      ;; A running command is named by its command, not by a generic verb.
      (= op "bash")
      (assoc :start
        (fn [details [command]]
          (when (and (string? command) (not (str/blank? command)))
            (shell-presentation (:workspace-root details)
                                {"command" command "status" "running"})))))))
