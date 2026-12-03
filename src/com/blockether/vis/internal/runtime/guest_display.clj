(ns com.blockether.vis.internal.runtime.guest-display
  "Model-facing text for tool results. The reply never changes the result fields."
  (:require [clojure.string :as str]
            [com.blockether.vis.contract.wire :as wire])
  (:import (java.nio.charset StandardCharsets)
           (java.util Locale)))

(defn- shown?
  [v]
  (not (or (nil? v)
           (false? v)
           (and (or (string? v) (coll? v)) (empty? v))
           (and (number? v) (zero? (double v))))))

(defn- literal
  [v]
  (case v
    nil
    "None"

    true
    "True"

    false
    "False"

    (str v)))

(defn- char-count
  ^long [x]
  (let [^String s (str x)]
    (.codePointCount s 0 (.length s))))

(defn- slice
  [^String text from to]
  (.substring text (.offsetByCodePoints text 0 from) (.offsetByCodePoints text 0 to)))

(defn- bounded
  [value source ^long limit]
  (let [text
        (str/replace (str value) #"\n+$" "")

        n
        (char-count text)

        half
        (quot limit 2)]

    (if (<= n limit)
      text
      (str (slice text 0 half)
           "\n… " (- n (* 2 half))
           " chars omitted; full field on this result: " source
           "\n" (slice text (- n half) n)))))

(defn- joined [xs] (str/join "\n" xs))

(defn- one-line
  [value ^long limit]
  (let [text (str/trim (str/replace (str value) #"(?U)\s+" " "))]
    (if (<= (char-count text) limit) text (str (slice text 0 (dec limit)) "…"))))

(defn- short-preview
  [value ^long limit]
  (let [text
        (one-line value limit)

        size
        #(alength (.getBytes ^String % StandardCharsets/UTF_8))]

    (if (<= (size text) limit)
      text
      (loop [i (dec (char-count text))]
        (let [candidate (slice text 0 i)]
          (if (<= (size candidate) (- limit 3)) (str candidate "…") (recur (dec i))))))))

(defn- quoted
  [value ^long limit]
  (let [text (str value)]
    (if (and (<= (char-count text) limit) (not (str/includes? text "\n")))
      (str "\"" (str/escape text {\" "\\\"" \\ "\\\\"}) "\"")
      (str (one-line text limit) " (" (char-count text) " chars)"))))

(defn- general-number
  [value digits]
  (let [text (String/format Locale/ROOT (str "%." digits "g") (object-array [(double value)]))]
    (str/replace text #"(\.\d*?[1-9])0+(?=e|$)|\.0+(?=e|$)" "$1")))

(defn- details
  [result]
  (for [k
        ["error" "hint" "note" "warning"]

        :let [v
              (get result k)]
        :when (shown? v)]

    (str k ": " (bounded (if (coll? v) (wire/json-str v) v) (str "['" k "']") 600))))

(defn shell-text
  "Render a shell snapshot or a page of logs."
  [{:strs [id status exit duration_ms timed_out stage out out_omitted_chars is_eof next_offset]
    :as result}]
  (when (string? id)
    (joined
      (concat [(str "shell "
                    id
                    ": "
                    (or status "unknown")
                    (when (some? exit) (str "; exit=" exit))
                    (when (number? duration_ms)
                      (if (< (double duration_ms) 1000.0)
                        (str "; " (general-number duration_ms 6) "ms")
                        (str "; " (general-number (/ (double duration_ms) 1000.0) 3) "s")))
                    (when timed_out (if (= "wait" stage) "; wait timed out" "; timed_out")))]
              (when (seq out) [(bounded out "['out']" 4000)])
              (details result)
              (when (shown? out_omitted_chars)
                [(str out_omitted_chars
                      " log chars omitted by the host; call .logs(offset=0) "
                      "on the saved shell handle, or read ['log_path'] on this result.")])
              (when (false? is_eof)
                [(str "Continue log: call .logs(offset="
                      (or next_offset 0)
                      ") on the saved shell handle.")])))))

(defn- council-row
  [{:strs [entry_id author_session_id turn state content]}]
  (str "Council #"
       entry_id
       " from "
       author_session_id
       (when state (str " (" (when (shown? turn) (str "t" turn ", ")) state ")"))
       ": "
       (quoted content 100)))

(defn- child-line
  [{:strs [id role status outcome title result_headline session_id]}]
  (str (str/trimr (str id
                       " "
                       role
                       ": "
                       (or status "unknown")
                       (when (shown? outcome) (str " (" outcome ")"))
                       " " (one-line title 60)
                       " " (one-line result_headline 120)))
       " ["
       session_id
       "]"))

(defn- answer-lines
  [{:strs [answer answer_chars answer_next_offset]}]
  (when (seq answer)
    (let [shown
          (one-line answer 480)

          n
          (long (or answer_chars (char-count answer)))]

      (if (and (nil? answer_next_offset) (= shown (one-line answer Long/MAX_VALUE)))
        [(str "Answer: " shown)]
        (cond-> [(str "Answer (" n " chars, clipped): " shown)]
          (and (nil? answer_next_offset) (= n (char-count answer)))
          (conj "Whole answer: ['turn']['answer'] on this result.")

          (and (some? answer_next_offset) (<= n 65536))
          (conj (str "Whole answer: read again with offset=0, limit="
                     n
                     "; then use ['turn']['answer']."))

          (and (some? answer_next_offset) (> n 65536))
          (conj (str "This result holds "
                     (char-count answer)
                     " chars in ['turn']['answer']. Next page: offset="
                     answer_next_offset
                     ", limit=65536.")))))))

(defn- turn-detail
  [{:strs [position outcome status user_request request_kind council iterations] :as turn}]
  (let [steps
        (for [{:strs [position status block_count error]} iterations]
          (str "i" position
               " " status
               " (" block_count
               " blocks)" (when (shown? error) (str ": " (one-line error 48)))))

        routes
        (distinct (for [{:strs [model selected_model]}
                        iterations

                        :when (shown? model)]

                    (if (and (shown? selected_model) (not= model selected_model))
                      (str "selected " selected_model ", actual " model " (fallback)")
                      model)))]

    (concat [(str "Turn " position ": " (or outcome status))]
            (cond (seq user_request) [(str "Request: " (one-line user_request 100))]
                  (= request_kind "council")
                  (let [entries
                        (or (seq (get council "entries")) (when (seq council) [council]))

                        n
                        (count entries)]

                    (cons (str "Request: Council, " n (if (= 1 n) " entry" " entries"))
                          (map #(str "Request: " (council-row %)) (take 4 entries)))))
            (answer-lines turn)
            (when (seq steps) [(str "Steps: " (one-line (str/join ", " steps) 150))])
            (when (seq routes) [(str "Route: " (one-line (str/join "; " routes) 150))]))))

(defn- tokens
  [row]
  (str "input " (get row "input" 0)
       " (cached " (get row "cached" 0)
       ", uncached " (get row "uncached" 0)
       "), output " (get row "output" 0)))

(defn- route [{:strs [provider model]}] (str provider "/" model))

(defn- usage-lines
  [{:strs [totals routing turns]}]
  (let [{total-tokens "tokens" :strs [iterations cost_usd tool_errors tool_calls]}
        totals

        {:strs [actual fallbacks retries transitions]}
        routing]

    (concat [(str "Tokens: " (tokens total-tokens)
                  "; iterations " (or iterations 0)
                  "; cost $" (general-number (or cost_usd 0) 6))]
            (when (seq actual)
              [(str "Route: " (str/join ", " (map route (take 3 actual)))
                    "; fallbacks " (or fallbacks 0)
                    ", retries " (or retries 0))])
            (for [{:strs [from to count]} (take 3 transitions)]
              (str "Fallback: " (route from) " -> " (route to) " x" (or count 1)))
            (when (shown? tool_errors)
              [(str "Tool errors: " tool_errors " of " (or tool_calls 0) " calls")])
            (when (next turns)
              (for [{:strs [position] usage-tokens "tokens"} (take 6 turns)]
                (str "t" position ": " (tokens usage-tokens)))))))

(def ^:private event-hidden #{"seq" "type" "ts" "turn_id" "started_at" "detached"})

(defn- event-lines
  [{:strs [events coverage]}]
  (concat [(str "Events: " (count events)
                "; journal " (if (get coverage "is_complete") "complete" "incomplete"))]
          (for [ev (take 12 events)]
            (let [facts (for [[k v] ev
                              :when (and (not (event-hidden k)) (some? v) (not (coll? v)))]

                          (str k "=" (one-line (literal v) 40)))]
              (one-line (str (get ev "seq") " " (get ev "type") " " (str/join " " facts)) 140)))
          (when (> (count events) 12)
            [(str "… " (- (count events) 12) " more events: ['events'] on this result.")])))

(defn- block-lines
  [transcript]
  (let [rows (for [turn (get transcript "turns")
                   step (get turn "iterations")
                   block (get step "blocks")]

               [turn step block])]
    (concat
      (mapcat (fn [[turn step {:strs [position error stdout stdout_chars stdout_next_offset]}]]
                (cond-> [(str "t"
                              (get turn "position")
                              "/i"
                              (get step "position")
                              "/b"
                              (inc (or position 0))
                              (if (shown? error) " error" " ok")
                              "; stdout "
                              (or stdout_chars (char-count stdout))
                              " chars")]
                  (shown? error)
                  (conj (str "error: " (one-line error 160)))

                  (seq stdout)
                  (conj (if (next rows)
                          (str "  " (one-line stdout 80))
                          (bounded stdout "the block's ['stdout']" 600)))

                  (some? stdout_next_offset)
                  (conj (str "Next stdout offset: " stdout_next_offset))))
              (take 6 rows))
      (when (> (count rows) 6)
        [(str "… " (- (count rows) 6) " more blocks; select one with iteration=K, block=B.")]))))

(defn- match-lines
  [{:strs [search view matches match_count]}]
  (let [{:strs [words matched_words turns]}
        search

        query
        (str/join " " words)

        blocks?
        (= view "blocks")

        where
        (if blocks? "code and output" "requests and answers")

        n
        (long (or match_count 0))

        heading
        (str "Search \"" query "\": ")]

    (if (zero? n)
      [(str heading
            "no line of " where
            " holds one of the words. " (if blocks?
                                          "Search requests and answers without view."
                                          "Add view=\"blocks\" to search code and output."))]
      (cons
        (if (< (long matched_words) (count words))
          (str heading
               "no line of "
               where
               " in "
               turns
               (if (= turns 1) " turn" " turns")
               " holds every word. "
               n
               " lines hold "
               matched_words
               " of "
               (count words)
               " words.")
          (str heading
               n
               (if (= n 1) " line" " lines")
               " of "
               where
               " in "
               turns
               (if (= turns 1) " turn" " turns")
               ", newest turn first."
               (when (> n (count matches))
                 (str " "
                      (count matches)
                      " of them follow: add a word of the fact for fewer lines."))))
        (for [{:strs [turn iteration block part offset text]} matches]
          (str "t"
               turn
               (when iteration (str "/i" iteration "/b" block))
               " " part
               " @" offset
               ": " (quoted text 300)))))))

(defn- diagnosis-lines
  [view {:strs [failure_count hung_turns failures]}]
  (when (or (= "diagnosis" view) (shown? failure_count) (seq hung_turns))
    (cons (str "Failures: " (or failure_count 0) "; hung turns: " (count hung_turns))
          (for [{:strs [iteration classification message]} (take 5 failures)]
            (one-line (str (when iteration (str "i" iteration " "))
                           (when (seq classification) (str classification ": "))
                           message)
                      160)))))

(defn- session-text
  [{:strs [session session_id transcript turn view current_turn selected_turn search turns children
           council usage diagnosis next_offset error]
    :as result}]
  (let [id
        (or session_id (get session "id") "?")

        view
        (or view "full")]

    (joined
      (if (and (empty? session) (empty? transcript))
        (cons (str "read_session " id ": not found or unavailable")
              (when (shown? error) (details result)))
        (concat [(str "read_session "
                      id
                      " ("
                      (if (and turn (= view "index")) (str "turn " (get turn "position")) view)
                      (when (some? selected_turn) (str ", turn " selected_turn))
                      "): "
                      (one-line (or (not-empty (get session "title")) "untitled") 82))]
                (when-let [status (get current_turn "status")]
                  [(str "Current turn: " status)])
                (when turn (turn-detail turn))
                (when (seq search) (match-lines result))
                (for [{:strs [position outcome status request_preview request_kind answer_preview]}
                      turns]
                  (let [answer (short-preview answer_preview 42)]
                    (str "t"
                         position
                         " "
                         (short-preview (or outcome status) 18)
                         ": "
                         (when (and (= request_kind "council") (seq request_preview)) "council: ")
                         (short-preview (or (not-empty request_preview) request_kind) 36)
                         (when (seq answer) (str " | " answer)))))
                (when-not turn (map child-line children))
                (when-not turn (map council-row (take 8 (get council "entries"))))
                (when (seq usage) (usage-lines usage))
                (when (contains? result "events") (event-lines result))
                (when (= view "blocks") (block-lines transcript))
                (diagnosis-lines view diagnosis)
                (details result)
                (when (some? next_offset) [(str "Next offset: " next_offset)])
                [(str "Fields: "
                      (str/join ", "
                                (keep (fn [[k v]]
                                        (when (some? v) k))
                                      result)))])))))

(defn- reply-counts
  [replies]
  (str/join ", "
            (for [[state count] (sort-by key (frequencies (map #(get % "state") replies)))]
              (str state "=" count))))

(defn- council-entry
  [entry source]
  (let [{:strs [entry_id thread_id ping reply_required reply_to replies content]}
        entry

        reply-source
        (str source "['replies']")]

    (concat
      [(str (if entry_id (str "Entry #" entry_id "; thread #") "Thread #") thread_id)]
      (for [k
            ["author_session_id" "group_id" "title"]

            :let [v
                  (get entry k)]
            :when (shown? v)]

        (str k ": " (bounded v (str source "['" k "']") 160)))
      (when (seq ping)
        [(str "Ping: " (count ping)
              " recipients; " (bounded (wire/json-str ping) (str source "['ping']") 300))])
      (when (contains? entry "reply_required") [(str "reply_required=" (literal reply_required))])
      (when reply_to [(str "reply_to=#" reply_to)])
      (when (seq replies) [(str "Replies: " (reply-counts replies))])
      (for [[i {:strs [session_id state reply_entry_id]}] (map-indexed vector (take 3 replies))]
        (str "  "
             state
             " "
             (bounded session_id (str reply-source "[" i "]['session_id']") 80)
             (when reply_entry_id (str "; reply_entry_id=" reply_entry_id))))
      (when (> (count replies) 3)
        [(str "… "
              (- (count replies) 3)
              " recipient states omitted; full replies: "
              reply-source
              ".")])
      (when (seq content)
        (cond-> [(bounded content (str source "['content']") 600)]
          (and entry_id (> (char-count (str/replace content #"\n+$" "")) 600))
          (conj (str
                  "To read full content without the original variable: entry = await council.get("
                  entry_id
                  "); print(entry['content']).")))))))

(defn- council-text
  [{:strs [op entries after has_more entry_id error] :as result}]
  (let [n
        (count entries)

        id-key
        (if (= op "council.threads") "thread_id" "entry_id")

        lines
        (cond
          (contains? result "entries")
          (when (and (vector? entries) (every? #(and (map? %) (contains? % id-key)) entries))
            (let [required
                  (count (filter #(true? (get % "reply_required")) entries))

                  replies
                  (mapcat #(get % "replies") entries)]

              (concat
                [(str op
                      ": " n
                      " entries; after=" (literal after)
                      "; has_more=" (literal has_more))]
                (when (or (pos? required) (seq replies))
                  [(str "Page reply_required=True: "
                        required
                        "; replies: "
                        (if (seq replies) (reply-counts replies) "none")
                        ".")])
                (mapcat (fn [[i entry]]
                          (council-entry entry (str "['entries'][" i "]")))
                        (map-indexed vector (take 5 entries)))
                (when (> n 5)
                  [(str "… "
                        (- n 5)
                        " more entries ("
                        id-key
                        ": "
                        (str/join ", " (map #(str "#" (get % id-key)) (drop 5 entries)))
                        "); full messages and reply states: ['entries'] on this result.")])
                (when has_more
                  [(str "Next page: " op "(after=" (literal after) ") with the same filters.")]))))
          entry_id (cons op (council-entry result ""))
          (shown? error) [(str op ": error")])]

    (when (seq lines)
      (joined
        (concat
          lines
          (details result)
          [(str "Full data: field paths above start from this result; use the variable holding it. "
                "To retrieve an entry, call council.get with its displayed ID.")])))))

(defn- display-text
  [row]
  (case (get row "op")
    "read_session"
    (session-text row)

    "get_session"
    (wire/json-str (into {} (remove (comp nil? val)) row))

    ("council.publish" "council.get" "council.read" "council.threads")
    (council-text row)

    ("bash" "_bash_wait" "_bash_logs" "_bash_poll" "_bash_type" "_bash_cancel")
    (shell-text row)

    nil))

(defn reply
  "Return a display envelope for a recognized result, or the unchanged value."
  [value]
  (if-let [text (when (map? value)
                  (try (display-text (wire/->wire value)) (catch RuntimeException _ nil)))]
    {"__vis_display__" text "value" value}
    value))
