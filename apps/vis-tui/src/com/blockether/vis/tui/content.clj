(ns com.blockether.vis.tui.content
  "Canonical-content builders, normalization and disposable text projection.

   `com.blockether.vis.contract.content` owns the persisted and transported shapes.
   This namespace constructs those JSON-ready, snake_case values and converts final
   engine answers into them; Markdown exists only as the payload of a prose block."
  (:require [clojure.string :as str]
            [com.blockether.vis.contract.content :as content-contract]))

(defn assert-block!
  [block]
  (if (content-contract/block-valid? block)
    block
    (throw (ex-info "Invalid canonical content block"
                    {:block block :explain (content-contract/block-explain-data block)}))))

(defn block-id [] (str "block_" (java.util.UUID/randomUUID)))

(defn prose
  ([markdown] (prose (block-id) markdown))
  ([id markdown] (assert-block! {"id" (str id) "type" "prose" "markdown" (str markdown)})))

(defn speech
  ([text] (speech (block-id) text))
  ([id text] (assert-block! {"id" (str id) "type" "speech" "text" (str text)})))

(defn code
  ([text] (code (block-id) text nil))
  ([id text language]
   (assert-block! (cond-> {"id" (str id) "type" "code" "text" (str text)}
                    (some? language)
                    (assoc "language" (str language))))))

(defn reasoning
  ([text] (reasoning (block-id) text "private"))
  ([id text visibility]
   (assert-block!
     {"id" (str id) "type" "reasoning" "text" (str text) "visibility" (or visibility "private")})))

(defn error
  ([code message] (error (block-id) code message false))
  ([code message retryable?] (error (block-id) code message retryable?))
  ([id code message retryable?]
   (assert-block! {"id" (str id)
                   "type" "error"
                   "code" (str code)
                   "message" (str message)
                   "retryable" (boolean retryable?)})))

(defn notice
  ([code message] (notice (block-id) code message))
  ([id code message]
   (assert-block! {"id" (str id) "type" "notice" "code" (str code) "message" (str message)})))

(def ^:private speech-fence-pattern
  #"(?s)(?:^|\n)[ \t]*```vis-speech[ \t]*\n(.*?)(?:\n[ \t]*```)(?=\n|$)")

(defn- markdown-content
  "Turn the reserved `vis-speech` fence into a semantic speech block. The fence is
   removed from ordinary prose so visual clients never render a duplicate code
   block. Text outside the fence remains the canonical full answer."
  [markdown]
  (let [markdown
        (str markdown)

        [_ speech-text]
        (re-find speech-fence-pattern markdown)

        prose-text
        (str/trim (str/replace-first markdown speech-fence-pattern "\n"))

        spoken
        (some-> speech-text
                str/trim
                not-empty)]

    (cond-> []
      (not (str/blank? prose-text))
      (conj (prose prose-text))

      spoken
      (conj (speech spoken)))))

(defn answer-content
  "Convert the engine's final answer value into canonical blocks.
   Accepted answer values are Markdown strings, `{:answer string}`, wrapped
   canonical content vectors, and needs-input maps. Typed content vectors pass
   through after validation. A reserved `vis-speech` fence becomes a speech block."
  [answer]
  (let [answer (if (and (map? answer) (contains? answer :result)) (:result answer) answer)]
    (cond (nil? answer) []
          (and (vector? answer) (every? content-contract/block-valid? answer)) answer
          (and (map? answer)
               (vector? (:answer answer))
               (every? content-contract/block-valid? (:answer answer)))
          (:answer answer)
          (string? answer) (markdown-content answer)
          (and (map? answer) (string? (:answer answer))) (markdown-content (:answer answer))
          (and (map? answer) (string? (:answer/text answer))) (markdown-content (:answer/text
                                                                                  answer))
          :else (throw (ex-info "Final answer must be canonical content or Markdown prose"
                                {:answer-type (type answer)})))))

(defn presentation-markdown
  "Project typed presentation blocks for the screen. Keep conversation text literal."
  [blocks]
  (->> blocks
       (keep (fn [block]
               (case (get block "type")
                 "conversation"
                 (str/replace (get block "text") #"[\p{Punct}]" #(str "\\" %))

                 "visual"
                 (get block "markdown")

                 nil)))
       (str/join "\n\n")))

(defn text-projection
  "Disposable plain-text projection for search, clipboard, and error fallback."
  [blocks]
  (->> blocks
       (keep (fn [block]
               (case (get block "type")
                 ("prose" "visual")
                 (get block "markdown")

                 ("speech" "conversation" "code" "reasoning")
                 (get block "text")

                 ("error" "notice")
                 (get block "message")

                 "tool"
                 (some-> (get block "output")
                         str)

                 nil)))
       (str/join "\n\n")))
