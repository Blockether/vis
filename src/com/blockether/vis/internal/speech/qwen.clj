(ns com.blockether.vis.internal.speech.qwen
  "Qwen3-TTS-12Hz-1.7B-CustomVoice text to speech through ONNX Runtime.

     :qwen3-tts-local  Nine built-in speakers. Each speaker can read ten languages,
                       and the language of the text selects the language prompt.

   The bundle is the `cpu_int4` ONNX export of speed-brain-ai. Its graphs are:

     text_embed           text token ids to projected embeddings
     codec_embed          codec token ids to talker embeddings
     talker_cache         the talker with a KV cache: the first codebook of a frame
     code_predictor_loop  the other 15 codebooks of a frame, sampled in the graph
     residual_embed       the 16 codes of a frame to the next talker input
     tok_decoder          frames to 24 kHz audio, 1920 samples for each frame

   A voice imported from a recording uses the Base model, the `cpu_int4` export of
   onnx-community. It has its own codec_embed and residual_embed, and these graphs:

     speaker_encoder  24 kHz audio to the speaker vector of the codec prompt
     tok_encoder      one second of 24 kHz audio to 13 frames of codes

   `bin/export-qwen-base` makes its other graphs. Its text_embed and talker_cache
   are the onnx-community graphs with int8 activations, which are several times faster
   on a CPU. Its code predictor has a KV cache, so each codebook is one step of one row:

     code_predictor_step   rows and a KV cache to the logits of one codebook
     code_predictor_embed  a code of one codebook to its input row

   It uses the tokenizer and the decoder of the speaker bundle.

   The prompt and the sampling follow the reference generation of Qwen3-TTS
   (`Qwen3TTSModel.generate` in mlx-audio): the whole text goes into the prefill,
   and each later step feeds the embedded frame plus the pad embedding. The KV
   caches stay in native memory, as in [[com.blockether.vis.internal.speech.vibevoice]]."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [com.blockether.vis.contract.wire :as wire]
            [com.blockether.vis.internal.paths :as paths]
            [com.blockether.vis.internal.speech.assets :as assets]
            [com.blockether.vis.internal.speech.tts :as tts]
            [com.blockether.vis.internal.speech.vibevoice :as vv]
            [com.blockether.vis.internal.speech.voices :as voices])
  (:import [ai.onnxruntime OrtEnvironment]
           [com.blockether.vis.inference TokenIds]
           [com.blockether.vis.inference.qwen QwenAudio QwenGenerator QwenGraphs QwenPrompt QwenSampling]
           [java.io File]
           [java.util.function IntConsumer]))

(set! *warn-on-reflection* true)

(def ^:const asset-id "qwen3-tts-12hz-1.7b-customvoice-int4")

(def ^:const clone-asset-id
  "The Base model, which speaks in an imported voice."
  "qwen3-tts-12hz-1.7b-base-int4")

(def ^:const export-asset-id
  "The Vis export of the Base model: its code predictor, talker and text_embed."
  "qwen3-tts-12hz-1.7b-base-vis-export")

(def ^:const codec-vocab
  "Codec tokens of the talker head, with the control tokens above 2047."
  3072)

(def ^:const sample-rate 24000)

(def ^:const max-frames
  "The most frames of one text chunk, about 160 seconds. Generation stops here even
   without an end-of-speech token."
  2048)

(defn frame-limit
  "The most frames for the text `piece`. One character takes about one frame, and a
   Chinese character about three. A clone that never ends its speech stops here,
   not at [[max-frames]]."
  ^long [piece]
  (min (long max-frames) (+ 75 (* 6 (count (str piece))))))

(def ^:const chunk-chars
  "The longest text of one generation. A longer text is split at sentence ends, as
   the quality of one prefill drops on long text."
  300)

(def ^:const chunk-gap-seconds "Silence between two chunks of one text." 0.2)

(def ^:const default-seed
  "Noise seed of a request without one, so the same text in the same voice gives
   the same audio."
  7)

;; Catalogue

(defn asset [] (assets/entry asset-id))

(defn clone-asset [] (assets/entry clone-asset-id))

(defn export-asset [] (assets/entry export-asset-id))

(defn- imported-voice
  "The imported voice `voice-id`, or nil. An import with the name of a built-in
   speaker wins, as in pocket-tts."
  [voice-id]
  (some-> voice-id
          name
          not-empty
          voices/imported-voice))

(defn voices
  "The speakers of the bundle, from the manifest, so a surface can list them before
   the download. Then the voices imported from a recording, which the Base model
   speaks."
  []
  (let [mine
        (mapv #(select-keys % [:id :label :language :clip-text :is-imported]) (voices/imported))

        taken
        (set (map :id mine))]

    (into (vec (for [v
                     (:voices (asset))

                     :when (not (taken (name (:id v))))]

                 (select-keys v [:id :label :language :gender])))
          mine)))

(defn- known-voice? [voice-id] (boolean (some #(= (name voice-id) (name (:id %))) (voices))))

(defn- voice-assets
  "The models that `voice-id` needs: the speaker bundle, and the Base model and its
   Vis export too for an imported voice."
  [voice-id]
  (if (imported-voice voice-id) [(asset) (clone-asset) (export-asset)] [(asset)]))

;; Language

(def ^:private common-words
  "Frequent short words of each Latin-script language that Qwen3-TTS speaks."
  {"english" #{"the" "and" "is" "of" "to" "in" "that" "it" "was" "for" "with" "are" "this" "you"
               "not" "on" "they" "have" "but" "be"}
   "german" #{"der" "die" "das" "und" "ist" "nicht" "ich" "mit" "sie" "ein" "eine" "zu" "den" "auf"
              "es" "auch" "sich" "dem" "wir" "wie"}
   "french" #{"le" "la" "les" "et" "est" "une" "des" "que" "pas" "dans" "pour" "qui" "sur" "du" "au"
              "ce" "il" "elle" "nous" "avec"}
   "spanish" #{"el" "los" "las" "y" "es" "una" "del" "por" "con" "para" "se" "su" "como" "pero"
               "muy" "está" "hay" "sus" "fue" "al"}
   "italian" #{"il" "gli" "e" "è" "della" "per" "non" "con" "sono" "di" "che" "una" "nel" "anche"
               "ma" "questo" "alla" "dei" "delle" "più"}
   "portuguese" #{"o" "os" "e" "é" "uma" "do" "da" "não" "em" "para" "com" "um" "se" "mais" "como"
                  "dos" "das" "foi" "ao" "muito"}})

(defn text-language
  "The language of `text` as a Qwen3-TTS language name, or nil when the text is in
   none of its ten languages. The script decides first; for Latin script, the most
   frequent common words decide."
  [text]
  (let [s (str text)]
    (cond (re-find #"[\p{IsHiragana}\p{IsKatakana}]" s) "japanese"
          (re-find #"\p{IsHangul}" s) "korean"
          (re-find #"\p{IsHan}" s) "chinese"
          (re-find #"\p{IsCyrillic}" s) "russian"
          :else (let [words (re-seq #"\p{L}+" (str/lower-case s))
                      scores (for [[language common] common-words]
                               [language (count (filter common words))])
                      [[best top] [_ runner-up]] (sort-by (comp - second) scores)]

                  (when (and (>= (long top) 2) (> (long top) (long runner-up))) best)))))

(defn- language-id
  "The codec token of the language prompt, or nil for an automatic prompt. A Chinese
   text in a dialect speaker uses the dialect, as the reference does."
  [config voice text]
  (let [talker
        (get config "talker_config")

        language
        (text-language text)

        dialect
        (get-in talker ["spk_is_dialect" voice])]

    (if (and (= "chinese" language) (string? dialect))
      (get-in talker ["codec_language_id" dialect])
      (some->> language
               (get (get talker "codec_language_id"))))))

;; Text chunks

(defn chunks
  "`text` in pieces of at most [[chunk-chars]], split at sentence ends and line
   breaks. A sentence that is longer stays whole."
  [text]
  (let [sentences (->> (str/split (str/trim (str text)) #"(?<=[.!?…。！？])\s+|\s*\n+\s*")
                       (map str/trim)
                       (remove str/blank?))]
    (loop [remaining sentences
           current nil
           acc []]

      (if-let [s (first remaining)]
        (if (and current (> (+ (count current) 1 (count s)) (long chunk-chars)))
          (recur (rest remaining) s (conj acc current))
          (recur (rest remaining) (if current (str current " " s) s) acc))
        (cond-> acc
          current
          (conj current))))))

;; Bundle

(defn- open-bundle
  "The Qwen graphs and the tokenizer. A Base bundle uses the Vis export and shares
   the tokenizer and decoder of the speaker bundle."
  ([env dir] (open-bundle env dir dir nil))
  ([^OrtEnvironment env ^File dir ^File shared ^File exported]
   (let [graphs (QwenGraphs/open env (.toPath dir) (.toPath shared) (some-> exported .toPath))]
     (try
       (let [tokenizer (vv/open-tokenizer (io/file shared "tokenizer.json"))]
         (when vv/*opened-bytes* (swap! vv/*opened-bytes* + (.modelBytes graphs)))
         ;; The residency cache closes the session and tokenizer values of the bundle.
         (into {:graphs graphs :config (.config graphs) :tokenizer tokenizer}
               (map-indexed vector (.sessions graphs))))
       (catch Throwable e
         (try (.close graphs) (catch Throwable close-error (.addSuppressed e close-error)))
         (throw e))))))

(defn prefill-embeddings
  "The talker input of the prefill. A clone adds the transcript and codec frames of
   its reference recording."
  ([bundle ids codec] (prefill-embeddings bundle ids codec nil))
  ([{:keys [graphs config]} ids codec {:keys [text-ids steps]}]
   (QwenPrompt/prefill graphs (if (sequential? ids) (long-array ids) ids) codec
                       (long-array [(get config "tts_bos_token_id") (get config "tts_eos_token_id")
                                    (get config "tts_pad_token_id")])
                       (long-array text-ids) steps vv/*run-options*)))

(defn sample-first-code
  "Draw the first code of a frame, with control tokens blocked except end of speech."
  [^floats logits offset history eos ^longs noise]
  (QwenSampling/first logits (int offset) (int-array history) (int eos) noise))

(defn generate-frames
  "The codec frames of one chunk, up to `limit`. Calls `report` with the frame count."
  [{:keys [graphs config]} prompt limit noise report]
  (QwenGenerator/generate graphs prompt
                         (int (get-in config ["talker_config" "codec_eos_token_id"]))
                         (int limit) noise (reify IntConsumer (accept [_ n] (report n)))
                         vv/*run-options*))

(defn decode-frames
  "The samples of `frames`. The decoder hears the last frames of `context` first."
  (^floats [bundle frames] (decode-frames bundle frames nil))
  (^floats [{:keys [graphs]} frames context]
   (QwenAudio/decode graphs frames context vv/*run-options*)))

;; A recording as a prompt

(defn encode-reference
  "The codec frames of 24 kHz `samples`, one for each started 80 ms."
  [{:keys [graphs]} ^floats samples]
  (QwenAudio/encode graphs samples vv/*run-options*))

(defn reference
  "The speaker vector of a recording and, if it has a transcript, its text ids,
   codec frames and frame embeddings."
  [{:keys [graphs tokenizer] :as bundle} {:keys [clip clip-text]}]
  (let [{rate :sample-rate recorded :samples} (vv/read-wav (io/file clip))
        samples (vv/resample recorded (long rate) (long sample-rate))
        speaker (QwenAudio/speaker graphs samples vv/*run-options*)
        spoken (str/trim (str clip-text))]
    (if (str/blank? spoken)
      {:speaker speaker}
      (let [ids (vv/token-ids tokenizer (str "<|im_start|>assistant\n" spoken "<|im_end|>\n"))
            frames (encode-reference bundle samples)]
        {:speaker speaker
         :text-ids (subvec ids 3 (- (count ids) 2))
         :frames frames
         :steps (QwenPrompt/referenceSteps graphs frames vv/*run-options*)}))))

(defn- chunk-text
  [text]
  (str "<|im_start|>assistant\n" text "<|im_end|>\n<|im_start|>assistant\n"))

(defn- chunk-codec
  "The codec rows of one chunk. An imported speaker replaces the built-in speaker row."
  [{:keys [graphs config]} voice speaker text]
  (let [talker (get config "talker_config")
        language (language-id config voice text)
        tags (if language
               [(get talker "codec_think_id") (get talker "codec_think_bos_id") language
                (get talker "codec_think_eos_id")]
               [(get talker "codec_nothink_id") (get talker "codec_think_bos_id")
                (get talker "codec_think_eos_id")])
        codes (into tags [(if speaker (get talker "codec_pad_id") (get-in talker ["spk_id" voice]))
                          (get talker "codec_pad_id") (get talker "codec_bos_id")])]
    (QwenPrompt/codec graphs (long-array codes) speaker (count tags) vv/*run-options*)))

(defn speak
  "Speak `text` in `voice` with the speaker bundle in `dir`. An imported voice uses
   the installed Base model. Returns the mono samples and their rate."
  ([dir text voice] (speak dir text voice nil))
  ([dir text voice
    {:keys [seed report]
     :or {seed default-seed
          report (fn [_])}}]
   (let [imported (imported-voice voice)]
     (vv/call-loaded
       (if imported
         [:qwen-tts-clone (io/file (assets/install-dir (clone-asset)))
          #(open-bundle %1 %2 (io/file dir) (io/file (assets/install-dir (export-asset))))]
         [:qwen-tts (io/file dir) open-bundle])
       (fn [bundle]
         (let [ref (when imported (reference bundle imported))
               pieces (chunks text)
               noise (vv/noise-state seed)
               gap (float-array (long (* chunk-gap-seconds sample-rate)))
               progress
               (fn [^long i piece ^long frames]
                 ;; About one frame for each character of text.
                 (let [part (min 0.95 (/ (double frames) (max 20.0 (double (count piece)))))]
                   (report {:phase :synthesizing
                            :progress (min 99 (long (/ (* 100.0 (+ i part)) (count pieces))))})))
               speak-piece (fn [[i piece] ids]
                             (let [codec (chunk-codec bundle voice (:speaker ref) piece)]
                               (decode-frames
                                 bundle
                                 (generate-frames
                                   bundle
                                   (prefill-embeddings bundle ids codec ref)
                                   (frame-limit piece)
                                   noise
                                   #(progress i piece %))
                                 (:frames ref))))
               parts (into []
                           (comp (partition-all 8)
                                 (mapcat (fn [group]
                                           (let [prompts (into-array String (map (comp chunk-text second) group))]
                                             (mapv speak-piece group (TokenIds/batch (:tokenizer bundle) prompts))))))
                           (map-indexed vector pieces))
               joined (float-array (+ (reduce + 0 (map #(alength ^floats %) parts))
                                      (* (alength gap) (max 0 (dec (count parts))))))]

           (loop [i 0
                  at 0]

             (when (< i (count parts))
               (let [^floats part (nth parts i)
                     at (if (pos? i) (+ at (alength gap)) at)]

                 (System/arraycopy part 0 joined at (alength part))
                 (recur (inc i) (+ at (alength part))))))
           {:samples joined :sample-rate sample-rate}))))))

(defn synthesize!
  "Speak `text` and return the WAV that was written, plus the facts a player
   needs. The model is installed first when it is missing, reported as `:preparing`."
  [{:keys [text voice-id on-progress seed]}]
  (let [report
        (fn [m]
          (when on-progress (try (on-progress m) (catch Throwable _ nil))))

        spoken
        (str/trim (str text))

        voice
        (or (some-> voice-id
                    name
                    not-empty)
            (some-> (first (voices))
                    :id
                    name))]

    (when (str/blank? spoken)
      (throw (ex-info "Nothing to speak" {:type :speech-tts/blank-text :family :qwen})))
    (when-not (known-voice? voice)
      (throw (ex-info (str "No Qwen3-TTS voice named " (wire/json-str voice-id))
                      {:type :speech-tts/unknown-voice
                       :family :qwen
                       :voice-id voice-id
                       :known (mapv #(name (:id %)) (voices))})))
    (let [dir
          (assets/ensure! (asset) #(report (assoc % :phase :preparing)))

          _
          (when (imported-voice voice)
            (doseq [entry [(clone-asset) (export-asset)]]
              (assets/ensure! entry #(report (assoc % :phase :preparing)))))

          _
          (report {:phase :synthesizing :progress 0})

          {:keys [^floats samples sample-rate]}
          (speak dir spoken voice {:seed (or seed default-seed) :report report})

          out
          (File/createTempFile "vis-speech-" ".wav" (paths/temp-dir))]

      (vv/write-wav! out samples sample-rate)
      {:audio-path (str out)
       :media-type "audio/wav"
       :sample-rate sample-rate
       :duration-ms (long (* 1000.0 (/ (alength samples) (double sample-rate))))})))

;; Samples - one English sentence in each voice, spoken on this machine

(defn- spoken-sample
  "Where this machine keeps the sample of `voice-id`. The name of an imported voice
   carries a digest of its recording and transcript, so an import again under the
   same name gets a new sample."
  ^File [voice-id]
  (let [stem (if-let [{:keys [clip clip-text]} (imported-voice voice-id)]
               (let [f (io/file clip)]
                 (str "imported-" (name voice-id)
                      "-" (Integer/toHexString (hash [(.length f) (.lastModified f) clip-text]))))
               (name voice-id))]
    (io/file (assets/models-root) "qwen3-tts-samples-spoken" (str stem ".wav"))))

(defn- installed-for? [voice-id] (every? assets/installed? (voice-assets voice-id)))

(defn- sample-on-disk
  [voice-id]
  (let [f (spoken-sample voice-id)]
    (when (.isFile f) {:audio-path (str f) :media-type "audio/wav"})))

(defn voice-sample
  "The sample of `voice-id`, without making one: `{:audio-path …}` on disk,
   `{:is-preparable true}` when the installed model can speak it, or nil."
  [voice-id]
  (when (known-voice? voice-id)
    (or (sample-on-disk voice-id) (when (installed-for? voice-id) {:is-preparable true}))))

(defn prepare-voice-sample!
  "Speak the shared sample sentence in `voice-id` with the installed model and keep
   the file. Never downloads the model."
  [voice-id]
  (when-not (known-voice? voice-id)
    (throw (ex-info (str "No Qwen3-TTS voice named " (wire/json-str voice-id))
                    {:type :speech-tts/unknown-voice :family :qwen :voice-id voice-id})))
  (or (sample-on-disk voice-id)
      (when (installed-for? voice-id)
        (let [{:keys [^floats samples sample-rate]}
              (speak (assets/install-dir (asset)) tts/sample-text (name voice-id))

              out
              (spoken-sample voice-id)

              part
              (io/file (str out ".part"))]

          (io/make-parents out)
          (vv/write-wav! part (vv/level samples) (long sample-rate))
          (when-not (.renameTo part out) (io/copy part out) (.delete part))
          (sample-on-disk voice-id)))
      (throw (ex-info (str "No sample for " (name voice-id) " without the Qwen3-TTS model.")
                      {:type :speech-tts/sample-unavailable :family :qwen :voice-id voice-id}))))

(def descriptor
  {:id :qwen3-tts-local
   :label "Qwen3-TTS (local)"
   :synthesize synthesize!
   :voices voices
   :model-state #(tts/model-state-of [(asset)])
   :start-download #(tts/start-downloads! [(asset)])
   :voice-model-state #(tts/model-state-of (voice-assets %))
   :start-voice-download (fn [{:keys [voice-id]}]
                           (tts/start-downloads! (voice-assets voice-id)))
   :import-voice voices/import!
   :update-voice voices/update!
   :forget-voice voices/forget!
   :voice-sample voice-sample
   :prepare-voice-sample prepare-voice-sample!})
