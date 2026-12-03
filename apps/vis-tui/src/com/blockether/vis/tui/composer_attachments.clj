(ns com.blockether.vis.tui.composer-attachments
  "The TUI composer's one file-staging and admission boundary.

   Every intake route hands files to [[admit-files]]. It derives metadata from the
   file itself, then judges that metadata only against the attachment contract the
   gateway advertised. No media vocabulary or byte/count fallback lives here."
  (:require [clojure.string :as str]
            [com.blockether.vis.tui.terminal-image :as terminal-image]
            [com.blockether.vis.tui.attachments :as attachments]
            [com.blockether.vis.tui.format :as fmt]
            [com.blockether.vis.tui.input :as input]
            [taoensso.telemere :as tel])
  (:import [java.io File FileInputStream]
           [java.nio.file Files OpenOption]
           [java.nio.file.attribute FileAttribute]
           [java.security MessageDigest]
           [java.util Base64]))

(set! *unchecked-math* :warn-on-boxed)

(defn- wire-value
  [m wire-key]
  (let [keyword-key
        (keyword wire-key)

        kebab-key
        (keyword (str/replace wire-key "_" "-"))]

    (cond (contains? m wire-key) (get m wire-key)
          (contains? m keyword-key) (get m keyword-key)
          (contains? m kebab-key) (get m kebab-key)
          :else nil)))

(defn- byte-limit
  [{:keys [max-file-bytes max-video-bytes max-audio-bytes]} media-type]
  (cond (attachments/audio-media-type? media-type) max-audio-bytes
        (attachments/video-media-type? media-type) max-video-bytes
        :else max-file-bytes))

(defn attachment-contract
  "Normalize the gateway capabilities response (or its attachment feature map).
   Returns nil when the gateway disables attachments or omits a required limit
   or the media types. Audio and video each need their own byte limit."
  [capabilities]
  (let [features
        (or (wire-value capabilities "features") capabilities)

        raw
        (or (wire-value features "attachments") features)

        media-types
        (wire-value raw "media_types")

        max-files
        (wire-value raw "max_files")

        max-file-bytes
        (wire-value raw "max_file_bytes")

        max-video-bytes
        (wire-value raw "max_video_bytes")

        max-audio-bytes
        (wire-value raw "max_audio_bytes")]

    (when (and (not= false (wire-value raw "enabled"))
               (seq media-types)
               (every? pos-int? [max-files max-file-bytes]))
      (let [contract {:max-files (long max-files)
                      :max-file-bytes (long max-file-bytes)
                      :max-video-bytes (when (pos-int? max-video-bytes) (long max-video-bytes))
                      :max-audio-bytes (when (pos-int? max-audio-bytes) (long max-audio-bytes))}]
        (assoc contract :media-types (into #{} (filter #(byte-limit contract %)) media-types))))))

(defn- content-id
  [^File file]
  (let [digest
        (MessageDigest/getInstance "SHA-256")

        buffer
        (byte-array 16384)]

    (with-open [in (FileInputStream. file)]
      (loop []

        (let [n (.read in buffer)]
          (when (pos? n) (.update digest buffer 0 n) (recur)))))
    (str "sha256:" (.encodeToString (.withoutPadding (Base64/getUrlEncoder)) (.digest digest)))))

(defn- rejection [^File file reason] (str (.getName file) ": " reason))

(defn- stage-file
  [contract file]
  (let [^File file (if (instance? File file) file (File. (str file)))]
    (cond (not (.isFile file)) {:rejected (rejection file "file does not exist")}
          (not (.canRead file)) {:rejected (rejection file "file is not readable")}
          :else (if-let [media-type (attachments/sniff-file-mime file)]
                  (let [size (.length file)
                        limit (byte-limit contract media-type)]

                    (cond (not (contains? (:media-types contract) media-type))
                          {:rejected (rejection file (str "gateway does not accept " media-type))}
                          (> size (long limit))
                          {:rejected (rejection file
                                                (str (fmt/format-bytes size)
                                                     " is larger than the gateway limit of "
                                                     (fmt/format-bytes limit)))}
                          :else (let [{:keys [w h]} (or (terminal-image/probe-dimensions
                                                          (.getAbsolutePath file)
                                                          media-type)
                                                        {})]
                                  {:attachment (cond-> {:id (content-id file)
                                                        :path (.getCanonicalPath file)
                                                        :filename (.getName file)
                                                        :media-type media-type
                                                        :size size}
                                                 (and w h)
                                                 (assoc :width
                                                   w :height
                                                   h))})))
                  {:rejected (rejection file "unsupported file format")}))))

(defn admit-files
  "Stage `files` into the current composer attachment vector.

   This is the single route for picker, paste and drop intake. `capabilities` is
   the gateway response or its attachment feature map; no local defaults are
   substituted. Returns `{:attachments all :added newly-staged :rejected reasons}`.
   Duplicate bytes keep one stable identity and produce actionable feedback."
  [capabilities current files]
  (let [current (vec (or current []))]
    (if-let [contract (attachment-contract capabilities)]
      (let [result (reduce (fn [{:keys [attachments] :as result} file]
                             (if (>= (long (count attachments)) (long (:max-files contract)))
                               (update result
                                       :rejected
                                       conj
                                       (rejection (if (instance? File file) file (File. (str file)))
                                                  (str "limit of "
                                                       (:max-files contract)
                                                       " attachments reached")))
                               (let [{:keys [attachment rejected]} (stage-file contract file)]
                                 (cond rejected (update result :rejected conj rejected)
                                       (some #(= (:id attachment) (:id %)) attachments)
                                       (update result
                                               :rejected
                                               conj
                                               (str (:filename attachment) ": already attached"))
                                       :else (-> result
                                                 (update :attachments conj attachment)
                                                 (update :added conj attachment))))))
                           {:attachments current :added [] :rejected []}
                           files)]
        result)
      {:attachments current
       :added []
       :rejected
       ["Attachments are unavailable because the gateway did not advertise a complete attachment contract."]})))

(defn inline-payloads
  "Read staged files into the explicit inline gateway shape.

   The filesystem path is an intake-only implementation detail and never crosses the
   submission boundary. Reading happens once per gateway attempt owner, so transport
   retries reuse the same immutable base64 payload.

   A caller may attach an existing transcript to the staged row; when present it
   crosses with the bytes as explicit metadata."
  [staged]
  (mapv (fn [{:keys [path filename media-type image-number] :as attachment}]
          (let [^File file
                (File. ^String path)

                words
                (:transcription attachment)]

            (cond-> {:filename filename
                     :media-type media-type
                     :base64 (.encodeToString (Base64/getEncoder)
                                              (java.nio.file.Files/readAllBytes (.toPath file)))}
              image-number
              (assoc :reference (input/image-reference image-number))

              (not-empty (str words))
              (assoc :transcription (str words)))))
        (or staged [])))

(defn staged-from-wire
  "Stage ONE gateway attachment (wire map with `base64`) as a composer file: the
   inverse of [[inline-payloads]]. A message that comes back from the gateway queue
   then sends the same bytes again, under its own `[IMAGE #n]` number. nil when the
   map carries no decodable payload."
  [attachment]
  (try
    (let [payload
          (str (wire-value attachment "base64"))

          payload
          (if (str/starts-with? payload "data:")
            (subs payload (inc (long (str/index-of payload ","))))
            payload)

          media-type
          (str (wire-value attachment "media_type"))

          number
          (some->> (wire-value attachment "reference")
                   str
                   (re-find #"^\[IMAGE #(\d+)\]$")
                   second
                   parse-long)

          words
          (wire-value attachment "transcription")]

      (when-not (str/blank? payload)
        (let [^File dir
              (.toFile (Files/createTempDirectory "vis-restored-" (make-array FileAttribute 0)))

              ^File file
              (File. dir
                     (.getName (File. (str (or (not-empty (str (wire-value attachment "filename")))
                                               "attachment")))))]

          ;; Exit deletes in reverse order: the file first, then its directory.
          (.deleteOnExit dir)
          (.deleteOnExit file)
          (Files/write (.toPath file)
                       (.decode (Base64/getDecoder) payload)
                       ^"[Ljava.nio.file.OpenOption;" (make-array OpenOption 0))
          (let [{:keys [w h]}
                (or (terminal-image/probe-dimensions (.getAbsolutePath file) media-type) {})]
            (cond-> {:id (content-id file)
                     :path (.getCanonicalPath file)
                     :filename (.getName file)
                     :media-type media-type
                     :size (.length file)}
              (and w h)
              (assoc :width
                w :height
                h)

              number
              (assoc :image-number number)

              (not-empty (str words))
              (assoc :transcription (str words)))))))
    (catch Throwable t
      (tel/log! {:level :warn
                 :id ::staged-from-wire-failed
                 :data {:filename (wire-value attachment "filename") :error (ex-message t)}
                 :msg "Could not stage a gateway attachment for the composer"})
      nil)))

(defn remove-attachment
  "Remove exactly the staged attachment with stable `id`, preserving order."
  [current id]
  (into [] (remove #(= id (:id %))) (or current [])))
