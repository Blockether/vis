(ns com.blockether.vis.tui.attachments
  "Sniff local files and render attachment chips. The gateway owns storage and provider policy."
  (:require [charred.api :as json]
            [clojure.string :as str]
            [com.blockether.vis.contract.document :as contract]
            [com.blockether.vis.tui.format :as fmt]
            [com.blockether.vis.tui.paths :as paths])
  (:import [java.io ByteArrayInputStream File RandomAccessFile]
           [java.nio.charset StandardCharsets]
           [java.util.zip ZipFile ZipInputStream]))

(def ^:private sniff-bytes
  "Bytes read from the file head for MIME sniffing (pi parity: enough for
   the PNG chunk walk that rejects animated PNGs)."
  4100)

;; Magic-byte MIME sniffing (pi utils/mime.ts parity)

(defn- u8 ^long [^bytes b ^long i] (bit-and (long (aget b i)) 0xff))

(defn- u16-le ^long [^bytes b ^long i] (+ (u8 b i) (bit-shift-left (u8 b (inc i)) 8)))

(defn- u32-le
  ^long [^bytes b ^long i]
  (+ (u8 b i)
     (bit-shift-left (u8 b (+ i 1)) 8)
     (bit-shift-left (u8 b (+ i 2)) 16)
     (bit-shift-left (u8 b (+ i 3)) 24)))

(defn- u32-be
  ^long [^bytes b ^long i]
  (+ (bit-shift-left (u8 b i) 24)
     (bit-shift-left (u8 b (+ i 1)) 16)
     (bit-shift-left (u8 b (+ i 2)) 8)
     (u8 b (+ i 3))))

(defn- bytes-at?
  [^bytes b ^long offset sig]
  (let [n (count sig)]
    (and (>= (alength b) (+ offset n))
         (every? (fn [^long i]
                   (= (long (nth sig i)) (u8 b (+ offset i))))
                 (range n)))))

(defn- ascii-at?
  [^bytes b ^long offset ^String s]
  (bytes-at? b offset (map long (.getBytes s "US-ASCII"))))

(def ^:private png-signature [0x89 0x50 0x4e 0x47 0x0d 0x0a 0x1a 0x0a])

(defn- png?
  [^bytes b]
  (and (>= (alength b) 16) (= 13 (u32-be b (count png-signature))) (ascii-at? b 12 "IHDR")))

(defn- animated-png?
  "True when an `acTL` chunk appears before the first `IDAT` — the APNG
   marker. Providers reject animated inputs; pi skips them too."
  [^bytes b]
  (loop [offset (long (count png-signature))]
    (if (> (+ offset 8) (alength b))
      false
      (let [chunk-length (u32-be b offset)
            type-offset (+ offset 4)]

        (cond (ascii-at? b type-offset "acTL") true
              (ascii-at? b type-offset "IDAT") false
              :else (let [next-offset (+ offset 8 chunk-length 4)]
                      (if (or (<= next-offset offset) (> next-offset (alength b)))
                        false
                        (recur next-offset))))))))

(defn- bmp?
  [^bytes b]
  (and (>= (alength b) 30)
       (let [declared-size
             (u32-le b 2)

             pixel-data-offset
             (u32-le b 10)

             dib-header-size
             (u32-le b 14)]

         (and (or (zero? declared-size) (>= declared-size 26))
              (>= pixel-data-offset (+ 14 dib-header-size))
              (or (zero? declared-size) (< pixel-data-offset declared-size))
              (let [[planes bpp] (cond (= dib-header-size 12) [(u16-le b 22) (u16-le b 24)]
                                       (<= 40 dib-header-size 124) [(u16-le b 26) (u16-le b 28)]
                                       :else [nil nil])]
                (and (= 1 planes) (contains? #{1 4 8 16 24 32} bpp)))))))

(defn- svg-markup?
  "True when the head reads as an SVG document: an XML/comment/doctype prolog or
   the root tag itself, followed by an `<svg` element. Text sniffing, not magic
   bytes -- SVG has none."
  [^bytes b]
  (let [head
        (str/lower-case (String. b 0 (int (min (alength b) 4096)) StandardCharsets/UTF_8))

        start
        (str/triml (str/replace head "\ufeff" ""))]

    (and (str/starts-with? start "<") (str/includes? head "<svg"))))

(defn- brand-at
  "The 4-char ASCII box brand at `off`, lower-cased, or nil when the head is
   too short."
  [^bytes b ^long off]
  (when (>= (alength b) (+ off 4))
    (str/lower-case (String. b (int off) 4 StandardCharsets/US_ASCII))))

(def ^:private heif-brands
  "`ftyp` brands of a HEIF picture that the imaging decoder reads: HEVC, AV1
   (AVIF), H.264 and JPEG still and sequence brands, the uncompressed `unif`
   brand, and the generic MIAF ones that many encoders put first. Mirrors
   `HEIF_BRANDS` in the imaging cdylib, so the sniff and the decoder agree on
   the same bytes."
  #{"heic" "heix" "heim" "heis" "hevc" "hevx" "mif1" "msf1" "avif" "avis" "avci" "avcs" "jpeg"
    "unif"})

(def ^:private hevc-brands
  "The [[heif-brands]] that name the HEVC codec. A file with one of these as its
   major brand is `image/heic`."
  #{"heic" "heix" "heim" "heis" "hevc" "hevx"})

(def ^:private avif-brands
  "The [[heif-brands]] that name the AV1 codec: an AVIF still or sequence."
  #{"avif" "avis"})

(defn- heif-media-type
  "\"image/heic\", \"image/avif\" or \"image/heif\" when the head is a HEIF
   container, else nil. A [[heif-brands]] brand can be the major brand or any
   compatible brand. An HEVC major brand (an iPhone photo, a camera `.HIF` file)
   is `image/heic`. An AV1 major brand, or a generic major brand with an AV1
   compatible brand, is `image/avif`. Any other HEIF file is `image/heif`."
  [^bytes b]
  (when (and (>= (alength b) 16) (ascii-at? b 4 "ftyp"))
    (let [major
          (brand-at b 8)

          box-size
          (bit-or (bit-shift-left (u8 b 0) 24)
                  (bit-shift-left (u8 b 1) 16)
                  (bit-shift-left (u8 b 2) 8)
                  (u8 b 3))

          end
          (min (alength b) (max 16 box-size))

          brands
          (cons major (map #(brand-at b %) (range 16 (- end 3) 4)))]

      (when (some heif-brands brands)
        (cond (contains? hevc-brands major) "image/heic"
              (some avif-brands brands) "image/avif"
              :else "image/heif")))))

(defn detect-image-mime
  "Sniff a supported image MIME type from the leading bytes of a file.
   Returns \"image/png\" | \"image/jpeg\" | \"image/gif\" | \"image/webp\" |
   \"image/bmp\" | \"image/heic\" | \"image/heif\" | \"image/avif\" |
   \"image/svg+xml\", or nil when the bytes are not a supported still image.
   Animated PNGs and JPEG-LS return nil."
  [^bytes b]
  (cond (bytes-at? b 0 [0xff 0xd8 0xff]) (when-not (and (>= (alength b) 4) (= 0xf7 (u8 b 3)))
                                           "image/jpeg")
        (bytes-at? b 0 png-signature) (when (and (png? b) (not (animated-png? b))) "image/png")
        (ascii-at? b 0 "GIF8") "image/gif"
        (and (ascii-at? b 0 "RIFF") (ascii-at? b 8 "WEBP")) "image/webp"
        (and (ascii-at? b 0 "BM") (bmp? b)) "image/bmp"
        (heif-media-type b) (heif-media-type b)
        (svg-markup? b) "image/svg+xml"
        :else nil))

(def ^:private still-image-brands
  "ISO-BMFF major brands that are a STILL PICTURE, not a clip. HEIF/AVIF share
   MP4's `ftyp` container header, so an iPhone photo looks exactly like a video
   to a naive `ftyp` check and would be pushed down the decode path as one.
   Mirrors `TerminalImage/STILL_IMAGE_BRANDS` in the Lanterna fork so the
   terminal and the engine classify the same bytes identically."
  #{"heic" "heix" "heim" "heis" "hevc" "hevx" "mif1" "msf1" "avif" "avis"})

(def audio-brands
  "ISO-BMFF major brands that are a RECORDING, not a clip. A voice memo is an
   `.m4a` -- the very container an MP4 uses -- so a naive `ftyp` check files it
   as a video, and the send-time gate then tries to sample frames out of a file
   that has none."
  #{"m4a " "m4b " "m4p " "m4r " "f4a " "f4b " "aac "})

(defn detect-video-mime
  "Sniff a supported video MIME type from the leading bytes of a file.
   Returns \"video/mp4\" | \"video/quicktime\", or nil.

   ISO-BMFF only (`ftyp` at offset 4); the major brand at offset 8 decides.
   `qt  ` is QuickTime, a [[still-image-brands]] brand is a PHOTO and an
   [[audio-brands]] brand is a RECORDING (both nil, never a clip), anything
   else is MP4."
  [^bytes b]
  (when (and (>= (alength b) 12) (ascii-at? b 4 "ftyp"))
    (let [brand (brand-at b 8)]
      (when-not (or (contains? still-image-brands brand) (contains? audio-brands brand))
        (if (= "qt  " brand) "video/quicktime" "video/mp4")))))

(def video-media-types
  "Video containers vis stores. No wire takes any of them verbatim: a clip is
   transcoded to an animated GIF at SEND time (see [[wire-verdict]]), which is
   why storing one is safe even though sending the container never is."
  #{"video/mp4" "video/quicktime"})

(defn live-artifact?
  "True for the canonical recorded LiveView media type, not a filename guess."
  [artifact]
  (= "application/vnd.vis.live+ndjson"
     (some-> (:media-type artifact)
             (str/split #";" 2)
             first
             str/trim
             str/lower-case)))

(defn mcp-app-artifact?
  "True for the media type of an MCP App that a tool call opened. The terminal
   cannot host its view, so the browser opens it."
  [artifact]
  (= "application/vnd.vis.mcp-app+json"
     (some-> (:media-type artifact)
             (str/split #";" 2)
             first
             str/trim
             str/lower-case)))

(defn reference-artifact?
  "True when artifact row `artifact` names a file on the gateway machine and not bytes in
   the session database: its descriptor has `storage` reference (#450). The bytes route
   streams such a file from disk, so a client never reads it whole into memory."
  [artifact]
  (= "reference" (:storage artifact)))

(defn video-media-type?
  "True when `media-type` is one of [[video-media-types]]."
  [media-type]
  (contains? video-media-types (str/lower-case (str/trim (str media-type)))))

(defn- adts-aac?
  "True when the head is a raw ADTS AAC frame (`.aac`, and what an Android
   recorder writes when it is not wrapping the stream in a container).

   The 12-bit `0xFFF` syncword with the MPEG LAYER bits zero. An MP3 frame shares
   the first 11 bits of that syncword, and its layer bits are never zero -- which
   is the only thing that separates the two before a decoder is involved."
  [^bytes b]
  (and (>= (alength b) 2) (= 0xff (u8 b 0)) (= 0xf0 (bit-and (u8 b 1) 0xf6))))

(defn detect-audio-mime
  "Sniff a supported audio MIME type from the leading bytes of a file.
   Returns \"audio/mpeg\" | \"audio/aac\" | \"audio/mp4\" | \"audio/wav\" |
   \"audio/aiff\" | \"audio/x-caf\" | \"audio/amr\" | \"audio/ogg\" |
   \"audio/flac\", or nil.

   Magic bytes only, like every other sniff here: an extension is a CLAIM, and
   a phone that hands the webview a `.m4a` with no MIME type at all is the
   normal case rather than the odd one. The four beyond the obvious ones are all
   RECORDERS rather than music: `caf` and `aiff` are what an iPhone writes,
   `amr` and bare `aac` what an Android one does."
  [^bytes b]
  (cond (ascii-at? b 0 "ID3") "audio/mpeg"
        (adts-aac? b) "audio/aac"
        (and (>= (alength b) 2) (= 0xff (u8 b 0)) (= 0xe0 (bit-and (u8 b 1) 0xe0))) "audio/mpeg"
        (and (ascii-at? b 0 "RIFF") (ascii-at? b 8 "WAVE")) "audio/wav"
        (and (ascii-at? b 0 "FORM") (or (ascii-at? b 8 "AIFF") (ascii-at? b 8 "AIFC"))) "audio/aiff"
        (ascii-at? b 0 "caff") "audio/x-caf"
        (ascii-at? b 0 "#!AMR") "audio/amr"
        (ascii-at? b 0 "OggS") "audio/ogg"
        (ascii-at? b 0 "fLaC") "audio/flac"
        (and (ascii-at? b 4 "ftyp") (contains? audio-brands (brand-at b 8))) "audio/mp4"
        :else nil))

(def audio-media-types
  "Audio containers vis stores. No wire carries any of them: a recording is not
   pixels, so it is kept for the HUMAN and the model is TOLD the file is there
   ([[model-blind-media-type?]]) instead of being handed bytes it cannot hear."
  #{"audio/mpeg" "audio/aac" "audio/mp4" "audio/wav" "audio/aiff" "audio/x-caf" "audio/amr"
    "audio/ogg" "audio/flac"})

(defn audio-media-type?
  "True when `media-type` is one of [[audio-media-types]]."
  [media-type]
  (contains? audio-media-types (str/lower-case (str/trim (str media-type)))))

(def document-media-types
  "The one vocabulary for documents stored for the human and named to the model."
  {:pdf "application/pdf"
   :html "text/html"
   :xhtml "application/xhtml+xml"
   :jsonl "application/x-ndjson"
   :docx "application/vnd.openxmlformats-officedocument.wordprocessingml.document"})

(def gzip-media-types
  "MIME spellings file providers use for a gzip stream. Intake sniffs and stores
   the canonical `application/gzip`; the legacy spelling remains an accepted claim
   because Android document providers still return it."
  #{"application/gzip" "application/x-gzip"})

(defn gzip-media-type?
  "True when `media-type` names a gzip stream from [[gzip-media-types]]."
  [media-type]
  (contains? gzip-media-types (str/lower-case (str/trim (str media-type)))))

(def zip-media-types
  "MIME spellings file providers use for a ZIP archive. Intake sniffs and stores
   the canonical `application/zip`. Windows browsers name a `.zip` file
   `application/x-zip-compressed`, so the aliases remain accepted claims."
  #{"application/zip" "application/x-zip-compressed" "application/x-zip"})

(defn zip-media-type?
  "True when `media-type` names a ZIP archive from [[zip-media-types]]."
  [media-type]
  (contains? zip-media-types (str/lower-case (str/trim (str media-type)))))

(def ^:private archive-extensions
  "Filename endings of archives that a person unpacks or keeps, never views."
  #"(?i)\.(zip|gz|tgz|tar|7z|rar|bz2|tbz2|xz|txz|zst)$")

(def ^:private archive-media-types
  "Archive media types beside [[zip-media-types]] and [[gzip-media-types]]."
  #{"application/x-tar" "application/x-7z-compressed" "application/vnd.rar"
    "application/x-rar-compressed" "application/x-bzip2" "application/x-xz" "application/zstd"})

(defn file-manager-artifact?
  "True when a file belongs in the file manager, not in a viewer: an archive, or
   bytes with no known type. On macOS, `open` unpacks a ZIP silently in its own
   folder, so the person never sees the result."
  [media-type filename]
  (let [mt (-> (str media-type)
               (str/split #";")
               first
               str/trim
               str/lower-case)]
    (boolean (or (zip-media-type? mt)
                 (gzip-media-type? mt)
                 (contains? archive-media-types mt)
                 (= "application/octet-stream" mt)
                 (re-find archive-extensions (str filename))))))

(defn detect-document-mime
  "Sniff a PDF, HTML or XHTML document from its bytes, never its extension."
  [^bytes b]
  (if (ascii-at? b 0 "%PDF-")
    (:pdf document-media-types)
    (let [head
          (str/lower-case (String. b 0 (int (min (alength b) 4096)) StandardCharsets/UTF_8))

          start
          (str/triml (str/replace head "﻿" ""))]

      (cond (and (re-find #"(?s)^(?:<\?xml[^>]*>\s*)?<html(?:\s|>)" start)
                 (str/includes? start "http://www.w3.org/1999/xhtml"))
            (:xhtml document-media-types)
            (re-find #"(?s)^(?:<!doctype\s+html[^>]*>\s*)?<html(?:\s|>)" start)
            (:html document-media-types)
            :else nil))))

(defn detect-gzip-mime
  "Sniff the RFC 1952 magic bytes and return the canonical gzip media type."
  [^bytes b]
  (when (bytes-at? b 0 [0x1f 0x8b]) "application/gzip"))

(defn detect-zip-mime
  "Sniff the ZIP local-file or empty-archive signature and return the canonical
   ZIP media type. Ask it after [[detect-docx-mime]]: a Word document is a ZIP too."
  [^bytes b]
  (when (or (bytes-at? b 0 [0x50 0x4b 0x03 0x04]) (bytes-at? b 0 [0x50 0x4b 0x05 0x06]))
    "application/zip"))

(defn detect-jsonl-mime
  "Recognize a complete leading JSON object in a bounded file head. The remainder
   may be truncated by sniffing; original log bytes are stored without parsing."
  [^bytes b]
  (let [head
        (String. b 0 (int (min (alength b) 4096)) StandardCharsets/UTF_8)

        newline
        (.indexOf head "\n")]

    (when (not (neg? newline))
      (let [line (str/trim (str/replace (.substring head 0 newline) "\uFEFF" ""))]
        (when (and (str/starts-with? line "{") (str/ends-with? line "}"))
          (try (when (map? (json/read-json line)) "application/x-ndjson")
               (catch Exception _ nil)))))))

(def ^:private docx-main-content-type
  "The content type that the package registry gives the main part of a Word
   document. A macro-enabled document, a template and a spreadsheet each have a
   different one."
  "application/vnd.openxmlformats-officedocument.wordprocessingml.document.main+xml")

(defn- docx-registry?
  "True when the bytes of a `[Content_Types].xml` registry name a Word document."
  [^bytes registry]
  (str/includes? (String. registry StandardCharsets/UTF_8) docx-main-content-type))

(defn detect-docx-mime
  "Sniff a Word document: a ZIP package whose `[Content_Types].xml` registry
   names [[docx-main-content-type]]. The filename and the claimed type are never
   asked. A truncated or unrelated archive returns nil."
  [^bytes b]
  (when (bytes-at? b 0 [0x50 0x4b 0x03 0x04])
    (try (with-open [zip (ZipInputStream. (ByteArrayInputStream. b))]
           (loop [entry (.getNextEntry zip)]
             (when entry
               (if (= "[Content_Types].xml" (.getName entry))
                 (when (docx-registry? (.readNBytes zip 65536)) (:docx document-media-types))
                 (recur (.getNextEntry zip))))))
         (catch Exception _ nil))))

(defn- detect-docx-file
  "Sniff a Word document on disk through the ZIP central directory. The registry
   can be at any position in the archive, also past the sniffed file head."
  [^File f ^bytes head]
  (when (bytes-at? head 0 [0x50 0x4b 0x03 0x04])
    (try (with-open [zip (ZipFile. f)]
           (when-let [entry (.getEntry zip "[Content_Types].xml")]
             (with-open [in (.getInputStream zip entry)]
               (when (docx-registry? (.readNBytes in 65536)) (:docx document-media-types)))))
         (catch Exception _ nil))))

(defn detect-media-mime
  "The sniffed type of anything vis can attach: [[detect-image-mime]] first,
   then audio, video, document, Word document, gzip and ZIP detection. Stills win
   the ISO-BMFF tie deliberately; recordings are asked about before clips for the
   same reason."
  [^bytes b]
  (or (detect-image-mime b)
      (detect-audio-mime b)
      (detect-video-mime b)
      (detect-document-mime b)
      (detect-docx-mime b)
      (detect-gzip-mime b)
      (detect-zip-mime b)
      (detect-jsonl-mime b)))

(defn sniff-file-mime
  "Read a file head and return its sniffed attachment media type. nil on any
   read failure or unsupported bytes; a caller never needs to trust an extension."
  [^File f]
  (try (with-open [raf (RandomAccessFile. f "r")]
         (let [n (int (min (.length raf) (long sniff-bytes)))
               buf (byte-array n)]

           (.readFully raf buf)
           ;; The registry of a Word document can be past this head: ask the file first.
           (or (detect-docx-file f buf) (detect-media-mime buf))))
       (catch Throwable _ nil)))

;; Path-candidate extraction

(def ^:private media-extension-pattern
  "Cheap pre-filter before any filesystem access: only tokens that END in
   an image, video or audio extension are stat'd. The magic-byte sniff still
   owns the final verdict."
  #"(?i)\.(png|jpe?g|gif|webp|bmp|heic|heif|hif|avif|svg|mp4|m4v|mov|mp3|m4a|m4b|wav|ogg|oga|opus|flac|aac|aif|aiff|aifc|caf|amr)$")

(def ^:private media-extension-present-pattern
  "Whole-text fast path: a single unanchored scan that answers \"could this
   message mention ANY image, video or audio file at all?\". When it misses we skip
   tokenization + per-token filtering entirely -- turning a large paste (a
   90KB log, thousands of tokens) from a ~10ms multi-regex walk into one
   ~0.3ms linear scan. Deliberately looser than [[media-extension-pattern]]
   (no end anchor): a hit only means \"keep looking\", the anchored per-token
   pattern and the magic-byte sniff still own the real verdict, so the
   loose match can never let a non-media file through."
  #"(?i)\.(?:png|jpe?g|gif|webp|bmp|heic|heif|hif|avif|svg|mp4|m4v|mov|mp3|m4a|m4b|wav|ogg|oga|opus|flac|aac|aif|aiff|aifc|caf|amr)")

(def ^:private quoted-span-pattern
  "Single- or double-quoted spans — several terminals quote dropped paths
   that contain spaces."
  #"'([^']+)'|\"([^\"]+)\"")

(def ^:private escaped-token-pattern
  "Whitespace-delimited token honoring backslash escapes — the macOS
   Terminal/iTerm drop shape (`/Users/x/My\\ Shot.png`)."
  #"(?:[^\s\\]|\\.)+")

(defn- unescape-token [token] (str/replace token #"\\(.)" "$1"))

(defn- strip-file-url
  "`file://` URLs (some apps drop those) → percent-decoded plain path."
  [s]
  (if (str/starts-with? s "file://")
    (try (.getPath (java.net.URI. s)) (catch Throwable _ (subs s (count "file://"))))
    s))

(defn- strip-edge-punct
  "Drop sentence / enclosure punctuation clinging to an UNQUOTED path token:
   trailing `.,;:!?` and closing `)]}>'\"`, plus a matching LEADING opener
   `([{<'\"`. Prose routinely wraps or trails a pasted path (`(foo.png)`,
   `foo.png.`); without this the end-anchored extension match in
   `resolve-candidate` misses and the image never attaches / never reaches the
   vision model. Quoted spans are verbatim and skip this."
  [^String s]
  (-> s
      (str/replace #"^[(\[{<'\"]+" "")
      (str/replace #"[.,;:!?)\]}>'\"]+$" "")))

(def ^:private media-path-token-pattern
  "One media-shaped PATH token as it appears IN prose: a quoted span or a
   whitespace-delimited token ending in an image, video or audio extension.
   Non-capturing throughout so `str/replace` hands the matcher fn a plain
   string."
  #"(?i)(?:\"[^\"]*\.(?:png|jpe?g|gif|webp|bmp|heic|heif|hif|avif|mp4|m4v|mov|mp3|m4a|m4b|wav|ogg|oga|opus|flac|aac|aif|aiff|aifc|caf|amr)\"|'[^']*\.(?:png|jpe?g|gif|webp|bmp|heic|heif|hif|avif|mp4|m4v|mov|mp3|m4a|m4b|wav|ogg|oga|opus|flac|aac|aif|aiff|aifc|caf|amr)'|\S+\.(?:png|jpe?g|gif|webp|bmp|heic|heif|hif|avif|mp4|m4v|mov|mp3|m4a|m4b|wav|ogg|oga|opus|flac|aac|aif|aiff|aifc|caf|amr))")

(defn- path-candidates
  "Raw path-shaped candidates from user text, drop-pattern aware:
   quoted spans first (verbatim content), then escape-honoring tokens —
   each also yielding an edge-punctuation-trimmed variant so a path
   followed by sentence punctuation still resolves. Order preserved;
   duplicates collapse later on the canonical path."
  [text]
  (concat (keep (fn [[_ single double*]]
                  (or single double*))
                (re-seq quoted-span-pattern text))
          (mapcat (fn [tok]
                    (let [tok
                          (unescape-token tok)

                          trimmed
                          (strip-edge-punct tok)]

                      (if (= tok trimmed) [tok] [tok trimmed])))
                  (re-seq escaped-token-pattern text))))

(defn- resolve-candidate
  "Candidate string → existing readable regular `File` with an image
   extension, or nil. Relative candidates resolve against
   `workspace-root` (falling back to cwd)."
  ^File [candidate workspace-root]
  (let [^String s (-> candidate
                      str/trim
                      strip-file-url
                      paths/expand-home)]
    (when (and (seq s) (re-find media-extension-pattern s))
      (let [f (File. s)
            f (if (.isAbsolute f)
                f
                (File. (str (or workspace-root (System/getProperty "user.dir"))) s))]

        (when (and (.isFile f) (.canRead f)) f)))))

;; Collection

(defn- resolved-media-files
  "Ordered, de-duped `[canonical-path File]` pairs for every path-shaped
   token in `text` that resolves to a readable image- or video-extension file.
   The magic-byte sniff still owns the final verdict downstream.

   Fast path: if the whole message contains no media-extension substring
   at all we return `[]` after a single linear scan, skipping the
   tokenization + per-candidate filesystem work that dominates the cost on
   large non-media pastes (the common case on every turn)."
  [text workspace-root]
  (let [s (str text)]
    (if-not (re-find media-extension-present-pattern s)
      []
      (into []
            (comp (keep #(resolve-candidate % workspace-root))
                  (map (fn [^File f]
                         [(.getCanonicalPath f) f]))
                  (distinct))
            (path-candidates s)))))

(defn scan-image-descriptors
  "Resolve every image the user text points at, WITHOUT loading pixel bytes.
   Returns `[{:path :media-type :size :size-label :filename}]` for files whose
   magic bytes sniff to a supported still image — ordered, de-duped. Cheap
   enough to run on every paste (only a small file-head read per candidate).
   Never throws."
  ([text] (scan-image-descriptors text {}))
  ([text {:keys [workspace-root]}]
   (if (str/blank? (str text))
     []
     (into []
           (keep (fn [[_canonical ^File f]]
                   (try (when-let [mime (sniff-file-mime f)]
                          {:path (.getAbsolutePath f)
                           :media-type mime
                           :size (.length f)
                           :size-label (fmt/format-bytes (.length f))
                           :filename (.getName f)})
                        (catch Throwable _ nil))))
           (resolved-media-files text workspace-root)))))

(defn text->inline-chips
  "`text` with every image-shaped PATH token replaced by a short `name.png`
   chip, and NOTHING else touched — line breaks, indentation and the prose around
   each path all survive.

   Pure string work: no filesystem access, no pixel bytes, so it is safe on a
   paint path and on text whose files have since been deleted. Use it wherever a
   user message is DISPLAYED (transcript bubble, notification body); the original
   text is never mutated, so re-send/edit still ships the path that re-attaches
   the picture."
  [text]
  (let [s (str (or text ""))]
    (if-not (re-find media-extension-present-pattern s)
      s
      (str/replace s
                   media-path-token-pattern
                   (fn [m]
                     (let [clean (-> (str m)
                                     (str/replace #"^[\"'(\[{<]+" "")
                                     (str/replace #"[\"')\]}>.,;:!?]+$" "")
                                     unescape-token
                                     strip-file-url)
                           base (last (str/split clean #"[/\\\\]"))]

                       (if (str/blank? (str base)) clean base)))))))

(defn text->chip-preview
  "One-line, path-free rendering of ONE user message for compact previews
   (queue rows, tab titles, notifications).

   Every image-shaped path token collapses to a short `name.png` chip (see
   `text->inline-chips`), the prose around it survives, and whitespace collapses
   to single spaces. Pure string work — no filesystem access, no pixel bytes — so
   it is safe on a paint path and on text whose files have since been deleted.
   That is the whole point: a queued message authored by dropping a screenshot
   used to render as a raw `/var/folders/…/clipboard-….png`, which tells the user
   nothing about what they queued.

   Returns nil when the message is nothing but images — the caller should paint
   attachment chips alone rather than an empty row. The ORIGINAL text is never
   mutated; callers keep it for re-send/edit so the paths still re-attach."
  [text]
  (not-empty (str/trim (str/replace (text->inline-chips text) #"\s+" " "))))

(def audiences
  "The CLOSED vocabulary of an attachment's AUDIENCE — who the artifact is for:

     * `\"both\"` (the default) paints it for the human AND sends the image to
       the model.
     * `\"user\"`  paints it for the human and keeps the bytes off the wire.
     * `\"model\"` sends it to the model and paints nothing for the human.

   One word, three routes; there is no fourth and no second copy of this table."
  (set (get-in (contract/schema-document "gateway") ["$defs" "attachment_audience" "enum"])))

(defn normalize-audience
  "Use the gateway audience as sent. Only a missing value gets the schema default."
  [value]
  (cond (nil? value) (get-in (contract/schema-document "gateway")
                             ["$defs" "attachment_audience" "default"])
        (contains? audiences value) value
        :else (throw (ex-info "Unknown attachment audience." {:audience value}))))
