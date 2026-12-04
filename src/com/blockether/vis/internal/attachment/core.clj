(ns com.blockether.vis.internal.attachment.core
  "User-message image, video, audio, document, gzip and ZIP attachments.

   Dropping a file onto the terminal pastes its PATH into the input (the
   terminal's drop behavior — same mechanism pi relies on). At turn start
   the engine scans the user message for path-shaped tokens that resolve
   to real image files, reads them, and attaches them to the initial user
   message as multimodal content blocks. Channel-neutral: every channel
   gets the same behavior because the scan runs in the engine,
   not the channel.

   What a file IS is sniffed from magic bytes (pi-parity: jpeg / non-animated
   png / gif / webp / bmp, plus MP4/QuickTime clips, mp3/m4a/wav/ogg/flac
   recordings, PDF/HTML/Word documents, gzip streams and ZIP archives) or, for SVG, from the
   markup head. Markdown uploads use a filename or MIME hint plus UTF-8 validation;
   an extension alone never blesses a payload. A container the model cannot consume
   is kept for the HUMAN and NAMED to the model ([[model-blind-media-type?]]).

   Storing and SENDING are deliberately separate concerns:

     * STORE — the original bytes under their sniffed container, nothing
       converted, nothing downscaled, nothing re-compressed. What the user
       supplied is what the session keeps, and a file over `max-image-bytes`
       is skipped with a reason the prompt assembler surfaces.
     * SEND — [[wire-image]] is the one gate every image crosses on its way to
       a provider: it decodes the payload to prove it is pixels, re-containers
       what no wire accepts (BMP/HEIC/HEIF/AVIF/SVG -> PNG via `image-convert`, on
       `com.blockether/imaging`, so it behaves identically in the native image)
       and REFUSES what it cannot turn into a picture.

   The split is what makes a bad attachment survivable. Attachments replay on
   every later turn, so a row blessed once on the way IN is shipped forever —
   one corrupt PNG that way is a permanent provider 400. Judged on the way OUT,
   the same row is simply dropped and the session keeps working."
  (:require [charred.api :as json]
            [clojure.string :as str]
            [com.blockether.vis.contract.wire :as wire]
            [com.blockether.vis.contract.document :as contract]
            [com.blockether.vis.internal.format :as fmt]
            [com.blockether.vis.internal.attachment.image-convert :as image-convert]
            [com.blockether.vis.internal.paths :as paths]
            [com.blockether.vis.internal.util :as util])
  (:import [java.io ByteArrayInputStream File RandomAccessFile]
           [java.nio ByteBuffer CharBuffer]
           [java.nio.charset CodingErrorAction StandardCharsets]
           [java.nio.file Files]
           [java.util Arrays Base64]
           [java.util.zip ZipFile ZipInputStream]))

(def ^:private gateway-defs (get (contract/schema-document "gateway") "$defs"))

(defn- intake-default
  [field]
  (long (get-in gateway-defs ["attachment_capabilities" "properties" field "default"])))

(def default-filename (get-in gateway-defs ["attachment_filename" "default"]))

;; Limits

(def max-image-bytes
  "Per-image cap on the WIRE PAYLOAD, in bytes of BASE64 -- which is what a
   provider measures, not the picture that decodes out of it (see
   `wire-byte-budget`, so the picture itself gets 3/4 of this).

   Anthropic's API limit is 5MB/image and it is enforced on the base64 string
   (`image exceeds 5 MB maximum: 5994492 bytes > 5242880 bytes`); OpenAI and
   Gemini bound the whole request far more generously. The smallest common
   bound keeps one attachment valid on every wire."
  (* 5 1024 1024))

(def max-video-bytes
  "Per-clip byte cap. A clip is never sent in its own container -- it leaves as
   a small animated GIF ([[wire-verdict]]) -- so this bounds the ORIGINAL the
   session keeps and the memory one drop can cost, not any provider limit. A
   32MB ceiling covers a normal screen recording or a phone clip."
  (intake-default "max_video_bytes"))

(def max-audio-bytes
  "Per-recording byte cap. A recording never reaches a provider at all --
   it is stored, played back by the human, and NAMED to the model
   ([[model-blind-media-type?]]) -- so this bounds the original the session
   keeps and the memory one drop can cost, nothing on any wire. A 64MB ceiling,
   the same as [[max-stored-attachment-bytes]], covers a recording of more than an
   hour, such as an M4A shared from a phone."
  (intake-default "max_audio_bytes"))

(def max-image-count
  "Attachment count cap per user message. Guards against a pathological
   message (e.g. a pasted directory listing) ballooning the request."
  (intake-default "max_files"))

(def ^:const oversize-rescue-factor
  "How far past `max-image-bytes` a file may sit and still be worth reading for
   a shrink attempt. Bounds the memory one pathological drop can cost."
  4)

(def max-upload-image-bytes
  "Per-still INTAKE cap (25MB): the largest image the gateway accepts and the
   session stores. Distinct from [[max-image-bytes]], which is the PROVIDER cap
   applied to the bytes that actually go on the wire."
  (intake-default "max_file_bytes"))

(def max-stored-attachment-bytes
  "Last-resort cap on ONE STORED artifact, in DECODED bytes (64MB).

   Distinct from [[max-image-bytes]] (what a PROVIDER accepts on the wire) and
   [[max-upload-image-bytes]] (what the gateway accepts as a still): this bounds
   what ANY writer -- a tool's `attach()`, a companion revision, an extension --
   can put in a single session row, whatever the media type. SQLite refuses a
   bound value over `SQLITE_MAX_LENGTH` (1e9 bytes) with `[SQLITE_TOOBIG]` and
   takes the whole enclosing write down with it, so an unbounded payload is a
   way to LOSE an iteration, not merely a way to grow the store."
  (* 64 1024 1024))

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

(def ^:private svg-root-pattern
  "An `<svg` ROOT element, after any processing instruction, comment or `svg`
   doctype. A processing instruction ends at `?>`, so a `>` inside it is data. The
   doctype can hold an internal subset in brackets."
  #"(?s)^(?:(?:<\?.*?\?>|<!--.*?-->|<!doctype\s+svg(?:[^>\[]*\[.*?\]\s*>|[^>]*>))\s*)*<svg(?:[\s/>:]|$)")

(defn- svg-markup?
  "True when the head reads as an SVG document: its ROOT element is `<svg`, after
   an optional byte-order mark and XML/comment/doctype prolog. An HTML page with
   an inline `<svg>` chart is a page, not a picture. Text sniffing, not magic
   bytes -- SVG has none."
  [^bytes b]
  (let [head
        (str/lower-case (String. b 0 (int (min (alength b) 4096)) StandardCharsets/UTF_8))

        start
        (str/triml (str/replace head "\ufeff" ""))]

    (boolean (re-find svg-root-pattern start))))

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
   BMP, HEIC, HEIF, AVIF and SVG are not wire-legal themselves — they are
   readable, and `image-convert` turns them into PNG before they are sent.
   Animated PNGs and JPEG-LS return nil: the answer is the type that an upload
   or a path image takes to a provider, and providers reject those two shapes. A
   tool that attaches one still stores a picture: see [[held-back-image-mime]]."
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

(defn- mpeg-audio-frame?
  "True when the head is a valid MPEG Layer III or Layer II frame header without an
   ID3 tag: the 11-bit syncword, a version that is not reserved, the layer bits,
   and a bitrate and a sample rate that are not the forbidden index. The byte-order
   mark of UTF-16 and UTF-32 text (`FF FE`) carries the syncword with the Layer I
   bits, so Layer I is not accepted and text is never a frame."
  [^bytes b]
  (and (>= (alength b) 4)
       (= 0xff (u8 b 0))
       (let [b1
             (u8 b 1)

             b2
             (u8 b 2)]

         (and (= 0xe0 (bit-and b1 0xe0))
              (not= 0x08 (bit-and b1 0x18))
              (contains? #{0x02 0x04} (bit-and b1 0x06))
              (not= 0xf0 (bit-and b2 0xf0))
              (not= 0x0c (bit-and b2 0x0c))))))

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
        (mpeg-audio-frame? b) "audio/mpeg"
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

(defn terminal-transcription-status?
  "Does this status end a recording’s transcription without words?"
  [status]
  (contains? #{"silent" "unavailable"} status))

(def document-media-types
  "The one vocabulary for documents stored for the human and named to the model."
  {:pdf "application/pdf"
   :html "text/html"
   :xhtml "application/xhtml+xml"
   :markdown "text/markdown"
   :csv "text/csv"
   :tsv "text/tab-separated-values"
   :jsonl "application/x-ndjson"
   :docx "application/vnd.openxmlformats-officedocument.wordprocessingml.document"})

(def markdown-media-types
  "MIME spellings used by Markdown file providers. Intake stores `text/markdown`."
  #{"text/markdown" "text/x-markdown"})

(def csv-media-types
  "MIME spellings file providers and servers use for a comma-separated table.
   Intake stores `text/csv`; a shared `.csv` routinely arrives under one of the
   other spellings, and a server that answers `text/plain` is judged by the
   filename instead."
  #{"text/csv" "application/csv" "text/x-csv" "application/x-csv" "text/comma-separated-values"})

(def tsv-media-types
  "MIME spellings file providers use for a tab-separated table. Intake stores
   `text/tab-separated-values`."
  #{"text/tab-separated-values" "text/tsv" "text/x-tsv"})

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

(def human-only-media-types
  "Media types a model must NEVER be handed as an image block, no matter what
   audience the caller asked for. Documents, gzip streams and ZIP archives are not
   pixels; the honest route is to keep their bytes in the session, name the file to
   the model, and let it inspect those bytes on demand with `read_attachment`."
  (into
    (set (vals document-media-types))
    (concat gzip-media-types zip-media-types markdown-media-types csv-media-types tsv-media-types)))

(def viewer-document-media-types
  "The documents a SURFACE can show in a document viewer: a PDF handed to the
   system viewer, an HTML page rendered inside the companion's sandboxed frame.
   This is the only copy of the table: the sandbox `attach` asks the engine.
   Markdown, CSV, TSV and NDJSON are documents too,
   but they ride the transcript as text or as a table fence, so they never mint
   a display file."
  #{(:pdf document-media-types) (:html document-media-types) (:xhtml document-media-types)})

(defn viewer-document-media-type?
  "True when `media-type` names a file from [[viewer-document-media-types]].
   Media-type parameters (`text/html; charset=utf-8`) are dropped before the
   lookup."
  [media-type]
  (let [mt (-> (str media-type)
               (str/trim)
               (str/lower-case)
               (str/split #";")
               (first)
               (str)
               (str/trim))]
    (contains? viewer-document-media-types mt)))

(defn stored-kind
  "The stored kind of an attachment with `media-type`: a picture, a document that a
   viewer shows, or another file."
  [media-type]
  (cond (str/starts-with? (str media-type) "image/") "image"
        (viewer-document-media-type? media-type) "doc"
        :else "file"))

(def ^:private html-start-pattern
  "The start of an HTML page: its doctype or its `<html>` tag. HTML lets a page omit
   the tag, so the doctype alone names a page."
  #"(?s)^(?:<!doctype\s+html[^>]*>|<html(?:\s|>))")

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
            (re-find html-start-pattern start) (:html document-media-types)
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

(defn- detect-signature-mime
  "The type that a signature or a root element names: [[detect-image-mime]] first,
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
      (detect-zip-mime b)))

(defn detect-media-mime
  "The sniffed type of anything vis can attach: [[detect-signature-mime]], then
   the JSON Lines probe, which reads content and no signature."
  [^bytes b]
  (or (detect-signature-mime b) (detect-jsonl-mime b)))

(def provider-image-media-types
  "The ONLY image media types a vision wire accepts VERBATIM. Anthropic names
   exactly these four in its rejection (`the image data you provided does not
   represent a valid image … supported image formats: ['image/jpeg',
   'image/png', 'image/gif', 'image/webp']`); OpenAI and Gemini are supersets.
   Anything else — an `image/svg+xml` figure from `attach`, a
   BMP screenshot — is a hard 400, and since attachments
   REPLAY on every later turn ONE such row kills the whole session."
  #{"image/jpeg" "image/png" "image/gif" "image/webp"})

(defn provider-image-media-type?
  "True when `media-type` is one of [[provider-image-media-types]]."
  [media-type]
  (contains? provider-image-media-types (str/lower-case (str/trim (str media-type)))))

(defn unsupported-media-reason
  "Why an otherwise readable image was not attached, in the user's words."
  [media-type]
  (str media-type " is not a provider-supported image format (JPEG, PNG, GIF, WebP)"))

(defn- file-head
  "The first `limit` bytes of `f`, by default [[sniff-bytes]]. The file is never
   read whole."
  (^bytes [^File f] (file-head f sniff-bytes))
  (^bytes [^File f limit]
   (with-open [raf (RandomAccessFile. f "r")]
     (let [n (int (min (.length raf) (long limit)))
           buf (byte-array n)]

       (.readFully raf buf)
       buf))))

(defn sniff-file-mime
  "Read a file head and return its sniffed attachment media type. nil on any
   read failure or unsupported bytes; a caller never needs to trust an extension."
  [^File f]
  (try (let [buf (file-head f)]
         ;; The registry of a Word document can be past this head: ask the file first.
         (or (detect-docx-file f buf) (detect-media-mime buf)))
       (catch Throwable _ nil)))

(defn- utf8-text?
  "True when the first [[sniff-bytes]] bytes of `b` are UTF-8 text without binary
   control characters. A full window can be the head of longer data, so its last
   character can be cut. Tab, line ends, form feed and the escape of a terminal
   color are text."
  [^bytes b]
  (let [n
        (int (min (alength b) (long sniff-bytes)))

        decoder
        (doto (.newDecoder StandardCharsets/UTF_8)
          (.onMalformedInput CodingErrorAction/REPORT)
          (.onUnmappableCharacter CodingErrorAction/REPORT))

        out
        (CharBuffer/allocate n)

        result
        (.decode decoder (ByteBuffer/wrap b 0 n) out (< n (long sniff-bytes)))]

    (and (not (.isError result))
         (not (re-find #"[\x00-\x08\x0b\x0e-\x1a\x1c-\x1f\x7f]" (str (.flip out)))))))

(defn- held-back-image-mime
  "The type of a picture that [[detect-image-mime]] holds back from a provider: an
   animated PNG or a JPEG-LS file. A tool that attaches one stores a picture for
   people, and the send-time gate ([[wire-verdict]]) decides what a model gets."
  [^bytes b]
  (cond (and (bytes-at? b 0 png-signature) (png? b)) "image/png"
        (bytes-at? b 0 [0xff 0xd8 0xff]) "image/jpeg"
        :else nil))

(defn- zip-format-media-type?
  "True when `media-type` names a format that is a ZIP archive: an Office Open XML
   or OpenDocument file, a macro-enabled Office file, a `+zip` type such as EPUB,
   or a JAR, an APK or a KMZ file. Only such a type can name ZIP bytes."
  [media-type]
  (let [mt (str/lower-case (str media-type))]
    (boolean (or (str/ends-with? mt "+zip")
                 (str/starts-with? mt "application/vnd.openxmlformats-officedocument.")
                 (str/starts-with? mt "application/vnd.oasis.opendocument.")
                 (re-matches #"application/vnd\.ms-[a-z]+\..+" mt)
                 (contains? #{"application/java-archive" "application/vnd.android.package-archive"
                              "application/vnd.google-earth.kmz"}
                            mt)))))

(defn- json-lines?
  "True when the first two lines of the head that are not blank are JSON objects.
   One line of JSON is a JSON document, not JSON Lines."
  [^bytes head]
  (let [text
        (String. head 0 (int (min (alength head) 4096)) StandardCharsets/UTF_8)

        lines
        (->> (str/split-lines (str/replace text "\uFEFF" ""))
             (map str/trim)
             (remove str/blank?)
             (take 2))]

    (and (= 2 (count lines))
         (every? #(and (str/starts-with? % "{")
                       (str/ends-with? % "}")
                       (try (map? (json/read-json %)) (catch Exception _ false)))
                 lines))))

(defn- mpeg-frame-length
  "The length in bytes of the MPEG audio frame whose header starts `b`, or nil for
   the free format, which states no bit rate."
  [^bytes b]
  (let [b1
        (u8 b 1)

        b2
        (u8 b 2)

        version
        (bit-and b1 0x18)

        layer-3?
        (= 0x02 (bit-and b1 0x06))

        kbps
        (nth (cond (not= 0x18 version) [0 8 16 24 32 40 48 56 64 80 96 112 128 144 160]
                   layer-3? [0 32 40 48 56 64 80 96 112 128 160 192 224 256 320]
                   :else [0 32 48 56 64 80 96 112 128 160 192 224 256 320 384])
             (bit-shift-right b2 4))

        hz
        (nth (condp = version 0x18 [44100 48000 32000] 0x10 [22050 24000 16000] [11025 12000 8000])
             (bit-and (bit-shift-right b2 2) 3))

        ;; Layer III of MPEG 2 and 2.5 holds half the samples in a frame.
        scale
        (if (and layer-3? (not= 0x18 version)) 72000 144000)]

    (when (pos? (long kbps))
      (+ (quot (* (long scale) (long kbps)) (long hz)) (bit-and (bit-shift-right b2 1) 1)))))

(defn- frame-length
  "The length in bytes of the audio frame whose header starts `b`, or nil when `b`
   does not start with a frame header that states its length."
  [^bytes b]
  (cond (mpeg-audio-frame? b) (mpeg-frame-length b)
        (and (adts-aac? b) (>= (alength b) 6)) (let [n (bit-or
                                                         (bit-shift-left (bit-and (u8 b 3) 0x03) 11)
                                                         (bit-shift-left (u8 b 4) 3)
                                                         (bit-shift-right (u8 b 5) 5))]
                                                 (when (>= n 7) n))))

(defn- frame-run?
  "True when `head` starts with a run of frames of one audio stream: a frame
   header of the same kind follows at each frame length. The check reads two
   headers after the first, or one when `head` ends before the third. A frame
   header has no magic number, and text in an 8-bit encoding can start with its
   bytes: in Windows-1251, one letter is the byte `FF`."
  [^bytes head]
  (let [size
        (alength head)

        mask
        (if (adts-aac? head) 0xfc 0x0c)]

    (loop [at
           0

           confirmed
           0]

      (let [frame
            (Arrays/copyOfRange head (int at) (int (min size (+ at 6))))

            n
            (frame-length frame)]

        (cond (not (and n
                        (= (u8 head 1) (u8 frame 1))
                        (= (bit-and (u8 head 2) (long mask)) (bit-and (u8 frame 2) (long mask)))))
              false
              (= 2 confirmed) true
              ;; `head` ends before the next header: one header after the first is enough.
              (> (+ at (long n) 6) size) (pos? confirmed)
              :else (recur (+ at (long n)) (inc confirmed)))))))

(def ^:private frame-run-bytes
  "The bytes that [[frame-run?]] can read: two frames of the largest length, the
   8191 bytes of ADTS, and the header of a third."
  (+ 8191 8191 6))

(defn- lone-frame?
  "True when the `sniffed` audio type comes from one bare frame header that no
   second frame confirms. `frames` is the start of the bytes, at least
   [[frame-run-bytes]] of it when the source is that long."
  [sniffed ^bytes frames]
  (boolean (and (contains? #{"audio/mpeg" "audio/aac"} sniffed)
                (or (adts-aac? frames) (mpeg-audio-frame? frames))
                (not (frame-run? frames)))))

(defn- control-free?
  "True when the head holds no binary control character. Text in an 8-bit encoding
   reads so; the head of a media file does not."
  [^bytes head]
  (let [n (int (min (alength head) (long sniff-bytes)))]
    (and (pos? n)
         (not-any? (fn [i]
                     (let [c (u8 head i)]
                       (or (<= c 0x08) (= c 0x0b) (<= 0x0e c 0x1a) (<= 0x1c c 0x1f) (= c 0x7f))))
                   (range n)))))

(defn- text-not-media?
  "True when the `sniffed` audio or video signature stands at the start of text.
   Text can start with the bytes of a signature: in Windows-1251, one letter is the
   byte `FF`, the start of an audio frame header, and a line of fixed width can
   repeat it at each frame length. The head of a recording holds binary control
   characters; text holds none. A picture and a PDF keep their signature type: the
   head of a small PDF is text too."
  [sniffed ^bytes head]
  (boolean (and (or (audio-media-type? sniffed) (video-media-type? sniffed)) (control-free? head))))

(defn- attached-type
  "The rule of [[attached-media-type]] for a `sniffed` signature type or nil.
   `head` is the start of the bytes and `frames` the start that [[lone-frame?]]
   reads."
  [sniffed hint filename ^bytes head ^bytes frames]
  (let [sniffed
        (when-not (or (text-not-media? sniffed head) (lone-frame? sniffed frames)) sniffed)

        named
        (if (re-find #"(?i)\.(?:jsonl|ndjson)$" (str/trim (str filename)))
          "application/x-ndjson"
          (not-empty (str/trim (str hint))))]

    (or ;; A workbook, an EPUB and a JAR are ZIP archives too: the filename type names
        ;; which format the generic ZIP sniff stands for. No other type names ZIP bytes.
      (if (and (= "application/zip" sniffed) named (zip-format-media-type? named)) named sniffed)
      (held-back-image-mime head)
      named
      (when (json-lines? head) "application/x-ndjson")
      (when (utf8-text? head) "text/plain")
      "application/octet-stream")))

(defn attached-media-type
  "The media type of bytes that a tool attaches without an explicit type. This is
   the one rule for the sandbox `attach` and for `vis.attachments.create` of an extension, in
   this order:

   1. A signature or root-element sniff, also for a picture that
      [[detect-image-mime]] holds back from a provider. For ZIP bytes, a filename
      type of a ZIP-based format replaces `application/zip`. An audio or video
      signature counts only when the bytes hold a binary control character: text
      holds none. A bare audio frame header is a signature only when a second
      frame follows it at the frame length.
   2. The filename type: `application/x-ndjson` for a `.jsonl` or `.ndjson`
      `filename`, else `hint`, the type that the caller reads from the name.
   3. `application/x-ndjson` when the first two lines are JSON objects.
   4. `text/plain` for UTF-8 text without binary control characters.
   5. `application/octet-stream`."
  [^bytes b hint filename]
  (attached-type (detect-signature-mime b) hint filename b b))

(defn attached-file-media-type
  "[[attached-media-type]] for a file on disk, from its start only: a file that is
   larger than the attachment limit is never read whole. It reads the bytes that
   decide the type of the whole file, so a file has one type at each size."
  [^File f hint filename]
  (let [frames
        (file-head f frame-run-bytes)

        head
        (Arrays/copyOf frames (int (min (alength frames) (long sniff-bytes))))]

    ;; The registry of a Word document can be past this head: ask the file first.
    (attached-type (or (detect-docx-file f head) (detect-signature-mime head))
                   hint
                   filename
                   head
                   frames)))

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

(defn- oversize-skip
  [^File f ^long limit]
  {:path (.getAbsolutePath f)
   :reason (str (fmt/format-bytes (.length f))
                " exceeds the "
                (fmt/format-bytes limit)
                " attachment limit")})

(defn- storable-limit
  "Byte ceiling for STORING one attachment of `media-type`. A still is allowed
   up to [[max-upload-image-bytes]] at the default provider limit. An oversize still is
   squeezed under it at SEND time rather than refused at intake. A container
   that is rasterized on the way OUT (BMP, HEIC, HEIF, AVIF, SVG) is allowed
   `oversize-rescue-factor` x that cap, because rendering it routinely lands far
   under it -- and the cap that decides is the one applied to the bytes that
   actually go on the wire (see [[wire-image]]).

   A CLIP answers to [[max-video-bytes]] instead: no clip ever reaches a
   provider in its own container -- it leaves as a small GIF, which is the
   payload the cap then judges. A RECORDING answers to [[max-audio-bytes]],
   because nothing of it is ever put on a wire at all."
  ^long [media-type ^long max-bytes]
  (cond (provider-image-media-type? media-type) (quot (* (long max-upload-image-bytes) max-bytes)
                                                      (long max-image-bytes))
        (video-media-type? media-type) max-video-bytes
        (audio-media-type? media-type) max-audio-bytes
        :else (* (long oversize-rescue-factor) max-bytes)))

(defn- attach-file
  "Read one image file and keep it EXACTLY as it sits on disk: original bytes,
   sniffed media type, no conversion, no resample, no re-compression.

   Container adaptation (BMP/HEIC/HEIF/AVIF/SVG -> PNG) and decode verification happen at SEND
   time (see [[wire-image]]), never here: a stored row must not be frozen into
   one provider's shape, and a row that turns out to be unsendable has to be
   droppable on the way out — a bad row baked into the DB replays forever.

   Returns the attachment map, or `{:reason <why>}` when the file is too big to
   store (see [[storable-limit]])."
  [^File f mime ^long max-bytes]
  (let [raw
        (Files/readAllBytes (.toPath f))

        size
        (alength raw)

        limit
        (storable-limit mime max-bytes)]

    (if (> size limit)
      {:reason
       (str (fmt/format-bytes size) " exceeds the " (fmt/format-bytes limit) " attachment limit")}
      {:path (.getAbsolutePath f)
       :filename (.getName f)
       :media-type mime
       :base64 (.encodeToString (Base64/getEncoder) raw)
       :size size
       :size-label (fmt/format-bytes size)})))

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

(defn collect-user-images
  "Scan `text` (one user message) for paths of readable image files and
   load them as attachments.

   Options:
     :workspace-root - base for relative candidates (default: cwd).
     :max-bytes      - per-image cap (default [[max-image-bytes]]).
     :max-images     - attachment count cap (default [[max-image-count]]).

   Returns `{:attached [{:path :media-type :base64 :size :size-label}]
             :skipped  [{:path :reason}]}` — `:skipped` names sniffed
   image files that were rejected (size cap / count cap) so the prompt
   assembler can tell the model WHY an image it can see referenced is
   absent. Non-image or non-existent candidates are silently ignored.
   Never throws — a failure to read one file skips that file."
  ([text] (collect-user-images text {}))
  ([text
    {:keys [workspace-root max-bytes max-images]
     :or {max-bytes max-image-bytes max-images max-image-count}}]
   (if (str/blank? (str text))
     {:attached [] :skipped []}
     (let [files (resolved-media-files text workspace-root)]
       (reduce
         (fn [acc [_canonical ^File f]]
           (try
             (if-let [mime (sniff-file-mime f)]
               (cond
                 (> (.length f) (storable-limit mime (long max-bytes)))
                 (update acc :skipped conj (oversize-skip f (storable-limit mime (long max-bytes))))
                 (>= (count (:attached acc)) (long max-images))
                 (update acc
                         :skipped
                         conj
                         {:path (.getAbsolutePath f)
                          :reason
                          (str "attachment limit of " max-images " images per message reached")})
                 :else
                 (let [res (attach-file f mime (long max-bytes))]
                   (if (:reason res)
                     (update acc :skipped conj {:path (.getAbsolutePath f) :reason (:reason res)})
                     (update acc :attached conj res))))
               acc)
             (catch Throwable _ acc)))
         {:attached [] :skipped []}
         files)))))

(defn- strip-data-url-prefix
  "Drop a `data:<mime>;base64,` prefix if the payload arrived as a data URL."
  [^String s]
  (if (str/starts-with? s "data:")
    (let [i (.indexOf s ",")]
      (if (neg? i) s (subs s (inc i))))
    s))

(defn- detect-text-mime
  "Sniff a TEXT format -- Markdown, or a CSV/TSV table -- which has no magic
   bytes of any kind. A filename or MIME hint is the only claim there is, so the
   bytes must then BE text: valid UTF-8 without binary control characters.
   Ordinary prose, a one-column table and an empty document are all valid."
  [^bytes b filename media-type]
  (let [media-type
        (-> (str media-type)
            str/lower-case
            (str/split #";" 2)
            first
            str/trim)

        name-s
        (str filename)

        hinted
        (cond (or (re-find #"(?i)\.(?:md|markdown|mdown|mkd)$" name-s)
                  (contains? markdown-media-types media-type))
              (:markdown document-media-types)
              (or (re-find #"(?i)\.csv$" name-s) (contains? csv-media-types media-type))
              (:csv document-media-types)
              (or (re-find #"(?i)\.tsv$" name-s) (contains? tsv-media-types media-type))
              (:tsv document-media-types))]

    (when hinted
      (let [text (String. b StandardCharsets/UTF_8)]
        (when (and (Arrays/equals b (util/utf8 text))
                   (not (re-find #"[\x00-\x08\x0b\x0c\x0e-\x1f\x7f]" text)))
          hinted)))))

(defn image-reference
  "The optional composer token naming an image, or nil for an invalid label."
  [attachment]
  (let [reference (:reference attachment)]
    (when (and (string? reference) (re-matches #"\[IMAGE #[1-9][0-9]*\]" reference)) reference)))

(defn prepare-inline-attachments
  "Validate already-encoded attachments delivered INLINE (web/API upload) rather
   than as filesystem paths. Each entry is `{:base64 :filename :media-type? :reference?}`;
   the base64 may be a bare payload or a `data:...;base64,` URL. Decodes each, sniffs
   the MIME from magic bytes, then a text hint (Markdown, CSV/TSV) against valid UTF-8.
   A declared `:media-type` alone never accepts binary bytes. Enforces the same caps
   as [[collect-user-images]], returning its `{:attached [...] :skipped [...]}` shape.
   Never throws.

   A still image's optional `:reference` is an exact `[IMAGE #N]` composer token.
   It names the corresponding image block without changing the original filename.
   The ORIGINAL payload is stored under its validated type and never converted.
   Image adaptation remains a SEND-time question (see [[wire-image]]); human-only
   files stay available through `read_attachment`."
  ([attachments] (prepare-inline-attachments attachments {}))
  ([attachments
    {:keys [max-bytes max-images] :or {max-bytes max-image-bytes max-images max-image-count}}]
   (reduce
     (fn [acc att]
       (try
         (let [^String payload
               (strip-data-url-prefix (str (:base64 att)))

               label
               (or (not-empty (str (:filename att))) "image")

               ^bytes raw
               (.decode (Base64/getDecoder) payload)

               mime
               (or (detect-media-mime raw) (detect-text-mime raw label (:media-type att)))

               reference
               (when (and mime (str/starts-with? mime "image/")) (image-reference att))

               row
               (cond-> {:path label}
                 reference
                 (assoc :reference reference))

               size
               (alength raw)]

           (cond (nil? mime)
                 (update acc :skipped conj (assoc row :reason "not a supported attachment format"))
                 (> size (storable-limit mime (long max-bytes)))
                 (update acc
                         :skipped
                         conj
                         (assoc row
                           ;; Quote the effective ceiling: clips have a larger limit than images.
                           :reason (str (fmt/format-bytes size)
                                        " exceeds the "
                                        (fmt/format-bytes (storable-limit mime (long max-bytes)))
                                        " attachment limit")))
                 (>= (count (:attached acc)) (long max-images))
                 (update acc
                         :skipped
                         conj
                         (assoc row
                           :reason
                           (str "attachment limit of " max-images " images per message reached")))
                 :else (update acc
                               :attached
                               conj
                               (assoc row
                                 :filename label
                                 :media-type mime
                                 :kind (stored-kind mime)
                                 :base64 payload
                                 :size size
                                 :size-label (fmt/format-bytes size)))))
         (catch Throwable _ acc)))
     {:attached [] :skipped []}
     (or attachments []))))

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

;; Send-time wire gate

(def ^:private no-vision-reason
  "Why an image the user really attached is nevertheless not on the wire."
  "the active model has no vision — image not attached")

(def ^:private user-only-reason
  "Why an image that decoded perfectly is nevertheless not on the wire."
  "attached for the human only — image kept on disk, not sent to the model")

(def ^:private human-only-doc-reason
  "Why a PDF or an HTML page is named to the model instead of shown to it."
  "a document for the human — open the file to read it, it is never an image block")

(def ^:private word-document-reason
  "Why a Word document is named to the model instead of sent as multimodal content."
  "a Word document — inspect it with read_attachment and a zip/XML reader (word/document.xml); it is never an image block")

(def ^:private compressed-file-reason
  "Why a gzip stream is named to the model instead of sent as multimodal content."
  "a gzip file — inspect it with read_attachment and a gzip/tar reader; it is never an image block")

(def ^:private archive-reason
  "Why a ZIP archive is named to the model instead of sent as multimodal content."
  "a ZIP archive — inspect it with read_attachment and a zip reader (zipfile); it is never an image block")

(def ^:private recording-reason
  "Why a voice memo or a music file is named to the model instead of sent to it."
  "a recording for the human — open the file to hear it, it is never an image block")

(def ^:private transcribed-recording-reason
  "The same refusal once the words are known: the bytes still cannot ride the wire,
   but nothing is missing from the turn, so the model must not be told to go and
   open a file it has already been given the contents of."
  "a recording for the human — its transcript is quoted below, so it is not attached")

(def audiences
  "The CLOSED vocabulary of an attachment's AUDIENCE — who the artifact is for:

     * `\"both\"` (the default) paints it for the human AND sends the image to
       the model.
     * `\"user\"`  paints it for the human and keeps the bytes off the wire.
     * `\"model\"` sends it to the model and paints nothing for the human.

   One word, three routes; there is no fourth and no second copy of this table."
  (set (get-in gateway-defs ["attachment_audience" "enum"])))

(defn- base-media-type
  [media-type]
  (-> (str media-type) (str/split #";" 2) first str/trim str/lower-case))

(defn human-only-media-type?
  "True when `media-type` names a file from [[human-only-media-types]]. Media-type
   parameters (`text/html; charset=utf-8`) are dropped before the lookup."
  [media-type]
  (contains? human-only-media-types (base-media-type media-type)))

(defn model-blind-media-type?
  "True for a [[human-only-media-type?]] file or an [[audio-media-type?]]
   recording. Name the file to the model. Never send it as an image block."
  [media-type]
  (or (human-only-media-type? media-type) (audio-media-type? media-type)))

(defn normalize-audience
  "Normalize an attachment audience. Use the default only when no value is set."
  [value]
  (let [audience (if (nil? value) (get-in gateway-defs ["attachment_audience" "default"]) value)]
    (if (contains? audiences audience)
      audience
      (throw (ex-info (str "attach: unknown audience "
                           (wire/json-str value)
                           ". Use "
                           (str/join ", " (get-in gateway-defs ["attachment_audience" "enum"]))
                           ".")
                      {:type ::invalid-audience :audience value})))))

(defn attachment-audience
  "Use `user` for media that cannot replay as an image. An explicit `model`
   audience on a CSV or TSV file keeps it private and readable on demand."
  [{:keys [audience media-type]}]
  (let [audience (normalize-audience audience)
        model-table? (when (= "model" audience)
                       (let [base (base-media-type media-type)]
                         (or (contains? csv-media-types base) (contains? tsv-media-types base))))]
    (if (and (model-blind-media-type? media-type) (not model-table?)) "user" audience)))

(defn hidden-from-model?
  "True when this attachment is for the HUMAN only (`audience=\"user\"`): shown in
   the UI and stored in the session DB, but deliberately never rendered as an
   image block.

   The escape hatch for the one thing multimodal replay cannot undo — an image
   replays IN FULL on every later request, so a screenshot the model does not
   actually need is re-billed forever. `attach(..., audience='user')` stamps
   `:audience \"user\"`, and the send-time gate routes the row to `:skipped` +
   `:readable-blind?` instead: the model is TOLD the file exists and can open the
   bytes on demand (`read_attachment`) or ask for it back with
   `show_attachment`."
  [attachment]
  (= "user" (attachment-audience attachment)))

(defn hidden-from-user?
  "True when this attachment is for the model only (`audience=\"model\"`).
   The human's transcript does not show it. Eligible images replay; the model
   can open other files with `read_attachment`."
  [attachment]
  (= "model" (attachment-audience attachment)))

(defn- media-candidate?
  "True when an attachment CLAIMS a still image or a clip and is therefore worth
   decoding at send time. A generic `attach` artifact (csv/json/pdf/wav/...)
   is DB- and display-only and must never cost a base64 decode on every turn,
   and a BLANK media type never counts: unverifiable bytes an image block would
   have to label `image/png` are exactly the thing that bricks a session."
  [media-type]
  (let [mt (str/lower-case (str/trim (str media-type)))]
    (and (not (str/blank? mt))
         (or (str/starts-with? mt "image/")
             (str/starts-with? mt "video/")
             (image-convert/svg-media-type? mt)))))

(def ^:private wire-cache-max-entries "Distinct payloads whose send verdict is remembered." 256)

(def ^:private wire-cache-max-bytes
  "Total base64 the verdict cache may hold. Only CONVERTED payloads cost
   anything: a payload that went out untouched is remembered as a verdict alone
   and re-uses the caller's own string."
  (* 48 1024 1024))

(defonce ^:private wire-cache
  ;; {:order <insertion queue of keys> :entries {k verdict} :bytes <cached b64>}
  ;; Attachments REPLAY on every later turn, so an uncached gate would re-decode
  ;; (and re-rasterize) every figure in the session on every single request.
  ;; Content-keyed, so eviction only ever costs a recompute, never correctness.
  (atom {:order clojure.lang.PersistentQueue/EMPTY :entries {} :bytes 0}))

(defonce ^:private digest-cache
  ;; `{[id size] digest}`. A stored row is immutable — a re-attach mints a new id and
  ;; a lossless compaction moves `:size` — and it REPLAYS on every later request, so
  ;; the UTF-8 encoding and SHA-256 of a 4 MB picture (3.3 ms here, plus two transient
  ;; multi-MB arrays) answered the same question on every turn after the first. One
  ;; digest per row per process; `util/cached` empties the map when it fills.
  (atom {}))

(defn- content-digest
  "The digest of the bytes `payload` carries, kept per STORE ROW — a row whose bytes
   live in the database, where `:id` plus `:size` names them and nothing rewrites them
   under the same id and length.

   A row that carries a `:storage-uri` is NOT such a row: its bytes were fetched from
   an external backend just now, and a backend can hand back different bytes under the
   same handle and length (a file rewritten in place, an object overwritten). A digest
   remembered from an earlier turn would then send those earlier bytes, so such a row —
   and a payload with no id at all, an inline upload or a file the initial request
   scanned — is hashed every time, exactly as before."
  ^String [{:keys [id size storage-uri] :as _attachment} ^String payload]
  (if (and id (nil? storage-uri))
    (util/cached digest-cache
                 512
                 [id size]
                 []
                 #(.encodeToString (Base64/getUrlEncoder) (util/sha256 (util/utf8 payload))))
    (.encodeToString (Base64/getUrlEncoder) (util/sha256 (util/utf8 payload)))))

(defn- content-key
  "Cache key: the payload's own content, plus everything the verdict depends on."
  [attachment ^String payload media-type max-bytes max-dimension]
  (str (content-digest attachment payload)
       "|" media-type
       "|" max-bytes
       "|" max-dimension))

(defn- cache-get!
  "The cached verdict for `k`, or nil. A hit becomes the newest entry: eviction drops
   the least recently USED payload, so the images that each request replays stay
   cached while new payloads arrive."
  [k]
  (when-let [verdict (get-in @wire-cache [:entries k])]
    (swap! wire-cache (fn [cache]
                        (if (contains? (:entries cache) k)
                          (assoc cache
                            :order (conj (into clojure.lang.PersistentQueue/EMPTY
                                               (remove #(= k %))
                                               (:order cache))
                                         k))
                          cache)))
    verdict))

(defn- cache-put!
  "Cache `verdict` for `k` and return the cached verdict. When another request cached
   `k` first, keep that entry: a second queue slot would count its bytes twice."
  [k verdict]
  (-> (swap! wire-cache
             (fn [cache]
               (if (contains? (:entries cache) k)
                 cache
                 (loop [order
                        (conj (:order cache) k)

                        entries
                        (assoc (:entries cache) k verdict)

                        total
                        (+ (long (:bytes cache)) (long (count (str (:base64 verdict)))))]

                   (if (and (seq order)
                            (or (> (count entries) (long wire-cache-max-entries))
                                (> total (long wire-cache-max-bytes))))
                     (let [oldest (peek order)]
                       (recur (pop order)
                              (dissoc entries oldest)
                              (- total
                                 (long (count (str (get-in entries [oldest :base64])))))))
                     {:order order :entries entries :bytes total})))))
      (get-in [:entries k] verdict)))

(defn- base64-length
  "How many CHARACTERS the base64 encoding of `n` raw bytes occupies -- 4 per 3,
   padded to a multiple of 4. This, not the decoded length, is the number a
   provider measures the payload by."
  ^long [^long n]
  (* 4 (quot (+ n 2) 3)))

(defn- wire-byte-budget
  "The largest RAW byte count whose base64 encoding still fits `max-bytes`.

   Every wire carries an inline image as base64 and enforces its size cap on
   THAT string, not on the picture it decodes to:

     messages.0.content.1.image.source.base64: image exceeds 5 MB maximum:
     5994492 bytes > 5242880 bytes

   Base64 costs 4 characters per 3 bytes, so a 4.5MB PNG -- comfortably under a
   5MB cap by every local measure -- leaves as a 6MB payload and is refused.
   And since attachments REPLAY, that 400 comes back on every later turn,
   including plain-text ones, until the row leaves the session. So the byte
   ladder is aimed at 3/4 of the cap and the picture really fits."
  ^long [^long max-bytes]
  (max 0 (* 3 (quot max-bytes 4))))

(defn- video-verdict
  "The send verdict for a CLIP, which no vision wire accepts in any container.
   The clip is sampled across its whole length into a small animated GIF
   ([[com.blockether.vis.internal.attachment.image-convert/video->wire-gif]]) -- a format
   every provider reads as an image -- so a dropped screen recording is
   something the model can actually WATCH instead of a filename it is told
   about. Refused only when the track cannot be decoded (HEVC/AV1/VP9, a
   corrupt container) or the GIF still does not fit."
  [^bytes raw media-type ^long max-bytes]
  (let [gif
        (image-convert/video->wire-gif raw nil)

        ;; The cap is on the BASE64 payload, not on the GIF ([[wire-byte-budget]]).
        budget
        (wire-byte-budget max-bytes)]

    (cond (nil? gif) {:reason (str media-type " cannot be turned into a picture on this build")}
          (:reason gif) {:reason (:reason gif)}
          :else (let [fitted (image-convert/fit-within ^bytes (:bytes gif) budget)]
                  (if (> (alength ^bytes fitted) budget)
                    {:reason (str (fmt/format-bytes (base64-length (alength ^bytes fitted)))
                                  " exceeds the "
                                  (fmt/format-bytes max-bytes)
                                  " attachment limit")}
                    {:media-type "image/gif"
                     :size (alength ^bytes fitted)
                     :base64 (.encodeToString (Base64/getEncoder) ^bytes fitted)})))))

(defn- wire-verdict
  "The send verdict for ONE payload, uncached.

   `{:media-type <mt> :size <n>}` — send the caller's own base64, untouched.
   `{:media-type <mt> :size <n> :base64 <b64>}` — send THIS instead (converted).
   `{:reason <why>}` — do not send it, and tell whoever asks why."
  [^String payload declared ^long max-bytes ^long max-dimension]
  (let [raw (try (.decode (Base64/getDecoder) payload) (catch Throwable _ nil))]
    (if (or (nil? raw) (zero? (alength ^bytes raw)))
      {:reason "the attachment carries no readable image bytes"}
      (let [;; The BYTES decide the container; a declared type is a claim, and the
            ;; sniff covers everything vis stores. A type the sniff does not know
            ;; (tiff, an inline upload's own label) still reaches the decoder
            ;; below, which sniffs for itself.
            mt (or (detect-media-mime raw) declared)
            ;; A clip takes its own path: no wire reads a video container, and
            ;; handing these bytes to the STILL decoder is a wasted full read of
            ;; every byte the user dropped.
            video? (video-media-type? mt)
            safe (when-not video? (image-convert/to-provider-safe raw mt))
            ;; PIXELS are a provider limit of their own, and the one a byte cap
            ;; never catches: a well-compressed 4K screenshot sits happily under
            ;; 5MB and is still refused outright once the request carries many
            ;; images. Clamped BEFORE the byte ladder — fewer pixels is also fewer
            ;; bytes — and a picture already within the ceiling comes back ITSELF.
            scaled (some-> safe
                           :bytes
                           (image-convert/fit-dimensions max-dimension))
            ;; What a provider weighs is the BASE64 string, which is 4/3 of the
            ;; picture ([[wire-byte-budget]]), so the ladder aims at 3/4 of the cap.
            budget (wire-byte-budget max-bytes)
            ;; Over the cap is NOT the same as unsendable. The real optimisers get
            ;; one shot at it (lossless first, then the imaging library's own
            ;; ladder) instead of the picture being dropped; a payload that already
            ;; fits comes back IDENTICAL, so nothing under the cap is re-encoded.
            fitted (some-> ^bytes (:bytes scaled)
                           (image-convert/fit-within budget))]

        (cond video? (video-verdict raw mt max-bytes)
              ;; Conversion unavailable (a build with no imaging cdylib): a container
              ;; the wire already accepts still goes out unverified — best effort
              ;; beats a blind turn — and nothing else can be made sendable at all.
              (nil? safe) (if (provider-image-media-type? mt)
                            {:media-type mt :size (alength ^bytes raw)}
                            {:reason (unsupported-media-reason mt)})
              (not (provider-image-media-type? (:media-type safe)))
              {:reason (or (:reason safe) (unsupported-media-reason mt))}
              (:reason scaled) {:reason (:reason scaled)}
              (> (alength ^bytes fitted) budget)
              {:reason (str (fmt/format-bytes (base64-length (alength ^bytes fitted)))
                            " exceeds the "
                            (fmt/format-bytes max-bytes)
                            " attachment limit")}
              ;; Byte-identical: the payload was already wire-safe AND decoded, so
              ;; the caller's base64 is reused rather than re-encoded.
              (identical? fitted raw) {:media-type (:media-type safe) :size (alength ^bytes raw)}
              :else {:media-type (or (detect-image-mime fitted) (:media-type safe))
                     :size (alength ^bytes fitted)
                     :base64 (.encodeToString (Base64/getEncoder) ^bytes fitted)})))))

(defn wire-image
  "ONE stored attachment as the wire will actually carry it — the single gate
   every image crosses on its way to a provider, applied at SEND time.

   Send time is the only correct layer. Storage is permanent and providers are
   not: the model that will read a row is unknown when the row is written, an
   attachment REPLAYS on every later turn, and a payload converted (or blessed)
   on the way IN can never be reconsidered — which is exactly how one corrupt
   83-byte PNG, wire-legal by media type and garbage in its `IDAT`, bricked a
   whole session with a permanent `Could not process image` 400. Here the same
   row is re-judged every turn, so a bad one is DROPPED instead of fatal and the
   session heals itself.

   Every container is handled in one place:
     * JPEG / PNG / GIF / WebP — decoded to prove they are pixels, then sent
       BYTE-IDENTICAL (a header sniff is not a picture)
     * SVG / SVGZ            — rasterized to PNG (no wire reads markup)
     * MP4 / QuickTime       — sampled into an animated GIF (no wire takes a clip)
     * BMP, TIFF, HEIC/HEIF/AVIF, anything else the decoder reads — re-containered to PNG
     * a corrupt raster, an image past the decoder's limits —
       refused, with the decoder's own words
     * any side over `max-dimension` — DOWNSCALED to fit, because a provider
       refuses an oversized picture outright once a request carries many images
       (`image-convert/max-wire-dimension`), whatever it weighs
     * anything whose BASE64 payload passes `max-bytes` — OPTIMIZED first (the
       imaging library's oxipng / jpegtran / gifsicle pass, then its bounded
       ladder) and refused only when even that does not fit. The cap is on the
       encoded string every wire actually weighs, so the picture is held to 3/4
       of it
     * a non-image artifact (csv/pdf/wav/…) — nil: not an image, not a failure

   Returns the attachment with `:media-type`/`:base64`/`:size`/`:size-label`
   replaced by the WIRE payload, `{:path :filename :reason}` when it cannot be
   sent, or nil when it is not an image at all. Never throws."
  ([attachment] (wire-image attachment {}))
  ([{:keys [media-type base64] :as attachment}
    {:keys [max-bytes max-dimension]
     :or {max-bytes max-image-bytes max-dimension image-convert/max-wire-dimension}}]
   (let [declared
         (str/lower-case (str/trim (str media-type)))

         payload
         (strip-data-url-prefix (str base64))]

     (when (and (media-candidate? declared) (not (str/blank? payload)))
       (let [k
             (content-key attachment payload declared (long max-bytes) (long max-dimension))

             verdict
             (or (cache-get! k)
                 (cache-put!
                   k
                   (wire-verdict payload declared (long max-bytes) (long max-dimension))))]

         (if (:reason verdict)
           (assoc (select-keys attachment [:path :filename :reference]) :reason (:reason verdict))
           (let [size (long (:size verdict))]
             (assoc attachment
               :media-type (:media-type verdict)
               :base64 (or (:base64 verdict) payload)
               :size size
               :size-label (fmt/format-bytes size)))))))))

(defn image-label
  "How ONE image attachment is NAMED to the model: its optional composer reference,
   followed by its path or filename. The manifest, skip reason and vision-fallback
   description all key off this, so a description and the row it describes cannot
   drift apart."
  [{:keys [path filename] :as attachment}]
  (str (when-let [reference (image-reference attachment)]
         (str reference " — "))
       (or (not-empty (str path)) (not-empty (str filename)) "image")))

(defn wire-images
  "[[wire-image]] over a whole user message's attachments, keeping the
   `{:attached [...] :skipped [{:path :reason}]}` shape the prompt manifest
   speaks — so an image that could not be sent is NAMED to the model instead of
   vanishing.

   `:vision?` false (a text-only target: Copilot without vision, glm-5-turbo,
   deepseek …) attaches nothing and marks every image `:readable-blind?`: the
   files are real and on disk, so the manifest can tell the model to open them
   with an imaging library instead of hunting for blocks that are not there.

   A HUMAN-ONLY row ([[hidden-from-model?]]) takes that same blind path even on a
   vision model. The same applies to a media type that cannot replay as an image,
   including a model-only CSV or TSV file."
  ([images] (wire-images images {}))
  ([images {:keys [vision?] :or {vision? true} :as opts}]
   (reduce
     (fn [acc {:keys [media-type] :as att}]
       (let [label (image-label att)]
         (cond
           (or (hidden-from-model? att) (model-blind-media-type? media-type))
           (update acc
                   :skipped
                   conj
                   {:path label
                    :reason (cond (audio-media-type? media-type) (if (str/blank?
                                                                       (str (:transcription att)))
                                                                   recording-reason
                                                                   transcribed-recording-reason)
                                  (gzip-media-type? media-type) compressed-file-reason
                                  (zip-media-type? media-type) archive-reason
                                  (= (:docx document-media-types) media-type) word-document-reason
                                  (human-only-media-type? media-type) human-only-doc-reason
                                  :else user-only-reason)
                    :readable-blind? true
                    ;; The recording's own WORDS, when something transcribed it
                    ;; ([[com.blockether.vis.internal.attachment.audio-transcribe]]). The manifest
                    ;; quotes them where the audio cannot go.
                    :transcription (not-empty (str (:transcription att)))
                    ;; …and WHY there are none, when there are none — `pending`,
                    ;; `unavailable`, `silent`
                    ;; ([[com.blockether.vis.internal.attachment.audio-transcribe/statuses]]).
                    ;; A recording nothing could read and a recording with no speech
                    ;; in it are different facts, and neither is a blank.
                    :transcription-status (not-empty (str (:transcription-status att)))})
           (not vision?)
           (update acc :skipped conj {:path label :reason no-vision-reason :readable-blind? true})
           :else
           (let [wired (wire-image att opts)]
             (cond (nil? wired) (update acc
                                        :skipped
                                        conj
                                        {:path label :reason (unsupported-media-reason media-type)})
                   (:reason wired) (update acc :skipped conj {:path label :reason (:reason wired)})
                   :else (update acc :attached conj wired))))))
     {:attached [] :skipped []}
     (or images []))))
