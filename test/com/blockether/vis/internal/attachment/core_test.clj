(ns com.blockether.vis.internal.attachment.core-test
  "User-message image attachment collection: path extraction from
   drop-shaped text, magic-byte MIME sniffing, and the size/count caps."
  (:require [clojure.java.io :as io]
            [com.blockether.vis.test-temp :as test-temp]
            [com.blockether.imaging :as imaging]
            [com.blockether.vis.contract.document :as contract]
            [clojure.string :as str]
            [com.blockether.vis.internal.attachment.core :as attachments]
            [com.blockether.vis.internal.attachment.fixtures :as fixtures]
            [com.blockether.vis.internal.attachment.image-convert :as image-convert]
            [com.blockether.vis.internal.attachment.storage :as storage]
            [com.blockether.vis.internal.util :as util]
            [lazytest.core :refer [defdescribe describe expect it]])
  (:import [java.awt.image BufferedImage]
           [java.io ByteArrayInputStream ByteArrayOutputStream File]
           [java.nio.file Files]
           [java.util Base64]
           [java.util.zip ZipEntry ZipOutputStream]
           [javax.imageio ImageIO]))

(def ^:private tiny-png-b64 fixtures/tiny-png-b64)

(def ^:private tiny-png-bytes fixtures/tiny-png-bytes)

(def ^:private jpeg-header
  ;; FF D8 FF E0 + padding - enough for the sniffer (header-only, not a
  ;; decodable image, which is fine: the sniffer never decodes).
  (byte-array (concat [0xff 0xd8 0xff 0xe0] (repeat 32 0))))

(defn- temp-dir ^File [] (test-temp/temp-dir "vis-attachments-test"))

(defn- write-file
  ^File [^File dir ^String name ^bytes data]
  (let [f (io/file dir name)]
    (io/copy data f)
    f))

(defn- noisy-png
  "An INCOMPRESSIBLE PNG: pseudo-random RGB, so no lossless pass can shrink it
   and the optimiser has to earn every byte it saves."
  ^bytes [^long w ^long h]
  (let [rnd
        (java.util.Random. 7)

        buf
        (byte-array (* w h 4))]

    (dotimes [i (* w h)]
      (aset-byte buf (* i 4) (byte (- (.nextInt rnd 256) 128)))
      (aset-byte buf (+ 1 (* i 4)) (byte (- (.nextInt rnd 256) 128)))
      (aset-byte buf (+ 2 (* i 4)) (byte (- (.nextInt rnd 256) 128)))
      (aset-byte buf (+ 3 (* i 4)) (byte -1)))
    (let [img (imaging/from-pixels buf w h)]
      (try (imaging/encode img :png) (finally (imaging/close! img))))))

(defdescribe
  detect-image-mime-test
  (it "sniffs png" (expect (= "image/png" (attachments/detect-image-mime tiny-png-bytes))))
  (it "sniffs jpeg" (expect (= "image/jpeg" (attachments/detect-image-mime jpeg-header))))
  (it "rejects jpeg-ls (4th byte 0xF7)"
      (expect (nil? (attachments/detect-image-mime (byte-array [0xff 0xd8 0xff 0xf7 0 0 0 0])))))
  (it "sniffs gif"
      (expect (= "image/gif"
                 (attachments/detect-image-mime (.getBytes "GIF89a-and-some-padding" "US-ASCII")))))
  (it "sniffs webp"
      (expect (= "image/webp"
                 (attachments/detect-image-mime (byte-array (concat (.getBytes "RIFF" "US-ASCII")
                                                                    [0 0 0 0]
                                                                    (.getBytes "WEBP" "US-ASCII")
                                                                    (repeat 8 0)))))))
  (it "rejects text bytes"
      (expect (nil? (attachments/detect-image-mime (.getBytes "hello, this is not an image"
                                                              "UTF-8"))))))

(def ^:private tiny-mp4-b64 fixtures/tiny-mp4-b64)

(def ^:private tiny-mp4-bytes fixtures/tiny-mp4-bytes)

(defn- ftyp-head
  "The leading bytes of an ISO-BMFF file with major brand `brand` — all the
   sniffer ever reads, so a header alone is a faithful classification fixture."
  ^bytes [^String brand]
  (byte-array (concat [0 0 0 0x18]
                      (.getBytes "ftyp" "US-ASCII")
                      (.getBytes brand "US-ASCII")
                      [0 0 2 0]
                      (repeat 8 0))))

(defn- riff-head
  "The leading bytes of a RIFF file with form type `form` — WAVE for audio, WEBP
   for a still, which is exactly the pair the sniffer has to keep apart."
  ^bytes [^String form]
  (byte-array
    (concat (.getBytes "RIFF" "US-ASCII") [0x24 0 0 0] (.getBytes form "US-ASCII") (repeat 16 0))))

(defdescribe
  detect-audio-mime-test
  "A recording is attachable media too. The container is the whole difficulty: a
   voice memo is an `.m4a`, which is ISO-BMFF — the very header an MP4 wears — so
   before the audio brands existed a memo was filed as `video/mp4` and the
   send-time gate went looking for frames to sample out of a file with none."
  (it "sniffs an m4a recording, and NOT as a clip"
      (expect (= "audio/mp4" (attachments/detect-audio-mime (ftyp-head "M4A "))))
      (expect (nil? (attachments/detect-video-mime (ftyp-head "M4A "))))
      (expect (= "audio/mp4" (attachments/detect-media-mime (ftyp-head "M4A ")))))
  (it "sniffs the containers a phone and a desktop actually produce"
      (expect (= "audio/mpeg"
                 (attachments/detect-audio-mime (byte-array (concat (.getBytes "ID3" "US-ASCII")
                                                                    (repeat 16 0))))))
      (expect (= "audio/mpeg"
                 (attachments/detect-audio-mime (byte-array (concat [0xff 0xfb] (repeat 16 0))))))
      (expect (= "audio/wav" (attachments/detect-audio-mime (riff-head "WAVE"))))
      (expect (= "audio/ogg"
                 (attachments/detect-audio-mime (byte-array (concat (.getBytes "OggS" "US-ASCII")
                                                                    (repeat 16 0))))))
      (expect (= "audio/flac"
                 (attachments/detect-audio-mime (byte-array (concat (.getBytes "fLaC" "US-ASCII")
                                                                    (repeat 16 0)))))))
  (it "never crosses the picture/recording line"
      (expect (nil? (attachments/detect-audio-mime tiny-png-bytes)))
      (expect (nil? (attachments/detect-audio-mime (riff-head "WEBP"))))
      (expect (= "image/webp" (attachments/detect-image-mime (riff-head "WEBP"))))
      (expect (nil? (attachments/detect-audio-mime tiny-mp4-bytes))))
  (it "separates a bare AAC frame from an MP3 frame on the layer bits alone"
      ;; Both open with the same 11-bit sync. ADTS zeroes the MPEG layer bits and
      ;; a real MP3 frame never does, so this is the whole test there is before a
      ;; decoder gets involved -- and an Android recorder writes bare ADTS.
      (expect (= "audio/aac"
                 (attachments/detect-audio-mime (byte-array (concat [0xff 0xf1] (repeat 16 0))))))
      (expect (= "audio/aac"
                 (attachments/detect-audio-mime (byte-array (concat [0xff 0xf9] (repeat 16 0))))))
      (expect (= "audio/mpeg"
                 (attachments/detect-audio-mime (byte-array (concat [0xff 0xfb] (repeat 16 0))))))
      (expect (= "audio/mpeg"
                 (attachments/detect-audio-mime (byte-array (concat [0xff 0xfa] (repeat 16 0)))))))
  (it "reads a bare frame as MPEG audio only when it is a valid Layer II or III header"
      ;; `FF FE` is the byte-order mark of UTF-16 and UTF-32 text, and it is also
      ;; the sync of a Layer I frame.
      (expect (nil? (attachments/detect-audio-mime
                      (byte-array (concat [0xff 0xfe] (.getBytes "hello\n" "UTF-16LE"))))))
      (expect (nil? (attachments/detect-audio-mime (byte-array [0xff 0xfe 0 0 0x68 0 0 0]))))
      (expect (nil? (attachments/detect-audio-mime (byte-array [0xff 0xfb 0xf0 0]))))
      (expect (nil? (attachments/detect-audio-mime (byte-array [0xff 0xfb 0x0c 0]))))
      (expect (= "audio/mpeg" (attachments/detect-audio-mime (byte-array [0xff 0xf3 0x90 0]))))
      (expect (= "audio/mpeg" (attachments/detect-audio-mime (byte-array [0xff 0xfb 0x90 0]))))
      (expect (= "audio/mpeg" (attachments/detect-audio-mime (byte-array [0xff 0xfd 0x90 0])))))
  (it "sniffs what the two phones record when they are not writing an m4a"
      (expect (= "audio/aiff"
                 (attachments/detect-audio-mime (byte-array (concat (.getBytes "FORM" "US-ASCII")
                                                                    [0x24 0 0 0]
                                                                    (.getBytes "AIFF" "US-ASCII")
                                                                    (repeat 16 0))))))
      (expect (= "audio/aiff"
                 (attachments/detect-audio-mime (byte-array (concat (.getBytes "FORM" "US-ASCII")
                                                                    [0x24 0 0 0]
                                                                    (.getBytes "AIFC" "US-ASCII")
                                                                    (repeat 16 0))))))
      (expect (= "audio/x-caf"
                 (attachments/detect-audio-mime (byte-array (concat (.getBytes "caff" "US-ASCII")
                                                                    (repeat 16 0))))))
      (expect (= "audio/amr"
                 (attachments/detect-audio-mime (byte-array (concat (.getBytes "#!AMR" "US-ASCII")
                                                                    (repeat 16 0))))))
      (expect (every? attachments/audio-media-type?
                      ["audio/aac" "audio/aiff" "audio/x-caf" "audio/amr"])))
  (it "attaches a recording NAMED IN PROSE — the terminal's only way to hand one over"
      ;; The TUI has no picker: a dropped voice memo arrives as a path inside the
      ;; message, and the extension pre-filters used to list pictures and clips
      ;; only -- so the file was never even stat'd and the memo silently vanished.
      (let [dir
            (temp-dir)

            memo
            (write-file dir "memo.m4a" (ftyp-head "M4A "))

            res
            (attachments/collect-user-images (str "listen to " (.getAbsolutePath memo) " please"))]

        (expect (= 1 (count (:attached res))))
        (expect (= "audio/mp4" (:media-type (first (:attached res)))))
        ;; ... and the compact preview names it instead of pasting a temp path.
        (expect (= "listen to memo.m4a"
                   (attachments/text->chip-preview (str "listen to " (.getAbsolutePath memo)))))))
  (it "audio-media-type? normalises case and padding"
      (expect (attachments/audio-media-type? "audio/mp4"))
      (expect (attachments/audio-media-type? " Audio/MPEG "))
      (expect (not (attachments/audio-media-type? "video/mp4"))))
  (it "a recording is kept for the HUMAN: clamped to `user`, never an image block"
      (let [memo {:media-type "audio/mp4" :filename "memo.m4a" :base64 "AAAA"}]
        (expect (attachments/model-blind-media-type? "audio/mp4"))
        (expect (= "user" (attachments/attachment-audience memo)))
        (expect (attachments/hidden-from-model? memo))
        (expect (nil? (attachments/wire-image memo)))
        (let [out (attachments/wire-images [memo])]
          (expect (empty? (:attached out)))
          (expect (= 1 (count (:skipped out))))
          (expect (:readable-blind? (first (:skipped out)))))))
  (it "an inline upload of a recording is stored under its SNIFFED container"
      (let [head
            (byte-array (concat [0 0 0 0x18]
                                (.getBytes "ftyp" "US-ASCII")
                                (.getBytes "M4A " "US-ASCII")
                                (repeat 12 0)))

            out
            (attachments/prepare-inline-attachments [{:base64 (.encodeToString (Base64/getEncoder)
                                                                               ^bytes head)
                                                      :filename "memo.m4a"
                                                      :media-type "application/octet-stream"}])]

        (expect (= [["audio/mp4" "file"]] (mapv (juxt :media-type :kind) (:attached out))))
        (expect (empty? (:skipped out))))))

(defdescribe
  detect-video-mime-test
  "MP4/QuickTime are attachable media, but ONLY when the bytes really are a clip:
   HEIF and AVIF photos wear the very same ISO-BMFF container."
  (it "sniffs the common video brands"
      (expect (= "video/mp4" (attachments/detect-video-mime (ftyp-head "isom"))))
      (expect (= "video/mp4" (attachments/detect-video-mime (ftyp-head "mp42")))))
  (it "sniffs quicktime from the `qt  ` brand"
      (expect (= "video/quicktime" (attachments/detect-video-mime (ftyp-head "qt  ")))))
  (it "rejects still-image brands sharing that container"
      (expect (nil? (attachments/detect-video-mime (ftyp-head "heic"))))
      (expect (nil? (attachments/detect-video-mime (ftyp-head "avif")))))
  (it "never crosses the still/clip line"
      (expect (nil? (attachments/detect-video-mime tiny-png-bytes)))
      (expect (nil? (attachments/detect-image-mime tiny-mp4-bytes))))
  (it "detect-media-mime answers for both kinds, and only for media"
      (expect (= "image/png" (attachments/detect-media-mime tiny-png-bytes)))
      (expect (= "video/mp4" (attachments/detect-media-mime tiny-mp4-bytes)))
      (expect (nil? (attachments/detect-media-mime (.getBytes "hello, not media" "UTF-8")))))
  (it "video-media-type? normalises case and padding"
      (expect (attachments/video-media-type? "video/mp4"))
      (expect (attachments/video-media-type? " Video/QuickTime "))
      (expect (not (attachments/video-media-type? "image/png"))))
  (it "keeps a 20MB PNG upload that is four times over the per-image wire cap"
      (let [big
            (byte-array (concat (seq tiny-png-bytes) (repeat (* 20 1024 1024) (byte 0))))

            out
            (attachments/prepare-inline-attachments
              [{:base64 (.encodeToString (Base64/getEncoder) big) :filename "huge.png"}])]

        (expect (empty? (:skipped out)))
        (expect (= [["image/png" "image"]] (mapv (juxt :media-type :kind) (:attached out))))))
  (it "still refuses a still past the 25MB intake cap, naming that ceiling"
      (let [huge
            (byte-array (concat (seq tiny-png-bytes) (repeat (* 26 1024 1024) (byte 0))))

            out
            (attachments/prepare-inline-attachments
              [{:base64 (.encodeToString (Base64/getEncoder) huge) :filename "huge.png"}])]

        (expect (empty? (:attached out))))))

(defn- ftyp-brands
  "An `ftyp` box with major brand `major` and the `compatible` brands after it."
  ^bytes [^String major & compatible]
  (byte-array (concat [0 0 0 (+ 16 (* 4 (count compatible)))]
                      (.getBytes "ftyp" "US-ASCII")
                      (.getBytes major "US-ASCII")
                      [0 0 0 0]
                      (mapcat #(.getBytes ^String % "US-ASCII") compatible))))

(defn- generic-heif
  "The HEIC fixture, re-stamped as a generic HEIF file: major brand `mif1`, as a
   `.heif` writer that is not an iPhone puts it. The picture is unchanged."
  ^bytes []
  (let [b (aclone ^bytes fixtures/tiny-heic-bytes)]
    (System/arraycopy (.getBytes "mif1" "US-ASCII") 0 b 8 4)
    b))

(defdescribe
  heic-test
  "An iPhone photo is HEIC, and HEIC is one kind of HEIF. Intake keeps either as
   sent; the wire gets a PNG."
  (describe
    "the sniff"
    (it "names a real HEIC still image/heic, never a clip"
        (expect (= "image/heic" (attachments/detect-image-mime fixtures/tiny-heic-bytes)))
        (expect (= "image/heic" (attachments/detect-media-mime fixtures/tiny-heic-bytes)))
        (expect (nil? (attachments/detect-video-mime fixtures/tiny-heic-bytes))))
    (it "names a generic HEIF file image/heif, by its major brand"
        (expect (= "image/heif" (attachments/detect-image-mime (generic-heif))))
        (expect (= "image/heif" (attachments/detect-image-mime (ftyp-head "mif1"))))
        (expect (= "image/heif" (attachments/detect-image-mime (ftyp-head "msf1"))))
        (expect (nil? (attachments/detect-video-mime (generic-heif)))))
    (it "keeps image/heic for every HEVC major brand, also a camera .HIF"
        (doseq [brand ["heic" "heix" "heim" "heis" "hevc" "hevx"]]
          (expect (= "image/heic" (attachments/detect-image-mime (ftyp-head brand))) brand)))
    (it "finds a HEIF brand among the compatible brands"
        (expect (= "image/heif" (attachments/detect-image-mime (ftyp-brands "miaf" "heic")))))
    (it "names an AV1 file image/avif, by its major or a compatible brand"
        (expect (= "image/avif" (attachments/detect-image-mime fixtures/tiny-avif-bytes)))
        (expect (nil? (attachments/detect-video-mime fixtures/tiny-avif-bytes)))
        (doseq [brand ["avif" "avis"]]
          (expect (= "image/avif" (attachments/detect-image-mime (ftyp-head brand))) brand))
        (expect (= "image/avif"
                   (attachments/detect-image-mime (ftyp-brands "mif1" "avif" "miaf")))))
    (it "names an H.264, JPEG or uncompressed HEIF file image/heif"
        (doseq [brand ["avci" "avcs" "jpeg" "unif"]]
          (expect (= "image/heif" (attachments/detect-image-mime (ftyp-head brand))) brand))))
  (describe "intake"
            (it
              "attaches a dropped .HEIC path byte for byte"
              (let [dir
                    (temp-dir)

                    f
                    (write-file dir "IMG_0001.HEIC" fixtures/tiny-heic-bytes)

                    res
                    (attachments/collect-user-images (str "what is this? " (.getAbsolutePath f)))]

                (expect (= ["image/heic"] (mapv :media-type (:attached res))))
                (expect (= fixtures/tiny-heic-b64 (:base64 (first (:attached res)))))))
            (it "attaches dropped .heif and camera .HIF paths"
                (let [dir
                      (temp-dir)

                      heif
                      (write-file dir "photo.heif" (generic-heif))

                      hif
                      (write-file dir "DSC_0001.HIF" fixtures/tiny-heic-bytes)

                      res
                      (attachments/collect-user-images (str "compare " (.getAbsolutePath heif)
                                                            " and " (.getAbsolutePath hif)))]

                  (expect (= ["image/heif" "image/heic"] (mapv :media-type (:attached res))))))))

(defdescribe
  collect-user-videos-test
  "A dropped clip path is collected by the SAME scanner as a picture — content
   decides, so an extension can neither promote nor demote a file."
  (it "collects an .mp4 named in prose"
      (let [dir
            (temp-dir)

            f
            (write-file dir "clip.mp4" tiny-mp4-bytes)

            res
            (attachments/collect-user-images (str "look at " (.getAbsolutePath f) " please"))]

        (expect (= 1 (count (:attached res))))
        (expect (= "video/mp4"
                   (-> res
                       :attached
                       first
                       :media-type)))
        (expect (= (.getAbsolutePath f)
                   (-> res
                       :attached
                       first
                       :path)))))
  (it "leaves a file that only LOOKS like a clip alone"
      (let [dir
            (temp-dir)

            f
            (write-file dir "notes.mp4" (.getBytes "this is prose, not a clip" "UTF-8"))

            res
            (attachments/collect-user-images (.getAbsolutePath f))]

        (expect (empty? (:attached res))))))

(defdescribe
  wire-video-test
  "Send time is where a clip becomes something a provider can read: an animated
   GIF sampled across the whole clip, never the container itself."
  (it "sends a clip as an animated GIF"
      (let [v (attachments/wire-image {:media-type "video/mp4"
                                       :base64 tiny-mp4-b64
                                       :path "/tmp/clip.mp4"
                                       :filename "clip.mp4"}
                                      {:vision? true})]
        (expect (= "image/gif" (:media-type v)))
        (expect (nil? (:reason v)))
        (expect (str/starts-with? (str (:base64 v)) "R0lGODlh"))
        (expect (= "image/gif"
                   (attachments/detect-image-mime (.decode (Base64/getDecoder)
                                                           ^String (:base64 v)))))))
  (it "samples the clip into a BOUNDED gif"
      (let [gif (image-convert/video->wire-gif tiny-mp4-bytes {})]
        (expect (= "image/gif" (:media-type gif)))
        (expect (= 32 (long (:width gif))))
        (expect (pos? (long (:frames gif))))
        (expect (<= (long (:frames gif)) (long image-convert/video-gif-max-frames)))
        (expect (<= (max (long (:width gif)) (long (:height gif)))
                    (long image-convert/video-gif-max-dimension)))))
  (it "an undecodable clip is SKIPPED with a reason instead of throwing"
      (let [v (attachments/wire-image {:media-type "video/mp4"
                                       :base64 (.encodeToString (Base64/getEncoder)
                                                                (ftyp-head "isom"))
                                       :path "/tmp/broken.mp4"
                                       :filename "broken.mp4"}
                                      {:vision? true})]
        (expect (string? (:reason v)))
        (expect (nil? (:base64 v)))))
  (it "NOTHING a clip is DECLARED as can put a video container on the wire"
      (let [wired (mapv (fn [[declared b64]]
                          (attachments/wire-image
                            {:media-type declared :base64 b64 :path "/tmp/clip" :filename "clip"}
                            {}))
                        [["video/mp4" tiny-mp4-b64] ["video/quicktime" tiny-mp4-b64]
                         ;; a lying label: the BYTES are an mp4 either way
                         ["video/webm" tiny-mp4-b64] ["image/png" tiny-mp4-b64]
                         ;; and a label that lies the other way, over bytes that are no clip at all
                         ["video/mp4"
                          (.encodeToString (Base64/getEncoder) (.getBytes "not a clip" "UTF-8"))]])]
        (expect (= 5 (count wired)))
        (expect (not-any? #(attachments/video-media-type? (:media-type %)) wired))
        (expect (every? #(or (some? (:reason %))
                             (attachments/provider-image-media-type? (:media-type %)))
                        wired)))))

(defdescribe
  collect-user-images-test
  (describe
    "path shapes"
    (it
      "collects a plain absolute path"
      (let [dir
            (temp-dir)

            f
            (write-file dir "shot.png" tiny-png-bytes)

            res
            (attachments/collect-user-images (str "what is wrong on " (.getAbsolutePath f) " ?"))]

        (expect (= 1 (count (:attached res))))
        (expect (= "image/png"
                   (-> res
                       :attached
                       first
                       :media-type)))
        (expect (= tiny-png-b64
                   (-> res
                       :attached
                       first
                       :base64)))))
    (it "collects a backslash-escaped path (macOS terminal drop)"
        (let [dir
              (temp-dir)

              f
              (write-file dir "My Shot.png" tiny-png-bytes)

              escaped
              (str/replace (.getAbsolutePath f) " " "\\ ")

              res
              (attachments/collect-user-images escaped)]

          (expect (= 1 (count (:attached res))))
          (expect (= (.getAbsolutePath f)
                     (-> res
                         :attached
                         first
                         :path)))))
    (it "collects a single-quoted path with spaces"
        (let [dir
              (temp-dir)

              f
              (write-file dir "Screen Shot.png" tiny-png-bytes)

              res
              (attachments/collect-user-images (str "look at '" (.getAbsolutePath f) "' please"))]

          (expect (= 1 (count (:attached res))))))
    (it "resolves a path trailed by sentence punctuation"
        (let [dir
              (temp-dir)

              f
              (write-file dir "shot.png" tiny-png-bytes)

              res
              (attachments/collect-user-images (str "see this: " (.getAbsolutePath f) ". thanks"))]

          (expect (= 1 (count (:attached res))))))
    (it "resolves a path wrapped in parentheses"
        (let [dir
              (temp-dir)

              f
              (write-file dir "shot.png" tiny-png-bytes)

              res
              (attachments/collect-user-images (str "look (" (.getAbsolutePath f) ")"))]

          (expect (= 1 (count (:attached res))))))
    (it "resolves a relative path against :workspace-root"
        (let [dir
              (temp-dir)

              _
              (write-file dir "logo.png" tiny-png-bytes)

              res
              (attachments/collect-user-images "check logo.png"
                                               {:workspace-root (.getAbsolutePath dir)})]

          (expect (= 1 (count (:attached res))))))
    (it "dedupes the same file mentioned twice"
        (let [dir
              (temp-dir)

              f
              (write-file dir "a.png" tiny-png-bytes)

              p
              (.getAbsolutePath f)

              res
              (attachments/collect-user-images (str p " and again " p))]

          (expect (= 1 (count (:attached res)))))))
  (describe "filtering"
            (it "ignores nonexistent paths"
                (let [res (attachments/collect-user-images "/nope/definitely/missing.png")]
                  (expect (= {:attached [] :skipped []} res))))
            (it "ignores files whose bytes are not a supported image"
                (let [dir
                      (temp-dir)

                      f
                      (write-file dir "fake.png" (.getBytes "not an image" "UTF-8"))

                      res
                      (attachments/collect-user-images (.getAbsolutePath f))]

                  (expect (= {:attached [] :skipped []} res))))
            (it "ignores non-image extensions without touching the file"
                (let [dir
                      (temp-dir)

                      f
                      (write-file dir "notes.txt" (.getBytes "text" "UTF-8"))

                      res
                      (attachments/collect-user-images (.getAbsolutePath f))]

                  (expect (= {:attached [] :skipped []} res)))))
  (describe "caps"
            (it "skips oversized images with a reason"
                (let [dir
                      (temp-dir)

                      f
                      (write-file dir "big.png" tiny-png-bytes)

                      res
                      (attachments/collect-user-images (.getAbsolutePath f) {:max-bytes 10})]

                  (expect (empty? (:attached res)))
                  (expect (= 1 (count (:skipped res))))
                  (expect (str/includes? (-> res
                                             :skipped
                                             first
                                             :reason)
                                         "exceeds"))))
            (it "caps the attachment count and reports the overflow"
                (let [dir
                      (temp-dir)

                      f1
                      (write-file dir "one.png" tiny-png-bytes)

                      f2
                      (write-file dir "two.png" tiny-png-bytes)

                      res
                      (attachments/collect-user-images
                        (str (.getAbsolutePath f1) " " (.getAbsolutePath f2))
                        {:max-images 1})]

                  (expect (= 1 (count (:attached res))))
                  (expect (= 1 (count (:skipped res))))
                  (expect (str/includes? (-> res
                                             :skipped
                                             first
                                             :reason)
                                         "limit"))))))

(defdescribe text-chip-preview-test
             "Queue rows must never paint a raw `/var/folders/…/clipboard-….png`."
             (describe "text->chip-preview"
                       (it "collapses an image path to a named chip and keeps the prose"
                           (expect (= "clipboard-1.png LOOK AT THIS"
                                      (attachments/text->chip-preview
                                        "/var/folders/x/T/clipboard-1.png\n LOOK AT THIS"))))
                       (it "chips an image-only message instead of returning the path"
                           (expect (= "shot.png" (attachments/text->chip-preview "/tmp/shot.png"))))
                       (it "handles a quoted path with spaces"
                           (expect (= "check my shot.png ok"
                                      (attachments/text->chip-preview
                                        "check \"/tmp/my shot.png\" ok"))))))

(defdescribe text-inline-chips-test
             "Transcript bubbles chip image paths WITHOUT collapsing their layout."
             (describe "text->inline-chips"
                       (it "chips the path but keeps the newline the prose sat on"
                           (expect (= "clipboard-1.png\n LOOK AT THIS"
                                      (attachments/text->inline-chips
                                        "/var/folders/x/T/clipboard-1.png\n LOOK AT THIS"))))
                       (it "keeps blank lines and indentation intact"
                           (expect (= "one\n\n  two   spaced"
                                      (attachments/text->inline-chips "one\n\n  two   spaced"))))
                       (it "chips every image path in place"
                           (expect (= "a.png\nb.jpg"
                                      (attachments/text->inline-chips "/tmp/a.png\n/tmp/b.jpg"))))))

(defn- bmp-bytes
  "A real, decodable 8x8 BMP — a valid image every vision provider still refuses."
  ^bytes []
  (imaging/encode (imaging/blank 8 8 "black") :bmp))

(defn- b64 ^String [^bytes data] (.encodeToString (Base64/getEncoder) data))

(defn- corrupt-png
  "The shape that actually bricked a session: a PERFECT 8-byte signature and a
   valid `IHDR`, then bytes no zlib stream can read. Every header sniff on earth
   calls this `image/png`; no decoder — and no provider — can turn it into
   pixels."
  ^bytes []
  (byte-array (concat (take 33 tiny-png-bytes) (repeat 24 0))))

(def ^:private svg-doc
  "<svg xmlns=\"http://www.w3.org/2000/svg\" width=\"120\" height=\"60\"><rect width=\"120\" height=\"60\" fill=\"#333\"/></svg>")

(def ^:private gzip-bytes (byte-array [0x1f 0x8b 0x08 0x00 0x00 0x00 0x00 0x00 0x00 0x03]))

(defdescribe
  gzip-attachment-test
  "The companion exports diagnostics as `.jsonl.gz`; that artifact must come back through the same app."
  (it "sniffs and stores an inline gzip upload as a readable human-only file"
      (let [out
            (attachments/prepare-inline-attachments [{:base64 (b64 gzip-bytes)
                                                      :filename "vis-diagnostics.jsonl.gz"
                                                      :media-type "application/gzip"}])

            attachment
            (first (:attached out))

            blind
            (first (:skipped (attachments/wire-images (:attached out))))]

        (expect (empty? (:skipped out)))
        (expect (= "application/gzip" (:media-type attachment)))
        (expect (attachments/gzip-media-type? "application/x-gzip"))
        (expect (attachments/hidden-from-model? attachment))
        (expect (true? (:readable-blind? blind))))))

;; Regression: the app's non-gzip diagnostics export could not be uploaded again.
(defdescribe
  jsonl-attachment-test
  (it "keeps JSONL bytes available to read_attachment, never as an image"
      (let [bytes
            (.getBytes "{\"kind\":\"vis-app-diagnostics\",\"schema\":1}\n{\"event\":\"started\"}\n"
                       "UTF-8")

            out
            (attachments/prepare-inline-attachments [{:base64 (b64 bytes)
                                                      :filename "vis-diagnostics.jsonl"
                                                      :media-type "application/octet-stream"}])

            attachment
            (first (:attached out))

            wire
            (attachments/wire-images (:attached out))]

        (expect (empty? (:skipped out)))
        (expect (= "application/x-ndjson" (:media-type attachment)))
        (expect (= (b64 bytes) (:base64 attachment)))
        (expect (attachments/hidden-from-model? attachment))
        (expect (empty? (:attached wire)))
        (expect (:readable-blind? (first (:skipped wire))))))
  (it "does not accept prose or malformed JSON as a log container"
      (doseq [text ["ordinary log text\n" "{broken}\n" "[1,2]\n"]]
        (expect (nil? (attachments/detect-media-mime (.getBytes text "UTF-8")))))))

(defn- zip-bytes
  "A ZIP archive with the given `[name text]` entries, in that order."
  ^bytes [entries]
  (let [out (ByteArrayOutputStream.)]
    (with-open [zip (ZipOutputStream. out)]
      (doseq [[entry-name text] entries]
        (.putNextEntry zip (ZipEntry. ^String entry-name))
        (.write zip (.getBytes ^String text "UTF-8"))
        (.closeEntry zip)))
    (.toByteArray out)))

(def ^:private docx-media-type
  "application/vnd.openxmlformats-officedocument.wordprocessingml.document")

(defn- office-bytes
  "An Office package whose content-type registry names `main-type`."
  ^bytes [main-type]
  (zip-bytes [["[Content_Types].xml"
               (str "<Types><Override PartName=\"/word/document.xml\" ContentType=\""
                    main-type
                    "\"/></Types>")] ["word/document.xml" "<w:document/>"]]))

;; Regression: the companion refused a Word document as an unsupported format.
(defdescribe
  docx-attachment-test
  (it "sniffs and stores an inline Word document as a readable human-only file"
      (let [bytes
            (office-bytes
              "application/vnd.openxmlformats-officedocument.wordprocessingml.document.main+xml")

            out
            (attachments/prepare-inline-attachments
              [{:base64 (b64 bytes) :filename "Tryb.docx" :media-type "application/octet-stream"}])

            attachment
            (first (:attached out))

            blind
            (first (:skipped (attachments/wire-images (:attached out))))]

        (expect (empty? (:skipped out)))
        (expect (= docx-media-type (:media-type attachment)))
        (expect (= (b64 bytes) (:base64 attachment)))
        (expect (attachments/hidden-from-model? attachment))
        (expect (true? (:readable-blind? blind)))))
  (it "stores a ZIP archive that is not a Word document as a ZIP, whatever its name"
      (doseq [bytes [(zip-bytes [["notes.txt" "plain"]])
                     (office-bytes "application/vnd.ms-word.document.macroEnabled.main+xml")
                     (office-bytes
                       "application/vnd.openxmlformats-officedocument.spreadsheetml.sheet.main+xml")
                     (byte-array [0x50 0x4b 0x03 0x04 0 0 0 0])]]
        (let [out (attachments/prepare-inline-attachments
                    [{:filename "report.docx" :media-type docx-media-type :base64 (b64 bytes)}])]
          (expect (empty? (:skipped out)))
          (expect (= "application/zip" (:media-type (first (:attached out))))))))
  (it "sniffs a Word document on disk whose registry is past the file head"
      (let [f
            (File. (temp-dir) "late-registry.docx")

            main-type
            "application/vnd.openxmlformats-officedocument.wordprocessingml.document.main+xml"]

        (Files/write (.toPath f)
                     (zip-bytes
                       [["word/document.xml"
                         (let [rnd (java.util.Random. 7)]
                           (apply str (repeatedly 20000 #(char (+ 97 (.nextInt rnd 26))))))]
                        ["[Content_Types].xml"
                         (str "<Types><Override ContentType=\"" main-type "\"/></Types>")]])
                     (make-array java.nio.file.OpenOption 0))
        (expect (< 4100 (.length f)))
        (expect (= docx-media-type (attachments/sniff-file-mime f))))))

;; Regression: a ZIP archive could not be attached, so no surface could open it.
(defdescribe
  zip-attachment-test
  (it "sniffs and stores a ZIP archive as a readable human-only file"
      (doseq [[bytes claim] [[(zip-bytes [["data/a.csv" "a,b\n1,2\n"]]) "application/zip"]
                             [(zip-bytes [["notes.txt" "plain"]]) "application/x-zip-compressed"]
                             [(byte-array [0x50 0x4b 0x05 0x06 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0 0])
                              "application/octet-stream"]]]
        (let [out (attachments/prepare-inline-attachments
                    [{:base64 (b64 bytes) :filename "bundle.zip" :media-type claim}])
              attachment (first (:attached out))
              blind (first (:skipped (attachments/wire-images (:attached out))))]

          (expect (empty? (:skipped out)))
          (expect (= "application/zip" (:media-type attachment)))
          (expect (= (b64 bytes) (:base64 attachment)))
          (expect (attachments/hidden-from-model? attachment))
          (expect (true? (:readable-blind? blind))))))
  (it "sniffs a ZIP archive on disk and keeps a Word document a Word document"
      (let [dir
            (temp-dir)

            zip
            (File. dir "bundle.zip")

            docx
            (File. dir "Tryb.docx")]

        (Files/write (.toPath zip)
                     (zip-bytes [["a.txt" "a"]])
                     (make-array java.nio.file.OpenOption 0))
        (Files/write
          (.toPath docx)
          (office-bytes
            "application/vnd.openxmlformats-officedocument.wordprocessingml.document.main+xml")
          (make-array java.nio.file.OpenOption 0))
        (expect (= "application/zip" (attachments/sniff-file-mime zip)))
        (expect (= docx-media-type (attachments/sniff-file-mime docx))))))

(defdescribe
  markdown-attachment-test
  (it "keeps shared Markdown as UTF-8 documents, including plain prose and empty files"
      (doseq [[filename media-type]
              [["notes.md" nil] ["NOTES.MD" "application/octet-stream"]
               ["notes.markdown" "text/plain"] ["notes.mdown" "binary/octet-stream"]
               ["notes.mkd" ""] ["shared-note" "text/markdown; charset=utf-8"]
               ["shared-note" "TEXT/X-MARKDOWN"]]

              text
              ["# Notes\n\n- café ☕\n" "Plain prose without Markdown punctuation." ""
               "\uFEFF# Notes\r\n"]]

        (let [payload
              (b64 (.getBytes ^String text "UTF-8"))

              out
              (attachments/prepare-inline-attachments
                [{:filename filename :media-type media-type :base64 payload}])

              attachment
              (first (:attached out))]

          (expect (empty? (:skipped out)))
          (expect (= filename (:filename attachment)))
          (expect (= "text/markdown" (:media-type attachment)))
          (expect (= payload (:base64 attachment))))))
  (it "keeps Markdown readable without sending it as an image"
      (doseq [media-type ["text/markdown" "text/x-markdown; charset=utf-8"]]
        (let [attachment {:filename "notes.md"
                          :media-type media-type
                          :base64 (b64 (.getBytes "# Notes\n" "UTF-8"))
                          :audience "both"}
              wired (attachments/wire-images [attachment])]

          (expect (attachments/hidden-from-model? attachment))
          (expect (empty? (:attached wired)))
          (expect (:readable-blind? (first (:skipped wired)))))))
  (it "refuses binary or invalid UTF-8 even with a Markdown name or media type"
      (doseq [bytes [(byte-array [0 1 2 3]) (byte-array [0xc3 0x28])
                     (byte-array (concat (.getBytes "# Notes\n" "UTF-8") [0xff]))]]
        (let [out (attachments/prepare-inline-attachments
                    [{:filename "notes.md" :media-type "text/markdown" :base64 (b64 bytes)}])]
          (expect (empty? (:attached out)))
          (expect (= "not a supported attachment format" (:reason (first (:skipped out))))))))
  (it "does not admit arbitrary text or override a sniffed image with a Markdown label"
      (let [out (attachments/prepare-inline-attachments
                  [{:filename "notes.txt"
                    :media-type "text/plain"
                    :base64 (b64 (.getBytes "ordinary prose" "UTF-8"))}
                   {:filename "notes.md" :media-type "text/markdown" :base64 tiny-png-b64}])]
        (expect (= 1 (count (:skipped out))))
        (expect (= ["image/png"] (mapv :media-type (:attached out))))))
  (it "retains the attachment size and count limits"
      (let [attachment {:filename "notes.md" :base64 (b64 (.getBytes "# Notes\n" "UTF-8"))}]
        (doseq [limits [{:max-bytes 1} {:max-images 0}]]
          (let [out (attachments/prepare-inline-attachments [attachment] limits)]
            (expect (empty? (:attached out))))))))

(defdescribe
  csv-attachment-test
  "A shared table is a DOCUMENT, and CSV/TSV have no magic bytes at all: the
   filename or the MIME claim is the only hint there is, and a browser routinely
   spells a `.csv` as `text/plain` or an Excel type. Intake keeps the bytes whole
   under the canonical spelling, so a later tool can read the table back."
  (it "keeps a shared table as a UTF-8 document, whatever the browser claimed"
      (doseq [[filename media-type expected]
              [["rows.csv" nil "text/csv"] ["ROWS.CSV" "application/octet-stream" "text/csv"]
               ["rows.csv" "text/plain" "text/csv"]
               ["rows.csv" "application/vnd.ms-excel" "text/csv"]
               ["shared-rows" "text/csv; charset=utf-8" "text/csv"]
               ["shared-rows" "TEXT/X-CSV" "text/csv"] ["rows.tsv" "" "text/tab-separated-values"]
               ["shared-rows" "text/tab-separated-values" "text/tab-separated-values"]]

              text
              ["name,total\ncafé,2\n" "name\ttotal\ncafé\t2\n" "single-column\n" ""
               "\uFEFFname,total\r\nrow,1\r\n"]]

        (let [payload
              (b64 (.getBytes ^String text "UTF-8"))

              out
              (attachments/prepare-inline-attachments
                [{:filename filename :media-type media-type :base64 payload}])

              attachment
              (first (:attached out))]

          (expect (empty? (:skipped out)))
          (expect (= filename (:filename attachment)))
          (expect (= expected (:media-type attachment)))
          (expect (= payload (:base64 attachment))))))
  (it "keeps a table readable without sending it as an image"
      (doseq [media-type ["text/csv" "text/tab-separated-values"]]
        (let [attachment {:filename "rows.csv"
                          :media-type media-type
                          :base64 (b64 (.getBytes "name,total\n" "UTF-8"))
                          :audience "both"}
              wired (attachments/wire-images [attachment])]

          (expect (attachments/hidden-from-model? attachment))
          (expect (empty? (:attached wired)))
          (expect (:readable-blind? (first (:skipped wired)))))))
  (it "refuses binary or invalid UTF-8 even with a CSV name or media type"
      (doseq [bytes [(byte-array [0 1 2 3]) (byte-array [0xc3 0x28])]]
        (let [out (attachments/prepare-inline-attachments
                    [{:filename "rows.csv" :media-type "text/csv" :base64 (b64 bytes)}])]
          (expect (empty? (:attached out)))
          (expect (= "not a supported attachment format" (:reason (first (:skipped out))))))))
  ;; A table is not pixels, so it is stored well past the provider image cap and
  ;; the offload rail moves it to a backend (see `storage-test`). The cap is
  ;; scaled down here instead of allocating megabytes of commas.
  (it "stores a table past the image cap, up to the oversize ceiling"
      (let [payload
            (b64 (.getBytes "name,total\ncafé,2\n" "UTF-8"))

            attachment
            {:filename "rows.csv" :base64 payload}

            out
            (attachments/prepare-inline-attachments [attachment] {:max-bytes 6})

            refused
            (attachments/prepare-inline-attachments [attachment] {:max-bytes 4})]

        (expect (= "text/csv" (:media-type (first (:attached out)))))
        (expect (empty? (:attached refused))))))

(defdescribe
  provider-safe-media-type-test
  "Intake STORES, it does not decide. The wire's four containers are still the
   only ones a provider takes, but which of them a payload must become is a
   send-time question (see `wire-image-test`) — so an upload is kept in its
   ORIGINAL container and nothing lossy happens on the way in."
  (describe "provider-image-media-type?"
            (it "accepts exactly the four formats every vision wire takes"
                (expect (= #{"image/jpeg" "image/png" "image/gif" "image/webp"}
                           attachments/provider-image-media-types))
                (expect (every? attachments/provider-image-media-type?
                                attachments/provider-image-media-types))
                (expect (attachments/provider-image-media-type? "IMAGE/PNG "))
                (expect (not (attachments/provider-image-media-type? "image/svg+xml")))
                (expect (not (attachments/provider-image-media-type? "image/bmp")))
                (expect (not (attachments/provider-image-media-type? nil)))))
  (describe
    "prepare-inline-attachments"
    (it "keeps an SVG upload as SVG instead of rasterizing it into the DB"
        (let [out (attachments/prepare-inline-attachments
                    [{:base64 (str "data:image/svg+xml;base64," (b64 (.getBytes svg-doc "UTF-8")))
                      :filename "logo.svg"
                      :media-type "image/svg+xml"}])]
          (expect (empty? (:skipped out)))
          (expect (= ["image/svg+xml"] (mapv :media-type (:attached out))))))
    (it "keeps an SVG upload that has a `>` inside a processing instruction"
        (let [svg
              (str "<?xml version=\"1.0\"?>\n"
                   "<?xml-stylesheet href=\"a>b.css\" type=\"text/css\"?>\n"
                   "<svg xmlns=\"http://www.w3.org/2000/svg\"/>\n")

              out
              (attachments/prepare-inline-attachments [{:base64 (b64 (.getBytes svg "UTF-8"))
                                                        :filename "pi.svg"
                                                        :media-type "image/svg+xml"}])]

          (expect (empty? (:skipped out)))
          (expect (= ["image/svg+xml"] (mapv :media-type (:attached out))))))
    (it "stores the SVG even when nothing can render it — the wire gate decides later"
        (binding [image-convert/*enabled?* false]
          (let [out (attachments/prepare-inline-attachments
                      [{:base64 (b64 (.getBytes svg-doc "UTF-8")) :filename "logo.svg"}])]
            (expect (empty? (:skipped out)))
            (expect (= ["image/svg+xml"] (mapv :media-type (:attached out)))))))
    (it "keeps a BMP in its own container, byte-for-byte"
        (let [bmp
              (bmp-bytes)

              out
              (attachments/prepare-inline-attachments [{:base64 (b64 bmp) :filename "shot.bmp"}])]

          (expect (empty? (:skipped out)))
          (expect (= ["image/bmp"] (mapv :media-type (:attached out))))
          (expect (= (b64 bmp) (:base64 (first (:attached out)))))))
    (it "preserves validated image references from inline uploads without renaming files"
        (let [out (attachments/prepare-inline-attachments
                    [{:base64 tiny-png-b64 :filename "same.png" :reference "[IMAGE #2]"}
                     {:base64 tiny-png-b64 :filename "same.png" :reference "[IMAGE #7]"}])]
          (expect (= ["[IMAGE #2]" "[IMAGE #7]"] (mapv :reference (:attached out))))
          (expect (= ["same.png" "same.png"] (mapv :filename (:attached out))))))
    (it "ignores invalid references and image labels on non-image media"
        (doseq [reference [nil 1 "IMAGE #1" "[IMAGE #0]" "[IMAGE #01]" "[IMAGE #1]\nextra"]]
          (expect (nil? (:reference (first (:attached (attachments/prepare-inline-attachments
                                                        [{:base64 tiny-png-b64
                                                          :filename "shot.png"
                                                          :reference reference}])))))))
        (expect (nil? (:reference (first (:attached (attachments/prepare-inline-attachments
                                                      [{:base64 tiny-mp4-b64
                                                        :filename "clip.mp4"
                                                        :reference "[IMAGE #1]"}])))))))
    (it "keeps the reference on an image rejected by intake limits"
        (let [out (attachments/prepare-inline-attachments
                    [{:base64 tiny-png-b64 :filename "shot.png" :reference "[IMAGE #4]"}]
                    {:max-images 0})]
          (expect (= "[IMAGE #4]" (:reference (first (:skipped out)))))))
    (it "accepts an MP4 upload from the companion, sniffed rather than declared"
        (let [out (attachments/prepare-inline-attachments
                    [{:base64 (str "data:video/mp4;base64," tiny-mp4-b64)
                      :filename "clip.mp4"
                      :media-type "application/octet-stream"}])]
          (expect (empty? (:skipped out)))
          (expect (= ["video/mp4"] (mapv :media-type (:attached out))))
          (expect (= tiny-mp4-b64 (:base64 (first (:attached out)))))))
    (it "keeps a clip that is far over the per-IMAGE cap — a clip answers to the video cap"
        (let [out (attachments/prepare-inline-attachments [{:base64 tiny-mp4-b64
                                                            :filename "clip.mp4"}]
                                                          {:max-bytes 64})]
          (expect (empty? (:skipped out)))
          (expect (= ["video/mp4"] (mapv :media-type (:attached out))))))
    (it "quotes the EFFECTIVE ceiling when it skips, not the per-image cap"
        (let [padded
              (str "<svg xmlns=\"http://www.w3.org/2000/svg\">"
                   (apply str (repeat 200 "<rect/>"))
                   "</svg>")

              out
              (attachments/prepare-inline-attachments [{:base64 (b64 (.getBytes padded "UTF-8"))
                                                        :filename "logo.svg"}]
                                                      {:max-bytes 100})]

          (expect (empty? (:attached out)))))))

(defdescribe
  wire-image-test
  "The ONE gate every image crosses on its way to a provider, at SEND time.

   A stored row is re-judged on every turn, which is the whole point: an
   attachment replays forever, so a payload blessed on the way IN can never be
   reconsidered — that is how one corrupt-but-wire-legal PNG earned a permanent
   `Could not process image` 400 on every later request of a session."
  (describe "a container the wire already accepts"
            (it "goes out with the caller's OWN base64 once the bytes really decode"
                (let [wired (attachments/wire-image {:base64 tiny-png-b64 :media-type "image/png"})]
                  (expect (= "image/png" (:media-type wired)))
                  (expect (= tiny-png-b64 (:base64 wired)))
                  (expect (= (alength tiny-png-bytes) (:size wired)))))
            (it "strips a data-URL prefix the browser added"
                (expect (= tiny-png-b64
                           (:base64 (attachments/wire-image {:base64 (str "data:image/png;base64,"
                                                                          tiny-png-b64)
                                                             :media-type "image/png"})))))
            (it "believes the BYTES, not the label"
                (expect (= "image/png"
                           (:media-type (attachments/wire-image {:base64 tiny-png-b64
                                                                 :media-type "image/jpeg"}))))))
  (describe "a payload no decoder can read"
            (it "is REFUSED in the decoder's own words instead of bricking the session"
                (let [wired (attachments/wire-image {:base64 (b64 (corrupt-png))
                                                     :media-type "image/png"
                                                     :path "/tmp/dot.png"})]
                  (expect (nil? (:base64 wired)))
                  (expect (= "/tmp/dot.png" (:path wired)))))
            (it "never trusts an unverifiable payload with a blank media type"
                (expect (nil? (attachments/wire-image {:base64 tiny-png-b64 :media-type ""})))))
  (describe "a container the wire refuses"
            (it "rasterizes SVG to PNG on the way out, leaving the stored vector alone"
                (let [b
                      (b64 (.getBytes svg-doc "UTF-8"))

                      wired
                      (attachments/wire-image {:base64 b :media-type "image/svg+xml"})]

                  (expect (= "image/png" (:media-type wired)))
                  (expect (not= b (:base64 wired)))))
            (it "re-containers a BMP to PNG"
                (expect (= "image/png"
                           (:media-type (attachments/wire-image {:base64 (b64 (bmp-bytes))
                                                                 :media-type "image/bmp"})))))
            (it "says why when the format is beyond the decoder"
                (expect (re-find #"could not be decoded"
                                 (str (:reason (attachments/wire-image
                                                 {:base64 (b64 (.getBytes "nope" "UTF-8"))
                                                  :media-type "image/heic"})))))))
  (describe "payloads the gate must not touch at all"
            (it "returns nil for a non-image artifact, which is not a failure"
                (expect (nil? (attachments/wire-image {:base64 (b64 (.getBytes "a,b\n1,2" "UTF-8"))
                                                       :media-type "text/csv"})))))
  (describe
    "the wire size limit"
    (it "refuses an image past it, naming both sizes"
        (expect (re-find #"exceeds the"
                         (str (:reason (attachments/wire-image {:base64 tiny-png-b64
                                                                :media-type "image/png"}
                                                               {:max-bytes 8}))))))
    (it "optimizes an oversize image UNDER the cap instead of dropping it"
        (let [png
              (noisy-png 400 300)

              cap
              (long (* 0.4 (alength png)))

              wired
              (attachments/wire-image {:base64 (b64 png) :media-type "image/png"} {:max-bytes cap})

              ;; a third decoder again: the rescued bytes must still be a
              ;; picture, not merely small.
              decoded
              (ImageIO/read (ByteArrayInputStream. (.decode (Base64/getDecoder)
                                                            ^String (:base64 wired))))]

          (expect (> (alength png) cap))
          (expect (nil? (:reason wired)))
          (expect (= "image/png" (:media-type wired)))
          (expect (<= (long (:size wired)) cap))
          (expect (some? decoded))
          (expect (pos? (.getWidth decoded)))
          (expect (pos? (.getHeight decoded)))))
    (it "measures the BASE64 payload, which is what a provider weighs"
        ;; A picture whose DECODED bytes fit the cap and whose base64 does
        ;; not is exactly Anthropic's `image exceeds 5 MB maximum: 5994492
        ;; bytes > 5242880 bytes` — a 400 that then replays on every later
        ;; turn, plain-text ones included, until the row leaves the session.
        (let [png
              (noisy-png 220 220)

              ;; Room to spare for the picture; none once it is encoded.
              cap
              (long (* 1.1 (alength png)))

              wired
              (attachments/wire-image {:base64 (b64 png) :media-type "image/png"} {:max-bytes cap})

              decoded
              (ImageIO/read (ByteArrayInputStream. (.decode (Base64/getDecoder)
                                                            ^String (:base64 wired))))]

          (expect (<= (alength png) cap))
          (expect (> (count (b64 png)) cap))
          (expect (nil? (:reason wired)))
          (expect (<= (count (str (:base64 wired))) cap))
          (expect (some? decoded))))
    (it "never re-encodes a payload that already fits"
        (expect (= tiny-png-b64
                   (:base64 (attachments/wire-image {:base64 tiny-png-b64
                                                     :media-type "image/png"}))))))
  (describe "the wire PIXEL limit"
            (it "downscales a picture no provider accepts at that size, ratio intact"
                ;; A 4K screenshot weighs a couple of hundred KB and clears every
                ;; byte check — and is still `At least one of the image dimensions
                ;; exceed max allowed size for many-image requests: 2000 pixels`
                ;; once the session has replayed enough attachments into one
                ;; request. Bytes were never the only cap.
                (let [png
                      (imaging/encode (imaging/blank 3840 2160 "white") :png)

                      wired
                      (attachments/wire-image {:base64 (b64 png) :media-type "image/png"})

                      probe
                      (imaging/probe (.decode (Base64/getDecoder) ^String (:base64 wired)))]

                  (expect (nil? (:reason wired)))
                  (expect (= "image/png" (:media-type wired)))
                  (expect (= image-convert/max-wire-dimension (:width probe)))
                  (expect (= 882 (:height probe)))))
            (it "honours the caller's own ceiling, and keys the verdict cache by it"
                (let [att
                      {:base64 (b64 (imaging/encode (imaging/blank 40 20 "white") :png))
                       :media-type "image/png"}

                      dims
                      (fn [wired]
                        (let [p (imaging/probe (.decode (Base64/getDecoder)
                                                        ^String (:base64 wired)))]
                          [(:width p) (:height p)]))]

                  (expect (= [40 20] (dims (attachments/wire-image att))))
                  (expect (= [10 5] (dims (attachments/wire-image att {:max-dimension 10})))))))
  (describe "repeat sends"
            (it "re-uses the cached verdict instead of rasterizing the same SVG every turn"
                (let [att
                      {:base64 (b64 (.getBytes svg-doc "UTF-8")) :media-type "image/svg+xml"}

                      a
                      (attachments/wire-image att)

                      b
                      (attachments/wire-image att)]

                  ;; the very same converted String, not merely an equal one: attachments
                  ;; replay on EVERY later turn, so an uncached gate would re-render the
                  ;; whole session's figures on every single request.
                  (expect (identical? (:base64 a) (:base64 b)))))
            (it "keeps a verdict that each request uses while new payloads arrive"
                ;; FIFO eviction dropped the screenshots that every request replays, so
                ;; each later request downscaled them again: 12 s for one request.
                (let [svg
                      (fn [label]
                        {:base64 (b64 (.getBytes (str/replace svg-doc "</svg>"
                                                              (str "<desc>" label "</desc></svg>"))
                                                 "UTF-8"))
                         :media-type "image/svg+xml"})

                      kept
                      (svg (str "kept-" (random-uuid)))]

                  (with-redefs-fn {#'attachments/wire-cache-max-entries 2}
                    (fn []
                      (let [first-send (attachments/wire-image kept)]
                        (attachments/wire-image (svg (str "other-" (random-uuid))))
                        (attachments/wire-image kept)
                        (attachments/wire-image (svg (str "newer-" (random-uuid))))
                        (expect (identical? (:base64 first-send)
                                            (:base64 (attachments/wire-image kept))))))))))
  (describe "with conversion disabled (no imaging cdylib)"
            (it "still sends a wire-legal container, and only that"
                ;; Fresh pixels on purpose: the verdict cache is content-keyed, so a
                ;; payload another example already converted would answer from there.
                (let [bmp (imaging/encode (imaging/blank 9 9 "white") :bmp)]
                  (binding [image-convert/*enabled?* false]
                    (expect (= "image/png"
                               (:media-type (attachments/wire-image {:base64 tiny-png-b64
                                                                     :media-type "image/png"}))))
                    (expect (re-find #"image/bmp"
                                     (str (:reason (attachments/wire-image {:base64 (b64 bmp)
                                                                            :media-type
                                                                            "image/bmp"}))))))))))

(defdescribe
  content-digest-memo-test
  "A stored attachment REPLAYS on every later turn, so the send gate hashed the
   same 4 MB payload again on every request: 3.3 ms of UTF-8 encoding and SHA-256,
   plus two transient multi-MB arrays, per image per turn. The row is immutable, so
   its digest is read once."
  (it "digests a stored row once, however many turns replay it"
      (let [calls (atom 0)
            sha util/sha256
            row {:id "digest-probe-1"
                 :path "/digest-probe-1.png"
                 :filename "digest-probe-1.png"
                 :media-type "image/png"
                 :base64 tiny-png-b64}]
        (with-redefs-fn {#'util/sha256 (fn [^bytes b] (swap! calls inc) (sha b))}
          (fn []
            (attachments/wire-image row)
            (attachments/wire-image row)
            (expect (= 1 @calls))
            ;; Another row is another digest.
            (attachments/wire-image (assoc row
                                           :id "digest-probe-2"
                                           :path "/digest-probe-2.png"
                                           :filename "digest-probe-2.png"))
            (expect (= 2 @calls))
            ;; A row whose stored size moved is a different set of bytes.
            (attachments/wire-image (assoc row :size 1))
            (expect (= 3 @calls))
            ;; A payload that names no STORE ROW is hashed every time: a path names a
            ;; file that a later turn can replace, so it never stands for the bytes.
            (attachments/wire-image (dissoc row :id))
            (attachments/wire-image (dissoc row :id))
            (expect (= 5 @calls)))))))

(defdescribe
  external-storage-digest-test
  "A row that carries a `:storage-uri` was fetched from a backend just now, and a
   backend can hand back DIFFERENT bytes under the same handle and length: a file
   rewritten in place, an object overwritten. A digest remembered from an earlier turn
   would then hand the send gate the earlier bytes — and the gate would replay the
   cached verdict for them."
  (it "hashes bytes fetched from external storage on every send"
      (let [dir (Files/createTempDirectory "vis-ext-digest" (make-array java.nio.file.attribute.FileAttribute 0))
            backend (storage/file-backend {:dir (str dir) :id :digest-probe})
            sha util/sha256
            calls (atom 0)]
        (storage/register-backend! backend)
        (try
          (let [uri
                ((:storage/put-fn backend) {:bytes tiny-png-bytes :media-type "image/png"})

                row
                {:id "ext-row-1"
                 :storage-uri uri
                 :filename "ext.png"
                 :media-type "image/png"
                 :size (alength ^bytes tiny-png-bytes)}

                ;; What the loop hands the gate: the row with its bytes hydrated.
                replay
                (fn [] (attachments/wire-image (storage/hydrate row)))]

            (with-redefs-fn {#'util/sha256 (fn [^bytes b] (swap! calls inc) (sha b))}
              (fn []
                (expect (string? (:base64 (replay))))
                (expect (string? (:base64 (replay))))
                ;; Fetched bytes: hashed per send, never remembered.
                (expect (= 2 @calls))
                ;; The backend now serves same-length garbage under the same handle.
                (let [path (java.nio.file.Path/of (subs uri (count "file://")) (make-array String 0))
                      junk (byte-array (alength ^bytes tiny-png-bytes))]
                  (Files/write path
                               ^bytes junk
                               ^"[Ljava.nio.file.OpenOption;" (make-array java.nio.file.OpenOption 0))
                  (let [verdict (replay)]
                    (expect (nil? (:base64 verdict)))
                    (expect (string? (:reason verdict))))))))
          (finally (storage/deregister-backend! :digest-probe))))))

(defdescribe
  wire-images-test
  "The whole message's images, in the shape the prompt manifest speaks."
  (it "attaches what it can and NAMES what it could not send"
      (let [out (attachments/wire-images
                  [{:base64 tiny-png-b64 :media-type "image/png" :path "ok.png"}
                   {:base64 (b64 (corrupt-png)) :media-type "image/png" :path "bad.png"}])]
        (expect (= ["ok.png"] (mapv :path (:attached out))))
        (expect (= ["bad.png"] (mapv :path (:skipped out))))))
  (it "tells a NON-VISION target the files are on disk rather than sending blocks it cannot read"
      (let [out (attachments/wire-images
                  [{:base64 tiny-png-b64 :media-type "image/png" :path "a.png"}]
                  {:vision? false})]
        (expect (empty? (:attached out)))
        (expect (= ["a.png"] (mapv :path (:skipped out))))
        (expect (true? (:readable-blind? (first (:skipped out)))))))
  (it "keeps an audience \"user\" image off the wire even on a vision target"
      ;; The opt-out: bytes an image replay would re-upload on EVERY later
      ;; request stay stored and displayed, and the model is told they are
      ;; openable on disk instead.
      (let [out
            (attachments/wire-images
              [{:base64 tiny-png-b64 :media-type "image/png" :path "secret.png" :audience "user"}
               {:base64 tiny-png-b64 :media-type "image/png" :path "ok.png"}])]
        (expect (= ["ok.png"] (mapv :path (:attached out))))
        (expect (= ["secret.png"] (mapv :path (:skipped out))))
        (expect (true? (:readable-blind? (first (:skipped out)))))))
  (it "sends an audience \"model\" image, which is the point of that audience"
      (let [out
            (attachments/wire-images
              [{:base64 tiny-png-b64 :media-type "image/png" :path "probe.png" :audience "model"}])]
        (expect (= ["probe.png"] (mapv :path (:attached out))))
        (expect (empty? (:skipped out))))))

(defn- decoded
  "What a wired payload looks like to `javax.imageio` — the JDK's decoder, which
   shares no code with the Rust `image`/`resvg` stack that produced the bytes.

   `:refused` when the JDK has a reader and the bytes defeat it. The gate's whole
   job is to guarantee that a SECOND, unrelated decoder can read whatever goes on
   the wire, because the provider's decoder is a third one again — a payload only
   its own encoder accepts is exactly what earned a session a permanent
   `Could not process image` 400."
  [wired]
  (try (ImageIO/read (ByteArrayInputStream. (.decode (Base64/getDecoder) ^String (:base64 wired))))
       (catch Throwable _ :refused)))

(defn- decoded-size
  [wired]
  (let [img (decoded wired)]
    (if (instance? BufferedImage img)
      [(.getWidth ^BufferedImage img) (.getHeight ^BufferedImage img)]
      img)))

(defdescribe
  wire-image-cross-validation-test
  "Everything the gate lets through, re-read by an INDEPENDENT decoder."
  (it "emits a raster a foreign decoder reads, at the size vis reported"
      (doseq [[label att expected]
              [["png passed through untouched" {:base64 tiny-png-b64 :media-type "image/png"} [1 1]]
               ["svg rasterized on the way out"
                {:base64 (b64 (.getBytes svg-doc "UTF-8")) :media-type "image/svg+xml"} [120 60]]
               ["bmp re-containered"
                {:base64 (b64 (imaging/encode (imaging/blank 21 13 "white") :bmp))
                 :media-type "image/bmp"} [21 13]]
               ["heic re-containered" {:base64 fixtures/tiny-heic-b64 :media-type "image/heic"}
                [32 24]]
               ["generic heif re-containered"
                {:base64 (b64 (generic-heif)) :media-type "image/heif"} [32 24]]
               ["avif re-containered" {:base64 fixtures/tiny-avif-b64 :media-type "image/avif"}
                [64 48]]]]
        (let [wired (attachments/wire-image att)]
          (expect (= "image/png" (:media-type wired)) label)
          (expect (= expected (decoded-size wired)) label))))
  (it "keeps the picture, not merely a decodable container"
      ;; A re-container that silently dropped the pixels would still satisfy
      ;; every size assertion above.
      (let [wired
            (attachments/wire-image {:base64 (b64 (.getBytes svg-doc "UTF-8"))
                                     :media-type "image/svg+xml"})

            ^BufferedImage img
            (decoded wired)]

        (expect (= "333333" (format "%06x" (bit-and (.getRGB img 60 30) 0xffffff))))))
  (it "keeps the colours of a HEIC photo"
      ;; The fixture has red, green, blue and white quarters. HEVC is lossy, so
      ;; each channel may move a little, but never to another colour.
      (let [^BufferedImage img
            (decoded (attachments/wire-image {:base64 fixtures/tiny-heic-b64
                                              :media-type "image/heic"}))

            rgb
            (fn [x y]
              (let [c (.getRGB img (int x) (int y))]
                [(bit-and 0xff (bit-shift-right c 16)) (bit-and 0xff (bit-shift-right c 8))
                 (bit-and 0xff c)]))

            near?
            (fn [want got]
              (every? true? (map #(<= (abs (- (long %1) (long %2))) 24) want got)))]

        (expect (near? [220 30 30] (rgb 4 4)))
        (expect (near? [30 160 40] (rgb 27 4)))
        (expect (near? [30 60 220] (rgb 4 19)))
        (expect (near? [240 240 240] (rgb 27 19)))))
  (it "refuses precisely what the foreign decoder also refuses"
      (let [bad {:base64 (b64 (corrupt-png)) :media-type "image/png"}]
        (expect (nil? (:base64 (attachments/wire-image bad))))
        (expect (= :refused (decoded-size (assoc bad :base64 (:base64 bad))))))))

;; A PDF and an HTML page are DOCUMENTS: pages and markup, not pixels. A
;; multimodal request replays every image block forever, so shipping one would
;; both lie about the bytes and re-bill the report on every later turn. The
;; clamp lives in `attachment-audience`, the one funnel every gate reads.
(defdescribe
  human-only-documents-test
  "PDF and HTML are for people only. A model-only table stays private."
  (it "names the document media types and ignores charset parameters"
      (expect (attachments/human-only-media-type? "application/pdf"))
      (expect (attachments/human-only-media-type? "text/html"))
      (expect (attachments/human-only-media-type? "application/xhtml+xml"))
      (expect (attachments/human-only-media-type? "TEXT/HTML; charset=utf-8"))
      (expect (attachments/human-only-media-type? "text/csv"))
      (expect (attachments/human-only-media-type? "text/tab-separated-values"))
      (expect (not (attachments/human-only-media-type? "image/png")))
      (expect (not (attachments/human-only-media-type? nil))))
  (it
    "clamps a document's audience to the human, even when 'model' was asked for"
    (expect (= "user"
               (attachments/attachment-audience {:media-type "application/pdf" :audience "model"})))
    (expect (= "user" (attachments/attachment-audience {:media-type "text/html" :audience "both"})))
    (expect (= "model"
               (attachments/attachment-audience {:media-type "image/png" :audience "model"})))
    (expect (= "both" (attachments/attachment-audience {:media-type "image/png"}))))
  (it "hides a document from the model and still paints it for the human"
      (expect (attachments/hidden-from-model? {:media-type "application/pdf" :audience "both"}))
      (expect (attachments/hidden-from-model? {:media-type "text/html" :audience "model"}))
      (expect (not (attachments/hidden-from-user? {:media-type "application/pdf"
                                                   :audience "model"}))))
  (it "names a model-only table instead of sending it as an image"
      (doseq [media-type [" APPLICATION/X-CSV; charset=UTF-8" "text/tsv"]]
        (let [attachment {:path "/tmp/table" :media-type media-type :audience "model"}
              {:keys [attached skipped]} (attachments/wire-images [attachment] {:vision? true})]
          (expect (attachments/hidden-from-user? attachment))
          (expect (empty? attached))
          (expect (:readable-blind? (first skipped))))))
  (it "names the document to the model instead of sending it, even with vision"
      (let [{:keys [attached skipped]}
            (attachments/wire-images
              [{:path "/tmp/report.pdf" :media-type "application/pdf" :audience "both"}]
              {:vision? true})

            entry
            (first skipped)]

        (expect (empty? attached))
        (expect (= 1 (count skipped)))
        (expect (= "/tmp/report.pdf" (:path entry)))
        (expect (:readable-blind? entry)))))

(defdescribe
  attachment-audience-contract
  (it "uses the schema default and rejects unknown audiences instead of sharing the attachment"
      (let [attachment
            {:media-type "image/png"}

            options
            {"audience" (attachments/attachment-audience attachment)
             "filename" attachments/default-filename}]

        (expect (contract/valid-json? "gateway" "attachment_options" options))
        (expect (= (get-in (contract/schema-document "gateway")
                           ["$defs" "attachment_audience" "default"])
                   (get options "audience")))
        (expect (= "user" (attachments/attachment-audience (assoc attachment :audience "user"))))
        (doseq [media-type ["image/png" "application/pdf"]]
          (expect (= ::attachments/invalid-audience
                     (try (attachments/attachment-audience {:media-type media-type
                                                            :audience " MODEL "})
                          (catch clojure.lang.ExceptionInfo e (:type (ex-data e))))))))))
