(ns com.blockether.vis.internal.attachment.audio-compact-test
  "A stored recording becomes small 16 kHz mono audio with its duration and waveform."
  (:require [com.blockether.vis.internal.attachment.audio-compact :as audio-compact]
            [com.blockether.vis.internal.speech.transcode :as transcode]
            [lazytest.core :refer [defdescribe expect it]])
  (:import (java.nio ByteBuffer ByteOrder)
           (java.nio.charset StandardCharsets)))

(defn- wav
  "A 48 kHz stereo 16-bit WAV of `seconds`: silent in its first half, a loud tone after."
  ^bytes [seconds]
  (let [rate 48000
        frames (* rate (long seconds))
        data (* frames 4)
        b (.order (ByteBuffer/allocate (+ 44 data)) ByteOrder/LITTLE_ENDIAN)
        ascii #(.put b (.getBytes ^String % StandardCharsets/US_ASCII))]
    (ascii "RIFF") (.putInt b (+ 36 data)) (ascii "WAVE")
    (ascii "fmt ") (.putInt b 16) (.putShort b 1) (.putShort b 2) (.putInt b rate)
    (.putInt b (* rate 4)) (.putShort b 4) (.putShort b 16)
    (ascii "data") (.putInt b data)
    (dotimes [i frames]
      (let [v (if (< i (quot frames 2)) 0 (short (* 20000 (Math/sin (/ (* 2 Math/PI 440 i) rate)))))]
        (.putShort b (short v))
        (.putShort b (short v))))
    (.array b)))

(defdescribe
  waveform-test
  (it "scales the loudest part of each bar to 100"
      (expect (= [0 50 100] (audio-compact/waveform [0.0 0.0 1.0 2.0 4.0 3.0] 3)))
      (expect (= [0 0] (audio-compact/waveform [0.0 0.0] 120)))
      (expect (= [] (audio-compact/waveform [] 120)))))

(defdescribe
  prepare-test
  (it "makes a recording 16 kHz mono AAC and measures it"
      (when (transcode/ffmpeg-path)
        (let [data (wav 2)
              {:keys [duration peaks media-type] ^bytes small :bytes} (audio-compact/prepare data)]
          (expect (< 1.9 (double duration) 2.1))
          (expect (= 40 (count peaks)))
          (expect (every? #(<= % 5) (take 18 peaks)))
          (expect (= 100 (apply max peaks)))
          (expect (= "audio/mp4" media-type))
          (expect (< (alength small) (quot (alength data) 10)))
          (expect (= "ftyp" (String. small 4 4 StandardCharsets/US_ASCII))))))
  (it "keeps bytes that are no recording"
      (expect (nil? (audio-compact/prepare (.getBytes "no audio" StandardCharsets/UTF_8))))))

(defdescribe
  early-prepare-test
  (it "gives the compactor the upload's finished result, so the bytes are encoded once"
      (let [calls (atom 0)
            data (.getBytes "a recording" StandardCharsets/UTF_8)]
        (with-redefs [audio-compact/prepare (fn [_] (swap! calls inc) {:duration 1.0})]
          (audio-compact/start! data)
          (expect (= [true {:duration 1.0}] (audio-compact/take-prepared data)))
          (expect (nil? (audio-compact/take-prepared data)))
          (expect (= 1 @calls)))))
  (it "has no result for bytes that no upload started"
      (expect (nil? (audio-compact/take-prepared (byte-array [1 2 3]))))))
