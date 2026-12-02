(ns com.blockether.vis.internal.attachment.audio-compact
  "Make one stored recording small, and measure it.

   A phone records a voice memo at 48 kHz in stereo, about 80 kbit/s: a 45-minute
   memo is 28 MB. Parakeet reads 16 kHz mono, and speech at 16 kHz mono AAC of
   24 kbit/s is about 3 kB/s: the same memo is about 8 MB. A client downloads it
   about three times faster, and the transcriber reads exactly what it needs.

   [[prepare]] runs one `ffmpeg` with two outputs. The first is the small AAC
   recording in an MP4 box with its index at the start (`faststart`), so a player
   can start before the end has arrived. The second is 8 kHz PCM on a pipe. From
   it come the duration and the loudness bars of the waveform, so a client can
   show both before it reads one byte of the audio.

   This is lossy, by intent: the stored recording is the small one. The words and
   their times do not change, because the times of the speech stay the same."
  (:require [com.blockether.vis.internal.paths :as paths]
            [com.blockether.vis.internal.speech.transcode :as transcode]
            [taoensso.telemere :as tel])
  (:import (java.io File FileOutputStream InputStream)
           (java.nio.file Files)
           (java.security MessageDigest)
           (java.util HexFormat)
           (java.util.concurrent Callable ExecutorService Executors Future ThreadFactory TimeUnit)))

(set! *warn-on-reflection* true)

(def media-type "The media type of a compacted recording." "audio/mp4")

(def ^:private sample-rate "The sample rate of the stored recording, in Hz." 16000)

(def ^:private bitrate "The AAC bit rate of the stored recording." "24k")

;; The `fast` coder of the AAC encoder: a 45-minute memo took 3 s, not 8 s, with the
;; same size, length and signal-to-noise ratio as the default `twoloop` coder.

(def ^:private level-rate "The sample rate of the PCM that the bars come from, in Hz." 8000)

(def ^:private window "The samples of one loudness level: 50 ms." 400)

(def bars "The count of loudness bars of a waveform." 120)

(def ^:private kept-share
  "The compacted recording replaces the original only below this share of its size.
   A memo that is small already keeps its own bytes."
  0.8)

(def ^:private timeout-ms
  "The longest run of one `ffmpeg`. A two-hour memo takes about 40 s; a process that
   runs longer is stuck and is stopped, so that it cannot hold the janitor."
  (* 10 60 1000))

(defn- levels
  "The RMS loudness of each [[window]] of the 16-bit little-endian mono samples on
   `in`, and the count of samples: `[levels samples]`."
  [^InputStream in]
  (let [buffer (byte-array (* 2 (long window)))]
    (loop [found (transient []) samples 0]
      (let [n (.readNBytes in buffer 0 (alength buffer))]
        (if (< n 2)
          [(persistent! found) samples]
          (let [count (quot n 2)
                energy (loop [i 0 sum 0.0]
                         (if (< i count)
                           (let [lo (bit-and (aget buffer (* 2 i)) 0xFF)
                                 hi (aget buffer (inc (* 2 i)))
                                 v (double (bit-or (bit-shift-left hi 8) lo))]
                             (recur (inc i) (+ sum (* v v))))
                           sum))]

            (recur (conj! found (Math/sqrt (/ energy count))) (+ samples count))))))))

(defn waveform
  "At most `n` loudness bars from `levels`, from 0 to 100, with the loudest bar at 100.
   Each bar is the loudest level of its part of the recording."
  [levels n]
  (let [total (count levels)
        n (min (long n) total)]
    (if (zero? n)
      []
      (let [peaks (mapv (fn [^long i]
                          (let [from (quot (* i total) n)
                                to (max (inc from) (quot (* (inc i) total) n))]
                            (reduce max 0.0 (subvec levels from to))))
                        (range n))
            top (reduce max 0.0 peaks)]

        (if (pos? top)
          (mapv #(long (Math/round (* 100.0 (/ (double %) top)))) peaks)
          (vec (repeat n 0)))))))

(defn- command
  [ffmpeg ^File in ^File out]
  [ffmpeg "-v" "error" "-nostdin" "-y" "-i" (str in)
   "-vn" "-map_metadata" "-1" "-ac" "1" "-ar" (str sample-rate)
   "-c:a" "aac" "-aac_coder" "fast" "-b:a" bitrate "-movflags" "+faststart" (str out)
   "-vn" "-ac" "1" "-ar" (str level-rate) "-f" "s16le" "pipe:1"])

(defn- run-ffmpeg!
  "Run `command` and answer `[exit levels samples]`. A watchdog stops a run that
   takes longer than [[timeout-ms]]."
  [command]
  (let [^Process process (.start (doto (ProcessBuilder. ^java.util.List command)
                                   (.redirectError java.lang.ProcessBuilder$Redirect/DISCARD)))
        watchdog (doto (Thread. ^Runnable
                                (fn []
                                  (try (when-not (.waitFor process timeout-ms TimeUnit/MILLISECONDS)
                                         (.destroyForcibly process))
                                       (catch InterruptedException _ nil))))
                   (.setDaemon true)
                   (.start))]

    (try (let [[found samples] (with-open [in (.getInputStream process)] (levels in))]
           [(.waitFor process) found samples])
         (finally (.interrupt watchdog)
                  (.destroyForcibly process)))))

(defn prepare
  "The compacted recording of `data` and its measures, or nil when this machine has
   no `ffmpeg` or `ffmpeg` cannot read `data`. Answers `{:duration :peaks}` with the
   duration in seconds and [[bars]] loudness bars, and with `:bytes` and
   `:media-type` when the compacted recording is smaller than [[kept-share]] of
   `data`. Never throws."
  [^bytes data]
  (when-let [ffmpeg (transcode/ffmpeg-path)]
    (let [dir (paths/temp-dir)
          ^File in (File/createTempFile "vis-recording" ".audio" dir)
          ^File out (File/createTempFile "vis-recording" ".m4a" dir)]

      (try (with-open [o (FileOutputStream. in)] (.write o data))
           (let [[exit found samples] (run-ffmpeg! (command ffmpeg in out))
                 compact (when (zero? (long exit)) (Files/readAllBytes (.toPath out)))]

             (if (and compact (pos? (long samples)))
               (cond-> {:duration (/ (Math/round (* 100.0 (/ (double samples) level-rate))) 100.0)
                        :peaks (waveform found bars)}
                 (< (alength ^bytes compact) (* kept-share (alength data)))
                 (assoc :bytes compact :media-type media-type))
               (do (tel/log! {:level :warn
                              :id ::unreadable
                              :data {:exit exit :size (alength data)}
                              :msg "ffmpeg could not read a stored recording; it stays as it is"})
                   nil)))
           (catch Exception e
             (tel/log! {:level :warn :id ::failed :error e :msg "A stored recording stays as it is"})
             nil)
           (finally (.delete in) (.delete out))))))

(def ^:private early-ttl-ms
  "How long an early result waits for the compactor. An upload waits as long for its turn."
  (* 10 60 1000))

(defonce ^:private early-runs
  ;; One run at a time: two uploads must not start two encoders next to the transcriber.
  (delay (Executors/newSingleThreadExecutor
           (reify ThreadFactory
             (newThread [_ r] (doto (Thread. r "vis-recording-early") (.setDaemon true)))))))

(defonce ^:private early
  ;; SHA-256 of the original bytes -> {:at ms :run Future of [[prepare]]}.
  (atom {}))

(defn- digest
  ^String [^bytes data]
  (.formatHex (HexFormat/of) (.digest (MessageDigest/getInstance "SHA-256") data)))

(defn start!
  "Start [[prepare]] of `data` now, before its turn stores it. An upload holds the
   bytes about 2 s before the row exists, so [[take-prepared]] then gives the
   compactor a finished result. Never throws."
  [^bytes data]
  (try (let [k (digest data)
             now (System/currentTimeMillis)]
         (swap! early
                (fn [runs]
                  (cond-> (into {}
                                (remove (fn [[_ {:keys [at]}]] (> (- now (long at)) (long early-ttl-ms))))
                                runs)
                    (not (contains? runs k))
                    (assoc k {:at now
                              :run (.submit ^ExecutorService @early-runs
                                            ^Callable (fn [] (prepare data)))})))))
       (catch Exception e
         (tel/log! {:level :warn :id ::early-failed :error e :msg "A recording is prepared later"}))))

(defn take-prepared
  "`[true result]` with the result of an early [[prepare]] of `data`, which it then
   forgets, or nil when no early run has these bytes."
  [^bytes data]
  (when (seq @early)
    (let [k (digest data)
          [before _] (swap-vals! early dissoc k)]
      (when-let [{:keys [^Future run]} (get before k)]
        [true (try (.get run) (catch Exception _ nil))]))))

