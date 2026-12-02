(ns com.blockether.vis.internal.speech.tts-test
  (:require [clojure.java.io :as io]
            [com.blockether.vis.test-temp :as test-temp]
            [clojure.string :as str]
            [com.blockether.vis.internal.speech.assets :as assets]
            [com.blockether.vis.internal.speech.sherpa :as sherpa]
            [com.blockether.vis.internal.speech.tts :as tts]
            [com.blockether.vis.internal.speech.voices :as voices]
            [com.blockether.vis.internal.util :as util]
            [lazytest.core :refer [defdescribe it expect]]
            [taoensso.telemere :as tel])
  (:import [java.util.concurrent CountDownLatch TimeUnit]))

(defn- ex-data-of [f] (try (f) nil (catch clojure.lang.ExceptionInfo e (ex-data e))))

(defdescribe synthesis-diagnostics-test
             (it "correlates start and completion without logging spoken content"
                 (let [{:keys [signals value]}
                       (tel/with-signals (with-redefs-fn {#'tts/synthesize-impl! (fn [_ _]
                                                                                   :audio)}
                                           #(tts/synthesize! :piper {:text "private speech"})))

                       data
                       (mapv :data signals)]

                   (expect (= :audio value))
                   (expect (= [::tts/synthesis-start ::tts/synthesis-done] (mapv :id signals)))
                   (expect (apply = (map :synthesis-id data)))
                   (expect (seq (:caller-stack (first data))))
                   (expect (not (str/includes? (pr-str data) "private speech")))))
             (it "logs failure type without exception content and preserves the exception"
                 (let [failure
                       (ex-info "private speech" {})

                       {:keys [signals value]}
                       (tel/with-signals (try (with-redefs-fn {#'tts/synthesize-impl! (fn [_ _]
                                                                                        (throw
                                                                                          failure))}
                                                #(tts/synthesize! :piper {:text "private speech"}))
                                              (catch Throwable t t)))]

                   (expect (identical? failure value))
                   (expect (= [::tts/synthesis-start ::tts/synthesis-failed] (mapv :id signals)))
                   (expect (not (str/includes? (pr-str (map :data signals)) "private speech"))))))

(defdescribe pocket-live-model-test
             (it "keeps the verified sample rate with the open model"
                 (let [opens (atom 0)
                       cached (atom nil)
                       bundle {:model (Object.) :sample-rate 24000}]
                   (with-redefs [tts/live-ready? (constantly true)
                                 sherpa/ensure-native! (constantly nil)
                                 tts/live-model cached
                                 tts/open-live-model! (fn [] (swap! opens inc) bundle)]
                     (expect (= {:ready true} (tts/prepare-live!)))
                     (expect (identical? bundle (#'tts/loaded-live!)))
                     (expect (= 1 @opens))))))

(defdescribe
  catalogue-test
  (it "ships the reference clips of Kyutai's voice catalogue, and resolves each to a file"
      ;; A pocket voice IS a reference clip. These six are Kyutai's own recordings
      ;; under CC BY 4.0 or CC0, fetched by `bin/make-voice-clips`. jean and cosette
      ;; are CC BY-NC, so they stay out.
      (with-redefs [voices/imported (constantly [])]
        (let [ids ["alba" "marius" "javert" "fantine" "eponine" "azelma"]]
          (expect (= ids (mapv :id (:voices (tts/pocket-clips-asset)))))
          (expect (every? :clip-text (:voices (tts/pocket-clips-asset))))
          (expect (= ids (mapv :id (tts/pocket-voices)))))
        ;; the catalogue never says which file backs a voice
        (expect (not-any? :clip (tts/pocket-voices)))
        (expect (every? #(str/ends-with? (:clip %) ".wav") (tts/pocket-voice-catalogue)))))
  (it "lets an imported clip stand in for one that shipped"
      ;; Somebody who names their own recording after a shipped voice meant their
      ;; own recording - and a catalogue with the same id twice is a picker bug.
      (with-redefs [tts/pocket-clips-asset
                    (constantly {:id "pocket-voice-clips"
                                 :install-dir "pocket-voice-clips"
                                 :voices
                                 [{:id "alba" :label "Alba (English)" :clip "voices/alba.wav"}]})

                    assets/install-dir
                    (constantly "/models/pocket")

                    voices/imported
                    (constantly [{:id "alba"
                                  :label "Mine"
                                  :clip "/home/somebody/.vis/voices/alba.wav"
                                  :is-imported true}])]

        (expect (= ["alba"] (mapv :id (tts/pocket-voices))))
        (expect (= "Mine" (:label (first (tts/pocket-voices)))))
        (expect (true? (:is-imported (first (tts/pocket-voices)))))
        (expect (= "/home/somebody/.vis/voices/alba.wav"
                   (:clip (first (tts/pocket-voice-catalogue)))))))
  (it "resolves a shipped clip against the directory the bundle installed into"
      (with-redefs [tts/pocket-clips-asset
                    (constantly {:id "pocket-voice-clips"
                                 :voices [{:id "alba" :clip "voices/alba.wav"}]})

                    assets/install-dir
                    (constantly "/models/pocket")

                    voices/imported
                    (constantly [])]

        (expect (= (str (io/file "/models/pocket" "voices/alba.wav"))
                   (:clip (first (tts/pocket-voice-catalogue)))))))
  (it "refuses to speak with pocket-tts while it has no clip to clone"
      ;; An empty catalogue is not an unknown voice: the failure has to name the
      ;; missing clip, or the user goes looking for a voice id that never existed.
      (with-redefs [sherpa/ensure-native!
                    (constantly nil)

                    assets/installed?
                    (constantly true)

                    voices/imported
                    (constantly [])

                    tts/pocket-clips-asset
                    (constantly (assoc (tts/pocket-clips-asset) :voices []))]

        (let [data (ex-data-of #(tts/synthesize! :pocket-tts {:text "hello"}))]
          (expect (= :speech-tts/no-reference-clips (:type data)))
          (expect (= "pocket-voice-clips" (:asset-id data)))
          (expect (seq (:notice data))))))
  (it "answers an unknown voice with the ones that exist"
      (let [data (ex-data-of #(#'tts/piper-asset-for "nope"))]
        (expect (= :speech-tts/unknown-voice (:type data)))
        (expect (= :piper (:family data)))
        (expect (= ["kristin" "cori" "john" "ljspeech" "ryan"] (:known data)))))
  (it "asks for the selected Piper archive, which carries its phoneme tables"
      (expect (= ["piper-en_US-kristin-medium"] (mapv :id (#'tts/required-assets :piper nil))))
      (expect (= ["piper-en_GB-cori-high"] (mapv :id (#'tts/required-assets :piper "cori"))))
      (expect (= ["pocket-tts-int8" "pocket-voice-clips"]
                 (mapv :id (#'tts/required-assets :pocket-tts nil)))))
  (it "marks the voice a user has to install deliberately"
      ;; Ryan is in the catalogue and ONLY in the catalogue: CC BY-NC-SA, so a
      ;; picker can show him with his terms while Vis never fetches him.
      (let [voice
            (last (tts/piper-voices))

            entry
            (last (tts/piper-assets))]

        (expect (= "ryan" (name (:id voice))))
        (expect (true? (:is-opt-in voice)))
        (expect (true? (:is-opt-in entry)))
        (expect (= ["piper-en_US-ryan-high"] (mapv :id (#'tts/required-assets :piper "ryan")))))))

(defdescribe
  readiness-test
  (it "is as ready as its worst part, and its progress never jumps backwards"
      ;; Two parts of one install: the first finishing must not reset it to 0.
      (expect (= {:state :ready} (#'tts/combined-state [{:state :ready} {:state :ready}])))
      (expect (= :absent (:state (#'tts/combined-state [{:state :ready} {:state :absent}]))))
      (let [state (#'tts/combined-state
                   [{:state :ready} {:state :downloading :phase :downloading :progress 40}])]
        (expect (= :downloading (:phase state)))
        (expect (= :downloading (:state state)))
        (expect (= 70 (:progress state))))
      (expect (= :failed
                 (:state (#'tts/combined-state
                          [{:state :failed :error "refused"}
                           {:state :downloading :progress 10}])))))
  ;; App contract: Ryan is listed, but his download requires explicit acceptance.
  (it "starts a licence-gated voice only after explicit acceptance"
      (with-redefs [assets/installed? (constantly false)]
        (let [refused (tts/start-download! :piper "ryan")]
          (expect (= :failed (:state refused)))))
      (let [started (atom [])]
        (with-redefs [sherpa/installed? (constantly true)
                      assets/installed? (fn [entry]
                                          (contains? (set @started) (:id entry)))
                      assets/install! (fn [entry & _]
                                        (swap! started conj (:id entry))
                                        (:install-dir entry))]

          (let [state (tts/start-download! :piper "ryan" true)]
            (expect (contains? #{:downloading :ready} (:state state))))
          (loop [n 0]
            (when (and (empty? @started) (< n 300)) (Thread/sleep 10) (recur (inc n))))
          (expect (= #{"piper-en_US-ryan-high"} (set @started))))))
  (it "starts the download of every family Vis fetches by itself"
      (let [started (atom [])]
        (with-redefs [sherpa/installed? (constantly true)
                      assets/installed? (fn [entry]
                                          (boolean (some #{(:id entry)} @started)))
                      assets/install! (fn [entry & _]
                                        (swap! started conj (:id entry))
                                        (:install-dir entry))]

          (let [state (tts/start-download! :piper)]
            (expect (contains? #{:downloading :ready} (:state state))))
          (let [state (tts/start-download! :pocket-tts)]
            (expect (contains? #{:downloading :ready} (:state state))))
          (loop [n 0]
            (when (and (< (count @started) 3) (< n 300)) (Thread/sleep 10) (recur (inc n))))
          (expect (= #{"piper-en_US-kristin-medium" "pocket-tts-int8" "pocket-voice-clips"}
                     (set @started)))))))

(defn- await-native-download!
  []
  (loop [n 0]
    (let [state @(var-get #'tts/native-download*)]
      (if (or (not= :downloading (:state state)) (>= n 1000))
        state
        (do (Thread/sleep 5) (recur (inc n)))))))

(defdescribe
  explicit-runtime-download-test
  (it "prepares the missing runtime even when model files already exist"
      (let [runtime-ready
            (atom false)

            calls
            (atom 0)]

        (with-redefs [tts/native-download*
                      (atom nil)

                      assets/installed?
                      (constantly true)

                      sherpa/installed?
                      (fn [_]
                        @runtime-ready)

                      sherpa/ensure-native!
                      (fn []
                        (swap! calls inc)
                        (reset! runtime-ready true)
                        {:source :downloaded :dir "/test/native"})]

          (tts/start-download! :pocket-tts)
          (await-native-download!)
          (expect (= 1 @calls))
          (expect @runtime-ready)
          (expect (= :ready (:state (tts/model-state :pocket-tts)))))))
  (it
    "keeps reads passive and runtime preparation single-flight across families"
    (let [runtime-ready
          (atom false)

          calls
          (atom 0)

          entered
          (promise)

          release
          (promise)]

      (with-redefs [tts/native-download*
                    (atom nil)

                    assets/installed?
                    (constantly true)

                    sherpa/installed?
                    (fn [_]
                      @runtime-ready)

                    sherpa/ensure-native!
                    (fn []
                      (swap! calls inc)
                      (deliver entered true)
                      (when-not (= true (deref release 5000 :timeout))
                        (throw (ex-info "Test runtime release timed out" {})))
                      (reset! runtime-ready true)
                      {:source :downloaded :dir "/test/native"})]

        (try (expect (= :absent (:state (tts/model-state :pocket-tts))))
             (expect (zero? @calls))
             (tts/start-download! :pocket-tts)
             (expect (= true (deref entered 5000 :timeout)))
             (dotimes [_ 10]
               (tts/start-download! :piper)
               (tts/start-download! :pocket-tts))
             (expect (= 1 @calls))
             (expect (= {:state :downloading :phase :preparing :progress 66}
                        (tts/model-state :pocket-tts)))
             (deliver release true)
             (await-native-download!)
             (expect (= :ready (:state (tts/model-state :pocket-tts))))
             (finally (deliver release true) (await-native-download!))))))
  (it "reports interruption and retries only after another explicit request"
      (let [calls
            (atom 0)

            runtime-ready
            (atom false)]

        (with-redefs [tts/native-download*
                      (atom nil)

                      assets/installed?
                      (constantly true)

                      sherpa/installed?
                      (fn [_]
                        @runtime-ready)

                      sherpa/ensure-native!
                      (fn []
                        (if (= 1 (swap! calls inc))
                          (throw (InterruptedException. "Runtime preparation interrupted"))
                          (do (reset! runtime-ready true)
                              {:source :downloaded :dir "/test/native"})))]

          (tts/start-download! :pocket-tts)
          (await-native-download!)
          (expect (= :failed (:state (tts/model-state :pocket-tts))))
          (expect (= 1 @calls))
          (tts/start-download! :pocket-tts)
          (await-native-download!)
          (expect (= 2 @calls))
          (expect (= :ready (:state (tts/model-state :pocket-tts)))))))
  (it "does not prepare the runtime when a voice license has not been accepted"
      (let [calls (atom 0)]
        (with-redefs [tts/native-download* (atom nil)
                      assets/installed? (constantly false)
                      sherpa/installed? (constantly false)
                      sherpa/ensure-native! (fn []
                                              (swap! calls inc))]

          (expect (= :failed (:state (tts/start-download! :piper "ryan"))))
          (expect (zero? @calls))
          (expect (nil? @(var-get #'tts/native-download*)))))))

(defdescribe install-model-test
             (it "installs everything the named family needs, in one blocking call"
                 ;; The blocking installer prepares the selected family.
                 ;; It reports the directory that it wrote for each asset.
                 (let [installed (atom [])]
                   (with-redefs [sherpa/ensure-native! (constantly nil)
                                 assets/installed? (constantly false)
                                 assets/install! (fn [entry & _]
                                                   (swap! installed conj (:id entry))
                                                   (:install-dir entry))]

                     (expect (= ["sherpa-onnx-pocket-tts-int8" "pocket-voice-clips"]
                                (tts/install-model! :pocket-tts)))
                     (expect (= ["pocket-tts-int8" "pocket-voice-clips"] @installed)))))
             (it "installs nothing when everything the voice needs is already there"
                 (with-redefs [sherpa/ensure-native!
                               (constantly nil)

                               assets/installed?
                               (constantly true)

                               assets/install!
                               (fn [& _]
                                 (throw (ex-info "must not download" {})))]

                   (expect (= [] (tts/install-model! :piper))))))

(defdescribe synthesize-test
             (it "refuses blank text before it downloads anything"
                 (with-redefs [assets/ensure!
                               (fn [& _]
                                 (throw (ex-info "must not download" {})))

                               assets/install!
                               (fn [& _]
                                 (throw (ex-info "must not download" {})))]

                   (let [data (ex-data-of #(tts/synthesize! :piper {:text "   "}))]
                     (expect (= :speech-tts/blank-text (:type data)))
                     (expect (= :piper (:family data)))))))

(defdescribe espeak-test
             (it "finds the tables by their contents, not by a directory's name"
                 (let [dir (java.io.File/createTempFile "espeak-ng-data" "")]
                   (try (.delete dir)
                        (.mkdirs dir)
                        (expect (false? (tts/espeak-data-dir? (str dir))))
                        (doseq [f tts/espeak-data-files]
                          (spit (java.io.File. dir ^String f) "x"))
                        (expect (true? (tts/espeak-data-dir? (str dir))))
                        (expect (false? (tts/espeak-data-dir? nil)))
                        (with-redefs [assets/env-value (fn [name]
                                                         (when (= tts/espeak-data-env name)
                                                           (str dir)))]
                          (expect (= (str dir) (tts/espeak-data-dir))))
                        (finally (doseq [f (reverse (file-seq dir))]
                                   (.delete ^java.io.File f))))))
             ;; App contract: Piper's verified publisher archive carries the phoneme tables, so
             ;; preparing it needs neither a package manager nor elevated access.
             (it "finds the managed tables inside an installed Piper archive"
                 (with-redefs [assets/env-value
                               (constantly nil)

                               assets/for-engine
                               (constantly [{:install-dir "piper"}])

                               assets/install-dir
                               (constantly "/models/piper")

                               tts/espeak-data-candidates
                               []

                               tts/espeak-data-dir?
                               #(= "/models/piper/espeak-ng-data" %)]

                   (expect (= "/models/piper/espeak-ng-data" (tts/espeak-data-dir)))))
             (it "still refuses synthesis when an installed archive lacks its tables"
                 (with-redefs [tts/espeak-data-dir
                               (constantly nil)

                               assets/ensure!
                               (fn [& _]
                                 nil)

                               assets/install-dir
                               (constantly "/models/piper")

                               sherpa/ensure-native!
                               (constantly nil)]

                   (let [data (ex-data-of #(tts/synthesize! :piper {:text "hello"}))]
                     (expect (= :speech-tts/espeak-ng-missing (:type data)))
                     (expect (seq (:remediation data)))
                     (expect (seq (:searched data))))))
             (it "still reports a pocket voice's readiness without any tables"
                 ;; pocket-tts does not phonemize, so espeak has nothing to do with it.
                 (with-redefs [tts/espeak-data-dir (constantly nil)]
                   (expect (not= :failed (:state (tts/model-state :pocket-tts)))))))

(defdescribe pocket-thread-budget-test
             (it "limits Pocket threads without changing Piper"
                 ;; Regression: concurrent Pocket synthesis delayed paced ASR beyond its input budget.
                 (sherpa/ensure-native!)
                 (doseq [processors [1 2 10]]
                   (with-redefs [tts/num-threads (fn ^long []
                                                   (long processors))]
                     (let [pocket (#'tts/pocket-config "/models/pocket")
                           piper (#'tts/piper-config "/models/piper" "/models/espeak" "model.onnx")
                           field (.getDeclaredField com.k2fsa.sherpa.onnx.OfflineTtsModelConfig
                                                    "numThreads")]

                       (.setAccessible field true)
                       (expect (= (min 2 processors) (.getInt field (.getModel pocket))))
                       (expect (= processors (.getInt field (.getModel piper)))))))))

;; Regression, user report: the SHIPPED BINARY died on the first pocket-tts word
;; while the same code spoke from a JVM. sherpa reads `GenerationConfig.extra`
;; from C++ through the map's CONCRETE class - `entrySet`, `iterator`, `hasNext`,
;; `next`, `getKey`, `getValue` - and a Clojure map is one class with eight keys
;; and another with nine, so no metadata entry can name the walk.
(defdescribe
  pocket-generation-config-test
  (it "hands sherpa a map of ONE class, and the clip's own words with it"
      ;; A cold JVM has to provision the library FIRST: this class's own static
      ;; initializer runs sherpa's loader, and after that first touch a missing
      ;; library is permanent for the process.
      (sherpa/ensure-native!)
      (let [clip (java.io.File/createTempFile "vis-pocket-clip-" ".wav")]
        (try (#'voices/write-wav! clip (short-array 24000) 24000)
             (let [gen
                   (#'tts/pocket-generation-config (.getAbsolutePath clip) "what the clip says")]
               (expect (instance? java.util.LinkedHashMap (.getExtra gen))
                       (str "sherpa walks this map through JNI, so its class must be one the"
                            " metadata can name; got "
                            (class (.getExtra gen))))
               (expect (= {"temperature" "0.7" "chunk_size" "15"} (into {} (.getExtra gen))))
               (expect (= "what the clip says" (.getReferenceText gen))))
             (finally (.delete clip))))))

(defn- temp-models-root
  ^java.io.File []
  (doto (io/file (System/getProperty "java.io.tmpdir")
                 (str "vis-speech-samples-" (System/nanoTime)))
    (test-temp/delete-at-exit!)
    (.mkdirs)))

(defn- write-wav! [^java.io.File f] (io/make-parents f) (spit f "RIFF....WAVEfmt ") f)

(defdescribe
  sample-test
  (it "carries a sample for every voice Vis may redistribute, and for no other"
      ;; A sample is a recording a PIPER MODEL made, so shipping one redistributes
      ;; that model's output. Ryan's CC BY-NC-SA binds the distributor, so his
      ;; sample is spoken on the machine that installed him or not at all.
      (expect (= ["kristin.wav" "cori.wav" "john.wav" "ljspeech.wav"]
                 (:requires (tts/samples-asset))))
      ;; and it is not an engine's asset: nothing may mistake it for a voice model
      (expect (nil? (:engine (tts/samples-asset))))
      (expect (not-any? #(= "voice-samples" (:id %)) (tts/piper-assets)))
      ;; one sentence for every voice - a comparison where each voice reads
      ;; different words compares the words
      (expect (string? tts/sample-text))
      (expect (str/ends-with? tts/sample-text ".")))
  (it "offers a preview only when it costs nothing, and never a voice download"
      (let [root (temp-models-root)]
        (with-redefs [assets/models-root (constantly (str root))]
          ;; nothing on disk: the pack would answer for the four it carries
          (expect (= {:is-preparable true} (tts/piper-sample "kristin")))
          ;; ...and NOT for the one it does not, whose model is not installed:
          ;; pressing play is not consent to 116 MB
          (expect (nil? (tts/piper-sample "ryan")))
          ;; his own model already here: speaking one sentence is local and cheap
          (with-redefs [assets/installed? (constantly true)]
            (expect (= {:is-preparable true} (tts/piper-sample "ryan")))))))
  (it "answers with the file once one is on disk, packed or spoken here"
      (let [root (temp-models-root)]
        (with-redefs [assets/models-root (constantly (str root))]
          (let [packed (write-wav! (io/file root "voice-samples" "cori.wav"))
                spoken (write-wav! (io/file root "voice-samples-spoken" "ryan.wav"))]

            (expect (= {:audio-path (str packed) :media-type "audio/wav"}
                       (tts/piper-sample "cori")))
            (expect (= {:audio-path (str spoken) :media-type "audio/wav"}
                       (tts/piper-sample "ryan")))))))
  (it "prepares a packed sample by installing the pack, once"
      (let [root
            (temp-models-root)

            installed
            (atom [])]

        (with-redefs [assets/models-root
                      (constantly (str root))

                      assets/install!
                      (fn [entry & _]
                        (swap! installed conj (:id entry))
                        (doseq [name (:requires entry)]
                          (write-wav! (io/file (assets/install-dir entry) name)))
                        (assets/install-dir entry))]

          (let [made (tts/prepare-piper-sample! "john")]
            (expect (str/ends-with? (:audio-path made) "john.wav"))
            (expect (= "audio/wav" (:media-type made)))
            (expect (= ["voice-samples"] @installed))
            ;; the second press is already answered
            (expect (= made (tts/prepare-piper-sample! "john")))
            (expect (= ["voice-samples"] @installed))))))
  (it "refuses to make a sample that would need the voice downloaded first"
      (let [root
            (temp-models-root)

            installed
            (atom [])]

        (with-redefs [assets/models-root
                      (constantly (str root))

                      assets/installed?
                      (constantly false)

                      assets/install!
                      (fn [entry & _]
                        (swap! installed conj (:id entry))
                        nil)]

          (expect (= :speech-tts/sample-unavailable
                     (:type (ex-data-of #(tts/prepare-piper-sample! "ryan")))))
          (expect (= [] @installed)))))
  (it "answers a shipped pocket voice from the small pack, and never with the clip"
      ;; A clip is what the engine COPIES, not what it sounds like: the preview is
      ;; Pocket's own speech, packed for the shipped voices.
      (let [root (temp-models-root)]
        (with-redefs [assets/models-root (constantly (str root))
                      voices/imported (constantly [])]

          (expect (= {:is-preparable true} (tts/pocket-sample "alba")))
          (expect (nil? (tts/pocket-sample "nobody")))
          (let [packed (write-wav! (io/file (assets/install-dir (tts/pocket-samples-asset))
                                            "alba.wav"))]
            (expect (= {:audio-path (str packed) :media-type "audio/wav"}
                       (tts/pocket-sample "alba")))))))
  (it "prepares a packed pocket sample by installing the pack, never the model"
      (let [root
            (temp-models-root)

            installed
            (atom [])]

        (with-redefs [assets/models-root
                      (constantly (str root))

                      voices/imported
                      (constantly [])

                      assets/install!
                      (fn [entry & _]
                        (swap! installed conj (:id entry))
                        (doseq [name (:requires entry)]
                          (write-wav! (io/file (assets/install-dir entry) name)))
                        (assets/install-dir entry))]

          (let [made (tts/prepare-pocket-sample! "marius")]
            (expect (str/ends-with? (:audio-path made) "marius.wav"))
            (expect (= ["pocket-voice-samples"] @installed))
            (expect (= made (tts/prepare-pocket-sample! "marius")))
            (expect (= ["pocket-voice-samples"] @installed))))))
  (it "speaks the sample of an imported pocket voice here, once for each recording"
      ;; The pack cannot know somebody's own recording, and a recording imported
      ;; again under the same name is a new voice that needs a new sample.
      (let [root
            (temp-models-root)

            clip
            (io/file root "mine" "alba.wav")

            spoken
            (atom [])]

        (spit (doto clip io/make-parents) "first recording")
        (with-redefs [assets/models-root
                      (constantly (str root))

                      voices/imported
                      (constantly [{:id "alba" :clip (str clip) :is-imported true}])

                      assets/installed?
                      (constantly true)

                      tts/synthesize!
                      (fn [family {:keys [voice-id]}]
                        (swap! spoken conj [family voice-id])
                        {:audio-path (str (write-wav! (io/file root
                                                               (str (System/nanoTime) ".wav"))))})]

          (expect (= {:is-preparable true} (tts/pocket-sample "alba")))
          (let [first-sample (tts/prepare-pocket-sample! "alba")]
            (expect (= first-sample (tts/pocket-sample "alba")))
            (expect (= [[:pocket-tts "alba"]] @spoken))
            (spit clip "second recording")
            (expect (= {:is-preparable true} (tts/pocket-sample "alba")))
            (expect (not= first-sample (tts/prepare-pocket-sample! "alba")))
            (expect (= 2 (count @spoken)))))))
  (it "reads a reference clip once for repeated sample questions"
      ;; Each GET /v1/capabilities asked for every pocket voice's sample and hashed
      ;; every reference clip again: 22 ms of each Companion page open (perf goal).
      (let [root
            (temp-models-root)

            clip
            (io/file root "mine" "carol.wav")

            digests
            (atom 0)

            real-digest
            util/sha256-digest]

        (spit (doto clip io/make-parents) "first recording")
        (with-redefs [assets/models-root
                      (constantly (str root))

                      voices/imported
                      (constantly [{:id "carol" :clip (str clip) :is-imported true}])

                      util/sha256-digest
                      (fn []
                        (swap! digests inc)
                        (real-digest))]

          (dotimes [_ 3]
            (tts/pocket-sample "carol"))
          (expect (= 1 @digests))
          (spit clip "second recording")
          (tts/pocket-sample "carol")
          (expect (= 2 @digests)))))
  (it "refuses to speak an imported pocket sample without the model"
      (let [root
            (temp-models-root)

            clip
            (write-wav! (io/file root "mine" "own.wav"))]

        (with-redefs [assets/models-root
                      (constantly (str root))

                      voices/imported
                      (constantly [{:id "own" :clip (str clip) :is-imported true}])

                      assets/installed?
                      (constantly false)

                      assets/install!
                      (fn [& _]
                        (throw (ex-info "must not download" {})))]

          (expect (nil? (tts/pocket-sample "own")))
          (expect (= :speech-tts/sample-unavailable
                     (:type (ex-data-of #(tts/prepare-pocket-sample! "own")))))))))

;; One model slot used to serve every family under one monitor. A pocket call waited
;; for a Piper load, and the two families then reloaded each other on every switch.
(defdescribe
  model-cache-test
  (it "answers a loaded family while another family loads, and forgets a failed load"
      (let [cache
            @#'tts/loaded*

            saved
            @cache

            loading
            (CountDownLatch. 1)

            finish
            (CountDownLatch. 1)]

        (try (reset! cache {:pocket-tts {:key [:pocket-tts "/pocket"] :tts (delay :pocket-model)}})
             (let [piper (future (try (#'tts/loaded-tts
                                       [:piper "/piper"]
                                       (fn []
                                         (.countDown loading)
                                         (.await finish 10 TimeUnit/SECONDS)
                                         (throw (ex-info "broken model" {}))))
                                      (catch clojure.lang.ExceptionInfo e (ex-message e))))]
               (.await loading 10 TimeUnit/SECONDS)
               (expect (= :pocket-model
                          (#'tts/loaded-tts
                           [:pocket-tts "/pocket"]
                           (fn []
                             (throw (ex-info "must not reload" {}))))))
               (.countDown finish)
               (expect (= "broken model" (deref piper 10000 nil)))
               (expect (= #{:pocket-tts} (set (keys @cache)))))
             (finally (.countDown finish) (reset! cache saved))))))
