(ns com.blockether.vis.native-tui-audio-test
  "Check audio and recorder discovery in the standalone terminal binary."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [lazytest.core :refer [defdescribe expect it]])
  (:import [java.util.concurrent TimeUnit]))

(defn- terminal-binary
  []
  (io/file (or (System/getenv "VIS_TUI_NATIVE_BIN") "apps/vis-tui-rs/target/release/vis-tui")))

(defn- run-native-audio
  ([binary] (run-native-audio binary nil))
  ([^java.io.File binary path]
   (let [builder (doto (ProcessBuilder. ^"[Ljava.lang.String;"
                                        (into-array String
                                                    [(.getAbsolutePath binary) "--check-audio"]))
                   (.redirectErrorStream true))]
     (when path (.put (.environment builder) "PATH" path))
     (let [process (.start builder)]
       (try (if (.waitFor process 30 TimeUnit/SECONDS)
              {:exit (.exitValue process) :output (slurp (.getInputStream process))}
              {:exit :timeout :output "native audio check timed out"})
            (finally (when (.isAlive process) (.destroyForcibly process))))))))

;; Regression, issue #293: a packaged client must discover its audio backend.
(defdescribe native-tui-audio-test
  (it "reports devices and capture and playback support without opening a stream"
      (let [binary (terminal-binary)]
        (expect (.canExecute binary) "Build vis-tui with cargo build --locked --release -p vis-tui first")
        (when (.canExecute binary)
          (let [{:keys [exit output]} (run-native-audio binary)]
            (expect (= 0 exit) output)
            (expect (re-find #"(?m)^providers=[1-9][0-9]*$" output) output)
            (expect (re-find #"(?m)^mixers=[0-9]+$" output) output)
            (doseq [label ["target-line" "source-line"]]
              (expect (some #(or (= (str label "=available") %)
                                (str/starts-with? % (str label "=unavailable: ")))
                            (str/split-lines output))
                      output)))))))

;; Regression, issue #298: standard Homebrew tools must remain visible with a minimal PATH.
(defdescribe
  native-tui-recorder-discovery-test
  (it "reports recorder paths and missing programs without opening a microphone"
      (let [binary
            (terminal-binary)

            macos?
            (str/includes? (str/lower-case (System/getProperty "os.name")) "mac")

            directories
            (cond-> ["/usr/bin" "/bin"]
              macos?
              (into ["/opt/homebrew/bin" "/usr/local/bin"]))

            programs
            (if macos?
              [["sox" "sox"] ["ffmpeg" "ffmpeg"]]
              [["pipewire" "pw-record"] ["pulse" "parec"]])]

        (expect (.canExecute binary) "Build vis-tui with cargo build --locked --release -p vis-tui first")
        (when (.canExecute binary)
          (let [{:keys [exit output]} (run-native-audio binary "/usr/bin:/bin")]
            (expect (= 0 exit) output)
            (doseq [[backend command] programs]
              (let [path (some (fn [dir]
                                 (let [file (io/file dir command)]
                                   (when (and (.isFile file) (.canExecute file))
                                     (.getAbsolutePath file))))
                               directories)]
                (expect (str/includes? output (str backend "=" (or path "unavailable")))
                        output))))))))
