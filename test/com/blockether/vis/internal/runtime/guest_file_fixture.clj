(ns com.blockether.vis.internal.runtime.guest-file-fixture
  (:require [charred.api :as json]
            [clojure.java.io :as io]
            [clojure.java.shell :as shell]
            [com.blockether.vis.contract.document :as document]
            [com.blockether.vis.internal.runtime.guest :as guest]
            [com.blockether.vis.internal.runtime.guest-file :as guest-file]
            [lazytest.core :refer [expect]])
  (:import [java.io File RandomAccessFile]
           [java.nio.charset StandardCharsets]
           [java.nio.file CopyOption Files LinkOption Path StandardCopyOption]
           [java.nio.file.attribute FileAttribute]
           [java.util Base64]
           [java.util.concurrent TimeUnit]))

(defn with-fifo!
  "Run a guest against a FIFO. Release an unexpected blocking read, then fail."
  [^File fifo run!]
  (let [path (.getPath fifo)
        marker (io/file (str path ".opened"))
        {:keys [exit err]} (shell/sh "mkfifo" path)]
    (when-not (zero? (long exit)) (throw (ex-info err {:path path})))
    (let [^java.util.List args ["/bin/bash" "-c"
                                "if ! read -r -t 20; then touch \"$2\"; printf x > \"$1\"; fi"
                                "watchdog" path (.getPath marker)]
          watchdog (.start (ProcessBuilder. args))]
      (try (let [result (run!)]
             (expect (not (.exists marker)) "The guest tried to read a FIFO before argument validation.")
             result)
           (finally
             (.destroyForcibly watchdog)
             (.waitFor watchdog 5 TimeUnit/SECONDS)
             (io/delete-file marker true)
             (io/delete-file fifo true))))))

(def ^:private primitives
  (delay (get (json/read-json (slurp (io/resource "vis-contract/fixtures/file-primitives.json"))) "cases")))

(defn- case-file ^File [root name]
  (io/file root name "rows.txt"))

(defn exact-grants
  "Return the only files the limited runtime may edit. Create them before applying its policy."
  [root]
  (mapv (fn [{:strs [name source]}]
          (let [file (case-file root name)]
            (io/make-parents file)
            (spit file (get source "text"))
            (.getPath file)))
        (filter #(= "exact" (get % "policy")) @primitives)))

(defn- move! [^Path source ^Path target]
  (Files/move source target (into-array CopyOption [StandardCopyOption/ATOMIC_MOVE StandardCopyOption/REPLACE_EXISTING])))

(defn- watch-file [handler snapshot mutate!]
  (fn [ctx tool]
    (let [invoke (handler ctx tool)]
      (if (#{"show" "edit"} tool)
        (fn [& args]
          (when-let [source (get (first args) "__vis_file__")]
            (expect (nil? @snapshot) "The guest sent more than one file snapshot.")
            (reset! snapshot source))
          (let [reply (apply invoke args)]
            (when (contains? reply "__vis_write__") (mutate!))
            reply))
        invoke))))

(defn- primitive-case!
  [root run! host? {:strs [name tool source during_call policy] :as row}]
  (let [file
        (case-file root name)

        target
        (.toPath file)

        link
        (.resolveSibling target "link.txt")

        replacement
        (.resolveSibling target "replacement.txt")

        other
        (.resolveSibling target "other.txt")

        {:strs [text size state mode]}
        source

        path
        (cond (= "retarget" during_call) link
              (= "not-directory" state) (.resolve target "inside.txt")
              :else target)

        snapshot
        (atom nil)

        opts
        (make-array LinkOption 0)]

    (io/make-parents file)
    (cond text (spit file text)
          size (with-open [f (RandomAccessFile. file "rw")]
                 (.setLength f (long size)))
          (= state "directory") (Files/createDirectory target (make-array FileAttribute 0))
          (= state "not-directory") (spit file ""))
    (when mode (Files/setAttribute target "unix:mode" (int mode) opts))
    (case during_call
      "replace"
      (spit (.toFile replacement) text)

      "retarget"
      (do (spit (.toFile other) text)
          (Files/createSymbolicLink link target (make-array FileAttribute 0))
          (Files/createSymbolicLink replacement other (make-array FileAttribute 0)))

      nil)
    (let [mutate!
          (fn []
            (case during_call
              ("replace" "retarget")
              (move! replacement path)

              "change"
              (spit file "external")

              nil))

          descriptor
          (when text (RandomAccessFile. file "r"))

          parent
          (.getParent target)

          parent-mode
          (when (and (not host?) (= "exact" policy)) (Files/getAttribute parent "unix:mode" opts))]

      (try
        ;; The native jail can grant system temporary folders. Deny creation next to this file also at the filesystem.
        (when parent-mode (Files/setAttribute parent "unix:mode" (int 8r555) opts))
        (let [result
              (if host?
                (with-redefs [guest-file/*before-edit-commit* mutate!]
                  (run! tool (str path)))
                (with-redefs [guest/handler (watch-file guest/handler snapshot mutate!)]
                  (run! tool (str path))))

              expected
              (get row "expect")

              actual
              (cond-> (if host? {} {"state" (get @snapshot "state")})
                (some? result)
                (assoc "error" result)

                text
                (assoc "at_path"
                  (slurp (.toFile path)) "on_descriptor"
                  (.readLine descriptor))

                mode
                (assoc "mode" (bit-and 8r7777 (Files/getAttribute path "unix:mode" opts)))

                size
                (assoc "size" (.length file)))]

          (expect (= (cond-> expected
                       host?
                       (dissoc "state"))
                     actual)
                  name)
          (when-not host?
            (expect (document/valid-json? "runtime" "file_envelope" {"__vis_file__" @snapshot})
                    name)
            (when (and text (= "ok" (get @snapshot "state")))
              (let [bytes (.getBytes ^String text StandardCharsets/UTF_8)]
                (expect (= (alength bytes) (get @snapshot "size")) name)
                (expect (= (.encodeToString (Base64/getEncoder) bytes)
                           (get-in @snapshot ["data" "__vis_bytes__"]))
                        name)))
            (when (= "error" (get @snapshot "state"))
              (expect (= result (get-in @snapshot ["error" "kind"])) name))))
        (finally (when parent-mode
                   (Files/setAttribute parent "unix:mode" (int (bit-and parent-mode 8r7777)) opts))
                 (when descriptor (.close descriptor)))))))

(defn check-primitives!
  "Run the shared primitive cases in the guest with the given policy class."
  [root limited? run!]
  (doseq [row
          @primitives

          :when (= limited? (contains? row "policy"))]

    (primitive-case! root run! false row)))

(defn check-host-primitives!
  "Run the shared primitives through a guest that uses host file transactions."
  [root limited? run!]
  (doseq [row
          @primitives

          :when (= limited? (contains? row "policy"))]

    (primitive-case! root run! true row)))
