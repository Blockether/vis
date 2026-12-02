(ns vis
  "The Vis tools for a Babashka session. Host results are JSON data."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]))

(def ^:dynamic ^:no-doc *invoke* nil)

(defn ^:no-doc call
  [tool & args]
  (when-not *invoke* (throw (ex-info "No Vis block is active." {})))
  (*invoke* (name tool) args))

(defn ^:no-doc bind-tool!
  [sym host-name]
  (intern 'vis sym (partial call host-name))
  (when (str/starts-with? host-name "council.")
    (intern 'vis.council (symbol (subs host-name (count "council."))) (partial call host-name))))

(defn ^:no-doc unbind-tool!
  [sym host-name]
  (ns-unmap 'vis sym)
  (when (str/starts-with? host-name "council.")
    (ns-unmap 'vis.council (symbol (subs host-name (count "council."))))))

(defn tools
  []
  (sort (keep (fn [[sym v]]
                (when-not (:no-doc (meta v)) sym))
              (ns-publics 'vis))))

(defn apropos [pattern] (filterv #(re-find (re-pattern pattern) (str %)) (tools)))

(defn- file [path] (str/replace-first (str path) #"^~(?=/|$)" (System/getProperty "user.home")))

(defn show
  "Read numbered lines in the 1-based inclusive range."
  ([path] (show path 1 nil))
  ([path start] (show path start nil))
  ([path start end]
   (when-not (and (pos-int? start)
                  (or (nil? end) (and (pos-int? end) (<= (long start) (long end)))))
     (throw (ex-info "Invalid line range." {})))
   (with-open [r (io/reader (file path) :encoding "UTF-8")]
     (->> (line-seq r)
          (drop (dec start))
          (take (if end (inc (- (long end) (long start))) 250))
          (map-indexed #(str (+ (long start) (long %1)) "│ " %2))
          (str/join "\n")))))

(defn edit
  "Change a UTF-8 file. Each old string must occur exactly once."
  ([path old new] (edit path [[old new]]))
  ([path changes]
   (let [path
         (file path)

         before
         (slurp path :encoding "UTF-8")

         ranges
         (sort-by first
                  (for [[^String old new]
                        changes

                        :let [at
                              (.indexOf ^String before old)]]

                    (do (when (or (empty? old)
                                  (neg? at)
                                  (not (neg? (.indexOf ^String before old (inc at)))))
                          (throw (ex-info "Each old string must occur exactly once." {})))
                        [at (+ at (count old)) new])))

         [end out]
         (reduce (fn [[last-end out] [start end replacement]]
                   (when (< start last-end) (throw (ex-info "Changes must not overlap." {})))
                   [end (str out (subs before last-end start) replacement)])
                 [0 ""]
                 ranges)

         after
         (str out (subs before end))]

     (when-not (= before after) (spit path after :encoding "UTF-8"))
     {:path path :changed (not= before after)})))

(defn ls
  "List the given paths through the Vis file index."
  ([] (ls "."))
  ([path & paths] (call "ls" (into [path] paths))))

(defn shell
  "Start a shell in the session jail."
  ([command] (shell command {}))
  ([command opts] (call "shell" command opts)))

(defn run
  "Run a shell command and wait for its result."
  ([command] (run command {}))
  ([command opts] (call "run" command opts)))

(defn snapshot [handle] (call "shell_op" handle "snapshot" {}))

(defn cancel [handle] (call "shell_op" handle "cancel" {}))

(defn logs ([handle] (logs handle {})) ([handle opts] (call "shell_op" handle "logs" opts)))

(defn wait
  "Wait for a shell result. Return its running state when the time is up."
  ([handle] (wait handle nil))
  ([handle millis]
   (let [deadline (when millis (+ (System/currentTimeMillis) (long millis)))]
     (loop []

       (let [left (if deadline (max 0 (- (long deadline) (System/currentTimeMillis))) 250)
             reply (call "shell_op" handle "await" {:timeout_ms (min 250 (long left))})]

         (if (and (= "running" (get reply "state")) (pos? (long left))) (recur) reply))))))

(defn doc [sym] (:doc (meta (ns-resolve 'vis (symbol (name sym))))))
