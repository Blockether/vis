(ns com.blockether.vis.tui.clock
  "Wall time for UI state and paint. The PTY harness can supply an epoch."
  (:import [java.nio.file Files Path OpenOption]))

(def ^:dynamic *frame-ms*
  "The sampled time of the frame that is in paint, or nil."
  nil)

(defn- path ^Path [^String directory ^String name]
  (Path/of directory (into-array String [name])))

(defn test-ms
  "Read the test clock if the PTY harness set it."
  []
  (when-let [directory (System/getenv "VIS_TUI_CLOCK")]
    (parse-long (Files/readString (path directory "now-ms")))))

(defn now-ms
  "Milliseconds since the epoch."
  ^long []
  (long (or *frame-ms* (test-ms) (System/currentTimeMillis))))

(defn painted!
  "Tell the harness that the client sent the frame for `now`."
  [now]
  (when-let [directory (System/getenv "VIS_TUI_CLOCK")]
    (Files/writeString (path directory "painted-ms") (str now) (make-array OpenOption 0))))
