(ns com.blockether.vis.internal.extension.artifact
  "Measure and copy the declared output of a package tool."
  (:require [com.blockether.vis.internal.extension.implementation :as implementation])
  (:import [java.nio.file CopyOption Files FileVisitOption LinkOption Path]
           [java.nio.file.attribute BasicFileAttributes FileAttribute]))

(set! *warn-on-reflection* true)

(def ^:private ^"[Ljava.nio.file.LinkOption;" no-follow
  (into-array LinkOption [LinkOption/NOFOLLOW_LINKS]))

(def ^:private ^"[Ljava.nio.file.CopyOption;" copy-options
  (into-array CopyOption [LinkOption/NOFOLLOW_LINKS]))

(def ^:private attributes (make-array FileAttribute 0))

(def ^:private empty-measure {"bytes" 0 "entries" 0 "largest_file_bytes" 0})

(defn- measure-entry
  [{:strs [bytes entries largest_file_bytes]} size {:strs [max_bytes max_entries]}]
  (let [prior
        (long bytes)

        size
        (long size)

        total
        (if (> size (- Long/MAX_VALUE prior)) Long/MAX_VALUE (+ prior size))

        n
        (inc (long entries))

        largest
        (max (long largest_file_bytes) (long size))]

    (when (or (> total (long max_bytes)) (> n (long max_entries)))
      (implementation/refuse! (str "The prepared artifact exceeds the limit of "
                                   max_bytes
                                   " bytes or "
                                   max_entries
                                   " entries. Scanned "
                                   total
                                   " bytes, "
                                   n
                                   " entries, largest file "
                                   largest
                                   " bytes.")
                              {}))
    {"bytes" total "entries" n "largest_file_bytes" largest}))

(defn- selected-trees
  [paths]
  (reduce (fn [roots ^Path path]
            (cond-> roots
              (not-any? #(.startsWith path ^Path %) roots)
              (conj path)))
          []
          (sort-by #(.getNameCount ^Path %) paths)))

(defn- inventory!
  [^Path root paths limits]
  ;; Count each selected file and directory once. Count shared parents once.
  (reduce (fn [state ^Path tree]
            (let [parents
                  (take-while #(not= root %) (iterate #(.getParent ^Path %) (.getParent tree)))

                  state
                  (reduce (fn [state ^Path parent]
                            (if (contains? (:parents state) parent)
                              state
                              (-> state
                                  (update :measure measure-entry 0 limits)
                                  (update :parents conj parent))))
                          state
                          parents)]

              (with-open [entries (Files/walk tree (make-array FileVisitOption 0))]
                (reduce
                  (fn [state ^Path path]
                    (let [attrs (Files/readAttributes path BasicFileAttributes no-follow)
                          directory? (.isDirectory attrs)]

                      (when-not (or directory? (.isRegularFile attrs))
                        (implementation/refuse! "Artifact files must not be links or special files."
                                                {}))
                      (-> state
                          (update :measure measure-entry (if directory? 0 (.size attrs)) limits)
                          (update :files conj [path directory?]))))
                  state
                  (iterator-seq (.iterator entries))))))
          {:measure empty-measure :parents #{} :files []}
          (selected-trees paths)))

(defn stage!
  "Check the artifact limits before copying. Return the measured artifact size."
  [^Path root ^Path destination paths limits]
  (let [{:keys [measure parents files]} (inventory! root paths limits)]
    (doseq [^Path path parents]
      (Files/createDirectories (.resolve destination (.relativize root path)) attributes))
    (doseq [[^Path path directory?] files
            :let [target (.resolve destination (.relativize root path))]]

      (if directory?
        (Files/createDirectory target attributes)
        (Files/copy path ^Path target ^"[Ljava.nio.file.CopyOption;" copy-options)))
    measure))
