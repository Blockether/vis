(ns com.blockether.vis.internal.runtime.state-transfer
  "Bounded transport for opaque migration input and output."
  (:require [com.blockether.vis.internal.session.checkpoint :as checkpoint]
            [com.blockether.vis.internal.util :as util])
  (:import (java.io ByteArrayInputStream ByteArrayOutputStream InputStream OutputStream)
           (java.util Base64)))

(set! *warn-on-reflection* true)

(def ^:private chunk-size (* 768 1024))

(defn- require-capability!
  [context]
  (when-not (contains? (:capabilities context) "migrate_state")
    (throw (ex-info "The installed runtime cannot migrate this checkpoint."
                    {:type :runtime/state-migration-refused :vis/user-error true}))))

(defn upload-stream!
  "Send one stream and return its seal. The caller owns the stream."
  [request! ^InputStream input]
  (let [encoder
        (Base64/getEncoder)

        digest
        (util/sha256-digest)]

    (loop [offset 0]
      (let [chunk (.readNBytes input (int chunk-size))
            size (alength chunk)
            end (+ offset size)]

        (if (zero? size)
          (if (pos? offset)
            {"size" offset "digest" (util/bytes->hex (.digest digest))}
            (throw (checkpoint/snapshot-fault :invalid-transfer)))
          (do (when (> end checkpoint/migration-limit)
                (throw (checkpoint/snapshot-fault :artifact-size)))
              (.update digest chunk)
              (request! "state_chunk"
                        {"action" "write" "offset" offset "data" (.encodeToString encoder chunk)}
                        nil)
              (recur end)))))))

(defn upload! [request! ^bytes raw] (upload-stream! request! (ByteArrayInputStream. raw)))

(defn- checked-size [size]
  (when-not (and (integer? size) (<= 1 size checkpoint/migration-limit))
    (throw (checkpoint/snapshot-fault :invalid-transfer)))
  (int size))

(defn download!
  "Read and verify one sealed output. The caller owns the optional destination."
  ([request! size digest]
   (let [output (ByteArrayOutputStream. (checked-size size))]
     (download! request! size digest output)
     (.toByteArray output)))
  ([request! size digest ^OutputStream output]
   (let [decoder
         (Base64/getDecoder)

         checksum
         (util/sha256-digest)

         invalid
         #(throw (checkpoint/snapshot-fault :invalid-transfer))]

     (checked-size size)
     (doseq [offset (range 0 size chunk-size)]
       (let [length (min chunk-size (- size offset))
             value (request! "state_chunk"
                             {"action" "read" "offset" offset "size" length}
                             "state_chunk_result")
             ^bytes chunk (try (.decode decoder ^String (get value "data"))
                               (catch IllegalArgumentException _ (invalid)))]

         (when-not (and (= offset (get value "offset")) (= length (alength chunk))) (invalid))
         (.update checksum chunk)
         (.write output chunk)))
     (when-not (= digest (util/bytes->hex (.digest checksum))) (invalid)))))

(defn migrate!
  [context request! from raw]
  (require-capability! context)
  (let [seal
        (upload! request! raw)

        {:strs [size digest]}
        (request! "migrate_state" {"from" from "seal" seal} "migrate_state_result")]

    (download! request! size digest)))

(defn restore!
  [context request! raw]
  (require-capability! context)
  (request! "restore_state" {"seal" (upload! request! raw)} nil))
