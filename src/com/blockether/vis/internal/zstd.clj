(ns com.blockether.vis.internal.zstd
  "Read and write standard Zstandard frames with a content size."
  (:import (io.airlift.compress.zstd ZstdCompressor ZstdDecompressor)
           (java.util Arrays)))

(set! *warn-on-reflection* true)

(defn compress
  "Compress the bytes into one frame."
  ^bytes [^bytes data]
  (let [n
        (alength data)

        z
        (ZstdCompressor.)

        out
        (byte-array (.maxCompressedLength z n))]

    (Arrays/copyOf out (.compress z data 0 n out 0 (alength out)))))

(defn decompress
  "Read one frame. Refuse a missing or excessive content size."
  (^bytes [^bytes data] (decompress data 0 Integer/MAX_VALUE))
  (^bytes [^bytes data offset max-size]
   (let [offset
         (int offset)

         n
         (- (alength data) offset)

         size
         (ZstdDecompressor/getDecompressedSize data offset n)]

     (when-not (<= 0 size (min Integer/MAX_VALUE (long max-size)))
       (throw (ex-info "Zstandard content size is out of bounds" {:size size})))
     (let [out (byte-array (int size))]
       (when-not (= size (.decompress (ZstdDecompressor.) data offset n out 0 (alength out)))
         (throw (ex-info "Zstandard content size does not match" {:size size})))
       out))))
