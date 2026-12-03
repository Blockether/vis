(ns com.blockether.vis.internal.storage-codec-test
  (:require [charred.api :as json]
            [clojure.java.io :as io]
            [com.blockether.vis.contract.document :as document]
            [com.blockether.vis.internal.storage-codec :as codec]
            [com.blockether.vis.internal.zstd :as zstd]
            [lazytest.core :refer [defdescribe expect it]])
  (:import (java.nio.charset StandardCharsets)
           (java.time Instant)
           (java.util Arrays Date UUID)))

(defn- sample
  []
  (with-meta {:context {"literal-key" [nil true -9223372036854775808 9223372036854775807]
                        "bytes" (byte-array [0 -1 42])}
              :store/id (UUID/fromString "11111111-2222-4333-8444-555555555555")
              :instant (Instant/parse "2026-02-20T13:14:15.123456789Z")
              :date (Date. 1000)
              :status :runtime/idle
              :numbers [2/3 1.230M 18446744073709551616N (int 42) (short 2) (byte 3) -0.0
                        (float -0.0) Double/POSITIVE_INFINITY Double/NaN]
              :collections [#{:x "x"} (list 'a 'b) (sorted-map :a 1 :b 2) (sorted-set 1 4)
                            (conj clojure.lang.PersistentQueue/EMPTY 7 3) {:x 1 "x" 2 [3] 4}
                            {"$vis" "not-a-tag"}]
              :char \x}
    {:schema "codec-fixture"}))

(defn regenerate!
  "Write the contract fixture from the real encoder."
  [target]
  (spit target (str (codec/json-document (sample)) "\n")))

(defdescribe stored-value-test
             (it "writes the contract fixture as UTF-8 JSON in one Zstandard frame"
                 (let [value
                       (sample)

                       frame
                       (codec/encode value)

                       raw
                       (json/read-json (String. ^bytes (zstd/decompress frame 5 Integer/MAX_VALUE)
                                                StandardCharsets/UTF_8))

                       fixture
                       (json/read-json (slurp (io/resource
                                                "vis-contract/fixtures/storage-codec.json")))

                       restored
                       (codec/decode frame)]

                   (expect (codec/framed? frame))
                   (expect (document/valid? "codec" raw))
                   (expect (= fixture raw))
                   (expect (= (codec/json-document value) (codec/json-document restored)))
                   (expect (= (meta value) (meta restored)))
                   (expect (Arrays/equals ^bytes (get-in value [:context "bytes"])
                                          ^bytes (get-in restored [:context "bytes"])))
                   (expect (= (:collections value) (:collections restored)))
                   (expect (= (:status value) (:status restored))))))
