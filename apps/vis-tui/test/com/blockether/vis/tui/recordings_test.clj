(ns com.blockether.vis.tui.recordings-test
  (:require [com.blockether.vis.tui.chat :as chat]
            [com.blockether.vis.tui.client :as vis]
            [com.blockether.vis.tui.recordings :as recordings]
            [com.blockether.vis.tui.terminal-image :as timg]
            [lazytest.core :as lt :refer [defdescribe expect it]])
  (:import [java.io File]
           [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]
           [java.util Base64]))

(defn- temp-dir
  ^File []
  (.toFile (Files/createTempDirectory "vis-recordings-test" (make-array FileAttribute 0))))

(def ^:private memo-bytes (.getBytes "RIFF....WAVEfmt " "US-ASCII"))

(def ^:private persisted-memo
  {"id" "att-1"
   "source" "user"
   "media_type" "audio/mp4"
   "filename" "memo.m4a"
   "base64" (.encodeToString (Base64/getEncoder) memo-bytes)})

(lt/set-ns-context! [(lt/around-each [f]
                                     (let [dir (temp-dir)]
                                       (with-redefs [timg/attachment-cache-dir (constantly dir)]
                                         (f))))])

;; User report 2026-11-18: the TUI showed a recording only as a chip, and no key played it.
(defdescribe
  session-recordings-test
  (it
    "lists the recordings that the person sent and the audio that the model attached, oldest first"
    (let [sent
          (recordings/persisted-recordings
            [persisted-memo
             {"source" "user" "media_type" "image/png" "filename" "a.png" "base64" "AAAA"}])

          messages
          [{:role :user :recordings sent}
           {:role :assistant
            :traces [{:iteration-id "it-1"
                      :attachments
                      [{"index" 0 "media_type" "image/png" "filename" "chart.png"}
                       {"index" 1 "media_type" "audio/mpeg" "filename" "answer.mp3"}]}]}]

          entries
          (recordings/session-recordings messages)]

      (expect (= [["memo.m4a" :user] ["answer.mp3" :produced]]
                 (mapv (juxt :filename :source) entries)))
      (expect (= (seq memo-bytes)
                 (seq (Files/readAllBytes (.toPath (File. (str (:path (first entries)))))))))
      (expect (= {:iteration-id "it-1" :index 1}
                 (select-keys (second entries) [:iteration-id :index])))))
  (it "keeps the cached file of a recording when the session loads again"
      (let [path (:path (first (recordings/persisted-recordings [persisted-memo])))]
        (expect (= path (:path (first (recordings/persisted-recordings [persisted-memo])))))))
  (it "lists a recording that the person attaches to a message that is not sent yet"
      (expect (=
                [{:source :user :filename "memo.wav" :media-type "audio/wav" :path "/tmp/memo.wav"}]
                (recordings/staged-recordings
                  [{:path "/tmp/memo.wav" :media-type "audio/wav" :filename "memo.wav"}
                   {:path "/tmp/a.pdf" :media-type "application/pdf" :filename "a.pdf"}])))))

;; Session 475b983a-62be-400c-aaf7-ff7bb4822c88: a transcript read sent a 32 MiB
;; recording each time. The gateway now sends a large user file as a row without bytes.
(defdescribe image-without-inline-bytes-test
  (it "keeps the offline text until a visible image is read from the binary route"
      (let [reads (atom [])
            att {"id" "image-1" "filename" "shot.png" "source" "user" "media_type" "image/png"}
            bytes (.decode (Base64/getDecoder)
                          "iVBORw0KGgoAAAANSUhEUgAAAAEAAAABCAQAAAC1HAwCAAAAC0lEQVR42mNk+A8AAQUBAScY42YAAAAASUVORK5CYII=")
            turn {"turn_id" "t1" "status" "completed" "request" "look" "attachments" [att]}]
        (with-redefs [vis/gateway-transcript-page (constantly {"turns" [turn]})
                      vis/turn-attachment-bytes (fn [& args] (swap! reads conj args) bytes)]
          (let [message (first (:messages (chat/history-page "sid" {:limit 10})))]
            (expect (empty? @reads))
            (expect (= "look" (:text message)))
            (expect (not (re-find #"vis-image" (:text message))))
            (dotimes [_ 2]
              (let [loaded (chat/load-visible-images "sid" message)]
                (try (expect (re-find #"vis-image" (:text loaded)))
                     (finally (timg/delete-view-attachments! (keys (:history-media-paths loaded)))))))
            (expect (= [["sid" "t1" "image-1"]] @reads)))))))

(defdescribe recording-without-inline-bytes-test
  (it "binds the recording without bytes and fetches exactly one binary body on play"
      (let [att (assoc (dissoc persisted-memo "base64") "size" (alength memo-bytes))
            turn {"turn_id" "t1" "status" "completed" "request" "listen" "attachments" [att]}
            reads (atom [])]
        (with-redefs [vis/gateway-transcript-page
                      (fn [_ opts]
                        (expect (:descriptors-only? opts))
                        {"turns" [turn] "offset" 0 "total" 1 "has_more" false})
                      vis/turn-attachment-bytes
                      (fn [sid tid aid] (swap! reads conj [sid tid aid]) memo-bytes)]
          (let [recording (-> (chat/history-page "s1" {:limit 10})
                              :messages recordings/session-recordings first)]
            (expect (empty? @reads))
            (expect (nil? (:path recording)))
            (let [file (recordings/fetch-recording! "s1" recording)]
              (expect (= (seq memo-bytes) (seq (Files/readAllBytes (.toPath ^File file)))))
              (expect (= file (recordings/fetch-recording! "s1" recording))))
            (expect (= [["s1" "t1" (get att "id")]] @reads))))
        (with-redefs [vis/turn-attachment-bytes (fn [sid tid aid] (swap! reads conj [sid tid aid]) memo-bytes)]
          (let [entry (first (recordings/persisted-recordings "t1" [att]))]
            (expect (:path entry))
            (expect (.delete (File. (str (:path entry)))))
            (expect (some? (recordings/fetch-recording! "s1" entry)))
            (expect (= (repeat 2 ["s1" "t1" (get att "id")]) @reads)))))))

(defdescribe attachment-cache-limit-test
  (it "evicts the oldest attachment before the cache exceeds its byte limit"
      (let [dir (timg/attachment-cache-dir)
            old (File. dir "old.png")
            keep (File. dir "keep.m4a")
            fresh (File. dir "fresh.png")
            oversized (File. dir "oversized.png")]
        (with-redefs-fn {#'timg/attachment-cache-max-bytes 8}
          (fn []
            (timg/cache-media! old #(byte-array 4))
            (.setLastModified old 1000)
            (timg/cache-media! keep #(byte-array 4))
            (expect (= fresh (timg/cache-media! fresh #(byte-array 4))))
            (expect (not (.exists old)))
            (expect (.isFile keep))
            (expect (= 8 (transduce (map (fn [^File f] (.length f))) + (.listFiles dir))))
            (expect (nil? (timg/cache-media! oversized #(byte-array 9))))
            (expect (not (.exists oversized))))))))
