(ns com.blockether.vis.internal.util-test
  (:require [charred.api :as json]
            [clojure.string :as str]
            [com.blockether.vis.contract.wire :as wire]
            [com.blockether.vis.internal.util :as util]
            [lazytest.core :refer [defdescribe expect it throws?]]))

(defdescribe raw-json-encoding-test
             (it "preserves Charred's escaping, keys, values and object conversion"
                 (doseq [value
                         [nil true false 42 1.25 12.5M
                          (str "Zażółć / 😀" \newline \tab (char 0x2028) (char 0x2029))
                          {"literal-key?" [nil true 1 "a\nb"] :named/key :value 'symbol "kept"}
                          (long-array [1 2 3]) (java.time.Instant/parse "2026-01-01T00:00:00Z")
                          (reify
                            json/PToJSON
                              (->json-data [_] {"converted" true}))]]
                   (expect (= (json/write-json-str value) (util/json-str value)))))
             (it "does not retain partial output or writer state after a conversion failure"
                 (let [bad (reify
                             json/PToJSON
                               (->json-data [_] (throw (ex-info "fixture conversion failed" {}))))]
                   (expect (= "fixture conversion failed"
                              (try (util/json-str {"before" [1 2] "bad" bad})
                                   ::no-error
                                   (catch clojure.lang.ExceptionInfo error (ex-message error)))))
                   (expect (= "{\"ok\":true}" (util/json-str {"ok" true}))))))

(defdescribe
  secret-redaction-test
  (it "recognizes credential keys without assuming every key is named"
      (doseq [key [:password "DATABASE_PASSWORD" :private_key 'passphrase :credentials :access-key
                   :apiKey]]
        (expect (util/secret-key? key)))
      (doseq [key [nil 3 :status "count"]]
        (expect (not (util/secret-key? key)))))
  (it "redacts labelled shell, JSON, EDN, headers and URLs idempotently"
      (doseq [text
              ["password=fixture-value" "DATABASE_PASSWORD=fixture-value"
               "run --password fixture-value --verbose" "run --api-key='fixture-value with spaces'"
               "{\"private_key\":\"fixture-value\",\"status\":\"ok\"}"
               "{\"message\":\"password=fixture-value\"}"
               "run --password 'fixture-value with missing quote"
               "password=\"fixture-value with missing quote"
               "{:passphrase \"fixture-value\" :count 3}" "Authorization: Bearer fixture-value"
               "Authorization: Basic fixture-value" "Cookie: session=fixture-value; mode=private"
               "https://user:fixture-value@gateway.example.com/path"
               "-----BEGIN PRIVATE KEY-----\nfixture-value\n-----END PRIVATE KEY-----"
               "-----BEGIN RSA PRIVATE KEY-----\nfixture-value"]]
        (let [public (util/redact-secret-text text)]
          (expect (not (str/includes? public "fixture-value")))
          (expect (str/includes? public "[REDACTED]"))
          (expect (= public (util/redact-secret-text public))))))
  (it "hides embedded handles and replaces only explicitly known unlabelled values"
      (expect (= "Use [SECRET HANDLE] now"
                 (util/redact-secret-text "Use vis-secret:fixture-handle now")))
      (expect (= "Rejected [REDACTED] / [REDACTED]"
                 (util/redact-secret-text "Rejected a.b / a" ["a" "a.b"])))
      (expect (= "[REDACTED]" (util/redact-secret-text "[REDACTED]" ["RED" "["]))))
  (it "keeps a map, a vector or a list after a credential-like key"
      ;; A test failure showed `{:tokens [REDACTED]"input" 3}`: only the opening brace went.
      (doseq [text ["{:tokens {\"input\" 3 \"output\" 4} :ok true}" "token: [1 2]"
                    ":credentials (read-config)"]]
        (expect (= text (util/redact-secret-text text)))))
  (it "preserves ordinary output and source marker literals"
      (doseq [text ["18 tests passed" "token budget is 42" "password is required"
                    "return {'__vis_object__': 'Example'}" "{:status :ok :count 3}"]]
        (expect (= text (util/redact-secret-text text))))))

(defdescribe truncate-test
             (it "head-clips to at most n chars, with no ellipsis"
                 (expect (= "abc" (util/truncate "abcdef" 3)))
                 (expect (= "abc" (util/truncate "abc" 3)))
                 (expect (= "ab" (util/truncate "ab" 3)))
                 (expect (= "" (util/truncate "abc" 0))))
             ;; The ONE head-clip in the engine, so it is also the one place that must
             ;; not hand a lone surrogate to a UTF-8 consumer downstream (JSON escape,
             ;; SQLite, the mobile client): a cut landing inside an astral char takes
             ;; one char less instead of splitting the pair.
             (it "never splits a surrogate pair"
                 (let [s
                       "ab👍cd"

                       utf8-clean?
                       (fn [^String t]
                         (= t (String. (.getBytes t "UTF-8") "UTF-8")))]

                   (expect (= "ab" (util/truncate s 3)))
                   (expect (= "ab👍" (util/truncate s 4)))
                   (doseq [n [2 3 4 5]]
                     (expect (utf8-clean? (util/truncate s n)))))))

(defdescribe fence-delimiter-test
             (it "never goes below the CommonMark minimum of three backticks"
                 (expect (= "```" (util/fence-delimiter "plain text")))
                 (expect (= "```" (util/fence-delimiter "")))
                 (expect (= "```" (util/fence-delimiter nil)))
                 (expect (= "```" (util/fence-delimiter "a `code` span"))))
             (it "outruns the longest backtick run in the body"
                 ;; A fixed triple-backtick wrapper is ambiguous: the INNER fence closes the
                 ;; outer block early and everything after it renders as prose.
                 (expect (= "````" (util/fence-delimiter "a ``` b")))
                 (expect (= "`````" (util/fence-delimiter "````")))
                 (expect (= "````" (util/fence-delimiter "``` one\n`` two")))))

(defdescribe fenced-test
             (it "wraps a body the body itself cannot close early"
                 (expect (= "```\nx\n```" (util/fenced "x")))
                 (expect (= "```clj\nx\n```" (util/fenced "x" "clj")))
                 (let [body
                       "```\nnested\n```"

                       out
                       (util/fenced body "md")

                       delimiter
                       (first (str/split-lines out))]

                   (expect (str/starts-with? delimiter "````"))
                   (expect (str/ends-with? out (str/replace delimiter "md" "")))
                   (expect (str/includes? out body)))))

;; Regression: Anthropic's summarized extended thinking ends every block with a
;; `thinking_delta` whose whole payload is `…`, so a two-word summary was
;; persisted and painted as `I need…` — reading exactly like Vis had truncated
;; the thought mid-word.
(defdescribe strip-elision-marker-test
             (it "drops the provider's trailing elision marker"
                 (expect (= "I need" (util/strip-elision-marker "I need…")))
                 (expect (= "I need" (util/strip-elision-marker "I need …")))
                 (expect (= "I need" (util/strip-elision-marker "I need…  ")))
                 (expect (= "" (util/strip-elision-marker "…"))))
             (it "leaves text the model actually wrote alone"
                 (expect (= "wait… then go" (util/strip-elision-marker "wait… then go")))
                 (expect (= "I need..." (util/strip-elision-marker "I need...")))
                 (expect (= "I need" (util/strip-elision-marker "I need")))
                 (expect (nil? (util/strip-elision-marker nil)))))

(defdescribe normalize-thinking-text-test
             (it "collapses blank-line runs and padded blank rows"
                 (expect (= "alpha\n beta\n gamma"
                            (util/normalize-thinking-text " alpha\n\n\n beta  \n\t\n gamma "))))
             (it "strips the elision marker the stream ends with"
                 (expect (= "I need" (util/normalize-thinking-text "I need…")))
                 (expect (= "first\nsecond" (util/normalize-thinking-text "first\n\nsecond …"))))
             (it "answers nil for nothing, so a blank tick never wipes the screen"
                 (expect (nil? (util/normalize-thinking-text nil)))
                 (expect (nil? (util/normalize-thinking-text "")))
                 (expect (nil? (util/normalize-thinking-text "   \n\n ")))
                 (expect (nil? (util/normalize-thinking-text "…")))))

;; Regression: the provider's CUT summary was rendered as the iteration's whole
;; thought — `I found…`, `So the issue…`, `The diff…` — reading as if Vis had
;; truncated the model, on iterations that had really thought for 10-25s. Then
;; the same cut, one sentence later, still reached the screen as a dangling
;; `… needed for Pocket models. The real bl` tail.
(defdescribe
  settled-thinking-text-test
  (it "clips a summary at the last sentence the model closed"
      (expect (= "The tests pass." (util/settled-thinking-text "The tests pass. I need…")))
      (expect (= "Checked the parser." (util/settled-thinking-text "Checked the parser.…")))
      (expect (= "No sentencepiece dependency is needed for Pocket models."
                 (util/settled-thinking-text
                   "No sentencepiece dependency is needed for Pocket models. The real bl…")))
      (expect (= "first" (util/settled-thinking-text "first\n\nsecond…"))))
  (it "keeps a summary that ends ON a closed sentence or heading untouched"
      (expect (= "One. Two. Three!" (util/settled-thinking-text "One. Two. Three!…")))
      (expect (= "Done?" (util/settled-thinking-text "Done?")))
      (expect (= "**Planning**" (util/settled-thinking-text "**Planning**")))
      (expect (= "## Check the parser" (util/settled-thinking-text "## Check the parser"))))
  (it "keeps a closed heading before partially streamed prose"
      (expect (= "**Planning**" (util/settled-thinking-text "**Planning**\nI should…"))))
  (it "drops a summary the provider cut before its first sentence"
      (expect (nil? (util/settled-thinking-text "So the issue…")))
      (expect (nil? (util/settled-thinking-text "I found…")))
      (expect (nil? (util/settled-thinking-text "I should…")))
      (expect (nil? (util/settled-thinking-text
                      "The condition looks right for `.txt` files, so I need…")))
      (expect (nil? (util/settled-thinking-text "The diff")))))

(defdescribe blank-string-test
             (it "non-blank trims to a value or nil"
                 (expect (= "x" (util/non-blank "  x  ")))
                 (expect (nil? (util/non-blank "   ")))
                 (expect (nil? (util/non-blank nil)))
                 (expect (= "7" (util/non-blank 7)))))

(defdescribe digest-test
             (it "matches the known SHA-256 of the empty input"
                 (expect (= "e3b0c44298fc1c149afbf4c8996fb92427ae41e4649b934ca495991b7852b855"
                            (util/sha256-hex "")))))

(defdescribe canonical-json-test
             ;; User request 2026-11-01: init! caps the print vars for logs, and digests and
             ;; stored text included only the first hundred elements.
             (it "prints every element and level under the process print caps"
                 (let [value {:items (vec (range 150)) :deep [[[[[[[[[[[[1]]]]]]]]]]]]}]
                   (binding [*print-length* 100
                             *print-level* 10]

                     (expect (= (wire/canonical value) (wire/parse-json (util/canonical-json value)))))))
             (it "sorts object keys and sets at every level without changing array order"
                 (let [left (array-map :z #{"z" "a"} :a [(array-map :y 0 :x :yes) 2 1])
                       right (array-map :a [(array-map :x :yes :y 0) 2 1] :z (sorted-set "a" "z"))]
                   (expect (= "{\"a\":[{\"x\":\"yes\",\"y\":0},2,1],\"z\":[\"a\",\"z\"]}"
                              (util/canonical-json left)
                              (util/canonical-json right))))))

(defdescribe secret-bytes-test
             (it "matches the RFC 4231 HMAC-SHA256 test vector"
                 (expect (= "5bdcc146bf60754e6a042426089575c75a003f089d2739839dec58b964ec3843"
                            (util/bytes->hex (util/hmac-sha256
                                               (util/utf8 "Jefe")
                                               (util/utf8 "what do ya want for nothing?")))))))

(defdescribe byte-text-test
             (it "writes RFC 4648 base64url without padding"
                 (expect (= ["" "Zg" "Zm8" "Zm9v" "-_8"]
                            (mapv util/base64url
                                  [(byte-array 0) (util/utf8 "f") (util/utf8 "fo") (util/utf8 "foo")
                                   (byte-array [(unchecked-byte 0xfb) (unchecked-byte 0xff)])])))))

(defn- key-pair
  ^java.security.KeyPair [^String algorithm ^java.security.spec.AlgorithmParameterSpec spec]
  (.generateKeyPair (doto (java.security.KeyPairGenerator/getInstance algorithm)
                      (.initialize spec))))

(defn- jws-verifies?
  "True when the JCA `algorithm` verifies the signature of `token` with `public`."
  [^String algorithm ^java.security.PublicKey public ^String token]
  (let [[header claims ^String signature] (str/split token #"\.")]
    (.verify (doto (java.security.Signature/getInstance algorithm)
               (.initVerify public)
               (.update (util/utf8 (str header "." claims))))
             (.decode (java.util.Base64/getUrlDecoder) signature))))

(defdescribe
  compact-jws-test
  (it
    "signs ES256 as the raw 64-byte R and S that the JDK verifies"
    (let [pair
          (key-pair "EC" (java.security.spec.ECGenParameterSpec. "secp256r1"))

          header
          "{\"alg\":\"ES256\",\"typ\":\"JWT\"}"

          tokens
          (vec (repeatedly 200 #(util/compact-jws (.getPrivate pair) header "{\"sub\":\"vis\"}")))]

      (expect (str/starts-with? (first tokens) (str (util/base64url (util/utf8 header)) ".")))
      (expect (every? #(= 64
                          (alength (.decode (java.util.Base64/getUrlDecoder)
                                            ^String (last (str/split % #"\.")))))
                      tokens))
      (expect (every? #(jws-verifies? "SHA256withECDSAinP1363Format" (.getPublic pair) %) tokens))))
  (it "pads a short DER integer and drops the sign byte of a long one"
      (let [r
            (cons 0x80 (repeat 31 0x11))

            s
            (repeat 31 0x22)

            der
            (byte-array (map unchecked-byte (concat [0x30 68 0x02 33 0x00] r [0x02 31] s)))]

        (expect (= (map unchecked-byte (concat r [0x00] s)) (seq (#'util/der->jose der))))))
  (it "signs RS256 with an RSA key"
      (let [pair (key-pair "RSA"
                           (java.security.spec.RSAKeyGenParameterSpec.
                             2048
                             java.security.spec.RSAKeyGenParameterSpec/F4))]
        (expect (jws-verifies? "SHA256withRSA"
                               (.getPublic pair)
                               (util/compact-jws (.getPrivate pair) "{\"alg\":\"RS256\"}" "{}")))))
  (it "refuses a key without an algorithm here"
      (let [pair (key-pair "EC" (java.security.spec.ECGenParameterSpec. "secp384r1"))]
        (expect (throws? IllegalArgumentException
                         #(util/compact-jws (.getPrivate pair) "{}" "{}"))))))

(defdescribe bounded-memoize-test
             (it "evicts the oldest inputs when the entry limit is reached"
                 (let [calls
                       (atom [])

                       cached
                       (util/bounded-memoize (fn [x]
                                               (swap! calls conj x)
                                               x)
                                             2
                                             100
                                             (fn [_ _]
                                               1))]

                   (doseq [x [:a :b :a :c :a]]
                     (cached x))
                   (expect (= [:a :b :c :a] @calls))))
             (it "counts input and result weight, and bypasses oversized entries"
                 (let [calls
                       (atom [])

                       cached
                       (util/bounded-memoize (fn [s]
                                               (swap! calls conj s)
                                               s)
                                             20
                                             12
                                             (fn [[s] result]
                                               (+ (count s) (count result))))]

                   (doseq [s ["aaa" "bbb" "aaa" "cccc" "aaa" "oversized" "oversized"]]
                     (cached s))
                   (expect (= ["aaa" "bbb" "cccc" "aaa" "oversized" "oversized"] @calls))))
             (it "caches nil and false, but does not cache failures"
                 (let [calls
                       (atom 0)

                       cached
                       (util/bounded-memoize
                         (fn [value]
                           (swap! calls inc)
                           (if (= :failure value) (throw (ex-info "fixture failure" {})) value))
                         4
                         100
                         (fn [_ _]
                           1))]

                   (doseq [value [nil nil false false]]
                     (expect (= value (cached value))))
                   (dotimes [_ 2]
                     (expect (throws? clojure.lang.ExceptionInfo #(cached :failure))))
                   (expect (= 4 @calls))))
             (it "computes unrelated misses without holding a shared lock"
                 (let [entered
                       (promise)

                       release
                       (promise)

                       cached
                       (util/bounded-memoize
                         (fn [value]
                           (when (= :slow value) (deliver entered true) @release)
                           value)
                         4
                         100
                         (fn [_ _]
                           1))

                       slow
                       (future (cached :slow))]

                   (try (expect (= true (deref entered 2000 :timeout)))
                        (let [fast (future (cached :fast))]
                          (expect (= :fast (deref fast 2000 :timeout))))
                        (finally (deliver release true) (deref slow 2000 :timeout)))))
             (it "keeps exact equality for different strings with the same Java hash"
                 (let [calls
                       (atom 0)

                       cached
                       (util/bounded-memoize (fn [x]
                                               (swap! calls inc)
                                               x)
                                             4
                                             100
                                             (fn [_ _]
                                               1))]

                   (expect (= (.hashCode "Aa") (.hashCode "BB")))
                   (expect (= "Aa" (cached "Aa")))
                   (expect (= "BB" (cached "BB")))
                   (expect (= "Aa" (cached "Aa")))
                   (expect (= 2 @calls)))))

(defdescribe transformed-memoize-key-test
             (it "uses transformed keys and passes original arguments to the weight function"
                 (let [calls
                       (atom 0)

                       weighed
                       (atom [])

                       cached
                       (util/bounded-memoize (fn [request]
                                               (swap! calls inc)
                                               (:version request))
                                             2
                                             100
                                             (fn [args result]
                                               (swap! weighed conj [args result])
                                               1)
                                             (fn [[request]]
                                               (:version request)))

                       first-request
                       {:version 1 :unused "first source"}]

                   (expect (= 1 (cached first-request)))
                   (expect (= 1 (cached {:version 1 :unused "second source"})))
                   (expect (= 1 @calls))
                   (expect (= [[[first-request] 1]] @weighed)))))

;; User report 2026-10-31: each cache had its own copy of this identity check. These
;; rules pin the one shared cache that replaces the copies.
(defdescribe
  identity-checked-cache-test
  (it "reuses a value while each part is the same object, and computes an equal copy again"
      (let [calls
            (atom 0)

            cache
            (atom {})

            config
            {"a" 1}

            copy
            (into {} config)

            compute
            #(swap! calls inc)]

        (expect (not (identical? config copy)))
        (expect (= 1 (util/cached cache 4 :config [config] compute)))
        (expect (= 1 (util/cached cache 4 :config [config] compute)))
        (expect (= 2 (util/cached cache 4 :config [copy] compute)))
        (expect (= 3 (util/cached cache 4 :config [copy config] compute)))
        (expect (= 3 @calls))))
  (it "keeps nil and false, but not a failure"
      (let [calls
            (atom 0)

            cache
            (atom {})

            compute
            (fn [value]
              #(do (swap! calls inc)
                   (if (= :failure value) (throw (ex-info "fixture failure" {})) value)))]

        (doseq [value [nil false]]
          (dotimes [_ 2]
            (expect (= value (util/cached cache 4 [value] [] (compute value))))))
        (expect (= 2 @calls))
        (dotimes [_ 2]
          (expect (throws? clojure.lang.ExceptionInfo
                           #(util/cached cache 4 :failure [] (compute :failure)))))
        (expect (= 4 @calls))))
  (it "empties the map for a new key at the limit, and replaces a known key in place"
      (let [cache (atom {})]
        (util/cached cache 2 :a [] (constantly 1))
        (util/cached cache 2 :b [] (constantly 2))
        (util/cached cache 2 :b [:changed] (constantly 3))
        (expect (= {:a [[] 1] :b [[:changed] 3]} @cache))
        (util/cached cache 2 :c [] (constantly 4))
        (expect (= {:c [[] 4]} @cache)))))

(defdescribe memo-scope-test
             (it "computes each key once inside a scope, and on each call outside one"
                 (let [calls
                       (atom 0)

                       db
                       {:store 1}

                       compute
                       #(swap! calls inc)]

                   (util/with-memo-scope (dotimes [_ 3]
                                           (expect (= 1 (util/scope-cached :values [db] compute)))))
                   (dotimes [_ 2]
                     (util/scope-cached :values [db] compute))
                   (expect (= 3 @calls))))
             (it "keeps the outer scope inside a nested one"
                 (let [calls
                       (atom 0)

                       compute
                       #(swap! calls inc)]

                   (util/with-memo-scope (util/scope-cached :values [] compute)
                                         (util/with-memo-scope
                                           (util/scope-cached :values [] compute)))
                   (expect (= 1 @calls)))))

(defn- eventually
  "True once `pred` answers true within five seconds."
  [pred]
  (util/poll (util/deadline-ms 5) 5 #(if (pred) (reduced true) false)))

;; User report 2026-10-31: each time-limited cache had its own copy of this expiry check.
;; These rules pin the shared caches that replace the copies.
(defdescribe ttl-cache-test
             (it "reuses a value until its time ends, and computes it again after that"
                 (let [calls
                       (atom 0)

                       cache
                       (atom {})

                       compute
                       #(swap! calls inc)]

                   (expect (= 1 (util/ttl-cached cache 60000 :fresh compute)))
                   (expect (= 1 (util/ttl-cached cache 60000 :fresh compute)))
                   (expect (= 2 (util/ttl-cached cache 0 :expired compute)))
                   (expect (= 3 (util/ttl-cached cache 0 :expired compute)))))
             (it "keeps nil and false, but not a failure"
                 (let [calls
                       (atom 0)

                       cache
                       (atom {})

                       compute
                       (fn [value]
                         #(do
                            (swap! calls inc)
                            (if (= :failure value) (throw (ex-info "fixture failure" {})) value)))]

                   (doseq [value [nil false]]
                     (dotimes [_ 2]
                       (expect (= value (util/ttl-cached cache 60000 [value] (compute value))))))
                   (expect (= 2 @calls))
                   (dotimes [_ 2]
                     (expect (throws? clojure.lang.ExceptionInfo
                                      #(util/ttl-cached cache 60000 :failure (compute :failure)))))
                   (expect (= 4 @calls))))
             (it "counts the time from the end of a slow computation"
                 ;; A value slower than its time must still be reused. Dated from the start of the
                 ;; computation, it was stale on arrival, so each read computed it again.
                 (let [calls
                       (atom 0)

                       cache
                       (atom {})

                       compute
                       #(do (Thread/sleep 500) (swap! calls inc))]

                   (util/ttl-cached cache 400 :slow compute)
                   (expect (= 1 (util/ttl-cached cache 400 :slow compute)))
                   (expect (= 1 @calls)))))

(defdescribe
  refreshed-cache-test
  (it "answers an expired value at once, and computes one next value for each cache and key"
      (let [gate
            (promise)

            started
            (atom [])

            cache
            (atom {:k [0 :old] :other [0 :old]})

            twin
            (atom {:k [0 :old]})

            compute
            (fn [label]
              #(do (swap! started conj label) (deref gate 10000 nil) [:new label]))

            read
            (fn [c k label]
              (deref (future (util/refreshed c 60000 k (compute label) false)) 2000 ::blocked))]

        (expect (= :old (read cache :k :k)))
        (expect (eventually #(= [:k] @started)))
        (dotimes [_ 3]
          (expect (= :old (read cache :k :k))))
        (expect (= :old (read cache :other :other)))
        (expect (= :old (read twin :k :twin)))
        (expect (eventually #(= #{:k :other :twin} (set @started))))
        (deliver gate true)
        (expect (eventually #(= [:new :k] (read cache :k :again))))
        (expect (eventually #(= [:new :other] (read cache :other :again))))
        (expect (= 3 (count @started)))))
  (it "keeps the old value after a failure, and computes again after each expiry"
      (let [calls
            (atom 0)

            cache
            (atom {:k [0 :old]})

            seen
            (atom #{})

            compute
            #(if (= 1 (swap! calls inc)) (throw (ex-info "fixture failure" {})) :new)]

        (expect (eventually #(let [value (util/refreshed cache 60000 :k compute false)] (swap! seen
                                                                                          conj
                                                                                          value)
                               (= :new value))))
        (expect (= #{:old :new} @seen))
        (expect (= 2 @calls))
        (swap! cache assoc :k [0 :new])
        (expect (eventually #(do (util/refreshed cache 60000 :k compute false) (= 3 @calls))))))
  (it "computes one value when a reader gets the slot after the value arrived"
      ;; A reader saw the old entry, then got the slot after the computation stored its
      ;; value and released the slot. It started a second computation: 35 of 300 runs.
      (let [trial (fn []
                    (let [cache (atom {:k [0 :old]})
                          calls (atom 0)
                          compute #(do (swap! calls inc) :new)
                          go (promise)
                          readers (mapv (fn [_]
                                          (future @go
                                                  (dotimes [_ 200]
                                                    (util/refreshed cache 60000 :k compute false))))
                                        (range 8))]

                      (deliver go true)
                      (run! deref readers)
                      (eventually #(= :new (util/refreshed cache 60000 :k compute false)))
                      @calls))]
        (expect (= #{1} (set (repeatedly 150 trial))))))
  (it "computes a missing value on this thread with wait?, else answers nil first"
      (let [cache (atom {})]
        (expect (= 1 (util/refreshed cache 60000 :wait (constantly 1) true)))
        (expect (nil? (util/refreshed cache 60000 :background (constantly 2) false)))
        (expect (eventually #(= 2
                                (util/refreshed cache 60000 :background (constantly 3) false)))))))

(defdescribe poll-test
             (it "stops at the first reduced answer"
                 (let [calls (atom 0)]
                   (expect (= :done
                              (util/poll (util/deadline-ms 5)
                                         1
                                         #(if (= 3 (swap! calls inc)) (reduced :done) :waiting))))
                   (expect (= 3 @calls))))
             (it "answers the last answer at the deadline without sleeping past it"
                 (let [started (util/now-ms)]
                   (expect (= :waiting (util/poll (+ started 50) 1000 (constantly :waiting))))
                   (expect (< (- (util/now-ms) started) 900))))
             (it "counts whole seconds left, rounded up, and 0 after the deadline"
                 (expect (<= 4 (util/seconds-left (util/deadline-ms 5)) 5))
                 (expect (zero? (util/seconds-left (- (util/now-ms) 1000))))))
