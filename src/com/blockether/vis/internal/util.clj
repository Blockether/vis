(ns com.blockether.vis.internal.util
  "The engine's one shared leaf: the primitives every namespace kept re-rolling —
   a millisecond clock, the two blank-string idioms, a trimmed environment read,
   UTF-8 bytes, SHA-256, HMAC-SHA256, secure random bytes, unpadded base64url,
   byte concatenation, the hex fold, compact JWS signing, a daemon thread
   factory and the caches: a bounded memo, an identity-checked cache, one memo
   scope for work at one moment, such as a context render, and a time-limited cache
   that can refresh in the background.

   It requires no other engine namespace. That is the whole
   contract: a leaf can be required from anywhere — specs that load during
   namespace initialization, the gateway, the sandbox — without a cycle to
   reason about. Everything here is a pure function of its arguments (or of one
   process-wide reading). The caches are the one exception: they change the atoms
   that their callers pass, and [[refreshed]] also keeps the set of computations
   that run now. No reading here may become a top-level value: a `def` that CALLS
   one freezes the BUILDER's answer into the native image
   (`native-image-env-capture-test` is the gate).

   A name earns a place here when a THIRD namespace needs it. A helper with one
   caller belongs beside its caller, not in this file."
  (:require [charred.api :as json]
            [clojure.string :as str]
            [com.blockether.vis.contract.wire :as wire]
            [taoensso.telemere :as tel])
  (:import (charred JSONWriter)
           (java.io StringWriter)
           (java.nio.charset StandardCharsets)
           (java.security MessageDigest PrivateKey SecureRandom Signature)
           (java.security.interfaces ECPrivateKey RSAPrivateKey)
           (java.util Base64)
           (java.util.concurrent ThreadFactory)
           (java.util.concurrent.atomic AtomicLong)
           (java.util.function BiConsumer)
           (javax.crypto Mac)
           (javax.crypto.spec SecretKeySpec)))

(def ^:private json-object-writer
  (reify
    BiConsumer
      (accept [_ writer value] (json/default-object-writer writer value))))

(defn json-str
  "Encode raw data with Charred's default escaping and object conversion.
   Gateway payloads still use contract.wire/json-str for canonical key/value shapes.

   Write directly to the in-memory sink: Charred's convenience function wraps it
   in a BufferedWriter, allocating an unnecessary 16 KiB buffer for every message."
  ^String [value]
  (let [out (StringWriter.)]
    (with-open [writer (JSONWriter. out true true true nil json-object-writer)]
      (.writeObject writer value))
    (.toString out)))

(defn bounded-memoize
  "Memoize immutable inputs with entry and weight limits. Evict the oldest entry first.
   Compute misses outside cache updates. Concurrent misses can compute more than once.
   `weight-fn` receives the original arguments and result, and estimates retained bytes.
   `key-fn` receives the arguments. Store only its key, not the original arguments.
   Keep every input that affects the result in the key."
  ([f max-entries max-weight weight-fn]
   (bounded-memoize f max-entries max-weight weight-fn identity))
  ([f max-entries max-weight weight-fn key-fn]
   {:pre [(pos-int? max-entries) (pos-int? max-weight)]}
   (let [max-entries
         (long max-entries)

         max-weight
         (long max-weight)

         state
         (atom {:entries {} :order clojure.lang.PersistentQueue/EMPTY :weight 0})]

     (fn [& args]
       (let [key (key-fn args)]
         (if-let [entry (find (:entries @state) key)]
           (:value (val entry))
           (let [value (apply f args)
                 weight (max 1 (long (weight-fn args value)))]

             (when (<= weight max-weight)
               (swap! state (fn [current]
                              (if (contains? (:entries current) key)
                                current
                                (let [room (loop [s current]
                                             (if (or (>= (count (:entries s)) max-entries)
                                                     (> (+ (long (:weight s)) weight) max-weight))
                                               (let [old (peek (:order s))]
                                                 (recur (-> s
                                                            (update :weight
                                                                    -
                                                                    (get-in s
                                                                            [:entries old :weight]))
                                                            (update :entries dissoc old)
                                                            (update :order pop))))
                                               s))]
                                  (-> room
                                      (assoc-in [:entries key] {:value value :weight weight})
                                      (update :order conj key)
                                      (update :weight + weight)))))))
             value)))))))

(defn string-chars
  "The characters of every string inside `value`, a cheap retained-size weight for
   [[bounded-memoize]]."
  ^long [value]
  (cond (string? value) (count value)
        (map? value) (reduce-kv (fn [^long n _ v]
                                  (+ n (string-chars v)))
                                0
                                value)
        (coll? value) (reduce (fn [^long n v]
                                (+ n (string-chars v)))
                              0
                              value)
        :else 0))

(defn- same-parts?
  "True when `parts` and `stored` have the same length and each part is the same object."
  [parts stored]
  (let [n (count parts)]
    (and (== n (count stored))
         (loop [i 0]
           (or (== i n) (and (identical? (nth parts i) (nth stored i)) (recur (inc i))))))))

(defn cached
  "The value of `(f)` kept in `cache`, an atom of key -> `[parts value]`.
   Reuse the value of `k` while each item of the `parts` vector is `identical?` to the
   stored one. A new but equal input computes again, without a deep compare. Put every
   input of `f` in `k` or `parts`. Nil and false are kept too; a failure is not.
   A new key empties the map first when it already holds `limit` keys. Reset `cache`
   to `{}` to forget every value. `f` runs outside the atom update, so concurrent
   misses can compute more than once."
  [cache limit k parts f]
  (let [entry (get @cache k)]
    (if (and entry (same-parts? parts (nth entry 0)))
      (nth entry 1)
      (let [value (f)]
        (swap! cache (fn [m]
                       (assoc (if (or (contains? m k) (< (count m) (long limit))) m {})
                         k [parts value])))
        value))))

(def ^:dynamic *memo-scope*
  "An atom of key -> `[parts value]` while [[with-memo-scope]] runs, else nil."
  nil)

(defmacro with-memo-scope
  "Run `body` in one memo scope, where [[scope-cached]] computes each key once. Use it for
   work that reads its inputs at one moment, such as one context render. An outer scope
   stays in force. Bind [[*memo-scope*]] to nil inside it for a fresh read."
  [& body]
  `(binding [*memo-scope* (or *memo-scope* (atom {}))]
     ~@body))

(defn scope-cached
  "`(f)`, kept for `k` and `parts` as in [[cached]] inside [[with-memo-scope]], else
   computed on each call."
  [k parts f]
  (if-let [scope *memo-scope*]
    (cached scope Long/MAX_VALUE k parts f)
    (f)))

(def ^:private secret-key-pattern
  #"(?i)(?:password|passwd|passphrase|secret|token|authorization|cookie|otp|(?:api|private|access)[_-]?key|credentials?)")

(def ^:private secret-value-pattern
  ;; A bare value never opens a map, a vector or a list: that is structure, not a secret.
  #"(\[REDACTED\]|\[SECRET HANDLE\]|\"(?:[^\"\\]++|\\.)*+(?:\"|\z)|'(?:[^'\\]++|\\.)*+(?:'|\z)|[^\s,;{(\[}\])\"'][^\s,;}\])\"']*)")

(def ^:private secret-assignment-pattern
  (re-pattern (str "(?i)(?<![\\w.-])(?=[\\w.-]*"
                   secret-key-pattern
                   ")"
                   "([\\w.-]++)([\"']?[ \\t]*[:=][ \\t]*)"
                   secret-value-pattern)))

(def ^:private secret-argument-pattern
  (re-pattern (str "(?i)(?<![\\w.-])((?:--|:)(?=[\\w.-]*"
                   secret-key-pattern
                   ")[\\w.-]++)"
                   "([ \\t]+)"
                   secret-value-pattern)))

(def shell-verb
  "The Python name of the model's shell verb: `powershell` on native Windows, else
   `bash`. Both run the same implementation; only the command language changes.
   Under WSL the JVM reports `os.name=Linux`, so WSL keeps its own real `bash`.
   An extension SDK call still names the service `bash` on every host."
  (if (str/starts-with? (str (System/getProperty "os.name")) "Windows") "powershell" "bash"))

(defn secret-key?
  "Whether a named data key denotes credentials. Non-name keys are not secrets."
  [key]
  (boolean (and (or (string? key) (keyword? key) (symbol? key))
                (re-find secret-key-pattern (name key)))))

(defn- redact-assignment
  [[match key separator value]]
  (if (secret-key? key)
    (str key
         separator
         (if (contains? #{\" \'} (first value))
           (str (first value) "[REDACTED]" (first value))
           "[REDACTED]"))
    match))

(defn redact-secret-text
  "Redact labelled credentials, credential headers/URLs, private PEM keys and
   embedded vault handles in PRESENTATION text. This is not a detector for
   arbitrary unlabelled or encoded secrets. Raw tool values must not pass here.

   Optional `known-secrets` are literal values local to one form validation, not
   a registry. Replace them in one pass, longest first, preserving redaction
   markers so repeated presentation/sink passes are idempotent."
  ([text] (redact-secret-text text nil))
  ([text known-secrets]
   (let [secrets
         (->> known-secrets
              (filter #(and (string? %) (seq %)))
              distinct
              (sort-by count >))

         text
         (if (seq secrets)
           (str/replace text
                        (re-pattern
                          (str "\\[REDACTED\\]|\\[SECRET HANDLE\\]|"
                               (str/join "|" (map #(java.util.regex.Pattern/quote %) secrets))))
                        #(if (contains? #{"[REDACTED]" "[SECRET HANDLE]"} %) % "[REDACTED]"))
           text)]

     (->
       text
       (str/replace #"vis-secret:[A-Za-z0-9._-]+" "[SECRET HANDLE]")
       (str/replace
         #"(?s)-----BEGIN (?:[A-Z0-9]+ )?PRIVATE KEY-----.*?(?:-----END (?:[A-Z0-9]+ )?PRIVATE KEY-----|\z)"
         "[REDACTED]")
       (str/replace #"(?i)(?<![\w+.-])([a-z][a-z0-9+.-]*://)[^\s/@]+:[^\s/@]+@" "$1[REDACTED]@")
       (str/replace #"(?im)((?:proxy-)?authorization|(?:set-)?cookie)([ \t]*:[ \t]*)([^\r\n]*+)"
                    (fn [[_ key separator _]]
                      (str key separator "[REDACTED]")))
       (str/replace secret-assignment-pattern redact-assignment)
       (str/replace secret-argument-pattern redact-assignment)))))

(defn now-ms
  "Milliseconds since the epoch — the engine's one wall clock."
  ^long []
  (System/currentTimeMillis))

(defn deadline-ms
  "The [[now-ms]] instant `secs` seconds from now."
  ^long [secs]
  (+ (now-ms) (* 1000 (long secs))))

(defn seconds-left
  "Whole seconds until `deadline`, rounded up. Answers 0 once it has passed."
  ^long [^long deadline]
  (max 0 (long (Math/ceil (/ (- deadline (now-ms)) 1000.0)))))

(defn poll
  "Call `f` every `interval-ms` until it answers a `reduced` value or `deadline` passes.
   Answer the reduced value, or the last answer of `f` at the deadline. No sleep goes past
   the deadline. An interrupt ends the wait with `InterruptedException`."
  [^long deadline ^long interval-ms f]
  (loop []

    (let [v (f)]
      (cond (reduced? v) @v
            (>= (now-ms) deadline) v
            :else (do (Thread/sleep (max 1 (min interval-ms (- deadline (now-ms))))) (recur))))))

(defn- store!
  "Keep `value` for `k` in `cache` until `ttl-ms` milliseconds from now, and return it."
  [cache ttl-ms k value]
  (swap! cache assoc k [(+ (now-ms) (long ttl-ms)) value])
  value)

(defn ttl-cached
  "The value of `(f)` kept in `cache`, an atom of key -> `[expires-at value]`.
   Reuse the value of `k` until `ttl-ms` milliseconds after `f` returned it. Nil and false
   are kept too; a failure is not. Reset `cache` to `{}` to forget every value, or dissoc
   a key to forget one. `f` runs outside the atom update, so concurrent misses can compute
   more than once."
  [cache ttl-ms k f]
  (let [entry (get @cache k)]
    (if (and entry (< (now-ms) (long (nth entry 0)))) (nth entry 1) (store! cache ttl-ms k (f)))))

(defonce ^:private refreshing
  ;; The `[cache key]` pairs whose [[refreshed]] computation runs now.
  (atom #{}))

(defn- refresh!
  "Compute `k` of `cache` again on a future, unless that computation runs already. A
   caller can read an old entry, then get the slot after another computation stored its
   value and released the slot. So read the entry again with the slot held."
  [cache ttl-ms k f]
  (let [slot [cache k]]
    (when-not (contains? (first (swap-vals! refreshing conj slot)) slot)
      (let [entry (get @cache k)]
        (if (and entry (< (now-ms) (long (nth entry 0))))
          (swap! refreshing disj slot)
          (future (try
                    (store! cache ttl-ms k (f))
                    (catch Throwable t
                      (tel/log!
                        {:level :warn :id ::cache-refresh-failed :data {:key (wire/json-str k)} :error t}))
                    (finally (swap! refreshing disj slot)))))))
    nil))

(defn refreshed
  "The value of `(f)` kept in `cache` as in [[ttl-cached]], without a wait while a value
   exists. After `ttl-ms`, return the old value and compute the next one on a future, one
   at a time for each cache and key. A failure keeps the old value. For a key without a
   value, compute it on this thread when `wait?`, else start the future and return nil."
  [cache ttl-ms k f wait?]
  (let [entry (get @cache k)]
    (cond (nil? entry) (if wait? (ttl-cached cache ttl-ms k f) (refresh! cache ttl-ms k f))
          (< (now-ms) (long (nth entry 0))) (nth entry 1)
          :else (do (refresh! cache ttl-ms k f) (nth entry 1)))))

(defn non-blank-string?
  "True when `x` is a string carrying something other than whitespace."
  [x]
  (and (string? x) (not (str/blank? x))))

(defn non-blank
  "`x` trimmed to a string, or nil when it is nil, empty or all whitespace."
  ^String [x]
  (let [s (some-> x
                  str
                  str/trim)]
    (when-not (str/blank? s) s)))

(defn url-host
  "`host` as a URL writes it: an IPv6 literal goes in brackets."
  [host]
  (let [host (str host)]
    (if (and (str/includes? host ":") (not (str/starts-with? host "["))) (str "[" host "]") host)))

(defn env-val
  "Environment variable `k`, trimmed, or nil when it is unset or blank."
  ^String [^String k]
  (non-blank (System/getenv k)))

(defn native-image?
  "True when this is the compiled binary rather than a JVM run.

   The two runtimes differ in what they may ASSUME - a spawn argv, a memory
   floor, a timeout - so the question is asked in several unrelated places and
   answered here once. `imagecode` is set at build time as well, so a caller
   that must tell BUILD from RUNTIME reads the property itself."
  []
  (some? (System/getProperty "org.graalvm.nativeimage.imagecode")))

(defn daemon-thread-factory
  "A thread factory for a background executor. Its threads are daemons, so they
   never keep the process alive. Their names are `prefix-1`, `prefix-2` and so
   on, so a thread dump names the owner."
  ^ThreadFactory [^String prefix]
  (let [counter (AtomicLong.)]
    (reify
      ThreadFactory
        (newThread [_ runnable]
          (doto (Thread. ^Runnable runnable (str prefix "-" (.incrementAndGet counter)))
            (.setDaemon true))))))

(defn utf8
  "`s` as UTF-8 bytes — the one charset every vis wire format names."
  ^bytes [^String s]
  (.getBytes s StandardCharsets/UTF_8))

(defn bytes->hex
  "Lowercase hex of `b`, two characters per byte and no separators."
  ^String [^bytes b]
  (let [sb (StringBuilder. (* 2 (alength b)))]
    (dotimes [i (alength b)]
      (let [v (bit-and (aget b i) 0xff)]
        (when (< v 16) (.append sb \0))
        (.append sb (Integer/toHexString v))))
    (.toString sb)))

(defn sha256-digest
  "A fresh SHA-256 `MessageDigest` — for the streaming case, where the content
   arrives in chunks and `sha256` would need it all in memory at once."
  ^MessageDigest []
  (MessageDigest/getInstance "SHA-256"))

(defn sha256 "SHA-256 digest bytes of `b`." ^bytes [^bytes b] (.digest (sha256-digest) b))

(defn sha256-hex
  "Lowercase-hex SHA-256 of bytes, or of a string's UTF-8 bytes — the ONE
   content-identity fold in the engine: cache keys, replay dedup, source
   markers and pairing all read the same digits for the same input."
  ^String [x]
  (bytes->hex (sha256 (if (bytes? x) x (utf8 (str x))))))

(defn canonical-json
  "Ordered JSON text for content identities and cache keys."
  ^String [x]
  (wire/ordered-json-str x))

(defn hmac-sha256
  "HMAC-SHA256 of `data` with `key` — the one MAC that webhook signatures and
   Web Push key derivation share."
  ^bytes [^bytes key ^bytes data]
  (let [mac (Mac/getInstance "HmacSHA256")]
    (.init mac (SecretKeySpec. key "HmacSHA256"))
    (.doFinal mac data)))

(defn random-bytes
  "`n` cryptographically random bytes for secrets, nonces and OAuth state. Each
   call uses a fresh `SecureRandom`, so no generator becomes a top-level value
   that the native image could freeze."
  ^bytes [^long n]
  (let [b (byte-array n)]
    (.nextBytes (SecureRandom.) b)
    b))

(defn base64url
  "Unpadded base64url text of `b`, the form of JWT parts, PKCE values, Web Push
   keys and URL-safe secrets."
  ^String [^bytes b]
  (.encodeToString (.withoutPadding (Base64/getUrlEncoder)) b))

(defn constant-time=?
  "Timing-safe comparison for secret strings. Plain `=` stops at the first byte that
   differs, so response timing would leak a token's length and prefix.
   `MessageDigest/isEqual` compares in constant time. A nil never matches."
  [^String a ^String b]
  (boolean (and a b (MessageDigest/isEqual (utf8 a) (utf8 b)))))

(defn concat-bytes
  "One array with the bytes of each array in `arrays`, in order."
  ^bytes [& arrays]
  (let [output (byte-array (reduce (fn [^long total ^bytes array]
                                     (+ total (alength array)))
                                   0
                                   arrays))]
    (loop [offset 0
           remaining arrays]

      (if-let [^bytes array (first remaining)]
        (do (System/arraycopy array 0 output offset (alength array))
            (recur (+ offset (alength array)) (next remaining)))
        output))))

(defn- p256-integer
  "The DER INTEGER of `length` bytes at `offset` in `der`, as 32 big-endian bytes.
   DER adds a zero byte before a high first byte and drops leading zero bytes, so
   the integer can have 33 bytes or fewer than 32."
  ^bytes [^bytes der ^long offset ^long length]
  (let [output
        (byte-array 32)

        size
        (min length 32)]

    (System/arraycopy der (+ offset (- length size)) output (- 32 size) size)
    output))

(defn- der->jose
  "The raw `R‖S` form (RFC 7518 §3.4) of the DER ECDSA P-256 signature `der`.
   JCA signs in DER: a SEQUENCE of the two INTEGERs R and S."
  ^bytes [^bytes der]
  (let [r-length
        (long (aget der 3))

        s-offset
        (+ 6 r-length)]

    (concat-bytes (p256-integer der 4 r-length)
                  (p256-integer der s-offset (long (aget der (dec s-offset)))))))

(defn compact-jws
  "The compact JWS `header.claims.signature` (RFC 7515) of the JSON texts `header`
   and `claims`. The key selects the algorithm: a P-256 EC key signs ES256 and an
   RSA key signs RS256. The `alg` of `header` must name the same algorithm."
  ^String [^PrivateKey key ^String header ^String claims]
  (let [es256?
        (and (instance? ECPrivateKey key)
             (= 256 (.getFieldSize (.getField (.getCurve (.getParams ^ECPrivateKey key))))))

        ^Signature signer
        (cond es256? (Signature/getInstance "SHA256withECDSA")
              (instance? RSAPrivateKey key) (Signature/getInstance "SHA256withRSA")
              :else (throw (IllegalArgumentException.
                             (str "No JWS algorithm for a " (.getAlgorithm key) " key"))))

        input
        (str (base64url (utf8 header)) "." (base64url (utf8 claims)))]

    (.initSign signer key)
    (.update signer (utf8 input))
    (let [signature (.sign signer)]
      (str input "." (base64url (if es256? (der->jose signature) signature))))))

;; ── Strings ──────────────────────────────────────────────────────────────

(defn truncate
  "Head-clip `s` to at most `n` chars (no ellipsis) — the engine's ONE head-clip,
   so it is also the one place that must never hand a lone surrogate to a UTF-8
   consumer downstream (JSON escape, SQLite, the mobile client): a cut that would
   land inside an astral char takes one char less instead of splitting the pair."
  [s ^long n]
  (let [^String s
        (str s)

        c
        (long (count s))]

    (if (> c n)
      (let [cut (if (and (pos? n) (Character/isHighSurrogate (.charAt s (dec n)))) (dec n) n)]
        (subs s 0 (max 0 cut)))
      s)))

(defn fence-delimiter
  "Markdown fence delimiter (a backtick run) longer than any backtick run in
   `body`. Arbitrary content — a file being read, a diff of a Markdown file, a
   tool's stdout — carries Markdown fences of its own; a fixed triple-backtick
   wrapper is then ambiguous and the INNER fence closes the outer block early,
   so everything after it renders as prose instead of code. CommonMark permits
   longer fences: pick the shortest safe one."
  [body]
  (let [max-run (->> (re-seq #"`+" (str body))
                     (map count)
                     (reduce max 0))]
    (apply str (repeat (max 3 (inc (long max-run))) "`"))))

(defn fenced
  "Wrap `body` in a fenced code block `body` itself cannot close early, with an
   optional `lang` info string. Callers keep their own blank/nil guards."
  ([body] (fenced body nil))
  ([body lang]
   (let [body
         (str body)

         delimiter
         (fence-delimiter body)]

     (str delimiter (or lang "") "\n" body "\n" delimiter))))

(def ^:private elision-marker-pattern
  "Trailing summary-elision marker on provider reasoning text.

   With summarized extended thinking, Anthropic ENDS a thinking block with a
   `thinking_delta` whose entire payload is the single character `…` — traced
   straight off the wire (`-Dsvar.stream.trace=true`: 16 such SSE lines in one
   run) and visible in the session journals, where 100 of 218 non-empty
   reasoning blocks carry it as their last delta. It is PROTOCOL — the summary
   says it elided the rest — not text the model wrote, and on a two-word summary
   (`I need…`) it reads as if Vis truncated the thought.

   Only a TRAILING `…` matches, so an ellipsis inside a sentence survives, and
   `...` is never touched: the marker is always the one code point."
  #"\s*…\s*$")

(defn strip-elision-marker
  "Reasoning `text` without its trailing provider elision marker.

   Suffix-only, therefore MONOTONE: a live stream may strip on every tick and
   the cumulative-minus-emitted-length delta math still never loses a
   character."
  [text]
  (some-> text
          str
          (str/replace elision-marker-pattern "")))

(defn normalize-thinking-text
  "Canonical thinking text for every surface — gateway SSE, poll/replay, session
   transcript and the TUI timeline all normalize HERE so no consumer is the
   first place a difference appears.

   Reasoning streams arrive with paragraph-style blank-line runs and
   whitespace-padded blank rows; collapse those, then drop the provider's
   elision marker. nil when nothing is left, so a blank tick falls back to the
   text already on screen instead of wiping it."
  [text]
  (when-let [s (some-> text
                       str)]
    (not-empty (-> s
                   (str/replace #"[ \t\r\f\v]+\r?\n" "\n")
                   (str/replace #"(?:\r?\n){2,}" "\n")
                   str/trim
                   strip-elision-marker
                   str/trim))))

(def sentence-boundary-pattern
  "One CLOSED sentence or clause end in model text — `.`, `!`, `?` or `…` with
   any trailing quotes/brackets, at whitespace or end of string, or a newline.

   Owned here because the gateway uses it to flush the live stream one sentence
   at a time (`gateway.state/sentence-closed-in-suffix?`). Settled reasoning also
   treats a syntactically closed Markdown heading as a complete thought."
  #"[.!?…][\"')\]]*(?:\s|$)|\n")

(def ^:private markdown-heading-pattern
  "A whole ATX or strong-emphasis line: provider summaries use both as headings."
  #"(?m)^(?:#{1,6}[ \t]+\S[^\n]*|\*\*\S(?:[^\n]*\S)?\*\*|__\S(?:[^\n]*\S)?__)$")

(defn- last-match-end
  "Index just past the last match of `pattern` in `s`, or nil."
  ^Long [pattern ^String s]
  (let [m (re-matcher pattern s)]
    (loop [end nil]
      (if (.find m) (recur (.end m)) end))))

(defn- last-closed-thought-end
  "Index after the last closed sentence, line, or Markdown heading in `s`."
  ^Long [^String s]
  (let [sentence-end
        (last-match-end sentence-boundary-pattern s)

        heading-end
        (last-match-end markdown-heading-pattern s)]

    (cond (and sentence-end heading-end) (max (long sentence-end) (long heading-end))
          sentence-end sentence-end
          :else heading-end)))

(defn settled-thinking-text
  "Canonical thinking text for a SETTLED iteration — what a transcript, a
   timeline entry or a replayed row keeps — or nil when the provider showed
   nothing usable.

   `normalize-thinking-text`, CLIPPED to the last complete thought: a closed
   sentence/line or a syntactically closed Markdown heading; nil when it closed
   none. Anthropic writes the thinking summary with a SECOND model that streams
   alongside the thinking block; when the block closes first the summary stops
   wherever it stood — mid-word — and the wire terminates it with the `…` marker.
   So prose AFTER the last complete boundary is exactly what the summarizer was
   writing when it was cut. A closed heading, however, is a complete structural
   unit and remains useful without terminal punctuation.

   LIVE ticks keep `normalize-thinking-text`: mid-stream every summary is still
   a fragment, and the stream must paint as it arrives. This decision belongs at
   the shared progress boundary; presentation clients render its settled value
   exactly rather than maintaining their own filtering vocabulary."
  [text]
  (when-let [s (normalize-thinking-text text)]
    (when-let [end (last-closed-thought-end s)]
      (not-empty (str/trimr (subs s 0 end))))))

(defn glob-pattern
  "The regex of the name pattern `s`, in which `*` matches any characters. Tool
   lists and op hooks write their names in this one grammar."
  [s]
  (re-pattern (str/join ".*"
                        (map #(java.util.regex.Pattern/quote %) (str/split (str s) #"\*" -1)))))

(defn glob-under?
  "True when `text`, a name or a [[glob-pattern]], can name something under
   `root`, a name that ends in `.`: `linear.get_issue` and `lin*` under `linear.`."
  [root text]
  (let [stem (first (str/split (str text) #"\*" 2))]
    (or (str/starts-with? stem root) (and (not= stem (str text)) (str/starts-with? root stem)))))

(defn normalize-argument-key
  "Normalize model argument keys. A key spelled
   `\":target\"` is still a STRING (the model drifting into colon
   spelling while reading keyword-heavy source), so strip the single leading
   colon when an identifier char follows and the call just works — no
   lecture, no failure. Data keys are untouched: line numbers start with a
   digit, paths with a letter or `/`, neither with `:`. Produces
   strings, never keywords."
  ^String [^String s]
  (if (and (> (count s) 1)
           (= \: (.charAt s 0))
           (let [c (.charAt s 1)]
             (or (Character/isLetter c) (= \_ c))))
    (subs s 1)
    s))
