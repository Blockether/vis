(ns acme.codec.wire
  "Canonical value and JSON codecs shared by the server and every client.

   This namespace is a pure deterministic boundary: it performs no transport,
   filesystem, process or lifecycle work. Native EDN becomes total JSON data;
   in-process readers receive exactly the shape a remote JSON reader receives."
  (:require [charred.api :as json]
            [clojure.string :as str])
  (:import (charred JSONWriter)
           (acme.io StringWriter)
           (acme.util.function BiConsumer)))

(defn wire-key
  "Keyword/symbol map key -> snake_case string. A boolean-style `foo?` key
   becomes `is_foo` (already-`is-` prefixed keys just drop the `?`). String
   keys (fact keys, scope strings, file paths) pass VERBATIM - rewriting
   them could corrupt user data that legitimately contains hyphens. ANY
   other key (the number/boolean/nil keys a decoded JSON or Python value can
   carry into a tool result) is rendered to its JSON key spelling: JSON has
   no non-string keys, and leaving one unrendered makes the whole event
   unencodable - which kills the transport, not just the field."
  [k]
  (cond (or (keyword? k) (symbol? k))
        (let [n
              (name k)

              n
              (if (str/ends-with? n "?")
                (let [base (subs n 0 (dec (count n)))]
                  (if (str/starts-with? base "is-") base (str "is-" base)))
                n)]

          (str/replace n "-" "_"))
        (string? k) k
        (nil? k) "null"
        :else (str k)))

(defn native-key
  "Wire key -> native keyword: THE inverse of [[wire-key]], and the only one.
   `is_foo` -> `:is-foo`, `foo_bar` -> `:foo-bar`.

   It is total only because the codec spells a boolean `:is-foo` and never
   `:foo?`: [[wire-key]] collapses BOTH spellings onto `is_foo`, so while a
   `:foo?` key exists no rule can tell which one a wire key came from. That
   ambiguity is why every inbound seam used to grow its own hand-written list of
   exceptions, and why forgetting one entry was silent. A FOREIGN contract that
   insists on `?` (svar's `:tool-call?`) maps through its own named table at its
   own seam — never by convention here."
  [k]
  (keyword (str/replace (if (keyword? k) (name k) (str k)) "_" "-")))

(defn- throw-key-collision!
