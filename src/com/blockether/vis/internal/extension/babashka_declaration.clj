(ns com.blockether.vis.internal.extension.babashka-declaration
  "Read package syntax without loading the script, its imports, or its readers."
  (:require [clojure.java.io :as io]
            [com.blockether.vis.contract.extension-declaration :as declaration]
            [edamame.core :as reader])
  (:import [java.io File InputStream]
           [java.nio ByteBuffer]
           [java.nio.charset StandardCharsets]))

(set! *warn-on-reflection* true)

(def ^:private ^:const max-bytes (* 128 1024))

(defn- invalid!
  [file message {:keys [line column end-line end-column] :as span}]
  (let [line
        (or line 1)

        column
        (or column 1)

        end-line
        (or end-line line)

        end-column
        (or end-column (inc (long column)))]

    (throw (ex-info (str file ":" line ":" column "-" end-line ":" end-column ": " message)
                    (merge span
                           {:file (str file)
                            :line line
                            :column column
                            :end-line end-line
                            :end-column end-column
                            :vis/user-error true})))))

(defn- span [m] {:line (:row m) :column (:col m) :end-line (:end-row m) :end-column (:end-col m)})

(def ^:private var-tag 'vis.internal/static-var)

(defn- discard-tag [_] (throw (ex-info "Tagged reader literals are not allowed." {})))

(defn- postprocess
  "Bound collection size and retained nesting. The input byte bound also applies to discarded forms."
  [{:keys [obj loc]}]
  (if (instance? clojure.lang.IObj obj)
    (let [items
          (cond (map? obj) (mapcat identity obj)
                (coll? obj) obj)

          depth
          (inc (reduce max
                       0
                       (keep #(-> %
                                  meta
                                  ::depth)
                             items)))]

      (when (or (> depth 64) (and (counted? obj) (coll? obj) (> (count obj) 4096)))
        (throw (ex-info "A reader form has too many nested or collection values." {:span loc})))
      (vary-meta obj merge loc {::depth depth}))
    obj))

(defn- parse!
  [file source]
  (let [input
        (reader/reader source)

        eof
        (Object.)

        opts
        (reader/normalize-opts {:all true
                                :eof eof
                                :read-eval false
                                ;; Keep these forms inert, even if they would return literal data when evaluated.
                                :var #(tagged-literal var-tag %)
                                :syntax-quote #(list 'syntax-quote %)
                                :regex #(list 'regex %)
                                :auto-resolve-ns true
                                :read-cond :preserve
                                :readers {'inst discard-tag 'uuid discard-tag}
                                :postprocess postprocess})

        current-span
        (fn []
          {:line (reader/get-line-number input) :column (reader/get-column-number input)})]

    (try (loop [export
                nil

                preceding
                []

                found?
                false]

           (let [form
                 (reader/parse-next input opts)

                 export?
                 (and (map? form) (contains? form :vis/extension))]

             (cond (identical? eof form) [preceding export]
                   found? (invalid! file
                                    "The export must be the last form."
                                    (or (some-> form
                                                meta
                                                span)
                                        (current-span)))
                   export? (recur form preceding true)
                   :else (recur nil (conj preceding form) false))))
         (catch StackOverflowError _
           (invalid! file "A reader form has too many nested values." (current-span)))
         (catch Exception e
           (if (:vis/user-error (ex-data e))
             (throw e)
             (let [info (ex-data e)]
               (invalid! file
                         (ex-message e)
                         (or (some-> (:span info)
                                     span)
                             (when (:row info) (span info))
                             (current-span)))))))))

(defn- direct-form? [names form] (and (seq? form) (contains? names (first form))))

(defn- handler-info
  [docs value tool]
  (let [sym (when (and (tagged-literal? value) (= var-tag (:tag value))) (:form value))]
    (when-not (symbol? sym)
      (throw (ex-info "Declare a handler as :fn #'handler." {:span (meta tool)})))
    (when (namespace sym)
      (throw (ex-info "Use a local unqualified handler Var." {:span (meta tool)})))
    {:name (name sym) :doc (get docs sym)}))

(defn read-source!
  "Return the descriptor of a Babashka entry without executing any of its forms."
  [file ^String source]
  (when (> (alength (.getBytes source StandardCharsets/UTF_8)) (long max-bytes))
    (invalid! file "The Babashka extension source exceeds 128 KiB." nil))
  (let [[preceding export]
        (parse! file source)

        namespaces
        (filter #(direct-form? '#{ns clojure.core/ns} %) preceding)

        ns-name
        (second (first namespaces))

        docs
        (into {}
              (keep (fn [[_ sym doc]]
                      (when (symbol? sym) [sym (when (string? doc) doc)])))
              (filter #(direct-form? '#{defn defn- clojure.core/defn clojure.core/defn-} %)
                      preceding))]

    (when-not export
      (invalid! file
                "Use {:vis/extension {...}} as the last form."
                (some-> preceding
                        peek
                        meta
                        span)))
    (when-not (and (= 1 (count namespaces)) (symbol? ns-name) (not (namespace ns-name)))
      (invalid! file "Declare one local namespace with a top-level ns form." (span (meta export))))
    (try (:contract (declaration/project export (str ns-name) (partial handler-info docs)))
         (catch clojure.lang.ExceptionInfo e
           (invalid! file (ex-message e) (span (or (:span (ex-data e)) (meta export))))))))

(defn- read-utf8!
  [^File file]
  (with-open [^InputStream in (io/input-stream file)]
    (let [bytes (.readNBytes in (inc (long max-bytes)))]
      (when (> (alength bytes) (long max-bytes))
        (invalid! file "The Babashka extension source exceeds 128 KiB." nil))
      (try (str (.decode (.newDecoder StandardCharsets/UTF_8)
                         (ByteBuffer/wrap bytes)))
           (catch java.nio.charset.CharacterCodingException _
             (invalid! file "The Babashka extension source must be UTF-8." nil))))))

(defn read-file!
  "Read a bounded UTF-8 entry file and return its descriptor."
  [^File file]
  (read-source! file (read-utf8! file)))

(defn reject-export!
  "Reject a terminal declaration when the package already declares vis-extension.json."
  [^File file]
  (when-let [export (second (parse! file (read-utf8! file)))]
    (invalid! file
              "Delete the {:vis/extension ...} map or delete vis-extension.json. Use only one declaration."
              (span (meta export)))))
