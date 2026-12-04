(ns com.blockether.vis.namespace-layering-test
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [lazytest.core :refer [defdescribe expect it]])
  (:import [java.io File PushbackReader]))

(def ^:private facade 'com.blockether.vis.core)

(def ^:private runtime-facade-lookup
  "A quoted facade reference handed to a runtime loader, e.g.
   `(requiring-resolve 'com.blockether.vis.core/-main)`."
  #"\((?:requiring-resolve|resolve|ns-resolve|find-ns|the-ns|require)\s+'\[?com\.blockether\.vis\.core[\s/\]\)]")

(defn- internal-sources
  []
  (->> (file-seq (io/file "src/com/blockether/vis/internal"))
       (filter #(and (.isFile ^File %) (str/ends-with? (.getName ^File %) ".clj")))
       sort))

(defn- ns-form
  [^File file]
  (with-open [reader (PushbackReader. (io/reader file))]
    (binding [*read-eval* false]
      (read {:read-cond :allow} reader))))

(defn- libspec-names
  "The namespaces one `:require` argument names, prefix lists expanded."
  [spec]
  (cond (symbol? spec) [spec]
        (and (sequential? spec) (symbol? (first spec)))
        (let [[head & more] spec]
          (if (or (empty? more) (keyword? (first more)))
            [head]
            (for [child more
                  :let [child-name (if (sequential? child) (first child) child)]]

              (symbol (str head "." child-name)))))
        :else []))

(defn- required-namespaces
  [form]
  (for [clause
        (rest form)

        :when (and (seq? clause) (= :require (first clause)))
        spec
        (rest clause)

        ns-sym
        (libspec-names spec)]

    ns-sym))

(defdescribe
  internal-namespaces-never-load-the-facade-test
  (it "engine namespaces call owners, never the public facade"
      (let [offenders (->> (internal-sources)
                           (keep (fn [^File file]
                                   (when (or (some #{facade} (required-namespaces (ns-form file)))
                                             (re-find runtime-facade-lookup (slurp file)))
                                     (.getPath file))))
                           vec)]
        (expect (= [] offenders)
                (str "Internal namespaces loading " facade ": " (str/join ", " offenders))))))

(def ^:private internal-prefix "com.blockether.vis.internal.")

(defn- engine-namespace? [target]
  (or (= facade target)
      (= "com.blockether.vis.internal" (str target))
      (str/starts-with? (str target) internal-prefix)))

(defn- tui-engine-references [form]
  (into []
        (filter engine-namespace?)
        (mapcat (fn [[kind & specs]]
                  (case kind
                    (:require :use) (mapcat libspec-names specs)
                    :import (map #(if (sequential? %) (first %) %) specs)
                    nil))
                (filter seq? (rest form)))))

(defn- tui-engine-deps [tui-dir deps]
  (let [engine-root (.getCanonicalFile (io/file tui-dir "../.."))]
    (into #{}
          (comp (mapcat #(select-keys % [:deps :extra-deps :override-deps :replace-deps :default-deps]))
                (mapcat val)
                (keep (fn [[lib coord]]
                        (when (or (= 'com.blockether/vis lib)
                                  (when-let [root (:local/root coord)]
                                    (let [file (io/file root)]
                                      (= engine-root (.getCanonicalFile
                                                       (if (.isAbsolute file) file (io/file tui-dir root)))))))
                          lib))))
          (cons deps (vals (:aliases deps))))))

(defdescribe tui-never-loads-the-engine-test
  (it "production TUI namespaces do not load the engine"
      (let [sources (filter #(and (.isFile ^File %) (re-find #"\.cljc?$" (.getName ^File %)))
                            (file-seq (io/file "apps/vis-tui/src")))
            offenders (for [^File file (sort sources)
                            target (tui-engine-references (ns-form file))]
                        (str (.getPath file) " -> " target))]
        (expect (seq sources))
        (expect (empty? offenders) (str "TUI engine references:\n" (str/join "\n" offenders)))))
  (it "the TUI project and its aliases do not depend on the engine"
      (let [dir (io/file "apps/vis-tui")
            offenders (tui-engine-deps dir (edn/read-string (slurp (io/file dir "deps.edn"))))]
        (expect (empty? offenders) (str "TUI engine dependencies: " (str/join ", " offenders)))))
  (it "finds direct and grouped engine references but permits shared code"
      (expect (= '[com.blockether.vis.core com.blockether.vis.internal.gateway.client
                   com.blockether.vis.internal.foo.Bar com.blockether.vis.internal.foo]
                 (tui-engine-references
                   '(ns example
                      (:require [com.blockether.vis.core :as engine]
                                (com.blockether.vis.internal [gateway.client :as client])
                                [com.blockether.vis.contract.wire :as wire])
                      (:import com.blockether.vis.internal.foo.Bar
                               (com.blockether.vis.internal.foo Baz)
                               java.net.URI)))))
      (expect (empty? (tui-engine-references '(ns example (:require [babashka.http-client :as http]))))))
  (it "finds both the published engine and a local engine under another name"
      (expect (= '#{com.blockether/vis local/engine}
                 (tui-engine-deps "apps/vis-tui"
                                  '{:deps {com.blockether/vis {:mvn/version "1.0"}
                                           com.blockether/vis-contract {:local/root "../../packages/vis-contract"}}
                                    :aliases {:native {:extra-deps {local/engine {:local/root "../.."}}}}})))))

(def ^:private layers
  "Engine layers, lowest first. A namespace belongs to the layer of its longest
   matching prefix under `com.blockether.vis.internal`; `*.cli` namespaces are
   command-line entrypoints. A namespace requires its own layer or lower ones only:
   a lower layer that must call a higher one exposes a slot the wiring fills."
  '[;; Leaf primitives any layer may use.
    [base
     [util error import paths content format system-trust jfr activity config.sources config.toggles perf
      native-libs sounds janitor bus state-file zstd runtime.artifact runtime.guest-descriptor
      runtime.guest-render runtime.maintenance speech.transcode]]
    ;; The session store, the attachment blobs it persists and the store of shell run logs.
    [persistance
     [persistance storage-codec attachment.core attachment.storage attachment.image-convert attachment.compactor
      attachment.audio-compact attachment.codec foundation.shell-log]]
    ;; Merged configuration and the catalogs it reads.
    [config
     [config extension.registry extension.manifest provider.catalog provider.credential-command
      provider.error session.cancellation task workspace.core]]
    ;; Domain services.
    [services
     [extension provider workspace session channel sandbox attachment external-opener context python
      inference speech decisions docs council automation view gateway.client gateway.resources
      gateway.runtime gateway.discovery gateway.diagnostics foundation.harness.discovery
      foundation.housekeeping foundation.mpl-capture runtime.python-surface runtime.guest-docs
      runtime.guest-access runtime.guest-file runtime.guest-discovery runtime.guest-display
      runtime.guest-ui runtime.checkpoint-bundle runtime.state-transfer runtime.worker-lifecycle
      runtime.guest-pages runtime.guest-wait runtime.execution runtime.block-execution runtime.eval-park
      runtime.packages runtime.process runtime.session-tasks]]
    ;; Built-in extensions and the dispatcher that exposes their handlers.
    [extensions
     [foundation python.extensions python.test-runner extension.worker extension.worker-transport
      extension.package-catalog extension.install extension.services
      runtime.babashka runtime.guest runtime.activation runtime.session-shell
      runtime.session-services runtime.session-live]]
    ;; The agent loop.
    [loop [loop runtime.python]]
    ;; The gateway daemon, including the wiring that fills upward slots.
    [gateway [gateway]]
    ;; Process entrypoints.
    [entrypoints [main doctor commandline]]])

(def ^:private prefix-layers
  (sort-by (comp - count first)
           (for [[layer [_ prefixes]]
                 (map-indexed vector layers)

                 prefix
                 prefixes]

             [(str prefix) layer])))

(defn- layer-of
  [ns-sym]
  (let [relative (subs (str ns-sym) (count internal-prefix))]
    (if (= "cli" (peek (str/split relative #"\.")))
      (dec (count layers))
      (some (fn [[prefix layer]]
              (when (or (= relative prefix) (str/starts-with? relative (str prefix "."))) layer))
            prefix-layers))))

(defn- layer-name [layer] (first (nth layers layer)))

(defdescribe every-engine-namespace-has-a-layer-test
             (it "every engine namespace has a layer"
                 (let [unplaced (->> (internal-sources)
                                     (map (comp second ns-form))
                                     (remove layer-of)
                                     vec)]
                   (expect (= [] unplaced)
                           (str "Place these namespaces in `layers`: " (str/join ", " unplaced))))))

(defdescribe
  engine-namespaces-never-require-a-higher-layer-test
  (it "a static require points to the requiring namespace's layer or a lower one"
      (let [upward
            (vec
              (for [file (internal-sources)
                    :let [form (ns-form file)
                          own (second form)
                          own-layer (layer-of own)]
                    dep (required-namespaces form)
                    :let [dep-layer (when (str/starts-with? (str dep) internal-prefix)
                                      (layer-of dep))]
                    :when (and own-layer dep-layer (> dep-layer own-layer))]

                (str own " (" (layer-name own-layer) ") -> " dep " (" (layer-name dep-layer) ")")))]
        (expect (= [] upward) (str "Upward requires:\n" (str/join "\n" upward))))))

(def ^:private runtime-lookup
  "A quoted engine namespace handed to a runtime loader."
  #"\((?:requiring-resolve|resolve|ns-resolve|find-ns|the-ns|require)\s+'\[?(com\.blockether\.vis\.internal\.[\w.\-]+?)[\s/\]\)]")

(def ^:private lazily-loaded
  "Engine namespaces loaded on first use: optional JFR and speech machinery."
  '#{com.blockether.vis.internal.jfr com.blockether.vis.internal.speech.engine
     com.blockether.vis.internal.speech.synthesis com.blockether.vis.internal.speech.tts
     com.blockether.vis.internal.speech.vibevoice})

(defdescribe
  engine-namespaces-require-instead-of-resolving-at-runtime-test
  (it "a runtime lookup hides a dependency from the require graph, so only lazy loads use one"
      (let [lookups (vec (for [^File file (internal-sources)
                               [_ target] (re-seq runtime-lookup (slurp file))
                               :when (not (contains? lazily-loaded (symbol target)))]

                           (str (.getPath file) " -> " target)))]
        (expect (= [] lookups) (str "Runtime lookups:\n" (str/join "\n" lookups))))))

(def ^:private wiring 'com.blockether.vis.internal.gateway.wiring)

(def ^:private slots
  "Lower-layer slots that hold a higher layer's function."
  '#{com.blockether.vis.internal.council.core/install-runtime!
     com.blockether.vis.internal.council.core/install-waker!
     com.blockether.vis.internal.foundation.housekeeping/set-live-turn-id-fn!
     com.blockether.vis.internal.foundation.mcp.sampling/install-model!
     com.blockether.vis.internal.gateway.journal/set-deliver-fn!
     com.blockether.vis.internal.gateway.journal/set-relevant-sid-fn!
     com.blockether.vis.internal.gateway.journal/set-relevant-sids-fn!
     com.blockether.vis.internal.runtime.block-execution/set-history-owner-fn!
     com.blockether.vis.internal.provider.service/set-router-rebuild-hook!
     com.blockether.vis.internal.python.env/install-extension-hooks!
     com.blockether.vis.internal.python.extensions/install-test-slash!
     com.blockether.vis.internal.session.agents/install-runtime!
     com.blockether.vis.internal.view.core/set-late-artifact-filer!})

(defn- aliases
  [form]
  (into {}
        (for [clause
              (rest form)

              :when (and (seq? clause) (= :require (first clause)))
              spec
              (rest clause)

              :when (and (vector? spec) (symbol? (first spec)) (keyword? (second spec)))
              :let [{:keys [as as-alias]}
                    (apply hash-map (rest spec))]
              :when (or as as-alias)]

          [(or as as-alias) (first spec)])))

(defdescribe
  only-the-wiring-fills-slots-test
  (it "slots are filled once at startup by the wiring, never at namespace load"
      (let [fills (vec (for [^File file (internal-sources)
                             :let [form (ns-form file)
                                   own (second form)
                                   alias->ns (aliases form)]
                             :when (not= wiring own)
                             [_ qualifier fn-name] (re-seq #"\(([A-Za-z][\w.\-]*)/([^\s()\[\]{}]+)"
                                                           (slurp file))
                             :let [target (symbol (str (get alias->ns (symbol qualifier) qualifier))
                                                  fn-name)]
                             :when (contains? slots target)]

                         (str own " -> " target)))]
        (expect (= [] fills) (str "Slot fills outside " wiring ":\n" (str/join "\n" fills))))))
