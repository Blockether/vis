(ns com.blockether.vis.internal.extension.manifest-test
  "The distribution has one closed manifest and no ambient discovery format."
  (:require [charred.api :as json]
            [clojure.java.io :as io]
            [com.blockether.vis.internal.extension.manifest :as manifest]
            [lazytest.core :refer [defdescribe expect it throws?]]))

(defn- parsed
  "Write and parse a test manifest through the distribution parser."
  [value]
  (manifest/parse "test-manifest.json" (json/write-json-str value)))

(defn- refused? [text] (throws? clojure.lang.ExceptionInfo #(parsed text)))

(defdescribe manifest-shape-test
             (it "reads one initialization vector and nothing else"
                 (let [m (manifest/read-manifest)]
                   (expect (manifest/manifest? m) (pr-str m))
                   (expect (= #{:initialization} (set (keys m))))
                   (expect (seq (:initialization m)))))
             (it "answers exactly one manifest on the classpath"
                 ;; The whole point of naming resources explicitly: two manifests would
                 ;; mean one silently shadows the other, which is what ambient discovery did.
                 (expect (= 1
                            (count (enumeration-seq (.getResources (clojure.lang.RT/baseLoader)
                                                                   manifest/manifest-resource))))))
             (it "names an initializer that really resolves to something callable"
                 ;; Not `qualified-symbol?` - the spec already guarantees that shape. This
                 ;; asks reality: a renamed or deleted Var makes the distribution incomplete.
                 (doseq [initializer (manifest/initializers)]
                   (expect (ifn? (requiring-resolve initializer)) initializer)))
             (it "declares one existing static resource per pack that owns documents"
                 (let [paths (manifest/apropos-resource-paths)]
                   (expect (seq paths))
                   (expect (= (count paths) (count (set paths))))
                   (doseq [path paths]
                     (expect (some? (io/resource path)) path)))))

(defdescribe
  entry-shape-test
  (it "accepts a name and a declared entry, and normalizes both to maps"
      (expect (= [{:register 'example.alpha/register!}
                  {:register 'example.beta/register! :apropos "META-INF/vis/apropos/docs.json"}]
                 (parsed {:initialization ["example.alpha/register!"
                                           {:register "example.beta/register!"
                                            :apropos "META-INF/vis/apropos/docs.json"}]}))))
  (it "refuses a manifest that carries anything but the initialization array"
      (expect (refused? {:initialization ["a.b/c!"] :apropos ["x.json"]}))
      (expect (refused? {}))
      (expect (refused? {:version 1 :initialization ["a.b/c!"]})))
  (it "refuses an empty, duplicated, unqualified, or non-array initialization"
      (expect (refused? {:initialization []}))
      (expect (refused? {:initialization ["a.b/c!" "a.b/c!"]}))
      (expect (refused? {:initialization ["register!"]}))
      (expect (refused? {:initialization "a.b/c!"})))
  (it "refuses an entry with an unknown key or a resource that is not a path"
      (expect (refused? {:initialization [{:register "a.b/c!" :extra 1}]}))
      (expect (refused? {:initialization [{:apropos "x.json"}]}))
      (expect (refused? {:initialization [{:register "a.b/c!" :apropos "/x.json"}]}))
      (expect (refused? {:initialization [{:register "a.b/c!" :apropos ""}]})))
  (it "refuses optional built-ins: the distribution always ships the whole engine"
      (expect (refused? {:initialization [{:register "a.b/c!" :is-optional true}]}))
      (expect (refused? {:initialization [{:register "a.b/c!" :because "why"}]}))
      (expect (refused? {:initialization
                         [{:register "a.b/c!" :is-optional true :because "absent"}]})))
  (it "refuses non-JSON input"
      (expect (throws? clojure.lang.ExceptionInfo
                       #(manifest/parse "test-manifest.json" "{:initialization [a.b/c!]}")))))

(defdescribe
  initialization-test
  (it "invokes each initializer once, in manifest order"
      (let [calls
            (atom [])

            fns
            {'example.alpha/start! #(swap! calls conj :alpha)
             'example.beta/start! #(swap! calls conj :beta)}

            state
            (atom #{})]

        (with-redefs [clojure.core/requiring-resolve #(get fns %)]
          (let [result (manifest/initialize-entries! state
                                                     [{:register 'example.alpha/start!}
                                                      {:register 'example.beta/start!}])]
            (expect (= [:alpha :beta] @calls))
            (expect (= 2 (:initialized result)))
            ;; Idempotent: what stands never stands twice.
            (manifest/initialize-entries! state
                                          [{:register 'example.alpha/start!}
                                           {:register 'example.beta/start!}])
            (expect (= [:alpha :beta] @calls))))))
  (it "reports load, resolve and invoke failures without recording success"
      (doseq [[resolver phase] [[(fn [_]
                                   (throw (ex-info "missing namespace" {}))) :load]
                                [(constantly nil) :resolve] [(constantly 42) :resolve]
                                [(constantly #(throw (ex-info "broken registration" {}))) :invoke]]]
        (let [state (atom #{})
              failure (with-redefs [clojure.core/requiring-resolve resolver]
                        (try (manifest/initialize-entries! state
                                                           [{:register 'example.broken/start!}])
                             (catch clojure.lang.ExceptionInfo e (ex-data e))))]

          (expect (= :manifest/initializer-failed (:type failure)))
          (expect (= phase (:phase failure)))
          (expect (empty? @state)))))
  (it "THROWS when a required initializer fails, and stops right there"
      ;; A distribution that cannot build itself is a build defect, not a fact
      ;; about this machine - and a half-registered engine that looks alive is
      ;; worse than a loud death.
      (let [calls
            (atom [])

            fns
            {'example.alpha/start! #(swap! calls conj :alpha)
             'example.broken/start! #(throw (ex-info "boom" {}))
             'example.beta/start! #(swap! calls conj :beta)}

            state
            (atom #{})

            entries
            [{:register 'example.alpha/start!} {:register 'example.broken/start!}
             {:register 'example.beta/start!}]

            thrown
            (with-redefs [clojure.core/requiring-resolve #(get fns %)]
              (try (manifest/initialize-entries! state entries)
                   nil
                   (catch clojure.lang.ExceptionInfo e (ex-data e))))]

        (expect (= :manifest/initializer-failed (:type thrown)))
        (expect (= 'example.broken/start! (:initializer thrown)))
        (expect (= :invoke (:phase thrown)))
        (expect (= [:alpha] @calls))
        (expect (= #{'example.alpha/start!} @state))
        (with-redefs [clojure.core/requiring-resolve #(get (assoc fns
                                                             'example.broken/start!
                                                             (fn []
                                                               (swap! calls conj :recovered)))
                                                           %)]
          (expect (= {:initialized 3} (manifest/initialize-entries! state entries))))
        (expect (= [:alpha :recovered :beta] @calls)))))

(defdescribe
  concurrent-initialization-test
  (it "registers each built-in once across concurrent first callers"
      (let [state
            (atom #{})

            calls
            (atom 0)

            entered
            (promise)

            release
            (promise)

            entries
            [{:register 'example.alpha/start!}]]

        (with-redefs [clojure.core/requiring-resolve (fn [_]
                                                       (fn []
                                                         (swap! calls inc)
                                                         (deliver entered true)
                                                         (deref release 5000 nil)))]
          (let [first-call (future (manifest/initialize-entries! state entries))]
            (try (expect (true? (deref entered 5000 false)))
                 (let [other-calls (mapv (fn [_]
                                           (future (manifest/initialize-entries! state entries)))
                                         (range 8))]
                   (deliver release true)
                   (doseq [call (cons first-call other-calls)]
                     (expect (= {:initialized 1} (deref call 5000 ::timeout))))
                   (expect (= 1 @calls)))
                 (finally (deliver release true) (deref first-call 5000 nil))))))))
