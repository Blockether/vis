(ns com.blockether.vis.internal.bundled-json-test
  (:require [charred.api :as json]
            [clojure.java.io :as io]
            [com.blockether.vis.contract.document :as document]
            [com.blockether.vis.internal.extension.manifest :as manifest]
            [lazytest.core :refer [defdescribe expect it]]))

(defdescribe bundled-json-contracts
             (it "reads each shipped catalog as JSON and validates its round trip"
                 (doseq [[schema path] (concat [["docs-site" "vis-docs/site.json"]
                                                ["speech-assets" "vis-models/manifest.json"]
                                                ["jail-release" "vis-jail/release.json"]
                                                ["built-in-manifest" manifest/manifest-resource]]
                                               (map #(vector "apropos-resource" %)
                                                    (manifest/apropos-resource-paths)))]
                   (let [value (json/read-json (slurp (io/resource path) :encoding "UTF-8"))
                         round-trip (json/read-json (json/write-json-str value))
                         errors (document/explain schema round-trip)]

                     (expect (= value round-trip) path)
                     (expect (nil? errors) (str path ": " (pr-str errors)))))))
