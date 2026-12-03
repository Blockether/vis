(ns com.blockether.vis.internal.extension.native-declarations-test
  (:require [charred.api :as json]
            [clojure.java.io :as io]
            [com.blockether.vis.contract.document :as document]
            [com.blockether.vis.internal.extension.native-declarations :as declarations]
            [com.blockether.vis.test-temp :as temp]
            [lazytest.core :refer [defdescribe expect it throws?]])
  (:import [java.net URL URLClassLoader]))

(defn- declaration-file
  [dir]
  (doto (io/file dir "META-INF" "vis" "native-preload.json") io/make-parents))

(defn- loader
  [dirs]
  (URLClassLoader. (into-array URL (map #(.toURL (.toURI (io/file %))) dirs)) nil))

(defdescribe native-declarations-test
             (it "reads JSON declarations from every jar root, with one entry per name"
                 (let [left
                       (temp/temp-dir "vis-native-declarations-left-")

                       right
                       (temp/temp-dir "vis-native-declarations-right-")]

                   (doseq [[dir names] [[left ["example.zulu" "example.alpha"]]
                                        [right ["example.alpha" "example.other-module"]]]]
                     (let [file (declaration-file dir)]
                       (spit file (json/write-json-str names) :encoding "UTF-8")
                       (let [written (json/read-json (slurp file :encoding "UTF-8"))]
                         (expect (= names written))
                         (expect (nil? (document/explain "native-preload" written))))))
                   (with-open [roots (loader [left right])]
                     (expect (= '[example.alpha example.other-module example.zulu]
                                (declarations/namespaces roots))))))
             (it "refuses malformed declarations instead of omitting required namespaces"
                 (let [dir
                       (temp/temp-dir "vis-invalid-native-declarations-")

                       file
                       (declaration-file dir)]

                   (doseq [text ["[example.alpha]" "{}" "[1]" "[\"example.alpha/start!\"]"]]
                     (spit file text :encoding "UTF-8")
                     (with-open [root (loader [dir])]
                       (expect (throws? clojure.lang.ExceptionInfo
                                        #(declarations/namespaces root))))))))
