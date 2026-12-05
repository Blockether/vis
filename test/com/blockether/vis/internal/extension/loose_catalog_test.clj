(ns com.blockether.vis.internal.extension.loose-catalog-test
  (:require [babashka.fs :as fs]
            [clojure.java.io :as io]
            [com.blockether.vis.contract.wire :as wire]
            [com.blockether.vis.internal.config.core :as config]
            [com.blockether.vis.internal.extension.core :as extension]
            [com.blockether.vis.internal.extension.install :as install]
            [com.blockether.vis.internal.extension.loose-catalog :as loose]
            [com.blockether.vis.internal.extension.loose-source :as source]
            [com.blockether.vis.internal.extension.package-catalog :as catalog]
            [com.blockether.vis.internal.extension.worker :as worker]
            [com.blockether.vis.internal.runtime.packages :as packages]
            [com.blockether.vis.internal.runtime.toy-fixture :as toy]
            [com.blockether.vis.internal.workspace.core :as workspace]
            [lazytest.core :refer [around defdescribe expect it set-ns-context!]]))

(def ^:dynamic ^:private *root* nil)

(set-ns-context! [(around [run]
                          (if (fs/windows?)
                            (run)
                            (let [root (.getCanonicalFile (fs/file (fs/create-temp-dir
                                                                     {:prefix "vis-loose-test-"})))]
                              (try (let [runtime (io/file root "runtime")]
                                     (toy/install-extension! runtime)
                                     (binding [*root* root
                                               packages/*registry* (atom {})
                                               loose/*enabled* true
                                               workspace/*workspace-root* (str root)]

                                       (packages/register! runtime)
                                       (run)))
                                   (finally (catalog/close!) (fs/delete-tree root))))))])

(defn- write!
  [path data]
  (let [file (io/file *root* path)]
    (io/make-parents file)
    (spit file data)
    file))

(defn- result
  [spec environment]
  (let [symbol (first (get-in spec [:ext/engine :ext.engine/symbols]))]
    (:result ((:ext.symbol/fn symbol) environment))))

(defdescribe
  loose-discovery
  (it "does not let the declaration select a different runtime"
      (let [contract {"contract_version" 2 "runtime" "other" "name" "greeting"
                      "description" "A loose greeting." "tools" []
                      "implementations" {"toy" "greet.toy"}}]
        (expect (= "A discovered declaration must select its own source file."
                   (try (source/validate! "toy" "greet.toy" contract)
                        (catch clojure.lang.ExceptionInfo t (ex-message t)))))))
  (it "uses descriptor patterns and scope order, and reports a bad file without hiding the others"
      (when *root*
        (write! "global/first.toy" "greeting:global")
        (write! "project/second.toy" "greeting:project")
        (write! "project/note.txt" "ignored-text:bad")
        (write! "project/test_sample.toy" "ignored-test:bad")
        (write! "project/.hidden.toy" "ignored-hidden:bad")
        (write! "glob/pack/extension.toy" "greeting:explicit")
        (let [bad
              (write! "project/bad.toy" "broken")

              explicit
              (io/file *root* "glob" "*")

              scopes
              [{:scope "global" :directory (io/file *root* "global")}
               {:scope "project"
                :directory (io/file *root* "project")
                :entries [{:source (str explicit)}]}]

              env
              {:runtime-id "toy" :extension/package-scope :scopes :workspace/root (str *root*)}]

          (with-redefs [config/extension-package-scopes (constantly scopes)]
            (let [[spec :as specs] (catalog/session-extensions env)]
              (expect (= 1 (count specs)))
              (expect (= :discovered (:ext/origin spec)))
              (expect (= "greeting" (:ext/name spec)))
              (expect (= "tools" (:ext/kind spec)))
              (expect (= 'greet (extension/sandbox-binding spec 'greet)))
              (expect (= "explicit" (result spec env))))
            (catalog/sync-host-catalog! (str *root*))
            (expect (= [{:file (str bad) :project-root (str *root*) :error "Broken loose file."}]
                       (:failures (catalog/loose-status (str *root*)))))))))
  (it
    "caches discovery, binds checked bytes, and rediscovers on source change and reload"
    (when *root*
      (let [source
            (write! "cache/greet.toy" "greeting:old")

            scopes
            [{:scope "project" :directory (.getParentFile ^java.io.File source)}]

            discover!
            worker/discover!

            n
            (atom 0)

            env
            {:runtime-id "toy" :extension/package-scope :cache :workspace/root (str *root*)}]

        (with-redefs [config/extension-package-scopes
                      (constantly scopes)

                      worker/discover!
                      (fn [descriptor input]
                        (swap! n inc)
                        (discover! descriptor input))]

          (let [inputs (catalog/loose-inputs "toy")]
            (spit source "greeting:new")
            (let [[spec] (catalog/session-extensions env inputs)]
              (expect (= "old" (result spec env))))
            (catalog/session-extensions env inputs)
            (expect (= 1 @n)))
          (let [[spec] (catalog/session-extensions env)]
            (expect (= "new" (result spec env)))
            (expect (= 2 @n)))
          (catalog/complete-reload!)
          (catalog/session-extensions env)
          (expect (= 3 @n))))))
  (it "reads a sibling in both workers without grants to alter it or read outside"
      (when *root*
        (write! "sources/greet.toy" "greeting:from-resource")
        (write! "sources/resource.txt" "resource")
        (write! "outside.txt" "not for the worker")
        (let [scopes [{:scope "project" :directory (io/file *root* "sources")}]
              env {:runtime-id "toy" :extension/package-scope :resources :workspace/root (str *root*)}]
          (with-redefs [config/extension-package-scopes (constantly scopes)]
            (let [[spec] (catalog/session-extensions env)]
              (expect (= "resource" (result spec env)))
              (expect (not (.exists (io/file *root* "sources/unexpected")))))))))
  (it
    "uses the approved manifest when a loose file has the same name"
    (when *root*
      (write! "loose/greet.toy" "greeting:loose")
      (write! "manifest/greet.txt" "manifest")
      (write! "manifest/vis-extension.json"
              (wire/json-str {"contract_version" 2
                              "name" "greeting"
                              "version" "1.0.0"
                              "description" "A packaged greeting."
                              "category" "tools"
                              "implementations" {"toy" "greet.txt"}
                              "tools" [{"id" "greet"
                                        "doc" "Return a greeting."
                                        "parameters" []
                                        "result" {"type" "string"}}]}))
      (let [env
            {:runtime-id "toy" :extension/package-scope :manifest :workspace/root (str *root*)}

            scopes
            [{:scope "project" :directory (io/file *root* "loose")}]]

        (with-redefs [config/extension-package-scopes
                      (constantly scopes)

                      install/installed
                      (fn [_ _]
                        [{"name" "greeting" "path" (str (io/file *root* "manifest"))}])

                      install/approved-install
                      (constantly {})]

          (let [[spec :as specs] (catalog/session-extensions env)]
            (expect (= 1 (count specs)))
            (expect (nil? (:ext/origin spec)))
            (expect (= "manifest" (result spec env)))))))))
