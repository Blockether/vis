(ns com.blockether.vis.internal.python.extensions-invariant-test
  (:require [babashka.fs :as fs]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [com.blockether.vis.contract.document :as document]
            [com.blockether.vis.internal.extension.core :as extension]
            [com.blockether.vis.internal.python.extensions :as pyx]
            [com.blockether.vis.internal.python.runtime :as runtime]
            [lazytest.core :refer [defdescribe expect it]]))

(def ^:private source
  (str "from blockether import vis\n"
       "from blockether.vis import Attachment, Extension\n"
       "assert Attachment is vis.Attachment and Extension is vis.Extension\n"
       "ext = Extension('sdk-invariant', description='Read the SDK schema.')\n"
       "@ext.tool()\n"
       "def diff_previews():\n"
       "    \"\"\"Read the diff preview bound.\"\"\"\n"
       "    return vis.ui.limit.bound('diff', 'previews')\n"))

(defdescribe extension-sdk-test
  (it "loads shipped declarations, reads the packaged schema, and keeps the last valid callback"
      (let [root (io/file "target")
            _ (.mkdirs root)
            tmp (fs/create-temp-dir {:dir root :prefix "sdk-invariant-"})
            dir (io/file (str tmp) "extensions")
            entry (io/file dir "sdk.py")
            load! #(pyx/reload-python-extensions! {:dirs [(str dir)] :global-only? true})
            failure #(first (pyx/load-failures nil))
            bound (some (fn [shape]
                          (when (= "diff" (get-in shape ["properties" "type" "const"]))
                            (get-in shape ["properties" "previews" "maxItems"])))
                        (get-in (document/schema-document "view") ["$defs" "component" "oneOf"]))
            invoke #(let [ext (some (fn [ext] (when (= "sdk-invariant" (:ext/name ext)) ext))
                                    (extension/registered-extensions))
                          f (some (fn [spec]
                                    (when (= 'diff_previews (:ext.symbol/symbol spec))
                                      (:ext.symbol/fn spec)))
                                  (get-in ext [:ext/engine :ext.engine/symbols]))]
                      (when f (:result (f))))]
        (try (io/make-parents entry)
             (doseq [name ["gh.py" "uplink.py"]]
               (spit (io/file dir name) (slurp (io/file ".vis/extensions" name))))
             (spit entry source)
             (with-redefs [runtime/interpreter-store (constantly (io/file (str tmp) "interpreters"))
                           runtime/base-pythons (atom {})]
               (try (let [result (load!)]
                      (expect (= {:loaded 3 :failed 0} (select-keys result [:loaded :failed]))
                              (pr-str (pyx/load-failures nil))))
                    (expect (and (pos-int? bound) (= bound (invoke))))
                    ;; The removed module name is split so that `bin/check-sdk` rule 10 keeps
                    ;; flagging real embedded imports; these lines must fail to load.
                    (doseq [:let [removed (str "blockether.vis." "extension")]
                            [invalid message]
                            [["other = Extension('other', description='Extra declaration.')" "one extension"]
                             [(str "from " removed " import attachments") removed]
                             [(str "from " removed " import extension") removed]]]
                      (spit entry (str source invalid "\n"))
                      (expect (= 1 (:failed (load!))))
                      (expect (:stale? (failure)))
                      (expect (str/includes? (str/lower-case (str (:error (failure)))) message))
                      (expect (= bound (invoke))))
                    (finally (pyx/reload-python-extensions! {:dirs [] :global-only? true}))))
             (finally (fs/delete-tree tmp))))))
