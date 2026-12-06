(ns com.blockether.vis.native-python-extensions-test
  "Python extension registration during isolated native gateway startup."
  (:require [charred.api :as json]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [com.blockether.vis.native-binary-test :as native]
            [com.blockether.vis.native-speech-startup-test :as startup]
            [lazytest.core :refer [defdescribe expect it]])
  (:import [com.sun.net.httpserver HttpServer]
           [java.io File]
           [java.net ServerSocket]
           [java.util.concurrent TimeUnit]))

(defdescribe
  native-python-reexecution-test
  ;; #199: JVM coverage cannot prove the native worker's executable identity.
  (it "re-executes bundled CPython from the built native CLI"
      (let [home
            (#'native/temp-dir "vis-native-reexecution-")

            binary
            (#'native/require-binary)]

        (try (let [[^Process child log] (#'startup/start-native!
                                         home
                                         binary
                                         "reexecution"
                                         ["python" "--no-env" "--no-network" "-c"
                                          (slurp "test/resources/python_reexecution.py")])]
               (try (expect (.waitFor child 60 TimeUnit/SECONDS) "native re-execution timed out")
                    (let [output (slurp log)]
                      (expect (= 0 (.exitValue child)) output)
                      (expect (str/includes? output "python-reexecution-ok") output))
                    (finally (when (.isAlive child) (#'native/kill-tree! child)))))
             (finally (#'native/delete-tree! home))))))

(defdescribe
  native-runtime-source-selection-test
  ;; #194: the prebuilt worker must not override the host's pinned guest sources.
  ;; `vis-agent python -c` runs a plain `__main__` without Vis globals, so
  ;; native-editable-sdk-startup-test checks the build metadata instead.
  (it
    "loads the package helper from the pinned runtime revision"
    (let [home
          (#'native/temp-dir "vis-native-runtime-source-")

          binary
          (#'native/require-binary)

          expected
          (util/sha256-hex (slurp (io/resource "vis-python/package_paths.py")))]

      (try
        (let
          [[^Process child log]
           (#'startup/start-native!
            home
            binary
            "source"
            ["python" "--no-env" "--no-network" "-c"
             (str
               "import hashlib, package_paths\nfrom pathlib import Path\n"
               "print(hashlib.sha256(Path(package_paths.__file__).read_bytes()).hexdigest())\n")])]
          (try (expect (.waitFor child 60 TimeUnit/SECONDS) "native source probe timed out")
               (let [output (slurp log)]
                 (expect (= 0 (.exitValue child)) output)
                 (expect (str/includes? output expected) output))
               (finally (when (.isAlive child) (#'native/kill-tree! child)))))
        (finally (#'native/delete-tree! home))))))

(defdescribe
  native-record-subscription-test
  ;; #240: exercise generated records across the native extension worker boundary.
  (it
    "supports immutable field-name access on top-level and nested tool results"
    (let [dir
          (#'native/temp-dir "vis-native-record-subscription-")

          original-stream
          @#'native/stream-body

          original-whole
          @#'native/whole-body

          calls
          (atom 0)

          code
          (str "result = await records()\n"
               "assert result['items'] is result.get('items')\n" "item = result['items'][0]\n"
               "assert item['url'] == item.url == 'https://gateway.example.com/240'\n"
               "try:\n    item['missing']\n"
               "except KeyError as exc:\n    assert 'url' in str(exc) and 'missing' in str(exc)\n"
               "else:\n    raise AssertionError('unknown field accepted')\n"
               "try:\n    item[0]\n" "except TypeError:\n    pass\n"
               "else:\n    raise AssertionError('positional field accepted')\n"
               "try:\n    item['url'] = 'changed'\n"
               "except TypeError:\n    pass\n"
               "else:\n    raise AssertionError('mutable subscription')\n"
               "try:\n    item.url = 'changed'\n" "except AttributeError:\n    pass\n"
               "else:\n    raise AssertionError('mutable attribute')\n"
               "print('Native record subscription ' + 'verified')")

          reply
          (fn [stream? text]
            (if (= 1 (swap! calls inc))
              (#'native/python-tool-body code 1 stream?)
              ((if stream? original-stream original-whole) text)))]

      (try
        (let [entry (io/file dir ".vis/extensions/records.py")]
          (io/make-parents entry)
          (spit
            entry
            (str
              "from dataclasses import dataclass\n"
              "from blockether import vis\n"
              "ext = vis.Extension(name='record-subscription', alias='records', description='Native record fixture')\nenabled = ext.setting('native_feature', label='Native feature', default=False, scopes=['global', 'session'])\n"
              "@dataclass(frozen=True)\nclass CreatedIssue:\n    url: str\n"
              "@dataclass(frozen=True)\nclass Results:\n    items: tuple[CreatedIssue, ...]\n"
              "def find() -> Results:\n" "    \"Return the fixture records.\"\n"
              "    assert enabled.get() is False\n"
               "    from pathlib import Path\n"
               "    package = Path(vis.__file__).parent\n"
               "    assert package == Path("
               (json/write-json-str
                 (#'native/installed-sdk-dir dir)
                 :escape-slash false)
               "), package\n"
               "    assert (package / '_data/schema/gateway.json').is_file()\n"
              "    return Results((CreatedIssue('https://gateway.example.com/240'),))\n"
              "def _render(*, result, error, **_):\n"
              "    summary = str(error) if error else f'{len(result.items)} records'\n"
              "    return vis.activity.ActivityPresentation('Read records', summary)\n"
              "ext.tool(find, name='records', activity=vis.activity.Activity(label='Read records', show_start=False, render=_render))\n")))
        (with-redefs-fn {#'native/stream-body #(reply true %) #'native/whole-body #(reply false %)}
          (fn []
            (let [{:keys [server asked port]} (#'native/start-stub-provider!
                                               "Record check complete")]
              (try (#'native/overlay! dir port)
                   (let [{:keys [finished? exit output]}
                         (#'native/run-binary
                          dir
                          [(.getAbsolutePath ^File (#'native/require-binary))
                           (str "-Duser.home=" (.getAbsolutePath ^File dir)) "--db"
                           (.getAbsolutePath (io/file dir "sessions")) "-p" "--raw"
                           "Run the supplied Python fixture and finish."]
                          180)
                         tools (#'native/provider-result-messages @asked)]

                     (expect finished? output)
                     (expect (= 0 exit) output)
                     (expect (some #(str/includes? % "Native record subscription verified") tools)
                             (str output "\nTool results: " (pr-str tools))))
                   (finally (.stop ^HttpServer server 0))))))
        (finally (#'native/delete-tree! dir))))))

(defdescribe
  native-editable-sdk-startup-test
  ;; #194/#196 and #462: loose entries use the bundled SDK and public build metadata.
  (it
    "registers both loose extensions from an editable cwd without writing beside them"
    (let [^File home
          (#'native/temp-dir "vis-native-editable-sdk-")

          entries
          (doto (io/file home ".vis/extensions") .mkdirs)

          packages
          (doto (io/file home ".vis/python/packages") .mkdirs)

          names
          ["editable-sdk-first" "editable-sdk-second"]

          sdk
          (#'native/installed-sdk-dir home)

          runtime-version
          (get (json/read-json (slurp (io/file sdk "../../../vis-runtime.json"))) "version")

          code
          "print(await editable_sdk_first(), await editable_sdk_second())\n"

          calls
          (atom 0)

          stream
          @#'native/stream-body

          whole
          @#'native/whole-body]

      (try
        (spit (io/file home "vis.yml") "{}\n")
        (spit (io/file packages "cwd.pth") (str (.getCanonicalPath home) "\n"))
        (let [metadata
              (io/file packages "editable-0.0.1.dist-info/direct_url.json")]

          (io/make-parents metadata)
          (spit metadata
                (json/write-json-str {:dir_info {:editable true}
                                      :url (str (.toURI (.getCanonicalFile home)))}))
          (doseq [root [home entries]
                  :let [shadow (io/file root "blockether/vis/__init__.py")]]
            (io/make-parents shadow)
            (spit shadow "raise AssertionError('An import root shadowed the bundled SDK')\n")))
        (doseq [name names]
          (spit
            (io/file entries (str name ".py"))
            (str
              "import re\nfrom pathlib import Path\nfrom blockether import vis\n"
              "assert Path(vis.__file__).parent == Path("
              (json/write-json-str sdk :escape-slash false)
              ")\n"
              "major, minor, patch = map(int, VIS_VERSION.split('.'))\n"
              "dev = rf'{major}\\.{minor}\\.{patch + 1}\\.dev[0-9]+(\\+dirty)?'\n"
              "assert VIS_PYTHON_SDK_VERSION == VIS_VERSION or re.fullmatch(dev, VIS_PYTHON_SDK_VERSION)\n"
              "assert re.fullmatch(r'[0-9a-f]{40}(-dirty)?', VIS_SHA_RELEASE)\n"
              "assert VIS_PYTHON_RUNTIME_VERSION == "
              (pr-str runtime-version)
              "\n"
              "assert '__vis_registration__' not in globals()\n"
              "assert '__vis_host_live__' not in globals()\n"
              "ext = vis.Extension(name="
              (pr-str name)
              ", description='Native editable SDK fixture')\n"
              "def verify() -> str:\n"
              "    '''Show that the loose extension reached tool registration.'''\n"
              "    return "
              (pr-str name)
              "\n"
              "ext.tool(verify, name="
              (pr-str (str/replace name "-" "_"))
              ")\n")))
        (let [respond (fn [stream? text]
                        (if (= 1 (swap! calls inc))
                          (#'native/python-tool-body code 1 stream?)
                          ((if stream? stream whole) text)))]
          (with-redefs-fn {#'native/stream-body #(respond true %)
                           #'native/whole-body #(respond false %)}
            (fn []
              (let [{:keys [server asked port]} (#'native/start-stub-provider! "Registration done")]
                (try (#'native/overlay! home port)
                     (let [{:keys [finished? exit output]}
                           (#'native/run-binary
                            home
                            [(.getAbsolutePath ^File (#'native/require-binary))
                             (str "-Duser.home=" (.getAbsolutePath home)) "--db"
                             (.getAbsolutePath (io/file home "sessions")) "-p" "--raw"
                             "Verify both editable extensions."]
                            180)
                           tools (#'native/provider-result-messages @asked)]

                       (expect finished? output)
                       (expect (= 0 exit) output)
                       (expect (some #(str/includes? % "editable-sdk-first editable-sdk-second")
                                     tools)
                               (str output "\nTool results: " (pr-str tools))))
                     (finally (.stop ^HttpServer server 0)))))))
        (finally (#'native/delete-tree! home))))))
