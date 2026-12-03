(ns com.blockether.vis.internal.foundation.shim-file-test
  (:require [charred.api :as json]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [com.blockether.vis.internal.extension.core :as extension]
            [com.blockether.vis.internal.python.env :as ep]
            [com.blockether.vis.internal.runtime.guest-file :as guest-file]
            [com.blockether.vis.internal.runtime.guest-file-fixture :as fixture-file]
            [com.blockether.vis.test-python-context :as tpc]
            [com.blockether.vis.test-temp :as tmp]
            [lazytest.core :refer [defdescribe expect it]])
  (:import [java.io RandomAccessFile]
           [java.nio.charset StandardCharsets]
           [java.nio.file Files]
           [java.nio.file.attribute PosixFilePermissions]
           [java.util Base64]))

(defn- evaluate
  [ctx file code]
  (ep/run-python-block ctx
                       (str "path = Path(" (pr-str (.getCanonicalPath (io/file file))) ")\n" code)))

(defn- fixture
  [text]
  (let [file (io/file (tmp/temp-dir "vis-shim-file") "lines.txt")]
    (spit file text :encoding "UTF-8")
    file))

(defdescribe
  show-test
  (it "shows an inclusive range and continues pages from the last line shown"
      (let [ctx
            (tpc/context ::files)

            file
            (fixture "one\r\ntwo\r\nthree\r\nfour")

            result
            (evaluate ctx
                      file
                      (str "print(await show(path, 2, 3))\n"
                           "page = show(path, limit=2)\n" "assert isinstance(page, str)\n"
                           "print(page)\n" "print(next(page))\n"
                           "print(next(next(page), None))\n" "print(page.all())"))

            rows
            (str/split-lines (str (:stdout result)))]

        (expect (nil? (:error result)))
        (expect (= [(str (.getCanonicalPath file) "  2-3 of 4") "2│ two" "3│ three"
                    (str (.getCanonicalPath file) "  1-2 of 4") "1│ one" "2│ two"
                    (str (.getCanonicalPath file) "  3-4 of 4") "3│ three" "4│ four" "None"
                    (str (.getCanonicalPath file) "  1-4 of 4") "1│ one" "2│ two" "3│ three"
                    "4│ four"]
                   rows))))
  (it "resolves ~ using the session home, not Python's HOME"
      (let [file
            (fixture "alpha")

            root
            (.getCanonicalPath (.getParentFile file))

            result
            (binding [extension/*current-environment* {:workspace/root root
                                                       :security-policy {:home root}}]
              (ep/run-python-block
                (tpc/context ::files)
                (str "import os\nold = os.environ.get('HOME')\nos.environ['HOME'] = '/nowhere'\n"
                     "try:\n    edit('~/lines.txt', 'alpha', 'beta')\n"
                     "    print(show('~/lines.txt'))\nfinally:\n    os.environ['HOME'] = old\n")))]

        (expect (nil? (:error result)))
        (expect (str/includes? (:stdout result) "1│ beta"))
        (expect (= "beta" (slurp file)))))
  (it "keeps the tool after a block shadows it and permits local variables"
      (let [ctx
            (tpc/context ::files)

            file
            (fixture "check")]

        (expect (= "one two\n"
                   (:stdout (ep/run-python-block
                              ctx
                              (str "def names():\n" "    show, edit = 'one', 'two'\n"
                                   "    return show, edit\n" "for show in ['shadow']:\n"
                                   "    pass\n" "print(*names())")))))
        (expect (str/includes? (str (:stdout (evaluate ctx file "print(show(path))")))
                               "1│ check"))))
  (it "finds the two tools and their contracts on demand"
      (let [ctx
            (tpc/context ::files)

            matches
            (ep/run-python-block ctx "print(apropos(r'^(show|edit)$'))")

            result
            (ep/run-python-block ctx "print(doc('show'))\nprint(doc('edit'))")]

        (expect (str/includes? (:stdout matches) "show"))
        (expect (str/includes? (:stdout matches) "edit"))
        (expect (nil? (:error result)))
        (expect (str/includes? (:stdout result) "show(path, start=1, end=None"))
        (expect (str/includes? (:stdout result) "edit(path, old, new=None)")))))

(defdescribe
  edit-test
  (it
    "matches all edits against the original and keeps bytes outside the changed spans"
    (let
      [ctx
       (tpc/context ::files)

       file
       (fixture "before\r\nAé\r\nBé\r\nafter")

       result
       (evaluate
         ctx
         file
         "print(await edit(path, [('Aé', 'Bé plus'), ('Bé', 'Cé')]))\nprint(edit(path, 'Cé', 'D'))")]

      (expect (nil? (:error result)))
      (expect (= "2│ Bé plus\n3│ Cé\n3│ D\n" (:stdout result)))
      (expect (= "before\r\nBé plus\r\nD\r\nafter" (slurp file :encoding "UTF-8")))))
  (it "writes nothing for missing, ambiguous, empty or overlapping matches"
      (let [ctx
            (tpc/context ::files)

            file
            (fixture "start\r\naaa\r\nend")]

        (doseq [[code diagnostic]
                [["edit(path, [('start', 'ready'), ('absent', 'X')])"
                  "old #2: expected one match, found 0"]
                 ["edit(path, [('start', 'ready'), ('aa', 'X')])"
                  "old #2: expected one match, found 2"] ["edit(path, '', 'X')" "old #1 is empty"]
                 ["edit(path, [('start', 'ready'), ('art', 'X')])" "old #2 overlaps old #1"]]]
          (let [r (evaluate ctx file code)]
            (expect (some? (:error r)))
            (expect (str/includes? (get-in r [:error :message] "") diagnostic))
            (expect (= "start\r\naaa\r\nend" (slurp file :encoding "UTF-8")))))))
  (it "refuses invalid UTF-8 and does not create a missing file"
      (let [ctx
            (tpc/context ::files)

            file
            (fixture "")

            missing
            (io/file (.getParentFile file) "missing")]

        (with-open [stream (io/output-stream file)]
          (.write stream (byte-array [-1 97])))
        (let [r
              (evaluate ctx file "edit(path, 'a', 'b')")

              absent
              (evaluate ctx missing "edit(path, 'a', 'b')")]

          (expect (str/includes? (get-in r [:error :message] "") "not UTF-8"))
          (expect (= [-1 97] (vec (Files/readAllBytes (.toPath file)))))
          (expect (str/includes? (get-in absent [:error :message] "") "FileNotFoundError"))
          (expect (not (.exists missing))))))
  (it "edits an exact-file grant in place and refuses writes outside the grant"
      (let [file
            (fixture "old")

            root
            (.getCanonicalPath (.getParentFile file))

            grant
            (.getCanonicalPath (io/file root "allowed.txt"))]

        (spit grant "old")
        (binding [extension/*current-environment*
                  {:workspace/root root
                   :security-policy {:jail-enabled true
                                     :process-jail {:write-limited? true :write-rules [grant]}}}]
          (with-open [opened (RandomAccessFile. grant "r")]
            (let [ctx (tpc/context ::files)
                  denied (evaluate ctx file "edit(path, 'old', 'new')")
                  allowed (evaluate ctx grant "print(edit(path, 'old', 'new'))")]

              (expect (str/includes? (get-in denied [:error :message] "") "PermissionError"))
              (expect (= "old" (slurp file)))
              (expect (nil? (:error allowed)) (pr-str (:error allowed)))
              (expect (= "new" (slurp grant)))
              (expect (= "new" (.readLine opened)))))))))

(def ^:private file-verb-cases-py
  (str
    "import base64, json, pickle\n"
    "from pathlib import Path\n" "class BadPath:\n"
    "    def __fspath__(self):\n" "        raise LookupError('path conversion happened')\n"
    "class BadChanges(list):\n" "    def __iter__(self):\n"
    "        raise LookupError('pairs were read')\n" "class BadText:\n"
    "    @property\n" "    def __class__(self):\n"
    "        raise LookupError('pairs were read')\n" "def run_case(root, path, case):\n"
    "    source = case['file']\n" "    target = root / case.get('target_path', path)\n"
    "    target.parent.mkdir(parents=True, exist_ok=True)\n" "    if 'make_directory' in case:\n"
    "        (root / case['make_directory']).mkdir(exist_ok=True)\n"
    "    state = source.get('state')\n"
    "    if state == 'directory':\n" "        target.mkdir()\n"
    "    elif 'text' in source:\n" "        target.write_bytes(source['text'].encode('utf-8'))\n"
    "    elif 'base64' in source:\n"
    "        target.write_bytes(base64.b64decode(source['base64']))\n"
    "    elif state == 'large':\n" "        with target.open('wb') as sparse:\n"
    "            sparse.truncate(16777217)\n" "    call = dict(case['call'])\n"
    "    tool = call.pop('tool')\n" "    if case.get('changes_conversion_fails'):\n"
    "        call['old'] = BadChanges(call['old']) if call.get('new') is None else BadText()\n"
    "    scope = globals()\n"
    "    call_door = scope['__vis_file_call__']\n" "    page_door = scope['__vis_page_call__']\n"
    "    calls = []\n" "    def rpc(request):\n"
    "        calls.append(request)\n" "        return call_door(request)\n"
    "    def page_rpc(request):\n" "        calls.append(request)\n"
    "        return page_door(request)\n" "    scope['__vis_file_call__'] = rpc\n"
    "    scope['__vis_page_call__'] = page_rpc\n" "    try:\n"
    "        path_arg = BadPath() if case.get('path_conversion_fails') else case.get('input_path', path)\n"
    "        result = globals()[tool](path_arg, **call)\n"
    "    except (OSError, ValueError, TypeError, LookupError) as error:\n"
    "        observed = {'error_type': type(error).__name__,\n"
    "                    'message': str(error).replace(str(root), '<root>')}\n" "    else:\n"
    "        assert len(calls) == 1, calls\n" "        if tool == 'show':\n"
    "            assert isinstance(result, __VisTextPage__)\n"
    "            saved = pickle.loads(pickle.dumps(result))\n"
    "            assert type(saved) is str and saved == result\n"
    "            following = next(result, None)\n"
    "            assert len(calls) == (2 if following is not None else 1), calls\n"
    "            assert (following is not None) == result.is_capped == (result.next_offset is not None)\n"
    "            observed = {'text': str(result), 'next_offset': result.next_offset, 'footer': None}\n"
    "            if 'window' in case['expect']:\n"
    "                observed['window'] = str(result.all())\n" "            if result.is_capped:\n"
    "                prefix = str(result) + '\\n'\n"
    "                window = result.all(max_pages=1)\n"
    "                assert isinstance(window, __VisResultStr__) and window.startswith(prefix)\n"
    "                observed['footer'] = window.removeprefix(prefix)\n"
    "        else:\n" "            assert isinstance(result, __VisResultStr__)\n"
    "            observed = {'preview': str(result)}\n" "    finally:\n"
    "        scope['__vis_file_call__'] = call_door\n"
    "        scope['__vis_page_call__'] = page_door\n"
    "    assert calls and isinstance(calls[0]['args'][0], (str, type(None))), calls\n"
    "    if 'error_type' in observed:\n"
    "        assert len(calls) == 1, calls\n" "    if target.is_dir():\n"
    "        after = {'state': 'directory'}\n" "        target.rmdir()\n"
    "    elif state == 'large':\n" "        assert target.stat().st_size == 16777217\n"
    "        after = source\n" "        target.unlink()\n"
    "    elif state == 'fifo':\n" "        after = source\n"
    "    elif state == 'permission':\n" "        assert not target.exists()\n"
    "        after = source\n" "    elif target.exists():\n"
    "        data = target.read_bytes()\n"
    "        after = {'base64': base64.b64encode(data).decode('ascii')} if 'base64' in source else {'text': data.decode('utf-8')}\n"
    "        target.unlink()\n" "    else:\n"
    "        after = {'state': 'missing'}\n" "    if tool == 'edit':\n"
    "        observed['file'] = after\n" "    else:\n"
    "        assert after == source\n" "    return observed\n"))

(defn- run-file-case-block
  [ctx root code]
  (binding [extension/*current-environment*
            {:workspace/root root
             :security-policy {:process-jail {:deny-read-rules [(str root "/blocked.txt")]}}}]
    (ep/run-python-block ctx code)))

(defdescribe shared-file-verb-cases
  (it "keeps argument order and path errors in the Python sandbox"
      (let [root (.getCanonicalPath (tmp/temp-dir "vis-shim-file-cases"))
            fixture (slurp (io/resource "vis-contract/fixtures/file-verbs.json") :encoding "UTF-8")
            {:strs [cases path]} (json/read-json fixture)
            payload (.encodeToString (Base64/getEncoder) (.getBytes ^String fixture StandardCharsets/UTF_8))]
        (tpc/with-own [ctx]
                      (ep/bind-ctx! ctx {:workspace {:root root}})
                      (let [result (run-file-case-block
                                     ctx root
                                     (str file-verb-cases-py
                                          "fixture = json.loads(base64.b64decode(" (pr-str payload) "))\n"
                                          "print(json.dumps([run_case(project_root_path, fixture['path'], case)\n"
                                          "                  for case in fixture['cases'] if case['file'].get('state') != 'fifo']))"))
                            _ (expect (nil? (:error result)) (pr-str (:error result)))
                            fifo? #(= "fifo" (get-in % ["file" "state"]))
                            fifo-result (fixture-file/with-fifo!
                                          (io/file root path)
                                          #(run-file-case-block ctx root
                                             (str "print(json.dumps([run_case(project_root_path, fixture['path'], case)\n"
                                                  "                  for case in fixture['cases'] if case['file'].get('state') == 'fifo']))")))]
                        (doseq [[rows output] [[(remove fifo? cases) result] [(filter fifo? cases) fifo-result]]]
                          (expect (nil? (:error output)))
                          (let [observed (json/read-json (:stdout output))]
                            (expect (= (count rows) (count observed)))
                            (doseq [[case actual] (map vector rows observed)]
                              (expect (= (get case "expect") actual) (get case "name"))))))))))

(defdescribe
  file-argument-order
  (it "does not execute Python edit argument hooks"
      (let [file
            (fixture "old")

            result
            (evaluate (tpc/context ::files)
                      file
                      (str
                        "class Changes(list):\n"
                        "    def __iter__(self):\n"
                        "        raise AssertionError('Python must not iterate a custom batch')\n"
                        "try: edit(path, Changes([('old', 'new')]))\n"
                        "except TypeError: print('not plain arguments')\n"))]

        (expect (nil? (:error result)))
        (expect (= "not plain arguments\n" (:stdout result)))
        (expect (= "old" (slurp file))))))

(defdescribe
  file-boundary
  (it
    "runs the shared file primitive cases in the Python sandbox"
    (let [root
          (.getCanonicalPath (tmp/temp-dir "vis-python-file-primitives"))

          grants
          (fixture-file/exact-grants root)]

      (tpc/with-own
        [ctx]
        (doseq [limited? [true false]]
          (binding [extension/*current-environment*
                    {:workspace/root root
                     :security-policy {:jail-enabled true
                                       :process-jail (when limited?
                                                       {:write-limited? true
                                                        :write-rules grants
                                                        :deny-write-rules
                                                        [(str root "/permission-denied")]})}}]
            (fixture-file/check-host-primitives!
              root
              limited?
              (fn [tool path]
                (let
                  [call (case tool
                          "show"
                          (str "show(" (pr-str path) ")")

                          "edit"
                          (str "edit(" (pr-str path) ", 'old', 'new')"))
                   result
                   (ep/run-python-block
                     ctx
                     (str
                       "import json\ntry:\n    " call
                       "\nexcept Exception as error:\n    print(json.dumps(type(error).__name__))"
                       "\nelse:\n    print('null')"))]

                  (expect (nil? (:error result)) (pr-str (:error result)))
                  (json/read-json (:stdout result))))))))))
  (it "uses the host byte limit for both file operations"
      (let [^java.io.File file
            (fixture "")

            ctx
            (tpc/context ::files)]

        (with-open [f (RandomAccessFile. file "rw")]
          (.setLength f (inc guest-file/max-text-bytes)))
        (let [result
              (evaluate ctx
                        file
                        (str "for op in (lambda: show(path), lambda: edit(path, 'old', 'new')):\n"
                             "    try: op()\n"
                             "    except ValueError as error: print(error)\n"))

              message
              (str (.getCanonicalPath file)
                   ": file is larger than "
                   guest-file/max-text-bytes
                   " bytes.\n")]

          (expect (nil? (:error result)))
          (expect (= (str message message) (:stdout result))))))
  (it
    "replays a path and rechecks access after grants change"
    (let [file
          (fixture "a\nb\nc\n")

          root
          (.getCanonicalPath (.getParentFile file))

          ctx
          (tpc/context ::files)

          env
          {:workspace/root root :security-policy {:jail-enabled true}}]

      (binding [extension/*current-environment* env]
        (expect (nil? (:error (evaluate ctx file "page = show(path, limit=1)"))))
        (spit file "a\nx\ny\n")
        (expect (= "True\n"
                   (:stdout (ep/run-python-block ctx "print(str(next(page)).endswith('2│ x'))")))))
      (binding [extension/*current-environment* (assoc-in env
                                                  [:security-policy :process-jail :deny-read-rules]
                                                  [(.getCanonicalPath file)])]
        (expect (str/includes? (get-in (ep/run-python-block ctx "page.all()") [:error :message] "")
                               "closed to this session"))))))

(defdescribe
  file-replay
  (it "replaces the edited file atomically and preserves its mode"
      (let [^java.io.File file
            (fixture "old")

            path
            (.toPath file)

            mode
            (PosixFilePermissions/fromString "rw-r-----")]

        (Files/setPosixFilePermissions path mode)
        (with-open [opened (RandomAccessFile. file "r")]
          (let [result (evaluate (tpc/context ::files) file "print(edit(path, 'old', 'new'))")]
            (expect (nil? (:error result)) (pr-str (:error result)))
            (expect (= "1│ new\n" (:stdout result)))
            (expect (= "new" (slurp file)))
            (expect (= "old" (.readLine opened)))
            (expect (= mode
                       (Files/getPosixFilePermissions path
                                                      (make-array java.nio.file.LinkOption 0))))))))
  (it "validates page counts on Python file and listing windows"
      (let [file
            (fixture "a\nb\n")

            result
            (evaluate (tpc/context ::files)
                      file
                      (str "for page in (show(path, limit=1), ls(path.parent, limit=None)):\n"
                           "    assert isinstance(page.all(None), str)\n"
                           "    assert isinstance(page.all(1), str)\n"
                           "    for bad in (0, -3, 0.5, '2', False):\n"
                           "        try:\n            page.all(bad)\n"
                           "        except ValueError as exc:\n"
                           "            assert str(exc) == 'The page count must be positive.'\n"
                           "        else:\n            raise AssertionError(repr(bad))\n"))]

        (expect (nil? (:error result)) (pr-str (:error result))))))
