(ns com.blockether.vis.internal.foundation.shim-file-test
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [com.blockether.vis.internal.python.env :as ep]
            [com.blockether.vis.test-python-context :as tpc]
            [com.blockether.vis.test-temp :as tmp]
            [lazytest.core :refer [defdescribe expect it]])
  (:import [java.nio.file Files]))

(defn- evaluate
  [ctx file code]
  (ep/run-python-block ctx
                       (str "path = Path(" (pr-str (.getCanonicalPath (io/file file))) ")\n" code)))

(defn- fixture
  [text]
  (let [file (io/file (tmp/temp-dir "vis-shim-file") "lines.txt")]
    (spit file text :encoding "UTF-8")
    file))

(defdescribe show-test
             (it "shows an inclusive range and continues pages from the last line shown"
                 (let [ctx
                       (tpc/context ::files)

                       file
                       (fixture "one\r\ntwo\r\nthree\r\nfour")

                       result
                       (evaluate ctx
                                 file
                                 (str "print(await show(path, 2, 3))\n"
                                      "page = show(path, limit=2)\n"
                                      "assert isinstance(page, str)\n"
                                      "print(page)\n" "print(next(page))\n"
                                      "print(next(next(page), None))\n" "print(page.all())"))

                       rows
                       (str/split-lines (str (:stdout result)))]

                   (expect (nil? (:error result)))
                   (expect (= [(str (.getCanonicalPath file) "  2-3 of 4") "2│ two" "3│ three"
                               (str (.getCanonicalPath file) "  1-2 of 4") "1│ one" "2│ two"
                               (str (.getCanonicalPath file) "  3-4 of 4") "3│ three" "4│ four"
                               "None" (str (.getCanonicalPath file) "  1-4 of 4") "1│ one" "2│ two"
                               "3│ three" "4│ four"]
                              rows))))
             (it "reads and edits a path that starts with ~, as the session view shows it"
                 (let [ctx
                       (tpc/context ::files)

                       file
                       (fixture "alpha")

                       result
                       (ep/run-python-block
                         ctx
                         (str "import os\nold = os.environ.get('HOME')\nos.environ['HOME'] = "
                              (pr-str (.getCanonicalPath (.getParentFile file)))
                              "\ntry:\n    edit('~/lines.txt', 'alpha', 'beta')\n"
                              "    print(show('~/lines.txt'))\nfinally:\n    os.environ['HOME'] = old\n"))]

                   (expect (nil? (:error result)))
                   (expect (str/includes? (str (:stdout result)) "1│ beta"))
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
                   (expect (str/includes? (:stdout result) "edit(path, old, new)")))))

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
  (it "uses the same write grants as Path.write_bytes"
      (let [file
            (fixture "old")

            root
            (.getCanonicalPath (.getParentFile file))

            grant
            (.getCanonicalPath (io/file root "allowed.txt"))]

        (spit grant "old")
        (tpc/with-own [ctx {} (constantly [root])
                       {:jail-enabled? true
                        :write-limited? true
                        :filesystem-policy-fn (constantly {:read-only [root] :read-write [grant]})}]
                      (let [denied
                            (evaluate ctx file "edit(path, 'old', 'new')")

                            allowed
                            (evaluate ctx grant "print(edit(path, 'old', 'new'))")]

                        (expect (str/includes? (get-in denied [:error :message] "")
                                               "PermissionError"))
                        (expect (= "old" (slurp file)))
                        (expect (nil? (:error allowed)))
                        (expect (= "new" (slurp grant))))))))
