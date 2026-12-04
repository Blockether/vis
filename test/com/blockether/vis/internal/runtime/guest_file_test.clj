(ns com.blockether.vis.internal.runtime.guest-file-test
  (:require [charred.api :as json]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [com.blockether.vis.internal.extension.core :as extension]
            [com.blockether.vis.internal.paths :as paths]
            [com.blockether.vis.internal.runtime.guest :as guest]
            [com.blockether.vis.internal.runtime.guest-file :as file]
            [com.blockether.vis.internal.runtime.guest-file-fixture :as fixture]
            [com.blockether.vis.internal.runtime.session-services :as services]
            [com.blockether.vis.internal.sandbox.jail :as jail]
            [com.blockether.vis.test-temp :as tmp]
            [lazytest.core :refer [defdescribe expect it]])
  (:import [java.io RandomAccessFile]
           [java.nio.charset StandardCharsets]
           [java.nio.file Files]
           [java.nio.file.attribute FileAttribute]
           [java.util Base64]))

(defn- utf8 [^String text] (.getBytes text StandardCharsets/UTF_8))

(defn- content [text] {"path" "/project/rows.txt" "state" "ok" "data" (utf8 text)})

(defn- message [f]
  (try (f) (catch clojure.lang.ExceptionInfo e (ex-message e))))

(defdescribe text-file-operations
  (it "numbers mixed line endings and gives the next line and footer"
      (let [source (content "a\r\nb\rc\n")]
        (expect (= {:text "rows.txt  2-2 of 3\n2│ b"
                    :next-offset 3
                    :footer "… more lines remain; next starts at 3."}
                   (file/show-page "rows.txt" source 2 nil 1)))
        (expect (= {:text "rows.txt  1-3 of 3\n1│ a\n2│ b\n3│ c" :next-offset nil :footer nil}
                   (file/show-page "rows.txt" source 1 4 1)))
        (expect (= "rows.txt  0 lines of 3" (:text (file/show-page "rows.txt" source 9 nil 1))))))
  (it "reports file states and invalid UTF-8 before text processing"
      (doseq [[source reason]
              [[{"state" "missing"} "[Errno 2] No such file or directory: '/project/rows.txt'"]
               [{"state" "directory"} "[Errno 21] Is a directory: '/project/rows.txt'"]
               [{"state" "large"} "rows.txt: file is larger than 16777216 bytes."]
               [{"state" "ok" "data" (byte-array [65 -1])} "rows.txt: not UTF-8 at byte 1"]]]
        (let [source (assoc source "path" "/project/rows.txt")]
          (expect (= reason (message #(file/show-page "rows.txt" source 1 nil 1))))
          (expect (= reason (message #(file/edit-result "rows.txt" source "a" "b")))))))
  (it "edits the original bytes and previews the changed lines"
      (let [{:keys [data] digest :expect} (file/edit-result "rows.txt" (content "abc") "abc" "new")]
        (expect (= "ba7816bf8f01cfea414140de5dae2223b00361a396177a9cb410ff61f20015ad" digest))
        (expect (= "new" (String. ^bytes data StandardCharsets/UTF_8))))
      (let [source (content "before\r\nmid\r\nend\r\n")
            {:keys [data preview]} (file/edit-result "rows.txt" source [["end" "done"] ["before" "a\r\nb"]] nil)]
        (expect (= "a\r\nb\r\nmid\r\ndone\r\n" (String. ^bytes data StandardCharsets/UTF_8)))
        (expect (= "1│ a\n2│ b\n4│ done" preview))
        (expect (= {:preview "No changed lines to show."} (file/edit-result "rows.txt" source "mid" "mid"))))
      (let [long-line (apply str (repeat 401 "😀"))
            preview (:preview (file/edit-result "rows.txt" (content "old") "old" long-line))]
        (expect (str/ends-with? preview "😀…"))
        (expect (= 401 (.codePointCount ^String preview 3 (count preview)))))
      (let [data (str/join "\n" (repeat 51 "row"))]
        (expect (str/ends-with? (:preview (file/edit-result "rows.txt" (content "old") "old" data))
                                "50│ row\n… more changed lines."))))
  (it "counts overlapping matches and refuses overlapping changes"
      (let [source (content "aaabc")]
        (expect (= "edit: old #1: expected one match, found 2"
                   (message #(file/edit-result "rows.txt" source "aa" "new"))))
        (expect (= "edit: old #1: expected one match, found 0"
                   (message #(file/edit-result "rows.txt" source "absent" "new"))))
        (expect (= "edit: old #2 overlaps old #1; one match each"
                   (message #(file/edit-result "rows.txt" source [["ab" "new"] ["bc" "other"]] nil)))))))


(defn- decode-bytes ^bytes [^String data] (.decode (Base64/getDecoder) data))

(defn- encode-bytes [^bytes data] (.encodeToString (Base64/getEncoder) data))

(defn- page-answer [text next-offset footer]
  {"text" text "next_offset" next-offset "footer" footer})

(defn- edit-answer [source preview data]
  (let [after (cond
                (nil? data) source
                (contains? source "base64") {"base64" (encode-bytes data)}
                :else {"text" (String. ^bytes data StandardCharsets/UTF_8)})]
    (expect (= (some? data) (not= after source)))
    {"preview" preview "file" after}))

(defn- observe [root source tool f]
  (try (f)
       (catch clojure.lang.ExceptionInfo error
         (cond-> {"message" (str/replace (ex-message error) root "<root>")
                   "error_type" (:file/error-type (ex-data error))}
           (= "edit" tool) (assoc "file" source)))))

(defn- pure-answer [path file source {:strs [tool start end limit old new]}]
  (case tool
    "show" (let [{:keys [text next-offset footer]} (file/show-page path file start end limit)]
             (page-answer text next-offset footer))
    "edit" (let [{:keys [preview data]} (file/edit-result path file old new)]
             (edit-answer source preview data))))

(defdescribe shared-file-verb-cases
  (it "gives the Python shim results from the pure functions"
      (let [{:strs [path cases]} (json/read-json (slurp (io/resource "vis-contract/fixtures/file-verbs.json")
                                                     :encoding "UTF-8"))
            root (.getCanonicalPath (io/file "target/file-verb-fixture"))]
        (doseq [{case-name "name" source "file" {:strs [tool] :as call} "call" expected "expect" python-only "python_only" :as row} cases
                :when (not (or python-only (get row "path_conversion_fails") (get row "changes_conversion_fails")))]
          (let [{:strs [state base64 text]} source
                data (cond base64 (decode-bytes base64) text (utf8 text))
                file (if (nil? (get row "input_path" path))
                       {"path" nil "name" "" "size" nil "state" "error"
                        "error" {"kind" "TypeError"
                                 "message" "argument should be a str or an os.PathLike object where __fspath__ returns a str, not 'NoneType'"}}
                       (cond-> {"path" (str (io/file root path)) "input" (file/path-spelling (get row "input_path" path)) "state" (or state "ok")}
                         data (assoc "size" (alength ^bytes data) "data" data)))]
            (expect (= (dissoc expected "window")
                       (observe root source tool #(pure-answer (file/path-spelling (get row "input_path" path)) file source call)))
                    case-name))))))


(defdescribe show-window-counts
  (it "reads an unbounded or bounded window and refuses other counts"
      (let [root (tmp/temp-dir "vis-host-show-window")
            _ (spit (io/file root "rows.txt") "a\nb\nc")
            window #((guest/handler {:environment {:workspace/root (str root)}} "show")
                      "rows.txt" 1 nil {"limit" 1 "max_pages" %})]
        (expect (str/ends-with? (window nil) "3│ c"))
        (expect (str/ends-with? (window 1) "… more lines remain; next starts at 2."))
        (doseq [count [0 -3 0.5 "2" false]]
          (expect (= {"kind" "ValueError" "message" "The page count must be positive."}
                     (get (window count) "__vis_file_error__")))))))
(defn- file-error [f]
  (try (f) nil
       (catch clojure.lang.ExceptionInfo e (:file/error-type (ex-data e)))))

(defdescribe live-file-transactions
  (it "runs the shared primitive cases in the host filesystem"
      (let [root (.getCanonicalPath (tmp/temp-dir "vis-host-file-primitives"))
            grants (fixture/exact-grants root)]
        (doseq [limited? [true false]]
          (let [env {:workspace/root root
                     :security-policy {:jail-enabled true
                                       :process-jail (when limited? {:write-limited? true :write-rules grants
                                                                     :deny-write-rules [(str root "/permission-denied")]})}}]
            (fixture/check-host-primitives!
              root limited?
              (fn [tool path]
                (file-error #(case tool
                               "show" (file/show! env path 1 nil {})
                               "edit" (file/edit! env path "old" "new")))))))))
  (it "refuses cross-root symlinks, held files, and process-only grants"
      (let [base (tmp/temp-dir "vis-file-scope")
            root (io/file base "project")
            other (io/file base "other")
            link (.toPath (io/file root "link.txt"))
            target (io/file other "target.txt")
            local (io/file root "local.txt")
            attrs (make-array FileAttribute 0)
            env {:workspace/root (.getCanonicalPath root)
                 :security-policy
                 {:jail-enabled true
                  :process-jail {:allow-read [(.getCanonicalPath other)]
                                 :path-descriptions {(.getCanonicalPath other)
                                                     "Java runtime installation (automatic, process read-only)."}}}}
            owner (Object.)]
        (io/make-parents target)
        (io/make-parents local)
        (spit target "secret")
        (spit local "local")
        (Files/createSymbolicLink link (.toPath target) attrs)
        (expect (= "PermissionError" (file-error #(file/show! env "link.txt" 1 nil {}))))
        (try (paths/hold-files! owner [local])
             (Files/createLink (.toPath (io/file root "alias.txt")) (.toPath local))
             (doseq [path ["local.txt" "alias.txt"]]
               (expect (= "PermissionError" (file-error #(file/show! env path 1 nil {})))))
             (finally (paths/release-held-files! owner))))))
  (it "uses live grants at commit and applies the gate to resolved paths"
      (let [root (tmp/temp-dir "vis-file-live-grant")
            file (io/file root "file.txt")
            path (.getCanonicalPath file)
            sid (random-uuid)
            owner (Object.)
            env {:workspace/root (.getCanonicalPath root) :session-id sid
                 :security-policy {:jail-enabled true}}]
        (spit file "old")
        (Files/createSymbolicLink (.toPath (io/file root "alias.txt")) (.toPath file)
                                  (make-array FileAttribute 0))
        (try (jail/own-grants! sid owner)
             (with-redefs [file/*before-edit-commit* #(jail/grant-jail! sid {:deny-write-rules [path]})]
               (expect (= "PermissionError" (file-error #(file/edit! env "alias.txt" "old" "new")))))
             (expect (= "old" (slurp file)))
             (extension/register-op-hook! {:op :fs/access :owner ::gate
                                           :fn (fn [_ _ target]
                                                 (when (= path (:path target)) "The resolved file is closed."))})
             (expect (str/includes? (message #(file/show! env "alias.txt" 1 nil {})) "The resolved file is closed."))
             (finally (jail/release-grants! sid owner)
                      (extension/unregister-op-hooks-for-owner! ::gate)))))
  (it "edits in place when the policy denies sibling creation"
      (let [root (tmp/temp-dir "vis-file-no-sibling")
            file (io/file root "file.txt")
            env {:workspace/root (.getCanonicalPath root)
                 :security-policy {:jail-enabled true
                                   :process-jail {:deny-write-rules [(str (.getCanonicalPath root) "/.vis-edit-*")]}}}]
        (spit file "old")
        (with-open [opened (RandomAccessFile. file "r")]
          (expect (= "1│ new" (get (file/edit! env "file.txt" "old" "new") "value")))
          (expect (= "new" (.readLine opened)))
        (expect (= ["file.txt"] (vec (.list root)))))))

(defdescribe
  package-file-arguments
  (it "keeps the typed listing error in the portable file reply"
      (let [ls (some #(when (= "session.ls" (:id %)) (:handler %))
                     (services/bindings (constantly {}) [] "example" nil))]
        (doseq [[options message] [[{"depth" -1} "ls: depth must be a non-negative integer"]
                                   [{"is_hidden" "yes"} "ls: is_hidden must be a boolean"]
                                   [{"limit" 0} "ls: limit must be an int >= 1"]]]
          (let [{:strs [kind] text "message"} (get (ls {"options" options}) "__vis_file_error__")]
            (expect (= "ValueError" kind))
            (expect (str/starts-with? text message)))))))
