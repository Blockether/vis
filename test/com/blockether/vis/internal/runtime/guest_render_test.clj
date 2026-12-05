(ns com.blockether.vis.internal.runtime.guest-render-test
  (:require [clojure.string :as str]
            [com.blockether.vis.internal.runtime.guest-render :as render]
            [lazytest.core :refer [defdescribe expect it]])
  (:import (java.nio.charset StandardCharsets)))

(defn- utf8 [^String text] (.getBytes text StandardCharsets/UTF_8))

(defn- file [name] {"name" name "type" "file" "size" 1})

(defn- dir [name & children] {"name" name "type" "dir" "children" (vec children)})

(def ^:private trees
  {"d" [(dir "a" (file "1.txt") (file "2.txt") (file "3.txt"))
        (dir "b" (file "1.txt") (file "2.txt")) (file "c.txt")]
   "e" [(file "one") (file "two") (file "three") (file "four") (file "five")]
   "f" [(file "one")]
   "empty" []})

(defn- list-rows
  [{:strs [paths]}]
  (mapv (fn [spec]
          (let [path (if (map? spec) (get spec "path") spec)]
            {"path" path "entries" (get trees path)}))
        paths))

(defn- next-ls
  [reply]
  (let [{:strs [args kwargs]} (get-in reply ["__vis_page__" "next" "replay"])]
    (render/ls-reply list-rows (first args) kwargs nil)))

(defdescribe page-test
             (it "packs page text, its cursor, the next request, and result fields"
                 (let [window
                       (render/window-request "grep" [{"query" "one"}] {})

                       next
                       {"tool" "grep" "args" [{"offset" 50}] "kwargs" {}}

                       all
                       {"door" "page_all" "replay" window}]

                   (expect (=
                             {"__vis_page__"
                              {"text" "Last page" "next_offset" nil "next" nil "data" {} "all" all}}
                             (render/page "Last page" nil nil {} window)))
                   (expect (= {"__vis_page__" {"text" "First page"
                                               "next_offset" 50
                                               "next" {"door" "page_next" "replay" next}
                                               "data" {"count" 50}
                                               "all" all}}
                              (render/page "First page" 50 next {"count" 50} window)))))
             (it "refuses to create a page without a host window"
                 (expect (= "The host did not supply a window for this page."
                            (try (render/page "Text" nil nil {} nil)
                                 (catch clojure.lang.ExceptionInfo e (ex-message e)))))))

(defdescribe
  ls-reply-test
  (it "fills the page in breadth order and repeats the parent of each shown child"
      (let [first
            (render/ls-reply list-rows "d" {"depth" 2 "limit" 4} nil)

            second
            (next-ls first)]

        (expect (= {"text" "d  2d 1f  1-4 of 8\nb/ 2  c.txt\na/\n  1.txt  +2 more (2 .txt)"
                    "next_offset" 4
                    "next" {"door" "page_next"
                            "replay"
                            {"tool" "ls" "args" ["d"] "kwargs" {"depth" 2 "limit" 4 "offset" 4}}}
                    "all" {"door" "page_all"
                           "replay" {"tool" "ls" "args" ["d"] "kwargs" {"depth" 2 "limit" 4}}}
                    "data" {}}
                   (get first "__vis_page__")))
        (expect (= {"text" "d  2d 1f  5-8 of 8\na/\n  2.txt  3.txt\nb/\n  1.txt  2.txt"
                    "next_offset" nil
                    "next" nil
                    "all" {"door" "page_all"
                           "replay"
                           {"tool" "ls" "args" ["d"] "kwargs" {"depth" 2 "limit" 4 "offset" 4}}}
                    "data" {}}
                   (get second "__vis_page__")))))
  (it
    "keeps each cursor separate and drops finished paths from the next request"
    (let [spec
          {"path" "e" "depth" 1}

          opts
          {"limit" 2 "depth" 2 "hidden" true "is_hidden" false "pattern" "*"}

          first
          (render/ls-reply
            (fn [req]
              (expect (= {"paths" ["d" spec "f"] "depth" 2 "is_hidden" true "pattern" "*"} req))
              (list-rows req))
            ["d" spec "f"]
            opts
            nil)

          second
          (next-ls first)

          third
          (next-ls second)]

      (expect (= (str "d  2d 1f  1-2 of 8\na/ 3  b/ 2  +1 more (1 .txt)\n\n"
                      "e  0d 5f  1-2 of 5\none  two  +3 more (3 other)\n\nf\none")
                 (get-in first ["__vis_page__" "text"])))
      (expect (= [2 2 nil] (get-in first ["__vis_page__" "next_offset"])))
      (expect (= {"tool" "ls" "args" [["d" spec]] "kwargs" (assoc opts "offset" [2 2])}
                 (get-in first ["__vis_page__" "next" "replay"])))
      (expect (= (str "d  2d 1f  3-4 of 8\nc.txt\na/\n  1.txt  +2 more (2 .txt)\n\n"
                      "e  0d 5f  3-4 of 5\nthree  four  +1 more (1 other)")
                 (get-in second ["__vis_page__" "text"])))
      (expect (= "d  2d 1f  5-6 of 8\na/\n  2.txt  3.txt\n\ne  0d 5f  5-5 of 5\nfive"
                 (get-in third ["__vis_page__" "text"])))
      (expect (= [6 nil] (get-in third ["__vis_page__" "next_offset"])))
      (expect (= {"tool" "ls" "args" [["d"]] "kwargs" (assoc opts "offset" [6])}
                 (get-in third ["__vis_page__" "next" "replay"])))
      (expect (= {"text" "d  2d 1f  7-8 of 8\nb/\n  1.txt  2.txt"
                  "next_offset" [nil]
                  "next" nil
                  "data" {}
                  "all" {"door" "page_all"
                         "replay" {"tool" "ls" "args" [["d"]] "kwargs" (assoc opts "offset" [6])}}}
                 (get (next-ls third) "__vis_page__")))))
  (it "uses the last dot after a nonempty stem to count hidden file types"
      (doseq [[path names expected]
              [["minimal" ["show" "😀." "x.😀"]
                "minimal  0d 3f  1-1 of 3\nshow  +2 more (1 ., 1 .😀)"]
               ["dots" ["show" "." ".." ".env" "a." "a.tar.gz" "😀.z"]
                "dots  0d 7f  1-1 of 7\nshow  +6 more (2 ., 2 other, 1 .gz, 1 .z)"]
               ["newlines" ["show" "a.\n" "a.tar.gz\n" "z.\npart" "\na" "😀.z"]
                "newlines  0d 6f  1-1 of 6\nshow  +5 more (1 .\n, 1 .\npart, 1 .gz\n, 1 .z, …)"]]]
        (let [walk (constantly [{"path" path "entries" (mapv file names)}])]
          (expect (= expected
                     (get-in (render/ls-reply walk path {"limit" 1} nil)
                             ["__vis_page__" "text"]))))))
  (it "ranks tied suffixes by code point before it takes the first four"
      (let [entries
            (mapv file ["show" "a.😀" "a.\ue000" "a.É" "a.Z" "a.a" "a.𐀀"])

            walk
            (constantly [{"path" "unicode" "entries" entries}])]

        (expect (= "unicode  0d 7f  1-1 of 7\nshow  +6 more (1 .Z, 1 .a, 1 .É, 1 .\ue000, …)"
                   (get-in (render/ls-reply walk "unicode" {"limit" 1} nil)
                           ["__vis_page__" "text"])))))
  (it
    "keeps the walk order within each directory and the request order of the batch"
    (let [names
          ["Z" "a" "é" "😀" "\ue000"]

          children
          (mapv file names)

          rows
          [{"path" "Z😀" "entries" (into (mapv #(apply dir % children) names) children)}
           {"path" "aé" "entries" (mapv file ["é" "A" "\ue000" "😀" "a"])}]

          walk
          (constantly rows)

          paths
          ["Z😀" {"path" "aé"}]]

      (expect
        (=
          (str
            "Z😀\nZ  a  é  😀  \ue000\nZ/\n  Z  a  é  😀  \ue000\na/\n  Z  a  é  😀  \ue000\n"
            "é/\n  Z  a  é  😀  \ue000\n😀/\n  Z  a  é  😀  \ue000\n\ue000/\n  Z  a  é  😀  \ue000\n"
            "\naé\né  A  \ue000  😀  a")
          (get-in (render/ls-reply walk paths {"depth" 2} nil) ["__vis_page__" "text"])))
      (expect (= (str
                   "Z😀  5d 5f  1-10 of 35\nZ/ 5  a/ 5  é/ 5  😀/ 5  \ue000/ 5  Z  a  é  😀  \ue000"
                   "\n\naé\né  A  \ue000  😀  a")
                 (get-in (render/ls-reply walk paths {"depth" 2 "limit" 10} nil)
                         ["__vis_page__" "text"])))
      (expect (= (into (mapv #(str "Z😀/" %) names) ["aé/é" "aé/A" "aé/\ue000" "aé/😀" "aé/a"])
                 (subvec (render/ls-reply walk paths {"as_paths" true} nil) 30)))))
  (it "uses the Python headings for an empty directory and an offset past the last entry"
      (expect (= "empty  empty\n\nd  2d 1f  · offset 9 is past the last entry (8)"
                 (get-in (render/ls-reply list-rows ["empty" "d"] {"offset" 9} nil)
                         ["__vis_page__" "text"]))))
  (it "shortens the home path, quotes names, and reports sizes of large files"
      (let [walk (constantly [{"path" "/home/model/code"
                               "entries" [(dir "empty") (file "café foo") (file "+more")
                                          (file "'ok") (assoc (file "big") "size" 122880)
                                          (assoc (file "small") "size" 65535)]}])]
        (expect (= "~/code\nempty/ 0  \"café foo\"  \"+more\"  'ok  big 120k  small"
                   (get-in (render/ls-reply walk "." {"home" "/home/model" "limit" nil})
                           ["__vis_page__" "text"])))))
  (it "forms paths from the request rather than the host display path"
      (let [walk (constantly [{"path" "d" "entries" (get trees "d")}])]
        (expect (= ["/p/d/a/" "/p/d/a/1.txt" "/p/d/a/2.txt" "/p/d/a/3.txt" "/p/d/b/" "/p/d/b/1.txt"
                    "/p/d/b/2.txt" "/p/d/c.txt"]
                   (render/ls-reply walk {:unused true "path" "/p/d"} {"as_paths" true} nil)))))
  (it "renders one larger window for all, starting at the current cursor"
      (let [opts
            {"offset" 2 "limit" 1}

            text
            #(get-in (render/ls-reply list-rows "d" % nil) ["__vis_page__" "text"])]

        (expect (= (str (text (assoc opts "limit" 2))
                        "\n… stopped after 2 pages — more entries remain: "
                        "ls(…, offset=4), a higher max_pages, or limit=None.")
                   (text (assoc opts "max_pages" 2))))
        (expect (= (text (assoc opts "limit" nil)) (text (assoc opts "max_pages" nil))))))
  (it "does not name a single offset when the all window covers a batch"
      (expect (= (str "d  2d 1f  1-1 of 8\na/ 3  +2 more (1 .txt, 1 dir)\n\n"
                      "f\none\n… stopped after 1 pages — more entries remain: "
                      "a higher max_pages, or limit=None.")
                 (get-in (render/ls-reply list-rows ["d" "f"] {"limit" 1 "max_pages" 1} nil)
                         ["__vis_page__" "text"]))))
  (it "rejects a bad window before it lists files"
      (letfn [(message [opts]
                (try (render/ls-reply (fn [_]
                                        (throw (AssertionError. "Unexpected walk.")))
                                      "d"
                                      opts
                                      nil)
                     (catch clojure.lang.ExceptionInfo e (ex-message e))))]
        (expect (= "ls: limit must be an int >= 1 or None, got 0" (message {"limit" 0})))
        (expect (= "ls: limit must be an int >= 1 or None, got 'all'" (message {"limit" "all"})))
        (expect (= "ls: offset must be an int >= 0, got -1" (message {"offset" -1})))
        (expect (= "ls: offset must be an int >= 0, got True" (message {"offset" true})))
        (expect (= "ls: limit and offset require a text page, not as_paths=True"
                   (message {"as_paths" true "limit" nil}))))))

(defn- listing-error
  [opts]
  (try (render/ls-reply (fn [_]
                          (throw (AssertionError. "Unexpected walk.")))
                        "d"
                        opts
                        nil)
       (catch clojure.lang.ExceptionInfo e (ex-message e))))

(defn- listing-footer
  [paths]
  (last (str/split-lines (get-in (render/ls-reply list-rows paths {"limit" 1 "max_pages" 1} nil)
                                 ["__vis_page__" "text"]))))

(defdescribe
  listing-spelling
  (it
    "uses descriptor spelling for values, options and continuation hints"
    (let [spelling {"nil" "nil"
                    "true" "true"
                    "false" "false"
                    "quotes" ["\""]
                    "sequence_separator" " "
                    "map_separator" ", "
                    "pair_separator" " "
                    "option_name" ":%s"
                    "option_assignment" ":%s %s"
                    "ls_continue" "(vis/ls … {%s})"}]
      (binding [render/*spelling* spelling]
        (expect (= "ls: limit must be an int >= 1 or nil, got \"all\""
                   (listing-error {"limit" "all"})))
        (expect (= "ls: limit must be an int >= 1 or nil, got true" (listing-error {"limit" true})))
        (expect (= "ls: limit must be an int >= 1 or nil, got [nil true false \"x\"]"
                   (listing-error {"limit" [nil true false "x"]})))
        (expect (= "ls: offset must be an int >= 0, got nil" (listing-error {"offset" nil})))
        (expect (= "ls: offset must be an int >= 0, got false" (listing-error {"offset" false})))
        (expect (= "ls: offset must be an int >= 0, got {\"key\" false}"
                   (listing-error {"offset" {"key" false}})))
        (expect (= "ls: limit and offset require a text page, not :as_paths true"
                   (listing-error {"as_paths" true "limit" nil})))
        (expect
          (=
            "… stopped after 1 pages — more entries remain: (vis/ls … {:offset 1}), a higher :max_pages, or :limit nil."
            (listing-footer "d")))
        (expect
          (= "… stopped after 1 pages — more entries remain: a higher :max_pages, or :limit nil."
             (listing-footer ["d" "f"]))))))
  (it
    "keeps the default spelling"
    (expect (= "ls: limit must be an int >= 1 or None, got [None, True, False, 'x']"
               (listing-error {"limit" [nil true false "x"]})))
    (expect (= "ls: offset must be an int >= 0, got {'key': False}"
               (listing-error {"offset" {"key" false}})))
    (expect
      (=
        "… stopped after 1 pages — more entries remain: ls(…, offset=1), a higher max_pages, or limit=None."
        (listing-footer "d")))))

(defdescribe
  grep-reply-test
  (it
    "finds the cursor in the first line only"
    (let
      [text
       "grep 'defdescribe'  50 hits · 11 of 136 files  capped by limit, next \"offset\": 50\nfile:line"

       spec
       {"query" "defdescribe" "offset" 0}]

      (expect (= {"text" text
                  "next_offset" 50
                  "data" {}
                  "next" {"door" "page_next"
                          "replay"
                          {"tool" "grep" "args" [{"query" "defdescribe" "offset" 50}] "kwargs" {}}}
                  "all" {"door" "page_all" "replay" {"tool" "grep" "args" [spec] "kwargs" {}}}}
                 (get (render/grep-reply text spec) "__vis_page__"))))
    (let [text "grep 'defdescribe'  1 hit · 1 file\nfound next \"offset\": 50"]
      (expect (= {"text" text
                  "next_offset" nil
                  "next" nil
                  "data" {}
                  "all" {"door" "page_all"
                         "replay" {"tool" "grep" "args" [{"query" "defdescribe"}] "kwargs" {}}}}
                 (get (render/grep-reply text {"query" "defdescribe"}) "__vis_page__"))))))

(defdescribe
  grep-window-test
  (it "keeps the Python search headings and cap notice"
      (let [first
            "grep 'a'  1 hit · 1 of 3 files  capped by limit, next \"offset\": 1\na:1"

            second
            "grep 'a'  1 hit · 1 of 2 files  capped by limit, next \"offset\": 2\nb:1"

            last
            "grep 'a'  1 hit · 1 file\nc:1"

            calls
            (atom [])

            spec
            {"query" "a" "limit" 1}

            search
            (fn [spec]
              (let [offset (get spec "offset" 0)]
                (swap! calls conj offset)
                ([first second last] offset)))]

        (expect (= (str first
                        "\n" second
                        "\n… stopped after 2 pages — more hits remain: "
                        "grep({…, \"offset\": 2}), a higher max_pages, or a narrower search.")
                   (render/grep-window search spec {"max_pages" 2})))
        (expect (= [0 1] @calls))
        (reset! calls [])
        (expect (= (str second "\n" last)
                   (render/grep-window search (assoc spec "offset" 1) {"max_pages" nil})))
        (expect (= [1 2] @calls)))))

(defdescribe
  logs-reply-test
  (it "copies the cursor and read options for a forward page"
      (let [result
            {"out" "one\ntwo\n" "offset" 0 "next_offset" 8 "is_eof" false "is_running" true}

            handle
            {"id" "capture"}]

        (expect
          (= {"text" "one\ntwo\n"
              "next_offset" 8
              "data" (dissoc result "out")
              "next" {"door" "page_next"
                      "replay"
                      {"tool" "logs" "args" [handle] "kwargs" {"offset" 8 "lines" 2 "limit" 100}}}
              "all" {"door" "page_all"
                     "replay"
                     {"tool" "logs" "args" [handle] "kwargs" {"offset" 0 "lines" 2 "limit" 100}}}}
             (get (render/logs-reply result handle {"offset" 0 "lines" 2 "limit" 100})
                  "__vis_page__")))))
  (it "uses the window start for a backward page even when it reaches the end of the log"
      (let [result {"out" "two\n" "offset" 4 "next_offset" 8 "is_eof" true}]
        (expect
          (= {"text" "two\n"
              "next_offset" 4
              "data" (dissoc result "out")
              "next" {"door" "page_next"
                      "replay" {"tool" "logs" "args" ["capture"] "kwargs" {"lines" -1 "offset" 4}}}
              "all" {"door" "page_all"
                     "replay" {"tool" "logs" "args" ["capture"] "kwargs" {"lines" -1 "offset" 8}}}}
             (get (render/logs-reply result "capture" {"lines" -1 "offset" 8}) "__vis_page__")))))
  (it "ends the page walk at EOF or when the cursor is absent or stalled"
      (doseq [[fields opts] [[{"offset" 0 "next_offset" 4 "is_eof" true} {"offset" 0}]
                             [{"offset" 0} {"offset" 0}] [{"offset" 0 "next_offset" 0} {"offset" 1}]
                             [{"offset" 1 "next_offset" 0} {"offset" 0}]
                             [{"offset" 4} {"offset" 4 "lines" -1}]
                             [{"offset" 0} {"offset" 4 "lines" -1}] [{} {"offset" 4 "lines" -1}]]]
        (expect (= {"text" "one\n"
                    "next_offset" nil
                    "next" nil
                    "data" fields
                    "all" {"door" "page_all"
                           "replay" {"tool" "logs" "args" ["capture"] "kwargs" opts}}}
                   (get (render/logs-reply (assoc fields "out" "one\n") "capture" opts)
                        "__vis_page__"))))))

(defdescribe logs-window-test
             (it "keeps chunk whitespace and starts at the saved cursor"
                 (let [reads
                       (atom [])

                       read-log
                       (fn [handle {:strs [offset] :as opts}]
                         (swap! reads conj [handle opts])
                         (if (= offset 3)
                           {"out" "one\n" "offset" 3 "next_offset" 7 "is_eof" false}
                           {"out" "two\n" "offset" 7 "next_offset" 11 "is_eof" true}))]

                   (expect (= "one\ntwo\n"
                              (render/logs-window read-log "capture" {"offset" 3 "max_pages" 2})))
                   (expect (= [["capture" {"offset" 3}] ["capture" {"offset" 7}]] @reads)))))

(defdescribe
  attachment-reply-test
  (it "renders an image with its caption, dimensions, and size"
      (let [row {"filename" "dot.png"
                 "media_type" "image/png"
                 "size" 70
                 "display" ["/tmp/dot.png" 1 1]
                 "is_document" false}]
        (expect (= {"__vis_print__"
                    (str "````vis-image\n[Image: dot.png 1×1, 70 B] Scoped to studio: 89 matches\n"
                         "/tmp/dot.png\nimage/png\n1x1\n70 B\n````")
                    "value" (dissoc row "display" "is_document")}
                   (render/attachment-reply row nil {"label" "Scoped to studio: 89 matches"})))))
  (it "preserves the requested PDF name and normalizes its caption"
      (let [row {"filename" "report\r\nQ4.pdf"
                 "media_type" "application/pdf"
                 "size" 1536
                 "display" ["/tmp/report.pdf" 0 0]
                 "is_document" true}]
        (expect (= {"__vis_print__"
                    (str "````vis-doc\n[Document: report\r\nQ4.pdf PDF, 1.5 KB] End of year\n"
                         "/tmp/report.pdf\napplication/pdf\nreport\r\nQ4.pdf\n1.5 KB\n````")
                    "value" (dissoc row "display" "is_document")}
                   (render/attachment-reply row nil {"label" "End of\nyear"})))))
  (it "uses the five Python header lines and then the normalized CSV"
      (let [row {"filename" "data.csv" "media_type" "text/csv" "size" 12}]
        (expect
          (= {"__vis_print__"
              (str "````vis-table\n[Table: data.csv 2 rows × 2 cols, 12 B] fleet counts\n"
                   "data.csv\ntext/csv\n2x2\n12 B\na,b\n1,2\nx,3\n````")
              "value" row}
             (render/attachment-reply row (utf8 "a,b\n1,2\nx,3\n") {"label" "fleet counts"})))))
  (it "keeps the true counts and normalizes CSV without changing cell content"
      (let [text
            (str "name,n\n\"before\n````\nafter\",1\n"
                 (str/join (repeat 499 "x,2\n"))
                 "not shown,3,c\n")

            data
            (utf8 text)

            row
            {"filename" "long.csv" "media_type" "text/csv" "size" (alength data)}]

        (expect (= (str
                     "````vis-table\n[Table: long.csv 501 rows × 3 cols, 2.0 KB] first 500 rows\n"
                     "long.csv\ntext/csv\n3x501\n2.0 KB\nname,n,\n\"before\n````\nafter\",1,\n"
                     (str/join (repeat 499 "x,2,\n"))
                     "````")
                   (get (render/attachment-reply row data {}) "__vis_print__")))))
  (it "normalizes TSV without trimming cells or treating hash characters as comments"
      (let [row {"filename" "counts.tsv" "media_type" "text/tab-separated-values" "size" 17}]
        (expect (= (str "````vis-table\n[Table: counts.tsv 1 row × 2 cols, 17 B]\ncounts.tsv\n"
                        "text/tab-separated-values\n2x1\n17 B\n#n,count\n a , 2 \n````")
                   (get (render/attachment-reply row (utf8 "#n\tcount\r\n a \t 2 \r\n") {})
                        "__vis_print__")))))
  (it "uses Python CSV rules for open quotes, quote suffixes, and large fields"
      (let [row
            {"filename" "data.csv" "media_type" "text/csv" "size" 30}

            text
            #(get (render/attachment-reply row (utf8 %) {"label" "example"}) "__vis_print__")]

        (expect (str/includes? (text "header\n\"unterminated") "\nheader\nunterminated\n````"))
        (expect (str/includes? (text "a,b\n\"quoted\"suffix,2\n") "\na,b\nquotedsuffix,2\n````"))
        (expect (str/includes? (text "a,b\n\"has\rCR\",end\n") "\na,b\n\"has\rCR\",end\n````"))
        (expect (str/includes? (text "a,b\nfoo\u0000,2\n") "\na,b\nfoo\u0000,2\n````"))
        (expect (= "[Attached: data.csv] example" (text "a,b\nrow\rlone,3\n")))
        (expect (= "[Attached: data.csv] example"
                   (text (str "x\n" (apply str (repeat 131073 "a"))))))))
  (it "prints a label for an attachment without an inline preview"
      (let [row {"filename" "notes.txt" "media_type" "text/plain" "size" 11}]
        (expect (= {"__vis_print__" "[Attached: notes.txt] fleet counts" "value" row}
                   (render/attachment-reply row (utf8 "hello there") {"label" "fleet counts"})))
        (expect (= {"__vis_print__" nil "value" row}
                   (render/attachment-reply row (utf8 "hello there") {"label" ""})))))
  (it "uses the requested name for the preview without replacing the descriptor name"
      (let [row {"filename" nil "media_type" "text/plain" "size" 1}]
        (expect (= {"__vis_print__" "[Attached:  ] one line" "value" row}
                   (render/attachment-reply row (utf8 "x") {"filename" " " "label" "one  line"})))))
  (it "does not print an attachment for the model only"
      (let [row {"filename" "dot.png"
                 "media_type" "image/png"
                 "size" 70
                 "audience" "model"
                 "display" ["/tmp/dot.png" 1 1]
                 "is_document" false}]
        (expect (= {"__vis_print__" nil "value" (dissoc row "display" "is_document")}
                   (render/attachment-reply row nil {"label" "Model only"}))))))

(defdescribe
  attachment-reference-reply-test
  (it
    "prints where the file stays and uses the Python size and label format"
    (let [row
          {"filename" "geodata.txt" "path" "/work/geodata.txt" "size" 1572864 "label" "Raw data"}]
      (expect
        (= {"__vis_print__"
            "[Attached: geodata.txt] 1.5 MB kept on disk as a reference: /work/geodata.txt Raw data"
            "value" row}
           (render/attachment-reference-reply row))))))

(defdescribe
  page-window-counts
  (it
    "uses the same count rule for directory, search and log windows"
    (let [listing
          #(get-in (render/ls-reply list-rows "d" {"limit" 1 "max_pages" %} nil)
                   ["__vis_page__" "text"])

          search
          (fn [spec]
            (if (get spec "offset") "second" "first next \"offset\": 1"))

          grep
          #(render/grep-window search {"query" "x"} {"max_pages" %})

          read-log
          (fn [_ opts]
            (if (get opts "offset")
              {"out" "second\n" "offset" 1 "is_eof" true}
              {"out" "first\n" "offset" 0 "next_offset" 1}))

          logs
          #(render/logs-window read-log "capture" {"max_pages" %})]

      (expect (str/includes? (listing nil) "c.txt"))
      (expect (str/includes? (listing 1) "stopped after 1 pages"))
      (expect (str/ends-with? (grep nil) "\nsecond"))
      (expect (str/includes? (grep 1) "stopped after 1 pages"))
      (expect (= "first\nsecond\n" (logs nil)))
      (expect (= "first\n" (logs 1)))
      (doseq [window
              [listing grep logs]

              count
              [0 -3 0.5 "2" false]]

        (expect (= ["ValueError" "The page count must be positive."]
                   (try (window count)
                        (catch clojure.lang.ExceptionInfo e
                          [(:file/error-type (ex-data e)) (ex-message e)]))))))))
