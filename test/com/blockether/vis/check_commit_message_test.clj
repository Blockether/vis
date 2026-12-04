(ns com.blockether.vis.check-commit-message-test
  (:require [clojure.java.shell :as shell]
            [clojure.string :as str]
            [lazytest.core :refer [defdescribe expect it]]))

(def ^:private subject "fix(gateway): keep one request door")
(def ^:private session-trailer "Vis-Session: 6a426d45-ff28-4733-a305-adf6d2fb75a6")

(defn- check-message [message]
  (shell/sh "bin/check-commit-message" :in message))

(defn- message [title & trailers]
  (str title "\n\n" (str/join "\n" trailers) "\n"))

(defdescribe check-commit-message-test
  (it "accepts one bare UUID in the Git trailer block"
      (doseq [text [(message subject session-trailer)
                    (str subject "\n\nExplain the change.\n\nSigned-off-by: Example <example@example.invalid>\n"
                         session-trailer "\n")
                    (message (str "fix(tui): " (apply str (repeat 61 "x"))) session-trailer)]]
        (let [{:keys [exit err]} (check-message text)]
          (expect (= 0 exit) err))))
  (it "rejects malformed or long subjects"
      (doseq [title ["Fix gateway" "fix: missing scope" "fix(): empty scope" "fix(tui):  extra space"
                     "fix(tui):" "Merge branch 'not-a-merge'"
                     (str "fix(tui): " (apply str (repeat 62 "x")))]]
        (let [{:keys [exit err]} (check-message (message title session-trailer))]
          (expect (= 1 exit) title)
          (expect (str/includes? err "type(scope): summary") title))))
  (it "rejects missing, duplicate, or malformed trailers"
      (doseq [[label text] [["missing" (message subject "Not a trailer.")]
                            ["body only" (str (message subject session-trailer) "\nMore body text.\n")]
                            ["duplicate" (message subject session-trailer session-trailer)]
                            ["mixed case duplicate" (message subject session-trailer (str/lower-case session-trailer))]
                            ["wrong key case" (message subject (str/lower-case session-trailer))]
                            ["wrapped" (message subject "Vis-Session: <6a426d45-ff28-4733-a305-adf6d2fb75a6>")]
                            ["too short" (message subject "Vis-Session: 6a426d45")]
                            ["continued" (message subject session-trailer " trailing text")]]]
        (let [{:keys [exit err]} (check-message text)]
          (expect (= 1 exit) label)
          (expect (str/includes? err "bare UUID") label))))
  (it "exempts autosquash messages and standard reverts, not lookalike subjects"
      (doseq [text [(str "fixup! " subject "\n")
                    (str "squash! " subject "\n")
                    (message (str "Revert \"" subject "\"")
                             "This reverts commit e0f12d4a9c34edbfdcaa67c4ffd16e661c7b13cd.")]]
        (let [{:keys [exit err]} (check-message text)]
          (expect (= 0 exit) err)))
      (expect (= 1 (:exit (check-message (str "Revert \"" subject "\"\n")))))
      (expect (= 1 (:exit (check-message "fixup!\n"))))))
