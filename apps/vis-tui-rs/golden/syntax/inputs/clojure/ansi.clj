  ;; come from `parse-codes`, which only ever yields non-nil Longs.
  (case (long code)
    7
    t/result-highlight-fg

    0
    base-fg

    30
    t/code-block-fg

    31
    t/code-syntax-string-fg

    32
    t/code-success-fg

    33
    t/warning-fg

    34
    t/code-syntax-number-fg

    35
    t/code-syntax-special-fg

    36
    t/code-syntax-keyword-fg

    37
    t/text-fg

    90
    t/code-syntax-comment-fg

    91
    t/code-error-fg

    92
    t/code-success-fg

    current-fg))

(defn- parse-codes
  [s]
  (into []
        (keep (fn [part]
                (try (Long/parseLong part) (catch NumberFormatException _ nil))))
        (str/split (or s "") #";")))

(defn- codes->fg
  [codes current-fg base-fg]
  ;; An empty SGR (`ESC[m`, canonically ESC[0m) is a full reset — git's own
