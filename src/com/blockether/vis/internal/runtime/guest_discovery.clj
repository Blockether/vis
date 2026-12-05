(ns com.blockether.vis.internal.runtime.guest-discovery
  "Presentation of discovery results."
  (:require [clojure.string :as str]
            [com.blockether.vis.internal.docs.corpus :as doc-corpus]
            [com.blockether.vis.internal.extension.core :as extension]))

(defn apropos-reply
  "Keep the ranked rows as data and add the text that the guest can display."
  [rows]
  (let [lines (mapv (fn [{:strs [kind name body]}]
                      (str kind " " name " — " body))
                    rows)]
    {"value" rows
     "row_displays" lines
     "__vis_display__" (if (seq lines) (str/join "\n" lines) "apropos: no matches")}))

(defn- keywordize-facts
  "The guest's JSON-keyed facts map with keyword keys, and its `:names` as strings."
  [facts]
  (let [fields
        {"names" :names
         "docs" :docs
         "calls" :calls
         "sigs" :sigs
         "kinds" :kinds
         "keys" :keys
         "results" :results
         "def_docs" :def-docs
         "def_calls" :def-calls}

        known
        (into {}
              (keep (fn [[k v]]
                      (when-let [field (fields k)]
                        [field v])))
              facts)]

    (assoc known :names (mapv str (get known :names [])))))

(def ^:private unharvested-shim-page
  "What a door carries when the generated capability index never saw it — an
   extension declares its own shims, and only this repository's are harvested. It
   keeps the name searchable; `doc()` reads the live module instead of printing
   this."
  "sandbox shim capability")

(defn- sandbox-corpus
  "Merge what a SESSION can reach with the ordered document corpus. Live
   contracts win name collisions; documents retain corpus order.

   `facts` is what only the guest knows — its callable names, the registered
   `__vis_docs__`/`__vis_calls__`/`__vis_sigs__`/`__vis_kinds__`/`__vis_keys__`/`__vis_results__`
   tables and the gists of its own `def`s — gathered there and merged here, in
   ONE call. Documents are read LIVE on the call that asks, so a skill edited
   mid-session answers with what it says now."
  [{:keys [names docs calls sigs kinds keys results def-docs def-calls include-shims?]}]
  (let [document-entries
        (doc-corpus/entries)

        documents
        (into {} (map (juxt :name identity)) document-entries)

        shims
        (when include-shims? (try (extension/sandbox-shims) (catch Throwable _ nil)))

        shim-names
        (into #{}
              (comp (mapcat #(concat (:shim/imports %) (:shim/globals %)))
                    (filter string?)
                    (remove str/blank?))
              shims)

        shim-pages
        (reduce (fn [m shim]
                  (let [page (str (:shim/docs shim))]
                    (if (str/blank? page)
                      m
                      (reduce #(assoc %1 %2 page)
                              m
                              (filter string?
                                      (concat (:shim/imports shim) (:shim/globals shim)))))))
                {}
                shims)

        ordered-names
        (distinct (concat (remove doc-corpus/runtime-handle?
                                  (concat names (sort (map str (clojure.core/keys docs))) (sort shim-names)))
                          (map :name document-entries)))]

    (into
      []
      (map
        (fn [nm]
          (if (doc-corpus/runtime-handle? nm)
            (get documents nm)
            (let [document
                  (get documents nm)

                  options-line
                  (or (not-empty (str (get keys nm))) (:params document))

                  registered
                  (str (get docs nm ""))

                  own
                  (if (seq registered) registered (str (:text document)))

                  page
                  (str (get shim-pages nm ""))

                  whole
                  (if (and (seq page) (not (str/includes? own page)))
                    (str/join "\n\n" (remove str/blank? [own page]))
                    own)

                  text
                  (cond (seq whole) whole
                        ;; A door the generated apropos resources never saw
                        ;; — an extension declares its own — keeps its NAME
                        ;; searchable; `doc()` reads the live module.
                        (contains? shim-names nm) unharvested-shim-page
                        :else (str (get def-docs nm "")))

                  call
                  (or (not-empty (str (get calls nm)))
                      (not-empty (str (:call document)))
                      (when-let [sig (get sigs nm)]
                        (str nm sig))
                      (not-empty (str (get def-calls nm))))]

              (cond-> {:name nm
                       :text text
                       :kind (or (get kinds nm)
                                 (:kind document)
                                 (when (contains? shim-names nm) "module")
                                 (if (and (str/blank? (str (get docs nm ""))) (nil? document))
                                   "local"
                                   "tool"))}
                (seq (str call))
                (assoc :call call)

                (seq options-line)
                (assoc :params options-line)

                (seq (str (get results nm)))
                (assoc :result (str (get results nm))))))))
      ordered-names)))

(defn- apropos-visible
  "What `apropos` may answer from a corpus: the session's own `def`s — those are
   what `defs()` lists — and underscore-private names are left out."
  [es]
  (into [] (remove #(or (= "local" (str (:kind %))) (str/starts-with? (str (:name %)) "_"))) es))

(defn- apropos-rows
  "The rows `apropos(pattern)` prints: the visible corpus filtered by the pattern."
  [facts pattern]
  (mapv (fn [hit]
          {"name" (:name hit)
           "kind" (str (:kind hit "tool"))
           "body" (doc-corpus/body-text (:text hit))})
        (doc-corpus/search (apropos-visible (sandbox-corpus facts)) (str pattern))))

(defn- doc-text
  "Resolve the host corpus first. Use the supplied live prose only as a fallback."
  [facts target live]
  (let [es (sandbox-corpus facts)]
    (if (str/blank? (str target))
      (doc-corpus/index-text es)
      (let [wanted (doc-corpus/normalize-name target)
            listed (or (first (filter #(= (str target) (:name %)) es))
                       (first (filter #(= wanted (doc-corpus/normalize-name (:name %))) es)))
            ;; The resolver can supply an unlisted handle or the body of a prompt.
            hit (or (when (and (not (doc-corpus/runtime-handle? target))
                                 (or (nil? listed) (= "prompt" (str (:kind listed)))))
                      (doc-corpus/resolve-entry (or (:name listed) target)))
                    listed
                    (when-not (doc-corpus/runtime-handle? target)
                      (doc-corpus/runtime-alias-entry target)))]

        (if hit
          (let [page (doc-corpus/entry-text hit
                                            (when (and (not (doc-corpus/runtime-handle? (:name hit)))
                                                        (contains? (set (:names facts)) (str (:name hit))))
                                              "callable"))]
            (cond
              (and (= "local" (str (:kind hit))) (str/blank? (str (:text hit))))
              (str
                page
                "This session defined it and it carries no docstring, so there is "
                "nothing to print. `defs(\""
                (:name hit)
                "\")` returns its source; a "
                "docstring's first line becomes its `defs()` gist and the whole of it "
                "becomes this page. Session-local helpers are listed by `defs()`, not `apropos`.")
              (and (= "module" (str (:kind hit)))
                   (contains? #{"" unharvested-shim-page} (str (:text hit))))
              (if (str/blank? (str live)) page (str live))
              :else page))
          (if (str/blank? (str live))
            (doc-corpus/miss-text (apropos-visible es) target)
            (str live)))))))

(defn apropos
  "Find visible tools and documents by regex."
  [facts pattern include-shims?]
  (apropos-reply (apropos-rows (assoc (keywordize-facts facts) :include-shims? include-shims?)
                               pattern)))

(defn doc
  "Resolve help from current guest facts and the host corpus."
  [facts target {:strs [doc signature]} include-shims?]
  (let [text (when (seq doc) (if signature (str target signature "\n\n" doc) doc))]
    (doc-text (assoc (keywordize-facts facts) :include-shims? include-shims?) target text)))
