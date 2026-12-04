(ns com.blockether.vis.internal.foundation.shim-ls
  "Built-in sandbox SHIM: `ls` — the DIRECTORY listing available inside Python.

   Mapping a tree is the cheapest question there is and the one a model asks
   most, so `ls(dir)` runs inside the `py3` block already in flight.
   The host lists directories with the same ignore rules as the editing tools.
   It returns a text page or a flat path list. Older guests can still request the
   directory rows. Failures use the standard host-tool boundary.

   `:fs/access` is asked by `list-directories` itself, so an extension that hides
   a tree hides it from the listing exactly as it hides it from every read."
  (:require [charred.api :as json]
            [clojure.string :as str]
            [com.blockether.vis.internal.activity.event :as activity-event]
            [com.blockether.vis.internal.extension.core :as extension]
            [com.blockether.vis.internal.foundation.editing.core :as editing]
            [com.blockether.vis.internal.runtime.guest-access :as access]
            [com.blockether.vis.internal.runtime.guest-render :as guest-render])
  (:import [java.nio.file Files LinkOption Path]
           [java.nio.file.attribute BasicFileAttributes]))

(set! *warn-on-reflection* true)

(defn- pattern-label
  [pattern]
  (str "Pattern: "
       (activity-event/bounded-text (str/replace pattern #"[\p{Cntrl}\u2028\u2029]" " ") 160)))

(defn- listing-section
  [{:strs [path entries pattern]} mixed?]
  (let [all
        (rest (tree-seq #(seq (get % "children")) #(get % "children") {"children" entries}))

        rows
        (take 12 all)

        dirs
        (count (filter #(= "dir" (get % "type")) entries))

        files
        (- (count entries) dirs)]

    {"headline" (activity-event/bounded-text (str/replace path #"[\p{Cntrl}\u2028\u2029]" " ") 400)
     "summary" (str (cond (some? pattern) (str (pattern-label pattern) " · ")
                          mixed? "Unfiltered · ")
                    dirs
                    (if (some? pattern)
                      (str " shown " (if (= dirs 1) "directory" "directories") " · ")
                      " directories · ")
                    files
                    (if (some? pattern) (str " matching " (if (= files 1) "file" "files")) " files")
                    (when (> (count all) 12) (str " · showing 12 of " (count all) " entries")))
     "content" (if (seq rows)
                 [{"type" "table"
                   "columns" ["Name" "Kind" "Bytes"]
                   "rows" (mapv (fn [entry]
                                  (let [entry-path
                                        (str (get entry "path" (get entry "name")))

                                        name
                                        (if (.startsWith ^String entry-path (str path "/"))
                                          (subs entry-path (inc (count path)))
                                          entry-path)

                                        dir?
                                        (= "dir" (get entry "type"))]

                                    [(str (subs name 0 (min 64 (count name)))
                                          (when (> (count name) 64) "…")
                                          (when dir? "/")) (if dir? "Directory" "File")
                                     (if dir? "—" (str (get entry "size" 0)))]))
                                rows)
                   "paths" (mapv (fn [entry]
                                   (let [entry-path (str (get entry "path" ""))]
                                     (if (or (= "dir" (get entry "type"))
                                             (not (str/starts-with? entry-path "/")))
                                       ""
                                       entry-path)))
                                 rows)}]
                 [])}))

(def ^:private max-listing-sections 16)

(def ^:private max-listing-section-bytes 30000)

(defn- listing-sections
  "Share a bounded Activity budget so later directory counts remain visible."
  [listings mixed?]
  (let [requested
        (vec (take max-listing-sections listings))

        allowance
        (quot (long max-listing-section-bytes) (long (max 1 (count requested))))]

    (mapv (fn [listing]
            (let [section (listing-section listing mixed?)]
              (if (<= (activity-event/utf8-bytes (json/write-json-str section)) allowance)
                section
                (-> section
                    (assoc "content" [])
                    (update "summary"
                            #(activity-event/bounded-text (str % " · entries omitted from Activity")
                                                          512))))))
          requested)))

(defn- listing-presentation
  "One directory supplies the step header; batches keep distinct, spaced sections."
  [listings]
  (let [patterns
        (mapv #(get % "pattern") listings)

        mixed?
        (> (count (distinct patterns)) 1)

        pattern
        (first patterns)

        sections
        (listing-sections listings mixed?)

        n
        (count listings)

        total
        (reduce + 0 (map #(count (get % "entries")) listings))]

    (if (= n 1)
      (let [section (first sections)]
        (assoc section
          "headline" "Listed directory"
          "summary" (activity-event/bounded-text
                      (if (some? pattern)
                        (str (get section "summary") " · " (get section "headline"))
                        (str (get section "headline") " · " (get section "summary")))
                      512)))
      {"headline" (str "Listed " n " directories")
       "summary"
       (str (cond mixed? "Filters differ by directory · "
                  (some? pattern) (str (pattern-label pattern) " · "))
            total
            (if (some some? patterns) (str " shown " (if (= total 1) "entry" "entries")) " entries")
            (when (> n (count sections))
              (str " · showing " (count sections) " of " n " directories")))
       "content" []
       "sections" sections})))

(def ^:private ^"[Ljava.nio.file.LinkOption;" follow-links (make-array LinkOption 0))

(defn- target-key
  [^Path target]
  (when (Files/isDirectory target follow-links)
    (.fileKey ^BasicFileAttributes (Files/readAttributes target BasicFileAttributes
                                                       ^"[Ljava.nio.file.LinkOption;" follow-links))))

(defn- filter-visible-entries [env ^Path parent entries]
  (into []
        (keep (fn [{:strs [children] entry-name "name" :as entry}]
                (let [path (str (.resolve parent ^String entry-name))]
                  (when-let [^Path target
                             (try (:target (access/resolve-target! env path "file-read"))
                                  (catch clojure.lang.ExceptionInfo _ nil)
                                  (catch java.io.IOException _ nil))]
                    (cond-> entry
                      (some? children) (assoc "children" (filter-visible-entries env target children)))))))
        entries))

(defn- scoped-listing
  "Check the batch before reading it, and do not publish rows from an exchanged directory."
  [env args]
  (let [specs (or (get args "paths") (when-let [path (get args "path")] [path]))
        admit (fn [spec]
                (let [path (if (map? spec) (get spec "path") spec)]
                  (try
                    (when (and (string? path) (not (str/blank? path)))
                      (let [{:keys [target]} (access/resolve-target! env path "file-read")]
                        [target (target-key target)]))
                    (catch clojure.lang.ExceptionInfo e
                      (throw (ex-info (str "ls blocked: " (ex-message e))
                                      {:type :ext.foundation.editing/path-protected :path path} e))))))
        before (mapv admit specs)
        checked (mapv (fn [spec [target]]
                        (cond (nil? target) spec
                              (map? spec) (assoc spec "path" (str target))
                              :else (str target)))
                      specs before)
        rows (editing/list-directories env (assoc args "paths" checked))]
    (when-not (= before (mapv admit specs))
      (throw (ex-info "ls: a directory changed during the call."
                      {:type :ext.foundation.editing/path-protected})))
    (mapv (fn [row [target]]
            (if target (update row "entries" #(filter-visible-entries env target %)) row))
          rows before)))

(def listing-symbol
  {:ext.symbol/symbol 'ls
   :ext.symbol/tag :observation
   :ext.symbol/presenter :observation
   :ext.symbol/activity {:headline "List directories" :show-start false}
   :ext.symbol/inject-env? true
   :ext.symbol/on-error-fn (editing/tool-failure-on-error :ls :dir)
   :ext.symbol/fn
   (fn [env args]
     (let [rows
           (scoped-listing env args)

           shown
           (mapv (fn [row spec]
                   (assoc row
                     "pattern" (get (if (map? spec) spec {}) "pattern" (get args "pattern"))))
                 rows
                 (or (get args "paths") [(get args "path")]))]

       (extension/publish-activity! (listing-presentation shown))
       (extension/success {:result rows})))})

(defn- observed-listing
  [args]
  (extension/invoke-symbol-wrapper {:ext/name "foundation-shim-ls"}
                                   listing-symbol
                                   [args]
                                   extension/*current-environment*))

(defn- normalize-spec
  [env spec]
  (if (map? spec) (update spec "path" #(access/expand-home env %)) (access/expand-home env spec)))

(defn- check-options!
  [opts]
  (when (and (contains? opts "depth")
             (not (and (integer? (get opts "depth")) (<= 0 (get opts "depth") Long/MAX_VALUE))))
    (access/fail! "ValueError" "ls: depth must be a non-negative integer"))
  (doseq [flag
          ["is_hidden" "is_ignored" "as_paths" "hidden"]

          :let [value
                (get opts flag)]
          :when (and (contains? opts flag) (not (and (= flag "hidden") (nil? value))))]

    (when-not (boolean? value) (access/fail! "ValueError" (str "ls: " flag " must be a boolean")))))

(defn ls-reply!
  "Validate the portable request and list under live policy, without an inner JSON bridge."
  [env paths opts]
  (let [paths
        (if (nil? paths) "." paths)

        opts
        (dissoc opts "home" "path_roots")]

    (try (check-options! opts)
         (let [paths
               (if (vector? paths) (mapv #(normalize-spec env %) paths) (normalize-spec env paths))]
           (doseq [spec (if (vector? paths) paths [paths])
                   :when (map? spec)]

             (check-options! spec))
           (extension/with-context
             {:env env}
             (let [reply (guest-render/ls-reply observed-listing paths opts (access/home env))]
               (if (contains? opts "max_pages") (get-in reply ["__vis_page__" "text"]) reply))))
         (catch clojure.lang.ExceptionInfo e
           (let [kind (:file/error-type (ex-data e))]
             (if (or (= "ValueError" kind) (empty? (ex-data e)))
               {"error" (cond-> {"message" (ex-message e)}
                          kind
                          (assoc "kind" kind))}
               (throw e)))))))

(defn- ls-bridge-bindings
  []
  {"__vis_list_directories__" (fn list-directories [args-json]
                                (json/write-json-str (observed-listing (json/read-json
                                                                         (str args-json)))))
   "__vis_ls_page__" (fn ls-page [paths args kwargs]
                       (when (> (count args) 2)
                         (access/fail! "TypeError" "ls takes at most three positional arguments."))
                       (when-let [duplicate (some #(when (contains? kwargs %) %) (take (count args) ["depth" "is_hidden"]))]
                         (access/fail! "TypeError" (str "ls got multiple values for " duplicate ".")))
                       (ls-reply! extension/*current-environment* paths
                                  (merge (zipmap ["depth" "is_hidden"] args) kwargs)))})

(def vis-extension
  (extension/extension
    {:ext/name "foundation-shim-ls"
     :ext/description "Bind directory listing to Python."
     :ext/version "0.1.0"
     :ext/author "Blockether"
     :ext/owner "vis"
     :ext/license "Apache-2.0"
     :ext/kind "foundation"
     :ext/sandbox-shims [{:shim/name "ls"
                          :shim/globals ["ls"]
                          :shim/bindings ls-bridge-bindings
                          :shim/source "vis-host-python/ls.py"}]}))

(defn register! [] (extension/register-extension! vis-extension))
