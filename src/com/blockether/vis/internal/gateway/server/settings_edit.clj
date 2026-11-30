(ns com.blockether.vis.internal.gateway.server.settings-edit
  "Versioned configuration edits shared by the Companion and terminal UI.
   A batch belongs to one owner. Validation and revision checks precede one write."
  (:require [clojure.walk :as walk]
            [clojure.string :as str]
            [com.blockether.vis.contract.document :as document]
            [com.blockether.vis.internal.config.core :as config]
            [com.blockether.vis.internal.config.scoped :as scoped]
            [com.blockether.vis.internal.config.toggles :as toggles]
            [com.blockether.vis.internal.config.validation :as validation]
            [com.blockether.vis.internal.sandbox.scoped-policy :as policy]
            [com.blockether.vis.internal.util :as util]))

(def ^:private secret-key
  ;; Realized on first use, so each process gets its own key.
  (delay (util/random-bytes 32)))

(defn- digest-secrets
  "Replace the values of a secret row with a process-local HMAC.
   A revision then shows that a secret changed, but it cannot confirm a guessed value."
  [row]
  (if (:secret? row)
    (reduce (fn [row k]
              (cond-> row
                (string? (get row k))
                (update k #(util/bytes->hex (util/hmac-sha256 @secret-key (util/utf8 %))))))
            row
            [:value :own-value :inherited-value])
    row))

(defn rows-revision
  "Content revision for resolved rows. It includes ancestors and explicit values."
  [target toggles access]
  (util/sha256-hex (util/content-str
                     (walk/postwalk #(if (map? %) (into (sorted-map) %) %)
                                    {:target target
                                     :toggles (mapv digest-secrets toggles)
                                     :access access
                                     :agent (when (= "global" (:scope target)) (config/agent-name))
                                     :machine (when (= "global" (:scope target))
                                                (:saved (config/machine-name-state)))}))))

(defn revision
  "Resolve fresh rows to check the revision before a write."
  [db target]
  (rows-revision target (scoped/settings db target) (policy/settings db target)))

(defn- prepare-edit
  [target {:strs [id action value]}]
  (when-not (and (string? id) (#{"value" "inherit"} action))
    (throw (ex-info "Use an explicit value or inherit" {:status 400 :id id})))
  (cond (policy/setting? id)
        (let [{:keys [section key]} (first (filter #(= id (:id %)) policy/fields))]
          (when (and (= action "value") (nil? value))
            (throw (ex-info "Use inherit instead of null" {:status 400 :id id})))
          (when (and (= ["tools"] section) (sequential? value))
            (policy/check-tool-names! target value))
          {:id id :section section :name key :value (when (= action "value") value)})
        (= id "agent_name")
        (do (when-not (= "global" (:scope target))
              (throw (ex-info "Agent name belongs to the machine" {:status 400 :id id})))
            (when-let [{:keys [reason]} (config/agent-name-lock)]
              (throw (ex-info reason {:status 409 :type :setting-locked :id id})))
            (when (and (= action "value") (not (validation/valid? {"agent_name" value})))
              (throw (ex-info "Enter a name of 1–80 characters without control characters"
                              {:status 400 :id id})))
            {:id id :section [] :name id :value (when (= action "value") (str/trim value))})
        (= id "machine_name")
        (let [blank? (or (not= action "value") (and (string? value) (str/blank? value)))]
          (when-not (= "global" (:scope target))
            (throw (ex-info "Machine name belongs to the machine" {:status 400 :id id})))
          (when-not (or blank? (validation/machine-name? value))
            (throw (ex-info (str "Enter a name of 1–"
                                 validation/machine-name-max-length
                                 " characters without control characters")
                            {:status 400 :id id})))
          {:id id :section [] :name id :value (when-not blank? (str/trim value))})
        :else (let [spec
                    (toggles/target-toggle-spec (:root target) id)

                    chosen
                    (when (= action "value") (toggles/wire-value (:root target) id value))]

                (when-not (and spec (some #{(:scope target)} (:scopes spec)))
                  (throw (ex-info "Setting is not available in this scope" {:status 400 :id id})))
                (when-let [problem (or (when (and (= action "value") (= :object (:type spec)))
                                         (toggles/write-problem spec value))
                                       (when (and (= action "value") (nil? chosen))
                                         "Choose a valid setting value"))]
                  (throw (ex-info problem {:status 400 :id id})))
                {:id id :section ["toggles"] :name id :value (:value chosen)})))

(defn apply!
  "Validate and apply explicit edits with compare-and-swap. Failed batches write nothing.
   Returns the new revision and the failed change hooks and external writes as setting
   id -> message."
  [db target expected changes]
  (when-not (and (document/valid-json?
                   "gateway"
                   "settings_batch"
                   (cond-> {"scope" (:scope target) "revision" expected "changes" changes}
                     (:target-id target)
                     (assoc "target_id" (str (:target-id target)))))
                 (= (count changes) (count (distinct (map #(get % "id") changes)))))
    (throw (ex-info "Supply a revision and a valid batch of distinct setting edits" {:status 400})))
  (let [change-errors
        (scoped/edit-settings!
          db
          target
          (fn [current-db]
            (when-not (= expected (revision current-db target))
              (throw
                (ex-info
                  "Settings changed in another client. Review the latest values before applying."
                  {:status 409 :type :settings/conflict})))
            (let [prepared (mapv #(prepare-edit target %) changes)
                  access (filter #(policy/setting? (:id %)) prepared)
                  inherited
                  (into {} (map (juxt :id :inherited-value)) (policy/settings current-db target))
                  candidate (reduce (fn [raw {:keys [id section name value]}]
                                      (assoc-in raw
                                        (conj section name)
                                        (if (nil? value) (get inherited id) value)))
                                    (policy/effective-config current-db target)
                                    access)]

              (when (seq access)
                (try (policy/validate-candidate! target candidate)
                     (catch clojure.lang.ExceptionInfo e
                       (throw (ex-info (ex-message e)
                                       (assoc (ex-data e)
                                         :field-errors (into {}
                                                             (map #(vector (:id %) (ex-message e)))
                                                             access)))))))
              prepared)))]
    {:revision (revision db target) :change-errors change-errors}))
