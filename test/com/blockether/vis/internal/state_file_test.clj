(ns com.blockether.vis.internal.state-file-test
  (:require [charred.api :as json]
            [clojure.java.io :as io]
            [com.blockether.vis.contract.document :as document]
            [com.blockether.vis.internal.foundation.mcp.oauth :as oauth]
            [com.blockether.vis.internal.gateway.discovery :as discovery]
            [com.blockether.vis.internal.gateway.push :as push]
            [com.blockether.vis.internal.gateway.relay :as relay]
            [com.blockether.vis.internal.paths :as paths]
            [com.blockether.vis.internal.provider.vendor.openrouter :as openrouter]
            [com.blockether.vis.internal.python.runtime :as runtime]
            [com.blockether.vis.internal.speech.voices :as voices]
            [com.blockether.vis.internal.state-migration :as state-migration]
            [lazytest.core :as lt :refer [defdescribe expect it]])
  (:import [java.io File]
           [java.nio.file Files LinkOption]
           [java.nio.file.attribute FileAttribute PosixFilePermissions]))

(def ^:dynamic *store* nil)

(lt/set-ns-context! [(lt/around-each
                       [run]
                       (let [dir (.toFile (Files/createTempDirectory "vis-state-test"
                                                                     (make-array FileAttribute 0)))]
                         (try (binding [*store* dir]
                                (run))
                              (finally (run! #(.delete ^File %) (reverse (file-seq dir)))))))])

(defn- migrate-test-store!
  []
  (state-migration/migrate!
    {:home *store* :push-home *store* :voices-dir *store* :python-root *store*}))

(defn- checked-json
  "Read the file and test the actual JSON without Clojure key conversion."
  [definition file]
  (let [value (json/read-json (slurp file :encoding "UTF-8"))]
    (expect (document/valid-json? "state" definition value) definition)
    value))

(defn- mode
  [^File file]
  (PosixFilePermissions/toString (Files/getPosixFilePermissions (.toPath file)
                                                                (make-array LinkOption 0))))

(defdescribe
  gateway-files-test
  (it "migrates the APNs and relay settings and preserves the file mode"
      (let [apns
            (io/file *store* "apns" "apns.edn")

            relay
            (io/file *store* "relay.edn")]

        (io/make-parents apns)
        (spit apns "{:team-id \"TESTTEAM\" :environment :sandbox}")
        (spit relay "{:url \"https://relay.example.test\"}")
        (Files/setPosixFilePermissions (.toPath relay)
                                       (PosixFilePermissions/fromString "rw-r-----"))
        (migrate-test-store!)
        (with-redefs-fn {#'push/vis-home (constantly *store*) #'relay/vis-home (constantly *store*)}
          (fn []
            (expect (= {:team-id "TESTTEAM" :environment "sandbox"} (#'push/side-config)))
            (expect (= {:url "https://relay.example.test"} (#'relay/side-config)))
            (expect (= "sandbox"
                       (get (checked-json "apns" (io/file *store* "apns" "apns.json"))
                            "environment")))
            (let [file (io/file *store* "relay.json")]
              (expect (= "rw-r-----" (mode file)))
              (checked-json "relay" file)
              (spit relay "{:url \"https://stale.example.test\"}")
              (migrate-test-store!)
              (expect (not (.exists relay)))
              (expect (= "https://relay.example.test" (:url (#'relay/side-config)))))))))
  (it "migrates device IDs without changing their spelling and writes owner-only JSON"
      (let [legacy
            (io/file *store* "devices.edn")

            file
            (io/file *store* "devices.json")

            id
            "example/device+_token:1"

            device
            {:id id :token id :platform :ios :environment :sandbox :registered-at 1 :last-seen 2}]

        (spit legacy (pr-str {id device}))
        (migrate-test-store!)
        (with-redefs [push/devices-file (constantly file)]
          (expect (= {id (assoc device
                           :platform "ios"
                           :environment "sandbox")}
                     (#'push/read-devices)))
          (expect (= "ios" (get-in (checked-json "devices" file) [id "platform"])))
          (expect (= "rw-------" (mode file)))
          (expect (not (.exists legacy)))
          (#'push/write-devices! {})
          (expect (= {} (#'push/read-devices))))))
  (it "migrates a registry and its startup record and never reads them after delete"
      (let [dir (io/file *store* "gateway" "registry")]
        (.mkdirs dir)
        (with-redefs [discovery/registry-dir (constantly dir)]
          (let [db (str (io/file *store* "vis.db"))
                key (discovery/registry-key db)
                pid (discovery/current-pid)
                entry {:pid pid :db db :port 8000 :secret "test-placeholder" :created-at 5}
                registry (io/file dir (str key ".edn"))
                boot (io/file dir (str key ".boot.edn"))]

            (spit registry (pr-str entry))
            (spit boot (pr-str {:pid pid :started-at (#'discovery/pid-start-ms pid)}))
            (migrate-test-store!)
            (expect (= entry (discovery/read-registry db)))
            (expect (= pid (:pid (#'discovery/boot-owner db))))
            (expect (discovery/delete-registry! db))
            (expect (nil? (discovery/read-registry db)))
            (expect (not (.exists registry)))
            (expect (not (.exists boot)))
            (checked-json "gateway_boot" (io/file dir (str key ".boot.json")))
            (#'discovery/record-boot! db pid)
            (checked-json "gateway_boot" (io/file dir (str key ".boot.json")))
            (expect (= entry (discovery/write-registry! db entry)))
            (checked-json "gateway_registry" (discovery/registry-file db))
            (expect (nil? (#'discovery/boot-owner db)))
            (expect (not (.exists boot))))))))

(defdescribe migration-failure-test
             (it "does not remove an invalid old value when the destination is invalid"
                 (let [old
                       (io/file *store* "relay.edn")

                       file
                       (io/file *store* "relay.json")]

                   (spit old "{:url 42}")
                   (spit file "null")
                   (expect (= :vis/state-migration-failed
                              (try (migrate-test-store!)
                                   (catch clojure.lang.ExceptionInfo e (:type (ex-data e))))))
                   (expect (= "{:url 42}" (slurp old)))
                   (expect (= "null" (slurp file)))))
             (it "replaces a JSON object that does not satisfy the credential schema"
                 (let [dir
                       (io/file *store* "mcp-tokens")

                       old
                       (io/file dir "example.edn")

                       file
                       (io/file dir "example.json")]

                   (.mkdirs dir)
                   (spit old (pr-str {:token "test-old"}))
                   (spit file "{}")
                   (migrate-test-store!)
                   (expect (= {"token" "test-old"} (checked-json "mcp_tokens" file)))
                   (expect (= "rw-------" (mode file)))
                   (expect (not (.exists old)))))
             (it "replaces malformed JSON with a valid legacy value"
                 (let [old
                       (io/file *store* "relay.edn")

                       file
                       (io/file *store* "relay.json")]

                   (doseq [malformed ["{" "{\"url\": \"https://new.example.test\"} {}"]]
                     (spit old (pr-str {:url "https://example.test/relay"}))
                     (spit file malformed)
                     (migrate-test-store!)
                     (expect (= {"url" "https://example.test/relay"} (checked-json "relay" file)))
                     (expect (not (.exists old))))))
             (it "keeps valid JSON credentials and makes the file owner-only before deleting EDN"
                 (let [dir
                       (io/file *store* "mcp-tokens")

                       old
                       (io/file dir "example.client-secret.edn")

                       file
                       (io/file dir "example.client-secret.json")]

                   (.mkdirs dir)
                   (spit old (pr-str {:client-secret "test-old"}))
                   (spit file "{\"client_secret\":\"test-new\"}")
                   (Files/setPosixFilePermissions (.toPath file)
                                                  (PosixFilePermissions/fromString "rw-r--r--"))
                   (migrate-test-store!)
                   (expect (= {"client_secret" "test-new"} (checked-json "mcp_client_secret" file)))
                   (expect (= "rw-------" (mode file)))
                   (expect (not (.exists old))))))

(defdescribe
  oauth-files-test
  (it
    "migrates, rewrites, and deletes MCP credentials in both names"
    (with-redefs [paths/vis-home (constantly (str *store*))]
      (let [dir (io/file *store* "mcp-tokens")
            legacy-token (io/file dir "example.edn")
            legacy-secret (io/file dir "example.client-secret.edn")
            token (io/file dir "example.json")
            secret (io/file dir "example.client-secret.json")
            creds {:token "test-token"
                   :token-type "DPoP"
                   :grant :client_credentials
                   :refresh-token "test-refresh"
                   :expires-at-ms nil
                   :saved-at-ms 1
                   :dpop {:private-key "test-key"
                          :jwk {"kty" "EC" "crv" "P-256" "x" "test-x" "y" "test-y"}}}
            expected (assoc creds :grant "client_credentials")]

        (.mkdirs dir)
        (spit legacy-token (pr-str creds))
        (spit legacy-secret (pr-str {:client-secret "test-secret"}))
        (migrate-test-store!)
        (expect (= expected (#'oauth/read-tokens "example")))
        (expect (= "test-secret" (#'oauth/stored-client-secret "example")))
        (expect (not (.exists legacy-token)))
        (expect (not (.exists legacy-secret)))
        (expect (= "rw-------" (mode token) (mode secret)))
        (checked-json "mcp_tokens" token)
        (checked-json "mcp_client_secret" secret)
        (#'oauth/write-tokens! "example" expected)
        (oauth/save-client-secret! "example" "other-test-secret")
        (expect (= expected (#'oauth/read-tokens "example")))
        (expect (= "other-test-secret" (#'oauth/stored-client-secret "example")))
        (oauth/forget! "example")
        (expect (oauth/delete-client-secret! "example"))
        (expect (nil? (#'oauth/read-tokens "example")))
        (expect (nil? (#'oauth/stored-client-secret "example")))))))

(defdescribe
  voice-file-test
  (it "keeps metadata from a legacy voice when it is edited and removes both files when forgotten"
      (let [old
            (io/file *store* "sample.edn")

            clip
            (io/file *store* "sample.wav")

            file
            (io/file *store* "sample.json")]

        (spit old (pr-str {:id "sample" :label "Old" :language "en-US"}))
        (spit clip "placeholder")
        (migrate-test-store!)
        (with-redefs [voices/voices-dir (constantly (str *store*))]
          (expect (= "Old" (:label (voices/imported-voice "sample"))))
          (expect (= "Old" (get (checked-json "voice" file) "label")))
          (expect (not (.exists old)))
          (voices/update! "sample" {:voice-name "New"})
          (expect (= "en-US" (:language (voices/imported-voice "sample"))))
          (expect (= "New" (get (checked-json "voice" file) "label")))
          (expect (voices/forget! "sample"))
          (expect (not (.exists old)))
          (expect (not (.exists file)))))))

(defdescribe
  cache-files-test
  (it "ignores the old OpenRouter cache"
      (let [legacy (io/file *store* "cache" "openrouter" "models.edn")]
        (io/make-parents legacy)
        (spit legacy (pr-str {"example/model" {:context 100}}))
        (with-redefs [paths/vis-home (constantly (str *store*))]
          (expect (nil? (#'openrouter/saved-catalog))))
        (migrate-test-store!)
        (expect (not (.exists legacy)))))
  (it
    "migrates Python state and rebuilds the prepared stamp as JSON"
    (let [digest
          (apply str (repeat 64 "a"))

          inputs
          [[["/tmp/python" 1 "mtime" nil "ctime"] nil] digest]

          build-dir
          (io/file *store* "build-identities")

          decision-dir
          (io/file *store* "shared-decisions")

          build
          (io/file build-dir (str digest ".json"))

          shared
          (io/file decision-dir (str digest ".json"))

          env
          (io/file *store* "env")

          packages
          (io/file env "site-packages")

          stamp
          (io/file env ".vis-prepared.json")]

      (.mkdirs build-dir)
      (.mkdirs decision-dir)
      (spit (io/file build-dir (str digest ".edn")) (pr-str inputs))
      (spit (io/file decision-dir (str digest ".edn")) (pr-str digest))
      (migrate-test-store!)
      (expect (= inputs (#'runtime/read-state build)))
      (expect (= digest (#'runtime/read-state shared)))
      (#'runtime/write-state! build inputs)
      (#'runtime/write-state! shared digest)
      (expect (= inputs (checked-json "python_build_identity" build)))
      (expect (= digest (checked-json "python_shared_decision" shared)))
      (.mkdirs packages)
      (spit (io/file env ".vis-prepared.edn")
            (pr-str {:inputs digest :packages (.getCanonicalPath packages) :selection nil}))
      (with-redefs-fn {#'runtime/automatic-environment (constantly "env")
                       #'runtime/prepared-inputs (constantly digest)
                       #'runtime/sdk-lock? (constantly false)}
        (fn []
          (expect (nil? (#'runtime/stamped-packages *store*)))
          (#'runtime/stamp-prepared! *store* packages nil)
          (expect (not (.exists (io/file env ".vis-prepared.edn"))))
          (checked-json "python_prepared" stamp)
          (expect (= (.getCanonicalFile packages) (#'runtime/stamped-packages *store*))))))))
