(ns com.blockether.vis.internal.runtime.packages-test
  (:require [babashka.fs :as fs]
            [charred.api :as json]
            [clojure.java.io :as io]
            [com.blockether.vis.contract.document :as document]
            [com.blockether.vis.internal.commandline :as commandline]
            [com.blockether.vis.internal.runtime.cli :as cli]
            [clojure.string :as str]
            [com.blockether.vis.contract.wire :as wire]
            [com.blockether.vis.internal.config.core :as config]
            [com.blockether.vis.internal.paths :as paths]
            [com.blockether.vis.internal.runtime.packages :as packages]
            [com.blockether.vis.internal.sandbox.gateway :as sandbox]
            [com.blockether.vis.internal.sandbox.package-process :as package-process]
            [com.blockether.vis.internal.runtime.toy-fixture :as toy]
            [lazytest.core :refer [around-each defdescribe expect it set-ns-context!]])
  (:import (com.sun.net.httpserver HttpExchange HttpHandler HttpServer)
           (java.io ByteArrayInputStream ByteArrayOutputStream)
           (java.lang ProcessHandle)
           (java.net InetSocketAddress)
           (java.nio.charset StandardCharsets)
           (java.util UUID)
           (java.nio.file Files OpenOption Path)
           (java.nio.file.attribute FileAttribute)))

(set! *warn-on-reflection* true)

(def ^:dynamic ^:private *root* nil)

(def ^:private ^String descriptor-name "vis-runtime.json")

(def ^:private manifest
  {"descriptor_version" 1
   "id" "toy"
   "version" "1.0.0"
   "display_name" "Toy"
   "language" "example"
   "protocol_version" 1
   "roles" ["extension"]
   "commands" {"package" ["${runtime_dir}/run" "${package_dir}"]
               "extension" ["run" "${control_socket}"]}})

(def ^:private script
  "#!/bin/sh
IFS= read -r request || exit 5
if IFS= read -r extra; then exit 6; fi
case \"$2\" in
  echo) printf '{\"ok\":true,\"request\":%s}\\n' \"$request\" ;;
  refuse) printf '{\"ok\":false,\"error\":{\"code\":\"refused\",\"message\":\"Change the request.\"}}\\n'; exit 2 ;;
  garbage) printf 'not JSON' ;;
  extra) printf '{\"ok\":true} {\"extra\":true}' ;;
  large) while :; do printf '%064d' 0; done ;;
  stderr) i=0; while [ \"$i\" -lt 4096 ]; do printf '%064d' 0 >&2; i=$((i + 1)); done; printf '{\"ok\":true}' ;;
  deadline) printf '%s\\n' \"$$\" > \"$1/pid\"; while :; do :; done ;;
  connect)
    port=${request##*:}; port=${port%?}
    target=\"http://127.0.0.1:$port/\"
    direct=false; proxied=false; ca=false
    if curl --disable --noproxy '*' -fs --max-time 2 \"$target\" >/dev/null; then direct=true; fi
    if [ -n \"$http_proxy\" ] && curl --disable --proxy \"$http_proxy\" -fs --max-time 3 \"$target\" >/dev/null; then proxied=true; fi
    if [ -r \"$SSL_CERT_FILE\" ]; then ca=true; fi
    printf '{\"ok\":true,\"direct\":%s,\"proxy\":%s,\"ca\":%s}' \"$direct\" \"$proxied\" \"$ca\" ;;
  environment)
    printf '{\"ok\":true,\"requested\":\"%s\",\"other\":\"%s\",\"secret\":\"%s\",\"blocked\":\"%s\",\"startup\":\"%s\"}' \"$EXAMPLE_MODE\" \"$EXAMPLE_OTHER\" \"$EXAMPLE_API_KEY\" \"$NODE_OPTIONS\" \"$BASH_ENV\" ;;
  environment-read)
    if [ -z \"$EXAMPLE_HOME\" ]; then printf '{\"ok\":true,\"value\":null}'; exit 0; fi
    IFS= read -r value < \"$EXAMPLE_HOME/value\" || exit 11
    if (printf forbidden > \"$EXAMPLE_HOME/value\") 2>/dev/null; then exit 12; fi
    printf '{\"ok\":true,\"value\":\"%s\"}' \"$value\" ;;
  policy)
    if (printf forbidden > \"./protected\") 2>/dev/null; then exit 7; fi
    if (printf forbidden > \"$1/../input/value\") 2>/dev/null; then exit 8; fi
    IFS= read -r value < \"$1/../input/value\" || exit 9
    printf '%s' \"$value\" > \"$1/output\" || exit 10
    printf '{\"ok\":true}' ;;
  *) exit 9 ;;
esac
")

(set-ns-context! [(around-each [run]
                               (let [root (fs/create-temp-dir {:prefix "vis-packages-test-"})]
                                 (try (binding [*root* root]
                                        (with-bindings {#'packages/*registry* (atom {})} (run)))
                                      (finally (fs/delete-tree root)))))])

(defn- write!
  [^Path dir ^String name value]
  (spit (.toFile (.resolve dir name)) value :encoding "UTF-8"))

(defn- fixture!
  ^Path [^String name value]
  (let [^Path dir (fs/create-dirs (.resolve ^Path *root* name))]
    (write! dir descriptor-name (wire/json-str value))
    (write! dir "run" script)
    (.setExecutable (.toFile (.resolve dir "run")) true)
    dir))

(defn- refusal [run] (try (run) nil (catch clojure.lang.ExceptionInfo e e)))

(defn- user-error?
  [run message]
  (let [error (refusal run)]
    (and (:vis/user-error (ex-data error)) (str/includes? (ex-message error) message))))

(defn- cli-fixture!
  [grants]
  (let [value
        (assoc manifest "cli" {"operation" "args" "help" "Print terminal facts." "grants" grants})

        dir
        (fixture! "home/runtimes/toy/1.0.0" value)]

    (write!
      dir
      "run"
      "#!/bin/sh
printf '%s|%s\n' \"$3\" \"$4\"
printf 'warning\n' >&2
if [ -t 0 ]; then printf 'tty\n'; fi
if IFS= read -r line; then printf 'input:%s\n' \"$line\"; fi
if [ -r original ]; then printf 'cwd\n'; fi
if (printf x > changed) 2>/dev/null && [ -r original ]; then printf 'write\n'; fi
printf 'env:%s:%s\n' \"$EXAMPLE_MODE\" \"$EXAMPLE_API_KEY\"
if [ -n \"$VIS_CLI_SHARED_CACHE\" ]; then
  if [ -e \"$VIS_CLI_SHARED_CACHE/data\" ]; then printf 'cache reused\n'; fi
  printf data > \"$VIS_CLI_SHARED_CACHE/data\"
fi
exit 17
")
    (first (packages/discover! (fs/path *root* "home/runtimes")))))

(defn- run-cli
  [descriptor options]
  (let [stdout
        (ByteArrayOutputStream.)

        stderr
        (ByteArrayOutputStream.)

        exit
        (packages/cli! descriptor ["a b" "--literal"] stdout stderr options)]

    [exit (.toString stdout StandardCharsets/UTF_8) (.toString stderr StandardCharsets/UTF_8)]))

(defdescribe
  cli-grants-test
  (it "ties approval to the verified digest and only passes approved stdin, cwd and environment"
      {:skip (when (fs/windows?) "The Windows jail does not grant host directories.")}
      (let [home
            (str (fs/path *root* "home"))

            cwd
            (fs/create-dirs (fs/path *root* "work"))

            grants
            {"stdin" true
             "cwd" "read"
             "shared_dirs" ["cache"]
             "env" ["EXAMPLE_MODE" "EXAMPLE_API_KEY"]}

            options
            #(hash-map :cwd cwd
                       :stdin (ByteArrayInputStream. (.getBytes "text\n" StandardCharsets/UTF_8)))]

        (write! cwd "original" "original")
        (with-redefs [paths/vis-home
                      (constantly home)

                      packages/host-env
                      (constantly "value")]

          (let [descriptor
                (cli-fixture! grants)

                digest
                (:digest descriptor)]

            (expect (not (packages/cli-grants-approved? descriptor)))
            (expect (= [17 "a b|--literal\nenv::\n" "warning\n"] (run-cli descriptor (options))))
            (expect (not (fs/exists? (fs/path home "runtime-cli-data"))))
            (expect (user-error? #(packages/approve-cli-grants! descriptor "wrong") "Review"))
            (expect (packages/approve-cli-grants! descriptor digest))
            (expect (packages/approve-cli-grants! descriptor digest))
            (expect (= [17 "a b|--literal\ninput:text\ncwd\nenv:value:\n" "warning\n"]
                       (run-cli descriptor (options))))
            (expect (not (fs/exists? (fs/path cwd "changed"))))
            (expect (str/includes? (second (run-cli descriptor (options))) "cache reused"))
            (expect (user-error? #(run-cli descriptor (assoc (options) :cwd *root*)) "outside"))
            (write! (:runtime-dir descriptor) "extra" "changed")
            (expect (empty? (packages/discover! (fs/path home "runtimes"))))
            (expect (= :runtime-package-unavailable
                       (:type (ex-data (refusal #(packages/approve-cli-grants! descriptor
                                                                               digest))))))))))
  (it "shows the installed request and accepts only its exact digest"
      (let [messages
            (atom [])

            grants
            {"stdin" true "cwd" "none"}

            invoke
            (fn [& args]
              (cli/run! (into ["runtime"] args)))]

        (with-redefs [paths/vis-home
                      (constantly (str (fs/path *root* "home")))

                      commandline/stdout!
                      #(swap! messages conj %)]

          (let [descriptor (cli-fixture! grants)]
            (expect (= 0 (invoke "--review" "toy")))
            (let [review (json/read-json (first @messages))]
              (expect (document/valid? "runtime-package" "cli_review" review))
              (expect (= {"id" "toy"
                          "version" "1.0.0"
                          "grants" grants
                          "digest" (:digest descriptor)
                          "approved" false}
                         review))
              (expect (user-error? #(invoke "--approve" "toy" "wrong") "Review"))
              (expect (= 0 (invoke "--approve" "toy" (get review "digest"))))
              (expect (= 0 (invoke "--review" "toy")))
              (expect (true? (get (json/read-json (peek @messages)) "approved"))))))))
  (it "uses a PTY only for approved stdin, with terminal output merged"
      {:skip (when (fs/windows?) "Unix shell fixture.")}
      (let [descriptor
            (cli-fixture! {"stdin" true})

            options
            {:terminal {:rows 24 :columns 80}
             :stdin (ByteArrayInputStream. (.getBytes "text\n" StandardCharsets/UTF_8))}]

        (expect (not (str/includes? (second (run-cli descriptor options)) "tty")))
        (packages/approve-cli-grants! descriptor (:digest descriptor))
        (let [[exit out err] (run-cli descriptor options)]
          (expect (= 17 exit))
          (expect (str/includes? out "tty"))
          (expect (str/includes? out "input:text"))
          (expect (str/includes? out "warning"))
          (expect (= "" err))))))

(defdescribe
  descriptor-tests
  (it "refuses unknown platforms and contradictory command settings in the package store"
      (doseq [platforms [{"linux-unlisted" {"unavailable" ["tool"]}}
                         {"windows-x64" {"commands" {"package" ["run"]} "unavailable" ["tool"]}}]]
        (fixture! "bad-platform/toy/1.0.0" (assoc manifest "platforms" platforms))
        (expect (user-error? #(packages/discover! (fs/path *root* "bad-platform"))
                             "Correct vis-runtime.json"))
        (expect (nil? (packages/descriptor "toy")))))
  (it "rejects an unavailable tool without preparing the jail and leaves the worker command active"
      (let [token (#'packages/platform-token)
            dir (fixture! "no-tool" (assoc manifest
                                      "commands" {"package" ["not-in-this-package"]
                                                  "extension" ["run" "${control_socket}"]}
                                      "platforms" {token {"unavailable" ["tool"]}}))
            descriptor (packages/register! dir)
            error (with-redefs [package-process/prepare! (fn [& _] (throw (AssertionError. "Unexpected jail preparation")))]
                    (refusal #(packages/tool! "toy" :echo {} {})))]
        (expect (= {:type :runtime-unsupported-platform :operation "tool" :platform token}
                   (select-keys (ex-data error) [:type :operation :platform])))
        (expect (= [(str (fs/path (:runtime-dir descriptor) "run")) "socket"]
                   (packages/expand-command descriptor :extension {:control_socket "socket"})))))
  (it "reads a verified descriptor and uses the active platform override"
      (let [token
            (#'packages/platform-token)

            dir
            (fixture! "package"
                      (assoc manifest
                        "platforms" {token {"commands" {"package" ["run" "overridden"]}}}))

            descriptor
            (packages/read-descriptor! dir)]

        (expect (= "toy" (get descriptor "id")))
        (expect (= ["run" "overridden"] (get-in descriptor ["commands" "package"])))
        (expect (= ["run" "${control_socket}"] (get-in descriptor ["commands" "extension"])))))
  (it "requires a package tool for a CLI entry and refuses open network"
      (let [cli {"operation" "args" "help" "Print the arguments."}
            value (assoc toy/descriptor
                         "cli" cli
                         "platforms" {}
                         "commands" {"session" ["run"] "package" ["run"]})
            dir (fixture! "package" value)]
        (expect (= cli (get (packages/read-descriptor! dir) "cli")))
        (doseq [bad [(assoc-in value ["cli" "network"] "open")
                     (update value "commands" dissoc "package")
                     (assoc-in value ["cli" "operation"] "args\n")]]
          (write! dir descriptor-name (wire/json-str bad))
          (expect (user-error? #(packages/read-descriptor! dir) "Correct vis-runtime.json")))))
  (it "accepts a manifest with both prompts at their byte limit"
      (let [text (apply str (repeat 16384 "é"))
            value (-> toy/descriptor
                      (assoc "commands" {"session" ["run"]} "platforms" {})
                      (assoc-in ["session" "prompts"] {"core" text "capabilities" text}))
            dir (fixture! "package" value)]
        (expect (= (get value "session") (get (packages/read-descriptor! dir) "session")))
        (write! dir descriptor-name
                (wire/json-str (assoc-in value ["session" "prompts" "core"] (str text "a"))))
        (expect (user-error? #(packages/read-descriptor! dir) "Use at most 32768 UTF-8 bytes."))))
  (it "refuses a missing descriptor"
      (expect (user-error? #(packages/read-descriptor! *root*) "regular file")))
  (it "refuses a descriptor that is a link"
      {:skip (when (fs/windows?) "Creation of Windows symbolic links requires extra privileges.")}
      (let [dir
            (fixture! "package" manifest)

            target
            (.resolve dir descriptor-name)]

        (Files/createSymbolicLink (.resolve ^Path *root* descriptor-name)
                                  target
                                  (make-array FileAttribute 0))
        (expect (user-error? #(packages/read-descriptor! *root*) "not a link"))))
  (it "refuses too many bytes, invalid UTF-8, invalid JSON and an invalid descriptor"
      (let [dir
            (fixture! "package" manifest)

            entry
            (.resolve dir descriptor-name)]

        (write! dir descriptor-name (str "{}" (str/join (repeat (* 512 1024) " "))))
        (expect (user-error? #(packages/read-descriptor! dir) "512 KiB"))
        (with-open [stream (Files/newOutputStream entry (make-array OpenOption 0))]
          (.write stream (byte-array [123 34 120 34 58 34 -64 -128 34 125])))
        (expect (user-error? #(packages/read-descriptor! dir) "UTF-8 JSON object"))
        (doseq [text ["{\"missing\":" "{} {}" "{\"id\":\"toy\",\"id\":\"example\"}" "[]"]]
          (write! dir descriptor-name text)
          (expect (user-error? #(packages/read-descriptor! dir) "UTF-8 JSON object")))
        (write! dir descriptor-name (wire/json-str (assoc manifest "id" "-invalid")))
        (expect (user-error? #(packages/read-descriptor! dir) "Correct vis-runtime.json"))))
  (it "refuses a command outside the package"
      (fixture! "other" manifest)
      (let [dir (fixture! "package" (assoc-in manifest ["commands" "package"] ["../other/run"]))]
        (expect (user-error? #(packages/read-descriptor! dir) "inside the runtime package"))))
  (it "refuses a command reached through a link"
      {:skip (when (fs/windows?) "Creation of Windows symbolic links requires extra privileges.")}
      (let [other
            (fixture! "other" manifest)

            dir
            (fixture! "package" (assoc-in manifest ["commands" "package"] ["link/run"]))]

        (Files/createSymbolicLink (.resolve dir "link") other (make-array FileAttribute 0))
        (expect (user-error? #(packages/read-descriptor! dir) "without links"))))
  (it
    "expands the host placeholders in argv without reprocessing the supplied values"
    (let [value
          (assoc-in manifest
            ["commands" "extension"]
            ["${runtime_dir}/run" "--socket=${control_socket}" "${scratch_dir}" "${package_dir}"])

          dir
          (fixture! "package" value)

          {:keys [runtime-dir] :as descriptor}
          (packages/read-descriptor! dir)

          values
          {:control_socket "/socket with spaces" :scratch_dir "/scratch" :package_dir "${literal}"}]

      (expect (= [(str (.resolve ^Path runtime-dir "run")) "--socket=/socket with spaces" "/scratch"
                  "${literal}"]
                 (packages/expand-command descriptor :extension values)))
      (expect (user-error? #(packages/expand-command descriptor :extension {}) "Supply a value"))
      (write! dir
              descriptor-name
              (wire/json-str (assoc-in manifest ["commands" "extension"] ["run" "${unknown}"])))
      (expect (user-error? #(packages/read-descriptor! dir) "unknown command placeholder")))))

(defdescribe
  registry-tests
  (it "keeps one immutable binding per release and permits the same descriptor again"
      (let [dir
            (fixture! "package" manifest)

            v1
            (packages/register! dir)

            v2
            (packages/register! (fixture! "other" (assoc manifest "version" "2.0.0")))]

        (expect (= v1 (packages/register! dir)))
        (expect (= v1 (packages/descriptor "toy" "1.0.0" (:digest v1))))
        (expect (= [v2] (packages/descriptors)))
        (write! dir "run" "Changed bytes")
        (expect (user-error? #(packages/register! dir) "already registered"))
        (expect (= (:digest v1) (:digest (ex-data (refusal #(packages/verify! v1))))))))
  (it "uses stable path order and includes file permissions in the digest"
      {:skip (when (fs/windows?) "This case changes POSIX file permissions.")}
      (let [a
            (fixture! "a" manifest)

            b
            (fixture! "b" manifest)]

        (write! a "x" "x")
        (write! a "y" "y")
        (write! b "y" "y")
        (write! b "x" "x")
        (with-bindings {#'packages/*registry* (atom {})}
          (expect (= (:digest (#'packages/verify-descriptor! a)) (:digest (packages/register! b)))))
        (let [before (packages/register! a)]
          (fs/set-posix-file-permissions (.resolve a "x") "rwx------")
          (expect (= :runtime-package-unavailable
                     (:type (ex-data (refusal #(packages/verify! before)))))))))
  (it "reuses a verified digest until an entry changes, even with its old size and modification time"
      (let [root (fixture! "cached" manifest)
            file (.resolve root "data")]
        (write! root "data" "before")
        ;; Cache entries must predate the digest by more than one filesystem clock tick.
        (Thread/sleep 1100)
        (let [descriptor (packages/register! root)
              digest! @#'packages/digest!
              seen (atom 0)
              mtime (Files/getLastModifiedTime file (make-array java.nio.file.LinkOption 0))
              cache? (contains? #{"apfs" "ext4" "xfs" "btrfs"} (.type (Files/getFileStore root)))]
          (with-redefs-fn {#'packages/digest! (fn [root] (swap! seen inc) (digest! root))}
            (fn []
              (expect (= descriptor (packages/verify! descriptor)))
              (expect (= (if cache? 0 1) @seen))
              (reset! seen 0)
              (write! root "data" "change")
              (Files/setLastModifiedTime file mtime)
              (expect (= :runtime-package-unavailable
                         (:type (ex-data (refusal #(packages/verify! descriptor))))))
              (expect (= 1 @seen)))))))
  (it "refuses links outside the commands and descriptor"
      {:skip (when (fs/windows?) "Creation of Windows symbolic links requires extra privileges.")}
      (let [dir (fixture! "package" manifest)]
        (Files/createSymbolicLink (.resolve dir "link")
                                  (fixture! "outside" manifest)
                                  (make-array FileAttribute 0))
        (expect (user-error? #(packages/register! dir) "without links"))))
  (it "refuses a link in a browser asset path at package registration"
      {:skip (when (fs/windows?) "Creation of Windows symbolic links requires extra privileges.")}
      (let [value
            (-> (io/resource "vis-contract/fixtures/runtime-package.json")
                slurp
                json/read-json
                (get-in ["valid" "A browser-only runtime has no native argv" "value"]))

            dir
            (fixture! "browser-package" value)

            outside
            (fs/create-dirs (fs/path *root* "outside"))]
        (write! outside "worker.mjs" "export {};\n")
        (Files/createSymbolicLink (.resolve dir "browser") outside (make-array FileAttribute 0))
        (expect (user-error? #(packages/register! dir) "without links"))))
  (it "keeps a pinned release across discovery and prunes only unused older releases"
      (let [store
            (fs/create-dirs (fs/path *root* "store"))

            v1-dir
            (fixture! "store/toy/1.0.0" manifest)

            v2-dir
            (fixture! "store/toy/2.0.0" (assoc manifest "version" "2.0.0"))

            v3-dir
            (fixture! "store/toy/3.0.0" (assoc manifest "version" "3.0.0"))]

        (packages/discover! store)
        (let [v1 (#'packages/verify-descriptor! v1-dir)]
          (packages/pin! (packages/descriptor "toy" "1.0.0" (:digest v1)))
          (with-bindings {#'packages/*registry* (atom {})}
            (packages/discover! store)
            (expect (= 1 (packages/prune! store)))
            (expect (fs/exists? v1-dir))
            (expect (not (fs/exists? v2-dir)))
            (expect (fs/exists? v3-dir))
            (write! v1-dir "run" "Tampered bytes")
            (packages/discover! store)
            (expect (nil? (packages/descriptor "toy" "1.0.0" (:digest v1))))
            (expect (= "3.0.0" (get (packages/descriptor "toy") "version")))))))
  (it "discovers the newest release in the explicit store only"
      (let [^Path store (fs/create-dirs (.resolve ^Path *root* "store"))]
        (fixture! "elsewhere" (assoc manifest "id" "example"))
        (fixture! "store/toy/1.0.9" (assoc manifest "version" "1.0.9"))
        (fixture! "store/toy/1.0.10" (assoc manifest "version" "1.0.10"))
        (fs/create-dirs (.resolve store "toy/2.0.0"))
        (expect (= ["1.0.10"] (mapv #(get % "version") (packages/discover! store))))
        (expect (= "1.0.10" (get (packages/descriptor "toy") "version")))
        (expect (nil? (packages/descriptor "example")))))
  (it "does not register a package under a different directory ID"
      (let [^Path store (fs/create-dirs (.resolve ^Path *root* "store"))]
        (fixture! "store/example/1.0.0" manifest)
        (expect (user-error? #(packages/discover! store) "Match the id and version"))
        (expect (empty? (packages/descriptors)))))
  (it "refuses more than 64 IDs"
      (doseq [i (range 65)]
        (fs/create-dirs (.resolve ^Path *root* (str "example-" i))))
      (expect (user-error? #(packages/discover! *root*) "Remove extra entries"))))

(defn- with-tool
  [run]
  (let [dir
        (fixture! "package" manifest)

        ^Path output
        (fs/create-dirs (.resolve ^Path *root* "output"))

        options
        {:write [output] :placeholders {:package_dir output}}]

    (packages/register! dir)
    (run output
         (fn [operation request overrides]
           (packages/tool! "toy" operation request (merge options overrides))))))

(defn with-local-http-server
  "Run `f` with the port of a local HTTP server that answers 204."
  [f]
  (let [server (HttpServer/create (InetSocketAddress. "127.0.0.1" 0) 0)]
    (try (.createContext server
                         "/"
                         (reify
                           HttpHandler
                             (^void handle
                               [_ ^HttpExchange exchange]
                               (with-open [response exchange]
                                 (.sendResponseHeaders response 204 -1)))))
         (.start server)
         (f (.getPort (.getAddress server)))
         (finally (.stop server 0)))))

(defn- with-network-tool
  [f]
  (with-tool (fn [_ tool]
               (with-local-http-server (fn [port]
                                         (f #(tool :connect {"port" port} %)))))))

(def ^:private no-network {"ok" true "direct" false "proxy" false "ca" false})

(defdescribe
  cli-network-test
  {:skip (when (fs/windows?) "The Windows jail does not grant network access.")}
  (it
    "confines a CLI until approval, then applies the exact network mode"
    (with-local-http-server
      (fn [port]
        (doseq [[version mode] [["1.0.0" "proxy"] ["2.0.0" "direct"]]]
          (let [dir (fixture! (str "runtimes/toy/" version)
                              (assoc manifest
                                "version" version
                                "cli" {"operation" "args"
                                       "help" "Check the network."
                                       "grants" {"network" mode}}))]
            (write!
              dir
              "run"
              "#!/bin/sh
url=\"http://127.0.0.1:$3/\"
if /usr/bin/curl --disable --noproxy '*' -fs --max-time 2 \"$url\" >/dev/null 2>&1; then
  printf 'direct\n'
fi
if [ -n \"$http_proxy\" ] && /usr/bin/curl --disable --proxy \"$http_proxy\" -fs --max-time 3 \"$url\" >/dev/null 2>&1; then
  printf 'proxy\n'
fi
")
            (let [descriptor (do (packages/discover! (fs/path *root* "runtimes"))
                                 (packages/descriptor "toy"))
                  run (fn []
                        (let [stdout (ByteArrayOutputStream.)
                              stderr (ByteArrayOutputStream.)]

                          (expect (= 0 (packages/cli! descriptor [(str port)] stdout stderr)))
                          (.toString stdout StandardCharsets/UTF_8)))]

              (with-redefs [config/load-config-raw (constantly {"jail" {"enabled" true}})]
                (expect (= "" (run)))
                (packages/approve-cli-grants! descriptor (:digest descriptor))
                (expect (= (str mode "\n") (run)))))))))))

(defdescribe
  package-network
  {:skip (when (fs/windows?) "The Windows jail does not grant network access.")}
  (it "grants proxy-only egress and revokes the token after exit"
      (with-network-tool
        (fn [connect]
          (let [registered
                (atom [])

                register!
                sandbox/register-session!]

            (with-redefs [config/load-config-raw
                          (constantly {"jail" {"enabled" true}})

                          sandbox/register-session!
                          (fn [token policy]
                            (register! token policy)
                            (swap! registered conj token)
                            token)]

              (expect (= (assoc no-network
                           "proxy" true
                           "ca" true)
                         (connect {:network :proxy :trusted? true})))
              (expect (= 1 (count @registered)))
              (expect (not-any? sandbox/registered? @registered))
              (expect (= no-network (connect {:network :none :trusted? true})))
              (expect (= no-network (connect {:network :proxy})))
              (expect (= no-network (connect {:network :open})))
              (expect (= (assoc no-network "direct" true)
                         (connect {:network :open :trusted? true})))
              (expect (= 1 (count @registered))))))))
  (it "applies the host install policy to the proxy"
      (with-network-tool
        (fn [connect]
          (with-redefs [config/load-config-raw (constantly {"jail" {"enabled" true
                                                                    "network" {"denied_domains"
                                                                               ["127.0.0.1"]}}})]
            (expect (= (assoc no-network "ca" true) (connect {:network :proxy :trusted? true})))))))
  (it "requires a live scope for policy mode and does not widen its policy"
      (with-network-tool (fn [connect]
                           (let [token
                                 (str (UUID/randomUUID))

                                 opts
                                 {:network :policy :trusted? true :session-token token}]

                             (expect (user-error? #(connect opts)
                                                  "needs a live session network policy"))
                             (sandbox/register-session! token (constantly {:deny-all? true}))
                             (try (expect (= (assoc no-network "ca" true) (connect opts)))
                                  (expect (sandbox/registered? token))
                                  (finally (sandbox/unregister-session! token))))))))

(defdescribe
  portable-tool-tests
  (it "runs a package tool with read-only code and private writable scratch"
      (let [dir
            (fs/file *root* "portable")

            value
            (assoc manifest
              "commands" {"package" ["jre/bin/java" "-cp" "${runtime_dir}" "ToyWorker"
                                     "${runtime_dir}" "${scratch_dir}"]
                          "extension" ["jre/bin/java" "${control_socket}"]}
              "platforms" {"windows-x64" {"commands" {"package" ["ToyWorker.exe" "${runtime_dir}"
                                                                 "${scratch_dir}"]
                                                      "extension" ["ToyWorker.exe"
                                                                   "${control_socket}"]}}})]

        (toy/install! dir)
        (write! (fs/path dir) descriptor-name (wire/json-str value))
        (packages/register! dir)
        (expect (= {"ok" true "request" {"value" 42}} (packages/tool! "toy" :echo {"value" 42} {})))
        (expect (not (fs/exists? (fs/path dir "unexpected"))))
        (expect (not (fs/exists? (fs/path dir "scratch"))))
        (when (fs/windows?)
          (expect (user-error? #(packages/tool! "toy" :echo {} {:network :open :trusted? true})
                               "does not support network"))
          (expect (user-error? #(packages/tool! "toy" :echo {} {:write [*root*]})
                               "private copies instead of host path grants"))))))

(defdescribe
  tool-tests
  {:skip (when (fs/windows?) "These tools require a POSIX shell and host path grants.")}
  (it "passes one JSON object over standard input and returns one reply"
      (with-tool (fn [_ tool]
                   (expect (= {"ok" true "request" {"name" "a\nb" "count" 1}}
                              (tool :echo {:name "a\nb" :count 1} {}))))))
  (it "returns the structured error even when the tool exits with a failure status"
      (with-tool (fn [_ tool]
                   (let [error (refusal #(tool :refuse {} {}))]
                     (expect (= "Change the request." (ex-message error)))
                     (expect (= "refused" (get-in (ex-data error) [:error "code"])))))))
  (it "refuses garbage, a second JSON object and output over the bound"
      (with-tool (fn [_ tool]
                   (doseq [operation [:garbage :extra]]
                     (expect (user-error? #(tool operation {} {}) "one UTF-8 JSON object")))
                   (expect (user-error? #(tool :large {} {:max-output-bytes 64}) "output limit")))))
  (it "drains standard error without blocking or treating it as the reply"
      (with-tool (fn [_ tool]
                   (expect (= {"ok" true} (tool :stderr {} {}))))))
  (it "grants the output directory and protects read-only roots from writes"
      (with-tool (fn [^Path output tool]
                   (let [input (fs/create-dirs (.resolve ^Path *root* "input"))]
                     (write! input "value" "allowed
")
                     (expect (= {"ok" true}
                                (tool :policy {} {:read [input] :write [*root* output]})))
                     (expect (= "allowed" (slurp (.toFile (.resolve output "output")))))))))
  (it "passes only approved environment requests to a trusted tool"
      (let [rows
            (mapv #(hash-map "name" %) ["EXAMPLE_MODE" "EXAMPLE_API_KEY" "NODE_OPTIONS" "BASH_ENV"])

            dir
            (fixture! "package" (assoc-in manifest ["sandbox" "environment"] rows))

            host
            {"EXAMPLE_MODE" "example"
             "EXAMPLE_OTHER" "other"
             "EXAMPLE_API_KEY" "not-a-real-secret"
             "NODE_OPTIONS" "not-a-real-option"
             "BASH_ENV" "/nonexistent"}

            expected
            {"ok" true "requested" "" "other" "" "secret" "" "blocked" "" "startup" ""}]

        (packages/register! dir)
        (with-redefs-fn {#'packages/host-env host}
          (fn []
            (expect (= expected
                       (packages/tool! "toy" :environment {} {:placeholders {:package_dir dir}})))
            (expect (= (assoc expected "requested" "example")
                       (packages/tool! "toy"
                                       :environment
                                       {}
                                       {:placeholders {:package_dir dir} :trusted? true})))))))
  (it
    "grants read-only access to the resolved directory and refuses broad paths"
    (let [rows
          [{"name" "EXAMPLE_HOME" "read" true}]

          dir
          (fixture! "package" (assoc-in manifest ["sandbox" "environment"] rows))

          ^Path input
          (fs/create-dirs (.resolve ^Path *root* "input"))

          link
          (.resolve ^Path *root* "link")

          home
          (System/getProperty "user.home")

          home-link
          (.resolve ^Path *root* "home-link")

          state
          (fs/create-dirs (.resolve ^Path *root* "state"))

          value
          (atom (str link))

          options
          {:placeholders {:package_dir dir} :trusted? true}]

      (write! input "value" "allowed\n")
      (Files/createSymbolicLink link input (make-array FileAttribute 0))
      (Files/createSymbolicLink home-link (fs/path home) (make-array FileAttribute 0))
      (packages/register! dir)
      (with-redefs-fn {#'packages/host-env (fn [_]
                                             @value)
                       #'paths/vis-home (constantly (str state))}
        (fn []
          (expect (= {"ok" true "value" "allowed"}
                     (packages/tool! "toy" :environment-read {} options)))
          (doseq [location [nil "/" home (str home-link) (str (fs/parent home)) (str state)
                            (str *root*) "relative" (str (.resolve input "missing"))
                            (str (.resolve input "value"))]]
            (reset! value location)
            (expect (= {"ok" true "value" nil} (packages/tool! "toy" :environment-read {} options))
                    location))))))
  (it "kills and reaps a tool that reaches its deadline"
      (with-tool (fn [^Path output tool]
                   (expect (user-error? #(tool :deadline {} {:timeout-ms 1000}) "timed out"))
                   (let [pid (parse-long (str/trim (slurp (.toFile (.resolve output "pid")))))]
                     (expect (not (.isPresent (.filter (ProcessHandle/of pid)
                                                       (reify
                                                         java.util.function.Predicate
                                                           (test [_ process]
                                                             (.isAlive ^ProcessHandle
                                                                       process))))))))))))
