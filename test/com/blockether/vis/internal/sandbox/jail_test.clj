(ns com.blockether.vis.internal.sandbox.jail-test
  "The OS process jail as Vis owns it: a session's configuration, live roots and
   proxy endpoint become ONE platform-neutral policy VALUE plus the complete
   child environment, and — on a host that can enforce — a real wrapped `bash`
   proves containment end to end. HOW that value is enforced is the runtime's
   (`jail-native`); nothing here spells an enforcement
   dialect, and a scan keeps it that way."
  (:require [clojure.java.io :as io]
            [clojure.string :as str]
            [lazytest.core :refer [defdescribe expect it throws-with-msg? throws?]]
            [com.blockether.vis.internal.sandbox.jail-native :as runtime]
            [com.blockether.vis.internal.config.core :as config]
            [com.blockether.vis.internal.paths :as paths]
            [com.blockether.vis.test-direct-execution :as direct-exec]
            [com.blockether.vis.internal.python.env :as env]
            [com.blockether.vis.internal.sandbox.jail :as pj]
            [com.blockether.vis.internal.sandbox.policy :as security-policy])
  (:import (java.lang ProcessHandle)
           (java.nio.file Files)
           (java.nio.file.attribute FileAttribute)))

(defn- spawn-options
  "The options that `pj/spawn!` gives the runtime for `policy`, as an unconfined host.
   The stub answers a real finished process, as the runtime does."
  [policy]
  (let [sent (atom nil)]
    (with-redefs [runtime/jailed? (constantly false)
                  runtime/spawn-process! (fn [_ options]
                                           (reset! sent options)
                                           (.start (ProcessBuilder. ^java.util.List
                                                                    (list "/usr/bin/true"))))]

      (.waitFor ^Process (pj/spawn! ["/bin/true"] nil policy {:environment {}})))
    @sent))

(defdescribe automatic-java-process-boundary
             (it "automatic java process boundary"
                 (let [snapshot
                       (security-policy/snapshot {"jail" {"enabled" true}})

                       java-home
                       (.getCanonicalPath (io/file (System/getProperty "java.home")))

                       denied
                       (str java-home "/private")

                       base
                       (assoc (:process-jail snapshot)
                         :deny-read [denied]
                         :deny-write [java-home]
                         :net-enabled? false)

                       sent
                       (:policy (spawn-options base))]

                   (expect (some #{java-home} (:read-only sent)))
                   (expect (not (some #{java-home} (:read-write sent))))
                   (expect (= [denied (paths/extension-approvals-dir)] (:deny-read sent)))
                   (expect (= [java-home denied (paths/extension-approvals-dir)] (:deny-write sent))))))

(defdescribe
  runtime-policy-value
  (it "live roots + read-write grants are read-write, read-only stays read-only"
      (let [p (pj/runtime-policy {:roots-fn (constantly ["/ws" "/ws2"])
                                  :allow-read-write ["/cache"]
                                  :allow-read ["/ro"]
                                  :deny-write ["/ws/protected"]
                                  :deny-read ["/ws/secret"]
                                  :deny-exec ["/usr/bin/curl"]})]
        (expect (= ["/ws" "/ws2" "/cache"] (:read-write p)))
        (expect (= ["/ro"] (:read-only p)))
        (expect (= ["/ws/protected" "/ws/secret" (paths/extension-approvals-dir)] (:deny-write p)))
        (expect (= ["/ws/secret" (paths/extension-approvals-dir)] (:deny-read p)))
        (expect (= ["/usr/bin/curl"] (:deny-exec p)))
        (expect (false? (:keychain? p)))))
  (it "deny rules travel beside the paths the snapshot expanded (#263)"
      (let [p (pj/runtime-policy {:deny-read ["/ws/a/.env"]
                                  :deny-read-rules ["/ws/**/.env"]
                                  :deny-write ["/ws/vendor"]
                                  :deny-write-rules ["/ws/vendor"]})]
        (expect (= ["/ws/a/.env" "/ws/**/.env" (paths/extension-approvals-dir)] (:deny-read p)))
        ;; #420: a read rule also closes writes, as the host tools do. Before, a jailed
        ;; child could append to a file under a read rule.
        (expect (= ["/ws/vendor" "/ws/a/.env" "/ws/**/.env" (paths/extension-approvals-dir)] (:deny-write p)))))
  (it "a failing roots-fn grants nothing rather than everything"
      (expect (= [] (:read-write (pj/runtime-policy {:roots-fn #(throw (ex-info "boom" {}))})))))
  (it "egress: the session proxy when one is up, else open or off"
      (expect (= {:proxy 4321}
                 (:network (pj/runtime-policy {:proxy-port 4321 :net-enabled? true}))))
      (expect (= :open (:network (pj/runtime-policy {:net-enabled? true}))))
      (expect (= :off (:network (pj/runtime-policy {:net-enabled? false})))))
  (it "a direct loopback grant travels with the proxy port and its denied ports (#469)"
      (expect (= {:proxy 4321 :loopback? true :loopback-deny [4321 7890]}
                 (:network (pj/runtime-policy {:proxy-port 4321
                                               :loopback-direct? true
                                               :loopback-deny-ports [4321 7890]})))))
  (it "inbound is the managed listener port plus the configured ports, sanitized"
      (expect (= [54321 5273 4200]
                 (:inbound (pj/runtime-policy {:loopback-port 54321
                                               :inbound-ports [5273 "4200" 5273 nil "junk" 0
                                                               70000]}))))
      (expect (= [] (:inbound (pj/runtime-policy {})))))
  (it "a runtime worker keeps session policy and adds only its verified boot paths"
      (let [manifest {:run-directory "/run" :control-socket "/run/control.sock"
                      :boot-read-paths ["/java" "/classpath"]}
            policy (pj/runtime-worker-policy {:roots-fn (constantly ["/ws"])
                                             :net-enabled? true
                                             :proxy-port 4321
                                             :worker-proxy-port 4322
                                             :proxy-token "sess"
                                             :keychain? true}
                                            manifest manifest)]
        (expect (= ["/run"] (:allow-read-write policy)))
        (expect (= ["/java" "/classpath" "/run"] (:allow-read policy)))
        (expect (= ["/run/control.sock"] (:unix-connect policy)))
        (expect (= {"all_proxy" "http://sess:vis@127.0.0.1:4322"
                    "ALL_PROXY" "http://sess:vis@127.0.0.1:4322"}
                   (select-keys (pj/proxy-env policy) ["all_proxy" "ALL_PROXY"])))
        (expect (= {:proxy 4322} (:network (pj/runtime-policy policy))))
        (expect (= "sess" (:proxy-token policy)))
        (expect (true? (:keychain? policy)))))
  (it "refuses worker paths and authority that the host did not allocate"
      (let [host {:run-directory "/run" :control-socket "/run/control.sock"
                  :boot-read-paths ["/java" "/classpath"]}]
        (doseq [manifest [(assoc host :allow-read-write ["/private"])
                          (assoc host :run-directory "/private")
                          (assoc host :control-socket "/run/other.sock")
                          (update host :boot-read-paths conj "/java/../private")
                          (assoc host :boot-read-paths ["relative"])]]
          (expect (= ::pj/worker-policy-refused
                     (try (pj/runtime-worker-policy {} manifest host)
                          (catch clojure.lang.ExceptionInfo e (:type (ex-data e))))))))))

(defn- run-process
  [argv dir policy]
  (let [^Process process
        (pj/spawn! argv dir policy {:merge-stderr? true})

        out
        (future (slurp (.getInputStream process)))]

    {:exit (.waitFor process) :out @out :pid (.pid process)}))

(defn- sandbox-applicable?
  ([] (sandbox-applicable? (System/getProperty "os.name") (System/getenv)))
  ([os env]
   (let [required ({"Mac OS X" "VIS_REQUIRE_MACOS_SANDBOX_E2E"
                    "Linux" "VIS_REQUIRE_LINUX_SANDBOX_E2E"} os)
         applicable? (and (pj/supported?) (not (runtime/jailed?)))]
     (when (and required (= "1" (get env required)) (not applicable?))
       (throw (ex-info (str required "=1 requires a supported jail and an unjailed test process.")
                       {:os os})))
     applicable?)))

(defdescribe sandbox-requirement
             (it "fails an unavailable jail only when required on this host"
                 (with-redefs [pj/supported? (constantly false)]
                   (let [mac {"VIS_REQUIRE_MACOS_SANDBOX_E2E" "1"}
                         linux {"VIS_REQUIRE_LINUX_SANDBOX_E2E" "1"}]
                     (expect (false? (sandbox-applicable? "Linux" mac)))
                     (expect (false? (sandbox-applicable? "Mac OS X" linux)))
                     (expect (throws-with-msg? clojure.lang.ExceptionInfo
                                               #"VIS_REQUIRE_MACOS_SANDBOX_E2E=1"
                                               #(sandbox-applicable? "Mac OS X" mac)))
                     (expect (throws-with-msg? clojure.lang.ExceptionInfo
                                               #"VIS_REQUIRE_LINUX_SANDBOX_E2E=1"
                                               #(sandbox-applicable? "Linux" linux)))))))

(defn- pattern-enforcing-host?
  "True where the OS takes a deny PATTERN as written, so a file created after the
   snapshot is denied as soon as it exists. Seatbelt compiles the pattern into the
   profile; bubblewrap binds mount points and has nothing to bind for a glob — the
   platform split `jail.md` documents under \"Deny specific files\"."
  []
  (str/starts-with? (System/getProperty "os.name") "Mac"))

(defdescribe native-spawn-is-off-by-default
             (it "native spawn is off by default"
                 (let [dir (doto (io/file (System/getProperty "java.io.tmpdir")
                                          (str "visjail-direct-" (System/nanoTime)))
                             (.mkdirs))]
                   (try (expect (= {:exit 0 :out "direct"}
                                   (select-keys
                                     (run-process ["/bin/sh" "-c" "printf direct"] dir nil)
                                     [:exit :out])))
                        (finally (io/delete-file dir true))))))

(defdescribe
  real-native-containment
  (it
    "real native containment"
    (when (sandbox-applicable?)
      (let [root
            (doto (io/file (System/getProperty "java.io.tmpdir")
                           (str "visjail-real-" (System/nanoTime)))
              (.mkdirs))

            protected
            (doto (io/file root "protected") (.mkdirs))

            secret
            (io/file protected "secret.txt")

            outside
            (io/file (System/getProperty "user.dir") (str ".visjail-denied-" (System/nanoTime)))

            policy
            {:roots-fn (constantly [(.getPath root)])
             :net-enabled? false
             :deny-write [(.getPath protected)]
             :deny-read [(.getPath secret)]}]

        (try (spit secret "secret")
             (let [inside
                   (run-process ["/bin/sh" "-c"
                                 (str "printf ok > "
                                      (.getPath (io/file root "ok.txt"))
                                      "; printf escaped > "
                                      (.getPath outside)
                                      " 2>/dev/null || true")]
                                root
                                policy)

                   denied-read
                   (run-process ["/bin/sh" "-c" (str "cat " (.getPath secret))] root policy)]

               (expect (zero? (:exit inside)))
               (expect (= "ok" (slurp (io/file root "ok.txt"))))
               (expect (not (.exists outside)))
               (expect (not (zero? (:exit denied-read)))))
             (finally (when (.exists outside) (io/delete-file outside true))
                      (doseq [file (reverse (file-seq root))]
                        (io/delete-file file true))))))))

(defdescribe
  readonly-synthetic-parent
  (it
    "refuses a write outside a granted directory and reports failure"
    (when (and (= "Linux" (System/getProperty "os.name")) (sandbox-applicable?))
      (let [parent
            (.toFile (Files/createTempDirectory (.toPath (io/file (System/getProperty "user.dir")))
                                                "visjail-parent-"
                                                (make-array FileAttribute 0)))

            work
            (doto (io/file parent "work") (.mkdirs))

            outside
            (io/file parent "outside.txt")

            hidden
            (doto (io/file work "hidden") (.mkdirs))

            secret
            (io/file hidden "secret.txt")

            policy
            {:roots-fn (constantly [(.getPath work)])
             :deny-read [(.getPath hidden) (.getPath secret)]
             :net-enabled? false}]

        (try (spit outside "original")
             (spit secret "hidden")
             (let [allowed (run-process ["/bin/sh" "-c" "printf allowed > inside.txt"] work policy)]
               (expect (= 0 (:exit allowed)) (pr-str allowed))
               (expect (= "allowed" (slurp (io/file work "inside.txt")))))
             (doseq [target ["../outside.txt" "hidden/outside.txt"]]
               (let [denied
                     (run-process ["/bin/sh" "-c" (str "printf changed > " target)] work policy)]
                 (expect (not (zero? (:exit denied))) (pr-str denied))))
             (expect (= "original" (slurp outside)))
             (finally (doseq [file (reverse (file-seq parent))]
                        (io/delete-file file true))))))))

(defdescribe exact-file-grant-allows-creation
  (it "creates the granted file but no other file in the workspace"
      (when (and (sandbox-applicable?) (pattern-enforcing-host?))
        (let [root (doto (io/file (System/getProperty "user.home") (str ".visjail-grant-" (random-uuid)))
                     (.mkdirs))
              path (.getCanonicalPath root)
              granted (io/file root "audit.txt")
              neighbour (io/file root "other.txt")
              parent {:base-dir path :home (System/getProperty "user.home") :jail-enabled true
                      :process-jail {:roots-fn (constantly [path])}}
              jail (:process-jail (security-policy/restrict parent {:write ["audit.txt"]}))]
          (try
            (let [result (run-process ["/bin/sh" "-c" "printf audit > audit.txt"] root jail)]
              (expect (= 0 (:exit result)) (pr-str result))
              (expect (= "audit" (slurp granted))))
            (let [result (run-process ["/bin/sh" "-c" "printf no > other.txt"] root jail)]
              (expect (not (zero? (:exit result))))
              (expect (not (.exists neighbour))))
            (finally (doseq [file (reverse (file-seq root))]
                       (io/delete-file file true))))))))

;; #474: a jailed shell runs `vis-agent`, which binds its Python worker control socket.
(defdescribe
  confined-child-binds-sockets-in-its-runtime-dir
  (it
    "binds and dials a socket in its own VIS_RUNTIME_DIR, and the directory goes at exit"
    (when (sandbox-applicable?)
      (let [root
            (doto (io/file (System/getProperty "java.io.tmpdir")
                           (str "visjail-socket-" (System/nanoTime)))
              (.mkdirs))

            policy
            {:roots-fn (constantly [(.getPath root)]) :net-enabled? false}

            bind
            (fn [socket]
              (str "my $s = IO::Socket::UNIX->new(Type => SOCK_STREAM(), Local => \""
                   socket
                   "\", Listen => 1) or die \"bind $!\";"
                   "IO::Socket::UNIX->new(Type => SOCK_STREAM(), Peer => \""
                   socket
                   "\") or die \"dial $!\";"))

            run
            (fn [script]
              (run-process ["/usr/bin/perl" "-MIO::Socket::UNIX" "-e" script] root policy))]

        (try (let [{:keys [exit out]}
                   (run (str "my $d = $ENV{VIS_RUNTIME_DIR} or die \"no VIS_RUNTIME_DIR\";"
                             "mkdir \"$d/vis-py-1\" or die \"mkdir $!\";"
                             (bind "$d/vis-py-1/control.sock")
                             "print $d;"))

                   dir
                   (io/file out)]

               (expect (zero? exit) out)
               (expect (<= (count (.getName dir)) 32)
                       "a short name: a socket path holds about 100 bytes")
               (expect (loop [attempt 0]
                         (cond (not (.exists dir)) true
                               (> attempt 250) false
                               :else (do (Thread/sleep 20) (recur (inc attempt)))))
                       (str dir " still exists after the child exited")))
             (when (pattern-enforcing-host?)
               (let [{:keys [exit out]} (run (bind (str (.getCanonicalPath root) "/c.sock")))]
                 (expect (not (zero? exit)) out)
                 (expect (str/includes? out "bind Operation not permitted") out)))
             (finally (doseq [file (reverse (file-seq root))]
                        (io/delete-file file true))))))))

(defn- detached-sleeper
  "Spawn a confined shell that leaves one detached sleeper, and return its pid."
  [root policy]
  (let [file (io/file root (str "sleeper-" (System/nanoTime)))]
    (run-process ["/bin/sh" "-c"
                  (str "/bin/sleep 300 </dev/null >/dev/null 2>&1 & echo $! > " file)]
                 root
                 policy)
    (parse-long (str/trim (slurp file)))))

(defn- alive?
  [pid]
  (boolean (some-> (.orElse (ProcessHandle/of (long pid)) nil)
                   (ProcessHandle/.isAlive))))

(defn- ends?
  [pid]
  (loop [n 0]
    (cond (not (alive? pid)) true
          (= n 100) false
          :else (do (Thread/sleep 50) (recur (inc n))))))

(defdescribe
  confined-processes-end-with-their-gateway-run
  ;; #469: a jailed process that left its tree outlived the gateway. Its profile did not
  ;; deny the session ports of the next run, so it could use the policy of another session.
  (it
    "a start ends the detached processes of an ended run, and a stop those of its own run"
    (when (and (sandbox-applicable?) (pattern-enforcing-host?))
      (let [home
            (doto (io/file (System/getProperty "java.io.tmpdir")
                           (str "vis-home-owners-" (System/nanoTime)))
              (.mkdirs))

            root
            (doto (io/file home "work") (.mkdirs))

            owners
            (io/file home "gateway/jail-owners")

            previous
            (System/getProperty "vis.home")

            run-owner
            @#'pj/run-owner

            previous-owner
            @run-owner

            policy
            {:roots-fn (constantly [(.getPath root)]) :net-enabled? false}

            ;; pid 1 never started at epoch millisecond 1: a run that ended.
            ended-run
            "1-1"

            live-run
            (let [parent (.get (.parent (ProcessHandle/current)))]
              (str (.pid parent) "-" (.toEpochMilli (.get (.startInstant (.info parent))))))

            own-run
            ;; Use a distinct stamp so the sweep cannot end another test's worker.
            (str (.pid (ProcessHandle/current)) "-" (System/nanoTime))

            pids
            (atom [])]

        (System/setProperty "vis.home" (.getPath home))
        (reset! run-owner nil)
        (try
          (.mkdirs owners)
          (.createNewFile (io/file owners ended-run))
          (.createNewFile (io/file owners live-run))
          (reset! run-owner ended-run)
          (let [old (detached-sleeper root policy)]
            (swap! pids conj old)
            (expect (alive? old) "the sleeper outlived the shell that started it")
            ;; A one-shot prompt confines without a gateway run.
            (reset! run-owner nil)
            (swap! pids conj (with-redefs-fn {#'pj/process-owner (constantly own-run)}
                               #(detached-sleeper root policy)))
            (expect (.exists (io/file owners own-run)) "the first confined spawn records its owner")
            (expect (= 1 (pj/start-owner-run!)))
            (expect (ends? old) "the next start ends the process of the ended run")
            (expect (not (.exists (io/file owners ended-run))))
            (expect (.exists (io/file owners live-run)) "a live run keeps its record"))
          (let [mine (detached-sleeper root policy)]
            (swap! pids conj mine)
            (expect (= 2 (pj/end-owner-run!)))
            (expect (every? ends? (rest @pids)) "a stop ends each detached process of its own run")
            (expect (= 0 (pj/end-owner-run!)) "a second stop finds nothing"))
          (finally
            (reset! run-owner previous-owner)
            (if previous (System/setProperty "vis.home" previous) (System/clearProperty "vis.home"))
            (doseq [pid @pids]
              (some-> (.orElse (ProcessHandle/of (long pid)) nil)
                      (.destroyForcibly)))
            (doseq [file (reverse (file-seq home))]
              (io/delete-file file true))))))))

;; #474: a killed Vis process deletes no socket directory of its children.
(defn- left-socket-dir
  "A socket directory that the ended run `owner` left under `parent`."
  ^java.io.File [parent owner]
  (let [dir (doto (io/file parent (str "vis-" owner "@left")) (.mkdirs))]
    (spit (io/file dir "control.sock") "")
    dir))

(defdescribe
  socket-directories-go-with-their-ended-run
  (it
    "a start deletes the directories of each ended run, also when its own task directory is gone"
    (when (sandbox-applicable?)
      (let [home
            (doto (io/file (System/getProperty "java.io.tmpdir")
                           (str "vis-home-sockets-" (System/nanoTime)))
              (.mkdirs))

            task
            (doto (io/file home "task") (.mkdirs))

            owners
            (doto (io/file home "gateway/jail-owners") (.mkdirs))

            previous-home
            (System/getProperty "vis.home")

            previous-setting
            (System/getProperty "vis.runtime.dir")

            run-owner
            @#'pj/run-owner

            previous-owner
            @run-owner

            own-run
            (str (.pid (ProcessHandle/current)) "-" (System/nanoTime))

            ;; pid 1 did not start at these epoch milliseconds: two runs that ended.
            task-run
            (str "1-" (System/nanoTime))

            tmp-run
            (str "1-" (System/nanoTime))

            in-task
            (left-socket-dir task task-run)

            in-tmp
            (left-socket-dir "/tmp" tmp-run)]

        (System/setProperty "vis.home" (.getPath home))
        (reset! run-owner nil)
        (try (System/setProperty "vis.runtime.dir" (.getPath task))
             ;; The record of the ended run is the one that a run in `task` writes.
             (let [owner (with-redefs-fn {#'pj/process-owner (constantly own-run)} pj/claim-owner!)]
               (spit (io/file owners task-run) (slurp (io/file owners owner))))
             (spit (io/file owners tmp-run) "")
             (System/setProperty "vis.runtime.dir" (.getPath (io/file home "gone")))
             (expect (= 0 (pj/start-owner-run!)))
             (expect (not (.exists in-task)) "a record names the task directory of its run")
             (expect (not (.exists in-tmp)) "a run without a task directory used /tmp")
             (expect (not-any? #{task-run tmp-run} (.list owners)))
             (expect (= 0 (pj/end-owner-run!)) "a stop ends its processes without its directory")
             (finally (reset! run-owner previous-owner)
                      (if previous-home
                        (System/setProperty "vis.home" previous-home)
                        (System/clearProperty "vis.home"))
                      (if previous-setting
                        (System/setProperty "vis.runtime.dir" previous-setting)
                        (System/clearProperty "vis.runtime.dir"))
                      (doseq [file (concat (reverse (file-seq in-tmp)) (reverse (file-seq home)))]
                        (io/delete-file file true))))))))

(defdescribe proxy-env-vars
             (it ":proxy-port sets both-case proxy vars, and NO CA vars without a :ca-file"
                 (let [e
                       (pj/proxy-env {:proxy-port 4321})

                       url
                       "http://127.0.0.1:4321"

                       socks
                       "socks5h://127.0.0.1:4321"]

                   ;; http(s) keep the HTTP proxy (MITM verb/path); all_proxy = the SOCKS lane
                   ;; for non-HTTP schemes (ssh/git+ssh/db/raw TCP) on the same loopback port.
                   (doseq [k ["http_proxy" "https_proxy" "HTTP_PROXY" "HTTPS_PROXY"]]
                     (expect (= url (get e k)) k))
                   (doseq [k ["all_proxy" "ALL_PROXY"]]
                     (expect (= socks (get e k)) k))
                   ;; Without this, Node's built-in fetch (undici) ignores the proxy variables.
                   (expect (= "1" (get e "NODE_USE_ENV_PROXY")))
                   (expect (not (contains? e "CURL_CA_BUNDLE")))
                   (expect (not (contains? e "SSL_CERT_FILE")))))
             (it ":proxy-token rides the proxy URL userinfo as user, with a filler password"
                 (let [e
                       (pj/proxy-env {:proxy-port 4321 :proxy-token "tok-123"})

                       url
                       "http://tok-123:vis@127.0.0.1:4321"

                       socks
                       "socks5h://tok-123:vis@127.0.0.1:4321"]

                   (doseq [k ["http_proxy" "https_proxy" "HTTP_PROXY" "HTTPS_PROXY"]]
                     (expect (= url (get e k)) k))
                   (doseq [k ["all_proxy" "ALL_PROXY"]]
                     (expect (= socks (get e k)) k))))
             (it "with a :ca-file EVERY common CA-trust var points at the ephemeral CA PEM"
                 ;; The MITM tier mints per-host leaves off an ephemeral CA; each runtime reads a
                 ;; different trust var, so the full set (sandbox-runtime's nine) must be covered
                 ;; or that runtime silently fails the handshake instead of trusting the proxy.
                 (let [ca
                       "/tmp/vis-ca.pem"

                       e
                       (pj/proxy-env {:proxy-port 4321 :ca-file ca})]

                   (doseq [v ["CURL_CA_BUNDLE" "SSL_CERT_FILE" "REQUESTS_CA_BUNDLE"
                              "NODE_EXTRA_CA_CERTS" "GIT_SSL_CAINFO" "PIP_CERT" "AWS_CA_BUNDLE"
                              "CARGO_HTTP_CAINFO" "DENO_CERT"]]
                     (expect (= ca (get e v)) (str v " must point at the CA PEM"))))))

(defdescribe
  env-scrub-allowlist
  (it
    "a confined child inherits ONLY the non-secret allowlist plus the RESOLVED
            `environment:` declarations; every operator secret is dropped and the
            proxy/CA additions are present"
    (let [policy
          {:roots-fn (fn []
                       [(System/getProperty "java.io.tmpdir")])
           :net-enabled? false
           ;; The value, not just the name: this is where a `dotenv:`/`keychain:`
           ;; declaration reaches the child. `jail.env` could never carry one.
           :env-values {"MY_DECLARED_TOKEN" "from-dotenv"}}

          env
          (pj/jailed-child-env policy)

          real
          (into {} (System/getenv))

          secretish
          (filter #(re-find #"(?i)key|token|secret|password" %) (keys real))]

      (expect (map? env))
      (expect (contains? env "PATH"))
      (expect (contains? env "HOME"))
      (expect (= "from-dotenv" (get env "MY_DECLARED_TOKEN"))
              "a declared variable reaches the confined child with its resolved value")
      (expect (empty? (filter env (remove #{"MY_DECLARED_TOKEN"} secretish)))
              "no UNDECLARED API key / token / secret / password var may reach a jailed child")))
  (it "an unconfined child gets the same declarations as plain additions"
      (expect (= {"MY_DECLARED_TOKEN" "from-dotenv"}
                 (pj/child-env-additions {:disabled? true
                                          :env-values {"MY_DECLARED_TOKEN" "from-dotenv"
                                                       "BLANK_NAME" nil}}))))
  (it "nil when the policy is not enforcing (disabled / nil) — caller inherits"
      (expect (nil? (pj/jailed-child-env nil)))
      (expect (nil? (pj/jailed-child-env {:disabled? true
                                          :roots-fn (fn []
                                                      ["/x"])})))))

(defdescribe
  jail-environment-follows-the-jail
  (it
    "a confined child keeps only the allowlist and the declared values, while an
            unconfined child keeps the operator's ambient environment"
    (let [ambient
          (into {} (System/getenv))

          ;; A real ambient name the default mode must drop: not on the passthrough
          ;; allowlist, not a pre-exec hijack name, not dropped in every mode.
          outsider
          (first (remove #(or (#'pj/env-passthrough? %)
                              (#'pj/pre-exec-hijack? %)
                              (contains? @#'pj/ambient-env-drops %))
                   (keys ambient)))

          policy
          {:roots-fn (constantly [])
           :net-enabled? false
           :env-values {"MY_DECLARED_TOKEN" "from-dotenv"}}

          declared-env
          (pj/jailed-child-env policy)

          unconfined-env
          (pj/process-environment (assoc policy :disabled? true))]

      (expect (some? outsider) "the host must export something outside the allowlist to test with")
      (expect (not (contains? declared-env outsider))
              "a confined child drops every ambient variable that is not a non-secret basic")
      (expect (= "from-dotenv" (get declared-env "MY_DECLARED_TOKEN"))
              "a confined child keeps the project's declared environment")
      (expect (= (get ambient outsider) (get unconfined-env outsider))
              "an unconfined child keeps the ambient value verbatim")
      (expect (= "from-dotenv" (get unconfined-env "MY_DECLARED_TOKEN"))
              "the project's own environment still applies on top without the jail")))
  (it "a pre-exec hijack name is refused in a confined child — that scrub is the jail itself"
      (let [env (pj/jailed-child-env {:roots-fn (constantly [])
                                      :net-enabled? false
                                      :env-values {"LD_PRELOAD" "/tmp/x.so" "PERL5OPT" "-Mevil"}})]
        (expect (empty? (filter #'pj/pre-exec-hijack? (keys env)))))))

(defdescribe
  ambient-node-options-stays-out-of-children
  ;; Regression for a user report: the gateway inherited NODE_OPTIONS from the terminal
  ;; that started it. The value named a `--require` preload in a temp folder, and the
  ;; terminal tool deleted that file. Every Node command in the sandbox then failed.
  (it "drops the ambient NODE_OPTIONS from unconfined children"
      (let [drop-ambient
            @#'pj/ambient-env

            host
            {"PATH" "/usr/bin" "NODE_OPTIONS" "--require=/gone/preload.cjs"}]

        (with-redefs [pj/ambient-env (fn ([] (drop-ambient host)) ([env] (drop-ambient env)))]
          (let [unconfined (pj/process-environment {:disabled? true})]
            (expect (= "/usr/bin" (get unconfined "PATH")))
            (expect (not (contains? unconfined "NODE_OPTIONS")))))))
  (it "keeps the NODE_OPTIONS that the project declares"
      (let [env (pj/process-environment {:disabled? true
                                         :env-values {"NODE_OPTIONS" "--max-old-space-size=2048"}})]
        (expect (= "--max-old-space-size=2048" (get env "NODE_OPTIONS"))))))

(defdescribe npx-never-waits-at-the-install-prompt
             ;; Regression for a user report (2026-11-03): `npx eslint` in a project without
             ;; ESLint asked "Ok to proceed?" in the PTY. No one answered, so a turn waited
             ;; 40 minutes and npm processes stayed for hours.
             (it "tells npm to refuse an install prompt, in confined and unconfined children"
                 (doseq [policy [{:disabled? true} {:roots-fn (constantly []) :net-enabled? false}]]
                   (expect (= "false" (get (pj/process-environment policy) "npm_config_yes"))
                           (pr-str policy))))
             (it "keeps the value that the project declares"
                 (let [env (pj/process-environment {:disabled? true
                                                    :env-values {"npm_config_yes" "true"}})]
                   (expect (= "true" (get env "npm_config_yes")))))
             (it "keeps the operator's own setting in any case of the name"
                 (let [drop-ambient @#'pj/ambient-env]
                   (with-redefs [pj/ambient-env (fn ([] (drop-ambient {"NPM_CONFIG_YES" "true"}))
                                                  ([env] (drop-ambient env)))]
                     (let [env (pj/process-environment {:disabled? true})]
                       (expect (= "true" (get env "NPM_CONFIG_YES")))
                       (expect (not (contains? env "npm_config_yes"))))))))

;; #423: a child of Vis in an outer sandbox without /tmp needs the task's own TMPDIR.
(defdescribe runtime-dir-tmpdir-reaches-children
             (it "names the task temporary directory in confined and unconfined children"
                 (let [previous-setting
                       (System/getProperty "vis.runtime.dir")

                       previous-tmpdir
                       (System/getProperty "java.io.tmpdir")]

                   (try (System/setProperty "vis.runtime.dir" "/task/run")
                        (System/setProperty "java.io.tmpdir" "/task/run/tmp")
                        (doseq [policy [{:disabled? true}
                                        {:roots-fn (constantly []) :net-enabled? false}]]
                          (expect (= "/task/run/tmp" (get (pj/process-environment policy) "TMPDIR"))
                                  (pr-str policy)))
                        (finally (if previous-setting
                                   (System/setProperty "vis.runtime.dir" previous-setting)
                                   (System/clearProperty "vis.runtime.dir"))
                                 (System/setProperty "java.io.tmpdir" previous-tmpdir))))))

(defdescribe
  keychain-denial-hint-explains-a-denied-lookup
  (it "a Security-framework failure under a live jail names the config key"
      (let [hint (pj/keychain-denial-hint
                   {:disabled? false :keychain? false}
                   "SecKeychainSearchCreateFromAttributes: parameters passed are not valid")]
        (expect (str/includes? hint "jail.keychain: true"))))
  (it "silent when the jail is off or the keychain is already granted"
      (expect (nil? (pj/keychain-denial-hint {:disabled? true}
                                             "SecKeychainSearchCreateFromAttributes: nope")))
      (expect (nil? (pj/keychain-denial-hint {:disabled? false :keychain? true}
                                             "SecKeychainSearchCreateFromAttributes: nope")))))

;; ONE call's own `env`: the delta a SPAWNING verb carries as an ARGUMENT, over
;; the project environment. Ambient scope is what this contract refuses — the
;; record of the call is what says which variables the child ran with.
(defdescribe
  one-calls-own-env-delta
  (it "literals become strings, null unsets, and a source map resolves through `environment:`"
      (expect (= {"NODE_ENV" "test" "PORT" "8080" "DEBUG" "true" "GONE" nil}
                 (pj/call-env-values {"NODE_ENV" "test" "PORT" 8080 "DEBUG" true "GONE" nil})))
      (expect (= {} (pj/call-env-values nil)))
      (expect (= {"TOKEN" "from-the-host"}
                 (binding [config/*extension-getenv* (constantly "from-the-host")]
                   (pj/call-env-values {"TOKEN" {"env" "SOME_HOST_NAME"}}))))
      ;; Issue #156: `environment:`'s own `{literal: …}` spelling resolves here too.
      (expect (= {"VIS_MANAGED" "true"} (pj/call-env-values {"VIS_MANAGED" {"literal" "true"}}))))
  (it
    "every refusal NAMES the key — a per-call delta is the author's own line of code"
    (expect (throws-with-msg? clojure.lang.ExceptionInfo
                              #"env DYLD_INSERT_LIBRARIES"
                              #(pj/call-env-values {"DYLD_INSERT_LIBRARIES" "/tmp/x.dylib"})))
    (expect (throws-with-msg? clojure.lang.ExceptionInfo
                              #"env BASH_ENV"
                              #(pj/call-env-values {"BASH_ENV" "/tmp/rc"})))
    (expect (throws-with-msg? clojure.lang.ExceptionInfo
                              #"not an environment variable name"
                              #(pj/call-env-values {"not a name" "x"})))
    (expect (throws-with-msg? clojure.lang.ExceptionInfo
                              #"must name its source"
                              #(pj/call-env-values {"TOKEN" {"vault" "prod"}})))
    (expect
      (throws-with-msg?
        clojure.lang.ExceptionInfo
        #"env SSH_PASSWORD: command source must be a non-empty argv list of non-blank strings, not a shell string"
        #(pj/call-env-values {"SSH_PASSWORD" {"command"
                                              "security find-generic-password -w -s server"}})))
    ;; A standing `environment:` declaration that resolves to nothing is simply
    ;; unset; ONE call that asked for that variable is an error instead.
    (expect (throws-with-msg? clojure.lang.ExceptionInfo
                              #"resolved to no value"
                              #(binding [config/*extension-getenv* (constantly nil)]
                                 (pj/call-env-values {"TOKEN" {"env" "NOTHING_EXPORTS_THIS"}}))))
    (expect (throws? clojure.lang.ExceptionInfo #(pj/call-env-values {"A" ["not" "a" "value"]})))
    (expect (throws? clojure.lang.ExceptionInfo #(pj/call-env-values "NODE_ENV=test"))))
  (it "the delta MERGES over the project environment and records what it unset"
      (let [policy (pj/with-call-env {:disabled? true
                                      :env-values {"KEEP" "1" "OVER" "project" "DROP" "2"}}
                                     (pj/call-env-values {"OVER" "call" "NEW" "3" "DROP" nil}))]
        (expect (= {"KEEP" "1" "OVER" "call" "NEW" "3"} (:env-values policy)))
        (expect (= #{"DROP"} (:env-removals policy)))
        (expect (= {"KEEP" "1" "OVER" "call" "NEW" "3"} (pj/child-env-additions policy)))
        ;; No policy at all is still a spawn, and it still gets its own variables.
        (expect (= {"NEW" "3"} (:env-values (pj/with-call-env nil {"NEW" "3"}))))
        (expect (= {:disabled? true} (pj/with-call-env {:disabled? true} {})))))
  (it "a confined child's environment is BUILT, so an unset name is never in it"
      (when-let [full (pj/jailed-child-env {:roots-fn (constantly [])
                                            :net-enabled? false
                                            :env-values {"KEEP" "1"}
                                            :env-removals #{"DROP" "PATH"}})]
        (expect (= "1" (get full "KEEP")))
        (expect (nil? (get full "DROP")))
        ;; PATH is on the inherit allowlist: the removal outranks it.
        (expect (nil? (get full "PATH"))))))

(defdescribe configured-deny-rules-refuse-host-tools
             (it "configured deny rules refuse host tools"
                 ;; #263: the host file tools run in THIS process, which no sandbox confines, so
                 ;; they ask the policy directly for the rules the children get from the kernel.
                 (let [env {:security-policy {:process-jail {:deny-read-rules ["/ws/.env"
                                                                               "/ws/**/.env"]
                                                             :deny-write-rules ["/ws/vendor"]}}}]
                   ;; a read rule closes the file it names and every file a glob matches
                   (expect (str/includes? (pj/deny-refusal env "file-read" "/ws/.env")
                                          "jail.filesystem.deny_read"))
                   (expect (some? (pj/deny-refusal env "file-read" "/ws/service/.env")))
                   ;; Reading is how a rewrite starts: a file this session may not read is not
                   ;; one it may patch either.
                   (expect (some? (pj/deny-refusal env "file-write" "/ws/.env")))
                   ;; the rest of the root stays open, and a near-miss name is not a match
                   (expect (nil? (pj/deny-refusal env "file-read" "/ws/src/core.clj")))
                   (expect (nil? (pj/deny-refusal env "file-read" "/ws/.envrc")))
                   ;; a write rule names a directory and closes its subtree for writes only
                   (expect (str/includes? (pj/deny-refusal env "file-write" "/ws/vendor/lib/a.js")
                                          "jail.filesystem.deny_write"))
                   (expect (nil? (pj/deny-refusal env "file-read" "/ws/vendor/lib/a.js")))
                   ;; no policy in the environment, no refusal
                   (expect (nil? (pj/deny-refusal {} "file-read" "/ws/.env"))))))

(defdescribe
  deny-rules-survive-a-disabled-jail
  (it "deny rules survive a disabled jail"
      ;; `jail.enabled` is the OS toggle; the #263 deny rules are configuration of their
      ;; own. A disabled jail keeps them — the host file tools still refuse — instead of
      ;; making the whole vis.yml invalid.
      (let [root
            (.getCanonicalPath (doto (io/file (System/getProperty "java.io.tmpdir")
                                              (str "visdeny-off-" (System/nanoTime)))
                                 (.mkdirs)))

            snapshot
            (security-policy/snapshot {"workspace" {"filesystem" [{"id" "project" "path" root}]}
                                       "jail" {"enabled" false
                                               "filesystem" {"deny_read" [".env" "**/.env"]
                                                             "deny_write" ["vendor"]}}}
                                      {:base-dir root})

            env
            {:security-policy snapshot}]

        (try (expect (false? (:jail-enabled snapshot)))
             (expect (true? (:disabled? (:process-jail snapshot))))
             (expect (str/includes? (pj/deny-refusal env "file-read" (str root "/.env"))
                                    "jail.filesystem.deny_read"))
             (expect (some? (pj/deny-refusal env "file-read" (str root "/service/.env"))))
             (expect (some? (pj/deny-refusal env "file-write" (str root "/vendor/lib.js"))))
             (expect (nil? (pj/deny-refusal env "file-read" (str root "/README.md"))))
             (finally (io/delete-file (io/file root) true))))))

(defdescribe
  configured-deny-read-reaches-every-child
  (it "configured deny read reaches every child"
      ;; #263: `cat` is not the only reader. The rule has to reach the shell child,
      ;; the language REPL and the Python worker, or it protects only the built-in
      ;; tools while `open(".env")` still succeeds.
      (let [root
            (.getCanonicalPath (doto (io/file (System/getProperty "java.io.tmpdir")
                                              (str "visdeny-" (System/nanoTime)))
                                 (.mkdirs)))

            secret
            (io/file root ".env")

            nested
            (io/file root "service" ".env")

            readable
            (io/file root "README.md")]

        (try
          (.mkdirs (io/file root "service"))
          (spit secret "TOKEN=secret")
          (spit nested "TOKEN=secret")
          (spit readable "ok")
          (let [policy
                (assoc (:process-jail (security-policy/snapshot
                                        {"workspace" {"filesystem" [{"id" "project" "path" root}]}
                                         "jail" {"enabled" true
                                                 "filesystem" {"allow" ["project"]
                                                               "deny_read" [".env" "**/.env"]}}}
                                        {:base-dir root}))
                  :roots-fn (constantly [root])
                  :net-enabled? false)

                denied
                [(.getPath secret) (.getPath nested)]]

            ;; every managed child is handed the expanded paths and the rules. Only a jail
            ;; that binds paths gets the glob expanded, at spawn (#396).
            (with-redefs [security-policy/os-binds-deny-paths? (constantly true)]
              (let [host {:run-directory "/run" :control-socket "/run/control.sock" :boot-read-paths []}]
                (doseq [child [policy (pj/runtime-worker-policy policy host host)]]
                (let [sent (:deny-read (:policy (spawn-options child)))]
                  (expect (every? (set sent) denied))
                  ;; #263: the rule travels as written too. Expanding it names only the
                  ;; files that existed when the snapshot was built.
                  (expect (some #(str/includes? % "**/.env") sent))))))
            ;; and a host that can enforce stops the child itself
            (when (sandbox-applicable?)
              (let [read-file
                    (fn [^java.io.File file]
                      (run-process ["/bin/sh" "-c" (str "cat " (.getPath file))]
                                   (io/file root)
                                   policy))

                    late
                    (io/file root "late" ".env")]

                (expect (not (zero? (:exit (read-file secret)))))
                (expect (not (zero? (:exit (read-file nested)))))
                (expect (= {:exit 0 :out "ok"} (select-keys (read-file readable) [:exit :out])))
                ;; #263: this one appears AFTER the policy was built, so only the rule
                ;; itself can cover it — reading it here is the leak the issue reported.
                ;; Only a pattern-enforcing host answers for it; elsewhere the child keeps
                ;; exactly the paths that its spawn expanded, and Vis' own tools hold the rule.
                (when (pattern-enforcing-host?)
                  (.mkdirs (io/file root "late"))
                  (spit late "TOKEN=secret")
                  (let [late-read (read-file late)]
                    (expect (not (zero? (:exit late-read))))
                    (expect (not (str/includes? (:out late-read) "TOKEN=secret"))))))))
          (finally (doseq [file (reverse (file-seq (io/file root)))]
                     (io/delete-file file true)))))))

(defdescribe
  subagent-file-grant-limits-host-writes
  (it
    "a subagent file grant limits host writes and keeps session roots readable"
    (let [env {:security-policy {:process-jail {:write-rules ["/ws/src/**/*.clj"]}}}]
      ;; A rule also covers a file that does not exist yet.
      (expect (nil? (pj/deny-refusal env "file-write" "/ws/src/new/later.clj")))
      (expect (str/includes? (pj/deny-refusal env "file-write" "/ws/README.md")
                             "Subagent file grant"))
      (expect (nil? (pj/deny-refusal env "file-read" "/ws/README.md"))))
    ;; council.grant replaces the jail of a live child. Only the environment that holds the grant
    ;; can drop it, so an older environment never clears the grant of a newer one.
    (let [env
          {:session-id "grant-child" :security-policy {:process-jail {:write-rules ["/ws/src/**"]}}}

          jail
          {:write-rules ["/ws/src/**" "/ws/docs/**"]}]

      (pj/grant-jail! "grant-child" jail)
      (expect (nil? (pj/live-jail "grant-child" nil)) "Without a live environment, nothing is kept")
      (try (pj/own-grants! "grant-child" ::old)
           (pj/own-grants! "grant-child" ::new)
           (expect (some? (pj/deny-refusal env "file-write" "/ws/docs/a.md")))
           (pj/grant-jail! "grant-child" jail)
           (expect (nil? (pj/deny-refusal env "file-write" "/ws/docs/a.md")))
           (expect (pj/take-stale-worker! "grant-child") "The worker restarts once")
           (expect (not (pj/take-stale-worker! "grant-child")))
           (pj/release-grants! "grant-child" ::old)
           (expect (= jail (pj/live-jail "grant-child" nil)))
           (pj/release-grants! "grant-child" ::new)
           (expect (some? (pj/deny-refusal env "file-write" "/ws/docs/a.md")))
           (finally (pj/release-grants! "grant-child" ::new))))
    ;; A grant left without rules inside the parent's ceiling writes nothing.
    ;; The refusal stays short: three rules at most, home paths as ~.
    (expect (= (str "Subagent file grant: write only ~/a, /b, /c (+2 more). "
                    "Ask your parent with council.ask_files.")
               (pj/grant-refusal [(str (System/getProperty "user.home") "/a") "/b" "/c" "/d"
                                  "/e"])))
    (let [env {:security-policy {:process-jail {:write-limited? true :write-rules []}}}]
      (expect (str/includes? (pj/deny-refusal env "file-write" "/ws/a.clj") "no file writes"))
      (expect (= []
                 (:read-write (pj/runtime-policy {:roots-fn (constantly ["/ws"])
                                                  :write-limited? true})))))
    (let [limited (pj/runtime-policy {:roots-fn (constantly ["/ws"])
                                      :allow-read-write ["/ws/src"]
                                      :allow-read ["/opt"]
                                      :write-rules ["/ws/src/**/*.clj"]})]
      (expect (= ["/ws/src"] (:read-write limited)))
      (expect (= ["/opt" "/ws"] (:read-only limited))))
    (expect (= ["/ws" "/ws/src"]
               (:read-write (pj/runtime-policy {:roots-fn (constantly ["/ws"])
                                                :allow-read-write ["/ws/src"]}))))))


(defdescribe worker-grant-replacement-test
  (it "does not enter Python until the worker with the new grant is ready"
      (let [sid (str (random-uuid))
            owner (Object.)
            previous {:write-rules ["/workspace/old/**"]}
            next-policy {:write-rules ["/workspace/new/**"]}
            latest-policy {:write-rules ["/workspace/final/**"]}
            old (delay {:python-context previous})
            replacements (atom 0)
            entries (atom [])
            environment {:session-id sid
                         :grant-owner owner
                         :python-context-retired-atom (atom false)
                         :python-sandbox (atom old)
                         :python-sandbox-factory
                         (fn []
                           (delay
                             (let [policy (pj/live-jail sid previous)]
                               (case (swap! replacements inc)
                                 1 (throw (ex-info "replacement interrupted" {:test :replacement}))
                                 2 (pj/grant-jail! sid latest-policy)
                                 nil)
                               {:python-context policy})))}
            run (fn []
                  (try (direct-exec/execute-code environment "pass")
                       (catch clojure.lang.ExceptionInfo e (:test (ex-data e)))))]
        @old
        (try (pj/own-grants! sid owner)
             (pj/grant-jail! sid next-policy)
             (with-redefs [env/dispose-python-context! (constantly nil)
                           env/sandbox-ns (fn [e]
                                            (swap! entries conj (env/python-context e))
                                            (throw (ex-info "entered Python" {:test :entered})))]
               (expect (= :replacement (run)))
               (expect (empty? @entries))
               (expect (= :entered (run)))
               (expect (= [latest-policy] @entries)))
             (finally (pj/release-grants! sid owner))))))

(defdescribe filesystem-rule-cache-test
  (it "compiles each reached rule once and stops at the first deny"
      (let [prefix (str "/cache-" (random-uuid))
            bad (str prefix "/[")
            winner (str prefix "/private*")
            later (str prefix "/**")
            path (str prefix "/private-data/child")
            policy {:deny-read-rules [bad winner later]}
            env {:security-policy {:process-jail policy}}
            compiled (atom [])
            compile-rule @#'pj/compile-rule]
        (with-redefs [pj/compile-rule (fn [rule]
                                       (swap! compiled conj rule)
                                       (compile-rule rule))]
          (dotimes [_ 3]
            (expect (str/includes? (pj/deny-refusal env "file-write" path) winner)))
          (expect (= [bad winner] @compiled))
          (let [changed (assoc policy :deny-write-rules [later])]
            (expect (str/includes? (pj/deny-refusal {:security-policy {:process-jail changed}}
                                                   "file-write" path)
                                   winner)))
          (expect (= [bad winner bad winner] @compiled)))))
  (it "uses live policy and checks canonical paths on every call"
      (let [tmp (Files/createTempDirectory "vis-deny-" (make-array FileAttribute 0))
            root (str (.toRealPath tmp (make-array java.nio.file.LinkOption 0)))
            inside (io/file root "inside")
            outside (io/file root "outside")
            secret (io/file outside "secret")
            public (io/file inside "public")
            alias (io/file inside "alias")
            sid (str (random-uuid))
            owner (Object.)
            initial {:write-rules [(str inside)]}
            env {:session-id sid :security-policy {:process-jail initial}}]
        (try
          (.mkdir inside)
          (.mkdir outside)
          (spit secret "private")
          (spit public "public")
          (Files/createSymbolicLink (.toPath alias) (.toPath public) (make-array FileAttribute 0))
          (pj/own-grants! sid owner)
          (expect (nil? (pj/deny-refusal env "file-write" alias)))
          (Files/delete (.toPath alias))
          (Files/createSymbolicLink (.toPath alias) (.toPath secret) (make-array FileAttribute 0))
          (dotimes [_ 2]
            (expect (nil? (pj/deny-refusal env "file-write" (str inside "/new"))))
            (expect (str/starts-with? (pj/deny-refusal env "file-write" secret) "Subagent file grant:"))
            (expect (str/starts-with? (pj/deny-refusal env "file-write" alias) "Subagent file grant:")))
          (pj/grant-jail! sid {:deny-read-rules [(str outside)]
                               :write-rules [(str inside) (str outside)]})
          (dotimes [_ 2]
            (doseq [operation ["file-read" "file-write"]]
              (expect (str/starts-with? (pj/deny-refusal env operation alias)
                                        "Blocked by jail.filesystem.deny_read:"))))
          (expect (nil? (pj/deny-refusal (assoc env :session-id (str (random-uuid))) "file-read" alias)))
          (finally
            (pj/release-grants! sid owner)
            (doseq [f [alias secret public inside outside (.toFile tmp)]]
              (io/delete-file f true))))))
  (it "evicts old compiled rules when the cache fills"
      (let [prefix (str "/cache-" (random-uuid) "/")
            target (str prefix "first")
            compiled (atom 0)
            compile-rule @#'pj/compile-rule]
        (with-redefs [pj/compile-rule (fn [rule]
                                       (when (= target rule) (swap! compiled inc))
                                       (compile-rule rule))]
          (dotimes [_ 2]
            (expect (pj/rule-covers? target target)))
          (expect (= 1 @compiled))
          (dotimes [i 256]
            (pj/rule-covers? (str prefix i) target))
          (expect (pj/rule-covers? target target))
          (expect (= 2 @compiled))))))

(defdescribe extension-approval-catalog-boundary
  (it "keeps the approval catalog out of host file tools and child grants"
      (let [catalog (paths/extension-approvals-dir)
            receipt (str catalog "/receipt.json")
            child (pj/runtime-policy {:allow-read-write [catalog]})]
        (expect (some #{catalog} (:deny-read child)))
        (expect (some #{catalog} (:deny-write child)))
        (doseq [op ["file-read" "file-write"]]
          (expect (= "The extension approval catalog is host-only." (pj/deny-refusal {} op receipt))))
        (expect (throws-with-msg? clojure.lang.ExceptionInfo #"host-only extension approval catalog"
                                  #(security-policy/extension-grant "example"
                                    {"path" receipt "mode" "read" "reason" "Read the receipt."} {}))))))

(defdescribe windows-grants
  (it "grants each existing directory once and drops a directory inside a grant"
      (let [root (.toFile (Files/createTempDirectory "vis-grants" (make-array FileAttribute 0)))
            outer (doto (io/file root "outer") .mkdirs)
            inner (doto (io/file outer "inner") .mkdirs)
            other (doto (io/file root "other") .mkdirs)
            canonical #(.toPath (.getCanonicalFile ^java.io.File %))]
        ;; The Windows jail refuses overlapping grants; the outer grant keeps its own access.
        (expect (= [[(canonical other) true] [(canonical outer) false]]
                   (pj/windows-grants {:read-write [(str inner) (str other) (str (io/file root "missing"))]
                                       :read-only [(str outer) (str other)]}))))))
