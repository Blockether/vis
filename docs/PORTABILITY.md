# Native portability

The gateway uses installed runtime packages. A missing package fails without an install or host interpreter fallback. Windows skips Unix-only shadow tests. Release availability is separate from the paths below.

| Area | Windows x64 | Linux arm64 | macOS arm64 |
| --- | --- | --- | --- |
| Core and gateway | MSVC target. CI builds `vis`, runs portable tests, and checks a loopback text turn without a jail. | Native GNU target. | Native Darwin target. |
| Path policy | Refuses with `Process denied: use WindowsJail on Windows; JailPolicy is not supported`. | Native namespaces or Landlock from the pinned `libvisjail`. Applies read-only, writable, and denied path mounts. | Seatbelt from the pinned `libvisjail`. |
| File doors | Leave Unix directory-descriptor file doors unmounted. Windows has no adapter. | Native Unix file doors. | Native Unix file doors. |
| Child and PTY | Pinned copy-in AppContainer provider with Windows Job Objects and pipe or ConPTY I/O. Native Windows proof is pending. | Confined pipe launch. No PTY adapter here. Stop the whole jail tree; worker-only stop is unsupported. | Confined pipe and PTY launch with a Seatbelt owner mark for descendant stop. |
| Network | Copy-in launches deny direct network. Proxy goes through a relay in the AppContainer to a host socket. No inbound port. | Off uses a new network namespace; open uses host networking; proxy and the first inbound port use the native bridge. | Seatbelt network rules. |
| Private files and discovery | Inherited filesystem ACL when there is no POSIX mode, as a fallback. No owner-only DACL adapter. Registry observes live PIDs with Win32 and uses a file lock. | Owner-only Unix mode on new secret files, POSIX record lock and live PID check. | Same Unix mode, lock and PID check. |
| Paths | Registry uses native Windows paths. Unix file tools are not available. Session and extension peers use inherited pipes. | Unix paths and inherited pipes. | Unix paths and inherited pipes. |
| Session package | Select `windows-x64` overrides. [Built-in runtime support](../resources/vis-docs/gateway-service.md#runtime-interpreters). | Select `linux-arm64` overrides. | Select `darwin-arm64` overrides. |

## Windows jail

The pinned Windows sidecar fixture checks staging, ACLs, streams, ConPTY and Job Object cleanup. The CI text turn runs without confinement. No AppContainer can open the NUL device. The jailed shell supplies a `sitecustomize` shim: `os.devnull` names a scratch file, and `os.mkdir(mode=0o700)` keeps the inherited ACL. [Windows copy-in policy](subsystems/guest.md#windows-x64-copy-in-and-project-grants)

## VIS-FED operator boundary

The operator trusts the launcher, gateway and other unsandboxed programs under
that account. A same-account program can change startup files or influence a
future operator session. Private file modes, a different `HOME`, a loopback
address and a matching peer UID do not authenticate a terminal.

No shipped launcher supplies a separate OS identity for all workers. Release
builds, generic startup hooks and headless launchers still refuse protected
serving. `Disabled` needs a vacant installation and its lock. Ordinary builds
without an installation keep their legacy startup.

For trusted development projects only, an untagged debug build on macOS or
Linux with `identity-bootstrap` and a pinned `VIS_BUILD_IDENTITY_ROOT` may run
workers under the operator account. Use a separate, provisioned passphrase
installation. Keep its directories and SQLite sidecars private and stable.
Keep both gateway and owner identity roots outside system, shell program and runtime directories.
The account alone does not authenticate a terminal.

Starting LOCAL unlocks its enrolled Native CLI device with the same passphrase.
Use the same executable in other terminals, for example `vis gateway status`.
Do not set gateway, home, database or token overrides for the client. No shell
setup or separate daemon is needed. The endpoint is `cli.sock` in the private,
build-pinned installation root. Both peers verify
kernel credentials and the executable. macOS also checks the audit token,
code signature and sandbox state. Linux requires `SO_PEERPIDFD`, matching
namespaces and a trusted procfs. These checks do not prove worker isolation.
A missing or rejected agent is not permission to use a legacy gateway.

Only authenticated data requests cross the agent. The Native key and tickets
stay inside the gateway. The agent drains each batch before rotating access.
An expired refresh window, failed rotation or revoked device closes the agent.
Unlock again after resolving the cause. Stop the gateway to end CLI access.
Direct database commands, legacy Web launches and managed stop are not IPC
operations. REMOTE never starts the LOCAL agent.

Both modes use the same gateway, signed login and data routes. Choose a numeric
loopback address and a stable nonzero port. No public bind, automatic advertisement,
legacy token or registry. REMOTE describes key custody, not network exposure.

- LOCAL: `gateway start --identity=local --db PATH` in a foreground terminal.
  Use `gateway pair --db PATH` with bundled Web assets to pair a browser.
  Auto only verifies the LOCAL installation offline. `owner_projects` is optional.
- REMOTE: `gateway start --identity=remote --key-store=passphrase` with the
  operator pipe. Do not put a password in arguments or environment variables.

For a REMOTE browser behind a trusted reverse proxy, add exactly one
`--advertise https://office.example` to the foreground start command. Use an
origin only, not a path. Use the same HTTPS address for the owner invitation
(`VIS_GATEWAY_ADVERTISE` for `identity invite-owner`). Unset that variable
for start. It cannot authorize an external origin. LOCAL does not accept one.

The proxy must terminate TLS for this host only. Never forward plaintext HTTP
requests. Preserve the exact `Host` (including a non-default port) and any
`Origin`. Strip forwarding headers. Vis does not trust them. Keep the upstream
HTTP listener private on numeric loopback. Vis cannot verify TLS at the proxy
or identify the proxy by these headers. Trust the host and the proxy. This
origin replaces the loopback authority; direct loopback clients cannot use it.

### REMOTE behind HTTPS (development only)

Use a dedicated hostname and a trusted proxy on the gateway machine. Keep
access private. The proxy can see decrypted requests. Do not log request
headers, bodies, query strings, pairing links or tickets. A network ACL does
not replace Vis device approval. Do not share an origin with another app.

1. Choose one HTTPS origin, for example `https://office.example`. Use the
   canonical hostname and omit port 443. Obtain a matching certificate trusted
   by the browser and the LOCAL agent host. Do not disable verification.
2. For a fresh REMOTE, set `VIS_GATEWAY_ADVERTISE` to that origin **only**
   for the offline `vis identity invite-owner --key-store=passphrase` step.
   Keep the invitation private. For an existing installation skip this step.
3. Start the pinned development binary using the protected operator pipe
   (exact passphrase bytes on stdin, EOF, no newline). Example arguments:

   ```sh
   vis gateway start --identity=remote --key-store=passphrase \
     --host 127.0.0.1 --port 7891 --advertise https://office.example --db PATH
   ```

4. Route the whole origin to `http://127.0.0.1:7891`. Reject other hosts.
   Keep request paths, queries, `Host`, `Origin` and `Authorization` intact.
   Do not derive the origin from forwarding headers. Disable caching, retries,
   redirects and response buffering. Allow long idle intervals for SSE.
   Allow WebSocket upgrades for voice. Example nginx configuration:

   ```nginx
   # In http:
   map $http_upgrade $connection_upgrade { default ""; websocket upgrade; }

   # Inside the dedicated TLS server:
   location / {
       access_log off;
       proxy_pass http://127.0.0.1:7891;
       proxy_http_version 1.1;
       proxy_set_header Host $http_host;
       proxy_set_header Upgrade $http_upgrade;
       proxy_set_header Connection $connection_upgrade;
       proxy_set_header Forwarded "";
       proxy_set_header X-Forwarded-Host "";
       proxy_set_header X-Forwarded-Proto "";
       proxy_set_header X-Forwarded-For "";
       proxy_buffering off;
       proxy_cache off;
       proxy_next_upstream off;
       proxy_read_timeout 1h;
   }
   ```

5. Check `curl --fail https://office.example/healthz` without `-k` or `-L`.
   Expect HTTP 200, not a redirect. Health is public; confirm a signed login,
   project listing and a streaming turn separately. On a host or origin
   refusal, check the forwarded authority and advertised port. Never relax
   ingress checks. For voice, verify a 101 upgrade over WSS. Companion requests
   a short-lived, single-use media ticket over authenticated HTTPS. Preserve
   `Sec-WebSocket-Protocol` but never log it. Do not put tickets in URLs.
   The CLI agent does not forward WebSocket upgrades.

#### Tailscale Serve instead of nginx

Use a dedicated tailnet node with MagicDNS, HTTPS certificates and restrictive
access rules. Certificate issuance makes the DNS name visible in public
certificate transparency logs. Use the actual node FQDN, for example
`https://office.example-tailnet.ts.net`, **everywhere** above. Inspect existing
Serve routes before changing anything. On a dedicated node with port 443 free:

```sh
tailscale serve status
tailscale serve --bg --https=443 http://127.0.0.1:7891
tailscale serve status
```

Check that the reported URL matches the configured origin. Run step 5 from
an allowed tailnet client. Serve may add forwarding or user headers; Vis
ignores them for authentication. Do not use Funnel. To remove just this
dedicated listener run `tailscale serve --https=443 off`, then check status.
For nginx remove the dedicated route instead. Removing a route does not revoke
a paired device. Revoke it separately in Companion.

### Operator SDK through LOCAL

Use a trusted operator environment with the pinned `vis` executable on an
absolute `PATH` entry. Unlock LOCAL and pair any REMOTE alias first. Confirm
`vis sdk grant projects-read` in the terminal for LOCAL or
`vis --gateway office sdk grant projects-read` for that alias. Each grant
permits trusted scripts on the operator host to read `GET /v1/projects`
only. It does not isolate mutually untrusted scripts under one account.
Keep the executable and agent inaccessible to model runtimes.

Use `Client.operator()` or `Client.remote("office")`. The SDK runs the CLI
without a shell. Only a non-secret grant ID and project data reach the SDK client.
Closing the client releases its handle. Revoke with `vis sdk revoke projects-read`
or `vis --gateway office sdk revoke projects-read`. CLI access continues.
Restarting LOCAL clears grants. Regranting requires a new SDK client.
REMOTE CLI logout is not an SDK revoke. If the shared REMOTE session fails
renewal, sign in again with `vis --gateway office gateway login`.

### REMOTE clients

For custom `Client.native()` integrations, supply a trusted host pinned to the
same canonical origin and identities. It verifies TLS and owns keys and tickets.
Identity E2E also checks renewal and logout with a dedicated test host.

For REMOTE CLI, unlock LOCAL on the client. Companion copies its HTTPS
origin or the numeric loopback address and port for HTTP. Check the first field of the
pairing offer against the expected HTTPS origin before submitting it. The
agent verifies the certificate and host with system trust before sending the
offer or credentials. Install a private CA in the client system trust store
if needed. The agent connects directly and does not follow redirects or
fall back to HTTP. The encrypted alias pins the origin and device identities.
For a numeric loopback offer, use a separate trusted endpoint for each REMOTE
and an authenticated tunnel to another host. The pairing protocol sends the
offer before any application-level proof from the server. Loopback and an
unsigned status reply do not authenticate a peer.
In the REMOTE owner browser, open My devices and
choose Add CLI device. Run `vis --gateway office gateway pair` with the LOCAL
executable. Paste the offer at the hidden prompt, compare the six digits and
approve the CLI device in Companion. Never put the offer on the command line.
Use `vis --gateway office gateway status`, `vis --gateway office projects list`
or `vis --gateway office sessions list`. Use `gateway logout` and `gateway login`
with the same alias to end and resume access. Omit the alias for LOCAL.
To replace a device, revoke it in Companion, then use
`vis --gateway office gateway forget` to remove its local key and pair again.
Forgetting an alias does not revoke a device on the server.
The unlocked LOCAL agent holds separate Native credentials for each alias.
The REMOTE gateway never hosts the client key. This is not a public network
transport. No system keychain or additional daemon is needed.

Before enabling production service, the launcher must enforce all of these conditions:

- Workers and descendants cannot read keys, agent state or gateway home. They
  cannot replace the launcher, its dependencies, shell startup files or their
  parent directories, including through project aliases and host file tools.
- They cannot use privileged IPC, inherited handles, the operator's terminal,
  process inspection, signals or debugging to control the operator or gateway.
- The boundary applies before work starts and survives reuse, restarts and
  sandbox preference changes. Missing evidence must stop launch.

macOS Seatbelt still runs under the operator account and permits terminal I/O.
Linux namespaces do not establish a distinct host account. Landlock alone
retains host PIDs and path-based IPC. Neither backend proves this boundary.
Windows and other targets are unsupported for protected serving too.

## Linux jail

`vis-policy::Profile` feeds Seatbelt and the Linux jail. Linux uses Landlock signal scope on ABI 6 or later. WSL1 is unsupported. Load or launch failure blocks the child. Host file doors still check live rules after launch. [Linux jail rules](subsystems/guest.md#linux-namespaces-and-landlock)

Linux prefers the namespace jail. On a host that blocks unprivileged user or mount
namespaces, it uses Landlock (ABI 3 or later) and seccomp. The latter uses host paths
and PIDs. It exposes no shared `/tmp` unless granted and refuses nested path masks,
Unix socket grants, proxies, and inbound port rules. Session shells and installed
extensions run without network access in this mode. The shell can use `/dev/shm` and
run programs from the project, private scratch, `~/.local/bin`, and `~/.cargo/bin`.
It can change modes and timestamps on files you own, even outside the project. Runtime
peers and extensions still cannot change that metadata. Explicit `bind`, AF_UNIX endpoints,
terminal job groups, and shell reads from `/proc` are blocked, so `ps` does not work.
Landlock ABI 6 or later scopes signals and abstract Unix sockets. On earlier kernels
it denies signalling individual processes from inside the sandbox. Both modes stop
the entire tree. `vis-agent doctor` reports the rootless limits and names any mounted
Unix socket grants it cannot enforce.

See [Linux requirements](../resources/vis-docs/distributions.md#linux-requirements)
for the profile setup. The `linux-jail` CI job checks unprivileged namespace creation
and confined launch on Ubuntu 24.04 x64 and arm64.

The jail test checks denied writes and exercises open, off and proxy networking. With `VIS_REQUIRE_LINUX_JAIL`, missing assets or an unavailable jail fail. Without it they print `SKIP real jail test`. Invalid artifacts and other probe failures always fail.

Use a supported Linux host with `curl`, `tar`, `sha256sum` and the pinned Rust toolchain:

```sh
stage=$(mktemp -d)
tools/stage-linux-jail-test "$stage"
VIS_JAIL_TEST_RESOURCES="$stage" \
VIS_REQUIRE_LINUX_JAIL=1 \
  cargo test --locked -j2 -p vis-tools --features native --test real_jail -- --nocapture
```

## Runtime package selection

The resolver checks `<vis-home>/runtimes/<id>/<version>/vis-runtime.json` against the checked-out descriptor revision. The root, descriptor and executable must be link-free. Discovery picks the newest version per ID. Explicit selection requires that version. Target overrides replace only listed commands. Resolution expands host paths into argv without a shell.

| Interface | Caller and runtime |
| --- | --- |
| `Package::command` | Builds argv only. Apply approved file, network and environment policy, choose a confined launcher, keep the pin immutable and confirm the reviewed session wire before eval. |
| `Package::package_command` | Selects `inspect`, `files` or `prepare` without a shell. |
| `Package::environment` | Accepts approved values. Grant returned paths read-only before launch. |
| `Launcher::run_package_tool` | Applies grants and exchanges one JSON request and reply in jail. The host checks snapshots, artifacts and approval. Both roles use the same descriptor. |
