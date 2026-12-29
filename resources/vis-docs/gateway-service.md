# Running a gateway

The HTTP gateway runs Vis with your projects and tools. It shares sessions with
Companion and script clients. Run `vis-agent web` to start it locally.
[Terminal lifecycle](distributions.md#terminal-gateway-lifecycle).

## Install the runtime

Install Vis on the gateway machine. The SDK can install a private copy for its client.

```bash
curl -fsSL https://raw.githubusercontent.com/Blockether/vis/main/install.sh | sh
```

Vis installs the launcher in `~/.local/bin` and the runtime in `~/.vis/install`.
Add `~/.local/bin` to `PATH` if needed and check `vis-agent --version`.
[Install paths and prerequisites](distributions.md#install-vis).

As the service account, sign in, set up a [provider and model](configuration.md#providers-and-models),
and try a task in the project. Give the account writable state and project access. Keep
the files, settings, and credentials on the gateway machine.

## Start a local gateway

Check status and choose a free port if another gateway is running.

```bash
vis-agent gateway start --host 127.0.0.1 --port 7890 --require-token
```

The gateway runs in the foreground until stopped, even without clients. In another terminal,
run `vis-agent gateway status`. Connect to `http://127.0.0.1:7890`.
[Python SDK](python-sdk.md) or [OpenAPI](index.md#build-in-any-language).

`--require-token` requires authentication even on loopback. Vis saves the token to
`~/.vis/gateway.token` (mode `600`). Set another path with `--token-file`. The CLI reads
the local token automatically. Keep it out of source control, logs, screenshots, and arguments.

[Desktop launcher lifecycle](distributions.md#cached-files-and-pairing). Opening the app
directly skips gateway startup.

For a test that starts a detached gateway, set `VIS_GATEWAY_OWNER_PID` to the test
process ID. The gateway stops when that process exits. A gateway with its home inside
`VIS_SESSION_TMPDIR` uses managed idle shutdown unless it has an owner or uses
`--pair`. Set `VIS_GATEWAY_MANAGED=0` to keep it in the foreground.

The gateway stops if four consecutive checks, one second apart, find its database
file missing. This check starts after the store opens. It skips in-memory stores.

### Stop or restart a gateway

Stopping interrupts clients and active work. Drain before a planned stop. Use the service
manager to stop a supervised gateway without triggering a restart. Check clients before
stopping a standalone gateway.

```bash
vis-agent gateway status          # show the address and connected clients
vis-agent gateway stop --if-idle  # stop only when nobody is using it
vis-agent gateway stop            # stop even if clients are connected
```

`--if-idle` stops only a managed gateway with no clients or running turns. A normal stop
can send SIGTERM or SIGKILL. Restart to change the listening address.

### Hand over work before a planned stop

A drain saves turns and queued messages and can't be canceled. Read the protocol version
from the public OpenAPI document. Keep the token private.

```bash
export VIS_GATEWAY_URL=http://127.0.0.1:7890
export VIS_GATEWAY_TOKEN="$(cat "$HOME/.vis/gateway.token")"
VIS_PROTOCOL="$(curl -sS "$VIS_GATEWAY_URL/openapi.json" |
  python3 -c 'import json, sys; print(json.load(sys.stdin)["x-vis-protocol"]["version"])')"
curl -sS -X POST "$VIS_GATEWAY_URL/v1/admin/drain" \
  -H "x-vis-protocol: $VIS_PROTOCOL" -H "Authorization: Bearer $VIS_GATEWAY_TOKEN" \
  -H 'content-type: application/json' --data '{"timeout_ms": 60000, "grace_ms": 10000}'
```

New messages queue and new turns wait. Active turns stop at step boundaries. At
`timeout_ms` the gateway interrupts turns still in a step. It responds once all stop
or the extra `grace_ms` expires.

| Field | Turns counted |
| --- | --- |
| `parked` | Turns that stopped |
| `forced` | Turns interrupted at `timeout_ms` |
| `running` | Turns that did not stop in time |

Start the replacement with the same Vis home. It resumes the same turn IDs, treats
`running` turns as interrupted mid-step, and runs the queue in order automatically.
A crash or exit without a drain also resumes active turns as interrupted, then runs the queue.

Tool changes may survive an interruption. Vis skips replay and rollback and tells the model
to check state before retrying. A turn can survive any number of drains within
`turn_resume_limit` (**Turn resume limit**, default 8 hours). It ends as interrupted at
the limit or after three gateways stop in a row without draining it.

## Connect from another machine

Use a trusted VPN, SSH tunnel, or HTTPS with a trusted certificate. Keep bearer tokens
out of plain HTTP on untrusted networks. Bind to loopback behind tunnels or reverse proxies.

```bash
ssh -N -L 7891:127.0.0.1:7890 visgw@gateway.example.com
```

Keep the tunnel open and authenticate the SDK at `http://127.0.0.1:7891`. For HTTPS,
give it an origin like `https://gateway.example.com` without a path prefix.
Forward authorization headers and stream SSE without buffering or short idle timeouts.

Use your program's secret settings for the token. Show pairing links and QR codes only
in a private terminal. [Pair a phone](quickstart.md#pair-a-phone).

### Access from anywhere with Tailscale

Put both devices on a tailnet. For private access, bind to one private address and require
a token. HTTP stays unencrypted. [Tailscale](https://tailscale.com).

`--pair` without `--host`, or `--host 0.0.0.0`, listens on every IPv4 interface, including
public ones. Pair with `--host` omitted to put Tailscale first, including `.ts.net` MagicDNS
names. When listening on all interfaces, the link includes other reachable addresses.
The app tries them in order so you can switch networks without pairing again.

### Choose a pairing address

```bash
vis-agent gateway start --host 0.0.0.0 --require-token --pair --advertise 10.0.0.5
vis-agent gateway pair --advertise https://gateway.example.com
```

`--advertise` sets the link address only. Behind a router, forward the port and advertise
the public address. To reuse an address, set `VIS_GATEWAY_ADVERTISE` or
[gateway.advertise](configuration.md#gateway-pairing-address).

### Connect the CLI to a remote gateway

Set `VIS_GATEWAY_URL` and `VIS_GATEWAY_TOKEN` to keep the token out of arguments. The
CLI also takes root flags.

```bash
vis-agent --gateway 10.0.0.5 --gateway-token "$TOKEN" gateway status
vis-agent --gateway https://gateway.example.com/vis --gateway-token "$TOKEN" gateway status
```

`--gateway` accepts `HOST`, `HOST:PORT`, or a URL. A bare host uses HTTP on port `7890`.

```bash
ssh -N -L 7890:127.0.0.1:7890 you@10.0.0.5 &
vis-agent --gateway 127.0.0.1 gateway status
```

Supply a token if required. An unreachable target fails without local fallback. Manage
the remote gateway on its host. The `sessions` commands `list`, `show`, `fork`, `delete`,
and `export` use the local database.

## Keep it running on Linux

Run the foreground HTTP gateway under systemd.

Create `visgw`, install Vis, and set up its provider. Prepare `/srv/vis-project` and give
`visgw` its state directory and only the project permissions it needs. Adjust the paths
and save as `/etc/systemd/system/vis-gateway.service`.

```ini
[Unit]
Description=Vis agent gateway
Wants=network-online.target
After=network-online.target

[Service]
Type=simple
User=visgw
Group=visgw
WorkingDirectory=/srv/vis-project
Environment=HOME=/home/visgw
Environment=PATH=/home/visgw/.local/bin:/usr/local/bin:/usr/bin:/bin
ExecStart=/home/visgw/.local/bin/vis-agent gateway start --host 127.0.0.1 --port 7890 --require-token
Restart=on-failure
RestartSec=5
TimeoutStopSec=60
SuccessExitStatus=143
UMask=0077

[Install]
WantedBy=multi-user.target
```

`SuccessExitStatus=143` marks SIGTERM as a clean stop. Keep client settings
`VIS_GATEWAY_URL` and `VIS_GATEWAY_TOKEN` out of the unit.

```bash
sudo systemctl daemon-reload
sudo systemctl enable --now vis-gateway.service
sudo systemctl status vis-gateway.service
sudo journalctl -u vis-gateway.service -n 50 --no-pager
```

Confirm the service stays active and listens. Run `vis-agent gateway status` as `visgw`.

### Login shell environment

launchd, systemd and the desktop app start the gateway with a bare environment. The gateway
opens its port at once and runs the login shell of its user beside it: `$SHELL -l -i -c` for
8 s at most, then `$SHELL -l -c` for 2 s if that fails. Bash, `py3` and the runtimes then see
what a terminal sees.

Turns, MCP servers, installed extensions and the list of models wait for that shell: a message
that you send before stays queued. Sessions, projects and settings do not wait.

- Variables the gateway lacks, such as `JAVA_HOME` or `LANG`, come from the shell.
- Values set in the unit stay. `VIS_*`, `HOME`, `TMPDIR` and loader variables never come from
  the shell.
- The shell `PATH` goes before the unit `PATH`. A gateway started from a terminal keeps its own
  `PATH` first.
- A `db_spec` or `router` setting with a `${NAME}` that only the shell has holds the start until
  the shell answers.
- The shell sees `VIS_LOGIN_ENV=1`. Skip slow profile steps when it is set.
- Set `VIS_LOGIN_ENV=0` to turn this off. Restart the gateway after you change a profile.

| Setting | Where to set it |
| --- | --- |
| Pairing address | Set `gateway.advertise` (the `advertise` key under `gateway`) in the service account's config. The service skips `VIS_GATEWAY_ADVERTISE` from your login shell. [Gateway pairing address](configuration.md#gateway-pairing-address). |
| Machine name | Apps show the server address by default. To use a short name, set `VIS_MACHINE_NAME` in the unit or save a [machine name](configuration.md#machine-name). |
| Agent name | Set `VIS_AGENT_NAME` in the unit to lock the agent name. [One fixed name](configuration.md#one-fixed-name). |

Keep the bundle layout and runtime environment. `vis-agent-native` needs the bundle
to run Python tools.

## Operate a small server

Use a prebuilt release or build for the target OS and architecture on a larger machine.
Start with low concurrency and measure memory under load from workers, extensions, and commands.

Keep the service account's `~/.vis` outside releases and protect backups. Allow room for
databases, attachments, logs, and builds. `VIS_HOME` moves launcher and engine state.
Some settings still use the OS account and its home. Use one account per service.

Check for active work before updating. Use `vis-agent update --keep-gateway` and start
the replacement during maintenance. [Update Vis](distributions.md#update-vis).

### Resource limits

Set these before startup. For the concurrent turns, a value of `0` or less uses the
default. For the replay budget, `0` keeps no idle replay. For the other variables,
`0` turns that limit off.

| Variable | Default | Purpose |
| --- | ---: | --- |
| `VIS_GATEWAY_MAX_CONCURRENT_TURNS` | `50` | Turns that can run at once across all sessions |
| `VIS_ENV_IDLE_TTL_MS` | `60000` | Milliseconds a session worker stays after its turn ends and the last client leaves the session. An open session keeps its worker. |
| `VIS_EXTENSION_IDLE_TTL_MS` | `180000` | Idle milliseconds before a session's extension workers stop |
| `VIS_EXTENSION_CACHE_MAX` | `8` | Idle session and project scopes that keep extension workers. Vis stops the least recently used first. |
| `VIS_EXTENSION_REAPER_INTERVAL_MS` | `15000` | How often Vis checks for idle extension workers |
| `VIS_SDK_SHELL_IDLE_TTL_MS` | `600000` | Idle milliseconds before Vis closes an SDK or extension Shell registry with no running processes |
| `VIS_SDK_SHELL_REAPER_INTERVAL_MS` | `60000` | Milliseconds between checks for idle Shell registries |
| `VIS_SESSION_IDLE_TTL_MS` | `300000` | Idle milliseconds before Vis drops session caches, checked once a minute. A session is idle when it has no running turn or live subscriber. `0` disables time-based eviction. |
| `VIS_EVENT_REPLAY_BUDGET_BYTES` | `67108864` | Replay bytes across all sessions. Vis drops the oldest idle rings first. Running or watched sessions may exceed this budget. |
| `VIS_FILE_INDEX_IDLE_TTL_MS` | `600000` | Idle milliseconds before Vis closes a file index and its watcher |
| `VIS_FILE_INDEX_REAPER_INTERVAL_MS` | `60000` | Milliseconds between checks for idle file indexes |

A running turn, a busy worker or an open extension view keeps its scope active.
Vis loads an evicted scope again when the session or project next needs it.

A running process keeps its Shell registry open. A search or file update keeps its index
open while it runs. Setting either idle time or its check interval to `0` disables timed
expiry for that resource, not the cache limit.

`GET /metrics` shows what is live now: `extension_scopes` (sessions and projects with
extension workers), `extension_workers` (each extension counts once, also in a shared process),
`extension_processes` (worker processes; a shared process counts once) and `env_cache_size`
(idle Python sandboxes). A subagent gives back its workers when it finishes.

## Troubleshoot a connection

| Symptom | Check |
| --- | --- |
| Connection refused | Service state, listener port, tunnel, and firewall |
| Authentication fails | Check the client has this gateway's token. Keep the token out of output. |
| Client reports an incompatible protocol, or an HTTP client receives `HTTP 426` | Update the SDK and gateway to compatible versions. |
| Requests work but progress stalls | Proxy SSE buffering, idle timeouts, and client transport timeout |
| Runtime tools fail after a manual install | Check file permissions, the service environment, and [runtime interpreters](#runtime-interpreters). |
| A session cannot find the project | Check that the path exists on the gateway machine and the service account can access it. |

### Runtime interpreters

Install Python 3.12 or later on the gateway machine for Python sessions on macOS,
Linux and Windows. For other runtimes, check the package manual for supported
platforms and interpreter versions. The service account must be able to run the interpreter.

Vis takes the first supported interpreter on `PATH`, as a terminal does. If there is none, Vis can use the bundled MicroPython runtime for
new sessions without extensions. This experimental runtime supports only a subset of the
language. Use it only for trusted blocks. An explicit runtime or interpreter path prevents
fallback. Existing sessions never switch runtimes.

Use `Session.list_runtimes()` in the SDK or `GET /v1/runtimes` over HTTP to check
which runtimes the gateway can use. `available` refers to the gateway host, not
the machine running the client. The gateway still checks the runtime when it
creates a session.

Each HTTP client can reuse the list for up to one second. Call
`client.clear_runtime_cache()` before listing again to skip the cache. This is a
synchronous call on both clients. HTTP callers can send the previous `ETag` in
`If-None-Match` and reuse the list on `304 Not Modified`.

### Tokens and HTTP 401

| Gateway address | Token required? |
| --- | --- |
| `127.0.0.1` (default) | No |
| Any other address (`0.0.0.0`, LAN, Tailscale) | Yes |
| `127.0.0.1 --require-token` | Yes |

The saved machine list uses green for online, red for offline, and amber for a missing
or wrong token. For `HTTP 401`, pair again or check the client's token against the gateway.
Enter the token in the desktop app when adding a local gateway that requires it.
Keep remote authentication on.

`GET /healthz` also answers without the token, so that a client can find the gateway and check
its version. If the gateway requires a token, this answer has only `status`, `id`, `protocol`,
`machine_name`, `require_token` and `secret_match`. Send the token to also read the process
ID, the address, the database path and the counters. `GET /readyz` requires the token.

## Collect evidence when work stops progressing

Vis writes a JSON report before stopping an unresponsive worker.
[Review it before sharing](logging.md#review-before-sharing) and check
[log retention](logging.md#rotation-and-retention).
