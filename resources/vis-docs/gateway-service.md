# Running a gateway

The gateway runs Vis on the computer with your project files and tools. The desktop app, phone
app, terminal clients, and scripts can all connect to it and work with the same sessions.

## When to use

- **You want the same sessions on your phone, in the desktop app, and in the terminal.**
  [Start a gateway](#start-a-local-gateway) that all of them connect to.
- **The agent must run on a remote server while you work from a laptop or a phone.**
  [Connect from another machine](#connect-from-another-machine) through a VPN, an SSH tunnel, or
  HTTPS.
- **Scripts and SDK clients need a service that always runs.**
  [Keep it running on Linux](#keep-it-running-on-linux) under a service manager.
- **Your own program must call the gateway.** Read [Python SDK](python-sdk.md) or
  [Build in any language](index.md#build-in-any-language).
- **A client cannot connect, or a task makes no progress.** Read
  [Troubleshoot a connection](#troubleshoot-a-connection) and
  [Collect evidence when work stops progressing](#collect-evidence-when-work-stops-progressing).

For terminal use on one computer, skip this page. `vis-agent tui` starts a local gateway when none
runs, as [Runtime distributions](distributions.md#terminal-gateway-lifecycle) explains.

## Install the runtime

Install the native release on the computer that runs the agent. The Python SDK can download Vis
for a private client, but a service needs its own installation:

```bash
curl -fsSL https://github.com/Blockether/vis/releases/download/installer/install-vis-agent | bash
```

The installer puts `vis-agent` and its runtime in `~/.local/bin`. Add that directory to `PATH`
if needed and run `vis-agent --version`. To check platform support,
prerequisites, and tracks, read [Runtime distributions](distributions.md).

Before you start a service, run Vis as the service account. Set up a
[provider and model](configuration.md), sign in, and try a task in the project. Give the account
a writable state directory and access to the project. A remote client does not copy files,
settings, or credentials from your laptop to the gateway.

## Start a local gateway

If a gateway already runs, check its status and port. Do not stop a shared gateway to try this
example. Choose an unused port and start the gateway:

```bash
vis-agent gateway start --host 127.0.0.1 --port 7890 --require-token
```

Keep the terminal open because `vis-agent gateway start` runs in the foreground. In another
terminal, run `vis-agent gateway status`. Connect your program to `http://127.0.0.1:7890` with the
[Python SDK](python-sdk.md) or a client from the [OpenAPI document](index.md#build-in-any-language).

`--require-token` requires authentication even on loopback. Vis saves the token in
`~/.vis/gateway.token` with owner-only permissions (mode `600`). Use `--token-file` to choose another
file. The CLI reads the local token without a flag.

The token gives access to an agent that can run tools. Keep it out of source control, logs,
screenshots, and command arguments. To see when the gateway stops, check how it started:

| Started by | Lifetime |
| --- | --- |
| The terminal client | See [Terminal gateway lifecycle](distributions.md#terminal-gateway-lifecycle). |
| `vis-agent desktop` | See [Cached files and pairing](distributions.md#cached-files-and-pairing). The app opened another way starts no gateway. |
| `vis-agent gateway start` | Until you stop it, even without clients. Use this mode under a service manager. |

### Stop or restart a gateway

Stopping a busy gateway interrupts clients and active work. Before a planned stop,
[hand over the work](#hand-over-work-before-a-planned-stop). For a supervised gateway, use its
service manager so the restart policy does not undo the stop. Otherwise, check who is connected
before you stop it:

```bash
vis-agent gateway status          # show the address and connected clients
vis-agent gateway stop --if-idle  # stop only when nobody is using it
vis-agent gateway stop            # stop even if clients are connected
```

`--if-idle` stops only a managed gateway with no connected clients or running turns. Without it, a stop can end the
process with SIGTERM or SIGKILL. To change the listening address, stop the gateway and start it
with the new address.

### Hand over work before a planned stop

Drain a busy gateway to keep running work and queued messages for the next gateway. You cannot
cancel a drain. Read the protocol version from the public OpenAPI document and send a drain
request. Do not print or commit the token:

```bash
export VIS_GATEWAY_URL=http://127.0.0.1:7890
export VIS_GATEWAY_TOKEN="$(cat "$HOME/.vis/gateway.token")"
VIS_PROTOCOL="$(curl -sS "$VIS_GATEWAY_URL/openapi.json" |
  python3 -c 'import json, sys; print(json.load(sys.stdin)["x-vis-protocol"]["version"])')"
curl -sS -X POST "$VIS_GATEWAY_URL/v1/admin/drain" \
  -H "x-vis-protocol: $VIS_PROTOCOL" -H "Authorization: Bearer $VIS_GATEWAY_TOKEN" \
  -H 'content-type: application/json' --data '{"timeout_ms": 60000, "grace_ms": 10000}'
```

New messages queue and no new turns start. Running turns stop at the end of their current step.
At `timeout_ms`, the gateway interrupts turns that are still inside a step. The response arrives
when all turns stop or when the additional `grace_ms` expires:

| Field | Turns counted |
| --- | --- |
| `parked` | Turns that stopped |
| `forced` | Turns interrupted at `timeout_ms` |
| `running` | Turns that did not stop in time |

Stop the gateway and start its replacement with the same Vis home directory. The replacement
resumes turns with the same IDs. It treats turns counted in `running` as interrupted inside a
step. Then it runs the queue in order. You do not need to send a new message.

A step interrupted mid-call may leave a tool change in place. Vis tells the model to check the
current state before it repeats the change. Vis does not replay or undo the call. After a crash
or any other exit without a drain, the new gateway also resumes running turns as interrupted
steps and then runs the queue.

A turn can resume after any number of drains until it reaches the **Turn resume limit**,
`turn_resume_limit`, which defaults to 8 hours. An older turn ends as interrupted. A turn also
ends as interrupted if three gateways in a row stop without draining it.

## Connect from another machine

Use a trusted VPN, an SSH tunnel, or HTTPS with a trusted certificate. Never send a bearer token
in plain HTTP on an untrusted network. If clients connect through a tunnel or reverse proxy,
keep the gateway on loopback.

For an SSH tunnel, forward a local port to the gateway on your server:

```bash
ssh -N -L 7891:127.0.0.1:7890 visgw@gateway.example.com
```

Keep the tunnel open and point the SDK at `http://127.0.0.1:7891`. The gateway still requires
authentication. For HTTPS with the Python SDK, use an origin such as `https://gateway.example.com`
without a path prefix. Configure your proxy to forward authorization headers. Let it stream
server-sent events without buffering or a short idle timeout.

Give your program the token through its secret configuration. Pairing links and QR codes also
contain credentials, so show them only in a private terminal. To connect an app for the first
time, follow [Pair a phone](quickstart.md#pair-a-phone).

### Access from anywhere with Tailscale

Put both devices on a [Tailscale](https://tailscale.com) tailnet. For private access only, bind
the gateway to one private address and keep token authentication on. A token controls access but
does not encrypt HTTP.

With `--pair` and no `--host`, the gateway listens on all IPv4 interfaces, including public ones.
`--host 0.0.0.0` has the same effect. To select the address automatically, start the gateway with
`--pair` and omit `--host`. Then pair the app. Vis puts the Tailscale address first without asking you to type it.

The app prefers the Tailscale address because it can reach that address from any network. A
MagicDNS name ending in `.ts.net` counts as a Tailscale address. When the gateway listens on all
interfaces, the pairing link also lists other reachable addresses. The app tries them in order,
so you can change networks without pairing again.

### Choose a pairing address

If clients connect through a proxy, forwarded port, or public hostname, set `--advertise`:

```bash
vis-agent gateway start --host 0.0.0.0 --require-token --pair --advertise 10.0.0.5
vis-agent gateway pair --advertise https://gateway.example.com
```

`--advertise` changes the pairing link, not the listener. If clients come through a router, forward
the gateway port and advertise the public address. To reuse an address, set `VIS_GATEWAY_ADVERTISE`
or save a [gateway pairing address](configuration.md#gateway-pairing-address).

### Connect the CLI to a remote gateway

Set `VIS_GATEWAY_URL` and `VIS_GATEWAY_TOKEN` in your shell to keep the token out of command
arguments. The CLI also accepts the address and token as root flags:

```bash
vis-agent --gateway 10.0.0.5 --gateway-token "$TOKEN" tui
vis-agent --gateway https://gateway.example.com/vis --gateway-token "$TOKEN" gateway status
```

`--gateway` accepts `HOST`, `HOST:PORT`, or a full URL. A bare host uses HTTP on port `7890`. To
reach a loopback gateway through an SSH tunnel:

```bash
ssh -N -L 7890:127.0.0.1:7890 you@10.0.0.5 &
vis-agent --gateway 127.0.0.1 tui
```

Supply a token if that gateway requires one. With `--gateway`, Vis does not manage the target gateway.
Start, restart, or stop it on the machine that runs it. If the target is unreachable, the command fails without falling
back to a local gateway. `sessions` commands `list`, `show`, `fork`, `delete`, and `export` still
read the local database.

## Keep it running on Linux

Use a service manager to run a foreground gateway. `Client.stdio()` starts a private child with
temporary session history, so repeated calls do not replace a persistent HTTP service.

Before you enable the systemd unit:

1. Create a `visgw` account and install Vis for that account.
2. Prepare `/srv/vis-project`.
3. Set up the provider as `visgw`.
4. Give `visgw` ownership of its state directory and only the project permissions it needs.
5. Adjust the paths for your machine.

Save the unit as `/etc/systemd/system/vis-gateway.service`:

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

On SIGTERM, the gateway exits with status 143. `SuccessExitStatus=143` tells systemd that the
stop succeeded. Do not put `VIS_GATEWAY_URL` or `VIS_GATEWAY_TOKEN` in the unit. They select a
remote target for clients, not the listening address.

Enable and check the service:

```bash
sudo systemctl daemon-reload
sudo systemctl enable --now vis-gateway.service
sudo systemctl status vis-gateway.service
sudo journalctl -u vis-gateway.service -n 50 --no-pager
```

Expect an active service and a listening gateway, not a restart loop. To inspect the gateway
from Vis, run `vis-agent gateway status` as `visgw`.

A service does not read your login shell profile. Set these values where the service can read them:

| Setting | Where to set it |
| --- | --- |
| Pairing address | Use `gateway: advertise:` in the service account's config. A login shell's `VIS_GATEWAY_ADVERTISE` does not reach the service. See [Gateway pairing address](configuration.md#gateway-pairing-address). |
| Machine name | Apps show the server address by default. To use a short name, set `VIS_MACHINE_NAME` in the unit or save a [machine name](configuration.md#machine-name). |
| Agent name | Set `VIS_AGENT_NAME` in the unit for a name clients cannot change. See [One fixed name](configuration.md#one-fixed-name). |

Keep the complete native bundle together. `vis-agent-native` alone can start but cannot run
Python tools. If you write a launcher, preserve the bundle layout and runtime environment.

## Operate a small server

Use prebuilt native releases on a small VPS. If you need to compile one, use a larger builder
for the target OS and architecture. Python workers, extensions, and commands still use memory.
Start with low concurrency, check memory under your workload, and adjust the
[resource limits](#resource-limits).

The service account's `~/.vis` holds settings and history. Protect backups and keep the directory
outside releases that you replace. Leave room for databases, attachments, logs, and project builds.
`VIS_HOME` changes the Vis state directory for the launcher and engine, not the account
home. Some engine settings still depend on the service account and its home. Use a separate OS
account to give each service its own home and credentials.

Before an update, check for active work and read [Updating and selecting a track](distributions.md#updating-and-selecting-a-track).
`vis-agent update --keep-gateway` leaves the running gateway alone. Start the new runtime in a
maintenance window, not when each client connects.

### Resource limits

Set these variables before the gateway starts:

| Variable | Default | Purpose |
| --- | ---: | --- |
| `VIS_GATEWAY_MAX_CONCURRENT_TURNS` | `50` | Turns that can run at once across all sessions |
| `VIS_GATEWAY_EVENT_RING_MAX` | `2000` | Events per session for SSE replay |
| `VIS_ENV_CACHE_MAX` | `128` | Idle session environments kept in memory |
| `VIS_ENV_IDLE_TTL_MS` | `1800000` | Idle milliseconds before a session's Python sandbox stops |
| `VIS_ENV_RSS_BUDGET_MB` | A third of RAM, at least `5120` and at most three quarters of RAM | Memory of the gateway and its sandboxes at which Vis stops idle sandboxes, least recently used first |

A value of `0` or less uses the default for the first two variables and disables the limit for
the last three.

## Troubleshoot a connection

| Symptom | Check |
| --- | --- |
| Connection refused | Service state, listener port, tunnel, and firewall |
| Authentication fails | Check that the client got this gateway's token. Do not print the token. |
| Client reports an incompatible protocol, or an HTTP client receives `HTTP 426` | Update the SDK and gateway to compatible versions. |
| Requests work but progress stalls | Proxy SSE buffering, idle timeouts, and client transport timeout |
| Python tools fail after a manual install | Launcher, bundled Python runtime, file permissions, and service environment |
| A session cannot find the project | Check that the path exists on the gateway machine and the service account can access it. |

### Tokens and HTTP 401

| Gateway address | Token required? |
| --- | --- |
| `127.0.0.1` (default) | No |
| Any other address (`0.0.0.0`, LAN, Tailscale) | Yes |
| `127.0.0.1 --require-token` | Yes |

In the app's saved machine list, green means online, red means offline, and amber means the
token is wrong or missing. A remote client can get the token through pairing. When you add a
local gateway that requires a token, enter it in the desktop app.

`HTTP 401` means the gateway received the request but the token is wrong or missing. Pair again
or check that the client got the right gateway's token. Keep remote authentication on.

## Collect evidence when work stops progressing

Vis saves a JSON report before the gateway watchdog cancels a stalled turn or gives up on a
cancellation. A running local CLI client can also capture JVM threads if the gateway stops
answering.

Reports go in `~/.vis/logs/YYYY-MM-DD/gateway-hang-<id>/`, under the UTC date of capture. Review
reports before you share them. See [Hang reports](logging.md#hang-reports) for contents, limits,
and client paths, and [Rotation and retention](logging.md#rotation-and-retention) for cleanup.

## See also

- To install Vis and connect your first app, follow [Quickstart](quickstart.md).
- To work with sessions from any connected client, read [Sessions](sessions.md).
- To change gateway settings, read [Configuration](configuration.md).
- To connect a script or start a private local agent, read [Python SDK](python-sdk.md).
- To build a client from the OpenAPI document, read [Build in any language](index.md#build-in-any-language).
- To add Java or Clojure to the engine, read [Native builds for JVM extensions](jvm-native-image.md).
- To limit what service tools can access, read [Process jail and network policy](jail.md).
