# Process jail and network policy

The process jail limits the permissions of the commands that Vis runs. It sets the files,
environment variables, and network connections that a command can use. The jail is off by
default. It confines managed processes, not trusted extension code.
The [Python sandbox](python-sandbox.md) has its own permission checks.

## When to use

- **The agent runs code that you did not review, such as the tests of an unfamiliar repository.**
  [Enable the jail](#enable-the-jail).
- **Commands must not read secrets such as `.env` files.**
  [Deny specific files](#deny-specific-files) and
  [filter environment variables](#environment-filtering).
- **Commands must reach only the hosts that you approve, or must only read from them.** Set
  [network egress](#network-egress) rules, down to
  [method, path, and port](#method-path-and-port-rules).
- **A development server in the jail must accept connections.** Open
  [inbound development ports](#inbound-development-ports).
- **Tests start a local server or stop their own child processes.** Read
  [Local servers and child processes](#local-servers-and-child-processes).
- **You run Vis in your own sandbox, and that sandbox denies `/tmp`.**
  [Set a task runtime directory](#run-vis-inside-your-own-sandbox).
- **A command is blocked and you need to know why.**
  [Diagnose the effective policy](#diagnose-the-effective-policy).

## Enable the jail

On a [supported host](#platform-enforcement), turn on the jail:

```yaml
jail:
  enabled: true
```

After a security edit, run `/reload`. Each active session uses the policy on its next message.
In `session["access"]`, the agent sees `is_jailed`, the deny rules, the network rules, and
`changes_require`. In `session["workspace"]["filesystem_roots"]`, it sees one row for each root,
such as `library_path = ~/library (read) — Shared code.`: the Python name, the path, `(read)` for a
read-only root, and the description.

To remove `bash(...)`, set `toggles.bash: false`. Other managed processes keep the same policy.

## What the jail confines

| Execution path | Enforcement |
|---|---|
| `bash(...)` and its child processes | OS jail and gateway egress policy |
| `py3` | With the jail on, CPython guards for files, processes, and sockets. HTTP uses the gateway policy. |
| Python extension code and its ordinary `subprocess` calls | Trusted host code outside the jail |

Review project extension files like build scripts because Vis runs them as plugins. An extension
can start a jailed child with `Bash(command, is_jailed=True)`. Vis reads the merged configuration
when it starts each child. Use `ext.grant(...)` for fixed paths such as a JDK or package cache.
Only that extension's jailed children get the paths. See [Toolchain grants](extension-api.md#toolchain-grants).

## Filesystem access

Jailed processes can write in the active workspace and temporary directories. To add a directory,
such as a sibling repository, declare it in `workspace.filesystem` and add its ID to
`jail.filesystem.allow`:

```yaml
workspace:
  filesystem:
    - id: sibling
      path: ~/sibling-repository
      description: repository used by this project
      access: read-write
    - id: reference
      path: ~/reference-data
      access: read-only
    - id: datasets
      path: ~/datasets
      access: read-only
      search: false

jail:
  enabled: true
  filesystem:
    allow: [sibling, reference, datasets]
```

Use an absolute or home-relative path. An allowed root keeps its declared `access`. Jailed children
cannot reach unlisted roots except for [runtime grants](#runtime-grants), [tool caches](#tool-caches),
and the Vis state directory.

For a path that exists only on some hosts, use `when.os`, `when.exists`, or `optional: true`.
You can leave its ID in `allow` when the entry does not apply. Unknown IDs are errors.
With `search: false`, `grep` skips the root by default but can still search it by path.

Vis grants read and write access to its state directory and skips it in default searches.
The directory is `~/.vis` unless you set `VIS_HOME`. With a separate `VIS_HOME`, Vis does not
also grant access to `~/.vis`. Declare the state directory only to change its access.

### Tool caches

With the jail on, Vis grants the package and toolchain caches that exist on the host. A jailed
build can then use the packages that it downloaded before. You do not declare these directories.

| Tool | Directory | Override |
| --- | --- | --- |
| npm | `~/.npm`, or `%LOCALAPPDATA%\npm-cache` on Windows | `npm_config_cache` |
| pnpm | `~/Library/pnpm/store`, `~/.local/share/pnpm/store`, or `%LOCALAPPDATA%\pnpm\store` | `npm_config_store_dir`, `PNPM_STORE_DIR` |
| Yarn | The Yarn cache folder of the platform and `~/.yarn/berry/cache` | `YARN_CACHE_FOLDER` |
| Bun | `~/.bun/install/cache` | `BUN_INSTALL_CACHE_DIR`, `BUN_INSTALL` |
| Deno | `~/.deno` and the Deno cache folder of the platform | `DENO_DIR` |
| uv | `~/.cache/uv`, or `%LOCALAPPDATA%\uv\cache` on Windows | `UV_CACHE_DIR` |
| pip | The pip cache folder of the platform | `PIP_CACHE_DIR` |
| Cargo | `~/.cargo/registry` and `~/.cargo/git` | `CARGO_HOME` |
| rustup | `~/.rustup`, read-only | `RUSTUP_HOME` |
| Go | `~/go/pkg/mod` | `GOMODCACHE`, `GOPATH` |
| Maven | `~/.m2/repository` | |
| Gradle | `~/.gradle/caches` | `GRADLE_USER_HOME` |

The platform cache folder is `~/Library/Caches` on macOS, `XDG_CACHE_HOME` or `~/.cache` on
Linux, and `%LOCALAPPDATA%` on Windows. Vis reads the overrides from the environment of the gateway.
Each cache is read-write except `~/.rustup`, and default searches skip it.

To remove one cache, cover it with `jail.filesystem.deny_read` or `jail.filesystem.deny_write`.
To remove all of them, set `jail.filesystem.tool_caches: false`. A declared root keeps its own
access when it contains a cache.

### Runtime grants

Vis gives jailed processes read-only access to these host files:

- **The global Git configuration.** To let `git` work in the jail, Vis grants `~/.gitconfig`,
  `~/.config/git/config`, `~/.config/git/ignore`, `~/.config/git/attributes`, and their `include`
  files. Vis respects `XDG_CONFIG_HOME` and `GIT_CONFIG_GLOBAL`. This grant does not give access to Git credential files.

These entries are not in `session["workspace"]["filesystem_roots"]`, because default searches
skip them and they have no Python name. They do not widen access for Python filesystem tools. Explicit roots keep their access and search settings, and deny rules take precedence. After
a host toolchain change, run `/reload` to update an existing session.

Environment overrides do not grant access. Add an explicit grant for a toolchain outside the
allowed roots.

### Deny specific files

To block files even in allowed roots, set `jail.filesystem.deny_read` and `jail.filesystem.deny_write`:

```yaml
jail:
  enabled: true
  filesystem:
    allow: [sibling, reference]
    deny_read:
      - .env
      - "**/.env*"
      - ~/secrets
    deny_write:
      - deploy/production
```

Use an absolute path, a home-relative path, or a path relative to the workspace root. `*` matches
within one path segment, and `**` crosses directories. A directory rule covers its contents.
`deny_read` blocks reads and writes. `deny_write` blocks only writes.

Vis resolves symlinks and normalizes paths before it applies deny rules. A denied file stays
blocked through a different root, a relative path, or a symlink. Deny rules override allow lists,
the workspace, and runtime grants.

Host tools such as `ls` and `grep`, `py3`, and managed children apply the rules. If a call includes
one denied path, Vis rejects the entire call. For files that appear after the session starts, enforcement
depends on the platform:

| Platform | Child processes |
| --- | --- |
| macOS | Deny rules also cover new files. |
| Linux | bubblewrap mounts block files that matched at session start. Vis tools still block all paths that match a rule. |

Keep `jail.enabled` on if you need to enforce a deny rule against code that Vis starts. With the
jail off, Vis tools still reject denied paths, but Bash and `py3` can open them.

## Environment filtering

With the jail on, a child gets only these variables:

- Nonsecret defaults such as `PATH`, `HOME`, `LANG`, `TERM`, `TZ`, and `TMPDIR`.
- Project values from `.env`, `.env.local`, and the top-level `environment:` block.
- The session's proxy and CA variables.

To pass a variable that a command needs, declare it at the top level:

```yaml
environment:
  CI: {env: CI}
  BUILD_TOKEN: {keychain: vis-build}
```

With the jail off, children inherit the host environment and project values override it. Vis
always drops variables that can run code before the jail starts. For example, children never
inherit `NODE_OPTIONS` from the process that started Vis. If your project needs it, declare
`NODE_OPTIONS` under `environment:` or in `.env`. See [Environment](configuration.md#environment)
for the list of variables.

## Network egress

The gateway proxy handles HTTP, HTTPS, and proxy-aware TCP for jailed processes. The proxy
authenticates the session, resolves the host, applies the session policy, and connects to the
validated address.

Without `jail.network`, the proxy allows public destinations. These rules still apply:

- Link-local, cloud metadata, wildcard, and multicast addresses stay blocked.
- Private IPv4 ranges, CGNAT, and IPv6 ULA need `allow_private: true`.
- Loopback services remain available except on gateway control and proxy ports.

Use `allowed_domains` to list approved domains and `denied_domains` to block domains:

```yaml
jail:
  enabled: true
  network:
    allowed_domains:
      - api.github.com
      - "*.pypi.org"
    denied_domains:
      - blocked.example
    allow_private: false
```

Wildcard entries match names. Deny rules win and also block the addresses a denied host resolves
to. Use `exclude_domains` to skip TLS inspection for clients that pin certificates. The proxy
still checks hosts, ports, and SSRF rules.

### Method, path, and port rules

To restrict a host by HTTP method, path, or destination port, add a rule:

```yaml
jail:
  enabled: true
  network:
    rules:
      - host: api.example.com
        access: read-only
        allow:
          - method: POST
            path: /v1/issues/**
      - host: db.example.com
        access: full
        ports: [5432]
```

| `access` | Allowed HTTP methods |
| --- | --- |
| `read-only` | `GET`, `HEAD`, and `OPTIONS` |
| `full` | All |
| `none` | None |

Use `methods` for an explicit method list and `allow` for exceptions by method and path. `ports`
applies to HTTP CONNECT, SOCKS, and ordinary HTTP.

For HTTPS inspection, common HTTP clients get CA environment variables that name a temporary
session CA. Raw TCP uses SOCKS5 on the same proxy port. The
proxy checks the host and port but not HTTP methods or paths. If a program ignores proxy variables,
like `ssh`, configure the proxy in that program.

Some HTTP clients omit proxy credentials. Each Python worker gets its own
proxy port for that reason. The port stays assigned until the gateway stops, even if the session
ends. After 256 ports, new Python workers use the shared proxy. Clients that omit credentials then
get a 407 error until you restart the gateway.

When the gateway stops, it ends the jailed programs it started. On macOS, that includes processes
that left their parent, such as a server a script started in the background. After a crash, the
next gateway start ends these programs.

### Inbound development ports

On Linux, the child has its own network namespace. The host can reach only listed ports. On
macOS, the child shares the host network stack. The host can already reach loopback listeners
such as `localhost:5273`. To let the host connect on Linux or let other hosts connect on macOS,
list the port in `jail.network.inbound_ports`:

```yaml
jail:
  enabled: true
  network:
    inbound_ports: [5273]
```

### Local servers and child processes

On Linux, a server and client in the same jailed command can connect directly over loopback. A
service on the host's loopback interface needs the proxy because each command has its own network
namespace.

On macOS, direct loopback needs a proxy policy that allows loopback when the command starts.
Either omit `allowed_domains` or include both `localhost` and `127.0.0.1`. If a denied domain,
rule, or project network filter limits either name, the command uses the proxy instead.

The macOS jail cannot separate loopback from the host's other addresses. Direct connections may
therefore reach `::1` or a service that listens only on this computer's LAN or VPN address. Other
computers stay blocked.

Vis blocks all gateway control and session proxy ports, including those for other local gateways
that start later. The block covers both direct and proxied connections. Windows has no supported
process jail.

A jailed command can signal processes it started and their descendants, not other processes.
On Linux, that limit needs kernel 6.12 or later (Landlock ABI 6). On older kernels, the command
can signal all your user's processes. The gateway logs a warning on startup.

On macOS, `ps` does not run in the jail. To check a process you started, use `kill -0 <pid>`.

### Project network filters

A trusted Python extension can register `network_filters` for HTTP requests, responses, and SOCKS
connections. A filter exception denies the request. `/net-probe` checks host policy and registered
filters without opening a socket. In `py3`, `network_filter(...)` and `network_probe(...)` test
session-local filters without changing gateway policy. See [Registration](extension-api.md#registration).

## Platform enforcement

| Host | Enforcer | Requirement |
|---|---|---|
| macOS | Seatbelt through `libvisjail.dylib` | Bundled with the Vis Python runtime |
| Linux and WSL2 | Embedded bubblewrap through `libvisjail.so` | Bundled with the Vis Python runtime |
| WSL1 and other systems | No supported OS process jail | Use a supported host for kernel confinement |

Vis loads the library beside `libvispython`. It applies Seatbelt or bubblewrap before the child
starts. You do not need a system package, helper executable, or `PATH` entry.

On Linux, a filtered proxy policy puts the child in a private network namespace with no route.
If the proxy fails, the child loses network access rather than connecting directly. With the
jail enabled, Vis refuses to start the child if it cannot enforce the jail or lacks a known
session policy.

## Run Vis inside your own sandbox

By default, Vis puts temporary files and each Python worker's control socket in the system temp
directory, usually `/tmp`. If an evaluation runner or container blocks `/tmp`, set
`VIS_RUNTIME_DIR` to a directory in the task:

```bash
mkdir -m 700 "$TASK/runtime"
VIS_RUNTIME_DIR="$TASK/runtime" HOME="$TASK/home" vis-agent -p "Fix the failing test"
```

An engine started with the Python SDK's `Client.stdio()` inherits the SDK process's environment,
including `VIS_RUNTIME_DIR`. Vis refuses to start and reports the cause if the directory fails any of
these checks. It does not fall back to `/tmp`.

- Use an absolute path to an existing directory.
- Use a path without symlinks. On macOS, use `/private/tmp`, not `/tmp`.
- Make sure only you can write to the directory.

Inside `VIS_RUNTIME_DIR`, Vis makes a private `tmp` directory with mode 700 and keeps it. Session
commands get that directory as `TMPDIR`. Vis also makes a private directory with mode 700 for
each Python worker. It removes that directory once the worker connects or if startup fails.

Other files in `VIS_RUNTIME_DIR` stay in place. Logs and other worker state stay under `HOME`.
Host tools such as `git` and `uv` keep the environment you give Vis. Set `TMPDIR` for them separately.

A socket path can use at most 102 bytes. If the full path is longer, Vis tries a path relative
to its working directory. With a long path, start Vis in the directory that `-Duser.dir` names, or
leave `-Duser.dir` unset. If the relative path is still too long, use a shorter directory so the
worker can start.

## Executables and the credential store

To block named executables in jailed children, use `jail.deny_exec`:

```yaml
jail:
  enabled: true
  deny_exec: [curl, wget]
```

Blocking an executable does not block the operation. Use filesystem and network rules to restrict
what commands can do.

By default, jailed children cannot reach the OS credential store. Tools like `gh` and `git`
credential helpers cannot get credentials from it. To grant access, set:

```yaml
jail:
  enabled: true
  keychain: true
```

On macOS, the setting grants Keychain services and read access to the system and user keychain
databases. On Linux, it exposes the session D-Bus so the Secret Service can respond. For example,
the service can come from GNOME Keyring or KWallet.

## Diagnose the effective policy

1. Inspect `session["access"]` rather than the YAML alone. The effective deny rules are in
   `session["access"]["filesystem"]["deny_read"]` and `["deny_write"]`. The map omits empty rule
   lists and default network settings.
2. If you edited the configuration, run `/reload`. Send a message in each session that needs the
   new policy.
3. To check an egress decision, run `/net-probe METHOD URL` or `/net-probe host:port`.
4. If startup reports a missing enforcer, check the selected Python runtime for your platform's
   `libvisjail` library.

Vis resolves paths and symlinks when it builds the session environment. The policy snapshot can
reflect changes to live workspace roots. An edit to `vis.yml` does not widen existing access until
`/reload`.

## See also

- To look up `workspace`, `jail`, `environment`, and toggle keys, see [Configuration](configuration.md).
- To check which permissions apply in Python, read [Python sandbox](python-sandbox.md).
- To connect clients and configure authentication, read [Running a gateway](gateway-service.md).
