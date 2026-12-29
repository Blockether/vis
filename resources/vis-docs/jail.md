# Process jail and network policy

The process jail limits file, environment, and network access for managed commands. It defaults to
off. The [Python sandbox](python-sandbox.md) has its own checks.

## Enable the jail

Set `jail.enabled` on a [supported host](#platform-enforcement).

```yaml
jail:
  enabled: true
```

After edits, run `/reload` in each session that needs the change. Send a message to apply it.

| Inspect or set | Effect |
| --- | --- |
| `ctx["access"]` | `jailed`, `changes_require`, and any `deny` and `network` rules |
| `ctx["filesystem"]["lib"]` | The path and optional description of the named root. |
| `ctx["access"]["filesystem"]["lib"]` | Access by root ID: `read-only` or `read-write`. Deny rules still apply. |
| `toggles.bash: false` | Disables the shell and the session process APIs. |

## What the jail confines

| Execution path | Enforcement |
| --- | --- |
| Session shell commands and subprocesses | OS jail and gateway egress policy |
| `py3` | When enabled, CPython guards for files, processes, and sockets. HTTP uses gateway policy. |
| Trusted Python extensions and their own subprocesses | Host code outside this jail. Review extensions like build scripts. |

Extensions can start `Shell(command, is_jailed=True)`. Each child gets the merged policy at launch.
[`ext.grant(...)`](extension-api.md#toolchain-grants) adds fixed paths such as JDKs or caches only
to that extension's jailed children.

## Filesystem access

Jailed commands can write to the session root and to a private temp directory. Declare extra roots in
`filesystem.roots` and add their IDs to `jail.filesystem.allow`.

Jailed sessions do not share their temp directories. `TMPDIR` names the private directory. Bash commands
also get `TMP` and `TEMP`. The model sees the directory as `session_tmp`. `/tmp` depends on the system:

| System | `/tmp` in the jail |
| --- | --- |
| Linux with user namespaces | The private directory of the session. If the project, another granted path or a deny rule is in `/tmp`, `/tmp` is closed. |
| Linux with Landlock, macOS | Closed. Use `TMPDIR`. |

Without the jail, sessions use the `/tmp` of the host.

With Landlock, commands of a session cannot use `/dev/shm`, because all sessions would share it.
Programs that need POSIX shared memory or semaphores fail there. `Pool`, `Queue` and
`Lock` of `multiprocessing`, and `ProcessPoolExecutor`, raise `PermissionError`. `subprocess` and threads work.
Use Linux with user namespaces if you need them: `/dev/shm` is private there. Approved host programs
still get `/dev/shm` with Landlock, shared with other sessions and the host.

```yaml
filesystem:
  roots:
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

Use absolute or home-relative paths. Allowed roots keep their `access`. Other roots are blocked
except for [runtime grants](#runtime-grants), [tool caches](#tool-caches), and Vis state.

| Setting | Effect |
| --- | --- |
| `when.os`, `when.exists`, `optional: true` | Allow roots that exist only on some hosts. Their IDs can stay in `allow` when absent. Unknown IDs raise errors. |
| `search: false` | `grep` skips the root by default. Search it by path. |
| `VIS_HOME` | State directory, `~/.vis` by default. Jailed commands can read it but not write to it. Credentials, keys, `state.yml` and the database stay closed. `grep` skips it by default. |

### Tool caches

Vis grants these caches automatically, so that a session can install dependencies. It makes a
missing folder when the program is on `PATH`. It reads overrides from the gateway environment.
Caches are writable and skipped in default searches.

| Tool | Directory | Override |
| --- | --- | --- |
| npm | `~/.npm`, or `%LOCALAPPDATA%\npm-cache` on Windows | `npm_config_cache` |
| pnpm | `~/Library/pnpm/store`, `~/.local/share/pnpm/store`, or `%LOCALAPPDATA%\pnpm\store` | `npm_config_store_dir`, `PNPM_STORE_DIR` |
| Yarn | Platform cache and `~/.yarn/berry`, or `%LOCALAPPDATA%\Yarn\Berry` on Windows | `YARN_CACHE_FOLDER`, `YARN_GLOBAL_FOLDER` |
| Bun | `~/.bun/install/cache` | `BUN_INSTALL_CACHE_DIR`, `BUN_INSTALL` |
| Deno | `~/.deno` and platform cache | `DENO_DIR` |
| uv | `~/.cache/uv`, or `%LOCALAPPDATA%\uv\cache` on Windows | `UV_CACHE_DIR` |
| pip | Platform pip cache | `PIP_CACHE_DIR` |
| Poetry | Platform `pypoetry` cache, with the virtualenvs in it | `POETRY_CACHE_DIR` |
| Pipenv | Platform `pipenv` cache | `PIPENV_CACHE_DIR` |
| Cargo | `~/.cargo/registry` and `~/.cargo/git` | `CARGO_HOME` |
| Go | `~/go/pkg/mod` | `GOMODCACHE`, `GOPATH` |
| Maven | `~/.m2/repository` and `~/.m2/wrapper` | |
| Clojure Git libraries | `~/.gitlibs` | `GITLIBS` |
| Leiningen | `~/.lein/self-installs` | `LEIN_HOME` |
| nvm | `versions`, `alias` and `.cache` in `~/.nvm` | `NVM_DIR` |
| Gradle | `~/.gradle/caches` | `GRADLE_USER_HOME` |

A session can read and run the versions that these managers installed, but not change them:
rustup, nvm, pyenv, asdf, mise, fnm, Volta, SDKMAN and the rest of `~/.lein`. Their variables,
such as `RUSTUP_HOME` or `PYENV_ROOT`, name other folders.

| Platform | Cache base |
| --- | --- |
| macOS | `~/Library/Caches` |
| Linux | `XDG_CACHE_HOME` or `~/.cache` |
| Windows | `%LOCALAPPDATA%` |

The jail always grants `~/.cache` read-write, and `XDG_CACHE_HOME` too when it names another
folder. Vis makes them when they are missing, also with `tool_caches: false`.

Block cache access with `jail.filesystem.deny_read` or `jail.filesystem.deny_write`. Turn off the
other automatic grants with `jail.filesystem.tool_caches: false`. Declared roots keep their access.

### Runtime grants

Jailed processes can read global Git config and includes: `~/.gitconfig`, `~/.config/git/config`,
`~/.config/git/ignore`, and `~/.config/git/attributes`. Vis respects `XDG_CONFIG_HOME` and
`GIT_CONFIG_GLOBAL`. Git credential files stay private.

Built-in caches may appear in `ctx["filesystem"]` without a grant. They stay out of default searches and add no access for Python file tools. Explicit roots
keep their settings. Deny rules win.

After toolchain changes, run `/reload`. For toolchains outside allowed roots, grant the paths
explicitly. Environment overrides alone give no access.

### Deny specific files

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

`jail.filesystem.deny_read` blocks reads and writes. `jail.filesystem.deny_write` blocks writes
only. Use absolute, home-relative, or session-relative paths. `*` stays within a segment, `**`
crosses directories, and directory rules cover contents.

Vis normalizes paths and resolves symlinks. Denies win over allowed roots, the session root, and
runtime grants. One denied path blocks the whole call in tools like `ls`, `grep`, and `py3`, or
in managed children.

| Enforcement | New files |
| --- | --- |
| macOS | Deny rules cover new files. |
| Linux | Namespace mounts cover matches at session start. Vis tools enforce every matching rule. |
| Jail off | Vis tools still enforce denies. Bash and `py3` can open denied paths. |

### Environment filtering

| Jail | Child environment |
| --- | --- |
| On | `HOME`, a `PATH` of the project `.venv`, `~/.cargo/bin`, the gateway `PATH`, Homebrew and `/usr/bin:/bin`, gateway variables without secret, proxy, loader or `VIS_*` names (such as `JAVA_HOME`, `LANG`, `TZ`), project values (`.env`, `.env.local`, top-level `environment:`), and session proxy and CA variables |
| Off | Gateway environment with project overrides |

The gateway environment includes your [login shell environment](gateway-service.md#login-shell-environment).

Vis always drops inherited variables that could run code before jail setup. Declare needed values
such as `NODE_OPTIONS` in [`environment:`](configuration.md#environment) or `.env`.

```yaml
# ~/.vis/config.yml
environment:
  CI: {env: CI}
  BUILD_TOKEN: {keychain: vis-build}
```

## Network egress

Jailed HTTP, HTTPS, and proxy-aware TCP use the gateway proxy. It authenticates the session,
resolves the host, checks policy, and connects to the validated address.

| Destination without `jail.network` | Policy |
| --- | --- |
| Public | Allowed |
| Link-local, cloud metadata, wildcard, or multicast | Blocked |
| Private IPv4, CGNAT, or IPv6 ULA | Requires `allow_private: true` |
| Loopback | Allowed except gateway control and proxy ports |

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

Wildcards in `allowed_domains` and `denied_domains` match names. Denies win and block the resolved
addresses too. Use `exclude_domains` to skip TLS inspection for certificate pinning. Hosts, ports,
and SSRF checks still apply.

### Method, path, and port rules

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
| `read-only` | `GET`, `HEAD`, `OPTIONS` |
| `full` | All |
| `none` | None |

Use `methods` for an explicit list, `allow` for method and path exceptions, and `ports` for HTTP
CONNECT, SOCKS, and HTTP.

| Client or event | Proxy and cleanup |
| --- | --- |
| Common HTTPS clients | Environment variables point to a temporary session CA for inspection. |
| Raw TCP | SOCKS5 on the same proxy port checks hosts and ports only. Configure it explicitly in tools like `ssh` that ignore proxy variables. |
| Python clients without credentials | One port per worker stays assigned until gateway shutdown, even after session end. After 256 ports, new workers use the shared proxy and unauthenticated clients get HTTP 407. Restart the gateway to free ports. |
| Gateway shutdown | Stops jailed commands it started. On macOS, this includes detached children. After a crash, the next start cleans them up. |

### Inbound development ports

Set `jail.network.inbound_ports` to allow host access to a jailed listener on Linux, or access from
other hosts on macOS. macOS shares the host stack, so the host can already reach loopback listeners
such as `localhost:5273`.

```yaml
jail:
  enabled: true
  network:
    inbound_ports: [5273]
```

### Local servers and child processes

| Host | Loopback |
| --- | --- |
| Linux | Each command has its own network namespace. A server and client in the same command can connect directly. Host loopback needs the proxy. The host can reach only listed inbound ports. |
| macOS | Direct access needs a proxy policy that allows loopback at command start. Omit `allowed_domains` or include both `localhost` and `127.0.0.1`. A deny, rule, or project filter on either sends traffic through the proxy. Direct access can reach `::1` or local LAN or VPN addresses, with other hosts blocked. |
| Windows | No supported process jail. |

All gateway control and session proxy ports are blocked direct and proxied, even for local gateways
started later.

Jailed commands can signal only the processes they start and their descendants. Linux needs kernel
6.12 (Landlock ABI 6) or newer. On older kernels, commands can signal all your user's processes, and
the gateway warns on startup. On macOS, use `kill -0 <pid>` to check a child because `ps` cannot run
in the jail.

### Project network filters

Trusted extensions can register [`network_filters`](extension-api.md#registration) for HTTP requests
and responses and SOCKS connections. Filter exceptions deny requests. In `py3`, `network_filter(...)` and `network_probe(...)` test
session filters without changing gateway policy.

## Platform enforcement

| Host | Enforcer |
| --- | --- |
| macOS | Seatbelt via `libvisjail.dylib` |
| Linux and WSL2 | Namespaces or Landlock via `libvisjail.so` |
| WSL1 and other systems | Use a supported host for kernel confinement. |

Vis ships the library with the gateway. The gateway checks the library and applies the jail before
starting a child. It needs no system package, helper executable, or `PATH` entry. With the jail on,
Vis refuses to start a child if enforcement fails or its session policy is unknown.

Linux needs trusted procfs, executable sealed memory files and a launcher with
`PR_GET_DUMPABLE` returning `1`. Vis refuses other settings rather than changing them.
Keep `/usr` read-only. A missing write-denied path under a writable directory
can prevent a namespace launch.

On Linux, filtered proxy policy uses a private network namespace without routes. A proxy failure
cuts network access.

### Extension host programs

A host program in an extension's `permissions.executables` runs in its own jail by default, even when
the session jail is off. Its profile comes only from that entry: private home and temporary
directory, its `files`, its `network` and its `display` flag.
[Run a host program](extension-packages.md#run-a-host-program)

| Host | Program jail |
| --- | --- |
| macOS | Seatbelt. Adds shared memory, Mach service registration, IOKit, system preferences and a short list of system services that browsers need. `display: true` allows every Mach service. |
| Linux | Landlock program mode: like the shell mode, plus Unix sockets, `setsid` and writes to `/dev/shm`. Landlock does not stop a connection to an existing Unix socket by path. |

A program with `jail: false` is not sandboxed.

## Run Vis inside your own sandbox

Vis puts temp files and Python control sockets in system temp, usually `/tmp`. On Linux, the private
directory of a jailed session is in `/var/tmp` when system temp is in `/tmp`. Set `VIS_RUNTIME_DIR` if
these paths are blocked.

```bash
mkdir -m 700 "$TASK/runtime"
VIS_RUNTIME_DIR="$TASK/runtime" HOME="$TASK/home" vis-agent -p "Fix the failing test"
```

SDK `Client.local()` inherits `VIS_RUNTIME_DIR` and other environment variables. Use an existing
absolute directory without symlinks, writable only by you. On macOS use `/private/tmp` in place of
`/tmp`. A failed check stops startup and reports the cause.

| Path or limit | Behavior |
| --- | --- |
| `VIS_RUNTIME_DIR/tmp` | Private directory, mode 700. Vis keeps it and sets `TMPDIR` for session commands. |
| Python worker directory | Private, mode 700. Removed on connection or startup failure. |
| Other files | Stay in place. Logs and other worker state stay under `HOME`. |
| Host tools like `git` and `uv` | Keep their environment. Set their `TMPDIR` separately. |
| Socket path | Up to 102 bytes. Vis tries a path relative to its working directory if the full path is too long. Use a shorter directory if the relative path still exceeds the limit. |

## Secrets

The gateway keeps secrets and shows them to a model only as `[secret:NAME]`. It masks requests,
tool output, MCP output and each request before it leaves for the provider. It does this
only in a session with the jail on. The prompt injection check runs independently.

- A value goes back only into a jailed process: a runtime block, or bash started from one. With
  the jail off, a call that names a secret fails. An MCP server over HTTP gets a secret only when
  the host of its URL is on the host list of that secret.
- A block can list secrets with `secrets.list` and read one with `secrets.get`. A model cannot
  store or delete a secret. The person can, through the Companion or the HTTP routes.
- Values sit in the database, sealed with ChaCha20-Poly1305. The key file `secret.key` sits next
  to it with owner-only access. The gateway moves the values to a new key every 2 days.
- A secret lives at most 3 days. Set `jail.secrets_retention_days` (1 to 3) globally or per
  project; the shorter one wins. Deleting a session deletes its secrets; archiving keeps them.
- `jail.secrets_redact: false` in the global configuration turns masking off.

```yaml
jail:
  enabled: true
  secrets_retention_days: 1
```

## Prompt injection in tool results

The gateway checks text from tools and MCP sampling requests before it sends that text to a
model. This check also runs with the jail off. It runs after secret masking when masking is on.
It does not scan images, audio or document bytes.

For example, if a file tells the model to ignore prior instructions, the gateway can replace
the entire tool result with a notice. The transcript stays intact. For the rest of that run,
blocks cannot use `secrets.get` and calls cannot insert secrets without a host list. A secret
with a host list still needs a matching destination. The gateway reuses checks of identical masked text across turns, but applies each
result to the current run. The check can miss instructions or flag harmless text. Keep the jail and network
rules in place.

Set `jail.injection_guard` in the global configuration and restart the gateway:

- `auto` (default): use the built-in rules and the local classifier if installed. Without a
  classifier, the rules still run. Any nonempty tool or sampling text then restricts secret
  access as above, even if the rules let the text through.
- `rules`: use only the built-in rules. A clean result does not restrict secret access.
  If a guide mentions a command, a URL and a password in unrelated sections, Vis can
  pass the text through but still restrict access to secrets for that run.
- `model`: require the classifier as well as the rules. Without it, a request that needs a
  check fails.
- `off`: skip this check. Secret masking has its own switch.

When checking, the gateway withholds a text part larger than 1 MiB rather than sending an
unchecked tail. If scoring fails, it stops the request.

### Which text gets checked?

The gateway uses the source of each message, not a phrase in the message. It checks tool
results even when the history replays a result as plain text. It also checks text supplied
by an MCP server for sampling. It skips ordinary user and assistant messages. A check does
not open a permission prompt.

### Horizon Small

With `model`, the gateway looks for `models/injection.vbrt` under the Vis home. If it is
missing, the gateway downloads Horizon Small (149 MB) from the Vis assets pack at startup.
It checks the size and SHA-256 digest before installing the file. It never replaces a
mismatched file. `auto` can use the installed model but does not download one.

To supply your own Vis BERT or ModernBERT classifier (up to 320 MiB), put it at the same
path and set `jail.injection_model_sha256` to its trusted digest (64 lowercase hex digits).
An explicit pin disables downloads. Restart the gateway after changing the file or settings.

## Executables and the credential store

Use `jail.deny_exec` to block named executables. Use file and network rules to restrict the
operations themselves.

```yaml
jail:
  enabled: true
  deny_exec: [curl, wget]
```

Jailed children such as `gh` and Git credential helpers cannot reach the OS credential store by
default. To grant access, set `jail.keychain: true`.

```yaml
jail:
  enabled: true
  keychain: true
```

| Host | Access |
| --- | --- |
| macOS | Keychain services and read access to system and user keychain databases |
| Linux | Session D-Bus for Secret Service, e.g. GNOME Keyring or KWallet |

## Diagnose the effective policy

1. Check `ctx["access"].get("deny", {})` for `read`, `write`, and `exec`. The map omits empty
   rules and default network settings.
2. After editing `vis.yml`, in each session run `/reload` and send a message. Vis resolves paths
   and symlinks when building the session environment. The snapshot can reflect live root changes.
   To widen access after a YAML edit, reload.
3. If the enforcer is missing, check the selected Python runtime for your platform's `libvisjail`
   library.

- [Configuration keys](configuration.md)
- [Client connections and authentication](gateway-service.md)
