# Engine CLI

Both executable names use the `vis-agent` command text. The engine is
not the public launcher. With no arguments, both binaries print engine help.

## Launch

The installed `vis-agent` launcher selects the release track and finds the
engine and `vis-tui` in the selected bundle. In older layouts, it can find
the TUI in the state bundle or on `PATH`. Keep this order in the installer.
The launcher owns update, upgrade, switch, runtime, uninstall, and desktop.
It forwards properties such as `-Duser.home=HOME`. The engine does no track
selection or installer work.

For a managed local terminal, the launcher calls
`ENGINE gateway tui -- TUI -Duser.home=HOME [TUI_ARGS...]`. Keep the `--`:
every later word belongs to the child. For a remote target, help, version,
or `--check-audio`, the launcher can start the TUI without the local helper.
The desktop launcher uses `ENGINE gateway desktop -- APP [ARGS...]` when it
needs a local gateway. It retains control of release download and selection.

The helper checks the local registry by canonical DB path, or attaches
to the explicit `--gateway` or `VIS_GATEWAY_URL` without starting a server.
A local start re-executes the same engine with `gateway start`, the DB, bind
host and port, and token file. It sets `VIS_GATEWAY_MANAGED=1`, uses the
selected `VIS_HOME` (or `$HOME/.vis`), and writes boot output under
`$VIS_HOME/logs/YYYY-MM-DD/`. The parent checks health and acquires a
client lease. It passes `VIS_GATEWAY_URL`, `VIS_GATEWAY_TOKEN`,
`VIS_TUI_LOCAL_GATEWAY` (empty for remote), and the explicit `VIS_RUNTIME`
to the terminal child. No token goes in the child argument list. The child
inherits the terminal and working directory. The helper releases its lease
on return and passes the child's exit code to the launcher. The daemon
controls idle shutdown.

Over HTTP the SDK and Companion remain separate clients. Their connection
negotiation starts with the existing health or capability route, then a
client registration when needed. The SDK-owned subprocess calls `ENGINE stdio` with `VIS_DB_PATH`. It owns
stdin and stdout. It can multiplex requests and event streams on that pipe.
There is no HTTP listener for `stdio`.

## Shell completion

`vis-agent completion SHELL` writes a script for bash, zsh, fish or
PowerShell. The script sends the words before the cursor to
`vis-agent __complete WORD... =CURRENT` and shows the lines that it gets
back (`VALUE<TAB>DESCRIPTION`; `!files` or `!dirs` asks for paths). The
candidates come from the command specifications. Session IDs come from the
local store, provider IDs from the presets, runtime IDs from the installed
runtime packages. The binary opens no network connection for completion, and
an error gives no candidates.

`vis-agent install` and `update` write the scripts: bash in
`$XDG_DATA_HOME/bash-completion/completions`, zsh in `~/.zfunc` with a marked
`fpath` block in `.zshrc`, fish in `$XDG_CONFIG_HOME/fish/completions`, and
on Windows a script in `$VIS_HOME/completion` that a marked block in each
PowerShell profile loads. `--no-modify-path` keeps the profiles unchanged.
`uninstall` removes the scripts and the blocks.

## Command state

A command that is not available returns exit **2** and writes only
`vis-agent: not implemented in this build` with a newline to stderr.
Syntax errors have priority over this error where the command spec checks
syntax. `Raw` commands preserve the exact arguments for their owner to parse.

| Command | State | Owner |
| --- | --- | --- |
| `help`, `version` and flag aliases | Static text for the command tree | CLI |
| `completion bash\|zsh\|fish\|powershell`, `__complete` | The script asks the binary for candidates. Not in the help, so the help stays as in Vis | CLI; dynamic values from the host |
| `gateway start` | Native foreground daemon | Host |
| `gateway status`, `gateway stop [--if-idle]` | Native discovery and HTTP; no signal escalation | Host |
| `gateway tui`, `gateway desktop` | Raw argv; discover, start, lease, run child | Host |
| `gateway pair` and `gateway start --pair` / `--advertise` | Native: pairing link, reachable hosts, router hint and terminal QR; a loopback bind is refused with a restart command | Pairing and web |
| `web` | Launch an installed web app; no bundle download | Web bundle and browser launcher |
| `stdio` | Owned SDK transport | Host |
| `-p`, `--print` | Stream one turn over the gateway, with `--json`, `--code`, `--json-schema`, `--toggles` and `--trajectory`. The trace streams and `--reasoning-effort` are not available | Engine |
| `set runtime` | Native: reads or writes `runtime` in `state.yml` | Configuration |
| `doctor` | Host checks and output, with `--purge`, `--dry-run` and `--days` | Host diagnostics |
| `python` | Raw; not implemented | Native guest host |
| `channels` and extension-contributed commands | Dynamic registration not implemented | Extension registry |
| `providers list`, `status`, `limits`, `auth`, `logout` | Call the gateway provider routes; needs a provider host | Providers |
| `sessions` (lists), `sessions list`, `show`, `fork`, `delete`, `search`, `export`, `import` | Native history and gateway operations; the tables of Vis | Sessions and store |
| `projects` (lists), `projects list`, `delete` | Native history and gateway delete | Projects and store |
| `automations` (lists), `automations list`, `show`, `create`, `run`, `pause`, `resume`, `delete` | Native client over HTTP; see [Automations](AUTOMATION.md) | Automations |
| `speech models status`, `download`, `licenses`; `speech voices`, `import`, `forget`, `say`, `transcribe` | Native | Batch on an inference gateway. `licenses` is local to `vis`. In `vis-micro`, the gateway commands show the gateway's typed absence, and `licenses` exits 2 with a local model error. |
| `decisions models status`, `download` | Native | `status` reads the gateway. `download` installs a pinned bundle locally with `vis`; `vis-micro` exits 2 with a local model error. |
| `extension list`, `install`, `remove`, `sync`, `versions`, `update`, `rollback` | Native package store on macOS and Linux | Extension package host |
| `mcp add`, `add-json`, `get`, `list`, `remove`, `test` | Native. `local` writes `.vis/config.yml` and `project` writes `.mcp.json`, as `claude mcp` does; the other scopes use the gateway | MCP host |
| `mcp serve` | Native: MCP over stdio with the tool of the selected runtime; each call runs a block in one session (`POST /v1/sessions/:sid/run`) | MCP host |
| `mcp add-from-claude-desktop` | Native: reads `claude_desktop_config.json` of Claude Desktop under `HOME` (`APPDATA` on Windows). In a terminal, you select the servers by number; without a terminal, all servers are imported. A used name gets the suffix `_1`. `local` and `project` write the files; the other scopes use the gateway | MCP host |
| `mcp enable`, `disable`, `start`, `kill`, `auth-start`, `auth-complete`, `auth-poll`, `auth-cancel`, `auth-logout` | Native client over HTTP | MCP host |

Use `extension install SOURCE --trust --save` to save a Git commit or a local
package directory. The default scope writes `state.yml` in Vis home.
`--project` writes `vis.yml` or the existing `vis.yaml` and keeps its comments.
An archive is not a saved source. For local or HTTPS ustar archives, use
`--sha256 DIGEST`. HTTPS must use a trusted certificate and does not follow
redirects. Set `VIS_CA_CERT` to add a PEM trust bundle.

## Extension CLI results

`extension-center-sync.py` checks these cases with separate, empty homes. No
gateway or provider runs. Each cell gives the exit code and output. `M` is
stderr `vis-agent: Runtime "python" is not available for extensions.`
followed by a newline. Stdout is empty unless the table shows it.

| `extension` arguments | Result |
| --- | --- |
| `list` | `2`, M |
| `install ./not-present` | `2`, M |
| `remove missing` | `2`, M |
| `sync` | `2`, M |
| `sync --dry-run` | `2`, preview on stdout, M on stderr |
| `versions invalid` | `2`, M |
| `update invalid` | `2`, M |
| `rollback invalid` | `2`, M |
| `enable missing` | `2`, unknown command and parent help on stdout |
| `disable missing` | `2`, unknown command and parent help on stdout |

With the pinned runtime installed, the CLI gives the outputs below.
`sync --dry-run` also prints a preview. The cases do not call a model.

| `extension` arguments | Exit | Output |
| --- | ---: | --- |
| `list` (before install) | 0 | stdout: `No packages installed for python.` |
| `install ./greeter --trust` | 0 | stdout: `Installed vis-greeter@1.0.0 (source). Start Vis or reload to load the extension.` |
| `list` (after install) | 0 | stdout: `global  vis-greeter  1.0.0` |
| `versions invalid` | 2 | stderr: `vis-agent: Use a GitHub owner/repository or Extension Center listing.` |
| `sync --dry-run` | 0 | stdout: preview and `Checked 0 package(s) in <elapsed> ms; 0 failed.` |
| `remove vis-greeter` | 0 | stdout: `Removed vis-greeter@1.0.0 (source). The active link was removed. Its source is unchanged.` |
| `remove missing` | 2 | stderr: `vis-agent: No active installation matches this extension.` |

The preview starts with `Legacy extension inventory. A candidate is not an
approval.`. Then it prints `global`, two spaces, the JSON-quoted global
extensions path and `  No old entries.` on the next line. The project lines
have the same form with `project` and the workspace path. In the table,
`<elapsed>` is the time that the CLI measures.

The local greeter snapshot receipt contains `name`, `version`, `source`,
`repository_url`, `revision`, and `subdirectory`. Its empty preparation
adds neither a review line nor a `prepared_artifact` field. A non-empty
preparation is recorded in the approval, not in the snapshot receipt.
The Center test checks both receipt shapes and recomputes the digests with
the stored byte layout. For the `fixture` runtime, it removes an
approval and checks that trusted sync restores it without changing the
snapshot. It also checks that a changed source cannot reapprove that version.
The installer test installs and removes the alternate
`guest/entry.ext#fixture.core` entry. The test runtime prepares files but does
not execute that entry.

The reviewed runtime package declaration has no CLI callback entry, so
extensions cannot add CLI commands. These cases do not cover live approved
releases or all prompt and model inventories.

`extension bash attach ID [--socket PATH]` connects the operator's terminal
to an owned local shell. Ctrl-] detaches without stopping the child. The
Bash result includes the command only when the gateway can bind a private
socket. Set `VIS_BRIDGE_DIR` to use a short path instead of the default
`bridge` directory in Vis home.

`POST /v1/admin/drain` is an HTTP operation, not a CLI command. It checks the optional time bounds and can answer for the idle base
gateway. The engine turn owner must connect turn parking, rejection of new
turns, and durable restore before routing live work through drain or stop.

## Local inference

Build `vis` with `--features full`. Stage the sidecars with `bin/stage-inference <target-triple>` and install the `inference/` directory next to `vis`. For a test build, set `VIS_INFERENCE_LIB_DIR` to the staged directory. `vis-micro` does not load these libraries. If the sidecars cannot open, the server starts without an inference port.

Speech uses the gateway's model store. For example, run `vis speech models download --parakeet`, `vis speech models download --piper`, `vis speech say "Hello" --out hello.wav`, or `vis speech transcribe hello.wav`. `vis speech import clip.wav --name Example` and `vis speech forget example` change the gateway's Pocket voice catalog. For Laya INT8, run `vis decisions models download --model laya-typed-decisions --precision int8` locally, then read `vis decisions models status`.

Selecting an opt-in Piper voice with `--voice` does not accept its license. A client must obtain consent and send `is_license_accepted=true` to the speech model route.

Batch Parakeet, Piper and Pocket have a Sherpa path. The direct decision runner supports Laya. VibeVoice, Qwen, the other decision graph runners and the live PCM worker are not available in this slice.

## Native host limits

- This client attaches over HTTP only; TLS attach is not available. It keeps
  a proxy base path. It does not send a local discovery token off loopback.
- Status and stop do not start a daemon. The attach helper probes health then
  asserts the protocol. Local start can replace a confirmed idle managed
  daemon that runs an older release or a different build. It never signals a
  process it cannot prove owns the DB. PID start-time proof, authenticated
  orphan recovery and legacy stop escalation are not available.
- `VIS_GATEWAY_START_PORT=0` permits a managed gateway on an assigned port
  in an isolated launcher or test. Normal managed start uses port `7890`.
- The native process still needs the worker/extension startup phases and
  runtime configuration, service lease cleanup, and scheduler wakeups from
  their owners. With `--pair`, a foreground gateway prints a `vis://gateway`
  link and its terminal QR code. `--advertise` (or `VIS_GATEWAY_ADVERTISE`) can give a public proxy URL.
  Treat the pairing link as a credential. Do not copy it to logs or tickets.
- `web` uses an external Companion build at `VIS_WEB_DIR` or `vis-web` next to
  the engine. A remote gateway can serve its own build. The engine includes
  no web assets and does not download the build. `--no-open` prints a launch
  link with an expiring code. The browser owns its connection after launch.
- The plain print path writes Markdown chunks to stdout and ends with a new
  line. It needs a connected turn host. `--code` prints typed answer code,
  not evaluated tool source. If the answer has only prose, it writes an
  error to stderr and exits with status 1. `--json-schema` checks
  the schema before the turn, asks for one JSON answer and sends up to two
  correction turns. `--toggles` sets session settings
  for the run; a saved session gets its prior values back. `--trajectory`
  writes the session ATIF document of the gateway as a private file. The
  trace streams and `--reasoning-effort` return the not-implemented error.
- `mcp` can manage the selected gateway's servers. To add a server to its
  global state, select `--scope user`. Targeted writes can use `--scope
  group` or `--scope session` with `--target-id`. List and get report the
  gateway's connection state and do not print secret values. They do not
  check each server again. `add`, `add-json` and
  `remove` edit the local and project files without the gateway. The CLI does
  not import Claude Desktop settings.
- Dynamic channel/extension help, the provider status help section, live
  request lease replay and long remote heartbeats are not available.
