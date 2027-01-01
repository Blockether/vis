# Engine CLI

`vis` shows `vis-agent` in help and prints engine help without arguments.

## Runtime packages

`vis-agent runtime install LINK` installs an archive or a `vis-runtime-release.json` manifest.
Use a semantic version such as `1.0.0` for both the archive descriptor and the manifest.
The manifest's protocol range must cover every role in the descriptor.
For an older selection such as `1.0`, use `runtime install` to select a semantic version before using `runtime update`.
See [Install a runtime package](../resources/vis-docs/write-runtime.md#install-a-runtime-package)
for sources, approval and the manifest format.

| Command | Effect |
| --- | --- |
| `vis-agent runtime list [--json]` | List installed versions, the active selection and recorded digests. |
| `vis-agent runtime update ID [LINK]` | Select a newer release for new and saved sessions. Use the saved source if no link is given. |
| `vis-agent runtime remove ID VERSION` | Remove a managed version after confirmation. Vis refuses to remove versions owned by a bundle. |

You can install or update while the gateway runs. Restart it to use the new version.
Stop the gateway before you remove a version.
Removing the selected managed version does not select
another version.

## Launch

The `vis-agent` launcher selects the release track and finds the engine in the bundle. The launcher owns update, upgrade, switch, uninstall and desktop. The selected engine manages runtime packages. It forwards properties such as `-Duser.home=HOME`.

| Launch path | Behavior |
| --- | --- |
| Managed desktop | `ENGINE __launch desktop -- APP [ARGS...]`. The launcher still downloads and selects releases. |
| Gateway helper | Finds a daemon by canonical DB path, or attaches to `--gateway` / `VIS_GATEWAY_URL` without starting one. Otherwise re-executes `gateway start` with DB, bind host and port, token file and `VIS_GATEWAY_MANAGED=1`. Uses `VIS_HOME` or `$HOME/.vis` and writes boot output to `$VIS_HOME/logs/YYYY-MM-DD/`. |
| Child | After health and lease, inherits the terminal and cwd, `VIS_GATEWAY_URL`, `VIS_GATEWAY_TOKEN` and explicit `VIS_RUNTIME`. The token stays out of argv. On return the helper releases the lease and forwards the exit code. The daemon controls idle shutdown. |
| SDK and Companion | HTTP clients check health or capabilities, then register as needed. The SDK can own `ENGINE stdio` with `VIS_DB_PATH`. Requests and streams share stdin and stdout without an HTTP listener. |

## Shell completion

`vis-agent completion SHELL` emits bash, zsh, fish or PowerShell scripts. They call `vis-agent __complete WORD... =CURRENT` and read `VALUE<TAB>DESCRIPTION` or `!files` / `!dirs`. Candidates come from command specs, local session IDs, provider presets and installed runtime IDs. Errors return no candidates. Completion runs offline.

| Shell | `vis-agent install` and `update` destination |
| --- | --- |
| bash | `$XDG_DATA_HOME/bash-completion/completions` |
| zsh | `~/.zfunc` and marked `fpath` block in `.zshrc` |
| fish | `$XDG_CONFIG_HOME/fish/completions` |
| PowerShell | `$VIS_HOME/completion` and a marked loader in each Windows profile |

`--no-modify-path` leaves profiles alone. `uninstall` removes scripts and blocks.

## Command state

Unavailable commands exit 2 with `vis-agent: not implemented in this build` and a newline on stderr. Spec syntax errors take priority. `Raw` commands pass argv through unchanged.

| Command | State | Owner |
| --- | --- | --- |
| `help`, `version` and flag aliases | Static text for the command tree | CLI |
| `completion bash\|zsh\|fish\|powershell`, `__complete` | The script asks the binary for candidates. Not in the help, so the help stays as in Vis | CLI; dynamic values from the host |
| `gateway start` | Native foreground daemon | Host |
| `gateway status`, `gateway stop [--if-idle]` | Native discovery and HTTP; no signal escalation | Host |
| `__launch desktop` | Raw argv; discover, start, lease, run child | Host |
| `gateway pair` and `gateway start --pair` / `--advertise` | Native: pairing link, reachable hosts, router hint and terminal QR; a loopback bind is refused with a restart command | Pairing and web |
| `web` | Launch an installed web app; no bundle download | Web bundle and browser launcher |
| `-p`, `--print` | Stream one turn over the gateway, with `--json`, `--code`, `--json-schema`, `--toggles` and `--trajectory`. The trace streams and `--reasoning-effort` are not available | Engine |
| `set runtime` | Native: reads or writes `runtime` in `state.yml` | Configuration |
| `doctor` | Host checks and output, with `--purge`, `--dry-run` and `--days` | Host diagnostics |
| `python` | Raw; not implemented | Native guest host |
| Commands from plugins | Dynamic registration not implemented | Plugin registry |
| `providers list`, `status`, `limits`, `auth`, `logout` | Call the gateway provider routes; needs a provider host | Providers |
| `sessions` (lists), `sessions list`, `show`, `fork`, `delete`, `search`, `export`, `import` | Native history and gateway operations; the tables of Vis | Sessions and store |
| `projects` (lists), `projects list`, `delete` | Native history and gateway delete | Projects and store |
| `automations` (lists), `automations list`, `show`, `create`, `run`, `pause`, `resume`, `delete` | Native client over HTTP; see [Automations](AUTOMATION.md) | Automations |
| `speech models status`, `download`, `licenses`; `speech voices`, `say`, `transcribe` | Native | Batch on an inference gateway. `licenses` is local to `vis`. |
| `infer` | Native | Run a local decision model through the gateway and print JSON. |
| `decisions models status`, `download` | Native | `status` reads the gateway. `download` installs a pinned bundle locally with `vis`. |
| `plugin list`, `install`, `remove`, `sync`, `update` | Local package store or selected gateway for panels | Plugin package host |
| `mcp add`, `add-json`, `get`, `list`, `remove`, `test` | Native. `local` writes `.vis/config.yml` and `project` writes `.mcp.json`, as `claude mcp` does; the other scopes use the gateway | MCP host |
| `mcp serve` | Native: MCP over stdio with the tool of the selected runtime; each call runs a block in one session (`POST /v1/sessions/:sid/run`). Subscribers to `vis://council/changes` get notified of Council pings | MCP host |
| `mcp add-from-claude-desktop` | Native: reads `claude_desktop_config.json` of Claude Desktop under `HOME` (`APPDATA` on Windows). In a terminal, you select the servers by number; without a terminal, all servers are imported. A used name gets the suffix `_1`. `local` and `project` write the files; the other scopes use the gateway | MCP host |
| `mcp enable`, `disable`, `start`, `kill`, `auth-start`, `auth-complete`, `auth-poll`, `auth-cancel`, `auth-logout` | Native client over HTTP | MCP host |

## Plugin commands

`vis-agent plugin` manages panels on a gateway and runtime or native packages on this machine.
Review the source and permissions before passing `--trust`. Both install and update require it.
See [Installing and sharing plugins](../resources/vis-docs/plugin-packages.md).

### Gateway panels

```bash
vis-agent plugin install ./notice.visplugin --trust
vis-agent plugin list --panel
vis-agent plugin update ./notice.visplugin --trust
vis-agent plugin remove notice --panel
```

A `.visplugin` file selects the panel installer. Connect as the gateway owner.
Use a local file or a direct public HTTPS URL. Vis rejects redirects and files over 16 MiB.
Use one of these commands with a reviewed URL. Add `--sha256 DIGEST` to check a download
against a trusted SHA-256 digest.

```bash
vis-agent plugin install https://example.org/notice.visplugin --trust
vis-agent plugin update https://example.org/notice.visplugin --trust
```

The URL can omit the file extension. For `.json` files, install and update read the
contents to distinguish a panel from a native release index.

```bash
vis-agent plugin install https://example.org/notice.json --trust
vis-agent plugin update https://example.org/notice.json --trust
```

Use `--panel` only with `list` and `remove`. Omit project, global, save and Git flags for panels.
Update requires the same ID. It clears network grants and keeps a disabled panel off.
Removing a panel keeps its data.

### Runtime and native packages

```bash
vis-agent plugin install ./greeter --project --trust
vis-agent plugin install example/greeting --revision 8f4c1d2e5a9b70c3e61d84af2b5079cc31de6a04 --trust
vis-agent plugin sync --dry-run
```

| Command | Behavior |
| --- | --- |
| `plugin list` | Prints scope, name, version and kind. It includes built-ins, native packages and packages for the selected runtime. |
| `plugin install SOURCE --trust` | Uses the global scope unless you pass `--project`. For GitHub source, supply a 40-character lowercase commit SHA with `--revision`. Name the folder in the source or with `--subdirectory`. |
| `plugin install SOURCE --trust --save` | Saves a commit or local path to Vis home `state.yml`. With `--project`, updates `vis.yml` or an existing `vis.yaml` and keeps comments. Archives cannot be saved. |
| `plugin update SOURCE --trust` | Requires an installed package. Review and supply the new revision for a GitHub update. For a managed install, edit the configuration and run `plugin sync --trust`. |
| `plugin sync --dry-run` | Shows planned changes without installing. Use `--trust` to apply them and `--prune` to unlink packages removed from the configuration. |
| `plugin remove NAME` | Removes the active install and keeps a linked checkout. It refuses to remove anything if native and runtime packages share the name in this scope. |

Use `--sha256 DIGEST` for local or HTTPS ustar archives. HTTPS requires a trusted certificate
and skips redirects. `VIS_CA_CERT` adds a PEM trust bundle. Native packages can use
`github:OWNER/REPO[@TAG]`, `gitlab:GROUP/REPO[@TAG]`, S3, HTTPS and local release indexes.
Unattended native installs require `--sha256` for the archive or local directory tree.

### Offline checks

With the core runtime staged, `vis-agent plugin install ./greeter --trust` installs
`vis-greeter@1.0.0` from source. `vis-agent plugin list` includes the global Python row.
Removing `vis-greeter` leaves its checkout intact. A missing name returns exit code 2.
Without the runtime, the error names the missing runtime.

A receipt records `name`, `version`, `source`, `repository_url`, `revision` and `subdirectory`.
Empty preparation adds no `prepared_artifact`. Trusted sync can restore a removed approval
for an unchanged snapshot. The fixture runtime prepares files without running its entry.

### Shell attachment

`vis-agent plugin bash attach ID [--socket PATH]` opens an owned shell in the operator's terminal. Ctrl-] detaches and leaves the child running. The Bash result gives the command only with a private socket. `VIS_BRIDGE_DIR` overrides the default `bridge` under Vis home.

[`POST /v1/admin/drain` and turn recovery](TURN-JOIN.md)

## Local inference

Vis runs speech and decision models locally. Install pinned weights before using a model.

| Task | Example |
| --- | --- |
| Gateway speech models | `vis speech models download --gigaam --pokka` |
| Gateway batch speech | `vis speech say "Hello" --out hello.wav` or `vis speech transcribe hello.wav` |
| Default decision model (Q8_0) | `vis decisions models download`, then `vis decisions models status` |
| Liquid AI decision models (Q8_0) | `vis decisions models download --model d1-omni-600M --accept-license` or `vis decisions models download --model d1-3B --accept-license` |

`d3-edge` is the default and accepts text and JSON. Review the LFM Open License for
[`d1-omni-600M`](https://huggingface.co/LiquidAI/d1-omni-600M-GGUF/blob/8eb2d2a1c5404bba8a34a88bd8e159c242197d51/LICENSE)
or [`d1-3B`](https://huggingface.co/LiquidAI/d1-3B-GGUF/blob/bb1e436ea78eb96a3f1acb6da865f70c2fbeb563/LICENSE)
before passing `--accept-license`. See [Decision models](../resources/vis-docs/decision-models.md) for request examples.

Use `vis infer` for scores or choices, not generated text:

```sh
vis infer --task routing --state "I was billed twice" --criteria '["billing","support"]'
vis infer --image photo.png --questions '{"plant":{"type":"noul","instructions":"Is this a plant?"}}'
vis infer --audio clip.wav --task intent
```

Pass plain text with `--state` or a JSON string, array or object with `--state-json`.
You can omit state with media. Use `--task` with `--criteria` for routing or tool selection,
or pass a `--questions` JSON object instead. Repeat `--image` for up to four PNG or JPEG
files, or use `--audio` for one WAV instead. The request limit is 8 MiB after encoding.

The default is `d3-edge` for text and `d1-omni-600M` for media. Use `--model` to
select an installed model. To use D3 Edge for images, first run
`vis decisions models download --model d3-edge --projector`, then pass `--model d3-edge`.
D3 Edge does not accept WAV. With `--gateway`, Vis reads files from this machine and
sends their contents to that gateway.

`--voice` selects a voice from `vis speech voices`.

## Native host limits

| Area | Behavior |
| --- | --- |
| Attach | HTTP only, with proxy base paths. Discovery tokens stay on loopback. Health precedes protocol check. |
| Start and stop | Status and stop never start a daemon. Local launch can replace a confirmed idle managed daemon of another build or older release and signals only a proven DB owner. PID start-time proof, authenticated orphan recovery and legacy stop escalation are unavailable. `VIS_GATEWAY_START_PORT=0` asks for an assigned port. Use it to isolate a launcher or test. Default managed port is `7890`. |
| Legacy pairing | Foreground `--pair` prints a `vis://gateway` link and terminal QR. `--advertise` or `VIS_GATEWAY_ADVERTISE` sets a public proxy URL. Keep the pairing link private, like a token. |
| VIS-FED REMOTE | For a trusted HTTPS proxy, explicitly pass `--advertise https://office.example` to `gateway start --identity=remote --key-store=passphrase`. The environment alone cannot enable it. See [proxy requirements](PORTABILITY.md#vis-fed-operator-boundary). |
| Companion | `web` opens the external build from `VIS_WEB_DIR` or `vis-web` next to the engine. A remote gateway can serve its own. Install the bundle separately. `--no-open` prints a link with an expiring code. The browser owns the connection after launch. |
| Print | The plain path needs a turn host, streams Markdown to stdout and ends in a newline. `--code` prints typed answer code. A prose-only answer prints an error to stderr and exits 1. `--json-schema` checks the schema before the turn, asks for one JSON answer and allows two correction turns. `--toggles` applies session settings for the run and restores saved values. `--trajectory` writes private session ATIF. Trace streams and `--reasoning-effort` return the unavailable error. |
| MCP | Select `--scope user` for gateway globals or `--scope session` with `--target-id`. List and get show saved connection state without secrets or a fresh probe. `add`, `add-json` and `remove` edit local or project files without the gateway. |
| Missing host work | Worker and plugin startup and runtime configuration, service lease cleanup and scheduler wakeups still need their owners. Dynamic channel and plugin help, provider status help, live request lease replay and long remote heartbeats are unavailable. |
