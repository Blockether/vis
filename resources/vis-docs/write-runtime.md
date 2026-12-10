# Write a runtime

A Vis runtime runs session code or extension tools in a separate process. The gateway starts the
worker from `vis-runtime.json`. Use any language that speaks `vis-runtime/1` over the control
socket.

## Install a runtime package

Install a runtime from a manifest or archive:

```sh
vis-agent runtime install https://example.com/vis-runtime-release.json
vis-agent runtime list --json
```

A source can be an HTTPS URL, a local path, a `file://` URL, a public `s3://bucket/key` object,
`github:owner/repo[@tag]`, or `gitlab:group/project[@tag]`. The forge forms use the
`vis-runtime-release.json` asset of the named or latest release. For private S3 objects, use a
presigned HTTPS URL. Each private archive needs its own signed URL. Vis does not save URL queries;
pass a fresh link to `vis-agent runtime update ID LINK` if the original link had a query. Plain HTTP
needs `--allow-http`; a manifest fetched over HTTP does not authenticate its publisher.

The manifest names the runtime ID and version, an inclusive runtime protocol range, and one archive
per target. Each archive has a URL, a `tar.gz` or `zip` format, a SHA-256, and the compressed size in
bytes. Relative archive links resolve from the manifest's final URL or local directory. Vis checks
the target and protocol before fetching the archive, and checks its size and digest before unpacking.
The manifest limit is 256 KiB; the compressed archive limit is 2 GiB. See the
[manifest schema](https://github.com/Blockether/vis/blob/main/contract/schema/runtime-release.json).
Put `vis-runtime.json` at the archive root. Use portable ASCII paths without links.

Vis shows the source, runtime, release, target, archive digest and tree digest before installation.
Approve only code you trust. A bare archive always needs `--sha256 DIGEST`. In a script pass both
`--trust` and `--sha256 DIGEST`, even with a manifest. `--trust` does not approve CLI grants.

Stop the gateway and runtime commands before changing installed versions. Restart the gateway to
pick up changes. `vis-agent runtime update ID [LINK]` uses the saved source or a new link; the new
release must have the same ID and a newer semantic version. Existing sessions keep their exact
package. `vis-agent runtime remove ID VERSION` asks before removing a managed version, and refuses
bundle-owned versions and versions retained by saved sessions. It does not choose a fallback.

## Test a runtime you are writing

Install only worker code you trust. Use a working [process jail](jail.md) on macOS or Linux. Build
for the gateway's OS and CPU.

1. Copy the descriptor and worker to `<vis-home>/runtimes/<id>/<version>/`. `VIS_HOME` defaults to
   `~/.vis`.
2. Restart the gateway. Authenticate to `GET /v1/runtimes` and check its `id` and `tool_name`
   against your descriptor's `id` and `session.tool.name`.
3. Send `POST /v1/sessions` with the project `root` and `"runtime_id": "<id>"`. For a project
   default, set `runtime: <id>` in [`vis.yml`](configuration.md#choose-the-session-runtime) and omit
   `runtime_id`. Existing sessions keep their runtime.
4. Send `{"code":"Hello, Vis!"}` to `POST /v1/sessions/{sid}/run` with the new session ID. Check the
   worker's `result`.

[HTTP credentials and request fields](sessions-api.md)

## Package layout

Match directory names to the descriptor. At startup, Vis finds the newest version of each ID.

```text
my-runtime/1.0.0/
  vis-runtime.json
  my-worker
```

Commands start regular package files. Vis rejects symlinks in their paths and skips `PATH` lookup.

## Descriptor fields

[Descriptor schema](https://github.com/Blockether/vis/blob/main/contract/schema/runtime-package.json)

| Field | Value |
| --- | --- |
| `descriptor_version` | `1` |
| `id` | A lowercase letter, then up to 39 lowercase letters, digits, or hyphens |
| `version` | Release number, such as `1.0.0` |
| `display_name` | Runtime name in Vis |
| `language` | Worker's language label |
| `protocol_version` | `1` for `vis-runtime/1` |
| `roles` | `session` for session code, `extension` for tools and callbacks |
| `commands` | Argument arrays. The `session` role needs `session`. The `extension` role needs `package` and `extension`. |
| `platforms` | Optional [platform settings](#platform-settings) |
| `sandbox` | Optional [access requests](#sandbox-requests) |
| `session.tool` | Model tool `name`, `source_parameter`, and inline `description` |
| `session.state` | For unsaved state, give a reason in `ephemeral`. For saved state, set `format_id` and `format_version`. |
| `session.prompts` | Inline `core` and `capabilities` in the session prompt. Vis adds common rules, so list runtime rules only. |

Write the description and prompts in `vis-runtime.json`. Each needs at least one non-whitespace
character. The UTF-8 limits are 4096 bytes for the description and 32768 per prompt.

The gateway starts commands without a shell and expands these paths.

| Variable | Path |
| --- | --- |
| `${runtime_dir}` | Runtime package |
| `${control_socket}` | Worker control socket |
| `${scratch_dir}`, `${package_dir}` | Scratch or package directory, if supplied by the launch operation |

### Platform settings

Keys in `platforms` are `darwin-arm64`, `darwin-x64`, `linux-arm64`, `linux-x64`, and
`windows-x64`. Keep defaults in `commands`. For each platform and command, override it in
`commands` or disable it in `unavailable`. Disable `session`, `extension`, or `tool`
(`commands.package`).

Set `platforms.windows-x64.unavailable` to `["session"]` for a Unix-socket worker. Session requests
there return `409 runtime-unsupported-platform` before launch. The setting leaves other operations
available.

## Session frames

The gateway opens a Unix socket and passes its path to the worker. Connect as a client and send one
UTF-8 JSON object per line on the socket. Use a separate `id` sequence on each side.

| Frame | Fields |
| --- | --- |
| Request | `id`, `op` |
| Reply | Matching `id` and either `value` or `error` |

[Protocol schema](https://github.com/Blockether/vis/blob/main/contract/schema/runtime-protocol.json). The examples use short block IDs in place of UUIDs and show only the `echo_text` binding.

### Start the worker and bind tools

```json
{"id":1,"op":"hello","protocol_version":1,"role":"session","limits":{"frame_bytes":20971520}}
{"id":1,"value":{"protocol_version":1,"capabilities":[]}}
{"id":2,"op":"bind_tools","add":[{"tool":"echo_text","contract":{},"summary":""}],"remove":[]}
{"id":2,"value":null}
```

The gateway sends `hello` first. Reply with the protocol version and supported optional operations.
`bind_tools` adds or removes names for `host_call`. Read session values from `bind_data.slots` if
needed.

### Run a block and call a tool

```json
{"id":4,"op":"eval","block":"block-1","source":"tool echo_text Hello, Vis!","limits":{"timeout_ms":300000}}
{"event":"output","block":"block-1","stream":"stdout","data":"Hello, Vis!"}
{"id":1,"op":"host_call","call":"block-1","service":"echo_text","payload":"Hello, Vis!"}
{"id":1,"value":"Host: Hello, Vis!"}
{"id":4,"value":{"stdout":"Hello, Vis!","value":"Host: Hello, Vis!","settled":true}}
```

`eval` supplies code and a timeout. Match `output.block` and `host_call.call` to the active block
ID. The host checks that ID and the tool binding. Always return final `stdout`. A finished block
sets `settled` to `true`.

### Stop or cancel the worker

```json
{"id":5,"op":"stop"}
{"id":2,"op":"eval","block":"block-2","source":"wait","limits":{"timeout_ms":300000}}
{"event":"output","block":"block-2","stream":"stdout","data":"wait"}
{"id":3,"op":"cancel","call":"block-2"}
```

Handle `stop` and `cancel` without blocking. The gateway sends `stop` to close the worker.
`cancel.call` identifies the active block. Send the `eval` reply when it finishes, even after
replying to `cancel`. The gateway waits up to 250 ms for that reply before terminating the worker.

## Sandbox requests

The descriptor requests access. The session jail gives the worker a read-only package and writable
scratch directory.

| Field | Request |
| --- | --- |
| `sandbox.boot_read` | Startup paths. The session jail grants read access to the whole package root. |
| `sandbox.allocations` | Storage needs. The session launcher gives scratch space only, without descriptor-driven state or cache directories. |
| `sandbox.environment` | Host variables by `name`. `read: true` requests read access to the directory in the variable. The package tool uses approved requests. The session launcher skips this field. |
| `sandbox.network` | `none`, `proxy`, or `policy` per phase. For `session`, `none` or omission blocks IP access, `proxy` uses a host proxy if offered, and `policy` uses the session jail policy. |

Keep secrets out of the descriptor.

## Current limits

- For saved state, implement `capture` and `restore`. Send base64 strings. Vis stores the raw bytes.
- Session workers need Unix sockets and a supported jail. Windows is unsupported.
- The extension installer rejects new runtime IDs for the `extension` role.

## Find runtime manuals

The gateway's **Runtime manuals** shows setup, extension, and diagnostic pages for each installed
runtime's newest verified release. Sessions can use older releases. Search with `apropos` and open
`runtime.<id>.<slug>` with `doc`.

## Add a manual to a runtime

Set `docs.pages` in `vis-runtime.json` in navigation order.

| Field or limit | Value |
| --- | --- |
| Required fields | `slug`, `title`, `blurb`, and Markdown `path` relative to the package root |
| `label` | Short sidebar name |
| `aliases` | Up to eight old page names |
| Manual size | Up to 64 pages, 128 KiB per page, 2 MiB total |

Start each page with its title and lead. Put **When to use** first and **See also** last. Link by
slug. Skip raw HTML and images.
