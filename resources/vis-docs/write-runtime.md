# Write a runtime

A session runtime is a small language peer in a confined process. It runs code, holds live
language state, renders values, binds tool names, and handles local interrupts. The gateway
starts and supervises the peer from `vis-runtime.json`. It owns tasks, shell, park credit,
and durable checkpoints. A package can also provide extension tools.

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
`--trust` and `--sha256 DIGEST`, even with a manifest.

You can install or update while the gateway runs. Restart it to use the new version.
Stop the gateway before you remove a version. `vis-agent runtime update ID [LINK]` uses the saved source or a new link.
The release must have the same ID and a newer semantic version. New and saved sessions use
the selected release. To restore variables, it must support the saved data format.

`vis-agent runtime remove ID VERSION` asks before removing a managed version. It refuses to
remove a version owned by a bundle. If you remove the selected release, Vis does not choose a fallback.

## Test a runtime you are writing

Install only runtime code you trust. Use a working [process jail](jail.md). Build
for the gateway's OS and CPU.

1. Copy the descriptor and peer to `<vis-home>/runtimes/<id>/<version>/`. `VIS_HOME` defaults to
   `~/.vis`.
2. Restart the gateway. Authenticate to `GET /v1/runtimes` and check its `id` and `tool_name`
   against your descriptor's `id` and `session.tool.name`.
3. Send `POST /v1/sessions` with the project `root` and `"runtime_id": "<id>"`. For a project
   default, set `runtime: <id>` in [`vis.yml`](configuration.md#choose-the-session-runtime) and omit
   `runtime_id`. Existing sessions keep their runtime.
4. Send `{"code":"Hello, Vis!"}` to `POST /v1/sessions/{sid}/run` with the new session ID. Check the
   peer's `result`.

[HTTP credentials and request fields](sessions-api.md)

## Package layout

Match directory names to the descriptor. At startup, Vis finds the newest version of each ID.

```text
my-runtime/1.0.0/
  vis-runtime.json
  my-peer
```

Commands start regular package files or a declared system interpreter. Vis rejects symlinks in
package paths. It resolves a declared interpreter before launch; the jailed command does not
look it up on `PATH`.

## Descriptor fields

[Descriptor schema](https://github.com/Blockether/vis/blob/main/contract/schema/runtime-package.json)

| Field | Value |
| --- | --- |
| `descriptor_version` | `3` for a native session peer |
| `id` | A lowercase letter, then up to 39 lowercase letters, digits, or hyphens |
| `version` | Release number, such as `1.0.0`. Use a single directory name without slashes, colons or control characters. |
| `display_name` | Runtime name in Vis |
| `language` | Peer language label |
| `protocols` | Set `session` to `2`. If the package also has the `extension` role, set `extension` to `1`. |
| `interpreter` | Set `token` and `min_version` for a system interpreter. For an external interpreter, also set `version_prefix` to the exact text before the version in the output of `--version`. Keep trailing spaces. Pass the interpreter variable as a whole argument. |
| `roles` | `session` for session code, `extension` for tools and callbacks |
| `commands` | Argument arrays. The `session` role needs `session`. The `extension` role needs `package` and `extension`. |
| `platforms` | Optional [platform settings](#platform-settings) |
| `sandbox` | Optional [access requests](#sandbox-requests) |
| `session.tool` | Model tool `name`, `source_parameter`, and inline `description` |
| `session.state` | The peer needs a state codec. Set `format_id` and `format_version`; the peer confirms them at startup. |
| `session.prompts` | Inline `core` and `capabilities` in the session prompt. Vis adds common rules, so list runtime rules only. |
| `session.presentation.guides.project` | Set `separator` for project and grouped extension names. Use `{name}` in `example` for the status call. Put shared instructions in `usage`. |
| `session.presentation.guides.mcp` | Explain how to discover and call MCP tools in the session language. |

Write the description and prompts in `vis-runtime.json`. Each needs at least one non-whitespace
character. The UTF-8 limits are 4096 bytes for the description and 32768 per prompt.

The gateway starts commands without a shell and expands these paths.

| Variable | Path |
| --- | --- |
| `${runtime_dir}` | Runtime package |
| `${control_socket}` | Private control endpoint |
| `${scratch_dir}`, `${package_dir}` | Scratch or package directory, if supplied by the launch operation |

### Platform settings

Keys in `platforms` are `darwin-arm64`, `darwin-x64`, `linux-arm64`, `linux-x64`,
`windows-arm64` and `windows-x64`. Readers ignore other platform keys. Keep defaults in `commands`. For each platform and command, override it in
`commands` or disable it in `unavailable`. Disable `session`, `extension`, or `tool`
(`commands.package`).

See [built-in runtime support](gateway-service.md#runtime-interpreters) for interpreter
requirements and supported roles on Windows.
To disable sessions for a target, put `"session"` in its `unavailable` list. Session requests return
`409 runtime-unsupported-platform` before launch. Other operations stay available.

## Session frames

The gateway opens a private control channel per peer process. Connect to the endpoint it passes
in `${control_socket}` and send one strict UTF-8 JSON object per line, with no duplicate keys.
Standard input, output, and error are not the control channel. Each side assigns its own increasing
positive, JavaScript-safe request `id`. A reply echoes the request `id` and carries either `value`
or `error` (`code`, `message`, optional `data`). Events have `event` instead of `id`.

See the [session frame schema](https://github.com/Blockether/vis/blob/main/contract/schema/runtime-session.json)
and [examples](https://github.com/Blockether/vis/blob/main/contract/fixtures/runtime-session/valid.json).
The gateway sends `hello` first. Confirm the session role, protocol, and descriptor codec. Select
limits at or below the offered values and only features the gateway offered. Do not run user code yet.

### Configure and run a block

After `hello`, the gateway sends `configure`, followed here by `eval`. The peer acknowledges the
configuration, calls the tool, reports output, and sends a final eval reply. The gateway sends
lines 1, 3, and 5; the peer sends the rest.

```jsonl
{"id":2,"op":"configure","revision":1,"context":{},"tools":[{"id":"echo_text","path":["echo_text"],"is_built_in":false,"params":[{"name":"text","kind":"positional_or_keyword","required":true}]}]}
{"id":2,"value":{}}
{"id":3,"op":"eval","revision":1,"source":{"text":"print(await echo_text('Hello, Vis!'))"}}
{"id":1,"op":"invoke","eval":3,"revision":1,"tool":"echo_text","args":{"text":"Hello, Vis!"}}
{"id":1,"value":"Hello, Vis!"}
{"event":"output","eval":3,"seq":1,"stream":"stdout","text":"Hello, Vis!\n"}
{"id":3,"value":{"status":"ok","reusable":true,"last_seq":1,"truncated":false}}
```

- The Rust gateway normalizes and validates `context` before sending it. It rejects unknown
  access modes and missing root references. Expose the result as `ctx` without a second validator.
- `context.session` holds the session ID, runtime and optional project root ID. Resolve each
  live grant in `context.access.filesystem` by ID in `context.filesystem`. A path or cached
  session snapshot grants no access.
- Bind each tool at its `path`: `["task","wait"]` is `task.wait`. Its `id` is the same name; send it
  as `tool`. The gateway answers a tool with `is_built_in: true` itself, such as `show` or `grep`,
  so a call can wait for its value. For another tool a call can return a handle.
- The shell has three tools: `bash`, `bash_wait` and `bash_operation`, or `powershell…` on Windows.
  Bind only the first name, with the other two behind its methods. Keep `read_text` hidden too.
- Send `args` as an object by name or as a list by position. With a list, `kwargs` can hold the
  rest by name. `params` gives the order. These three calls are equal: `"args":{"path":"a","start":5}`,
  `"args":["a",5]` and `"args":["a"],"kwargs":{"start":5}`.
- Replace bindings and context atomically while idle. Use the same `revision` in `eval` and
  its tool calls. The gateway checks tool names, arguments, results, and access.
- The `eval` field in an `invoke` or `output` frame is the active eval request ID. Number
  output from 1 across both streams. The final eval reply marks the last output and any truncation.
  Do not repeat stdout in that reply.
- Keep reading control frames while code runs or a tool call waits. The gateway gives deadline
  credit only during an eligible external wait, such as user input. Park does not suspend code
  and needs no peer operation.

### Interrupt and shut down

`interrupt` targets an eval by request ID. Reply `accepted` or `already_done`. That reply is
not proof that the eval has stopped. Send the final eval reply after local work has unwound
and no more output or calls can escape. Set `reusable: true` only if the peer is safe to reuse.
The gateway can terminate the process tree if the peer cannot stop in time. `shutdown` closes
an idle peer.

### Capture and restore state

The gateway asks for `capture` while idle and sends `restore` to a fresh configured peer before
its first eval. The peer encodes or decodes language values; the gateway owns storage and
publication. Declare values you cannot encode in the capture reply's `omissions`.

Use the separate private bulk stream, not base64 or a file path in a control frame. For capture,
the gateway sends a one-use `sink` with a token and byte limit. For restore it sends `source`
with a token, byte count and SHA-256, plus the codec in a separate field. The gateway accepts
a capture only after the stream ends and the capture reply succeeds. Finish decoding verified
input before acknowledging a restore. The same bulk lane carries larger eval source.

## Sandbox requests

The descriptor requests access. The session jail gives the peer a read-only package and writable
scratch directory.

| Field | Request |
| --- | --- |
| `sandbox.boot_read` | Startup paths. The session jail grants read access to the whole package root. |
| `sandbox.allocations` | Storage needs. The session launcher gives scratch space only, without descriptor-driven state or cache directories. |
| `sandbox.environment` | Host variables by `name`. `read: true` requests read access to the directory in the variable. The package tool uses approved requests. The session launcher skips this field. |
| `sandbox.network` | `none`, `proxy`, or `policy` per phase. For `session`, `none` or omission blocks IP access, `proxy` uses a host proxy if offered, and `policy` uses the session jail policy. |

Keep secrets out of the descriptor.

## Current limits

The extension installer rejects new runtime IDs for the `extension` role.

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
