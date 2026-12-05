# Write a runtime

A Vis runtime is a package that runs session code or extension tools in a separate process.
The gateway reads `vis-runtime.json` and starts your worker. You can use any language that
can connect to the control socket and send `vis-runtime/1` messages.

## When to use

- **I want Vis to run code in my language.** [Install and run the Echo package](#install-and-run-the-echo-package).
- **I need to know what my worker sends.** [Read the session frames](#session-frames).

## Install and run the Echo package

The [Echo example](https://github.com/Blockether/vis/tree/main/examples/runtime-echo) copies text or
passes it to a bound tool. The example uses Java 25. To build it, use a JDK with `javac` and `jlink`
for the same operating system and CPU as your gateway.

1. In a checkout of Vis, review `examples/runtime-echo` before you install it. Install only
   worker code that you trust. Use macOS or Linux with a working process jail.
2. Copy the package and build the worker in a new directory. If you set `VIS_HOME`, this command
   uses that directory instead of `~/.vis`.

   ```bash
   (
     set -eu
     package="${VIS_HOME:-$HOME/.vis}/runtimes/runtime-echo/1.0.0"
     mkdir -p "$(dirname "$package")"
     mkdir "$package"
     cp examples/runtime-echo/* "$package/"
     jlink --add-modules java.base --output "$package/jre"
     javac -d "$package" "$package/EchoWorker.java"
   )
   ```

3. Restart the gateway. Send an authenticated `GET /v1/runtimes` request. Look for an entry with
   `id` equal to `runtime-echo` and `tool_name` equal to `echo_block`.
4. Create a session with `POST /v1/sessions`. Put `"runtime_id": "runtime-echo"` in the
   request with your project `root`. To set the project default instead, put
   `runtime: runtime-echo` in `vis.yml` and omit `runtime_id`. Existing sessions keep their runtime.
5. Send `{"code":"Hello, Vis!"}` to `POST /v1/sessions/{sid}/run`. Use the session ID from
   step 4 in `{sid}`. The response has `result` equal to `Hello, Vis!`.

For HTTP credentials and request fields, read [Sessions API](sessions-api.md).

## Package layout

Install each version under `<vis-home>/runtimes/<id>/<version>/`. The gateway discovers the
newest version for each ID at startup. The directory names must match the descriptor fields.
The built example has this layout:

```text
runtime-echo/1.0.0/
  vis-runtime.json
  EchoWorker.java
  EchoWorker.class
  jre/bin/java
```

The gateway requires each command to start a regular file inside the package, with no symbolic
links in its path. This makes the example launcher part of the package, not a command on `PATH`.

## Descriptor fields

The [descriptor schema](https://github.com/Blockether/vis/blob/main/packages/vis-contract/resources/vis-contract/schema/runtime-package.json)
sets the allowed fields and their limits.

| Field | Value |
| --- | --- |
| `descriptor_version` | Use `1` for this layout. |
| `id` | A lowercase letter, then up to 39 lowercase letters, digits, or hyphens. |
| `version` | The package version. Use a release number such as `1.0.0`. |
| `display_name` | The name that Vis shows for the runtime. |
| `language` | The label for the language that the worker runs. |
| `protocol_version` | Use `1` for `vis-runtime/1`. |
| `roles` | Use `session` to run session code. The schema also defines `extension` for extension tools and callbacks. |
| `commands` | Argument arrays. A `session` role needs `session`. An `extension` role needs `package` and `extension`. |
| `platforms` | Optional command settings by operating system and CPU. See [Platform settings](#platform-settings). |
| `sandbox` | Optional [requests for access](#sandbox-requests). |
| `session.tool` | The model tool `name`, its `source_parameter`, and its inline `description`. |
| `session.state` | Set `ephemeral` to a reason if the worker has no saved state. For saved state, set `format_id` and `format_version`. |
| `session.prompts` | The inline `core` and `capabilities` text that Vis adds to the session prompt. |

Vis adds the common rules, so put only runtime rules in the runtime prompt.
Put the description and prompts in `vis-runtime.json`. Each string needs text, not only
white space. The description can use up to 4096 UTF-8 bytes. Each prompt can use up to
32768 UTF-8 bytes.

The gateway starts each command without a shell. It replaces `${runtime_dir}` with the runtime
package path and `${control_socket}` with the socket path for a worker. It also supplies
`${scratch_dir}` or `${package_dir}` where the launch operation provides those paths.

### Platform settings

Use `darwin-arm64`, `darwin-x64`, `linux-arm64`, `linux-x64`, or `windows-x64` as keys in `platforms`.
Under each key, `commands` replaces only the commands that it names.
`unavailable` lists the operations to disable: `session`, `extension`, or `tool`.
The name `tool` refers to `commands.package`.
Keep the default command in `commands`. Do not override and disable it on the same platform.

For example, Echo sets `platforms.windows-x64.unavailable` to `["session"]`.
Vis refuses a session on that platform before it starts a worker. The API returns `409` with `runtime-unsupported-platform`.
The setting does not affect other operations.

## Session frames

The gateway opens a Unix socket and passes its path to the worker. The worker connects as a
client. Send UTF-8 JSON with one object per line on the socket, not on standard output.
A request has an `id` and `op`. Its reply uses the same `id` and has either `value` or `error`.
Each side has its own request ID sequence.

The [protocol schema](https://github.com/Blockether/vis/blob/main/packages/vis-contract/resources/vis-contract/schema/runtime-protocol.json)
defines the message fields. The next examples show traffic from the Echo test. The test binds
`echo_text` as a host tool. The examples replace block UUIDs with fixed IDs and omit unrelated tool bindings.

### Start the worker and bind tools

The gateway sends `hello` first. The worker confirms the protocol version and lists the optional
operations it supports. `bind_tools` adds or removes tools by name. Use only a bound name when
you send `host_call`. The gateway can also send session values in `bind_data.slots`. Echo does not
use those values.

```json
{"id":1,"op":"hello","protocol_version":1,"role":"session","limits":{"frame_bytes":20971520}}
{"id":1,"value":{"protocol_version":1,"capabilities":[]}}
{"id":2,"op":"bind_tools","add":[{"tool":"echo_text","contract":{},"summary":""}],"remove":[]}
{"id":2,"value":null}
```

### Run a block and call a tool

The gateway sends `eval` with the source and a time limit. The worker can send `output` events
while it runs. The `block` in the event and the `call` in `host_call` both match the active block ID.
The host checks the active block ID and the tool binding before it runs the call.

```json
{"id":4,"op":"eval","block":"block-1","source":"tool echo_text Hello, Vis!","limits":{"timeout_ms":300000}}
{"event":"output","block":"block-1","stream":"stdout","data":"Hello, Vis!"}
{"id":1,"op":"host_call","call":"block-1","service":"echo_text","payload":"Hello, Vis!"}
{"id":1,"value":"Host: Hello, Vis!"}
{"id":4,"value":{"stdout":"Hello, Vis!","value":"Host: Hello, Vis!","settled":true}}
```

Return the final `stdout` in the evaluation reply even if you sent an `output` event.
Set `settled` to `true` when the block has finished.

### Stop or cancel the worker

The gateway sends `stop` when it closes the worker. For a block in progress, `cancel.call` names
that block. Handle these messages without blocking. A reply to `cancel` does not finish the block.
Send the `eval` reply when the block finishes. The gateway waits up to 250 ms for that reply before
it terminates the worker.

The `eval` with source `wait` starts a second example run.

```json
{"id":5,"op":"stop"}
{"id":2,"op":"eval","block":"block-2","source":"wait","limits":{"timeout_ms":300000}}
{"event":"output","block":"block-2","stream":"stdout","data":"wait"}
{"id":3,"op":"cancel","call":"block-2"}
```

## Sandbox requests

The descriptor requests access. It does not grant access. The gateway runs the session worker
in a process jail. The runtime package is read-only and the worker gets a writable scratch directory.

| Field | Request |
| --- | --- |
| `sandbox.boot_read` | List the package paths the worker needs at startup. The session jail currently adds the full package root as read-only. |
| `sandbox.allocations` | List the storage areas the worker needs. The session launcher provides scratch space, not descriptor-driven state or cache directories. |
| `sandbox.environment` | List host variables by `name`. Set `read: true` to request read access to the directory in the variable. The package tool can use approved requests. The session launcher does not use this field. |
| `sandbox.network` | Request `none`, `proxy`, or `policy` by phase. For `session`, `none` or no value blocks IP network access. `proxy` uses a host proxy if the host offers one. `policy` uses the session jail policy. |

Use `none` if your worker needs no network. Do not copy secret values into the descriptor.
For control of subprocess access, read [Process jail and network policy](jail.md).

## Current limits

- The Echo worker has no checkpoint code. A runtime that saves state must implement `capture`
  and `restore`. Send state values as base64 strings. The gateway stores the bytes without
  interpreting them.
- The package session worker uses a Unix socket and needs a supported process jail. The Echo
  package does not run on Windows.
- The Echo package provides only the `session` role. The extension installer does not yet accept
  a new runtime ID for the `extension` role.

## Find runtime manuals

Open **Runtime manuals** in the gateway manual to read package setup, extension, and diagnostic
instructions. This section shows the newest verified release for each installed runtime. A session
can still use an older release.

Use `apropos` to find these pages by topic. Each page has a handle in the form
`runtime.<id>.<slug>`. Give the handle to `doc` to read the whole page.

## Add a manual to a runtime

Use `docs.pages` in `vis-runtime.json` to list up to 64 pages in navigation order. Each page needs
`slug`, `title`, `blurb`, and a Markdown `path` relative to the package root. Use `label` for a
short sidebar name. Use `aliases` for up to eight old page names that must still work.

Start each file with its title and a lead paragraph. Use **When to use** as the first section and
**See also** as the last. Link to other pages by slug, not by their file path in the package.
Do not use raw HTML or images. Keep each page at or below 128 KiB and the whole manual at or below
2 MiB.

## See also

- To choose a runtime for a project, read [Configuration](configuration.md#choose-the-session-runtime).
- To call a session from a program, read [Sessions API](sessions-api.md).
