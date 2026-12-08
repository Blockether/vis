# Configuration

Vis uses your settings to choose models, load tools, and control what commands can access. Change
most settings in the terminal or the Companion app. Use YAML to share settings across projects or
commit them with a project.

## When to use

- **New sessions must use Python or another installed runtime.** Read [Choose the session
  runtime](#choose-the-session-runtime).
- **You want a model from OpenAI, Ollama, another provider, or your own endpoint, or you must set
  its API key.** Use [Quick setup](#quick-setup) in the Companion app, or YAML under [Providers and
  models](#providers-and-models).
- **Your team must share the same settings.** Commit a project `vis.yml`. Read [Configuration
  files](#configuration-files).
- **One session must not use your global or project setup, or some extensions.** Read [Leave out
  global or project configuration](#leave-out-global-or-project-configuration).
- **One session needs only some tools of an extension.** Read [Choose single
  tools](#choose-single-tools).
- **Some tools must stay off in every session of a project or group.** Read [Turn tools off for a
  project, group or session](#turn-tools-off-for-a-project-group-or-session).
- **One session or group needs different behavior.** Open its [scoped
  settings](#project-group-and-session-settings).
- **A provider hits rate limits or fails, or a task must stay within a budget.** Set a [fallback
  model](#default-and-fallback) and the limits under [Router](#router).
- **The model sends the same failing tool call again and again, or one turn uses too many
  tokens.** Set the [turn limits](#turn-limits).
- **New sessions think too much or too little on one provider.** Set its [default thinking
  level](#default-thinking-level).
- **Commands that Vis runs need the environment variables of your project.** Read
  [Environment](#environment).
- **Vis must use tools from an MCP server.** Read [MCP servers](#mcp-servers).
- **Search skips a directory that `.gitignore` excludes.** Read [Grep](#grep).
- **Python HTTPS requests fail a strict certificate check, or packages must come from a private
  index.** Read [Python TLS validation](#python-tls-validation) and [Python package
  index](#python-package-index).
- **Your project installs its Python dependencies only into shared packages.** Read [Python
  extension environment](#python-extension-environment).
- **A gateway on a server shows in your apps as a long host name.** Give it a [machine
  name](#machine-name).
- **You serve Vis under your own name, and nobody must rename the agent.** Give the agent [one
  fixed name](#one-fixed-name).
- **Your own program must read or change settings.** Read [Configuration
  API](configuration-api.md).

For rules about work in your codebase, read [Project instructions](project-instructions.md). To
limit what commands can access, read [Process jail and network policy](jail.md).

## Quick setup

1. In the terminal, open the provider picker and select **Add Provider**. In the Companion app, open
   **Settings**, then **Providers**, and select **Add provider**.
2. Sign in.
3. Pick a model.

For API keys, local models, and custom endpoints, read
[Providers and models](#providers-and-models).

## Choose the session runtime

On the release or beta track, run `vis-agent update` to install the bundled runtimes. For runtime
requirements, read [Find runtime manuals](write-runtime.md#find-runtime-manuals).

Run `vis-agent set runtime <id>` to set the machine default in `~/.vis/state.yml`. To see the
current runtime and its source, run `vis-agent set runtime`. Without a `runtime` setting, Vis uses
`python`.

Set `runtime` to the runtime ID in `vis.yml` to override the machine default for a project. Use `--runtime`
before a command to override the setting for that start:

```bash
vis-agent --runtime python -p "Run the tests"
```

Existing sessions keep the runtime they started with. To add your own, read
[Write a runtime](write-runtime.md).

## Coding-agent name

The agent's default name is `Vis`. To name it for one project, set `agent_name` in `vis.yml`:

```yaml
agent_name: Ada
```

To name the agent across the gateway, open **Settings**, **General**, then **Agent name** in the
terminal. In the Companion app, open **Settings**, select your gateway, then open **General**. The
gateway saves the name in `~/.vis/state.yml`, where it overrides project names. Remove the key from
`state.yml` to use project names again.

A name must contain 1 to 80 characters and no control characters. Vis trims spaces at both ends and
rejects a blank name.

Changes in Settings appear immediately in open sessions, including on remote clients. If you edit
YAML, reopen the session. The name affects the next default system prompt, but not a full custom
prompt, session titles, or product branding.

To read or save the name from a program, use the
[Configuration API](configuration-api.md#change-one-setting).

### One fixed name

If you serve Vis under your own name, set `VIS_AGENT_NAME` before the gateway starts:

```bash
VIS_AGENT_NAME=Acme vis-agent gateway start --require-token
```

For a service, put `Environment=VIS_AGENT_NAME=Acme` in the service unit. A valid value overrides
every saved and project name, applies to all sessions, and blocks renames. Vis ignores invalid
values.

To lock a name in YAML instead, add both keys to global `~/.vis/config.yml`:

```yaml
agent_name: Acme
agent_name_locked: true
```

If you omit `agent_name`, the locked name is `Vis`. A project file cannot lock the name. A session
that skips global configuration does not read the lock.

Use the [Configuration API](configuration-api.md#keep-one-agent-name) to save the lock in
`~/.vis/state.yml`, which overrides `config.yml`. To allow renames again, remove the lock through
the API or set `agent_name_locked: false`.

Settings shows **(locked)** and the reason next to the name. You cannot edit the name there.

## Machine name

Clients show each gateway as one machine. By default, the machine name is the host in the gateway
address. To give the gateway a name, add this key to global `~/.vis/config.yml`:

```yaml
machine_name: Studio Mac
```

Each source in the list overrides the one before it:

1. `machine_name` in `~/.vis/config.yml`.
2. `machine_name` saved through the [Configuration API](configuration-api.md#name-the-machine) in
   the gateway's `~/.vis/state.yml`.
3. `VIS_MACHINE_NAME`, for example when a service or container starts the gateway.

The [agent name rules](#coding-agent-name) apply, except that a machine name has at most 64
characters. Vis ignores an invalid `VIS_MACHINE_NAME`. Project files cannot set the name, and
Settings does not show it.

Connected Companion apps show a saved name immediately. If you select **Rename** in the Companion
app, that name takes priority in that client only. Clear the **Rename** field to show the gateway
name again.

## Configuration files

Vis reads these files in order. When both values are maps, Vis merges them. Otherwise, a later
non-null value replaces the earlier value.

| File | Purpose |
| --- | --- |
| `~/.vis/config.yml` | Global settings |
| `~/.vis/state.yml` | Settings and credentials that Vis writes. Use the UI to make changes. |
| `<project>/vis.yml` | Shared project settings |
| `<project>/.vis/config.yml` | Local project overrides. Keep this file out of Git. |

Two keys have their own rules:

- Gateway-wide `agent_name` in `state.yml` overrides project files.
- `extensions` merges by package name. Each complete declaration replaces the earlier one. For
  installation scopes and `vis-agent extension sync --trust`, read
  [Declare packages in configuration](extension-packages.md#declare-packages-in-configuration).

The project is the directory where you start `vis-agent`. In `~/.vis`, use `config.yml`,
`config.yaml`, `vis.yml`, or `vis.yaml`. In the project root, use `vis.yml` or `vis.yaml`. In
`<project>/.vis`, use `config.yml` or `config.yaml`.

Use `snake_case` keys. Most boolean keys start with `is_`, but `enabled` and `tls_strict` do not.
Vis rejects unknown keys. If a file is invalid, `vis-agent tui` and `vis-agent -p` print each
invalid path and exit with status 2:

```text
Invalid Vis configuration in /project/.vis/config.yml:

  - grep.include-gitignored-paths: unknown key (config is closed) — did you mean "grep.include_gitignored_paths"?
  - mcp.servers.docs.transport: value rejected by the transport contract
```

`vis-agent doctor` and the gateway log show the same lines. They also show each key that Vis
ignores, such as a second global file or a router pair in a committed `vis.yml`. Vis does not
validate model names, so a wrong name fails at the provider.

For example, one `vis.yml` sets a prompt, a budget, and an environment variable:

```yaml
# vis.yml
system_prompt: Prefer restructuredText docstrings.
router:
  budget:
    max_cost: 5.0
environment:
  ANTHROPIC_API_KEY: {env: ANTHROPIC_API_KEY}
```

### Leave out global or project configuration

To start a session without part of your setup, pass a flag:

```bash
vis-agent tui --no-global                 # only the project configuration
vis-agent tui --no-project                # only your global configuration
vis-agent tui --vanilla                   # neither: plain Vis with your providers
vis-agent tui --extensions gh,clj         # only these extensions
vis-agent tui --extensions -spel,-uplink  # every extension except these
vis-agent tui --extensions none           # no optional extension
```

| Flag | What the session leaves out |
| --- | --- |
| `--no-global` | `~/.vis/config.yml`, settings in `~/.vis/state.yml`, `~/.vis/extensions/`, `~/.vis/AGENTS.md`, and global skills |
| `--no-project` | `vis.yml`, `.vis/config.yml`, `.vis/extensions/`, `AGENTS.md` files, and `.vis/skills` |
| `--vanilla` | Both sets of files and settings |

Every session keeps access to providers, sign-in data, and your default and fallback models. The
flags also work with `-p` or `--print`, including with `--json-schema`:

```bash
vis-agent -p --vanilla --json-schema @city.json "Name the capital of Poland"
vis-agent -p --no-global --extensions -spel --persist "Fix the failing test"
```

These flags apply to each new session you open in the terminal. A saved session keeps its original
choice. Do not combine the flags with `--session-id`, `--resume`, or `--continue`.

Use extension names from their manifests. Do not mix names and `-names` in one list. Vis rejects
unknown names at startup. Parts of Vis without an **Auto**, **On**, and **Off** setting stay on.

In scripts, set `VIS_SOURCES` to `global`, `project`, or `none`, and set `VIS_EXTENSIONS` to an
extension list. Flags override those variables.

A session that skips a configuration scope cannot edit its files. Vis rejects the edit with a 409
error. To start such a session from a program, read
[Create a session](sessions-api.md#create-a-session).

### Choose single tools

Use `--tools` when a session needs an extension, but not all its tools:

```bash
vis-agent tui --tools py.lint_code,py.repl_eval   # only these two tools of py
vis-agent tui --tools -py.repl_stop               # every tool except py.repl_stop
vis-agent tui --tools 'py.repl_*'                 # only the REPL tools of py
```

Use the name the agent calls, such as `py.lint_code`. A `*` matches any part of the name, as in
`py.repl_*`. A list of names leaves other extensions untouched. Do not mix names and `-names` in one
list.

For `--tools`, each MCP server counts as an extension. A tool name looks like `linear.get_issue`,
but Vis checks only the server name. For example, `-linear.*` turns off every tool and prompt on
`linear` and leaves other servers alone.

Vis rejects an unknown name at startup and lists the extension's tools. In scripts, set `VIS_TOOLS`
to a tool list for new sessions. `--tools` takes priority.

The list affects only extensions with an **Auto**, **On**, and **Off** setting. Vis removes disabled
tools from the session's Python sandbox and rejects calls through saved handles. MCP server names
stay in the sandbox. The common extension prompt and the text the runtime adds can still mention a disabled tool.

### Change the tools of a saved session

A saved session keeps its tool list. To replace it, pass `--tools` when you reopen the session:

```bash
vis-agent -p --session-id 6d78b3f2 --tools -py.repl_stop "Run the tests"
vis-agent tui --continue --tools py.lint_code,py.repl_eval
vis-agent tui --resume --tools '*'                # every tool on again
```

The new list persists across later resumes. In the terminal, the list applies only to the first
saved session you open. That is the session from `--session-id` or `--continue`, or the one you
choose with `--resume`. `VIS_TOOLS` does not change saved sessions.

A program can [change the tools of a session](sessions-api.md#change-the-tools-of-a-session) at any
time. A busy session uses the new list at its next step.

### Turn tools off for a project, group or session

To keep tools off across a scope, add `tools` to a global or project file:

```yaml
# vis.yml
tools:
  deny:
    - py.repl_*          # no Python REPL tools
  allow:
    - clj.lint_code      # of clj, keep only these two tools
    - clj.run_tests
```

Both lists accept `--tools` names and `*` patterns. `allow` keeps only matching tools from the
extensions it names. New tools that those extensions add later stay off. `deny` turns off only
matching tools.

You can also use **Allowed tools** and **Turned-off tools** in global, project, group, or session
settings. The rows suggest names from the session's extensions. If a name matches no tool, Vis
rejects the change without saving it.

Vis applies all lists from configuration files, settings scopes, and `--tools`. A narrower scope
cannot restore a tool that a wider scope turns off. A session inherits the lists of the session that
starts it.

New and resumed sessions get the lists at startup. Changes during a session take effect on the next
tool call.

## Providers and models

The UI has presets and sign-in for OpenAI, Anthropic, OpenAI Codex, GitHub Copilot, Google
Antigravity, Z.AI, Ollama, and LM Studio. For Anthropic, choose the API or the coding plan. In YAML,
you can also add an endpoint that uses a supported API format, such as a local model:

```yaml
providers:
  - id: anthropic
    api_key: ${ANTHROPIC_API_KEY}
    models:
      - name: claude-sonnet-4-5-20250929
  - id: my-gateway
    compatibility: openai            # endpoint's API format
    base_url: https://gateway.example.com/v1
    api_key: ${LLM_TOKEN}
    models:
      - name: qwen3-coder-30b
        context: 262144          # input window
        output_limit: 32768      # max output tokens
        is_tools_supported: true
  - id: my-responses-gateway
    compatibility: openai-responses
    base_url: https://gateway.example.com/v1
    api_key: ${GATEWAY_TOKEN}
    responses_path: /responses       # only when served off another path
    is_stateless: true               # load-balanced replicas
    models:
      - name: gpt-5.6
```

| Level | Keys |
| --- | --- |
| Provider | `compatibility`, `base_url`, `api_key`, `api_key_command`, `responses_path`, `api_style`, `llm_headers`, `extra_body`, `is_stateless`, `is_vision_supported`, `cloud_project` |
| Model | `context`, `input_limit`, `output_limit`, `is_tools_supported`, `is_reasoning_supported`, `is_vision_supported`, `is_parallel_tool_calls_supported`, `api_style` |

`cloud_project` is the Google Cloud project of a Gemini Code Assist sign-in. If you do not set it,
Vis gets the project of your account from Google.

Omit `api_key` for managed sign-in, such as Copilot or a coding plan. Set model limits for accurate
context checks and an accurate output cap.

Renamed keys:

| Older key | New key |
| --- | --- |
| `tool_call`, `is_tool_call`, `is_tool_calls_supported` | `is_tools_supported` |
| `reasoning`, `is_reasoning` | `is_reasoning_supported` |
| `vision`, `is_image_input` | `is_vision_supported` |
| `parallel_tools`, `is_parallel_tool_calls` | `is_parallel_tool_calls_supported` |

Vis reads an older key as the new key and gives a warning that names the file. If a model also
sets the new key, the new key wins and the warning tells you to remove the older key. Vis writes
only the new keys.

The model picker lists your configured models in order, then the models the provider reports. Vis
does not offer or save image, video, speech, or embedding models.

To add a provider that needs its own integration, read
[Provider extensions](provider-extensions.md).

### Set verified limits for a model

Vis checks input and context limits before it sends a request. The model catalog or the provider's
live model list supplies those limits. If neither source has valid limits, Vis stops the turn with
**Model limits unavailable** without sending the request.

To continue, set the limits in `vis.yml` to the values the provider publishes for your account. For
example, set the limits for Claude Sonnet 5.5 on GitHub Copilot:

```yaml
providers:
  - id: github-copilot
    models:
      - name: claude-sonnet-5.5
        context: 1000000         # total window
        input_limit: 872000      # max input tokens
        output_limit: 128000     # max output tokens
```

These values override discovery for that model only. The output limit must be less than `context`.
The input limit can equal `context` but cannot exceed it.

If the live list has no valid limits, the [gateway log](logging.md) reports
`model-metadata-unavailable`. The warning shows the provider's limit fields for that model, or
similar model IDs if none matches. You can attach the warning to a bug report because it contains no
credentials.

### Reduce latency with Anthropic threads

If you require zero data retention, turn threads off. Anthropic keeps encrypted conversation data in
memory for up to one hour after the last use. You cannot delete a thread through the API.

Vis uses Message Threads by default on the direct Anthropic API, but not with coding-plan OAuth or
compatible proxies. Set `extra_body.thread` to `null` to turn threads off. Remove the key to turn
them back on:

```yaml
providers:
  - id: anthropic
    api_key: ${ANTHROPIC_API_KEY}
    extra_body:
      thread: null
```

While a thread is available, Vis sends only new messages. After five idle minutes or after
compaction, Vis starts a new thread with the full history. Prompt caching stays on. Token prices and
rate limits stay the same.

For details, read
[Anthropic's Message Threads documentation](https://platform.claude.com/docs/en/build-with-claude/message-threads).

### API format

Set `compatibility` to the endpoint's API format. `api_style` is the router's name for the same
setting and takes priority. Set a format on a model only if models on that endpoint use different
APIs.

| Format | Request | Aliases |
| --- | --- | --- |
| `anthropic` | `{base_url}/messages` | `claude`, `anthropic-messages`, `messages` |
| `openai` | `{base_url}/chat/completions` | `openai-chat`, `openai-compatible`, `chat`, `chat-completions` |
| `openai-responses` | `{base_url}` + `responses_path` | `responses`, `openai-compatible-responses` |
| `gemini` | Gemini `generateContent` | `google`, `google-gemini` |

Vis ignores case and treats `_` and `-` alike. It rejects an unknown format when it loads the
configuration. If you set `responses_path` without a format, Vis uses `openai-responses`.

If a gateway supports chat completions and Responses, declare which API you use. Each rejects
tool-call IDs from the other with a 400 error, so switching formats can fail a turn.

### Default and fallback

When you pick a model in the UI, Vis saves one default provider and model for the whole
configuration:

```yaml
default_provider: zai-coding-plan
default_model: glm-5.3        # or one line: zai-coding-plan/glm-5.3
```

If `default_model` is not in the provider's catalog, Vis uses its first model. Without a default,
Vis uses the first provider and its first model.

To handle rate limits and provider failures, set a fallback:

```yaml
fallback_provider: anthropic-coding-plan   # must differ from default_provider
fallback_model: claude-sonnet-5
```

Vis tries the fallback right after the default, then tries other providers in configuration order.
When you sign out of a provider, Vis clears the pair that uses it.

Put these pairs in `~/.vis/config.yml`, `~/.vis/state.yml`, or the gitignored
`<project>/.vis/config.yml`. Vis warns and ignores either pair in a committed `<project>/vis.yml`.

Use `--model provider/model` to choose a model for one run without saving it. A provider with a
built-in preset and managed sign-in needs no configuration:

```bash
vis-agent -p --model zai-coding-plan/glm-5.3 "task"
vis-agent -p --model glm-5.3 "task"       # on the active provider
```

### Default thinking level

To set the default thinking level for new sessions, open the provider's menu:

- In the Companion app, open **Settings** and the provider's row actions. Select
  **Default thinking**.
- In the terminal, open the provider list and select **Set Thinking Level...**.

Choose quick, balanced, or deep. With **Simplified thinking modes** off, choose an exact level the
provider's models offer. To clear your choice, select **Use the built-in level**. Vis saves the
setting on the provider:

```yaml
providers:
  - id: anthropic
    reasoning_level: deep       # quick, balanced or deep
  - id: openai
    reasoning_effort: high      # an exact level, used when simplified modes are off
```

The reasoning control in the session footer changes only that session. `toggles.reasoning_level` and
`toggles.reasoning_effort` have no effect.

### Environment references

Use `${NAME}` in a string value. Vis does not expand `$NAME` or map keys.

An unset variable does not prevent Vis from loading the configuration. The provider manager and
`vis-agent doctor` mark the provider unusable, and the router skips it. If you select that provider,
Vis returns an error.

When Vis saves configuration, a value that consists of one reference stays `${NAME}`. Vis does not
write the resolved secret in its place.

### Images

Vis sends pictures, matplotlib figures, and other `image/*` attachments only to models that can read
images. For known models, Vis checks the catalog. To override the catalog, set `is_vision_supported`
on the model:

```yaml
providers:
  - id: my-gateway
    compatibility: openai
    base_url: https://gateway.example.com/v1
    models:
      - name: qwen2.5-vl-72b
        is_vision_supported: true     # reads images
      - name: qwen3-coder-30b
        is_vision_supported: false    # gets a text description of each picture
```

Use `true` for a local or private model that can read images but is not in the catalog. On a
provider, `is_vision_supported: false` blocks images for all its models, even if a model says
`true`. A provider extension uses `ProviderModel(is_vision_supported=...)`.

### GitHub Copilot

Vis sends `X-Initiator: user` to Copilot only on the first iteration of a turn. It sends
`X-Initiator: agent` on tool-call continuations and internal calls such as session titling.
Copilot sets the charge, so neither header guarantees a price. To override the header, set
`X-Initiator` in `llm_headers`.

If you send a greeting or another trivial message to a Claude model on Copilot, Vis omits the
reasoning parameter.

### Evaluation runs

Use `--reasoning-effort LEVEL` to replace Vis's adaptive levels with one exact level the model
offers, such as `high` or `max`. The JSON output includes an `eval` object that describes the run.
The run exits with status `2` if Vis rejects the provider, model, or level, or if an iteration
switches provider or model.

## System prompt

To add text to the built-in prompt, set `system_prompt` to a string:

```yaml
system_prompt: Prefer restructuredText docstrings. Do not edit generated/.
```

To replace the prompt, use a map with `is_replace: true`:

```yaml
system_prompt:
  text: You are …
  is_replace: true
```

A project `.vis/SYSTEM.md` or a global `~/.vis/SYSTEM.md` takes priority over `is_replace: true`.
Vis adds text from `.vis/APPEND_SYSTEM.md` or `~/.vis/APPEND_SYSTEM.md` after any text from
`system_prompt`. See [System prompt files](project-instructions.md#system-prompt-files) for file
order. Put repository conventions in `AGENTS.md` instead.

## Environment

Vis loads the project's `.env` and `.env.local` for Bash, REPLs, test runners, and extensions it
starts. The parser accepts `NAME=value`, `export NAME=value`, quotes, and comments.

Use `environment:` for variables that a dotenv file cannot supply. Reference secrets instead of
putting their values in YAML:

```yaml
environment:
  OPENAI_API_KEY: {env: WORK_OPENAI_KEY}       # another process variable
  STRIPE_KEY: {dotenv: STRIPE_TEST_KEY}        # a dotenv entry under a new name
  EXA_API_KEY:
    keychain: vis-exa                          # macOS Keychain or secret-tool
    account: alice                             # optional
  GITHUB_TOKEN:
    command: [gh, auth, token]                 # trimmed stdout is the value
  VIS_MANAGED: {literal: "true"}               # non-secret marker
```

Each entry takes one source. A declared name does not fall back to dotenv files or the parent
environment. A blank value leaves the variable unset.

Wrap a literal in `literal`. Vis rejects literal values for names that look like credentials, such
as `*_KEY`, `*_TOKEN`, `*_SECRET`, and `*_PASSWORD`. Vis retrieves command and keychain values
without a shell, caches them briefly, and does not log them.

Vis checks sources in this order everywhere:

1. `environment:`
2. `.env`
3. `.env.local`
4. The environment Vis inherited at startup

With the jail off, child processes inherit the parent environment. With the jail on, they do not,
and `{env: NAME}` lets you pass one variable. Vis always blocks `LD_*`, `DYLD_*`, `PERL*`, and
`BASH_ENV`. Child processes do not inherit `NODE_OPTIONS` from Vis's startup environment. To pass
it to them, declare it under `environment:`.

A `bash` call can add or override variables. Use a source reference for a secret because Vis records
literal values in the transcript:

```python
sh = await bash("npm test", env={"NODE_ENV": "test"})
sh = await bash("./deploy.sh", env={"STRIPE_KEY": {"keychain": "vis-stripe"}})
```

## Router

Set `router` to change retry delays, network timeouts, or spending limits. Omit the block to use the
defaults:

```yaml
router:
  rate_limit:
    same_provider_delays_ms: [2000, 3000, 6000]
    is_respect_retry_after: true
    is_fallback_provider: true    # may a rate-limited turn move to another provider
  network:
    timeout_ms: 300000
    idle_timeout_ms: 45000
  budget:
    max_tokens: 1000000
    max_cost: 5.0
```

## Turn limits

Set `turn_limits` to stop one turn before it uses too many model calls or tokens. Omit the block to
use the defaults:

```yaml
turn_limits:
  max_iterations: 200          # model calls in one turn
  max_tokens: 20000000         # provider input and output tokens in one turn
  max_repeated_failures: 3     # identical failures of one tool call
```

A tool call is identical when the tool and its arguments are the same. Vis ignores the order of
keys and the white space at the start and end of each string. When an identical call fails again
with the same error, the model gets a short result. That result tells the model to change its
approach or stop.

When one call fails `max_repeated_failures` times with the same error, the turn stops. The
terminal and the Companion app show the reason as the turn error. A call that succeeds resets its
count. A call with other arguments has its own count.

When a turn reaches `max_iterations` or `max_tokens`, it stops with an error that names the key.
Set a key to `0` to turn its limit off. `max_repeated_failures` is `0` or at least `2`. A
[goal](project-instructions.md#iteration-budget) has its own budget of model calls, so these two
limits do not apply to it. The `router.budget` limits count all the turns of the gateway process.

## Jail, filesystem and network

The jail is off by default, so Bash and language processes run with your full permissions. Turn it
on before running untrusted code. With `jail.enabled: true`, commands run under Seatbelt on macOS or
bubblewrap on Linux and use the gateway's egress proxy. Vis returns an error on unsupported hosts.

Declare directories in `filesystem.roots` and allow them by ID in `jail.filesystem.allow`.
Vis still reads the old `workspace.filesystem` key and reports a notice that asks you to rename it.
The jail does not expose unlisted roots apart from [runtime grants](jail.md#runtime-grants),
[tool caches](jail.md#tool-caches), and the Vis state directory.
To exclude files from every grant, use `jail.filesystem.deny_read` or `jail.filesystem.deny_write`.
Vis file tools honor these rules even with the jail off. Turn on the jail to apply them to child
processes too. See [Deny specific files](jail.md#deny-specific-files).

| Key | Meaning |
|---|---|
| `id` | Name in the allow list and the UI |
| `path` | Absolute or `~`-relative directory |
| `description` | Optional description for the model |
| `runtime_settings` | Optional map of settings by runtime ID |
| `access` | `read-write` or `read-only` |
| `search` | Whether search indexes the directory |
| `when`, `optional` | Mount only on some hosts or when the path exists |

The embedded runtime gives each allowed, searchable root a `Path` named for its directory.
Set `runtime_settings.python.root_alias` on a root to use another name, such as `reference_path`.
`project_root_path` points to the current project.

Vis always allows the Vis state directory. The state directory is `~/.vis` unless you set `VIS_HOME`.
Vis does not grant access to `~/.vis` by default when `VIS_HOME` points elsewhere.

```yaml
# vis.yml
filesystem:
  roots:
    - id: sibling
      path: ~/sibling-repository
    - id: reference
      path: ~/shared-reference
      access: read-only
      runtime_settings:
        python:
          root_alias: reference_path
    - id: datasets
      path: ~/datasets
      description: Large test data
      search: false
    - id: cuda
      path: /usr/local/cuda
      when:
        exists: /usr/local/cuda
    - id: scratch
      path: ~/scratch
      optional: true
jail:
  enabled: true
  environment: declared          # or inherit
  filesystem:
    allow: [sibling, reference, datasets, cuda, scratch]
    deny_read:                   # patterns denied to every jailed reader
      - .env
      - "**/.env*"
    deny_write:
      - deploy/production
    tool_caches: true            # default: grant ~/.npm, ~/.cargo/registry and other caches
  keychain: true                 # let gh/git credential helpers reach the OS keychain
  network:
    allowed_domains:
      - github.com
      - npmjs.org
    denied_domains:
      - example.invalid
    allow_private: false
    inbound_ports:               # ports a confined server may listen on
      - 5273
```

`when.os` accepts `macos`, `linux`, `wsl`, or `windows`. Run `vis-agent doctor` to find missing
paths in the allow list.

Vis can jail only processes it starts. Attaching to a process cannot add a jail, and a running
process keeps its original profile. For network rules and help with denied
operations, read [Process jail and network policy](jail.md).

Shared Python packages live in `~/.vis/python/packages` unless you set `VIS_PYTHON_PACKAGES`.
Project installs still use their uv environment. Vis stores bytecode in `~/.vis/python/pycache`
unless you set `VIS_PYTHON_PYCACHE_PREFIX`. Use `VIS_PYTHON_HOME` and `VIS_PYTHON_NATIVE_PATH` to
select another runtime. Vis reads these variables at startup.

## Python TLS validation

Set `runtime_settings.python.tls_strict` in `~/.vis/config.yml` or a project `vis.yml`. The normal merge order
applies. Python uses strict TLS validation by default:

```yaml
runtime_settings:
  python:
    tls_strict: true
```

If a trusted corporate CA fails strict X.509 checks, ask your administrator for a correctly issued
CA first. For example, a CA can fail if its `Basic Constraints` extension is not critical. If you
have to use that CA, set the YAML boolean `false`, not the string `"false"`:

```yaml
runtime_settings:
  python:
    tls_strict: false
```

This clears only `ssl.VERIFY_X509_STRICT`, which covers several X.509 requirements. Python still
verifies the trust chain, certificate signature, expiry, and host name. Disabling strict checks
accepts more certificates. It does not repair or add a certificate, or retry a failed handshake
without verification.

The merged setting applies to `py3`, trusted Python extensions, and `vis-agent python` with or
without `--shared`. It also applies to language extension REPLs that use `vis-agent python`. Python
`ssl` contexts honor it, including those that the standard library and libraries create with
`ssl.SSLContext`. `gh`, `curl`, uv, external Python processes, and other TLS
implementations do not.

Vis sets `VIS_PYTHON_TLS_STRICT` to `true` or `false` for that Python process. After a change, run
`/reload` to rebuild session workers. If the gateway already has a worker that registers extensions,
restart Vis. Existing connections keep their settings.

## Python package index

Use `runtime_settings.python.index_url` in `vis.yml` to set the primary index for the embedded runtime. Use a literal
HTTP or HTTPS URL with no credentials, query string, or fragment. Keep authentication out of
committed YAML. For example, use the gateway user's `.netrc`.

```yaml
runtime_settings:
  python:
    index_url: https://gateway.example.com/simple
```

The setting applies to managed pip installs, `vis-agent python uv`, and automatic preparation of
extension projects. The installers handle it differently:

- For pip, `index_url` overrides the primary index from `PIP_INDEX_URL` or `pip.conf`.
- For uv, Vis sets `UV_DEFAULT_INDEX` only if neither `UV_DEFAULT_INDEX` nor `UV_INDEX_URL` is set.
  Use `--default-index` to override it on the command line. The deprecated `--index-url` and `-i` do
  not override `UV_DEFAULT_INDEX`. uv still manages named indexes and package source pins.

Without `index_url`, pip and uv keep their inherited settings. Other settings, such as extra
indexes, proxies, and certificates, stay the same. An invalid URL stops the install without falling
back to a public index. Changing the index does not reinstall existing packages.

Prefer one company index that serves both private and public packages. Extra indexes are not ordered
fallbacks and can cause dependency confusion.

## Python import roots

After `vis-agent python uv sync --project .`, run `vis-agent python -m your_package` from the same
directory. The standalone CLI selects one environment before Python starts:

| Mode | When the CLI uses it | What Python loads |
| --- | --- | --- |
| Project | The current directory has `.venv` or `pyproject.toml`, or you set `UV_PROJECT_ENVIRONMENT`. | Only that environment's packages, distribution metadata, editable `.pth` files, and import hooks. No shared Vis packages or their startup hooks. |
| Shared packages | You run outside a project. | Packages in `~/.vis/python/packages` or `VIS_PYTHON_PACKAGES`. |
| Shared packages inside a project | You run `vis-agent python --shared -m your_tool`. | Shared packages and explicit `PYTHONPATH`, but no project activation or configured or inferred source roots. |

Use `UV_PROJECT_ENVIRONMENT` to select another project environment. Relative paths start at the
current directory. The CLI does not search parent directories, create an environment, or sync
dependencies. If it finds `pyproject.toml` but no prepared environment, it reports a sync error.

The environment must match the embedded Python's version and platform. If the matching site-packages
directory is missing, the CLI reports a diagnostic. In either error case, the CLI does not fall back
to shared packages. To run the project's own interpreter, use
`vis-agent python uv run --no-sync python -m your_package`.

Allow the filesystem roots that contain editable source or custom environments because activation
runs inside the sandbox. Activate only environments you trust because editable import hooks can run
code. The standalone CLI does not add project packages to agent `py3`.

`vis-agent python` adds source roots to `sys.path`, so `vis-agent python -m pytest tests/` can
import a `src/` layout without `PYTHONPATH`. Vis reads roots from `pyproject.toml`, `setup.cfg`,
`pytest.ini`, and `tox.ini`. In `pyproject.toml`, it checks setuptools, pdm, poetry, hatch, and
pytest `pythonpath`. Without this metadata, Vis does not infer roots. To declare them yourself:

```yaml
# vis.yml
runtime_settings:
  python:
    source_paths: [src, lib/vendor, ~/shared/py]
```

`PYTHONPATH` comes first, then configured roots, then inferred roots, then packages from the
selected environment. An [editable package install](extension-development.md) supplies its roots
through `.pth` files or backend hooks. It does not need a layout override. Import roots do not grant
filesystem access or install dependencies.

## Python extension environment

By default, each project extension with a uv project uses its own environment, usually `.venv`. If
you install project dependencies with `vis-agent python --shared uv sync`, set `runtime_settings.python.environment`
to `shared` for those extensions:

```yaml
# vis.yml
runtime_settings:
  python:
    environment: shared
```

With `shared` instead of the default `project`, extension workers import `~/.vis/python/packages`.
`py.run_tests` and `py.repl_start` use `vis-agent python --shared` rather than the project's
`.venv`.

Run `/reload` after the change. Extensions read the setting with
[`python.environment()`](extension-api.md#python-environment). For setup and limits, read
[Use shared packages for project extensions](extension-development.md#use-shared-packages-for-project-extensions).

`py.repl_start` installs project dependencies before it starts the REPL. To keep a prepared
environment unchanged, such as one in a container image, set `runtime_settings.python.dependency_sync` to `never`:

```yaml
# vis.yml
runtime_settings:
  python:
    dependency_sync: never
```

With `never` instead of the default `auto`, Python language tools install nothing.
`py.repl_start(upgrade=True)` returns an error. Extensions read the setting with
[`python.dependency_sync()`](extension-api.md#python-environment).

All extensions in a session share one worker, interpreter, and set of loaded modules. Each looks in
its own environment first, but if two need different versions of a package, both use whichever
version loads first. Give extensions that share a worker compatible dependencies.

## MCP servers

Add an MCP server to give Vis tools and other content from that service. The UI, the API, and
`vis-agent mcp add --scope user` save servers in `~/.vis/state.yml`. To change a server you declared
in another file, edit that file. The UI cannot edit its definition.

### Add a server from the CLI

Before you start Vis in an untrusted repository, inspect its `.mcp.json`. Vis reads the Claude Code
format and starts each server in that file. A stdio server can run a repository command.

`vis-agent mcp` accepts the `claude mcp` commands `add`, `add-json`, `add-from-claude-desktop`,
`get`, `list`, and `remove` with the same arguments. For a local server, put `--` before its command
and arguments:

```bash
vis-agent mcp add --transport http notion https://mcp.notion.com/mcp
vis-agent mcp add --transport sse asana https://mcp.asana.com/sse
vis-agent mcp add --env AIRTABLE_API_KEY=<KEY> airtable -- npx -y airtable-mcp-server
vis-agent mcp add-json weather '{"type":"stdio","command":"weather-mcp"}'
vis-agent mcp list
vis-agent mcp get notion
vis-agent mcp remove notion
```

Use `--scope` or `-s` to choose where Vis saves the definition:

| Scope | File | Who uses the server |
|---|---|---|
| `local`, the default | `.vis/config.yml` in the current directory | You, in this project |
| `project` | `.mcp.json` in the current directory | Everyone who uses the project |
| `user` | `~/.vis/state.yml` | You, in all your projects |

For the same server name, `local` overrides `project`, and `project` overrides `user`. In project
scope, `vis.yml` overrides `.mcp.json`.

To use a fixed callback port with a registered OAuth client, pass the registered port:

```bash
vis-agent mcp add --transport http --client-id <CLIENT_ID> --client-secret \
  --callback-port 8080 my-server https://mcp.example.com/mcp
```

- `--client-secret` prompts for the secret or reads `MCP_CLIENT_SECRET`. Vis keeps it in
  `~/.vis/mcp-tokens`, not in a configuration file. `remove` deletes it. Only the gateway that signs
  in reads that directory, so Vis rejects the option for a remote gateway.
- `--callback-port` sets `auth.callback_port`. Sign-in returns to the registered address
  `http://localhost:<PORT>/callback`.

To use Vis tools from another MCP client, such as Claude Desktop, run `vis-agent mcp serve` over
standard input and output:

```json
{"mcpServers": {"vis": {"command": "vis-agent", "args": ["mcp", "serve"]}}}
```

With `-d`, `--debug`, or `--verbose`, `serve` writes each message to standard error. Invalid
commands exit with code 2, the usual Vis usage error. Claude Code uses 1.

To add a server to one group or session with `--scope group` or `--scope session` and `--target-id`,
read [Scoped MCP servers](#scoped-mcp-servers).

### Connections and transports

All sessions share one gateway connection per enabled server. The gateway reconnects after a crash.
**Kill** disconnects the server until you select **Start** or restart the gateway. To keep it off
across restarts, set `enabled: false`.

For a server URL, Vis tries Streamable HTTP, then falls back to HTTP+SSE at the same URL if an older
server refuses the request. To use only HTTP+SSE, set `transport: sse`.

Vis supports both MCP generations without extra configuration. Vis asks which MCP protocol versions
the server supports. A server on revision `2026-07-28` answers, and Vis sends each request without a
session. Other servers get a session. A local server that does not answer within one second also
gets the older startup request.

If a Streamable HTTP server switches between MCP generations and refuses a read, Vis reconnects
and retries the read once. Vis returns the error for a refused tool call instead, because the call may have changed data.

A running call appears as a [Task](sessions.md#find-and-cancel-a-task). If you cancel it, Vis sends
one `notifications/cancelled` message with the request ID.

Vis keeps one stream open per Streamable HTTP server for questions and changes such as a new tool
list. Set `listen: false` to turn off that stream.

### Interactive tool results with MCP Apps

A tool can return a chart, form, or other interactive view through MCP Apps. Vis announces that
support to each server. The view appears under the call:

- In the Companion app or web app, use the full screen button to enlarge the view in the transcript.
- In the terminal, select the attachment to open the view in your browser. The terminal cannot show
  the view itself. The browser connects to the gateway with a one-time code.

The view runs in a sandboxed frame that cannot read app data. It can reach only the addresses the
server declares for it.

The view can call its server's tools, except those reserved for the model. The model cannot see
tools reserved for the view. Before the view can send a session message, the app asks you to
**Send** or **Deny** it. The model reads the latest state the view reports with your next message.

### Questions, roots, and sampling

When a server needs input during a tool call, Vis shows a form in the terminal or Companion app. The
call waits while you choose **Send** or **Decline**. See [Forms and user input](human-input.md).

By default, local servers receive the session root and other searchable session folders as MCP roots.
Servers at a URL do not receive them. To change the rule for one server, set `roots: true` or
`roots: false`.

Sampling lets a server ask a model for an answer. It is off by default. Set `sampling: true` only
for a server you trust:

```yaml
mcp:
  servers:
    research:
      transport: stdio
      command: research-mcp
      sampling: true
```

Vis shows each request before it sends the text to a model. Select **Allow** or **Decline**. If you
allow it, Vis sends only the text to a low-cost model, and the request costs tokens.

MCP deprecated roots and sampling in revision `2026-07-28`. Both still work with current servers.

### Long tool calls

A server on revision `2026-07-28` can return a task for a slow tool call. Vis checks its state at
the interval the server sets, from 100 ms to 60 seconds. The call waits until the task completes,
fails, or is canceled.

Vis shows task questions in a form, as it does for other tool calls. If you stop the turn, Vis asks
the server to cancel the task. The server can still finish the work.

### Tools, resources, prompts, and skills

The agent can list and read a server's tools, resources, prompts, and skills. Ask in plain words.
For example, say "Read the resource `file:///logs/app.log` on the `files` server."

- The agent calls tools by server and tool name. It can open a tool's help page before connection,
  and Vis connects the server when it does.
- The agent opens prompts as help pages. A prompt with no arguments includes its text.
- The agent sees connected servers' resources as attachments and reads one as it reads a file you
  attach.

A server on revision `2026-07-28` can provide skills. The agent finds them by name and description
and opens them as help pages. Vis reads `SKILL.md` and the other skill files only when the agent
opens them. Each file must be listed and match its listed size and digest. Vis puts the server name
first in each MCP skill's name, so the skill cannot replace a project skill.

### Sign in to a server

When an HTTP server requests OAuth with status `401`, the gateway starts sign-in. In the terminal,
use **MCP Servers**. From the command line, add the server, start OAuth, and complete the flow:

```bash
vis-agent mcp add --scope user --transport http linear https://mcp.linear.app/mcp
vis-agent mcp auth-start linear
# open the printed URL, approve, then paste the redirect URL or code:
vis-agent mcp auth-complete linear --flow-id <FLOW_ID> --input "<URL_OR_CODE>"
vis-agent mcp list
```

If you have a static token, supply it as a header to skip OAuth:

```bash
vis-agent mcp add --transport http linear https://mcp.linear.app/mcp \
  --header "Authorization: Bearer <TOKEN>"
```

When Vis registers an OAuth client, the default name is `Claude Code`. Set `auth.client_name` to
change the OAuth name for one server, not the MCP handshake name. Figma does not need an override:

```yaml
mcp:
  servers:
    figma:
      transport: streamable_http
      url: https://mcp.figma.com/mcp
```

If you already signed in, sign out and back in to register with the new name. The server can still
reject registration.

If the provider gives you a registered client, set `auth.client_id` and reference its secret. Vis
then skips registration and does not send `auth.client_name`:

```yaml
mcp:
  servers:
    figma:
      transport: streamable_http
      url: https://mcp.figma.com/mcp
      auth:
        client_id: <CLIENT_ID>
        client_secret: ${FIGMA_CLIENT_SECRET}
```

Vis does not accept a plaintext secret here. If sign-in fails, the error shows the failed step, the
server's HTTP status, and its reason.

Some authorization servers accept a client document instead of registration. Vis sends
`https://vis.blockether.com/oauth/mcp-client.json` as the client ID for those servers. The consent
screen shows `Vis`. Point `auth.client_metadata_url` at your own document or set it to `false` to
register a client:

```yaml
mcp:
  servers:
    figma:
      transport: streamable_http
      url: https://mcp.figma.com/mcp
      auth:
        client_metadata_url: false
```

If you set `auth.client_id`, Vis uses it. Otherwise, Vis uses a client document if available or
registers a client.

### Get a token without a browser

If the server issues tokens to programs without browser sign-in, choose an `auth.grant`:

| `auth.grant` | Use it when | Also set |
|---|---|---|
| `client_credentials` | The provider gives you a service client. | `client_id` and either `client_secret` or `private_key_file` |
| `jwt_bearer` | Your platform gives the workload a signed token. | `assertion_file` |
| `enterprise_managed` | Your company's identity provider controls access. | `idp_issuer` or `idp_token_endpoint`, plus `idp_id_token_file` |

```yaml
mcp:
  servers:
    reports:
      transport: streamable_http
      url: https://mcp.example.com/mcp
      auth:
        grant: client_credentials
        client_id: <CLIENT_ID>
        private_key_file: /etc/vis/reports-key.pem
```

With a private key, Vis sends a signed assertion instead of a secret. The key determines the
algorithm, `ES256` or `RS256`. Vis rereads a token file on every token request. For
`enterprise_managed`, add `idp_client_id` and `idp_client_secret` if the identity provider requires
a client.

`private_key`, `assertion`, `idp_client_secret`, and `idp_id_token` accept only environment
references such as `${REPORTS_KEY}`. If the server refuses the grant, Vis marks it unhealthy and
shows the reason the server gives.

DPoP binds a token to the client's key, so a stolen token does not work elsewhere. Vis uses DPoP if
the server asks for it. Set `auth.dpop: true` to always ask for a bound token or `auth.dpop: false`
to never ask.

### Server names and other commands

Vis uses lowercase letters, digits, and hyphens in server names. For example, `Figma Dev` becomes
`figma-dev`. Vis rejects names without a letter or digit.

The `test` command in `vis-agent mcp` takes the same arguments as `add` and connects without saving.
Other commands are `enable`, `disable`, `kill`, `start`, `auth-poll`, `auth-cancel`, and
`auth-logout`. If you save a server without `env` or `headers`, Vis keeps the stored values.

## Feature toggles

Run `/reload` after you edit `toggles`:

```yaml
toggles:
  bash: false           # default true; removes bash(...) from the sandbox
  introspection: true   # default false; lets the agent read its own session data
  council: true         # default true; classified project messages, replies and explicit pings
  automations: true     # default false; lets schedules and webhooks start turns (see automations.md)
```

## Machine settings

Open machine settings to change settings for one gateway:

- **General** covers the agent name, Council with Subagents, apps, sounds, voice, notifications, and
  experimental features.
- **Providers** covers accounts and model request options, such as automatic fallback.
- **Permissions** covers files, network, process access, and sandbox tools.
- **Tools** covers MCP servers and extensions.
- **Automations** covers prompts that run on a schedule or webhook.

The terminal has the same sections except for **Automations**. Notifications and speech engines are
also available only in the Companion app.

In the terminal, select **Add provider** in the **Providers** header. **Configured providers** lists
accounts, and **Configuration** holds provider options. To add an MCP server, select **Add** in the
**MCP servers** header after **Tools**.

## Project, group and session settings

Open the settings for the scope you want to change:

- In the Companion app, select **Settings** with the cog icon in a session's **…** menu. For a
  project or group, select **Settings** from its actions.
- In the terminal command palette, select **Session settings**, **Group settings**, or
  **Project settings**.

Each row shows the value in effect and where it comes from. Select **Use inherited value** to remove
only the override at the open scope.

### Which value applies

Settings apply in order from global to project to group to session. The most specific value wins.
`false` counts as a value, so a session can keep a setting on even after its group turns it off.

If a narrower scope sets the value for the open session, Settings locks the row and names that
scope. For example, your project's `vis.yml` can set `toggles.bash: false`. The global
**Bash commands** row is then locked while a session from that project is open. To change it, use
**Project settings**.

Each scope saves changes in a different place:

- **Global** changes apply to the gateway and all its connected clients.
- **Project** changes go to the project's `.vis/config.yml`, which overrides `vis.yml` without
  editing it.
- **Group and session** changes go to the gateway database.

A session you move keeps its overrides and inherits values from its new project and group. New
sessions and forks inherit from their project and group, not from the source session.

Provider setup, credentials, OAuth, and the start and stop of shared MCP servers stay global. Themes
and other device preferences stay in the Companion app or terminal. A project cannot expand the
host's global access policy. A group or session can, for example by turning off the process jail for
one session.

### When a change applies

Use the guided editors for paths and access. Changes apply on the next turn. To edit a configuration
file directly, use a text editor outside the Companion app or terminal.

Vis captures reasoning, verbosity, thinking summary, and response speed when you submit a message.
Later changes do not affect running or queued responses.

Changes to skill and MCP availability apply on the next lookup or call, even if the agent already
knows the name. An external call in progress can finish. Turning off a skill globally or locally
removes it from discovery, `doc()`, prompt inventories, and slash commands. The agent keeps text it
already read, and the filesystem rules do not change.

### OpenAI Codex speed

In an OpenAI Codex session, the **Speed** control is under the message input. In the terminal, press
`Ctrl+X m f` to select the next speed. The change applies only to the current session.

| Speed | Service tier | Estimated cost |
| --- | --- | --- |
| **Normal** | Standard | Standard cost |
| **Fast** | Priority | 2 times the standard cost |
| **Ultrafast** | Ultrafast | 6 times the standard cost |

### Thinking modes

**Simplified thinking modes** is on by default. Each tap or key press cycles the reasoning control
through quick, balanced, and deep. Turn the setting off to choose an exact level from the current
model. Vis saves that choice as `reasoning_effort`. If you change models, each turn sends the
nearest level the new model offers.

In the Companion app, open **Application** in **Settings**. In the terminal, use the top section of
**Settings**. A new session starts with its provider's
[default thinking level](#default-thinking-level).

### Extension activation

Optional tool extensions have three engine settings:

| Setting | Effect |
| --- | --- |
| **Auto** | Use the extension's applicability check. |
| **On** | Keep the extension active. |
| **Off** | Hide its tools and reject new calls, including through saved handles. |

You cannot switch core, provider, or channel infrastructure here. The catalog lists settings that
support the selected scope. If a wider scope sets an extension's value, the catalog also shows a read-only row
that names that scope and opens its settings.

Machine settings also list project extensions from the current session. Reload them in Project
settings.

### Scoped MCP servers

Open the MCP panel in the project, group, or session settings to add a server or change its
availability. The scope limits what you can change:

- A local definition overrides an inherited name without editing the parent definition.
  **Use inherited** removes only the local definition.
- A local definition cannot store environment credentials, HTTP headers, or authentication settings.
- Turning a server off for one session leaves the shared connection open.
- Turning a server on cannot start it if the global administrator turned it off.

The CLI accepts a scope and target for `list`, `add`, `remove`, `enable`, and `disable`:

```bash
vis-agent mcp list --scope session --target-id <session-id>
vis-agent mcp add --transport http docs https://gateway.example.com/mcp --scope group --target-id <group-id>
vis-agent mcp disable docs --scope session --target-id <session-id>
vis-agent mcp remove docs --scope group --target-id <group-id>
```

Without a target, `enable` and `disable` manage global servers. For a project target, use the
project ID or canonical root. For a group or session target, use its ID. Authentication and
lifecycle commands apply only to global servers.

### Extension settings

Open **Tools**, then **Extensions**. Each extension with settings has a group under its name. The
`project` tag marks an extension from the current project. The `global` tag marks a machine
extension. Built-in extensions have no tag.

Settings does not run extension code when it opens. After you add, change, or remove an extension
file, reload extensions:

- In the terminal, select **Reload** in the **Extensions** header.
- In the Companion app, select the round arrows next to **Extensions**.

Vis reruns the extension files and rereads their settings. A global reload covers machine extensions
and directs you to Project settings or `/reload` for project extensions. A reload in project, group,
or session settings also covers that project's extensions. Vis lists each scope, its directory, and
the counts of loaded and failed extensions. If the directory has none, Vis says so.

If an extension fails, its group stays in the list and shows the error. If a reload fails after an
earlier load, Vis keeps the earlier version and says so in the group. Stored values remain when an
extension fails, goes away, or loads again.

For passwords and access tokens, Settings shows **Saved** or **Not set**, never the secret. Use
these controls to make changes:

- To save or change a secret, select **Set** or **Replace**, enter the value, and save.
- To delete a secret, select **Remove** and confirm.

Vis stores extension secrets only in global settings, in `~/.vis/state.yml` on this computer. Only
your account can read the file. A project `vis.yml` cannot change the secret. Saved trajectories
show `[REDACTED]` instead.

## Session titling

Vis names a session as soon as it gets the first message. After the turn, one short model call
improves the name:

```yaml
titling:
  mode: llm             # llm | first_sentence | first_words | disabled
  provider: zai-coding-plan   # optional: pin the title call
  model: glm-4.7
```

## Gateway pairing address

Vis puts the addresses it detects on the gateway in each Companion pairing link. If you connect
through a port forward, proxy, or the only address your network allows, put that address first:

```yaml
gateway:
  advertise: 10.0.0.5
```

Use a host, `host:port`, or a full URL. Detected addresses follow as fallbacks. `--advertise` on
`vis-agent gateway start` or `vis-agent gateway pair` overrides `VIS_GATEWAY_ADVERTISE`. That
variable overrides `gateway.advertise`.

Use the YAML key for a gateway that launchd or systemd starts without your shell profile. The key
changes the link, not the gateway's listen address. Clients must still be able to reach the gateway
at that address.

To let the Companion app open company links through the gateway with `gateway.proxy`, read
[Private links](private-links.md).

## Database

Vis saves sessions to `store.db` in the database directory. It uses the first of these that you set,
then falls back to `~/.vis/vis.mdb`:

1. `--db`. Use `--db :memory` for an in-memory database.
2. `VIS_DB_PATH`.
3. `db_spec`:

```yaml
db_spec:
  backend: sqlite
  path: /somewhere/else/vis.mdb
```

`backend` is `sqlite`, the only backend today. Vis does not start with another name.

If you have an older `vis.db`, Vis leaves it alone and starts with an empty `store.db`. Vis does not
migrate sessions from `vis.db`. It rejects `store.db` if the schema version is incompatible.

## Grep

Search, `ls`, and the `@` file list skip each path that Git ignores. Vis reads `.gitignore`,
`.ignore`, and `.rgignore` in each folder, `.git/info/exclude`, and the global `core.excludesFile`.
Vis keeps one file index for each workspace and starts it when you open a session. A file watcher
keeps the index current, and the `@` file list ranks the files that you open or attach first.
A path that you give by name still works. To include a path that Git ignores, such as a directory of vendored
repositories, add it to `include_gitignored_paths`:

```yaml
# vis.yml
grep:
  include_gitignored_paths: [repositories/]
```

`include_gitignored_paths` and `always_exclude` use `.gitignore` pattern syntax. `always_exclude`
replaces the default list, so omit the key to keep the defaults:

- `.git/`, `node_modules/`, `target/`, `build/`, `dist/`, `__pycache__/`, `.venv/`, `.gradle/`,
  `vendor/`, `.next/`, and `out/`.

Run `/reload` after you edit either list.

## See also

- To set or diagnose the `jail` policy, read [Process jail and network policy](jail.md).
- To give Vis project rules or prompt templates, read
  [Project instructions](project-instructions.md) for `AGENTS.md` and `SYSTEM.md`.
- To add providers, tools, or toggles, read [Extending Vis](extending.md).
- To connect clients and resolve token errors, read [Running a gateway](gateway-service.md).
- To read or change settings from a program, read the [Configuration API](configuration-api.md).
