# Configuration

Vis settings choose models, load tools, and control command access. Use Companion for most changes, and YAML to share project settings.

## Quick setup

In Companion, open **Settings** >
**Providers** > **Add provider**. Sign in and pick a model. [API keys, local models, and custom endpoints](#providers-and-models).

## Choose the session runtime

```bash
vis-agent --runtime python -p "Run the tests"
```

| Setting | Scope |
| --- | --- |
| `--runtime` before the command | One start |
| `runtime` in `vis.yml` | Project |
| `vis-agent set runtime <id>` | Machine default in `~/.vis/state.yml` |

`vis-agent set runtime` shows the runtime and its source. The default is `python`.
Saved sessions keep their runtime. On release or beta, `vis-agent update` installs bundled
runtimes. [Runtime manuals and requirements](write-runtime.md#find-runtime-manuals).

## Agent name

Set the project's `agent_name` in `vis.yml`. The default is `Vis`.

```yaml
agent_name: Ada
```

The [Configuration API](configuration-api.md#change-one-setting) saves the name to `~/.vis/state.yml`, overriding project names. Remove the key to restore them.
Use 1 to 80 characters without control characters. Vis trims surrounding spaces and rejects blanks.

UI changes appear immediately, including on remote clients. Reopen after YAML edits. The
name affects the next default system prompt. Custom replacement prompts, titles, and branding
use their own text.

### One fixed name

Set `VIS_AGENT_NAME` before startup to lock the agent name in every session.

```bash
VIS_AGENT_NAME=Acme vis-agent gateway start --require-token
```

In a service unit, use `Environment=VIS_AGENT_NAME=Acme`. Valid values override saved
and project names. Vis ignores invalid values.

For a YAML lock, use global `~/.vis/config.yml`.

```yaml
agent_name: Acme
agent_name_locked: true
```

Without `agent_name`, the locked name is `Vis`. Only global YAML can lock it. Skipping
global configuration skips that lock. The [Configuration API](configuration-api.md#keep-one-agent-name)
saves locks to `~/.vis/state.yml`, overriding `config.yml`. Remove the lock through the API
or set `agent_name_locked: false`. Settings shows **(locked)** and the reason and blocks edits.

## Machine name

Clients show the gateway address's hostname by default. To name it, use global `~/.vis/config.yml`.

```yaml
machine_name: Studio Mac
```

| Priority (highest first) | Source |
| --- | --- |
| 1 | `VIS_MACHINE_NAME`, such as in a service or container |
| 2 | `machine_name` in `~/.vis/state.yml` via the [Configuration API](configuration-api.md#name-the-machine) |
| 3 | `machine_name` in `~/.vis/config.yml` |

[Agent name rules](#agent-name) apply with a 64-character maximum. Vis ignores
invalid `VIS_MACHINE_NAME` values. Set it at the gateway. Project files and Settings
offer no machine name setting.
Companion updates immediately. **Rename** overrides it for that client only. Clear the
field to restore the gateway name.

## Configuration files

Vis reads in order, merges maps, and uses the last non-null value for other keys. The project
is where you start `vis-agent`.

| File | Purpose |
| --- | --- |
| `~/.vis/config.yml` | Global settings |
| `~/.vis/state.yml` | Settings and credentials that Vis writes. Use the UI to make changes. |
| `<project>/vis.yml` | Shared project settings |
| `<project>/.vis/config.yml` | Local project overrides. Keep this file out of Git. |

| Directory | Accepted config names |
| --- | --- |
| `~/.vis` | `config.yml`, `config.yaml`, `vis.yml`, `vis.yaml` |
| Project root | `vis.yml`, `vis.yaml` |
| `<project>/.vis` | `config.yml`, `config.yaml` |

A gateway-wide `agent_name` in `state.yml` overrides project files. Each `extensions`
declaration replaces the whole package entry. [Package scopes and `vis-agent extension sync --trust`](extension-packages.md#declare-packages-in-configuration).

Use `snake_case`. Most booleans start with `is_`. Exceptions include `enabled` and `tls_strict`.
Vis rejects unknown keys. On invalid files, `vis-agent -p` prints each
invalid path and exit with status 2.

```text
Invalid Vis configuration in /project/.vis/config.yml:

  - grep.include-gitignored-paths: unknown key (config is closed) — did you mean "grep.include_gitignored_paths"?
  - mcp.servers.docs.transport: value rejected by the transport contract
```

`vis-agent doctor` and the gateway log show those errors and ignored keys, such as a second
global file or the default and fallback pairs in shared `vis.yml`. Wrong model names fail
at the provider.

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

```bash
vis-agent -p "List the available tools" --no-global                 # only the project configuration
vis-agent -p "List the available tools" --no-project                # only your global configuration
vis-agent -p "List the available tools" --vanilla                   # neither: plain Vis with your providers
vis-agent -p "List the available tools" --extensions gh,clj         # only these extensions
vis-agent -p "List the available tools" --extensions -spel,-uplink  # every extension except these
vis-agent -p "List the available tools" --extensions none           # no optional extension
```

| Flag | What the session leaves out |
| --- | --- |
| `--no-global` | `~/.vis/config.yml`, settings in `~/.vis/state.yml`, `~/.vis/extensions/`, `~/.vis/AGENTS.md`, and global skills |
| `--no-project` | `vis.yml`, `.vis/config.yml`, `.vis/extensions/`, `AGENTS.md` files, and `.vis/skills` |
| `--vanilla` | Both sets of files and settings |

New terminal sessions only. Saved sessions keep their sources, so these flags conflict
with `--session-id`, `--resume`, and `--continue`. Providers, credentials, and default
and fallback models stay available. The flags work with `-p` or `--print` and `--json-schema`.

```bash
vis-agent -p --vanilla --json-schema @city.json "Name the capital of Poland"
vis-agent -p --no-global --extensions -spel --persist "Fix the failing test"
```

Use manifest names, either names to keep or `-names` to skip. Unknown names fail at startup.
Parts without **Auto**, **On**, and **Off** stay on. Flags override `VIS_SOURCES` (`global`,
`project`, or `none`) and `VIS_EXTENSIONS` (extension list).

Edits to skipped files return 409. [Create a session by API](sessions-api.md#create-a-session).

### Choose single tools

```bash
vis-agent -p "List the available tools" --tools py.check,py.repl_eval   # only these two tools of py
vis-agent -p "List the available tools" --tools -py.repl_stop               # every tool except py.repl_stop
vis-agent -p "List the available tools" --tools 'py.repl_*'                 # only the REPL tools of py
```

`--tools` uses extension tool names. For example, `py.check` controls access to
`await py.check()` in the [sandbox](python-sandbox.md#project-language-tools).
Use `py` for Python, `js` for JavaScript and TypeScript, `rs` for Rust and `clj` for Clojure
in filters, calls and help, such as `await doc("py.check")`.

`*` matches any part of a name.
Give either names to keep or `-names` to skip. A keep list affects only named extensions.
Unknown names fail at startup and list available tools. `--tools` overrides `VIS_TOOLS`.

For MCP, Vis matches only the server in names like `linear.get_issue`. `-linear.*`
disables all tools and prompts on `linear` alone. Vis removes disabled tools from the
Python sandbox and rejects calls through saved handles. MCP server names stay in the
sandbox. Extension prompts and runtime text may still mention disabled tools. Only
extensions with **Auto**, **On**, and **Off** support selection.

### Change the tools of a saved session

```bash
vis-agent -p --session-id 6d78b3f2 --tools -py.repl_stop "Run the tests"
vis-agent -p "List the available tools" --continue --tools py.check,py.repl_eval
vis-agent -p "List the available tools" --resume --tools '*'                # every tool on again
```

`--tools` saves the replacement list for the first session opened with `--session-id`,
`--continue`, or `--resume`. Later resumes keep it. `VIS_TOOLS` applies only to new sessions.
Programs can change tools anytime. A busy session picks up the list at its next step.
[Change tools by API](sessions-api.md#change-the-tools-of-a-session).

### Turn tools off for a project, group or session

Add `tools` to global or project YAML.

```yaml
# vis.yml
tools:
  deny:
    - py.repl_*          # no Python REPL tools
  allow:
    - clj.check      # of clj, keep only these two tools
    - clj.run_tests
```

| List | Effect |
| --- | --- |
| `allow` | For each named extension, keep only matching tools. New tools outside the list stay off. |
| `deny` | Turn off matching tools. |

Both lists take `--tools` names and `*` patterns. **Allowed tools** and **Turned-off tools**
in global, project, group, and session settings suggest tools from the session's extensions
and reject unmatched names.

Vis combines file, scope, and `--tools` lists. Any denial wins. A session inherits its
starter's lists. Vis loads them at startup and resume. Live changes apply on the next tool call.

## Providers and models

The UI has presets and sign-in for OpenAI, Anthropic (API or coding plan), OpenAI Codex,
GitHub Copilot, Google Antigravity, Z.AI, Ollama, and LM Studio. In YAML, add any endpoint
that uses a supported API format.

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
| Provider | `compatibility`, `base_url`, `api_key`, `api_key_command`, `responses_path`, `api_style`, `llm_headers`, `extra_body`, `is_stateless`, `is_vision_supported`, `cloud_project`, `access_key_id`, `access_key_secret` |
| Model | `context`, `input_limit`, `output_limit`, `is_tools_supported`, `is_reasoning_supported`, `is_vision_supported`, `is_parallel_tool_calls_supported`, `api_style` |

For Gemini Code Assist, `cloud_project` defaults to the account's project from Google.
`access_key_id` and `access_key_secret` are an optional Alibaba Cloud AccessKey pair for `alibaba-coding-plan` and `alibaba-token-plan`.
With both set, Vis reads the plan quota from the Model Studio console. See [Alibaba plan quota](#alibaba-plan-quota).
Omit `api_key` for managed sign-in. Set model limits for context checks and output caps.

| Older key | New key |
| --- | --- |
| `tool_call`, `is_tool_call`, `is_tool_calls_supported` | `is_tools_supported` |
| `reasoning`, `is_reasoning` | `is_reasoning_supported` |
| `vision`, `is_image_input` | `is_vision_supported` |
| `parallel_tools`, `is_parallel_tool_calls` | `is_parallel_tool_calls_supported` |

Vis reads aliases and warns with the file name. If both keys appear, the new one wins.
Remove the alias. Vis writes only new keys.

The picker lists configured models in order, then discovered models. It skips image,
video, speech, and embedding models when listing or saving.
[Provider extensions](provider-extensions.md).

### Set verified limits for a model

Vis takes the limits from its catalog and the live model list. If a model has none there, set
your provider's published limits for your account in `vis.yml`.

```yaml
providers:
  - id: github-copilot
    models:
      - name: claude-sonnet-5.5
        context: 1000000         # total window
        input_limit: 872000      # max input tokens
        output_limit: 128000     # max output tokens
```

These values override discovery for one model. `output_limit` must be below `context`.
`input_limit` may equal it.

| Limit | What Vis does |
| --- | --- |
| `output_limit` is known | Each request asks for all of it. Vis asks for less only when the input leaves less room in `context`. |
| `output_limit` is unknown | The request has no output limit. The Anthropic Messages format needs one, so Vis sends 32000. |
| `context` is known | Vis compacts the history before the window is full. It keeps up to 16384 tokens free for the reply, and at most a quarter of the window. |
| `context` and `input_limit` are unknown | Vis assumes 128000 tokens for compaction. It never refuses a request because of this guess. |

A compaction replaces the older history with a summary that the model writes. About 20000 tokens
of recent work stay word for word. In a smaller window it is half of the room that the system
prompt and the tools leave. Your older messages are part of the summary. The session history on
disk does not change.

A limit that you set in `extra_body` wins.

If a reply hits the output limit, Vis runs none of its tool calls and does not show its text as
the answer. The model gets the reason and tries again. The turn fails after two cut answers or
three cut replies in a row.

### Reduce latency with Anthropic threads

Direct Anthropic API calls use Message Threads by default. Coding-plan OAuth and
compatible proxies skip them. For zero data retention, set `extra_body.thread` to `null`.
Remove the key to reenable threads.

```yaml
providers:
  - id: anthropic
    api_key: ${ANTHROPIC_API_KEY}
    extra_body:
      thread: null
```

Vis sends only new messages until five idle minutes or compaction, then starts a new
thread with full history. Prompt caching, prices, and rate limits stay the same. Anthropic
keeps encrypted data in memory for up to one hour after last use. The API offers no deletion.
[Anthropic Message Threads](https://platform.claude.com/docs/en/build-with-claude/message-threads).

### API format

`compatibility` selects the API. `api_style` takes priority. Set a model's format if the endpoint
serves models with different APIs.

| Format | Request | Aliases |
| --- | --- | --- |
| `anthropic` | `{base_url}/messages` | `claude`, `anthropic-messages`, `messages` |
| `openai` | `{base_url}/chat/completions` | `openai-chat`, `openai-compatible`, `chat`, `chat-completions` |
| `openai-responses` | `{base_url}` + `responses_path` | `responses`, `openai-compatible-responses` |
| `gemini` | Gemini `generateContent` | `google`, `google-gemini` |

Vis ignores case, treats `_` like `-`, and rejects unknown formats at load. With
`responses_path` and no format, it uses `openai-responses`. Choose explicitly on gateways
with both Chat Completions and Responses. Switching can return 400 on tool-call IDs.

### Model routing

Choose **Settings → Providers → Model routing**. **Recommended** offers **Max quality**,
**Balanced** (the default) and **Cost effective**. Vis chooses from the models available
in the project. **Custom** lets you add, remove and reorder models. Switching to
**Recommended** keeps your custom list.

```yaml
toggles:
  model_routing:
    mode: custom
    preset: balanced
    custom:
      - {provider: zai-coding-plan, model: glm-5.3}
      - {provider: anthropic-coding-plan, model: claude-sonnet-5-5}
```

Set `mode: recommended` and `preset: quality`, `balanced` or `cost` to use a preset.
Use `custom: null` if you have no saved order. Vis skips unavailable models and providers
out of quota. An empty custom list leaves the choice to the provider configuration.
A session pin takes precedence. `--model provider/model` selects for one run.

```bash
vis-agent -p --model zai-coding-plan/glm-5.3 "task"
vis-agent -p --model glm-5.3 "task"       # on the active provider
```

### Default thinking level

| Client | Provider menu |
| --- | --- |
| Companion | **Settings** > provider row actions > **Default thinking** |
| Terminal | Provider list > **Set Thinking Level...** |

Choose quick, balanced, or deep. With **Simplified thinking modes** off, choose an exact
level. **Use the built-in level** clears the provider setting.

```yaml
providers:
  - id: anthropic
    reasoning_level: deep       # quick, balanced or deep
  - id: openai
    reasoning_effort: high      # an exact level, used when simplified modes are off
```

The footer applies only to that session. `toggles.reasoning_level` and
`toggles.reasoning_effort` have no effect.

### Environment references

`${NAME}` expands in string values only. `$NAME` and map keys stay literal. With a variable
unset, Vis loads the file but the provider manager and `vis-agent doctor` mark the provider
unusable. The router skips it and selecting it fails. A value consisting of one reference
is saved as `${NAME}`.

### Images

Vis sends pictures, matplotlib figures, and other `image/*` attachments only to models
that support them. Override the catalog with model-level `is_vision_supported`.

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

Use `true` for image-capable local or private models missing from the catalog. Provider-level
`is_vision_supported: false` overrides all models. Extensions use `ProviderModel(is_vision_supported=...)`.

### GitHub Copilot

Copilot sets prices. Override the `X-Initiator` header in `llm_headers`.

| Copilot request | Default |
| --- | --- |
| First iteration of a turn | `X-Initiator: user` |
| Tool continuations and internal calls such as titling | `X-Initiator: agent` |
| Greetings and other trivial messages to Claude | Reasoning parameter omitted |

### Alibaba plan quota

`alibaba-coding-plan` and `alibaba-token-plan` run models with the API key. The key cannot read
the plan quota. To see the 5-hour, weekly and monthly quota, link the Alibaba Cloud account that
bought the plan. Without a link, the limits view says the quota is not available.

```bash
vis-agent providers auth alibaba-coding-plan --console    # browser sign-in
vis-agent providers logout alibaba-coding-plan --console  # unlink; the API key stays
```

| Way | Where |
| --- | --- |
| Browser sign-in | Companion: **Connect cloud** on the provider. CLI: `--console` as above. |
| AccessKey pair | `access_key_id` and `access_key_secret` in the provider entry. |

- The sign-in uses the `bailian-cli` client. The browser returns to `http://127.0.0.1:12345/oauth/callback`.
  When port `12345` is busy, paste the last browser URL instead.
- One sign-in serves both plans of a site. Vis keeps it in `alibaba-cloud-intl-auth.json` or
  `alibaba-cloud-cn-auth.json` next to the other sign-ins, and uses it before an AccessKey pair.
- The AccessKey must belong to the account that bought the plan, or to a RAM user that may use
  Model Studio. A sign-in needs no AccessKey.
- The site follows `base_url`: `coding-intl.dashscope.aliyuncs.com` and
  `token-plan.ap-southeast-1.maas.aliyuncs.com` use the international site in `ap-southeast-1`;
  `dashscope.aliyuncs.com` uses the China site in `cn-beijing`. Another host reads no quota.
- Vis reads the quota at most once a minute.

### Evaluation runs

`--reasoning-effort LEVEL` replaces adaptive reasoning with an exact level such as `high`
or `max`. JSON output includes `eval`. Rejected provider, model, or level, or a mid-run
provider or model switch, gives exit status `2`.

## System prompt

Set `system_prompt` to a string to append text.

```yaml
system_prompt: Prefer restructuredText docstrings. Do not edit generated/.
```

Replace the prompt with a map and `is_replace: true`.

```yaml
system_prompt:
  text: You are …
  is_replace: true
```

`.vis/SYSTEM.md` and `~/.vis/SYSTEM.md` override the replacement. Vis adds
`.vis/APPEND_SYSTEM.md` or `~/.vis/APPEND_SYSTEM.md` after `system_prompt`. Use `AGENTS.md`
for repository rules. [File order](project-instructions.md#system-prompt-files).

## Environment

Vis loads project `.env` and `.env.local` for Bash, REPLs, test runners, and extensions
it starts. It accepts `NAME=value`, `export NAME=value`, quotes, and comments.
Use `environment:` for other sources and secret references.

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

| Priority (highest first) | Source |
| --- | --- |
| 1 | `environment:`, exactly one source per name. A blank value leaves it unset. |
| 2 | `.env` |
| 3 | `.env.local` |
| 4 | Startup environment |

Wrap plain values in `literal`. Vis rejects literals for names like `*_KEY`, `*_TOKEN`,
`*_SECRET`, and `*_PASSWORD`. It reads command and keychain values without a shell,
caches them briefly, and keeps them out of logs.

Without the jail, child processes inherit the parent environment. In jail, pass variables
with `{env: NAME}`. Vis always blocks `LD_*`, `DYLD_*`, `PERL*`, and `BASH_ENV`.
Declare `NODE_OPTIONS` in `environment:` to pass it to children.

`bash` can add or override variables. Use references for secrets because the transcript
records literals.

```python
sh = await bash("npm test", env={"NODE_ENV": "test"})
sh = await bash("./deploy.sh", env={"STRIPE_KEY": {"keychain": "vis-stripe"}})
```

## Router

Omit `router` to use these defaults for retries, network timeouts, and budgets.

```yaml
router:
  rate_limit:
    same_provider_delays_ms: [1000, 2000, 4000, 8000, 15000, 15000]
    fallback_after_ms: 180000     # waits between retries, not attempt time
    is_respect_retry_after: true
    is_fallback_provider: true    # may a rate-limited turn move to another provider
  network:
    ttft_timeout_ms: 200000       # wait for the response headers
    first_byte_timeout_ms: 120000 # wait for the first bytes
    idle_timeout_ms: 300000       # wait between bytes
    semantic_timeout_ms: 240000   # wait between parts of the reply
  budget:
    max_tokens: 1000000
    max_cost: 5.0
```

`router.rate_limit.same_provider_delays_ms` lists the base delays between attempts with the same
provider. Vis uses them for rate limits, server errors, and lost connections, also after a part of
the reply arrived. Vis then drops that part. A broken or silent stream gets at most three retries.
An empty list turns retries off. Vis shortens a delay to fit the time left in `fallback_after_ms`.
With `is_respect_retry_after: true`, the provider's `Retry-After` takes precedence. If that
wait exceeds the remaining budget, Vis skips the retry.

Use `router.network` for request timeouts. A reply that makes progress has no total time limit.
Set `timeout_ms` to add one for each attempt.
Don't use `initial_delay_ms`, `max_delay_ms`, `max_retries` or `multiplier` under
`router.network` to set the rate-limit retry schedule.

## Turn limits

Omit `turn_limits` to use these defaults per turn.

```yaml
turn_limits:
  max_repeated_failures: 3     # identical failures of one tool call
```

| Limit | Behavior |
| --- | --- |
| `max_repeated_failures` | Accepts `0` or at least `2`. Same tool, arguments, and error count together. Vis ignores key order and surrounding string whitespace. Any successful tool call resets every count. Repeats tell the model to change approach or stop. At the limit, terminal and Companion show the turn error. |
| `0` | Disables that limit. |
| `router.budget` | Counts all turns in the gateway process. |

## Jail, filesystem and network

The jail is off by default. Bash and language processes use your permissions. Enable
`jail.enabled: true` before running untrusted code. It uses Seatbelt on macOS, namespaces or Landlock
on Linux, and the gateway egress proxy. Unsupported hosts return an error.

Declare `filesystem.roots` and allow IDs in `jail.filesystem.allow`. Vis still reads
`workspace.filesystem` with a rename notice. The jail exposes allowed roots, runtime
grants, tool caches, and the Vis state directory.
[Grants](jail.md#runtime-grants) and [caches](jail.md#tool-caches).

`jail.filesystem.deny_read` and `jail.filesystem.deny_write` override every grant.
Vis file tools always honor them. Enable the jail to cover child processes.
[Deny specific files](jail.md#deny-specific-files).

| Key | Meaning |
|---|---|
| `id` | Name in the allow list and the UI |
| `path` | Absolute or `~`-relative directory |
| `description` | Optional description for the model |
| `runtime_settings` | Optional settings for this root, by runtime ID. |
| `access` | `read-write` or `read-only` |
| `search` | Whether default searches include the directory |
| `when`, `optional` | Mount only on some hosts or when the path exists |

In the example below, `ctx["filesystem"]["datasets"]["path"]` gives the normalized absolute
path even with `search: false`. Use that path to search the root explicitly. Roots and grants
in `ctx["access"]["filesystem"]` share stable IDs. The project ID is `project`.
The optional `root_alias` below leaves the ID `reference` unchanged.

To choose an interpreter, set [Python](#python-interpreter) or an [external interpreter](#external-interpreters)
under the top-level `runtime_settings` in `~/.vis/config.yml`. The gateway does not select
an interpreter from `filesystem.roots[].runtime_settings`.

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

`when.os` takes `macos`, `linux`, `wsl`, or `windows`. Run `vis-agent doctor` for
missing allowed paths. Vis jails only processes it starts. Attached processes keep their
profile. [Jail and network rules](jail.md).

| Runtime setting | Default or use |
| --- | --- |
| `VIS_HOME` | Vis grants access to the state directory. Setting this replaces the default grant of `~/.vis`. |
| `VIS_PYTHON_PYCACHE_PREFIX` | Bytecode defaults to `~/.vis/python/pycache`. |


## Python interpreter

The Python runtime needs Python 3.12 or newer on the gateway machine. To choose a specific
interpreter, set its absolute path in `~/.vis/config.yml`:

```yaml
runtime_settings:
  python:
    interpreter: /opt/homebrew/bin/python3.14
```

This setting is machine-only. Without it, Vis tries `python3.14`, `python3.13`, `python3.12`, then
`python3`, looking in `PATH`, `/opt/homebrew/bin`, `/usr/local/bin`, the `bin` folders under
`/Library/Frameworks/Python.framework/Versions`, and `/usr/bin`. On Windows it tries `py -3`,
then `python.exe`. The Windows jail cannot start Python from a per-user install. Install Python
for all users (Program Files) and set its path if Vis still finds the per-user copy. Where the jail
is optional, you can turn it off instead. Vis skips older versions. On a miss, the error lists the
candidates it found.
Run `vis-agent doctor` with the Python runtime selected to see the interpreter. Restart the gateway
after replacing an interpreter it already found.

If no interpreter is available, new sessions without extensions can use the
[bundled runtime](gateway-service.md#runtime-interpreters). Set `runtime_settings.python.fallback`
to `false` in `~/.vis/config.yml` to disable this fallback.

## External interpreters

The runtime manual lists the executable and the minimum version.
For a shipped runtime, Vis searches `PATH` unless you set an absolute path
under its interpreter token in `~/.vis/config.yml`. This also works for an older
package with the same runtime ID, interpreter token and version prefix.

For a runtime you add yourself, set an absolute path under its runtime ID.
The ID must not conflict with a shipped interpreter token. For example, a
runtime with ID `toy` uses

```yaml
runtime_settings:
  toy:
    interpreter: /opt/toy/bin/toy
```

Only machine settings can select the executable. Run `vis-agent doctor` to check
the selected path and version. A version change requires new extension approval.

## Python TLS validation

Python defaults to strict TLS. Set `runtime_settings.python.tls_strict` in
`~/.vis/config.yml` or project `vis.yml`. The normal merge order applies.

```yaml
runtime_settings:
  python:
    tls_strict: true
```

If a trusted corporate CA fails strict checks (for example, non-critical `Basic Constraints`),
ask for a correctly issued CA first. If you need that CA, set boolean `false`. The string
`"false"` is invalid.

```yaml
runtime_settings:
  python:
    tls_strict: false
```

`false` clears only `ssl.VERIFY_X509_STRICT`. Certificates stay intact. The trust chain,
signature, expiry, and hostname still get checked, including on retries.

| Uses this setting | Uses separate TLS settings |
| --- | --- |
| `py3`, trusted extensions, and their Python `ssl` contexts, including `ssl.SSLContext` | `gh`, `curl`, uv, external Python, and other TLS implementations |

Vis sets `VIS_PYTHON_TLS_STRICT` to `true` or `false` for Python. Run `/reload` to
rebuild workers. Restart Vis if the gateway has an extension registration worker.
Existing connections keep their settings.

## Python package index

Set `runtime_settings.python.index_url` in `vis.yml` to a literal HTTP or HTTPS URL with
no credentials, query, or fragment. Keep credentials in the gateway account's `.netrc`
or another secret source.

```yaml
runtime_settings:
  python:
    index_url: https://gateway.example.com/simple
```

The index applies to automatic extension setup.

| Installer | Precedence |
| --- | --- |
| pip | `index_url` overrides the primary index from `PIP_INDEX_URL` or `pip.conf`. |
| uv | Vis sets `UV_DEFAULT_INDEX` only if neither it nor `UV_INDEX_URL` is set. Override with `--default-index`. Deprecated `--index-url` and `-i` cannot override `UV_DEFAULT_INDEX`. uv still manages named indexes and source pins. |

Omit the key to inherit settings. Extra indexes, proxies, and certificates stay in effect.
An invalid URL stops the install without public fallback. Changes affect future installs.
Prefer one company index for private and public packages. Extra indexes can be searched
even when the primary index has the package, which can cause dependency confusion.

## Python import roots

Run Python programs with your project interpreter, for example `uv run python -m your_package`.
For Vis workers, declare source roots if the project layout is not detected.

```yaml
# vis.yml
runtime_settings:
  python:
    source_paths: [src, lib/vendor, ~/shared/py]
```

Python searches `PYTHONPATH`, configured roots, inferred roots, then environment packages.
Editable installs add roots with `.pth` or backend hooks and need no layout override.
Import roots grant no access and install no packages. [Editable installs](extension-development.md).

## Python extension environment

Python language tools use the project's own `.venv`, Poetry, or uv interpreter. Without a project
interpreter they use system `python3` (3.12 or later).

`runtime_settings.python.environment: shared` was removed. Remove it from your config and
install dependencies in the project `.venv` instead. For example, run `uv sync` in a uv project.
Run `python` from your environment or use `uv run`.

To let `await py.repl_start()` install project dependencies with uv
or Poetry, turn on **Sync Python project dependencies** (`sync_dependencies`) in global
settings. It defaults to off. With sync off or a live REPL,
`await py.repl_start(upgrade=True)` fails.

Python extensions can read `runtime_settings.python.dependency_sync` with
[`python.dependency_sync()`](extension-api.md#python-environment). The default is `auto`.

```yaml
# vis.yml
runtime_settings:
  python:
    dependency_sync: never
```

Extensions in a session share a worker, interpreter, and modules. Each checks its own
environment first. The first loaded version serves all, so use compatible dependencies.

## MCP servers

MCP servers give Vis tools and content. The UI, API, and `vis-agent mcp add --scope user`
save to `~/.vis/state.yml`. Edit definitions from other files at their source.

In a session, each server is a name, as in `await linear.get_issue(id="LIN-1")`:

- A tool is `server.tool(...)`. Required fields can go by position.
- A prompt is `server.prompts.name(...)`. It returns its messages and their `text`.
- A resource is an attachment with source `mcp` and id `mcp:<server>:<uri>`.
  `list_attachments()` lists them, and `read_attachment(id)` reads one. A template
  URI reads the same way.

A server name that is taken, such as `list`, becomes `mcp_list`.

### Add a server from the CLI

Check `.mcp.json` in untrusted repositories before starting Vis. Vis reads the Claude Code
format and starts each server. A stdio server can run a repository command.

```bash
vis-agent mcp add --transport http notion https://mcp.notion.com/mcp
vis-agent mcp add --transport sse asana https://mcp.asana.com/sse
vis-agent mcp add --env AIRTABLE_API_KEY=<KEY> airtable -- npx -y airtable-mcp-server
vis-agent mcp add-json weather '{"type":"stdio","command":"weather-mcp"}'
vis-agent mcp list
vis-agent mcp get notion
vis-agent mcp remove notion
```

`vis-agent mcp` takes the same `add`, `add-json`, `add-from-claude-desktop`, `get`,
`list`, and `remove` commands and arguments as `claude mcp`. Put `--` before the local command.

Choose where to save with `--scope` or `-s`.

| Scope | File | Who uses the server |
|---|---|---|
| `local`, the default | `.vis/config.yml` in the current directory | You, in this project |
| `project` | `.mcp.json` in the current directory | Everyone who uses the project |
| `user` | `~/.vis/state.yml` | You, in all your projects |

For the same name, `local` wins over `project` over `user`. Within project scope,
`vis.yml` wins over `.mcp.json`. With `--scope group` or `--scope session`, add `--target-id`.
[Scoped MCP servers](#scoped-mcp-servers).

For a registered OAuth client, use its fixed callback port.

```bash
vis-agent mcp add --transport http --client-id <CLIENT_ID> --client-secret \
  --callback-port 8080 my-server https://mcp.example.com/mcp
```

| Flag | Effect |
| --- | --- |
| `--client-secret` | Prompts or reads `MCP_CLIENT_SECRET`. Vis keeps it in `~/.vis/mcp-tokens` for the signing-in gateway only. `remove` deletes it. A remote gateway rejects this flag. |
| `--callback-port` | Sets `auth.callback_port`. The registered redirect is `http://localhost:<PORT>/callback`. |

`vis-agent mcp serve` gives clients like Claude Desktop Vis tools over standard input and output.

```json
{"mcpServers": {"vis": {"command": "vis-agent", "args": ["mcp", "serve"]}}}
```

`serve` logs messages to standard error with `-d`, `--debug`, or `--verbose`. Invalid commands
exit with code 2 in Vis and 1 in Claude Code.

`serve` offers two resources. Subscribe to one, and the client gets
`notifications/resources/updated` when it changes. Vis checks once a second.

| Resource | Read result |
| --- | --- |
| `vis://workspace/changes` | `computed_at` of the last file scan. A hint to check changed paths. |
| `vis://council/changes` | `session_id`, `after` and `pings`: the [Council](council.md) entries that ping this session since the last read. The first read starts at the newest entry. Answer with `council.publish(..., reply_to=entry_id)` in the tool. |

Other sessions reach the client by its `session_id`, when Council is on and the folder is in their group.

### Connections and transports

| Setting or event | Behavior |
| --- | --- |
| Enabled server | One connection shared across sessions. The gateway reconnects after crashes. |
| **Kill** | Disconnects until **Start** or gateway restart. |
| `enabled: false` | Stays off across restarts. |
| Server URL | Tries Streamable HTTP, then HTTP+SSE at the same URL if refused. `transport: sse` skips the first try. |
| Revision negotiation | Vis asks which revisions the server supports. `2026-07-28` uses requests without a session. Other servers get a session. After one second without a local reply, Vis also sends the older startup request. Both work without extra settings. |
| Streamable HTTP revision changes | If the server refuses a read, Vis reconnects and retries once. A refused tool call returns the error because it may have changed data. |
| `listen: false` | Closes the per-server Streamable HTTP stream for questions and changes such as tool lists. |

Running calls appear as Tasks. Canceling sends one `notifications/cancelled` with the
request ID. [Cancel a task](sessions.md#find-and-cancel-a-task).

### Interactive tool results with MCP Apps

MCP Apps show charts, forms, and other views below tool calls. Vis announces support
to each server. In Companion or the web app, use full screen. In the terminal, select
the attachment to open a browser with a one-time gateway code.

The sandboxed frame has no app data and can reach only addresses declared by the server.
It can call server tools unless reserved for the model. View-only tools stay hidden from
the model. Choose **Send** or **Deny** for a session message. The model gets the latest
reported view state with your next message.

### Questions, roots, and sampling

For tool questions, terminal and Companion forms wait for **Send** or **Decline**.
[Forms and user input](human-input.md).

| Option | Default and effect |
| --- | --- |
| `roots: true` or `roots: false` | Only local servers get roots by default. Roots include the session root and other searchable session folders. |
| `sampling: true` | Off by default. Enable only for trusted servers. Vis asks **Allow** or **Decline** before calling a low-cost model with text only. Approved requests cost tokens. |

```yaml
mcp:
  servers:
    research:
      transport: stdio
      command: research-mcp
      sampling: true
```

MCP deprecated roots and sampling in `2026-07-28`. Both still work.

### Long tool calls

With `2026-07-28`, a server can return a task. Vis polls at its interval (100 ms to 60
seconds) until completion, failure, or cancellation. Task questions use the same forms.
Stopping the turn asks the server to cancel. It may still finish.

### Tools, resources, prompts, and skills

Ask the agent to list or read content, for example “Read `file:///logs/app.log` on `files`.”

| Content | How the agent uses it |
| --- | --- |
| Tools | Calls by server and tool name. Opening a tool's help page connects its server if needed. |
| Prompts | Opens help pages. A prompt with no arguments includes its text. |
| Resources | Reads connected servers' resources like attached files. |
| Skills (`2026-07-28`) | Finds by name and description. Opening help reads `SKILL.md` and listed files, which must match size and digest. Vis prefixes names with the server name to protect project skills. |

### Sign in to a server

HTTP `401` with OAuth starts sign-in. Use terminal **MCP Servers** or the CLI.

```bash
vis-agent mcp add --scope user --transport http linear https://mcp.linear.app/mcp
vis-agent mcp auth-start linear
# open the printed URL, approve, then paste the redirect URL or code:
vis-agent mcp auth-complete linear --flow-id <FLOW_ID> --input "<URL_OR_CODE>"
vis-agent mcp list
```

A static token header skips OAuth.

```bash
vis-agent mcp add --transport http linear https://mcp.linear.app/mcp \
  --header "Authorization: Bearer <TOKEN>"
```

Vis registers as `Claude Code` by default, which works with Figma. `auth.client_name`
changes the OAuth name per server only. The handshake name stays. Sign out and back
in to register again. The server may reject the new name.

```yaml
mcp:
  servers:
    figma:
      transport: streamable_http
      url: https://mcp.figma.com/mcp
```

Use `auth.client_id` and a secret reference for a registered client. Vis skips registration
and omits `auth.client_name`.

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

Vis rejects plaintext secrets here. Sign-in errors name the step, HTTP status, and reason.
For servers that accept a client document, the default ID is
`https://vis.blockether.com/oauth/mcp-client.json` and consent shows `Vis`. Set
`auth.client_metadata_url` to another document or `false` to register a client.

```yaml
mcp:
  servers:
    figma:
      transport: streamable_http
      url: https://mcp.figma.com/mcp
      auth:
        client_metadata_url: false
```

Vis prefers `auth.client_id`, then a supported client document, then registration.

### Get a token without a browser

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

| Setting | Rule |
| --- | --- |
| Private key | Signs an assertion in place of a secret. The key sets `ES256` or `RS256`. |
| Token files | Reread on every token request. |
| `enterprise_managed` | Set `idp_client_id` and `idp_client_secret` if the identity provider requires a client. |
| `private_key`, `assertion`, `idp_client_secret`, `idp_id_token` | Take only environment references like `${REPORTS_KEY}`. |
| Refused grant | Vis marks the server unhealthy and shows the reason. |
| DPoP | Binds tokens to the client's key. Vis uses it when the server asks. `auth.dpop: true` always asks for a bound token. `auth.dpop: false` never asks. |

### Server names and other commands

Names use lowercase letters, digits, and hyphens. `Figma Dev` becomes `figma-dev`.
Vis rejects names with neither a letter nor a digit.

`vis-agent mcp test` takes `add` arguments and connects without saving. Other commands are
`enable`, `disable`, `kill`, `start`, `auth-poll`, `auth-cancel`, and `auth-logout`.
Omit `env` or `headers` to keep their saved values.

## Feature toggles

Run `/reload` after editing `toggles`. For example, after saving `bash: false`
below, reload to remove `bash(...)` from the sandbox. A toggle is a preference,
not a grant. Turning it back on cannot restore revoked access.

| Change | When it takes effect |
| --- | --- |
| [Tools in a busy session](#change-the-tools-of-a-saved-session) | At the next step. No restart needed. |
| Access revoked by the host | The next protected operation must pass a fresh check, even with a saved handle. Do not wait for `/reload`. |
| [Python interpreter](#python-interpreter) replaced after discovery | Restart the gateway. |
| [Python TLS validation](#python-tls-validation) | Reload workers. Restart Vis if the gateway has a registration worker. Existing connections keep their settings. |

```yaml
toggles:
  bash: false           # default true; removes bash(...) from the sandbox
```

`toggles.council: false` and `toggles.subagents: false` do not disable
[Council](council.md) or subagent tools in the gateway sandbox. Don't use them to restrict access.
`toggles.introspection` no longer controls reads of saved sessions.

For schedules and webhooks, see [Automations](automations.md).

## Machine settings

| Section | Settings |
| --- | --- |
| **General** | Apps, notifications and sounds, audio attachments, experiments |
| **Engines** | Speech engines, decision models and idle timeouts per model |
| **Providers** | Accounts, subagent models, and model request options, including fallback |
| **Permissions** | Files, network, process access, and sandbox tools |
| **Tools** | MCP servers and extensions |
| **Automations** | Scheduled and webhook prompts |

Companion alone offers **Automations**, notifications, and speech engines.

In the terminal **Providers** header, choose **Add provider**. **Configured providers**
lists accounts. **Configuration** holds options. For MCP, choose **Tools** > **MCP servers** > **Add**.

## Project, Private Space, and session settings

In Companion, open **Settings** from the session's **…** menu or project or Private Space actions.
In the terminal palette, choose **Session settings**, **Group settings**, or **Project settings**.
Each row shows the value and source. **Use inherited value** clears only this scope's override.

### Which value applies

Priority is session, Private Space, project, then global. `false` counts as a value. Settings locks
rows controlled by a narrower scope and names it. For example, `toggles.bash: false` in
`vis.yml` locks global **Bash commands** in that project. Change it in **Project settings**.

| Scope | Where it applies or saves |
| --- | --- |
| Global | Gateway and all connected clients. Provider setup, credentials, OAuth, and shared MCP start and stop. |
| Project | Saves to `.vis/config.yml` over `vis.yml`. Stays within global access policy. |
| Private Space or session | Saves to the gateway database. May expand access, for example by turning off the jail for one session. |
| Device | Themes and other preferences stay in Companion or the terminal. |

Companion saves its theme on the device. It does not use `tui_settings.theme_name`
or `tui_settings.contributors_disabled`.

The gateway saves the machine order for the devices API in `machine-order.json` in the
Vis home directory. The API uses that file, not the `machine_order` list in YAML.

A moved session keeps overrides and inherits its new project and Private Space. New sessions and
forks inherit only from their project and Private Space.

### When a change applies

| Change | Timing |
| --- | --- |
| Paths and access | Use guided editors or edit files with a text editor. Changes apply next turn. |
| Reasoning, verbosity, thinking summary, speed | Captured at message submission. Running and queued responses keep their values. |
| Skills and MCP | Next lookup or call, even for known names. External calls in progress can finish. |
| Skill off globally or locally | Removes it from discovery, `doc()`, prompt inventories, and slash commands. The agent keeps text it read. Filesystem rules still apply. |

### OpenAI Codex speed

In OpenAI Codex sessions, use **Speed** under the message input or `Ctrl+X m f` in the
terminal. The change applies only to the current session.

| Speed | Service tier | Estimated cost |
| --- | --- | --- |
| **Normal** | Standard | Standard cost |
| **Fast** | Priority | 2 times the standard cost |
| **Ultrafast** | Ultrafast | 6 times the standard cost |

### Thinking modes

**Simplified thinking modes** is on by default. The reasoning control cycles through quick,
balanced, and deep. Turn it off to choose an exact model level. Vis saves `reasoning_effort`
and sends the nearest supported level each turn after a model switch.

Find it in Companion **Settings** > **Application** or the top of terminal **Settings**.
New sessions use the provider's [default thinking level](#default-thinking-level).

### Extension activation

| Setting | Effect |
| --- | --- |
| **Auto** | Use the extension's applicability check. |
| **On** | Keep the extension active. |
| **Off** | Hide its tools and reject new calls, including through saved handles. |

Core, provider, and channel infrastructure stay active. The catalog shows the selected
scope. If a wider scope sets an extension, its read-only row names and opens that scope.
Machine settings list project extensions from the current session. Reload them in Project settings.

### Scoped MCP servers

Add servers or change availability in the project, Private Space, or session MCP panel.

| Action | Effect |
| --- | --- |
| Define an inherited name | Override it locally and keep the parent definition. **Use inherited** removes only the local definition. |
| Save a local definition | Environment credentials, HTTP headers, and auth settings are unavailable. |
| Turn off for one session | The shared connection stays open. |
| Turn on when globally disabled | The server stays off. |

The CLI accepts scopes and targets for `list`, `add`, `remove`, `enable`, and `disable`.

```bash
vis-agent mcp list --scope session --target-id <session-id>
vis-agent mcp add --transport http docs https://gateway.example.com/mcp --scope group --target-id <group-id>
vis-agent mcp disable docs --scope session --target-id <session-id>
vis-agent mcp remove docs --scope group --target-id <group-id>
```

`enable` and `disable` default to global without a target. Use a project ID or canonical
root for projects. Use a local group ID for a Private Space (`--scope group`) or a session ID for a session. Auth and lifecycle commands apply
only to global servers.

### Extension settings

**Tools** > **Extensions** groups settings by extension name. The `project` tag marks
current project extensions and `global` marks machine extensions. Built-ins have no tag.
Opening Settings runs no extension code.

Reload after adding, changing, or removing files. Use **Reload** in the terminal **Extensions**
header or the round arrows in Companion. Reload reruns files and rereads settings.

| Reload scope or result | Behavior |
| --- | --- |
| Global | Machine extensions only. Use Project settings or `/reload` for project extensions. |
| Project, group, session | Also reloads that project's extensions. |
| Report | Lists each scope, directory, and loaded and failed counts, or says no extensions were found. |
| Failure | The group shows the error and whether Vis kept the last loaded version. Saved settings survive failure, removal, and reload. |

Passwords and tokens show as **Saved** or **Not set**. Use **Set** or **Replace**, enter
the secret, and save. To delete it, select **Remove** and confirm. Only global settings
save secrets in the account-only `~/.vis/state.yml`. Trajectories show `[REDACTED]`.

## Session titling

Vis names the session at the first message. After the turn, a small chat model uses the request and the start of the reply to improve the title.
If no supported small model is available or the pinned model is not one, Vis keeps the local title.

```yaml
titling:
  mode: llm             # llm | first_sentence | first_words | disabled
  provider: github-copilot   # optional: pin the title call
  model: gpt-6-luna
```

## Gateway pairing address

Put your reachable proxy, forwarded port, or allowed address first in Companion pairing links.

```yaml
gateway:
  advertise: 10.0.0.5
```

Use a host, `host:port`, or URL. Detected addresses follow as fallbacks. Priority goes from
`--advertise` on `vis-agent gateway start` or `vis-agent gateway pair` to
`VIS_GATEWAY_ADVERTISE` to `gateway.advertise`. Use YAML for launchd or systemd.
The setting changes only the link. Clients must reach that address.
The native gateway accepts [`gateway.proxy`](private-links.md) but does not start a proxy.

## Database

Vis saves sessions to `store.db` in the first directory specified below. Default is
`~/.vis/vis.mdb`.

1. `--db`. Use `--db :memory` for memory only.
2. `VIS_DB_PATH`.
3. `db_spec`.

```yaml
db_spec:
  backend: sqlite
  path: /somewhere/else/vis.mdb
```

Any `backend` other than `sqlite` stops startup. Vis rejects incompatible `store.db`
schemas. If only `vis.db` exists, Vis creates an empty `store.db` and leaves `vis.db` alone.

## Grep

Search, `ls`, and the `@` file list skip ignored paths. Vis reads each folder's
`.gitignore`, `.ignore`, and `.rgignore`, plus `.git/info/exclude` and global
`core.excludesFile`. Opening a session starts one watched index per session root.
`@` ranks opened or attached files first. Explicit paths still work.

```yaml
# vis.yml
grep:
  include_gitignored_paths: [repositories/]
```

`include_gitignored_paths` and `always_exclude` take `.gitignore` patterns. Use the former
to include ignored paths like vendored repositories. `always_exclude` replaces the defaults
below. Run `/reload` after changing either.

- `.git/`, `node_modules/`, `target/`, `build/`, `dist/`, `__pycache__/`, `.venv/`, `.gradle/`,
  `vendor/`, `.next/`, and `out/`.
