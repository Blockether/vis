# Installing and sharing plugins

A Vis plugin adds a panel to Companion or gives the agent tools. Start with a
[panel file](#install-a-panel), a [local package](#install-a-package), a
[Git commit](#install-from-github) or a [native release](#install-a-native-plugin).
To write a Python tool in one file, see [Extending Vis](extending.md).

## Install a panel

Review the package before you install it. A panel runs code on the selected gateway and
shows a sandboxed view in Companion. Installation affects every device on that gateway.

As the gateway owner, open **Settings → Plugins**, choose the machine, then **Install from file**.
Choose a local `.visplugin` file up to 16 MiB. Check the requested endpoints and confirm the install.
Use **Open** to see the panel. You can also install it from the CLI.

```bash
vis-agent plugin install ./notice.visplugin --trust
vis-agent plugin list --panel
```

### Install or update from a URL

Use a direct public HTTPS URL. Vis rejects redirects and files larger
than 16 MiB. Replace this example URL with a file you have reviewed.

```bash
vis-agent plugin install https://example.org/notice.visplugin --trust
```

If the panel is already installed, review the new file and run the update command instead.

```bash
vis-agent plugin update https://example.org/notice.visplugin --trust
```

To check the downloaded file, add `--sha256 DIGEST` to either command. Use the expected
SHA-256 digest from a source you trust. A mismatch stops the operation.

The URL can omit the file extension.

```bash
vis-agent plugin install https://example.org/plugins/notice --trust
```

For a `.json` file, Vis reads the contents to tell a panel from a native release
index. Both install and update detect the panel.

```bash
vis-agent plugin install https://example.org/notice.json --trust
vis-agent plugin update https://example.org/notice.json --trust
```

### Manage a panel

A panel belongs to its gateway. Use `--panel` only with `list` and `remove`.
Omit `--project`, `--global`, `--save`, and the Git flags.
The file supplies the plugin ID. Use that ID to remove it.

| Task | How to do it |
| --- | --- |
| Allow a network request | In **Settings → Plugins**, open **Network permissions** under the plugin. Check the action, method and exact HTTPS URL, then switch it on. Requests start off. |
| Use a gateway token | The gateway supplies it for the declared endpoint. In this case the plugin receives only the HTTP status. |
| Let an agent use the panel | Open the panel in a session and turn on **Agent**. Changing network permissions turns off agent access. |
| Disable the panel | Turn it off in **Settings → Plugins**. Its tabs close. The gateway keeps its data and network choices. You can revoke permissions while it is off. |
| Update | Review the new file and run `vis-agent plugin update ./notice.visplugin --trust`. The ID must match. Updating clears network permissions and keeps a disabled panel off. |
| Remove | Run `vis-agent plugin remove notice --panel`. The gateway keeps the panel's data. Reinstalling a package with that ID gives it access to the data. |

For a working example and build commands, see the [panel guide](https://github.com/Blockether/vis/blob/main/plugins/PANEL.md).

## Choose a layout

For a runtime plugin, pick one dependency mode per entry.

| Situation | Layout | Dependency preparation |
| --- | --- | --- |
| Local tool using the standard library | `.vis/extensions/greeting_tools.py` | None. Vis supplies the SDK |
| Local tool with helpers | Entry and helpers in the same directory | The worker can read the helpers. Discovery skips dependency installation |
| Package to install or share, with optional skills | [Manifest and runtime entry files](#package-manifest) | Python at load and reload. For other runtimes, see [Runtime manuals](write-runtime.md#find-runtime-manuals) |
| Editable uv project | Entry file with [`tool.vis.project`](plugin-development.md) | When you add or reload the project |

## Where plugins load

| Directory | Scope |
| --- | --- |
| `~/.vis/extensions/` | Every project |
| `<project>/.vis/extensions/` | That project |

Runtimes with discovery choose loose files without `vis-extension.json`. Vis skips hidden files. When names
match, an approved package wins over a loose file, and a project file wins over a global one.

For Python packages, `current` in `<name>/` selects `.vis/extensions/<name>/<version>/extension.py`.

```text
.vis/extensions/
  vis-greeter/
    1.0.0/
      extension.py
      pyproject.toml
      vis-extension.json
      src/
    current -> 1.0.0
```

GitHub versions store source and a receipt. Local Python versions link to your checkout. Other runtimes can
[copy the package](write-runtime.md#find-runtime-manuals). The installer adds Git ignore rules for installed
packages and private metadata. Loose `.py` files stay visible. Share `vis.yml` declarations. Keep downloads
and receipts out of Git.

Adding a project or opening a session can load configured plugins. Review unfamiliar code, `vis.yml`
and local overrides first. Both `vis-agent plugin install` and `vis-agent plugin update` require `--trust`.
It accepts the package and its declared permissions, with or without the jail.

## Install a native plugin

A native package supplies an executable for your platform. It runs in its own plugin worker,
independent of your session language. Vis does not run it during install.

```bash
vis-agent plugin install github:OWNER/REPO@TAG --trust
vis-agent plugin install ./vis-extension-release.json --project --trust
vis-agent plugin list
```

The `github:` form selects a native release index. A release can also come from `gitlab:`, `s3://`, HTTPS, a file URL, or a local path. Vis detects
native packages from the release index or `implementations.native` in `vis-extension.json`.
You can install a local package directory or point to its `vis-extension.json` file. A direct ZIP
or gzip-compressed tar archive always needs `--sha256 DIGEST`. An unattended install needs
`--sha256 DIGEST`: use the archive digest, or the tree digest for a local directory.
Prefer a digest from a source you already trust. A digest supplied by the release itself checks
integrity. Check the publisher separately.

Review the source, release, target, archive and tree digests and the `permissions` of the package.
Run `/reload` to use the package. A project package wins over a global one. In the same scope, a native package wins over
a runtime package with the same name. `vis-agent plugin list` shows both kinds. Run
`vis-agent plugin remove NAME` to unlink a global install, or add `--project` for a project
install. If both kinds match in that scope, Vis reports both and removes neither.

### Permissions

`vis-extension.json` asks for access in one `permissions` object. A missing field grants nothing.

```json
{
  "permissions": {
    "files": [{"path": "${root}", "mode": "read", "reason": "Read project reports."}],
    "env": ["GITHUB_TOKEN"],
    "executables": {
      "spel": {
        "reason": "Spel runs its own browser daemon.",
        "network": ["*"],
        "background": true
      }
    }
  }
}
```

| Field | What it grants |
| --- | --- |
| `files` | Paths for the plugin worker. Each row has `path`, `mode` (`read` or `read_write`) and `reason`. A path is absolute, or starts with `~`, `${root}` or `${workspace}`. |
| `env` | Names of the variables that the worker gets, from `environment` in the configuration, the project's `.env` files or the gateway. Vis records names, not values. |
| `executables` | Host programs, by name. See below. |

The old top-level keys `grants`, `env`, `executables` and `unjailed` are refused. Move them into
`permissions` as `files`, `env` and `executables`. `network_filters` is not a permission and stays
at the top level.

### Run a host program

Each entry of `permissions.executables` names a program on `PATH`:

| Key | Default | Meaning |
| --- | --- | --- |
| `reason` | required | Shown at install review. |
| `jail` | `true` | `false` runs the program without a sandbox. |
| `home` | `"private"` | `"user"` gives the program your real home. |
| `env` | `[]` | Gateway variables the program gets. |
| `files` | `[]` | More paths, as rows like `permissions.files`. A path may also start with `${state}/`: a private directory in the package state that the worker and the program share, such as browser profiles. It cannot be `${state}` itself or `${state}/host`. |
| `network` | none | `["*"]` for every host, or a host list such as `["api.github.com", "*.example.com"]`. |
| `display` | `false` | The program may open windows. |
| `background` | `false` | Processes the program leaves running live until the session ends. |

Install review shows each program's reason, absolute path, byte count, SHA-256 and every permission.
`jail: false` and `home: "user"` are shown as warnings. Vis finds the program on `PATH` at install, then uses only the approved path.
It checks size and SHA-256 before each run. If the program moves or changes, for example after its
own update, the plugin does not load, and the doctor names the program. Review it again with
`vis-agent plugin update SOURCE --trust`, then `/reload`. Unattended, also pass the archive
`--sha256`. Loose plugins cannot request host programs.

With `jail: true`, the program runs in its own [process jail](jail.md), built only from its entry.
It can write its private home and private temporary directory, and the `read_write` rows of `files`.
It can read the `read` rows, and the directory of the program unless that directory holds your home.
It has no network unless `network` allows it. A host list goes through a proxy that dials only those
hosts. On Linux without user namespaces, a host list is refused: use `["*"]`. A jailed program may
also start Unix sockets and shared memory in its private directories. On macOS it can reach the
system services that browsers need; `display: true` allows every system service, for windows. The
plugin worker can also start a jailed program directly, under the worker's own jail.

With `jail: false`, the program is not sandboxed. The worker stays jailed, but the program can read
any file and use the network as the gateway user. Approve only packages and programs you trust.

By default, the program has a private persistent `HOME` under `host/NAME/home` in the package state
directory. Its XDG config, cache, data and state directories are under that home. `TMPDIR` is a
private `0700` directory `/tmp/vis-<12 hex>`, kept across calls. It is short, so Unix socket paths fit
the 104-byte limit of macOS. `PATH` contains the approved binary's directory, `/usr/bin`, `/bin`,
`/usr/sbin` and `/sbin`. Vis copies `LANG`, `LC_ALL`, `LC_CTYPE`, `TZ`, `USER` and `LOGNAME`, and the
names in the entry's `env`, not the rest of the gateway environment. With `home: "user"`, the
program uses your real home and the standard XDG paths under it.

The Rust SDK's `CallContext::bash` (`CallContext::powershell` on Windows) runs a command in the session jail. Awaiting it waits up to 10 seconds and returns a `ShellTask`. A task that still runs has no `returncode()`; call `wait`, `send` or `cancel` on it. `stdout()` and `stderr()` read the whole text of a stream, also while the command runs. `.wait(Some(Duration::ZERO))` returns at once and `.wait(None)` waits for the exit. A wait timeout never stops the command; `.timeout(...)` does. `wait_tasks` waits for the first or for all of up to 64 tasks.

The Rust SDK's `CallContext::host_exec` starts the approved program with an argument list, not shell
text. `ExecOutput` includes the resolved `path`, `home_mode` and `jailed`. A call can set environment
values, but cannot override protected names such as `PATH`, `HOME`, `TMPDIR`, `XDG_*`, `LD_*`, `DYLD_*`
or `NODE_OPTIONS`. The working directory must be inside the session root, package state directory or
the program's private directories. It defaults to the private home for a jailed program, and to the
session root, or the private host directory if there is no session root, for `jail: false`. The
timeout defaults to 300 seconds and can be set up to 910 seconds. Each output stream is limited to
512 KiB. Vis does not retry the command. When the call ends, Vis stops every process the program
started, unless `background` is `true`. A timeout or cancel always stops them all.

### Publish native packages

Build a worker using the Rust plugin SDK. Put `vis-extension.json` and the worker in each archive.
Set `implementations.native` in that declaration:

```json
{
  "entry": "bin/greet",
  "protocol": {"min": 1, "max": 1}
}
```

On Windows use `bin/greet.exe`. On Unix mark the worker executable. Do not wrap the files in an extra
folder. Publish a separate `vis-extension-release.json` next to the ZIP or gzip-compressed tar archives.
Give it the declaration's name as `id`, the same `version` and `protocol`, and a `packages` list with
one row per platform. Each row has `target` (such as `darwin-arm64`), `url` (a relative link or absolute
URL), `format` (`zip` or `tar.gz`), `sha256` (lowercase hex), and `size` (bytes). Do not send `signature`.

## Access for a loose plugin

Vis loads discovered files without a separate approval step. Check unfamiliar projects before opening
sessions. During discovery the jailed worker can read its entry directory. Declare `permissions.files`,
`permissions.env` and `permissions.executables` for use after discovery. For example, declare a `read`
grant for `${root}/helpers` and import your helpers inside the tool, not at registration time.

The jailed worker uses the session network rules through a proxy. An access request checks the current
grants; it cannot add a grant. After changing a declaration, run `/reload`.

## Declare packages in configuration

Set `plugins` in project `vis.yml`, global `~/.vis/config.yml`, or global `~/.vis/vis.yml`. Use the name
from `vis-extension.json` as the key.

```yaml
plugins:
  vis-tools:
    source: https://github.com/example/vis-tools
    subdirectory: plugins/vis-tools
    revision: "8f4c1d2e5a9b70c3e61d84af2b5079cc31de6a04"
  vis-greeter:
    source: ./tools/greeter
```

Replace the sample repository and revision with the commit you reviewed.

| Key | Value |
| --- | --- |
| `source` | Required. Local paths start at the YAML file's directory. |
| `subdirectory` | Optional. Omit it if `source` includes the folder, as in `example/vis-tools/plugins/vis-tools`. |
| `revision` | Required for GitHub. Give the full 40-character lowercase commit SHA. Omit it for local paths. |

### Limit prepared files

Set `plugin_artifact_limits` in the global `~/.vis/config.yml` to limit the files a runtime
prepares for a plugin. The example allows up to 256 MiB and 4,096 entries.

```yaml
plugin_artifact_limits:
  max_bytes: 268435456
  max_entries: 4096
```

The defaults are 2 GiB and 32,768 entries. You can lower either limit to zero.
Vis reads these limits only from global configuration.

### What Vis does when you open a project

Adding a folder in **Projects** or opening its session makes the gateway read merged config, install missing
packages, and prepare dependencies before tool use. The first open can take longer or need the network.

Each session gets its project's tools, providers, environment, and toggles, wherever the gateway started.
Python uses the package environment or declared uv project.

On Unix, with the jail off, the plugins of one session share one runtime process: installed packages and loose files. They must use the same runtime, and the runtime must support package sharing. Their grants can differ: with the jail off they do not change the process. Each plugin keeps its own state, temporary directory and `VIS_EXTENSION_EXECUTABLES`. A loose file keeps its declared environment and its proxy. An older runtime that cannot share a loose file gives it its own process. With the jail on, each plugin runs in its own process.

After source or config edits, run `/reload` in each session that needs the change. Both `/reload` and
`/reload --all` refresh global and project plugins for the current session only. Other sessions
keep their tools and views, even in the same project.

### Sync packages from the command line

Preview or prepare packages without opening a session.

```bash
vis-agent plugin sync --dry-run
vis-agent plugin sync --trust
vis-agent plugin sync --project --trust
vis-agent plugin sync --global --trust
vis-agent plugin sync --refresh --trust
```

| Case | What sync does |
| --- | --- |
| No scope flag | Manages global and project declarations in their [plugin directories](#where-plugins-load) |
| Override in `.vis/config.yml` | Replaces the whole declaration with that name |
| Normal sync | Installs missing packages, applies changed declarations, and prepares their `uv` environments |
| Dry run | Previews without writes, source fetches, dependency installs, or plugin code execution |

Sync reports `installed`, `updated`, `cached`, `orphaned`, or `failed` per package and exits nonzero on
failure. It skips entry imports and gateway reloads. Start Vis or run `/reload` to use the tools.

Vis tries `uv sync --check --offline`, then `uv sync` if needed.
[When reload skips uv](plugin-development.md#reload-after-changes)

### Which commit sync installs

Sync installs the GitHub commit in `revision`. It reuses an intact installation when the repository,
folder and revision match. To change the commit, edit `revision` and run `vis-agent plugin sync --trust`.
Use `--refresh` to recheck local sources. It leaves Git pins in place.

If a changed declaration fails at load, Vis reports `kept` for a valid installation that sync manages.
It retries on the next load. If the first install fails, Vis reports the error and loads other packages.
Run `vis-agent plugin sync --trust` for the error. Explicit sync reports `failed` and exits nonzero.

### Remove packages and old versions

Removing a declaration makes sync report `orphaned`. Preview with `sync --dry-run --prune` and unlink with
`sync --trust --prune`. Sync unlinks only the `current` links it owns and keeps checkouts.

Vis keeps one installed version of each package: the active one, and the version that sync owns when it
differs. Each install, update, remove, and sync deletes the other versions, the copies that a new preparation
replaced, and their approvals. A running worker uses its own copy, so it keeps working until `/reload`.
`--prune` reports `pruned`, or `would-prune` in a dry run.

| Sync problem | Action |
| --- | --- |
| Manual or changed link | Sync skips it and leaves ownership alone. Resolve the conflict before syncing. Leave the link and `.sync.json` alone. |
| Moved or copied project | Sync reuses unchanged GitHub versions in `.vis/extensions`. If it refuses a package, save local edits from the directory in the error, remove it, and sync again. |
| Missing GitHub version directory | Sync reinstalls it. |
| Missing local `source` | Restore the folder in the error or change `source`, then sync. |

## Load plugins from nested projects

Vis skips nested `<repository>/.vis/extensions/` directories by default. Add glob sources to the `vis.yml` of the
session root.

```yaml
plugins:
  repositories:
    source: ./repositories/*/.vis/extensions/*.py
  local-packages:
    source: ./packages/*
```

| Glob rule | Behavior |
| --- | --- |
| Expansion | Relative to the YAML file at load and `/reload`. Each `*`, `?`, or `[...]` matches one level. Vis rejects `**`. Start a level with `.` for a hidden name like `.vis`. |
| Keys | Only `source` is allowed inside the declaration. Keys like `repositories` only appear in errors. |
| Matches | The runtime picks files and directory entries. `plugin sync` skips globs. For loose files with the same registered name, the last match wins. Other files load if one fails. |

[`context.project_root()`](plugin-api.md#project-root) finds the nearest ancestor of the entry file with
a `.vis` directory. Here that's `repositories/<name>` in sessions at the parent folder and in repository sessions. An active
nested plugin points the session's project rules to its `AGENTS.md` or `CLAUDE.md`. The model reads that
file before using project tools or working there. Vis leaves the file out of individual requests.

## Install a package

Review code and dependencies. Use a [manifest](#package-manifest) or a local declaration in code. Vis
bundles uv. GitHub installs need Git on `PATH`. Use `--project` for one project or `--global` for all.
Global is the default even beside `vis.yml`. Use `--save` to record the declaration.

1. Copy the full [greeter](https://github.com/Blockether/vis/tree/main/crates/gateway/vis-python-runtime/sdk/examples/greeter)
   to `greeter/`. Run from the project with the default Python runtime.

   ```bash
   vis-agent plugin install ./greeter --project --trust
   ```

   You can pass `./greeter/vis-extension.json` or `./greeter/pyproject.toml`. Start relative paths with
   `./`. A bare repository slug selects GitHub even if a local folder matches.
2. Run `vis-agent plugin list` in the project. Look for `vis-greeter` at `1.0.0`.
3. Start Vis in the project or run `/reload`.
4. Next turn, read `doc("greet.hello")` and call `await greet.hello("Ada")`. Expect `Hello, Ada!` in `text`.
   Check loading with `vis-agent doctor`.

### Install from GitHub

Read the source, dependencies and permissions at the exact commit you want to run.
Replace the example repository and SHA below. A GitHub source requires `--revision`
with all 40 lowercase hexadecimal digits. Branch names, tags and short hashes fail.

```bash
vis-agent plugin install example/greeting --revision 8f4c1d2e5a9b70c3e61d84af2b5079cc31de6a04 --trust --project
```

Use `owner/repository` or `https://github.com/owner/repository`. For a subdirectory, use
`owner/repository/tools/greeting` or pass `--subdirectory tools/greeting`. Folder names
are case-sensitive. Omit `--project` for a global install.

Vis checks out the pinned commit, stages the selected directory, checks the manifest and
runtime requirements, then activates it. Keep required files and portable dependency paths
inside that directory. Vis skips submodules and Git LFS and rejects symlinks.
The limit is 4,096 entries and 64 MiB.

### Save an installation in configuration

Add `--save` to an install from GitHub or a local directory. For example, to share a checkout
with your team, run this from the project root.

```bash
vis-agent plugin install ./greeter --project --save --trust
```

`--project --save` writes the reviewed Git revision or relative local path to `vis.yml` or an existing
`vis.yaml`. Commit that declaration. `--global --save` writes to `~/.vis/state.yml` and leaves global
config alone. Saving preserves comments and refuses to replace a different declaration with the same
name. On failure it removes the new install. Repeat an existing install with `--save` to record it.

### Load edits to a local package

Run `/reload` for a linked Python checkout. For a copied package, install a new version first. Match it in
`pyproject.toml` if you also support Python. [Runtime manuals](write-runtime.md#find-runtime-manuals)

### Update a GitHub plugin

Review the next commit. Use the same scope as the installation. If several plugins share the
repository, name the folder as well. Use `--subdirectory .` for the repository root.

```bash
vis-agent plugin update example/greeting --revision 953ea41dfccac3b43421355a471aff292b0b9fc5 --trust --project
```

Each installed name and version can have one commit. For a managed package,
[change the declaration](#which-commit-sync-installs) so the next sync uses the new commit.
A failed fetch or validation leaves the active version in place. Run `/reload` to use the updated
code in the current session.

### Share a plugin

1. Commit the [package files](#package-manifest) and tests. Keep credentials and private deployment
   details out of Git. For Python, include `uv.lock`.
2. Test each runtime and a [registered tool call](plugin-design.md#test-both-boundaries).
3. When you change the code, bump the version in `vis-extension.json` and, for Python,
   `pyproject.toml`. Keep both versions equal.
4. Share the repository, folder and full commit SHA. Recipients can review that exact commit
   before [installing it](#install-from-github).

## Reload, update, or remove

| Change | Action |
| --- | --- |
| Edit a local Python entry, helper module, source root, or bundled skill | Run `/reload` and call the tool on the next turn |
| Edit a local copy of an installed package | [Install a new version](#load-edits-to-a-local-package), then run `/reload` |
| Change dependencies in a Python package environment | Update `uv.lock` if needed and run `/reload` |
| Change shared dependencies | [Update the project environment](plugin-development.md#prepare-the-project-environment) and run `/reload` |
| Change editable project dependencies | Edit the dependency declaration and lockfile, then run `/reload` |
| Change a managed GitHub version | Change `revision` and run `vis-agent plugin sync --trust`, then `/reload` |
| Uninstall | Run `vis-agent plugin remove <name>`, then `/reload`. It deletes the installed versions and keeps linked checkouts |

Install needs a free destination. `/reload` applies declarations and rebuilds plugin contexts. The
current session switches next turn. Use `state` across reloads or restarts.

`vis-agent doctor` shows package name, path, and error on failure. Other plugins and core tools keep
working. [Stale loads](plugin-troubleshooting.md#old-code-or-documentation-after-an-edit) ·
[File copies and restarts](plugin-development.md#reload-after-changes)

## Package manifest

Installable packages need one `vis-extension.json` at the package root, which can be a repo or subdirectory.
Write JSON directly and bind handlers in entry files. For Python, add `pyproject.toml` and `extension.py`
there and [bind handlers](plugin-api.md#bind-python-handlers) with `Plugin()`. Local Python scripts
outside packages use decorators.

The [tested greeter](https://github.com/Blockether/vis/tree/main/crates/gateway/vis-python-runtime/sdk/examples/greeter) uses
this layout.

```text
greeter/
  vis-extension.json
  pyproject.toml
  extension.py
  src/vis_greeter/__init__.py
  tests/test_greeter.py
  skills/greeting/SKILL.md
  skills/greeting/references/style.md
```

The [plugin schema](https://vis.blockether.com/schema/extension.json) covers both versions. One package
can support several runtimes. Map runtime IDs to package-relative entry paths in `implementations`. Add `#`
and a fragment for the runtime if needed. Vis checks the selected runtime's entry file.

```json
{"python": "extension.py"}
```

Use shared `prompt` text; a package with tools needs it. Runtimes add per-session text only through the
`context` callback. Put shared result schemas in top-level
`$defs` in `vis-extension.json`. In each matching `result`, use a reference such as
`{"$ref": "#/$defs/Greeting"}`.

Match name and version in both metadata files. Commit a generated `uv.lock` before publishing.

```toml
[project]
name = "vis-greeter"
version = "1.0.0"
description = "Typed greeting tools and an optional greeting procedure."
keywords = ["greetings", "example"]
requires-python = ">=3.12"
dependencies = ["vis-agent>=0.1.45"]

[tool.vis]
category = "tools"
source_paths = ["src"]
skills = ["skills/greeting"]

[tool.pytest.ini_options]
pythonpath = ["src"]
```

| Field | Requirement or behavior |
| --- | --- |
| `project.name` | Normalized name matching `vis-extension.json` and the registered plugin name |
| `project.version` | Must match `vis-extension.json` when you publish |
| `project.description` | Required for version 1 and Python packages without JSON. Version 2 uses the JSON description |
| `project.keywords` | Up to two unique tags, each 1 to 24 lowercase letters or digits, with single hyphens between words |
| `project.requires-python` | Must allow Vis's embedded interpreter. Vis skips Python downloads |
| `project.dependencies` | Must include an unconditional `vis-agent` requirement allowing the running release |
| `tool.vis.category` | Required for version 1 and Python packages without JSON. Version 2 uses the JSON category |
| `tool.vis.source_paths` | Import roots inside the package. Use `src`, the parent of `vis_greeter`. |
| `tool.vis.skills` | [Skill directories](#bundled-skills) for version 1 and Python packages without JSON |

Keep code inside the package and PEP 723 metadata out of its `extension.py`.
[Full entrypoint example](plugin-design.md#keep-the-entrypoint-small)

| Python setup | Behavior |
| --- | --- |
| Before registration | Vis prepares global packages at startup and project packages when added or opened. `/reload` prepares them again as needed. Failure skips the package and reports the error, with no shared-package fallback. |
| Private environment | Bundled standard `uv sync` passes the gateway's embedded interpreter to `--python` and blocks Python downloads. uv manages locks, default groups, and extra package removal. It can update existing locks. [Default index and overrides](configuration.md#python-package-index) |
| Source only | If your plugin only uses the bundled SDK, it does not need third-party packages. [Project environments](plugin-development.md#project-environments) |

## Bind tools in other runtimes

Use one `vis-extension.json` for all runtimes.
[Entry paths, handler names, and tests](write-runtime.md#find-runtime-manuals)

## Bundled skills

| Item | Rule |
| --- | --- |
| Paths | Up to 64 relative directories, each with a `SKILL.md`. Use `skills` in version 2 `vis-extension.json` or `tool.vis.skills` in `pyproject.toml` for version 1 Python packages and Python packages without JSON. |
| Rejected | Duplicate paths or names, paths or resource symlinks outside the package, and PEP 723 skill declarations. |
| Names | `<normalized-project-name>/<skill-name>`, for example `vis-greeter/greeting`. The skill name comes from frontmatter or the directory by default. Use letters, digits, `_`, or `-`, starting with a letter or digit. |
| Read, find, request | `doc("vis-greeter/greeting")` shows version and resource directory. Search with `apropos("vis-greeter/")` or request `/skill:vis-greeter/greeting`. |
| Precedence | A regular skill with the same qualified name wins. Different packages have distinct names. |
| Lifecycle | Reading, listing, and installing leave skill instructions idle and grant no permissions. The skill keeps the working project and filesystem access. Code, skills, and resources share a source snapshot. Vis reloads, retains, and removes them together. |

Put tool reference in docstrings. [Writing skills and precedence](skills.md)

### Leave a skill out of settings

Bundled skills have switches under their plugin. Set `settings = false` for a skill that must follow the
plugin.

```toml
[tool.vis]
category = "tools"
skills = [{ path = "skills/browser", settings = false }, "skills/greeting"]
```

Vis hides the switch for `skills/browser` and ignores the saved value. The skill follows the
[plugin setting](skills.md#control-availability). Off removes it. Auto and On keep it. The other skill
keeps its switch. Versions without `settings` support reject the table form.

## Standalone scripts

The legacy loader reads PEP 723 dependencies and external source roots. Runtime discovery skips both. Use a
[package](#package-manifest) if you need them with discovery.

Keep the entry in `.vis/extensions/` and code in its own tree. Put import roots and dependencies in a
[PEP 723 block](https://peps.python.org/pep-0723/) before imports.

```text
project/
  vis.yml
  einmal/src/einmal/__init__.py
  .vis/extensions/einmal_tools.py
```

```python
# .vis/extensions/einmal_tools.py
# /// script
# requires-python = ">=3.12"
# dependencies = ["httpx==0.28.1"]
# [tool.vis]
# source_paths = ["../../einmal/src"]
# ///
from blockether.vis import Plugin, activity
from einmal import status

def status_activity(*, phase, result, **_):
    if phase != "success":
        return None
    return activity.ActivityPresentation("Check integration status", f"Status: {result[:160]}")


ext = Plugin("einmal", description="Company tools.", alias="einmal")
ext.tool(status, activity=activity.Activity(
    label="Check integration status", show_start=False, render=status_activity
))
```

Use `show_start=False` for local `status` or `show_start=True` if it waits for the network. Give exported
tools docstrings and readable [Activities](plugin-api.md#activity-presentation). Vis checks metadata,
copies source, and installs dependencies before running the entry.

| Key or action | Behavior |
| --- | --- |
| `source_paths` | Import roots, such as `src` with your packages or modules. Leave out package directories, whole checkouts, and virtual environments. Paths can be absolute or relative to the entry directory. Vis merges roots into the frozen plugin directory. Missing roots, duplicate relative file names, and roots containing the plugin directory are invalid. |
| `dependencies` | Standard requirements with pins, extras, and environment markers. Only wheels are supported. Tool calls use existing installs. Use a plugin package for project dependencies. |
| Package index | Set [`runtime_settings.python.index_url` in `vis.yml`](configuration.md#python-package-index). Normal pip authentication and certificate settings apply. Missing wheels and failed installs block the entry. |
| `requires-python` | Checks embedded Python without downloading another interpreter. |
| `/reload` | Snapshots source and resolves dependencies for changed or failed plugins. Unchanged scans skip both. Reload rebuilds workers after dependency changes. [In-progress calls](plugin-development.md#reload-after-changes) |
| `/reload --all` | Does both for every plugin in the current session. |
