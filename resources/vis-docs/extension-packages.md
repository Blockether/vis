# Installing and sharing extensions

An extension package gives Vis tools and can include dependencies and skills. Link a checkout, pin a team
release, or install for every project. For a first tool, see [Extending Vis](extending.md).

## Choose a layout

Pick one dependency mode per entry.

| Situation | Layout | Dependency preparation |
| --- | --- | --- |
| Local tool using the standard library | `.vis/extensions/greeting_tools.py` | None. Vis supplies the SDK |
| Local tool with helpers | Entry and helpers in the same directory | The worker can read the helpers. Discovery skips dependency installation |
| Package to install or share, with optional skills | [Manifest and runtime entry files](#package-manifest) | Python at load and reload. For other runtimes, see [Runtime manuals](write-runtime.md#find-runtime-manuals) |
| Editable uv project | Entry file with [`tool.vis.project`](extension-development.md) | When you add or reload the project |

## Where extensions load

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

Adding a project or opening a session can load configured extensions. Review unfamiliar code, `vis.yml`, and
local overrides first. Running `extension install` trusts the package and its declared permissions, with or without the jail. Sync still requires `--trust`. Validation checks package rules. Review code
security yourself.

## Install a native extension

A native package supplies an executable for your platform. It runs in its own extension worker,
independent of your session language. Vis does not run it during install.

```bash
vis-agent extension install github:OWNER/REPO@TAG
vis-agent extension install ./vis-extension-release.json --project
vis-agent extension list
```

A release can also come from `gitlab:`, `s3://`, HTTPS, a file URL, or a local path. Vis detects
native packages from the release index or `implementations.native` in `vis-extension.json`.
You can install a local package directory or point to its `vis-extension.json` file. A direct ZIP
or gzip-compressed tar archive always needs `--sha256 DIGEST`. An unattended install needs
`--sha256 DIGEST`: use the archive digest, or the tree digest for a local directory.
Prefer a digest from a source you already trust. A digest supplied by the release itself checks
integrity, not who published it.

Review the source, release, target, archive and tree digests and the `permissions` of the package.
Run `/reload` to use the
package. A project package wins over a global one. In the same scope, a native package wins over
a runtime package with the same name. `vis-agent extension list` shows both kinds. Run
`vis-agent extension remove NAME` to unlink a global install, or add `--project` for a project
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
| `files` | Paths for the extension worker. Each row has `path`, `mode` (`read` or `read_write`) and `reason`. A path is absolute, or starts with `~`, `${root}` or `${workspace}`. |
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
own update, the extension does not load, and the doctor names the program. Review it again with
`vis-agent extension update SOURCE --trust`, then `/reload`. Unattended, also pass the archive
`--sha256`. Loose extensions cannot request host programs.

With `jail: true`, the program runs in its own [process jail](jail.md), built only from its entry.
It can write its private home and private temporary directory, and the `read_write` rows of `files`.
It can read the `read` rows, and the directory of the program unless that directory holds your home.
It has no network unless `network` allows it. A host list goes through a proxy that dials only those
hosts. On Linux without user namespaces, a host list is refused: use `["*"]`. A jailed program may
also start Unix sockets and shared memory in its private directories. On macOS it can reach the
system services that browsers need; `display: true` allows every system service, for windows. The
extension worker can also start a jailed program directly, under the worker's own jail.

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

Build a worker using the Rust extension SDK. Put `vis-extension.json` and the worker in each archive.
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

## Access for a loose extension

Vis loads discovered files without a separate approval step. Check unfamiliar projects before opening
sessions. During discovery the jailed worker can read its entry directory. Declare `permissions.files`,
`permissions.env` and `permissions.executables` for use after discovery. For example, declare a `read`
grant for `${root}/helpers` and import your helpers inside the tool, not at registration time.

The jailed worker uses the session network rules through a proxy. An access request checks the current
grants; it cannot add a grant. After changing a declaration, run `/reload`.

## Declare packages in configuration

Set `extensions` in project `vis.yml`, global `~/.vis/config.yml`, or global `~/.vis/vis.yml`. Use the name
from `vis-extension.json` as the key.

```yaml
extensions:
  vis-tools:
    source: https://github.com/example/vis-tools
    subdirectory: extensions/vis-tools
    version: "0.1.0"
  vis-notes:
    source: https://github.com/example/vis-notes
    version: latest
  vis-greeter:
    source: ./tools/greeter
```

Replace the sample repo and version with an approved release you reviewed.

| Key | Value |
| --- | --- |
| `source` | Required. Local paths start at the YAML file's directory. |
| `subdirectory` | Optional. Omit it if `source` includes the folder, as in `example/vis-tools/extensions/vis-tools`. |
| `version` | GitHub only. Approved release such as `"0.1.0"` or `latest` for the newest approved stable release. |
| `revision` | GitHub only. Full lowercase Git commit SHA. |

### What Vis does when you open a project

Adding a folder in **Projects** or opening its session makes the gateway read merged config, install missing
packages, and prepare dependencies before tool use. The first open can take longer or need the network.

Each session gets its project's tools, providers, environment, and toggles, wherever the gateway started.
Python uses the package environment or declared uv project.

On Unix, with the jail off, the extensions of one session share one runtime process: installed packages and loose files. They must use the same runtime, and the runtime must support package sharing. Their grants can differ: with the jail off they do not change the process. Each extension keeps its own state, temporary directory and `VIS_EXTENSION_EXECUTABLES`. A loose file keeps its declared environment and its proxy. An older runtime that cannot share a loose file gives it its own process. With the jail on, each extension runs in its own process.

After source or config edits, run `/reload` in each session that needs the change. Both `/reload` and
`/reload --all` refresh global and project extensions for the current session only. Other sessions
keep their tools and views, even in the same project.

### Sync packages from the command line

Preview or prepare packages without opening a session.

```bash
vis-agent extension sync --dry-run
vis-agent extension sync --trust
vis-agent extension sync --project --trust
vis-agent extension sync --global --trust
vis-agent extension sync --refresh --trust
```

| Case | What sync does |
| --- | --- |
| No scope flag | Manages global and project declarations in their [extension directories](#where-extensions-load) |
| Override in `.vis/config.yml` | Replaces the whole declaration with that name |
| Normal sync | Installs missing packages, applies changed declarations, and prepares their `uv` environments |
| Dry run | Previews without writes, source fetches, dependency installs, or extension code execution |

Sync reports `installed`, `updated`, `cached`, `orphaned`, or `failed` per package and exits nonzero on
failure. It skips entry imports and gateway reloads. Start Vis or run `/reload` to use the tools.

Vis tries `uv sync --check --offline`, then `uv sync` if needed.
[When reload skips uv](extension-development.md#reload-after-changes)

### Which version sync installs

| Selector | What sync installs |
| --- | --- |
| None | Pins the latest approved stable release on the first sync. Reuses that SHA without contacting Git or the catalog if the declaration is unchanged and the install is intact. Use `--refresh` to check for a newer approved stable release |
| Explicit version | Keeps the declared version even with `--refresh`. Change it to downgrade |
| `version: latest` | Checks the catalog on every sync and installs newer approved stable releases without `--refresh`. Skips prereleases |

With `version: latest`, `sync --dry-run` stays offline and reports `would-sync`. Startup and `/reload` reuse
the installed release without checking the catalog. Declarations apply when you add or open a project,
reload, or sync.

### When Vis keeps the installed version

If a declaration change fails at load, Vis reports `kept` for a valid sync-managed install and retries next
load. The catalog may be down or the release may need approval. If the first install fails, Vis reports the
error and loads other packages.

The `/reload` report and project agent see the version and error. Declare an approved version or run
`vis-agent extension sync --trust` to check the error. Explicit sync reports `failed` and exits nonzero.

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

## Load extensions from nested projects

Vis skips nested `<repository>/.vis/extensions/` directories by default. Add glob sources to the `vis.yml` of the
session root.

```yaml
extensions:
  repositories:
    source: ./repositories/*/.vis/extensions/*.py
  local-packages:
    source: ./packages/*
```

| Glob rule | Behavior |
| --- | --- |
| Expansion | Relative to the YAML file at load and `/reload`. Each `*`, `?`, or `[...]` matches one level. Vis rejects `**`. Start a level with `.` for a hidden name like `.vis`. |
| Keys | Only `source` is allowed inside the declaration. Keys like `repositories` only appear in errors. |
| Matches | The runtime picks files and directory entries. `extension sync` skips globs. For loose files with the same registered name, the last match wins. Other files load if one fails. |

[`context.project_root()`](extension-api.md#project-root) finds the nearest ancestor of the entry file with
a `.vis` directory. Here that's `repositories/<name>` in sessions at the parent folder and in repository sessions. An active
nested extension points the session's project rules to its `AGENTS.md` or `CLAUDE.md`. The model reads that
file before using project tools or working there. Vis leaves the file out of individual requests.

## Install a package

Review code and dependencies. Use a [manifest](#package-manifest) or a local declaration in code. Vis
bundles uv. GitHub installs need Git on `PATH`. Use `--project` for one project or `--global` for all.
Global is the default even beside `vis.yml`. Use `--save` to record the declaration.

1. Copy the full [greeter](https://github.com/Blockether/vis/tree/main/crates/gateway/vis-python-runtime/sdk/examples/greeter)
   to `greeter/`. Run from the project with the default Python runtime.

   ```bash
   vis-agent extension install ./greeter \
     --project
   ```

   You can pass `./greeter/vis-extension.json` or `./greeter/pyproject.toml`. Start relative paths with
   `./`. A bare repository slug selects GitHub even if a local folder matches.
2. Run `vis-agent extension list` in the project. Look for `vis-greeter` at `1.0.0`.
3. Start Vis in the project or run `/reload`.
4. Next turn, read `doc("greet.hello")` and call `await greet.hello("Ada")`. Expect `Hello, Ada!` in `text`.
   Check loading with `vis-agent doctor`.

### Save an installation in configuration

`--project --save` writes to `vis.yml` or an existing `vis.yaml`.

```bash
vis-agent extension install example/greeting \
  --version 1.2.0 \
  --project \
  --save
```

Vis records the exact approved version, reviewed `--revision` commit, or relative local path.
`--global --save` writes to `~/.vis/state.yml` without editing global config.

Commit project declarations to share them. Change saved versions by editing the declaration and running
`vis-agent extension sync --project --trust`. Use [sync](#sync-packages-from-the-command-line) for those
versions.

Saving keeps comments, other settings, and any different declaration with the same name. On failure, it
removes the new install. Repeat an existing install with `--save` to record it.

### Install an approved GitHub Release

In the [Extension Center](https://vis.blockether.com/extensions/), review source, manifest, and
dependencies. Pick **Version** and **Global** or **Project**, then copy the command. You can select and link
to older approved versions. List them with `vis-agent extension versions example/greeting`.

For one project, run this from its directory.

```bash
vis-agent extension install example/greeting \
  --version 1.2.0 \
  --project
```

For every project, use `--global`.

```bash
vis-agent extension install example/greeting \
  --version 1.2.0 \
  --global
```

For a monorepo, include the package folder.

```bash
vis-agent extension install example/extensions/tools/greeting \
  --version 1.2.0 \
  --project
```

| Input | Result |
| --- | --- |
| No `--version` | Latest approved stable version, regardless of the default branch |
| Explicit `--version` | The approved version you specify, including a prerelease |
| Unknown, pending, or rejected version | An error, with no fallback to another version, tag, or branch |

Use `owner/repository`, `owner/repository/folder`, the `github.com/owner/repository` HTTPS URL, or the
extension page URL. Vis rejects file and tree URLs. For unlisted code,
[pin a commit](#install-source-that-is-not-in-the-catalog).

| Install rule | Behavior |
| --- | --- |
| Source | The catalog pins the full approved SHA. Moved or deleted tags leave installs intact. |
| Activation | Vis stages only the selected project, checks manifest identity and runtime requirements, and activates atomically. |
| Contents | Vis skips submodules and Git LFS and rejects symlinks. Keep required source and portable dependency paths within the selected project. |
| Limits | 4096 entries and 64 MiB. |

### Install source that is not in the catalog

Review unlisted source and dependencies before installation. Get the full 40-character lowercase commit SHA
from GitHub or `git ls-remote`. Branches and tags are invalid.

```bash
vis-agent extension install example/greeting \
  --revision 8f4c1d2e5a9b70c3e61d84af2b5079cc31de6a04 \
  --subdirectory extensions/greeting \
  --project
```

Use `--subdirectory` for the package folder. With `--save`, [sync](#declare-packages-in-configuration) can
install the recorded commit. Vis checks SHA, manifest, and runtime requirements. This skips catalog
moderation only.

`versions` and `update` use approved releases and report none for a pinned commit. To switch
commits, bump `vis-extension.json` and `pyproject.toml`. Install the new SHA or edit `revision:` and run
`vis-agent extension sync --trust`. Each installed name and version can have one commit.

### Load edits to a local package

Run `/reload` for a linked Python checkout. For a copied package, install a new version first. Match it in
`pyproject.toml` if you also support Python. [Runtime manuals](write-runtime.md#find-runtime-manuals)

### Check for updates

Use `owner/repository` such as `example/greeting` or its full HTTPS GitHub URL. The Python name
`vis-greeter` is invalid here. Repository names ignore case. Folders are case-sensitive. Read release notes
first. Source changes require `--trust`. A change to an older version keeps extension state, outside effects,
and build backend dependency changes.

```bash
vis-agent extension versions example/greeting --project
vis-agent extension update example/greeting --project --trust
vis-agent extension update example/greeting --version 1.3.0 --project --trust
vis-agent extension update example/greeting --version 1.1.0 --project --trust
```

Vis checks the selected scope. If packages share a repository, include the folder. Use `--subdirectory .`
for the root. Before installing, give `versions` the catalog folder.

```bash
vis-agent extension versions example/extensions/tools/greeting
```

| Command | Behavior |
| --- | --- |
| `versions` | Shows the installed version, approved history, latest stable version, and whether an update is available |
| `update` | Selects the newest approved stable release. With `--version`, it selects that approved release: newer, older, or a prerelease |

Vis fetches and validates the selected version. Fetch, compatibility, or activation failure keeps the active
version.

Vis records the active version for sync. Edit a pinned version or revision to keep a different version after
sync. Start Vis or run `/reload` to prepare dependencies and load code into the current session.

Leave receipts alone. Manage development links and unmanaged directories at the source. `update` skips them.
Vis can't load or migrate old layouts. Save edits to an installed copy first: a version that is not active is
deleted.

### Download counts

After fetching an approved release for install, update, or sync, Vis reports only the catalog ID.
Extension Center counts each network address once per extension per UTC day and stores only a private code
for that day. Failed reports leave installs intact. Vis skips cached versions, pinned commits, and local
folders.

Set `DO_NOT_TRACK=1` to opt out.

```bash
DO_NOT_TRACK=1 vis-agent extension install example/greeting --project
```

## Publish and maintain releases

Publish a GitHub Release and submit it in Extension Center. There is no `vis-agent extension publish`
command. The catalog ID comes from lowercase GitHub `owner/repository` and project folder. Vis ignores
submitted author and names. Use the catalog ID for CLI commands and `project.name` for Python metadata,
internal storage, and package tag prefixes.

1. Commit the [package files](#package-manifest) to public GitHub. Set matching fixed versions in
   `vis-extension.json` and `pyproject.toml`. Commit `uv.lock`. Keep credentials and private deployment
   details out of Git.
2. Test each runtime and a [registered tool call](extension-design.md#test-both-boundaries). Bump both
   versions for each release. Update the lockfile if needed.
3. Tag the commit and publish a GitHub Release. Bare tags and drafts don't count. Use `v1.2.0` or
   `PACKAGE-NAME/v1.2.0` for a separately versioned monorepo package. For `extensions/vis-greeting`, use
   `vis-greeting/v1.2.0`. Match `project.version` exactly after the `v`.
4. Submit the repo and folder. Set **Release tag** for monorepos or prereleases. Review defaults to GitHub's
   latest stable release. Check pinned metadata before submitting.
5. Publish later releases in the same repo and folder. Discovery validates and queues them without a new
   form. The approved version stays available during review.
6. After approval, run `vis-agent extension versions` with the listing ID. Check version and reviewed SHA.

| Release rule | Requirement |
| --- | --- |
| Version | Canonical `MAJOR.MINOR.PATCH`, optionally ending in `aN`, `bN`, or `rcN`, as in `1.3.0rc1`. Mark prereleases on GitHub. Local validation follows SDK PEP 440 rules. |
| Release notes | Changelog, breaking changes, and supported runtimes. You can publish without a release asset, wheel, PyPI account, or Vis publisher credential. |
| Discovery | Every five minutes. Each run checks one listing and one page of up to 20 releases and inspects up to five new releases. Catalog growth or a GitHub outage can delay discovery. A scheduled workflow checks for first-party releases to approve. |
| Review | Checks metadata and required files. Approval covers listing only, without a code audit or endorsement. The catalog lists approved versions, remembers rejections, and pins versions to commits. Keep approved tags. Publish a new version after rejection or a moved tag. |

After source and dependency review, Vis maintainers with repository and `docs` environment access can run
the
[Publish reviewed extension workflow](https://github.com/Blockether/vis/actions/workflows/extension-publish.yml).
The [operator guide](https://github.com/Blockether/vis/blob/main/apps/vis-docs/README.md) covers inputs,
authenticated moderation, and verification.

Publishing and approval leave installs alone. Project open and `/reload` apply
[declarations](#declare-packages-in-configuration). To switch a managed install by hand,
[update](#check-for-updates).

## Reload, update, or remove

| Change | Action |
| --- | --- |
| Edit a local Python entry, helper module, source root, or bundled skill | Run `/reload` and call the tool on the next turn |
| Edit a local copy of an installed package | [Install a new version](#load-edits-to-a-local-package), then run `/reload` |
| Change dependencies in a Python package environment | Update `uv.lock` if needed and run `/reload` |
| Change shared dependencies | Run [shared sync](extension-development.md#install-a-project-into-shared-packages) and `/reload` |
| Change editable project dependencies | Edit the dependency declaration and lockfile, then run `/reload` |
| Change a managed GitHub version | Run `extension update`, or pin the version and run `extension sync --trust`, then `/reload` |
| Uninstall | Run `vis-agent extension remove <name>`, then `/reload`. It deletes the installed versions and keeps linked checkouts |

Install needs a free destination. `/reload` applies declarations and rebuilds extension contexts. The
current session switches next turn. Use `state` across reloads or restarts.

`vis-agent doctor` shows package name, path, and error on failure. Other extensions and core tools keep
working. [Stale loads](extension-troubleshooting.md#old-code-or-documentation-after-an-edit) ·
[File copies and restarts](extension-development.md#reload-after-changes)

## Package manifest

Installable packages need one `vis-extension.json` at the package root, which can be a repo or subdirectory.
Write JSON directly and bind handlers in entry files. For Python, add `pyproject.toml` and `extension.py`
there and [bind handlers](extension-api.md#bind-python-handlers) with `Extension()`. Local Python scripts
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

The [extension schema](https://vis.blockether.com/schema/extension.json) covers both versions. One package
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
| `project.name` | Normalized name matching `vis-extension.json` and the registered extension name |
| `project.version` | Must match `vis-extension.json` when you publish |
| `project.description` | Required for version 1 and Python packages without JSON. Version 2 uses the JSON description |
| `project.keywords` | Up to two unique tags, each 1 to 24 lowercase letters or digits, with single hyphens between words |
| `project.requires-python` | Must allow Vis's embedded interpreter. Vis skips Python downloads |
| `project.dependencies` | Must include an unconditional `vis-agent` requirement allowing the running release |
| `tool.vis.category` | Required for version 1 and Python packages without JSON. Version 2 uses the JSON category |
| `tool.vis.source_paths` | Import roots inside the package. Use `src`, the parent of `vis_greeter`. |
| `tool.vis.skills` | [Skill directories](#bundled-skills) for version 1 and Python packages without JSON |

| Catalog tags and filters | What to know |
| --- | --- |
| Tags | Use what the package does, like `browser` or `testing`. Tags show on cards and extension pages. Change approved tags with a new release. |
| **Official** | Marks Vis team packages. Select it or a tag in the sidebar. Search and counts follow the filters. |

Keep code inside the package and PEP 723 metadata out of its `extension.py`.
[Full entrypoint example](extension-design.md#keep-the-entrypoint-small)

| Python setup | Behavior |
| --- | --- |
| Before registration | Vis prepares global packages at startup and project packages when added or opened. `/reload` prepares them again as needed. Failure skips the package and reports the error, with no shared-package fallback. |
| Private environment | Bundled standard `uv sync` passes the gateway's embedded interpreter to `--python` and blocks Python downloads. uv manages locks, default groups, and extra package removal. It can update existing locks. [Default index and overrides](configuration.md#python-package-index) |
| Source only | If your extension only uses the bundled SDK, it does not need third-party packages. [Project environments](extension-development.md#project-environments) |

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

Bundled skills have switches under their extension. Set `settings = false` for a skill that must follow the
extension.

```toml
[tool.vis]
category = "tools"
skills = [{ path = "skills/browser", settings = false }, "skills/greeting"]
```

Vis hides the switch for `skills/browser` and ignores the saved value. The skill follows the
[extension setting](skills.md#control-availability). Off removes it. Auto and On keep it. The other skill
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
from blockether.vis import Extension, activity
from einmal import status

def status_activity(*, phase, result, **_):
    if phase != "success":
        return None
    return activity.ActivityPresentation("Check integration status", f"Status: {result[:160]}")


ext = Extension("einmal", description="Company tools.", alias="einmal")
ext.tool(status, activity=activity.Activity(
    label="Check integration status", show_start=False, render=status_activity
))
```

Use `show_start=False` for local `status` or `show_start=True` if it waits for the network. Give exported
tools docstrings and readable [Activities](extension-api.md#activity-presentation). Vis checks metadata,
copies source, and installs dependencies before running the entry.

| Key or action | Behavior |
| --- | --- |
| `source_paths` | Import roots, such as `src` with your packages or modules. Leave out package directories, whole checkouts, and virtual environments. Paths can be absolute or relative to the entry directory. Vis merges roots into the frozen extension directory. Missing roots, duplicate relative file names, and roots containing the extension directory are invalid. |
| `dependencies` | Standard requirements with pins, extras, and environment markers. Only wheels are supported. Tool calls use existing installs. Use an extension package for project dependencies. |
| Package index | Set [`runtime_settings.python.index_url` in `vis.yml`](configuration.md#python-package-index). Normal pip authentication and certificate settings apply. Missing wheels and failed installs block the entry. |
| `requires-python` | Checks embedded Python without downloading another interpreter. |
| `/reload` | Snapshots source and resolves dependencies for changed or failed extensions. Unchanged scans skip both. Reload rebuilds workers after dependency changes. [In-progress calls](extension-development.md#reload-after-changes) |
| `/reload --all` | Does both for every extension in the current session. |
