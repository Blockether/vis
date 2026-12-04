# Installing and sharing extensions

An extension package gives Vis tools and can carry their dependencies and skills. Link your own
checkout, pin a release for your team, or install a tool for every project.

## When to use

- **An extension needs third-party dependencies or more than one file.** [Choose a
  layout](#choose-a-layout) and describe the package in a [manifest](#package-manifest).
- **You want an extension in every project.** Install it globally. [Where extensions
  load](#where-extensions-load) explains how project copies and global copies combine.
- **Everyone on your team must get the same extensions.** [Save the installation in the project
  configuration](#save-an-installation-in-configuration).
- **You want to install an extension that someone else wrote.** Prefer an [approved
  release](#install-an-approved-github-release). Otherwise, [pin the commit that you
  reviewed](#install-source-that-is-not-in-the-catalog).
- **Your project still uses an old extension version.** [Check why Vis kept the installed
  version](#when-vis-keeps-the-installed-version).
- **An update broke something.** [Roll back](#check-for-updates-and-roll-back) to the version that
  worked.
- **You want to share your extension.** [Publish it](#publish-and-maintain-releases) through GitHub
  Releases.
- **You do not want your installs to count as downloads.** [Download counts](#download-counts)
  explains what Vis reports and how to turn it off.
- **Settings show a switch for a skill that your extension always needs.** [Leave the skill out of
  settings](#leave-a-skill-out-of-settings).
- **Your workspace holds several repositories, each with its own extensions.** [Load extensions
  from nested projects](#load-extensions-from-nested-projects).

For your first tool, start with [Extending Vis](extending.md). If you already have a uv package,
follow [Using an existing Python project](extension-development.md).

## Choose a layout

Use one dependency mode per entrypoint.

| Situation | Layout | Dependency preparation |
| --- | --- | --- |
| Small local tool that uses the standard library | `.vis/extensions/greeting_tools.py` | None. Vis supplies the SDK |
| Local script with third-party wheels or source roots | [PEP 723 entry file](#standalone-scripts) | Vis installs wheels at load and reload |
| Package to install or share, with or without skills | [A package descriptor and runtime entry files](#package-manifest) | Python at load and reload. Babashka at install |
| Existing uv project with an editable implementation | Entry file that declares [`tool.vis.project`](extension-development.md) | Vis prepares the project when you add or reload it |

## Where extensions load

| Directory | Scope |
| --- | --- |
| `~/.vis/extensions/` | Every project |
| `<project>/.vis/extensions/` | That project |

A project extension overrides a global extension with the same registered name in that project
only. Vis loads top-level `.py` files except tests (`test_*.py` and `*_test.py`). For Python
packages, the `current` link in `<name>/` selects which `extension.py` Vis loads from
`.vis/extensions/<name>/<version>/`.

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

GitHub versions hold copied source and a receipt. A local Python version links to your checkout.
For Babashka, Vis copies the Babashka files, manifest, and declared skills to a versioned
directory.

The installer adds Git ignore rules for installed packages and private metadata, but not for loose
`.py` files. Commit the declarations in `vis.yml`, not the downloaded source or receipts.

**Review extensions before you add or open a project.** Entry files and their dependencies run with
your permissions, outside the model's jail. Adding a project or opening a session authorizes Vis to
install and load its configured extensions. Check `vis.yml` and local overrides before you open
unfamiliar code. Installation and sync require `--trust` on the CLI. Validation does not review
code for security.

## Declare packages in configuration

Use the `extensions` map in project `vis.yml`, global `~/.vis/config.yml`, or global
`~/.vis/vis.yml`. Use the package name in `vis-extension.json` as the key.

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

Replace the example repository and version with an approved release that you reviewed. Each entry
takes `source` and an optional `subdirectory`. If `source` already names the folder, as in
`example/vis-tools/extensions/vis-tools`, omit `subdirectory`. Local paths start at the YAML file's
directory, not the shell's working directory.

Only GitHub sources take a selector. Use `version` for an approved release such as `"0.1.0"`, or
use `latest` for the newest approved stable release. Use `revision` for a full lowercase Git commit
SHA instead.

### What Vis does when you open a project

When you add a folder in **Projects** or open one of its sessions, the gateway reads the merged
configuration and installs missing packages. It prepares dependencies before it makes the tools
available. Preparation can need network access and take longer on the first open.

One gateway can serve several projects. A session gets its tools, providers, environment values,
and toggles from its own project, not the gateway's startup directory. A Python extension uses its
package environment or its declared uv project. PEP 723 wheels and shared sync installs go to
`~/.vis/python/packages`, which all projects on the gateway share.

To pick up edits to source or configuration, run `/reload` in that project's session. Vis reloads
the project and shared global extensions. Other projects keep their local catalogs.

### Sync packages from the command line

To preview or prepare packages without opening a session, use sync:

```bash
vis-agent extension sync --dry-run
vis-agent extension sync --trust
vis-agent extension sync --project --trust
vis-agent extension sync --global --trust
vis-agent extension sync --refresh --trust
```

| Case | What sync does |
| --- | --- |
| No scope flag | Manages global and project declarations in their respective [extension directories](#where-extensions-load) |
| Override in `.vis/config.yml` | Replaces the entire declaration of that name, not individual fields |
| Normal sync | Installs missing packages, applies changed declarations, and prepares their `uv` environments |
| Dry run | Does not write, fetch sources, install dependencies, or run extension code |

Sync reports `installed`, `updated`, `cached`, `orphaned`, or `failed` for each package. A failure
exits nonzero. Sync does not import entrypoints or reload the gateway. To use the prepared tools,
start Vis or run `/reload`.

Vis runs `uv sync --check --offline` first and runs `uv sync` only if needed. Read
[when reload skips uv](extension-development.md#reload-after-changes).

### Which version sync installs

| Selector | What sync installs |
| --- | --- |
| None | Pins the latest approved stable release on the first sync. If the declaration is unchanged and the install is intact, sync reuses that SHA without contacting Git or the catalog. Use `--refresh` to check for a newer approved stable release |
| Explicit version | Keeps the declared version even with `--refresh`. Change the version to downgrade |
| `version: latest` | Checks the catalog on every sync and installs newer approved stable releases without `--refresh`. Never selects a prerelease |

For `version: latest`, `sync --dry-run` reports `would-sync` because it makes no network calls.
Starting Vis and running `/reload` keep the installed release without checking the catalog. Vis
installs declarations only when you add or open a project, reload, or run sync.

### When Vis keeps the installed version

If Vis cannot apply a changed declaration at load, it keeps a valid installation that sync manages.
For example, the catalog may be down or the release may still need approval. Vis reports `kept` and
retries at the next load. If the first install fails, Vis reports the error and loads the other
packages.

The `/reload` report and the project's agent get the installed version and the error for each
package Vis kept. Declare an approved version or run `vis-agent extension sync --trust` to check
the error. Explicit sync reports `failed` and exits nonzero if it cannot apply the declaration.

### Remove packages and old versions

After you remove a declaration, sync marks the installation `orphaned`. Preview removals with
`sync --dry-run --prune`. To unlink the packages, run `sync --trust --prune`. Sync unlinks only
`current` links it owns and does not remove development checkouts.

A GitHub update leaves the old directory and its environment in place. `--prune` keeps the active
version and one other version. It keeps the rollback version if available, or the newest other
version. It also keeps any version that a running Vis process uses. A removal reports `pruned`, or
`would-prune` on a dry run.

Every 3 days, the gateway prunes old versions in the global extension folder and the extension
folders of projects that Vis lists. It keeps the same versions as `--prune` and leaves declarations
and links alone.

Sync does not adopt or replace links you installed manually or changed outside sync. Leave the link
in place and resolve the conflict before you sync. Do not edit `.sync.json`.

When you move or copy a project, sync reuses unchanged GitHub versions in `.vis/extensions`. If it
refuses a package, save local edits from the directory in the error. Remove that directory and run
sync again. Sync reinstalls a missing GitHub version directory. For a missing local `source`,
restore the folder named in the error or change `source`, then sync again.

## Load extensions from nested projects

Vis does not search nested repositories' `<repository>/.vis/extensions/` directories. To load those
extensions in the workspace, add glob sources to its `vis.yml`:

```yaml
extensions:
  repositories:
    source: ./repositories/*/.vis/extensions/*.py
  local-packages:
    source: ./packages/*
```

At each load and `/reload`, Vis expands each pattern relative to its YAML file. Each `*`, `?`, or
`[...]` matches one directory level. Vis rejects `**`. To match a hidden name, start that level
with `.`, as in `.vis`. A glob declaration takes only `source`, and its key, such as
`repositories`, appears only in errors.

- A `.py` match loads as a single-file extension, unless it is a test file.
- A directory match loads `extension.py` or `current/extension.py`.

Vis loads matches in place, so `extension sync` ignores them. The load report and
`vis-agent doctor` show rejected patterns and files that fail, without blocking other matches. If a
match uses a registered name that Vis already loaded, Vis rejects the match and names both files in
the error.

[`context.project_root()`](extension-api.md#project-root) returns the nearest ancestor of the entry
file with a `.vis` directory. Here, that is `repositories/<name>`, whether the session opens the
workspace or the repository. For an active nested extension, the session's project rules list that
project's `AGENTS.md` or `CLAUDE.md`. The model reads the file before it uses the project's tools
or works there. Vis does not copy the file into every request.

## Install a package

Before you install, review the source and dependencies. Use a
[`vis-extension.json` manifest](#package-manifest) or a local declaration in code.
Vis supplies `uv`. To install from GitHub, you also need Git on `PATH`.

Use `--project` for one project or `--global` for every project. Without either flag, `install` is
global even if the current directory has `vis.yml`. To write an `extensions:` declaration as well,
add `--save`.

The example uses the default Python runtime.

1. Copy the full
   [greeter example](https://github.com/Blockether/vis/tree/main/packages/vis-agent/examples/greeter)
   to `greeter/` in your project. Run this command from the project directory:

   ```bash
   vis-agent extension install ./greeter \
     --project \
     --trust
   ```

   You can also pass `./greeter/vis-extension.json` or `./greeter/pyproject.toml`. Start local
   relative paths with `./`. A bare repository slug selects GitHub even if a local folder has the
   same name.

2. From the project directory, run `vis-agent extension list`. Look for `vis-greeter` at version
   `1.0.0`.
3. Start Vis in the project or run `/reload` in an open session.
4. On the next turn, ask Vis to read `doc("greet.hello")` and call `await greet.hello("Ada")`. The
   `text` field is `Hello, Ada!`. To check which extensions loaded, run `vis-agent doctor`.

### Save an installation in configuration

Use `--project --save` to write the declaration to the project's `vis.yml` or existing `vis.yaml`:

```bash
vis-agent extension install example/greeting \
  --version 1.2.0 \
  --project \
  --save \
  --trust
```

Vis saves the exact version for an approved release, the reviewed commit for `--revision`, or a
relative path for a local source. With `--global --save`, Vis writes to `~/.vis/state.yml`, not
your hand-written global configuration.

Commit the project declaration to share the package with your team.
[`extension sync`](#declare-packages-in-configuration) manages saved packages, so edit the
declaration instead of running manual `update` or `rollback`. Then run
`vis-agent extension sync --project --trust`.

Vis preserves comments and other settings. If a different declaration has the same name, Vis leaves
it alone. If the save fails, Vis removes the new installation. To save an existing installation,
repeat the install command with `--save`.

### Install an approved GitHub Release

Before you install from the [Extension Center](https://vis.blockether.com/extensions/), review the
selected version's source, manifest, and dependencies. In the catalog, select **Version** and
**Global** or **Project**, then copy the install command. Older approved versions stay selectable
and linkable. To list them in a terminal, run `vis-agent extension versions example/greeting`.

To install for one project, run this command from that project:

```bash
vis-agent extension install example/greeting \
  --version 1.2.0 \
  --project \
  --trust
```

To install for all projects:

```bash
vis-agent extension install example/greeting \
  --version 1.2.0 \
  --global \
  --trust
```

For a monorepo package, include its project folder in the identifier:

```bash
vis-agent extension install example/extensions/tools/greeting \
  --version 1.2.0 \
  --project \
  --trust
```

| Input | Result |
| --- | --- |
| No `--version` | Latest approved stable version, not the default branch |
| Explicit `--version` | The approved version you specify, including a prerelease |
| Unknown, pending, or rejected version | An error, with no fallback to another version, tag, or branch |

Use `owner/repository` or `owner/repository/folder`, the `github.com/owner/repository` HTTPS URL,
or the extension page URL. Do not use a file or tree URL. For unlisted source,
[pin a commit](#install-source-that-is-not-in-the-catalog).

The catalog maps the version to its approved full SHA, so moving or deleting a GitHub tag does not
change the install. Vis stages only the selected project and checks its manifest identity and
runtime requirements before it activates the snapshot atomically. Vis does not fetch submodules or
Git LFS and rejects symlinks. Keep required source and portable dependency paths within the
selected project, with at most 4096 entries and 64 MiB.

### Install source that is not in the catalog

If the catalog does not list the extension or version you need, review its source and dependencies
before you pass `--trust`. Copy the commit SHA from GitHub or `git ls-remote`. Use the full
40-character lowercase SHA, not a branch or tag name:

```bash
vis-agent extension install example/greeting \
  --revision 8f4c1d2e5a9b70c3e61d84af2b5079cc31de6a04 \
  --subdirectory extensions/greeting \
  --project \
  --trust
```

Use `--subdirectory` for the package folder. With `--save`,
[`extension sync`](#declare-packages-in-configuration) can install the recorded commit. Vis
verifies the SHA, manifest, and runtime requirements. It skips only catalog moderation.

`versions`, `update`, and `rollback` work with approved releases and report none for a pinned
commit. To change commits, install the new SHA or edit `revision:` and run
`vis-agent extension sync --trust`. Set a new version in `vis-extension.json` and `pyproject.toml`.
Vis does not install a different commit for the same package name and version.

### Load edits to a local package

- **Python:** Run `/reload` to load edits from the linked checkout.
- **Babashka:** Set a new version in `vis-extension.json` or in the terminal declaration if
  there is no JSON file. If you also support Python, match the version in `pyproject.toml`.
  With Babashka selected, run
  `vis-agent extension install ./greeter --project --trust`, then `/reload`. An install of the same
  version reuses the existing copy.

### Check for updates and roll back

Use `owner/repository`, such as `example/greeting`, or a full HTTPS GitHub repository URL, not the
Python package name `vis-greeter`. Repository names ignore case, but project folders do not. Review
the release notes before you switch versions. Each source change requires `--trust`. A rollback
does not undo extension state, external effects, or dependency changes a build backend made.

```bash
vis-agent extension versions example/greeting --project
vis-agent extension update example/greeting --project --trust
vis-agent extension update example/greeting --version 1.3.0 --project --trust
vis-agent extension rollback example/greeting --project --trust
vis-agent extension rollback example/greeting --version 1.1.0 --project --trust
```

Vis looks in the selected global or project scope. If you have several packages from one
repository, include the folder in the identifier. For the root project, use `--subdirectory .`.
Before installation, `versions` needs the folder from the catalog:

```bash
vis-agent extension versions example/extensions/tools/greeting
```

| Command | Behavior |
| --- | --- |
| `versions` | Shows the installed version, approved history, latest stable version, and whether an update is available |
| `update` | Selects a newer approved stable release. Add `--version` for a named newer release, including a prerelease. Does not downgrade |
| `rollback` | Restores the previous installed version, or an older approved version you name with `--version` |

Rollback reuses installed source with its local edits. If the version is missing, Vis fetches and
validates it. A failed fetch, compatibility check, or activation leaves the active version in
place.

Vis records the new active version for sync. If configuration pins a version or revision, change
the declaration to keep a different version after sync. After the change, start Vis or run
`/reload` to prepare dependencies and load the code in live sessions.

Do not edit installation receipts. Keep the versions you still need. Neither `update` nor
`rollback` replaces a local
development link or an unmanaged directory. Update that source where you maintain it. Vis does not
load or migrate old installation layouts. Save local edits before you remove an old installation
and reinstall.

### Download counts

After fetching an approved release for install, update, rollback, or sync, Vis reports only the
extension's catalog identifier. The Extension Center counts each network address once per extension
per UTC day. It keeps a private code for that day, not the address. A failed report does not affect
the install. Vis does not report cached versions, pinned commits, or local folders.

To opt out, set `DO_NOT_TRACK=1` in your environment:

```bash
DO_NOT_TRACK=1 vis-agent extension install example/greeting --project --trust
```

## Publish and maintain releases

To publish an extension, create a GitHub Release and submit it for review. Vis has no
`vis-agent extension publish` command. The Extension Center lists the GitHub owner's lowercase
`owner/repository` and uses the project folder to tell monorepo packages apart. It does not use the
author or a name supplied by the submitter. Use that identity for CLI commands and `project.name`
for Python metadata, internal storage, and package-prefixed tags.

1. Commit the [package files](#package-manifest) to a public GitHub repository. Set matching fixed
   versions in `vis-extension.json` and `pyproject.toml`. Commit `uv.lock` to reproduce
   dependencies. Keep credentials and private deployment details out of the repository.
2. Test each supported runtime, including a
   [registered tool call](extension-design.md#test-both-boundaries). Increase the version in both
   files for every release. Update the lockfile if needed.
3. Tag the commit and publish a GitHub Release. A bare tag or draft does not count. Use `v1.2.0` or
   `PACKAGE-NAME/v1.2.0` for a separately versioned monorepo package. For example,
   `extensions/vis-greeting` can use `vis-greeting/v1.2.0`. Match the suffix to `project.version`
   exactly.
4. Submit the repository and project folder in the Extension Center. Use **Release tag** to select
   a monorepo release or prerelease. Otherwise, review uses GitHub's latest stable release. Check
   the pinned metadata before you submit.
5. For later versions, publish releases in the same repository and folder. Scheduled discovery
   validates and queues them, so you do not submit another form. The approved version stays
   available while a new version is in review.
6. After approval, run `vis-agent extension versions` with the listing's identifier. Check the
   available version and reviewed commit SHA.

Use canonical `MAJOR.MINOR.PATCH` with an optional `aN`, `bN`, or `rcN` suffix, as in `1.3.0rc1`.
Mark prereleases on GitHub too. Local validation uses the SDK's PEP 440 rules. Put changelogs,
breaking changes, and supported runtime versions in the GitHub Release notes. You do not need a
release asset, wheel, PyPI account, or publisher credential in Vis.

Discovery runs every five minutes. Each run checks one listing and one page of up to 20 releases,
and inspects up to five new releases. Detection takes longer when the catalog grows or GitHub is
unavailable. A scheduled workflow also checks for new first-party releases to approve.

The catalog publishes only approved versions. It remembers rejections and never replaces a
version's commit. If a release was rejected or a tag moved, publish a new version. Never retag an
approved version. A listing checks metadata and required files, but does not audit or endorse the
code.

After reviewing the source and dependencies, Vis maintainers can run the
[Publish reviewed extension workflow](https://github.com/Blockether/vis/actions/workflows/extension-publish.yml).
They need access to the Vis repository and its `docs` environment. The
[operator guide](https://github.com/Blockether/vis/blob/main/apps/vis-docs/README.md) lists inputs,
authenticated moderation, and verification steps.

Publishing or approval does not install or update packages. Opening a project and `/reload` apply
[configuration declarations](#declare-packages-in-configuration). To change an existing managed
installation by hand, [update or roll back](#check-for-updates-and-roll-back).

## Reload, update, or remove

| Change | Action |
| --- | --- |
| Edit a local Python entry, helper module, declared source root, or bundled skill | Run `/reload` and call the tool on the next turn |
| Edit a local Babashka package | [Install a new version](#load-edits-to-a-local-package), then run `/reload` |
| Change dependencies in an existing Python package environment | Update `uv.lock` if needed and run `/reload` |
| Change dependencies used from shared packages | Run [shared sync](extension-development.md#install-a-project-into-shared-packages) and `/reload` |
| Change the dependencies of an editable project | Edit the dependency declaration and lockfile, then run `/reload` |
| Change a managed GitHub version | Run `extension update` or `extension rollback`, then `/reload` |
| Uninstall | Remove the package's `current` link and run `/reload`. You can keep or remove version directories. Do not delete a linked checkout |

Install does not overwrite an existing destination. `/reload` reconciles declared packages and
rebuilds extension contexts. Live sessions switch on the next turn. Use `state` for data that must
survive a reload or restart.

If a package cannot prepare or load, `vis-agent doctor` shows its name, location, and error. Other
extensions and core tools stay available. For reload failures and which code Vis keeps, read
[Old code or documentation after an edit](extension-troubleshooting.md#old-code-or-documentation-after-an-edit).
For file copies and restart requirements, read
[Reload after changes](extension-development.md#reload-after-changes).

## Package manifest

The package root can be the repository root or a subdirectory. For Python, keep `pyproject.toml`
and `extension.py` at the package root. For Babashka, put `extension.bb` and `bb.edn` in
`babashka/`. A version 2 package can support one runtime or both.

Write one `vis-extension.json` at the package root for a version 2 package. Python, Babashka,
Extension Center, and tool documentation use that declaration. The entry files bind handlers.
Do not generate JSON from the code. Extension Center requires the JSON file.

[Bind Python handlers](extension-api.md#bind-python-handlers) with `Extension()` in `extension.py`.
For local use without the JSON file, declare the package in code. Use decorators in Python or
[a terminal form in Babashka](#declare-a-babashka-extension).

The greeter shows both runtimes in one package. See the
[tested example](https://github.com/Blockether/vis/tree/main/packages/vis-agent/examples/greeter):

```text
greeter/
  vis-extension.json
  pyproject.toml
  extension.py
  babashka/bb.edn
  babashka/src/vis_greeter/core.clj
  src/vis_greeter/__init__.py
  tests/test_greeter.py
  skills/greeting/SKILL.md
  skills/greeting/references/style.md
```

The install guide example uses the version 1 package format. Version 1 requires both runtime
entries in `vis-extension.json`. Vis still installs version 1 packages.

The [extension schema](https://vis.blockether.com/schema/extension.json) defines the descriptor
for both versions. Vis checks the entry file for the runtime you select.

To share a result schema across tools, add it to the top-level `$defs` in `vis-extension.json`.
Use `{"$ref": "#/$defs/Greeting"}` in each `result` that uses the `Greeting` schema.

Match the name and version in both metadata files. Generate and commit `uv.lock` before you
publish. This is the greeter's Python metadata:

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
| `project.name` | Normalized package name. Must match `vis-extension.json` and the registered extension name |
| `project.version` | Must match `vis-extension.json` when you publish |
| `project.description` | Required for version 1 and Python packages without JSON. Version 2 uses the JSON description |
| `project.keywords` | Up to two unique tags, each 1 to 24 lowercase letters or digits, with single hyphens between words |
| `project.requires-python` | Must allow Vis's embedded interpreter. Vis does not download another Python |
| `project.dependencies` | Must include an unconditional `vis-agent` requirement that allows the running release |
| `tool.vis.category` | Required for version 1 and Python packages without JSON. Version 2 uses the JSON category |
| `tool.vis.source_paths` | Import roots inside the package, such as `src`, not the `vis_greeter` package directory |
| `tool.vis.skills` | [Skill directories](#bundled-skills) for version 1 and Python packages without JSON |

Choose tags for what your extension does, such as `browser` or `testing`. Tags appear on cards and
extension pages but do not grant the **Official** badge. Publish a new release to change tags on an
approved extension. In the catalog sidebar, select a tag or select **Official** for extensions the
Vis team maintains. Search works with sidebar filters, and counters reflect the matches.

Keep the code in the package directory. Do not add a PEP 723 block to its `extension.py`. For a
complete registration and implementation, read
[Keep the entrypoint small](extension-design.md#keep-the-entrypoint-small).

Vis prepares Python dependencies before it registers a package. It does this for global packages at
startup, for project packages when you add or open the project, and on `/reload`. If preparation
fails, Vis reports the error instead of falling back to `~/.vis/python/packages`.

For a private environment, Vis runs the bundled upstream `uv sync` with `--python` set to the
gateway's embedded interpreter and blocks Python downloads. uv manages the lock, default dependency
groups, and removal of extra packages. It can update an existing lock.
[`python.index_url`](configuration.md#python-package-index) sets the default index and has override
rules.

If uv selects no dependency beyond the bundled Vis SDK, the source-only package uses shared
packages and gets no `.venv`. For worker imports and trusted build code, read
[Project and shared environments](extension-development.md#project-and-shared-environments).

## Declare a Babashka extension

The [Greeter package](https://github.com/Blockether/vis/tree/main/apps/vis-docs/examples/vis-greeter)
shows a version 2 JSON declaration. Put each handler in `babashka/extension.bb` in the namespace
that `implementations.babashka.ns` names. Set `handler` to the Var name without the namespace.
You can use a private Var. If you omit a tool's `handler`, Vis replaces each `_` in its ID with `-`.

Write tool docs in the JSON file. A callback row names its handler in the same namespace.

For a local package without `vis-extension.json`, put the declaration in the last form of
`babashka/extension.bb`. Use one `ns` form and name each export with `:fn #'handler`.
You can export a private function. Vis uses the docstring unless you set `:doc` on the tool.
If the package has both declarations, delete the map or delete `vis-extension.json`.

```clojure
(ns example.greeter)

(defn- greet
  "Return a greeting."
  [name]
  (str "Hello, " name "!"))

{:vis/extension
 {:name "vis-greeter"
  :version "1.0.0"
  :description "Return a greeting."
  :category :tools
  :alias :greeter
  :tools [{:id :greet
           :fn #'greet
           :parameters [{:name :name :type :string :required true}]
           :result {:type :string}}]}}
```

Add `babashka/bb.edn`. Use `{}` if you have no dependencies or source directories. To test the
package, select Babashka and run `vis-agent extension install ./greeter --project --trust`. Only
install code you trust. Start Vis or run `/reload`, then call `(greeter/greet "Ada")` in a Babashka
block. The tool returns `Hello, Ada!`.

Vis reads the declaration at install without running the script. At activation, the worker loads
the script and checks the declared handlers. Use literal values in the terminal form. Put
calculations and file access in the function bodies, not in the declaration.

For a terminal-form declaration:

- To group methods, set `:groups` to a vector of `{:namespace :greetings :methods [...]}` maps.
  A method `:greet` in `:greetings` is available as `greetings/greet`.
- To set an Activity label, add `:activity {:presenter :generic :label "Greet a person"}` to the tool.
  Set `:show-start false` to omit the start presentation.
- To validate a result, write JSON Schema as EDN in `:result`. Keep exact JSON spellings for
  properties and references, such as `"file-name"` and `"$ref"`.

## Bundled skills

List up to 64 relative directories that each contain `SKILL.md`. Use `skills` in
the version 2 `vis-extension.json`. In a version 1 Python package or a Python package without
JSON, use `tool.vis.skills` in `pyproject.toml`. For a Babashka terminal form, use `:skills`. Vis rejects duplicate paths or names, and paths
or resource symlinks outside the package. PEP 723 scripts cannot declare skills.

Vis lists the skill as `<normalized-project-name>/<skill-name>`, such as `vis-greeter/greeting`. It
takes the name from frontmatter or, if that has no name, the directory. Use letters, digits, `_`,
or `-`, with a letter or digit first.

Read the skill with `doc("vis-greeter/greeting")`, find it with `apropos("vis-greeter/")`, or
request `/skill:vis-greeter/greeting`. `doc()` shows the package version and resource directory. An
ordinary skill with the same qualified name wins. Otherwise, names from different packages do not
collide.

Reading, listing, or installing a skill does not run its instructions. A skill does not change the
working project or widen filesystem access. Code, skills, and resources share one source snapshot,
so Vis reloads, retains, and removes them together. Put tool reference in docstrings. To write
skills and check precedence, read [Skills](skills.md).

### Leave a skill out of settings

Settings give each bundled skill its own switch under the extension. If the skill should always
follow the extension, set `settings = false` on its entry:

```toml
[tool.vis]
category = "tools"
skills = [{ path = "skills/browser", settings = false }, "skills/greeting"]
```

Settings hide the switch for `skills/browser` and ignore its saved value. The skill follows the
[extension setting](skills.md#control-availability): Off removes it, while Auto and On keep it. The
other skill keeps its switch. Older Vis versions without `settings` support reject the table form.

## Standalone scripts

Keep a thin entry file in `.vis/extensions/` and the implementation in a separate source tree. Put
import roots and dependencies in a [PEP 723 metadata block](https://peps.python.org/pep-0723/)
before the imports:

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

Use `show_start=False` for the local status check and `show_start=True` if it waits for the
network. Like every exported tool, `status` needs a docstring and a readable
[Activity presentation](extension-api.md#activity-presentation). Vis checks metadata, copies
source, and installs dependencies before it runs the entry.

- `source_paths` names import roots, the directories that contain the packages or modules you
  import. Use `src`, not the package directory, the whole checkout, or a virtual environment.
  Relative paths start at the entry file's directory. Absolute paths also work.
- Vis merges the roots into the frozen extension directory. It rejects missing directories,
  duplicate relative file names, or a root that contains the extension directory.
- `dependencies` takes standard requirements with version pins, extras, and environment markers.
  The bundled pip installs only wheels in `~/.vis/python/packages`, shared by `py3` and other
  extensions. It does not change the project's `.venv`.
- Set the index with [`python.index_url` in `vis.yml`](configuration.md#python-package-index).
  Normal pip authentication and certificate settings apply. A missing wheel or failed install
  blocks the entry. Vis does not fall back to source builds.
- `requires-python` checks the embedded interpreter. Vis does not download another Python.
- `/reload` takes new source snapshots and resolves dependencies for changed or failed extensions.
  `/reload --all` does this for every extension. An unchanged scan does neither.

Both embedded workers import the shared dependencies. A tool call does not install them again. To
rebuild workers after dependency changes, run `/reload`. For calls already in progress, read
[Reload after changes](extension-development.md#reload-after-changes).

## See also

- To test the implementation and registration, read [Extension design](extension-design.md).
- To prepare a uv checkout by hand, read
  [Using an existing Python project](extension-development.md).
- To fix load errors, imports, and stale tools, read
  [Extension troubleshooting](extension-troubleshooting.md).
