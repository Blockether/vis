# Extension troubleshooting

`vis-agent doctor` shows which extensions loaded and where they failed. Run it from your project
directory.

## When to use

- **Your tool is missing, or Vis never chooses it.** Read [Tool missing or not
  chosen](#tool-missing-or-not-chosen).
- **An edit has no effect**, and Vis still runs old code or shows old documentation. Read [Old
  code or documentation after an edit](#old-code-or-documentation-after-an-edit).
- **Loading fails.** The extension is [already registered](#already-registered), or [imports or
  dependency preparation fail](#imports-or-dependency-preparation-fail).
- **`doc()` hides a default or shows an incomplete type.** Read [Default hidden or type
  incomplete](#default-hidden-or-type-incomplete).
- **A package skill is missing.** Read [Package skill missing](#package-skill-missing).
- **The extension registers, but a call fails.** Read [Registration works but the call
  fails](#registration-works-but-the-call-fails).
- **A live view does not update.** Read [Live-view updates](#live-view-updates).

If Vis fails and not your extension, read [Reporting a bug](reporting-bugs.md).

## Tool missing or not chosen

1. Run `vis-agent extension list` and `vis-agent doctor` in the project that needs the tool. Check
   that the entry is in a [directory Vis loads](extension-packages.md#where-extensions-load).
2. Run `/reload` and search for the public name on the next turn. For example, use
   `apropos(r"^greet\.")`. `@ext.tool(name=...)` sets the public name. `Extension.alias` does not
   prefix it. See [what `apropos()` matches](extension-api.md#prompts-and-discovery).
3. If the tool is missing, check `is_hidden` and the extension's `activation` callback. Prompts and
   skills do not run code. Register a Python tool with `@ext.tool`.
4. If the agent sees the tool but does not choose it, name it in your request and read `doc(name)`.
   Improve the first-line summary and the [short prompt](extension-api.md#prompts-and-discovery).
   Do not write a second schema for the same tool or list more signatures.

## Old code or documentation after an edit

Run `/reload` and read the result. On the next turn, ask Vis to call the tool and check the result.

If reload fails, Vis keeps the last working code, contracts, docs, and bundled skills and
marks them **stale**. The reload result, `vis-agent doctor`, and the assistant's context show the
affected files, error, and fingerprints for the loaded and requested source.

The report stays in the transcript. The agent sees the error on its next request and until
recovery. Core tools and other extensions still work. Fix the file or configuration and retry
`/reload`. On the next turn after a successful reload, Vis clears the warning and uses the new
tool. You do not need to restart Vis.

If Vis still uses old code, check how the extension imports it:

| Source or call | What to do |
| --- | --- |
| Ordinary wheel | Install the new wheel after you rebuild it |
| Editable source or declared `source_paths` | Run `/reload` |
| Moved checkout or changed dependencies | [Prepare the environment again](extension-development.md#prepare-the-project-environment) |
| Call already in progress | Wait for the next turn. The current call can finish with the old imports |

If `doc("extending")` differs from the website, check your Vis version. Built-in guides ship with
Vis. Markdown edits, website changes, and `/reload` do not update them.

## Already registered

Vis loads one `Extension` object per entry module. If you see `errors.AmbiguousExtension`, keep one
declaration. For `errors.ExtensionNotFound`, add a declaration or check the `vis.extensions` entry
point.

Do not import the entry module from the implementation. If the entry filename hides a package that
it imports, rename the entry. For example, rename `demo.py` to `demo_tools.py` if it imports
`demo`.

## Imports or dependency preparation fail

| Symptom | Check and next action |
| --- | --- |
| Circular import or partially initialized module | Rename the entry file so it does not share the imported package's name |
| A discovered loose file cannot import a dependency | Put helper files beside the entry. To install third-party dependencies, use an [extension package](extension-packages.md#package-manifest) |
| Missing package | Check the build backend, dependency mode, and `package.__file__`. Vis uses the environment uv selects for the project extension |
| Missing or stale uv environment | Read the uv error. Fix the dependency or lockfile. Opening the project or running `/reload` prepares it |
| Automatic package preparation fails | Check the uv phase and error. Vis bundles uv. Reinstall the runtime if the executable is missing |
| PEP 723 dependency has no wheel | Use a dependency with a wheel. This mode does not build from source |
| Import works in a project environment but not in Vis | Point `tool.vis.project` at that project and check interpreter compatibility. Run `/reload` |
| Import works in the extension but not in the sandbox | The extension uses its project environment, not the sandbox's shared packages. Installation does not grant [filesystem access](jail.md#filesystem-access) |

[Choose one layout](extension-packages.md#choose-a-layout). Do not combine a package manifest,
script dependencies, and `tool.vis.project` in one entry. If you manage a uv project by hand, a
reload or import alone does not prepare it.

## Default hidden or type incomplete

| What you see | Meaning and action |
| --- | --- |
| `parameter=...` in `doc()` | The parameter is optional. Omit it to use the real default, not `Ellipsis` |
| No text on what an omitted argument does | Document each public default in the docstring or `Annotated` description |
| A quoted string such as `'Results'` in `__annotations__`, or `NameError` from `get_type_hints()` | Read the fields in `.contract` or pass `localns` to `get_type_hints()` |
| `Name (unresolved)` | Put result classes at module scope. Add `from __future__ import annotations` in each helper or package module that defines tools. Check the decorator metadata |
| `Name (opaque)` | Use an annotated dataclass if callers need fields |
| Missing docstring or invalid public name | Fix the callable named in the error. The declaration rejects it |

Vis does not evaluate annotation expressions to find types. See
[Tool contracts](extension-api.md#tool-contracts) for cross-module decorators and deferred
annotations in Python 3.14.

## Package skill missing

Check for `SKILL.md` in the declared path inside the package.
[Load the package edits](extension-packages.md#load-edits-to-a-local-package) after the fix, then
search for the qualified name with `apropos("vis-greeter/")`. A
[local skill](skills.md#where-vis-looks) with that name wins. See
[which bundled skills Vis rejects](extension-packages.md#bundled-skills).

## Registration works but the call fails

Read `doc(name)` and call the tool from a session. Registration and local tests do not prove that
dependencies or native libraries work in the trusted session worker. Read the returned error and
check [filesystem and process access](extension-api.md#filesystem-and-processes).

[Forms](human-input.md) and [live views](live-views.md) need a calling session. Do not open them at
registration or from a passive provider callback. Test cancellation, an unavailable UI, and a
successful response.

## Live-view updates

| Symptom | What to do |
| --- | --- |
| A status still shows its previous detail | Pass `detail=""` to `.set(...)`. Omitting `detail` keeps its old value |
| A layout builder raises `ValueError` for missing children | Add the container when you have its first child |
| A new node appears beside a container and not inside it | Pass a child's ID to `view.add(node, after=...)`. `after` names the sibling that precedes the new node. A container ID places the new node beside that container, not inside it |

See examples of [status updates](live-views.md#nodes) and
[dynamic layouts](live-views.md#layout-and-text).

## See also

- To check load locations and dependency modes, read
  [Installing and sharing extensions](extension-packages.md).
- To set up editable imports, read [Using an existing Python project](extension-development.md).
- To check declaration and callback contracts, read [Extension API](extension-api.md).
