# Extension troubleshooting

Run `vis-agent doctor` from your project directory to see what loaded or failed. For Vis itself, see
[Reporting a bug](reporting-bugs.md).

## Tool missing or not chosen

1. Run `vis-agent extension list` in the project. Check the
   [entry location](extension-packages.md#where-extensions-load).
2. Run `/reload`. On the next turn, search with `apropos(r"^greet\.")`. `@ext.tool(name=...)` sets the
   public name. `Extension.alias` adds no prefix.
3. Check `is_hidden` and `activation`. Register executable code with `@ext.tool`. Prompts and skills supply
   instructions.
4. If Vis skips a visible tool, name it in your request and read `doc(name)`. Improve the first sentence and
   [prompt](extension-api.md#prompts-and-discovery). Keep one schema and signature.

## Old code or documentation after an edit

Run `/reload`, read the report, and call the tool next turn. If reload fails, Vis marks the last working
code, contracts, docs, and bundled skills **stale**. The report stays in the transcript. It,
`vis-agent doctor`, and the agent's context show the files, error, and loaded and requested fingerprints.
Core tools and other extensions keep working. Fix the file or config and retry `/reload`. The agent sees the
error until recovery. After a successful reload, the next turn uses the fix and clears the warning without a
restart.

| Still seeing old code or docs? | What to do |
| --- | --- |
| Ordinary wheel | Rebuild and install it. |
| Editable source or `source_paths` | Run `/reload`. |
| Moved checkout or changed dependencies | [Prepare the environment again](extension-development.md#prepare-the-project-environment). |
| Call in progress | Wait for the next turn. Current calls can finish with old imports. |
| `doc("extending")` differs from the website | Check your Vis version. Built-in guides ship with Vis. Markdown edits, site changes, and `/reload` leave them as shipped. |

## Already registered

Keep one `Extension` per entry module for `errors.AmbiguousExtension`. For `errors.ExtensionNotFound`, add
one or check the `vis.extensions` entry point.

Keep entry imports out of the implementation. If `demo.py` imports a package called `demo`, rename the entry
to `demo_tools.py`.

## Imports or dependency preparation fail

| Symptom | Fix |
| --- | --- |
| Circular import or partially initialized module | Give the entry and imported package different names. |
| Discovered loose file can't import a dependency | Put helpers beside the entry. Use an [extension package](extension-packages.md#package-manifest) for third-party dependencies. |
| Missing package | Check the build backend, dependency mode, and `package.__file__`. Vis uses the environment uv selects for the project extension. |
| Missing or stale uv environment | Read the uv error. Fix the dependency or lockfile, then open the project or run `/reload`. |
| Automatic preparation fails | Check the uv phase and error. Reinstall the runtime if bundled uv is missing. |
| PEP 723 dependency has no wheel | Pick a dependency with a wheel. This mode installs wheels only. |
| Import works in the project environment but fails in Vis | Point `tool.vis.project` at that project, check interpreter compatibility, and run `/reload`. |
| Import works in the extension but fails in the sandbox | The extension uses its project environment. Extension dependencies are not added to the sandbox. Installing packages grants no [filesystem access](jail.md#filesystem-access). |

[Pick one layout](extension-packages.md#choose-a-layout) per entry. Use a package manifest, script
dependencies, or `tool.vis.project`. Prepare a manually managed uv project before reloading or importing it.

## Default hidden or type incomplete

| Symptom | Fix |
| --- | --- |
| `parameter=...` in `doc()` | It's optional. Omit it to use the real default. `Ellipsis` passes a value. |
| Missing default explanation | Explain omission in the docstring or `Annotated` description for each public default. |
| String like `'Results'` in `__annotations__` or `NameError` from `get_type_hints()` | Read fields in `.contract` or pass `localns` to `get_type_hints()`. |
| `Name (unresolved)` | Put result classes at module scope. Add `from __future__ import annotations` to each helper or package module that defines tools. Check decorator metadata. |
| `Name (opaque)` | Use an annotated dataclass if callers need fields. |
| Missing docstring or invalid public name | Fix the callable the declaration rejects. The error names it. |

Vis resolves types without evaluating expressions. See [Tool contracts](extension-api.md#tool-contracts) for
cross-module decorators and deferred annotations in Python 3.14.

## Package skill missing

Check for `SKILL.md` at the declared package path.
[Load the fix](extension-packages.md#load-edits-to-a-local-package), then use `apropos("vis-greeter/")`. A
[local skill](skills.md#where-vis-looks) with the same qualified name wins. See
[bundled skill rules](extension-packages.md#bundled-skills).

## Registration works but the call fails

Read `doc(name)`. Call the tool in a session to test dependencies and native libraries in the trusted
worker. Check the error and [access rules](extension-api.md#filesystem-and-processes).

Open [forms](human-input.md) and [live views](live-views.md) from a calling session. Registration and
passive provider callbacks lack one. Test success, cancellation, and an unavailable UI.

## Live-view updates

| Symptom | Fix |
| --- | --- |
| Old status detail | Pass `detail=""` to `.set(...)`. Omission keeps the old detail. |
| Layout raises `ValueError` for missing children | Add the container with its first child. |
| New node appears beside its container | Set `after` in `view.add(node, after=...)` to the preceding sibling's ID. A container ID puts the node beside the container. |

[Status updates](live-views.md#nodes) · [Dynamic layouts](live-views.md#layout-and-text)
