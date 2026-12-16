# Choosing a session interpreter

The gateway reads installed packages at startup. When it prepares a new session,
it checks the system interpreter in an isolated process. `vis-interpreter-probe`
checks the implementation, version, paths and ABI. A project cannot choose the
executable. An invalid machine override fails instead of selecting another engine.

## Automatic fallback

The portable session package ships on macOS arm64, Linux x64 and arm64, and
Windows x64. If the default system interpreter is unavailable, the gateway
selects the installed portable package for new sessions without extensions.
No setting is needed. The response and stored session keep the selected `runtime_id`.
A launch error never triggers a retry. Existing sessions never switch engines.

An explicit `runtime_id`, client extensions, or named extensions prevent fallback.
When `extensions` is omitted, the enabled extension directories must be empty or
absent. Pass `extensions: []` to skip discovery. To disable fallback on a machine,
set `runtime_settings.<system package ID>.fallback` to `false` in `config.yml`.

The portable package is experimental and does not host extensions. Use trusted
blocks only. Both engines can exchange a subset of data-only checkpoints, not
imports or helper definitions. A worker with live guest threads is retired.

For exact IDs, build steps, limits and the compatibility checklist, see
`examples/vis/requirements.md` in the portable runtime repository at the pinned commit.
The runtime owns this checklist and the SDK stays in its own repository.
