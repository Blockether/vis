# Choosing a session interpreter

The gateway reads installed packages at startup. When it prepares a new session,
it checks the system interpreter in an isolated process. `vis-interpreter-probe`
checks the implementation, version, paths and ABI. A project cannot choose the
executable. An invalid machine override fails instead of selecting another engine.

## Optional fallback

The portable session package ships on macOS arm64 and Linux x64 and arm64.
It is experimental. Use trusted blocks only. The package does not host extensions,
and its JSON checkpoints cannot replace the system engine's checkpoints.

To try it, use a fresh Vis home and the two session packages in
`contract/engine/runtimes.lock`. Read their IDs from `vis-runtime.json`.
In the machine `config.yml`, replace both placeholders:

```yaml
runtime_settings:
  <system package ID>:
    fallback: <portable package ID>
```

Start a new session with the system package as the default. Pass `extensions: []`.
Omit `runtime_id` and `client_extensions`. If the system interpreter is unavailable,
the gateway saves the portable package ID in the new session. Check `runtime_id`
in the response. A launch error never triggers a retry on another engine.
Existing sessions keep their saved IDs.

For exact IDs, build steps, limits and the compatibility checklist, see
`examples/vis/requirements.md` in the portable runtime repository at the pinned commit.
The runtime owns this checklist and the SDK stays in its own repository.
