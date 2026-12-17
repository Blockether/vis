# Choosing a session interpreter

The gateway reads installed packages at startup. When it prepares a new session,
it checks the system interpreter in an isolated process. `vis-python-runtime`
checks the implementation, version, paths and ABI. A project cannot choose the
executable. An invalid machine override fails instead of selecting another engine.

## Automatic fallback

The portable session package ships on macOS arm64, Linux x64 and arm64, and
Windows x64 and arm64. If the default system interpreter is unavailable, the gateway
selects the installed portable package for new sessions without extensions.
No setting is needed. The response and stored session keep the selected `runtime_id`.
A launch error never triggers a retry. Existing sessions never switch engines.

An explicit `runtime_id`, client extensions, or named extensions prevent fallback.
When `extensions` is omitted, the enabled extension directories must be empty or
absent. Pass `extensions: []` to skip discovery. To disable fallback on a machine,
set `runtime_settings.<system package ID>.fallback` to `false` in `config.yml`.

The portable package is experimental. Use trusted blocks only. On Unix, extensions
can opt into the portable runtime. Both Unix workers get the same SDK source and
contract data. The portable engine can use local pure-language modules, not
native dependencies. A shared SDK does not guarantee every host capability.
Windows packages provide sessions only. Both engines can exchange supported data,
`math` and `json` imports, and simple arithmetic helpers declared in separate blocks.
A worker with live guest threads is retired. Keep the launcher jail enabled.

For exact IDs, build steps, limits and the compatibility checklist, see
`examples/vis/requirements.md` in the portable runtime repository at the pinned commit.
The core runtime and its SDK live in `crates/gateway/vis-python-runtime`.

## Validation plan

1. Run `bin/test-release` with a cold and warm cache. Verify the SDK files and
   schemas match in both packages. Reject a second SDK in the portable worker.
2. Run `staged_sdk_greeter_in_jail` for each installed package. Compare the complete
   record, including its type and attributes. Do not unwrap it before comparison.
   Check fallback and checkpoint restore separately.
3. Compare 1, 2 and 4 MiB collection thresholds on the same ARM64 Linux host.
   Run `bench/compare.py` in the core runtime twice in reverse order. Record
   startup, p50, p95, p99 and the process high-water mark over 25,000 blocks.
   Check gateway latency separately with `tools/testenv/cold_session.py`.
4. Exercise forced worker restarts in Chromium, Firefox and WebKit. Restore
   only acknowledged blocks. On Windows, stress thread creation during GC.
5. Run `tools/testenv/test_runtime_mcp.py` with the staged runtime store
   and jail resources. It starts the gateway and a stdio MCP server per engine.
   Verify the tool result, not just the process output.

## Display and import regressions

- A mapping subclass could expose masked fields in logs. Display must respect
  inherited `__repr__`; JSON must encode the data, including nulls, not the
  display text. A masked representation does not redact the data itself.
- Copying a record as a dictionary treated field names as pairs. Check both
  two-character keys and nested JSON round trips.
- Debug strings used `str` and skipped user formatters. Session output missed
  direct stdout writes and built-in print calls. Cover these through MCP.
- Annotation parsing lost signed literals and accepted keywords and leading
  zeroes. This parser targets annotations, not arbitrary source files.
- Imports could return a stale module, skip children in `__all__`, or lose
  decorator metadata. Module listing must not run lazy imports. Test package
  dependencies and read-only resources on disk; archives are not covered.
