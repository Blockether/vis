# Choosing a session interpreter

The gateway reads installed packages at startup. When it prepares a new session,
the runtime checks the system interpreter in an isolated process. It verifies
the implementation, version, paths and ABI. A project cannot choose the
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

1. Run `tools/release/test-release` with a cold and warm cache. Verify the SDK files and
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
  zeroes. Test module, expression and interactive parsing as well as annotations.
- Imports could return a stale module, skip children in `__all__`, or lose
  decorator metadata. Module listing must not run lazy imports. Test package
  dependencies and read-only resources on disk; archives are not covered.

## Session regression checklist

- Run the same MCP blocks on both engines. Check top-level `async with`,
  `async for`, awaited comprehensions and `sleep(result=...)`. A comprehension
  must return values, not a generator. Print 2,049 nulls without losing output.
- Check eager `gather`, repeated awaits, cancellation during child cleanup and
  stream closure during startup. A stopped process must not spin while it waits.
- Test signed and escaped annotation literals, adjacent strings, field metadata,
  `vars`, and dispatch to in-place and reflected matrix operators. Check syntax errors and source locations.
  Check string annotations in `__main__` separately.
- Check Unix thread shutdown and changes to `daemon` after start. Compare
  environment reads in fresh sessions. Run `subprocess` through the gateway, never a local shell backend.
  Use `env=None` to inherit the gateway base environment. An explicit mapping
  replaces it, so `env={}` requests an empty environment. Jail filters still
  apply. The gateway does not run guest callbacks before launch or pass through
  arbitrary file descriptors. Signal zero must not stop a task. On POSIX,
  request `start_new_session=True` for a new session, not a detached task.
  Confirm that the child reports `os.getsid(0) == os.getpid()` over MCP.
- Build the default upstream profile and the Vis package separately. The Vis
  package enables `MICROPY_VIS_PROFILE` for both compiler and runtime. Compare
  generated AST cases with CPython 3.12 using `tools/vis-ast.py --locations
  --roundtrip` and the staged executable. Check invalid syntax separately.
- Round-trip aliases of lists, dictionaries and sets, including cycles between
  lists and dictionaries. Check omissions for function attributes. Test repeated arguments in
  a browser worker separately: copying arguments is not shared memory.
- On Windows, run the resource tests on both architectures. Compare timings
  for large annotations at 512 and 1,024 entries before claiming a speedup.
