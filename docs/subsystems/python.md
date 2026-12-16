# Python session requirements

Goal: start a Python session on a clean machine without installing Python or downloading a runtime.
This is the acceptance plan, not a list of shipped features.

## Prototype and known gaps

The [fork](https://github.com/Blockether/micropython/tree/3a018266be8cbf284d4e476e309a166e054ee0cf)
contains the Unix standard and WebAssembly PyScript changes, `examples/vis` host bindings
and `tools/vis-check.mjs`. Build both ports, then run the check from the fork root:

```sh
node tools/vis-check.mjs ports/unix/build-standard/micropython ports/webassembly/build-pyscript/micropython.mjs
```

Against `vis-python-runtime` commit `b4f2ea313c35c9224547609d5ff3f7909ed9df8b`, both ports compiled
all 131 Python sources under `resources/vis-python`, `package/session` and `sdk/src`. Both import
`blockether.vis`, but loading `Extension` still needs `ast`. The unchanged `vis-greeter` example
runs on Unix and WebAssembly through a separate adapter, not the SDK.

The fork's [Unix session package](https://github.com/Blockether/micropython/tree/3a018266be8cbf284d4e476e309a166e054ee0cf/examples/vis)
passed all three gateway `session_peer::tests::jailed` tests on macOS. They exercise context and
grant changes, parallel calls, cancellation, JSON checkpoint restore and deadlines. A synchronous
CPU loop can be interrupted without losing globals. A blocking native call costs the worker.

Use trusted test blocks only. The peer captures bound `print` calls, not arbitrary writes. It does
not isolate guest tasks or threads. A CPU loop after `await` can still cost the worker. Checkpoints
do not transfer to CPython. Vis does not bundle this package or select it automatically.

The WebAssembly build has no Python worker threads. `asyncio.to_thread` raises
`NotImplementedError` there. Regex capture names are ASCII. Patterns do not cover complex
literals or every user-defined sequence or mapping. Ordinary dictionary entries retain
MicroPython's value-before-key evaluation order.

## Selection and packaging

- Put Python host integration in `crates/gateway/vis-python`. Keep one tool and one session contract.
  The proposed move of the Python package and SDK into this workspace requires changing the
  runtime ownership rule first. Preserve the SDK distribution, license, local work, tests and
  release inputs. Do not retire the external package until consumers have switched.
- At gateway startup probe trusted system interpreters outside the project. Prefer CPython 3.12
  or newer. An explicit absolute machine setting wins. Reject a bad override, never silently
  replace it. Do not use project configuration to choose an executable outside the jail.
- Without a suitable interpreter use a bundled, pinned build of
  [Blockether/MicroPython](https://github.com/Blockether/micropython) for new sessions.
  Never switch engines in a live session. Report backend, version and missing capabilities.
- Target macOS, Linux (including small containers), Windows and browser workers, not boards.
  Track compressed and installed size, heap, cold start and tool latency. Aim for 2–5 MB or less
  for the portable engine; do not trade correctness for size.

## Same Python code on both engines

- Run top-level `await` in native and WebAssembly blocks. Keep globals, imports and helpers across
  blocks, including assignments before an exception. Keep stdout and stderr separate and bounded.
- Check `match`/`case` with guards, captures and nested patterns, mixed `{**a, **b}` with ordered
  evaluation and last value winning, comprehensions, dict union, assignment expressions and f-strings.
- Check `asyncio.gather`, real `asyncio.to_thread` with arguments, results and exceptions, Unicode
  `json.dumps` with both `ensure_ascii` values, round trips and named regex captures. A synchronous
  call on the event loop does not count as a worker thread.
- Exercise the actual APIs used by sessions and extensions, not just imports: `pathlib`, `inspect`,
  `base64`, `functools`, `types`, `weakref`, `shlex`, `dataclasses`, `typing`, `contextlib`,
  `traceback`, `linecache`, `ast`, `importlib`, `os`, `collections`, `struct`, `hashlib`,
  `threading`, `subprocess`, `tomllib` and `contextvars`. Respect the host's grants throughout.

## Host boundaries

- Keep native code in confined workers. In browsers use a worker and an async host bridge. Keep
  sockets, clocks, files, tasks and process control behind gateway ports. A Node smoke test does
  not prove browser support. A working interpreter does not imply the native server builds for WASM.
- Bind the current tool set and `ctx` atomically. Check revisions, arguments and grants on every call.
  Test parallel tool calls, ordered results with errors in their own slots, nested callbacks,
  cancellation acknowledgements, CPU loops, deadlines, memory limits, denied access and restart.
  Never reuse a worker with live calls after an interrupt.
- Preserve checkpoint data, standard imports and eligible helpers. Test restore on fresh workers in
  both directions. Report omissions and reject incompatible state before losing definitions.
- Select extension hosts independently. Keep discovery, permissions, locked dependencies, callbacks,
  UI and tools working with Python and Rust extensions. Test the actual SDK, including Pydantic,
  HTTPX and schema validation. Route CPython-only dependencies to a capable host or report the
  missing capability explicitly. Never silently omit an extension or relax the jail.

## Cutover gates

Run existing session and extension suites, simple and dependency-backed extensions, and a clean
no-Python launch on every target. Compare sanitized historical blocks and multi-agent tasks on both
backends, including small local models. Record first-pass success, retries, total tokens and time.
Check syntax, imports, execution and protocol behavior separately. Require no lost capabilities
before enabling automatic fallback. Keep the system interpreter path working throughout.
