# Static checks

The release profile uses `panic = "abort"`. A panic in the gateway stops the daemon and
each session. These checks find panics and other defects before a release.

## Lints

`[workspace.lints]` in `Cargo.toml` denies each strict lint that has no finding today.
This includes many pedantic, nursery and restriction lints of Clippy, for example
`todo`, `unimplemented`, `dbg_macro`, `get_unwrap`, `mem_forget` and `large_futures`.

Some strict lints still have findings. `tools/lint-ratchet.json` keeps their count per
OS, lint and crate, in non-test code. The lints are in `LINTS` in
`crates/xtask/src/lint_ratchet.rs`: `unwrap_used`, `expect_used`, `panic`, `unreachable`,
`indexing_slicing`, `string_slice`, `arithmetic_side_effects`, `as_conversions`, the
`cast_*` lints, `print_stdout`, `print_stderr`, `exit`, the unsafe documentation lints,
`unreachable_pub` and `unused_qualifications`.

```sh
cargo run -p xtask -- lint-ratchet           # fails when a count goes up
cargo run -p xtask -- lint-ratchet --lower   # writes the lower counts for this OS
```

The ratchet runs Clippy for the workspace and for `vis-gateway --features full`, in
`target/lint-ratchet`. When a count goes down, the command tells you to lower the
baseline. Lower it in the same commit. When a lint has no finding on each OS, move it
to `deny` in `Cargo.toml` and remove it from `LINTS`.

Code under `cfg(target_os)` differs, so each OS has its own counts: `macos`, `linux` and
`windows`. CI checks `linux`. `bin/check` checks `windows` with its Windows cross check
(`x86_64-pc-windows-gnullvm`). To write other counts on macOS, use a cross C compiler
(for example `zig cc` through `CC_x86_64_unknown_linux_gnu`) and `--target <triple>`.

A denied lint must pass for each target that `bin/check` lints: the host, wasm32 and
Windows (`--all-features`). An intentional exception uses
`#[expect(clippy::<lint>, reason = "...")]` at the site.

`indexing_slicing` with a string literal key (`value["id"]`) is counted as
`clippy::indexing_slicing_keyed`. On a JSON value such a read gives null and cannot
panic; an assignment panics only when the value is not a map. Positional indexing and
slices stay under `clippy::indexing_slicing`.

Test code can use `unwrap`, `expect`, `panic!` and indexing (`clippy.toml`). The ratchet
does not count tests.

We do not use these lints: `unreadable_literal`, `module_name_repetitions`,
`missing_errors_doc`, `must_use_candidate` (style only) and `future_not_send` (the core
is single-threaded by design).

## Structural rules

`ast-grep` finds code shapes that Clippy does not know: copies of a shared helper, and
patterns that a shared type replaces. `sgconfig.yml` points to the rules in
`tools/ast-grep/rules/`. Each rule has a test in `tools/ast-grep/tests/` with code that
must match and code that must not match.

```sh
ast-grep test --skip-snapshot-tests   # each rule matches its examples
ast-grep scan                         # fails on a finding
```

The CI `check` job installs ast-grep and runs both commands. `bin/check` runs them when
`ast-grep` is on `PATH` (`brew install ast-grep` or `npm install -g @ast-grep/cli`).

Each rule has zero findings. A rule that cannot have zero findings yet is not added: the
Clippy ratchet already counts `unwrap`, `expect`, `panic` and `exit`. When a rule has a
correct exception, put the file in the `ignores` list of the rule and give the reason in
its `note`.

| Rule | Use instead |
| --- | --- |
| `uuid-shape-inline` | `vis_codec::id::is_uuid` |
| `turn-not-found-inline` | `ApiError::turn_not_found` |
| `queue-error-wire` | `QueueError::api_error` |
| `header-lookup-inline` | `vis_providers::ports::header` |
| `gateway-wall-clock-inline` | `crate::server::wall_ms` in vis-gateway |
| `shared-get-mut-panic` | Build the value, then share it (`ModelDriverBuilder`) |

## Dependencies

- `cargo deny check` (`deny.toml`): advisories, licenses, bans and sources. The license
  list lets us ship under Apache-2.0. Duplicate versions are warnings. Each ignored
  advisory has a reason. The inference libraries (ONNX Runtime: MIT, Sherpa-ONNX:
  Apache-2.0) load at run time; they are not crates, so cargo deny does not see them.
- `cargo shear`: unused dependencies. `[package.metadata.cargo-shear]` lists the
  dependencies that only a feature or an example uses.
- `cargo hack check --each-feature` for `vis-gateway` and `vis-wasm`: each feature
  builds alone.

CI runs these in the `deps` job. `bin/check` runs `cargo deny` and `cargo shear` when
they are installed.

## Miri

`vis-policy` has the only unsafe code that is pure Rust (`OsStr::from_encoded_bytes_unchecked`).
The scheduled CI job runs its tests under Miri:

```sh
cargo +nightly miri test -p vis-policy --lib
```

The other unsafe code calls C or the OS (`dlopen`, `libc`, Win32, the jail and inference
C ABIs). Miri cannot run foreign calls, so it cannot check that code.
