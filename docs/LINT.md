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
`unreachable_pub`, `unused_qualifications` and the lints for generated code (below).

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

### Lints for generated code

Generated code (by a person or an AI tool) often has the same defects: long functions,
deep nesting, flags in place of types, copies of match arms and defensive branches for
states that cannot occur. The ratchet also counts these lints. A count can only go down.

| Lint | Finds | Use instead |
| --- | --- | --- |
| `too_many_lines` | A function over 60 lines (`clippy.toml`) | Small functions |
| `cognitive_complexity` | A function over complexity 15 (`clippy.toml`) | Early return, a table, a type |
| `excessive_nesting` | A block nested over 4 levels (`clippy.toml`) | `let ... else`, early return |
| `struct_excessive_bools` | A struct with over 2 `bool` fields (`clippy.toml`) | An enum of the valid states |
| `option_option` | `Option<Option<T>>` | An enum with named states |
| `wildcard_enum_match_arm`, `match_wildcard_for_single_variants` | `_` on an enum | Name each variant |
| `match_same_arms` | Copies of a match arm | One arm with `\|` |
| `unnecessary_wraps` | A `Result` or `Option` that is always `Ok` or `Some` | The plain value |
| `needless_pass_by_value` | An owned argument that is only read | A reference |
| `trivially_copy_pass_by_ref` | A reference to a small `Copy` value | The value |
| `unused_self` | A method that does not use `self` | A function |
| `manual_let_else`, `single_match_else`, `option_if_let_else`, `if_not_else`, `needless_continue`, `useless_let_if_seq`, `bool_to_int_with_if` | Branches that a shorter form replaces | The form in the lint text |
| `redundant_clone`, `items_after_statements` | Copies and items in the middle of a body | Remove them, move the item up |
| `allow_attributes`, `allow_attributes_without_reason` | `#[allow]`, which stays after the cause goes | `#[expect(lint, reason = "...")]` |

`excessive_nesting` has `allow` in `Cargo.toml`: Clippy enables it for each crate when
its threshold is set, and the ratchet counts it with `-W`.

Sources: the Clippy lint list, and the rules of AI code linters such as `pedant`
(nesting depth, nested `if` and `match`, `else` chains, silenced warnings).

Test code can use `unwrap`, `expect`, `panic!` and indexing (`clippy.toml`). The ratchet
does not count tests.

We do not use these lints: `unreadable_literal`, `module_name_repetitions`,
`missing_errors_doc`, `must_use_candidate` (style only) and `future_not_send` (the core
is single-threaded by design).

## Complexity

`cargo run -p xtask -- complexity` counts code lines and branches per crate in non-test
code. `tools/complexity.json` keeps the counts. A count can go down but not up.

- A code line is not blank, not only a comment and not in test code.
- A branch is `if`, a plain `else`, a `match` arm, `?`, `let ... else`, `while`, `for`,
  `loop`, `&&` or `||`. Code in a macro call is not parsed.
- Test code is an item with `#[test]` or a `cfg` that names `test`, the file of such a
  module, and the `tests`, `benches` and `examples` directories.

```sh
cargo run -p xtask -- complexity           # fails when a count goes up
cargo run -p xtask -- complexity --lower   # writes the lower counts
cargo run -p xtask -- complexity --json    # prints the counts
```

The counts do not depend on the OS. When a needed feature adds code, raise the row of
the crate in `tools/complexity.json` in the same commit and give the reason in the commit
body. First remove code that the feature makes unnecessary.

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
