# Static checks

A gateway panic stops the daemon and all its sessions: the release panic hook logs it and aborts. A panic in a built-in language tool ends only that call. The release profile uses `panic = "unwind"` for this.

Local `.github/scripts/check` checks tracked files, whitespace, lint reasons and shell syntax without compiling Rust. It also runs the check scripts’ tests or the Companion typecheck when those files change.

`.github/scripts/check --workspace` runs host checks and tests. `.github/scripts/check-layout` compares manifests with `cargo metadata` using `jq`. When SDK inputs are staged, it uses the debug gateway built by the workspace tests. `.github/scripts/check --full` also builds and measures the release gateway, uses it for the SDK suite and checks Windows. A check whose tool or input is missing prints `not run: <check> (<how to get it>)`. The last line is `ALL CHECKS RAN` or `NOT RUN: <checks>`. `.github/scripts/check --strict` runs the full set and fails on `NOT RUN`. CI uses it.

## Lints

Each library and program root denies `unwrap_used`, `expect_used`, `panic`, `unreachable` and `string_slice` outside tests. Return an error, or use `get`, `let ... else` or `strip_prefix`. Copy the `#![cfg_attr(not(test), deny(...))]` attribute into a new crate. The ratchet has no baseline rows for these lints, so it fails on a crate without the attribute. The contract generators may panic: they stop on a contract they cannot read.

`[workspace.lints]` in `Cargo.toml` denies strict lints with zero findings, including pedantic, nursery and restriction lints such as `todo`, `unimplemented`, `dbg_macro`, `get_unwrap`, `mem_forget` and `large_futures`. `disallowed_methods` (`clippy.toml`) refuses `set_var` and `remove_var`: another thread can read the environment at the same time. Give the variable to the child process.

```sh
cargo run --bin vis-lint-ratchet --           # fails when a count goes up
cargo run --bin vis-lint-ratchet -- --lower   # writes the lower counts for this OS
```

| Ratchet | Details |
| --- | --- |
| Baseline | `tools/lint-ratchet.json` keeps non-test counts by lint, crate and OS. |
| Scope | Workspace, in `target/lint-ratchet`. |
| Counted lints | `LINTS` in `crates/tools/vis-dev/src/lint_ratchet.rs` lists `unwrap_used`, `expect_used`, `panic`, `unreachable`, `indexing_slicing`, `string_slice`, `arithmetic_side_effects`, `as_conversions`, `cast_*`, `print_stdout`, `print_stderr`, `exit`, unsafe documentation lints, `unreachable_pub`, `unused_qualifications` and the generated code lints below. |
| Lower counts | Use `--lower` in the same commit when prompted. At zero on every OS, move the lint to `deny` in `Cargo.toml` and remove it from `LINTS`. The panic lints stay in `LINTS` because tests share `Cargo.toml`. |
| OS | `cfg(target_os)` gives `macos`, `linux` and `windows` separate counts. CI checks Linux. `.github/scripts/check --full` checks Windows via `x86_64-pc-windows-gnullvm`. From macOS, use `--target <triple>` and a cross C compiler such as `zig cc` via `CC_x86_64_unknown_linux_gnu`. |
| Denied lints | Pass on all `.github/scripts/check` lint targets (host and Windows with `--all-features`). For an exception, use `#[expect(clippy::<lint>, reason = "...")]` at the site. |
| Indexing | JSON string literal keys such as `value["id"]` count under `clippy::indexing_slicing_keyed`. Reads return null for missing keys or non-maps. Writes can panic on non-maps. Positions and slices count under `clippy::indexing_slicing`. |

`indexing_slicing` does not see `value["key"]` when `value` is a `&Value` or `&mut Value`.
A count of 0 does not prove that no such read is left. Read known shapes into structs.

### Lints for generated code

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
| `disallowed_macros` | `json!`: an object built by hand (`clippy.toml`) | A struct or an enum from `vis-contract` or of the module. Keep `json!` for data without a fixed shape, such as a JSON Schema |
| `redundant_clone`, `items_after_statements` | Copies and items in the middle of a body | Remove them, move the item up |
| `let_underscore_must_use` | `let _ = ...` on a `Result` or other `#[must_use]` value: a lost error | Handle or log the error; `.ok()` loses it the same way |
| `allow_attributes`, `allow_attributes_without_reason` | `#[allow]`, which stays after the cause goes | `#[expect(lint, reason = "...")]` |

```sh
.github/scripts/check-reasons   # fails on a reason that says nothing
```

Clippy takes any reason text. `.github/scripts/check-reasons` refuses one under 12 characters, a word such as `fix`, `ok`, `temp` or `wip`, and one that starts with `todo` or `fixme`. A reason names the invariant that makes the lint wrong at this site: `st_dev is i32 on macOS and u64 on Linux`, not `st_dev type`.

`Cargo.toml` sets `excessive_nesting` and `disallowed_macros` to `allow` because `clippy.toml` turns them on in each crate. The ratchet counts them with `-W`.

`clippy.toml` lets tests use `unwrap`, `expect`, `panic!` and indexing. Vis leaves out the style lints `unreadable_literal`, `module_name_repetitions`, `missing_errors_doc` and `must_use_candidate`, plus `future_not_send`, because the core runs on one thread.

## Structural rules

`sgconfig.yml` loads `tools/ast-grep/rules/`. Each rule finds code a shared type or helper can replace and has matching and nonmatching examples in `tools/ast-grep/tests/`.

```sh
ast-grep test --skip-snapshot-tests   # each rule matches its examples
ast-grep scan                         # fails on a finding
```

CI runs both commands in `check`. `.github/scripts/check --workspace` runs them when `ast-grep` is on `PATH` (`brew install ast-grep` or `npm install -g @ast-grep/cli`).

Add rules only at zero findings. Clippy already tracks `unwrap`, `expect`, `panic` and `exit`. List exceptions in the rule's `ignores` and explain them in its `note`.

`json-read-by-name` and `json-by-hand` keep known shapes in types: Rust code does not read `row["status"]` and does not write `json!({"status": ...})` or `row.insert("status", ...)`. Both rules look into the arguments of macros too. For one line that is right, write the reason in a comment and below it `// ast-grep-ignore: json-read-by-name`.

| Rule | Use instead |
| --- | --- |
| `uuid-shape-inline` | `vis_codec::id::is_uuid` |
| `turn-not-found-inline` | `ApiError::turn_not_found` |
| `queue-error-wire` | `QueueError::api_error` |
| `header-lookup-inline` | `vis_llm_providers::ports::header` |
| `gateway-wall-clock-inline` | `crate::server::wall_ms` in vis-gateway-server |
| `query-word-by-hand` | `Request::query_word`, `query_words` or `query_flag`, which answer 400 for a wrong word |
| `json-writer` | `vis_codec::json`, or `vis_codec::wire::json_len` for the length alone |
| `shared-get-mut-panic` | Build the value, then share it (`ModelDriverBuilder`) |
| `companion-loose-json`, `companion-loose-json-tsx` | The type in `wire.generated.ts`. For saved or outside data, a reader of `lib/unchecked.ts` |
| `sdk-loose-json` | The type in `_types_generated.py`. For open data, `JSONValue`, `JSONObject` or `AuthorValue` of `_wire.py`. For a node or an op, `OpenObject`; for a mapping of keyword arguments, `Keywords`; for `**options`, `Unpack` of a `TypedDict`; for the names of a module, `Namespace`. In the session worker, `GuestValue` of `session_contract.py` |

## Dependencies

CI runs these in `deps`. `.github/scripts/check --workspace` runs the first two when installed.

| Check | Scope |
| --- | --- |
| `cargo deny check` | `deny.toml` covers advisories, licenses, bans and sources. The license list supports Apache-2.0 distribution. Duplicate versions warn. Each ignored advisory needs a reason. |
| `cargo shear` | Finds unused dependencies. List feature-only and example-only uses in `[package.metadata.cargo-shear]`. |
| `cargo hack check --each-feature` | Builds each `vis-gateway-server` feature alone. |

## Miri

Scheduled CI checks the only pure Rust unsafe code, `OsStr::from_encoded_bytes_unchecked` in `vis-policy`. Miri can't run the other unsafe calls (`dlopen`, `libc`, Win32, jail and inference C ABIs).

```sh
cargo +nightly miri test -p vis-policy --lib
```
