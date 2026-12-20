# vis-lang-rust

Rust tools under `rs`. Each REPL uses a separate compiler driver. Cargo and rustfmt run in the project.

The gateway runs this worker in the native package jail. No extension install is needed.

## Test scope

Use `rs.affected()` to preview the packages for `rs.run_tests(affected=True)`.
An incomplete snapshot, shared input or missing dependency graph can select the
whole workspace. Check `workspace` and `reason` before a large run.

For a single target, use one of the `test_paths` from `rs.workspace()`. The list
is relative to the workspace root. Pass paths relative to `cwd` when setting it.

```python
await rs.run_tests(cwd="crates/gateway/vis-gateway-server", paths="src/lib.rs", keyword="session")
await rs.run_tests(cwd="crates/gateway/vis-gateway-server", paths="tests/start.rs")
```

A path must name a test target root. All roots in one call must belong to one
package. Cargo checks any required features. A keyword alone filters test names
after Cargo builds the targets. Checks, builds and tests use the project's
target directory. Cargo controls access to the build files across sessions.

The workspace may set `cargo-source-graph = true` under `[workspace.metadata.vis]`
only when all cross-package reads of Rust files in `src`, `tests`, `examples` and
`benches` follow Cargo dependency edges. This includes reads by macros and build
scripts. Remove the setting if adding an input outside those edges.

All language runners return `is_passed` for the runner verdict and `freshness`
for the checkout. A stable pass verifies that run. For `changed`, assess which
edits matter. For `unknown`, the journal could not verify the whole run.
