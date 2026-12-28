# vis-lang-rust

Rust tools under `rs`. Each REPL uses a separate compiler driver. Cargo and rustfmt run in the project.

The tools run in the gateway, on a thread of their session. Cargo and the REPL driver run as shells in the session jail. No extension install is needed.

## Toolchain

Cargo downloads crates itself, so the tools have no install step for them. When rustup
refuses a run because a toolchain or a component is missing, the tool installs it once,
runs again and says so. A good run starts no extra process. The setting `install_rust_toolchains`
turns this off. rustup cannot add to a linked toolchain, and a jailed session cannot write
to the folder of rustup. The error then names what is missing, and the command if there is one.

## Test scope

For `rs.check`, `rs.build` and `rs.run_tests`, set `platform` to a Rust target
triple such as `aarch64-apple-darwin`. Omit it to use Cargo's configured platform.

For a single test target, use one of the `test_paths` from `rs.workspace()`. The list
is relative to the workspace root. Pass paths relative to `cwd` when setting it.

```python
await rs.run_tests(cwd="crates/gateway/vis-gateway-server", paths="src/lib.rs", keyword="session")
await rs.run_tests(cwd="crates/gateway/vis-gateway-server", paths="tests/start.rs")
```

A path must name a test target root. All roots in one call must belong to one
package. Cargo checks any required features. A keyword alone filters test names
after Cargo builds the targets. Builds and tests use the project's target
directory, and Cargo lets one of them build at a time across sessions. Checks use
`checks` inside that directory, so they do not wait for a build or a test run.

## Coverage

`rs.run_tests(coverage=True)` measures the lines of the tested packages. The code is in
`src/coverage.rs`. A small wrapper adds `-C instrument-coverage` to the packages of the workspace
only, so Cargo builds no dependency again. The programs go to `coverage` inside the target
directory. The tools need the rustup component `llvm-tools` and install it once. Without it the
tests run, and the result says why there is no coverage.

The numbers are those of `cargo llvm-cov`, but doctests count too. Stable Rust measures no branches.

## REPL

The driver builds REPL dependencies in its own scratch directory. A second
session can compile the same dependency again. Reuse a live session to keep
bindings and loaded crates. To discard them and load edited code, call
`await rs.repl_refresh(restart=True)`.
