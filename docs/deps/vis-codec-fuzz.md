# vis-codec-fuzz dependencies

`vis-codec-fuzz` is the isolated fuzz pilot for `vis-codec`. It is its own workspace under `fuzz/` and stays out of the product build. See `fuzz/README.md`.

| Name | Reason | Size cost |
| --- | --- | --- |
| `libfuzzer-sys` | libFuzzer engine and `fuzz_target!` macro for the six codec targets | Not in the product. Each instrumented target binary is 25 MB, `fuzz/target` is 357 MB after a build |
| `arbitrary` | Required by `libfuzzer-sys`. No target uses it | Compiled, unused |
| `cc` | Builds the libFuzzer C++ sources. Needs a C++ compiler on the build machine. Already in the root lock | Build time only |
| `vis-codec` | Code under test | Path dependency, no copy |

## Licenses

`libfuzzer-sys` 0.4.13 declares `(MIT OR Apache-2.0) AND NCSA`. `NCSA` is not on the `deny.toml` allow list. The vendored libFuzzer sources carry `Apache-2.0 WITH LLVM-exception` headers. The other 34 packages in `fuzz/Cargo.lock` use licenses on the allow list. This is a comparison of license expressions by hand; `cargo deny` was not run on this workspace.

The owner approved a scoped exception for the NCSA in `libfuzzer-sys` 0.4.13 only: development, tests and CI. Test binaries only; no product linkage, no redistribution of test binaries. Preserve the Apache-2.0, LLVM exception and NCSA notices. Upgrades require fresh approval. `deny.toml` is unchanged.
