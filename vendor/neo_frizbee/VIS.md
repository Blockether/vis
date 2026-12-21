# Vis patch

Source is [neo_frizbee 0.13.3](https://crates.io/crates/neo_frizbee/0.13.3)
under the included MIT license. The published crate has SHA-256
`fb0dd0e69b342eaddb657120a21a56f3e887ddc505fac780cf430dbbbb3aed26`.

Only `src/matcher/algo.rs` differs under `src`. On ARM64, keep the prefilter
and two Smith-Waterman helpers out of the caller. The matcher can then share
their code across list, single and index searches. Other targets keep upstream
inlining. The manifest omits unused benchmark dependencies.

The root Cargo patch selects this copy. Its own lockfile pins the standalone
tests, including `proptest` and `rand`. These add no code to the gateway.
On upgrade, compare the source with the published crate, repeat the tests
and compare the release link map before keeping the patch.
