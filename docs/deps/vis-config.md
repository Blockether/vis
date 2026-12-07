# vis-config dependencies

| Dependency | Use | Browser boot | Size cost |
| --- | --- | --- | --- |
| `vis-codec`, `sha2` | Ordered settings revisions and secret HMAC | Yes | Already linked in the base |
| `serde`, `serde_json` | Contract values and typed provider data | Yes | Already linked in the base |
| `yaml-rust2` (no default features) | Native YAML codec and optional browser configuration asset. `yaml-rust` 0.4.5 is unmaintained (RUSTSEC-2024-0320). `yaml.rs` keeps the results of `yaml-rust` 0.4.5: a repeated key keeps the last value, and plain scalars resolve as before | No | The move from `yaml-rust` 0.4.5 added 112 bytes to `vis-micro` (macOS arm64) |
| `vis-testkit` | Offline checks against the contract | Tests only | None in release |

The settings validator uses direct matchers for the closed set of contract
patterns. The environment scanner is also direct. Path and network globs
in `vis-policy` use `regex-lite`; `vis-config` has no regex dependency.
The release dependency trees for `vis-wasm` and `vis-gateway` at this base
exclude full `regex`. The separate `vis-tools` WASM check still builds it.
Browser boot does not include the native YAML codec. See [Configuration and
settings](../CONFIG.md) for the browser file host interface.

## Size measurements

Apple Silicon macOS, workspace release profile. The raw linker output and the
WASM packaged by `wasm-bindgen` 0.2.130 are different artifacts.
The boot column includes the gzip size of the WASM, JavaScript and HTML as
measured by `node web/sizes.mjs`.

| Build | `vis-micro` | Linker WASM | Packaged WASM | Boot gzip |
| --- | ---: | ---: | ---: | ---: |
| Original base `75b529a` | 2,528,048 | 1,226,945 | 781,379 | 379,800 |
| Original settings branch | 3,772,016 | 2,278,727 | — | — |
| Rebase base `3b80491` | 2,746,896 | 1,261,890 | 813,505 | 388,177 |
| Settings after size work | 2,947,136 | 1,449,274 | 982,594 | 453,170 |
| Change from rebase base | +200,240 | +187,384 | +169,089 | +64,993 |

The native increase is below 250,000 bytes. The browser boots below
524,288 gzip bytes. Packaged WASM is 19,089 bytes above the 150,000-byte
increase target.

The following earlier probe used the browser boundary before the CLI and tools
commits in the rebase base. Each row changes the preceding build. Deltas apply to the linker output,
not the packaged WASM; the release linker can share code across dependencies.

| Change | Linker WASM | Change in bytes |
| --- | ---: | ---: |
| Settings before size work | 2,829,110 | — |
| Direct patterns and reachable schema data only | 1,547,261 | −1,281,849 |
| Pack generated schema and built-in settings | 1,534,857 | −12,404 |
| Use native YAML and box shared futures | 1,450,859 | −83,998 |
| Read packed settings and providers through JSON values | 1,414,033 | −36,826 |

The generated schema retains only reachable validation rules from the contract.
It is 20,056 bytes before gzip and 3,724 bytes after. Built-in declarations
are 9,270 bytes before gzip and 2,092 bytes after. The full contract schemas
stay out of the config release.

In separate native probes, release programs read from stdin and wrote to stdout.
The baseline was 285,984 bytes, `yaml-rust` was 369,248, and `serde_yaml` 0.9.34
was 435,712. These numbers are from before the move to `yaml-rust2`. A separate probe compiled one regular expression and replaced text
(752,592 bytes, +466,608). Do not add these deltas to the release sizes.

The native settings adapter uses `vis-jail-native` path helpers and `vis-policy`
to check settings before it writes them. The adapter does not launch a jail.
The tools join also needs both crates. Sound preview uses `std::process::Child`
and the existing Tokio timer, not the Tokio `process` feature.
