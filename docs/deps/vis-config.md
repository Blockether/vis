# vis-config dependencies

| Dependency | Use | Size cost |
| --- | --- | --- |
| `vis-codec`, `sha2` | Ordered settings revisions and secret HMAC | Already linked in the base |
| `serde`, `serde_json` | Contract values and typed provider data | Already linked in the base |
| `yaml-rust2` (no default features) | YAML codec. `yaml-rust` 0.4.5 is unmaintained (RUSTSEC-2024-0320). `yaml.rs` keeps the results of `yaml-rust` 0.4.5: a repeated key keeps the last value, and plain scalars resolve as before | The move from `yaml-rust` 0.4.5 added 112 bytes to `vis-micro` (macOS arm64) |
| `vis-testkit` | Offline checks against the contract | None in release |

The settings validator uses direct matchers for the closed set of contract
patterns. The environment scanner is also direct. Path and network globs
in `vis-policy` use `regex-lite`; `vis-config` has no regex dependency.
The release dependency tree for `vis-gateway` at this base excludes full
`regex`.

## Size measurements

Apple Silicon macOS, workspace release profile.

| Build | `vis-micro` |
| --- | ---: |
| Original base `75b529a` | 2,528,048 |
| Original settings branch | 3,772,016 |
| Rebase base `3b80491` | 2,746,896 |
| Settings after size work | 2,947,136 |
| Change from rebase base | +200,240 |

The native increase is below 250,000 bytes.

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
