# vis-config dependencies

| Dependency | Use | Size cost |
| --- | --- | --- |
| `vis-codec` | Ordered settings revisions and secret HMAC | Already linked |
| `serde`, `serde_json` | Contract values and typed provider data | Already linked |
| `vis-contract` | Types of the sandbox config, MCP servers and settings rows | Already linked |
| `yaml-rust2` (no default features) | YAML. `yaml.rs` keeps `yaml-rust` 0.4.5 scalar rules and the last value for duplicate keys. Version 0.4.5 is unmaintained (RUSTSEC-2024-0320). | +112 `vis-micro` bytes on macOS arm64 over `yaml-rust` 0.4.5 |
| `vis-testkit` | Offline contract checks | None in release |

Settings patterns and environment scanning use direct matchers. `vis-policy` uses `regex-lite` for path and network globs. `vis-config` has no regex dependency. The measured `vis-gateway-server` graph excluded full `regex`.

The native settings adapter checks writes with `vis_guest::jail` path helpers and `vis-policy`, without launching a jail. The tools join also uses both crates. Sound preview uses `std::process::Child` and Tokio's timer without the `process` feature.

## Size measurements

Apple Silicon macOS, workspace release profile.

| Build | `vis-micro` |
| --- | ---: |
| Original base `75b529a` | 2,528,048 |
| Original settings branch | 3,772,016 |
| Rebase base `3b80491` | 2,746,896 |
| Settings after size work | 2,947,136 |
| Change from rebase base | +200,240 |

| Generated data | Raw bytes | Gzip bytes |
| --- | ---: | ---: |
| Reachable contract validation rules | 20,056 | 3,724 |
| Built-in declarations | 9,270 | 2,092 |

The release embeds the projection rather than the full contract schemas.

| Separate stdin/stdout probe | Bytes |
| --- | ---: |
| Baseline | 285,984 |
| `yaml-rust` | 369,248 |
| `serde_yaml` 0.9.34 | 435,712 |
| Compile one regex and replace text | 752,592 (+466,608) |
