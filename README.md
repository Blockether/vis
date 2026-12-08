<p align="center">
  <picture>
    <source media="(prefers-color-scheme: dark)" srcset="logo.png">
    <img src="logo.png" alt="vis logo" width="240"/>
  </picture>
</p>

<div align="center">
  <h2>
    <a href="https://github.com/Blockether/vis/releases/latest"><img src="https://img.shields.io/github/v/release/Blockether/vis?color=%23007ec6&label=release" alt="Latest release"></a>
    <a href="https://github.com/Blockether/vis/blob/main/LICENSE">
      <img src="https://img.shields.io/badge/license-Apache%202.0-green" alt="License - Apache 2.0">
    </a>
    <a href="https://vis.blockether.com/"><img src="https://img.shields.io/badge/Documentation-teal" alt="Documentation"></a>
    <a href="https://vis.blockether.com/extensions/"><img src="https://img.shields.io/badge/Extension_Center-dimgray" alt="Extension Center"></a>
  </h2>
</div>

# Vis

Vis is an agent harness you adapt to your project and workflow.

<p align="center">
  <picture>
    <source media="(prefers-color-scheme: dark)" srcset=".github/assets/vis-loop-dark.png">
    <img src=".github/assets/vis-loop-light.png" width="100%" alt="The improvement loop. First, build tools for your project. Then run real tasks, measure the results, inspect the failures, and improve the tools and checks. Then run the tasks again.">
  </picture>
</p>

Compare results after each change.

The Rust gateway runs the agent. The terminal, desktop and phone clients share sessions.
The TUI, Companion and SDK connect over HTTP and server-sent events.

## Install

Vis runs on Apple silicon macOS and x64 or ARM64 Linux and Windows.
The installer checks the downloaded `vis-agent` against the release's `SHA256SUMS` and installs Vis.

```bash
curl -fsSL https://raw.githubusercontent.com/Blockether/vis/main/install.sh | sh
```

```powershell
irm https://raw.githubusercontent.com/Blockether/vis/main/install.ps1 | iex
```

| Command | Result |
| --- | --- |
| `vis-agent update` | Install the latest release |
| `vis-agent rollback` | Select the previous release |
| `vis-agent uninstall` | Remove Vis |

[docs/RELEASE.md](docs/RELEASE.md#install-with-vis-agent)

Run `vis-agent tui` or install Companion for desktop or phone.

<p>
<a class="store-windows" href="https://github.com/Blockether/vis/releases/download/v1.0.1/vis-companion-1.0.0-windows-x64.msi"><img src="resources/vis-docs/assets/install-windows.png" alt="Download Vis for Windows x64" height="40"></a>
<a class="store-macos" href="https://github.com/Blockether/vis/releases/download/v1.0.1/vis-companion-1.0.0-macos-universal.dmg"><img src="resources/vis-docs/assets/install-macos.png" alt="Download Vis for macOS" height="40"></a>
<a class="store-linux" href="https://github.com/Blockether/vis/releases/download/v1.0.1/vis-companion-1.0.0-linux-x64.AppImage"><img src="resources/vis-docs/assets/install-linux.png" alt="Download Vis for Linux x64" height="40"></a>
<a class="store-apple" href="https://testflight.apple.com/join/4anYT4Wk"><img src="resources/vis-docs/assets/install-testflight.png" alt="TestFlight for iOS and iPadOS" height="40"></a>
<a class="store-android" href="https://play.google.com/apps/testing/com.blockether.viscompanion"><img src="resources/vis-docs/assets/install-google-play.png" alt="Google Play beta for Android" height="40"></a>
</p>

[Linux ARM64](https://github.com/Blockether/vis/releases/download/v1.0.1/vis-companion-1.0.0-linux-arm64.AppImage) · [All packages](https://github.com/Blockether/vis/releases/latest) · [Other installation options](resources/vis-docs/distributions.md) · [Pair a phone](resources/vis-docs/quickstart.md#pair-a-phone)

## Editions

| Edition | What it contains |
| --- | --- |
| `vis-micro` | `crates/host/vis-gateway` with network model providers and no local inference |
| `vis` | The same package with Cargo's `full` feature for local decision models, speech recognition (ASR) and speech synthesis (TTS) |

## Layout

| Path | Contents |
| --- | --- |
| `crates/` | The gateway: one Cargo workspace. `crates/README.md` files tell the groups. |
| `apps/vis-tui/` | The terminal client (Rust crates in the same workspace, snapshot grids, end-to-end checks). |
| `apps/vis-companion/` | The Companion app for desktop, browser, iOS and Android. |
| `apps/vis-companion-relay/` | The relay that connects a phone to a gateway. |
| `apps/vis-docs/` | The public documentation site and the Extension Center. |
| `contract/` | Wire schemas, fixtures and engine resources. Every client reads them. |
| `resources/vis-docs/` | The user manual (Markdown). |
| `docs/` | Design and maintenance notes. |
| `bin/`, `tools/` | Build, check, release and test tools. |

## Commands

```sh
cargo check --locked -j2 -p vis-gateway   # quick check
cargo test --locked -j2 -p vis-tui        # terminal client tests
bin/check                                 # the final check: format, lints, tests, both editions, sizes
bin/test-env stage                        # stage the locked runtime packages and jail
bin/release <target>                      # build and pack both editions for one target
```

## [Documentation](https://vis.blockether.com/)

The manual covers SDK scripts and embedding an agent.

## [Benchmarks](https://blockether.github.io/curated-terminal-benchmark/)

## License

Vis uses the Apache License 2.0. [LICENSE](LICENSE)

The speech service can install third-party models with their own licenses. [Model authors and licenses](THIRD_PARTY_MODELS.md)
