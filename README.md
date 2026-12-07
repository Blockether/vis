<p align="center">
  <img src="logo.png" alt="Vis logo" width="240"/>
</p>

# Vis

Vis is a coding agent that you adapt to your tools and your workflow. Give it tools for your
project. Measure the results on real tasks. Use each failure to improve the tools and the checks.

Follow the work from your terminal, browser, desktop or phone. Each client shows the same sessions.

Vis is written in Rust. One gateway runs the agent. The terminal client, the Companion app and the
SDK talk to the gateway over HTTP and server-sent events.

## Editions

| Edition | What it contains |
| --- | --- |
| `vis-micro` | The gateway without local inference: no decision models, no speech recognition (ASR), no speech synthesis (TTS). It uses model providers over the network. |
| `vis` | The full gateway: `vis-micro` plus local inference for decision models, ASR and TTS. |

Both editions come from one package (`crates/host/vis-gateway`). The `vis` edition is the `full`
Cargo feature. Each edition also builds for the browser (`wasm32-unknown-unknown`).

## Install

Each release has one archive for each edition and each platform: macOS on Apple silicon,
Linux (arm64 and x64) and Windows (x64 and arm64). Vis does not support Intel Macs. The terminal client has its own archive.

`vis-agent` installs, starts and updates Vis. The install scripts download the `vis-agent` binary,
check it against the `SHA256SUMS` of the release, and run `vis-agent install`.

macOS and Linux:

```sh
curl -fsSL https://raw.githubusercontent.com/Blockether/vis/main/install.sh | sh
```

Windows (PowerShell):

```powershell
irm https://raw.githubusercontent.com/Blockether/vis/main/install.ps1 | iex
```

After that:

- `vis-agent update` installs the newest build.
- `vis-agent switch list` shows the releases and betas.
- `vis-agent rollback` selects the previous build.
- `vis-agent uninstall` removes Vis.
- `vis-agent update --track dev` builds the `main` branch with Cargo.

Read [docs/RELEASE.md](docs/RELEASE.md#install-with-vis-agent) for the details.

## Layout

| Path | Contents |
| --- | --- |
| `crates/` | The gateway: one Cargo workspace. `crates/README.md` files tell the groups. |
| `apps/vis-tui/` | The terminal client (Rust crates in the same workspace, golden grids, end-to-end checks). |
| `apps/vis-companion/` | The Companion app for desktop, browser, iOS and Android. |
| `apps/vis-companion-relay/` | The relay that connects a phone to a gateway. |
| `apps/vis-docs/` | The public documentation site and the Extension Center. |
| `contract/` | Wire schemas, fixtures and engine resources. Every client reads them. |
| `resources/vis-docs/` | The user manual (Markdown). |
| `tests/golden/` | Recorded golden exchanges. The gateway must replay them. |
| `web/` | The browser host of the gateway. |
| `docs/` | Design and maintenance notes. |
| `bin/`, `tools/` | Build, check, release and test tools. |

## Commands

```sh
cargo check --locked -j2 -p vis-gateway   # quick check
cargo test --locked -j2 -p vis-tui        # terminal client tests
bin/check                                 # the final check: format, lints, tests, both editions, Wasm, sizes
bin/golden check-required target/release/vis-micro   # replay the recorded golden exchanges
bin/release <target>                      # build and pack both editions for one target
bin/web-package [--full]                  # browser editions in target/web and target/web-full
```

## Documentation

The manual is at <https://vis.blockether.com/>. Its source is in `resources/vis-docs/`.

## License

Apache License 2.0. See `LICENSE`.
