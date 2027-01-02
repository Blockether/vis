# The dev instance

## Rules
- One dev instance: gateway on `127.0.0.1:17890` and one dev web. Home: `~/.local/share/vis-dev-main/`.
- The dev web is Vite on `127.0.0.1:15273`, run by launchd (`local.vis.dev.web`, `web.plist` in the dev home). Tailscale shows it
  on port 17890 of this machine and sends `/v1` and the other gateway paths to the gateway. A saved change shows there at once,
  so never leave the checkout broken. Never start a second one, and never put the gateway token into its page (`VIS_DEV_AT_GATEWAY`).
- The same Vite process serves the [design system](http://127.0.0.1:15274/) on a separate
  loopback origin. It shares the compiler and live updates. It never seeds gateway credentials.
  Keep port 15274 free. See [the Companion guide](COMPANION.md#design-system) for examples and screenshots.
- Try changes on this instance and its real database. Never copy the database or home, and never start a second gateway to test.
- To test the built Companion, run `.github/scripts/dev-web` and open `http://127.0.0.1:17890`. It builds the checkout in about
  6 s, and the gateway serves it without a restart. An open tab needs a reload.
- The gateway keeps its old build until a restart. After gateway or contract changes,
  run `cargo build -p vis-gateway-server --bin vis` and stop the gateway on 17890. launchd (`local.vis.dev.gateway`) starts it again
  from `target/debug/vis`. Never start it by hand or from a copy of the binary.
  Its job file is `gateway.plist` in the dev home, with `ProcessType` `Interactive`. Never use `launchctl submit`:
  macOS then runs the gateway and its builds like a background service, about four times slower.
- Changed runtime package or SDK: run its `build-package macos-arm64 <dir>` and put the result in
  `home/.vis/runtimes/<id>/<version>` of the dev home before the restart. The gateway does not do this in dev.
  Move away `home/.vis/runtimes/.release-<sha256 of "<id>/<version>">.sha256` too. It holds the digest of the first
  package of that version, and with another package no session can run a tool. Then run one tool call in a session.
  Never import the SDK from that package or change its files: sessions stop when they differ from the reviewed ones.
- `./dev.sh` does it all: takes new commits when it can fast-forward, builds the gateway, stops stray Vis processes, and
  restarts the gateway when it is down or its build changed. It starts Vite only when it is down. Then open `http://127.0.0.1:15273`. Its Vite sends the gateway paths to the gateway.
  `./dev.sh --open` also copies the gateway token and opens Companion and the design system. It runs only on macOS, because launchd owns the jobs.
- Restart without asking. Then check that `/healthz` shows the current protocol, and report any turns that stopped.

## Background X search on macOS

The local gateway can run the X profile's fixed `browser.scan_x` search in Safari.
Enable it only for a trusted gateway. Create an empty file named
`browser/engines/safari-x.enabled` under the gateway's Vis home. Remove it to opt out.
The setting applies to all sessions with browser access. Keep a Safari window open
with the intended X account. macOS must allow the gateway to automate Safari.

The adapter opens temporary background tabs in the first Safari window.
It reads public PL and EN search articles and marks translations.
It leaves the login in Safari. The password importer does not transfer sessions.
Search results cover the initial Top pages only. An active or redirected tab is left open.
