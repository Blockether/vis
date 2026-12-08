# Quickstart

Vis is an agent harness. Its tools let a model read your project, edit code, and run checks. Give it a task from
the terminal, desktop app, or phone.

<nav class="quick-links" aria-label="Quickstart">
  <a href="#install">Install</a>
  <a href="#first-session">Try a task</a>
  <a href="#connect-an-app">Connect an app</a>
</nav>

## Install

### Install Vis where your work runs

Install on the project computer. [Choose `vis-micro` or `vis`](distributions.md).

| Platform | Native packages |
|---|---|
| macOS | Apple silicon only |
| Linux | x64 and ARM64 |
| Windows | x64 |

The installer writes to `~/.local/bin`. It needs `curl` or PowerShell and works without Git.
[Read the installer](https://github.com/Blockether/vis/blob/main/install.sh) before running it.

```bash
curl -fsSL https://raw.githubusercontent.com/Blockether/vis/main/install.sh | sh
```

For Windows PowerShell, run `irm https://raw.githubusercontent.com/Blockether/vis/main/install.ps1 | iex`.
For Python, run `pip install vis-agent`. The [SDK](python-sdk.md#install-the-sdk) downloads Vis on first use.

### Get the desktop app

For Linux ARM64, [download the AppImage](https://github.com/Blockether/vis/releases/download/v1.0.1/vis-companion-1.0.0-linux-arm64.AppImage).
All packages are in the [latest GitHub release](https://github.com/Blockether/vis/releases/latest).

<div class="store-links" aria-label="Download the desktop app">
<a class="store-windows" href="https://github.com/Blockether/vis/releases/download/v1.0.1/vis-companion-1.0.0-windows-x64.msi"><img src="assets/install-windows.png" alt="Download Vis for Windows x64" width="224" height="56"></a>
<span aria-hidden="true">&nbsp;&nbsp;</span>
<a class="store-macos" href="https://github.com/Blockether/vis/releases/download/v1.0.1/vis-companion-1.0.0-macos-universal.dmg"><img src="assets/install-macos.png" alt="Download Vis for macOS" width="224" height="56"></a>
<span aria-hidden="true">&nbsp;&nbsp;</span>
<a class="store-linux" href="https://github.com/Blockether/vis/releases/download/v1.0.1/vis-companion-1.0.0-linux-x64.AppImage"><img src="assets/install-linux.png" alt="Download Vis for Linux x64" width="224" height="56"></a>
</div>

Install and open the app, then [connect it](#connect-the-desktop-app). The macOS build is universal.
[Desktop setup and launcher options](distributions.md#open-the-desktop-app)

<span id="get-the-phone-app"></span>

### iPhone, iPad, and Android

Install the public beta and [pair it](#pair-a-phone).

<div class="store-links" aria-label="Install the Companion app">
<a class="store-apple" href="https://testflight.apple.com/join/4anYT4Wk"><img src="assets/install-testflight.png" alt="TestFlight for iOS and iPadOS" width="224" height="56"></a>
<span aria-hidden="true">&nbsp;&nbsp;</span>
<a class="store-android" href="https://play.google.com/apps/testing/com.blockether.viscompanion"><img src="assets/install-google-play.png" alt="Google Play beta for Android" width="224" height="56"></a>
</div>

## First session

[Choose a provider and model](configuration.md#providers-and-models). Providers may need an
account or API key and charge for use. For local models, use Ollama or LM Studio.

### In the terminal

```bash
cd /path/to/project
vis-agent tui
```

Vis starts a local gateway if needed. Add a provider in the picker, follow its sign-in
instructions, and choose a model. **Enter** sends. [New line and other shortcuts](keyboard-shortcuts.md)

### In the desktop or phone app

[Connect](#connect-an-app), open your project, start a session, and choose a model and provider.

### Try a first task

> Explain how this project is organized and where its tests live. Don't change any files.

Open **Activities** for searches and file reads. Ask for a small change with tests and review
the diff. Limit access with a [process jail and network policy](jail.md).

<span id="connecting-the-companion-app"></span>

## Connect an app

The **gateway** runs Vis on the project computer, where files and commands stay. Apps share
its sessions without a separate Vis account.

### Connect the desktop app

Run this in a terminal on macOS or Linux.

```bash
vis-agent desktop
```

This starts a local gateway if needed and keeps it running while the app is open. In
**Add a machine**, enter `http://127.0.0.1:7890` once. Leave the bearer token empty for the default local gateway.

Other launch methods need a running gateway. Check its status.

```bash
vis-agent gateway status
```

If none is running, start one in the foreground and leave its terminal open.

```bash
vis-agent gateway start --host 127.0.0.1
```

| Gateway | What to enter |
|---|---|
| Already running | Address from `vis-agent gateway status` and token if required. |
| Local WSL2 | Localhost via forwarding. `127.0.0.1` reaches only your device. |
| Remote | Paste a [pairing link](#pair-a-phone) into **Add a machine**. |

### Pair a phone

Use a gateway address your phone can reach over the LAN or VPN. `127.0.0.1` reaches the phone
itself. For remote access, require a token and use a trusted network, VPN, or HTTPS.

Start the gateway on the project computer.

```bash
vis-agent gateway start --require-token --pair
```

| Pairing setting | Behavior |
|---|---|
| `--host` | Listen on one address. Omit to listen on all interfaces. |
| Link | Lists the computer's addresses with [Tailscale](gateway-service.md#access-from-anywhere-with-tailscale) first for remote access. |
| Link and QR code | Both contain the token. Treat them as passwords. |

Leave the terminal open. Scan the code or paste the link in **Add a machine** to open projects
and sessions. To pair a running gateway without restarting:

```bash
vis-agent gateway pair
```

If it listens only on `127.0.0.1`, check for active work before [restarting](gateway-service.md#stop-or-restart-a-gateway)
on a reachable address.

<span id="access-from-anywhere-with-tailscale"></span>

[Remote access and custom pairing addresses](gateway-service.md#connect-from-another-machine)

## Gateway reference

<span id="starting-the-gateway"></span>
<span id="using-a-remote-gateway-from-the-cli"></span>
<span id="tokens-and-http-401"></span>
<span id="http-api"></span>
<span id="python-sdk"></span>
<span id="resource-limits"></span>

- [Remote access, tokens, and service setup](gateway-service.md)
- [Python SDK](python-sdk.md) or [OpenAPI](index.md#build-in-any-language)
- [Sessions](sessions.md) · [Project instructions](project-instructions.md)
