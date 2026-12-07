# Quickstart

Vis is an AI agent that reads your project, edits code, and runs checks. Install it where your
project lives. You can give Vis a task from a terminal, desktop app, or phone.

<nav class="quick-links" aria-label="Quickstart">
  <a href="#install">Install</a>
  <a href="#first-session">Try a task</a>
  <a href="#connect-an-app">Connect an app</a>
</nav>

## Install

### Install Vis where your work runs

Install Vis on the computer that holds your project. Native packages support macOS on Apple silicon
and Linux on x64 or ARM64. On Windows, use Linux in WSL2. For other platforms or a source build,
see [Runtime distributions](distributions.md).

The installer requires `curl` and `tar`, not Java or Git. It writes to `~/.local/bin` and may
update your shell profile. [Read the installer](https://github.com/Blockether/vis/releases/download/installer/install-vis-agent)
before you run it.

```bash
curl -fsSL https://github.com/Blockether/vis/releases/download/installer/install-vis-agent | bash
```

The desktop and phone apps connect to this engine without running it. For Python, run
`pip install vis-agent`. The [Python SDK](python-sdk.md#install-the-sdk) downloads Vis on first use.

### Get the desktop app

Choose Windows x64, universal macOS, or Linux x64. For Linux ARM64,
[download the AppImage](https://github.com/Blockether/vis/releases/download/v0.10.5/vis-companion-0.10.5-linux-arm64.AppImage).
The [latest GitHub release](https://github.com/Blockether/vis/releases/latest) lists all packages.

<div class="store-links" aria-label="Download the desktop app">
<a class="store-windows" href="https://github.com/Blockether/vis/releases/download/v0.10.5/vis-companion-0.10.5-windows-x64.msi"><img src="assets/install-windows.png" alt="Download Vis for Windows x64" width="224" height="56"></a>
<span aria-hidden="true">&nbsp;&nbsp;</span>
<a class="store-macos" href="https://github.com/Blockether/vis/releases/download/v0.10.5/vis-companion-0.10.5-macos-universal.dmg"><img src="assets/install-macos.png" alt="Download Vis for macOS" width="224" height="56"></a>
<span aria-hidden="true">&nbsp;&nbsp;</span>
<a class="store-linux" href="https://github.com/Blockether/vis/releases/download/v0.10.5/vis-companion-0.10.5-linux-x64.AppImage"><img src="assets/install-linux.png" alt="Download Vis for Linux x64" width="224" height="56"></a>
</div>

Install and open Vis, then [connect the desktop app](#connect-the-desktop-app). For installation
and launcher options, see [Desktop setup](distributions.md#open-the-desktop-app).

<span id="get-the-phone-app"></span>

### iPhone, iPad, and Android

The apps are public betas. Install one, then [pair it](#pair-a-phone).

<div class="store-links" aria-label="Install the Companion app">
<a class="store-apple" href="https://testflight.apple.com/join/4anYT4Wk"><img src="assets/install-testflight.png" alt="TestFlight for iOS and iPadOS" width="224" height="56"></a>
<span aria-hidden="true">&nbsp;&nbsp;</span>
<a class="store-android" href="https://play.google.com/apps/testing/com.blockether.viscompanion"><img src="assets/install-google-play.png" alt="Google Play beta for Android" width="224" height="56"></a>
</div>

## First session

Before you send a task, choose a [provider and model](configuration.md#providers-and-models).
Your provider may require an account or API key and may charge for use. For a local model, use
Ollama or LM Studio.

### In the terminal

Open a terminal in your project:

```bash
cd /path/to/project
vis-agent tui
```

Vis starts a local gateway if none is running.

1. Add a provider in the provider picker.
2. Follow its sign-in instructions.
3. Select a model.

Press **Enter** to send. For a new line or other keys, see [Keyboard shortcuts](keyboard-shortcuts.md).

### In the desktop or phone app

1. [Connect the app](#connect-an-app).
2. Open your project and start a session.
3. Choose a provider and model.

### Try a first task

Start with a question that does not change files:

> Explain how this project is organized and where its tests live. Don't change any files.

Vis describes the project and its tests. Open **Activities** to see its searches and file reads.
Next, ask for a small change and tests. Review the diff before you use the change. To limit what
Vis can access, set a [process jail and network policy](jail.md).

<span id="connecting-the-companion-app"></span>

## Connect an app

The **gateway** is the Vis service on the computer that holds your project. Your files and commands
stay there. The apps show the same sessions as the terminal and do not need a separate Vis account.
[Install Vis](#install) on that computer first.

### Connect the desktop app

On macOS or Linux, open the app from a terminal:

```bash
vis-agent desktop
```

If no local gateway is running, the command starts one in the background for as long as the app runs.

1. In **Add a machine**, enter `http://127.0.0.1:7890`.
2. Leave the bearer token empty for the default local gateway.

Add the machine once. If you open the app another way, it does not start a gateway. Check whether
one is running:

```bash
vis-agent gateway status
```

If none is running, start one and keep the terminal open:

```bash
vis-agent gateway start --host 127.0.0.1
```

The gateway runs in the foreground. To reuse a gateway, enter the address from
`vis-agent gateway status`. If you enabled token authentication, enter the token.

The app connects to a local WSL2 gateway through localhost forwarding. On an Intel Mac, use the
[JVM distribution](distributions.md#native-vs-jvm) or a gateway on another computer. `127.0.0.1` reaches only your own device.

For a remote gateway, [create a pairing link](#pair-a-phone). Paste it into **Add a machine**.

### Pair a phone

Use an address the phone can reach over your local network or a private VPN. `127.0.0.1` does not
reach the gateway. For remote access, keep token authentication on and use a trusted network,
a VPN, or HTTPS. The pairing link and QR code contain the token. Treat both as passwords.

On the computer that runs Vis, start a gateway for pairing:

```bash
vis-agent gateway start --require-token --pair
```

Without `--host`, the gateway listens on all interfaces. To listen on one address, pass it with
`--host`. The pairing link lists the computer's addresses. If you use
[Tailscale](gateway-service.md#access-from-anywhere-with-tailscale), its address comes first so
your phone can connect away from home.

Keep the terminal open. In **Add a machine**, scan the QR code or paste the link. The app opens the
computer's projects and sessions.

If a gateway already runs, create a link without restarting it:

```bash
vis-agent gateway pair
```

If the gateway listens only on `127.0.0.1`, check for active work before you
[restart the gateway](gateway-service.md#stop-or-restart-a-gateway) on an address the phone can reach.

<span id="access-from-anywhere-with-tailscale"></span>

For access away from home or a custom pairing address, see
[Remote connections](gateway-service.md#connect-from-another-machine).

## Gateway reference

<span id="starting-the-gateway"></span>
<span id="using-a-remote-gateway-from-the-cli"></span>
<span id="tokens-and-http-401"></span>
<span id="http-api"></span>
<span id="python-sdk"></span>
<span id="resource-limits"></span>

[Running a gateway](gateway-service.md) covers remote access, tokens, and service setup. For your
own code, use the [Python SDK](python-sdk.md) or [build a client in any language](index.md#build-in-any-language).

## See also

- To choose what to do next, read the [Overview](index.md).
- To continue, stop, or find your work, read [Sessions](sessions.md).
- To tell Vis how your codebase works, read [Project instructions](project-instructions.md).
