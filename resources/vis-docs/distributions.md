# Runtime distributions

Vis ships as one native gateway in two editions for Linux, macOS, and Windows. Both editions
use the same terminal client when you run `vis-agent tui`.
The [desktop apps](#open-the-desktop-app) connect to the same gateway from Windows, macOS, or Linux.

## When to use

- **You install Vis and must choose an edition.** Compare [`vis-micro` and `vis`](#choose-an-edition),
  then [install](#install-vis).
- **You want to upgrade Vis.** Read [Update Vis](#update-vis).
- **A new release breaks your work.** [Go back to the previous release](#go-back-to-the-previous-release).
- **CI or a team must stay on a tested version.** [Pin an exact version](#pin-an-exact-version)
  and [verify what you download](#verify-what-you-download).
- **After an update, the gateway and your terminal run different versions.** Read
  [How you learn that a newer version is running](#how-you-learn-that-a-newer-version-is-running).
- **You want the desktop app.** [Open the desktop app](#open-the-desktop-app).
- **You want Vis in a browser.** [Open the web app](#open-the-web-app) that your gateway serves.
- **You want to remove Vis.** Read [Uninstall Vis](#uninstall-vis).

## Choose an edition

| What matters | `vis-micro` | `vis` |
| --- | --- | --- |
| Best for | Servers, CI, and machines that use hosted models | Machines that run speech and decision models locally |
| Local inference | No | Yes |
| Decision models | No | Yes |
| Speech recognition and text to speech | No | Yes |
| Extra files | None | ONNX Runtime and Sherpa libraries in `inference/` |

Both editions run the same sessions, tools, extensions, and terminal client. The `vis` executable
adds at most 3 MiB to `vis-micro`. A machine can switch editions with the next installation.
To use models, read [Decision models](decision-models.md) and [Speech](speech.md).

## Install Vis

On macOS or Linux, run the install script:

```bash
curl -fsSL https://raw.githubusercontent.com/Blockether/vis/vis1/install.sh | sh
```

On Windows, run the script in PowerShell:

```powershell
irm https://raw.githubusercontent.com/Blockether/vis/vis1/install.ps1 | iex
```

The script downloads the `vis-agent` binary of the newest release and checks it against the
`SHA256SUMS` of that release. Then it runs `vis-agent install` with the arguments that you give
the script. The command goes in `~/.local/bin`, or in `%LOCALAPPDATA%\Vis\bin` on Windows. On Debian
or Ubuntu, install `libasound2` or its `libasound2t64` replacement before you run the TUI.

To give options to the script, add them after `sh -s --`:

```bash
curl -fsSL https://raw.githubusercontent.com/Blockether/vis/vis1/install.sh | sh -s -- --edition vis
```

| Option | Meaning |
| --- | --- |
| `--edition vis-micro` or `--edition vis` | Edition to install. The default is `vis-micro`. |
| `--track release`, `beta`, or `dev` | Build line to follow. The default is `release`. |
| `--version vX.Y.Z` | Exact release to install. |
| `--components tui,web,desktop`, `all`, or `none` | Optional parts to install. |
| `--runtimes all`, `none`, or runtime IDs | Guest runtime packages to install. |
| `--install-dir PATH` | Command directory. `VIS_INSTALL_DIR` sets the same value. |
| `--no-modify-path` | Do not add the command directory to `PATH`. |
| `--keep-gateway` | Keep a running managed gateway on its build. |

`VIS_AGENT_TAG` selects the release of the downloaded `vis-agent` binary. You can also download a
`vis-agent-<target>` binary yourself and run `vis-agent install`.

### Pin an exact version

Use `--version` to install the release that you tested:

```bash
curl -fsSL https://raw.githubusercontent.com/Blockether/vis/vis1/install.sh | sh -s -- --version v1.2.3
```

The installer stops if the release or the archive for your platform is missing.

### Verify what you download

Each release publishes the SHA-256 of its archives in `SHA256SUMS`. Each archive also holds a
manifest with the target, the edition, the version, the commit, and the size and SHA-256 of each
file. `vis-agent` checks the archive and the manifest before it selects the build. A mismatch
leaves the installed build in place.

To check an archive yourself, put it and `SHA256SUMS` in the same directory:

```bash
sha256sum --check --ignore-missing SHA256SUMS
```

On macOS, use `shasum -a 256 --check --ignore-missing SHA256SUMS`.

## Update Vis

Run `vis-agent update` to install the newest build of your track. The update also replaces the
`vis-agent` command. Builds share configuration, sessions, and extensions.

Before it switches the build, the update stops an idle managed gateway. A busy gateway or one that
you started yourself keeps running. Add `--keep-gateway` to keep the managed gateway on its build.

To choose a build, use `vis-agent switch`:

```bash
vis-agent switch list      # installed build, tracks, and published versions
vis-agent switch release   # newest stable release
vis-agent switch v1.2.3    # one release
```

The `dev` track builds the `vis1` branch with Cargo. It needs Git and Cargo.

### Go back to the previous release

```bash
vis-agent rollback
```

`vis-agent rollback` selects the previous build. It downloads nothing.

### How you learn that a newer version is running

Your TUI can stay open through an update, and your gateway can run on another computer. If the
versions differ, the terminal client prints one line per run, the TUI adds a header notice, and
`vis-agent gateway status` names both versions. You can keep working or run `vis-agent update`
on the machine with the older release.

## Terminal gateway lifecycle

`vis-agent tui` reuses a compatible local gateway or starts one from the selected release.
Vis does not stop an existing compatible gateway.

If the gateway exits before it is ready, the command stops and shows the last lines of the boot
log under `~/.vis/logs/`.

A managed gateway stops when the last client disconnects and no work remains. For example, closing
one TUI leaves a second TUI, an open Companion, or an active turn running. A manually started
gateway keeps running.

With `--gateway` or `VIS_GATEWAY_URL`, the TUI connects without starting or stopping a local
gateway. If your shell profile sets `VIS_GATEWAY_URL`, unset it to restore automatic startup.
The standalone `vis-tui` command also only connects.

Use `vis-agent tui` to manage the local gateway. Help and version commands do not start a gateway.

## Open the web app

Your gateway serves the Companion app in a browser. Use it on the Vis computer or on another
device on your network:

```bash
vis-agent web                  # use or start the gateway on 127.0.0.1:7890 and open the app
vis-agent web --port 8080      # use or start the gateway on port 8080 instead
vis-agent web --host 0.0.0.0   # also serve other devices on your network
vis-agent web --no-open        # print the address without opening a browser
vis-agent web --pair           # also print a pairing QR for the Companion app on your phone
```

Vis prints the address it opens. Keep the command running while you use the app. Press Ctrl-C to end it. If the gateway stops
answering, the command reports the failure and exits. `vis-agent gateway start` also serves an
installed web app and prints its address.

The launch link connects your browser without asking for the gateway token. The URL does not
contain the token. The link works once and expires after 5 minutes. If the app shows an error and the connection screen, run
`vis-agent web` again for a new link.

`--pair` prints the same link, token, and QR code as `vis-agent gateway start --pair`.
Without `--host`, the command starts the gateway on an address your phone can reach.
Use `--advertise` to set the address in the pairing link.

Voice input needs HTTPS or a local address such as `localhost` or `127.0.0.1`. Browsers block the
microphone on other `http://` addresses, such as a WSL address opened from Windows. In Chrome,
you can allow that address:

1. Open `chrome://flags/#unsafely-treat-insecure-origin-as-secure`.
2. Add the web app address, for example `http://172.20.1.2:7890`.
3. Set the flag to **Enabled** and restart Chrome.

A gateway bound to `0.0.0.0` or a network address requires a token even in your own browser.
To get the token to enter on another device, run `vis-agent gateway pair`. To serve a different
build of the app, set `VIS_WEB_DIR` to the directory with its `index.html` before the gateway
starts. To change the name, logo, or theme, read [White label](white-label.md).

<a id="windows-app"></a>

## Open the desktop app

Run the gateway on the computer with your projects.

1. [Download the installer from GitHub Releases](https://github.com/Blockether/vis/releases/latest).
2. Install the package and open **Vis** from your application launcher.
3. [Connect to your gateway](quickstart.md#connect-an-app) to open projects and continue sessions.

| Platform | Package | Install |
| --- | --- | --- |
| Windows 10 or 11 x64 | `.msi` | Run the installer. |
| macOS, Apple silicon or Intel | Universal `.dmg` | Open the image and copy Vis to Applications. |
| Linux x64 or ARM64 | `.AppImage` or `.deb` | Make the AppImage executable and open it, or use your package manager for the Debian package. |

The Windows installer downloads Microsoft Edge WebView2 if needed. Installation can require
network access and administrator approval. To update, close Vis and install the newer package
from the same release page.

### Notifications on the desktop

To see system alerts when Vis answers or asks a question, turn on **Settings** > **Notifications**
for each connected machine. The alert shows the session name and the text from Vis. macOS asks for
permission the first time. To change how alerts look, use **System Settings** > **Notifications**.

Alerts arrive only while the app is open. If you close it, keep the same machine connected in the
Companion phone app or a browser tab to get alerts there.

### Microphone and camera on the desktop

Dictation uses your microphone. Pairing by QR code uses your camera. macOS asks once for access
to each. To change access later, open **System Settings** > **Privacy & Security**, then
**Microphone** or **Camera**.

### Cached files and pairing

`vis-agent desktop` opens the desktop app and starts a local gateway in the background if none
runs. That gateway keeps running until you quit the app and no other clients or work remain.
A gateway that you started with `vis-agent gateway start` keeps running.

The desktop launcher does not start a local gateway with `--no-gateway`, without an installed
gateway, or when `--gateway` or `VIS_GATEWAY_URL` names another gateway. An explicit gateway also
bypasses local startup in the TUI and `vis-agent web`.

On the first launch, add the local machine with `http://127.0.0.1:7890` and an empty bearer token.
For another machine, use its URL and bearer token. See
[Desktop and mobile setup](quickstart.md#connect-an-app) for connection options.

## Uninstall Vis

Run `vis-agent uninstall`. Add `--dry-run` to see the list of files first.

```bash
vis-agent uninstall --dry-run
vis-agent uninstall --yes
```

The command stops the gateway and removes the command, the installed builds, and the desktop app
copies. It also removes `~/.vis`, which holds your sessions, settings, and provider credentials.
Add `--keep-data` to remove only `~/.vis/install`. The command removes the `PATH` line only if
`vis-agent install` added it. If you set up a gateway service, disable it and remove its unit
file, because it fails on the next start.

## Files

| Path | Contents |
|---|---|
| `~/.local/bin/vis-agent` | Command that starts the selected build |
| `~/.vis/install/install.json` | Command path, edition, and the `PATH` entry that the installer added |
| `~/.vis/install/track` | `release`, `beta`, or `dev` |
| `~/.vis/install/selected` | Selected build and the rollback build |
| `~/.vis/install/bundles/<tag>.<edition>.<id>/` | One installed build |
| `<build>/vis-jail/` | Sandbox library for this platform |
| `<build>/runtimes/` | Bundled guest runtime packages |
| `<build>/inference/` | Local inference libraries, `vis` only |
| `<build>/manifest.json` | Size and SHA-256 of each file |

`vis-agent --version` prints the version. `VIS_HOME` overrides `~/.vis`. On Windows, the state is
in `%LOCALAPPDATA%\Vis\install`.

## Release archives

```text
vis-agent-<target>
vis-micro-<version>-<target>.tar.gz
vis-<version>-<target>.tar.gz
SHA256SUMS
```

Windows archives use `.zip`. `<target>` is a Rust target, for example `aarch64-apple-darwin`
or `x86_64-unknown-linux-gnu`. Linux archives need glibc 2.35 or newer. Each archive holds the
terminal client.

## See also

- To connect a client to your sessions, follow [Connect an app](quickstart.md#connect-an-app).
- To change settings or the state directory, read [Configuration](configuration.md).
- To run the gateway as a service, read [Running a gateway](gateway-service.md).
