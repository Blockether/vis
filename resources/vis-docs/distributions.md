# Runtime distributions

Vis ships one native gateway with hosted model support, local [decision models](decision-models.md), and [speech](speech.md).

## Install Vis

On macOS or Linux, run the shell installer.

```bash
curl -fsSL https://raw.githubusercontent.com/Blockether/vis/main/install.sh | sh
```

On Windows, run the installer in PowerShell. Windows 11 on Arm uses the x64 build.

```powershell
irm https://raw.githubusercontent.com/Blockether/vis/main/install.ps1 | iex
```

The script checks the newest `vis-agent` binary against `SHA256SUMS`, then passes your
arguments to `vis-agent install`. It puts the command in `~/.local/bin` or
`%LOCALAPPDATA%\Vis\bin`. On Debian or Ubuntu, install `libasound2` or `libasound2t64`
before running the TUI.

Pass options after `sh -s --`.

```bash
curl -fsSL https://raw.githubusercontent.com/Blockether/vis/main/install.sh | sh -s -- --components tui
```

| Option | Meaning |
| --- | --- |
| `--track release`, `beta`, or `dev` | Build line to follow. The default is `release`. |
| `--version vX.Y.Z` | Exact release to install. |
| `--components tui,web,desktop`, `all`, or `none` | Optional parts to install. |
| `--runtimes all`, `none`, or runtime IDs | Guest runtime packages to install. |
| `--install-dir PATH` | Command directory. `VIS_INSTALL_DIR` sets the same value. |
| `--no-modify-path` | Skip adding the command directory to `PATH`. |
| `--keep-gateway` | Keep a running managed gateway on its build. |

Set `VIS_AGENT_TAG` to choose the launcher release, or download `vis-agent-<target>` and run
`vis-agent install`.

### Linux requirements

On Ubuntu 23.10 and later, AppArmor can block the user namespaces that Vis needs
for session tools and shells. If `vis-agent doctor` reports this, run as the user
who installed Vis:

```sh
vis-agent apparmor
vis-agent gateway stop
```

The first command uses `sudo` to load `/etc/apparmor.d/vis-agent`. The profile
matches only `vis-agent-native` in your installed bundles, including later updates.
It does not change the system-wide user namespace restriction. Start the gateway
again the way you normally do. The installer asks before adding the profile in a
terminal. Pass `--apparmor` to agree or `--no-apparmor` to skip it.

### Pin an exact version

Use `--version` to pin the release.

```bash
curl -fsSL https://raw.githubusercontent.com/Blockether/vis/main/install.sh | sh -s -- --version v1.2.3
```

A missing release or platform archive stops installation.

### Verify what you download

`SHA256SUMS` lists archive hashes. Each archive manifest lists target, edition, version,
commit, and every file's size and SHA-256. `vis-agent` checks both before selecting a build.
A mismatch keeps the installed build.

Put the archive and `SHA256SUMS` in one directory.

```bash
sha256sum --check --ignore-missing SHA256SUMS
```

On macOS, use `shasum -a 256 --check --ignore-missing SHA256SUMS`.

## Update Vis

`vis-agent update` installs the newest build on your track and replaces the launcher.
Name a track or a version to change what you run: Vis installs it at once and follows that
track from then on. Builds share settings, sessions, and extensions. An idle managed gateway
stops unless you pass `--keep-gateway`. Busy and manually started gateways stay up.

```bash
vis-agent update           # newest build of your track
vis-agent update --list    # installed build, tracks, and published versions
vis-agent update release   # newest stable release
vis-agent update dev       # build main here
vis-agent update v1.2.3    # one release
vis-agent update 7b015e3   # the published beta of that commit
```

The `dev` track builds `main` and needs Git and Cargo. It builds the gateway and the terminal
client one after the other. To build one of them, pass `--only`:

```bash
vis-agent update dev --only gateway   # build the gateway, keep the terminal client
vis-agent update dev --only tui       # build the terminal client, keep the gateway
```

The kept part comes from the installed dev build. The update stops before it builds when the
two parts could not talk to each other, and when the installed build does not say which
protocol its part speaks. Build both once with `vis-agent update dev`. A release or a beta
ships every part in one archive, so `--only` works on the `dev` track only.

### Go back to the previous release

```bash
vis-agent rollback
```

`vis-agent rollback` selects the previous build from disk. Vis keeps that build and its runtimes.

When you update, Vis removes old runtime packages and archives only if the
selected runtimes can open their saved sessions. If a running gateway needs the runtime store,
Vis waits until a later gateway start to retry. Vis lists what it kept during the update.
A build from before this cleanup cannot read pins for packages already removed by a newer build.

### How you learn that a newer version is running

If versions differ, the terminal prints one line per run, the TUI shows a header notice,
and `vis-agent gateway status` names both versions. Keep working or run
`vis-agent update` on the older machine.

## Terminal gateway lifecycle

| Command or event | Gateway behavior |
| --- | --- |
| `vis-agent tui` | Reuses a compatible local gateway or starts one from the selected release. A gateway that exits before it's ready stops the command, which shows the tail of the boot log under `~/.vis/logs/`. |
| Last client disconnects | The managed gateway stops once work finishes. A manually started gateway keeps running. |
| `--gateway`, `VIS_GATEWAY_URL`, or standalone `vis-tui` | Connects only. Unset `VIS_GATEWAY_URL` from your shell profile for automatic startup with `vis-agent tui`. |
| Help or version | Skips gateway startup. |

## Open the web app

The gateway serves Companion on the Vis computer and reachable devices.

```bash
vis-agent web                  # use or start the gateway on 127.0.0.1:7890 and open the app
vis-agent web --port 8080      # use or start the gateway on port 8080 instead
vis-agent web --host 0.0.0.0   # also serve other devices on your network
vis-agent web --no-open        # print the address without opening a browser
vis-agent web --pair           # also print a pairing QR for the Companion app on your phone
```

Vis prints the address. Leave the command running and press Ctrl-C to quit. If the gateway
stops answering, the command reports the failure and exits. `vis-agent gateway start` also
serves the installed app and prints its address.

The launch link connects without a token prompt, works once, and expires after 5 minutes.
The URL holds no token. If the app shows a connection error, run `vis-agent web` again.

`--pair` prints the same link, token, and QR code as `vis-agent gateway start --pair`.
Omit `--host` to let a phone reach the gateway. Set `--advertise` to choose the pairing address.

Browser voice input needs HTTPS, `localhost`, or `127.0.0.1`. For another HTTP address
such as WSL from Windows, open `chrome://flags/#unsafely-treat-insecure-origin-as-secure`
in Chrome. Add the address (for example `http://172.20.1.2:7890`), select **Enabled**,
and restart Chrome.

A listener on `0.0.0.0` or a network address requires a token even in a local browser.
Run `vis-agent gateway pair` to get it. To serve another build, set `VIS_WEB_DIR` to the
directory with its `index.html` before startup. [White label](white-label.md).

<a id="windows-app"></a>

## Open the desktop app

Run the gateway where your projects live. [Download Vis](https://github.com/Blockether/vis/releases/latest),
install it, open **Vis**, and [connect](quickstart.md#connect-an-app).

| Platform | Package | Install |
| --- | --- | --- |
| Windows 10 or 11 x64 | `.msi` | Run the installer. |
| macOS, Apple silicon or Intel | Universal `.dmg` | Open the image and copy Vis to Applications. |
| Linux x64 or ARM64 | `.AppImage` or `.deb` | Make the AppImage executable and open it, or use your package manager for the Debian package. |

The Windows installer downloads Edge WebView2 if needed and may need network or admin
access. To update, quit Vis and install the new package.

### Notifications on the desktop

Turn on **Settings** > **Notifications** per machine for system alerts with the session
name and Vis's reply or question. On macOS, grant permission the first time and change
alert style in **System Settings** > **Notifications**. When the app closes, use a connected phone
or browser tab for alerts.

### Microphone and camera on the desktop

macOS asks once for microphone access (dictation) and camera access (QR pairing). Change
either in **System Settings** > **Privacy & Security** under **Microphone** or **Camera**.

### Cached files and pairing

`vis-agent desktop` starts a local gateway in the background if needed. It stops after
you quit and clients and work are gone. A manually started gateway stays up.

The launcher skips local startup if the gateway is missing, if you pass `--no-gateway`,
or if `--gateway` or `VIS_GATEWAY_URL` points elsewhere. An explicit target also skips
local startup in the TUI and `vis-agent web`.

On first launch, use `http://127.0.0.1:7890` with an empty bearer token for the local machine,
or the remote machine's URL and token.

## Uninstall Vis

Disable any gateway service and remove its unit first. Preview with `--dry-run`.

```bash
vis-agent uninstall --dry-run
vis-agent uninstall --yes
```

`vis-agent uninstall` stops the gateway and removes the command, builds, desktop copies,
and `~/.vis` (sessions, settings, credentials). `--keep-data` limits state removal to
`~/.vis/install`. The uninstaller removes the `PATH` line only if Vis added it.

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

`vis-agent --version` prints the version. `VIS_HOME` overrides `~/.vis`. On Windows, state
is in `%LOCALAPPDATA%\Vis\install`.

## Release archives

```text
vis-agent-<target>
vis-<version>-<target>.tar.gz
SHA256SUMS
```

Windows uses `.zip`. `<target>` is a Rust target such as `aarch64-apple-darwin` or `x86_64-unknown-linux-gnu`.
Linux needs glibc 2.35 or newer. Each archive includes the terminal client.
