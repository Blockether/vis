# Runtime distributions

Vis ships as a native build for Linux and macOS. You can also run the engine and gateway on the JVM
with the `dev` track. Both use the Rust terminal client when you run `vis-agent tui`.
The [desktop apps](#open-the-desktop-app) connect to the same gateway from Windows, macOS, or Linux.

## When to use

- **You install Vis and must choose a build.** Compare [native and JVM](#native-vs-jvm), then
  [install](#install-vis).
- **You want to upgrade Vis.** Read
  [Updating and selecting a track](#updating-and-selecting-a-track).
- **A fix that you need is only in a beta.** [Switch to that version](#switching-between-versions),
  and later back to the stable release.
- **You develop Vis or need the latest code from `main`.** Use the `dev` track, or
  [run on the JVM for one launch](#one-launch-jvm-override).
- **After an update, the gateway and your terminal run different versions.** Read
  [How you learn that a newer version is running](#how-you-learn-that-a-newer-version-is-running).
- **You want the desktop app.** [Open the desktop app](#open-the-desktop-app).
- **CI or a team must stay on a tested version.** [Pin an exact version](#pin-an-exact-version)
  and [verify what you download](#verify-what-you-download).
- **A desktop fix that you need is only in a beta.** Open the
  [beta desktop app](#beta-the-newest-published-beta).
- **You want Vis in a browser.** [Open the web app](#open-the-web-app) that your gateway serves.
- **You want to remove Vis.** Read [Uninstall Vis](#uninstall-vis).

To add Java or Clojure code to the engine, read
[Native builds for Java and Clojure extensions](jvm-native-image.md).

## Native vs JVM

| What matters | Native | JVM |
| --- | --- | --- |
| Best for | Daily work and many sessions | Vis development and the latest changes |
| Version track | `release` (default) or `beta` | `dev` |
| Java and Git | Not needed | Git and JDK 25+ |
| Terminal client | Prebuilt Rust binary | Rust binary built with Cargo |
| Gateway startup | About 0.7 s | About 8.6 s |
| Gateway RAM | About 122 MiB | About 566 MiB |
| RAM for each session (light use) | About 60 MiB | About 153 MiB |

Measurements are from an Apple M4 Max.

## Install Vis

On a supported Linux or macOS host, install the latest complete stable native release with `curl`
and `tar`:

```bash
curl -fsSL https://github.com/Blockether/vis/releases/download/installer/install-vis-agent | bash
```

The installer puts the `vis-agent` launcher in `~/.local/bin`. The engine, bundled Python worker,
and matching terminal client go in a release directory under `~/.local/bin/.vis-native-bundles`.
On Debian or Ubuntu, install `libasound2` or its `libasound2t64` replacement before you run the TUI.
The installer adds the command directory to your shell profile if needed. Use `--install-dir PATH` to install elsewhere.
If the native package is missing or incomplete, the installer stops rather than switching to the JVM.

To install a different track, use the same track names as `vis-agent update`:

```bash
curl -fsSL https://github.com/Blockether/vis/releases/download/installer/install-vis-agent | bash -s -- --track beta
curl -fsSL https://github.com/Blockether/vis/releases/download/installer/install-vis-agent | bash -s -- --track dev
```

CI refreshes the GitHub bootstrap assets after each successful run on `main`. Get them from the
release, not `raw.githubusercontent.com`, or run `bin/install-vis-agent` from a clone. For native
builds, the installer uses the launcher from the release you select.

### Pin an exact version

Use `--version` or `VIS_AGENT_VERSION` to install the release you tested:

```bash
curl -fsSL https://github.com/Blockether/vis/releases/download/installer/install-vis-agent | bash -s -- --version 0.2.46
# The same with an environment variable:
curl -fsSL https://github.com/Blockether/vis/releases/download/installer/install-vis-agent | VIS_AGENT_VERSION=0.2.46 bash
```

Use `0.2.46` or `v0.2.46`. The installer takes the launcher from that release and runs
`vis-agent update v0.2.46`. It stops if the release or your platform's bundle is missing.
A stable pin selects `release`, so it cannot take `--track beta` or `--track dev`.

For a beta, copy the full `beta-` tag with its 40-character commit from `vis-agent switch list`:

```bash
curl -fsSL https://github.com/Blockether/vis/releases/download/installer/install-vis-agent | bash -s -- --version beta-<commit>
```

A beta pin selects `beta`, so do not add `--track release` or `--track dev`. The installer runs
`vis-agent update beta-<commit>` to install the engine, Python, the TUI, and the web app from that
build. If the beta, `SHA256SUMS`, or a selected part is missing, the current build and track stay
in place. Vis does not substitute a newer beta.

### Choose what to install

The installer always includes the engine and Python. It adds the TUI and the web app by default.
For CI or a server that only uses `vis-agent`, omit both with `--components`:

```bash
# Only the command line, the engine and Python:
curl -fsSL https://github.com/Blockether/vis/releases/download/installer/install-vis-agent | bash -s -- --components none
# The TUI, without the web app:
curl -fsSL https://github.com/Blockether/vis/releases/download/installer/install-vis-agent | bash -s -- --components tui
# Everything, and the desktop app now:
curl -fsSL https://github.com/Blockether/vis/releases/download/installer/install-vis-agent | VIS_COMPONENTS=all bash
```

| Component | What it adds |
| --- | --- |
| `tui` | Terminal client for `vis-agent tui` |
| `web` | Web app for `vis-agent web` |
| `desktop` | Desktop app at install time |

Use `none`, `all`, or a comma-separated list. `vis-agent update` keeps your selection.
To change the selection, run `vis-agent update --components tui,web`. The update removes parts
that you leave out. If you skip `desktop`, `vis-agent desktop` downloads the app on its first run.

### Verify what you download

Releases publish SHA-256 hashes for their assets in `SHA256SUMS`. The installer checks the
`vis-agent` hash before it runs the command.
`vis-agent update` checks each archive before it unpacks the archive. A mismatch or missing entry
leaves the installed version in place. Vis warns but installs older releases that have no `SHA256SUMS`.

GitHub serves `SHA256SUMS` with the assets, so keep trusted hashes in your CI repository.
Check the installer with `sha256sum --check` and pin `vis-agent` with `--sha256` or `VIS_AGENT_SHA256`:

```bash
tag=v0.2.46
base=https://github.com/Blockether/vis/releases/download/$tag
curl -fsSLO "$base/install-vis-agent"
echo "<installer hash>  install-vis-agent" | sha256sum --check
bash install-vis-agent --version "$tag" --sha256 "<vis-agent hash>"
```

A stable `--version` or a beta tag normally gives you a launcher with a fixed hash in the release's
`SHA256SUMS`. Older betas have no launcher, so the installer uses the rolling copy, whose hash
changes when CI refreshes it. If the command fails the hash check, the installer stops before it runs it.

To check the assets yourself, put them and `SHA256SUMS` in the same directory:

```bash
tag=v0.2.46
base=https://github.com/Blockether/vis/releases/download/$tag
curl -fsSLO "$base/SHA256SUMS"
curl -fsSLO "$base/vis-agent"
sha256sum --check --ignore-missing SHA256SUMS
```

Expect `vis-agent: OK`. On macOS, use `shasum -a 256 --check --ignore-missing SHA256SUMS`.
To get the hash to pin, run `sha256sum vis-agent`.

## Updating and selecting a track

```bash
vis-agent update                          # newest build of the recorded track
vis-agent update --track release          # latest complete stable native release
vis-agent update --track beta             # latest complete native beta
vis-agent update beta-<commit>            # that published beta build
vis-agent update --track dev              # newest main source, always JVM
```

| Track | Source | Execution |
|---|---|---|
| `release` | Latest complete stable GitHub release | Native engine, gateway, workers, and TUI |
| `beta` | Published `main` commit that passed CI and native checks | Native engine, gateway, workers, and TUI |
| `dev` | Latest `main` commit | JVM engine, gateway, and workers, plus the Rust TUI |

Vis remembers the track after a successful update and leaves it alone after a failed download.
If no track is set, Vis uses `release`. Dev ignores native binaries left by another track.

Run `vis-agent update vX.Y.Z` to pin a stable version on the `release` track. A beta pin fails if Vis cannot find or
verify the complete bundle. Dev does not accept a version pin.

A native update fetches the engine, Python worker, and TUI from the same release before it replaces files.
If you select the TUI and its archive is missing, the update stops and keeps the installed build.

Before it replaces files, Vis stops an idle managed gateway unless you pass `--keep-gateway`.
A busy gateway or one you started yourself keeps running.

### Refresh an old launcher

The `v0.9.2` launcher rejects a Rust-only terminal archive and keeps the installed build.
If `vis-agent update` reports an incomplete terminal archive, [run the installer again](#install-vis).
Keep the same install directory and `VIS_HOME`. Keep `--track beta` if you want to follow beta builds.
A launcher that accepts both archive formats can update directly.
Run `vis-agent rollback` to select the previous native build, including its terminal client.

### Managed source

A native-only install does not download source. If `~/.vis/install/src` exists, a native update
needs Git to pin that checkout to the build's commit. The checkout uses a detached commit, so name
a branch if you pull manually.

If the checkout has staged, unstaged, or untracked changes, Vis stops and prints its path.
Commit or stash the changes, then retry. A dirty checkout or failed fetch leaves the source,
native build, and track unchanged.

Dev needs Git and JDK 25+. The launcher can install the Clojure CLI unless you set
`VIS_NO_AUTO_INSTALL=1`.

To use the TUI on dev, install Rust with `rustup`.
On Linux, also install `pkg-config`, `cmake`, a C toolchain, and `libasound2-dev`.
On macOS, install the Xcode command line tools.
The launcher builds the TUI from `apps/vis-tui-rs` in the same source checkout with
`cargo build --locked --release -p vis-tui` on each launch. Cargo builds again only when the sources changed.

To run local edits outside the installed tracks, use `clojure -M:vis`
in your checkout. To build those edits, use `clojure -T:build native`.

### How you learn that a newer version is running

Your TUI can stay open through an update, and your gateway can run on another computer. If the
versions differ, the terminal client prints one line per run, the TUI adds a header notice, and
`vis-agent gateway status` names both versions. You can keep working or run `vis-agent update`
on the machine with the older release.

## Switching between versions

Use `update` to follow a track. Use `switch` to choose a build, including an older one:

```bash
vis-agent switch list                     # installed build, tracks and published versions
vis-agent switch release                  # newest stable release
vis-agent switch beta                     # the beta the installer index selects today
vis-agent switch v0.2.46                  # that stable release
vis-agent switch beta-<commit>            # that published beta build
vis-agent switch 21c032c                  # the published beta of that commit
vis-agent switch dev                      # newest main source, always JVM
```

`switch list` marks the installed build and shows its track, the available tracks, and published
releases and betas. Vis needs GitHub for the published lists and for short commit lookups. If GitHub
lookup fails, give a version or the full 40-character commit.

Use 7 to 40 hexadecimal characters for a published beta commit. If zero or multiple betas match,
Vis installs nothing. Use a version rather than a commit to name a stable release.

Vis remembers the switch for later launches. Versions share configuration, sessions, and extensions,
so switching back costs only the download. `--keep-gateway` works as it does for `update`.

## One-launch JVM override

With JDK 25+, pass `--jvm` to select the JVM gateway without changing tracks.
The terminal client still runs as a Rust binary. For example:

```bash
vis-agent tui --jvm
# Equivalent:
vis-agent --jvm tui

# Start a foreground gateway on the JVM:
vis-agent gateway start --jvm
# Equivalent:
vis-agent --jvm gateway start
```

The launcher looks in `~/.vis/install/src` first. A launcher in a checkout can use its own source
instead, as in `./bin/vis-agent tui --jvm`. If an installed launcher has no source, it tells you to
run `vis-agent update --track dev`. The flag does not download source and is not an update option.

For gateway status and control commands, `--jvm` applies to the local command, not the running or
remote daemon. Vis passes arguments after `--` or `python uv` through unchanged.

## Terminal gateway lifecycle

`vis-agent tui` reuses a compatible local gateway or starts one on the selected runtime.
Native installations start native gateways. Dev and `--jvm` start JVM gateways. Vis does not stop
an existing compatible gateway to change its runtime.

A JVM gateway takes longer to start. After 15 seconds, the TUI command prints the boot log path
under `~/.vis/logs/`. If the gateway exits before it is ready or takes more than 10 minutes, the
command stops and shows the last lines of the log.

A managed gateway stops when the last client disconnects and no work remains. For example, closing
one TUI leaves a second TUI, an open Companion, or an active turn running. A manually started
gateway keeps running.

With `--gateway` or `VIS_GATEWAY_URL`, the TUI connects without starting or stopping a local
gateway. If your shell profile sets `VIS_GATEWAY_URL`, unset it to restore automatic startup.
The standalone `vis-tui` command also only connects. Read the last `bundle=` field in
`vis-agent-native.build` next to the launcher. With a launcher from a Git checkout, find the record
in `${VIS_HOME:-$HOME/.vis}/install` instead. Run `vis-tui` from that release directory under
`.vis-native-bundles`.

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

If the gateway does not issue a launch code, Vis prints the plain address and the reason.
For example, the gateway may reject the token or be too old to issue a code. Open that address. Connect on the connection screen and enter the gateway's token
if the app asks for it.

With `--no-open`, open the printed address yourself or pass it to a script. A script can replace
the host with `localhost` and keep the rest of the address.

`--pair` prints the same link, token, and QR code as `vis-agent gateway start --pair`.
Without `--host`, the command starts the gateway on an address your phone can reach.
Use `--advertise` to set the address in the pairing link.

Voice input needs HTTPS or a local address such as `localhost` or `127.0.0.1`. Browsers block the
microphone on other `http://` addresses, such as a WSL address opened from Windows. In Chrome,
you can allow that address:

1. Open `chrome://flags/#unsafely-treat-insecure-origin-as-secure`.
2. Add the web app address, for example `http://172.20.1.2:7890`.
3. Set the flag to **Enabled** and restart Chrome.

### Choose the gateway address

`--host` and `--port` select the gateway. The defaults are `127.0.0.1` and `7890`.

| If | `vis-agent web` |
| --- | --- |
| The gateway answers at that address | Uses it |
| No gateway runs | Starts one there |
| An unused managed gateway runs at another address | Restarts it at the requested address |
| The gateway runs at another address and either another Vis session uses it or you started it with `vis-agent gateway start` | Leaves the gateway where it is and tells you how to open the app there |
| A different gateway answers at the address, or the host is another machine | Opens that gateway's web app |

For a local gateway, the command uses the token of the current Vis home. If a gateway on another
machine requires a token, set `VIS_GATEWAY_TOKEN`.

A gateway bound to `0.0.0.0` or a network address requires a token even in your own browser.
For other devices, the command prints reachable addresses. To get the token to enter there,
run `vis-agent gateway pair`.

### Get the web app

Release and beta bundles include a web app that `vis-agent update` installs beside the runtime.
You do not need Node.js. If the web app is missing, `vis-agent web` downloads the copy for your build.

On dev, the first `vis-agent web` builds the app with Node.js and npm. Later runs rebuild only when
the Companion sources change. A running gateway serves the new build without a restart. To serve
a different build, set `VIS_WEB_DIR` to the directory with its `index.html` before the gateway starts.
To change the name, logo, or theme, read [White label](white-label.md).

<a id="windows-app"></a>

## Open the desktop app

Run the gateway on the computer with your projects. Use macOS, Linux, or
[Linux in WSL2](https://learn.microsoft.com/en-us/windows/wsl/install) on Windows. For a local WSL2
gateway, enable localhost forwarding.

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

Each beta has the same installers on its [GitHub prerelease](https://github.com/Blockether/vis/releases).
A beta installer installs as the same app as the stable package. On macOS or Linux, use
[`vis-agent desktop --track beta`](#beta-the-newest-published-beta) to keep both.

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

### macOS and Linux launcher

```bash
vis-agent desktop                  # use the track selected by vis-agent update
vis-agent desktop --update         # check for a release or beta update, or rebuild dev
vis-agent desktop --track release  # download and open stable for this launch
vis-agent desktop --track beta     # download and open the newest beta for this launch
vis-agent desktop --track dev      # build and open your current source checkout
vis-agent desktop --no-gateway     # open the app without the local gateway
vis-agent desktop --help
```

`--track` changes the desktop track for one launch, not the engine track. With no installed track,
a source-only checkout uses dev. Otherwise the default is release.

On macOS, if you can write to `/Applications`, each installation, update, or dev build refreshes
its copy there. Launchpad, Spotlight, and the Dock open that copy. The app names are `Vis.app`,
`Vis Beta.app`, and `Vis Dev.app`.

The launcher leaves apps from other publishers alone. Before opening Vis, it closes a running
copy of Vis from `/Applications`. To choose another folder, set `VIS_APPLICATIONS_DIR`. An empty
value turns the copy off.

### Release: download and reuse

The stable launcher downloads the universal macOS app for Apple silicon and Intel, or the Linux
AppImage for x64 or ARM64. You need `curl` and network access. On macOS, the launcher copies
`Vis.app` from the signed disk image to the cache. On Linux, the AppImage extracts itself without
FUSE, but still needs a graphical desktop and the app's system libraries.

Later launches reuse the cache without contacting GitHub. `vis-agent update` updates an installed
release app with the engine, but does not add the app if you do not have it.

`--update` checks for a newer stable app and downloads it if it is not cached. If the download or
installation fails, Vis keeps your app and the engine update still succeeds. Retry or omit
`--update` to open the existing copy. Vis downloads missing cached executables again.

### Beta: the newest published beta

The launcher gets the desktop app for the build that `vis-agent update --track beta` installs.
It reuses the cache until `--update` finds a newer beta, or `vis-agent update --track beta` refreshes
an installed beta app. Vis keeps the stable and beta caches separate.

If the newest beta has no app for your platform, Vis reports the missing app and keeps the cached
beta. Use `--track release` to open the stable app.

### Dev: build from source

Each dev launch builds the web bundle and the native app, including uncommitted changes. It uses
`~/.vis/install/src` if present or the checkout that contains `bin/vis-agent`. A failed build never
opens an older app, and dev never downloads a release app.

Before you launch dev, install these tools:

- Node.js 20 or newer with npm.
- Rust 1.85 or newer with Cargo.
- On macOS, Xcode and its command-line tools.
- On Linux, a C and C++ toolchain, the WebKitGTK 4.1 development packages, and `xdg-utils`.

The [desktop build workflow](https://github.com/Blockether/vis/blob/main/.github/workflows/desktop-companion.yml)
lists the Ubuntu packages. Some tools require administrator access. Dependency downloads need
network access, and the first native build can take many minutes. Later builds still run but reuse
the npm and Rust caches.

The launcher runs `npm ci`, `npm run build`, and `npm run package:desktop -- --dev` in
`apps/vis-companion`. The commands reinstall `node_modules` and replace build outputs. The app
runs on your machine's architecture, has a separate identity from stable, and needs no release
signing credentials. `desktop --update` also builds the current checkout. To get newer source first,
run `vis-agent update --track dev`.

### Cached files and pairing

| Track | Folder |
| --- | --- |
| Release | `~/.vis/install/desktop/<platform>/<version>/` |
| Beta | `~/.vis/install/desktop/beta/<platform>/<version>-beta.<commit>/` |
| Dev | `~/.vis/install/desktop/dev/<platform>/<version>.<build>/` |

Each folder respects `VIS_HOME`. You do not need administrator access to install there.

Only one desktop app runs at a time. If your selected version is open, Vis brings it to the front.
Otherwise Vis closes the running app and opens the selected version. It deletes other cached
versions on the selected track. Other tracks keep their files, and Vis downloads deleted release
or beta apps again when needed.

If no local gateway runs, the launcher starts one in the background through the installed engine.
It keeps running until you quit the app and no other clients or work remain. A gateway you started
with `vis-agent gateway start` keeps running.

The desktop launcher does not start a local gateway with `--no-gateway`, without an installed
engine, or when `--gateway` or `VIS_GATEWAY_URL` names another gateway. An explicit gateway also
bypasses local startup in the TUI and `vis-agent web`.

On the first launch, add the local machine with `http://127.0.0.1:7890` and an empty bearer token.
For another machine, use its URL and bearer token. See
[Desktop and mobile setup](quickstart.md#connect-an-app) for connection options.

## Automatic native betas

After CI passes for a push to `main`, the Beta Native workflow builds the latest passing commit. A newer
successful run cancels an older beta build. Betas use the stable native build and test workflow
for Linux x86-64, Linux ARM64, and macOS ARM64. They also use the stable desktop packaging for
macOS, Windows, and Linux.

Each build has an immutable `beta-<commit>` tag. The prerelease stays a draft until:

- Native tests, SDK checks, TUI checks, and desktop packaging pass.
- All six engine and TUI archives, the web app, and all six desktop installers exist and are not empty.

A failed or cancelled build leaves the last published beta in place. Betas never replace the
latest stable GitHub release or publish mobile apps.

## Uninstall Vis

Without `--keep-data`, `vis-agent uninstall` deletes `~/.vis`, including your sessions, settings,
and provider credentials. Copy `~/.vis` first if you need that data. Use `--dry-run` to see the list before
you remove anything:

```bash
vis-agent uninstall --dry-run     # show the list and change nothing
vis-agent uninstall               # show the list, then ask before it removes
vis-agent uninstall --keep-data   # remove the installation, keep sessions and settings
```

A script or CI job must pass `--yes`. Vis stops the gateway, closes the desktop app, and removes:

- `vis-agent` and the runtime beside it.
- Copies of the Vis app in `/Applications`.
- Desktop data in `~/Library` on macOS, or `~/.local/share`, `~/.config`, and `~/.cache` on Linux.
- The installer's `PATH` entry, unless other commands share the folder.
- `~/.vis`, or only `~/.vis/install` with `--keep-data`.

The launcher in a source checkout stays. Use your package manager to remove a desktop app you
installed from a `.deb` or `.msi`. If you set up a gateway service, disable it and remove its unit
file, because it fails on the next start.

## Files

| Path | Contents |
|---|---|
| `~/.local/bin/vis-agent-native` | Installed native engine |
| `~/.local/bin/vis-agent-python/` | Bundled Python worker and interpreter |
| `~/.local/bin/vis-tui` | Matching native terminal client |
| `~/.local/bin/vis-web/` | Web app that the gateway serves |
| `~/.vis/install/desktop/` | Desktop apps by platform and version, with `beta/` and `dev/` subfolders |
| `~/.vis/install/track` | Track for later launches |
| `~/.vis/install/src` | Managed dev checkout at a detached `main` commit |
| `~/.vis/install/ref` | Commit pinned by the last dev update |
| `~/.vis/install/vis-agent-native` | Native engine for a launcher in a checkout |

The `vis-agent-native.build` file beside each native engine records the version, commit, track,
and timestamp. `vis-agent --version` prints the version. `VIS_HOME` overrides `~/.vis`.
`vis-agent --measure` prints startup timings. `--jfr` saves Java Flight Recorder profiles.

## Native bundles

```text
vis-agent-<os>-<arch>.tar.gz
├── vis-agent
├── vis-agent-native
├── vis-agent-native.build
├── vis-agent-python/
└── install-vis-agent

vis-tui-<os>-<arch>.tar.gz
└── vis-tui
```

Use the GraalVM CE version in `.graalvm-version` and about 32 GB of RAM. Run `bin/release-native`
to build and smoke-test the assets your host supports. On Apple silicon, the script builds macOS
natively, Linux ARM64 in a container, and Linux x86-64 through Rosetta.

Enable Rosetta in Docker Desktop or podman. The build rejects qemu. Set `VIS_CONTAINER_CONNECTION`
and `VIS_CONTAINER_CLI` to choose the container machine and engine. If your platform has no native
bundle, use dev.

## See also

- To add Java or Clojure to the engine, read [Native builds for Java and Clojure extensions](jvm-native-image.md).
- To connect a client to your sessions, follow [Connect an app](quickstart.md#connect-an-app).
- To change settings or the state directory, read [Configuration](configuration.md).
