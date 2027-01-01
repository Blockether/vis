# vis-companion

Companion is the Vis gateway's desktop, web, Android and iOS client. It shares
the TUI's gateway (`crates/gateway/vis-gateway-server/`) and uses React 19, Tailwind CSS v4
and Capacitor 8. Native push uses the [notification relay](../../crates/relay/README.md).

## What it does

| Feature | Behavior |
| --- | --- |
| Pairing | Scan the QR from `vis-agent gateway pair`, open `vis://gateway?url=…&token=…`, or paste the URL and bearer token. |
| Sessions | List, create and open sessions. Send turns and follow replies on the [attachment stream](../../resources/vis-docs/sessions-api.md#attach-to-live-sessions). |
| Voice dictation | Upload WAV and follow `GET /v1/sessions/:sid/voice/jobs/:id/events`. Match events by the `voice.job` name. The job stream is separate from session events and shows upload and transcription progress separately. |
| Settings | Read `GET /v1/settings?channel=all`. The gateway saves toggles for both Companion and TUI. |
| Themes | The app saves the choice locally. The catalog is in `src/lib/themes.generated.{css,ts}`. |
| Space colours | The gateway saves each Space's palette token. `src/lib/space-colors.generated.ts` and `src/lib/themes.generated.css` keep hues consistent across themes and devices. |
| Multiple gateways | Save and switch between gateways over LAN, Tailscale or cloudflared. |

## Connect from anywhere: Tailscale or cloudflared

For Tailscale, join both devices to one tailnet. Run on the host.

```sh
vis-agent gateway start --host 0.0.0.0 --require-token --pair
```

The QR prefers the Tailscale `100.x` address outside the LAN. `0.0.0.0` binds
all IPv4 interfaces. Use `--host 100.x.y.z` to bind only Tailscale.

With cloudflared, tunnel to the loopback gateway.

```sh
vis-agent gateway start --host 127.0.0.1 --require-token --pair   # note the token it prints
cloudflared tunnel --url http://127.0.0.1:7890              # prints https://<name>.trycloudflare.com
```

Keep `--require-token` on. Enter the tunnel URL and gateway token in manual pairing.

## Develop

```sh
cd apps/vis-companion
npm install
npm run dev        # web at http://localhost:5273
npm run build      # type-check + production bundle into dist/ (React Compiler on)
npm run lint       # Oxlint (.oxlintrc.json), React Compiler, React Doctor and the design checks
npm run perf       # released bundle with the memory overlay at http://127.0.0.1:5274
```

## Components

Use the controls in `src/components`. Do not make a control in a scene.
Add a new control the shadcn/ui way (`components.json`):

- One folder for each: `src/components/<Name>/<Name>.tsx`. Import it as
  `@/components/<Name>/<Name>`.
- Give the looks with `cva`, with the props `variant` and `size`. Join classes
  with `cn()` from `@/lib/utils`.
- Use `forwardRef`, `asChild` (Radix `Slot`) and the shadcn names for state:
  `pressed`, `checked`, `open`, `value`, with `on...Change`.
- Use the color names of `src/index.css`. They come from the themes, so each
  theme paints the control. Do not write a hex color. Corners are square.
- Put a hook, a context or a `cva` result in a `.ts` file next to the component,
  so that Fast Refresh can update the view without losing local state.

`npm run lint` starts Oxlint first. All projects share the rules in `tools/oxlint.json`.
`.oxlintrc.json` adds the rules of this app; put the reason next to each rule that is off.

React Doctor 0.9.23 can crash on `useState<T>()`. Write `useState<T | undefined>(undefined)`.

The lint command also checks TSX exports with the TypeScript parser. Export components,
types and stable literal constants from these modules. Import values from their
owner instead of re-exporting them through a component file. A changed literal
can still make Vite reload an importer. Run `node scripts/refresh-lint.mjs`
to check just these boundaries.

The start chunk must not hold the chat engine, because the session list waits for it.
`node scripts/start-chunk-lint.mjs` follows the static imports of `src/main.tsx` and
prints the import that brings the engine in. Load such a screen with `splitScreen`.

## Testing

```sh
npm test                            # the whole suite, the way CI runs it
npm run test:transcript             # transcript components and the session screen
npm test -- --project unit          # skip the toolchain tests
npm test -- --project scripts       # only the toolchain tests
npm test -- <file>                  # one file while you work
npm run typecheck                   # tsc over the app and its tests
```

| Test | What to check |
| --- | --- |
| Behavior (default) | Use Testing Library to check role, accessible name and state. Follow `src/components/ToggleGroup/ToggleGroup.test.tsx`. Add `// @vitest-environment jsdom` when a file needs a DOM. Other tests use Node. |
| Appearance | Run `npm run dev` and look at the change in each theme that you change. |

Keep each test in one layer. Use text to find controls and test their behavior.
Skip assertions on copy, markup via `toContain`, class names or computed styles.
Skip source reads with `?raw` or `readFileSync`.

### How the suite runs

| Vitest project | Coverage | Pool |
| --- | --- | --- |
| `unit` | All `*.test.ts` and `*.test.tsx` under `src` | `vmForks` |
| `scripts` | Toolchain scripts | Separate processes for the native bundler |

With `vmForks`, files share processes and keep separate module registries and
DOMs. Neither project needs a browser.

### Serial tests

Vitest runs one file at a time. `findBy*` and `waitFor` time out after 5 seconds.
Tests time out after 15 seconds.

## Find what uses memory

The memory overlay starts off. It tracks registrations after page load and adds
overhead, so compare readings with the overlay on.

| Where | Turn it on and off |
| --- | --- |
| Builds with `VITE_VIS_MEMORY_OVERLAY=1` | In **Settings** → **Application** → **Diagnostics**, select **Show memory overlay** to reload with it on, or **Hide memory overlay** to turn it off. |
| Web | Open `?perf=1`. The browser remembers until you use `?perf=0` or turn it off in the overlay. |
| From this directory | Serve a web build with the overlay always on. |

```sh
npm run perf       # build the released bundle with the overlay, then serve it
```

`npm run perf` builds the same code as `npm run build` into `dist-perf/`
with source maps and no minification. It serves http://127.0.0.1:5274 and
connects automatically to a local gateway if one is running.

| View | What it shows |
| --- | --- |
| Counters | JS heap, page elements, event listeners, listeners on removed elements, intervals, pending timeouts, observed elements and object URLs. Red flags a registration on a removed element. |
| Memory by session | Rows are sessions. Columns include `transcript`, `session`, `session attaches` and `stream listeners`. The open session gets an outline and bold name. Cells estimate cached bytes. **Show items** gives counts. |
| Listeners | Select **Set baseline**, then use the app, for example by opening and leaving ten sessions. The overlay shows growing listener sources and the functions that added them. |
| **Copy report** | Copy all numbers as JSON for issues or comparisons. |

Use a browser heap snapshot for exact retained sizes. Only Chromium reports
JS heap. WebKit, including Safari and the macOS app, shows “Not reported” and
still shows the other counters and heatmap.

## Native builds

Capacitor creates ignored `android/` and `ios/` projects on demand.

```sh
npm run build
npm run add:android && npm run android   # needs Android Studio / SDK
npm run add:ios && npm run ios           # needs Xcode (macOS)
```

Install optional ML Kit scanning on devices. On the web, paste the pairing link.

```sh
npm install @capacitor-mlkit/barcode-scanning
```

## Release the companion app

A Vis release starts the mobile workflow after the main release succeeds.
For an app-only release at the same version, commit and push first. Use a
clean `main` matching `origin/main`.

```sh
npm run release:mobile -- --dry-run
npm run release:mobile
```

The command tags `origin/main` with immutable `companion-vX.Y.Z-build.N` to
release both stores. `N` is the commit count. It skips tagging if `vX.Y.Z`
already points to `HEAD`. Let the command tag the commit, and submit each build
through one release path.

```sh
npm run release:ios:store -- --no-upload
npm run release:android:store -- --no-upload
```

`scripts/version.mjs` copies `[workspace.package] version` from root `Cargo.toml`
to the package manifests.

| Store field | Source |
| --- | --- |
| `CFBundleShortVersionString` / Android `versionName` | Workspace version, mirrored through `package.json` on Android |
| `CFBundleVersion` / Android `versionCode` | `git rev-list --count HEAD`, strictly increasing and shared by both stores |

Before a manual Xcode archive, run the iOS release script with `--prepare`.
It builds the web bundle, syncs Capacitor and writes the archive's version
settings to `App.xcodeproj`.

```sh
open ios/App/App.xcworkspace   # scheme App, destination "Any iOS Device (arm64)"
```

Xcode manages distribution certificates for the configured team.
`-allowProvisioningUpdates` creates missing profiles. Artifacts go to `build/ios/`.

For API-key upload authentication, set these variables.

```sh
export VIS_ASC_KEY_ID=XXXXXXXXXX
export VIS_ASC_ISSUER_ID=xxxxxxxx-xxxx-xxxx-xxxx-xxxxxxxxxxxx
export VIS_ASC_KEY_PATH=~/.appstoreconnect/private_keys/AuthKey_XXXXXXXXXX.p8
```

You can also set `VIS_ASC_APPLE_ID` and `VIS_ASC_APP_PASSWORD`. Otherwise
`xcodebuild -exportArchive` uses **Xcode → Settings → Accounts**.

### TestFlight audiences

```sh
npm run release:ios:store                          # internal groups AND the public link
npm run release:ios:store -- --audience all        # the default, spelled out
npm run release:ios:store -- --audience internal   # team only, no Beta App Review
npm run release:testflight                         # same distribution step for the LAST uploaded build
```

| Audience | Distribution |
| --- | --- |
| `--audience all` (default) | External groups plus internal groups without automatic builds |
| `--audience internal` | Internal only, with no Beta App Review |

Unknown values fail before the build. External distribution waits for App Store
Connect processing, adds the build to **Public** by default and submits it for
Apple's Beta App Review. The script prints the [public test link](https://testflight.apple.com/join/4anYT4Wk)
after distribution. To use the existing **External Testers** group, run:

```sh
node scripts/testflight.mjs --group "External Testers"
```

Beta metadata must match `primaryLocale`, which the script reads instead of
defaulting to `en-US`. If `betaAppReviewSubmissions` reports missing
`betaAppLocalizations`, check the locale.

## Release to Google Play (Android)

With publication frozen in `scripts/android-publish-freeze.mjs`,
`release:android:store` blocks uploads and CI skips Play and Firebase.
`--no-upload`, `--tracks` and iOS releases still work. Only the release owner
can lift the freeze.

```sh
npm run release:android:store                             # signed .aab → EVERY tester track
npm run release:android:store -- --track all              # the default, spelled out
npm run release:android:store -- --track internal         # one channel only
npm run release:android:store -- --track beta,production  # any subset, comma-separated
npm run release:android:store -- --no-upload              # stop at the signed .aab
npm run release:android:store -- --track beta --rollout 0.1          # staged 10%, one track
npm run release:android:store -- --reuse-existing --build 4090 --track alpha  # no rebuild
npm run release:android:store -- --tracks                 # what each track serves today
```

| Option | Behavior |
| --- | --- |
| `--track` | Takes comma-separated names and defaults to `all`. The script queries Play for testing tracks, rejects unknown names before the build and updates selected tracks in one transaction. Name `production` explicitly to include it. |
| `--rollout` | Requires exactly one track. |
| `beta` | Open testing with a [public opt-in link](https://play.google.com/apps/testing/com.blockether.viscompanion) once live |
| `internal` | Up to 100 named testers |
| `alpha` | Closed testing |

If Play says “Only releases with status draft may be created on draft app”,
upload with `--draft`. Complete the store listing and App content declarations
in Play Console before publishing.

```sh
npm run release:android:store -- --track beta --draft
```

`scripts/android-prepare.mjs` writes the versions, signing configuration,
`sdk.dir` and the barcode plugin's minimum SDK to the generated project.

R8 removes unused code from the release app. The Firebase APK is a debug build and keeps it all.
JavaScript calls plugins by name, which R8 does not see: `scripts/android-shrink.mjs` stops CI and
the release if a plugin class or method is gone. If a library finds its own classes by name, add a
rule to `native/android/release-rules.pro`.
Keep both credentials in the macOS login keychain and out of the repo.

```sh
npm run secrets keystore create                # upload key, once, 30-year validity
npm run secrets play <service-account.json>    # Play Developer API access
npm run secrets doctor                         # what is configured
```

Google Play signs bundles with its app-signing key. The upload keystore
authenticates uploads. Back it up with `npm run secrets export-keystore` before
replacing a machine. In Play Console, grant the service account testing-track
release permission.

Gradle needs a stock JDK 21 for Capacitor 8's `source 21`. Some vendor
`jlink` builds fail AGP's JdkImageTransform. The script finds a JDK or reports
it missing. Install one with `sdk install java 21.0.11-tem`.

## Automatic releases

Follow the [root release instructions](../../docs/RELEASE.md) for a matching,
immutable annotated `vX.Y.Z` tag. The workflow verifies source and builds
native artifacts in parallel, so a separate native dry run is optional.
Artifacts stay in a private draft until verification allows store delivery
and stable publication.

| Desktop packaging | Details |
| --- | --- |
| Workflow | `.github/workflows/desktop-companion.yml` packages the web bundle with [Pake](https://github.com/tw93/pake). All supported installers must exist before publication. **Run workflow** from a branch saves artifacts without publishing. |
| macOS | Universal Intel and Apple silicon `.dmg` on a self-hosted runner. Local builds require Xcode. |
| Linux | x64 and ARM64 `.deb` and `.AppImage` on native GitHub-hosted runners. Local builds require WebKitGTK. |
| Windows | x64 `.msi` on `windows-2022` and ARM64 `.msi` on `windows-11-arm`. Local builds need Visual Studio Build Tools with **Desktop development with C++** and WebView2. |
| Local build | Install Rust, then run `npm run build` and `npm run package:desktop`. Find installers in `build/desktop/` and flags and asset names in `scripts/desktop-package.mjs`. |
| Cache | Cargo uses `build/desktop-target/` or `CARGO_TARGET_DIR` separately from npx. CI keys it by OS, architecture, compiler and Pake version. Cold builds compile dependencies. Cache hits still run compilation, signing and notarization checks. |

[Desktop setup](../../resources/vis-docs/distributions.md#open-the-desktop-app)

For an app-only build, commit and push, then run these commands.

```sh
npm run release:mobile -- --dry-run
npm run release:mobile
```

`.github/workflows/mobile-release.yml` uses the same scripts as local releases
for TestFlight audiences and Android testing tracks. Publishing controls apply.
Missing credentials can skip an optional platform in app-only releases and
fail full product releases.

Before retrying, look up the exact version and build. If uploaded, wait for
review or retry TestFlight distribution with `release:testflight`. On Android,
`--reuse-existing --build N` promotes the uploaded build without rebuilding.
Check TestFlight's external build state and Play Console's **Publishing overview**
before notifying testers. Store review and Apple notarization are external waits.

| Secret | Value |
| --- | --- |
| `VIS_ASC_KEY_ID`, `VIS_ASC_ISSUER_ID`, `VIS_ASC_KEY` | App Store Connect API key (`VIS_ASC_KEY` is the `.p8` *contents*) |
| `VIS_IOS_TEAM_ID` | Apple team id |
| `VIS_PLAY_SERVICE_ACCOUNT` | the service-account JSON |
| `VIS_ANDROID_KEYSTORE` | `npm run secrets export-keystore \| base64` |
| `VIS_ANDROID_KEYSTORE_PASSWORD`, `VIS_ANDROID_KEY_ALIAS`, `VIS_ANDROID_KEY_PASSWORD` | as generated |
| `VIS_ANDROID_GOOGLE_SERVICES` | `google-services.json` — only needed for Android push |

## Layout

```
src/
  lib/
    gateway.ts    REST + SSE client (bearer auth, fetch-stream SSE)
    pairing.ts    parse vis:// pairing links
    storage.ts    Capacitor Preferences (localStorage fallback) — saved gateways
    scan.ts       optional QR scanning
    deeplink.ts   vis:// app-open handler
    types.ts      gateway wire shapes
  scenes/         what talks to a gateway: Sessions · Session · Settings · …
  components/     what takes its data by props, one folder for each
  App.tsx         shell, tab bar, connection state
```
