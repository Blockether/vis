#!/usr/bin/env node
/**
 * Package the built companion (`dist/`) as a DESKTOP app with Pake.
 *
 * The companion is one web bundle; Pake (https://github.com/tw93/pake) wraps that
 * local bundle in a Tauri window, so the desktop app is the SAME build the phone
 * gets and needs no hosted web origin — the app talks to a gateway the user pairs,
 * exactly like the mobile app. `--use-local-file` is what makes it self-contained.
 *
 * ONE installer per (platform, target) lands in `build/desktop/` under a release
 * asset name that carries the product version, platform and arch:
 *
 *   macOS    vis-companion-<v>-macos-universal.dmg     (Apple silicon + Intel)
 *   Linux    vis-companion-<v>-linux-x64.deb / .AppImage
 *   Linux    vis-companion-<v>-linux-arm64.deb / .AppImage
 *   Windows  vis-companion-<v>-windows-x64.msi / windows-arm64.msi
 *
 * A release tag runs this on each OS runner (.github/workflows/desktop-companion.yml)
 * and attaches the files to the GitHub Release. Locally:
 *
 *   npm run build && npm run package:desktop         # release installers
 *   npm run build && npm run package:desktop -- --dev # unsigned host-only app
 *   npm run package:desktop -- --live                 # dev app that shows `npm run dev`
 *
 * Dev uses a separate app identifier and `build/desktop-dev/` output directory.
 * Live has its own identifier and `build/desktop-live/`, so it runs next to them.
 * It does not need release signing credentials or cross-compilation targets.
 * The live app is a dev app whose window loads the Vite dev server (LIVE_URL)
 * instead of `dist/`, so web changes show in the window without a new build.
 * Rust changes in `native/desktop/` still need a new build.
 *
 * Pake needs Node >= 20 and a Rust toolchain (>= 1.85); on Linux the webkit2gtk-4.1
 * dev packages the workflow installs. Windows needs the MSVC C++ build tools and
 * WebView2. Invoke this script through npm on Windows. On macOS the app bar is the
 * title bar: `--hide-title-bar` lays the traffic lights over the page, the host moves
 * them to the centre of the bar's row (TRAFFIC_LIGHTS), and the bar starts after them
 * (`titlebar:` in `index.css`). Pake's `--app-version` is what the OS shows as the app version.
 */
import { spawnSync } from 'node:child_process';
import { copyFileSync, existsSync, mkdirSync, readFileSync, renameSync, rmSync, writeFileSync } from 'node:fs';
import { join, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';
import { xSearchPlan } from '../src/plugins/x-search.ts';
import { browserScript } from './browser-script.ts';
import { withBrowserExchange } from './browser-exchange.mjs';
import { checkDesktopDist, checkDesktopPake, runAuditedPake } from './desktop-license.mjs';
import { appDir, syncPackageVersion } from './version.mjs';

export const PAKE_VERSION = '3.15.7';
export const APP_NAME = 'Vis';
export const ICON = join(appDir, 'native-assets', 'ios', 'AppIcon-512@2x.png');
export const OUT_DIR = join(appDir, 'build', 'desktop');
/** The Vite dev server; see `server` in `vite.config.ts`. */
export const LIVE_URL = 'http://127.0.0.1:15273';

/** Release installers, or a single host-native dev installer; refuse other hosts. */
export function desktopTargets(platform, arch, dev = false) {
  if (platform === 'win32' && ['x64', 'arm64'].includes(arch))
    return [{ targets: arch, ext: 'msi', asset: `windows-${arch}` }];
  if (!['darwin', 'linux'].includes(platform) || !['x64', 'arm64'].includes(arch)) {
    throw new Error(`no desktop target for platform ${platform}/${arch}`);
  }
  if (platform === 'darwin')
    return dev
      ? [{ targets: 'dmg', ext: 'dmg', asset: `macos-${arch}` }]
      : [{ targets: 'universal', ext: 'dmg', asset: 'macos-universal' }];
  if (dev) return [{ targets: 'appimage', ext: 'AppImage', asset: `linux-${arch}` }];
  return [
    { targets: 'deb', ext: 'deb', asset: `linux-${arch}` },
    { targets: 'appimage', ext: 'AppImage', asset: `linux-${arch}` },
  ];
}

/**
 * The Windows ARM64 MSI as Tauri names it. Pake 3.15.7 looks for `_aarch64_` instead and
 * fails after the signed build (fixed in Pake 3.22.0), so packaging takes this file.
 */
export const windowsArm64Msi = (cargoTargetDir, version) =>
  join(
    cargoTargetDir,
    'aarch64-pc-windows-msvc',
    'release',
    'bundle',
    'msi',
    `${APP_NAME}_${version}_arm64_en-US.msi`,
  );

/** Release asset name for one installer: `vis-companion-<version>-<platform-arch>.<ext>`. */
export const assetName = (version, target) =>
  `vis-companion-${version}-${target.asset}.${target.ext}`;

/** The Pake invocation for one target: every flag the desktop app is built with. */
export function pakeArgs({ distDir, version, target, icon = ICON, dev = false, live = false }) {
  return [
    ...(live ? [LIVE_URL] : [distDir, '--use-local-file']),
    '--name',
    APP_NAME,
    '--identifier',
    `com.blockether.viscompanion.desktop${live ? '.live' : dev ? '.dev' : ''}`,
    '--app-version',
    version,
    '--icon',
    icon,
    '--width',
    '1280',
    '--height',
    '800',
    // macOS signs the app with the hardened runtime, which denies capture unless the
    // build carries the matching entitlement. These flags make Pake write an
    // entitlements.plist for the microphone and the camera; other hosts ignore them.
    '--microphone',
    '--camera',
    // Only macOS has the overlay title bar; Pake ignores the flag elsewhere with a warning.
    ...(target.ext === 'dmg' ? ['--hide-title-bar'] : []),
    '--targets',
    target.targets,
    ...(target.targets === 'universal' ? ['--multi-arch'] : []),
  ];
}

/**
 * The save panel. Tauri's own dialog plugin uses the same crate and features: GTK 3 on
 * Linux, the system panels on macOS and Windows.
 */
export const RFD_DEPENDENCY = 'rfd = { version = "0.15", default-features = false, features = ["gtk3"] }';

/** Vis's own commands in `native/desktop/artifact.rs`. */
export const ARTIFACT_COMMANDS = [
  'open_xlsx',
  'reveal_artifact',
  'reveal_kept_artifact',
  'save_artifact_as',
  'open_remote_artifact',
];

/** Vis's own commands in `native/desktop/engine.rs`. */
export const ENGINE_COMMANDS = [
  'engine_status',
  'engine_run',
  'engine_progress',
  'engine_stop',
  'engine_gateway_start',
  'engine_gateway_log',
  'engine_gateway_running',
  'engine_gateway_token',
  'engine_latest',
];

/** Vis's own commands in `native/desktop/proxy_browser.rs`: the browser for private links. */
export const PROXY_BROWSER_COMMANDS = ['proxy_browser_available', 'proxy_browser_open', 'proxy_browser_clear'];

/** Vis's own commands in `native/desktop/browser_panel.rs`: the page in a child webview. */
export const BROWSER_PANEL_COMMANDS = ['browser_panel_open', 'browser_panel_update'];

/** Each Vis module with commands, in the order of its registration. */
const HOST_MODULES = [
  ['artifact', ARTIFACT_COMMANDS],
  ['engine', ENGINE_COMMANDS],
  ['proxy_browser', PROXY_BROWSER_COMMANDS],
  ['browser_panel', BROWSER_PANEL_COMMANDS],
];

/** The start of the Tauri feature list in Pake's Cargo.toml, and the list itself. */
const TAURI_FEATURES = /^(tauri = \{[^}\n]*features = \[)([^\]]*)\]/m;

// Tauri's devtools feature opts every webview in by default. Keep the shell and
// private-link windows out. Only Browser's child WebviewBuilder opts in.
function disableWindowDevtools(source) {
  const constructor = /(WebviewWindowBuilder::new\([^\n]*\))(?:\n        \.devtools\(false\))?/g;
  if (!source.match(constructor)) throw new Error('Desktop window builder changed');
  return source.replace(constructor, '$1\n        .devtools(false)');
}

/** The Pake line that creates the main window. */
export const WINDOW_SETUP =
  'let window = set_window(app.app_handle(), &pake_config, &tauri_config)?;';

/** Reloads a window after WebKit ends its page process; see `native/desktop/web_content.rs`. */
export const WEB_CONTENT_RELOAD = 'web_content::reload_after_web_content_exit(&window);';

/** The Pake line that sets the macOS title bar style of the main window. */
export const TITLE_BAR_STYLE = 'window_builder = window_builder.title_bar_style(title_bar_style);';

/**
 * The overlay title bar keeps the window title out of the app bar, and puts the traffic
 * lights on the vertical centre of the bar's 28px row. macOS measures `y` to the buttons'
 * container, not to their top edge: 16 puts their centre at 14px.
 */
export const TRAFFIC_LIGHTS = `if window_config.hide_title_bar {
            window_builder = window_builder
                .hidden_title(true)
                .traffic_light_position(tauri::LogicalPosition::new(18.0, 16.0));
        }`;

/**
 * Pake pads elements of other web apps under the macOS overlay title bar. Its generic
 * `.flex.w-full.h-full.overflow-hidden` rule matched the shell's split `<main>` and put a
 * 20px gap under the app bar, so the host keeps only Pake's drag strip rules.
 */
export const SITE_PADDING = 'topPaddingStyleElement.textContent = isMac\n      ? topPaddingCSS\n      : `';
export const DRAG_STRIP_ONLY = 'topPaddingStyleElement.textContent = `';

/** The double click on the app bar zooms the window, as on a native title bar. */
export const ZOOM_PERMISSION = 'core:window:allow-internal-toggle-maximize';

const escapeRegExp = (text) => text.replace(/[.*+?^${}()|[\]\\]/g, '\\$&');

/** True when the tools directory has the pinned Pake from an earlier build. */
function hasPake(pakeDir) {
  try {
    return JSON.parse(readFileSync(join(pakeDir, 'package.json'), 'utf8')).version === PAKE_VERSION;
  } catch {
    return false;
  }
}

/** Install a private Pake template with Vis's native file commands and window hooks. */
export function prepareDesktopHost({ npmCli, toolsDir, env, windowsSigning = false, live = false }) {
  if (windowsSigning) {
    for (const name of ['ENDPOINT', 'ACCOUNT', 'PROFILE', 'PUBLISHER']) {
      if (!env[`WINDOWS_SIGNING_${name}`]?.trim()) {
        throw new Error(`Missing required signing configuration: WINDOWS_SIGNING_${name}`);
      }
    }
  }
  const pakeDir = join(toolsDir, 'node_modules', 'pake-cli');
  // Reuse the pinned install. Release packaging also verifies its lock and installed tree.
  if (!hasPake(pakeDir)) {
    const install = spawnSync(
      npmCli ? process.execPath : 'npm',
      [
        ...(npmCli ? [npmCli] : []),
        'install',
        '--prefix',
        toolsDir,
        '--save',
        '--save-exact',
        '--package-lock=true',
        '--lockfile-version=3',
        `pake-cli@${PAKE_VERSION}`,
      ],
      { stdio: 'inherit', env },
    );
    if (install.error) throw install.error;
    if (install.status !== 0) throw new Error('Failed to install desktop build tools');
  }
  const sourceDir = join(pakeDir, 'src-tauri', 'src');
  const libPath = join(sourceDir, 'lib.rs');
  // A kept tools directory has the guard of an earlier build. Drop it, then add it again below.
  let lib = readFileSync(libPath, 'utf8').replace(
    /\.invoke_handler\(browser_panel::protect\((tauri::generate_handler!\[[^\]]*\])\)\)/,
    '.invoke_handler($1)',
  );
  const module = 'mod util;';
  const handler = '.invoke_handler(tauri::generate_handler![';
  if (!lib.includes(module) || !lib.includes(handler)) {
    throw new Error('Pake native command registration changed');
  }
  if (!lib.includes(WINDOW_SETUP)) throw new Error('Pake window setup changed');
  // A kept tools directory holds the registrations of earlier builds, also the older
  // `use name::command;` form, so drop all of them first.
  for (const [name] of HOST_MODULES) {
    lib = lib.replace(new RegExp(`\\nmod ${name};\\nuse ${name}::(?:\\{[^}]*\\}|\\w+);`, 'g'), '');
  }
  const commands = HOST_MODULES.flatMap(([, names]) => names);
  lib = lib
    .replace('\nmod web_content;', '')
    .replace('\nmod notifications;', '')
    .replace('.plugin(notifications::native())\n        ', '')
    .replace(new RegExp(`\\n *${escapeRegExp(WEB_CONTENT_RELOAD)}`), '')
    .replace(
      new RegExp(`(${escapeRegExp(handler)})(?:\\n {12}(?:${commands.join('|')}),)+`),
      '$1',
    );
  // Each insertion goes first, so the last module goes in first.
  for (const [name, names] of [...HOST_MODULES].reverse()) {
    lib = lib.replace(module, `${module}\nmod ${name};\nuse ${name}::{${names.join(', ')}};`);
    lib = lib.replace(handler, `${handler}${names.map((command) => `\n            ${command},`).join('')}`);
  }
  // Tauri lets each webview call the app commands. The guard refuses them to child webviews.
  lib = lib.replace(
    /\.invoke_handler\((tauri::generate_handler!\[[^\]]*\])\)/,
    '.invoke_handler(browser_panel::protect($1))',
  );
  if (!lib.includes('.invoke_handler(browser_panel::protect(')) {
    throw new Error('Pake native command registration changed');
  }
  // Tauri keeps the last plugin registered under each name before initialization.
  lib = lib.replace(module, `${module}\nmod web_content;\nmod notifications;`)
    .replace('.invoke_handler(browser_panel::protect(', '.plugin(notifications::native())\n        .invoke_handler(browser_panel::protect(');
  lib = lib.replace(WINDOW_SETUP, `${WINDOW_SETUP}\n            ${WEB_CONTENT_RELOAD}`);
  writeFileSync(libPath, lib);
  const windowPath = join(sourceDir, 'app', 'window.rs');
  let windowSource = readFileSync(windowPath, 'utf8');
  if (!windowSource.includes(TITLE_BAR_STYLE)) throw new Error('Pake title bar style changed');
  // A kept tools directory holds the block of an earlier build, maybe with other values.
  windowSource = windowSource
    .replace(new RegExp(`\\n *if window_config\\.hide_title_bar \\{\\n[^}]*\\.traffic_light_position\\([^}]*\\}`), '')
    .replace(TITLE_BAR_STYLE, `${TITLE_BAR_STYLE}\n        ${TRAFFIC_LIGHTS}`);
  const notifications = '.initialization_script(crate::notifications::shell_script(label))';
  windowSource = disableWindowDevtools(windowSource.replace(`\n        ${notifications}`, ''));
  writeFileSync(windowPath, windowSource.replace('.devtools(false)', `.devtools(false)\n        ${notifications}`));
  const stylePath = join(sourceDir, 'inject', 'style.js');
  const style = readFileSync(stylePath, 'utf8');
  if (style.includes(SITE_PADDING)) {
    writeFileSync(stylePath, style.replace(SITE_PADDING, DRAG_STRIP_ONLY));
  } else if (!style.includes(DRAG_STRIP_ONLY)) {
    throw new Error('Pake title bar padding changed');
  }
  const cargoPath = join(pakeDir, 'src-tauri', 'Cargo.toml');
  const cargo = readFileSync(cargoPath, 'utf8');
  let patchedCargo = cargo;
  if (!/^rfd = /m.test(cargo)) {
    if (!cargo.includes('\n[dependencies]\n')) throw new Error('Pake Cargo.toml changed');
    patchedCargo = cargo.replace('\n[dependencies]\n', `\n[dependencies]\n${RFD_DEPENDENCY}\n`);
  }
  // Direct desktop installers only. Tauri's WebKit inspector uses a private
  // macOS API and must not be enabled for a Mac App Store build.
  const tauriFeatures = TAURI_FEATURES.exec(cargo);
  if (!tauriFeatures) throw new Error('Pake Cargo.toml changed');
  const missing = ['unstable', 'devtools'].filter(flag => !tauriFeatures[2].includes('"' + flag + '"'));
  patchedCargo = patchedCargo.replace(TAURI_FEATURES, '$1' + missing.map(flag => `\n  "${flag}",`).join('') + '$2]');
  // Rebuild the generated vault dependencies in their native target sections.
  if (/^objc2-web-kit = /m.test(patchedCargo)) {
    const common = ['csv = "1.4"', 'ring = "0.17"', 'tempfile = "3"', 'zeroize = "1"',
      'zip = { version = "=9.9.0", default-features = false, features = ["deflate-flate2-zlib-rs"] }'];
    const target = (os, lines) => {
      const header = `[target.'cfg(${os})'.dependencies]`;
      patchedCargo = patchedCargo.replace(header + '\n', [header, ...lines, ''].join('\n'));
    };
    patchedCargo = patchedCargo
      .replace(/^(?:csv|ring|tempfile|zeroize|zip|security-framework|keyring|javascriptcore-rs|gtk|windows-core) = .*\n/gm, '')
      .replace(/^(tauri = )/m, common.join('\n') + '\n$1');
    target('target_os = "macos"', ['security-framework = "3.7"']);
    target('target_os = "linux"', [
      'keyring = { version = "3.6.3", default-features = false, features = ["sync-secret-service", "crypto-rust", "vendored"] }',
      'gtk = "0.18"', 'javascriptcore-rs = "1.1"',
    ]);
    patchedCargo = patchedCargo.replace(/^(webkit2gtk = .*)"v2_38"/m, '$1"v2_40"');
    target('windows', ['windows-core = "0.61"', 'keyring = { version = "3.6.3", default-features = false, features = ["windows-native"] }']);
  }
  // Use native WebKit callbacks and snapshots. Reuse Pake's existing macOS bindings.
  patchedCargo = patchedCargo.replace(
    /^(objc2-web-kit = \{[^}\n]*features = \[)([^\]]*)\]/m,
    (_, prefix, features) => {
      const flags = ['WKWebView', 'WKSnapshotConfiguration', 'WKContentWorld', 'WKFrameInfo', 'WKFindConfiguration',
        'WKFindResult', 'WKWebsiteDataStore', 'WKWebsiteDataRecord', 'block2', 'objc2-app-kit'];
      const missing = flags.filter(flag => !features.includes('"' + flag + '"'));
      return prefix + missing.map(flag => `\n  "${flag}",`).join('') + features + ']';
    },
  );
  // The shared browser relay uses the host's runtime for all active connections.
  patchedCargo = patchedCargo.replace(
    /^(tokio = \{[^}\n]*features = )\["time"\]/m,
    '$1["time", "net", "sync", "io-util", "macros"]',
  );
  if (patchedCargo !== cargo) writeFileSync(cargoPath, patchedCargo);
  // Tauri gives plugin commands (shell, notification) only to the remote origins of a
  // capability. Pake allows HTTPS only, so the live app adds the HTTP dev server. The same
  // tools directory serves later release builds, so each build sets the list again.
  const capabilityPath = join(pakeDir, 'src-tauri', 'capabilities', 'default.json');
  const capability = JSON.parse(readFileSync(capabilityPath, 'utf8'));
  // The capability is only for the main webview: a child webview gets no plugin commands.
  if (
    !Array.isArray(capability.remote?.urls) ||
    !Array.isArray(capability.permissions) ||
    JSON.stringify(capability.webviews) !== '["pake"]' ||
    capability.windows?.length
  ) {
    throw new Error('Pake capability changed');
  }
  capability.remote.urls = [
    ...capability.remote.urls.filter((url) => url !== LIVE_URL && url !== 'http://127.0.0.1:5273'),
    ...(live ? [LIVE_URL] : []),
  ];
  if (!capability.permissions.includes(ZOOM_PERMISSION)) capability.permissions.push(ZOOM_PERMISSION);
  writeFileSync(capabilityPath, `${JSON.stringify(capability, null, 2)}\n`);
  for (const name of [...HOST_MODULES.map(([host]) => `${host}.rs`), 'browser_selection.js', 'browser_capture.rs',
    'browser_macos.rs', 'browser_downloads.rs', 'browser_archive.rs', 'browser_exchange.rs',
    'browser_fill.rs', 'browser_passwords.rs', 'browser_vault.rs', 'browser_autofill.js',
    'web_content.rs', 'notifications.rs']) {
    const source = readFileSync(new URL(`../native/desktop/${name}`, import.meta.url), 'utf8');
    writeFileSync(join(sourceDir, name), name === 'proxy_browser.rs' ? disableWindowDevtools(source) : source);
  }
  writeFileSync(join(sourceDir, 'browser_x.js'), xSearchPlan().reader);
  writeFileSync(join(sourceDir, 'browser_control.js'), browserScript());
  const configPath = join(pakeDir, 'src-tauri', 'tauri.windows.conf.json');
  const config = JSON.parse(readFileSync(configPath, 'utf8'));
  if (windowsSigning) {
    config.bundle.windows.signCommand = {
      cmd: 'pwsh',
      args: [
        '-NoProfile',
        '-NonInteractive',
        '-File',
        join(appDir, 'scripts', 'windows-sign.ps1'),
        '%1',
      ],
    };
    writeFileSync(configPath, `${JSON.stringify(config, null, 2)}\n`);
  } else if (config.bundle.windows.signCommand) {
    // The same tools directory can have served a previous signed release.
    delete config.bundle.windows.signCommand;
    writeFileSync(configPath, `${JSON.stringify(config, null, 2)}\n`);
  }
  return join(pakeDir, 'dist', 'cli.js');
}

/** Required evidence, not options for Cargo. Pake and Tauri choose the actual build flags. */
function releaseCargoTargets(platform, arch) {
  const rustArch = arch === 'arm64' ? 'aarch64' : 'x86_64';
  if (platform === 'darwin') return ['aarch64-apple-darwin', 'x86_64-apple-darwin'];
  if (platform === 'win32') return [`${rustArch}-pc-windows-msvc`];
  return [`${rustArch}-unknown-linux-gnu`];
}

/** Package release installers or the local dev app; return the asset paths written. */
export function packageDesktop({
  platform = process.platform,
  arch = process.arch,
  dev = false,
  live = false,
  log = console.log,
} = {}) {
  dev ||= live;
  const targets = desktopTargets(platform, arch, dev);
  // npm exposes its JS entry point: launching it with Node avoids .cmd quoting
  // and preserves paths with spaces without executing a Windows command shell.
  const npmCli = process.env.npm_execpath;
  if (platform === 'win32' && !npmCli) {
    throw new Error('On Windows, run `npm run package:desktop` so npm supplies its CLI path');
  }
  const distDir = join(appDir, 'dist');
  if (!live && !existsSync(join(distDir, 'index.html'))) {
    throw new Error(`${distDir} has no index.html — run \`npm run build\` first`);
  }
  if (!dev) checkDesktopDist(appDir);
  const version = syncPackageVersion({ quiet: true });
  const outDir = live
    ? join(appDir, 'build', 'desktop-live')
    : dev
      ? join(appDir, 'build', 'desktop-dev')
      : OUT_DIR;
  const env = {
    ...process.env,
    // Pake otherwise compiles under a disposable npx installation. Both Cargo
    // and Pake's artifact lookup honor this absolute directory.
    CARGO_TARGET_DIR: resolve(
      process.env.CARGO_TARGET_DIR || join(appDir, 'build', 'desktop-target'),
    ),
  };
  delete env.VIS_EXCHANGE_BUILT;
  if (dev) {
    for (const name of [
      'APPLE_SIGNING_IDENTITY',
      'APPLE_CERTIFICATE',
      'APPLE_CERTIFICATE_PASSWORD',
      'APPLE_API_KEY',
      'APPLE_API_KEY_PATH',
      'APPLE_API_ISSUER',
      'APPLE_ID',
      'APPLE_PASSWORD',
      'APPLE_TEAM_ID',
    ]) {
      delete env[name];
    }
  }
  // Dev Pake can install its own packages; keep that tree out of the release audit.
  const toolsDir = join(appDir, 'build', dev ? 'desktop-dev-tools' : 'desktop-tools');
  const pakeCli = prepareDesktopHost({
    npmCli,
    toolsDir,
    env,
    windowsSigning: platform === 'win32' && !dev,
    live,
  });
  mkdirSync(outDir, { recursive: true });
  const written = [];
  for (const target of targets) {
    const args = pakeArgs({ distDir, version, target, dev, live });
    // Pake normalizes Linux package names to lowercase, unlike macOS and Windows.
    const bundleName = platform === 'linux' ? APP_NAME.toLowerCase() : APP_NAME;
    const produced = join(outDir, `${bundleName}.${target.ext}`);
    rmSync(produced, { force: true });
    const armMsi =
      platform === 'win32' && target.targets === 'arm64'
        ? windowsArm64Msi(env.CARGO_TARGET_DIR, version)
        : null;
    if (armMsi) rmSync(armMsi, { force: true });
    log(`▸ pake ${args.join(' ')}`);
    let run;
    if (dev) {
      run = spawnSync(process.execPath, [pakeCli, ...args], { cwd: outDir, stdio: 'inherit', env });
    } else {
      const npmLock = checkDesktopPake(toolsDir);
      try {
        run = withBrowserExchange({ platform, toolsDir, env, version }, () =>
          runAuditedPake(pakeCli, args, { cwd: outDir, env }, releaseCargoTargets(platform, arch)),
        );
      } finally {
        if (checkDesktopPake(toolsDir) !== npmLock) throw new Error('Pake npm lock changed during packaging');
      }
    }
    if (run.error) throw run.error;
    if (run.status !== 0 && armMsi && existsSync(armMsi)) {
      copyFileSync(armMsi, produced);
      rmSync(armMsi, { force: true });
    } else if (run.status !== 0) {
      throw new Error(`pake failed for --targets ${target.targets}`);
    }
    if (!existsSync(produced)) throw new Error(`pake reported success but ${produced} is missing`);
    const asset = join(outDir, assetName(version, target));
    rmSync(asset, { force: true });
    renameSync(produced, asset);
    log(`✓ ${asset}`);
    written.push(asset);
  }
  return written;
}

if (process.argv[1] && fileURLToPath(import.meta.url) === resolve(process.argv[1])) {
  try {
    const args = process.argv.slice(2);
    if (args.some((arg) => arg !== '--dev' && arg !== '--live')) {
      throw new Error('usage: desktop-package.mjs [--dev | --live]');
    }
    packageDesktop({ dev: args.includes('--dev'), live: args.includes('--live') });
  } catch (error) {
    console.error(`\n✗ ${error.message}\n`);
    process.exit(1);
  }
}
