#!/usr/bin/env node
/**
 * Make the generated `android/` project releasable, from secrets that are NOT in the repo.
 *
 * `android/` is gitignored — Capacitor regenerates it from scratch with `cap add android`,
 * and a regenerated project has: no google-services.json, no signing config, and
 * versionCode 1 / versionName "1.0" hardcoded in app/build.gradle. Every one of those is
 * fatal for a Play upload (unsigned, or "version code 1 already used"). So this script
 * stamps all three in, idempotently, right before a build:
 *
 *   1. google-services.json  → android/app/            (Firebase push config; optional)
 *   2. upload keystore       → android/app/vis-upload.keystore + keystore.properties
 *                              (0600, materialised from the login keychain per build and
 *                               shredded by `--clean`; never committed, never in Downloads)
 *   3. versionName/versionCode → app/build.gradle
 *      versionName = repo-root Cargo.toml version, versionCode = `git rev-list --count HEAD`,
 *      the SAME pair scripts/ios-release.mjs uses, so a build number identifies one commit
 *      on both stores and two uploads can never collide.
 *   4. cleartext HTTP        → res/xml/network_security_config.xml + AndroidManifest
 *      (API 28+ blocks http:// by default; the gateway is a bare LAN/tailnet IP)
 *   5. notification icon     → res/drawable-<dpi>/ic_stat_vis.png + AndroidManifest meta-data
 *      (Firebase refuses an adaptive icon in the tray, so without it the status bar
 *       shows Android's stock bell instead of the Vis mark)
 *   6. launch screen         → res/drawable/splash.xml + the launch theme's Android 12+ splash
 *      colour (Capacitor's scaffold paints its OWN logo, one stretched bitmap per orientation
 *      and density, and leaves the modern splash to the platform's near-white default)
 *   7. push channel          → AndroidManifest default_notification_channel_id, the id
 *      src/lib/push.ts creates (without it Firebase files every alert under "Miscellaneous")
 *
 * Usage:
 *   node scripts/android-prepare.mjs
 *   node scripts/android-prepare.mjs --build 4711
 *   node scripts/android-prepare.mjs --file google-services.json
 *   node scripts/android-prepare.mjs --clean        # shred the materialised keystore
 *   node scripts/android-prepare.mjs --check        # verify branded launcher assets after sync
 */
import { spawnSync } from 'node:child_process';
import {
  cpSync,
  existsSync,
  mkdirSync,
  readFileSync,
  readdirSync,
  rmSync,
  writeFileSync,
} from 'node:fs';
import { dirname, join, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';
import { syncPackageVersion } from './version.mjs';
import { configureAndroidPushPlugin } from './android-push-plugin.mjs';
import { prepareAndroidOAuth } from './oauth-native.mjs';
import { prepareAndroidLiveVoice } from '../native/android/prepare.mjs';
import { brandLaunchTheme, prepareAndroidSplash } from './android-splash.mjs';
import { secret } from './keychain.mjs';
import { pinAcceptedVersions } from './android-accepted-versions.mjs';
import { shrinkRelease } from './android-shrink.mjs';
import { excludeUnusedLibraries } from './android-unused-libraries.mjs';
const root = resolve(dirname(fileURLToPath(import.meta.url)), '..');
const repoRoot = resolve(root, '..', '..');
const args = process.argv.slice(2);
const flag = (name) => {
  const i = args.indexOf(`--${name}`);
  return i === -1 ? undefined : args[i + 1];
};
const has = (name) => args.includes(`--${name}`);

const die = (msg) => {
  console.error(`\n\u2717 ${msg}\n`);
  process.exit(1);
};

const home = process.env.HOME ?? '';
const expand = (p) => resolve(p.replace(/^~/, home));

const androidDir = resolve(root, 'android');
const androidApp = join(androidDir, 'app');
const keystorePath = join(androidApp, 'vis-upload.keystore');
const keystoreProps = join(androidDir, 'keystore.properties');

if (has('clean')) {
  for (const p of [keystorePath, keystoreProps]) {
    if (existsSync(p)) {
      rmSync(p, { force: true });
      console.log(`\u00b7 shredded ${p}`);
    }
  }
  process.exit(0);
}

if (!existsSync(androidApp)) die('no android/app — run `npm run add:android` first');

// `android/` is absent in clean CI and Capacitor's fresh scaffold contains its
// generic launcher. Always overlay the tracked Vis icon set before Gradle runs.
const nativeIconAssets = join(root, 'native-assets', 'android', 'res');
const androidResources = join(androidApp, 'src', 'main', 'res');
if (!existsSync(nativeIconAssets)) die(`no tracked Android icons at ${nativeIconAssets}`);

const assetFiles = (dir, prefix = '') =>
  readdirSync(dir, { withFileTypes: true }).flatMap((entry) => {
    const relative = join(prefix, entry.name);
    return entry.isDirectory() ? assetFiles(join(dir, entry.name), relative) : [relative];
  });

const launcherAssets = assetFiles(nativeIconAssets);
const mismatchedLauncherAssets = () =>
  launcherAssets.filter((relative) => {
    const source = join(nativeIconAssets, relative);
    const target = join(androidResources, relative);
    return !existsSync(target) || !readFileSync(source).equals(readFileSync(target));
  });

// Capacitor's scaffold paints its own logo: res/drawable{,-port-*,-land-*}/splash.png, one
// stretched bitmap per orientation and density. The tracked Vis launch screen is a layer-list
// (drawable/splash.xml): the app's own background colour with the mark centred at its
// intrinsic size, which no screen aspect can distort. A leftover splash.png is either a
// duplicate resource in the same folder (aapt2 refuses to build) or a more specific qualifier
// that silently wins, so the stock bitmaps have to go.
const stockSplashBitmaps = () =>
  existsSync(androidResources)
    ? readdirSync(androidResources, { withFileTypes: true })
        .filter((entry) => entry.isDirectory() && entry.name.startsWith('drawable'))
        .map((entry) => join(entry.name, 'splash.png'))
        .filter((relative) => existsSync(join(androidResources, relative)))
    : [];

const stylesPath = join(androidResources, 'values', 'styles.xml');
const launchThemeOk = () => {
  if (!existsSync(stylesPath)) return false;
  const styles = readFileSync(stylesPath, 'utf8');
  return styles === brandLaunchTheme(styles);
};

if (has('check')) {
  const xml = readFileSync(join(androidApp, 'src', 'main', 'AndroidManifest.xml'), 'utf8');
  if (!xml.includes('android:icon="@mipmap/ic_launcher"') || !xml.includes('android:roundIcon="@mipmap/ic_launcher_round"'))
    die('AndroidManifest.xml must use the Vis launcher and round icon resources');
  const mismatched = mismatchedLauncherAssets();
  if (mismatched.length) {
    die(`Android launcher assets differ from tracked Vis branding: ${mismatched.join(', ')}`);
  }
  const stock = stockSplashBitmaps();
  if (stock.length) die(`Capacitor's stock splash is still in the project: ${stock.join(', ')}`);
  if (!launchThemeOk())
    die('values/styles.xml launch theme does not match the Vis AndroidX splash theme');
  console.log('✓ launcher icons match tracked Vis branding');
  process.exit(0);
}

cpSync(nativeIconAssets, androidResources, { recursive: true, force: true });
console.log('✓ launcher icons → android/app/src/main/res  (tracked Vis branding)');

const appId = JSON.parse(readFileSync(resolve(root, 'capacitor.config.json'), 'utf8')).appId;

// ── 1. google-services.json (push config; optional) ───────────────────────────────────

const explicit = flag('file');
const fallback = `${home}/.vis/fcm/google-services.json`;
const services =
  (explicit && readFileSync(expand(explicit), 'utf8')) ||
  secret('VIS_ANDROID_GOOGLE_SERVICES', 'vis-fcm', 'google_services') ||
  (existsSync(fallback) && readFileSync(fallback, 'utf8')) ||
  undefined;

if (!services) {
  console.log(
    '\n\u00b7 no google-services.json (keychain vis-fcm/google_services, ~/.vis/fcm/, or --file)',
  );
  console.log('  Android push stays off; everything else builds normally.');
  console.log(
    '  Firebase console \u25b8 Project settings \u25b8 your Android app \u25b8 download, then:',
  );
  console.log('    npm run secrets android <google-services.json>\n');
} else {
  let parsed;
  try {
    parsed = JSON.parse(services);
  } catch {
    die('that google-services.json is not valid JSON');
  }
  const packages = (parsed.client ?? [])
    .map((c) => c?.client_info?.android_client_info?.package_name)
    .filter(Boolean);
  if (!packages.length)
    die('that JSON has no client[].client_info.android_client_info.package_name — wrong file?');
  if (!packages.includes(appId)) {
    die(
      `google-services.json is for ${packages.join(', ')}, but this app is ${appId}\n  Add an Android app with that exact package name in the Firebase console.`,
    );
  }
  writeFileSync(join(androidApp, 'google-services.json'), services, { mode: 0o600 });
  console.log(
    `\u2713 google-services.json \u2192 android/app  (${appId}, project ${parsed.project_info?.project_id ?? '?'})`,
  );
}

// Capacitor registers plugins from this generated manifest. The package remains
// installed for iOS and Firebase-enabled Android builds, but must not appear
// available on Android without Firebase: register() throws on a native plugin
// thread before JavaScript can catch it and terminates the app.
const pluginsPath = join(androidApp, 'src', 'main', 'assets', 'capacitor.plugins.json');
const plugins = JSON.parse(readFileSync(pluginsPath, 'utf8'));
const configuredPlugins = configureAndroidPushPlugin(plugins, Boolean(services));
writeFileSync(pluginsPath, `${JSON.stringify(configuredPlugins, null, '\t')}\n`);
console.log(
  `\u2713 Android push plugin ${services ? 'enabled' : 'disabled'} (${services ? 'Firebase configured' : 'no Firebase config'})`,
);

// ── 2. upload keystore ────────────────────────────────────────────────────────────────
// Stored base64 because a JKS is binary and the keychain holds text. Play App Signing
// re-signs with Google's own key, so THIS key only proves "the upload came from us" —
// but losing it still means opening a support ticket, hence: generate once, keep it in
// the keychain, never in the repo, never in Downloads.

const ksB64 = secret('VIS_ANDROID_KEYSTORE', 'vis-android', 'keystore');
const storePassword = secret('VIS_ANDROID_KEYSTORE_PASSWORD', 'vis-android', 'keystore_password');
const keyAlias = secret('VIS_ANDROID_KEY_ALIAS', 'vis-android', 'key_alias') ?? 'upload';
const keyPassword =
  secret('VIS_ANDROID_KEY_PASSWORD', 'vis-android', 'key_password') ?? storePassword;

if (ksB64 && storePassword) {
  writeFileSync(keystorePath, Buffer.from(ksB64, 'base64'), { mode: 0o600 });
  writeFileSync(
    keystoreProps,
    `storeFile=${keystorePath}\nstorePassword=${storePassword}\nkeyAlias=${keyAlias}\nkeyPassword=${keyPassword}\n`,
    { mode: 0o600 },
  );
  console.log(`\u2713 upload keystore \u2192 android/app/vis-upload.keystore  (alias ${keyAlias})`);
} else if (existsSync(keystoreProps)) {
  console.log('\u00b7 keystore.properties already present — leaving it alone');
} else {
  console.log(
    '\n\u00b7 no upload keystore (keychain vis-android/keystore). Release builds will be UNSIGNED',
  );
  console.log('  and Play will reject them. Create one once:');
  console.log('    npm run secrets keystore create        # generate a fresh one');
  console.log(
    '    npm run secrets keystore adopt         # import the one android/keystore.properties points at\n',
  );
}

// ── 3. SDK location ───────────────────────────────────────────────────────────────────
// Gradle refuses to build without one, and `android/` is regenerated by Capacitor, so
// local.properties has to be written here rather than kept by hand. ANDROID_HOME wins
// (that is what CI's setup-android exports); otherwise take the usual install locations,
// including Homebrew's android-commandlinetools, which is what this machine has.
const sdkDir = [
  process.env.ANDROID_HOME,
  process.env.ANDROID_SDK_ROOT,
  expand('~/Library/Android/sdk'),
  '/opt/homebrew/share/android-commandlinetools',
  '/usr/local/share/android-commandlinetools',
  '/usr/local/share/android-sdk',
].find((p) => p && existsSync(p));

if (sdkDir) {
  writeFileSync(join(androidDir, 'local.properties'), `sdk.dir=${sdkDir}\n`);
  console.log(`\u2713 sdk.dir \u2192 ${sdkDir}`);
} else {
  console.log('\n\u00b7 no Android SDK found (ANDROID_HOME unset, no ~/Library/Android/sdk).');
  console.log('  Install one: `brew install --cask android-commandlinetools` or Android Studio,');
  console.log('  then re-run. Gradle cannot build a release bundle without it.\n');
}

// ── 4. minSdk floor in variables.gradle ──────────────────────────────────────────────
// Capacitor writes minSdkVersion 24, but @capacitor/barcode-scanner pulls in
// io.ionic.libs:ionbarcode-android, which declares 26 — the manifest merger then fails the
// RELEASE build only, long after a debug run looked fine. Raising the floor here (not by
// hand in the gitignored android/) keeps it fixed across every `npx cap sync`.
const MIN_SDK = 26;
const varsPath = join(androidDir, 'variables.gradle');
if (existsSync(varsPath)) {
  const vars = readFileSync(varsPath, 'utf8');
  const current = Number(/minSdkVersion\s*=\s*(\d+)/.exec(vars)?.[1] ?? 0);
  if (current && current < MIN_SDK) {
    writeFileSync(varsPath, vars.replace(/minSdkVersion\s*=\s*\d+/, `minSdkVersion = ${MIN_SDK}`));
    console.log(
      `\u2713 variables.gradle  minSdkVersion ${current} \u2192 ${MIN_SDK} (barcode scanner requires it)`,
    );
  }
}

// ── 5. signing config + versions in app/build.gradle ──────────────────────────────────

const capture = (cmd, cmdArgs) => {
  const res = spawnSync(cmd, cmdArgs, { encoding: 'utf8', cwd: repoRoot });
  return res.status === 0 ? res.stdout.trim() : undefined;
};

// The repo-root Cargo.toml workspace version is the source of truth; npm metadata mirrors it.
const versionName = syncPackageVersion();
const versionCode = flag('build') ?? capture('git', ['rev-list', '--count', 'HEAD']) ?? '1';

const gradlePath = join(androidApp, 'build.gradle');
let gradle = readFileSync(gradlePath, 'utf8');
const before = gradle;

// Load block — Capacitor's template has no notion of a keystore.
if (!gradle.includes('keystorePropsFile')) {
  gradle = gradle.replace(
    /^(apply plugin: 'com\.android\.application'\n)/m,
    `$1
// Injected by scripts/android-prepare.mjs — the properties file is materialised per build
// from the login keychain and is gitignored; a missing file just means an unsigned build.
def keystorePropsFile = rootProject.file("keystore.properties")
def keystoreProps = new Properties()
if (keystorePropsFile.exists()) {
    keystoreProps.load(new FileInputStream(keystorePropsFile))
}
`,
  );
}

if (!gradle.includes('signingConfigs {')) {
  gradle = gradle.replace(
    /^(\s*)buildTypes \{/m,
    `$1signingConfigs {
$1    release {
$1        if (keystorePropsFile.exists()) {
$1            storeFile file(keystoreProps['storeFile'])
$1            storePassword keystoreProps['storePassword']
$1            keyAlias keystoreProps['keyAlias']
$1            keyPassword keystoreProps['keyPassword']
$1        }
$1    }
$1}
$1buildTypes {`,
  );
}

if (!/release \{\s*\n\s*signingConfig signingConfigs\.release/.test(gradle)) {
  gradle = gradle.replace(
    /(buildTypes \{\s*\n(\s*)release \{\n)/m,
    `$1$2    signingConfig signingConfigs.release\n`,
  );
}

gradle = gradle
  .replace(/versionCode\s+\d+/, `versionCode ${versionCode}`)
  .replace(/versionName\s+"[^"]*"/, `versionName "${versionName}"`);

// The proxy browser (`native/android/ProxyBrowserPlugin.java`) sets the proxy of the web view.
if (!gradle.includes('androidx.webkit:webkit')) {
  gradle = gradle.replace(
    /^dependencies \{\n/m,
    'dependencies {\n    implementation "androidx.webkit:webkit:$androidxWebkitVersion"\n',
  );
}

gradle = shrinkRelease(pinAcceptedVersions(excludeUnusedLibraries(gradle)));

if (gradle !== before) writeFileSync(gradlePath, gradle);
console.log(
  `\u2713 app/build.gradle  versionName ${versionName}, versionCode ${versionCode}, signingConfig release`,
);

/**
 * 4. Cleartext HTTP to the gateway.
 *
 * The gateway is reached over plain HTTP at a bare IP (LAN 192.168.x, Tailscale 100.64/10).
 * Since API 28 Android's default network security config sets cleartextTrafficPermitted=false,
 * so every fetch/EventSource to http://<ip>:7890 fails locally with a bare "Load failed" —
 * the exact Android twin of the iOS ATS block fixed in ios/App/App/Info.plist.
 * Android's NSC has no CIDR support (only literal <domain> entries), and the gateway IP is
 * discovered at runtime, so a base-config opt-in is the only workable form.
 */
const xmlDir = join(root, 'android', 'app', 'src', 'main', 'res', 'xml');
const nscPath = join(xmlDir, 'network_security_config.xml');
const nsc = `<?xml version="1.0" encoding="utf-8"?>
<network-security-config>
    <base-config cleartextTrafficPermitted="true">
        <trust-anchors>
            <certificates src="system" />
        </trust-anchors>
    </base-config>
</network-security-config>
`;
mkdirSync(xmlDir, { recursive: true });
if (!existsSync(nscPath) || readFileSync(nscPath, 'utf8') !== nsc) writeFileSync(nscPath, nsc);

const manifestPath = join(root, 'android', 'app', 'src', 'main', 'AndroidManifest.xml');
let manifest = readFileSync(manifestPath, 'utf8');
const manifestBefore = manifest;
for (const permission of [
  'android.permission.RECORD_AUDIO',
  'android.permission.MODIFY_AUDIO_SETTINGS',
  'android.permission.BLUETOOTH',
]) {
  if (!manifest.includes(`android:name="${permission}"`)) {
    manifest = manifest.replace(
      /\s*<application\b/,
      `\n    <uses-permission android:name="${permission}" />\n\n    <application`,
    );
  }
}
if (!manifest.includes('android:usesCleartextTraffic')) {
  manifest = manifest.replace(
    /<application\b/,
    '<application\n        android:usesCleartextTraffic="true"',
  );
}
if (!manifest.includes('android:networkSecurityConfig')) {
  manifest = manifest.replace(
    /<application\b/,
    '<application\n        android:networkSecurityConfig="@xml/network_security_config"',
  );
}
// Android 14 and 15 report the steps of the back stroke only to an app that asks for
// them. Android 16 does so for each app. See native/android/BackGesturePlugin.java.
if (!manifest.includes('android:enableOnBackInvokedCallback')) {
  manifest = manifest.replace(
    /<application\b/,
    '<application\n        android:enableOnBackInvokedCallback="true"',
  );
}

// Firebase draws the tray notification itself, and `CommonNotificationBuilder`
// REFUSES an adaptive icon — "Adaptive icons cannot be used in notifications" —
// so with no explicit small icon it falls back to Android's stock bell and the
// Vis mark never reaches the status bar. `ic_stat_vis` is the tracked monochrome
// silhouette (Android keeps only its alpha) tinted with the brand teal.
for (const [name, resource] of [
  ['com.google.firebase.messaging.default_notification_icon', '@drawable/ic_stat_vis'],
  ['com.google.firebase.messaging.default_notification_color', '@color/vis_notification'],
]) {
  if (!manifest.includes(name)) {
    manifest = manifest.replace(
      /\n(\s*)<\/application>/,
      `\n$1    <meta-data android:name="${name}" android:resource="${resource}" />\n$1</application>`,
    );
  }
}
if (manifest !== manifestBefore) writeFileSync(manifestPath, manifest);
console.log('✓ Android network + microphone permissions');
console.log(
  '✓ notification icon → @drawable/ic_stat_vis + @color/vis_notification  (Firebase small icon)',
);

// ── Launch screen ─────────────────────────────────────────────────────────────────────
//
// Two different systems paint it. Below Android 12 the launch theme's window background IS
// the splash, so `@drawable/splash` has to be the whole picture. From Android 12 the platform
// draws the launcher icon over `windowSplashScreenBackground` and never looks at that
// drawable again. Capacitor's scaffold sets only the first, to its own logo — so the app
// opened on somebody else's mark, and on newer phones on the platform's near-white instead of
// the paper the web layer paints a frame later.
for (const relative of stockSplashBitmaps()) rmSync(join(androidResources, relative));
prepareAndroidSplash(stylesPath);
console.log(
  '✓ launch screen  @drawable/splash → Vis mark on @color/vis_splash  (+ Android 12 splash colour)',
);

// ── Push notification channel ─────────────────────────────────────────────────────────
//
// Android 8+ posts nothing without a channel. Declare none and Firebase invents one:
// `fcm_fallback_notification_channel`, shown as "Miscellaneous", default importance, no
// description — so no heads-up banner, and nothing in system settings the reader can aim at.
// The id is read from the app rather than repeated here: `src/lib/push.ts` creates the
// channel, this stamps the SAME id as Firebase's default, and there is one truth to change.
const pushSource = readFileSync(join(root, 'src', 'lib', 'push.ts'), 'utf8');
const channelId = /PUSH_CHANNEL_ID = '([a-z0-9_]+)'/.exec(pushSource)?.[1];
if (!channelId)
  die(
    'src/lib/push.ts no longer exports PUSH_CHANNEL_ID — the manifest default and the channel the app creates must be one id',
  );
const CHANNEL_META = 'com.google.firebase.messaging.default_notification_channel_id';
let channelManifest = readFileSync(manifestPath, 'utf8');
if (!channelManifest.includes(CHANNEL_META)) {
  channelManifest = channelManifest.replace(
    /\n(\s*)<\/application>/,
    `\n$1    <meta-data android:name="${CHANNEL_META}" android:value="${channelId}" />\n$1</application>`,
  );
  writeFileSync(manifestPath, channelManifest);
}
console.log(`✓ push channel   ${channelId}  (Firebase default; created by src/lib/push.ts)`);

/**
 * 6. System share target.
 *
 * "Share → Vis" from a browser, a feed reader, or a text selection has to reach
 * the web layer, and the ONLY channel Capacitor gives us is `appUrlOpen` /
 * `getLaunchUrl`, both of which read `intent.getData()` on an ACTION_VIEW
 * intent. An ACTION_SEND intent carries its payload in extras and has no data
 * URI at all, so the bridge simply never sees it.
 *
 * So the activity rewrites the intent into the same `vis://share?…` URL the iOS
 * share extension and the Shortcuts action produce, BEFORE Capacitor looks at
 * it: one shape on the wire, one code path in `src/lib/share-intake.ts`.
 * `onCreate` covers the cold start (app not running — the launch intent IS the
 * share) and `onNewIntent` the warm one (`launchMode=singleTask`).
 *
 * Stamped here, never hand-edited: `android/` is gitignored and CI recreates it
 * from scratch on every build.
 */
const SHARE_MARKER = 'vis:share-target';
const javaPackageDir = join(androidApp, 'src', 'main', 'java', ...appId.split('.'));
const mainActivityPath = join(javaPackageDir, 'MainActivity.java');
const mainActivity = `package ${appId};

import android.content.ContentResolver;
import android.content.Intent;
import android.content.res.Configuration;
import android.database.Cursor;
import android.net.Uri;
import android.os.Bundle;
import android.provider.OpenableColumns;
import android.text.TextUtils;
import android.webkit.MimeTypeMap;
import java.io.Closeable;
import java.io.File;
import java.io.FileOutputStream;
import java.io.InputStream;
import java.io.OutputStream;
import com.getcapacitor.BridgeActivity;
import java.util.ArrayList;

// ${SHARE_MARKER} — stamped by scripts/android-prepare.mjs; edit that, not this file.
public class MainActivity extends BridgeActivity {

    private static final String PROCESS_TEXT = "android.intent.action.PROCESS_TEXT";
    private static final String EXTRA_PROCESS_TEXT = "android.intent.extra.PROCESS_TEXT";
    /** The composer refuses more than this, so copying more than this is waste. */
    private static final long MAX_STAGED_BYTES = 64L * 1024 * 1024;
    /** A share nobody came back for. Long enough to survive a weekend offline. */
    private static final long STAGED_MAX_AGE_MS = 7L * 24 * 60 * 60 * 1000;

    @Override
    public void onCreate(Bundle savedInstanceState) {
        // Before super: the bridge reads the launch intent while it starts up,
        // and a cold-start share must already look like a vis:// link by then.
        setIntent(asShareLink(getIntent()));
        registerPlugin(AudioRoutePlugin.class);
        registerPlugin(BackGesturePlugin.class);
        registerPlugin(VisHostPlugin.class);
        registerPlugin(NativeSpeechPlugin.class);
        registerPlugin(OAuthLoopbackPlugin.class);
        registerPlugin(PasteMenuPlugin.class);
        registerPlugin(ProxyBrowserPlugin.class);
        super.onCreate(savedInstanceState);
        // After super: the bridge exists now. Media from an http gateway plays
        // through the app origin; see MediaProxyClient.
        bridge.setWebViewClient(new MediaProxyClient(bridge));
        paintWebViewGround();
    }

    @Override
    public void onConfigurationChanged(Configuration newConfig) {
        super.onConfigurationChanged(newConfig);
        paintWebViewGround();
    }

    /**
     * The WebView shows its own colour until the page paints. It is the colour of the
     * launch window, which follows the night mode of the system: a fixed colour showed
     * as a light flash between a dark launch window and a dark page.
     */
    private void paintWebViewGround() {
        if (bridge != null) {
            bridge.getWebView().setBackgroundColor(getColor(R.color.vis_splash));
        }
    }

    @Override
    public void onNewIntent(Intent intent) {
        Intent rewritten = asShareLink(intent);
        setIntent(rewritten);
        super.onNewIntent(rewritten);
    }

    /** ACTION_SEND / ACTION_SEND_MULTIPLE / PROCESS_TEXT → vis://share?… ; anything else untouched. */
    private Intent asShareLink(Intent intent) {
        if (intent == null) {
            return null;
        }
        String action = intent.getAction();
        if (action == null) {
            return intent;
        }
        String text = null;
        String title = null;
        ArrayList<Uri> streams = new ArrayList<>();
        if (Intent.ACTION_SEND.equals(action)) {
            text = string(intent.getCharSequenceExtra(Intent.EXTRA_TEXT));
            title = string(intent.getCharSequenceExtra(Intent.EXTRA_SUBJECT));
            Uri stream = intent.getParcelableExtra(Intent.EXTRA_STREAM);
            if (stream != null) {
                streams.add(stream);
            }
        } else if (Intent.ACTION_SEND_MULTIPLE.equals(action)) {
            ArrayList<CharSequence> parts = intent.getCharSequenceArrayListExtra(Intent.EXTRA_TEXT);
            title = string(intent.getCharSequenceExtra(Intent.EXTRA_SUBJECT));
            if (parts != null && !parts.isEmpty()) {
                text = TextUtils.join("\\n", parts);
            }
            ArrayList<Uri> shared = intent.getParcelableArrayListExtra(Intent.EXTRA_STREAM);
            if (shared != null) {
                for (Uri stream : shared) {
                    if (stream != null) {
                        streams.add(stream);
                    }
                }
            }
        } else if (PROCESS_TEXT.equals(action)) {
            text = string(intent.getCharSequenceExtra(EXTRA_PROCESS_TEXT));
        } else {
            return intent;
        }
        if (text == null && title == null && streams.isEmpty()) {
            return intent;
        }
        Uri.Builder share = new Uri.Builder().scheme("vis").authority("share");
        // A bare link goes in \`url\` so the web layer can treat it as one; prose
        // stays prose. Sharing from a browser sends the URL as EXTRA_TEXT.
        if (isLink(text)) {
            share.appendQueryParameter("url", text);
        } else if (text != null) {
            share.appendQueryParameter("text", text);
        }
        if (title != null) {
            share.appendQueryParameter("title", title);
        }
        // A SHARED FILE IS BYTES, NOT A NAME. The content:// URI is a permission
        // grant to THIS intent — the webview holds no such grant, so a voice memo
        // forwarded as its URI was a link to something the app could never open.
        // Copy it into our own cache and hand over the copy: src/lib/share-files.ts
        // reads it, attaches it, and deletes it.
        purgeStaged();
        for (int index = 0; index < streams.size(); index++) {
            File staged = stageShared(streams.get(index), index);
            if (staged == null) {
                continue;
            }
            // file/name/type stay INDEX ALIGNED across the three lists, so a type
            // the provider could not name is an EMPTY value, never a missing one.
            share.appendQueryParameter("file", Uri.fromFile(staged).toString());
            share.appendQueryParameter("name", staged.getName());
            share.appendQueryParameter("type", mimeOf(streams.get(index)));
        }
        // A nonce: sharing the SAME page twice must produce two DIFFERENT URLs,
        // or the app's deep-link dedupe (src/lib/deeplink.ts) swallows the second.
        share.appendQueryParameter("at", Long.toString(System.currentTimeMillis()));
        Intent out = new Intent(intent);
        out.setAction(Intent.ACTION_VIEW);
        out.setData(share.build());
        return out;
    }

    /**
     * Copy one shared stream into \`cache/shared/<stamp>-<n>/<display name>\`.
     * Its own directory per file, so the name the human saw survives verbatim
     * even when two shares carry the same one, and null when the copy failed —
     * one unreadable item must never cost the rest of the share.
     */
    private File stageShared(Uri stream, int index) {
        if (stream == null) {
            return null;
        }
        File dir = new File(new File(getCacheDir(), "shared"), System.currentTimeMillis() + "-" + index);
        if (!dir.isDirectory() && !dir.mkdirs()) {
            return null;
        }
        File staged = new File(dir, displayName(stream));
        InputStream in = null;
        OutputStream out = null;
        try {
            in = getContentResolver().openInputStream(stream);
            if (in == null) {
                return null;
            }
            out = new FileOutputStream(staged);
            byte[] buffer = new byte[65536];
            long copied = 0;
            int read;
            while ((read = in.read(buffer)) > 0) {
                copied += read;
                // The composer refuses anything this large anyway; refusing it
                // here costs no disk and no minute of copying.
                if (copied > MAX_STAGED_BYTES) {
                    close(out);
                    staged.delete();
                    return null;
                }
                out.write(buffer, 0, read);
            }
            out.flush();
        } catch (Exception failed) {
            staged.delete();
            return null;
        } finally {
            close(in);
            close(out);
        }
        return staged;
    }

    /** The name the source showed the human, made safe for a file system. */
    private String displayName(Uri stream) {
        String name = null;
        if (ContentResolver.SCHEME_CONTENT.equals(stream.getScheme())) {
            Cursor cursor = null;
            try {
                cursor = getContentResolver().query(stream, new String[] { OpenableColumns.DISPLAY_NAME }, null, null, null);
                if (cursor != null && cursor.moveToFirst()) {
                    int column = cursor.getColumnIndex(OpenableColumns.DISPLAY_NAME);
                    if (column >= 0) {
                        name = cursor.getString(column);
                    }
                }
            } catch (Exception unreadable) {
                name = null;
            } finally {
                close(cursor);
            }
        }
        if (name == null) {
            name = stream.getLastPathSegment();
        }
        if (name == null || name.trim().isEmpty()) {
            name = "shared";
        }
        name = name.replaceAll("[^A-Za-z0-9._-]", "_");
        if (name.length() > 96) {
            name = name.substring(name.length() - 96);
        }
        // THE EXTENSION IS THE SECOND OPINION about what these bytes are: a
        // document provider answers application/octet-stream for any voice memo
        // it does not recognise, and the app types the file by extension when
        // the platform's word says nothing.
        if (!name.contains(".")) {
            String extension = MimeTypeMap.getSingleton().getExtensionFromMimeType(mimeOf(stream));
            if (extension != null && !extension.isEmpty()) {
                name = name + "." + extension;
            }
        }
        return name;
    }

    private String mimeOf(Uri stream) {
        String type = getContentResolver().getType(stream);
        return type == null ? "" : type;
    }

    /** A share nobody came back for is megabytes of someone else's audio. */
    private void purgeStaged() {
        File[] staged = new File(getCacheDir(), "shared").listFiles();
        if (staged == null) {
            return;
        }
        long cutoff = System.currentTimeMillis() - STAGED_MAX_AGE_MS;
        for (File entry : staged) {
            if (entry.lastModified() < cutoff) {
                delete(entry);
            }
        }
    }

    private static void delete(File entry) {
        File[] children = entry.listFiles();
        if (children != null) {
            for (File child : children) {
                delete(child);
            }
        }
        entry.delete();
    }

    private static void close(Closeable it) {
        if (it != null) {
            try {
                it.close();
            } catch (Exception ignored) {
                // Closing is best effort; the share has already been read.
            }
        }
    }

    private static String string(CharSequence value) {
        if (value == null) {
            return null;
        }
        String trimmed = value.toString().trim();
        return trimmed.isEmpty() ? null : trimmed;
    }

    private static boolean isLink(String value) {
        if (value == null || value.contains(" ") || value.contains("\\n")) {
            return false;
        }
        String lower = value.toLowerCase();
        return lower.startsWith("http://") || lower.startsWith("https://");
    }
}
`;
mkdirSync(javaPackageDir, { recursive: true });
if (!existsSync(mainActivityPath) || readFileSync(mainActivityPath, 'utf8') !== mainActivity) {
  writeFileSync(mainActivityPath, mainActivity);
}
/**
 * 7. Media streams through the app origin (#449).
 *
 * The page origin is https://localhost, and a LAN gateway answers on plain http. The
 * WebView lets fetch reach http, but it blocks an http audio or video element under an
 * https page as mixed content, although Capacitor allows mixed content. So the app
 * plays a gateway stream from https://localhost/_vis/media?src=<stream URL>, and this
 * client reads the stream from the gateway and hands its bytes to the WebView. It copies
 * the Range header and the status, so the player can seek. It never buffers the file.
 *
 * The proxy reads only a gateway file or turn attachment stream with a ticket. Any other source gets 400,
 * so a page in the WebView cannot use the proxy to read other hosts.
 */
const mediaProxyClientPath = join(javaPackageDir, 'MediaProxyClient.java');
const mediaProxyClient = `package ${appId};

import android.net.Uri;
import android.webkit.WebResourceRequest;
import android.webkit.WebResourceResponse;
import android.webkit.WebView;
import com.getcapacitor.Bridge;
import com.getcapacitor.BridgeWebViewClient;
import java.io.ByteArrayInputStream;
import java.io.IOException;
import java.io.InputStream;
import java.net.HttpURLConnection;
import java.net.URL;
import java.nio.charset.StandardCharsets;
import java.util.HashMap;
import java.util.Map;
import java.util.regex.Pattern;

// Stamped by scripts/android-prepare.mjs; edit that, not this file.
public class MediaProxyClient extends BridgeWebViewClient {

    private static final String PROXY_PATH = "/_vis/media";
    private static final Pattern STREAM_PATH = Pattern.compile("^/v1/sessions/[^/]+/(?:fs/file/content|turns/[^/]+/attachments/[^/]+)$");
    private static final String[] COPIED_HEADERS = {
        "Content-Type", "Content-Length", "Content-Range", "Accept-Ranges", "Cache-Control"
    };
    private static final int CONNECT_TIMEOUT_MS = 15000;
    private static final int READ_TIMEOUT_MS = 60000;

    private final Bridge bridge;

    public MediaProxyClient(Bridge bridge) {
        super(bridge);
        this.bridge = bridge;
    }

    @Override
    public WebResourceResponse shouldInterceptRequest(WebView view, WebResourceRequest request) {
        Uri url = request.getUrl();
        if (!isProxy(url)) {
            return super.shouldInterceptRequest(view, request);
        }
        if (!"GET".equalsIgnoreCase(request.getMethod())) {
            return problem(405, "Method Not Allowed", "The media proxy reads only GET requests.");
        }
        String src = url.getQueryParameter("src");
        Uri upstream = src == null ? null : Uri.parse(src);
        if (!isGatewayStream(upstream)) {
            return problem(400, "Bad Request", "The media proxy reads only a gateway file stream with a ticket.");
        }
        return stream(src, request.getRequestHeaders());
    }

    /** A request for the proxy path on the app origin itself. */
    private boolean isProxy(Uri url) {
        return url != null
            && bridge.getScheme().equalsIgnoreCase(url.getScheme())
            && bridge.getHost().equalsIgnoreCase(url.getHost())
            && PROXY_PATH.equals(url.getPath());
    }

    /** An http(s) URL for a file preview or turn attachment with a ticket. */
    static boolean isGatewayStream(Uri src) {
        if (src == null || src.getHost() == null || src.getHost().isEmpty()) {
            return false;
        }
        String scheme = src.getScheme();
        if (!"http".equalsIgnoreCase(scheme) && !"https".equalsIgnoreCase(scheme)) {
            return false;
        }
        String path = src.getPath();
        if (path == null || !STREAM_PATH.matcher(path).matches()) {
            return false;
        }
        String ticket = src.getQueryParameter("ticket");
        return ticket != null && !ticket.trim().isEmpty();
    }

    private WebResourceResponse stream(String src, Map<String, String> requestHeaders) {
        HttpURLConnection connection = null;
        try {
            connection = (HttpURLConnection) new URL(src).openConnection();
            connection.setRequestMethod("GET");
            connection.setInstanceFollowRedirects(false);
            connection.setConnectTimeout(CONNECT_TIMEOUT_MS);
            connection.setReadTimeout(READ_TIMEOUT_MS);
            // The byte counts in Content-Length and Content-Range must name the bytes as sent.
            connection.setRequestProperty("Accept-Encoding", "identity");
            String range = header(requestHeaders, "Range");
            if (range != null) {
                connection.setRequestProperty("Range", range);
            }
            int status = connection.getResponseCode();
            if (status < 100 || (status >= 300 && status < 400) || status > 599) {
                // A WebResourceResponse cannot carry a redirect, and the proxy follows none.
                connection.disconnect();
                return problem(502, "Bad Gateway", "The gateway answered the media stream with " + status + ".");
            }
            InputStream body = status >= 400 ? connection.getErrorStream() : connection.getInputStream();
            if (body == null) {
                body = new ByteArrayInputStream(new byte[0]);
            }
            Map<String, String> headers = new HashMap<>();
            for (String name : COPIED_HEADERS) {
                String value = connection.getHeaderField(name);
                if (value != null) {
                    headers.put(name, value);
                }
            }
            String type = connection.getContentType();
            String mime = type == null ? "application/octet-stream" : type.split(";")[0].trim();
            // The WebView skips to the range start again, so a 206 body starts with a
            // virtual prefix of that length; see RangeBodyStream.
            long prefix = 0;
            long length = status >= 400 ? -1 : connection.getContentLengthLong();
            if (status == 206) {
                long[] span = RangeBodyStream.contentRange(connection.getHeaderField("Content-Range"));
                if (span == null) {
                    connection.disconnect();
                    return problem(502, "Bad Gateway", "The gateway answered 206 without a valid Content-Range.");
                }
                prefix = span[0];
                length = span[1] - span[0] + 1;
            }
            HttpURLConnection owned = connection;
            return new WebResourceResponse(mime, null, status, reason(connection, status), headers,
                new RangeBodyStream(body, prefix, length, owned::disconnect));
        } catch (IOException | RuntimeException failure) {
            if (connection != null) {
                connection.disconnect();
            }
            return problem(502, "Bad Gateway", "The media proxy cannot read the gateway stream.");
        }
    }

    private static String header(Map<String, String> headers, String name) {
        if (headers == null) {
            return null;
        }
        for (Map.Entry<String, String> entry : headers.entrySet()) {
            if (name.equalsIgnoreCase(entry.getKey())) {
                return entry.getValue();
            }
        }
        return null;
    }

    /** The constructor refuses an empty or non-ASCII reason phrase. */
    private static String reason(HttpURLConnection connection, int status) {
        String message = null;
        try {
            message = connection.getResponseMessage();
        } catch (IOException ignored) {
            // The status line is already read; a missing phrase gets a generic one.
        }
        if (message != null) {
            message = message.trim();
        }
        if (message == null || message.isEmpty() || !StandardCharsets.US_ASCII.newEncoder().canEncode(message)) {
            return status >= 400 ? "Error" : "OK";
        }
        return message;
    }

    private static WebResourceResponse problem(int status, String reason, String detail) {
        Map<String, String> headers = new HashMap<>();
        headers.put("Cache-Control", "no-store");
        return new WebResourceResponse("text/plain", "utf-8", status, reason, headers,
            new ByteArrayInputStream(detail.getBytes(StandardCharsets.UTF_8)));
    }

}
`;
if (
  !existsSync(mediaProxyClientPath) ||
  readFileSync(mediaProxyClientPath, 'utf8') !== mediaProxyClient
) {
  writeFileSync(mediaProxyClientPath, mediaProxyClient);
}
/**
 * The body of one media proxy answer (#449). The Android WebView applies the request
 * Range again to an intercepted stream: it takes available() as the content size, then
 * calls skip(first) until it reaches the range start. The gateway already answered 206
 * with only the bytes from the range start, so the stream starts with a virtual prefix
 * of that many bytes. skip() moves through the prefix without a network read.
 */
const rangeBodyStreamPath = join(javaPackageDir, 'RangeBodyStream.java');
const rangeBodyStream = `package ${appId};

import java.io.Closeable;
import java.io.IOException;
import java.io.InputStream;

// Stamped by scripts/android-prepare.mjs; edit that, not this file.
/**
 * One upstream answer as the WebView reads it. For a 206 answer the stream starts with
 * a virtual prefix as long as the range start: the WebView skips it, because it applies
 * the request Range to this stream again. A read inside the prefix fails, because
 * the stream has no real bytes there. Closing the stream also releases the connection.
 */
final class RangeBodyStream extends InputStream {

    private final InputStream body;
    private final Closeable release;
    private long prefixLeft;
    /** The body bytes that remain, or -1 when the upstream did not say. */
    private long bodyLeft;

    RangeBodyStream(InputStream body, long prefix, long bodyLength, Closeable release) {
        this.body = body;
        this.release = release;
        this.prefixLeft = Math.max(0, prefix);
        this.bodyLeft = bodyLength;
    }

    /** The first and last byte of a Content-Range value like "bytes 5-9/10", or null. */
    static long[] contentRange(String value) {
        if (value == null) {
            return null;
        }
        String text = value.trim();
        if (!text.regionMatches(true, 0, "bytes ", 0, 6)) {
            return null;
        }
        int dash = text.indexOf('-', 6);
        int slash = text.indexOf('/', 6);
        if (dash < 0 || slash < dash) {
            return null;
        }
        try {
            long first = Long.parseLong(text.substring(6, dash).trim());
            long last = Long.parseLong(text.substring(dash + 1, slash).trim());
            return first >= 0 && last >= first ? new long[] {first, last} : null;
        } catch (NumberFormatException wrong) {
            return null;
        }
    }

    @Override
    public int read() throws IOException {
        byte[] one = new byte[1];
        int count = read(one, 0, 1);
        return count < 0 ? -1 : one[0] & 0xff;
    }

    @Override
    public int read(byte[] buffer, int offset, int length) throws IOException {
        if (prefixLeft > 0) {
            throw new IOException("The media proxy got a read " + prefixLeft
                + " bytes before the range start. The reader must skip to the range start first.");
        }
        int count = body.read(buffer, offset, length);
        if (count > 0 && bodyLeft > 0) {
            bodyLeft = Math.max(0, bodyLeft - count);
        }
        return count;
    }

    @Override
    public long skip(long count) throws IOException {
        if (count <= 0) {
            return 0;
        }
        long skipped = Math.min(count, prefixLeft);
        prefixLeft -= skipped;
        if (skipped < count) {
            long real = body.skip(count - skipped);
            if (real > 0) {
                skipped += real;
                if (bodyLeft > 0) {
                    bodyLeft = Math.max(0, bodyLeft - real);
                }
            }
        }
        return skipped;
    }

    /**
     * The bytes that remain in this stream, prefix included. The WebView reads this
     * value as the content size and checks the request Range against it. So it must be
     * the full remaining size, not only the bytes in a network buffer. It never counts
     * more bytes than the stream holds.
     */
    @Override
    public int available() throws IOException {
        long left = bodyLeft >= 0 ? bodyLeft : body.available();
        return (int) Math.min(Integer.MAX_VALUE, prefixLeft + left);
    }

    @Override
    public boolean markSupported() {
        return false;
    }

    @Override
    public void close() throws IOException {
        try {
            body.close();
        } finally {
            release.close();
        }
    }
}
`;
if (!existsSync(rangeBodyStreamPath) || readFileSync(rangeBodyStreamPath, 'utf8') !== rangeBodyStream) {
  writeFileSync(rangeBodyStreamPath, rangeBodyStream);
}
prepareAndroidOAuth(root, appId);
prepareAndroidLiveVoice(root, appId);
const pasteMenuPluginPath = join(javaPackageDir, 'PasteMenuPlugin.java');
const pasteMenuPlugin = readFileSync(
  join(root, 'native/android/PasteMenuPlugin.java'),
  'utf8',
).replace('package com.blockether.viscompanion;', `package ${appId};`);
if (
  !existsSync(pasteMenuPluginPath) ||
  readFileSync(pasteMenuPluginPath, 'utf8') !== pasteMenuPlugin
) {
  writeFileSync(pasteMenuPluginPath, pasteMenuPlugin);
}
const proxyBrowserPluginPath = join(javaPackageDir, 'ProxyBrowserPlugin.java');
const proxyBrowserPlugin = readFileSync(
  join(root, 'native/android/ProxyBrowserPlugin.java'),
  'utf8',
).replace('package com.blockether.viscompanion;', `package ${appId};`);
if (
  !existsSync(proxyBrowserPluginPath) ||
  readFileSync(proxyBrowserPluginPath, 'utf8') !== proxyBrowserPlugin
) {
  writeFileSync(proxyBrowserPluginPath, proxyBrowserPlugin);
}
const backGesturePluginPath = join(javaPackageDir, 'BackGesturePlugin.java');
const backGesturePlugin = readFileSync(
  join(root, 'native/android/BackGesturePlugin.java'),
  'utf8',
).replace('package com.blockether.viscompanion;', `package ${appId};`);
if (
  !existsSync(backGesturePluginPath) ||
  readFileSync(backGesturePluginPath, 'utf8') !== backGesturePlugin
) {
  writeFileSync(backGesturePluginPath, backGesturePlugin);
}
const hostPluginPath = join(javaPackageDir, 'VisHostPlugin.java');
const hostPlugin = `package ${appId};

import android.view.HapticFeedbackConstants;
import com.getcapacitor.Plugin;
import com.getcapacitor.PluginCall;
import com.getcapacitor.PluginMethod;
import com.getcapacitor.annotation.CapacitorPlugin;

@CapacitorPlugin(name = "VisHost")
public class VisHostPlugin extends Plugin {
    @PluginMethod
    public void selection(PluginCall call) {
        getActivity().runOnUiThread(() -> {
            getBridge().getWebView().performHapticFeedback(HapticFeedbackConstants.CLOCK_TICK);
            call.resolve();
        });
    }
}
`;
if (!existsSync(hostPluginPath) || readFileSync(hostPluginPath, 'utf8') !== hostPlugin) {
  writeFileSync(hostPluginPath, hostPlugin);
}
const audioRoutePluginPath = join(javaPackageDir, 'AudioRoutePlugin.java');
const audioRoutePlugin = `package ${appId};

import android.content.BroadcastReceiver;
import android.content.Context;
import android.content.Intent;
import android.content.IntentFilter;
import android.media.AudioManager;
import android.os.Handler;
import android.os.Looper;
import com.getcapacitor.JSObject;
import com.getcapacitor.Plugin;
import com.getcapacitor.PluginCall;
import com.getcapacitor.PluginMethod;
import com.getcapacitor.annotation.CapacitorPlugin;

@CapacitorPlugin(name = "AudioRoute")
public class AudioRoutePlugin extends Plugin {
    private final Handler handler = new Handler(Looper.getMainLooper());
    private AudioManager audio;
    private int previousMode = AudioManager.MODE_NORMAL;
    private BroadcastReceiver receiver;
    private PluginCall pending;

    @PluginMethod
    public void startBluetoothMicrophone(PluginCall call) {
        stop(false);
        audio = (AudioManager) getContext().getSystemService(Context.AUDIO_SERVICE);
        previousMode = audio.getMode();
        pending = call;
        receiver = new BroadcastReceiver() {
            @Override public void onReceive(Context context, Intent intent) {
                int state = intent.getIntExtra(AudioManager.EXTRA_SCO_AUDIO_STATE, AudioManager.SCO_AUDIO_STATE_ERROR);
                if (state == AudioManager.SCO_AUDIO_STATE_CONNECTED) finish(true);
            }
        };
        getContext().registerReceiver(receiver, new IntentFilter(AudioManager.ACTION_SCO_AUDIO_STATE_UPDATED));
        audio.setMode(AudioManager.MODE_IN_COMMUNICATION);
        audio.startBluetoothSco();
        audio.setBluetoothScoOn(true);
        handler.postDelayed(() -> finish(audio != null && audio.isBluetoothScoOn()), 4000);
    }

    @PluginMethod
    public void stopBluetoothMicrophone(PluginCall call) {
        stop(true);
        call.resolve();
    }

    private void finish(boolean connected) {
        if (pending == null) return;
        JSObject result = new JSObject();
        result.put("connected", connected);
        pending.resolve(result);
        pending = null;
        unregister();
    }

    private void stop(boolean restoreMode) {
        handler.removeCallbacksAndMessages(null);
        unregister();
        if (pending != null) {
            JSObject result = new JSObject();
            result.put("connected", false);
            pending.resolve(result);
            pending = null;
        }
        if (audio != null) {
            audio.setBluetoothScoOn(false);
            audio.stopBluetoothSco();
            if (restoreMode) audio.setMode(previousMode);
            audio = null;
        }
    }

    private void unregister() {
        if (receiver == null) return;
        try { getContext().unregisterReceiver(receiver); } catch (IllegalArgumentException ignored) {}
        receiver = null;
    }

    @Override protected void handleOnDestroy() {
        stop(true);
    }
}
`;
if (
  !existsSync(audioRoutePluginPath) ||
  readFileSync(audioRoutePluginPath, 'utf8') !== audioRoutePlugin
) {
  writeFileSync(audioRoutePluginPath, audioRoutePlugin);
}

const nativeSpeechPluginPath = join(javaPackageDir, 'NativeSpeechPlugin.java');
const nativeSpeechPlugin = `package ${appId};

import android.speech.tts.TextToSpeech;
import android.speech.tts.UtteranceProgressListener;
import android.speech.tts.Voice;
import com.getcapacitor.JSArray;
import com.getcapacitor.JSObject;
import com.getcapacitor.Plugin;
import com.getcapacitor.PluginCall;
import com.getcapacitor.PluginMethod;
import com.getcapacitor.annotation.CapacitorPlugin;
import java.util.Set;

@CapacitorPlugin(name = "NativeSpeech")
public class NativeSpeechPlugin extends Plugin {
    private TextToSpeech tts;
    private PluginCall pending;
    private String pendingText;
    private String voiceName;
    private float rate = 1.0f;

    @PluginMethod
    public void speak(PluginCall call) {
        stopPending();
        pending = call;
        pendingText = call.getString("text", "");
        applyVoice(call.getString("voice"));
        applyRate(call.getDouble("rate"));
        withTts(this::speakPending, call);
    }

    @PluginMethod
    public void stop(PluginCall call) {
        stopPending();
        call.resolve();
    }

    // Every voice this phone actually has, so the app offers the list the device
    // carries rather than a list it hopes for.
    @PluginMethod
    public void getVoices(final PluginCall call) {
        withTts(() -> {
            JSArray voices = new JSArray();
            Voice fallback = null;
            try { fallback = tts.getDefaultVoice(); } catch (Exception ignored) {}
            String defaultName = fallback == null ? null : fallback.getName();
            Set<Voice> installed = null;
            try { installed = tts.getVoices(); } catch (Exception ignored) {}
            if (installed != null) {
                for (Voice voice : installed) {
                    JSObject item = new JSObject();
                    item.put("id", voice.getName());
                    item.put("label", voice.getName());
                    item.put("language", voice.getLocale().toLanguageTag());
                    item.put("is_default", voice.getName().equals(defaultName));
                    item.put("quality", voice.getQuality());
                    item.put("is_network_required", voice.isNetworkConnectionRequired());
                    voices.put(item);
                }
            }
            JSObject result = new JSObject();
            result.put("voices", voices);
            call.resolve(result);
        }, call);
    }

    @PluginMethod
    public void setVoice(final PluginCall call) {
        applyVoice(call.getString("voice"));
        withTts(() -> call.resolve(), call);
    }

    @PluginMethod
    public void setRate(final PluginCall call) {
        applyRate(call.getDouble("rate"));
        withTts(() -> call.resolve(), call);
    }

    // The engine is started once and kept: every method here needs it, and the first
    // one to need it pays for it.
    private void withTts(final Runnable ready, final PluginCall call) {
        if (tts != null) {
            ready.run();
            return;
        }
        tts = new TextToSpeech(getContext(), status -> {
            if (status != TextToSpeech.SUCCESS) {
                tts = null;
                pending = null;
                pendingText = null;
                if (call != null) call.reject("Android text-to-speech could not start.");
                return;
            }
            tts.setOnUtteranceProgressListener(new UtteranceProgressListener() {
                @Override public void onStart(String id) {}
                @Override public void onDone(String id) { finish(); }
                @Override public void onError(String id) { fail("Android text-to-speech failed."); }
                @Override public void onError(String id, int code) { fail("Android text-to-speech failed (" + code + ")."); }
            });
            ready.run();
        });
    }

    private void applyVoice(String name) {
        if (name != null) voiceName = name.isEmpty() ? null : name;
        selectVoice();
    }

    private void applyRate(Double asked) {
        if (asked != null && asked > 0) rate = asked.floatValue();
        if (tts != null) tts.setSpeechRate(rate);
    }

    // A voice the phone no longer has is not an error - an OS update may have taken it
    // away, and the reply is still spoken in whatever the engine calls its default.
    private void selectVoice() {
        if (tts == null || voiceName == null) return;
        Set<Voice> installed;
        try { installed = tts.getVoices(); } catch (Exception ignored) { return; }
        if (installed == null) return;
        for (Voice voice : installed) {
            if (voiceName.equals(voice.getName())) {
                tts.setVoice(voice);
                return;
            }
        }
    }

    private void speakPending() {
        if (pending == null || tts == null) return;
        selectVoice();
        tts.setSpeechRate(rate);
        if (tts.speak(pendingText, TextToSpeech.QUEUE_FLUSH, null, "vis") == TextToSpeech.ERROR) {
            fail("Android text-to-speech rejected the text.");
        }
    }

    private void finish() {
        if (pending == null) return;
        pending.resolve();
        pending = null;
        pendingText = null;
    }

    private void fail(String message) {
        if (pending != null) pending.reject(message);
        pending = null;
        pendingText = null;
    }

    private void stopPending() {
        if (tts != null) tts.stop();
        finish();
    }

    @Override protected void handleOnDestroy() {
        stopPending();
        if (tts != null) tts.shutdown();
        tts = null;
    }
}
`;
if (
  !existsSync(nativeSpeechPluginPath) ||
  readFileSync(nativeSpeechPluginPath, 'utf8') !== nativeSpeechPlugin
) {
  writeFileSync(nativeSpeechPluginPath, nativeSpeechPlugin);
}

// The filters that put Vis in the system share sheet. `text/*` is what a
// browser, a reader and a text selection all send, and a Markdown, CSV or HTML
// file; the other types are the ones the gateway stores (`attachments.media_types`
// in the contract, scripts/android-share-types.test.mjs) — a memo, a picture, a
// clip, a PDF, a Word file, an archive. `*/*` would also claim every binary share
// we can do nothing with, and an app in the sheet that refuses what it was handed
// is worse than one that is not offered.
const SHARE_MEDIA_TYPES = [
  'text/*',
  'image/*',
  'audio/*',
  'video/*',
  'application/pdf',
  'application/vnd.openxmlformats-officedocument.wordprocessingml.document',
  'application/xhtml+xml',
  'application/csv',
  'application/x-csv',
  'application/x-ndjson',
  'application/gzip',
  'application/x-gzip',
  'application/zip',
  'application/x-zip',
  'application/x-zip-compressed',
];
const shareFilter = (action, types) =>
  types
    .map(
      (type) => `            <intent-filter>
                <action android:name="android.intent.action.${action}" />
                <category android:name="android.intent.category.DEFAULT" />
                <data android:mimeType="${type}" />
            </intent-filter>
`,
    )
    .join('');
const shareFilters =
  shareFilter('SEND', SHARE_MEDIA_TYPES) +
  shareFilter('SEND_MULTIPLE', SHARE_MEDIA_TYPES) +
  shareFilter('PROCESS_TEXT', ['text/plain']);
let shareManifest = readFileSync(manifestPath, 'utf8');
const shareManifestBefore = shareManifest;
// Stamped, never appended to: an earlier build's filter set is REPLACED, or
// widening the sheet would leave the old text-only block beside the new one.
shareManifest = shareManifest.replace(
  /[ \t]*<intent-filter>(?:(?!<\/intent-filter>)[\s\S])*?(?:action\.SEND|action\.SEND_MULTIPLE|action\.PROCESS_TEXT)[\s\S]*?<\/intent-filter>\n/g,
  '',
);
{
  const at = shareManifest.indexOf('</activity>');
  if (at < 0) die('AndroidManifest.xml has no </activity> to attach the share filters to');
  shareManifest = shareManifest.slice(0, at) + shareFilters + '        ' + shareManifest.slice(at);
}
// Private-use OAuth callback: OS -> this activity -> Capacitor App -> paired gateway.
// A separate filter prevents schemes/hosts being combined with unrelated share links.
// A foreground-only return must not match the authorization callback.
const oauthFilter = [['oauth', '/callback'], ['return', '/vis']].map(([host, path]) => `            <intent-filter>
                <action android:name="android.intent.action.VIEW" />
                <category android:name="android.intent.category.DEFAULT" />
                <category android:name="android.intent.category.BROWSABLE" />
                <data android:scheme="com.blockether.viscompanion" android:host="${host}" android:path="${path}" />
            </intent-filter>
`).join('');
shareManifest = shareManifest.replace(
  /[ \t]*<intent-filter>(?:(?!<\/intent-filter>)[\s\S])*?android:scheme="com\.blockether\.viscompanion"[\s\S]*?<\/intent-filter>\n/g,
  '',
);
shareManifest = shareManifest.replace('</activity>', oauthFilter + '        </activity>');
if (shareManifest !== shareManifestBefore) writeFileSync(manifestPath, shareManifest);
console.log(
  '\u2713 share target   MainActivity SEND/PROCESS_TEXT \u2192 vis://share + AndroidManifest filters',
);
