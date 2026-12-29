#!/usr/bin/env node
/**
 * Prepare the generated iOS project around Capacitor's stock bridge controller.
 *
 * This used to install a tracked `CAPBridgeViewController` subclass
 * (`native/ios/VisBridgeViewController.swift`) that pushed UIKit's view size into
 * the web layer. That is gone: the app rides the plain Capacitor host, and a
 * rotation is handled where it is cheap — the web layer simply stops measuring
 * for the length of the flip (`src/lib/viewport.ts`, and the `ResizeObserver`s in
 * `SessionScreen`/`ChatContent` that skip while it is open).
 *
 * Deleting the Swift source is not enough on its own. `ios/` is gitignored but it
 * is NOT regenerated on a machine that already has it: an existing checkout still
 * carries the stamped class in `AppDelegate.swift` and a `Main.storyboard` whose
 * root controller is `customClass="VisBridgeViewController"`. Leaving that behind
 * means the storyboard names a class that no longer exists — a crash on launch.
 *
 * The hook removes that obsolete bridge and restores `CAPBridgeViewController`.
 * It also installs the scene delegate that iOS 27 requires at launch. The delegate
 * ends keyboard editing synchronously as the scene resigns active, before the
 * asynchronous JavaScript bridge can react. Every operation is idempotent.
 *
 * Usage:
 *   node scripts/ios-prepare.mjs
 *   node scripts/ios-prepare.mjs --check   # exit 1 if the project needs preparation
 */
import {
  copyFileSync,
  existsSync,
  mkdirSync,
  readFileSync,
  readdirSync,
  rmSync,
  writeFileSync,
} from 'node:fs';
import { dirname, join, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';
import { embedOAuthPage } from './oauth-native.mjs';

const root = resolve(dirname(fileURLToPath(import.meta.url)), '..');
const check = process.argv.slice(2).includes('--check');

const BEGIN = '// vis:viewport-bridge:begin';
const CUSTOM_CLASS = 'VisBridgeViewController';

const appDir = join(root, 'ios', 'App', 'App');
const delegate = join(appDir, 'AppDelegate.swift');
const storyboard = join(appDir, 'Base.lproj', 'Main.storyboard');
const infoPlist = join(appDir, 'Info.plist');
const bundleId = JSON.parse(readFileSync(join(root, 'capacitor.config.json'), 'utf8')).appId;
// The share extension is a SEPARATE process with a SEPARATE container, so a file
// it was handed can only reach the app through a container both are entitled to.
// One group, named after the app, carried by the app target and the extension.
const appGroup = `group.${bundleId}`;

const iconDir = join(appDir, 'Assets.xcassets', 'AppIcon.appiconset');
const universal = { idiom: 'universal', platform: 'ios', size: '1024x1024' };
const images = [
  { ...universal, filename: 'AppIcon-512@2x.png' },
  {
    ...universal,
    filename: 'AppIcon-dark.png',
    appearances: [{ appearance: 'luminosity', value: 'dark' }],
  },
];
const iconFiles = images.map(({ filename }) => [
  join(iconDir, filename),
  readFileSync(join(root, 'native-assets', 'ios', filename)),
]);
const catalog = { images, info: { author: 'xcode', version: 1 } };
iconFiles.push([join(iconDir, 'Contents.json'), Buffer.from(JSON.stringify(catalog, null, 2) + '\n')]);
const appIconOk = iconFiles.every(([path, data]) => existsSync(path) && readFileSync(path).equals(data));

// ── Launch screen ─────────────────────────────────────────────────────────────────────
//
// Capacitor's launch screen aspect-fills ONE 2732² image carrying its own logo, so the mark
// on screen is both the wrong mark and a size that depends on which scale the asset catalog
// serves the device. The tracked one is the picture the web layer paints a frame later
// (`App.tsx` `<Splash/>`: the mark at `h-16` = 64 pt on `--vis-color-bg`), drawn at its intrinsic size
// on the same colour — so the handover from launch image to first paint moves nothing.
//
// It is declared with `UILaunchScreen`, NOT `UILaunchStoryboardName`, because SplashBoard
// composes a storyboard into one bitmap per orientation and refuses over a budget:
//   XBLaunchStoryboardErrorDomain Code=6 "Unable to generate launch image"
//   Estimated size (29900800) is over limit (25000000)
// measured on an iPhone 17 Pro simulator, whose screen alone exceeds it — the app then
// launches on BLACK. The same build on an iPhone 17e (a slightly smaller screen) composed
// fine and showed the mark, and with `UILaunchScreen` both devices show it. The storyboard
// is still rewritten below: the Xcode target lists it as a resource, so the bundle carries
// one either way, and it must not be the one with somebody else's logo in it.
const splashDir = join(appDir, 'Assets.xcassets', 'Splash.imageset');
const splashImages = ['mark', 'dark'].flatMap((variant) =>
  ['1x', '2x', '3x'].map((scale) => {
    const suffix = scale === '1x' ? '' : `@${scale}`;
    return [`Splash-${variant}${suffix}.png`, `splash-${variant}${suffix}.png`];
  }),
);
const splashContents = JSON.stringify({
  images: splashImages.map(([, filename]) => ({
    idiom: 'universal',
    filename,
    scale: filename.match(/@(\dx)/)?.[1] ?? '1x',
    ...(filename.startsWith('splash-dark')
      ? { appearances: [{ appearance: 'luminosity', value: 'dark' }] }
      : {}),
  })),
  info: { version: 1, author: 'vis' },
}, null, 2) + '\n';
const splashStale = existsSync(splashDir)
  ? readdirSync(splashDir).filter((name) => name.startsWith('splash-2732'))
  : [];
const splashFilesOk =
  splashStale.length === 0 &&
  existsSync(join(splashDir, 'Contents.json')) &&
  readFileSync(join(splashDir, 'Contents.json'), 'utf8') === splashContents &&
  splashImages.every(
    ([source, target]) =>
      existsSync(join(splashDir, target)) &&
      readFileSync(join(splashDir, target)).equals(
        readFileSync(join(root, 'native-assets', 'ios', source)),
      ),
  );

// The colour lives in the asset catalog because `UILaunchScreen` names it there — the one
// place both halves of the launch screen (colour + mark) can be read by the system without
// a nib. The system draws the launch screen before the app runs, so it can follow only the
// appearance of the system: the first colour is the light palette of the `auto` theme, and
// the dark appearance is its dark palette.
const splashColorDir = join(appDir, 'Assets.xcassets', 'SplashBackground.colorset');
const splashColorContents = `{
  "colors": [
    {
      "idiom": "universal",
      "color": {
        "color-space": "srgb",
        "components": {
          "red": "0.98039215686274506",
          "green": "0.95294117647058818",
          "blue": "0.92156862745098034",
          "alpha": "1.000"
        }
      }
    },
    {
      "idiom": "universal",
      "appearances": [
        {
          "appearance": "luminosity",
          "value": "dark"
        }
      ],
      "color": {
        "color-space": "srgb",
        "components": {
          "red": "0.058823529411764705",
          "green": "0.066666666666666666",
          "blue": "0.090196078431372548",
          "alpha": "1.000"
        }
      }
    }
  ],
  "info": {
    "version": 1,
    "author": "vis"
  }
}
`;
const splashColorOk =
  existsSync(join(splashColorDir, 'Contents.json')) &&
  readFileSync(join(splashColorDir, 'Contents.json'), 'utf8') === splashColorContents;

const launchBoard = join(appDir, 'Base.lproj', 'LaunchScreen.storyboard');
const launchBoardSource = `<?xml version="1.0" encoding="UTF-8"?>
<document type="com.apple.InterfaceBuilder3.CocoaTouch.Storyboard.XIB" version="3.0" toolsVersion="17132" targetRuntime="iOS.CocoaTouch" propertyAccessControl="none" useAutolayout="YES" launchScreen="YES" useTraitCollections="YES" useSafeAreas="YES" colorMatched="YES" initialViewController="01J-lp-oVM">
    <device id="retina4_7" orientation="portrait" appearance="light"/>
    <dependencies>
        <deployment identifier="iOS"/>
        <plugIn identifier="com.apple.InterfaceBuilder.IBCocoaTouchPlugin" version="17105"/>
        <capability name="Named colors" minToolsVersion="9.0"/>
        <capability name="documents saved in the Xcode 8 format" minToolsVersion="8.0"/>
    </dependencies>
    <scenes>
        <!--View Controller-->
        <scene sceneID="EHf-IW-A2E">
            <objects>
                <viewController id="01J-lp-oVM" sceneMemberID="viewController">
                    <imageView key="view" userInteractionEnabled="NO" contentMode="center" horizontalHuggingPriority="251" verticalHuggingPriority="251" image="Splash" id="snD-IY-ifK">
                        <rect key="frame" x="0.0" y="0.0" width="375" height="667"/>
                        <autoresizingMask key="autoresizingMask"/>
                        <color key="backgroundColor" name="SplashBackground"/>
                    </imageView>
                </viewController>
                <placeholder placeholderIdentifier="IBFirstResponder" id="iYj-Kq-Ea1" userLabel="First Responder" sceneMemberID="firstResponder"/>
            </objects>
            <point key="canvasLocation" x="53" y="375"/>
        </scene>
    </scenes>
    <resources>
        <image name="Splash" width="72" height="64"/>
        <namedColor name="SplashBackground">
            <color red="0.98039215686274506" green="0.95294117647058818" blue="0.92156862745098034" alpha="1" colorSpace="custom" customColorSpace="sRGB"/>
        </namedColor>
    </resources>
</document>
`;
const launchBoardOk =
  existsSync(launchBoard) && readFileSync(launchBoard, 'utf8') === launchBoardSource;
const splashOk = splashFilesOk && splashColorOk && launchBoardOk;

const die = (msg) => {
  console.error(`\n\u2717 ${msg}\n`);
  process.exit(1);
};

// A machine that only builds Android (or web) has no ios/ at all; that is not a
// failure, it just has nothing to clean.
if (!existsSync(delegate)) {
  if (check) die('no ios/App/App/AppDelegate.swift — run `npm run add:ios` first');
  console.log('\u00b7 ios: no ios/ project — nothing to clean');
  process.exit(0);
}

// ── 1. generated AppDelegate hygiene ───────────────────────────────────────────

const currentDelegate = readFileSync(delegate, 'utf8');
const cleanedDelegate = currentDelegate.includes(BEGIN)
  ? `${currentDelegate.slice(0, currentDelegate.indexOf(BEGIN)).trimEnd()}\n`
  : currentDelegate;
// With the scene life cycle, UIKit does not call applicationWillResignActive and the
// app delegate has no window. SceneDelegate releases the keyboard, so an older stamp
// in the app delegate is removed.
const KEYBOARD_STAMP =
  "        // Release WebKit's editor before UIKit starts the scene transition.\n        window?.endEditing(true)\n";
const preparedDelegate = cleanedDelegate.replace(KEYBOARD_STAMP, '');
const delegateOk = preparedDelegate === currentDelegate;

// ── 2. the storyboard, back to Capacitor's own controller ────────────────────

const currentBoard = readFileSync(storyboard, 'utf8');
const cleanedBoard = currentBoard.replace(
  /customClass="VisBridgeViewController" customModule="App" customModuleProvider="target"/,
  'customClass="CAPBridgeViewController" customModule="Capacitor"',
);
const boardOk = !currentBoard.includes(CUSTOM_CLASS);
if (!boardOk && cleanedBoard === currentBoard) {
  die(`Main.storyboard references ${CUSTOM_CLASS} in a shape this script cannot rewrite`);
}

// ── 3. capabilities that Capacitor's generated Info.plist does not carry ──────
//
// `ios/` is gitignored and CI creates it from scratch. Every runtime-sensitive
// plist entry therefore belongs here, not in a hand-edited local Xcode project.
const plistEntries = [
  [
    'UIStatusBarHidden',
    `\t<key>UIStatusBarHidden</key>
\t<true/>`,
  ],
  [
    'UIViewControllerBasedStatusBarAppearance',
    `\t<key>UIViewControllerBasedStatusBarAppearance</key>
\t<false/>`,
  ],
  // Without this key an iPhone with a 120 Hz screen draws the animations of the page at
  // 60 Hz. The slide of the session pane is such an animation.
  [
    'CADisableMinimumFrameDurationOnPhone',
    `\t<key>CADisableMinimumFrameDurationOnPhone</key>
\t<true/>`,
  ],
  [
    'UIBackgroundModes',
    `\t<key>UIBackgroundModes</key>
\t<array>
\t\t<string>audio</string>
\t</array>`,
  ],
  [
    'NSSupportsLiveActivities',
    `\t<key>NSSupportsLiveActivities</key>
\t<true/>`,
  ],
  [
    'NSAppTransportSecurity',
    `\t<key>NSAppTransportSecurity</key>
\t<dict>
\t\t<key>NSAllowsArbitraryLoadsInWebContent</key>
\t\t<true/>
\t\t<key>NSAllowsLocalNetworking</key>
\t\t<true/>
\t</dict>`,
  ],
  [
    'NSLocalNetworkUsageDescription',
    `\t<key>NSLocalNetworkUsageDescription</key>
\t<string>Vis connects to your gateway running on your local network, Tailscale, or a tunnel.</string>`,
  ],
  [
    'NSCameraUsageDescription',
    `\t<key>NSCameraUsageDescription</key>
\t<string>Take photos, record videos for Vis conversations and scan gateway pairing QR codes.</string>`,
  ],
  [
    'NSMicrophoneUsageDescription',
    `\t<key>NSMicrophoneUsageDescription</key>
\t<string>Record audio and video messages, dictate or talk to Vis hands-free.</string>`,
  ],
  [
    'NSPhotoLibraryUsageDescription',
    `\t<key>NSPhotoLibraryUsageDescription</key>
\t<string>Attach images from your photo library to a Vis conversation.</string>`,
  ],
  [
    'NSPhotoLibraryAddUsageDescription',
    `\t<key>NSPhotoLibraryAddUsageDescription</key>
\t<string>Save images shared from a Vis conversation.</string>`,
  ],
  [
    'ITSAppUsesNonExemptEncryption',
    `\t<key>ITSAppUsesNonExemptEncryption</key>
\t<false/>`,
  ],
  [
    'CFBundleURLTypes',
    `\t<key>CFBundleURLTypes</key>
\t<array>
\t\t<dict>
\t\t\t<key>CFBundleURLName</key>
\t\t\t<string>${bundleId}</string>
\t\t\t<key>CFBundleTypeRole</key>
\t\t\t<string>Editor</string>
\t\t\t<key>CFBundleURLSchemes</key>
\t\t\t<array>
\t\t\t\t<string>vis</string>
\t\t\t\t<string>com.blockether.viscompanion</string>
\t\t\t</array>
\t\t</dict>
\t</array>`,
  ],
  // iOS 27 stops an app at launch without the scene life cycle. UIKit loads the
  // storyboard into the window of SceneDelegate (native/ios/SceneDelegate.swift).
  [
    'UIApplicationSceneManifest',
    `\t<key>UIApplicationSceneManifest</key>
\t<dict>
\t\t<key>UIApplicationSupportsMultipleScenes</key>
\t\t<false/>
\t\t<key>UISceneConfigurations</key>
\t\t<dict>
\t\t\t<key>UIWindowSceneSessionRoleApplication</key>
\t\t\t<array>
\t\t\t\t<dict>
\t\t\t\t\t<key>UISceneConfigurationName</key>
\t\t\t\t\t<string>Default Configuration</string>
\t\t\t\t\t<key>UISceneDelegateClassName</key>
\t\t\t\t\t<string>$(PRODUCT_MODULE_NAME).SceneDelegate</string>
\t\t\t\t\t<key>UISceneStoryboardFile</key>
\t\t\t\t\t<string>Main</string>
\t\t\t\t</dict>
\t\t\t</array>
\t\t</dict>
\t</dict>`,
  ],
  [
    'UILaunchScreen',
    `\t<key>UILaunchScreen</key>
\t<dict>
\t\t<key>UIColorName</key>
\t\t<string>SplashBackground</string>
\t\t<key>UIImageName</key>
\t\t<string>Splash</string>
\t</dict>`,
  ],
];

const currentPlist = readFileSync(infoPlist, 'utf8');
// Capacitor's scaffold points at the storyboard; `UILaunchScreen` only wins once that key is
// gone, so the removal is part of being prepared rather than a one-off cleanup.
const launchStoryboardEntry =
  /[\t ]*<key>UILaunchStoryboardName<\/key>\n[\t ]*<string>[^<]*<\/string>\n/;
const launchStoryboardStale = launchStoryboardEntry.test(currentPlist);
// The scene manifest names the storyboard; the app-level key would be a second owner of it.
const mainStoryboardEntry = /[\t ]*<key>UIMainStoryboardFile<\/key>\n[\t ]*<string>[^<]*<\/string>\n/;
const mainStoryboardStale = mainStoryboardEntry.test(currentPlist);
const missingPlistEntries = plistEntries.filter(
  ([key]) => !currentPlist.includes(`<key>${key}</key>`),
);
let preparedPlist = currentPlist.replace(launchStoryboardEntry, '').replace(mainStoryboardEntry, '');
if (missingPlistEntries.length > 0) {
  const at = preparedPlist.lastIndexOf('</dict>');
  if (at < 0) die('Info.plist has no root </dict>');
  const additions = `${missingPlistEntries.map(([, xml]) => xml).join('\n')}\n`;
  preparedPlist = preparedPlist.slice(0, at) + additions + preparedPlist.slice(at);
}

// The scene manifest is ours whole: one with another delegate or storyboard also stops
// the app at launch. So prepare writes ours over it, and --check sees the difference.
const sceneManifestKey = '<key>UIApplicationSceneManifest</key>';
const sceneManifestAt = preparedPlist.indexOf(sceneManifestKey);
if (sceneManifestAt >= 0) {
  const tags = /<dict\/>|<dict>|<\/dict>/g;
  tags.lastIndex = sceneManifestAt + sceneManifestKey.length;
  let depth = 0;
  let end = -1;
  for (let tag = tags.exec(preparedPlist); tag; tag = tags.exec(preparedPlist)) {
    depth += tag[0] === '<dict>' ? 1 : tag[0] === '</dict>' ? -1 : 0;
    if (depth === 0) {
      end = tags.lastIndex;
      break;
    }
  }
  if (end < 0) die('Info.plist has an unclosed UIApplicationSceneManifest');
  const start = preparedPlist.lastIndexOf('\n', sceneManifestAt) + 1;
  const manifest = plistEntries.find(([key]) => key === 'UIApplicationSceneManifest')?.[1];
  if (!manifest) die('Missing UIApplicationSceneManifest template');
  preparedPlist = preparedPlist.slice(0, start) + manifest + preparedPlist.slice(end);
}

// Capacitor's generated plist enables controller-based appearance, and its SystemBars
// plugin shows the status bar during bridge startup. The plist must control it globally
// instead, from the launch screen through every web view reload.
preparedPlist = preparedPlist.replace(
  /(<key>UIViewControllerBasedStatusBarAppearance<\/key>\s*)<true\/>/,
  '$1<false/>',
);

// Existing generated projects already have CFBundleURLTypes, often with only
// vis://. The key's presence (or the bundle ID in CFBundleURLName) does not
// register the OAuth callback scheme; prepare and --check must inspect its array.
preparedPlist = preparedPlist.replace(
  /(<key>CFBundleURLSchemes<\/key>\s*<array>)([\s\S]*?)(<\/array>)/g,
  (entry, start, schemes, end) =>
    /<string>\s*vis\s*<\/string>/.test(schemes) &&
    !/<string>\s*com\.blockether\.viscompanion\s*<\/string>/.test(schemes)
      ? `${start}${schemes}<string>com.blockether.viscompanion</string>${end}`
      : entry,
);
const plistOk = !launchStoryboardStale && !mainStoryboardStale && preparedPlist === currentPlist;

// ── 4. share extension + App Intents, and the Xcode target that builds them ───
//
// "Share → Vis" from Safari, and "Send to Vis" from Shortcuts/Siri, both end up
// opening `vis://share?url=…&text=…&title=…` — the exact URL the Android
// activity synthesises, so `src/lib/share-intake.ts` is the only place that
// knows what a shared payload means.
//
// A share sheet entry is a SEPARATE bundle: iOS only offers apps that ship an
// `com.apple.share-services` extension, which means a second Xcode target. App
// Intents are just Swift in the app target, but that file still has to reach the
// Sources phase. `ios/` is gitignored and CI recreates it from scratch, so both
// are stamped into project.pbxproj here rather than clicked into Xcode once.

const shareDir = join(root, 'ios', 'App', 'VisShare');
const shareController = join(shareDir, 'ShareViewController.swift');
const sharePlist = join(shareDir, 'Info.plist');
const shareEntitlements = join(shareDir, 'VisShare.entitlements');
const appEntitlements = join(appDir, 'App.entitlements');
const shortcutsSwift = join(appDir, 'VisShortcuts.swift');
const pbxprojPath = join(root, 'ios', 'App', 'App.xcodeproj', 'project.pbxproj');

// `UIApplication.shared` is unavailable to an extension by design, and
// `extensionContext.open` is documented for widgets — it answers false here.
// So the app is opened through the responder chain, which has two traps, both
// reproduced in the iOS 26 Simulator: `openURL:` is dead (UIKit force-returns NO
// and logs "BUG IN CLIENT OF UIKIT", so the share vanished into a white sheet),
// and `UIScene` answers the modern selector earlier in the chain but aborts the
// extension when called. Only `UIApplication`, only
// `openURL:options:completionHandler:`, invoked through its IMP.
const shareControllerSource = `import UIKit
import ObjectiveC
import UniformTypeIdentifiers

/// The whole extension: pull the link, the text or the FILES out of the share,
/// hand them to the app as a vis://share URL, and get off the screen. No compose
/// UI — the composer inside Vis is the compose UI, and a second one would only be
/// a slower way to type the same prompt.
///
/// A file cannot be handed over as a path: the extension's container is not the
/// app's, and the URL a provider hands out dies with the extension. Every
/// attachment is COPIED into the shared App Group container, whose absolute
/// file:// URL both processes can read; the app deletes it once the bytes are in
/// the composer, and a share the user abandoned is purged on the next one.
final class ShareViewController: UIViewController {
    private static let appGroup = "${appGroup}"
    private static let maxFiles = 8
    private static let maxFileBytes = 64 * 1024 * 1024
    private static let staleAfter: TimeInterval = 7 * 24 * 60 * 60

    private struct StagedFile {
        let url: URL
        let name: String
        let type: String
    }

    override func viewDidLoad() {
        super.viewDidLoad()
        view.backgroundColor = .clear
    }

    override func viewDidAppear(_ animated: Bool) {
        super.viewDidAppear(animated)
        Task { await handoff() }
    }

    private func handoff() async {
        var link: String?
        var text: String?
        var title: String?
        var files = [StagedFile]()
        let staging = stagingDirectory()

        for case let item as NSExtensionItem in extensionContext?.inputItems ?? [] {
            if title == nil, let subject = item.attributedTitle?.string, !subject.isEmpty {
                title = subject
            }
            for provider in item.attachments ?? [] {
                // Files are claimed FIRST: a file conforms to public.url as well,
                // so the link branch below would otherwise turn a shared voice memo
                // into a file:// address the app is not allowed to read.
                if let staging, files.count < Self.maxFiles,
                   let staged = await stage(provider, into: staging, index: files.count) {
                    files.append(staged)
                    continue
                }
                if link == nil, provider.hasItemConformingToTypeIdentifier(UTType.url.identifier),
                   !provider.hasItemConformingToTypeIdentifier(UTType.fileURL.identifier) {
                    link = (await load(provider, UTType.url.identifier) as? URL)?.absoluteString
                }
                if text == nil, provider.hasItemConformingToTypeIdentifier(UTType.plainText.identifier) {
                    text = await load(provider, UTType.plainText.identifier) as? String
                }
            }
            // A web page share puts the selection here, not in an attachment.
            if text == nil, let selected = item.attributedContentText?.string, !selected.isEmpty {
                text = selected
            }
        }

        var query = [URLQueryItem]()
        if let link, !link.isEmpty { query.append(URLQueryItem(name: "url", value: link)) }
        if let text, !text.isEmpty, text != link { query.append(URLQueryItem(name: "text", value: text)) }
        if let title, !title.isEmpty, title != link { query.append(URLQueryItem(name: "title", value: title)) }

        // file/name/type are INDEX ALIGNED — the app pairs them by position, so a
        // type it could not determine is still sent, as an empty string.
        for file in files {
            query.append(URLQueryItem(name: "file", value: file.url.absoluteString))
            query.append(URLQueryItem(name: "name", value: file.name))
            query.append(URLQueryItem(name: "type", value: file.type))
        }

        // A nonce: sharing the SAME page twice must produce two DIFFERENT URLs,
        // or the app's deep-link dedupe (src/lib/deeplink.ts) swallows the second.
        if (!query.isEmpty) {
            query.append(URLQueryItem(name: "at", value: String(Int(Date().timeIntervalSince1970 * 1000))))
        }

        var components = URLComponents()
        components.scheme = "vis"
        components.host = "share"
        components.queryItems = query.isEmpty ? nil : query

        if let url = components.url, !query.isEmpty {
            await open(url)
        }
        extensionContext?.completeRequest(returningItems: nil)
    }

    /// This share's own folder inside the App Group container. Nil when the group
    /// is unavailable — a build signed without the capability still hands over its
    /// link and its text, and simply carries no files.
    private func stagingDirectory() -> URL? {
        let manager = FileManager.default
        guard let container = manager.containerURL(forSecurityApplicationGroupIdentifier: Self.appGroup) else {
            return nil
        }
        let root = container.appendingPathComponent("Library/Caches/VisShare", isDirectory: true)
        purge(root)
        let directory = root.appendingPathComponent(UUID().uuidString, isDirectory: true)
        do {
            try manager.createDirectory(at: directory, withIntermediateDirectories: true)
        } catch {
            return nil
        }
        return directory
    }

    /// A share the user cancelled leaves its copy behind and nobody else will ever
    /// delete it, so the container is swept before staging the next one.
    private func purge(_ root: URL) {
        let manager = FileManager.default
        let cutoff = Date().addingTimeInterval(-Self.staleAfter)
        let keys: [URLResourceKey] = [.contentModificationDateKey]
        let entries = (try? manager.contentsOfDirectory(at: root, includingPropertiesForKeys: keys)) ?? []
        for entry in entries {
            let modified = (try? entry.resourceValues(forKeys: Set(keys)))?.contentModificationDate
            if let modified, modified > cutoff { continue }
            try? manager.removeItem(at: entry)
        }
    }

    /// The type to copy the attachment AS. Documents and media first — an HTML
    /// file is text by UTI inheritance but is still a FILE, while plain shared
    /// prose belongs in the message. A photo registers both public.jpeg and
    /// public.file-url, so concrete formats also have to win over generic data.
    private func stageableType(_ provider: NSItemProvider) -> UTType? {
        let documents: [UTType] = [.pdf, .html]
        let media: [UTType] = [.image, .movie, .audio]
        let types = provider.registeredTypeIdentifiers.compactMap { UTType($0) }
        if let match = types.first(where: { candidate in documents.contains { candidate.conforms(to: $0) } }) {
            return match
        }
        if let match = types.first(where: { candidate in media.contains { candidate.conforms(to: $0) } }) {
            return match
        }
        return types.first { $0.conforms(to: .data) && !$0.conforms(to: .text) && !$0.conforms(to: .url) }
    }

    private static func copySharedFile(_ url: URL, into folder: URL, name: String, type: UTType) -> StagedFile? {
        let manager = FileManager.default
        let values = try? url.resourceValues(forKeys: [.fileSizeKey, .isRegularFileKey])
        guard values?.isRegularFile == true, (values?.fileSize ?? 0) <= Self.maxFileBytes else { return nil }
        do {
            try manager.createDirectory(at: folder, withIntermediateDirectories: true)
            let destination = folder.appendingPathComponent(name)
            try? manager.removeItem(at: destination)
            try manager.copyItem(at: url, to: destination)
            return StagedFile(url: destination, name: name, type: type.preferredMIMEType ?? "")
        } catch {
            return nil
        }
    }

    private func stage(_ provider: NSItemProvider, into directory: URL, index: Int) async -> StagedFile? {
        let folder = directory.appendingPathComponent(String(index), isDirectory: true)
        // A real file URL is a file even when its content type inherits from text.
        // PLAN.md and plain diagnostics logs must not fall through to selected prose.
        if provider.hasItemConformingToTypeIdentifier(UTType.fileURL.identifier) {
            let staged = await withCheckedContinuation { (continuation: CheckedContinuation<StagedFile?, Never>) in
                provider.loadItem(forTypeIdentifier: UTType.fileURL.identifier, options: nil) { item, _ in
                    // Apple may vend public.file-url as NSURL or as its data representation.
                    let url = (item as? URL) ?? (item as? Data).flatMap { URL(dataRepresentation: $0, relativeTo: nil) }
                    guard let url, url.isFileURL else {
                        continuation.resume(returning: nil)
                        return
                    }
                    let access = url.startAccessingSecurityScopedResource()
                    defer { if access { url.stopAccessingSecurityScopedResource() } }
                    let type = UTType(filenameExtension: url.pathExtension) ?? .data
                    continuation.resume(returning: Self.copySharedFile(url, into: folder, name: url.lastPathComponent, type: type))
                }
            }
            if let staged { return staged }
        }
        guard let type = stageableType(provider) else { return nil }
        let name = fileName(provider, type)
        return await withCheckedContinuation { (continuation: CheckedContinuation<StagedFile?, Never>) in
            // The representation's URL is valid only inside this callback.
            _ = provider.loadFileRepresentation(forTypeIdentifier: type.identifier) { url, _ in
                continuation.resume(returning: url.flatMap { Self.copySharedFile($0, into: folder, name: name, type: type) })
            }
        }
    }

    /// The name the human recognises on the chip: what the sharing app called the
    /// file, with the extension restored from the type — a photo often arrives as
    /// "IMG_0001" with none, and the app types an attachment by its extension when
    /// the platform reports no media type.
    private func fileName(_ provider: NSItemProvider, _ type: UTType) -> String {
        let suggested = provider.suggestedName ?? ""
        let base = suggested.isEmpty ? "shared" : (suggested as NSString).lastPathComponent
        let ext = type.preferredFilenameExtension ?? ""
        if ext.isEmpty || (base as NSString).pathExtension.lowercased() == ext.lowercased() { return base }
        return (base as NSString).appendingPathExtension(ext) ?? base
    }

    private func load(_ provider: NSItemProvider, _ type: String) async -> Any? {
        await withCheckedContinuation { continuation in
            provider.loadItem(forTypeIdentifier: type, options: nil) { value, _ in
                continuation.resume(returning: value)
            }
        }
    }

    @MainActor
    private func open(_ url: URL) async {
        let opened = await withCheckedContinuation { (continuation: CheckedContinuation<Bool, Never>) in
            guard let context = extensionContext else {
                continuation.resume(returning: false)
                return
            }
            context.open(url) { success in continuation.resume(returning: success) }
        }
        guard !opened else { return }
        openViaResponderChain(url)
    }

    /// Reaches UIApplication through the responder chain. openURL: is dead since
    /// iOS 18 (UIKit force-returns NO) and UIScene answers the modern selector
    /// earlier in the chain but aborts the extension, so this matches the
    /// application class exactly and calls the modern selector through its IMP.
    @MainActor
    private func openViaResponderChain(_ url: URL) {
        let modern = NSSelectorFromString("openURL:options:completionHandler:")
        guard let application = NSClassFromString("UIApplication") else { return }
        var responder: UIResponder? = self
        while let current = responder {
            if current.isKind(of: application),
               let method = class_getInstanceMethod(type(of: current), modern) {
                typealias Open = @convention(c) (AnyObject, Selector, NSURL, NSDictionary, AnyObject?) -> Void
                let call = unsafeBitCast(method_getImplementation(method), to: Open.self)
                call(current, modern, url as NSURL, NSDictionary(), nil)
                return
            }
            responder = current.next
        }
    }
}
`;

// When the share sheet offers Vis. The dictionary form of the rule knows web
// links, text, images, movies and file URLs only: an M4A that Google Drive
// shares as public.mpeg-4-audio, with no file URL, matched none of them, so
// Vis was not in the sheet. Links, text, audio, PDF, Markdown and Office files
// all conform to public.data; up to 8 attachments, as ShareViewController.maxFiles.
const sharePlistSource = `<?xml version="1.0" encoding="UTF-8"?>
<!DOCTYPE plist PUBLIC "-//Apple//DTD PLIST 1.0//EN" "http://www.apple.com/DTDs/PropertyList-1.0.dtd">
<plist version="1.0">
<dict>
\t<key>CFBundleDevelopmentRegion</key>
\t<string>$(DEVELOPMENT_LANGUAGE)</string>
\t<key>CFBundleDisplayName</key>
\t<string>Vis</string>
\t<key>CFBundleExecutable</key>
\t<string>$(EXECUTABLE_NAME)</string>
\t<key>CFBundleIdentifier</key>
\t<string>$(PRODUCT_BUNDLE_IDENTIFIER)</string>
\t<key>CFBundleInfoDictionaryVersion</key>
\t<string>6.0</string>
\t<key>CFBundleName</key>
\t<string>$(PRODUCT_NAME)</string>
\t<key>CFBundlePackageType</key>
\t<string>XPC!</string>
\t<key>CFBundleShortVersionString</key>
\t<string>$(MARKETING_VERSION)</string>
\t<key>CFBundleVersion</key>
\t<string>$(CURRENT_PROJECT_VERSION)</string>
\t<key>NSExtension</key>
\t<dict>
\t\t<key>NSExtensionAttributes</key>
\t\t<dict>
\t\t\t<key>NSExtensionActivationRule</key>
\t\t\t<string>SUBQUERY (extensionItems, $extensionItem, SUBQUERY ($extensionItem.attachments, $attachment, ANY $attachment.registeredTypeIdentifiers UTI-CONFORMS-TO &quot;public.data&quot;).@count &gt;= 1 AND SUBQUERY ($extensionItem.attachments, $attachment, ANY $attachment.registeredTypeIdentifiers UTI-CONFORMS-TO &quot;public.data&quot;).@count &lt;= 8).@count &gt;= 1</string>
\t\t</dict>
\t\t<key>NSExtensionPointIdentifier</key>
\t\t<string>com.apple.share-services</string>
\t\t<key>NSExtensionPrincipalClass</key>
\t\t<string>$(PRODUCT_MODULE_NAME).ShareViewController</string>
\t</dict>
</dict>
</plist>
`;

// The App Group is a CAPABILITY: BOTH signatures have to carry it, or
// `containerURL(forSecurityApplicationGroupIdentifier:)` answers nil and a shared
// file has nowhere to land. The app's own file also carries `aps-environment`,
// whose value only the release script knows (development vs production), so this
// writes it only when it is ABSENT — scripts/ios-release.mjs owns it after that.
const appGroupEntitlements = `<?xml version="1.0" encoding="UTF-8"?>
<!DOCTYPE plist PUBLIC "-//Apple//DTD PLIST 1.0//EN" "http://www.apple.com/DTDs/PropertyList-1.0.dtd">
<plist version="1.0">
<dict>
\t<key>com.apple.security.application-groups</key>
\t<array>
\t\t<string>${appGroup}</string>
\t</array>
</dict>
</plist>
`;

// App Intents live in the APP target, so `perform()` runs in the app process.
// One generated file holds the handshake constants of the gateway contract, the
// tested `native/shortcuts` core, and the intents. The project still has one
// entry for this file.
const gatewaySchema = JSON.parse(
  readFileSync(
    join(root, '../../contract/schema/gateway.json'),
    'utf8',
  ),
);
const handshake = gatewaySchema.$defs.handshake.properties;
const shortcutsCore = [
  'VisJSON', 'VisStructuredOutput', 'VisVocabulary', 'VisClient', 'VisShortcutsActions',
].map((name) => `native/shortcuts/Sources/VisShortcutsCore/${name}.swift`);
const shortcutsSource = [
  `// Generated by scripts/ios-prepare.mjs. Do not edit.
import Foundation

enum VisGatewayHandshake {
  static let protocolVersion = ${handshake.protocol.const}
  static let minGatewayProtocol = ${handshake.min_gateway.const}
}
`,
  ...[...shortcutsCore, 'native/ios/VisShortcutsIntents.swift'].map((path) =>
    readFileSync(join(root, path), 'utf8'),
  ),
].join('\n');

// ── 5. the icon badge ────────────────────────────────────────────────────────
// No gateway can count it: `aps.badge` is ABSOLUTE, and this device is paired
// with several machines that each know only their own sessions, so the last
// push to land would overwrite everyone else's number. Two native pieces that
// can see the whole device own it instead — a notification service extension
// that runs inside every arriving alert (`mutable-content` in the payload asks
// for it), and one plugin verb the app calls whenever it knows better.
const notifyDir = join(root, 'ios', 'App', 'VisNotify');
const notifyService = join(notifyDir, 'NotificationService.swift');
const notifyPlist = join(notifyDir, 'Info.plist');
const badgeSwift = join(appDir, 'VisBadge.swift');
const speechSwift = join(appDir, 'NativeSpeech.swift');
const hostSwift = join(appDir, 'VisHost.swift');
const capConfig = join(appDir, 'capacitor.config.json');

const notifyServiceSource = `import UserNotifications

/// The badge, decided on the device.
///
/// APNs never counts anything, so this extension does: it runs inside every
/// alert Vis delivers, counts the alerts still waiting in Notification Center
/// — that is exactly the answers the reader has not dealt with — and adds the
/// one being delivered now, which is not in there yet.
///
/// Nothing else about the alert is touched. The app writes the same number
/// from the other side while it is running (src/lib/badge.ts), and keeps the
/// tray honest by dropping the alerts of sessions that have since been read.
final class NotificationService: UNNotificationServiceExtension {
  private var handler: ((UNNotificationContent) -> Void)?
  private var pending: UNMutableNotificationContent?

  override func didReceive(
    _ request: UNNotificationRequest,
    withContentHandler contentHandler: @escaping (UNNotificationContent) -> Void
  ) {
    handler = contentHandler
    guard let content = request.content.mutableCopy() as? UNMutableNotificationContent else {
      contentHandler(request.content)
      return
    }
    pending = content
    UNUserNotificationCenter.current().getDeliveredNotifications { delivered in
      content.badge = NSNumber(value: delivered.count + 1)
      contentHandler(content)
    }
  }

  /// iOS gives an extension seconds, then delivers whatever it holds. Handing
  /// back the copy being mutated keeps the alert; only the count is lost.
  override func serviceExtensionTimeWillExpire() {
    guard let handler = handler, let pending = pending else { return }
    handler(pending)
  }
}
`;

const notifyPlistSource = `<?xml version="1.0" encoding="UTF-8"?>
<!DOCTYPE plist PUBLIC "-//Apple//DTD PLIST 1.0//EN" "http://www.apple.com/DTDs/PropertyList-1.0.dtd">
<plist version="1.0">
<dict>
\t<key>CFBundleDevelopmentRegion</key>
\t<string>$(DEVELOPMENT_LANGUAGE)</string>
\t<key>CFBundleDisplayName</key>
\t<string>Vis</string>
\t<key>CFBundleExecutable</key>
\t<string>$(EXECUTABLE_NAME)</string>
\t<key>CFBundleIdentifier</key>
\t<string>$(PRODUCT_BUNDLE_IDENTIFIER)</string>
\t<key>CFBundleInfoDictionaryVersion</key>
\t<string>6.0</string>
\t<key>CFBundleName</key>
\t<string>$(PRODUCT_NAME)</string>
\t<key>CFBundlePackageType</key>
\t<string>XPC!</string>
\t<key>CFBundleShortVersionString</key>
\t<string>$(MARKETING_VERSION)</string>
\t<key>CFBundleVersion</key>
\t<string>$(CURRENT_PROJECT_VERSION)</string>
\t<key>NSExtension</key>
\t<dict>
\t\t<key>NSExtensionPointIdentifier</key>
\t\t<string>com.apple.usernotifications.service</string>
\t\t<key>NSExtensionPrincipalClass</key>
\t\t<string>$(PRODUCT_MODULE_NAME).NotificationService</string>
\t</dict>
</dict>
</plist>
`;

// The app's half. `UNUserNotificationCenter.setBadgeCount` is the only way to
// write the icon badge and no Capacitor plugin this app ships exposes it, so
// this is the whole native surface: one verb, no state. Registered by name in
// `capacitor.config.json`'s `packageClassList`, which is how Capacitor finds a
// plugin that lives in the app target rather than in a package.
const badgeSource = `import Capacitor
import UIKit
import UserNotifications

@objc(VisBadgePlugin)
public class VisBadgePlugin: CAPPlugin, CAPBridgedPlugin {
  public let identifier = "VisBadgePlugin"
  public let jsName = "VisBadge"
  public let pluginMethods: [CAPPluginMethod] = [
    CAPPluginMethod(name: "set", returnType: CAPPluginReturnPromise)
  ]

  @objc public func set(_ call: CAPPluginCall) {
    let count = max(0, call.getInt("count") ?? 0)
    if #available(iOS 16.0, *) {
      UNUserNotificationCenter.current().setBadgeCount(count) { _ in call.resolve() }
    } else {
      DispatchQueue.main.async {
        UIApplication.shared.applicationIconBadgeNumber = count
        call.resolve()
      }
    }
  }
}
`;
const speechSource = `import AVFAudio
import Capacitor

@objc(NativeSpeechPlugin)
public class NativeSpeechPlugin: CAPPlugin, CAPBridgedPlugin, AVSpeechSynthesizerDelegate {
  public let identifier = "NativeSpeechPlugin"
  public let jsName = "NativeSpeech"
  public let pluginMethods: [CAPPluginMethod] = [
    CAPPluginMethod(name: "getVoices", returnType: CAPPluginReturnPromise),
    CAPPluginMethod(name: "speak", returnType: CAPPluginReturnPromise),
    CAPPluginMethod(name: "stop", returnType: CAPPluginReturnPromise)
  ]

  private let synthesizer = AVSpeechSynthesizer()
  private var pending: (utterance: AVSpeechUtterance, call: CAPPluginCall)?

  public override func load() {
    synthesizer.delegate = self
  }

  private func qualityTier(for voice: AVSpeechSynthesisVoice) -> (score: Int, suffix: String?) {
    if #available(iOS 16.0, *), voice.quality == .premium { return (500, "Premium") }
    if voice.quality == .enhanced { return (450, "Enhanced") }
    return (300, nil)
  }

  private func label(for voice: AVSpeechSynthesisVoice) -> String {
    guard let suffix = qualityTier(for: voice).suffix else { return voice.name }
    let marker = " (" + suffix + ")"
    return voice.name.hasSuffix(marker) ? voice.name : voice.name + marker
  }

  @objc public func getVoices(_ call: CAPPluginCall) {
    DispatchQueue.main.async {
      let voices: [[String: Any]] = AVSpeechSynthesisVoice.speechVoices().map { voice in
        [
          "id": voice.identifier,
          "label": self.label(for: voice),
          "language": voice.language,
          "is_default": AVSpeechSynthesisVoice(language: voice.language)?.identifier == voice.identifier,
          "quality": self.qualityTier(for: voice).score,
          "is_network_required": false
        ]
      }
      call.resolve(["voices": voices])
    }
  }

  @objc public func speak(_ call: CAPPluginCall) {
    guard let text = call.getString("text"), !text.isEmpty else {
      call.reject("Speech text is required.")
      return
    }

    DispatchQueue.main.async {
      self.finishPending()
      if self.synthesizer.isSpeaking || self.synthesizer.isPaused {
        self.synthesizer.stopSpeaking(at: .immediate)
      }

      let utterance = AVSpeechUtterance(string: text)
      let multiplier = Float(max(0.5, min(2.0, call.getDouble("rate") ?? 1.0)))
      utterance.rate = max(
        AVSpeechUtteranceMinimumSpeechRate,
        min(AVSpeechUtteranceMaximumSpeechRate, AVSpeechUtteranceDefaultSpeechRate * multiplier)
      )
      if let requestedVoice = call.getString("voice"),
         let voice = AVSpeechSynthesisVoice.speechVoices().first(where: { voice in
           voice.identifier == requestedVoice
         }) {
        utterance.voice = voice
      }

      self.pending = (utterance, call)
      self.synthesizer.speak(utterance)
    }
  }

  @objc public func stop(_ call: CAPPluginCall) {
    DispatchQueue.main.async {
      self.finishPending()
      if self.synthesizer.isSpeaking || self.synthesizer.isPaused {
        self.synthesizer.stopSpeaking(at: .immediate)
      }
      call.resolve()
    }
  }

  private func finishPending() {
    guard let active = pending else { return }
    pending = nil
    active.call.resolve()
  }

  private func finish(_ utterance: AVSpeechUtterance) {
    guard let active = pending, active.utterance === utterance else { return }
    pending = nil
    active.call.resolve()
  }

  public func speechSynthesizer(
    _ synthesizer: AVSpeechSynthesizer,
    didFinish utterance: AVSpeechUtterance
  ) {
    finish(utterance)
  }

  public func speechSynthesizer(
    _ synthesizer: AVSpeechSynthesizer,
    didCancel utterance: AVSpeechUtterance
  ) {
    finish(utterance)
  }
}
`;
const fileOk = (path, contents) => existsSync(path) && readFileSync(path, 'utf8') === contents;
const shareFilesOk =
  fileOk(shareController, shareControllerSource) &&
  fileOk(sharePlist, sharePlistSource) &&
  fileOk(shareEntitlements, appGroupEntitlements) &&
  fileOk(shortcutsSwift, shortcutsSource);
const notifyFilesOk =
  fileOk(notifyService, notifyServiceSource) &&
  fileOk(notifyPlist, notifyPlistSource) &&
  fileOk(badgeSwift, badgeSource);
const speechFileOk = fileOk(speechSwift, speechSource);
// THE HOST THE WEB LAYER CANNOT SEE. "Designed for iPad" on an Apple-silicon Mac is
// iOS WebKit in a Mac window: it answers `(pointer: coarse)` under a trackpad and
// UIKit posts keyboard frames for a keyboard it never draws, so the web layer's
// keyboard driver (`src/lib/viewport.ts`, via `src/lib/pointer.ts`) reserved a third
// of the window for keys nobody could see. `ProcessInfo.isiOSAppOnMac` is the truth,
// and this one-verb plugin (`src/lib/host.ts`) is how the web layer reads it.
//
// The plugin also gives the web view the colour of the launch screen. The web view shows
// its own colour until the page paints, and behind tiles that are not rendered during a
// fast scroll. The named colour has a dark appearance, so it follows the system: a fixed
// colour showed as a light flash between a dark launch screen and a dark page.
//
// It also removes the launch images that iOS keeps for the app, at each start. iOS keeps
// those images across an update and across a restart of the device, so an updated app kept
// the light launch screen of the build that it replaced. With no image kept, iOS makes one
// from the installed build at each start. Until the first restart of the device after an
// update, iOS can still make it from the replaced build.
const hostSource = `import Capacitor
import Foundation
import UIKit

@objc(VisHostPlugin)
public class VisHostPlugin: CAPPlugin, CAPBridgedPlugin {
  public let identifier = "VisHostPlugin"
  public let jsName = "VisHost"
  public let pluginMethods: [CAPPluginMethod] = [
    CAPPluginMethod(name: "info", returnType: CAPPluginReturnPromise),
    CAPPluginMethod(name: "selection", returnType: CAPPluginReturnPromise)
  ]

  public override func load() {
    dropLaunchImages()
    guard let ground = UIColor(named: "SplashBackground") else { return }
    bridge?.webView?.backgroundColor = ground
    bridge?.webView?.scrollView.backgroundColor = ground
  }

  @objc public func selection(_ call: CAPPluginCall) {
    DispatchQueue.main.async {
      UISelectionFeedbackGenerator().selectionChanged()
      call.resolve()
    }
  }

  private func dropLaunchImages() {
    guard let library = FileManager.default.urls(for: .libraryDirectory, in: .userDomainMask).first
    else { return }
    try? FileManager.default.removeItem(at: library.appendingPathComponent("SplashBoard"))
  }

  @objc public func info(_ call: CAPPluginCall) {
    var isMac = false
    if #available(iOS 14.0, *) {
      isMac = ProcessInfo.processInfo.isiOSAppOnMac
    }
    call.resolve(["isMac": isMac])
  }
}
`;
const hostFileOk = fileOk(hostSwift, hostSource);
const oauthSwift = join(appDir, 'OAuthLoopback.swift');
const oauthSource =
  embedOAuthPage(readFileSync(join(root, 'native/oauth/Sources/OAuthLoopback/OAuthLoopback.swift'), 'utf8')) +
  '\n' +
  readFileSync(join(root, 'native/ios/OAuthLoopbackPlugin.swift'), 'utf8');
const oauthFileOk = fileOk(oauthSwift, oauthSource);
const liveVoiceSwift = join(appDir, 'LiveVoice.swift');
const liveVoiceSource =
  readFileSync(join(root, 'native/live-voice/Sources/LiveVoice/LiveVoiceState.swift'), 'utf8') +
  '\n' +
  readFileSync(join(root, 'native/ios/LiveVoicePlugin.swift'), 'utf8');
const liveVoiceFileOk = fileOk(liveVoiceSwift, liveVoiceSource);
const pasteSwift = join(appDir, 'PasteMenu.swift');
const pasteSource = readFileSync(join(root, 'native/ios/PasteMenuPlugin.swift'), 'utf8');
const pasteFileOk = fileOk(pasteSwift, pasteSource);
const proxyBrowserSwift = join(appDir, 'ProxyBrowser.swift');
const proxyBrowserSource = readFileSync(join(root, 'native/ios/ProxyBrowserPlugin.swift'), 'utf8');
const proxyBrowserFileOk = fileOk(proxyBrowserSwift, proxyBrowserSource);
const sceneSwift = join(appDir, 'SceneDelegate.swift');
const sceneSource = readFileSync(join(root, 'native/ios/SceneDelegate.swift'), 'utf8');
const sceneFileOk = fileOk(sceneSwift, sceneSource);
// The Live Activity of a voice session: one file that the app and the widget
// extension share, and the extension's views.
const voiceDir = join(root, 'ios', 'App', 'VisVoice');
const voiceActivitySwift = join(appDir, 'VisVoiceActivity.swift');
const voiceActivitySource = readFileSync(join(root, 'native/ios/VisVoiceActivity.swift'), 'utf8');
const voiceWidgetSwift = join(voiceDir, 'VisVoiceWidget.swift');
const voiceWidgetSource = readFileSync(join(root, 'native/ios/VisVoiceWidget.swift'), 'utf8');
const voicePlist = join(voiceDir, 'Info.plist');
const voicePlistSource = `<?xml version="1.0" encoding="UTF-8"?>
<!DOCTYPE plist PUBLIC "-//Apple//DTD PLIST 1.0//EN" "http://www.apple.com/DTDs/PropertyList-1.0.dtd">
<plist version="1.0">
<dict>
\t<key>CFBundleDevelopmentRegion</key>
\t<string>$(DEVELOPMENT_LANGUAGE)</string>
\t<key>CFBundleDisplayName</key>
\t<string>Vis</string>
\t<key>CFBundleExecutable</key>
\t<string>$(EXECUTABLE_NAME)</string>
\t<key>CFBundleIdentifier</key>
\t<string>$(PRODUCT_BUNDLE_IDENTIFIER)</string>
\t<key>CFBundleInfoDictionaryVersion</key>
\t<string>6.0</string>
\t<key>CFBundleName</key>
\t<string>$(PRODUCT_NAME)</string>
\t<key>CFBundlePackageType</key>
\t<string>XPC!</string>
\t<key>CFBundleShortVersionString</key>
\t<string>$(MARKETING_VERSION)</string>
\t<key>CFBundleVersion</key>
\t<string>$(CURRENT_PROJECT_VERSION)</string>
\t<key>NSExtension</key>
\t<dict>
\t\t<key>NSExtensionPointIdentifier</key>
\t\t<string>com.apple.widgetkit-extension</string>
\t</dict>
</dict>
</plist>
`;
const voiceFilesOk =
  fileOk(voiceActivitySwift, voiceActivitySource) &&
  fileOk(voiceWidgetSwift, voiceWidgetSource) &&
  fileOk(voicePlist, voicePlistSource);
// `cap sync` rewrites this file from the INSTALLED packages, so plugin classes
// that live in the app target are dropped from it every time. Putting them back
// is exactly what this hook is for — it runs as `postsync`.
const appPluginClasses = [
  'VisBadgePlugin',
  'NativeSpeechPlugin',
  'VisHostPlugin',
  'OAuthLoopbackPlugin',
  'PasteMenuPlugin',
  'ProxyBrowserPlugin',
  'LiveVoicePlugin',
];
const capConfigJson = existsSync(capConfig) ? JSON.parse(readFileSync(capConfig, 'utf8')) : null;
const packageClassList = capConfigJson?.packageClassList ?? [];
const badgeConfigOk = !capConfigJson || packageClassList.includes('VisBadgePlugin');
const speechConfigOk = !capConfigJson || packageClassList.includes('NativeSpeechPlugin');
const hostConfigOk = !capConfigJson || packageClassList.includes('VisHostPlugin');
const oauthConfigOk = !capConfigJson || packageClassList.includes('OAuthLoopbackPlugin');
const pasteConfigOk = !capConfigJson || packageClassList.includes('PasteMenuPlugin');
const proxyBrowserConfigOk = !capConfigJson || packageClassList.includes('ProxyBrowserPlugin');
const liveVoiceConfigOk = !capConfigJson || packageClassList.includes('LiveVoicePlugin');
const capConfigOk =
  badgeConfigOk &&
  speechConfigOk &&
  hostConfigOk &&
  oauthConfigOk &&
  pasteConfigOk &&
  proxyBrowserConfigOk &&
  liveVoiceConfigOk;

let project = existsSync(pbxprojPath) ? readFileSync(pbxprojPath, 'utf8') : '';
if (!project) die('no ios/App/App.xcodeproj/project.pbxproj — run `npm run add:ios` first');
const projectBefore = project;

// Stable, obviously-ours object ids: a regenerated project never mints these, so
// re-running is a no-op instead of a second copy of the target.
const objectId = (n) => `5A11E5${n.toString(16).toUpperCase().padStart(18, '0')}`;
const ids = {
  extSwiftRef: objectId(1),
  extPlistRef: objectId(2),
  appexRef: objectId(3),
  group: objectId(4),
  sources: objectId(5),
  frameworks: objectId(6),
  resources: objectId(7),
  target: objectId(8),
  configList: objectId(9),
  debug: objectId(10),
  release: objectId(11),
  extSwiftBuild: objectId(12),
  embedPhase: objectId(13),
  embedBuild: objectId(14),
  dependency: objectId(15),
  proxy: objectId(16),
  shortcutsRef: objectId(17),
  shortcutsBuild: objectId(18),
};

const notifyIds = {
  swiftRef: objectId(19),
  plistRef: objectId(20),
  appexRef: objectId(21),
  group: objectId(22),
  sources: objectId(23),
  frameworks: objectId(24),
  resources: objectId(25),
  target: objectId(26),
  configList: objectId(27),
  debug: objectId(28),
  release: objectId(29),
  swiftBuild: objectId(30),
  embedBuild: objectId(31),
  dependency: objectId(32),
  proxy: objectId(33),
  badgeRef: objectId(34),
  badgeBuild: objectId(35),
};
const speechIds = {
  swiftRef: objectId(36),
  swiftBuild: objectId(37),
};
const hostIds = {
  swiftRef: objectId(38),
  swiftBuild: objectId(39),
};

const projectOk = project.includes(ids.target) && project.includes(ids.shortcutsRef);
const notifyProjectOk = project.includes(notifyIds.target) && project.includes(notifyIds.badgeRef);
const speechProjectOk =
  project.includes(speechIds.swiftRef) && project.includes(speechIds.swiftBuild);
const hostProjectOk = project.includes(hostIds.swiftRef) && project.includes(hostIds.swiftBuild);

const after = (pattern, addition, what) => {
  const match = pattern.exec(project);
  if (!match) die(`project.pbxproj: no ${what} to stamp an extension onto`);
  const at = match.index + match[0].length;
  project = project.slice(0, at) + addition + project.slice(at);
};
const before = (marker, addition) => {
  const at = project.indexOf(marker);
  if (at < 0) die(`project.pbxproj has no ${marker}`);
  project = project.slice(0, at) + addition + project.slice(at);
};

const projectObject = /([0-9A-Fa-f]{24}) \/\* Project object \*\//.exec(project)?.[1];
if (!projectObject) die('project.pbxproj has no Project object');
// An extension ships inside the app, so it carries the app's version pair —
// scripts/ios-release.mjs rewrites every occurrence of both before an archive.
const marketing = /MARKETING_VERSION = ([^;]+);/.exec(project)?.[1] ?? '1.0';
const buildVersion = /CURRENT_PROJECT_VERSION = ([^;]+);/.exec(project)?.[1] ?? '1';

const shareTarget = {
  name: 'VisShare',
  bundleSuffix: 'share',
  entitlements: 'VisShare/VisShare.entitlements',
};
const notifyTarget = { name: 'VisNotify', bundleSuffix: 'notify' };

// The share extension DOES need an entitlement of its own — the App Group that
// carries a shared file to the app. The notification service does not: the host's
// aps-environment on an app extension is rejected outright, and that extension is
// entitled by the notification it is handed, not by push.
// The colours of the app use CSS that WebKit has from iOS 16.4.
const IOS_FLOOR = '16.4';
project = project.replace(/IPHONEOS_DEPLOYMENT_TARGET = (\d+(?:\.\d+)?);/g, (line, version) =>
  Number(version) < Number(IOS_FLOOR) ? `IPHONEOS_DEPLOYMENT_TARGET = ${IOS_FLOOR};` : line);

const extensionSettings = (
  { name, bundleSuffix, entitlements, deployment = IOS_FLOOR },
  configId,
  configName,
  extra,
) => `\t\t${configId} /* ${configName} */ = {
\t\t\tisa = XCBuildConfiguration;
\t\t\tbuildSettings = {
${entitlements ? `\t\t\t\tCODE_SIGN_ENTITLEMENTS = ${entitlements};\n` : ''}\t\t\t\tCODE_SIGN_STYLE = Automatic;
\t\t\t\tCURRENT_PROJECT_VERSION = ${buildVersion};
\t\t\t\tGENERATE_INFOPLIST_FILE = NO;
\t\t\t\tINFOPLIST_FILE = ${name}/Info.plist;
\t\t\t\tIPHONEOS_DEPLOYMENT_TARGET = ${deployment};
\t\t\t\tLD_RUNPATH_SEARCH_PATHS = (
\t\t\t\t\t"$(inherited)",
\t\t\t\t\t"@executable_path/Frameworks",
\t\t\t\t\t"@executable_path/../../Frameworks",
\t\t\t\t);
\t\t\t\tMARKETING_VERSION = ${marketing};
\t\t\t\tPRODUCT_BUNDLE_IDENTIFIER = ${bundleId}.${bundleSuffix};
\t\t\t\tPRODUCT_NAME = "$(TARGET_NAME)";
\t\t\t\tSKIP_INSTALL = YES;
${extra}\t\t\t\tSWIFT_VERSION = 5.0;
\t\t\t\tTARGETED_DEVICE_FAMILY = "1,2";
\t\t\t};
\t\t\tname = ${configName};
\t\t};
`;

if (!projectOk) {
  // App target first: the additions below carry the same shapes (an empty
  // `dependencies`, a `Resources` phase) and would otherwise be matched instead.
  after(
    /\n(\s*)[0-9A-Fa-f]{24} \/\* AppDelegate\.swift in Sources \*\/,/,
    `\n\t\t\t\t${ids.shortcutsBuild} /* VisShortcuts.swift in Sources */,`,
    'App Sources phase',
  );
  after(
    /\n(\s*)[0-9A-Fa-f]{24} \/\* AppDelegate\.swift \*\/,/,
    `\n\t\t\t\t${ids.shortcutsRef} /* VisShortcuts.swift */,`,
    'App group',
  );
  after(
    /\n(\s*)[0-9A-Fa-f]{24} \/\* Resources \*\/,/,
    `\n\t\t\t\t${ids.embedPhase} /* Embed Foundation Extensions */,`,
    'App buildPhases',
  );
  project = project.replace(
    /\n(\s*)dependencies = \(\n\s*\);/,
    `\n$1dependencies = (\n$1\t${ids.dependency} /* PBXTargetDependency */,\n$1);`,
  );
  after(
    /\n(\s*)[0-9A-Fa-f]{24} \/\* App\.app \*\/,/,
    `\n\t\t\t\t${ids.appexRef} /* VisShare.appex */,`,
    'Products group',
  );
  after(/\n(\s*)targets = \(/, `\n\t\t\t\t${ids.target} /* VisShare */,`, 'targets list');
  after(
    /TargetAttributes = \{/,
    `\n\t\t\t\t\t${ids.target} = {\n\t\t\t\t\t\tProvisioningStyle = Automatic;\n\t\t\t\t\t};`,
    'TargetAttributes',
  );
  // The group that holds the extension's own sources.
  before(
    '/* End PBXGroup section */',
    `\t\t${ids.group} /* VisShare */ = {
\t\t\tisa = PBXGroup;
\t\t\tchildren = (
\t\t\t\t${ids.extSwiftRef} /* ShareViewController.swift */,
\t\t\t\t${ids.extPlistRef} /* Info.plist */,
\t\t\t);
\t\t\tpath = VisShare;
\t\t\tsourceTree = "<group>";
\t\t};
`,
  );
  after(
    /\n(\s*)[0-9A-Fa-f]{24} \/\* Products \*\/,/,
    `\n\t\t\t\t${ids.group} /* VisShare */,`,
    'main group',
  );

  before(
    '/* End PBXBuildFile section */',
    `\t\t${ids.extSwiftBuild} /* ShareViewController.swift in Sources */ = {isa = PBXBuildFile; fileRef = ${ids.extSwiftRef} /* ShareViewController.swift */; };
\t\t${ids.embedBuild} /* VisShare.appex in Embed Foundation Extensions */ = {isa = PBXBuildFile; fileRef = ${ids.appexRef} /* VisShare.appex */; settings = {ATTRIBUTES = (RemoveHeadersOnCopy, ); }; };
\t\t${ids.shortcutsBuild} /* VisShortcuts.swift in Sources */ = {isa = PBXBuildFile; fileRef = ${ids.shortcutsRef} /* VisShortcuts.swift */; };
`,
  );
  before(
    '/* End PBXFileReference section */',
    `\t\t${ids.appexRef} /* VisShare.appex */ = {isa = PBXFileReference; explicitFileType = "wrapper.app-extension"; includeInIndex = 0; path = VisShare.appex; sourceTree = BUILT_PRODUCTS_DIR; };
\t\t${ids.extSwiftRef} /* ShareViewController.swift */ = {isa = PBXFileReference; lastKnownFileType = sourcecode.swift; path = ShareViewController.swift; sourceTree = "<group>"; };
\t\t${ids.extPlistRef} /* Info.plist */ = {isa = PBXFileReference; lastKnownFileType = text.plist.xml; path = Info.plist; sourceTree = "<group>"; };
\t\t${ids.shortcutsRef} /* VisShortcuts.swift */ = {isa = PBXFileReference; lastKnownFileType = sourcecode.swift; path = VisShortcuts.swift; sourceTree = "<group>"; };
`,
  );
  before(
    '/* End PBXFrameworksBuildPhase section */',
    `\t\t${ids.frameworks} /* Frameworks */ = {
\t\t\tisa = PBXFrameworksBuildPhase;
\t\t\tbuildActionMask = 2147483647;
\t\t\tfiles = (
\t\t\t);
\t\t\trunOnlyForDeploymentPostprocessing = 0;
\t\t};
`,
  );
  before(
    '/* Begin PBXFileReference section */',
    `/* Begin PBXCopyFilesBuildPhase section */
\t\t${ids.embedPhase} /* Embed Foundation Extensions */ = {
\t\t\tisa = PBXCopyFilesBuildPhase;
\t\t\tbuildActionMask = 2147483647;
\t\t\tdstPath = "";
\t\t\tdstSubfolderSpec = 13;
\t\t\tfiles = (
\t\t\t\t${ids.embedBuild} /* VisShare.appex in Embed Foundation Extensions */,
\t\t\t);
\t\t\tname = "Embed Foundation Extensions";
\t\t\trunOnlyForDeploymentPostprocessing = 0;
\t\t};
/* End PBXCopyFilesBuildPhase section */

`,
  );
  before(
    '/* End PBXNativeTarget section */',
    `\t\t${ids.target} /* VisShare */ = {
\t\t\tisa = PBXNativeTarget;
\t\t\tbuildConfigurationList = ${ids.configList} /* Build configuration list for PBXNativeTarget "VisShare" */;
\t\t\tbuildPhases = (
\t\t\t\t${ids.sources} /* Sources */,
\t\t\t\t${ids.frameworks} /* Frameworks */,
\t\t\t\t${ids.resources} /* Resources */,
\t\t\t);
\t\t\tbuildRules = (
\t\t\t);
\t\t\tdependencies = (
\t\t\t);
\t\t\tname = VisShare;
\t\t\tproductName = VisShare;
\t\t\tproductReference = ${ids.appexRef} /* VisShare.appex */;
\t\t\tproductType = "com.apple.product-type.app-extension";
\t\t};
`,
  );
  before(
    '/* End PBXResourcesBuildPhase section */',
    `\t\t${ids.resources} /* Resources */ = {
\t\t\tisa = PBXResourcesBuildPhase;
\t\t\tbuildActionMask = 2147483647;
\t\t\tfiles = (
\t\t\t);
\t\t\trunOnlyForDeploymentPostprocessing = 0;
\t\t};
`,
  );
  before(
    '/* End PBXSourcesBuildPhase section */',
    `\t\t${ids.sources} /* Sources */ = {
\t\t\tisa = PBXSourcesBuildPhase;
\t\t\tbuildActionMask = 2147483647;
\t\t\tfiles = (
\t\t\t\t${ids.extSwiftBuild} /* ShareViewController.swift in Sources */,
\t\t\t);
\t\t\trunOnlyForDeploymentPostprocessing = 0;
\t\t};
`,
  );
  before(
    '/* Begin XCBuildConfiguration section */',
    `/* Begin PBXContainerItemProxy section */
\t\t${ids.proxy} /* PBXContainerItemProxy */ = {
\t\t\tisa = PBXContainerItemProxy;
\t\t\tcontainerPortal = ${projectObject} /* Project object */;
\t\t\tproxyType = 1;
\t\t\tremoteGlobalIDString = ${ids.target};
\t\t\tremoteInfo = VisShare;
\t\t};
/* End PBXContainerItemProxy section */

/* Begin PBXTargetDependency section */
\t\t${ids.dependency} /* PBXTargetDependency */ = {
\t\t\tisa = PBXTargetDependency;
\t\t\ttarget = ${ids.target} /* VisShare */;
\t\t\ttargetProxy = ${ids.proxy} /* PBXContainerItemProxy */;
\t\t};
/* End PBXTargetDependency section */

`,
  );
  before(
    '/* End XCBuildConfiguration section */',
    extensionSettings(
      shareTarget,
      ids.debug,
      'Debug',
      '\t\t\t\tSWIFT_ACTIVE_COMPILATION_CONDITIONS = DEBUG;\n',
    ) +
      extensionSettings(
        shareTarget,
        ids.release,
        'Release',
        '\t\t\t\tSWIFT_ACTIVE_COMPILATION_CONDITIONS = "";\n',
      ),
  );
  before(
    '/* End XCConfigurationList section */',
    `\t\t${ids.configList} /* Build configuration list for PBXNativeTarget "VisShare" */ = {
\t\t\tisa = XCConfigurationList;
\t\t\tbuildConfigurations = (
\t\t\t\t${ids.debug} /* Debug */,
\t\t\t\t${ids.release} /* Release */,
\t\t\t);
\t\t\tdefaultConfigurationIsVisible = 0;
\t\t\tdefaultConfigurationName = Release;
\t\t};
`,
  );
}

// The same target once more, for notifications — with two differences that
// matter: the app's dependency list and the Embed Foundation Extensions phase
// already exist, so this one JOINS them instead of stamping a second copy, and
// the badge plugin is a plain Swift file compiled into the APP target.
if (!notifyProjectOk) {
  after(
    /\n(\s*)[0-9A-Fa-f]{24} \/\* AppDelegate\.swift in Sources \*\/,/,
    `\n\t\t\t\t${notifyIds.badgeBuild} /* VisBadge.swift in Sources */,`,
    'App Sources phase',
  );
  after(
    /\n(\s*)[0-9A-Fa-f]{24} \/\* AppDelegate\.swift \*\/,/,
    `\n\t\t\t\t${notifyIds.badgeRef} /* VisBadge.swift */,`,
    'App group',
  );
  after(
    new RegExp(`\\n(\\s*)${ids.dependency} \\/\\* PBXTargetDependency \\*\\/,`),
    `\n\t\t\t\t${notifyIds.dependency} /* PBXTargetDependency */,`,
    'App dependencies list',
  );
  after(
    new RegExp(
      `\\n(\\s*)${ids.embedBuild} \\/\\* VisShare\\.appex in Embed Foundation Extensions \\*\\/,`,
    ),
    `\n\t\t\t\t${notifyIds.embedBuild} /* VisNotify.appex in Embed Foundation Extensions */,`,
    'Embed Foundation Extensions phase',
  );
  after(
    /\n(\s*)[0-9A-Fa-f]{24} \/\* App\.app \*\/,/,
    `\n\t\t\t\t${notifyIds.appexRef} /* VisNotify.appex */,`,
    'Products group',
  );
  after(/\n(\s*)targets = \(/, `\n\t\t\t\t${notifyIds.target} /* VisNotify */,`, 'targets list');
  after(
    /TargetAttributes = \{/,
    `\n\t\t\t\t\t${notifyIds.target} = {\n\t\t\t\t\t\tProvisioningStyle = Automatic;\n\t\t\t\t\t};`,
    'TargetAttributes',
  );
  before(
    '/* End PBXGroup section */',
    `\t\t${notifyIds.group} /* VisNotify */ = {
\t\t\tisa = PBXGroup;
\t\t\tchildren = (
\t\t\t\t${notifyIds.swiftRef} /* NotificationService.swift */,
\t\t\t\t${notifyIds.plistRef} /* Info.plist */,
\t\t\t);
\t\t\tpath = VisNotify;
\t\t\tsourceTree = "<group>";
\t\t};
`,
  );
  after(
    /\n(\s*)[0-9A-Fa-f]{24} \/\* Products \*\/,/,
    `\n\t\t\t\t${notifyIds.group} /* VisNotify */,`,
    'main group',
  );
  before(
    '/* End PBXBuildFile section */',
    `\t\t${notifyIds.swiftBuild} /* NotificationService.swift in Sources */ = {isa = PBXBuildFile; fileRef = ${notifyIds.swiftRef} /* NotificationService.swift */; };
\t\t${notifyIds.embedBuild} /* VisNotify.appex in Embed Foundation Extensions */ = {isa = PBXBuildFile; fileRef = ${notifyIds.appexRef} /* VisNotify.appex */; settings = {ATTRIBUTES = (RemoveHeadersOnCopy, ); }; };
\t\t${notifyIds.badgeBuild} /* VisBadge.swift in Sources */ = {isa = PBXBuildFile; fileRef = ${notifyIds.badgeRef} /* VisBadge.swift */; };
`,
  );
  before(
    '/* End PBXFileReference section */',
    `\t\t${notifyIds.appexRef} /* VisNotify.appex */ = {isa = PBXFileReference; explicitFileType = "wrapper.app-extension"; includeInIndex = 0; path = VisNotify.appex; sourceTree = BUILT_PRODUCTS_DIR; };
\t\t${notifyIds.swiftRef} /* NotificationService.swift */ = {isa = PBXFileReference; lastKnownFileType = sourcecode.swift; path = NotificationService.swift; sourceTree = "<group>"; };
\t\t${notifyIds.plistRef} /* Info.plist */ = {isa = PBXFileReference; lastKnownFileType = text.plist.xml; path = Info.plist; sourceTree = "<group>"; };
\t\t${notifyIds.badgeRef} /* VisBadge.swift */ = {isa = PBXFileReference; lastKnownFileType = sourcecode.swift; path = VisBadge.swift; sourceTree = "<group>"; };
`,
  );
  before(
    '/* End PBXFrameworksBuildPhase section */',
    `\t\t${notifyIds.frameworks} /* Frameworks */ = {
\t\t\tisa = PBXFrameworksBuildPhase;
\t\t\tbuildActionMask = 2147483647;
\t\t\tfiles = (
\t\t\t);
\t\t\trunOnlyForDeploymentPostprocessing = 0;
\t\t};
`,
  );
  before(
    '/* End PBXNativeTarget section */',
    `\t\t${notifyIds.target} /* VisNotify */ = {
\t\t\tisa = PBXNativeTarget;
\t\t\tbuildConfigurationList = ${notifyIds.configList} /* Build configuration list for PBXNativeTarget "VisNotify" */;
\t\t\tbuildPhases = (
\t\t\t\t${notifyIds.sources} /* Sources */,
\t\t\t\t${notifyIds.frameworks} /* Frameworks */,
\t\t\t\t${notifyIds.resources} /* Resources */,
\t\t\t);
\t\t\tbuildRules = (
\t\t\t);
\t\t\tdependencies = (
\t\t\t);
\t\t\tname = VisNotify;
\t\t\tproductName = VisNotify;
\t\t\tproductReference = ${notifyIds.appexRef} /* VisNotify.appex */;
\t\t\tproductType = "com.apple.product-type.app-extension";
\t\t};
`,
  );
  before(
    '/* End PBXResourcesBuildPhase section */',
    `\t\t${notifyIds.resources} /* Resources */ = {
\t\t\tisa = PBXResourcesBuildPhase;
\t\t\tbuildActionMask = 2147483647;
\t\t\tfiles = (
\t\t\t);
\t\t\trunOnlyForDeploymentPostprocessing = 0;
\t\t};
`,
  );
  before(
    '/* End PBXSourcesBuildPhase section */',
    `\t\t${notifyIds.sources} /* Sources */ = {
\t\t\tisa = PBXSourcesBuildPhase;
\t\t\tbuildActionMask = 2147483647;
\t\t\tfiles = (
\t\t\t\t${notifyIds.swiftBuild} /* NotificationService.swift in Sources */,
\t\t\t);
\t\t\trunOnlyForDeploymentPostprocessing = 0;
\t\t};
`,
  );
  before(
    '/* End PBXContainerItemProxy section */',
    `\t\t${notifyIds.proxy} /* PBXContainerItemProxy */ = {
\t\t\tisa = PBXContainerItemProxy;
\t\t\tcontainerPortal = ${projectObject} /* Project object */;
\t\t\tproxyType = 1;
\t\t\tremoteGlobalIDString = ${notifyIds.target};
\t\t\tremoteInfo = VisNotify;
\t\t};
`,
  );
  before(
    '/* End PBXTargetDependency section */',
    `\t\t${notifyIds.dependency} /* PBXTargetDependency */ = {
\t\t\tisa = PBXTargetDependency;
\t\t\ttarget = ${notifyIds.target} /* VisNotify */;
\t\t\ttargetProxy = ${notifyIds.proxy} /* PBXContainerItemProxy */;
\t\t};
`,
  );
  before(
    '/* End XCBuildConfiguration section */',
    extensionSettings(
      notifyTarget,
      notifyIds.debug,
      'Debug',
      '\t\t\t\tSWIFT_ACTIVE_COMPILATION_CONDITIONS = DEBUG;\n',
    ) +
      extensionSettings(
        notifyTarget,
        notifyIds.release,
        'Release',
        '\t\t\t\tSWIFT_ACTIVE_COMPILATION_CONDITIONS = "";\n',
      ),
  );
  before(
    '/* End XCConfigurationList section */',
    `\t\t${notifyIds.configList} /* Build configuration list for PBXNativeTarget "VisNotify" */ = {
\t\t\tisa = XCConfigurationList;
\t\t\tbuildConfigurations = (
\t\t\t\t${notifyIds.debug} /* Debug */,
\t\t\t\t${notifyIds.release} /* Release */,
\t\t\t);
\t\t\tdefaultConfigurationIsVisible = 0;
\t\t\tdefaultConfigurationName = Release;
\t\t};
`,
  );
}

// NativeSpeech is an app plugin, independent of either extension target. Add it even when
// this checkout was already prepared by an older version of the hook.
if (!speechProjectOk) {
  after(
    new RegExp('[0-9A-Fa-f]{24} /[*] AppDelegate[.]swift in Sources [*]/,'),
    `\n\t\t\t\t${speechIds.swiftBuild} /* NativeSpeech.swift in Sources */,`,
    'App Sources phase',
  );
  after(
    new RegExp('[0-9A-Fa-f]{24} /[*] AppDelegate[.]swift [*]/,'),
    `\n\t\t\t\t${speechIds.swiftRef} /* NativeSpeech.swift */,`,
    'App group',
  );
  before(
    '/* End PBXBuildFile section */',
    `\t\t${speechIds.swiftBuild} /* NativeSpeech.swift in Sources */ = {isa = PBXBuildFile; fileRef = ${speechIds.swiftRef} /* NativeSpeech.swift */; };\n`,
  );
  before(
    '/* End PBXFileReference section */',
    `\t\t${speechIds.swiftRef} /* NativeSpeech.swift */ = {isa = PBXFileReference; lastKnownFileType = sourcecode.swift; path = NativeSpeech.swift; sourceTree = "<group>"; };\n`,
  );
}
// VisHost is the same kind of app plugin: one Swift file compiled into the app target.
if (!hostProjectOk) {
  after(
    new RegExp('[0-9A-Fa-f]{24} /[*] AppDelegate[.]swift in Sources [*]/,'),
    `\n\t\t\t\t${hostIds.swiftBuild} /* VisHost.swift in Sources */,`,
    'App Sources phase',
  );
  after(
    new RegExp('[0-9A-Fa-f]{24} /[*] AppDelegate[.]swift [*]/,'),
    `\n\t\t\t\t${hostIds.swiftRef} /* VisHost.swift */,`,
    'App group',
  );
  before(
    '/* End PBXBuildFile section */',
    `\t\t${hostIds.swiftBuild} /* VisHost.swift in Sources */ = {isa = PBXBuildFile; fileRef = ${hostIds.swiftRef} /* VisHost.swift */; };\n`,
  );
  before(
    '/* End PBXFileReference section */',
    `\t\t${hostIds.swiftRef} /* VisHost.swift */ = {isa = PBXFileReference; lastKnownFileType = sourcecode.swift; path = VisHost.swift; sourceTree = "<group>"; };\n`,
  );
}
const oauthIds = { swiftRef: objectId(40), swiftBuild: objectId(41) };
const oauthProjectOk = project.includes(oauthIds.swiftRef) && project.includes(oauthIds.swiftBuild);
if (!oauthProjectOk) {
  after(
    new RegExp('[0-9A-Fa-f]{24} /[*] AppDelegate[.]swift in Sources [*]/,'),
    `\n\t\t\t\t${oauthIds.swiftBuild} /* OAuthLoopback.swift in Sources */,`,
    'App Sources phase',
  );
  after(
    new RegExp('[0-9A-Fa-f]{24} /[*] AppDelegate[.]swift [*]/,'),
    `\n\t\t\t\t${oauthIds.swiftRef} /* OAuthLoopback.swift */,`,
    'App group',
  );
  before(
    '/* End PBXBuildFile section */',
    `\t\t${oauthIds.swiftBuild} /* OAuthLoopback.swift in Sources */ = {isa = PBXBuildFile; fileRef = ${oauthIds.swiftRef} /* OAuthLoopback.swift */; };\n`,
  );
  before(
    '/* End PBXFileReference section */',
    `\t\t${oauthIds.swiftRef} /* OAuthLoopback.swift */ = {isa = PBXFileReference; lastKnownFileType = sourcecode.swift; path = OAuthLoopback.swift; sourceTree = "<group>"; };\n`,
  );
}
// Older voice builds used the IDs now assigned to PasteMenu. Remove only those
// generated LiveVoice entries; keep signing settings and all other objects.
const pasteIds = { swiftRef: objectId(42), swiftBuild: objectId(43) };
const legacyVoiceLine = new RegExp(
  `^\\t+(${pasteIds.swiftRef}|${pasteIds.swiftBuild}) /\\* LiveVoice[.]swift(?: in Sources)? \\*/[^\\n]*\\n`,
  'gm',
);
const withoutLegacyVoice = project.replace(legacyVoiceLine, '');
const legacyVoiceProject = withoutLegacyVoice !== project;
if (!check) project = withoutLegacyVoice;
const sourceProjectOk = (name, sourceIds) => {
  const source = `${name}.swift`;
  return (
    !(check && legacyVoiceProject) &&
    project.includes(
      `${sourceIds.swiftRef} /* ${source} */ = {isa = PBXFileReference; lastKnownFileType = sourcecode.swift; path = ${source}; sourceTree = "<group>"; };`,
    ) &&
    project.includes(
      `${sourceIds.swiftBuild} /* ${source} in Sources */ = {isa = PBXBuildFile; fileRef = ${sourceIds.swiftRef} /* ${source} */; };`,
    ) &&
    project.includes(`${sourceIds.swiftRef} /* ${source} */,`) &&
    project.includes(`${sourceIds.swiftBuild} /* ${source} in Sources */,`)
  );
};
// PasteMenu is the same kind of app plugin: one Swift file compiled into the app target.
const pasteProjectOk = sourceProjectOk('PasteMenu', pasteIds);
if (!pasteProjectOk) {
  after(
    new RegExp('[0-9A-Fa-f]{24} /[*] AppDelegate[.]swift in Sources [*]/,'),
    `\n\t\t\t\t${pasteIds.swiftBuild} /* PasteMenu.swift in Sources */,`,
    'App Sources phase',
  );
  after(
    new RegExp('[0-9A-Fa-f]{24} /[*] AppDelegate[.]swift [*]/,'),
    `\n\t\t\t\t${pasteIds.swiftRef} /* PasteMenu.swift */,`,
    'App group',
  );
  before(
    '/* End PBXBuildFile section */',
    `\t\t${pasteIds.swiftBuild} /* PasteMenu.swift in Sources */ = {isa = PBXBuildFile; fileRef = ${pasteIds.swiftRef} /* PasteMenu.swift */; };\n`,
  );
  before(
    '/* End PBXFileReference section */',
    `\t\t${pasteIds.swiftRef} /* PasteMenu.swift */ = {isa = PBXFileReference; lastKnownFileType = sourcecode.swift; path = PasteMenu.swift; sourceTree = "<group>"; };\n`,
  );
}
// ProxyBrowser is the same kind of app plugin: the in-app browser for private links.
const proxyBrowserIds = { swiftRef: objectId(64), swiftBuild: objectId(65) };
const proxyBrowserProjectOk = sourceProjectOk('ProxyBrowser', proxyBrowserIds);
if (!proxyBrowserProjectOk) {
  after(
    new RegExp('[0-9A-Fa-f]{24} /[*] AppDelegate[.]swift in Sources [*]/,'),
    `\n\t\t\t\t${proxyBrowserIds.swiftBuild} /* ProxyBrowser.swift in Sources */,`,
    'App Sources phase',
  );
  after(
    new RegExp('[0-9A-Fa-f]{24} /[*] AppDelegate[.]swift [*]/,'),
    `\n\t\t\t\t${proxyBrowserIds.swiftRef} /* ProxyBrowser.swift */,`,
    'App group',
  );
  before(
    '/* End PBXBuildFile section */',
    `\t\t${proxyBrowserIds.swiftBuild} /* ProxyBrowser.swift in Sources */ = {isa = PBXBuildFile; fileRef = ${proxyBrowserIds.swiftRef} /* ProxyBrowser.swift */; };\n`,
  );
  before(
    '/* End PBXFileReference section */',
    `\t\t${proxyBrowserIds.swiftRef} /* ProxyBrowser.swift */ = {isa = PBXFileReference; lastKnownFileType = sourcecode.swift; path = ProxyBrowser.swift; sourceTree = "<group>"; };\n`,
  );
}
// The scene delegate is one Swift file in the app target. Capacitor's current template
// already compiles a SceneDelegate.swift, so only an older project gets these entries.
// The file itself is always ours: the window comes from the storyboard alone.
const sceneIds = { swiftRef: objectId(66), swiftBuild: objectId(67) };
const sceneProjectOk =
  sourceProjectOk('SceneDelegate', sceneIds) ||
  (!project.includes(sceneIds.swiftRef) &&
    /[0-9A-Fa-f]{24} \/\* SceneDelegate\.swift in Sources \*\/,/.test(project));
if (!sceneProjectOk) {
  after(
    new RegExp('[0-9A-Fa-f]{24} /[*] AppDelegate[.]swift in Sources [*]/,'),
    `\n\t\t\t\t${sceneIds.swiftBuild} /* SceneDelegate.swift in Sources */,`,
    'App Sources phase',
  );
  after(
    new RegExp('[0-9A-Fa-f]{24} /[*] AppDelegate[.]swift [*]/,'),
    `\n\t\t\t\t${sceneIds.swiftRef} /* SceneDelegate.swift */,`,
    'App group',
  );
  before(
    '/* End PBXBuildFile section */',
    `\t\t${sceneIds.swiftBuild} /* SceneDelegate.swift in Sources */ = {isa = PBXBuildFile; fileRef = ${sceneIds.swiftRef} /* SceneDelegate.swift */; };\n`,
  );
  before(
    '/* End PBXFileReference section */',
    `\t\t${sceneIds.swiftRef} /* SceneDelegate.swift */ = {isa = PBXFileReference; lastKnownFileType = sourcecode.swift; path = SceneDelegate.swift; sourceTree = "<group>"; };\n`,
  );
}
const liveVoiceIds = { swiftRef: objectId(44), swiftBuild: objectId(45) };
const liveVoiceProjectOk = sourceProjectOk('LiveVoice', liveVoiceIds);
if (!liveVoiceProjectOk) {
  after(
    new RegExp('[0-9A-Fa-f]{24} /[*] AppDelegate[.]swift in Sources [*]/,'),
    `\n\t\t\t\t${liveVoiceIds.swiftBuild} /* LiveVoice.swift in Sources */,`,
    'App Sources phase',
  );
  after(
    new RegExp('[0-9A-Fa-f]{24} /[*] AppDelegate[.]swift [*]/,'),
    `\n\t\t\t\t${liveVoiceIds.swiftRef} /* LiveVoice.swift */,`,
    'App group',
  );
  before(
    '/* End PBXBuildFile section */',
    `\t\t${liveVoiceIds.swiftBuild} /* LiveVoice.swift in Sources */ = {isa = PBXBuildFile; fileRef = ${liveVoiceIds.swiftRef} /* LiveVoice.swift */; };\n`,
  );
  before(
    '/* End PBXFileReference section */',
    `\t\t${liveVoiceIds.swiftRef} /* LiveVoice.swift */ = {isa = PBXFileReference; lastKnownFileType = sourcecode.swift; path = LiveVoice.swift; sourceTree = "<group>"; };\n`,
  );
}
// The Live Activity of a voice session is a widget extension. The app and the
// extension both compile VisVoiceActivity.swift; the views are in the extension.
// The lock-screen buttons need iOS 17, so that is the extension's minimum.
const voiceIds = {
  activityRef: objectId(46),
  activityBuild: objectId(47),
  activityWidgetBuild: objectId(48),
  widgetRef: objectId(49),
  widgetBuild: objectId(50),
  plistRef: objectId(51),
  appexRef: objectId(52),
  group: objectId(53),
  sources: objectId(54),
  frameworks: objectId(55),
  resources: objectId(56),
  target: objectId(57),
  configList: objectId(58),
  debug: objectId(59),
  release: objectId(60),
  embedBuild: objectId(61),
  dependency: objectId(62),
  proxy: objectId(63),
};
const voiceTarget = { name: 'VisVoice', bundleSuffix: 'voice', deployment: '17.0' };
const voiceProjectOk = project.includes(voiceIds.target) && project.includes(voiceIds.activityRef);
if (!voiceProjectOk) {
  after(
    new RegExp('[0-9A-Fa-f]{24} /[*] AppDelegate[.]swift in Sources [*]/,'),
    `\n\t\t\t\t${voiceIds.activityBuild} /* VisVoiceActivity.swift in Sources */,`,
    'App Sources phase',
  );
  after(
    new RegExp('[0-9A-Fa-f]{24} /[*] AppDelegate[.]swift [*]/,'),
    `\n\t\t\t\t${voiceIds.activityRef} /* VisVoiceActivity.swift */,`,
    'App group',
  );
  after(
    new RegExp(`\\n(\\s*)${ids.dependency} \\/\\* PBXTargetDependency \\*\\/,`),
    `\n\t\t\t\t${voiceIds.dependency} /* PBXTargetDependency */,`,
    'App dependencies list',
  );
  after(
    new RegExp(
      `\\n(\\s*)${ids.embedBuild} \\/\\* VisShare\\.appex in Embed Foundation Extensions \\*\\/,`,
    ),
    `\n\t\t\t\t${voiceIds.embedBuild} /* VisVoice.appex in Embed Foundation Extensions */,`,
    'Embed Foundation Extensions phase',
  );
  after(
    /\n(\s*)[0-9A-Fa-f]{24} \/\* App\.app \*\/,/,
    `\n\t\t\t\t${voiceIds.appexRef} /* VisVoice.appex */,`,
    'Products group',
  );
  after(/\n(\s*)targets = \(/, `\n\t\t\t\t${voiceIds.target} /* VisVoice */,`, 'targets list');
  after(
    /TargetAttributes = \{/,
    `\n\t\t\t\t\t${voiceIds.target} = {\n\t\t\t\t\t\tProvisioningStyle = Automatic;\n\t\t\t\t\t};`,
    'TargetAttributes',
  );
  before(
    '/* End PBXGroup section */',
    `\t\t${voiceIds.group} /* VisVoice */ = {
\t\t\tisa = PBXGroup;
\t\t\tchildren = (
\t\t\t\t${voiceIds.widgetRef} /* VisVoiceWidget.swift */,
\t\t\t\t${voiceIds.plistRef} /* Info.plist */,
\t\t\t);
\t\t\tpath = VisVoice;
\t\t\tsourceTree = "<group>";
\t\t};
`,
  );
  after(
    /\n(\s*)[0-9A-Fa-f]{24} \/\* Products \*\/,/,
    `\n\t\t\t\t${voiceIds.group} /* VisVoice */,`,
    'main group',
  );
  before(
    '/* End PBXBuildFile section */',
    `\t\t${voiceIds.activityBuild} /* VisVoiceActivity.swift in Sources */ = {isa = PBXBuildFile; fileRef = ${voiceIds.activityRef} /* VisVoiceActivity.swift */; };
\t\t${voiceIds.activityWidgetBuild} /* VisVoiceActivity.swift in Sources */ = {isa = PBXBuildFile; fileRef = ${voiceIds.activityRef} /* VisVoiceActivity.swift */; };
\t\t${voiceIds.widgetBuild} /* VisVoiceWidget.swift in Sources */ = {isa = PBXBuildFile; fileRef = ${voiceIds.widgetRef} /* VisVoiceWidget.swift */; };
\t\t${voiceIds.embedBuild} /* VisVoice.appex in Embed Foundation Extensions */ = {isa = PBXBuildFile; fileRef = ${voiceIds.appexRef} /* VisVoice.appex */; settings = {ATTRIBUTES = (RemoveHeadersOnCopy, ); }; };
`,
  );
  before(
    '/* End PBXFileReference section */',
    `\t\t${voiceIds.appexRef} /* VisVoice.appex */ = {isa = PBXFileReference; explicitFileType = "wrapper.app-extension"; includeInIndex = 0; path = VisVoice.appex; sourceTree = BUILT_PRODUCTS_DIR; };
\t\t${voiceIds.activityRef} /* VisVoiceActivity.swift */ = {isa = PBXFileReference; lastKnownFileType = sourcecode.swift; path = VisVoiceActivity.swift; sourceTree = "<group>"; };
\t\t${voiceIds.widgetRef} /* VisVoiceWidget.swift */ = {isa = PBXFileReference; lastKnownFileType = sourcecode.swift; path = VisVoiceWidget.swift; sourceTree = "<group>"; };
\t\t${voiceIds.plistRef} /* Info.plist */ = {isa = PBXFileReference; lastKnownFileType = text.plist.xml; path = Info.plist; sourceTree = "<group>"; };
`,
  );
  before(
    '/* End PBXFrameworksBuildPhase section */',
    `\t\t${voiceIds.frameworks} /* Frameworks */ = {
\t\t\tisa = PBXFrameworksBuildPhase;
\t\t\tbuildActionMask = 2147483647;
\t\t\tfiles = (
\t\t\t);
\t\t\trunOnlyForDeploymentPostprocessing = 0;
\t\t};
`,
  );
  before(
    '/* End PBXNativeTarget section */',
    `\t\t${voiceIds.target} /* VisVoice */ = {
\t\t\tisa = PBXNativeTarget;
\t\t\tbuildConfigurationList = ${voiceIds.configList} /* Build configuration list for PBXNativeTarget "VisVoice" */;
\t\t\tbuildPhases = (
\t\t\t\t${voiceIds.sources} /* Sources */,
\t\t\t\t${voiceIds.frameworks} /* Frameworks */,
\t\t\t\t${voiceIds.resources} /* Resources */,
\t\t\t);
\t\t\tbuildRules = (
\t\t\t);
\t\t\tdependencies = (
\t\t\t);
\t\t\tname = VisVoice;
\t\t\tproductName = VisVoice;
\t\t\tproductReference = ${voiceIds.appexRef} /* VisVoice.appex */;
\t\t\tproductType = "com.apple.product-type.app-extension";
\t\t};
`,
  );
  before(
    '/* End PBXResourcesBuildPhase section */',
    `\t\t${voiceIds.resources} /* Resources */ = {
\t\t\tisa = PBXResourcesBuildPhase;
\t\t\tbuildActionMask = 2147483647;
\t\t\tfiles = (
\t\t\t);
\t\t\trunOnlyForDeploymentPostprocessing = 0;
\t\t};
`,
  );
  before(
    '/* End PBXSourcesBuildPhase section */',
    `\t\t${voiceIds.sources} /* Sources */ = {
\t\t\tisa = PBXSourcesBuildPhase;
\t\t\tbuildActionMask = 2147483647;
\t\t\tfiles = (
\t\t\t\t${voiceIds.widgetBuild} /* VisVoiceWidget.swift in Sources */,
\t\t\t\t${voiceIds.activityWidgetBuild} /* VisVoiceActivity.swift in Sources */,
\t\t\t);
\t\t\trunOnlyForDeploymentPostprocessing = 0;
\t\t};
`,
  );
  before(
    '/* End PBXContainerItemProxy section */',
    `\t\t${voiceIds.proxy} /* PBXContainerItemProxy */ = {
\t\t\tisa = PBXContainerItemProxy;
\t\t\tcontainerPortal = ${projectObject} /* Project object */;
\t\t\tproxyType = 1;
\t\t\tremoteGlobalIDString = ${voiceIds.target};
\t\t\tremoteInfo = VisVoice;
\t\t};
`,
  );
  before(
    '/* End PBXTargetDependency section */',
    `\t\t${voiceIds.dependency} /* PBXTargetDependency */ = {
\t\t\tisa = PBXTargetDependency;
\t\t\ttarget = ${voiceIds.target} /* VisVoice */;
\t\t\ttargetProxy = ${voiceIds.proxy} /* PBXContainerItemProxy */;
\t\t};
`,
  );
  before(
    '/* End XCBuildConfiguration section */',
    extensionSettings(
      voiceTarget,
      voiceIds.debug,
      'Debug',
      '\t\t\t\tSWIFT_ACTIVE_COMPILATION_CONDITIONS = DEBUG;\n',
    ) +
      extensionSettings(
        voiceTarget,
        voiceIds.release,
        'Release',
        '\t\t\t\tSWIFT_ACTIVE_COMPILATION_CONDITIONS = "";\n',
      ),
  );
  before(
    '/* End XCConfigurationList section */',
    `\t\t${voiceIds.configList} /* Build configuration list for PBXNativeTarget "VisVoice" */ = {
\t\t\tisa = XCConfigurationList;
\t\t\tbuildConfigurations = (
\t\t\t\t${voiceIds.debug} /* Debug */,
\t\t\t\t${voiceIds.release} /* Release */,
\t\t\t);
\t\t\tdefaultConfigurationIsVisible = 0;
\t\t\tdefaultConfigurationName = Release;
\t\t};
`,
  );
}
const liveVoiceOk = liveVoiceFileOk && liveVoiceProjectOk && liveVoiceConfigOk;
const voiceOk = voiceFilesOk && voiceProjectOk;
const oauthOk = oauthFileOk && oauthProjectOk && oauthConfigOk;
const pasteOk = pasteFileOk && pasteProjectOk && pasteConfigOk;
const proxyBrowserOk = proxyBrowserFileOk && proxyBrowserProjectOk && proxyBrowserConfigOk;
const sceneOk = sceneFileOk && sceneProjectOk;
const shareOk = shareFilesOk && projectOk;
const badgeOk = notifyFilesOk && notifyProjectOk && badgeConfigOk;
const speechOk = speechFileOk && speechProjectOk && speechConfigOk;
const hostOk = hostFileOk && hostProjectOk && hostConfigOk;

if (check) {
  if (
    delegateOk &&
    sceneOk &&
    boardOk &&
    plistOk &&
    appIconOk &&
    shareOk &&
    badgeOk &&
    speechOk &&
    hostOk &&
    oauthOk &&
    pasteOk &&
    proxyBrowserOk &&
    liveVoiceOk &&
    voiceOk &&
    splashOk
  ) {
    console.log(
      '· ios: prepared stock Capacitor host with required app capabilities, branded icon and launch screen, share extension, Shortcuts, badge extension, public speech bridge and host plugin',
    );
    process.exit(0);
  }
  const missing = missingPlistEntries.map(([key]) => key).join(', ') || 'updated app capabilities';
  die(
    !appIconOk
      ? 'ios: generated AppIcon is not the tracked Vis icon — run `node scripts/ios-prepare.mjs`'
      : !delegateOk
        ? 'ios: AppDelegate needs native hygiene — run `node scripts/ios-prepare.mjs`'
        : !sceneOk
          ? 'ios: no SceneDelegate in the App target — run `node scripts/ios-prepare.mjs`'
          : !boardOk
          ? 'ios: stale viewport bridge — run `node scripts/ios-prepare.mjs`'
          : !shareOk
            ? 'ios: no share extension / Shortcuts target — run `node scripts/ios-prepare.mjs`'
            : !badgeOk
              ? 'ios: no VisNotify badge extension / VisBadge plugin — run `node scripts/ios-prepare.mjs`'
              : !speechOk
                ? 'ios: no NativeSpeech public TTS plugin — run `node scripts/ios-prepare.mjs`'
                : !hostOk
                  ? 'ios: no VisHost plugin — run `node scripts/ios-prepare.mjs`'
                  : !oauthOk
                    ? 'ios: no OAuth loopback browser — run `node scripts/ios-prepare.mjs`'
                    : !pasteOk
                      ? 'ios: no PasteMenu plugin — run `node scripts/ios-prepare.mjs`'
                      : !proxyBrowserOk
                        ? 'ios: no ProxyBrowser plugin — run `node scripts/ios-prepare.mjs`'
                      : !liveVoiceOk
                        ? 'ios: no live audio plugin — run `node scripts/ios-prepare.mjs`'
                        : !voiceOk
                          ? 'ios: no VisVoice Live Activity extension — run `node scripts/ios-prepare.mjs`'
                          : !splashOk
                            ? "ios: launch screen still shows Capacitor's splash — run `node scripts/ios-prepare.mjs`"
                            : `ios: Info.plist needs ${missing} — run \`node scripts/ios-prepare.mjs\``,
  );
}

if (!appIconOk) {
  mkdirSync(iconDir, { recursive: true });
  for (const [path, data] of iconFiles) writeFileSync(path, data);
}
if (!splashFilesOk) {
  mkdirSync(splashDir, { recursive: true });
  for (const name of splashStale) rmSync(join(splashDir, name));
  for (const [source, target] of splashImages) {
    copyFileSync(join(root, 'native-assets', 'ios', source), join(splashDir, target));
  }
  writeFileSync(join(splashDir, 'Contents.json'), splashContents);
}
if (!splashColorOk) {
  mkdirSync(splashColorDir, { recursive: true });
  writeFileSync(join(splashColorDir, 'Contents.json'), splashColorContents);
}
if (!launchBoardOk) writeFileSync(launchBoard, launchBoardSource);

if (!delegateOk) writeFileSync(delegate, preparedDelegate);
if (!boardOk) writeFileSync(storyboard, cleanedBoard);
if (!plistOk) writeFileSync(infoPlist, preparedPlist);

if (!shareFilesOk) {
  mkdirSync(shareDir, { recursive: true });
  writeFileSync(shareController, shareControllerSource);
  writeFileSync(sharePlist, sharePlistSource);
  writeFileSync(shareEntitlements, appGroupEntitlements);
  writeFileSync(shortcutsSwift, shortcutsSource);
}
// The app's file may already carry aps-environment from scripts/ios-release.mjs —
// the group is ADDED to it, never written over it.
if (!existsSync(appEntitlements) || !readFileSync(appEntitlements, 'utf8').includes(appGroup)) {
  const existing = existsSync(appEntitlements) ? readFileSync(appEntitlements, 'utf8') : '';
  const group = `\t<key>com.apple.security.application-groups</key>\n\t<array>\n\t\t<string>${appGroup}</string>\n\t</array>\n</dict>`;
  writeFileSync(
    appEntitlements,
    existing.includes('</dict>') ? existing.replace('</dict>', group) : appGroupEntitlements,
  );
}
if (!notifyFilesOk) {
  mkdirSync(notifyDir, { recursive: true });
  writeFileSync(notifyService, notifyServiceSource);
  writeFileSync(notifyPlist, notifyPlistSource);
  writeFileSync(badgeSwift, badgeSource);
}
if (!speechFileOk) writeFileSync(speechSwift, speechSource);
if (!hostFileOk) writeFileSync(hostSwift, hostSource);
if (!oauthFileOk) writeFileSync(oauthSwift, oauthSource);
if (!pasteFileOk) writeFileSync(pasteSwift, pasteSource);
if (!proxyBrowserFileOk) writeFileSync(proxyBrowserSwift, proxyBrowserSource);
if (!sceneFileOk) writeFileSync(sceneSwift, sceneSource);
if (!liveVoiceFileOk) writeFileSync(liveVoiceSwift, liveVoiceSource);
if (!voiceFilesOk) {
  mkdirSync(voiceDir, { recursive: true });
  writeFileSync(voiceActivitySwift, voiceActivitySource);
  writeFileSync(voiceWidgetSwift, voiceWidgetSource);
  writeFileSync(voicePlist, voicePlistSource);
}
if (!capConfigOk && capConfigJson) {
  capConfigJson.packageClassList = Array.from(
    new Set([...(capConfigJson.packageClassList ?? []), ...appPluginClasses]),
  );
  writeFileSync(capConfig, `${JSON.stringify(capConfigJson, null, '\t')}\n`);
}
// The app has to be entitled to the SAME group as the extension, or it cannot read
// the file it was just handed. scripts/ios-release.mjs points the app target at
// this very file for push, and looks for exactly this line before adding it.
if (!project.includes('CODE_SIGN_ENTITLEMENTS = App/App.entitlements')) {
  const idPattern = bundleId.replace(/[.*+?^${}()|[\]\\]/g, '\\$&');
  project = project.replaceAll(
    new RegExp(`(\\n(\\s*)PRODUCT_BUNDLE_IDENTIFIER = "?${idPattern}"?;)`, 'g'),
    '$1\n$2CODE_SIGN_ENTITLEMENTS = App/App.entitlements;',
  );
}
// An `ios/` stamped by an EARLIER version of this script already carries the
// extension target, so the block above is skipped — the group entitlement is
// still put on it here, where it is missing.
if (!project.includes(`CODE_SIGN_ENTITLEMENTS = ${shareTarget.entitlements}`)) {
  const sharePattern = `${bundleId}.${shareTarget.bundleSuffix}`.replace(
    /[.*+?^${}()|[\]\\]/g,
    '\\$&',
  );
  project = project.replaceAll(
    new RegExp(`(\\n(\\s*)PRODUCT_BUNDLE_IDENTIFIER = "?${sharePattern}"?;)`, 'g'),
    `$1\n$2CODE_SIGN_ENTITLEMENTS = ${shareTarget.entitlements};`,
  );
}
if (project !== projectBefore) writeFileSync(pbxprojPath, project);

console.log(
  `· ios: ${delegateOk ? 'AppDelegate already prepared' : 'prepared AppDelegate'}; ${
    boardOk ? 'stock Capacitor bridge' : 'removed the viewport bridge'
  }; ${
    plistOk
      ? 'app capabilities already present'
      : `stamped ${missingPlistEntries.map(([key]) => key).join(', ') || 'app capabilities'}`
  }; ${appIconOk ? 'branded icon already present' : 'stamped branded app icon'}; ${
    shareOk
      ? 'share extension + Shortcuts already present'
      : 'stamped VisShare extension + App Intents'
  }; ${badgeOk ? 'badge extension already present' : 'stamped VisNotify extension + VisBadge plugin'}; ${
    speechOk ? 'public speech bridge already present' : 'stamped NativeSpeech public TTS plugin'
  }; ${
    hostOk ? 'host plugin already present' : 'stamped VisHost plugin'
  }; ${splashOk ? 'branded launch screen already present' : 'stamped the Vis launch screen'}`,
);
