// Apple Credential Exchange is optional. Only a provisioned release host can load it.
import { execFileSync } from 'node:child_process';
import { copyFileSync, mkdirSync, mkdtempSync, readFileSync, rmSync, writeFileSync } from 'node:fs';
import { tmpdir } from 'node:os';
import { join, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';

const source = fileURLToPath(new URL('../native/desktop/exchange/', import.meta.url));
export const host = 'com.blockether.viscompanion.desktop';
export const provider = host + '.credentials';
const teamKey = 'com.apple.developer.team-identifier';
const appKey = 'com.apple.application-identifier';
const permission = 'com.apple.developer.authentication-services.autofill-credential-provider';

export function exchangeEntitlements(profile, identifier, team = profile[teamKey]) {
  if (!team || profile[teamKey] !== team || profile[appKey] !== team + '.' + identifier || profile[permission] !== true) {
    throw new Error('Missing Credential Exchange permission or wrong provisioning profile for ' + identifier);
  }
  return { [teamKey]: team, [appKey]: profile[appKey], [permission]: true };
}

export function readProfile(path) {
  const input = execFileSync('/usr/bin/security', ['cms', '-D', '-i', resolve(path)]);
  return JSON.parse(execFileSync('/usr/bin/plutil', ['-extract', 'Entitlements', 'json', '-o', '-', '-'], { input }));
}

function plist(path, object) {
  execFileSync('/usr/bin/plutil', ['-convert', 'xml1', '-o', path, '-'], { input: JSON.stringify(object) });
  return path;
}

function universal(dir, name, version, extension) {
  const root = join(dir, name + (extension ? '.appex' : '.bundle'));
  const contents = join(root, 'Contents');
  mkdirSync(join(contents, 'MacOS'), { recursive: true });
  const info = {
    CFBundleExecutable: name, CFBundleName: name, CFBundleInfoDictionaryVersion: '6.0',
    CFBundleIdentifier: extension ? provider : host + '.exchange',
    CFBundleShortVersionString: version, CFBundleVersion: version,
    CFBundlePackageType: extension ? 'XPC!' : 'BNDL', LSMinimumSystemVersion: '26.0',
  };
  if (extension) {
    info.NSExtension = {
      NSExtensionPointIdentifier: 'com.apple.authentication-services-credential-provider-ui',
      NSExtensionPrincipalClass: 'VisCredentialProvider',
      NSExtensionAttributes: {
        ASCredentialProviderExtensionCapabilities: {
          SupportsCredentialExchange: true, SupportedCredentialExchangeVersions: ['1.0'],
        },
      },
    };
  } else info.NSPrincipalClass = 'VisCredentialReceiver';
  plist(join(contents, 'Info.plist'), info);
  const slices = ['arm64', 'x86_64'].map(arch => {
    const target = ['swiftc', '-target', arch + '-apple-macosx26.0'];
    const flags = [...target, '-module-name', name, '-parse-as-library', '-O'];
    const output = join(dir, name + '-' + arch);
    if (extension) {
      execFileSync('xcrun', [...flags, '-application-extension', '-Xlinker', '-e', '-Xlinker', '_NSExtensionMain',
        '-framework', 'AppKit', join(source, 'CredentialProvider.swift'), '-o', output]);
    } else {
      execFileSync('xcrun', [...flags, '-emit-object', join(source, 'VisExchange.swift'), '-o', output + '.o']);
      execFileSync('xcrun', [...target, '-Xlinker', '-bundle', output + '.o', '-o', output]);
    }
    return output;
  });
  execFileSync('xcrun', ['lipo', '-create', ...slices, '-output', join(contents, 'MacOS', name)]);
  return root;
}

function signedFiles(dir, env, version, tauri) {
  const app = exchangeEntitlements(readProfile(env.VIS_EXCHANGE_APP_PROFILE), host, env.APPLE_TEAM_ID);
  const child = exchangeEntitlements(readProfile(env.VIS_EXCHANGE_PROVIDER_PROFILE), provider, app[teamKey]);
  const receiver = universal(dir, 'VisExchange', version, false);
  const extension = universal(dir, 'VisCredentials', version, true);
  const rights = plist(join(dir, 'Provider.entitlements'), { ...child, 'com.apple.security.app-sandbox': true });
  copyFileSync(env.VIS_EXCHANGE_PROVIDER_PROFILE, join(extension, 'Contents', 'embedded.provisionprofile'));
  const sign = ['--force', '--timestamp', '--options', 'runtime', '--sign', env.APPLE_SIGNING_IDENTITY];
  execFileSync('/usr/bin/codesign', [...sign, receiver]);
  execFileSync('/usr/bin/codesign', [...sign, '--entitlements', rights, extension]);
  const infoPlist = join(dir, 'Info.plist');
  copyFileSync(join(tauri, 'Info.plist'), infoPlist);
  execFileSync('/usr/bin/plutil', ['-insert', 'NSUserActivityTypes', '-json', '["ASCredentialExchangeActivity"]', infoPlist]);
  return {
    infoPlist,
    signingIdentity: env.APPLE_SIGNING_IDENTITY,
    entitlements: plist(join(dir, 'Vis.entitlements'), {
      ...app, 'com.apple.security.device.camera': true, 'com.apple.security.device.audio-input': true,
    }),
    files: {
      'PlugIns/VisExchange.bundle': receiver,
      'PlugIns/VisCredentials.appex': extension,
      'embedded.provisionprofile': resolve(env.VIS_EXCHANGE_APP_PROFILE),
    },
  };
}

function temporary(build) {
  const dir = mkdtempSync(join(tmpdir(), 'vis-exchange-'));
  try { return build(dir); }
  finally { rmSync(dir, { recursive: true, force: true }); }
}

export function withBrowserExchange({ platform, toolsDir, env, version }, build) {
  delete env.VIS_EXCHANGE_BUILT;
  const { VIS_EXCHANGE_APP_PROFILE: app, VIS_EXCHANGE_PROVIDER_PROFILE: extension } = env;
  if (platform !== 'darwin' || (!app && !extension)) return build();
  if (!app || !extension || !env.APPLE_SIGNING_IDENTITY || env.APPLE_SIGNING_IDENTITY === '-') {
    throw new Error('Credential Exchange requires both profiles and a Developer ID signing identity.');
  }
  return temporary(dir => {
    const tauri = join(toolsDir, 'node_modules', 'pake-cli', 'src-tauri');
    const config = join(tauri, 'tauri.macos.conf.json');
    const original = readFileSync(config, 'utf8');
    const next = JSON.parse(original);
    Object.assign(next.bundle.macOS, signedFiles(dir, env, version, tauri));
    try {
      writeFileSync(config, JSON.stringify(next));
      env.VIS_EXCHANGE_BUILT = 'yes';
      return build();
    } finally {
      delete env.VIS_EXCHANGE_BUILT;
      writeFileSync(config, original);
    }
  });
}

// Local verification without a provisioning profile or access to any saved logins.
if (process.argv[1] && resolve(process.argv[1]) === fileURLToPath(import.meta.url)) {
  temporary(dir => {
    for (const [name, extension] of [['VisExchange', false], ['VisCredentials', true]]) {
      const root = universal(dir, name, '1.0.0', extension);
      execFileSync('/usr/bin/codesign', ['--force', '--sign', '-', root]);
      execFileSync('/usr/bin/codesign', ['--verify', '--strict', root]);
      const arches = execFileSync('xcrun', ['lipo', '-archs', join(root, 'Contents', 'MacOS', name)], { encoding: 'utf8' });
      if (arches.trim().split(/\s+/).sort().join(' ') !== 'arm64 x86_64') throw new Error('Missing macOS slice');
    }
    execFileSync('xcrun', ['swift', '-e', `
      import Foundation
      let bundle = Bundle(path: CommandLine.arguments[1])!
      let receiver: AnyClass = bundle.principalClass!
      precondition(NSStringFromClass(receiver) == "VisCredentialReceiver")
      for method in ["isAvailable", "receiveInWindow:completion:"] {
        precondition(class_getClassMethod(receiver, NSSelectorFromString(method)) != nil)
      }
    `, join(dir, 'VisExchange.bundle')]);
    const test = join(dir, 'TransferTest');
    execFileSync('xcrun', ['swiftc', '-parse-as-library', join(source, 'VisExchange.swift'),
      join(source, 'TransferTest.swift'), '-o', test]);
    execFileSync(test);
  });
}
