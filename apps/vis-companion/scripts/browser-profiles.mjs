// Fetch existing Mac profiles only. Never register or change Apple resources in CI.
import { execFileSync } from 'node:child_process';
import { writeFileSync } from 'node:fs';
import { join, resolve } from 'node:path';
import { fileURLToPath } from 'node:url';
import { asc, ascToken } from './asc.mjs';
import { exchangeEntitlements, host, provider, readProfile } from './browser-exchange.mjs';
import { ascCredentials } from './keychain.mjs';

const team = 'JSZTFUBUBB';
const bundles = [host, provider];

export async function fetchProfiles(get) {
  const profiles = [];
  for (const identifier of bundles) {
    const ids = await get('/v1/bundleIds?filter[identifier]=' + identifier);
    const matches = ids.data.filter(({ attributes }) =>
      attributes.identifier === identifier && attributes.seedId === team);
    if (matches.length !== 1) throw new Error('Expected one Vis bundle for ' + identifier);
    const list = await get('/v1/bundleIds/' + matches[0].id +
      '/profiles?fields[profiles]=profileType,profileState,expirationDate,profileContent&limit=200');
    const active = list.data.map(row => row.attributes).filter(p =>
      p.profileType === 'MAC_APP_DIRECT' && p.profileState === 'ACTIVE' &&
      Date.parse(p.expirationDate) > Date.now() && p.profileContent);
    if (list.links?.next || active.length !== 1) {
      throw new Error('Expected one active Developer ID profile for ' + identifier);
    }
    const { expirationDate, profileContent } = active[0];
    profiles.push({ identifier, expires: new Date(expirationDate), bytes: Buffer.from(profileContent, 'base64') });
  }
  return profiles;
}

async function download(dir) {
  const credentials = ascCredentials();
  if (!credentials.keyId || !credentials.issuerId || !credentials.keyPem) throw new Error('Missing Vis ASC configuration');
  const get = path => asc(() => ascToken(credentials), 'GET', path);
  for (const { identifier, expires, bytes } of await fetchProfiles(get)) {
    if (expires.getTime() - Date.now() <= 45 * 86_400_000) {
      const prefix = process.env.GITHUB_ACTIONS ? '::warning::' : '';
      console.warn(prefix + 'Renew Developer ID signing for ' + identifier + ' by ' + expires.toISOString().slice(0, 10));
    }
    const path = join(dir, identifier + '.provisionprofile');
    writeFileSync(path, bytes, { mode: 0o600, flag: 'wx' });
    exchangeEntitlements(readProfile(path), identifier, team);
  }
}

// Check what Pake actually shipped, including the profile and signed entitlements of the extension.
function verify(root) {
  const plugins = join(root, 'Contents', 'PlugIns');
  const apple = (tool, args, input) => execFileSync('/usr/bin/' + tool, args, { input });
  const extract = (path, key) => JSON.parse(apple('plutil', ['-extract', key, 'json', '-o', '-', path]));
  const activities = extract(join(root, 'Contents', 'Info.plist'), 'NSUserActivityTypes');
  if (!activities.includes('ASCredentialExchangeActivity')) throw new Error('Missing exchange activity');
  const receiver = join(plugins, 'VisExchange.bundle', 'Contents', 'Info.plist');
  const principal = apple('plutil', ['-extract', 'NSPrincipalClass', 'raw', '-o', '-', receiver]).toString().trim();
  if (principal !== 'VisCredentialReceiver') throw new Error('Missing receiver');
  for (const id of bundles) {
    const bundle = id === host ? root : join(plugins, 'VisCredentials.appex');
    const contents = join(bundle, 'Contents');
    const profile = join(contents, 'embedded.provisionprofile');
    exchangeEntitlements(readProfile(profile), id, team);
    const signed = apple('codesign', ['-d', '--entitlements', '-', '--xml', bundle]);
    exchangeEntitlements(JSON.parse(apple('plutil', ['-convert', 'json', '-o', '-', '-'], signed)), id, team);
    if (id === provider) {
      const ext = extract(join(contents, 'Info.plist'), 'NSExtension');
      const caps = ext.NSExtensionAttributes.ASCredentialProviderExtensionCapabilities;
      if (!caps.SupportsCredentialExchange || !caps.SupportedCredentialExchangeVersions.includes('1.0')) {
        throw new Error('Credential Exchange is disabled');
      }
    }
  }
}

if (process.argv[1] && resolve(process.argv[1]) === fileURLToPath(import.meta.url)) {
  const [, , mode, path] = process.argv;
  if (mode === 'download' && path) await download(resolve(path));
  else if (mode === 'verify' && path) verify(resolve(path));
  else throw new Error('Use download <private directory> or verify <Vis.app>');
}
