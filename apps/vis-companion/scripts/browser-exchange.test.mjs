import { describe, expect, it } from 'vitest';
import { exchangeEntitlements, withBrowserExchange } from './browser-exchange.mjs';

const key = 'com.apple.developer.authentication-services.autofill-credential-provider';
const id = 'com.blockether.viscompanion.desktop';
const metadata = {
  [key]: true,
  'com.apple.developer.team-identifier': 'TESTTEAM01',
  'com.apple.application-identifier': 'TESTTEAM01.' + id,
  'get-task-allow': true,
};

describe('Apple Credential Exchange packaging', () => {
  it('only enables explicitly provisioned Mac builds', () => {
    const env = { VIS_EXCHANGE_BUILT: 'yes' };
    const build = () => env.VIS_EXCHANGE_BUILT ?? 'file';
    expect(withBrowserExchange({ platform: 'darwin', env }, build)).toBe('file');
    env.VIS_EXCHANGE_APP_PROFILE = 'host';
    expect(withBrowserExchange({ platform: 'linux', env }, build)).toBe('file');
    expect(() => withBrowserExchange({ platform: 'darwin', env }, build)).toThrow(/both profiles/);
  });
  it('requires matching identifiers, teams and permission for both binaries', () => {
    const entitlements = exchangeEntitlements(metadata, id);
    expect(entitlements[key]).toBe(true);
    expect(entitlements).not.toHaveProperty('get-task-allow');
    expect(() => exchangeEntitlements({ ...metadata, [key]: false }, id)).toThrow();
    expect(() => exchangeEntitlements(metadata, id + '.credentials')).toThrow();
    expect(() => exchangeEntitlements(metadata, id, 'OTHER')).toThrow();
  });
});
