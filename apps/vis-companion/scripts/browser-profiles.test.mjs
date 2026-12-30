import { describe, expect, it } from 'vitest';
import { fetchProfiles } from './browser-profiles.mjs';

const host = 'com.blockether.viscompanion.desktop';
const team = 'JSZTFUBUBB';
const profile = {
  profileType: 'MAC_APP_DIRECT', profileState: 'ACTIVE', expirationDate: '2099-01-01T00:00:00Z',
  profileContent: Buffer.from('synthetic profile').toString('base64'),
};

function client(changes = {}, seedId = team) {
  const calls = [];
  const get = async path => {
    calls.push(path);
    if (path.startsWith('/v1/bundleIds?')) {
      const identifier = new URLSearchParams(path.split('?')[1]).get('filter[identifier]');
      return { data: [{ id: identifier === host ? 'app' : 'extension', attributes: { identifier, seedId } }] };
    }
    const attributes = path.includes('/extension/') ? { ...profile, ...changes } : profile;
    return { data: [{ attributes }] };
  };
  return { calls, get };
}

describe('desktop Mac provisioning', () => {
  it('only reads the two Vis bundles and their Developer ID profiles', async () => {
    const { get, calls } = client();
    const profiles = await fetchProfiles(get);
    expect(profiles.map(p => p.identifier)).toEqual([host, host + '.credentials']);
    expect(profiles.every(p => p.expires.getUTCFullYear() === 2099)).toBe(true);
    expect(profiles.map(p => p.bytes.toString())).toEqual(['synthetic profile', 'synthetic profile']);
    expect(calls.map(s => s.split('?')[0])).toEqual([
      '/v1/bundleIds', '/v1/bundleIds/app/profiles', '/v1/bundleIds', '/v1/bundleIds/extension/profiles',
    ]);
  });
  it('rejects a different team before requesting a profile', async () => {
    const { get, calls } = client({}, 'NOTVISTEAM');
    await expect(fetchProfiles(get)).rejects.toThrow(/bundle/);
    expect(calls).toHaveLength(1);
  });
  it.each([
    { profileState: 'INVALID' }, { profileType: 'MAC_APP_STORE' }, { profileType: 'IOS_APP_STORE' },
    { expirationDate: '2000-01-01T00:00:00Z' }, { expirationDate: 'invalid' }, { profileContent: '' },
  ])('refuses incomplete profile pairs %j', async changes => {
    await expect(fetchProfiles(client(changes).get)).rejects.toThrow(/credentials/);
  });
});
