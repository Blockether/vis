// A settings catalog carries a revision. The client refuses a catalog without one
// and caches nothing, so a stale gateway cannot fill the settings screen.
import { afterEach, beforeEach, describe, expect, it, vi } from 'vitest';

import { mockGateway, reply } from '../test-gateway';
import type { SettingsResponse, SettingsTarget } from './types';

const conn = { url: 'http://gateway.example.com:7890' };
const target: SettingsTarget = { scope: 'session', target_id: 'a/b' };

const catalog = (revision: string | undefined, enabled: boolean) =>
  ({
    revision,
    scope: 'session',
    target_id: 'a/b',
    groups: [
      {
        id: 'agent',
        title: 'Agent',
        toggles: [
          { id: 'subagents', label: 'Subagents', type: 'boolean', enabled, source: 'session' },
        ],
      },
    ],
  }) as SettingsResponse;

async function relaunch() {
  vi.resetModules();
  return await import('./gateway');
}

beforeEach(() => {
  localStorage.clear();
  // A `node` test file has no window; the client reaches for its timers.
  vi.stubGlobal('window', globalThis);
  vi.resetModules();
});

afterEach(() => {
  vi.unstubAllGlobals();
  vi.restoreAllMocks();
});

describe('settings catalog revision', () => {
  it('refuses a catalog without a revision and caches nothing', async () => {
    mockGateway({ settings: catalog(undefined, false) });
    const { GatewayClient } = await relaunch();
    const client = new GatewayClient(conn);

    await expect(client.settings(undefined, target)).rejects.toThrow(
      'Update the gateway and reconnect.',
    );
    expect(client.cachedSettings(target)).toBeNull();
  });
});

describe('extension reload', () => {
  it('only refreshes the session that requested a reload', async () => {
    const gateway = mockGateway({ router: { providers: [] }, reloadExtensions: { reload_id: 'only-a' } });
    const { GatewayClient, onExtensionsReloaded } = await relaunch();
    const client = new GatewayClient(conn);
    const a = vi.fn();
    const b = vi.fn();
    const offA = onExtensionsReloaded(client.base, a, 'a/b');
    const offB = onExtensionsReloaded(client.base, b, 'other');
    await client.reloadExtensions(target);
    expect(a).toHaveBeenCalledOnce();
    expect(b).not.toHaveBeenCalled();
    expect(gateway.to('router').map((call) => call.query.context_session_id)).toEqual(['a/b']);
    offA();
    offB();
  });

  // #302: reload sends only the settings owner; reading the catalog never runs code.
  it('posts the settings target and returns the load counts', async () => {
    const gateway = mockGateway({ reloadExtensions: { loaded: 2, failed: 1 } });
    const { GatewayClient } = await relaunch();
    const client = new GatewayClient(conn);

    await expect(
      client.reloadExtensions({ scope: 'project', target_id: 'p', label: 'Notes' }),
    ).resolves.toEqual({ loaded: 2, failed: 1 });
    await client.reloadExtensions();

    expect(gateway.to('reloadExtensions').map((call) => call.body)).toEqual([
      { scope: 'project', target_id: 'p' },
      { scope: 'global' },
    ]);
  });

  // #393: extension code registers providers, so a reload must not leave the old
  // fleet in the router cache for `ROUTER_TTL_MS`. With many providers, it must
  // also not ask each one live again: the read asks only for the changed ones.
  it('reads only the changed providers after a reload, also when the reload fails', async () => {
    let fleet = ['anthropic'];
    let reloadStatus = 200;
    const gateway = mockGateway({
      router: () => ({ providers: fleet.map((id) => ({ id })) }),
      reloadExtensions: () => reply(reloadStatus, { loaded: 1, failed: 0 }),
    });
    const { GatewayClient, onRouterRefresh } = await relaunch();
    const client = new GatewayClient(conn);
    const painted: string[][] = [];
    const stop = onRouterRefresh(client.base, (rows) => painted.push(rows.map((row) => row.id)));
    const routerReads = () => gateway.to('router').map((call) => call.query);

    expect((await client.router()).map((row) => row.id)).toEqual(['anthropic']);
    fleet = ['anthropic', 'token-provider'];
    await client.reloadExtensions({ scope: 'project', target_id: 'p', label: 'Notes' });
    // The old rows still paint while the read runs, but they are not fresh.
    expect(client.cachedRouter()?.map((row) => row.id)).toEqual(['anthropic']);
    expect(client.isRouterFresh()).toBe(false);
    expect((await client.router()).map((row) => row.id)).toEqual(['anthropic', 'token-provider']);
    expect(painted).toEqual([['anthropic', 'token-provider']]);
    expect(routerReads()).toEqual([{}, { probe: 'changed' }]);
    expect(client.isRouterFresh()).toBe(true);

    reloadStatus = 500;
    await expect(client.reloadExtensions()).rejects.toThrow();
    await vi.waitFor(() => expect(painted).toHaveLength(2));
    expect(routerReads()).toEqual([{}, { probe: 'changed' }, { probe: 'changed' }]);

    stop();
    await client.reloadExtensions().catch(() => undefined);
    await vi.waitFor(() => expect(routerReads()).toHaveLength(4));
    expect(painted).toHaveLength(2);
  });

  // #393: the gateway sends `extensions.reloaded` to every client, also to the client that
  // asked for the reload, on the fleet feed and on each session stream. One reload reads once.
  it('reads the fleet once for each reload id', async () => {
    const gateway = mockGateway({
      router: { providers: [{ id: 'anthropic' }] },
      reloadExtensions: { loaded: 1, failed: 0, scopes: [], reload_id: 'r1' },
    });
    const { GatewayClient } = await relaunch();
    const client = new GatewayClient(conn);
    const routerReads = () => gateway.to('router').length;

    await client.reloadExtensions();
    await vi.waitFor(() => expect(routerReads()).toBe(1));
    client.extensionsReloaded('r1');
    new GatewayClient(conn).extensionsReloaded('r1');
    expect(routerReads()).toBe(1);

    // A reload from another client has a new id.
    client.extensionsReloaded('r2');
    await vi.waitFor(() => expect(routerReads()).toBe(2));
    await new Promise((done) => setTimeout(done, 50));
    expect(routerReads()).toBe(2);
  });
});
