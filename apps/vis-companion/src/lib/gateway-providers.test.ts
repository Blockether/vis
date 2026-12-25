// Fleet membership from the app. Until these three calls existed the companion
// could only ever OPERATE providers the machine already had — there was no way
// to list what could be added, add one, or remove one — so the URLs, the shape
// they unwrap, and the router cache they must drop are all worth pinning.
import { afterEach, describe, expect, it, vi } from 'vitest';
import { mockGateway } from '../test-gateway';
import { GatewayClient } from './gateway';
import type { GatewayConn } from './types';

// `gateway.ts` arms its request timeouts on `window`, which the node environment lacks.
vi.hoisted(() => { (globalThis as { window?: unknown }).window ??= globalThis; });

const CONN: GatewayConn = { id: 'gw', url: 'http://gateway.example.com:7777', token: 'secret' };

/** An answer that changes with each call and then stays at the last one. */
function inOrder(...answers: unknown[]) {
  let next = 0;
  return () => answers[Math.min(next++, answers.length - 1)];
}

afterEach(() => {
  vi.useRealTimers();
});

describe('provider presets', () => {
  it('reads the addable presets off their own route', async () => {
    const gateway = mockGateway({
      providerPresets: {
        presets: [{ id: 'lmstudio', label: 'LM Studio', auth_kind: 'none', is_local: true, models: [] }],
      },
    });
    const presets = await new GatewayClient(CONN).providerPresets();

    expect(presets.map((preset) => preset.id)).toEqual(['lmstudio']);
    expect(gateway.calls.map((call) => call.route)).toEqual(['providerPresets']);
  });

  it('treats a daemon that reports no presets as an empty picker, not a crash', async () => {
    mockGateway({ providerPresets: {} });
    expect(await new GatewayClient(CONN).providerPresets()).toEqual([]);
  });
});

describe('provider status', () => {
  it("keeps the daemon's four-state auth verdict intact", async () => {
    const gateway = mockGateway({ providerStatus: { status: { is_authenticated: true, auth_state: 'verified' } } });
    const status = await new GatewayClient(CONN).providerStatus('openrouter');

    expect(status).toEqual({ is_authenticated: true, auth_state: 'verified' });
    expect(gateway.calls).toMatchObject([{ route: 'providerStatus', params: { 'provider-id': 'openrouter' } }]);
  });

  it('refuses a malformed answer instead of inventing an auth verdict', async () => {
    mockGateway({ providerStatus: {} });
    await expect(new GatewayClient(CONN).providerStatus('openrouter')).rejects.toThrow(
      'Provider status response is missing status for openrouter',
    );
  });
});

describe('fleet membership', () => {
  it('adds a preset by id and carries the base url the user owns', async () => {
    const gateway = mockGateway({ addProvider: { providers: [{ id: 'lmstudio', label: 'LM Studio' }] } });
    const rows = await new GatewayClient(CONN).addProvider('lmstudio', 'http://10.0.0.5:1234/v1');

    expect(rows.map((row) => row.id)).toEqual(['lmstudio']);
    expect(gateway.to('addProvider')[0]?.body).toEqual({ id: 'lmstudio', base_url: 'http://10.0.0.5:1234/v1' });
  });

  it('omits the base url for a provider that does not own one', async () => {
    const gateway = mockGateway({ addProvider: { providers: [] } });
    await new GatewayClient(CONN).addProvider('anthropic-coding-plan');
    expect(gateway.calls[0]?.body).toEqual({ id: 'anthropic-coding-plan' });
  });

  it('removes a provider by id', async () => {
    const gateway = mockGateway({ removeProvider: { providers: [], is_removed: true } });
    await new GatewayClient(CONN).removeProvider('lm studio/1');

    expect(gateway.calls).toMatchObject([{ route: 'removeProvider', params: { 'provider-id': 'lm studio/1' } }]);
  });

  it('rejects a missing provider list without caching it as a fleet', async () => {
    const client = new GatewayClient({ url: 'http://missing-fleet.example.com' });
    const gateway = mockGateway({ router: inOrder({}, { providers: [] }) });
    await expect(client.router()).rejects.toThrow(/provider list/i);
    expect(await client.router()).toEqual([]);
    expect(gateway.calls).toHaveLength(2);
  });

  it('drops the shared router cache, so the next read is not the fleet from before the add', async () => {
    const client = new GatewayClient(CONN);
    const fleet = { providers: [{ id: 'zai-coding-plan' }, { id: 'lmstudio' }] };
    const gateway = mockGateway({ router: inOrder({ providers: [{ id: 'zai-coding-plan' }] }, fleet), addProvider: fleet });

    await client.router();
    await client.router(); // cached: still one request
    expect(gateway.calls).toHaveLength(1);

    await client.addProvider('lmstudio');
    await client.router();
    expect(gateway.calls).toHaveLength(3);
    expect(gateway.calls[2]?.route).toBe('router');
  });
});

// Issue #410: machine settings opened from a session must reach the providers that
// only that session's project registers, without replacing the machine rows.
describe('provider reads with a session context', () => {
  it('expires the reading after three minutes and shares concurrent refreshes', async () => {
    vi.useFakeTimers();
    const client = new GatewayClient(CONN);
    client.invalidateRouter();
    const contextSessionId = 'usage';
    const gateway = mockGateway({ router: inOrder({ providers: [{ id: 'machine' }] }, { providers: [{ id: 'session' }] }) });
    await client.router();
    await client.router(undefined, { contextSessionId });
    vi.advanceTimersByTime(179_999);
    expect(client.isRouterFresh(contextSessionId)).toBe(true);
    vi.advanceTimersByTime(1);
    expect(client.isRouterFresh(contextSessionId)).toBe(false);
    await Promise.all([
      client.router(undefined, { contextSessionId }),
      client.router(undefined, { contextSessionId, force: true }),
    ]);
    expect(gateway.calls).toHaveLength(3);
    expect(client.cachedRouter()?.[0].id).toBe('machine');
  });

  it('discards all cached sessions after adding an account', async () => {
    const client = new GatewayClient(CONN);
    client.invalidateRouter();
    mockGateway({
      router: inOrder({ providers: [] }, { providers: [{ id: 'session' }] }),
      addProviderAccount: { account: 'new' },
    });
    await client.router();
    await client.router(undefined, { contextSessionId: 'usage' });
    await client.addProviderAccount('session', 'work');
    expect(client.cachedRouter('usage')).toBeNull();
    expect(client.cachedRouter()).toBeNull();
  });

  it('names the session and keeps its rows apart from the machine rows', async () => {
    const client = new GatewayClient(CONN);
    // The router cache is shared by every client of one gateway, also across tests.
    client.invalidateRouter();
    const gateway = mockGateway({
      router: ({ query }) =>
        ({ providers: [{ id: 'token', auth_kind: query.context_session_id ? 'api-key' : 'managed' }] }),
      startProviderAuth: { flow_id: 'f1', kind: 'api-key', provider_id: 'token' },
    });

    await client.router();
    expect(client.cachedRouter('s 1')?.[0].auth_kind).toBe('managed');
    const rows = await client.router(undefined, { contextSessionId: 's 1' });
    expect(rows[0].auth_kind).toBe('api-key');
    expect(gateway.to('router')[1]?.query).toEqual({ context_session_id: 's 1' });
    expect(client.cachedRouter()?.[0].auth_kind).toBe('managed');
    expect(client.cachedRouter('s 1')?.[0].auth_kind).toBe('api-key');

    await client.startProviderAuth('token', 's 1');
    expect(gateway.to('startProviderAuth')).toMatchObject([
      { params: { 'provider-id': 'token' }, query: { context_session_id: 's 1' } },
    ]);

    client.invalidateRouter();
    expect(client.isRouterFresh('s 1')).toBe(false);
    await client.router(undefined, { contextSessionId: 's 1' });
    expect(gateway.calls).toHaveLength(4);
  });
});

it('sends the API format and models for a custom provider', async () => {
  const gateway = mockGateway({ addProvider: { providers: [] } });
  const config = { api_style: 'anthropic', models: ['org/model'] };
  await new GatewayClient(CONN).addProvider('my-host', 'https://example.org/v1', config);
  expect(gateway.calls[0]?.body).toEqual({ id: 'my-host', base_url: 'https://example.org/v1', ...config });
});
