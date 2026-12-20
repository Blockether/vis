// Fleet membership from the app. Until these three calls existed the companion
// could only ever OPERATE providers the machine already had — there was no way
// to list what could be added, add one, or remove one — so the URLs, the shape
// they unwrap, and the router cache they must drop are all worth pinning.
import { afterEach, beforeEach, expect, it, describe, vi } from 'vitest';
import type { GatewayConn } from './types';

// `gateway.ts` hydrates its snapshot cache and arms request timeouts the moment
// it loads, so a browser-shaped `localStorage` and `window` have to exist
// BEFORE the import — which is why the module is pulled in dynamically here.
const memory = new Map<string, string>();
Object.defineProperty(globalThis, 'localStorage', {
  configurable: true,
  value: {
    getItem: (key: string) => memory.get(key) ?? null,
    setItem: (key: string, value: string) => void memory.set(key, String(value)),
    removeItem: (key: string) => void memory.delete(key),
    clear: () => memory.clear(),
    key: () => null,
    length: 0,
  },
});
(globalThis as { window?: unknown }).window ??= globalThis;

const { GatewayClient } = await import('./gateway');

const CONN = {
  id: 'gw',
  name: 'workstation',
  url: 'http://gateway.example.com:7777',
  token: 'secret',
} as unknown as GatewayConn;

interface Call {
  url: string;
  method: string;
  body: unknown;
}

let calls: Call[];
let realFetch: typeof globalThis.fetch;

/** One canned JSON answer per request, in order. */
function answerWith(...payloads: unknown[]): void {
  let next = 0;
  globalThis.fetch = (async (input: RequestInfo | URL, init?: RequestInit) => {
    calls.push({
      url: String(input),
      method: init?.method ?? 'GET',
      body: init?.body ? JSON.parse(String(init.body)) : undefined,
    });
    const payload = payloads[Math.min(next++, payloads.length - 1)];
    return new Response(JSON.stringify(payload), {
      status: 200,
      headers: { 'Content-Type': 'application/json' },
    });
  }) as typeof globalThis.fetch;
}

beforeEach(() => {
  calls = [];
  realFetch = globalThis.fetch;
});

afterEach(() => {
  vi.useRealTimers();
  globalThis.fetch = realFetch;
});

describe('provider presets', () => {
  it('reads the addable presets off their own route', async () => {
    answerWith({
      presets: [
        { id: 'lmstudio', label: 'LM Studio', auth_kind: 'none', is_local: true, models: [] },
      ],
    });
    const presets = await new GatewayClient(CONN).providerPresets();

    expect(presets.map((preset) => preset.id)).toEqual(['lmstudio']);
    expect(calls[0].method).toBe('GET');
    // NOT `/v1/providers/presets`: that path collides with `/v1/providers/:id`.
    expect(calls[0].url).toBe('http://gateway.example.com:7777/v1/provider-presets');
  });

  it('treats a daemon that reports no presets as an empty picker, not a crash', async () => {
    answerWith({});
    expect(await new GatewayClient(CONN).providerPresets()).toEqual([]);
  });
});

describe('provider status', () => {
  it("keeps the daemon's four-state auth verdict intact", async () => {
    answerWith({ status: { is_authenticated: true, auth_state: 'verified' } });
    const status = await new GatewayClient(CONN).providerStatus('openrouter');

    expect(status).toEqual({ is_authenticated: true, auth_state: 'verified' });
    expect(calls[0].url).toBe('http://gateway.example.com:7777/v1/providers/openrouter/status');
  });

  it('refuses a malformed answer instead of inventing an auth verdict', async () => {
    answerWith({});
    await expect(new GatewayClient(CONN).providerStatus('openrouter')).rejects.toThrow(
      'Provider status response is missing status for openrouter',
    );
  });
});

describe('fleet membership', () => {
  it('adds a preset by id and carries the base url the user owns', async () => {
    answerWith({ providers: [{ id: 'lmstudio', label: 'LM Studio' }] });
    const rows = await new GatewayClient(CONN).addProvider('lmstudio', 'http://10.0.0.5:1234/v1');

    expect(rows.map((row) => row.id)).toEqual(['lmstudio']);
    expect(calls[0].method).toBe('POST');
    expect(calls[0].url).toBe('http://gateway.example.com:7777/v1/providers');
    expect(calls[0].body).toEqual({ id: 'lmstudio', base_url: 'http://10.0.0.5:1234/v1' });
  });

  it('omits the base url for a provider that does not own one', async () => {
    answerWith({ providers: [] });
    await new GatewayClient(CONN).addProvider('anthropic-coding-plan');
    expect(calls[0].body).toEqual({ id: 'anthropic-coding-plan' });
  });

  it('removes a provider by id', async () => {
    answerWith({ providers: [], is_removed: true });
    await new GatewayClient(CONN).removeProvider('lm studio/1');

    expect(calls[0].method).toBe('DELETE');
    expect(calls[0].url).toBe('http://gateway.example.com:7777/v1/providers/lm%20studio%2F1');
  });

  it('rejects a missing provider list without caching it as a fleet', async () => {
    const client = new GatewayClient({ url: 'http://missing-fleet.example.com' });
    answerWith({}, { providers: [] });
    await expect(client.router()).rejects.toThrow(/provider list/i);
    expect(await client.router()).toEqual([]);
    expect(calls).toHaveLength(2);
  });

  it('drops the shared router cache, so the next read is not the fleet from before the add', async () => {
    const client = new GatewayClient(CONN);
    answerWith(
      { providers: [{ id: 'zai-coding-plan' }] },
      { providers: [{ id: 'zai-coding-plan' }, { id: 'lmstudio' }] },
      { providers: [{ id: 'zai-coding-plan' }, { id: 'lmstudio' }] },
    );

    await client.router();
    await client.router(); // cached: still one request
    expect(calls).toHaveLength(1);

    await client.addProvider('lmstudio');
    await client.router();
    expect(calls).toHaveLength(3);
    expect(calls[2].url).toBe('http://gateway.example.com:7777/v1/router');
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
    answerWith({ providers: [{ id: 'machine' }] }, { providers: [{ id: 'session' }] });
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
    expect(calls).toHaveLength(3);
    expect(client.cachedRouter()?.[0].id).toBe('machine');
  });

  it('discards all cached sessions after adding an account', async () => {
    const client = new GatewayClient(CONN);
    client.invalidateRouter();
    answerWith({ providers: [] }, { providers: [{ id: 'session' }] }, { account: 'new' });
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
    answerWith(
      { providers: [{ id: 'token', auth_kind: 'managed' }] },
      { providers: [{ id: 'token', auth_kind: 'api-key' }] },
      { flow_id: 'f1', kind: 'api-key', provider_id: 'token' },
      { providers: [{ id: 'token', auth_kind: 'api-key' }] },
    );

    await client.router();
    expect(client.cachedRouter('s 1')?.[0].auth_kind).toBe('managed');
    const rows = await client.router(undefined, { contextSessionId: 's 1' });
    expect(rows[0].auth_kind).toBe('api-key');
    expect(calls[1].url).toBe('http://gateway.example.com:7777/v1/router?context_session_id=s%201');
    expect(client.cachedRouter()?.[0].auth_kind).toBe('managed');
    expect(client.cachedRouter('s 1')?.[0].auth_kind).toBe('api-key');

    await client.startProviderAuth('token', 's 1');
    expect(calls[2].method).toBe('POST');
    expect(calls[2].url).toBe(
      'http://gateway.example.com:7777/v1/providers/token/auth/start?context_session_id=s%201',
    );

    client.invalidateRouter();
    expect(client.isRouterFresh('s 1')).toBe(false);
    await client.router(undefined, { contextSessionId: 's 1' });
    expect(calls).toHaveLength(4);
  });
});

it('sends the API format and models for a custom provider', async () => {
  answerWith({ providers: [] });
  const config = { api_style: 'anthropic', models: ['org/model'] };
  await new GatewayClient(CONN).addProvider('my-host', 'https://example.org/v1', config);
  expect(calls[0].body).toEqual({ id: 'my-host', base_url: 'https://example.org/v1', ...config });
});
