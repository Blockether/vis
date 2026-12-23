// Regression, user report (paraphrased: "going to settings flickers the MCP
// servers, the providers and the notifications every time it opens the primary
// machine"): those three panels held their answer nowhere durable, so every
// open painted them empty and filled them a round trip later — Providers from
// a memory-only map that dies with the webview, MCP from no cache at all, and
// Notifications from a capability refusal nothing remembered.
import { afterEach, beforeEach, describe, expect, it, vi } from 'vitest';

import type { McpServer, RouterProvider } from './types';

const conn = { url: 'http://gateway.example.com:7890' };

const json = (body: unknown, status = 200) =>
  new Response(JSON.stringify(body), {
    status,
    headers: { 'Content-Type': 'application/json' },
  });

const servers: McpServer[] = [
  {
    name: 'files',
    transport: 'stdio',
    enabled: true,
    is_connected: true,
    is_managed: true,
    tools: 3,
    is_killed: false,
    command: 'mcp-files',
  },
];

const providers: RouterProvider[] = [
  {
    id: 'anthropic',
    is_managed: false,
    label: 'Anthropic',
    models: ['claude-opus-5'],
    is_default: true,
    default_model: 'claude-opus-5',
    is_fallback: false,
    fallback_model: null,
  },
];

/** What a cold start is: the tab is gone, its storage is not. */
async function relaunch(fetching: typeof fetch) {
  vi.resetModules();
  vi.stubGlobal('fetch', fetching);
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

describe('settings panels across a cold start', () => {
  it('paints the MCP servers this machine last answered, asking nothing', async () => {
    const warm = vi.fn(() => Promise.resolve(json({ servers })));
    const first = await relaunch(warm as unknown as typeof fetch);
    await new first.GatewayClient(conn).mcpServers();
    first.persistGatewayCaches();

    const cold = vi.fn(() => Promise.resolve(json({ servers })));
    const second = await relaunch(cold as unknown as typeof fetch);
    expect(new second.GatewayClient(conn).cachedMcpServers()).toEqual(servers);
    expect(cold).not.toHaveBeenCalled();
  });

  it('keeps that seed in step with a row this device just changed', async () => {
    const disabled = { ...servers[0]!, enabled: false };
    const answers = vi
      .fn()
      .mockResolvedValueOnce(json({ servers }))
      .mockResolvedValueOnce(json(disabled));
    vi.stubGlobal('fetch', answers);
    const mod = await import('./gateway');
    const client = new mod.GatewayClient(conn);

    await client.mcpServers();
    await client.setMcpServerEnabled('files', false);

    // Reopening the panel must paint the press, not the state before it.
    expect(client.cachedMcpServers()).toEqual([disabled]);
  });

  it('paints the provider fleet it last saw, and drops it when a sign-out lands', async () => {
    const warm = vi.fn(() => Promise.resolve(json({ providers })));
    const first = await relaunch(warm as unknown as typeof fetch);
    await new first.GatewayClient(conn).router();
    first.persistGatewayCaches();

    const cold = vi.fn(() => Promise.resolve(json({ providers })));
    const second = await relaunch(cold as unknown as typeof fetch);
    const client = new second.GatewayClient(conn);
    expect(client.cachedRouter()).toEqual(providers);
    expect(cold).not.toHaveBeenCalled();

    // Every auth mutation invalidates: a provider just signed out of must never
    // paint as signed in while the re-probe is in flight.
    client.invalidateRouter();
    expect(client.cachedRouter()).toBeNull();
  });

  it('remembers a machine that carries no /v1/devices, and forgets it once it does', async () => {
    const old = vi.fn(() => Promise.resolve(json({ error: 'no route' }, 404)));
    vi.stubGlobal('fetch', old);
    const mod = await import('./gateway');
    const client = new mod.GatewayClient(conn);

    await expect(client.devices()).rejects.toThrow();
    expect(client.isDevicesUnsupported()).toBe(true);

    const upgraded = vi.fn(() =>
      Promise.resolve(json({ devices: [], push: { is_available: false } })),
    );
    vi.stubGlobal('fetch', upgraded);
    await client.devices();
    expect(client.isDevicesUnsupported()).toBe(false);
  });

  it('remembers whether this machine has automations, also after a cold start', async () => {
    const warm = vi.fn(() => Promise.resolve(json({ automations: [] })));
    const first = await relaunch(warm as unknown as typeof fetch);
    expect(new first.GatewayClient(conn).isAutomationsAvailable()).toBeNull();
    await new first.GatewayClient(conn).automations();
    first.persistGatewayCaches();

    const old = vi.fn(() => Promise.resolve(json({ error: 'no route' }, 404)));
    const second = await relaunch(old as unknown as typeof fetch);
    const client = new second.GatewayClient(conn);
    expect(client.isAutomationsAvailable()).toBe(true);
    expect(old).not.toHaveBeenCalled();

    await expect(client.automations()).rejects.toThrow();
    expect(client.isAutomationsAvailable()).toBe(false);
  });
});

describe('reading the provider fleet on demand', () => {
  it('reuses the live answer after the panel opens', async () => {
    const asked: string[] = [];
    vi.stubGlobal(
      'fetch',
      vi.fn((url: string) => {
        asked.push(String(url));
        return Promise.resolve(json({ providers }));
      }),
    );
    const mod = await import('./gateway');
    const client = new mod.GatewayClient(conn);
    const routerReads = () => asked.filter((url) => new URL(url).pathname === '/v1/router');

    expect(routerReads()).toHaveLength(0);
    await client.router(undefined, { live: true });
    await client.router(undefined, { live: true });
    await client.router();
    expect(routerReads()).toHaveLength(1);
    expect(new URL(routerReads()[0]!).searchParams.get('probe')).toBeNull();

    // The reload button wants a new check. The gateway can reuse a recent one for a
    // plain read, so the button must not join it.
    client.invalidateRouter();
    await Promise.all([client.router(), client.router(undefined, { probe: 'all' })]);
    expect(routerReads().map((url) => new URL(url).searchParams.get('probe'))).toEqual([null, null, 'all']);
  });
});

// Regression, user report: opening every session re-read the same machine's
// capabilities just to decide whether its composer should show a microphone.
describe('capabilities shared by one machine', () => {
  it('answers every session client from one fresh read', async () => {
    const payload = { version: 1, features: { voice: { enabled: true } } };
    const answer = vi.fn(() => Promise.resolve(json(payload)));
    vi.stubGlobal('fetch', answer);
    const mod = await import('./gateway');

    const firstSession = new mod.GatewayClient(conn);
    const secondSession = new mod.GatewayClient(conn);
    await expect(
      Promise.all([firstSession.capabilities(), secondSession.capabilities()]),
    ).resolves.toEqual([payload, payload]);
    expect(answer).toHaveBeenCalledTimes(1);

    await expect(new mod.GatewayClient(conn).capabilities()).resolves.toEqual(payload);
    expect(answer).toHaveBeenCalledTimes(1);

    // Reachability checks explicitly bypass freshness, without multiplying when
    // two of them overlap.
    await Promise.all([
      new mod.GatewayClient(conn).capabilities(undefined, { force: true }),
      new mod.GatewayClient(conn).capabilities(undefined, { force: true }),
    ]);
    expect(answer).toHaveBeenCalledTimes(2);

    await new mod.GatewayClient({
      url: 'http://other.example.com:7890',
    }).capabilities();
    expect(answer).toHaveBeenCalledTimes(3);
  });

  // Report: the desktop read the token of its own gateway, but its check joined
  // the read of a client without the token and got that 401.
  it('does not give a client with a token the refusal of a read without one', async () => {
    const payload = { version: 1, features: {} };
    vi.stubGlobal('fetch', async (_input: RequestInfo | URL, init?: RequestInit) =>
      new Headers(init?.headers).get('Authorization') === 'Bearer secret'
        ? json(payload)
        : json({ error: 'missing or invalid bearer token' }, 401),
    );
    const mod = await import('./gateway');

    const [withoutToken, withToken] = await Promise.allSettled([
      new mod.GatewayClient(conn).capabilities(undefined, { force: true }),
      new mod.GatewayClient({ ...conn, token: 'secret' }).capabilities(undefined, { force: true }),
    ]);

    expect(withoutToken.status).toBe('rejected');
    expect(withToken).toEqual({ status: 'fulfilled', value: payload });
  });

  it('replaces an address probe aborted on wake', async () => {
    const payload = { version: 1, features: { voice: { enabled: true } } };
    const pending: Array<(response: Response) => void> = [];
    const answer = vi.fn(
      (_input: RequestInfo | URL, init?: RequestInit) =>
        new Promise<Response>((resolve, reject) => {
          pending.push(resolve);
          init?.signal?.addEventListener('abort', () => reject(new Error('aborted request')), {
            once: true,
          });
        }),
    );
    vi.stubGlobal('fetch', answer);
    const mod = await import('./gateway');
    const client = new mod.GatewayClient(conn);

    const oldNetwork = new AbortController();
    const firstOutcome = client
      .capabilities(oldNetwork.signal, { force: true })
      .catch((error: unknown) => error);
    await vi.waitFor(() => expect(pending).toHaveLength(1));

    oldNetwork.abort();
    const currentNetwork = new AbortController();
    const second = client.capabilities(currentNetwork.signal, { force: true });
    await vi.waitFor(() => expect(pending).toHaveLength(2));
    pending[1]!(json(payload));

    await expect(second).resolves.toEqual(payload);
    expect(await firstOutcome).toBeInstanceOf(mod.GatewayError);
    expect(answer).toHaveBeenCalledTimes(2);
  });
});
