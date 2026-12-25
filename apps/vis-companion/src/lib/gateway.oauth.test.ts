// @vitest-environment jsdom
import { afterEach, expect, it, vi } from 'vitest';
import { mockGateway, reply, ROUTES, type Answers, type RouteName } from '../test-gateway';
import { GatewayClient } from './gateway';

afterEach(() => {
  vi.restoreAllMocks();
});

/** A gateway, and the exact addresses it was asked at. */
function listen(answers: Answers) {
  const gateway = mockGateway(answers);
  const fetch = vi.spyOn(globalThis, 'fetch');
  return { gateway, urls: () => fetch.mock.calls.map(([url]) => url) };
}

/** The whole address of a sign-in route for one MCP server or provider. */
const address = (base: string, route: RouteName, owner: string) =>
  base + ROUTES[route].split(' ')[1]!.replace(/:[\w-]+/, owner);

// Pairing chooses the transport for the whole app, including OAuth. No separate VPN consent.
it.each([
  'https://gateway.example.com',
  'http://10.0.0.5:7890',
])('uses the paired transport unchanged: %s', async (base) => {
  const { gateway, urls } = listen({
    mcpAuthStart: {},
    mcpAuthComplete: {},
    mcpAuthPoll: {},
    mcpAuthCancel: {},
    startProviderAuth: {},
    completeProviderAuth: {},
    pollProviderAuth: {},
    cancelProviderAuth: {},
  });
  const confirm = vi.spyOn(window, 'confirm').mockReturnValue(false);
  const client = new GatewayClient({ url: base, token: 'test-paired-token' });
  await client.mcpAuthStart('work');
  await client.mcpAuthComplete('work', 'test-flow', 'test-code');
  await client.mcpAuthPoll('work', 'test-flow');
  await client.mcpAuthCancel('work', 'test-flow');
  await client.startProviderAuth('openai-codex');
  await client.completeProviderAuth('openai-codex', 'test-flow', 'test-code');
  await client.pollProviderAuth('openai-codex', 'test-flow');
  await client.cancelProviderAuth('openai-codex', 'test-flow');
  expect(urls()).toEqual([
    address(base, 'mcpAuthStart', 'work'),
    address(base, 'mcpAuthComplete', 'work'),
    address(base, 'mcpAuthPoll', 'work'),
    address(base, 'mcpAuthCancel', 'work'),
    address(base, 'startProviderAuth', 'openai-codex'),
    address(base, 'completeProviderAuth', 'openai-codex'),
    address(base, 'pollProviderAuth', 'openai-codex'),
    address(base, 'cancelProviderAuth', 'openai-codex'),
  ]);
  for (const { route, headers, init } of gateway.calls) {
    // A null route is a wrong method.
    expect(route).not.toBeNull();
    expect(headers.get('Authorization')).toBe('Bearer test-paired-token');
    expect(init.redirect).toBe('error');
    expect(init.cache).toBe('no-store');
  }
  expect(gateway.calls[0]!.body).toEqual({ callback_mode: 'loopback' });
  expect(confirm).not.toHaveBeenCalled();
});

it.each(['127.0.0.1', ])(
  'still permits unpaired loopback: %s',
  async (host) => {
    const gateway = mockGateway({ mcpAuthStart: {} });
    const client = new GatewayClient({ url: `http://${host}:7890` });
    await client.mcpAuthStart('work');
    expect(gateway.calls.map(({ route }) => route)).toEqual(['mcpAuthStart']);
    expect(gateway.calls[0]!.headers.has('Authorization')).toBe(false);
  },
);

// Issue #441: a reverse proxy can add the gateway token on the server side, so a browser without
// a token must still reach the OAuth routes. The gateway enforces `--require-token` itself.
it.each([undefined, '', '   '])('sends unpaired remote OAuth requests to the gateway (%s)', async (token) => {
  const { gateway, urls } = listen({ mcpAuthStart: {}, startProviderAuth: {} });
  for (const url of ['http://10.0.0.5:7890', 'https://gateway.example.com']) {
    const client = new GatewayClient({ url, token });
    await client.mcpAuthStart('work');
    await client.startProviderAuth('github-copilot');
  }
  expect(urls()).toEqual([
    address('http://10.0.0.5:7890', 'mcpAuthStart', 'work'),
    address('http://10.0.0.5:7890', 'startProviderAuth', 'github-copilot'),
    address('https://gateway.example.com', 'mcpAuthStart', 'work'),
    address('https://gateway.example.com', 'startProviderAuth', 'github-copilot'),
  ]);
  for (const { headers } of gateway.calls) expect(headers.has('Authorization')).toBe(false);
});

it('asks to pair when the gateway refuses an OAuth request without a token', async () => {
  mockGateway({ startProviderAuth: reply(401, { error: 'unauthorized' }) });
  const client = new GatewayClient({ url: 'https://gateway.example.com' });
  await expect(client.startProviderAuth('github-copilot')).rejects.toMatchObject({
    reason: 'pairing-required',
    status: 401,
    message: 'Pair this gateway before starting sign-in.',
  });
});

it('refuses a non-HTTP scheme before sending credentials', async () => {
  const gateway = mockGateway({ mcpAuthStart: {} });
  const client = new GatewayClient({
    url: 'ftp://gateway.example.com',
    token: 'test-paired-token',
  });
  await expect(client.mcpAuthStart('work')).rejects.toMatchObject({ reason: 'invalid-address' });
  expect(gateway.calls).toEqual([]);
});

it('does not downgrade or replay a failed HTTPS request', async () => {
  const { urls } = listen({
    mcpAuthStart: () => {
      throw new TypeError('offline');
    },
  });
  const client = new GatewayClient({
    url: 'https://gateway.example.com',
    token: 'test-paired-token',
  });
  await expect(client.mcpAuthStart('work')).rejects.toThrow('network error');
  expect(urls()).toEqual([address('https://gateway.example.com', 'mcpAuthStart', 'work')]);
});
