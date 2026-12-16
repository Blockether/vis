// @vitest-environment jsdom
import { act, cleanup, fireEvent, screen, waitFor } from '@testing-library/react';
import { renderOpenBands } from '../../test-settings';
import { afterEach, beforeEach, expect, it, vi } from 'vitest';
import { McpServersPanel } from './MachineSettings';
import { GatewayClient, GatewayError, GatewayOAuthError } from '../../lib/gateway';
import type { McpServer } from '../../lib/types';
// The native loopback receiver: it binds the gateway-issued port on this device and
// opens the system browser itself, so nothing here depends on a browser gesture.
const host = vi.hoisted(() => ({ authorize: vi.fn(), cancel: vi.fn(), reopen: vi.fn() }));
vi.mock('@capacitor/core', async (importOriginal) => ({
  ...(await importOriginal<typeof import('@capacitor/core')>()),
  Capacitor: {
    isNativePlatform: () => true,
    isPluginAvailable: () => true,
    getPlatform: () => 'ios',
  },
  registerPlugin: () => host,
}));
const redirect = 'http://127.0.0.1:53692/mcp-callback';
const flow = {
  server: 'work',
  flow_id: 'test-flow',
  kind: 'pkce',
  status: 'pending',
  callback_mode: 'loopback',
  redirect_uri: redirect,
  url: `https://gateway.example.com/authorize?state=test-state&redirect_uri=${encodeURIComponent(redirect)}`,
};
const callback = `${redirect}?state=test-state&code=test-code`;
function client() {
  const servers = [
    {
      name: 'work',
      transport: 'streamable_http',
      url: 'https://gateway.example.com/mcp',
      tools: 0,
      enabled: true,
    },
  ];
  return {
    cachedMcpServers: () => servers,
    mcpServers: vi.fn().mockResolvedValue(servers),
    mcpAuthStart: vi.fn().mockResolvedValue(flow),
    mcpAuthComplete: vi.fn().mockResolvedValue({ ...flow, status: 'ok' }),
    mcpAuthPoll: vi.fn().mockResolvedValue(flow),
    mcpAuthCancel: vi.fn().mockResolvedValue(undefined),
  };
}
/** The browser holds the sign-in until the test hands back its callback. */
function browser() {
  let done!: (value: { url: string }) => void;
  host.authorize.mockReturnValue(
    new Promise<{ url: string }>((resolve) => {
      done = resolve;
    }),
  );
  return { returns: () => act(async () => done({ url: callback })) };
}
/** Let every promise, timer and repaint that fits inside `ms` happen. */
const settle = async (ms = 0) => {
  await act(async () => {
    await vi.advanceTimersByTimeAsync(ms);
  });
};
beforeEach(() => {
  host.authorize.mockReset();
  host.cancel.mockResolvedValue(undefined);
  host.reopen.mockResolvedValue(undefined);
});
afterEach(() => {
  cleanup();
  vi.restoreAllMocks();
  vi.unstubAllGlobals();
});
it('opens the browser at once, without a panel, and finishes when the callback returns', async () => {
  const opened = vi.spyOn(window, 'open').mockReturnValue(null);
  const { returns } = browser();
  const gateway = client();
  renderOpenBands(<McpServersPanel client={gateway as unknown as GatewayClient} />);
  fireEvent.click(screen.getByRole('button', { name: 'Sign in to work' }));
  await waitFor(() =>
    expect(host.authorize).toHaveBeenCalledWith(
      expect.objectContaining({
        flowId: 'test-flow',
        authorizationUrl: flow.url,
        redirectUri: redirect,
        state: 'test-state',
      }),
    ),
  );
  expect(gateway.mcpAuthStart).toHaveBeenCalledExactlyOnceWith('work', undefined);
  expect(opened).not.toHaveBeenCalled();
  // The row says so; there is no explanatory block under it and nothing to paste.
  expect(screen.getByText('signing in')).toBeVisible();
  expect(screen.queryByText(/Waiting for authorization/)).toBeNull();
  expect(screen.queryByRole('textbox')).toBeNull();
  expect(screen.getByRole('button', { name: 'Cancel signing in to work' })).toBeVisible();
  await returns();
  await waitFor(() => expect(screen.queryByText('signing in')).toBeNull());
  expect(gateway.mcpAuthComplete).toHaveBeenCalledExactlyOnceWith('work', 'test-flow', callback);
  expect(gateway.mcpServers).toHaveBeenCalledTimes(2);
});
// Regression: after a Linear sign-in the row said `connecting` until the settings
// were closed and opened again — the gateway reconnects AFTER answering the
// verdict, so the one refresh it paid for saw the handshake still in flight.
it('keeps asking while the signed-in server is still connecting, until it lands', async () => {
  // The window the component waits between questions (MCP_SETTLE_POLL_MS). On a fake
  // clock the test spends none of it: a wrong window shows up as a missing question.
  const pollWindow = 1500;
  vi.useFakeTimers();
  try {
    vi.spyOn(window, 'open').mockReturnValue(null);
    const { returns } = browser();
    const gateway = client();
    const [base] = gateway.cachedMcpServers();
    const connecting = { ...base, is_authorized: true, is_connected: false };
    const connected = { ...connecting, is_connected: true, tools: 3 };
    gateway.mcpServers
      .mockResolvedValueOnce([base])
      .mockResolvedValueOnce([connecting])
      .mockResolvedValueOnce([connecting])
      .mockResolvedValue([connected]);
    renderOpenBands(<McpServersPanel client={gateway as unknown as GatewayClient} />);
    fireEvent.click(screen.getByRole('button', { name: 'Sign in to work' }));
    await settle();
    expect(host.authorize).toHaveBeenCalled();
    await returns();
    await settle();
    expect(screen.getByText('connecting')).toBeVisible();
    // Every answer that is still connecting buys exactly one more question.
    await settle(pollWindow);
    await settle(pollWindow);
    expect(screen.getByRole('group', { name: 'work' })).toHaveAccessibleDescription('Connected');
    expect(gateway.mcpServers).toHaveBeenCalledTimes(4);
    // Settled rows stop the asking.
    await settle(4 * pollWindow);
    expect(gateway.mcpServers).toHaveBeenCalledTimes(4);
  } finally {
    vi.useRealTimers();
  }
});
it('takes the sign-in back from the same slot it started in', async () => {
  browser();
  const gateway = client();
  renderOpenBands(<McpServersPanel client={gateway as unknown as GatewayClient} />);
  fireEvent.click(screen.getByRole('button', { name: 'Sign in to work' }));
  await screen.findByRole('button', { name: 'Cancel signing in to work' });
  fireEvent.click(screen.getByRole('button', { name: 'Cancel signing in to work' }));
  await waitFor(() => expect(gateway.mcpAuthCancel).toHaveBeenCalledWith('work', 'test-flow'));
  expect(host.cancel).toHaveBeenCalledWith({ flowId: 'test-flow' });
  expect(screen.getByRole('button', { name: 'Sign in to work' })).toBeVisible();
  expect(gateway.mcpAuthComplete).not.toHaveBeenCalled();
});
it('cancels a start that returns after unmount without opening the browser', async () => {
  const opened = vi.spyOn(window, 'open').mockReturnValue(null);
  const gateway = client();
  let release!: (value: typeof flow) => void;
  gateway.mcpAuthStart.mockReturnValue(
    new Promise((resolve) => {
      release = resolve;
    }),
  );
  const view = renderOpenBands(<McpServersPanel client={gateway as unknown as GatewayClient} />);
  fireEvent.click(screen.getByRole('button', { name: 'Sign in to work' }));
  view.unmount();
  await act(async () => release(flow));
  expect(opened).not.toHaveBeenCalled();
  expect(host.authorize).not.toHaveBeenCalled();
  expect(gateway.mcpAuthCancel).toHaveBeenCalledWith('work', 'test-flow');
});
it('does not send an old callback to a different paired gateway', async () => {
  const { returns } = browser();
  const first = client();
  const second = client();
  const view = renderOpenBands(<McpServersPanel client={first as unknown as GatewayClient} />);
  fireEvent.click(screen.getByRole('button', { name: 'Sign in to work' }));
  await waitFor(() => expect(host.authorize).toHaveBeenCalledOnce());
  view.rerender(<McpServersPanel client={second as unknown as GatewayClient} />);
  await returns();
  expect(second.mcpAuthComplete).not.toHaveBeenCalled();
  expect(first.mcpAuthComplete).not.toHaveBeenCalled();
  expect(first.mcpAuthCancel).toHaveBeenCalledWith('work', 'test-flow');
});
// User report: on iOS the sign-in window closed when the app moved the same
// machine from its LAN address to its tailnet address on resume.
it('sends the callback to the new address of the same machine', async () => {
  const { returns } = browser();
  const lan = client();
  const tailnet = client();
  const view = renderOpenBands(
    <McpServersPanel client={lan as unknown as GatewayClient} machine="machine-1" />,
  );
  fireEvent.click(screen.getByRole('button', { name: 'Sign in to work' }));
  await waitFor(() => expect(host.authorize).toHaveBeenCalledOnce());
  view.rerender(<McpServersPanel client={tailnet as unknown as GatewayClient} machine="machine-1" />);
  await returns();
  await waitFor(() =>
    expect(tailnet.mcpAuthComplete).toHaveBeenCalledWith('work', 'test-flow', callback),
  );
  expect(lan.mcpAuthCancel).not.toHaveBeenCalled();
});

// Regression: an HTTP gateway reached through an encrypted VPN was refused before fetch,
// and the UI replaced that reason with a generic connection error.
function pairedHttpClient() {
  const gateway = new GatewayClient({ url: 'http://10.0.0.5:7890', token: 'test-paired-token' });
  const servers = client().cachedMcpServers() as McpServer[];
  vi.spyOn(gateway, 'cachedMcpServers').mockReturnValue(servers);
  vi.spyOn(gateway, 'mcpServers').mockResolvedValue(servers);
  return gateway;
}
it('starts native MCP sign-in on a paired HTTP gateway without another consent dialog', async () => {
  const confirm = vi.spyOn(window, 'confirm').mockReturnValue(false);
  const fetch = vi.fn().mockImplementation(
    async (url: string) =>
      new Response(
        JSON.stringify({
          ...flow,
          status: url.endsWith('/complete') ? 'ok' : 'pending',
        }),
      ),
  );
  vi.stubGlobal('fetch', fetch);
  const { returns } = browser();
  const gateway = pairedHttpClient();
  renderOpenBands(<McpServersPanel client={gateway} />);
  fireEvent.click(screen.getByRole('button', { name: 'Sign in to work' }));
  await waitFor(() => expect(host.authorize).toHaveBeenCalledOnce());
  expect(confirm).not.toHaveBeenCalled();
  await returns();
  await waitFor(() => expect(screen.queryByText('signing in')).toBeNull());
  const start = fetch.mock.calls.find(([url]) => url.endsWith('/start'))!;
  expect(JSON.parse(start[1].body)).toEqual({ callback_mode: 'loopback' });
  const completion = fetch.mock.calls.find(([url]) => url.endsWith('/complete'))!;
  expect(completion[0]).toBe('http://10.0.0.5:7890/v1/mcp/servers/work/auth/complete');
  expect(JSON.parse(completion[1].body)).toEqual({ flow_id: 'test-flow', input: callback });
  for (const [url, options] of fetch.mock.calls) {
    expect(url).toMatch(/^http:\/\/10\.0\.0\.5:7890\/v1\/mcp\/servers\/work\/auth\//);
    expect(options.headers.get('Authorization')).toBe('Bearer test-paired-token');
    expect(options.redirect).toBe('error');
    expect(options.cache).toBe('no-store');
  }
  expect(confirm).not.toHaveBeenCalled();
});
it.each([
  [new GatewayOAuthError('pairing-required'), 'Pair this gateway before starting sign-in.'],
  [
    new GatewayError(400, 'test-sensitive-callback-value'),
    'Cannot start sign-in. Check the gateway and MCP server settings, then try again.',
  ],
])('shows safe local start errors without exposing remote error text', async (error, message) => {
  const confirm = vi.spyOn(window, 'confirm').mockReturnValue(true);
  const gateway = client();
  gateway.mcpAuthStart.mockRejectedValue(error);
  renderOpenBands(<McpServersPanel client={gateway as unknown as GatewayClient} />);
  fireEvent.click(screen.getByRole('button', { name: 'Sign in to work' }));
  await screen.findByText(message as string);
  expect(screen.queryByText('test-sensitive-callback-value')).toBeNull();
  expect(confirm).not.toHaveBeenCalled();
});
// Regression, issue 458: the gateway said why sign-in could not start (the authorization
// server refused client registration), and the panel showed only the generic sentence.
it('shows the reason the gateway gives when it refuses to start sign-in', async () => {
  const message =
    "MCP server 'work': the authorization server refused client registration (HTTP 403 from https://auth.example.com/register). It accepts only clients it registered. Set auth.client_id (and auth.client_secret) on the server.";
  const gateway = client();
  gateway.mcpAuthStart.mockRejectedValue(
    new GatewayError(400, message, {
      error: { type: 'oauth-registration', message, step: 'registration', upstream_status: 403 },
    }),
  );
  renderOpenBands(<McpServersPanel client={gateway as unknown as GatewayClient} />);
  fireEvent.click(screen.getByRole('button', { name: 'Sign in to work' }));
  expect(await screen.findByText(message)).toBeVisible();
  expect(screen.queryByText(/Cannot start sign-in/)).toBeNull();
});
