// @vitest-environment jsdom
import { act, cleanup, renderHook } from '@testing-library/react';
import { afterEach, describe, expect, it, vi } from 'vitest';
import { mockGateway } from '@/test-gateway';
import { GatewayClient } from '@/lib/gateway';
import type { AuthFlow } from '@/lib/types';
import { routerProvider } from '@/test-wire';
import { useProviderAuth } from '@/hooks/useProviderAuth';

vi.mock('@capacitor/core', () => ({
  Capacitor: { isNativePlatform: () => true, isPluginAvailable: () => false },
}));
afterEach(() => {
  cleanup();
  vi.useRealTimers();
  vi.restoreAllMocks();
  vi.unstubAllGlobals();
});

const provider = routerProvider({ id: 'openai-codex' });
const flow: AuthFlow = {
  flow_id: 'test-flow',
  provider_id: provider.id,
  kind: 'pkce',
  expires_at: Date.now() + 3_600_000,
  url: 'https://gateway.example.com/authorize',
};
function clientFor(started = flow) {
  return {
    base: 'http://127.0.0.1:7890',
    cachedRouter: () => [],
    router: vi.fn().mockResolvedValue([]),
    onProviderLimits: () => () => {},
    setting: vi.fn().mockResolvedValue({ id: 'simplified_thinking_modes', type: 'boolean', enabled: false }),
    startProviderAuth: vi.fn().mockResolvedValue(started),
    pollProviderAuth: vi.fn().mockResolvedValue({ status: 'ok' }),
    completeProviderAuth: vi.fn().mockResolvedValue({ status: 'ok' }),
    cancelProviderAuth: vi.fn().mockResolvedValue({ status: 'cancelled' }),
  };
}

function deferred<T>() {
  let resolve!: (value: T) => void;
  const promise = new Promise<T>((done) => {
    resolve = done;
  });
  return { promise, resolve };
}

it('starts provider sign-in on a paired HTTP gateway without another consent dialog', async () => {
  vi.spyOn(window, 'open').mockReturnValue(null);
  const confirm = vi.spyOn(window, 'confirm').mockReturnValue(false);
  const gateway = mockGateway({ startProviderAuth: flow });
  const client = new GatewayClient({ url: 'http://10.0.0.5:7890', token: 'test-paired-token' });
  vi.spyOn(client, 'cachedRouter').mockReturnValue([]);
  vi.spyOn(client, 'router').mockResolvedValue([]);
  vi.spyOn(client, 'setting').mockRejectedValue(new Error('No such setting'));
  const { result } = renderHook(() => useProviderAuth(client));
  await act(async () => result.current.signIn(provider));
  expect(confirm).not.toHaveBeenCalled();
  expect(gateway.calls[0]).toMatchObject({
    route: 'startProviderAuth', origin: 'http://10.0.0.5:7890', params: { 'provider-id': 'openai-codex' },
  });
  expect(result.current.flow?.flow_id).toBe('test-flow');
  expect(window.open).toHaveBeenCalledOnce();
});

it('does not request removal of an extension-managed provider', async () => {
  const client = { ...clientFor(), removeProvider: vi.fn().mockResolvedValue([]) };
  const { result } = renderHook(() => useProviderAuth(client as unknown as GatewayClient));
  await act(async () => result.current.removeProvider({ ...provider, is_managed: true }));
  expect(client.removeProvider).not.toHaveBeenCalled();
  expect(result.current.pending).toBeNull();
});

it('submits the latest extra key fields before React renders again', async () => {
  const started: AuthFlow = { ...flow, kind: 'api-key', url: undefined };
  const client = { ...clientFor(started), submitProviderKey: vi.fn().mockResolvedValue({ status: 'ok' }) };
  const { result } = renderHook(() => useProviderAuth(client as unknown as GatewayClient));
  await act(async () => result.current.signIn(provider));
  act(() => result.current.setApiKey('test-key'));
  await act(async () => {
    result.current.setFieldValue('region', 'cn-beijing');
    result.current.setFieldValue('workspace', 'test-workspace');
    await result.current.finishApiKey();
  });
  expect(client.submitProviderKey).toHaveBeenCalledWith(provider.id, started.flow_id, 'test-key', {
    region: 'cn-beijing',
    workspace: 'test-workspace',
  });
});

describe('browser-flow lifecycle in the shared Companion UI', () => {
  it('polls a fresh PKCE flow, closes the sign-in form and refreshes the fleet automatically', async () => {
    vi.useFakeTimers();
    vi.spyOn(window, 'open').mockReturnValue(null);
    const client = clientFor();
    const { result } = renderHook(() => useProviderAuth(client as unknown as GatewayClient));
    await act(async () => result.current.signIn(provider));
    await act(async () => {
      await vi.advanceTimersByTimeAsync(5000);
    });
    expect(client.pollProviderAuth).toHaveBeenCalledWith(provider.id, flow.flow_id);
    expect(result.current.flow).toBeNull();
    expect(client.router).toHaveBeenCalledWith(undefined, { force: true });
    expect(client.completeProviderAuth).not.toHaveBeenCalled();
  });
  // Regression, issue #328: a managed provider's own sign-in has no URL; its polls
  // carry the lines it prints, such as a fallback sign-in URL.
  it('shows the lines a provider\'s own sign-in prints while it polls', async () => {
    vi.useFakeTimers();
    vi.spyOn(window, 'open').mockReturnValue(null);
    const managed: AuthFlow = {
      flow_id: 'managed-flow', provider_id: 'corp', kind: 'device', expires_at: Date.now() + 3_600_000,
    };
    const client = clientFor(managed);
    const printed = ['If it does not open, visit: https://auth.example/x'];
    client.pollProviderAuth.mockResolvedValueOnce({ status: 'pending', instructions: printed });
    client.pollProviderAuth.mockResolvedValue({ status: 'pending' });
    const { result } = renderHook(() => useProviderAuth(client as unknown as GatewayClient));
    await act(async () => result.current.signIn(routerProvider({ id: 'corp', is_managed: true })));
    await act(async () => {
      await vi.advanceTimersByTimeAsync(2500);
    });
    expect(client.pollProviderAuth).toHaveBeenCalledWith('corp', 'managed-flow');
    expect(result.current.flow?.instructions).toEqual(printed);
    expect(window.open).not.toHaveBeenCalled();
    await act(async () => {
      await vi.advanceTimersByTimeAsync(2500);
    });
    expect(result.current.flow?.instructions).toEqual(printed);
  });
  it('cancels an active gateway flow on unmount', async () => {
    vi.useFakeTimers();
    vi.spyOn(window, 'open').mockReturnValue(null);
    const client = clientFor();
    const { result, unmount } = renderHook(() =>
      useProviderAuth(client as unknown as GatewayClient),
    );
    await act(async () => result.current.signIn(provider));
    unmount();
    expect(client.cancelProviderAuth).toHaveBeenCalledExactlyOnceWith(provider.id, flow.flow_id);
    await vi.advanceTimersByTimeAsync(5000);
    expect(client.pollProviderAuth).not.toHaveBeenCalled();
  });

  // User report: on iOS the sign-in window closed when the app moved the same
  // machine from its LAN address to its tailnet address on resume.
  it('keeps an active flow when the same machine moves to another address', async () => {
    vi.useFakeTimers();
    vi.spyOn(window, 'open').mockReturnValue(null);
    const lan = clientFor();
    lan.pollProviderAuth.mockResolvedValue({ status: 'pending' });
    const tailnet = { ...clientFor(), base: 'http://100.64.0.1:7890' };
    tailnet.pollProviderAuth.mockResolvedValue({ status: 'pending' });
    const { result, rerender } = renderHook(
      ({ client }) => useProviderAuth(client as unknown as GatewayClient, undefined, 'machine-1'),
      { initialProps: { client: lan } },
    );
    await act(async () => result.current.signIn(provider));
    rerender({ client: tailnet });
    await act(async () => {
      await vi.advanceTimersByTimeAsync(2500);
    });
    expect(lan.cancelProviderAuth).not.toHaveBeenCalled();
    expect(tailnet.cancelProviderAuth).not.toHaveBeenCalled();
    expect(tailnet.pollProviderAuth).toHaveBeenCalledWith(provider.id, flow.flow_id);
    expect(result.current.flow?.flow_id).toBe(flow.flow_id);
  });

  it('ignores a poll that returns after cancellation', async () => {
    vi.useFakeTimers();
    vi.spyOn(window, 'open').mockReturnValue(null);
    const client = clientFor();
    const response = deferred<{ status: string }>();
    client.pollProviderAuth.mockReturnValue(response.promise);
    const { result } = renderHook(() => useProviderAuth(client as unknown as GatewayClient));
    await act(async () => result.current.signIn(provider));
    await act(async () => {
      await vi.advanceTimersByTimeAsync(2000);
    });
    await act(async () => result.current.cancelFlow());
    await act(async () => response.resolve({ status: 'ok' }));
    expect(result.current.flow).toBeNull();
    expect(result.current.note).toBeNull();
    expect(client.router).not.toHaveBeenCalledWith(undefined, { force: true });
  });

  it('cancels a superseded start without opening its browser', async () => {
    vi.useFakeTimers();
    const opened = vi.spyOn(window, 'open').mockReturnValue(null);
    const client = clientFor();
    const response = deferred<AuthFlow>();
    client.startProviderAuth.mockReturnValueOnce(response.promise);
    const { result } = renderHook(() => useProviderAuth(client as unknown as GatewayClient));
    let first!: Promise<void>;
    act(() => {
      first = result.current.signIn(provider);
    });
    await act(async () => result.current.signIn(provider));
    await act(async () => {
      response.resolve({ ...flow, flow_id: 'old-flow' });
      await first;
    });
    expect(result.current.flow?.flow_id).toBe(flow.flow_id);
    expect(opened).toHaveBeenCalledTimes(1);
    expect(client.cancelProviderAuth).toHaveBeenCalledWith(provider.id, 'old-flow');
  });

  it('does not restart polling after a cancelled manual completion fails', async () => {
    vi.useFakeTimers();
    vi.spyOn(window, 'open').mockReturnValue(null);
    const client = clientFor();
    const response = deferred<{ status: string; message: string }>();
    client.completeProviderAuth.mockReturnValue(response.promise);
    const { result } = renderHook(() => useProviderAuth(client as unknown as GatewayClient));
    await act(async () => result.current.signIn(provider));
    act(() =>
      result.current.setRedirectUrl('http://localhost:1455/auth/callback?code=test&state=test'),
    );
    let completion!: Promise<void>;
    act(() => {
      completion = result.current.finishPkce();
    });
    await act(async () => result.current.cancelFlow());
    await act(async () => {
      response.resolve({ status: 'error', message: 'Rejected' });
      await completion;
    });
    await act(async () => {
      await vi.advanceTimersByTimeAsync(5000);
    });
    expect(client.pollProviderAuth).not.toHaveBeenCalled();
    expect(result.current.err).toBeNull();
    expect(result.current.pending).toBeNull();
  });

  it('recovers polling after a temporary connection loss', async () => {
    vi.useFakeTimers();
    vi.spyOn(window, 'open').mockReturnValue(null);
    const client = clientFor();
    client.pollProviderAuth.mockRejectedValueOnce(new Error('Connection unavailable'));
    const { result } = renderHook(() => useProviderAuth(client as unknown as GatewayClient));
    await act(async () => result.current.signIn(provider));
    await act(async () => {
      await vi.advanceTimersByTimeAsync(2000);
    });
    expect(result.current.flow?.flow_id).toBe(flow.flow_id);
    await act(async () => {
      await vi.advanceTimersByTimeAsync(2000);
    });
    expect(result.current.flow).toBeNull();
    expect(result.current.err).toBeNull();
    expect(client.router).toHaveBeenCalledWith(undefined, { force: true });
  });
  it('does not advertise a remote gateway loopback as automatic return on this device', async () => {
    vi.useFakeTimers();
    vi.spyOn(window, 'open').mockReturnValue(null);
    const client = clientFor({ ...flow, callback_mode: 'loopback' });
    client.base = 'https://gateway.example.com';
    const { result } = renderHook(() => useProviderAuth(client as unknown as GatewayClient));
    await act(async () => result.current.signIn(provider));
    expect(result.current.flow?.callback_mode).toBe('manual');
  });
  it.each(['url', 'verification_uri'] as const)(
    'opens and polls a remote device flow from %s',
    async (urlField) => {
      vi.useFakeTimers();
      const opened = vi.spyOn(window, 'open').mockReturnValue(null);
      const url = 'https://gateway.example.com/device';
      const started: AuthFlow = {
        flow_id: 'device-flow',
        provider_id: provider.id,
        kind: 'device',
        expires_at: Date.now() + 3_600_000,
        user_code: 'ABCD-EFGH',
        interval_ms: 1000,
        [urlField]: url,
      };
      const client = clientFor(started);
      client.base = 'https://gateway.example.com';
      client.pollProviderAuth.mockResolvedValueOnce({ status: 'pending' });
      const { result } = renderHook(() => useProviderAuth(client as unknown as GatewayClient));
      await act(async () => result.current.signIn(provider));
      expect(opened).toHaveBeenCalledWith(url, '_blank', 'noopener,noreferrer');
      expect(result.current.flow?.user_code).toBe('ABCD-EFGH');
      expect(result.current.flow?.url).toBe(url);
      await act(async () => {
        await vi.advanceTimersByTimeAsync(2000);
      });
      expect(result.current.flow?.user_code).toBe('ABCD-EFGH');
      await act(async () => {
        await vi.advanceTimersByTimeAsync(2000);
      });
      expect(result.current.flow).toBeNull();
      expect(client.router).toHaveBeenCalledWith(undefined, { force: true });
      expect(client.completeProviderAuth).not.toHaveBeenCalled();
    },
  );
});
