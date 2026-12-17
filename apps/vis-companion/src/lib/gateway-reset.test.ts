// @vitest-environment jsdom
import { afterEach, expect, it, vi } from 'vitest';
import { GatewayClient } from './gateway';
import type { GatewayConn } from './types';

const conn = (name: string) =>
  ({ id: name, name, url: `https://${name}.example.com`, token: 'test-pairing' }) as GatewayConn;
afterEach(() => {
  vi.unstubAllGlobals();
  localStorage.clear();
});

// Regression #299: reset attempts need cryptographic IDs on non-loopback HTTP too.
it('retains a reset attempt across retries over non-secure HTTP', async () => {
  vi.stubGlobal('crypto', {
    getRandomValues: globalThis.crypto.getRandomValues.bind(globalThis.crypto),
  });
  const fetch = vi
    .fn()
    .mockResolvedValueOnce(new Response(JSON.stringify({ outcome: 'unknown' })))
    .mockResolvedValueOnce(new Response(JSON.stringify({ outcome: 'already_redeemed' })));
  vi.stubGlobal('fetch', fetch);
  const first = new GatewayClient(conn('http-reset'));
  await expect(first.consumeProviderResetCredit('openai-codex', 'account')).rejects.toThrow(
    /confirm/i,
  );
  const retry = new GatewayClient(conn('http-reset'));
  expect(retry.hasPendingProviderReset('openai-codex', 'account')).toBe(true);
  await expect(retry.consumeProviderResetCredit('openai-codex', 'account')).resolves.toBe(
    'already_redeemed',
  );

  const firstBody = JSON.parse(String(fetch.mock.calls[0]?.[1]?.body));
  const retryBody = JSON.parse(String(fetch.mock.calls[1]?.[1]?.body));
  expect(firstBody.idempotency_key).toMatch(
    /^[0-9a-f]{8}-[0-9a-f]{4}-4[0-9a-f]{3}-[89ab][0-9a-f]{3}-[0-9a-f]{12}$/,
  );
  expect(retryBody).toEqual(firstBody);
  expect(retry.hasPendingProviderReset('openai-codex', 'account')).toBe(false);
});

it('retains one account-scoped attempt across an unknown response and a new client', async () => {
  const bodies: unknown[] = [];
  const fetch = vi.fn(async (_url: unknown, init?: RequestInit) => {
    bodies.push(JSON.parse(String(init?.body)));
    return new Response(
      JSON.stringify(
        bodies.length === 1 ? { outcome: 'unknown' } : { outcome: 'already_redeemed' },
      ),
      { status: 200 },
    );
  });
  vi.stubGlobal('fetch', fetch);
  const first = new GatewayClient(conn('reset-retry'));
  await expect(first.consumeProviderResetCredit('openai-codex', 'account-1')).rejects.toThrow(
    /confirm/i,
  );
  const retry = new GatewayClient(conn('reset-retry'));
  expect(retry.hasPendingProviderReset('openai-codex', 'account-1')).toBe(true);
  expect(retry.hasPendingProviderReset('openai-codex', 'account-2')).toBe(false);
  await expect(retry.consumeProviderResetCredit('openai-codex', 'account-1')).resolves.toBe(
    'already_redeemed',
  );
  expect(bodies[0]).toEqual(bodies[1]);
  expect(bodies[0]).toMatchObject({ account_id: 'account-1', idempotency_key: expect.any(String) });
  expect(retry.hasPendingProviderReset('openai-codex', 'account-1')).toBe(false);
  expect(fetch.mock.calls[0][0]).toBe(
    'https://reset-retry.example.com/v1/providers/openai-codex/reset-credits/consume',
  );
});

it('coalesces double presses but creates a new key for a later confirmed reset', async () => {
  const bodies: unknown[] = [];
  let finish!: (response: Response) => void;
  vi.stubGlobal(
    'fetch',
    vi.fn((_url, init) => {
      bodies.push(JSON.parse(String(init.body)));
      return new Promise<Response>((resolve) => {
        finish = resolve;
      });
    }),
  );
  const client = new GatewayClient(conn('reset-double'));
  const first = client.consumeProviderResetCredit('openai-codex', 'account');
  const duplicate = client.consumeProviderResetCredit('openai-codex', 'account');
  await vi.waitFor(() => expect(bodies).toHaveLength(1));
  finish(new Response(JSON.stringify({ outcome: 'reset' })));
  expect(await first).toBe('reset');
  expect(await duplicate).toBe('reset');
  const next = client.consumeProviderResetCredit('openai-codex', 'account');
  await vi.waitFor(() => expect(bodies).toHaveLength(2));
  finish(new Response(JSON.stringify({ outcome: 'no_credit' })));
  expect(await next).toBe('no_credit');
  expect(bodies[0]).not.toEqual(bodies[1]);
});

it('scopes live limits updates to the gateway and detaches subscribers', async () => {
  const client = new GatewayClient(conn('limits-subscription'));
  const sameGateway = new GatewayClient(conn('limits-subscription'));
  const otherGateway = new GatewayClient(conn('limits-other'));
  const receive = vi.fn();
  const other = vi.fn();
  const stop = sameGateway.onProviderLimits(receive);
  const stopOther = otherGateway.onProviderLimits(other);
  const report = { status: 'ok', dynamic: { limits: [{ used: 0, limit: 100 }] } };
  vi.stubGlobal(
    'fetch',
    vi.fn(async () => new Response(JSON.stringify({ report }))),
  );
  try {
    await client.providerLimits('openai-codex');
    expect(receive).toHaveBeenCalledWith('openai-codex', report);
    expect(other).not.toHaveBeenCalled();
    await client.providerLimits('alibaba-token-plan', undefined, 'another-session');
    expect(receive).toHaveBeenCalledTimes(1);
    stop();
    await client.providerLimits('openai-codex');
    expect(receive).toHaveBeenCalledTimes(1);
  } finally {
    stop();
    stopOther();
  }
});
