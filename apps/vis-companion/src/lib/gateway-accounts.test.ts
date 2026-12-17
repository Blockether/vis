// Account routes of the gateway client. A client names an account only where the
// person chose one, and never retries on another account.
import { afterEach, beforeEach, expect, it } from 'vitest';
import type { GatewayConn } from './types';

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

const { GatewayClient, GatewayError } = await import('./gateway');

const CONN = { id: 'gw', name: 'ws', url: 'http://gw.example:7777', token: 't' } as unknown as GatewayConn;
const ROOT = 'http://gw.example:7777/v1/providers/openai-codex';
const ACCOUNT = '9b8a7c6d-5e4f-4a3b-8c2d-1e0f9a8b7c6d';

let calls: { url: string; method: string; body: unknown }[];
let realFetch: typeof globalThis.fetch;

function answerWith(status: number, payload: unknown): void {
  globalThis.fetch = (async (input: RequestInfo | URL, init?: RequestInit) => {
    calls.push({
      url: String(input),
      method: init?.method ?? 'GET',
      body: init?.body ? JSON.parse(String(init.body)) : undefined,
    });
    return new Response(JSON.stringify(payload), {
      status,
      headers: { 'Content-Type': 'application/json' },
    });
  }) as typeof globalThis.fetch;
}

beforeEach(() => {
  calls = [];
  realFetch = globalThis.fetch;
});
afterEach(() => {
  globalThis.fetch = realFetch;
});

it('adds an account with its label and returns it', async () => {
  answerWith(200, { account: ACCOUNT, label: 'private', provider_account: null, is_primary: false, status: { auth_state: 'signed_out' } });
  const added = await new GatewayClient(CONN).addProviderAccount('openai-codex', 'private');
  expect(added.account).toBe(ACCOUNT);
  expect(calls).toEqual([{ url: `${ROOT}/accounts`, method: 'POST', body: { label: 'private' } }]);
});

it('sends every sign-in step of a chosen account to its account path', async () => {
  answerWith(200, { status: 'pending', flow_id: 'f1', provider_id: 'openai-codex', kind: 'device' });
  const client = new GatewayClient(CONN);
  await client.startProviderAuth('openai-codex', undefined, undefined, ACCOUNT);
  await client.pollProviderAuth('openai-codex', 'f1', ACCOUNT);
  await client.completeProviderAuth('openai-codex', 'f1', 'http://cb', ACCOUNT);
  await client.submitProviderKey('openai-codex', 'f1', 'k', {}, ACCOUNT);
  await client.cancelProviderAuth('openai-codex', 'f1', ACCOUNT);
  await client.logoutProviderAccount('openai-codex', ACCOUNT);
  const at = `${ROOT}/accounts/${ACCOUNT}`;
  expect(calls.map((c) => c.url)).toEqual([
    `${at}/auth/start`,
    `${at}/auth/poll`,
    `${at}/auth/complete`,
    `${at}/auth/complete`,
    `${at}/auth/cancel`,
    `${at}/logout`,
  ]);
});

it('keeps the primary path when no account is named', async () => {
  answerWith(200, { status: 'pending', flow_id: 'f1', provider_id: 'openai-codex', kind: 'device' });
  await new GatewayClient(CONN).startProviderAuth('openai-codex');
  expect(calls[0].url).toBe(`${ROOT}/auth/start`);
});

it('reads the limits of one account without touching the provider row', async () => {
  answerWith(200, { report: { dynamic: { limits: [{ label: '5h', remaining: 3 }] } } });
  const report = await new GatewayClient(CONN).providerAccountLimits('openai-codex', ACCOUNT);
  expect(report.dynamic?.limits?.[0].label).toBe('5h');
  expect(calls[0].url).toBe(`${ROOT}/accounts/${ACCOUNT}/limits`);
});

it('reports a 501 once, as a GatewayError, and asks no other account', async () => {
  answerWith(501, { error: { message: 'Not Implemented' } });
  const client = new GatewayClient(CONN);
  await expect(client.addProviderAccount('openai-codex', 'private')).rejects.toBeInstanceOf(GatewayError);
  await expect(client.providerAccountLimits('openai-codex', ACCOUNT)).rejects.toMatchObject({ status: 501 });
  expect(calls.map((c) => c.url)).toEqual([`${ROOT}/accounts`, `${ROOT}/accounts/${ACCOUNT}/limits`]);
});

it('pins a chosen account with the session model', async () => {
  answerWith(200, { model: { provider: 'openai-codex', model: 'gpt-5', account: ACCOUNT } });
  const pref = await new GatewayClient(CONN).setSessionModel('s1', 'openai-codex', 'gpt-5', ACCOUNT);
  expect(pref?.account).toBe(ACCOUNT);
  expect(calls[0].body).toEqual({ provider: 'openai-codex', model: 'gpt-5', account: ACCOUNT });
});

it('clears the pin for Auto and keeps the account of a pin another client wrote', async () => {
  answerWith(200, { model: null });
  const client = new GatewayClient(CONN);
  expect(await client.clearSessionModel('s1')).toBeNull();
  expect(calls[0]).toMatchObject({ method: 'PATCH', body: { provider: null, model: null } });
  const pref = client.noteSessionModel('s1', { provider: 'openai-codex', model: 'gpt-5', account: ACCOUNT });
  expect(pref).toEqual({ provider: 'openai-codex', model: 'gpt-5', account: ACCOUNT });
  expect(client.cachedSessionModel('s1')).toEqual(pref);
});
