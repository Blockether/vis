// Account routes of the gateway client. A client names an account only where the
// person chose one, and never retries on another account.
import { expect, it, vi } from 'vitest';
import { mockGateway, reply } from '../test-gateway';
import { GatewayClient, GatewayError } from './gateway';
import type { GatewayConn } from './types';

// `gateway.ts` arms its request timeouts on `window`, which the node environment lacks.
vi.hoisted(() => { (globalThis as { window?: unknown }).window ??= globalThis; });

const CONN: GatewayConn = { id: 'gw', url: 'http://gw.example:7777', token: 't' };
const ACCOUNT = '9b8a7c6d-5e4f-4a3b-8c2d-1e0f9a8b7c6d';
const PROVIDER = { 'provider-id': 'openai-codex' };
const flow = { status: 'pending', flow_id: 'f1', provider_id: 'openai-codex', kind: 'device' };

it('adds an account with its label and returns it', async () => {
  const gateway = mockGateway({
    addProviderAccount: { account: ACCOUNT, label: 'private', provider_account: null, is_primary: false, status: { auth_state: 'signed_out' } },
  });
  const added = await new GatewayClient(CONN).addProviderAccount('openai-codex', 'private');
  expect(added.account).toBe(ACCOUNT);
  expect(gateway.calls).toMatchObject([{ route: 'addProviderAccount', params: PROVIDER, body: { label: 'private' } }]);
});

it('sends every sign-in step of a chosen account to its account route', async () => {
  const gateway = mockGateway({
    startAccountAuth: flow, pollAccountAuth: flow, completeAccountAuth: flow, cancelAccountAuth: flow, logoutProviderAccount: flow,
  });
  const client = new GatewayClient(CONN);
  await client.startProviderAuth('openai-codex', undefined, undefined, ACCOUNT);
  await client.pollProviderAuth('openai-codex', 'f1', ACCOUNT);
  await client.completeProviderAuth('openai-codex', 'f1', 'http://cb', ACCOUNT);
  await client.submitProviderKey('openai-codex', 'f1', 'k', {}, ACCOUNT);
  await client.cancelProviderAuth('openai-codex', 'f1', ACCOUNT);
  await client.logoutProviderAccount('openai-codex', ACCOUNT);
  expect(gateway.calls.map((call) => call.route)).toEqual([
    'startAccountAuth', 'pollAccountAuth', 'completeAccountAuth', 'completeAccountAuth', 'cancelAccountAuth', 'logoutProviderAccount',
  ]);
  for (const call of gateway.calls) expect(call.params).toEqual({ ...PROVIDER, 'account-id': ACCOUNT });
});

it('keeps the primary route when no account is named', async () => {
  const gateway = mockGateway({ startProviderAuth: flow });
  await new GatewayClient(CONN).startProviderAuth('openai-codex');
  expect(gateway.calls).toMatchObject([{ route: 'startProviderAuth', params: PROVIDER }]);
});

it('reads the limits of one account without touching the provider row', async () => {
  const gateway = mockGateway({ providerAccountLimits: { report: { dynamic: { limits: [{ label: '5h', remaining: 3 }] } } } });
  const report = await new GatewayClient(CONN).providerAccountLimits('openai-codex', ACCOUNT);
  expect(report.dynamic?.limits?.[0].label).toBe('5h');
  expect(gateway.calls).toMatchObject([{ route: 'providerAccountLimits', params: { ...PROVIDER, 'account-id': ACCOUNT } }]);
});

it('reports a 501 once, as a GatewayError, and asks no other account', async () => {
  const refused = reply(501, { error: { type: 'not-implemented', message: 'Not Implemented' } });
  const gateway = mockGateway({ addProviderAccount: refused, providerAccountLimits: refused });
  const client = new GatewayClient(CONN);
  await expect(client.addProviderAccount('openai-codex', 'private')).rejects.toBeInstanceOf(GatewayError);
  await expect(client.providerAccountLimits('openai-codex', ACCOUNT)).rejects.toMatchObject({ status: 501 });
  expect(gateway.calls.map((call) => call.route)).toEqual(['addProviderAccount', 'providerAccountLimits']);
});

it('pins a chosen account with the session model', async () => {
  const gateway = mockGateway({ setSessionModel: { model: { provider: 'openai-codex', model: 'gpt-5', account: ACCOUNT } } });
  const pref = await new GatewayClient(CONN).setSessionModel('s1', 'openai-codex', 'gpt-5', ACCOUNT);
  expect(pref?.account).toBe(ACCOUNT);
  expect(gateway.calls[0]?.body).toEqual({ provider: 'openai-codex', model: 'gpt-5', account: ACCOUNT });
});

it('clears the pin for Auto and keeps the account of a pin another client wrote', async () => {
  const gateway = mockGateway({ setSessionModel: { model: null } });
  const client = new GatewayClient(CONN);
  expect(await client.clearSessionModel('s1')).toBeNull();
  expect(gateway.calls[0]).toMatchObject({ route: 'setSessionModel', body: { provider: null, model: null } });
  const pref = client.noteSessionModel('s1', { provider: 'openai-codex', model: 'gpt-5', account: ACCOUNT });
  expect(pref).toEqual({ provider: 'openai-codex', model: 'gpt-5', account: ACCOUNT });
  expect(client.cachedSessionModel('s1')).toEqual(pref);
});
