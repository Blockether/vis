// @vitest-environment jsdom
import { cleanup, fireEvent, render, screen, waitFor } from '@testing-library/react';
import { afterEach, expect, it, vi } from 'vitest';
import fixture from '../../../../../contract/fixtures/provider-accounts.json';
import { GatewayClient, GatewayError } from '@/lib/gateway';
import type { AuthFlow, GatewayConn } from '@/lib/types';
import type { ProviderAccount } from '@/lib/wire.generated';
import { routerProvider } from '@/test-wire';
import { ProviderRows } from '@/components/ProviderAuth/ProviderAuth';
import { useProviderAuth } from '@/components/ProviderAuth/provider-auth';

afterEach(() => {
  cleanup();
  vi.restoreAllMocks();
  localStorage.clear();
});

const provider = routerProvider({
  id: fixture.row.id,
  accounts: fixture.row.accounts as ProviderAccount[],
  label: 'OpenAI Codex',
  models: ['gpt-5'],
  is_default: true,
  default_model: 'gpt-5',
  status: { is_authenticated: true, auth_state: 'verified' },
});
const [work, personal] = provider.accounts!;

function Rows({ client }: { client: GatewayClient }) {
  return <ProviderRows auth={useProviderAuth(client)} />;
}

function connected(id: string) {
  const client = new GatewayClient({ id, url: 'https://gw.example', token: 't' } as GatewayConn);
  vi.spyOn(client, 'router').mockResolvedValue([provider]);
  vi.spyOn(client, 'providerStatus').mockResolvedValue(provider.status!);
  vi.spyOn(client, 'providerLimits').mockResolvedValue(provider.limits!);
  return client;
}

async function openCodex(client: GatewayClient) {
  render(<Rows client={client} />);
  fireEvent.click(await screen.findByRole('button', { name: /^OpenAI Codex/i, expanded: false }));
  return screen.findByRole('list', { name: 'OpenAI Codex accounts' });
}

it('signs in to the chosen account through its own path', async () => {
  const client = connected('accounts-sign-in');
  const flow = { flow_id: 'f1', provider_id: 'openai-codex', kind: 'device', user_code: 'ABCD',
    verification_uri: 'https://auth.example/device', interval_ms: 60_000 } as unknown as AuthFlow;
  const start = vi.spyOn(client, 'startProviderAuth').mockResolvedValue(flow);
  vi.spyOn(client, 'pollProviderAuth').mockResolvedValue({ status: 'pending' });
  await openCodex(client);
  fireEvent.click(screen.getByRole('button', { name: `Sign in to ${personal.label}` }));
  await waitFor(() => expect(start).toHaveBeenCalledTimes(1));
  expect(start).toHaveBeenCalledWith('openai-codex', undefined, undefined, personal.account);
});

it('signs out of the chosen account and reads the fleet again', async () => {
  const client = connected('accounts-sign-out');
  const logout = vi.spyOn(client, 'logoutProviderAccount').mockResolvedValue({ status: 'logged-out' });
  await openCodex(client);
  const reads = vi.mocked(client.router).mock.calls.length;
  fireEvent.click(screen.getByRole('button', { name: `Sign out of ${work.label}` }));
  await waitFor(() => expect(logout).toHaveBeenCalledWith('openai-codex', work.account));
  await waitFor(() => expect(vi.mocked(client.router).mock.calls.length).toBeGreaterThan(reads));
});

it('shows why an account verb failed', async () => {
  const client = connected('accounts-refused');
  vi.spyOn(client, 'addProviderAccount').mockRejectedValue(new GatewayError(503, 'The sign-in service is busy.'));
  vi.spyOn(client, 'startProviderAuth').mockRejectedValue(new GatewayError(503, 'The sign-in service is busy.'));
  await openCodex(client);
  fireEvent.click(screen.getByRole('button', { name: 'Add account' }));
  fireEvent.change(screen.getByRole('textbox', { name: 'Account label' }), { target: { value: 'home' } });
  fireEvent.click(screen.getByRole('button', { name: 'Add' }));
  expect(await screen.findByText('The sign-in service is busy.')).toBeVisible();
  fireEvent.click(screen.getByRole('button', { name: `Sign in to ${personal.label}` }));
  await waitFor(() =>
    expect(screen.getAllByText('The sign-in service is busy.')).toHaveLength(2),
  );
});
