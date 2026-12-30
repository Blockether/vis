// @vitest-environment jsdom
import { act, cleanup, fireEvent, render, screen, waitFor } from '@testing-library/react';
import { afterEach, expect, it, vi } from 'vitest';
import { mockGateway, reply } from '@/test-gateway';
import { providerReport, routerProvider } from '@/test-wire';
import { GatewayClient } from '@/lib/gateway';
import type { GatewayConn } from '@/lib/types';
import type { ProviderResetOutcome } from '@/lib/wire.generated';
import { ProviderRows } from '@/components/ProviderAuth/ProviderAuth';
import { useProviderAuth, useProviderFleet } from '@/components/ProviderAuth/provider-auth';
import { ProviderLimitReset } from './ProviderLimitReset';

afterEach(() => {
  cleanup();
  localStorage.clear();
});
const credits = { status: 'ok' as const, account_id: 'account-1', available_count: 2 };

it('requires explicit confirmation, focuses Cancel, and never submits on Escape', () => {
  const consume = vi.fn();
  const closeSettings = vi.fn();
  render(
    <div onKeyDown={closeSettings}>
      <ProviderLimitReset credits={credits} onConsume={consume} />
    </div>,
  );
  fireEvent.click(screen.getByRole('button', { name: 'Reset limits…' }));
  expect(consume).not.toHaveBeenCalled();
  expect(document.activeElement).toBe(screen.getByRole('button', { name: 'Cancel' }));
  expect(screen.getByText(/Account: account-1/)).toBeVisible();
  expect(screen.getByText(/all devices and sessions/)).toBeVisible();
  fireEvent.keyDown(document.activeElement!, { key: 'Escape' });
  expect(screen.queryByRole('button', { name: 'Use 1 reset' })).toBeNull();
  expect(consume).not.toHaveBeenCalled();
  expect(closeSettings).not.toHaveBeenCalled();
  expect(screen.queryByRole('dialog', { name: 'Reset limits' })).toBeNull();
  expect(screen.getByRole('button', { name: 'Reset limits…' })).toHaveFocus();
});

it('distinguishes zero, missing, unsupported and loading without offering a new spend', () => {
  const base = { onConsume: vi.fn() };
  const view = render(
    <ProviderLimitReset {...base} credits={{ ...credits, available_count: 0 }} />,
  );
  expect(screen.getByText('0 resets available')).toBeVisible();
  expect(screen.getByRole('button', { name: 'Reset limits…' })).toBeDisabled();
  view.rerender(<ProviderLimitReset {...base} />);
  expect(
    screen.getByText('The gateway did not report reset availability. Check that it is up to date.'),
  ).toBeVisible();
  view.rerender(<ProviderLimitReset {...base} credits={{ status: 'error' }} />);
  expect(screen.getByText('Available resets could not be checked.')).toBeVisible();
  expect(screen.queryByRole('button', { name: 'Reset limits…' })).toBeNull();
  view.rerender(<ProviderLimitReset {...base} credits={{ status: 'unsupported' }} />);
  expect(screen.getByText(/not available for this account/)).toBeVisible();
  view.rerender(<ProviderLimitReset {...base} credits={credits} isChecking />);
  expect(screen.getByText('Checking available resets…')).toBeVisible();
  expect(screen.getByRole('button', { name: 'Reset limits…' })).toBeDisabled();
});

it.each<ProviderResetOutcome['outcome']>(['reset', 'nothing_to_reset', 'no_credit', 'already_redeemed'])(
  'reports %s and prevents double submission while pending',
  async (outcome) => {
    let finish!: (result: ProviderResetOutcome['outcome']) => void;
    const consume = vi.fn(
      () =>
        new Promise<ProviderResetOutcome['outcome']>((resolve) => {
          finish = resolve;
        }),
    );
    render(<ProviderLimitReset credits={credits} onConsume={consume} />);
    fireEvent.click(screen.getByRole('button', { name: 'Reset limits…' }));
    fireEvent.click(screen.getByRole('button', { name: 'Use 1 reset' }));
    fireEvent.click(screen.getByRole('button', { name: 'Checking result…' }));
    expect(consume).toHaveBeenCalledExactlyOnceWith('account-1');
    expect(screen.getByRole('button', { name: 'Cancel' })).toBeDisabled();
    fireEvent.keyDown(document.body, { key: 'Escape' });
    expect(screen.getByRole('dialog', { name: 'Reset limits' })).toBeVisible();
    await act(async () => finish(outcome));
    expect(screen.queryByRole('button', { name: 'Use 1 reset' })).toBeNull();
    expect(screen.getAllByRole('status')).toHaveLength(2);
    expect(screen.getByRole('dialog', { name: 'Reset limits' })).toBeVisible();
    expect(screen.getByRole('button', { name: 'Done' })).toHaveFocus();
    fireEvent.keyDown(document.body, { key: 'Escape' });
    expect(screen.queryByRole('dialog', { name: 'Reset limits' })).toBeNull();
    expect(screen.getByRole('button', { name: 'Reset limits…' })).toHaveFocus();
  },
);

it.each(['empty', 'unavailable'] as const)(
  'returns focus to the reset group when the refreshed trigger is %s',
  async (availability) => {
    const view = render(
      <ProviderLimitReset credits={credits} onConsume={vi.fn(async () => 'reset' as const)} />,
    );
    fireEvent.click(screen.getByRole('button', { name: 'Reset limits…' }));
    fireEvent.click(screen.getByRole('button', { name: 'Use 1 reset' }));
    await screen.findByText('Limits reset. Your task has not been resent.');
    view.rerender(
      <ProviderLimitReset
        credits={
          availability === 'empty' ? { ...credits, available_count: 0 } : { status: 'error' }
        }
        onConsume={vi.fn()}
      />,
    );
    fireEvent.click(screen.getByRole('button', { name: 'Done' }));
    expect(screen.queryByRole('dialog', { name: 'Reset limits' })).toBeNull();
    expect(screen.getByRole('group', { name: 'Codex limit resets' })).toHaveFocus();
  },
);

it('refuses an account switch after confirmation opened', () => {
  const consume = vi.fn();
  const props = { onConsume: consume };
  const view = render(<ProviderLimitReset {...props} credits={credits} />);
  fireEvent.click(screen.getByRole('button', { name: 'Reset limits…' }));
  view.rerender(
    <ProviderLimitReset {...props} credits={{ ...credits, account_id: 'account-2' }} />,
  );
  expect(screen.getByRole('button', { name: 'Use 1 reset' })).toBeDisabled();
  expect(screen.getByRole('alert').textContent).toContain('account changed');
  expect(consume).not.toHaveBeenCalled();
});

function ConnectedRows({ client }: { client: GatewayClient }) {
  return <ProviderRows auth={useProviderAuth(client)} />;
}

// Regression: a gateway started before reset support returned limits but no
// reset_credits. Refresh belongs to the provider's swipe actions, not the reset panel.
it('refreshes missing reset data from the row action without consuming a reset', async () => {
  const client = new GatewayClient({
    id: 'reset-refresh',
    url: 'https://gateway.example.com',
    token: 'test',
  } as GatewayConn);
  const provider = routerProvider({
    id: 'openai-codex',
    label: 'OpenAI Codex',
    models: ['gpt-5'],
    is_managed: false,
    is_default: true,
    default_model: 'gpt-5',
    is_fallback: false,
    fallback_model: null,
    status: { is_authenticated: true, auth_state: 'verified' },
    limits: providerReport(),
  });
  vi.spyOn(client, 'router').mockResolvedValue([provider]);
  vi.spyOn(client, 'providerStatus').mockResolvedValue(provider.status);
  const read = vi.spyOn(client, 'providerLimits').mockResolvedValue(provider.limits);
  const consume = vi.spyOn(client, 'consumeProviderResetCredit');
  render(<ConnectedRows client={client} />);
  fireEvent.click(await screen.findByRole('button', { name: /^OpenAI Codex/i, expanded: false }));
  await screen.findByText(
    'The gateway did not report reset availability. Check that it is up to date.',
  );
  expect(screen.queryByRole('button', { name: 'Refresh limits' })).toBeNull();
  read.mockResolvedValue(providerReport({ reset_credits: { ...credits, available_count: 3 } }));
  fireEvent.click(screen.getByRole('button', { name: 'Refresh' }));
  await screen.findByText('3 resets available');
  expect(read).toHaveBeenCalledTimes(2);
  expect(consume).not.toHaveBeenCalled();
  expect(screen.getByRole('button', { name: /^OpenAI Codex/i, expanded: true })).toBeVisible();
});

it('crosses the real rows, hook and HTTP client; refreshes quotas and retries a lost response after reopening', async () => {
  let count = 1;
  let failRefresh = false;
  const provider = routerProvider({
    id: 'openai-codex',
    label: 'OpenAI Codex',
    models: ['gpt-5'],
    is_managed: false,
    is_default: true,
    default_model: 'gpt-5',
    is_fallback: false,
    fallback_model: null,
    status: { is_authenticated: true, auth_state: 'verified' },
  });
  const limits = () => ({
    status: 'ok',
    dynamic: {
      reset_credits: { ...credits, available_count: count },
      limits: [{ label: 'Weekly', used_percent: 100 }],
    },
  });
  const gateway = mockGateway({
    consumeProviderResetCredit: () => {
      count = 0;
      return gateway.to('consumeProviderResetCredit').length === 1
        ? reply(502, { error: 'reset-unconfirmed' })
        : { outcome: 'already_redeemed' };
    },
    router: () => ({ providers: [{ ...provider, limits: limits() }] }),
    providerStatus: { status: provider.status },
    providerLimits: () => reply(failRefresh ? 503 : 200, { report: limits() }),
  });
  const client = new GatewayClient({
    id: 'ui-reset',
    url: 'https://gateway.example.com',
    token: 'test',
  } as GatewayConn);
  const first = render(<ConnectedRows client={client} />);
  fireEvent.click(await screen.findByRole('button', { name: /^OpenAI Codex/i, expanded: false }));
  await waitFor(() => expect(screen.getByRole('button', { name: 'Reset limits…' })).toBeEnabled());
  fireEvent.click(screen.getByRole('button', { name: 'Reset limits…' }));
  fireEvent.click(screen.getByRole('button', { name: 'Use 1 reset' }));
  await screen.findByText(/Reset could not be confirmed/);
  expect(screen.getByText('0 resets available')).toBeVisible();
  first.unmount();
  render(<ConnectedRows client={client} />);
  fireEvent.click(await screen.findByRole('button', { name: /^OpenAI Codex/i, expanded: false }));
  await waitFor(() =>
    expect(screen.getByRole('button', { name: 'Check reset result…' })).toBeEnabled(),
  );
  fireEvent.click(screen.getByRole('button', { name: 'Check reset result…' }));
  failRefresh = true;
  fireEvent.click(screen.getByRole('button', { name: 'Retry same request' }));
  await screen.findByText(/already processed/);
  expect(screen.getByText('Available resets could not be checked.')).toBeVisible();
  const posts = gateway.to('consumeProviderResetCredit');
  expect(posts).toHaveLength(2);
  expect(posts[0]?.body).toMatchObject({ account_id: 'account-1' });
  expect(posts[0]?.body).toEqual(posts[1]?.body);
  expect(gateway.to('providerLimits').length).toBeGreaterThanOrEqual(4);
  expect(client.hasPendingProviderReset('openai-codex', 'account-1')).toBe(false);
});

it.each([false, true])(
  'updates mounted limits views after reset even if status fails: %s',
  async (failStatus) => {
    let used = 100;
    const provider = routerProvider({
      id: 'openai-codex',
      label: 'OpenAI Codex',
      models: ['gpt-5'],
      is_managed: false,
      is_default: true,
      default_model: 'gpt-5',
      is_fallback: false,
      fallback_model: null,
      status: { is_authenticated: true, auth_state: 'verified' },
    });
    // The current gateway shape of the provider limits.
    const limits = () => ({
      status: 'ok',
      dynamic: {
        reset_credits: { ...credits, available_count: used ? 2 : 1 },
        quota_mark: used ? '0%' : '100%',
        limits: [{
          label: 'Weekly', kind: 'rate', used, limit: 100,
          remaining: used ? 0 : 100,
          presentation: {
            rank: 0,
            label: 'Weekly',
            value: used ? '0% left' : '100% left',
            summary_text: used ? 'Weekly 0% left' : 'Weekly 100% left',
            percent_left: used ? 0 : 100,
            is_exhausted: used === 100,
          },
        }],
      },
    });
    mockGateway({
      consumeProviderResetCredit: () => {
        used = 0;
        return { outcome: 'reset' };
      },
      router: () => ({ providers: [{ ...provider, limits: limits() }] }),
      providerStatus: () => reply(failStatus && used === 0 ? 503 : 200, { status: provider.status }),
      providerLimits: () => ({ report: limits() }),
    });
    const connection = {
      id: 'reset-live',
      url: `https://reset-live-${failStatus}.example.com`,
      token: 'test',
    } as GatewayConn;
    const client = new GatewayClient(connection);
    const otherClient = new GatewayClient(connection);
    function OtherLimits() {
      const { providers } = useProviderFleet(otherClient);
      return (
        <output data-testid="other-quota">
          {providers?.[0]?.limits?.dynamic?.limits?.[0]?.used}
        </output>
      );
    }
    render(
      <>
        <ConnectedRows client={client} />
        <OtherLimits />
      </>,
    );
    await waitFor(() => expect(screen.getByTestId('other-quota')).toHaveTextContent('100'));
    fireEvent.click(await screen.findByRole('button', { name: /^OpenAI Codex/i, expanded: false }));
    await waitFor(() =>
      expect(screen.getByRole('button', { name: 'Reset limits…' })).toBeEnabled(),
    );
    fireEvent.click(screen.getByRole('button', { name: 'Reset limits…' }));
    fireEvent.click(screen.getByRole('button', { name: 'Use 1 reset' }));
    await screen.findByText('Limits reset. Your task has not been resent.');
    await waitFor(() => expect(screen.getByTestId('other-quota')).toHaveTextContent(/^0$/));
    await waitFor(() =>
      expect(screen.getByRole('meter', { name: 'Weekly left' })).toHaveAttribute('aria-valuenow', '100'),
    );
  },
);
