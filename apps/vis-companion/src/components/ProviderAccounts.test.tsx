// @vitest-environment jsdom
import { cleanup, fireEvent, render, screen, waitFor } from '@testing-library/react';
import { afterEach, expect, it, vi } from 'vitest';
import fixture from '../../../../contract/fixtures/provider-accounts.json';
import { GatewayError } from '../lib/gateway';
import type { RouterProvider } from '../lib/types';
import type { ProviderAccount } from '../lib/wire.generated';
import { limitRow, providerReport } from '../test-wire';
import { ProviderAccounts } from './ProviderAccounts';

afterEach(cleanup);

const row = { ...fixture.row, label: 'Codex', models: [], is_managed: false, is_default: false,
  default_model: null, is_fallback: false, fallback_model: null } as unknown as RouterProvider;
const [work, personal] = row.accounts as ProviderAccount[];
const notYet = () => Promise.reject(new GatewayError(501, 'Not Implemented'));

function view(props: Partial<Parameters<typeof ProviderAccounts>[0]> = {}) {
  const handlers = {
    onAdd: vi.fn(async (_label: string) => {}),
    onSignIn: vi.fn(async (_account: ProviderAccount) => {}),
    onSignOut: vi.fn(async (_account: ProviderAccount) => {}),
    onLimits: vi.fn(async (_account: ProviderAccount) => providerReport()),
    ...props,
  };
  render(<ProviderAccounts provider={row} now={0} {...handlers} />);
  return handlers;
}

it('lists each account with its label, primary mark and status', () => {
  view();
  const list = screen.getByRole('list', { name: 'Codex accounts' });
  const items = list.querySelectorAll(':scope > li');
  expect(items).toHaveLength(2);
  expect(items[0]).toHaveTextContent('work');
  expect(items[0]).toHaveTextContent('Primary');
  expect(items[0]).toHaveTextContent('acct_work');
  expect(items[0]).toHaveTextContent('Signed in');
  expect(items[1]).toHaveTextContent('private');
  expect(items[1]).not.toHaveTextContent('Primary');
  expect(items[1]).toHaveTextContent('Signed out');
});

it('signs in and out of the account the person chose, never another', async () => {
  const handlers = view();
  fireEvent.click(screen.getByRole('button', { name: 'Sign in to private' }));
  fireEvent.click(screen.getByRole('button', { name: 'Sign out of work' }));
  await waitFor(() => expect(handlers.onSignOut).toHaveBeenCalledTimes(1));
  expect(handlers.onSignIn).toHaveBeenCalledWith(personal);
  expect(handlers.onSignOut).toHaveBeenCalledWith(work);
});

it('reads and shows the limits of one account', async () => {
  const handlers = view({
    onLimits: vi.fn(async () => providerReport({
      limits: [limitRow({ id: 'w', presentation: { rank: 1, label: 'Weekly', value: '40% left', summary_text: '', is_exhausted: false, percent_left: 40 } })],
    })),
  });
  fireEvent.click(screen.getByRole('button', { name: 'Limits of work' }));
  expect(await screen.findByText('Weekly')).toBeVisible();
  expect(screen.getByRole('meter', { name: 'Weekly left' })).toHaveAttribute('aria-valuenow', '40');
  expect(handlers.onLimits).toHaveBeenCalledWith(work);
});

it('adds an account with a label and refuses a label with / or @', async () => {
  const handlers = view();
  fireEvent.click(screen.getByRole('button', { name: 'Add account' }));
  const input = screen.getByRole('textbox', { name: 'Account label' });
  fireEvent.change(input, { target: { value: 'a@b' } });
  expect(screen.getByRole('button', { name: 'Add' })).toBeDisabled();
  fireEvent.change(input, { target: { value: ' home ' } });
  fireEvent.click(screen.getByRole('button', { name: 'Add' }));
  await waitFor(() => expect(handlers.onAdd).toHaveBeenCalledWith('home'));
});

it('says not available yet when the gateway answers 501, and keeps working', async () => {
  view({ onAdd: notYet, onLimits: notYet, onSignOut: notYet });
  fireEvent.click(screen.getByRole('button', { name: 'Add account' }));
  fireEvent.change(screen.getByRole('textbox', { name: 'Account label' }), { target: { value: 'home' } });
  fireEvent.click(screen.getByRole('button', { name: 'Add' }));
  expect(await screen.findByText('Accounts are not available yet on this gateway.')).toBeVisible();
  fireEvent.click(screen.getByRole('button', { name: 'Limits of work' }));
  await waitFor(() =>
    expect(screen.getAllByText('Accounts are not available yet on this gateway.')).toHaveLength(2),
  );
  expect(screen.getByRole('button', { name: 'Sign in to private' })).toBeEnabled();
});

it('offers only Add account for a gateway that lists no accounts', () => {
  render(
    <ProviderAccounts provider={{ ...row, accounts: undefined }} now={0}
      onAdd={vi.fn()} onSignIn={vi.fn()} onSignOut={vi.fn()} onLimits={vi.fn()} />,
  );
  expect(screen.queryByRole('list', { name: 'Codex accounts' })).toBeNull();
  expect(screen.getByRole('button', { name: 'Add account' })).toBeVisible();
});
