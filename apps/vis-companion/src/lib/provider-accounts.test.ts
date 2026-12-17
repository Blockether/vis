// @vitest-environment jsdom
import { expect, it } from 'vitest';
import fixture from '../../../../contract/fixtures/provider-accounts.json';
import { GatewayError } from './gateway';
import type { RouterProvider } from './types';
import {
  ACCOUNTS_NOT_AVAILABLE,
  accountErrorText,
  formatPin,
  isNotAvailableYet,
  parsePin,
  pinText,
  pinnableAccounts,
  providerAccounts,
  routeText,
} from './provider-accounts';

it.each(fixture.pins)('parses pin text $text as the contract says', ({ text, pin }) => {
  expect(parsePin(text)).toEqual(pin);
  if (pin) expect(formatPin(pin)).toBe(text);
});

it('reads the accounts of the contract row, primary first', () => {
  const row = { ...fixture.row, label: 'Codex' } as unknown as RouterProvider;
  const accounts = providerAccounts({ ...row, accounts: [...row.accounts!].reverse() });
  expect(accounts.map((a) => a.label)).toEqual(['work', 'private']);
  expect(accounts[1].limits).toBeUndefined();
});

it('shows a session pin with the label of its account', () => {
  const rows = [fixture.row as unknown as RouterProvider];
  const work = fixture.row.accounts[0].account;
  expect(pinText({ provider: 'openai-codex', model: 'gpt-5' }, rows)).toBe('openai-codex/gpt-5');
  expect(pinText({ provider: 'openai-codex', model: 'gpt-5', account: work }, rows)).toBe(
    'openai-codex@work/gpt-5',
  );
  expect(pinText({ provider: 'openai-codex', model: 'gpt-5', account: 'gone' }, rows)).toBe(
    'openai-codex@gone/gpt-5',
  );
  expect(pinText({}, rows)).toBeNull();
});

it('offers a pin per signed-in account only when a provider has several', () => {
  const row = fixture.row as unknown as RouterProvider;
  expect(pinnableAccounts(row).map((a) => a.label)).toEqual(['work']);
  const both = { ...row, accounts: row.accounts!.map((a) => ({ ...a, status: { ...a.status, is_authenticated: true } })) };
  expect(pinnableAccounts(both).map((a) => a.label)).toEqual(['work', 'private']);
  expect(pinnableAccounts({ ...row, accounts: [row.accounts![0]] })).toEqual([]);
});

it('names the account a session runs on, the primary when the route names none', () => {
  const rows = [fixture.row as unknown as RouterProvider];
  const route = { provider: 'openai-codex', model: 'gpt-5' };
  expect(routeText(route, rows)).toBe('openai-codex@work/gpt-5');
  expect(routeText({ ...route, account: fixture.row.accounts[1].account }, rows)).toBe('openai-codex@private/gpt-5');
  expect(routeText({ provider: 'other', model: 'm' }, rows)).toBe('other/m');
  expect(routeText(null, rows)).toBeNull();
});

it('names a 501 as not available yet and keeps other errors', () => {
  expect(isNotAvailableYet(new GatewayError(501, 'Not Implemented'))).toBe(true);
  expect(accountErrorText(new GatewayError(501, 'Not Implemented'))).toBe(ACCOUNTS_NOT_AVAILABLE);
  expect(isNotAvailableYet(new GatewayError(404, 'unknown account'))).toBe(false);
  expect(accountErrorText(new GatewayError(404, 'unknown account'))).toBe('unknown account');
});
