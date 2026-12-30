// @vitest-environment jsdom
import '@testing-library/jest-dom/vitest';
import { act, cleanup, fireEvent, render, screen } from '@testing-library/react';
import { afterEach, beforeEach, expect, it, vi } from 'vitest';
import { OwnerDevices } from './OwnerDevices';

const desktop = 'a'.repeat(64);
const phone = 'b'.repeat(64);
const address = 'https://gateway.example';
const pages = [{ address, link: `${address}/#/identity?device=${'cd'.repeat(32)}`, modules: Array.from({ length: 441 }, () => true) }];
const shown = { request: 'r1', number: '042137', document: '{}', client: phone };

function access(changes: object = {}) {
  return {
    canDecide: vi.fn(async () => true),
    offer: vi.fn(async () => pages),
    review: vi.fn(async (): Promise<typeof shown | null> => shown),
    approve: vi.fn(async () => {}),
    list: vi.fn(async () => [{ client: desktop, isCurrent: true }, { client: phone, isCurrent: false }]),
    remove: vi.fn(async () => {}),
    ...changes,
  };
}
const show = (value: ReturnType<typeof access>) => render(<OwnerDevices access={value} onBack={vi.fn()} />);
const pass = (ms: number) => act(async () => { await vi.advanceTimersByTimeAsync(ms); });
const press = (name: string) => act(async () => { fireEvent.click(screen.getByRole('button', { name })); });

beforeEach(() => { vi.useFakeTimers(); });
afterEach(() => { cleanup(); vi.useRealTimers(); });

it('approves the device only after the owner saw its number', async () => {
  const value = access();
  value.review.mockResolvedValueOnce(null);
  show(value);
  await pass(0);
  await press('Add my device');
  expect(screen.getByRole('img', { name: 'Device QR code' })).toBeVisible();
  await pass(2_000);
  expect(screen.queryByLabelText('Number')).toBeNull();
  await pass(2_000);
  expect(screen.getByLabelText('Number')).toHaveTextContent('042137');
  expect(value.approve).not.toHaveBeenCalled();
  await press('Approve device');
  expect(value.approve).toHaveBeenCalledWith(shown);
  expect(screen.getByText('Device added')).toBeVisible();
  expect(value.list).toHaveBeenCalledTimes(2);
});

it('offers no late approval', async () => {
  const value = access();
  show(value);
  await pass(0);
  await press('Add my device');
  await pass(2_000);
  await pass(60_000);
  expect(screen.queryByRole('button', { name: 'Approve device' })).toBeNull();
  expect(screen.getByText('The time is over. Make a new code.')).toBeVisible();
});

it('shows no code whose link opens another address', async () => {
  const value = access({ offer: vi.fn(async () => [{ ...pages[0], address: 'https://other.example' }]) });
  show(value);
  await pass(0);
  await press('Add my device');
  expect(screen.queryByRole('img', { name: 'Device QR code' })).toBeNull();
  expect(screen.getByText(/Could not confirm the device/)).toBeVisible();
});

it('removes another device after a second click and never this one', async () => {
  const value = access();
  show(value);
  await pass(0);
  expect(screen.queryByRole('button', { name: `Remove device ${desktop.slice(0, 8)}` })).toBeNull();
  await press(`Remove device ${phone.slice(0, 8)}`);
  expect(value.remove).not.toHaveBeenCalled();
  await press('Remove device');
  expect(value.remove).toHaveBeenCalledWith(phone);
});

it('only lists devices without the key of the person', async () => {
  show(access({ canDecide: vi.fn(async () => false) }));
  await pass(0);
  expect(screen.getByText(/in the browser where you claimed/)).toBeVisible();
  expect(screen.queryByRole('button', { name: 'Add my device' })).toBeNull();
  expect(screen.queryByRole('button', { name: /^Remove/ })).toBeNull();
});
