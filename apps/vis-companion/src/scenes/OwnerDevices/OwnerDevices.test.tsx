// @vitest-environment jsdom
declare const jsdom: { reconfigure(options: { url: string }): void };
import '@testing-library/jest-dom/vitest';
import { act, cleanup, fireEvent, render, screen } from '@testing-library/react';
import { afterEach, beforeEach, expect, it, vi } from 'vitest';
import { OwnerDevices } from './OwnerDevices';
import type { Device, DeviceRequest } from '@/lib/identity-devices';

const desktop = 'a'.repeat(64);
const phone = 'b'.repeat(64);
const address = 'https://gateway.example';
const pages = [{ address, link: `${address}/#/identity?device=${'cd'.repeat(32)}`, modules: Array.from({ length: 441 }, () => true) }];
const shown: DeviceRequest = { request: 'r1', number: '042137', document: '{}', client: phone, surface: 'browser' };
const pairing = `vis-remote:${desktop}:${phone}:${'cd'.repeat(32)}`;
const devices: Device[] = [
  { client: desktop, isCurrent: true, surface: 'browser' },
  { client: phone, isCurrent: false, surface: 'browser' },
];

function access(changes: object = {}) {
  return {
    canDecide: vi.fn(async () => true),
    offer: vi.fn(async () => pages),
    offerNative: vi.fn(async () => pairing),
    review: vi.fn(async (): Promise<DeviceRequest | null> => shown),
    approve: vi.fn(async () => {}),
    list: vi.fn(async () => ({ devices, canOfferNative: false })),
    remove: vi.fn(async () => {}),
    ...changes,
  };
}
const show = (value: ReturnType<typeof access>) => render(<OwnerDevices access={value} onBack={vi.fn()} />);
const pass = (ms: number) => act(async () => { await vi.advanceTimersByTimeAsync(ms); });
const press = (name: string) => act(async () => { fireEvent.click(screen.getByRole('button', { name })); });

beforeEach(() => { vi.useFakeTimers(); });
afterEach(() => { cleanup(); vi.unstubAllGlobals(); vi.useRealTimers(); });

it('approves the device only after the owner saw its number', async () => {
  const value = access();
  value.review.mockResolvedValueOnce(null);
  show(value);
  await pass(0);
  expect(screen.queryByRole('button', { name: 'Add CLI device' })).toBeNull();
  await press('Add my device');
  expect(screen.getByRole('img', { name: 'Device QR code' })).toBeVisible();
  await pass(2_000);
  expect(screen.queryByLabelText('Number')).toBeNull();
  await pass(2_000);
  expect(screen.getByLabelText('Number')).toHaveTextContent('042137');
  expect(value.approve).not.toHaveBeenCalled();
  await press('Approve device');
  expect(value.approve).toHaveBeenCalledWith(shown, 'browser');
  expect(screen.getByText('Device added')).toBeVisible();
  expect(value.list).toHaveBeenCalledTimes(2);
});

it.each([
  ['http://127.0.0.1:7891', '127.0.0.1:7891'],
  ['http://[::1]:7891', '[::1]:7891'],
  ['https://Office.Example:443/#/identity', 'https://office.example'],
  ['https://office.example:8443/path?ignored', 'https://office.example:8443'],
  ['https://[::1]:8443', 'https://[::1]:8443'],
  ['https://127.0.0.1:7891', 'https://127.0.0.1:7891'],
])('copies the exact CLI pairing line for %s and labels its approval', async (url, host) => {
  jsdom.reconfigure({ url });
  const writeText = vi.fn(async () => {});
  vi.stubGlobal('navigator', { ...navigator, clipboard: { writeText } });
  const value = access();
  const native: DeviceRequest = { ...shown, surface: 'native' };
  value.list.mockResolvedValue({ devices, canOfferNative: true });
  value.review.mockResolvedValue(native);
  show(value);
  await pass(0);
  await press('Add CLI device');
  const line = `${host} ${pairing}`;
  await press('Copy CLI pairing code');
  expect(writeText).toHaveBeenCalledExactlyOnceWith(line);
  expect(screen.getByLabelText('CLI pairing code').textContent).toBe(line);
  expect(screen.queryByRole('img', { name: 'Device QR code' })).toBeNull();
  expect(value.offer).not.toHaveBeenCalled();
  expect(value.offerNative).toHaveBeenCalledOnce();
  await pass(2_000);
  expect(value.review).toHaveBeenCalledWith('native');
  expect(screen.getByLabelText('Number')).toHaveTextContent('042137');
  expect(screen.queryByRole('button', { name: 'Approve device' })).toBeNull();
  expect(value.approve).not.toHaveBeenCalled();
  value.list.mockResolvedValue({ devices: [{ ...devices[0] }, { ...devices[1], surface: 'native' }], canOfferNative: true });
  await press('Approve CLI device');
  expect(value.approve).toHaveBeenCalledWith(native, 'native');
  expect(screen.getByText('CLI device added')).toBeVisible();
  expect(screen.getByText('CLI device ·')).toBeVisible();
});

it.each(['http://localhost:7891', 'http://127.0.0.1', 'http://127.0.0.1:0', 'http://192.0.2.1:7891',
  'https://office.example:0', 'https://office.example.', 'https://bad_host.example', 'https://[::ffff:7f00:1]',
  'https://user@office.example', 'ftp://127.0.0.1:7891'])(
  'does not offer CLI pairing for %s', async (url) => {
    jsdom.reconfigure({ url });
    const value = access();
    value.list.mockResolvedValue({ devices, canOfferNative: true });
    show(value);
    await pass(0);
    await press('Add CLI device');
    expect(value.offerNative).not.toHaveBeenCalled();
    expect(screen.queryByRole('button', { name: 'Copy CLI pairing code' })).toBeNull();
  },
);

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
  const value = access();
  value.canDecide.mockResolvedValue(false);
  value.list.mockResolvedValue({ devices, canOfferNative: true });
  show(value);
  await pass(0);
  expect(screen.getByText(/in the browser where you claimed/)).toBeVisible();
  expect(screen.queryByRole('button', { name: 'Add my device' })).toBeNull();
  expect(screen.queryByRole('button', { name: 'Add CLI device' })).toBeNull();
  expect(screen.queryByRole('button', { name: /^Remove/ })).toBeNull();
});
