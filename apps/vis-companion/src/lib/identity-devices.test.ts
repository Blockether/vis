import { afterEach, beforeEach, expect, it, vi } from 'vitest';

const join = vi.hoisted(() => ({ signDeviceApproval: vi.fn(), signDeviceRemoval: vi.fn() }));
vi.mock('./browser-join', () => join);
import { pinGateway, Refused } from './identity-client';
import { ownerDevices } from './identity-devices';

const module = {} as WebAssembly.Module;
const client = 'ab'.repeat(32);
const shown = { request: 'cd'.repeat(32), number: '012345', document: 'document', client, surface: 'browser' as const };
const call = vi.fn<(operation: string, body: object) => Promise<unknown>>();

beforeEach(() => {
  localStorage.clear();
  pinGateway(new Uint8Array(32).fill(5), 'owner');
  join.signDeviceApproval.mockResolvedValue(new TextEncoder().encode('approval'));
  join.signDeviceRemoval.mockResolvedValue(new TextEncoder().encode('removal'));
});
afterEach(() => { vi.clearAllMocks(); call.mockReset(); });

it('waits without an error until a device asks', async () => {
  const review = () => ownerDevices(call, module).review('browser');
  call.mockRejectedValueOnce(new Refused());
  expect(await review()).toBeNull();
  call.mockRejectedValueOnce(new Error('offline'));
  await expect(review()).rejects.toThrow('offline');
  call.mockResolvedValueOnce(shown);
  expect(await review()).toEqual(shown);
  call.mockResolvedValueOnce({ ...shown, number: '12' });
  await expect(review()).rejects.toThrow('Invalid reply');
});

it('signs the compared request and the exact device to end', async () => {
  const gatewayId = new Uint8Array(32).fill(5);
  const id = new Uint8Array(32).fill(0xab);
  call.mockResolvedValueOnce({ approved: true });
  await ownerDevices(call, module).approve(shown, 'browser');
  expect(join.signDeviceApproval).toHaveBeenCalledExactlyOnceWith(module, { gatewayId, gatewayEpoch: 0 }, 'document', id, 'browser');
  expect(call).toHaveBeenLastCalledWith('device/approve', { request: shown.request, proof: 'approval' });
  call.mockResolvedValueOnce({ removed: true });
  await ownerDevices(call, module).remove(client);
  expect(join.signDeviceRemoval).toHaveBeenCalledExactlyOnceWith(module, gatewayId, id);
  expect(call).toHaveBeenLastCalledWith('device/remove', { client, proof: 'removal' });
});

it('requests a separate Native CLI offer without converting it to a browser link', async () => {
  const pin = '05'.repeat(32);
  const pairing = `vis-remote:${pin}:${'ab'.repeat(32)}:${'cd'.repeat(32)}`;
  call.mockResolvedValueOnce({ pairing });
  expect(await ownerDevices(call, module).offerNative()).toBe(pairing);
  expect(call).toHaveBeenLastCalledWith('device/offer', { native: true });
  call.mockResolvedValueOnce({ pages: [] });
  await expect(ownerDevices(call, module).offerNative()).rejects.toThrow('Invalid reply');
});

it('never polls or signs a browser request as a CLI approval', async () => {
  const access = ownerDevices(call, module);
  call.mockResolvedValueOnce(shown);
  await expect(access.review('native')).rejects.toThrow('Invalid reply');
  await expect(access.approve(shown, 'native')).rejects.toThrow('Wrong device surface');
  expect(join.signDeviceApproval).not.toHaveBeenCalled();
  expect(call).not.toHaveBeenCalledWith('device/approve', expect.anything());
  const native = { ...shown, surface: 'native' as const };
  call.mockResolvedValueOnce(native);
  expect(await access.review('native')).toEqual(native);
  call.mockResolvedValueOnce({ approved: true });
  await access.approve(native, 'native');
  expect(join.signDeviceApproval).toHaveBeenCalledExactlyOnceWith(module, { gatewayId: new Uint8Array(32).fill(5), gatewayEpoch: 0 },
    native.document, new Uint8Array(32).fill(0xab), 'native');
});

it('sends nothing when the key of the person is not here', async () => {
  join.signDeviceApproval.mockRejectedValueOnce(new Error('Missing local person'));
  await expect(ownerDevices(call, module).approve(shown, 'browser')).rejects.toThrow('Missing local person');
  expect(call).not.toHaveBeenCalled();
});
