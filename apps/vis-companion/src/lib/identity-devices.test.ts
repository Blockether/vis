import { afterEach, beforeEach, expect, it, vi } from 'vitest';

const join = vi.hoisted(() => ({ signDeviceApproval: vi.fn(), signDeviceRemoval: vi.fn() }));
vi.mock('./browser-join', () => join);
import { pinGateway, Refused } from './identity-client';
import { ownerDevices } from './identity-devices';

const module = {} as WebAssembly.Module;
const client = 'ab'.repeat(32);
const shown = { request: 'cd'.repeat(32), number: '012345', document: 'document', client };
const call = vi.fn<(operation: string, body: object) => Promise<unknown>>();

beforeEach(() => {
  localStorage.clear();
  pinGateway(new Uint8Array(32).fill(5), 'owner');
  join.signDeviceApproval.mockResolvedValue(new TextEncoder().encode('approval'));
  join.signDeviceRemoval.mockResolvedValue(new TextEncoder().encode('removal'));
});
afterEach(() => { vi.clearAllMocks(); call.mockReset(); });

it('waits without an error until a device asks', async () => {
  call.mockRejectedValueOnce(new Refused());
  expect(await ownerDevices(call, module).review()).toBeNull();
  call.mockRejectedValueOnce(new Error('offline'));
  await expect(ownerDevices(call, module).review()).rejects.toThrow('offline');
  call.mockResolvedValueOnce(shown);
  expect(await ownerDevices(call, module).review()).toEqual(shown);
  call.mockResolvedValueOnce({ ...shown, number: '12' });
  await expect(ownerDevices(call, module).review()).rejects.toThrow('Invalid reply');
});

it('signs the compared request and the exact device to end', async () => {
  const gatewayId = new Uint8Array(32).fill(5);
  const id = new Uint8Array(32).fill(0xab);
  call.mockResolvedValueOnce({ approved: true });
  await ownerDevices(call, module).approve(shown);
  expect(join.signDeviceApproval).toHaveBeenCalledExactlyOnceWith(module, { gatewayId, gatewayEpoch: 0 }, 'document', id);
  expect(call).toHaveBeenLastCalledWith('device/approve', { request: shown.request, proof: 'approval' });
  call.mockResolvedValueOnce({ removed: true });
  await ownerDevices(call, module).remove(client);
  expect(join.signDeviceRemoval).toHaveBeenCalledExactlyOnceWith(module, gatewayId, id);
  expect(call).toHaveBeenLastCalledWith('device/remove', { client, proof: 'removal' });
});

it('sends nothing when the key of the person is not here', async () => {
  join.signDeviceApproval.mockRejectedValueOnce(new Error('Missing local person'));
  await expect(ownerDevices(call, module).approve(shown)).rejects.toThrow('Missing local person');
  expect(call).not.toHaveBeenCalled();
});
