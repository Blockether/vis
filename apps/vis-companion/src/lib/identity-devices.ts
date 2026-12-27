// The devices of the owner. Only the browser with the key of the person can add or end
// one. The gateway checks every proof again.
import { hasLocalPerson, signDeviceApproval, signDeviceRemoval } from './browser-join';
import { EPOCH, fromHex, pinnedGateway, Refused, type Call } from './identity-client';
import { codePages, key, list, record, text } from './identity-people';

export type Device = { client: string; isCurrent: boolean };
export type DeviceRequest = { request: string; number: string; document: string; client: string };

export function ownerDevices(call: Call, module: WebAssembly.Module) {
  const gateway = () => {
    const pin = pinnedGateway();
    if (!pin) throw new Error('This browser has not joined a gateway');
    return pin;
  };
  const decode = (proof: Uint8Array) => new TextDecoder('utf-8', { fatal: true }).decode(proof);
  return {
    /** Without the key of the person this browser only reads the list. */
    canDecide: () => hasLocalPerson(module),
    /** A new code ends the last one. */
    async offer() {
      return codePages(record(await call('device/offer', { page: location.origin })).pages);
    },
    /** The request of the new device, or null while none waits. */
    async review(): Promise<DeviceRequest | null> {
      const reply = await call('device/review', {}).catch((error: unknown) => {
        if (error instanceof Refused) return null;
        throw error;
      });
      if (reply === null) return null;
      const { request, number, document, client } = record(reply);
      if (typeof number !== 'string' || !/^\d{6}$/.test(number)) throw new Error('Invalid reply');
      return { request: key(request), number, document: text(document), client: key(client) };
    },
    /** The key of the person signs exactly the request that the owner compared. */
    async approve(shown: DeviceRequest): Promise<void> {
      const channel = { gatewayId: gateway(), gatewayEpoch: EPOCH };
      const proof = await signDeviceApproval(module, channel, shown.document, fromHex(shown.client));
      const reply = record(await call('device/approve', { request: shown.request, proof: decode(proof) }));
      if (reply.approved !== true) throw new Error('Invalid reply');
    },
    async list(): Promise<Device[]> {
      return list(record(await call('device/list', {})).devices).map(({ client, is_current }) => {
        if (typeof is_current !== 'boolean') throw new Error('Invalid reply');
        return { client: key(client), isCurrent: is_current };
      });
    },
    async remove(client: string): Promise<void> {
      const proof = await signDeviceRemoval(module, gateway(), fromHex(client));
      const reply = record(await call('device/remove', { client, proof: decode(proof) }));
      if (reply.removed !== true) throw new Error('Invalid reply');
    },
  };
}
