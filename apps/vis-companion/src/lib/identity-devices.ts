// The devices of the owner. Only the browser with the key of the person can add or end
// one. The gateway checks every proof again.
import { hasLocalPerson, signDeviceApproval, signDeviceRemoval } from './browser-join';
import { EPOCH, fromHex, pinnedGateway, Refused, toHex, type Call } from './identity-client';
import type { DeviceSurface } from './browser-join';
import { codePages, key, list, record, text } from './identity-people';

export type Device = { client: string; isCurrent: boolean; surface: DeviceSurface };
export type DeviceRequest = { request: string; number: string; document: string; client: string; surface: DeviceSurface };

function deviceSurface(value: unknown): DeviceSurface {
  if (value !== 'browser' && value !== 'native') throw new Error('Invalid reply');
  return value;
}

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
    /** Only the explicit CLI action requests a native code. No browser link is accepted. */
    async offerNative(): Promise<string> {
      const pin = toHex(gateway());
      const { pairing } = record(await call('device/offer', { native: true }));
      if (typeof pairing !== 'string' || !/^vis-remote:[a-f0-9]{64}:[a-f0-9]{64}:[a-f0-9]{64}$/.test(pairing) ||
          pairing.length !== 'vis-remote:'.length + 3 * 64 + 2 ||
          !pairing.startsWith(`vis-remote:${pin}:`)) throw new Error('Invalid reply');
      return pairing;
    },
    /** The request of the new device, or null while none waits. */
    async review(expected: DeviceSurface): Promise<DeviceRequest | null> {
      const reply = await call('device/review', {}).catch((error: unknown) => {
        if (error instanceof Refused) return null;
        throw error;
      });
      if (reply === null) return null;
      const { request, number, document, client, surface } = record(reply);
      if (surface !== expected || typeof number !== 'string' || !/^\d{6}$/.test(number)) throw new Error('Invalid reply');
      return { request: key(request), number, document: text(document), client: key(client), surface: expected };
    },
    /** The key of the person signs exactly the request that the owner compared. */
    async approve(shown: DeviceRequest, expected: DeviceSurface): Promise<void> {
      if (shown.surface !== expected) throw new Error('Wrong device surface');
      const channel = { gatewayId: gateway(), gatewayEpoch: EPOCH };
      const proof = await signDeviceApproval(module, channel, shown.document, fromHex(shown.client), expected);
      const reply = record(await call('device/approve', { request: shown.request, proof: decode(proof) }));
      if (reply.approved !== true) throw new Error('Invalid reply');
    },
    async list() {
      const { devices, can_offer_native } = record(await call('device/list', {}));
      if (typeof can_offer_native !== 'boolean') throw new Error('Invalid reply');
      return { canOfferNative: can_offer_native, devices: list(devices).map(({ client, is_current, surface }): Device => {
        if (typeof is_current !== 'boolean') throw new Error('Invalid reply');
        return { client: key(client), isCurrent: is_current, surface: deviceSurface(surface) };
      }) };
    },
    async remove(client: string): Promise<void> {
      const proof = await signDeviceRemoval(module, gateway(), fromHex(client));
      const reply = record(await call('device/remove', { client, proof: decode(proof) }));
      if (reply.removed !== true) throw new Error('Invalid reply');
    },
  };
}
