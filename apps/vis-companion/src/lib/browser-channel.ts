// One dedicated authenticated port per invitation. Never derive an address
// from the scan. A reconnect needs a new offer, channel and user consent.
import { prepareBrowserJoin, signApplicationProfile, type PersonChannel } from './browser-join';
import { returnQr } from './enrollment';

export interface BrowserPort extends Omit<PersonChannel, 'challenge' | 'submit'> {
  // The host invalidates this lease permanently on suspension or disconnect.
  readonly closed: AbortSignal;
  begin(scan: string, human: string, client: string, nonce: number[]): Promise<string>;
  apply(humanProof: string, clientProof: string, ...profile: [] | [string | null, string]): Promise<number[]>;
}

export function connectBrowser(scan: string, port: BrowserPort, module: WebAssembly.Module, displayName?: () => string | null) {
  const { closed, mode, gatewayId, gatewayEpoch, expiresAt, inviter, machine } = port;
  const live = port.active.bind(port);
  const begin = port.begin.bind(port);
  const apply = port.apply.bind(port);
  const decode = new TextDecoder('utf-8', { fatal: true, ignoreBOM: true });
  const encode = new TextEncoder();
  const active = () => !closed.aborted && live() === true;
  let person: Uint8Array | undefined;
  let phase: 'fresh' | 'challenged' | 'spent' = 'fresh';
  return prepareBrowserJoin(scan, {
    scan: port.scan, mode, gatewayId, gatewayEpoch, expiresAt, inviter, machine, active,
    async challenge({ human, client, clientNonce }) {
      if (phase !== 'fresh' || !active()) throw new Error('Inactive channel');
      phase = 'spent';
      person = human.slice();
      const document = await begin(scan, decode.decode(human), decode.decode(client), Array.from(clientNonce));
      if (!active() || typeof document !== 'string' || document.length > 4096) throw new Error('Invalid challenge');
      phase = 'challenged';
      return encode.encode(document);
    },
    async submit(proofs) {
      if (phase !== 'challenged' || !active()) throw new Error('Inactive channel');
      phase = 'spent';
      const qr = await returnQr({ mode: 'person', ...proofs });
      const expected = new Uint8Array(await crypto.subtle.digest('SHA-256', encode.encode(qr)));
      if (!active()) throw new Error('Inactive channel');
      let profile: [] | [string | null, string] = [];
      if (displayName) {
        if (!person) throw new Error('Missing applicant');
        const name = displayName();
        const proof = await signApplicationProfile(module, person, expected, name);
        if (!active()) throw new Error('Inactive channel');
        profile = [name, decode.decode(proof)];
      }
      const receipt = await apply(decode.decode(proofs.humanProof), decode.decode(proofs.clientProof), ...profile);
      if (!active() || !Array.isArray(receipt) || receipt.length !== expected.length ||
          expected.some((byte, i) => byte !== receipt[i])) throw new Error('Application not acknowledged');
    },
  }, module);
}
