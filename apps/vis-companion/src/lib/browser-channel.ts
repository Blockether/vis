// One dedicated authenticated port per invitation. Never derive an address
// from the scan. A reconnect needs a new offer, channel and user consent.
import { prepareBrowserJoin, signApplicationProfile, type PersonChannel } from './browser-join';
import { returnQr, type EnrollmentPrompt } from './enrollment';
import type { GatewayTime } from './identity-client-clock';

export interface BrowserPort extends Omit<PersonChannel, 'challenge' | 'submit'> {
  // The host invalidates this lease permanently on suspension or disconnect.
  readonly closed: AbortSignal;
  begin(scan: string, human: string, client: string, nonce: number[]): Promise<{ document: string; expiresAt: number; gatewayTime: GatewayTime | null }>;
  apply(humanProof: string, clientProof: string, name: string | null, signature: string): Promise<number[]>;
}

export async function connectBrowser(scan: string, port: BrowserPort, module: WebAssembly.Module,
  state: 'pending' | 'confirmed' | 'unknown'): Promise<EnrollmentPrompt | null> {
  let selected: string | null = null;
  const { closed, mode, gatewayId, gatewayEpoch, expiresAt, inviter, machine } = port;
  const live = port.active.bind(port);
  const begin = port.begin.bind(port);
  const apply = port.apply.bind(port);
  const decode = new TextDecoder('utf-8', { fatal: true, ignoreBOM: true });
  const encode = new TextEncoder();
  const active = () => !closed.aborted && live() === true;
  let person: Uint8Array | undefined;
  let phase: 'fresh' | 'challenged' | 'spent' = 'fresh';
  const prompt = await prepareBrowserJoin(scan, {
    scan: port.scan, mode, gatewayId, gatewayEpoch, expiresAt, inviter, machine, active,
    async challenge({ human, client, clientNonce }) {
      if (phase !== 'fresh' || !active()) throw new Error('Inactive channel');
      phase = 'spent';
      person = human.slice();
      const { document, expiresAt: end, gatewayTime } = await begin(scan, decode.decode(human), decode.decode(client), Array.from(clientNonce));
      if (!active() || typeof document !== 'string' || document.length > 4096) throw new Error('Invalid challenge');
      phase = 'challenged';
      return { document: encode.encode(document), expiresAt: end, gatewayTime };
    },
    async submit(proofs, current) {
      if (phase !== 'challenged' || !current()) throw new Error('Inactive channel');
      phase = 'spent';
      const qr = await returnQr({ mode: 'person', ...proofs });
      const expected = new Uint8Array(await crypto.subtle.digest('SHA-256', encode.encode(qr)));
      if (!current()) throw new Error('Inactive channel');
      if (!person) throw new Error('Missing applicant');
      const proof = await signApplicationProfile(module, person, expected, selected);
      if (!current()) throw new Error('Inactive channel');
      const receipt = await apply(decode.decode(proofs.humanProof), decode.decode(proofs.clientProof), selected, decode.decode(proof));
      if (!current() || !Array.isArray(receipt) || receipt.length !== expected.length ||
          expected.some((byte, i) => byte !== receipt[i])) throw new Error('Application not acknowledged');
    },
  }, module);
  if (!prompt) return null;
  let submitted = false;
  return {
    ...prompt,
    ...(state === 'pending' || !prompt.existingIdentity ? { displayName: '' } : {}),
    ...(state === 'unknown' && prompt.existingIdentity ? { uncertainJoin: true } : {}),
    async join(consent) {
      if (submitted || consent.enroll !== true || consent.storeLocally !== !prompt.existingIdentity) return false;
      submitted = true;
      selected = state === 'confirmed' && prompt.existingIdentity ? null : consent.displayName ?? null;
      return prompt.join(consent);
    },
  };
}
