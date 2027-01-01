// Private, fresh browser enrollment only. The host supplies the audited local
// module and a pinned channel. Neither comes from the invitation or the peer.
import { deviceClient, loadClient, loadPerson, localPair, signLocalView, storedClientProof, type LocalSigner } from './browser-identity';
export { forgetDevice } from './browser-identity';
import { prepareEnrollment, type VerifiedOffer } from './enrollment';
import { gatewayWindow, IDENTITY_TTL_MS, type GatewayTime } from './identity-client-clock';

type Evidence = { client: Uint8Array; human: Uint8Array; clientNonce: Uint8Array };
type Signed = { document: Uint8Array; humanProof: Uint8Array; clientProof: Uint8Array };
export interface PersonChannel extends Omit<VerifiedOffer, 'begin'> {
  readonly mode: 'person';
  readonly gatewayEpoch: number;
  // `expiresAt` of the channel is a local consent lease, not gateway time.
  challenge(publicKeys: Evidence): Promise<{ document: Uint8Array; expiresAt: number; gatewayTime: GatewayTime | null }>;
  // Resolve only after acknowledgement of these exact bytes.
  submit(proofs: Signed, current: () => boolean): Promise<void>;
}

type LocalView = 'application_profile' | 'installation_owner' | 'remove_device';

function signer(module: WebAssembly.Module, human: boolean, view?: LocalView): LocalSigner {
  function call(seeds: Uint8Array, evidence: Uint8Array, document = new Uint8Array()) {
    let output: Uint8Array<ArrayBuffer> | undefined;
    function bytes(ptr: number, size: number) {
      return new Uint8Array((instance.exports.memory as WebAssembly.Memory).buffer, ptr, size);
    }
    function copy(ptr: number, size: number, data: Uint8Array) {
      if (size !== data.length) throw new Error('Invalid input length');
      bytes(ptr, size).set(data);
    }
    function write(ptr: number, size: number) { output = bytes(ptr, size).slice(); }
    const instance: WebAssembly.Instance = new WebAssembly.Instance(module, { browser: {
      random(ptr: number, size: number) { crypto.getRandomValues(bytes(ptr, size)); return 1; },
      read_client(ptr: number, size: number, data: number, len: number) {
        copy(ptr, size, seeds);
        copy(data, len, evidence);
        return 1;
      },
      read_document(ptr: number, size: number) { copy(ptr, size, document); return 1; },
      write_client: write,
      write_proof: write,
    } });
    try {
      const apply = instance.exports.enrollment as (human: boolean, len: number, size: number) => number;
      if (view && document.length) {
        // Never fall back to another purpose when this module lacks the view.
        const signView = instance.exports[view] as ((len: number, size: number) => number) | undefined;
        if (!signView?.(evidence.length, document.length)) throw new Error('Local identity mismatch');
        return output;
      }
      const valid = apply(human, evidence.length, document.length);
      if (!valid) throw new Error('Local identity mismatch');
      return output;
    } finally {
      new Uint8Array((instance.exports.memory as WebAssembly.Memory).buffer).fill(0);
    }
  }
  return {
    create: seeds => call(seeds, new Uint8Array())!,
    verify(seeds, evidence) { call(seeds, evidence); return true; },
    sign: (seeds, evidence, document) => call(seeds, evidence, new Uint8Array(document))!,
  };
}

/** The public id of the client key in this browser, or null without one. */
export async function localClientId(module: WebAssembly.Module): Promise<number[] | null> {
  const evidence = await loadClient(signer(module, false));
  return evidence && identity(evidence);
}

export function signApplicationProfile(module: WebAssembly.Module, human: Uint8Array, request: Uint8Array, name: string | null) {
  const label = new TextEncoder().encode(name ?? '');
  if (request.length !== 32 || label.length > 256) throw new Error('Invalid application profile');
  const input = new Uint8Array(32 + label.length);
  input.set(request);
  input.set(label, 32);
  return signLocalView(signer(module, true, 'application_profile'), human, input);
}

// Same derivation and bytes as Startup::owner_challenge. The gateway never
// chooses what this proof covers.
export async function signOwnerClaim(module: WebAssembly.Module, human: Uint8Array, gatewayId: Uint8Array, secret: Uint8Array) {
  if (secret.length !== 32 || gatewayId.length !== 32) throw new Error('Invalid owner invitation');
  async function hmac(key: Uint8Array, data: Uint8Array) {
    const imported = await crypto.subtle.importKey('raw', new Uint8Array(key), { name: 'HMAC', hash: 'SHA-256' }, false, ['sign']);
    return new Uint8Array(await crypto.subtle.sign('HMAC', imported, new Uint8Array(data)));
  }
  const challenge = await hmac(await hmac(secret, gatewayId), new TextEncoder().encode('vis:owner:proof'));
  const document = new TextEncoder().encode(JSON.stringify({ challenge: Array.from(challenge), gateway: Array.from(gatewayId) }));
  return signLocalView(signer(module, true, 'installation_owner'), human, document);
}

async function identity(evidence: Uint8Array) {
  const record: unknown = JSON.parse(new TextDecoder('utf-8', { fatal: true }).decode(evidence));
  if (!Array.isArray(record) || record.length !== 3 || typeof record[0] !== 'string') throw new Error('Invalid evidence');
  const [genesis] = record;
  const bytes = new TextEncoder().encode(`vis:identity:genesis\0${genesis}`);
  return Array.from(new Uint8Array(await crypto.subtle.digest('SHA-256', bytes)));
}

// Rebuild the gateway's exact document. No unknown fields, duplicate keys,
// alternate encodings, different purposes or peer-selected human pins.
function checkedDocument(raw: Uint8Array, terms: { client_invitation: object } | { enrollment: object },
  gateway: number[], client: number[], expiry: number, now = Date.now()) {
  if (!(raw instanceof Uint8Array) || raw.length > 4096) throw new Error('Invalid challenge');
  const document = new Uint8Array(raw);
  const parsed: unknown = JSON.parse(new TextDecoder('utf-8', { fatal: true }).decode(document));
  if (!parsed || typeof parsed !== 'object' || !('issued_at' in parsed) || !('nonce' in parsed) ||
      typeof parsed.issued_at !== 'number') throw new Error('Invalid challenge');
  const { issued_at, nonce } = parsed;
  if (!Number.isSafeInteger(issued_at) || !Number.isSafeInteger(issued_at + IDENTITY_TTL_MS) ||
      issued_at > now || issued_at < expiry - IDENTITY_TTL_MS ||
      !Array.isArray(nonce) || nonce.length !== 32 || !nonce.every(n => Number.isInteger(n) && n >= 0 && n <= 255)) {
    throw new Error('Invalid challenge window or nonce');
  }
  const expected = new TextEncoder().encode(JSON.stringify({
    action: 'enroll', client, ...terms, epoch: 0,
    expires_at: issued_at + IDENTITY_TTL_MS, gateway, issued_at, nonce,
  }));
  if (expected.length !== document.length || expected.some((x, i) => document[i] !== x)) throw new Error('Wrong challenge');
  return document;
}

// The trusted host chooses the owner and pins this channel before enrollment.
// The browser proves its own identity without claiming an administrative role.
export async function enrollOwner(module: WebAssembly.Module, channel: {
  gatewayId: Uint8Array; gatewayEpoch: number; closed: AbortSignal;
}, exchange: (args: unknown[]) => Promise<string>): Promise<void> {
  const { closed, gatewayEpoch } = channel;
  const gateway = Array.from(channel.gatewayId);
  if (closed.aborted || gateway.length !== 32 || !Number.isSafeInteger(gatewayEpoch) || gatewayEpoch < 0) {
    throw new Error('Invalid enrollment channel');
  }
  const pair = await localPair(signer(module, false), signer(module, true));
  const [client, human] = await Promise.all([identity(pair.clientEvidence), identity(pair.humanEvidence)]);
  const decode = new TextDecoder('utf-8', { fatal: true });
  const clientNonce = crypto.getRandomValues(new Uint8Array(32));
  const start = Date.now();
  const tick = performance.now();
  function check() {
    const now = Date.now();
    const elapsed = performance.now() - tick;
    if (closed.aborted || now < start || now >= start + 60_000 || elapsed < 0 || elapsed >= 60_000) {
      throw new Error('Inactive enrollment');
    }
  }
  check();
  const raw = await exchange([decode.decode(pair.humanEvidence), decode.decode(pair.clientEvidence), Array.from(clientNonce)]);
  check();
  if (typeof raw !== 'string' || raw.length > 4096) throw new Error('Invalid challenge');
  const document = checkedDocument(new TextEncoder().encode(raw), {
    enrollment: {
      client_nonce: Array.from(clientNonce), client_purpose: 'interactive', gateway_epoch: gatewayEpoch,
      human, human_epoch: 0, surface: 'browser',
    },
  }, gateway, client, start + 60_000);
  const { humanProof, clientProof } = await pair.sign(document);
  check();
  const receipt = await exchange([decode.decode(humanProof), decode.decode(clientProof)]);
  check();
  if (receipt !== 'ok') throw new Error('Owner enrollment rejected');
}

function enrollmentTerms(raw: string): { human: number[]; client_nonce: number[] } {
  const parsed: unknown = JSON.parse(raw);
  const terms = parsed && typeof parsed === 'object' && 'enrollment' in parsed ? parsed.enrollment : null;
  if (!terms || typeof terms !== 'object' || !('human' in terms) || !('client_nonce' in terms)) throw new Error('Invalid challenge');
  const bytes = (value: unknown): value is number[] => Array.isArray(value) && value.length === 32 &&
    value.every(n => Number.isInteger(n) && n >= 0 && n <= 255);
  const { human, client_nonce } = terms;
  if (!bytes(human) || !bytes(client_nonce)) throw new Error('Invalid challenge');
  return { human, client_nonce };
}

export type DeviceSurface = 'browser' | 'native';

function deviceTerms(human: number[], client_nonce: number[], gatewayEpoch: number, surface: DeviceSurface) {
  return { enrollment: {
    client_nonce, client_purpose: 'interactive', gateway_epoch: gatewayEpoch, human, human_epoch: 0, surface,
  } };
}

/**
 * Ask to become one more device of the owner, with the key of this device alone. The
 * gateway names the owner. Keep that id: later logins must name the same person.
 */
export async function enrollDevice(module: WebAssembly.Module, channel: {
  gatewayId: Uint8Array; gatewayEpoch: number; closed: AbortSignal;
}, begin: (client: string, nonce: number[]) => Promise<string>): Promise<{ human: number[]; proof: string }> {
  const { closed, gatewayEpoch } = channel;
  const gateway = Array.from(channel.gatewayId);
  if (closed.aborted || gateway.length !== 32) throw new Error('Invalid enrollment channel');
  await deviceClient(signer(module, false));
  const nonce = Array.from(crypto.getRandomValues(new Uint8Array(32)));
  const decode = new TextDecoder('utf-8', { fatal: true });
  let owner: number[] = [];
  const proof = await storedClientProof(signer(module, false), signer(module, true), async (device, person) => {
    if (person) throw new Error('This browser already belongs to a person');
    const client = await identity(device);
    const raw = await begin(decode.decode(device), nonce.slice());
    if (closed.aborted || typeof raw !== 'string' || raw.length > 4096) throw new Error('Invalid challenge');
    owner = enrollmentTerms(raw).human;
    if ([client, gateway].some(id => String(id) === String(owner))) throw new Error('Invalid owner');
    return checkedDocument(new TextEncoder().encode(raw), deviceTerms(owner, nonce, gatewayEpoch, 'browser'), gateway, client, Date.now());
  });
  if (closed.aborted) throw new Error('Inactive enrollment');
  return { human: owner, proof: decode.decode(proof) };
}

/** Approve the shown device with the key of the person. It works only where that key is. */
export async function signDeviceApproval(module: WebAssembly.Module, channel: {
  gatewayId: Uint8Array; gatewayEpoch: number;
}, raw: string, client: Uint8Array, surface: DeviceSurface): Promise<Uint8Array> {
  const person = await loadPerson(signer(module, true));
  if (!person) throw new Error('Missing local person');
  const { human, client_nonce } = enrollmentTerms(raw);
  if (String(human) !== String(await identity(person))) throw new Error('Wrong person');
  const document = checkedDocument(new TextEncoder().encode(raw), deviceTerms(human, client_nonce, channel.gatewayEpoch, surface),
    Array.from(channel.gatewayId), Array.from(client), Date.now());
  return signLocalView(signer(module, true), person, document);
}

/** End one device of the person. The text is fixed here and never comes from the gateway. */
export async function signDeviceRemoval(module: WebAssembly.Module, gatewayId: Uint8Array, client: Uint8Array): Promise<Uint8Array> {
  const person = await loadPerson(signer(module, true));
  if (!person) throw new Error('Missing local person');
  const hex = (bytes: Uint8Array) => Array.from(bytes, n => n.toString(16).padStart(2, '0')).join('');
  const text = JSON.stringify({ action: 'remove-device', client: hex(client), gateway: hex(gatewayId) });
  return signLocalView(signer(module, true, 'remove_device'), person, new TextEncoder().encode(text));
}

/** Does this browser hold the key of the person? Only then it can add or end devices. */
export async function hasLocalPerson(module: WebAssembly.Module): Promise<boolean> {
  return await loadPerson(signer(module, true)) !== null;
}

// Only a host-pinned connection may request this proof in the caller's login mode. A
// device without a local person needs the owner that it saved at its enrollment.
export async function browserLogin(module: WebAssembly.Module, channel: {
  gatewayId: Uint8Array; gatewayEpoch: number; closed: AbortSignal; owner?: Uint8Array;
}, raw: string, gatewayTime: GatewayTime | null, refresh = false) {
  const { closed, gatewayEpoch } = channel;
  const gateway = Array.from(channel.gatewayId);
  if (closed.aborted || gateway.length !== 32 || !Number.isSafeInteger(gatewayEpoch) || gatewayEpoch < 0 ||
      typeof raw !== 'string' || raw.length > 4096) throw new Error('Invalid login channel');
  const parsed: unknown = JSON.parse(raw);
  if (!parsed || typeof parsed !== 'object' || !('issued_at' in parsed) || typeof parsed.issued_at !== 'number' ||
      !('nonce' in parsed) || !('credential' in parsed) || !parsed.credential || typeof parsed.credential !== 'object' ||
      !('generation' in parsed.credential) || typeof parsed.credential.generation !== 'number' ||
      !('refresh' in parsed.credential) || parsed.credential.refresh !== refresh) throw new Error('Invalid challenge');
  const { issued_at, nonce, credential: { generation } } = parsed;
  const expires = issued_at + IDENTITY_TTL_MS;
  if (!gatewayTime || !Number.isSafeInteger(issued_at) || issued_at > gatewayTime.at ||
      !Number.isSafeInteger(generation) || generation < 0 || !Array.isArray(nonce) || nonce.length !== 32 ||
      !nonce.every(n => Number.isInteger(n) && n >= 0 && n <= 255)) throw new Error('Invalid login');
  const remaining = gatewayWindow(gatewayTime, expires);
  function check() {
    if (closed.aborted || !remaining || !(remaining() > 0)) throw new Error('Inactive login');
  }
  check();
  const proof = await storedClientProof(signer(module, false), signer(module, true), async (device, person) => {
    const client = await identity(device);
    const human = person ? await identity(person) : Array.from(channel.owner ?? []);
    if (human.length !== 32) throw new Error('Missing local person');
    const expected = JSON.stringify({
      action: 'authenticate', client,
      credential: { client_purpose: 'interactive', epochs: [gatewayEpoch, 0, 0], generation, human, refresh, surface: 'browser' },
      epoch: 0, expires_at: expires, gateway, issued_at, nonce,
    });
    check();
    if (raw !== expected) throw new Error('Wrong login challenge');
    return new TextEncoder().encode(expected);
  });
  check();
  return { proof, generation };
}

export async function prepareBrowserJoin(scan: string, channel: PersonChannel, module: WebAssembly.Module) {
  const { gatewayEpoch, expiresAt, inviter, machine, mode } = channel;
  const gatewayId = new Uint8Array(channel.gatewayId);
  const challenge = channel.challenge.bind(channel);
  const submit = channel.submit.bind(channel);
  const active = channel.active.bind(channel);
  let remaining: (() => number) | null = null;
  const expected = await loadPerson(signer(module, true));
  return prepareEnrollment(scan, 'person', {
    active: () => active() === true && (!remaining || remaining() > 0),
    scan: channel.scan, gatewayId, expiresAt, inviter, machine, mode,
    async begin(current) {
      function check() {
        if (!current() || !Number.isSafeInteger(gatewayEpoch) || gatewayEpoch < 0) {
          throw new Error('Inactive invitation');
        }
      }
      check();
      const pair = await localPair(signer(module, false), signer(module, true), expected);
      const clientNonce = crypto.getRandomValues(new Uint8Array(32));
      const [client, human] = await Promise.all([identity(pair.clientEvidence), identity(pair.humanEvidence)]);
      check();
      const { document: raw, expiresAt: end, gatewayTime } = await challenge({ client: pair.clientEvidence, human: pair.humanEvidence, clientNonce: clientNonce.slice() });
      remaining = gatewayWindow(gatewayTime, end);
      if (!gatewayTime || !remaining) throw new Error('Invalid invitation window');
      // Both the local consent lease and the gateway offer must still be live.
      check();
      const document = checkedDocument(raw, { client_invitation: {
        enrollment: {
          client_nonce: Array.from(clientNonce), client_purpose: 'interactive', gateway_epoch: gatewayEpoch,
          human, human_epoch: 0, surface: 'browser',
        },
        expires_at: end, link: scan, pinned_human: null,
      } }, Array.from(gatewayId), client, end, gatewayTime.at);
      const { humanProof, clientProof } = await pair.sign(document);
      check();
      await submit({ document: document.slice(), humanProof: humanProof.slice(), clientProof: clientProof.slice() }, current);
      check();
      return { mode: 'person', document, humanProof, clientProof };
    },
  }, expected !== null);
}
