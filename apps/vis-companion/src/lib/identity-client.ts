// Client of the private identity endpoints of the gateway that serves this page.
// The ticket stays in memory. A reload needs a new login with the local keys.
import { connectBrowser } from './browser-channel';
import { browserLogin, enrollOwner, localClientId, signOwnerClaim } from './browser-join';

const PIN = 'vis.identity.gateway';
/** Keys of a private gateway never rotate, so its epoch stays at zero. */
const EPOCH = 0;
const ownerLink = /^vis:\/\/owner\/([0-9a-f]{64})#([0-9a-f]{64})$/;

export type Call = (operation: string, body: object) => Promise<unknown>;

export function toHex(bytes: ArrayLike<number>): string {
  return Array.from(bytes, byte => byte.toString(16).padStart(2, '0')).join('');
}

export function fromHex(text: string): Uint8Array {
  if (!/^(?:[0-9a-f]{2})*$/.test(text)) throw new Error('Invalid id');
  return Uint8Array.from(text.match(/../g) ?? [], pair => Number.parseInt(pair, 16));
}

/** The gateway answered and said no. A lost connection is a different error. */
export class Refused extends Error {}

async function send(operation: string, body: object, signal: AbortSignal, bearer?: string): Promise<unknown> {
  const response = await fetch(`/v1/identity/${operation}`, {
    method: 'POST', body: JSON.stringify(body), signal,
    cache: 'no-store', credentials: 'omit', redirect: 'error',
    headers: { 'Content-Type': 'application/json', ...bearer && { Authorization: bearer } },
  });
  if (response.status === 403) throw new Refused('Request refused');
  if (!response.ok) throw new Error('Request failed');
  const reply: unknown = await response.json();
  signal.throwIfAborted();
  return reply;
}

function record(value: unknown): Record<string, unknown> {
  if (!value || typeof value !== 'object' || Array.isArray(value)) throw new Error('Invalid reply');
  return value as Record<string, unknown>;
}

function attempt(value: unknown): { attempt: unknown; document: string } {
  const { attempt, document } = record(value);
  if (!Array.isArray(attempt) || attempt.length !== 32 || typeof document !== 'string') throw new Error('Invalid reply');
  return { attempt, document };
}

/** The gateway that this browser joined. A link sets it, never a reply. */
export function pinnedGateway(): Uint8Array | null {
  const pin = localStorage.getItem(PIN);
  return pin && /^[0-9a-f]{64}$/.test(pin) ? fromHex(pin) : null;
}

export function pinGateway(gateway: Uint8Array): void {
  const pin = toHex(gateway);
  const current = localStorage.getItem(PIN);
  if (pin.length !== 64 || (current && current !== pin)) throw new Error('This browser belongs to another gateway');
  localStorage.setItem(PIN, pin);
}

/** The gateway behind this page, by its own word. Compare it with a link or a pin. */
async function currentGateway(signal: AbortSignal): Promise<Uint8Array> {
  const { gateway } = record(await send('status', {}, signal));
  if (!Array.isArray(gateway) || gateway.length !== 32 ||
      !gateway.every(n => Number.isInteger(n) && n >= 0 && n <= 255)) throw new Error('Invalid reply');
  return Uint8Array.from(gateway as number[]);
}

/** Take over a new gateway with the one link that its host printed. */
export async function claimGateway(module: WebAssembly.Module, link: string, signal: AbortSignal): Promise<void> {
  const match = ownerLink.exec(link);
  if (!match) throw new Error('Invalid owner link');
  const gatewayId = fromHex(match[1]);
  // A link opened at the wrong address must not hand its secret to that gateway.
  if (toHex(await currentGateway(signal)) !== match[1]) throw new Error('This link belongs to another gateway');
  const secret = fromHex(match[2]);
  const encode = new TextEncoder();
  let human = '';
  let pending: unknown;
  try {
    await enrollOwner(module, { gatewayId, gatewayEpoch: EPOCH, closed: signal }, async args => {
      if (!pending) {
        human = String(args[0]);
        const reply = attempt(await send('claim/begin', {
          secret: Array.from(secret), human, client: args[1], nonce: args[2],
        }, signal));
        pending = reply.attempt;
        return reply.document;
      }
      const owner = await signOwnerClaim(module, encode.encode(human), gatewayId, secret);
      // Pin first. A lost reply after the claim must not lose the gateway.
      pinGateway(gatewayId);
      await send('claim/finish', {
        attempt: pending, owner: new TextDecoder().decode(owner), human: args[0], client: args[1],
      }, signal);
      return 'ok';
    });
  } finally {
    secret.fill(0);
  }
}

/**
 * Show the consent for one person invitation. The scan names the gateway by hash and
 * `connectBrowser` checks it, so a false status reply stops before any key is used.
 * The gateway sends no names here: the page shows only its own address.
 */
export async function joinGateway(module: WebAssembly.Module, scan: string, signal: AbortSignal) {
  const gatewayId = await currentGateway(signal);
  const pin = pinnedGateway();
  if (pin && toHex(pin) !== toHex(gatewayId)) throw new Error('This browser belongs to another gateway');
  let pending: unknown;
  return connectBrowser(scan, {
    scan, mode: 'person', gatewayId, gatewayEpoch: EPOCH, closed: signal,
    inviter: 'Gateway owner', machine: location.host,
    // The upper bound of an offer. `begin` brings the real end.
    expiresAt: Date.now() + 60_000,
    active: () => !signal.aborted,
    async begin(invitation, human, client, nonce) {
      const reply = await send('join/begin', { scan: invitation, human, client, nonce }, signal);
      const { epoch, expires_at } = record(reply);
      if (epoch !== EPOCH || typeof expires_at !== 'number') throw new Error('Invalid reply');
      const next = attempt(reply);
      pending = next.attempt;
      return { document: next.document, expiresAt: expires_at };
    },
    async apply(human, client, name, profile) {
      // Pin first, as in a claim: the reply can get lost.
      pinGateway(gatewayId);
      const { receipt } = record(await send('join/finish', { attempt: pending, human, client, name, profile }, signal));
      if (!Array.isArray(receipt)) throw new Error('Invalid receipt');
      return receipt as number[];
    },
  }, module);
}

/** The gateway accepts a ticket for five minutes. Log in again before that. */
const RENEW_MS = 4 * 60_000;

/** Calls that renew the login when it gets old. Council tickets end with their login. */
export async function signIn(module: WebAssembly.Module, signal: AbortSignal): Promise<Call> {
  let since = Date.now();
  let current = login(module, signal);
  await current;
  return async (operation, body) => {
    const now = Date.now();
    // A clock that moved back proves nothing about the age of the ticket.
    if (now < since || now - since >= RENEW_MS) {
      since = now;
      current = login(module, signal);
      // A failed renewal must not stay for the next call.
      current.catch(() => { since = -Infinity; });
    }
    return (await current)(operation, body);
  };
}

/** Prove the local keys to the pinned gateway. Returns calls bound to this login. */
export async function login(module: WebAssembly.Module, signal: AbortSignal): Promise<Call> {
  const gatewayId = pinnedGateway();
  const client = gatewayId && await localClientId(module);
  if (!gatewayId || !client) throw new Error('This browser has not joined a gateway');
  const { attempt: pending, document } = attempt(await send('login/begin', { client }, signal));
  // The proof names the pinned gateway. Another gateway cannot use it.
  const proof = await browserLogin(module, { gatewayId, gatewayEpoch: EPOCH, closed: signal }, document);
  const { ticket } = record(await send('login/finish', {
    attempt: pending, proof: new TextDecoder().decode(proof),
  }, signal));
  if (typeof ticket !== 'string' || !/^[0-9a-f]{128}$/.test(ticket)) throw new Error('Invalid ticket');
  const bearer = `Vis-Identity ${toHex(client)}.${ticket}`;
  return (operation, body) => send(operation, body, signal, bearer);
}
