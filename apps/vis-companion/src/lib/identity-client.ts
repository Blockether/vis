// Client of the private identity endpoints of the gateway that serves this page.
// The ticket stays in memory. A new login needs the local keys.
import { connectBrowser } from './browser-channel';
import { captureGatewayTime, IDENTITY_TTL_MS, type GatewayTime } from './identity-client-clock';
import { LoginUnavailable, PIN, READER, ROLE, within } from './identity-transport';
import { browserLogin, enrollDevice, enrollOwner, forgetDevice, localClientId, signOwnerClaim } from './browser-join';

/** The person of a device that has no key of the person. */
const OWNER = 'vis.identity.owner';
/** Set while this browser waits to become a device. Until then its key and pins count for nothing. */
const ADDING = 'vis.identity.adding';
/** Keys of a private gateway never rotate, so its epoch stays at zero. */
export const EPOCH = 0;
const ownerLink = /^vis:\/\/owner\/([0-9a-f]{64})#([0-9a-f]{64})$/;

type ReceiveTime = (time: GatewayTime | null) => void;
export type Call = (operation: string, body: object, receiveTime?: ReceiveTime) => Promise<unknown>;
export type OnRefused = (operation: string, body: object) => void;

export function toHex(bytes: ArrayLike<number>): string {
  return Array.from(bytes, byte => byte.toString(16).padStart(2, '0')).join('');
}

export function fromHex(text: string): Uint8Array {
  if (!/^(?:[0-9a-f]{2})*$/.test(text)) throw new Error('Invalid id');
  return Uint8Array.from(text.match(/../g) ?? [], pair => Number.parseInt(pair, 16));
}

/** The gateway answered and said no. A lost connection is a different error. */
export class Refused extends Error {}

async function send(operation: string, body: object, signal: AbortSignal | undefined, bearer?: string, receiveTime?: ReceiveTime): Promise<unknown> {
  const timed = operation === 'login/begin' || operation === 'join/begin' || operation === 'invite';
  const sample = timed && receiveTime && captureGatewayTime();
  const response = await fetch(`/v1/identity/${operation}`, {
    method: 'POST', body: JSON.stringify(body), signal,
    cache: 'no-store', credentials: 'omit', redirect: 'error', mode: 'same-origin',
    headers: { 'Content-Type': 'application/json', ...bearer && { Authorization: bearer } },
  });
  if (response.status === 403) throw new Refused('Request refused');
  if ((response.status === 408 || response.status >= 500) && (operation === 'login/begin' || operation === 'login/finish')) {
    throw new LoginUnavailable('Login unavailable');
  }
  if (!response.ok) throw new Error('Request failed');
  const reply: unknown = await response.json();
  signal?.throwIfAborted();
  if (sample) receiveTime?.(sample(response.headers.get('x-vis-gateway-time-ms'), response.headers.get('x-vis-gateway-work-ms')));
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

export function pinGateway(gateway: Uint8Array, role: 'owner' | 'member'): void {
  const pin = toHex(gateway);
  const current = localStorage.getItem(PIN);
  if (pin.length !== 64 || (current && current !== pin)) throw new Error('This browser belongs to another gateway');
  localStorage.setItem(PIN, pin);
  localStorage.setItem(ROLE, role);
  localStorage.setItem(READER, toHex(crypto.getRandomValues(new Uint8Array(16))));
}

/** A device without a key of the person saves whom it belongs to. It never changes. */
function pinOwner(human: ArrayLike<number>): void {
  const pin = toHex(human);
  const current = localStorage.getItem(OWNER);
  if (pin.length !== 64 || (current && current !== pin)) throw new Error('This browser belongs to another person');
  localStorage.setItem(OWNER, pin);
}

function pinnedOwner(): Uint8Array | undefined {
  const pin = localStorage.getItem(OWNER);
  return pin && /^[0-9a-f]{64}$/.test(pin) ? fromHex(pin) : undefined;
}

const FIRST_JOIN = 'vis.identity.firstJoin';

/** Undo a request that nobody approved. `own` leaves the newer request of another tab alone. */
async function forgetRequest(own = localStorage.getItem(ADDING)): Promise<void> {
  if (!own || localStorage.getItem(ADDING) !== own) return;
  await forgetDevice();
  for (const name of [PIN, ROLE, READER, OWNER, ADDING, FIRST_JOIN]) localStorage.removeItem(name);
}

/** The role as the gateway answers it now. */
export function saveRole(role: 'owner' | 'member'): void {
  localStorage.setItem(FIRST_JOIN, 'confirmed');
  localStorage.setItem(ROLE, role);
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
  await forgetRequest();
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
      pinGateway(gatewayId, 'owner');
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
  await forgetRequest();
  const pin = pinnedGateway();
  if (pin && toHex(pin) !== toHex(gatewayId)) throw new Error('This browser belongs to another gateway');
  let pending: unknown;
  const state = pin ? localStorage.getItem(FIRST_JOIN) : 'pending';
  return connectBrowser(scan, {
    scan, mode: 'person', gatewayId, gatewayEpoch: EPOCH, closed: signal,
    inviter: 'Gateway owner', machine: location.host,
    // Local consent lease only. The gateway deadline arrives with `begin`.
    expiresAt: Date.now() + IDENTITY_TTL_MS,
    active: () => !signal.aborted,
    async begin(invitation, human, client, nonce) {
      let gatewayTime: GatewayTime | null = null;
      const reply = await send('join/begin', { scan: invitation, human, client, nonce }, signal, undefined, time => { gatewayTime = time; });
      const { epoch, expires_at } = record(reply);
      if (epoch !== EPOCH || typeof expires_at !== 'number') throw new Error('Invalid reply');
      const next = attempt(reply);
      pending = next.attempt;
      return { document: next.document, expiresAt: expires_at, gatewayTime };
    },
    async apply(human, client, name, profile) {
      // Pin first, as in a claim: the reply can get lost. A browser with a pin keeps
      // its role until the gateway accepts.
      const isPinned = pinnedGateway() !== null;
      if (!isPinned) {
        localStorage.setItem(FIRST_JOIN, 'pending');
        pinGateway(gatewayId, 'member');
      }
      const { receipt } = record(await send('join/finish', { attempt: pending, human, client, name, profile }, signal));
      if (!Array.isArray(receipt)) throw new Error('Invalid receipt');
      if (isPinned) pinGateway(gatewayId, 'member');
      return receipt as number[];
    },
  }, module, state === 'confirmed' || state === 'pending' ? state : 'unknown');
}

/** The gateway forgets an unanswered request of a device after this time. */
const APPROVAL_MS = 60_000;

/**
 * Ask to add this browser as a device of the owner. It makes only its own key. The owner
 * compares `number` and approves where the key of the person is. `approved` then logs in.
 */
export async function addDevice(module: WebAssembly.Module, secret: string, signal: AbortSignal):
  Promise<{ number: string; endsAt: number; approved: () => Promise<void> }> {
  if (!/^[0-9a-f]{64}$/.test(secret)) throw new Error('Invalid device link');
  const gatewayId = await currentGateway(signal);
  await forgetRequest();
  const pin = pinnedGateway();
  if (pin && toHex(pin) !== toHex(gatewayId)) throw new Error('This browser belongs to another gateway');
  const own = pin ? null : toHex(crypto.getRandomValues(new Uint8Array(16)));
  if (own) localStorage.setItem(ADDING, own);
  let pending: unknown;
  let endsAt = 0;
  let number: unknown;
  try {
    const { human, proof } = await enrollDevice(module, { gatewayId, gatewayEpoch: EPOCH, closed: signal }, async (client, nonce) => {
      endsAt = Date.now() + APPROVAL_MS;
      const reply = attempt(await send('device/begin', { secret, client, nonce }, signal));
      pending = reply.attempt;
      return reply.document;
    });
    pinOwner(human);
    pinGateway(gatewayId, 'owner');
    ({ number } = record(await send('device/finish', { attempt: pending, proof }, signal)));
    if (typeof number !== 'string' || !/^\d{6}$/.test(number)) throw new Error('Invalid reply');
  } catch (error) {
    if (own) await forgetRequest(own);
    throw error;
  }
  return {
    number, endsAt,
    async approved() {
      for (;;) {
        signal.throwIfAborted();
        try {
          await sharedLogin(module);
          return;
        } catch (error) {
          if (Date.now() >= endsAt) {
            // A lost connection does not say that the owner refused.
            if (own && error instanceof Refused) await forgetRequest(own);
            throw error;
          }
        }
        await within(new Promise(resolve => { setTimeout(resolve, 2_000); }), signal);
      }
    },
  };
}

/** The gateway accepts a ticket for five minutes. Log in again before that. */
const RENEW_MS = 4 * 60_000;
/** A login must end, because other tabs wait for it. */
const LOGIN_MS = 20_000;
/** How long another tab may take to hand over its login. */
const ASK_MS = 100;
/** A login that is refused at this age is not an old one. A new one would not help. */
const YOUNG_MS = 5_000;

interface Login { bearer: string; since: number }

// The gateway keeps one login for each device, and a new one ends the last. So all tabs
// of this browser share it. It goes from tab to tab and never into storage.
let held: Login | null = null;
/** The logins that the gateway refused. A sleeping tab can still offer one. */
const ended = new Set<string>();
let flight: Promise<string> | null = null;
let tabs: BroadcastChannel | null = null;

function isFresh(login: Login | null): login is Login {
  const age = Date.now() - (login?.since ?? Infinity);
  // A clock that moved back proves nothing about the age of the ticket.
  return age >= 0 && age < RENEW_MS;
}

/** Never renew a login in the middle of a one-use agent exchange. */
export function currentAgentLogin(): string | null {
  return isFresh(held) && !ended.has(held.bearer) ? held.bearer : null;
}

const agentListeners = new Set<() => void>();
export function onAgentLoginChange(listener: () => void) {
  agentListeners.add(listener);
  return () => { agentListeners.delete(listener); };
}

function replaceLogin(login: Login | null) {
  const changed = held?.bearer !== login?.bearer;
  held = login;
  if (changed) for (const listener of agentListeners) listener();
}

function hear(data: unknown) {
  if (!data || typeof data !== 'object') return;
  if ('dead' in data) {
    if (typeof data.dead === 'string') ended.add(data.dead);
    if (held?.bearer === data.dead) replaceLogin(null);
    if (isFresh(held)) tabs?.postMessage(held);
    return;
  }
  const { bearer, since } = data as Partial<Login>;
  if (typeof bearer !== 'string' || typeof since !== 'number' || ended.has(bearer)) return;
  const login = { bearer, since };
  if (isFresh(login) && (!isFresh(held) || held.since < since)) replaceLogin(login);
}

/** The login of another tab, if one answers. `dead` is a login that the gateway refused. */
async function askTabs(dead: string | null): Promise<Login | null> {
  if (typeof BroadcastChannel === 'undefined') return null;
  if (!tabs) {
    tabs = new BroadcastChannel('vis.identity.login');
    tabs.onmessage = ({ data }) => hear(data);
  }
  tabs.postMessage({ dead });
  const end = performance.now() + ASK_MS;
  while (!isFresh(held) && performance.now() < end) await new Promise(resolve => { setTimeout(resolve, 10); });
  return isFresh(held) ? held : null;
}

async function renew(module: WebAssembly.Module, dead: string | null): Promise<string> {
  const known = await askTabs(dead);
  if (known) return known.bearer;
  const since = Date.now();
  const end = AbortSignal.timeout(LOGIN_MS);
  const bearer = await within(prove(module, end), end);
  // The gateway knows this device now.
  localStorage.removeItem(ADDING);
  const login = { bearer, since };
  replaceLogin(login);
  tabs?.postMessage(login);
  return bearer;
}

/** The login that all tabs of this browser share. Pass a `refused` one to replace it. */
export function sharedLogin(module: WebAssembly.Module, refused: string | null = null, confirmedEnded = false): Promise<string> {
  let dead: string | null = null;
  if (refused && held?.bearer !== refused) ended.add(refused);
  if (held && held.bearer === refused && (confirmedEnded || Date.now() - held.since >= YOUNG_MS)) {
    ended.add(refused);
    dead = refused;
    replaceLogin(null);
  }
  if (isFresh(held)) return Promise.resolve(held.bearer);
  const work = () => renew(module, dead);
  const locks = typeof navigator === 'undefined' ? undefined : navigator.locks;
  flight ??= (async () => locks ? locks.request('vis.identity.login', { signal: AbortSignal.timeout(LOGIN_MS) }, work) : work())()
    .finally(() => { flight = null; });
  return flight;
}

/** Calls that renew the login when it gets old. Council tickets end with their login. */
export async function signIn(module: WebAssembly.Module, signal: AbortSignal, onRefused?: OnRefused): Promise<Call> {
  await sharedLogin(module);
  signal.throwIfAborted();
  return async (operation, body, receiveTime) => {
    signal.throwIfAborted();
    const bearer = await sharedLogin(module);
    try {
      return await send(operation, body, signal, bearer, receiveTime);
    } catch (error) {
      if (!(error instanceof Refused)) throw error;
      onRefused?.(operation, body);
      if (await isIdentityLoginLive(bearer, signal).catch(() => true)) throw error;
      // A restarted gateway forgot the login. Another tab can still hold it.
      const next = await sharedLogin(module, bearer);
      if (next === bearer) throw error;
      return send(operation, body, signal, next, receiveTime);
    }
  };
}

/** The gateway refuses a call and an ended login in the same way. This call only reads the login. */
export async function isIdentityLoginLive(bearer: string, signal?: AbortSignal): Promise<boolean> {
  try {
    await send('session', {}, signal, bearer);
    return true;
  } catch (error) {
    if (error instanceof Refused) return false;
    throw error;
  }
}

/** Prove the local keys to the pinned gateway. Returns the credential of this login. */
async function prove(module: WebAssembly.Module, signal: AbortSignal): Promise<string> {
  const gatewayId = pinnedGateway();
  const client = gatewayId && await localClientId(module);
  if (!gatewayId || !client) throw new Error('This browser has not joined a gateway');
  let gatewayTime: GatewayTime | null = null;
  const { attempt: pending, document } = attempt(await send('login/begin', { client }, signal, undefined, time => { gatewayTime = time; }));
  // The proof names the pinned gateway. Another gateway cannot use it.
  const proof = await browserLogin(module, { gatewayId, gatewayEpoch: EPOCH, closed: signal, owner: pinnedOwner() }, document, gatewayTime);
  const { ticket } = record(await send('login/finish', {
    attempt: pending, proof: new TextDecoder().decode(proof),
  }, signal));
  if (typeof ticket !== 'string' || !/^[0-9a-f]{128}$/.test(ticket)) throw new Error('Invalid ticket');
  return `Vis-Identity ${toHex(client)}.${ticket}`;
}
