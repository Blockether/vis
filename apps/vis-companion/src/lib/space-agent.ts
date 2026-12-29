import type { SpaceAgentPort } from '../components/SpaceAgent';
import type {
  SpaceAgentAccepted as Accepted, SpaceAgentAsk as Ask, SpaceAgentEntry as Entry,
  SpaceAgentFile, SpaceAgentOffer as Offer, SpaceAgentListing, SpaceAgentChanged, SpaceAgentDiscovery, SpaceAgentCatalog, SpaceAgentOwn, SpaceAgentAccess, SpaceAgentPermission,
} from './wire.generated';

import type { Unchecked } from './unchecked';

export interface SpaceAgentBinding {
  readonly scope: string;
  readonly space: string;
  readonly agent: string;
  readonly audience: readonly string[];
}

export interface SpaceAgentSnapshot {
  readonly role: 'member' | 'owner';
  readonly binding: SpaceAgentBinding;
  readonly frame: unknown;
  readonly entries?: readonly unknown[];
}

export interface AuthenticatedSpaceAgentChannel {
  // The trusted channel replaces immutable snapshots on changes and never reuses a retired snapshot.
  // Return null when unauthenticated. Entries must already belong to this authenticated scope.
  current(): SpaceAgentSnapshot | null;
  subscribe(listener: () => void): () => void;
  // The second argument is a local pin, not wire data. Implementations must reject retired pins.
  ask(request: Ask, pin: SpaceAgentSnapshot): Promise<unknown>;
  // Read only a listed file in the pinned history. Reject retired pins and honor cancellation.
  read(message: number, index: number, pin: SpaceAgentSnapshot, signal: AbortSignal): Promise<Blob>;
}

const scopeKeys = ['scope', 'space'] as const;
const targetKeys = [...scopeKeys, 'agent'] as const;
const bindingKeys = [...targetKeys, 'audience'] as const;
const maxSpaceAgentQuestion = 4096;
const maxSpaceAgentFiles = 8;
const maxFileBytes = 1024 * 1024;

/** `value` has each key of `required`, maybe `optional`, and no other key. */
function fields<T>(value: unknown, required: readonly (keyof T & string)[], optional?: keyof T & string): value is Unchecked<T> {
  if (!value || typeof value !== 'object') return false;
  const prototype: unknown = Object.getPrototypeOf(value);
  if (prototype !== Object.prototype && prototype !== null) return false;
  return required.every(key => Object.hasOwn(value, key)) && Reflect.ownKeys(value)
    .every(key => key === optional || required.some(name => name === key));
}

function opaque(value: unknown): value is string {
  return typeof value === 'string' && value.length === 64 && !/[^0-9a-f]/.test(value);
}

function scope(value: Unchecked<Pick<SpaceAgentBinding, 'scope' | 'space'>>) {
  return opaque(value.scope) && typeof value.space === 'string' && value.space.length === 38 &&
    value.space.startsWith('space:') && !/[^0-9a-f]/.test(value.space.slice(6));
}

function target(value: Unchecked<Pick<SpaceAgentBinding, 'scope' | 'space' | 'agent'>>) {
  return scope(value) && opaque(value.agent);
}

function binding(value: Unchecked<SpaceAgentBinding>) {
  if (!target(value) || !Array.isArray(value.audience)) return false;
  const audience: unknown[] = Array.from(value.audience);
  return audience.length >= 2 && audience.every(opaque) && new Set(audience).size === audience.length;
}

function messageId(value: unknown): value is number {
  return typeof value === 'number' && Number.isSafeInteger(value) && value > 0;
}

function optionalMessage(value: Unchecked<Pick<Ask, 'message'>>) {
  return !Object.hasOwn(value, 'message') || messageId(value.message);
}

export function isSpaceAgentQuestion(value: unknown): value is string {
  if (typeof value !== 'string') return false;
  let length = 0;
  for (const scalar of value) {
    // String iteration combines valid pairs but preserves lone UTF-16 surrogates.
    const first = scalar.charCodeAt(0);
    if (scalar.length === 1 && first >= 0xd800 && first <= 0xdfff) return false;
    if (++length > maxSpaceAgentQuestion) return false;
  }
  // Match Rust trim, which uses Unicode White_Space rather than JavaScript trim.
  return /\P{White_Space}/u.test(value);
}

// Match the Rust store's UTF-8 byte limit and Unicode scalar/control rules.
const metadataEncoder = new TextEncoder();
function isMetadataText(value: unknown): value is string {
  return typeof value === 'string' && value.length <= 255 && !/[\p{Cc}\p{Cs}]/u.test(value) &&
    metadataEncoder.encode(value).length <= 255;
}

function isSpaceAgentFile(value: unknown): value is SpaceAgentFile {
  return fields<SpaceAgentFile>(value, ['name', 'media_type', 'size']) && isMetadataText(value.name) && value.name.length > 0 &&
    !/^\p{White_Space}|\p{White_Space}$/u.test(value.name) && !value.name.endsWith('.') && !/[\\/:]/u.test(value.name) &&
    isMetadataText(value.media_type) && /\P{White_Space}/u.test(value.media_type) &&
    typeof value.size === 'number' && Number.isInteger(value.size) && value.size >= 0 && value.size <= maxFileBytes;
}

function validFiles(value: unknown) {
  if (!Array.isArray(value) || value.length === 0 || value.length > maxSpaceAgentFiles) return false;
  const names = new Set<string>();
  let remaining = maxFileBytes;
  for (const file of value) {
    if (!isSpaceAgentFile(file) || names.has(file.name) || file.size > remaining) return false;
    names.add(file.name);
    remaining -= file.size;
  }
  return true;
}

function alias(value: unknown): value is string {
  return typeof value === 'string' && /^[A-Za-z0-9][A-Za-z0-9_-]{0,47}$/.test(value);
}

export const spaceAgentWire = {
  access(value: unknown): value is SpaceAgentAccess {
    if (!fields<SpaceAgentAccess>(value, ['audience', 'rows']) || !opaque(value.audience) || !Array.isArray(value.rows)) return false;
    const tickets = new Set<string>();
    for (const row of value.rows) {
      if (!fields<SpaceAgentPermission>(row, ['ticket', 'alias', 'human', 'kind']) || !alias(row.alias) ||
        !opaque(row.human) || !opaque(row.ticket) || tickets.has(row.ticket) ||
        !(row.kind === 'propose' || row.kind === 'pending' || row.kind === 'granted' || row.kind === 'invited')) return false;
      tickets.add(row.ticket);
    }
    return true;
  },
  catalog(value: unknown): value is SpaceAgentCatalog {
    if (!fields<SpaceAgentCatalog>(value, ['audience', 'own', 'peers']) || !opaque(value.audience) ||
      !Array.isArray(value.peers) || !Array.isArray(value.own) || !value.peers.every(opaque)) return false;
    const handles = new Set(value.peers);
    const sessions = new Set<string>();
    if (handles.size !== value.peers.length) return false;
    for (const item of value.own) {
      if (!fields<SpaceAgentOwn>(item, ['handle', 'session']) || !opaque(item.handle) ||
        typeof item.session !== 'string' || !item.session || sessions.has(item.session) || handles.has(item.handle)) return false;
      handles.add(item.handle);
      sessions.add(item.session);
    }
    return true;
  },
  listing(value: unknown): value is SpaceAgentListing {
    return fields<SpaceAgentListing>(value, ['ticket', 'alias', 'attached', 'audience']) && opaque(value.ticket) &&
      alias(value.alias) && typeof value.attached === 'boolean' && opaque(value.audience);
  },
  changed(value: unknown): value is SpaceAgentChanged {
    return fields<SpaceAgentChanged>(value, ['accepted']) && value.accepted === true;
  },
  discovery(value: unknown): value is SpaceAgentDiscovery {
    return fields<SpaceAgentDiscovery>(value, ['human', 'alias', 'offer', 'audience']) && opaque(value.human) &&
      alias(value.alias) && opaque(value.audience) && spaceAgentWire.offer(value.offer) && value.offer.message === undefined;
  },
  offer(value: unknown): value is Offer {
    return fields<Offer>(value, bindingKeys, 'message') && binding(value) && optionalMessage(value);
  },
  ask(value: unknown): value is Ask {
    return fields<Ask>(value, [...targetKeys, 'question'], 'message') && target(value) &&
      isSpaceAgentQuestion(value.question) && optionalMessage(value);
  },
  ownerView(value: unknown): value is SpaceAgentBinding {
    return fields<SpaceAgentBinding>(value, bindingKeys) && binding(value);
  },
  accepted(value: unknown): value is Accepted {
    return fields<Accepted>(value, [...scopeKeys, 'accepted']) && scope(value) && value.accepted === true;
  },
  entry(value: unknown): value is Entry {
    return fields<Entry>(value, ['agent', 'id', 'body'], 'files') && opaque(value.agent) && messageId(value.id) &&
      typeof value.body === 'string' && value.body.length > 0 &&
      (!Object.hasOwn(value, 'files') || validFiles(value.files));
  },
};

function sameScope(left: Accepted | SpaceAgentBinding | Ask, right: SpaceAgentBinding) {
  return left.scope === right.scope && left.space === right.space;
}

function sameTarget(left: SpaceAgentBinding | Ask, right: SpaceAgentBinding) {
  return sameScope(left, right) && left.agent === right.agent;
}

function sameBinding(left: SpaceAgentBinding, right: SpaceAgentBinding) {
  return sameTarget(left, right) && left.audience.length === right.audience.length &&
    left.audience.every((id, index) => id === right.audience[index]);
}

interface ChannelState {
  sent: Set<string>;
  revisions: WeakMap<SpaceAgentSnapshot, number>;
}

const channels = new WeakMap<AuthenticatedSpaceAgentChannel, ChannelState>();
let nextRevision = 0;

function stateFor(channel: AuthenticatedSpaceAgentChannel, pin: SpaceAgentSnapshot) {
  let state = channels.get(channel);
  if (!state) {
    state = { sent: new Set(), revisions: new WeakMap() };
    channels.set(channel, state);
  }
  let revision = state.revisions.get(pin);
  if (revision === undefined) state.revisions.set(pin, revision = ++nextRevision);
  return { sent: state.sent, revision };
}

export type SpaceAgentFileReader = (message: number, index: number, file: SpaceAgentFile, signal: AbortSignal) => Promise<Blob>;

type View = { revision: number; entries: readonly Entry[]; readFile: SpaceAgentFileReader } & (
  | { role: 'member'; offer: Offer; port: SpaceAgentPort; sent(): boolean }
  | { role: 'owner'; ownerView: SpaceAgentBinding }
);

export function boundFrame(pin: SpaceAgentSnapshot) {
  const { binding: expected, frame, role } = pin;
  if (!spaceAgentWire.ownerView(expected)) return null;
  if (role === 'member' && spaceAgentWire.offer(frame) && sameBinding(frame, expected)) {
    return { role, offer: frame } as const;
  }
  if (role === 'owner' && spaceAgentWire.ownerView(frame) && sameBinding(frame, expected)) {
    return { role, ownerView: frame } as const;
  }
  return null;
}

export function bindSpaceAgent(channel: AuthenticatedSpaceAgentChannel, pin: SpaceAgentSnapshot | null): View | null {
  if (!pin || channel.current() !== pin) return null;
  const view = boundFrame(pin);
  if (!view) return null;
  const target = pin.binding;
  const { sent, revision } = stateFor(channel, pin);
  const entries = (pin.entries ?? []).filter(spaceAgentWire.entry).filter(entry => entry.agent === target.agent);
  const readFile: SpaceAgentFileReader = async (message, index, file, signal) => {
    function checkAccess() {
      signal.throwIfAborted();
      if (channel.current() !== pin) throw new Error('Space agent history is not current.');
    }

    checkAccess();
    const matching = entries.filter(entry => entry.id === message);
    const listed = Number.isSafeInteger(index) && index >= 0 && matching.length === 1
      ? matching[0]?.files?.[index] : undefined;
    if (!listed || !isSpaceAgentFile(file) || listed.name !== file.name ||
        listed.media_type !== file.media_type || listed.size !== file.size) {
      throw new Error('Attachment does not match the published reply.');
    }

    const blob = await channel.read(message, index, pin, signal);
    checkAccess();
    if (!(blob instanceof Blob) || blob.size !== listed.size || blob.type !== new Blob([], { type: listed.media_type }).type) {
      throw new Error('Attachment does not match its published metadata.');
    }
    return blob;
  };
  if (view.role === 'owner') return { ...view, revision, entries, readFile };

  const key = `${target.space}/${target.scope}`;

  function claim() {
    if (channel.current() !== pin || sent.has(key)) throw new Error('Space agent action is not current.');
    // An unconfirmed outcome is not safe to retry. Keep the claim for this channel's lifetime.
    sent.add(key);
  }

  function confirm(reply: unknown) {
    if (channel.current() !== pin || !spaceAgentWire.accepted(reply) || !sameScope(reply, target)) {
      throw new Error('Space agent outcome is not confirmed.');
    }
  }

  const port: SpaceAgentPort = {
    async ask(request) {
      if (!spaceAgentWire.ask(request) || !sameTarget(request, target) || request.message !== view.offer.message) {
        throw new Error('Space agent question does not match the offer.');
      }
      claim();
      confirm(await channel.ask(request, pin));
    },
  };
  return { ...view, revision, port, entries, readFile, sent: () => sent.has(key) };
}
