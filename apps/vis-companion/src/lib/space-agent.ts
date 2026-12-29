import type { SpaceAgentPort } from '../components/SpaceAgent';
import type {
  SpaceAgentAccepted as Accepted, SpaceAgentAsk as Ask, SpaceAgentDecide as Decide,
  SpaceAgentEntry as Entry, SpaceAgentOffer as Offer, SpaceAgentReview as Review,
} from './wire.generated';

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
  decide(request: Decide, pin: SpaceAgentSnapshot): Promise<unknown>;
}

const scopeKeys = ['scope', 'space'] as const;
const targetKeys = [...scopeKeys, 'agent'] as const;
const bindingKeys = [...targetKeys, 'audience'] as const;
const maxSpaceAgentQuestion = 4096;

function fields(value: unknown, required: readonly string[], optional?: string): value is Record<string, unknown> {
  if (!value || typeof value !== 'object') return false;
  const prototype: unknown = Object.getPrototypeOf(value);
  if (prototype !== Object.prototype && prototype !== null) return false;
  return required.every(key => Object.hasOwn(value, key)) && Reflect.ownKeys(value)
    .every(key => typeof key === 'string' && (required.includes(key) || key === optional));
}

function opaque(value: unknown): value is string {
  return typeof value === 'string' && value.length === 64 && !/[^0-9a-f]/.test(value);
}

function scope(value: Record<string, unknown>) {
  return opaque(value.scope) && typeof value.space === 'string' && value.space.length === 38 &&
    value.space.startsWith('space:') && !/[^0-9a-f]/.test(value.space.slice(6));
}

function target(value: Record<string, unknown>) {
  return scope(value) && opaque(value.agent);
}

function binding(value: Record<string, unknown>) {
  if (!target(value) || !Array.isArray(value.audience)) return false;
  const audience: unknown[] = Array.from(value.audience);
  return audience.length >= 2 && audience.every(opaque) && new Set(audience).size === audience.length;
}

function messageId(value: unknown): value is number {
  return typeof value === 'number' && Number.isSafeInteger(value) && value > 0;
}

function optionalMessage(value: Record<string, unknown>) {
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

export const spaceAgentWire = {
  offer(value: unknown): value is Offer {
    return fields(value, bindingKeys, 'message') && binding(value) && optionalMessage(value);
  },
  ask(value: unknown): value is Ask {
    return fields(value, [...targetKeys, 'question'], 'message') && target(value) &&
      isSpaceAgentQuestion(value.question) && optionalMessage(value);
  },
  review(value: unknown): value is Review {
    return fields(value, [...bindingKeys, 'ticket', 'body']) && binding(value) &&
      opaque(value.ticket) && typeof value.body === 'string' && value.body.length > 0;
  },
  decide(value: unknown): value is Decide {
    return fields(value, [...scopeKeys, 'ticket', 'decision']) && scope(value) && opaque(value.ticket) &&
      (value.decision === 'approve' || value.decision === 'reject');
  },
  accepted(value: unknown): value is Accepted {
    return fields(value, [...scopeKeys, 'accepted']) && scope(value) && value.accepted === true;
  },
  entry(value: unknown): value is Entry {
    return fields(value, ['agent', 'id', 'body']) && opaque(value.agent) && messageId(value.id) &&
      typeof value.body === 'string' && value.body.length > 0;
  },
};

function sameScope(left: Accepted | Decide | SpaceAgentBinding | Ask, right: SpaceAgentBinding) {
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

type View = ({ role: 'member'; offer: Offer } | { role: 'owner'; review: Review }) & {
  revision: number;
  port: SpaceAgentPort;
  entries: readonly Entry[];
  sent(): boolean;
};

function boundFrame(pin: SpaceAgentSnapshot) {
  const { binding: expected, frame, role } = pin;
  if (!fields(expected, bindingKeys) || !binding(expected)) return null;
  if (role === 'member' && spaceAgentWire.offer(frame) && sameBinding(frame, expected)) {
    return { role, offer: frame } as const;
  }
  if (role === 'owner' && spaceAgentWire.review(frame) && sameBinding(frame, expected)) {
    return { role, review: frame } as const;
  }
  return null;
}

export function bindSpaceAgent(channel: AuthenticatedSpaceAgentChannel, pin: SpaceAgentSnapshot | null): View | null {
  if (!pin || channel.current() !== pin) return null;
  const view = boundFrame(pin);
  if (!view) return null;
  const target = pin.binding;
  const { sent, revision } = stateFor(channel, pin);
  const key = view.role === 'owner' ? view.review.ticket : `${target.space}/${target.scope}`;
  const entries = (pin.entries ?? []).filter(spaceAgentWire.entry).filter(entry => entry.agent === target.agent);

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
      if (view.role !== 'member' || !spaceAgentWire.ask(request) || !sameTarget(request, target) ||
          request.message !== view.offer.message) {
        throw new Error('Space agent question does not match the offer.');
      }
      claim();
      confirm(await channel.ask(request, pin));
    },
    async decide(request) {
      if (view.role !== 'owner' || !spaceAgentWire.decide(request) || !sameScope(request, target) ||
          request.ticket !== view.review.ticket) {
        throw new Error('Space agent decision does not match the review.');
      }
      claim();
      confirm(await channel.decide(request, pin));
    },
  };
  return { ...view, revision, port, entries, sent: () => sent.has(key) };
}
