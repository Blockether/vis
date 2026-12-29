import { createContext } from 'react';
import { spaceAgentWire, type AuthenticatedSpaceAgentChannel, type SpaceAgentSnapshot } from './space-agent';
import { bounded, spaceAgentTransport } from './space-agent-transport';
import type { SpaceAgentChange, SpaceAgentListing, SpaceAgentPermission } from './wire.generated';

export interface AgentAddress {
  readonly person: string;
  readonly alias: string;
  readonly channel: AuthenticatedSpaceAgentChannel;
  readonly pin: SpaceAgentSnapshot;
}

export interface AgentSession extends Pick<SpaceAgentListing, 'alias' | 'attached'> {
  readonly session: string;
  change(signal: AbortSignal): Promise<void>;
}

export type SendDecision = 'invite' | 'cancel' | 'revoke' | 'accept' | 'decline';
export interface SendPermission extends Omit<SpaceAgentPermission, 'ticket'> {
  decide(action: SendDecision, signal: AbortSignal): Promise<void>;
}

export interface AgentRoster {
  access?(signal: AbortSignal): Promise<readonly SendPermission[]>;
  readonly space: string;
  readonly audience: string;
  readonly agents: readonly AgentAddress[];
  list(signal: AbortSignal): Promise<readonly AgentSession[]>;
}

export interface AgentDirectory {
  current(): AgentRoster | null;
  subscribe(listener: () => void): () => void;
}

export const SpaceAgents = createContext<AgentDirectory | undefined>(undefined);

// Only the embedding host selects sessions and routes. No URL or session ID from chat.
type Action = 'list' | 'attach' | 'detach' | 'discover' | 'ask' | 'read';
type Exchange = (action: Action, init: RequestInit) => Promise<Response>;
export interface AgentHost {
  readonly space: string;
  readonly audience: string;
  readonly own: ReadonlyMap<string, Exchange>;
  readonly peers: readonly Exchange[];
  login(): string | null;
  // Retire this host on any login, room, membership or offer change.
  subscribe(listener: () => void): () => void;
}

function refuse(): never { throw new Error('Unconfirmed Space agent operation.'); }

export async function spaceAgentDirectory(host: AgentHost, signal: AbortSignal): Promise<AgentDirectory> {
  const login = host.login() ?? refuse();
  if (!/^Vis-Identity [0-9a-f]{64}\.[0-9a-f]{128}$/.test(login)) return refuse();
  const listeners = new Set<() => void>();
  let retired = false;
  function retire() {
    retired = true;
    for (const listener of listeners) listener();
  }
  const unsubscribe = host.subscribe(retire);
  function close() { unsubscribe(); retire(); }
  signal.addEventListener('abort', close, { once: true });
  const live = () => !retired && !signal.aborted && host.login() === login;
  const subscribe = (listener: () => void) => {
    listeners.add(listener);
    return () => { listeners.delete(listener); };
  };
  async function post(exchange: Exchange, action: Action, abort: AbortSignal, change?: SpaceAgentChange) {
    if (!live() || abort.aborted) return refuse();
    const response = await exchange(action, {
      method: 'POST', mode: 'same-origin', credentials: 'omit', cache: 'no-store', redirect: 'error', signal: abort,
      headers: { Authorization: login, 'Content-Type': 'application/json' }, body: JSON.stringify(change ?? {}),
    });
    if (!live() || abort.aborted || response.redirected || response.status !== 200) {
      await response.body?.cancel();
      return refuse();
    }
    const bytes = await bounded(response, 64 * 1024);
    if (!live() || abort.aborted) return refuse();
    const value: unknown = JSON.parse(new TextDecoder('utf-8', { fatal: true }).decode(bytes));
    return value;
  }
  async function list(abort: AbortSignal) {
    const rows: AgentSession[] = [];
    for (const [session, exchange] of host.own) {
      const listing = await post(exchange, 'list', abort);
      if (!spaceAgentWire.listing(listing) || listing.audience !== host.audience) return refuse();
      const { alias, attached, ticket } = listing;
      let used = false;
      rows.push({ session, alias, attached, async change(request) {
        if (used) return refuse();
        used = true;
        const result = await post(exchange, attached ? 'detach' : 'attach', request, { ticket });
        if (!spaceAgentWire.changed(result)) return refuse();
      } });
    }
    return rows;
  }
  try {
    const agents: AgentAddress[] = [];
    for (const exchange of host.peers) {
      const row = await post(exchange, 'discover', signal);
      if (!spaceAgentWire.discovery(row) || row.audience !== host.audience || row.offer.space !== host.space) return refuse();
      const pin: SpaceAgentSnapshot = { role: 'member', binding: row.offer, frame: row.offer };
      const channel = spaceAgentTransport({ exchange, subscribe, login: () => live() ? login : null, current: () => live() ? pin : null });
      agents.push({ person: row.human, alias: row.alias, channel, pin });
    }
    const roster = { space: host.space, audience: host.audience, list, agents };
    return { current: () => live() ? roster : null, subscribe };
  } catch (error) {
    signal.removeEventListener('abort', close);
    close();
    throw error;
  }
}
