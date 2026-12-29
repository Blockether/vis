import { useEffect, useState } from 'react';
import { readerAt } from './identity-transport';
import { spaceAgentWire } from './space-agent';
import { spaceAgentDirectory, type AgentDirectory, type AgentHost, type SendPermission, type SendDecision } from './space-agent-directory';
import { bounded } from './space-agent-transport';
import type { SpaceAgentRoom, SpaceAgentChange } from './wire.generated';

const base = '/v1/identity/agents';
type Key = Pick<AgentHost, 'space' | 'audience' | 'login'>;

interface Cached extends AgentDirectory { readonly fingerprint: string }

export async function loadAgentDirectory(key: Key, signal: AbortSignal, prior?: Cached): Promise<Cached | undefined> {
  if (location.protocol !== 'https:' || signal.aborted) return;
  const login = key.login() ?? '';
  if (!login || !/^Vis-Identity [0-9a-f]{64}\.[0-9a-f]{128}$/.test(login)) return;
  const live = () => !signal.aborted && key.login() === login;
  const room: SpaceAgentRoom = { space: key.space };
  async function post(action: 'catalog' | 'access' | SendDecision, body: SpaceAgentRoom | SpaceAgentChange, abort: AbortSignal) {
    if (!live() || abort.aborted) throw new Error('Agent access expired.');
    const response = await fetch(`${base}/${action}`, {
      method: 'POST', mode: 'same-origin', credentials: 'omit', cache: 'no-store', redirect: 'error', signal: abort,
      headers: { Authorization: login, 'Content-Type': 'application/json' }, body: JSON.stringify(body),
    });
    if (action === 'catalog' && response.status === 404) return;
    if (response.status !== 200 || response.redirected || !live()) throw new Error('Agent catalog unavailable.');
    const bytes = await bounded(response, 64 * 1024);
    if (!live() || abort.aborted) throw new Error('Agent access expired.');
    const result: unknown = JSON.parse(new TextDecoder('utf-8', { fatal: true }).decode(bytes));
    return result;
  }
  const value = await post('catalog', room, signal);
  if (value === undefined) return;
  if (!live() || !spaceAgentWire.catalog(value) || value.audience !== key.audience) throw new Error('Agent catalog changed.');
  const fingerprint = JSON.stringify(value);
  if (prior?.fingerprint === fingerprint && prior.current()) return prior;
  function exchange(handle: string): AgentHost['peers'][number] {
    return (action, init) => fetch(`${base}/${handle}/${action}`, init);
  }
  async function access(abort: AbortSignal): Promise<SendPermission[]> {
    const permissions = await post('access', room, abort);
    if (!spaceAgentWire.access(permissions) || permissions.audience !== key.audience) throw new Error('Send access changed.');
    return permissions.rows.map(({ ticket, alias, human, kind }) => {
      let used = false;
      return { alias, human, kind, async decide(action: SendDecision, request: AbortSignal) {
        const allowed = kind === 'invited' ? action === 'accept' || action === 'decline'
          : action === ({ propose: 'invite', pending: 'cancel', granted: 'revoke' } as const)[kind];
        if (used || !allowed) throw new Error('Review Send access again.');
        used = true;
        if (!spaceAgentWire.changed(await post(action, { ticket }, request))) throw new Error('Send access not confirmed.');
      } };
    });
  }
  const directory = await spaceAgentDirectory({ ...key, login: () => live() ? login : null,
    own: new Map(value.own.map(({ session, handle }) => [session, exchange(handle)])),
    peers: value.peers.map(exchange), subscribe: () => () => {},
  }, signal);
  const current = directory.current();
  if (!current) return;
  const roster = { ...current, access };
  return { fingerprint, subscribe: directory.subscribe, current: () => directory.current() === current ? roster : null };
}

async function watch(space: string, audience: string, reader: string, signal: AbortSignal,
  publish: (value: AgentDirectory | undefined) => void) {
  const { currentAgentLogin, onAgentLoginChange } = await import('./identity-client');
  if (signal.aborted) return;
  const login = () => readerAt(location.origin) === reader ? currentAgentLogin() : null;
  let active: AbortController | undefined;
  let loading: AbortController | undefined;
  let saved: Cached | undefined;
  function retire() {
    active?.abort();
    saved = undefined;
    publish(undefined);
  }
  async function refresh(force: boolean) {
    if (signal.aborted || (!force && loading)) return;
    loading?.abort();
    const request = new AbortController();
    loading = request;
    try {
      const directory = await loadAgentDirectory({ space, audience, login }, request.signal, force ? undefined : saved);
      if (request.signal.aborted) return;
      if (directory && directory === saved) {
        request.abort();
        return;
      }
      active?.abort();
      active = request;
      saved = directory;
      publish(directory);
    } catch {
      if (!request.signal.aborted) retire();
    } finally {
      if (loading === request) loading = undefined;
    }
  }
  const unsubscribe = onAgentLoginChange(() => { retire(); void refresh(true); });
  const timer = window.setInterval(() => { if (!document.hidden) void refresh(false); }, 10_000);
  signal.addEventListener('abort', () => {
    unsubscribe();
    window.clearInterval(timer);
    loading?.abort();
    active?.abort();
  }, { once: true });
  await refresh(true);
}

export function useAgentCatalog(space: string, audience: string | undefined, revision: number) {
  const [directory, setDirectory] = useState<AgentDirectory>();
  useEffect(() => {
    if (import.meta.env.VITE_VIS_SPACE_AGENTS !== '1' || !audience || location.protocol !== 'https:') return;
    const reader = readerAt(location.origin);
    if (!reader) return;
    const lifetime = new AbortController();
    const { signal } = lifetime;
    function publish(next?: AgentDirectory) {
      if (!signal.aborted) setDirectory(next);
    }
    void watch(space, audience, reader, signal, publish).catch(() => publish());
    return () => lifetime.abort();
  }, [space, audience, revision]);
  return directory;
}
