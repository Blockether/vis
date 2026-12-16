import { createContext, useContext, useEffect, useState } from 'react';
import type { GatewayClient } from './gateway';
import { SessionEventsContext } from './session-events';
import type { GatewayConn } from './types';

/**
 * Opens another session of the same gateway, with a way back to the one that is open now.
 * The transcript draws the link deep inside memoized rows; only the screen knows the shell.
 * Nothing published means nothing to press: a story or an export leaves the link out.
 */
export const OpenSessionContext = createContext<((sid: string) => void) | null>(null);

export function useOpenSession(): ((sid: string) => void) | null {
  return useContext(OpenSessionContext);
}

type SessionLinks = Pick<GatewayClient, 'cachedSession' | 'cachedSessions' | 'session'>;
export const SessionLinksContext = createContext<SessionLinks | null>(null);

// A prompt and its answer often link the same session. Share only pending reads on this gateway.
const pendingTitles = new WeakMap<SessionLinks, Map<string, Promise<string | undefined>>>();

function readTitle(client: SessionLinks, sid: string) {
  const pending = pendingTitles.get(client) ?? new Map<string, Promise<string | undefined>>();
  const held = pending.get(sid);
  if (held) return held;
  const read = client.session(sid).then((row) => row.title?.trim(), () => undefined)
    .finally(() => pending.delete(sid));
  pending.set(sid, read);
  pendingTitles.set(client, pending);
  return read;
}

export function useSessionLinkTitle(sid: string) {
  const client = useContext(SessionLinksContext);
  const events = useContext(SessionEventsContext);
  const cached = client?.cachedSession(sid)?.title?.trim() ||
    client?.cachedSessions()?.find((row) => row.id === sid)?.title?.trim();
  const [resolved, setResolved] = useState<{ client: SessionLinks; sid: string; title: string }>();
  useEffect(() => {
    if (!client) return;
    let pending = !cached;
    if (pending) void readTitle(client, sid).then((title) => {
      if (pending && title) setResolved({ client, sid, title });
    });
    const off = events?.subscribeFleet((event) => {
      if (event.type !== 'session.title_updated' || typeof event.title !== 'string') return;
      if ((event.titled_session_id ?? event.session_id ?? event.sid) !== sid) return;
      pending = false;
      setResolved({ client, sid, title: event.title.trim() });
    });
    return () => {
      pending = false;
      off?.();
    };
  }, [client, events, sid, cached]);
  return resolved && resolved.client === client && resolved.sid === sid ? resolved.title : cached;
}

/** The session the shell shows, and how it got there. */
export type OpenTarget = {
  conn: GatewayConn;
  sid: string;
  fresh?: boolean;
  /** The nonce of a Talk link: a new value requests hands-free voice once. */
  talk?: string;
  /** The session that opened this one. On a phone it waits under it until the parent is known. */
  from?: string;
  /** The session whose Council reply opened this one: the header leads back to it. */
  returnTo?: string;
};

/**
 * The target after opening `sid`. Only a Council reply leaves a way back. The hash echo of
 * a step opens the same session again: it keeps the opener and the way back.
 */
export function nextOpenTarget(
  current: OpenTarget | null,
  { conn, sid, fresh = false, talk, from, council = false }:
    { conn: GatewayConn; sid: string; fresh?: boolean; talk?: string; from?: string; council?: boolean },
): OpenTarget {
  const same = current?.sid === sid && current.conn.url === conn.url;
  const opener = from ?? (same ? current.from : undefined);
  const returnTo = council ? from : same && !from ? current.returnTo : undefined;
  return {
    conn,
    sid,
    fresh,
    ...(talk ? { talk } : {}),
    ...(opener ? { from: opener } : {}),
    ...(returnTo ? { returnTo } : {}),
  };
}
