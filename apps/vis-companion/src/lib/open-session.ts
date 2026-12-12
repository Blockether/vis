import { createContext, useContext } from 'react';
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
