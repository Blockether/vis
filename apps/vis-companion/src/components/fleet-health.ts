import { useCallback, useEffect, useLayoutEffect, useRef, useState } from 'react';
import type { GatewayConn } from '../lib/types';
import { GatewayClient, GatewayError } from '../lib/gateway';
import { onWake } from '../lib/wake';

/**
 * Deadline for one reachability check. The platform's TCP timeout can exceed a
 * minute on iOS; the row should offer retry sooner, including when a tunnel stalls.
 */
export const PROBE_TIMEOUT_MS = 9000;

/** How often the sweep re-asks every saved gateway whether it is still there. */
const PROBE_INTERVAL_MS = 6000;

/**
 * How long a verdict counts as EVIDENCE. Past this it is only a memory of a
 * gateway, and a memory must never be painted as a fact: a laptop whose lid
 * closes stops answering without telling anyone, so the last thing this app
 * measured — "online, 50ms" — stays literally true and completely wrong.
 *
 * One sweep period plus one probe deadline is the longest a machine that is
 * still answering can go without a fresh verdict, so anything older than that
 * is not late, it is unknown, and the row says so.
 */
const HEALTH_FRESH_MS = PROBE_INTERVAL_MS + PROBE_TIMEOUT_MS;

export type GwState = 'checking' | 'online' | 'offline' | 'auth';

export interface GwHealth {
  state: GwState;
  retrying?: boolean;
  /** When this verdict was MEASURED. Required: a verdict with no age is a claim. */
  at: number;
  ms?: number;
  /** Why the last probe failed — printed on the row so red is diagnosable. */
  why?: string;
}

/**
 * Last probed verdict per gateway URL, kept for the app's lifetime. Both callers
 * unmount whenever their surface closes; without this, every return would repaint
 * each gateway as a pulsing "Checking…" until the next ping lands.
 *
 * It is a HEAD START, never a source of truth: `isFresh` decides whether an entry
 * may still be shown, so re-entering a surface hours later shows "Checking…" and
 * not the verdict from the last time the machine was alive.
 */
const lastHealth: Record<string, GwHealth> = {};
/** The last address seen for each machine id, so a verdict can follow an address switch. */
const lastUrlById: Record<string, string> = {};

/** Is this verdict recent enough to be shown as the machine's state? */
export function isFresh(h?: GwHealth): h is GwHealth {
  return h != null && Date.now() - h.at < HEALTH_FRESH_MS;
}

/**
 * A red dot with no reason is undiagnosable: "offline" looks identical whether
 * the phone denied local-network access, the tunnel never came up, iOS killed
 * the socket, or the gateway answered with an HTTP error. So the probe reports
 * WHY, and the row prints it.
 *
 * An HTTP answer — any status — proves the address routes here; only a
 * transport failure means the address is unusable from this device.
 */
async function probeOnce(conn: GatewayConn): Promise<{ state: GwState; why?: string }> {
  const ctrl = new AbortController();
  const deadline = setTimeout(() => ctrl.abort(), PROBE_TIMEOUT_MS);
  try {
    await new GatewayClient(conn).health(ctrl.signal);
    return { state: 'online' };
  } catch (e) {
    if (e instanceof GatewayError) {
      // `status === 0` is this client's marker for "no HTTP answer at all" — a
      // transport failure or the deadline above — and it is NOT evidence that
      // the address routes here. Reading it as online painted a dead gateway
      // green with a latency, and, worse, told the shell the gateway had
      // recovered: that un-gated the session list, which failed, which gated it
      // again, mounting and failing thousands of times per second.
      if (e.status === 401) return { state: 'auth' };
      if (e.status > 0) return { state: 'online', why: e.message };
      return { state: 'offline', why: e.message };
    }
    if (ctrl.signal.aborted)
      return { state: 'offline', why: `no answer in ${PROBE_TIMEOUT_MS / 1000}s` };
    return { state: 'offline', why: (e as Error).message || 'network error' };
  } finally {
    clearTimeout(deadline);
  }
}

/**
 * Live reachability for every saved machine: probe on mount, then every 6s, so a
 * list shows which gateways are actually online, offline, or unauthorized — not
 * just which one is selected.
 *
 * `onRecovered` is how the offline gate lifts itself: answering again IS being
 * back, so the caller that put up the gate clears it the moment its own gateway
 * pings, instead of showing a red banner over a green dot.
 */
export function useFleetHealth(
  conns: GatewayConn[],
  watch?: { url?: string | null; onRecovered?: () => void },
): { health: Record<string, GwHealth>; retry: (conn: GatewayConn) => Promise<void> } {
  const [health, setHealth] = useState<Record<string, GwHealth>>(() => ({ ...lastHealth }));
  const probeInFlight = useRef(new Set<string>());

  // The live probe is the ONLY truth about reachability. Refs (not deps) so the
  // 6s sweep below never closes over a stale watched gateway or handler.
  const watchedUrlRef = useRef<string | null>(null);
  const recoverRef = useRef<(() => void) | undefined>(undefined);
  useLayoutEffect(() => {
    watchedUrlRef.current = watch?.url ?? null;
    recoverRef.current = watch?.onRecovered;
  }, [watch]);

  // Deduplicate per machine: a slow address must not block retrying another row.
  const probe = useCallback(async (list: GatewayConn[], forceChecking = false) => {
    // One writer for both the rendered state and the cross-mount cache, so the
    // dots survive leaving and re-entering the surface.
    const remember = (url: string, entry: GwHealth) => {
      lastHealth[url] = entry;
      setHealth((h) => ({ ...h, [url]: entry }));
    };
    await Promise.all(
      list.map(async (conn) => {
        // The app moves a machine to a better address after it proved that address
        // reachable. A fresh verdict of that machine follows it, so its open
        // settings do not hide for a "checking" sweep and lose a running sign-in.
        const before = conn.id ? lastUrlById[conn.id] : undefined;
        if (conn.id) lastUrlById[conn.id] = conn.url;
        const moved = before && before !== conn.url ? lastHealth[before] : undefined;
        if (!lastHealth[conn.url] && isFresh(moved)) remember(conn.url, moved);
        const known = lastHealth[conn.url];
        if (forceChecking || !isFresh(known)) {
          remember(conn.url, { state: 'checking', retrying: forceChecking, at: Date.now() });
        }
        if (probeInFlight.current.has(conn.url)) return;
        probeInFlight.current.add(conn.url);
        const started = Date.now();
        await (async () => {
          const { state, why } = await probeOnce(conn);
          remember(conn.url, {
            state,
            at: Date.now(),
            ms: Date.now() - started,
            ...(why ? { why } : {}),
          });
          // Recovery is declared by a PROBE, never by the memory of one: the
          // offline gate lifts on this call, and lifting it on a remembered
          // "online" put the shell in a mount/fail/gate loop.
          if (state === 'online' && conn.url === watchedUrlRef.current) recoverRef.current?.();
        })().finally(() => {
          probeInFlight.current.delete(conn.url);
        });
      }),
    );
  }, []);

  // `conns` is a fresh array on every parent refresh, and the parent refreshes
  // whenever a gateway answers or fails, so keying this effect on the array
  // identity restarted the interval AND fired an extra sweep per refresh — a
  // dead gateway turned that into a probe storm. Key on the addresses instead
  // and read the live list from a ref.
  const connsRef = useRef(conns);
  useLayoutEffect(() => {
    connsRef.current = conns;
  }, [conns]);
  const connsKey = conns.map((conn) => conn.url).join('\n');
  useEffect(() => {
    if (connsKey === '') return;
    void probe(connsRef.current);
    // No `document.visibilityState` guard: a Capacitor iOS webview keeps
    // reporting `hidden` after the app is already foreground (see `lib/wake`),
    // so that guard skipped the sweep exactly while the reader was looking at
    // the dots. A backgrounded app runs no timers anyway, which is the real
    // reason this does not drain a phone.
    const id = window.setInterval(() => void probe(connsRef.current), PROBE_INTERVAL_MS);
    // A frozen app measures nothing, so every verdict a wake finds is as old as
    // the sleep. Probe on the app's own wake bus rather than waiting out a tick.
    const offWake = onWake(() => void probe(connsRef.current));
    return () => {
      window.clearInterval(id);
      offWake();
    };
  }, [connsKey, probe]);

  const retry = useCallback((conn: GatewayConn) => probe([conn], true), [probe]);
  // The first render at a new address comes before its probe: lend it the fresh
  // verdict of the machine's previous address, as the probe above will.
  const lent = conns.filter((conn) => conn.id && !health[conn.url]);
  if (!lent.length) return { health, retry };
  const shown = { ...health };
  for (const conn of lent) {
    const before = lastUrlById[conn.id!];
    if (before && isFresh(health[before])) shown[conn.url] = health[before];
  }
  return { health: shown, retry };
}
