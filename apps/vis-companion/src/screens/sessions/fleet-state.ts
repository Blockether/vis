import { useCallback, useEffect, useLayoutEffect, useRef, useState } from 'react';
import { GatewayClient } from '../../lib/gateway';
import { onWake } from '../../lib/wake';
import { answeredTurnCount, unreadAfterVisit, unreadTurnCount } from '../../lib/unread';
import { reassertBadge, syncBadge } from '../../lib/badge';
import { notifyDesktopFleet } from '../../lib/desktop-notify';
import { rowOffset, topVisibleRow, type ListAnchor } from '../../lib/list-scroll';
import { isMachineHidden, machineOutage } from '../../lib/fleet-outage';
import { useDraftMessages } from '../../lib/draft-messages';
import {
  fleetError,
  fleetRead,
  machineKey,
  reconcileMachines,
  resolveScope,
  sessionRowKey,
  type FleetMachine,
} from '../../lib/fleet';
import type { Session } from '../../lib/wire.generated';
import type { GatewayConn } from '../../lib/types';
import type { Props } from '../SessionsScreen';

const fleetClients = new Map<string, GatewayClient>();

export function clientFor(conn: GatewayConn): GatewayClient {
  const key = `${conn.url}\u0000${conn.token ?? ''}`;
  const existing = fleetClients.get(key);
  if (existing) return existing;
  const client = new GatewayClient({ url: conn.url, token: conn.token });
  fleetClients.set(key, client);
  return client;
}

// Reconcile paired machines with cached rows and remembered outage state.
function hydrateMachines(conns: GatewayConn[], previous: FleetMachine[]): FleetMachine[] {
  return reconcileMachines(conns, previous).map((machine) => {
    if (machine.error !== null) return machine;
    const key = machineKey(machine.conn);
    const outage = machineOutage(key);
    const isHidden = isMachineHidden(key);
    // Cached rows are paint data, not proof of current reachability.
    if (machine.sessions !== null)
      return outage ? { ...machine, error: outage, isRemembered: true, isHidden } : machine;
    const api = clientFor(machine.conn);
    // Seed machine-wide totals alongside cached rows.
    const overview = machine.overview ?? api.cachedProjectsOverview();
    const cached = api.cachedSessions();
    if (!cached && !outage) return overview ? { ...machine, overview } : machine;
    return {
      ...machine,
      sessions: cached ?? null,
      error: outage,
      isRemembered: outage !== null,
      isHidden,
      overview,
    };
  });
}

export function useFleet(
  { conns, subscriptions, isVisible, onUnreachable, primary = null, openSession = null }: Props,
) {
  const openSessionRef = useRef(openSession);
  useLayoutEffect(() => { openSessionRef.current = openSession; }, [openSession]);
  const primaryKey = primary ? machineKey(primary) : null;
  // A machine OWNS its projects: every row belongs to exactly one gateway, and a
  // project only exists inside the machine it lives on. The fleet is therefore
  // one entry per paired machine, seeded from that machine's last known list so
  // returning to this tab repaints the previous frame instantly; the effects
  // below revalidate each machine independently and reconcile on top.
  const [machines, setMachines] = useState<FleetMachine[]>(() => hydrateMachines(conns, []));
  // Exactly one paired machine is always active. The saved primary owns the first
  // scope; if it changes while this mounted screen is behind Settings, it becomes
  // the scope on return. Pressing the selected tab cannot turn it off.
  const [scopePick, setScopePick] = useState<string | null>(
    () => primaryKey ?? (conns[0] ? machineKey(conns[0]) : null),
  );
  const [lastPrimary, setLastPrimary] = useState(primaryKey);
  if (primaryKey !== lastPrimary) {
    setLastPrimary(primaryKey);
    if (primaryKey) setScopePick(primaryKey);
  }
  const scope = resolveScope(machines, scopePick);

  // How far this run has got with the machines on screen. Everything below that has a
  // loading state reads this one value, and a machine's own tile and section read
  // `machineRead` of that machine; see `MachineRead` for the rule it states.
  const fleetState = fleetRead(machines, scope);
  // A failed create belongs to its machine: removing that machine drops the message.
  const [createError, setCreateError] = useState<{ key: string; message: string; missingRoot?: string } | null>(null);
  const listRef = useRef<HTMLDivElement>(null);
  const refreshAnchorRef = useRef<ListAnchor | null>(null);
  const connsRef = useRef(conns);
  // The hub whose fleet stream is live. It carries ONE gateway, so the poll asks it which.
  const subscriptionsRef = useRef(subscriptions);
  const machinesRef = useRef(machines);
  const reachability = useRef(onUnreachable);
  const reportedError = useRef<string | null>(null);
  const reportReachability = useCallback((snapshot: FleetMachine[]) => {
    const error = fleetError(snapshot);
    if (error === reportedError.current) return;
    reportedError.current = error;
    reachability.current?.(error);
  }, []);
  // Reconcile paired machines before a request can complete against the new list.
  useLayoutEffect(() => {
    reachability.current = onUnreachable;
    if (machinesRef.current === machines) return;
    machinesRef.current = machines;
    reportReachability(machines);
  }, [machines, onUnreachable, reportReachability]);
  // Refs mirror the latest props for callbacks that must not re-subscribe on every
  // connection object identity change. Written in an effect so render stays pure.
  useEffect(() => {
    connsRef.current = conns;
    subscriptionsRef.current = subscriptions;
  });
  // Transport identity of the WHOLE fleet: pairing, unpairing or re-tokening a
  // machine reloads it; renaming one never does.
  const fleetKey = conns.map((conn) => `${conn.url}\u0000${conn.token ?? ''}`).join('|');
  // Unsent words this device is holding, keyed by (gateway, session). An EMPTY
  // session that has some is DIRTY: it stays in the list — with a way back into
  // what you wrote, and a way to throw it away — instead of being hidden with
  // the words locked inside it.
  const draftMessages = useDraftMessages(isVisible);

  // The app icon's badge is the SAME tally as the dots on these rows: one per
  // answer this device has not read. It is written from here because this is
  // the only place that sees every machine at once — and said again on wake,
  // because `VisNotify` moved the number while the app was away and told
  // nobody. `syncBadge` also drops the delivered alerts of sessions that have
  // since been read, which is what keeps the extension's count honest.
  useEffect(() => {
    void syncBadge(machines);
  }, [machines]);
  useEffect(() => onWake(() => void reassertBadge()), []);

  // The desktop window receives no push at all, so it raises its own alerts from the fleet it is
  // already polling: a new answer or a new question while the app is open, and nothing on the
  // first pass, because opening the app is not news.
  useEffect(() => {
    void notifyDesktopFleet(machines);
  }, [machines]);

  // Anchor the top visible row around every asynchronous fleet mutation so staggered
  // machine responses cannot move content under the reader.
  const patchMachine = useCallback(
    (key: string, update: (machine: FleetMachine) => FleetMachine) => {
      refreshAnchorRef.current = topVisibleRow(listRef.current);
      // Two gateways can settle in the same frame. Each update starts from the
      // previous answer even when React has not committed it yet.
      const current = machinesRef.current;
      const index = current.findIndex((machine) => machineKey(machine.conn) === key);
      if (index < 0) return;
      const next = update(current[index]);
      if (next === current[index]) return;
      const copy = current.slice();
      copy[index] = next;
      machinesRef.current = copy;
      setMachines(copy);
      reportReachability(copy);
    },
    [reportReachability],
  );

  // Rehydrate connection metadata without refetching rows when labels, IDs or recovered
  // addresses change.
  const fleetFacts = conns
    .map(
      (conn) =>
        `${conn.url}\u0000${conn.label ?? ''}\u0000${conn.id ?? ''}\u0000${(conn.alts ?? []).join(' ')}`,
    )
    .join('|');
  const [previousFleet, setPreviousFleet] = useState({ fleetFacts, fleetKey });
  if (previousFleet.fleetFacts !== fleetFacts || previousFleet.fleetKey !== fleetKey) {
    setPreviousFleet({ fleetFacts, fleetKey });
    setMachines((current) => hydrateMachines(conns, current));
    if (createError && !conns.some((conn) => machineKey(conn) === createError.key)) setCreateError(null);
  }

  useLayoutEffect(() => {
    const anchor = refreshAnchorRef.current;
    const viewport = listRef.current;
    refreshAnchorRef.current = null;
    if (!anchor || !viewport || viewport.scrollTop <= 2) return;
    const offset = rowOffset(viewport, anchor.id);
    if (offset !== null) viewport.scrollTop += offset - anchor.offset;
  }, [machines]);
  return {
    openSessionRef, primaryKey, machines, setScopePick, scope, fleetState, createError, setCreateError,
    listRef, connsRef, subscriptionsRef, machinesRef, fleetKey, draftMessages, patchMachine,
  };
}

export function useReadMarks(
  { openSession = null }: Props,
  { machinesRef, patchMachine }: ReturnType<typeof useFleet>,
) {
  // A visit is local truth before the transcript's gateway read mark reaches this list.
  const [readFloors, setReadFloors] = useState<ReadonlyMap<string, number>>(() => new Map());
  const readFloorsRef = useRef(readFloors);
  // Carry a visit through the list's slower reads, including an in-flight window.
  const noteOpenedRead = useCallback(
    (conn: GatewayConn, session: Session, seen = answeredTurnCount(session)) => {
      const rowKey = sessionRowKey(conn, session.id);
      if ((readFloorsRef.current.get(rowKey) ?? -1) >= seen) return;
      const next = new Map(readFloorsRef.current).set(rowKey, seen);
      readFloorsRef.current = next;
      setReadFloors(next);
      patchMachine(machineKey(conn), (machine) => {
        if (!machine.sessions) return machine;
        const previous = machine.sessions;
        const rows = machine.sessions.map((row) => {
          if (row.id !== session.id) return row;
          const unread = unreadAfterVisit(row, seen);
          return unread < unreadTurnCount(row)
            ? { ...row, is_unread: unread > 0, unread_answers: unread }
            : row;
        });
        return rows.some((row, index) => row !== previous[index])
          ? { ...machine, sessions: rows }
          : machine;
      });
    },
    [patchMachine],
  );
  // Row taps know their page's exact row; deep links use the best cached copy.
  useEffect(() => {
    if (!openSession) return;
    const { conn, sid } = openSession;
    const row =
      machinesRef.current.find((machine) => machineKey(machine.conn) === machineKey(conn))
        ?.sessions?.find((session) => session.id === sid) ?? clientFor(conn).cachedSession(sid);
    if (row) noteOpenedRead(conn, row);
  }, [openSession?.conn, openSession?.sid, noteOpenedRead, machinesRef]);

  // Closing the pane can follow another answer. Use the transcript's latest cached
  // read mark before the list is painted again; do not hide an unseen newer answer.
  const previouslyOpen = useRef(openSession);
  useLayoutEffect(() => {
    const prior = previouslyOpen.current;
    previouslyOpen.current = openSession;
    if (!prior) return;
    if (
      openSession &&
      sessionRowKey(prior.conn, prior.sid) === sessionRowKey(openSession.conn, openSession.sid)
    ) return;
    const cached = clientFor(prior.conn).cachedSession(prior.sid);
    if (cached)
      noteOpenedRead(prior.conn, cached, answeredTurnCount(cached) - unreadTurnCount(cached));
  }, [openSession, noteOpenedRead]);
  return {
    readFloors, readFloorsRef, noteOpenedRead,
  };
}
