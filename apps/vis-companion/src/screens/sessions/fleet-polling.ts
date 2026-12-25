import { useCallback, useEffect, useLayoutEffect, useMemo, useRef, useState } from 'react';
import { onTurnSending, onTurnSubmitted } from '../../lib/gateway';
import { onWake } from '../../lib/wake';
import { machineOutage } from '../../lib/fleet-outage';
import { draftMessageHasUnsent } from '../../lib/draft-messages';
import { machineKey } from '../../lib/fleet';
import { clientFor, type useFleet } from './fleet-state';
import type { Session } from '../../lib/wire.generated';
import type { GatewayConn, SseEvent } from '../../lib/types';
import type { useMachineReader, useRetries } from './fleet-reader';
import type { useForget, useProjectUpdates } from './session-actions';
import type { Props } from '../SessionsScreen';

// The frames on the fleet feed: each one is the
// whole truth about one row — the status the next window read would have carried —
// so a list that already holds that row repaints it and reads nothing at all.
// `session.title_updated` arrives on both streams and is the same fact on either.
const FLEET_ROW_EVENTS = new Set(['session.status', 'session.title_updated']);

// A background poll issued right before the OS suspended the webview can never
// settle: it neither resolves nor rejects after the resume. A plain in-flight
// boolean would then stay latched forever and every later refresh would be
// skipped — the list froze until the app was restarted. Anything older than
// this is treated as lost.
const STALE_POLL_MS = 20_000;

// What the reachability poll costs while the fleet stream carries the news instead.
// It stays a net — a stream can stop without saying so — just a slack one, and a
// stream that drops puts the five-second cadence back on the very next tick.
const STREAMED_POLL_MS = 30_000;
const QUIET_POLL_MS = 30_000;
const WAKE_STREAM_WAIT_MS = 100;
// The fleet head does not report every edit on a deeper project page.
const PROJECT_PAGE_CHECK_MS = 60_000;

// A MACHINE PAINTED FROM CACHE HAS NOT BEEN HEARD FROM. Its rows are paint, not proof,
// so its first read of the run is bounded: a closed laptop or a peer that dropped off
// the tailnet blackholes the socket rather than refusing it, and under the request
// deadline alone the cached rows stood behind a solid mark for half a minute while the
// machine was off. Nine seconds of silence is the verdict — the same patience the
// Machines screen gives a health probe — and it is recorded as this device's outage.
const COLD_PROBE_TIMEOUT_MS = 9_000;

export function usePollReader(
  { headCadence, fleetReads, loadMachine }: ReturnType<typeof useMachineReader>,
  { connsRef, machinesRef }: ReturnType<typeof useFleet>,
  { reconnectMachine }: ReturnType<typeof useRetries>,
) {
  const pollStartedAt = useRef<number | null>(null);
  const gatewayRefreshes = useRef(new Set<string>());
  const load = useCallback(
    async (
      signal?: AbortSignal,
      background = false,
      // Which paired machines this load reads. A partial poll skips the streamed one.
      only: (conn: GatewayConn) => boolean = () => true,
      eventGateway?: string,
      onlyIfIdle = false,
    ) => {
      if (eventGateway !== undefined) gatewayRefreshes.current.add(eventGateway);
      if (background) {
        const started = pollStartedAt.current;
        if (started !== null && Date.now() - started < STALE_POLL_MS) return;
        pollStartedAt.current = Date.now();
      }
      // A machine already known dark is not part of this load at all: it is reconnected
      // BESIDE it, so it can neither hold the fleet's refresh open nor repaint a list it
      // is not in.
      const paired = connsRef.current;
      const dark = (conn: GatewayConn) => machineOutage(machineKey(conn)) !== null;
      // A machine that has not answered in THIS run is read under `COLD_PROBE_TIMEOUT_MS`:
      // its cached rows are on screen behind an outline, and the outline must resolve.
      const unconfirmed = (conn: GatewayConn) =>
        machinesRef.current.find((machine) => machineKey(machine.conn) === machineKey(conn))
          ?.answered !== true;
      // The repeat reads only the gateways of the events that came in between.
      let isRepeat = false;
      await (async () => {
        do {
          // Read an event's own gateway, also when the event arrives during a partial poll.
          const queued = background ? new Set(gatewayRefreshes.current) : null;
          if (background) gatewayRefreshes.current.clear();
          const selected = paired.filter((conn) => {
            if (queued?.has(clientFor(conn).base)) return true;
            if (isRepeat || !only(conn)) return false;
            return !onlyIfIdle || ![...fleetReads.current].some((read) =>
              read.key === machineKey(conn) && !read.superseded && !read.signal?.aborted &&
              Date.now() - read.startedAt < STALE_POLL_MS,
            );
          });
          isRepeat = true;
          for (const conn of selected.filter(dark)) reconnectMachine(conn);
          await Promise.all(
            selected
              .filter((conn) => !dark(conn))
              .map((conn) =>
                loadMachine(conn, signal, unconfirmed(conn) ? COLD_PROBE_TIMEOUT_MS : undefined),
              ),
          );
          // A terminal or reconnect during a slow poll still needs one fresh read.
          // Ordinary timer ticks remain droppable, and every response can paint.
        } while (background && gatewayRefreshes.current.size > 0 && !signal?.aborted);
      })().finally(() => {
        if (background) pollStartedAt.current = null;
      });
    },
    [loadMachine, reconnectMachine, connsRef, machinesRef, fleetReads],
  );

  const refreshHeads = useCallback((since: number, only: (conn: GatewayConn) => boolean, signal?: AbortSignal) => {
    void load(signal, false, (conn) => {
      const last = headCadence.current.get(machineKey(conn));
      return only(conn) && (!last || last.round <= since);
    });
  }, [load, headCadence]);
  return {
    load, refreshHeads,
  };
}

export function usePolling(
  { isVisible }: Props,
  { machines, scope, subscriptionsRef, fleetKey, draftMessages }: ReturnType<typeof useFleet>,
  { fleetStreamingRef, cancelWakeRead, lastReady, deferWakeRead }: ReturnType<typeof useStream>,
  { headRound, headCadence }: ReturnType<typeof useMachineReader>,
  { load, refreshHeads }: ReturnType<typeof usePollReader>,
) {
  const [pageCheck, setPageCheck] = useState(0);
  const lastWindowReadAt = useRef(0);
  const activeScope = useRef(scope);
  useLayoutEffect(() => { activeScope.current = scope; }, [scope]);
  // Draft presence changes the gateway-owned order, so reload when it changes.
  const dirtyOverlay = useMemo(
    () =>
      Object.entries(draftMessages)
        .filter(([, message]) => draftMessageHasUnsent(message))
        .map(([key]) => key)
        .sort()
        .join('|'),
    [draftMessages],
  );

  // Prime the list behind an open transcript once, using cached rows when available.
  const hasRows = machines.some((machine) => machine.sessions !== null);
  useEffect(() => {
    if (isVisible || hasRows) return;
    const controller = new AbortController();
    void load(controller.signal);
    return () => controller.abort();
  }, [fleetKey, hasRows, isVisible, load]);

  // Behind an open transcript this screen is mounted but invisible, and a list
  // nobody can see must not do fleet-wide work: this poll refetched every machine
  // every 5s and re-ran the filter and the sort of the whole fleet — under the
  // composer the reader was typing in. Becoming visible re-runs the effect, whose
  // first act is a full load, so the rows are fresh the moment they are back on
  // the glass.
  useEffect(() => {
    if (!isVisible) return;
    const controller = new AbortController();
    const refreshLiveStates = () => {
      const now = Date.now();
      const streamed = subscriptionsRef.current?.gatewayUrl;
      const checkStreamed = !fleetStreamingRef.current || now - lastWindowReadAt.current >= STREAMED_POLL_MS;
      if (checkStreamed) lastWindowReadAt.current = now;
      void load(controller.signal, true, (conn) => {
        if (clientFor(conn).base === streamed) return checkStreamed;
        const key = machineKey(conn);
        const cadence = headCadence.current.get(key);
        return key === activeScope.current || !cadence || cadence.unchanged < 3 ||
          now - cadence.startedAt >= QUIET_POLL_MS;
      }, undefined, true);
    };

    void load(controller.signal);
    lastWindowReadAt.current = Date.now();
    // The session-list request is also the reachability check. Drop overlapping polls
    // and do not trust mobile `visibilityState` as the sole visibility signal.
    const timer = window.setInterval(refreshLiveStates, 5_000);
    const stopWake = onWake(() => {
      // A stream ready after wake can do the active head read. If it never
      // arrives, HTTP still refreshes that machine without waiting for SSE.
      const now = Date.now();
      lastWindowReadAt.current = now;
      const streamed = subscriptionsRef.current?.gatewayUrl;
      const isStreamed = (conn: GatewayConn) => clientFor(conn).base === streamed;
      const since = headRound.current;
      refreshHeads(since, (conn) => !isStreamed(conn), controller.signal);
      cancelWakeRead();
      const ready = lastReady.current;
      if (ready && ready.gateway === streamed && ready.at >= now - 300) return;
      if (streamed) deferWakeRead(() => {
        refreshHeads(since, isStreamed, controller.signal);
      });
    });
    return () => {
      controller.abort();
      cancelWakeRead();
      window.clearInterval(timer);
      stopWake();
    };
  }, [dirtyOverlay, fleetKey, isVisible, load, refreshHeads, subscriptionsRef, fleetStreamingRef, headCadence, headRound, cancelWakeRead, lastReady, deferWakeRead]);

  useEffect(() => {
    if (!isVisible) return;
    const timer = window.setInterval(() => setPageCheck((check) => check + 1), PROJECT_PAGE_CHECK_MS);
    return () => window.clearInterval(timer);
  }, [isVisible]);
  return {
    pageCheck,
  };
}

export function useStream(
  { subscriptions, isVisible }: Props,
  { headRound, sendingRows, fleetReads, loadMachine }: ReturnType<typeof useMachineReader>,
  { connsRef, machinesRef, patchMachine }: ReturnType<typeof useFleet>,
  { nudgeProject }: ReturnType<typeof useProjectUpdates>,
  { load, refreshHeads }: ReturnType<typeof usePollReader>,
  { forgetSessions }: ReturnType<typeof useForget>,
) {
  // Is the gateway pushing this list its fleet status, and when did the window last
  // cost a read? Refs, not state: the poll reads them on its own tick, and a cadence
  // must not re-run the effect that owns the timer.
  const fleetStreamingRef = useRef(false);
  const wakeHeadFallback = useRef<number | undefined>(undefined);
  const lastReady = useRef<{ gateway: string; at: number } | null>(null);
  const cancelWakeRead = useCallback(() => window.clearTimeout(wakeHeadFallback.current), []);
  const deferWakeRead = useCallback((read: () => void) => {
    wakeHeadFallback.current = window.setTimeout(read, WAKE_STREAM_WAIT_MS);
  }, []);
  // Titles and badges can update in place. Starting a run changes its rank, so
  // refresh the canonical window as well. A settled frame also needs that read to
  // warm the finished transcript before replacing LIVE with NEW.
  const applyFleetFrame = useCallback(
    (event: SseEvent, gateway: string): boolean => {
      // A copied title frame lives in every watched session's replay ring. Its
      // `session_id` names that ring; `titled_session_id` names the row that changed.
      const sid =
        typeof event.titled_session_id === 'string'
          ? event.titled_session_id
          : typeof event.session_id === 'string'
            ? event.session_id
            : typeof event.sid === 'string'
              ? event.sid
              : '';
      if (!sid) return false;
      const keys = new Set(connsRef.current
        .filter((conn) => clientFor(conn).base === gateway)
        .map(machineKey));
      const holders = machinesRef.current.filter((machine) =>
        keys.has(machineKey(machine.conn)) && machine.sessions?.some((row) => row.id === sid),
      );
      let update: Partial<Session>;
      if (event.type === 'session.status') {
        if (typeof event.is_live !== 'boolean') return false;
        const isSettling = !event.is_live && holders.some((machine) =>
          machine.sessions?.some((row) => row.id === sid && row.live === true),
        );
        if (isSettling) {
          for (const { key, updates } of fleetReads.current) {
            if (keys.has(key)) updates.set(sid, null);
          }
          return false;
        }
        update = {
          live: event.is_live,
          is_awaiting_input: event.is_awaiting_input === true,
          awaiting_input_count:
            typeof event.awaiting_input_count === 'number' ? event.awaiting_input_count : 0,
          current_turn_id: typeof event.current_turn_id === 'string' ? event.current_turn_id : null,
        };
      } else if (typeof event.title === 'string' && event.title.length > 0) {
        update = { title: event.title };
      } else {
        return false;
      }
      for (const { key, updates } of fleetReads.current) {
        if (!keys.has(key)) continue;
        const previous = updates.get(sid);
        if (previous !== null || event.type === 'session.status')
          updates.set(sid, { ...previous, ...update });
      }
      const orderChanged =
        event.type === 'session.status' &&
        holders.some((machine) =>
          machine.sessions?.some((row) => row.id === sid && (row.live === true) !== update.live),
        );
      for (const machine of holders)
        patchMachine(machineKey(machine.conn), (current) =>
          current.sessions
            ? {
                ...current,
                sessions: current.sessions.map((row) =>
                  row.id === sid ? { ...row, ...update } : row,
                ),
              }
            : current,
        );
      return holders.length > 0 && !orderChanged;
    },
    [patchMachine, connsRef, machinesRef, fleetReads],
  );

  const refreshGateway = useCallback(
    (gateway: string) => {
      void load(undefined, true, () => false, gateway);
    },
    [load],
  );

  // A NEW SESSION ORDER MOVES EVERY ROW: read the window and each project page again.
  const rereadOrder = useCallback(
    async (gateway: string) => {
      const machine = machinesRef.current.find((held) => clientFor(held.conn).base === gateway);
      if (!machine) return;
      await loadMachine(machine.conn);
      const key = machineKey(machine.conn);
      for (const project of clientFor(machine.conn).projectsOverview()?.projects ?? [])
        if (project.root) nudgeProject(key, project.root);
    },
    [loadMachine, nudgeProject, machinesRef],
  );

  useEffect(() => {
    // Same rule as the poll above: a lifecycle event does not repaint a list nobody is
    // looking at. Two kinds still read the order behind an open session, once each: a
    // turn that ends moves its row out of the running band, and a setting can change the
    // order. A phone then shows the new order before the list, so a tap cannot land on a
    // row that moves under it.
    if (!subscriptions) return;
    let refreshTimer: number | null = null;
    let readyTimer: number | undefined;
    const readWindow = () => {
      if (refreshTimer !== null) window.clearTimeout(refreshTimer);
      // Coalesce lifecycle bursts, then ask the gateway for its canonical order.
      refreshTimer = window.setTimeout(() => refreshGateway(subscriptions.gatewayUrl), 120);
    };
    const stopState = subscriptions.subscribeFleetState((streaming) => {
      fleetStreamingRef.current = streaming;
    });
    const unsubscribe = subscriptions.subscribeFleet((event) => {
      if (event.type === 'settings.changed') {
        void rereadOrder(subscriptions.gatewayUrl);
        return;
      }
      if (!isVisible) {
        if (event.type === 'session.status' && event.is_live === false) readWindow();
        return;
      }
      // Ready is sent after the server registered this subscriber. An HTTP open
      // alone can precede registration, and reconnects carry no replay.
      if (event.type === 'stream.ready') {
        const since = headRound.current;
        lastReady.current = { gateway: subscriptions.gatewayUrl, at: Date.now() };
        window.clearTimeout(wakeHeadFallback.current);
        window.clearTimeout(readyTimer);
        readyTimer = window.setTimeout(() => {
          refreshHeads(since, (conn) => clientFor(conn).base === subscriptions.gatewayUrl);
        }, 120);
        return;
      }
      if (event.type === 'event.elided') {
        readWindow();
        return;
      }
      if (event.type === 'session.deleted') {
        const sid = event.session_id ?? event.sid;
        if (!sid) return;
        for (const machine of machinesRef.current) {
          if (clientFor(machine.conn).base === subscriptions.gatewayUrl) {
            forgetSessions(machine.conn, [sid]);
          }
        }
        return;
      }
      // A created or forked session is a row this list does not hold yet, also when
      // another client made it. The frame names its project root: read the window
      // quietly for the totals, then only that project. Else read the whole window.
      if (event.type === 'session.created') {
        const root = (event as { root?: unknown }).root;
        const machine = machinesRef.current.find(
          (held) => clientFor(held.conn).base === subscriptions.gatewayUrl,
        );
        const known =
          typeof root === 'string' &&
          root !== '' &&
          machine?.overview?.projects.some((project) => project.root === root) === true;
        if (!machine || !known) {
          readWindow();
          return;
        }
        const key = machineKey(machine.conn);
        void loadMachine(machine.conn, undefined, undefined, true).then(() => nudgeProject(key, root));
        return;
      }
      if (FLEET_ROW_EVENTS.has(event.type)) {
        if (!applyFleetFrame(event, subscriptions.gatewayUrl)) readWindow();
        return;
      }
    });
    return () => {
      unsubscribe();
      stopState();
      fleetStreamingRef.current = false;
      if (refreshTimer !== null) window.clearTimeout(refreshTimer);
      window.clearTimeout(readyTimer);
    };
  }, [
    headRound, machinesRef,
    applyFleetFrame,
    forgetSessions,
    isVisible,
    loadMachine,
    nudgeProject,
    refreshGateway,
    refreshHeads,
    rereadOrder,
    subscriptions,
  ]);

  // A SENT MESSAGE MOVES ITS ROW AT ONCE, also behind the open session. The gateway
  // ranks a session by its newest message as soon as it accepts it, so read the window
  // now: the reader goes back to a list that already shows the new order. This is one
  // read for each message, not a poll, so a hidden list still does no repeated work.
  useEffect(
    () =>
      onTurnSubmitted((sid, gateway) => {
        sendingRows.current.delete(`${gateway}\u0000${sid}`);
        refreshGateway(gateway);
      }),
    [refreshGateway, sendingRows],
  );

  // A message has no gateway turn until the gateway starts it, seconds later, or
  // minutes when a phone uploads a recording first. Its row shows LIVE at once; a
  // failed message reads the gateway's own state back.
  useEffect(
    () =>
      onTurnSending((sid, gateway, isSending) => {
        const key = `${gateway}\u0000${sid}`;
        if (!isSending) {
          sendingRows.current.delete(key);
          refreshGateway(gateway);
          return;
        }
        sendingRows.current.add(key);
        applyFleetFrame({ type: 'session.status', session_id: sid, is_live: true }, gateway);
      }),
    [applyFleetFrame, refreshGateway, sendingRows],
  );
  return {
    fleetStreamingRef, cancelWakeRead, lastReady, deferWakeRead,
  };
}
