import { useCallback, useEffect, useRef, useState } from 'react';
import { clientFor } from '../../lib/gateway';
import type { Session } from '../../lib/wire.generated';
import type { GatewayConn } from '../../lib/types';
import { unreadAfterVisit, unreadTurnCount } from '../../lib/unread';
import { clearMachineOutage, isMachineHidden, rememberMachineOutage } from '../../lib/fleet-outage';
import {
  machineKey,
  sameOverview,
  servedStopped,
  servedUnread,
  sessionRowKey,
  type FleetMachine,
} from '../../lib/fleet';
import type { useFleet, useReadMarks } from './fleet-state';
import type { useSearch } from './session-search';

// A RETRY IS A GESTURE, so it answers on a gesture's clock. The transport gives every
// request 30s (`REQUEST_TIMEOUT_MS`) and a list read can page, so a tile pressed on a
// machine that is blackholed rather than refused — a closed laptop does not refuse a
// socket — wore `Reconnecting…` for half a minute or more. Five seconds of silence IS
// the answer: the probe is cancelled and the tile says so.
const RETRY_TIMEOUT_MS = 5_000;

// The failure is a WORD, not a state: long enough to read, then gone. A verdict left
// standing turns into the strip's own furniture, and the next reader cannot tell it from
// something this machine is still saying.
const RETRY_NOTE_MS = 3_000;

// A SILENT PROBE HAS NOBODY WAITING ON IT, but it must not hold its machine's only
// reconnect slot open forever: a blackholed socket ends when somebody ends it, and the
// next poll is ten seconds away.
const RECONNECT_TIMEOUT_MS = 15_000;

// Keep the current list through one failed read of a machine that previously answered.
// The durable counter also hides its tab after three consecutive failures.
const OUTAGE_CONFIRMING_MISSES = 2;

function hasGoodSnapshot(machine: FleetMachine | undefined) {
  return machine?.answered && machine.error === null;
}

function outageChanged(held: FleetMachine | undefined, failure: string, isHidden: boolean) {
  return held?.error !== failure || held.isRemembered || held.isHidden !== isHidden;
}

export function useMachineReader(
  { openSessionRef, machinesRef, patchMachine }: ReturnType<typeof useFleet>,
  { readFloorsRef }: ReturnType<typeof useReadMarks>,
  { searchSilentRef }: ReturnType<typeof useSearch>,
) {
  // EVERY ACCEPTED SNAPSHOT OF A MACHINE, whether it moved anything or not. The gateway
  // owns the session groups and sends no fleet frame when one is renamed, so this list's
  // own read is the only thing that revalidates the wall of a project already on screen.
  const [machineReads, setMachineReads] = useState<ReadonlyMap<string, number>>(() => new Map());
  const headRound = useRef(0);
  const headCadence = useRef(new Map<string, { startedAt: number; round: number; unchanged: number }>());
  // Messages on their way, by gateway and session. Until the gateway answers, it
  // reads these rows idle, so every list read in that time keeps them live.
  const sendingRows = useRef(new Set<string>());
  // Only in-flight reads retain newer frames; settled snapshots need no overlay cache.
  // null parks a row until the post-terminal read has warmed its transcript.
  const fleetReads = useRef(
    new Set<{
      key: string;
      signal?: AbortSignal;
      startedAt: number;
      updates: Map<string, Partial<Session> | null>;
      superseded: boolean;
    }>(),
  );
  // ONE machine's list. Machines load independently on purpose: a gateway that is
  // asleep must not keep the machines next to it off the screen, and its failure
  // drops that machine out of the fleet view instead of taking the whole list down.
  //
  // It ANSWERS its failure as well as storing it: a retry the reader asked for has to
  // say what came back, in the tile that was pressed, and reading that off the state
  // this call is about to write would be reading it a paint too early.
  const loadMachine = useCallback(
    async (
      conn: GatewayConn,
      signal?: AbortSignal,
      deadlineMs?: number,
      // A QUIET READ adopts the window and the totals, but asks no project to read again.
      quiet = false,
    ): Promise<string | null> => {
      const key = machineKey(conn);
      const api = clientFor(conn);
      const updates = new Map<string, Partial<Session> | null>();
      for (const sending of sendingRows.current) {
        const [gateway, sid] = sending.split('\u0000');
        if (gateway === api.base) updates.set(sid, { live: true });
      }
      const startedAt = Date.now();
      const cadence = { startedAt, round: ++headRound.current, unchanged: headCadence.current.get(key)?.unchanged ?? 0 };
      headCadence.current.set(key, cadence);
      const flight = { key, signal, startedAt, updates, superseded: false };
      fleetReads.current.add(flight);
      // A BOUNDED READ FAILS ON ITS OWN DEADLINE. The outer signal is a cancellation —
      // the screen went away, nobody is owed an answer — and stays one. The deadline is
      // this read's own verdict: the machine did not speak, and the tile must say so.
      const probe = deadlineMs === undefined ? null : new AbortController();
      const cancel = () => probe?.abort();
      signal?.addEventListener('abort', cancel, { once: true });
      const giveUp =
        probe === null ? undefined : window.setTimeout(() => probe.abort(), deadlineMs);
      const silence =
        deadlineMs === undefined ? null : `silent for ${Math.round(deadlineMs / 1000)}s`;
      // ANY answer from this machine ends its darkness — both kinds. A gateway that was
      // merely busy when a search ran out of deadline must not stay skipped: the 10s poll
      // is what proves it alive again, and only a machine that keeps failing keeps being
      // passed over (see `searchFanout`). The same answer ends its OUTAGE: a machine is
      // back in `All` and back on the foreground load because it spoke, never because it
      // was asked.
      const alive = () => {
        searchSilentRef.current.delete(key);
        clearMachineOutage(key);
      };
      // Set insertion order is request order. A newer accepted snapshot supersedes
      // older reads of this machine, not a later read that is still in flight.
      const supersedeOlderReads = () => {
        for (const pending of fleetReads.current) {
          if (pending === flight) break;
          if (pending.key === key) pending.superseded = true;
        }
      };
      const requestSignal = probe?.signal ?? signal;
      const cancelled = () => signal?.aborted || flight.superseded;
      const failureMessage = (cause: unknown) =>
        probe?.signal.aborted && silence !== null ? silence : (cause as Error).message;
      const open = openSessionRef.current;
      const skipWarm = open && machineKey(open.conn) === key ? open.sid : undefined;
      return (async () => {
        try {
          // A poll that answers with the rows already on screen is NOT NEWS. Patching
          // anyway handed the list a new fleet array every ten seconds, and every memo
          // built from it — the scope filter, the sort, the project grouping, the pager
          // — re-ran under a reader who was only reading.
          const settle = (rows: Session[]) => {
            const held = machinesRef.current.find((machine) => machineKey(machine.conn) === key);
            const current = rows.flatMap((row) => {
              const update = updates.get(row.id);
              if (update === null) {
                const previous = held?.sessions?.find((session) => session.id === row.id);
                return previous ? [previous] : [];
              }
              const received = update ? { ...row, ...update } : row;
              const seen = readFloorsRef.current.get(sessionRowKey(conn, row.id));
              const unread = unreadAfterVisit(received, seen);
              const nextRow = unread < unreadTurnCount(received)
                ? { ...received, is_unread: unread > 0, unread_answers: unread }
                : received;
              return [nextRow];
            });
            const merged = reconcileSessions(held?.sessions ?? null, current);
            // The stable project totals arrive BESIDE the head window. Adopt both in one
            // patch so no intermediate frame tallies whichever session pages landed first.
            const reportedOverview = api.projectsOverview();
            const overview =
              reportedOverview && held?.overview && sameOverview(held.overview, reportedOverview)
                ? held.overview
                : reportedOverview;
            // Rows are muted above for visits made here, but the overview counted what the
            // gateway SERVED: that verdict travels beside the rows it no longer matches.
            const countedUnread = servedUnread(rows, held?.countedUnread);
            const countedStopped = servedStopped(rows, held?.countedStopped);
            if (!quiet) setMachineReads((current) => new Map(current).set(key, (current.get(key) ?? 0) + 1));
            const unchanged = held && held.error === null && held.answered &&
              merged === held.sessions && overview === held.overview &&
              countedUnread === held.countedUnread && countedStopped === held.countedStopped;
            cadence.unchanged = unchanged ? Math.min(cadence.unchanged + 1, 3) : 0;
            if (unchanged) return;
            patchMachine(key, (machine) => ({
              ...machine,
              sessions: merged,
              overview,
              countedUnread,
              countedStopped,
              error: null,
              answered: true,
              isRemembered: false,
              isHidden: false,
            }));
          };
          const next = await api.listSessions(requestSignal, skipWarm);
          if (cancelled()) return null;
          supersedeOlderReads();
          alive();
          settle(next);
          return null;
        } catch (cause) {
          if (cancelled()) return null;
          cadence.unchanged = 0;
          const failure = failureMessage(cause);
          const held = machinesRef.current.find((machine) => machineKey(machine.conn) === key);
          const misses = rememberMachineOutage(key, failure);
          // Keep a previously active list through one miss, but save every failed attempt.
          if (misses < OUTAGE_CONFIRMING_MISSES) {
            if (hasGoodSnapshot(held)) return failure;
          }
          const isHidden = isMachineHidden(key);
          // A FAILURE THAT SAYS NOTHING NEW IS NOT NEWS EITHER (same rule as `settle`).
          // Re-patching an unchanged verdict handed the list a new fleet array on every
          // poll — and with it a re-anchored scroll position and every memo built from the
          // fleet — for a machine that has not been on screen since it went dark.
          // A REMEMBERED failure is not this same verdict: this read is what CONFIRMS the
          // darkness in THIS run, and the shell's offline gate waits for exactly that.
          if (outageChanged(held, failure, isHidden))
            patchMachine(key, (machine) => ({
              ...machine,
              error: failure,
              answered: false,
              isRemembered: false,
              isHidden,
            }));
          return failure;
        }
      })().finally(() => {
        fleetReads.current.delete(flight);
        if (cancelled() && headCadence.current.get(key) === cadence) headCadence.current.delete(key);
        if (giveUp !== undefined) window.clearTimeout(giveUp);
        signal?.removeEventListener('abort', cancel);
      });
    },
    [patchMachine, searchSilentRef, openSessionRef, machinesRef, readFloorsRef],
  );
  return {
    machineReads, headRound, headCadence, sendingRows, fleetReads, loadMachine,
  };
}

export function useRetries(
  { loadMachine }: ReturnType<typeof useMachineReader>,
) {
  // A down machine tile retries in place and reports only active progress or failure.
  const [retries, setRetries] = useState<ReadonlyMap<string, 'busy' | 'failed'>>(() => new Map());
  // Each tile's pending expiry, so a second press cancels the first press's word
  // instead of inheriting the moment it vanishes — and an unmount takes them all.
  const noteExpiry = useRef(new Map<string, number>());
  useEffect(
    () => () => {
      for (const timer of noteExpiry.current.values()) window.clearTimeout(timer);
      noteExpiry.current.clear();
    },
    [],
  );
  const retryMachine = useCallback(
    async (conn: GatewayConn) => {
      const key = machineKey(conn);
      const pending = noteExpiry.current.get(key);
      if (pending !== undefined) {
        window.clearTimeout(pending);
        noteExpiry.current.delete(key);
      }
      setRetries((current) => new Map(current).set(key, 'busy'));
      // A retry deadline is a failed attempt, not a cancellation of the screen's work.
      const failed = (await loadMachine(conn, undefined, RETRY_TIMEOUT_MS)) !== null;
      setRetries((current) => {
        const next = new Map(current);
        if (failed) next.set(key, 'failed');
        else next.delete(key);
        return next;
      });
      if (!failed) return;
      noteExpiry.current.set(
        key,
        window.setTimeout(() => {
          noteExpiry.current.delete(key);
          setRetries((current) => {
            if (current.get(key) !== 'failed') return current;
            const next = new Map(current);
            next.delete(key);
            return next;
          });
        }, RETRY_NOTE_MS),
      );
    },
    [loadMachine],
  );

  // Probe down machines independently and at most once each; never let an absent
  // gateway delay polling machines that answer.
  const reconnecting = useRef(new Map<string, () => void>());
  useEffect(
    () => () => {
      for (const cancel of reconnecting.current.values()) cancel();
      reconnecting.current.clear();
    },
    [],
  );
  const reconnectMachine = useCallback(
    (conn: GatewayConn) => {
      const key = machineKey(conn);
      if (reconnecting.current.has(key)) return;
      const deadline = new AbortController();
      reconnecting.current.set(key, () => deadline.abort());
      void loadMachine(conn, deadline.signal, RECONNECT_TIMEOUT_MS).finally(() => {
        reconnecting.current.delete(key);
      });
    },
    [loadMachine],
  );
  return {
    retries, retryMachine, reconnectMachine,
  };
}

function sessionViewFingerprint(session: Session): string {
  return JSON.stringify([
    session.id,
    session.title,
    session.status,
    session.live,
    session.current_turn_id,
    session.is_awaiting_input,
    session.awaiting_input_count,
    session.turn_count,
    session.answer_count,
    session.is_unread,
    session.unread_answers,
    session.was_interrupted,
    session.was_failed,
    session.modified_at,
    session.created_at,
    session.project_id,
    session.project_name,
    session.project_position,
    session.root,
  ]);
}

function reconcileSessions(current: Session[] | null, incoming: Session[]): Session[] {
  if (!current) return incoming;
  const previousById = new Map(current.map((session) => [session.id, session]));
  const next = incoming.map((session) => {
    const previous = previousById.get(session.id);
    return previous && sessionViewFingerprint(previous) === sessionViewFingerprint(session)
      ? previous
      : session;
  });
  return current.length === next.length &&
    current.every((session, index) => session === next[index])
    ? current
    : next;
}
