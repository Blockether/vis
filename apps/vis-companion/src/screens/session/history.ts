import { useCallback, useEffect, useLayoutEffect, useRef, useState } from 'react';
import { mergeStoredPrefix } from '../../lib/running-turn';
import type { Session, SessionAttached, TranscriptTurn } from '../../lib/types';
import type { SessionParts } from './model';
import { OPENING_RAMP_MAX_MS } from './reading';
import {
  isSettledRow, proveTranscriptSteps, recoverHeldTurns, rowId, settledTurnRow, stoppedTurnRow,
  withStoppedWork,
} from './turn-data';

export function useTranscriptHistory({
  route: { client, subscriptions, sid },
  conversation: { setTurns, turns, setTurnsFresh },
  sessionNotices: { setError },
  turnState: {
    setLoading, setRunning, runningTurn, setRunningTurn, setCancelledTurnSnapshots, settlingTurn,
    setSettlingTurn, settlingTurnRef, turnsRef,
  },
  transcriptWindow: { setHandedOverRowId, widenWindowForHandover },
  historyOffset: { setEarlierRemaining },
  followState: { transcriptRef },
  runningTurnState: { runningTurnRef, endedTurnIdsRef },
  submissionState: { setHidePendingPrompt },
  readingPlace: { initialScrollPendingRef },
  transcriptFollow: { followThroughHandover },
}: Pick<SessionParts,
  'route' | 'conversation' | 'sessionNotices' | 'turnState' | 'transcriptWindow' | 'historyOffset' |
  'followState' | 'runningTurnState' | 'submissionState' | 'readingPlace' | 'transcriptFollow'
>) {
  // WebKit can lay out the transcript while React is replacing an answer's DOM.
  // Hold the old scroll range through that commit so it cannot clamp the reader
  // to the end of the history before the replacement has been laid out.
  const holdTranscriptHeight = useCallback(() => {
    const column = transcriptRef.current;
    if (column && !column.style.minHeight) column.style.minHeight = `${column.offsetHeight}px`;
  }, [transcriptRef]);
  useLayoutEffect(() => {
    const column = transcriptRef.current;
    if (!column?.style.minHeight) return;
    void column.offsetHeight;
    column.style.minHeight = '';
  }, [runningTurn, settlingTurn, turns, transcriptRef]);

  const handOverSettledRow = useCallback(
    (row: TranscriptTurn) => {
      const streamed = runningTurnRef.current;
      const tid = rowId(row);
      if (!streamed || streamed.id !== tid) return;
      if (stoppedTurnRow(row)) {
        setCancelledTurnSnapshots((current) => withStoppedWork(current, streamed));
      }
      holdTranscriptHeight();
      endedTurnIdsRef.current.add(tid);
      runningTurnRef.current = null;
      client.rememberRunningTurn(sid, null);
      setRunning(false);
      // The durable row inherits the streamed trace in the same render.
      setHandedOverRowId(tid);
      widenWindowForHandover();
      setRunningTurn(null);
      followThroughHandover();
    },
    [
  client, sid, holdTranscriptHeight, widenWindowForHandover, followThroughHandover,
  runningTurnRef, setCancelledTurnSnapshots, endedTurnIdsRef, setRunning, setHandedOverRowId,
  setRunningTurn,
],
  );

  const handOverRetainedRow = useCallback((row: TranscriptTurn) => {
    const held = settlingTurnRef.current;
    if (!held || held.id !== row.turn_id) return;
    if (stoppedTurnRow(row)) setCancelledTurnSnapshots((current) => withStoppedWork(current, held));
    holdTranscriptHeight();
    setHandedOverRowId(row.turn_id);
    settlingTurnRef.current = null;
    setSettlingTurn(null);
  }, [
    holdTranscriptHeight, settlingTurnRef, setCancelledTurnSnapshots, setHandedOverRowId,
    setSettlingTurn,
  ]);

  const proveHistory = useCallback((rows: readonly TranscriptTurn[] | null) => {
    const recovery = subscriptions.recovery(sid);
    if (!recovery || !rows) return;
    for (const row of rows) {
      if (!isSettledRow(row)) continue;
      const tid = rowId(row);
      if (runningTurnRef.current && !runningTurnRef.current.id &&
          recovery.elisions((item) => item.type === 'turn.started' && item.tid === tid).length) {
        // Do not assign an unknown row to this send. Hide the pending prompt until its reply.
        setHidePendingPrompt(true);
      }
      recovery.proveStoredTurn(tid);
      proveTranscriptSteps(recovery, tid, row);
    }
  }, [sid, subscriptions, runningTurnRef, setHidePendingPrompt]);
  const recoverTraces = useCallback((rows: readonly TranscriptTurn[], signal: AbortSignal, snapshot?: SessionAttached, allowParked = false) =>
    recoverHeldTurns(client, sid, subscriptions.recovery(sid), rows, signal, (tid, patch) => {
      setTurns((current) => current.some((row) => rowId(row) === tid)
        ? current.map((row) => rowId(row) === tid ? { ...row, ...patch } : row)
        : current);
    }, snapshot, allowParked), [client, sid, subscriptions, setTurns]);

  // Pass the session's meta `row` and the transcript is re-read ONLY when that
  // row says a turn was persisted since the copy already on screen — a long
  // session's transcript is tens of megabytes, so a blind re-read is the most
  // expensive thing this screen can do. Called with no row it reads the newest page,
  // joining a read the session list already started when the reader reached for it.
  const loadTranscript = useCallback(
    async (row?: Session | null, signal?: AbortSignal, snapshot?: TranscriptTurn[]) => {
      const read = () =>
        snapshot ?? (row === undefined
          ? client.openingTranscript(sid, signal)
          : client.transcriptIfMoved(sid, row, signal));
      const settle = (received: TranscriptTurn[] | null) => {
        // This screen deliberately survives a sid change. Its outgoing read may
        // still settle after the next session is already painted (some WebViews
        // do not stop a fetch promptly), so cancellation guards the state as well
        // as the transport.
        if (signal?.aborted) return null;
        // A background warm can replace the cache while this screen holds older rows.
        // "Unchanged" confirms that cache, not necessarily the transcript already painted.
        const next = received ?? client.cachedTranscript(sid);
        proveHistory(next);
        const finished = settledTurnRow(next, runningTurnRef.current?.id ?? '');
        if (finished) handOverSettledRow(finished);
        const retained = settledTurnRow(next, settlingTurnRef.current?.id ?? '');
        if (retained) handOverRetainedRow(retained);
        if (!next || next === turnsRef.current) {
          setTurnsFresh(true);
          // Unchanged: keep the painted turns, their object identities, and the
          // scroll position exactly as they are.
          if (!turnsRef.current.length) {
            initialScrollPendingRef.current = false;
            setLoading(false);
          }
          return turnsRef.current;
        }
        setTurns(next);
        setTurnsFresh(true);
        setEarlierRemaining(client.transcriptWindow(sid).offset);
        setError(null);
        // With turns present, the scroll effect drops the overlay only after it
        // pins the viewport to the bottom; an empty transcript has nothing to
        // scroll, so reveal it immediately.
        if (!next.length) {
          initialScrollPendingRef.current = false;
          setLoading(false);
        }
        return next;
      };
      const fail = (cause: unknown) => {
        if (signal?.aborted) return null;
        setError((cause as Error).message);
        initialScrollPendingRef.current = false;
        setLoading(false);
        return null;
      };
      try {
        return settle(await read());
      } catch (cause) {
        return fail(cause);
      }
    },
    [
  client, sid, handOverSettledRow, handOverRetainedRow, proveHistory, runningTurnRef,
  settlingTurnRef, turnsRef, setTurnsFresh, initialScrollPendingRef, setLoading, setTurns,
  setEarlierRemaining, setError,
],
  );

  return {
    holdTranscriptHeight, handOverSettledRow, handOverRetainedRow, proveHistory, recoverTraces,
    loadTranscript,
  };
}

export function useOpeningPrefix({
  route: { client, subscriptions, sid },
  runningTurnState: { runningTurnRef, updateRunningTurn },
}: Pick<SessionParts, 'route' | 'runningTurnState'>) {
  const [prefixRead, setPrefixRead] = useState<{
    sid: string; tid: string; before: number; replace: ReadonlySet<number>;
  } | null>(null);
  const pendingPrefix = useRef<typeof prefixRead>(null);
  const [openingPrefix, setOpeningPrefix] = useState<typeof prefixRead>(null);
  useEffect(() => {
    if (!prefixRead || prefixRead.sid !== sid) return;
    const held = runningTurnRef.current;
    const { tid, before, replace } = prefixRead;
    if (held?.id !== tid) return;
    const complete = new Set(held.iterations.flatMap((step) => {
      const position = step.position ?? 0;
      return !step.partial && position > 0 && position < before ? [position] : [];
    }));
    const reveal = () => setOpeningPrefix((held) => held === prefixRead ? null : held);
    if (complete.size === before - 1 && [...replace].every((position) => complete.has(position))) {
      reveal();
      return;
    }
    const controller = new AbortController();
    pendingPrefix.current = prefixRead;
    const timer = window.setTimeout(reveal, OPENING_RAMP_MAX_MS);
    void client.turnTrace(sid, tid, controller.signal, undefined, true).then((rows) => {
      if (controller.signal.aborted || runningTurnRef.current?.id !== tid) return;
      updateRunningTurn((turn) => turn?.id === tid ? mergeStoredPrefix(turn, rows, before, replace) : turn);
      for (const [index, row] of rows.entries()) {
        const position = row.position ?? index + 1;
        if (!row.partial && position > 0 && position < before) complete.add(position);
      }
      subscriptions.recovery(sid)?.proveSteps(tid, complete);
    }).catch(() => undefined).finally(() => {
      if (controller.signal.aborted) return;
      window.clearTimeout(timer);
      pendingPrefix.current = null;
      reveal();
    });
    return () => {
      window.clearTimeout(timer);
      pendingPrefix.current = null;
      controller.abort();
    };
  }, [client, prefixRead, sid, subscriptions, updateRunningTurn, runningTurnRef]);

  return { prefixRead, setPrefixRead, pendingPrefix, openingPrefix, setOpeningPrefix };
}
