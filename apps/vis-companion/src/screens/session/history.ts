import { useCallback, useLayoutEffect } from 'react';
import type { Session } from '../../lib/wire.generated';
import type { HeldTurn } from '../../lib/types';
import type { SessionParts } from './model';
import { isSettledRow, rowId, settledTurnRow } from './turn-data';

export function useTranscriptHistory({
  route: { client, subscriptions, sid },
  conversation: { setTurns, turns, setTurnsFresh },
  sessionNotices: { setError },
  turnState: { setLoading, setRunning, runningTurn, setRunningTurn, turnsRef },
  transcriptWindow: { setHandedOverRowId, widenWindowForHandover },
  historyOffset: { setEarlierRemaining },
  followState: { transcriptRef },
  runningTurnState: { runningTurnRef },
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
  }, [runningTurn, turns, transcriptRef]);

  const handOverSettledRow = useCallback(
    (row: HeldTurn) => {
      const streamed = runningTurnRef.current;
      const tid = rowId(row);
      if (!streamed || streamed.id !== tid) return;
      holdTranscriptHeight();
      runningTurnRef.current = null;
      client.rememberRunningTurn(sid, null);
      setRunning(false);
      // The row inherits the streamed trace in the same render.
      setHandedOverRowId(tid);
      widenWindowForHandover();
      setRunningTurn(null);
      followThroughHandover();
    },
    [
  client, sid, holdTranscriptHeight, widenWindowForHandover, followThroughHandover,
  runningTurnRef, setRunning, setHandedOverRowId, setRunningTurn,
],
  );

  const proveHistory = useCallback((rows: readonly HeldTurn[] | null) => {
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
    }
  }, [sid, subscriptions, runningTurnRef, setHidePendingPrompt]);
  // Pass the session's meta `row` and the transcript is re-read ONLY when that
  // row says a turn was persisted since the copy already on screen — a long
  // session's transcript is tens of megabytes, so a blind re-read is the most
  // expensive thing this screen can do. Called with no row it reads the newest page,
  // joining a read the session list already started when the reader reached for it.
  const loadTranscript = useCallback(
    async (row?: Session | null, signal?: AbortSignal, snapshot?: HeldTurn[]) => {
      const read = () =>
        snapshot ?? (row === undefined
          ? client.openingTranscript(sid, signal)
          : client.transcriptIfMoved(sid, row, signal));
      const settle = (received: HeldTurn[] | null) => {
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
  client, sid, handOverSettledRow, proveHistory, runningTurnRef, turnsRef, setTurnsFresh, initialScrollPendingRef, setLoading, setTurns,
  setEarlierRemaining, setError,
],
  );

  return { holdTranscriptHeight, handOverSettledRow, proveHistory, loadTranscript };
}
