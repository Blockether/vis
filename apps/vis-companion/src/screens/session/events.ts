import { useEffect, useEffectEvent, useRef } from 'react';
import { pendingFromGateway } from '../../lib/attachments';
import {
  GatewayError, TRANSCRIPT_PAGE, TURN_TERMINAL_EVENT_TYPES, abortableDelay, cachedTerminalTurn,
  isSettledTurnStatus, keepQueuedPaste, queuedTurnFromWire, sessionGoalFromWire,
  type SettledTurn,
} from '../../lib/gateway';
import { eventString, sessionEventBatch } from '../../lib/session-stream';
import { staleSteps } from '../../lib/transcript-store';
import type { QueuePausedMarker, Session, Turn } from '../../lib/wire.generated';
import type {
  GatewayAttachment,
  QueuedTurn,
  SessionAttached,
  SseEvent,
  HeldTurn,
} from '../../lib/types';
import { isViewportRotating } from '../../lib/viewport';
import { attachedLiveTurn, reduceLiveTurn, withWholeRequest } from './live-turn';
import type { SessionParts } from './model';
import { provisionalTurnRow, settledTurnRow, storedTurnRow, upsertTurn } from './turn-data';

const RUNNING_TURN_BODY_THROTTLE_MS = 150;

// A body frame may wait for stable rotation geometry, but lifecycle truth may
// not: a terminal must stop the spinner/settle immediately and a new start must
// replace any cached bubble without being painted as the previous turn.
function forcesRunningTurnFlushDuringRotation(event: SseEvent): boolean {
  return TURN_TERMINAL_EVENT_TYPES.has(event.type) || event.type === 'turn.started' || event.type === 'turn.attachment_updated';
}

// A settle's transcript refetch only has to pick up the ONE row the finished
// turn just persisted, on top of a snapshot that already holds the tail. Four
// rows cover that with slack (a turn and its neighbours, a queued row that
// drained meanwhile) at a fraction of a full 24-turn page's bytes and hydration.
const SETTLE_TAIL_TURNS = 4;

// Backoff between settle's transcript reads while the finished turn's row is
// still being written. Escalating and early-exiting: the first retry lands long
// before the old flat 300 ms sleep did, and a slow write (or a fetch that
// threw) gets four chances across ~1.1 s instead of one, so the 5 s reconcile
// tick stays a backstop rather than the thing that swaps a finished bubble for
// its persisted row.
const SETTLE_RETRY_MS = [70, 150, 300, 600];

// The third failed read of a session, about 1 s after the click, tells the reader why.
const QUIET_OPEN_FAILURES = 2;

// How long the stored turns of a session with a live turn wait for that turn.
const LIVE_ATTACH_WAIT_MS = 1_000;

// Waits between failed reads of how a turn ended. The next attach starts over.
const STATUS_RETRY_MS = [1_000, 2_000, 5_000, 15_000, 30_000];

/** The turn of a send, when the event names the key of that send. */
function landedTurn(event: SseEvent): Pick<Turn, 'turn_id' | 'status'> | null {
  const turn_id = eventString(event, 'turn_id');
  if (!turn_id || !eventString(event, 'idempotency_key')) return null;
  if (event.type === 'turn.queued') return { turn_id, status: 'queued' };
  return event.type === 'turn.started' || TURN_TERMINAL_EVENT_TYPES.has(event.type)
    ? { turn_id, status: 'streaming' } : null;
}

export function useSessionEvents({
  route: { client, subscriptions, sid, fresh, onBack, onParent },
  conversation: { setSession, setTurns, setTurnsFresh, setRefusedDraft, archiveRevisionRef },
  draft: { predictionTurn, setPrediction, draftMessageReadyRef },
  sessionNotices: { setError },
  modelPreferences: { setModelPref, modelPrefRevisionRef, commitModelPref },
  turnState: {
    setLoading, setDetailLabels, setConnected, setRunning, setRunningTurn, setLastSettledTurnId, setTranscript,
    setOpeningTurn, rememberAttachmentRows, turnsRef,
  },
  turnQueue: {
    setQueued, queueRevisionRef, queueDeltasRef, queueOrderRef, setQueueMove, noteQueueDelta,
    noteQueueOrder, acceptQueueBacklog, setQueuePaused, queuePausedRevisionRef,
  },
  historyRequest: { setEarlierRetry },
  followState: { flushRunningTurnEventsBeforeRotationRestoreRef, resumePinRef, followingRef },
  runningTurnState: { runningTurnRef, runningTurnSidRef },
  queuedDrafts: { restoreCancelledQueued, noteLanded },
  submissionState: { submitsInFlightRef, endedInFlightRef },
  responseSettings: { setDefaultPref },
  transcriptFollow: { pinToEnd },
  transcriptHistory: { handOverSettledRow, proveHistory, loadTranscript },
}: Pick<SessionParts,
  'route' | 'conversation' | 'draft' | 'sessionNotices' | 'modelPreferences' | 'turnState' |
  'turnQueue' | 'historyRequest' | 'followState' | 'runningTurnState' |
  'queuedDrafts' | 'submissionState' | 'responseSettings' | 'transcriptFollow' | 'transcriptHistory'
>) {
  const transcriptProofSignal = useRef<AbortSignal | undefined>(undefined);

  const reportSessionParent = useEffectEvent((row: Session) => {
    const parent = row.agent?.role === 'subagent' ? row.agent.parent_id : null;
    onParent?.(sid, parent ?? null);
  });
  const pinAfterColdRead = useEffectEvent(() => {
    if (resumePinRef.current) requestAnimationFrame(() => pinToEnd());
    resumePinRef.current = false;
  });

  const hasNothingToPaint = useEffectEvent(() => !fresh && !client.holdsTranscript(sid));

  useEffect(() => {
    let disposed = false;
    let isFirstAttach = true;
    let isAttachReading = false;
    let isAttachShown = false;
    // The first attach can get the answer to the click. A change that the reader made after it is newer.
    const modelRevisionAtClick = modelPrefRevisionRef.current;
    const archiveRevisionAtClick = archiveRevisionRef.current;
    let painted: Awaited<ReturnType<typeof client.openSession>> | undefined;
    const attachmentReads = new AbortController();
    transcriptProofSignal.current = attachmentReads.signal;
    let coldReads: AbortController | undefined;
    const store = client.sessionTranscript(sid);
    let labels: { sid: string; agentName?: string; goal?: Session['goal'] } = { sid };
    const applyLabels = (event: SseEvent) => {
      const name = eventString(event, 'agent_name');
      const goal = sessionGoalFromWire(event.goal);
      if (name) {
        labels = { ...labels, agentName: name };
        client.noteSessionAgentName(sid, name);
      }
      if (goal || event.goal === null) {
        if (!goal || !labels.goal || goal.revision >= labels.goal.revision) labels = { ...labels, goal };
        client.noteSessionGoal(sid, event.goal);
      }
      setDetailLabels(labels);
    };
    const applyQueue = (rows: QueuedTurn[], paused: QueuePausedMarker | null, startedAt: number, pauseRevision: number) => {
      flushEvents(true);
      const merged = acceptQueueBacklog(rows, startedAt);
      if (queuePausedRevisionRef.current === pauseRevision) setQueuePaused(paused);
      return merged.map((row) => row.turnId);
    };
    const readQueue = () => {
      const recovery = subscriptions.recovery(sid);
      recovery?.readQueue(async (signal) => {
        flushEvents(true);
        const covered = new Set(recovery.queueElisions());
        const startedAt = ++queueRevisionRef.current;
        const pauseRevision = queuePausedRevisionRef.current;
        const { turns, paused } = await client.queuedTurns(sid, signal);
        if (signal.aborted) return;
        const ids = applyQueue(turns, paused, startedAt, pauseRevision);
        recovery.proveQueueRead(ids, covered);
        recovery.proveElisions((item) => covered.has(item));
      });
    };
    /** Show the session and its stored turns, unless a local change is newer than the read. */
    const showOpened = (
      opened: Awaited<ReturnType<typeof client.openSession>>, signal: AbortSignal, modelRevision: number, archiveRevision: number,
    ) => {
      reportSessionParent(opened.session);
      const archiveMoved = archiveRevision !== archiveRevisionRef.current;
      setSession((current) => archiveMoved ? { ...opened.session, archived_at: current?.archived_at ?? null } : opened.session);
      if (!archiveMoved) setRefusedDraft(null);
      if (modelRevision === modelPrefRevisionRef.current) {
        const pref = opened.model.model ?? null;
        client.noteSessionModel(sid, pref);
        setModelPref(pref);
      }
      setDefaultPref(client.noteSessionDefaultModel(sid, opened.model.default ?? null));
      return loadTranscript(opened.session, signal, opened.transcript);
    };
    const readCold = async (controller: AbortController, snapshot: SessionAttached) => {
      const { signal } = controller;
      const recovery = subscriptions.recovery(sid);
      const finishQueue = recovery?.holdQueue(controller);
      const covered = new Set(recovery?.queueElisions());
      const bound = recovery?.boundQueueIds();
      const readStartedAt = ++queueRevisionRef.current;
      const pauseRevision = queuePausedRevisionRef.current;
      const modelRevision = isFirstAttach ? modelRevisionAtClick : modelPrefRevisionRef.current;
      const archiveRevision = isFirstAttach ? archiveRevisionAtClick : archiveRevisionRef.current;
      return client.sessionOpen(sid, snapshot, signal).catch(() => null)
        .then(async (opened) => {
          if (signal.aborted || !opened) return null;
          isAttachShown = true;
          const ids = applyQueue(client.cachedQueuedTurns(sid) ?? [], client.cachedQueuePaused(sid), readStartedAt, pauseRevision);
          recovery?.proveQueueRead(ids, covered, bound);
          // The answer to the click can stand already, with older turns and changes that came after it.
          const history = await (opened === painted
            ? loadTranscript(opened.session, signal, client.cachedTranscript(sid) ?? opened.transcript)
            : showOpened(opened, signal, modelRevision, archiveRevision));
          if (!history || signal.aborted) return null;
          pinAfterColdRead();
          return { history, floor: opened.attach };
        }).finally(finishQueue);
    };
    // The terminal frame is the end of the turn. Its row stands in the transcript at once,
    // and the stored row takes its place when a read brings it.
    const showSettled = (row: SettledTurn) => {
      const turns = turnsRef.current;
      if (storedTurnRow(turns, row.turn_id)) return;
      turnsRef.current = upsertTurn(turns, row);
      setTurns((current) => storedTurnRow(current, row.turn_id) ? current : upsertTurn(current, row));
      if (runningTurnRef.current?.id === row.turn_id) handOverSettledRow(row);
    };
    const readSettled = async (finishedId: string) => {
      const signal = attachmentReads.signal;
      let next = client.cachedTranscript(sid);
      if (storedTurnRow(next, finishedId)) return;
      const cached = next;
      const held = cached?.length ? client.transcriptWindow(sid) : null;
      const limit = held && held.offset + cached!.length >= held.total ? SETTLE_TAIL_TURNS : TRANSCRIPT_PAGE;
      for (const delay of [0, ...SETTLE_RETRY_MS]) {
        if (delay) await new Promise((resolve) => window.setTimeout(resolve, delay));
        if (disposed) return;
        next = await client.transcript(sid, signal, limit).catch(() => next);
        if (disposed) return;
        if (storedTurnRow(next, finishedId)) break;
      }
      if (!next) return;
      proveHistory(next);
      const provisional = storedTurnRow(next, finishedId) ? null : settledTurnRow(turnsRef.current, finishedId);
      setTurns(store.withAllSteps(provisional ? upsertTurn(next, provisional) : next));
      // This read was confirmed against the gateway this visit, so a running row in it
      // is real and may paint.
      setTurnsFresh(true);
      setError(null);
      setLoading(false);
    };
    // Turns with an `unknown` row: the gateway does not run them, and no frame or read gave their end.
    const guessed = new Set<string>();
    const settle = async (event: SseEvent) => {
      if (disposed) return;
      const finishedId = eventString(event, 'turn_id');
      if (!finishedId) return;
      // The next queued turn can start in this same batch, without an idle frame.
      setLastSettledTurnId(finishedId);
      subscriptions.recovery(sid)?.proveReceipt(finishedId);
      if (submitsInFlightRef.current) endedInFlightRef.current.add(finishedId);
      guessed.delete(finishedId);
      contradicted.delete(finishedId);
      const live = runningTurnRef.current;
      if (!live || live.id === finishedId) setRunning(false);
      const row = provisionalTurnRow(
        live, turnsRef.current.find((turn) => turn.turn_id === finishedId), event,
      );
      if (row && !storedTurnRow(turnsRef.current, finishedId)) {
        const settled = store.withSteps(row);
        client.settleTurn(sid, settled);
        showSettled(settled);
      }
      if (event.type === 'turn.failed') {
        // The settled turn has the error card of the gateway. A second banner is noise.
        const blocks = event.content;
        if (!Array.isArray(blocks) || blocks.length === 0) {
          setError(
            eventString(event, 'message') || eventString(event, 'error') || 'The turn failed.',
          );
        }
      }
      await readSettled(finishedId);
    };
    // Turns whose read said that they run although the attach did not. Each gets one more attach.
    const contradicted = new Set<string>();
    // Turns whose end this screen did not read yet.
    const unproven = new Set<string>();
    // Take the row of a turn that is a guess off the screen.
    const dropGuess = (tid: string) => {
      if (!guessed.delete(tid) || storedTurnRow(turnsRef.current, tid)) return;
      const without = (rows: HeldTurn[]) => rows.filter((turn) => turn.turn_id !== tid);
      turnsRef.current = without(turnsRef.current);
      setTurns(without);
    };
    /** A terminal frame that this screen did not receive: read the turn itself. */
    const settleFromRow = async (tid: string, signal: AbortSignal) => {
      unproven.add(tid);
      for (const delay of [0, ...STATUS_RETRY_MS]) {
        if (delay) await new Promise((resolve) => window.setTimeout(resolve, delay));
        if (disposed || signal.aborted) return;
        if (storedTurnRow(turnsRef.current, tid)) {
          unproven.delete(tid);
          return;
        }
        const row = await client.turnStatus(sid, tid, signal).catch((cause: unknown) =>
          cause instanceof GatewayError && cause.status === 410 ? null : 'unread' as const);
        if (disposed || signal.aborted) return;
        if (row === 'unread') continue;
        // No such turn, or a sent message that went into another turn and never ran.
        if (!row?.status || row.status === 'sent') {
          unproven.delete(tid);
          dropGuess(tid);
          return;
        }
        if (!isSettledTurnStatus(row.status)) {
          // The read and the stream disagree. A new attach says which turn runs.
          if (!contradicted.has(tid)) {
            contradicted.add(tid);
            subscriptions.refreshSession(sid, { resume: true });
          }
          // Only a row that says otherwise needs another read.
          if (guessed.has(tid)) continue;
          return;
        }
        // The gateway ends a suspended turn with `turn.completed` too.
        const type = row.status === 'failed' || row.status === 'error' ? 'turn.failed' :
          row.status === 'cancelled' ? 'turn.cancelled' :
            row.status === 'interrupted' ? 'turn.interrupted' : 'turn.completed';
        unproven.delete(tid);
        const stored = settle({ type, turn_id: tid, content: row.content });
        subscriptions.recovery(sid)?.proveStoredTurn(tid);
        await stored;
        return;
      }
      // After the last wait the turn stays unproven, and the next attach reads it again.
    };

    /** Read the request and the attachments of the running turn whose start was cut. */
    const readCutStart = async (tid: string, signal: AbortSignal) => {
      void client.fetchTurnAttachments(sid, tid, signal, true, true, true)
        .then((rows) => { if (!disposed && !signal.aborted) rememberAttachmentRows(tid, rows); })
        .catch(() => undefined);
      for (const delay of [0, ...STATUS_RETRY_MS]) {
        if (delay) await new Promise((resolve) => window.setTimeout(resolve, delay));
        if (disposed || signal.aborted || runningTurnRef.current?.id !== tid) return;
        const row = await client.turnStatus(sid, tid, signal).catch((cause: unknown) =>
          cause instanceof GatewayError && cause.status === 410 ? null : 'unread' as const);
        const live = runningTurnRef.current;
        if (disposed || signal.aborted || live?.id !== tid || !row) return;
        if (row === 'unread') continue;
        if (typeof row.request !== 'string') return;
        runningTurnRef.current = withWholeRequest(live, row);
        setRunningTurn(runningTurnRef.current);
        return;
      }
    };

    // Match the TUI's 150 ms live-body throttle. One reducer pass and one React
    // state update replace hundreds of token-level updates during fast streams.
    const eventQueue: SseEvent[] = [];
    let queueEpoch = '';
    const proveQueueDelta = (event: SseEvent, tid: string) =>
      subscriptions.recovery(sid)?.proveQueueDelta(tid, event.seq, queueEpoch);
    let timerId: number | null = null;
    const flushEvents = (force = false) => {
      if (timerId !== null) window.clearTimeout(timerId);
      timerId = null;
      // Streaming Markdown repeatedly reflows the transcript. During an OS
      // rotation those intermediate widths are throwaway geometry, and every
      // commit both burns the frame budget and moves the live bottom underneath
      // the frozen scroll transaction. Keep body frames queued until the final
      // viewport is known; lifecycle frames still punch through immediately.
      if (!force && isViewportRotating() && !eventQueue.some(forcesRunningTurnFlushDuringRotation)) return;
      const drained = eventQueue.splice(0);
      const batch = sessionEventBatch(drained);
      setTranscript(store.state);
      setTurns((current) => store.withAllSteps(current));
      if (!batch.length) return;

      // Queue-mirror + pause control frames (channel-agnostic, same events the
      // TUI consumes). Not running-turn events, so handle them outside the reducer.
      for (const event of batch) {
        const tid = eventString(event, 'turn_id');
        if (event.type === 'turn.started' || event.type === 'turn.queued' || TURN_TERMINAL_EVENT_TYPES.has(event.type)) {
          predictionTurn.current = event.type === 'turn.completed' ? tid : null;
          setPrediction('');
        }
        if (event.type === 'session.prompt_suggested' && tid && tid === predictionTurn.current) {
          setPrediction(eventString(event, 'text'));
        }
        switch (event.type) {
          case 'turn.queued': {
            const row = queuedTurnFromWire(event as unknown as Record<string, unknown>);
            noteQueueDelta(tid, row);
            setQueued((current) =>
              current.some((item) => item.turnId === tid) ? current : [...current, row],
            );
            break;
          }
          case 'turn.queued.updated': {
            // The frame carries the WHOLE row; note it so an older queue read cannot
            // put back the text or the delivery mode it replaced.
            const row = queuedTurnFromWire(event as unknown as Record<string, unknown>);
            noteQueueDelta(tid, row);
            proveQueueDelta(event, tid);
            setQueued((current) =>
              current.some((item) => item.turnId === tid)
                ? current.map((item) => (item.turnId === tid ? keepQueuedPaste(item, row) : item))
                : [...current, row],
            );
            break;
          }
          case 'turn.queued.moved': {
            if (!Array.isArray(event.queue)) break;
            const order = event.queue.filter((id) => typeof id === 'string');
            noteQueueOrder(order);
            setQueueMove((current) => current ? { ...current, preview: false } : current);
            break;
          }
          case 'turn.queued.deleted':
            proveQueueDelta(event, tid);
            noteQueueDelta(tid, null);
            setQueued((current) => current.filter((item) => item.turnId !== tid));
            break;
          // A turn that started or ended is not queued. These frames are stored, so a
          // resumed attach includes them when it missed `turn.queued.drained`.
          case 'turn.started':
          case 'turn.completed':
          case 'turn.failed':
          case 'turn.cancelled':
          case 'turn.interrupted':
          case 'turn.queued.drained':
            proveQueueDelta(event, tid);
            noteQueueDelta(tid, null);
            setQueued((current) => current.filter((item) => item.turnId !== tid));
            break;
          // `→` delivered the row into the running turn; the step that takes it places
          // the message in the transcript, so the queue row just goes.
          case 'turn.queued.sent':
            proveQueueDelta(event, tid);
            noteQueueDelta(tid, null);
            setQueued((current) => current.filter((item) => item.turnId !== tid));
            break;
          case 'queue.paused':
            queuePausedRevisionRef.current += 1;
            setQueuePaused({
              reason: event.reason === 'turn_interrupted' ? 'turn_interrupted' : 'turn_failed',
              held: Number(event.held ?? 0),
            });
            break;
          case 'queue.resumed':
            queuePausedRevisionRef.current += 1;
            setQueuePaused(null);
            break;
          // Someone ELSE repointed this session — the TUI picker, another
          // device, an embedded caller. The gateway broadcasts the new pin, and
          // it is the single writer of that fact, so follow the frame instead of
          // trusting this screen's last local pick until a reopen (the TUI
          // projects the same event onto its footer chip). Blank provider AND
          // model means the override was cleared.
          case 'session.model_updated':
            commitModelPref(
              client.noteSessionModel(sid, {
                provider: eventString(event, 'provider'),
                model: eventString(event, 'model'),
                account: eventString(event, 'account') || null,
              }),
            );
            break;
          case 'session.agent_name_updated':
          case 'session.goal_updated':
            applyLabels(event);
            break;
          case 'session.title_updated': {
            // A fleet copy of the frame names another row in `titled_session_id`.
            const title = eventString(event, 'title');
            if (title && (eventString(event, 'titled_session_id') || sid) === sid) {
              setSession((current) => current && { ...current, title });
            }
            break;
          }
          // A child of this leader changed. The row gets the new summary;
          // `useAgentTeam` applies the changed agent rows.
          case 'session.team_updated': {
            const row = client.noteSessionTeam(sid, event.team);
            if (row) setSession(row);
            break;
          }
          default:
            break;
        }
      }

      // In order: a terminal frame and the `turn.started` of the next turn can share one
      // window. The composer follows the last lifecycle frame, after each settle.
      // The ref, not an updater: a settle reads the bubble that this batch painted.
      for (const event of batch) {
        if (TURN_TERMINAL_EVENT_TYPES.has(event.type)) void settle(event);
        else runningTurnRef.current = reduceLiveTurn(runningTurnRef.current, event);
      }
      setRunningTurn(runningTurnRef.current);
      let lifecycle: SseEvent | undefined;
      for (let index = batch.length - 1; index >= 0; index -= 1) {
        const type = batch[index].type;
        if (TURN_TERMINAL_EVENT_TYPES.has(type) || type === 'turn.started') {
          lifecycle = batch[index];
          break;
        }
      }
      if (lifecycle?.type === 'turn.started') setRunning(true);

      const changedTurns = new Set(
        batch.filter((event) => event.type === 'turn.attachment_updated').map((event) => eventString(event, 'turn_id')),
      );
      for (const tid of changedTurns) {
        if (!tid) continue;
        void client.fetchTurnAttachments(sid, tid, attachmentReads.signal, true, true)
          .then((rows) => { if (!disposed) rememberAttachmentRows(tid, rows); })
          .catch(() => undefined);
      }
    };

    const flushBeforeRotationRestore = () => flushEvents(true);
    flushRunningTurnEventsBeforeRotationRestoreRef.current = flushBeforeRotationRestore;

    const unsubscribeConnection = subscriptions.subscribeConnection((live) => {
      setConnected(live);
      if (live) setEarlierRetry((retry) => retry ? 'ready' : null);
    }, sid);
    const scheduleFlush = (delay: number) => {
      if (timerId !== null) return;
      timerId = window.setTimeout(() => flushEvents(), delay);
    };
    // Steps change by events and by reads of stale steps.
    const unsubscribeStore = store.subscribe(() => scheduleFlush(RUNNING_TURN_BODY_THROTTLE_MS));
    // Read a session with nothing to paint beside its attach: the live stream can be slow or dead.
    if (hasNothingToPaint()) {
      const { signal } = attachmentReads;
      const fail = (cause: unknown) => {
        if (signal.aborted) return;
        setError((cause as Error).message);
        setLoading(false);
      };
      client.openSession(sid, signal, (cause, tries) => {
        if (tries >= QUIET_OPEN_FAILURES) fail(cause);
      }).then(async (opened) => {
        if (opened.session.current_turn_id && !isAttachReading) {
          // The attach brings the live turn, and its earlier steps go under the loading sheet.
          // Stored turns before it would show for a moment and go under the sheet again.
          await abortableDelay(LIVE_ATTACH_WAIT_MS, signal);
        }
        // The read of the attach can be slow or lost, so only its answer makes this one old.
        if (signal.aborted || isAttachShown) return;
        painted = opened;
        if (await showOpened(opened, signal, modelRevisionAtClick, archiveRevisionAtClick)) pinAfterColdRead();
      }).catch(fail);
    }
    const unsubscribeEvents = subscriptions.subscribeOpenSession(sid, (event) => {
      if (event.type === 'session.deleted') {
        draftMessageReadyRef.current = null;
        runningTurnSidRef.current = '';
        eventQueue.length = 0;
        disposed = true;
        attachmentReads.abort();
        coldReads?.abort();
        onBack();
        return;
      }
      if (event.type === 'session.detail') {
        flushEvents(true);
        applyLabels(event);
        return;
      }
      if (event.type === 'session.attached') {
        const snapshot = event as SessionAttached;
        queueEpoch = snapshot.epoch;
        const recovery = subscriptions.recovery(sid);
        coldReads?.abort();
        coldReads = new AbortController();
        const { signal } = coldReads;
        if (snapshot.reset) {
          isAttachReading = true;
          eventQueue.length = 0;
          flushEvents(true);
          queueDeltasRef.current.clear();
          queueOrderRef.current = null;
          queuePausedRevisionRef.current++;
          setQueuePaused(null);
          // Keep the cached rows until the cold read answers; an empty tray here made
          // the queue pop in on every visit.
          setQueued(client.cachedQueuedTurns(sid) ?? []);
          setQueueMove(null);
          labels = { sid };
          setDetailLabels(null);
          recovery?.abortQueue();
          const finished = recovery?.coldRead(true);
          void readCold(coldReads, snapshot).then((opened) => {
            if (!opened || signal.aborted) { finished?.(false); return; }
            finished?.(true, { floor: opened.floor });
          }, () => finished?.(false));
        } else {
          flushEvents(true);
        }
        const { idempotency_key: sendKey, turn_id: running } = snapshot.turn?.start ?? {};
        if (sendKey && running) noteLanded(sendKey, { turn_id: running, status: 'streaming' });
        const held = runningTurnRef.current;
        const next = snapshot.turn ? attachedLiveTurn(held, snapshot.turn, snapshot.server_time_ms) : null;
        // The outgoing turn stays visible while this screen reads how it ended.
        if (held?.id && held.id !== next?.id && !settledTurnRow(turnsRef.current, held.id)) {
          const guess = provisionalTurnRow(
            held, turnsRef.current.find((turn) => turn.turn_id === held.id),
            { type: 'turn.completed', turn_id: held.id },
          );
          if (guess) {
            guessed.add(held.id);
            showSettled(store.withSteps({ ...guess, status: 'unknown' }));
          }
          unproven.add(held.id);
        }
        // The attach that this one replaces stopped its reads.
        const reads = new Set(unproven);
        for (const { tid } of recovery?.elisions((item) => item.type === 'turn.started' && !!item.tid) ?? []) {
          if (storedTurnRow(turnsRef.current, tid)) recovery?.proveStoredTurn(tid);
          else reads.add(tid);
        }
        // The gateway runs this turn, so it has no end to read.
        if (next?.id) {
          reads.delete(next.id);
          unproven.delete(next.id);
          contradicted.delete(next.id);
        }
        for (const tid of reads) void settleFromRow(tid, signal);
        if (next?.id) dropGuess(next.id);
        const pending = !next && !!held && !held.id && submitsInFlightRef.current > 0 ? held : null;
        // Never hide steps that a reconnect to the painted turn already shows.
        const { open_step: open, steps = [] } = snapshot.turn ?? {};
        const opening = next?.id && held?.id !== next.id && staleSteps(store.state, next.id).length
          ? { id: next.id, from: open?.position ?? (steps.at(-1)?.position ?? 0) + 1 } : null;
        setOpeningTurn(opening);
        // A cached session opens without the sheet. Cover the steps that land above the open one,
        // but never a transcript that the reader scrolled.
        if (opening && isFirstAttach && followingRef.current) setLoading(true);
        isFirstAttach = false;
        runningTurnRef.current = next ?? pending;
        setRunningTurn(next ?? pending);
        setRunning(!!(next ?? pending));
        if (next?.isStartCut && next.id) void readCutStart(next.id, signal);
        return;
      }
      if (event.type === 'task.refreshed' || disposed) return;
      const landed = landedTurn(event);
      if (landed) noteLanded(eventString(event, 'idempotency_key'), landed);
      if (event.type === 'event.elided') {
        const tid = eventString(event, 'turn_id');
        if (event.event_type && TURN_TERMINAL_EVENT_TYPES.has(event.event_type)) {
          flushEvents(true);
          const target = tid || runningTurnRef.current?.id;
          if (target) void settleFromRow(target, coldReads?.signal ?? attachmentReads.signal);
        } else if (event.event_type === 'turn.attachment_updated' && tid) {
          const recovery = subscriptions.recovery(sid);
          const covered = new Set(recovery?.elisions((item) => item.type === event.event_type && item.tid === tid));
          void client.fetchTurnAttachments(sid, tid, attachmentReads.signal, true, true).then((rows) => {
            if (disposed || attachmentReads.signal.aborted) return;
            rememberAttachmentRows(tid, rows);
            recovery?.proveElisions((item) => covered.has(item));
          }).catch(() => undefined);
        } else if (event.event_type?.startsWith('turn.queued') || event.event_type?.startsWith('queue.')) {
          readQueue();
        }
        return;
      }
      // A turn may have moved an unpinned session to another account of its provider.
      if (['turn.completed', 'turn.failed', 'turn.interrupted'].includes(event.type)) {
        void client.defaultModel(undefined, sid).then((pref) => {
          if (!disposed && pref?.model) setDefaultPref(pref);
        }).catch(() => undefined);
      }
      if (event.type === 'turn.started') {
        const tid = eventString(event, 'turn_id');
        dropGuess(tid);
        if (cachedTerminalTurn(client.base, sid, tid) || settledTurnRow(turnsRef.current, tid)) return;
        // The gateway picks an unpinned session's model when the turn starts. Show that pick.
        void client.defaultModel(undefined, sid).then((pref) => {
          if (!disposed && pref?.model) setDefaultPref(pref);
        }).catch(() => undefined);
      }
      // Restore a cancelled message before a reset can drop the pending batch.
      // The deleted queue row can no longer supply its text or bytes.
      if (event.type === 'turn.queued.deleted' && event.reason === 'cancelled') {
        const rows = Array.isArray(event.attachments) ? (event.attachments as GatewayAttachment[]) : [];
        restoreCancelledQueued(
          eventString(event, 'turn_id'),
          eventString(event, 'request'),
          rows.filter((row) => !!row?.base64).map(pendingFromGateway),
        );
      }
      eventQueue.push(event);
      const forceFlush = forcesRunningTurnFlushDuringRotation(event);
      if (forceFlush && timerId !== null) {
        window.clearTimeout(timerId);
        timerId = null;
      }
      if (timerId !== null || (isViewportRotating() && !forceFlush)) return;
      // `turn.started` also flushes immediately: on re-entry it is the frame
      // that replaces a cached bubble whose turn has since been superseded, and
      // holding it for a throttle window paints the previous answer twice.
      const delay = forceFlush ? 0 : RUNNING_TURN_BODY_THROTTLE_MS;
      timerId = window.setTimeout(() => flushEvents(), delay);
    });

    return () => {
      disposed = true;
      attachmentReads.abort();
      transcriptProofSignal.current = undefined;
      if (flushRunningTurnEventsBeforeRotationRestoreRef.current === flushBeforeRotationRestore) {
        flushRunningTurnEventsBeforeRotationRestoreRef.current = null;
      }
      coldReads?.abort();
      unsubscribeStore();
      if (timerId !== null) window.clearTimeout(timerId);
      eventQueue.length = 0;
      unsubscribeEvents();
      unsubscribeConnection();
      setConnected(false);
    };
  }, [
    client, commitModelPref, loadTranscript, proveHistory, acceptQueueBacklog, sid,
    subscriptions, onBack, noteQueueDelta, noteQueueOrder, restoreCancelledQueued, noteLanded,
    handOverSettledRow, rememberAttachmentRows,
    setDetailLabels, queuePausedRevisionRef, setQueuePaused, queueRevisionRef,
    modelPrefRevisionRef, archiveRevisionRef, setSession, setRefusedDraft, setModelPref,
    setDefaultPref, runningTurnRef, setRunning, setRunningTurn, setLastSettledTurnId, setTranscript, setOpeningTurn, setTurns,
    setTurnsFresh, setError, setLoading, followingRef,
    predictionTurn, setPrediction, setQueued, setQueueMove, turnsRef,
    flushRunningTurnEventsBeforeRotationRestoreRef, setConnected, setEarlierRetry,
    draftMessageReadyRef, runningTurnSidRef, queueDeltasRef, queueOrderRef, submitsInFlightRef, endedInFlightRef,
  ]);

  return { transcriptProofSignal };
}
