import { useEffect, useEffectEvent, useRef } from 'react';
import { pendingFromGateway } from '../../lib/attachments';
import {
  TRANSCRIPT_PAGE, TURN_STREAM_EVENT_TYPES, TURN_TERMINAL_EVENT_TYPES, cachedTerminalTurn,
  isTerminalTurnStatus, keepQueuedPaste, queuedTurnFromWire, sessionGoalFromWire,
} from '../../lib/gateway';
import {
  foldAttachedTurn, markPartialStep, reduceRunningTurnEvent, type RunningTurn,
} from '../../lib/running-turn';
import { eventString, sessionEventBatch } from '../../lib/session-stream';
import type {
  ContentBlock, GatewayAttachment, QueuePausedInfo, QueuedTurn, Session, SessionAttached, SseEvent,
  TranscriptTurn,
} from '../../lib/types';
import { isViewportRotating } from '../../lib/viewport';
import type { SessionParts } from './model';
import {
  retiredTurnAwaitingRow, rowId, settledTurnRow, terminalStatus, terminalTurnContent,
  type ScreenRunningTurn, withStoppedWork,
} from './turn-data';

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

export function useSessionEvents({
  route: { client, subscriptions, sid, onBack, onParent },
  conversation: { setSession, setTurns, setTurnsFresh, setRefusedDraft, archiveRevisionRef },
  draft: { predictionTurn, setPrediction, draftMessageReadyRef },
  sessionNotices: { setError },
  modelPreferences: { setModelPref, modelPrefRevisionRef, commitModelPref },
  turnState: {
    setLoading, setDetailLabels, setConnected, setRunning, setRunningTurn, setCancelledTurnSnapshots,
    setSettlingTurn, settlingTurnRef, rememberAttachmentRows, turnsRef,
  },
  turnQueue: {
    setQueued, queueRevisionRef, queueDeltasRef, queueOrderRef, setQueueMove, noteQueueDelta,
    noteQueueOrder, acceptQueueBacklog, setQueuePaused, queuePausedRevisionRef,
  },
  transcriptWindow: { widenWindowForHandover },
  followState: { flushRunningTurnEventsBeforeRotationRestoreRef, resumePinRef },
  runningTurnState: { runningTurnRef, updateRunningTurn, runningTurnSidRef, endedTurnIdsRef },
  queuedDrafts: { restoreCancelledQueued },
  submissionState: { submitsInFlightRef },
  responseSettings: { setDefaultPref },
  transcriptFollow: { pinToEnd },
  transcriptHistory: {
    holdTranscriptHeight, handOverSettledRow, handOverRetainedRow, proveHistory, recoverTraces,
    loadTranscript,
  },
  openingPrefix: { prefixRead, setPrefixRead, pendingPrefix, setOpeningPrefix },
}: Pick<SessionParts,
  'route' | 'conversation' | 'draft' | 'sessionNotices' | 'modelPreferences' | 'turnState' |
  'turnQueue' | 'transcriptWindow' | 'followState' | 'runningTurnState' | 'queuedDrafts' |
  'submissionState' | 'responseSettings' | 'transcriptFollow' | 'transcriptHistory' | 'openingPrefix'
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

  useEffect(() => {
    let disposed = false;
    const attachmentReads = new AbortController();
    transcriptProofSignal.current = attachmentReads.signal;
    let coldReads: AbortController | undefined;
    let requestRead: AbortController | undefined;
    let prefix: typeof prefixRead = null;
    const elidedSteps = new Set<number>();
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
    const applyQueue = (rows: QueuedTurn[], paused: QueuePausedInfo | null, startedAt: number, pauseRevision: number) => {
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
    const readCold = async (controller: AbortController, snapshot: SessionAttached) => {
      const { signal } = controller;
      const recovery = subscriptions.recovery(sid);
      const finishQueue = recovery?.holdQueue(controller);
      const covered = new Set(recovery?.queueElisions());
      const bound = recovery?.boundQueueIds();
      const readStartedAt = ++queueRevisionRef.current;
      const pauseRevision = queuePausedRevisionRef.current;
      const modelRevision = modelPrefRevisionRef.current;
      const archiveRevision = archiveRevisionRef.current;
      return client.sessionOpen(sid, snapshot, signal).catch(() => null)
        .then(async (opened) => {
          if (signal.aborted || !opened) return null;
          const ids = applyQueue(client.cachedQueuedTurns(sid) ?? [], client.cachedQueuePaused(sid), readStartedAt, pauseRevision);
          recovery?.proveQueueRead(ids, covered, bound);
          reportSessionParent(opened.session);
          const archiveMoved = archiveRevision !== archiveRevisionRef.current;
          setSession((current) => archiveMoved ? { ...opened.session, archived_at: current?.archived_at } : opened.session);
          if (!archiveMoved) setRefusedDraft(null);
          if (modelRevision === modelPrefRevisionRef.current) {
            const pref = opened.model.model ?? null;
            client.noteSessionModel(sid, pref);
            setModelPref(pref);
          }
          setDefaultPref(client.noteSessionDefaultModel(sid, opened.model.default ?? null));
          const history = await loadTranscript(opened.session, signal, opened.transcript);
          if (!history || signal.aborted) return null;
          pinAfterColdRead();
          return { history, floor: opened.attach };
        }).finally(finishQueue);
    };
    const settleFromRow = async (tid: string, signal: AbortSignal): Promise<boolean> => {
      if (endedTurnIdsRef.current.has(tid)) return false;
      const row = await client.turnStatus(sid, tid, signal).catch(() => null);
      if (disposed || signal.aborted || endedTurnIdsRef.current.has(tid) || !row?.status || !isTerminalTurnStatus(row.status)) return false;
      const type = row.status === 'failed' ? 'turn.failed' :
        row.status === 'cancelled' ? 'turn.cancelled' : 'turn.completed';
      const retained = settlingTurnRef.current;
      if (retained?.id === tid) {
        const next = { ...retained, status: terminalStatus(type), content: terminalTurnContent(retained, row.content) };
        settlingTurnRef.current = next;
        setSettlingTurn(next);
        if (next.status === 'cancelled') setCancelledTurnSnapshots((held) => withStoppedWork(held, next));
      }
      const recovery = subscriptions.recovery(sid);
      const owns = retained?.id === tid || runningTurnRef.current?.id === tid;
      const stored = settle({ type, turn_id: tid, content: row.content }, false);
      if (owns) recovery?.proveStoredTurn(tid);
      await stored;
      return !signal.aborted && !disposed &&
        (owns || !recovery?.elisions((item) => item.tid === tid && item.type === 'turn.started').length);
    };
    async function settle(event: SseEvent, readDetail = true) {
      if (disposed) return;
      const type = event.type;
      // Capture the terminal turn ID before awaiting persistence; queue draining may start
      // another turn meanwhile, which must not be settled by this callback.
      const finishedId = eventString(event, 'turn_id');
      if (!finishedId) return;
      subscriptions.recovery(sid)?.proveReceipt(finishedId);
      endedTurnIdsRef.current.add(finishedId);
      const ownsTerminal = (turn: RunningTurn | null) => turn?.id === finishedId;
      const streamedTurn = runningTurnRef.current;
      if (type === 'turn.cancelled' && ownsTerminal(streamedTurn)) {
        setCancelledTurnSnapshots((current) => withStoppedWork(current, streamedTurn));
      }
      const terminalBlocks = Array.isArray(event.content)
        ? (event.content as ContentBlock[])
        : undefined;
      if (!runningTurnRef.current || ownsTerminal(runningTurnRef.current)) setRunning(false);
      // Settle the running-turn bubble ITSELF, synchronously. The transcript refetch below
      // is a network round-trip and may fail outright, and until it lands the
      // bubble still reads `status: 'running'` — spinner up, "Vis is thinking",
      // the last thinking band alive — for a turn the gateway already finished.
      // The terminal frame IS the end of the turn; that claim needs no transcript.
      // Mirrors the TUI's independent terminal path.
      if (streamedTurn && ownsTerminal(streamedTurn) && !streamedTurn.terminalConfirmed) {
        holdTranscriptHeight();
        const next: ScreenRunningTurn = {
          ...streamedTurn,
          status: terminalStatus(type),
          terminalConfirmed: true,
          progress: undefined,
          cancelling: false,
          // Completion can overtake the 150 ms body-delta queue in a browser.
          // The terminal frame therefore carries canonical prose plus speech;
          // paint it immediately instead of settling to a bare meta/footer row.
          // A leader stop with no answer ships only its notice: add it to the streamed
          // blocks, because it does not replace them.
          content: terminalTurnContent(streamedTurn, terminalBlocks),
        };
        runningTurnRef.current = next;
        client.rememberRunningTurn(sid, next);
        setRunningTurn(next);
      }
      // Keep the streamed running turn on screen until the finished turn is
      // actually persisted in the transcript, otherwise it vanishes for a frame
      // (the persisted row lags the terminal event) and the view jumps.
      // `finishedId` was captured above, before the awaits.
      // Fetch the finished transcript WITHOUT touching state, then apply the
      // turns and drop the running-turn bubble in ONE synchronous (React-batched) update.
      // The durable row and streamed bubble share one id, so the swap below can
      // identify exactly which row replaces which bubble.
      const signal = attachmentReads.signal;
      const coveringRow = (turns: TranscriptTurn[] | null) => settledTurnRow(turns, finishedId);
      let next = client.cachedTranscript(sid);
      // Detail omits request attachments. Go straight to the page that can replace the bubble.
      const needsAttachments = ownsTerminal(streamedTurn) && !!streamedTurn?.attachments?.length;
      if (readDetail && !needsAttachments && !coveringRow(next)) {
        const row = await client.turnForSettle(sid, finishedId, signal).catch(() => null);
        if (disposed || signal.aborted) return;
        next = row ? client.rememberSettledTurn(sid, row) : null;
      }
      if (!coveringRow(next)) {
        const cached = client.cachedTranscript(sid);
        const held = cached?.length ? client.transcriptWindow(sid) : null;
        const limit = held && held.offset + cached!.length >= held.total ? SETTLE_TAIL_TURNS : TRANSCRIPT_PAGE;
        for (const delay of [0, ...SETTLE_RETRY_MS]) {
          if (delay) await new Promise((resolve) => window.setTimeout(resolve, delay));
          if (disposed) return;
          next = await client.transcript(sid, signal, limit).catch(() => next);
          if (disposed) return;
          if (coveringRow(next)) break;
        }
      }
      if (next) {
        proveHistory(next);
        setTurns(next);
        void recoverTraces(next, attachmentReads.signal);
        // This read WAS confirmed against the gateway this visit, so a running
        // row in it is real and may paint. Without the flag `visibleTurns`
        // filtered the placeholder row out while the running-turn bubble was being
        // dropped below — the turn left the screen entirely.
        setTurnsFresh(true);
        setError(null);
        setLoading(false);
        // Drop the running-turn bubble ONLY against a settled row that carries the
        // answer. Against the still-`running` placeholder (or an id that never
        // matches) this deleted the finished turn outright.
        // …and only while the bubble on screen is still THIS turn's: a queued row
        // that drained during the fetch owns the rail now.
        const landed = coveringRow(next);
        if (landed && ownsTerminal(runningTurnRef.current)) {
          handOverSettledRow(landed);
        } else if (landed) {
          handOverRetainedRow(landed);
        }
      }
      if (type === 'turn.failed') {
        // The settled turn carries the gateway's OWN error card (rate limit, auth,
        // transport) and the transcript refresh above already renders it. A second
        // banner reading "The turn failed." is duplicate noise on top of it.
        const blocks = event.content;
        if (!Array.isArray(blocks) || blocks.length === 0) {
          setError(
            eventString(event, 'message') || eventString(event, 'error') || 'The turn failed.',
          );
        }
      }
    }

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
          case 'turn.queued.drained':
            proveQueueDelta(event, tid);
            noteQueueDelta(tid, null);
            setQueued((current) => current.filter((item) => item.turnId !== tid));
            break;
          // `→` delivered the row into the running turn; the `turn.input` frame that
          // follows places the message in the transcript, so the queue row just goes.
          case 'turn.queued.sent':
            proveQueueDelta(event, tid);
            noteQueueDelta(tid, null);
            setQueued((current) => current.filter((item) => item.turnId !== tid));
            break;
          case 'queue.paused':
            queuePausedRevisionRef.current += 1;
            setQueuePaused({
              reason: eventString(event, 'reason') || 'turn_failed',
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

      // The composer follows the batch's LAST lifecycle frame, and it is decided
      // AFTER `settle` below: a terminal and the `turn.started` of the queued row
      // it drained can share one throttle window, and settle's `setRunning(false)`
      // must not be the final word when a new turn is already running.
      // Reduced against the REF, not inside the updater. React runs an updater
      // during the render it schedules, so a `runningTurnRef` written in there is
      // still the PREVIOUS batch's bubble when `settle` reads it three lines
      // below — and settle decides both who owns the terminal frame and what
      // this bubble had already painted from exactly that read.
      const previous = runningTurnRef.current;
      const reduced = batch.reduce(reduceRunningTurnEvent, previous);
      runningTurnRef.current = reduced;
      setRunningTurn(reduced);
      const retired = retiredTurnAwaitingRow(previous, reduced, batch, turnsRef.current);
      if (retired) {
        settlingTurnRef.current = retired;
        setSettlingTurn(retired);
        // Any read can bring in its row and end this copy, so a stopped turn keeps its work now.
        if (retired.status === 'cancelled') {
          setCancelledTurnSnapshots((current) => withStoppedWork(current, retired));
        }
        // Widen now, not when the row lands: whichever read brings that row in, the
        // oldest row on screen must not leave the window in the same commit.
        widenWindowForHandover();
      }

      let terminal: SseEvent | undefined;
      for (let index = batch.length - 1; index >= 0; index -= 1) {
        if (TURN_TERMINAL_EVENT_TYPES.has(batch[index].type)) {
          terminal = batch[index];
          break;
        }
      }
      if (terminal) void settle(terminal);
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

    const unsubscribeConnection = subscriptions.subscribeConnection(setConnected, sid);
    const unsubscribeEvents = subscriptions.subscribeOpenSession(sid, (event) => {
      if (event.type === 'session.deleted') {
        draftMessageReadyRef.current = null;
        runningTurnSidRef.current = '';
        eventQueue.length = 0;
        disposed = true;
        attachmentReads.abort();
        coldReads?.abort();
        requestRead?.abort();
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
          const allowParked = recovery?.allowsParked(snapshot) ?? false;
          void readCold(coldReads, snapshot).then((opened) => {
            if (!opened || signal.aborted) { finished?.(false); return; }
            void recoverTraces(opened.history, signal, snapshot, allowParked);
            finished?.(true, {
              floor: opened.floor,
              held: new Set(opened.history.map(rowId)),
              drop: (tid) => {
                if (settlingTurnRef.current?.id !== tid) return;
                settlingTurnRef.current = null;
                setSettlingTurn(null);
              },
            });
          }, () => finished?.(false));
        } else {
          flushEvents(true);
          if (recovery?.allowsParked(snapshot)) void recoverTraces(turnsRef.current, signal, snapshot, true);
        }
        const held = runningTurnRef.current;
        const next = snapshot.turn ? foldAttachedTurn(held, snapshot.turn, snapshot.server_time_ms) : null;
        // The outgoing turn stays visible until its stored row can replace it.
        if (held?.id && held.id !== next?.id && !settledTurnRow(turnsRef.current, held.id)) {
          const frozen = { ...held, status: held.status === 'running' ? 'completed' as const : held.status,
            cancelling: false, progress: undefined };
          settlingTurnRef.current = frozen;
          setSettlingTurn(frozen);
          widenWindowForHandover();
          const byId = snapshot.reset && recovery?.elisions((item) => item.tid === held.id &&
            (TURN_STREAM_EVENT_TYPES.has(item.type) || TURN_TERMINAL_EVENT_TYPES.has(item.type)) && item.type !== 'turn.started').length;
          if (held.status === 'running' && !byId) {
            void settleFromRow(held.id, signal);
          }
        }
        for (const { tid } of recovery?.elisions((item) => item.type === 'turn.started' && !!item.tid) ?? []) {
          if (settledTurnRow(turnsRef.current, tid)) recovery?.proveStoredTurn(tid);
          else if (tid !== next?.id && tid !== held?.id) {
            void settleFromRow(tid, signal);
          }
        }
        const pending = !next && held?.status === 'running' && !held.id && submitsInFlightRef.current > 0 ? held : null;
        runningTurnRef.current = next ?? pending;
        setRunningTurn(next ?? pending);
        setRunning(!!(next ?? pending));
        requestRead?.abort();
        if (next?.id && snapshot.turn?.is_truncated) {
          const tid = next.id;
          requestRead = new AbortController();
          const { signal } = requestRead;
          // A cut start can omit request data and attachment rows.
          const request = client.turnStatus(sid, tid, signal).then((row) => {
            if (signal.aborted || !row || runningTurnRef.current?.id !== tid) return false;
            updateRunningTurn((turn) => turn?.id === tid ? {
              ...turn,
              request: row.request ?? turn.request,
              requestKind: row.request_kind ?? turn.requestKind,
              council: row.council ?? turn.council,
            } : turn);
            return typeof row.request === 'string';
          });
          const attachments = client.fetchTurnAttachments(sid, tid, signal, true, true, true)
            .then((rows) => { if (!signal.aborted) rememberAttachmentRows(tid, rows); });
          void Promise.all([request, attachments]).then(([hasRequest]) => {
            const applied = !signal.aborted && hasRequest;
            if (applied) recovery?.proveElisions((item) => item.type === 'turn.started' && item.tid === tid);
          }).catch(() => undefined);
        }
        elidedSteps.clear();
        prefix = next?.id && snapshot.turn && snapshot.turn.iteration > 1
          ? { sid, tid: next.id, before: snapshot.turn.iteration, replace: new Set(next.iterations.flatMap((row) =>
            row.partial && row.position !== undefined && row.position < snapshot.turn!.iteration ? [row.position] : [])) } : null;
        // The opening page can cut through a digest. Wait for its head, not
        // for the live step. Never hide history already shown on reconnect.
        const sameTurn = held?.id === next?.id;
        setOpeningPrefix(sameTurn ? null : prefix);
        setPrefixRead(prefix);
        if (snapshot.turn?.is_truncated) elidedSteps.add(snapshot.turn.iteration);
        for (const frame of snapshot.turn?.frames ?? []) {
          if (frame.type === 'event.elided' && snapshot.turn) elidedSteps.add(snapshot.turn.iteration);
        }
        return;
      }
      if (event.type === 'task.refreshed' || disposed) return;
      if (event.type === 'event.elided') {
        const tid = eventString(event, 'turn_id');
        if (event.event_type && TURN_TERMINAL_EVENT_TYPES.has(event.event_type)) {
          flushEvents(true);
          const target = tid || runningTurnRef.current?.id;
          if (target) void settleFromRow(target, attachmentReads.signal);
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
        } else if (TURN_STREAM_EVENT_TYPES.has(event.event_type ?? '')) {
          flushEvents(true);
          const held = runningTurnRef.current;
          const iteration = Number(event.iteration ?? Math.max(held?.progress?.iteration ?? 0,
            held?.latestIteration ?? 0, held?.iterations.at(-1)?.position ?? 0));
          if (tid && tid === held?.id && iteration > 0) {
            elidedSteps.add(iteration);
            updateRunningTurn((turn) => turn?.id === tid ? markPartialStep(turn, iteration) : turn);
          }
        }
        return;
      }
      if (event.type === 'iteration.completed') {
        const tid = eventString(event, 'turn_id');
        const completed = Number(event.iteration ?? 0);
        const replace = new Set([...elidedSteps].filter((step) => step <= completed));
        if (tid && (replace.size || prefix?.tid === tid)) {
          // A slow trace can span many completions. Only a new gap needs a wider read.
          const before = Math.max(prefix?.tid === tid ? prefix.before : 0, ...Array.from(replace, (step) => step + 1));
          if (!prefix || prefix.tid !== tid || prefix.before !== before || pendingPrefix.current !== prefix) {
            if (prefix?.tid === tid) for (const step of prefix.replace) replace.add(step);
            prefix = { sid, tid, before, replace };
            setPrefixRead(prefix);
          }
        }
      }
      // A turn may have moved an unpinned session to another account of its provider.
      if (event.type === 'turn.completed' || event.type === 'turn.failed') {
        void client.defaultModel(undefined, sid).then((pref) => {
          if (!disposed && pref?.model) setDefaultPref(pref);
        }).catch(() => undefined);
      }
      if (event.type === 'turn.started') {
        const tid = eventString(event, 'turn_id');
        if (endedTurnIdsRef.current.has(tid) || cachedTerminalTurn(client.base, sid, tid) || settledTurnRow(turnsRef.current, tid)) return;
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
      requestRead?.abort();
      if (timerId !== null) window.clearTimeout(timerId);
      eventQueue.length = 0;
      unsubscribeEvents();
      unsubscribeConnection();
      setConnected(false);
    };
  }, [
    client, commitModelPref, loadTranscript, proveHistory, recoverTraces, acceptQueueBacklog, sid,
    subscriptions, onBack, noteQueueDelta, noteQueueOrder, restoreCancelledQueued,
    handOverSettledRow, handOverRetainedRow, holdTranscriptHeight, rememberAttachmentRows,
    updateRunningTurn, setDetailLabels, queuePausedRevisionRef, setQueuePaused, queueRevisionRef,
    modelPrefRevisionRef, archiveRevisionRef, setSession, setRefusedDraft, setModelPref,
    setDefaultPref, endedTurnIdsRef, settlingTurnRef, setSettlingTurn, setCancelledTurnSnapshots,
    runningTurnRef, setRunning, setRunningTurn, setTurns, setTurnsFresh, setError, setLoading,
    predictionTurn, setPrediction, setQueued, setQueueMove, turnsRef, widenWindowForHandover,
    flushRunningTurnEventsBeforeRotationRestoreRef, setConnected, draftMessageReadyRef,
    runningTurnSidRef, queueDeltasRef, queueOrderRef, submitsInFlightRef, setOpeningPrefix,
    setPrefixRead, pendingPrefix,
  ]);

  return { transcriptProofSignal };
}
