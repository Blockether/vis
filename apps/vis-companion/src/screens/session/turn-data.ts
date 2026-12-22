import {
  TURN_TERMINAL_EVENT_TYPES, cachedTerminalTurn, isSettledTurnStatus, type GatewayClient,
} from '../../lib/gateway';
import type { RunningTurn } from '../../lib/running-turn';
import { eventString } from '../../lib/session-stream';
import type { SessionRecovery } from '../../lib/subscriptions';
import { isLeaderCancelNotice } from '../../lib/transcript-outline';
import type {
  ContentBlock, SessionAttached, SseEvent, TranscriptIteration, TranscriptTurn,
} from '../../lib/types';

// A transcript row is a PLACEHOLDER while its turn runs. The engine persists it
// at SUBMIT with `running` (`/transcript` ships the engine row verbatim) and the
// gateway overlay calls the same state `streaming`. Neither carries the answer, so neither may ever stand in
// for the running-turn bubble the user is watching.
const IN_FLIGHT_ROW_STATUSES = new Set(['running', 'streaming', 'queued', 'pending']);

export function isRunningRow(turn: TranscriptTurn): boolean {
  const status = String(turn.status ?? '');
  return status === 'running' || status === 'streaming';
}

export function isSettledRow(turn: TranscriptTurn): boolean {
  return !IN_FLIGHT_ROW_STATUSES.has(String(turn.status ?? ''));
}

export function proveTranscriptSteps(recovery: SessionRecovery, tid: string, row: TranscriptTurn): void {
  const offset = row.iterations_offset ?? 0;
  const steps = row.iterations?.flatMap((step, index) => step.partial ? [] :
    [step.position ?? offset + index + 1]) ?? [];
  if (steps.length && steps.length === row.iterations?.length && offset === 0 &&
      steps.length === (row.iterations_total ?? steps.length)) {
    const covered = new Set(recovery.traceElisions(tid));
    recovery.proveElisions((item) => covered.has(item));
  } else {
    recovery.proveSteps(tid, new Set(steps));
  }
}

// Each selected turn can need one row and one trace request.
const BY_ID_TURNS_PER_BATCH = 4;

export async function recoverHeldTurns(
  client: GatewayClient,
  sid: string,
  recovery: SessionRecovery | undefined,
  rows: readonly TranscriptTurn[],
  signal: AbortSignal,
  apply: (tid: string, patch: Partial<TranscriptTurn>) => void,
  snapshot?: SessionAttached,
  allowParked = false,
): Promise<void> {
  if (!recovery || signal.aborted) return;
  const held = new Map(rows.map((row) => [rowId(row), row]));
  const targets = new Map<string, Set<ReturnType<SessionRecovery['byIdElisions']>[number]>>();
  const candidates = recovery.byIdElisions(allowParked).sort((a, b) => (a.byIdAttempts ?? 0) - (b.byIdAttempts ?? 0));
  for (const item of candidates) {
    if (!held.has(item.tid) || item.tid === snapshot?.turn?.turn_id) continue;
    if (item.epoch === snapshot?.epoch && item.seq > snapshot.seq) continue;
    let covered = targets.get(item.tid);
    if (!covered) {
      if (targets.size === BY_ID_TURNS_PER_BATCH) continue;
      targets.set(item.tid, covered = new Set());
    }
    covered.add(item);
  }
  await Promise.all([...targets].map(([tid, covered]) => recovery.readTrace(tid, signal, async () => {
    const pending = new Set(recovery.byIdElisions(allowParked).filter((item) => covered.has(item)));
    if (!pending.size) return;
    for (const item of pending) item.byIdAttempts = (item.byIdAttempts ?? 0) + 1;
    const row = held.get(tid)!;
    const isSettledTranscript = isSettledRow(row);
    const stored = isSettledTranscript ? row : await client.turnStatus(sid, tid, signal);
    if (signal.aborted || !stored || (!isSettledTranscript && !isSettledTurnStatus(stored.status ?? ''))) return;
    if (stored !== row) {
      const { status, content, request, request_kind, council } = stored;
      apply(tid, { status, content: content ?? row.content, request: request ?? row.request,
        request_kind: request_kind ?? row.request_kind, council: council ?? row.council });
    }
    recovery.proveStoredTurn(tid);
    const traces = new Set(recovery.traceElisions(tid).filter((item) => pending.has(item)));
    if (!traces.size) return;
    const steps = client.cachedTurnTrace(sid, row) || await client.turnTrace(sid, tid, signal, row);
    const total = stored.iteration_count ?? row.iterations_total ?? (row.iterations_offset ?? 0) + (row.iterations?.length ?? 0);
    if (signal.aborted || !steps?.length || steps.length < total || steps.some((step) => step.partial)) return;
    const positions = new Set(steps.map((step, index) => step.position ?? index + 1));
    if ([...traces].some((item) => item.iteration !== undefined && !positions.has(item.iteration))) return;
    apply(tid, { iterations: steps, iterations_offset: 0 });
    recovery.proveElisions((item) => traces.has(item));
  })));
}

export function rowId(turn: TranscriptTurn): string {
  return turn.turn_id;
}

/** Whether the transcript or the live bubble shows this turn: it has left the queue. */
export function turnHasStarted(
  turnId: string,
  turns: readonly TranscriptTurn[],
  liveTurnId: string | undefined,
): boolean {
  if (!turnId) return false;
  return (
    liveTurnId === turnId ||
    turns.some((turn) => rowId(turn) === turnId && turn.status !== 'queued')
  );
}

/** The settled durable row for this exact canonical turn id. */
export function settledTurnRow(
  turns: readonly TranscriptTurn[] | null,
  turnId: string,
): TranscriptTurn | null {
  if (!turnId || !turns?.length) return null;
  const row = turns.find((turn) => rowId(turn) === turnId);
  return row && isSettledRow(row) ? row : null;
}

/** The status a terminal frame gives the turn it ends. */
export function terminalStatus(type: string): RunningTurn['status'] {
  if (type === 'turn.failed') return 'failed';
  if (type === 'turn.cancelled') return 'cancelled';
  return 'completed';
}

/**
 * The finished turn whose bubble the NEXT turn just took, while its durable row has
 * not landed yet. A queue drain, an automation or a Council wake starts that turn in
 * the same breath as the terminal frame, and the row is a round trip behind it.
 * Without this copy the whole finished turn left the transcript for that round
 * trip: the page shrank under a reader at its end and threw them up to the turn
 * before it.
 */
export function retiredTurnAwaitingRow(
  previous: RunningTurn | null,
  next: RunningTurn | null,
  batch: readonly SseEvent[],
  turns: readonly TranscriptTurn[],
): RunningTurn | null {
  if (!previous?.id || !next || next.id === previous.id) return null;
  if (settledTurnRow(turns, previous.id)) return null;
  let terminal: SseEvent | undefined;
  for (let index = batch.length - 1; index >= 0 && !terminal; index -= 1) {
    const event = batch[index];
    if (TURN_TERMINAL_EVENT_TYPES.has(event.type) && eventString(event, 'turn_id') === previous.id) {
      terminal = event;
    }
  }
  // Without its terminal frame the turn is not over: it is not ours to keep.
  if (!terminal) return previous.status === 'running' ? null : previous;
  const content = Array.isArray(terminal.content) ? (terminal.content as ContentBlock[]) : [];
  return {
    ...previous,
    status: terminalStatus(terminal.type),
    progress: undefined,
    cancelling: false,
    content: terminalTurnContent(previous, content),
  };
}

function paintedTurnContent(turn: RunningTurn): ContentBlock[] {
  return turn.content ?? (turn.answer ? [{ id: 'live-answer', type: 'prose', markdown: turn.answer }] : []);
}

export function terminalTurnContent(turn: RunningTurn, blocks: ContentBlock[] | undefined): ContentBlock[] | undefined {
  if (!blocks?.length) return turn.content;
  return blocks.every(isLeaderCancelNotice) ? [...paintedTurnContent(turn), ...blocks] : blocks;
}

/**
 * The streamed reply text of a running step, as the prose of that step. It paints above
 * the step's digest, where the step's note lands when the step ends. Painted as the
 * answer, it stood under the digest and jumped above it at the end of the step.
 */
function streamedProseInStep(turn: RunningTurn): RunningTurn {
  if (turn.status !== 'running' || turn.content || !turn.answer?.trim()) return turn;
  const index = turn.iterations.findIndex((step) => step.position === turn.answerStep);
  const step = turn.iterations[index];
  if (!step || step.presentation_content || step.assistant_prose?.trim()) return turn;
  const iterations = [...turn.iterations];
  // A note opens a run (`trace_run.rs`), so the step leaves the digest of the run before it.
  const run = step.run?.kind === 'steps' && typeof step.position === 'number'
    ? { ...step.run, head: step.position }
    : step.run;
  iterations[index] = { ...step, assistant_prose: turn.answer, run };
  return { ...turn, answer: '', iterations };
}

/** The transcript shape of a running-turn bubble, for the message that paints it. */
export function runningTurnAsTranscriptTurn(running: RunningTurn): TranscriptTurn {
  const turn = streamedProseInStep(running);
  // A preview never enters the stored trace or counts as an executed form.
  const iterations = turn.status === 'running' && turn.previewStep !== undefined
    ? turn.iterations.map((step) => step.position === turn.previewStep && !step.forms?.length
      ? { ...step, forms: [{ step_title: 'Preparing tool call' }] }
      : step)
    : turn.iterations;
  return {
    turn_id: turn.id ?? 'live',
    position: turn.position,
    created_at: turn.createdAt ?? turn.startedAt,
    request: turn.request,
    request_kind: turn.requestKind,
    council: turn.council,
    status: turn.status,
    iterations,
    iterations_offset: turn.iterationsOffset,
    content: paintedTurnContent(turn),
  };
}

/**
 * Restore the cached running bubble on first paint and retain it until the matching
 * persisted turn replaces it.
 */

/** The work one iteration record can SHOW: prose, thinking, steps, delivered input or an error. */
function iterationCarriesOutput(iteration: TranscriptIteration): boolean {
  return Boolean(
    iteration.presentation_content?.some((block) => block.type !== 'silence') ||
      (!iteration.presentation_content && iteration.assistant_prose?.trim()) ||
      iteration.thinking?.trim() ||
      iteration.forms?.length ||
      iteration.user_input?.length ||
      iteration.error,
  );
}

function runningTurnCarriesOutput(turn: RunningTurn | null): boolean {
  return Boolean(
    turn &&
      (turn.answer.trim() ||
        turn.content?.length ||
        turn.iterations.some(iterationCarriesOutput)),
  );
}

/** Keep the streamed tail that cancellation deliberately leaves out of persistence. */
export function cancelledTurnWithStreamedOutput(
  row: TranscriptTurn,
  streamed: RunningTurn,
): TranscriptTurn {
  // BLO-170, cancel: the durable row lands as `interrupted` with `content: []` AND
  // HOLLOW iteration records — the very positions the reader was watching, holding
  // no prose, no thinking and no steps. Position alone cannot say which copy to
  // keep, so the hollow one won and the stopped turn emptied out under the reader:
  // the work on screen vanished and the transcript lost its height with it. The
  // copy that still CARRIES the work wins each position now.
  const durable = row.iterations ?? [];
  const durablePositions = new Set(durable.map((iteration) => iteration.position));
  const streamedByPosition = new Map(
    streamed.iterations.map((iteration) => [iteration.position, iteration] as const),
  );
  const iterations = [
    ...durable.map((iteration) =>
      iterationCarriesOutput(iteration)
        ? iteration
        : (streamedByPosition.get(iteration.position) ?? iteration),
    ),
    ...streamed.iterations.filter((iteration) => !durablePositions.has(iteration.position)),
  ];
  const streamedContent = streamed.content?.length
    ? streamed.content
    : streamed.answer
      ? [
          {
            id: `cancelled-answer-${row.turn_id}`,
            type: 'prose' as const,
            markdown: streamed.answer,
          },
        ]
      : [];

  return {
    ...row,
    content: row.content?.length ? row.content : streamedContent,
    iterations,
  };
}

/** A row of a turn that was stopped: it persists without the work that it streamed. */
export function stoppedTurnRow(row: TranscriptTurn): boolean {
  return row.status === 'interrupted' || row.status === 'cancelled' || row.prior_outcome === 'cancelled';
}

/**
 * The snapshots, with the streamed copy of a stopped turn kept. Every path that retires
 * that copy comes through here: the terminal frame, a reconcile that brings in the hollow
 * row first, and a queued turn that takes the bubble. A path that skipped it lost the
 * stopped work, and the transcript shrank under the reader.
 */
export function withStoppedWork(
  current: ReadonlyMap<string, RunningTurn>,
  streamed: RunningTurn | null,
): ReadonlyMap<string, RunningTurn> {
  const id = streamed?.id;
  if (!id || !runningTurnCarriesOutput(streamed) || current.get(id) === streamed) return current;
  const next = new Map(current);
  next.set(id, streamed);
  return next;
}

export function cancelledTurnSeed(client: GatewayClient, sid: string): ReadonlyMap<string, RunningTurn> {
  const cached = client.cachedRunningTurn<RunningTurn>(sid)?.turn;
  return cached?.id && cached.status === 'cancelled' && runningTurnCarriesOutput(cached)
    ? new Map([[cached.id, cached]])
    : new Map();
}

export type ScreenRunningTurn = RunningTurn & { terminalConfirmed?: true };

export function seedRunningTurn(client: GatewayClient, sid: string): ScreenRunningTurn | null {
  const turn = client.cachedRunningTurn<ScreenRunningTurn>(sid)?.turn;
  if (!turn) return null;
  if (turn.id && (cachedTerminalTurn(client.base, sid, turn.id) || settledTurnRow(client.cachedTranscript(sid), turn.id))) return null;
  return turn.status === 'running' || turn.terminalConfirmed || runningTurnCarriesOutput(turn) ? turn : null;
}
