/**
 * The transient transcript state of the one turn currently being executed.
 *
 * Running turns, form-owned Activity snapshots, and host-owned Live Views are
 * separate models. This reducer owns only the first. A `block.activity` frame
 * replaces `forms[i].activity`; `turn.progress` is only the turn ticker.
 */
import { activityProjectionFromWire, type ActivityProjection } from './activity';
import { eventBlockKey, eventFormKey, eventIterationPosition, eventString } from './session-stream';
import type {
  AttachedTurn,
  ContentBlock,
  CouncilRequest,
  DeliveredUserInput,
  RequestKind,
  ExtensionWait,
  GatewayAttachment,
  RecordingTranscription,
  IterationAttachment,
  SseEvent,
  TranscriptAttachment,
  TranscriptForm,
  TranscriptIteration,
  TranscriptTurn,
  TraceRun,
} from './types';

/**
 * The silence of the model in one provider attempt (`provider-wait` progress).
 * Both clocks move on from `receivedAt`, so the line stays live between two notices.
 */
export interface ProviderWait {
  /** Model silence when the gateway sent the notice. */
  silentMs: number;
  /** Device clock when the notice arrived. */
  receivedAt: number;
  /** True while this attempt has sent no output. */
  awaitingOutput: boolean;
  /** `alive` while stream events still arrive; `silent` when nothing arrives. */
  connection?: 'alive' | 'silent';
  /** When Svar re-sends the request (`retry`) or ends the call (`timeout`). */
  deadline?: { inMs: number; action: 'retry' | 'timeout' };
}

/** A code block that runs without a tool call. */
export interface BlockBusy {
  displayLanguage?: string;
  /** Time since the last tool call of the block when the notice arrived. */
  busyMs: number;
  /** Device clock when the notice arrived; the clocks move from here. */
  receivedAt: number;
  /** CPU use of the worker and its child processes since the last notice, when known. */
  cpuPercent?: number;
  /** Time until Vis stops the block. */
  deadlineInMs?: number;
}

export interface TurnProgress {
  kind: string;
  iteration?: number;
  command?: string;
  operation?: string;
  label?: string;
  /** The host-authored ticker sentence for a tool whose private op/id is opaque. */
  phrase?: string;
  /** The router-resolved model while a provider call is in flight. */
  model?: string;
  /** The silence of the model while `kind` is `provider-wait`. */
  wait?: ProviderWait;
  /** The busy code block while `kind` is `running-block`; absent when the notice ends. */
  busy?: BlockBusy;
  /** Runtime language label for a running code block. */
  displayLanguage?: string;
  /** Readiness before the first live iteration. */
  extensionWait?: ExtensionWait;
  /** Readiness start on the device clock. */
  extensionWaitStartedAt?: number;
  /** The recording the turn waits on while `kind` is `attachment-transcription`. */
  transcription?: RecordingTranscription;
}

const positiveInteger = (value: unknown): value is number =>
  typeof value === 'number' && Number.isInteger(value) && value > 0;

function transcriptionFromEvent(event: SseEvent): RecordingTranscription | undefined {
  const wait = event.transcription;
  if (!wait || !positiveInteger(wait.recording) || !positiveInteger(wait.recordings)) return undefined;
  const percent =
    typeof wait.percent === 'number' && wait.percent >= 0 && wait.percent <= 100 ? wait.percent : undefined;
  return { recording: wait.recording, recordings: wait.recordings, ...(percent === undefined ? {} : { percent }) };
}

export interface RunningTurn {
  id?: string;
  position?: number;
  /** Canonical wall-clock timestamp, distinct from the device's elapsed clock. */
  createdAt?: number;
  request: string;
  requestKind?: RequestKind;
  council?: CouncilRequest;
  answer: string;
  /** The step whose model call streams `answer`. */
  answerStep?: number;
  /** A tool call is streaming, before its first display fields arrive. */
  previewStep?: number;
  iterations: TranscriptIteration[];
  /** Earlier persisted steps remain available through the turn trace. */
  iterationsOffset?: number;
  /** The latest step from the attach snapshot. */
  latestIteration?: number;
  progress?: TurnProgress;
  startedAt: number;
  cancelling?: boolean;
  status: 'running' | 'completed' | 'failed' | 'cancelled';
  /** Bytes sent by this device; the running-turn wire carries descriptors only. */
  attachments?: GatewayAttachment[];
  /** Paint chips while the separate read gets stored IDs and bytes. */
  imagePreviews?: TranscriptAttachment[];
  /** Percent of the attachment bytes uploaded, until the gateway accepts the turn. */
  upload?: { percent: number };
  /** Typed streamed content, replaced by terminal content until the transcript takes over. */
  content?: ContentBlock[];
  /** Start offset of each live block's known text; absent means offset 0. */
  streamBases?: Record<string, number>;
  /** A gateway restart continued this turn. Set until its first progress frame. */
  resumed?: boolean;
}

/**
 * Replace text from the delta offset. Start a new span if the offset is outside the text.
 */
export function applyBlockDelta(
  current: string,
  base: number,
  event: SseEvent,
): { text: string; base: number } {
  const value = event.offset;
  const offset = typeof value === 'number' && Number.isFinite(value) && value >= 0 ? value : 0;
  const text = eventString(event, 'text');
  if (offset >= base && offset <= base + current.length) {
    const index = offset - base;
    return { text: current.slice(0, index) + text, base };
  }
  return { text, base: offset };
}

function providerWaitFromEvent(event: SseEvent): ProviderWait | undefined {
  const silentMs = event.silent_ms;
  if (typeof silentMs !== 'number' || !Number.isFinite(silentMs)) return undefined;
  const connection = eventString(event, 'connection');
  const deadlineInMs = event.deadline_in_ms;
  return {
    silentMs,
    receivedAt: Date.now(),
    awaitingOutput: event.awaiting_output === true,
    connection: connection === 'alive' || connection === 'silent' ? connection : undefined,
    deadline:
      typeof deadlineInMs === 'number' && Number.isFinite(deadlineInMs)
        ? {
            inMs: deadlineInMs,
            action: eventString(event, 'deadline_action') === 'retry' ? 'retry' : 'timeout',
          }
        : undefined,
  };
}

function finiteNumber(value: unknown): number | undefined {
  return typeof value === 'number' && Number.isFinite(value) ? value : undefined;
}

function blockBusyFromEvent(event: SseEvent, displayLanguage?: string): BlockBusy | undefined {
  const busyMs = finiteNumber(event.busy_ms);
  if (busyMs === undefined) return undefined;
  return {
    busyMs,
    displayLanguage,
    receivedAt: Date.now(),
    cpuPercent: finiteNumber(event.cpu_percent),
    deadlineInMs: finiteNumber(event.deadline_in_ms),
  };
}

/** `25s` or `3m 5s`: whole seconds, because the shared clock moves once a second. */
export function waitClock(ms: number): string {
  const seconds = Math.floor(Math.max(0, ms) / 1_000);
  return seconds < 60 ? `${seconds}s` : `${Math.floor(seconds / 60)}m ${seconds % 60}s`;
}

/** The line under the ticker: `No response for 25s · connection alive · retry in 3m 35s`. */
export function providerWaitDetail(wait: ProviderWait, now: number): string {
  const passed = Math.max(0, now - wait.receivedAt);
  const silence = waitClock(wait.silentMs + passed);
  const parts = [`${wait.awaitingOutput ? 'No response' : 'No new output'} for ${silence}`];
  if (wait.connection) parts.push(`connection ${wait.connection}`);
  if (wait.deadline) {
    parts.push(`${wait.deadline.action} in ${waitClock(wait.deadline.inMs - passed)}`);
  }
  return parts.join(' · ');
}

/**
 * Show elapsed time, CPU use and the time limit. Zero CPU use means the block is waiting.
 */
export function blockBusyDetail(busy: BlockBusy, now: number): string {
  const passed = Math.max(0, now - busy.receivedAt);
  const parts = [`No tool call for ${waitClock(busy.busyMs + passed)}`];
  if (busy.cpuPercent !== undefined) {
    const cpu = Math.round(busy.cpuPercent);
    const label = busy.displayLanguage || 'Runtime';
    parts.push(cpu === 0 ? `${label} is waiting` : `${label} CPU ${cpu}%`);
  }
  if (busy.deadlineInMs !== undefined) {
    parts.push(`stops in ${waitClock(busy.deadlineInMs - passed)}`);
  }
  return parts.join(' · ');
}

function updateRunningIteration(
  turn: RunningTurn,
  position: number,
  update: (iteration: TranscriptIteration) => TranscriptIteration,
): RunningTurn {
  const index = turn.iterations.findIndex((iteration) => iteration.position === position);
  if (index < 0) {
    return {
      ...turn,
      iterations: [...turn.iterations, update({ position, forms: [] })].sort(
        (a, b) => (a.position ?? 0) - (b.position ?? 0),
      ),
    };
  }

  const iterations = [...turn.iterations];
  iterations[index] = update(iterations[index]);
  return { ...turn, iterations };
}

function formFromEvent(event: SseEvent): TranscriptForm {
  const cards = Array.isArray(event.cards) ? (event.cards as TranscriptForm[]) : undefined;
  return {
    block_id: eventFormKey(event),
    scope: eventString(event, 'scope') || undefined,
    code: eventString(event, 'code') || undefined,
    tag: eventString(event, 'tag') || undefined,
    block_kind: event.block_kind === 'code' ? event.block_kind : undefined,
    display_code: eventString(event, 'display_code') || undefined,
    display_language: eventString(event, 'display_language') || undefined,
    comment: eventString(event, 'comment') || undefined,
    op: eventString(event, 'op') || undefined,
    result_kind: eventString(event, 'result_kind') || undefined,
    error: event.error as TranscriptForm['error'],
    stdout: eventString(event, 'stdout') || undefined,
    cards,
    silent: event.silent === true,
    started_at: typeof event.started_at === 'number' ? event.started_at : undefined,
    duration_ms: typeof event.duration_ms === 'number' ? event.duration_ms : undefined,
  };
}

function upsertRunningForm(
  iteration: TranscriptIteration,
  next: TranscriptForm,
): TranscriptIteration {
  const key = next.block_id == null ? '' : String(next.block_id);

  const forms = [...(iteration.forms ?? [])];
  const index = forms.findIndex((form) => String(form.block_id ?? '') === key);
  if (index < 0) forms.push(next);
  else {
    const defined = Object.fromEntries(
      Object.entries(next).filter(([, value]) => value !== undefined),
    ) as TranscriptForm;
    forms[index] = { ...forms[index], ...defined };
  }
  return { ...iteration, forms };
}

/** Replace Activity only on the form that already owns this routing key. */
function applyFormActivity(
  turn: RunningTurn,
  event: SseEvent,
  activity: ActivityProjection,
): RunningTurn {
  const position = eventIterationPosition(event);
  const iterationIndex = turn.iterations.findIndex((iteration) => iteration.position === position);
  if (iterationIndex < 0) return turn;

  const key = eventFormKey(event);
  const forms = [...(turn.iterations[iterationIndex].forms ?? [])];
  const formIndex = forms.findIndex((form) => String(form.block_id ?? '') === key);
  // Activity never creates its owner. `block.started`/`block.preview` creates the
  // form; an orphan snapshot is ignored instead of becoming a blank card.
  if (formIndex < 0) return turn;

  const previousHistory = forms[formIndex].activity?.history;
  if (
    previousHistory &&
    activity.history?.id === previousHistory.id &&
    activity.history.revision < previousHistory.revision
  ) {
    return turn;
  }

  forms[formIndex] = { ...forms[formIndex], activity };
  const iterations = [...turn.iterations];
  iterations[iterationIndex] = { ...iterations[iterationIndex], forms };
  return { ...turn, iterations };
}

/**
 * The bubble with the stored steps of its turn that come before its first live step.
 * A stored row can fill earlier steps but cannot replace the attached step.
 */
export function withStoredSteps(turn: RunningTurn, row: TranscriptTurn | undefined): RunningTurn {
  if (!turn.id || row?.turn_id !== turn.id || !row.iterations?.length) return turn;
  const first = turn.latestIteration ?? Math.min(
    ...turn.iterations.map((iteration) => iteration.position ?? Number.POSITIVE_INFINITY),
  );
  if (turn.latestIteration !== undefined) return mergeStoredPrefix(turn, row.iterations, first);
  const earlier = row.iterations.filter(
    (iteration) => typeof iteration.position === 'number' && iteration.position < first,
  );
  if (!earlier.length) return turn;
  return {
    ...turn,
    iterations: [...earlier, ...turn.iterations],
    iterationsOffset: row.iterations_offset,
  };
}

/** Fold one running-turn SSE frame into the transient turn snapshot. */
/** The run that the gateway gave to the event's step, if any. */
function eventRun(event: SseEvent): TraceRun | undefined {
  const run = event.run as TraceRun | undefined;
  return run && typeof run === 'object' && typeof run.head === 'number' ? run : undefined;
}

/**
 * Apply one event to the running turn. The gateway puts each live step into a run
 * (`run` on the event): the step keeps it, and the trace groups by it.
 */
export function reduceRunningTurnEvent(
  turn: RunningTurn | null,
  event: SseEvent,
): RunningTurn | null {
  const next = reduceStepEvent(turn, event);
  const run = eventRun(event);
  const position = eventIterationPosition(event);
  if (!next || !run || position <= 0 || next.status !== 'running') return next;
  if (event.turn_id && next.id && event.turn_id !== next.id) return next;
  return withRun(next, position, run);
}

function withRun(turn: RunningTurn, position: number, run: TraceRun): RunningTurn {
  const current = turn.iterations.find((iteration) => iteration.position === position);
  if (current?.run?.head === run.head && current.run.kind === run.kind) return turn;
  return updateRunningIteration(turn, position, (iteration) => ({ ...iteration, run }));
}

function reduceStepEvent(
  turn: RunningTurn | null,
  event: SseEvent,
): RunningTurn | null {
  const type = event.type;
  if (type === 'turn.started') {
    const startedId = eventString(event, 'turn_id');
    // The bubble we are already painting, if this frame names it. It carries the
    // image bytes `turn.started` never does — and OUR clock.
    const own = turn && (!turn.id || turn.id === startedId) ? turn : null;
    // A repeated start of the same turn keeps its earlier steps.
    const same = own?.id === startedId ? own : null;
    return {
      id: startedId,
      position: typeof event.position === 'number' ? event.position : own?.position,
      createdAt: typeof event.created_at === 'number' ? event.created_at : own?.createdAt,
      request: eventString(event, 'request'),
      requestKind: event.request_kind,
      council: event.council,
      answer: same?.answer ?? '',
      iterations: same?.iterations ?? [],
      iterationsOffset: same?.iterationsOffset,
      latestIteration: same?.latestIteration,
      streamBases: same?.streamBases,
      resumed: event.resumed === true || undefined,
      // `started_at` is the GATEWAY host's clock; the elapsed line under "Vis" is
      // `Date.now() - startedAt` on the device. Stamping our own bubble with the
      // foreign clock made that counter jump by the whole difference the instant
      // the frame landed — forward by the skew, or back to `0ms` on a phone
      // running ahead. Attach can rebase it because it has `server_time_ms`.
      startedAt: own
        ? own.startedAt
        : typeof event.started_at === 'number'
          ? event.started_at
          : Date.now(),
      status: 'running',
      // `turn.started` for an optimistically painted turn carries no image bytes.
      attachments: own?.attachments,
      imagePreviews: Array.isArray(event.attachments)
        ? event.attachments.filter((row) => typeof row?.filename === 'string' &&
            typeof row.media_type === 'string' && row.media_type.startsWith('image/'))
        : same?.imagePreviews,
    };
  }
  if (!turn || (turn.id && event.turn_id && event.turn_id !== turn.id)) return turn;
  // The gateway allocates the durable row after turn.started. Later frames carry
  // its canonical identity without resetting the trace or the device's clock.
  if (turn.id && event.turn_id === turn.id) {
    const position = typeof event.position === 'number' ? event.position : turn.position;
    const createdAt = typeof event.created_at === 'number' ? event.created_at : turn.createdAt;
    if (position !== turn.position || createdAt !== turn.createdAt) {
      turn = { ...turn, position, createdAt };
    }
  }
  // A settled bubble never re-animates on a trailing or replayed body frame.
  if (turn.status !== 'running') return turn;

  // A queued message sent with `→` lands at the start of the step it names, so its
  // bubble opens before that step's reasoning and work. A replayed frame repeats the
  // same list; it replaces, never doubles.
  if (type === 'event.elided' && event.turn_id === turn.id) {
    const position = eventIterationPosition(event) || turn.progress?.iteration || turn.iterations.at(-1)?.position || turn.latestIteration || 0;
    return position > 0 ? markPartialStep(turn, position) : turn;
  }
  if (type === 'turn.input') {
    const messages = Array.isArray(event.messages)
      ? (event.messages as DeliveredUserInput[]).filter(
          (message) => typeof message?.request === 'string',
        )
      : [];
    if (!messages.length) return turn;
    return updateRunningIteration(turn, eventIterationPosition(event), (iteration) => ({
      ...iteration,
      user_input: messages,
    }));
  }

  if (type === 'content.block.started') {
    const block = event.block as ContentBlock | undefined;
    if (
      !block ||
      typeof block.id !== 'string' ||
      !['conversation', 'visual', 'silence'].includes(block.type)
    ) return turn;
    // Complete presentation records are immutable. Replay keeps their first copy.
    if (turn.content?.some((current) => current.id === block.id)) return turn;
    return { ...turn, content: [...(turn.content ?? []), block], progress: undefined };
  }

  if (type === 'content.block.delta') {
    // Presentation records arrive complete, never as reasoning or prose fragments.
    if (turn.content?.some((block) => block.id === eventBlockKey(event))) return turn;
    const field = eventString(event, 'field');
    const blockId = eventBlockKey(event);
    const position = eventIterationPosition(event);
    const previousBase = turn.streamBases?.[blockId] ?? 0;
    let base = previousBase;
    const applyText = (current: string): string => {
      const next = applyBlockDelta(current, previousBase, event);
      base = next.base;
      return next.text;
    };
    const withBase = (next: RunningTurn): RunningTurn =>
      base === previousBase ? next : { ...next, streamBases: { ...next.streamBases, [blockId]: base } };
    if (field === 'text') {
      const next = updateRunningIteration(turn, position, (iteration) => ({
        ...iteration,
        thinking: applyText(iteration.thinking ?? ''),
      }));
      return withBase({ ...next, progress: undefined });
    }
    if (field === 'markdown' && blockId.includes(':assistant-prose:')) {
      const next = updateRunningIteration(turn, position, (iteration) => ({
        ...iteration,
        assistant_prose: applyText(iteration.assistant_prose ?? ''),
      }));
      return withBase({ ...next, answer: '', progress: undefined });
    }
    if (field === 'markdown') {
      return withBase({
        ...turn,
        answer: applyText(turn.answer),
        answerStep: position > 0 ? position : turn.answerStep,
        progress: undefined,
      });
    }
    return turn;
  }

  if (turn.previewStep !== undefined && turn.previewStep === eventIterationPosition(event) &&
      (type === 'iteration.completed' || type === 'iteration.error' || type === 'provider.retry' ||
       type === 'block.started' || type === 'block.output')) {
    turn = { ...turn, previewStep: undefined };
  }

  if (type === 'iteration.completed') {
    const position = eventIterationPosition(event);
    const attached = Array.isArray(event.attachments)
      ? (event.attachments as IterationAttachment[])
      : undefined;
    const next = updateRunningIteration(turn, position, (iteration) => ({
      ...iteration,
      // Present null deliberately rejects a raw fragment; only omission falls back.
      thinking: Object.prototype.hasOwnProperty.call(event, 'thinking')
        ? eventString(event, 'thinking')
        : iteration.thinking,
      presentation_content: Array.isArray(event.presentation_content)
        ? (event.presentation_content as ContentBlock[])
        : iteration.presentation_content,
      assistant_prose: Array.isArray(event.presentation_content)
        ? undefined
        : eventString(event, 'assistant_prose') || iteration.assistant_prose,
      attachments: attached?.length ? attached : iteration.attachments,
      error: undefined,
    }));
    const promoted = next.iterations.find(
      (iteration) => iteration.position === position,
    )?.assistant_prose;
    const streamBases = next.streamBases && { ...next.streamBases };
    if (streamBases) {
      if (Object.prototype.hasOwnProperty.call(event, 'thinking')) {
        delete streamBases[`${turn.id}:reasoning:${position}`];
      }
      if (Array.isArray(event.presentation_content) || eventString(event, 'assistant_prose')) {
        delete streamBases[`${turn.id}:assistant-prose:${position}`];
      }
    }
    return {
      ...next,
      answer: promoted ? '' : turn.answer,
      progress: undefined,
      streamBases,
    };
  }

  if (type === 'block.preview') {
    if (event.form_index === 0 && !event.code && !event.display_code && !event.comment && !event.op) {
      const position = eventIterationPosition(event);
      const next = updateRunningIteration(turn, position, (iteration) => iteration);
      return { ...next, previewStep: position, progress: undefined };
    }
    const form = formFromEvent(event);
    if (!form.block_id) return turn;
    const position = eventIterationPosition(event);
    const next = updateRunningIteration(turn, position, (iteration) =>
      upsertRunningForm(iteration, form),
    );
    return { ...next, progress: undefined };
  }

  if (type === 'block.activity') {
    const activity = activityProjectionFromWire(event.activity);
    return activity ? applyFormActivity(turn, event, activity) : turn;
  }

  if (type === 'block.started' || type === 'block.output') {
    const form = formFromEvent(event);
    if (!form.block_id) return turn;
    const position = eventIterationPosition(event);
    const next = updateRunningIteration(turn, position, (iteration) =>
      upsertRunningForm(iteration, form),
    );
    if (type === 'block.output') return { ...next, progress: undefined };
    return {
      ...next,
      progress: {
        kind: 'code',
        iteration: position,
        operation: form.scope,
      },
    };
  }

  if (type === 'turn.progress') {
    if (turn.id && typeof event.turn_id === 'string' && event.turn_id !== turn.id) return turn;
    const phase = eventString(event, 'progress');
    const kind = phase === 'python' ? 'running-block' : phase;
    const displayLanguage = eventString(event, 'display_language') || (phase === 'python' ? 'Python' : undefined);
    const wait = kind === 'extension-readiness' ? event.extension_wait : undefined;
    const extensionWait =
      wait &&
      (wait.stage === 'waiting' || wait.stage === 'preparing') &&
      Number.isFinite(wait.started_at) &&
      wait.started_at >= 0
        ? wait
        : undefined;
    // Use the gateway's sampled offset so a clock difference never changes the elapsed time.
    const extensionWaitStartedAt =
      extensionWait && typeof event.ts === 'number'
        ? Date.now() - Math.max(0, event.ts - extensionWait.started_at)
        : extensionWait?.started_at;
    const rawIteration = event.iteration;
    const iteration =
      typeof rawIteration === 'number'
        ? rawIteration
        : typeof rawIteration === 'string' && rawIteration.trim()
          ? Number(rawIteration)
          : undefined;
    return {
      ...turn,
      resumed: undefined,
      progress: kind
        ? {
            kind,
            iteration: Number.isFinite(iteration) ? iteration : undefined,
            command: eventString(event, 'cmd') || undefined,
            operation: eventString(event, 'op') || undefined,
            label: eventString(event, 'label') || undefined,
            phrase: eventString(event, 'phrase') || undefined,
            model: eventString(event, 'model') || undefined,
            wait: kind === 'provider-wait' ? providerWaitFromEvent(event) : undefined,
            busy: kind === 'running-block' ? blockBusyFromEvent(event, displayLanguage) : undefined,
            displayLanguage,
            extensionWait,
            extensionWaitStartedAt,
            transcription: kind === 'attachment-transcription' ? transcriptionFromEvent(event) : undefined,
          }
        : undefined,
    };
  }

  if (type === 'iteration.error' || type === 'provider.retry') {
    const position = eventIterationPosition(event);
    const next = updateRunningIteration(turn, position, (iteration) => ({
      ...iteration,
      error: (event.error_data ??
        event.error ??
        event.detail ??
        'retrying') as TranscriptIteration['error'],
    }));
    return (turn.progress?.iteration ?? 0) > position ? next : { ...next, progress: undefined };
  }

  return turn;
}

export function markPartialStep(turn: RunningTurn, position: number): RunningTurn {
  return updateRunningIteration(turn, position, (step) => step.partial ? step : { ...step, partial: true });
}

/** A block without a duration or an error did not report its end. */
function hasOpenBlock(step: TranscriptIteration): boolean {
  return (step.forms ?? []).some((form) => form.duration_ms == null && form.error == null);
}

/**
 * The snapshot replaces the open step; it does not dispatch live effects.
 * Blocks run one at a time, so an earlier step with an open block lost its end while the
 * stream was away. Mark it partial: the stored step then replaces it.
 */
export function foldAttachedTurn(
  held: RunningTurn | null, snapshot: AttachedTurn, serverTime?: number,
): RunningTurn | null {
  const own = held?.id === snapshot.turn_id ? held : null;
  const folded = snapshot.frames.reduce<RunningTurn | null>((state, frame) => reduceRunningTurnEvent(
    state, frame.type === 'event.elided' && frame.iteration === undefined ? { ...frame, iteration: snapshot.iteration } : frame,
  ), null);
  const turn = folded && snapshot.is_truncated && snapshot.iteration > 0 ? markPartialStep(folded, snapshot.iteration) : folded;
  if (!turn || turn.id !== snapshot.turn_id) return null;
  const earlier = own?.iterations
    .filter((step) => (step.position ?? 0) < snapshot.iteration)
    .map((step) => !step.partial && hasOpenBlock(step) ? { ...step, partial: true } : step) ?? [];
  const start = own?.startedAt ?? (serverTime === undefined ? turn.startedAt
    : Date.now() - Math.max(0, serverTime - turn.startedAt));
  return {
    ...turn,
    position: turn.position ?? own?.position,
    createdAt: turn.createdAt ?? own?.createdAt,
    iterations: [...earlier, ...turn.iterations.filter((step) => (step.position ?? 0) >= snapshot.iteration)],
    latestIteration: snapshot.iteration,
    attachments: own?.attachments ?? (held?.id === undefined ? held?.attachments : undefined),
    imagePreviews: turn.imagePreviews ?? own?.imagePreviews,
    cancelling: own?.status === 'running' ? own.cancelling : undefined,
    startedAt: start,
  };
}

/** A trace can include the open step. The attach state owns that step. */
export function mergeStoredPrefix(
  turn: RunningTurn, rows: readonly TranscriptIteration[], before: number, replace: ReadonlySet<number> = new Set(),
): RunningTurn {
  const steps = new Map(turn.iterations.map((step) => [step.position, step]));
  for (const [index, row] of rows.entries()) {
    const position = row.position ?? index + 1;
    if (position < before && (!steps.has(position) || replace.has(position))) steps.set(position, { ...row, position });
  }
  if (steps.size === turn.iterations.length && turn.iterations.every((step) => steps.get(step.position) === step)) return turn;
  return { ...turn, iterations: [...steps.values()].sort((a, b) => (a.position ?? 0) - (b.position ?? 0)) };
}
