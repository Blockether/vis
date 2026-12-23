/**
 * The transcript steps of a session (docs/TRANSCRIPT.md). This store is the only holder of
 * steps. Live events, attach and reads go through one pure reducer. It never infers an
 * end: `status` comes from the gateway. Open work of a turn that the gateway does not run
 * shows as `unknown`.
 */
import { settleActivity, type ActivityProjection } from './activity';
import { TURN_TERMINAL_EVENTS } from './gateway-vocabulary.generated';
import type { AttachedTurn, SseEvent, StepRevision, TraceRun, TranscriptBlock, TranscriptStep } from './types';

interface StepEntry {
  /** What the gateway last said about the step. */
  head: StepRevision;
  /** The held data. It can be older than `head`; then a read is needed. */
  step?: TranscriptStep;
  /** The count of the last action that changed this entry. */
  touched: number;
  /** An event of the step did not fit the stream. */
  elided?: boolean;
}

interface TurnSteps {
  entries: ReadonlyMap<string, StepEntry>;
  /** The count of the last attach. A read that started before it is void. */
  attached: number;
  /**
   * The gateway does not run this turn since this device time, so its open work shows still.
   * Null: it did not run when this client first read it. Absent: it can run.
   */
  stoppedAt?: number | null;
}

export interface TranscriptState {
  /** Counts the actions. A read takes it before the request as `since`. */
  seq: number;
  turns: ReadonlyMap<string, TurnSteps>;
  /** The turn that the last attach named, null when none ran. Absent before an attach. */
  running?: string | null;
}

export type TranscriptAction =
  | { type: 'event'; event: SseEvent }
  /** `turnId` is null when the gateway runs no turn. */
  | { type: 'attach'; turnId: string | null; steps: readonly StepRevision[]; openStep?: TranscriptStep }
  | {
      type: 'read';
      turnId: string;
      /** `seq` of the state when the request started. */
      since: number;
      revisions: readonly StepRevision[];
      steps: readonly TranscriptStep[];
      /** The events of the turn that arrived during the request, in order. */
      during?: readonly SseEvent[];
    };

export const emptyTranscript: TranscriptState = { seq: 0, turns: new Map() };

/** The turns that hold steps. A row of the transcript keeps the steps that it came with. */
const TURN_LIMIT = 48;

const NO_TURN: TurnSteps = { entries: new Map(), attached: 0 };

const headOf = (step: TranscriptStep): StepRevision => ({
  id: step.id,
  position: step.position,
  revision: step.revision,
  status: step.status,
});

const isStale = ({ head, step, elided }: StepEntry): boolean =>
  elided || !step || step.revision !== head.revision || step.status !== head.status;

/** An answer equal to the held step keeps the held object, so memoised rows hold. */
const isHeld = (entry: StepEntry | undefined, step: TranscriptStep): boolean =>
  !!entry?.step && !isStale(entry) && entry.step.revision === step.revision &&
  (entry.step === step || JSON.stringify(entry.step) === JSON.stringify(step));

/** The action of `turn` in `session.attached`. */
export const attachAction = (turn: AttachedTurn | null | undefined): TranscriptAction =>
  ({ type: 'attach', turnId: turn?.turn_id ?? null, steps: turn?.steps ?? [], openStep: turn?.open_step });

const isOpen = ({ entries }: TurnSteps): boolean =>
  [...entries.values()].some(({ head }) => head.status === 'running');

/** An attach names the only turn that runs. The open work of every other turn stands still. */
function withRunning(state: TranscriptState, running: string | null, now: number): TranscriptState {
  const turns = new Map(state.turns);
  let changed = false;
  for (const [id, turn] of turns) {
    if (id === running || turn.stoppedAt !== undefined || !isOpen(turn)) continue;
    turns.set(id, { ...turn, stoppedAt: now });
    changed = true;
  }
  return changed || state.running !== running ? { ...state, turns, running } : state;
}

const isTurnEnd = (event: SseEvent): boolean => (TURN_TERMINAL_EVENTS as readonly string[]).includes(
  event.type === 'event.elided' ? String(event.event_type) : event.type);

/** `now` is the device time, which also runs the clocks of running blocks. */
export function reduceTranscript(before: TranscriptState, action: TranscriptAction, now = Date.now()): TranscriptState {
  const state = action.type === 'attach' ? withRunning(before, action.turnId, now) : before;
  const seq = state.seq + 1;
  const turnId = action.type === 'event' ? action.event.turn_id : action.turnId;
  if (typeof turnId !== 'string' || !turnId) return state;
  const held = state.turns.get(turnId);
  const turn = held ?? NO_TURN;
  const entries = new Map(turn.entries);
  let attached = turn.attached;
  let { stoppedAt } = turn;
  if (action.type === 'attach') stoppedAt = undefined;
  else if (action.type === 'event') {
    if (isTurnEnd(action.event)) stoppedAt ??= now;
    else if (action.event.step_id || action.event.type === 'step.updated') stoppedAt = undefined;
  }
  else if (!held && state.running !== undefined && state.running !== turnId) stoppedAt = null;
  let changed = !!held && stoppedAt !== turn.stoppedAt;
  const put = (entry: Omit<StepEntry, 'touched'>) => {
    entries.set(entry.head.id, { ...entry, touched: seq });
    changed = true;
  };
  /** A revision that the gateway named. It differs from the held one: a read is needed. */
  const announce = (head: StepRevision) => {
    const entry = entries.get(head.id);
    if (entry && entry.head.revision === head.revision && entry.head.status === head.status) return;
    put({ head, step: entry?.step });
  };

  if (action.type === 'attach') {
    attached = seq;
    changed = true;
    const listed = new Set(action.steps.map((head) => head.id));
    for (const id of entries.keys()) if (!listed.has(id)) entries.delete(id);
    action.steps.forEach(announce);
    const open = action.openStep;
    if (open && listed.has(open.id) && !isHeld(entries.get(open.id), open)) {
      put({ head: headOf(open), step: open });
    }
    // This attach voids a read on its way, so each stale step counts as news.
    for (const entry of [...entries.values()]) if (isStale(entry)) put(entry);
  } else if (action.type === 'read') {
    if (action.since < turn.attached) return state;
    for (const step of action.steps) {
      const entry = entries.get(step.id);
      if (isHeld(entry, step)) continue;
      if (!entry || entry.touched <= action.since) {
        put({ head: headOf(step), step });
      } else if (isStale(entry) && step.revision > (entry.step?.revision ?? 0)) {
        // Newer events arrived first and could not be applied. They can apply to the answer.
        const next = withEvents(step, action.during ?? []);
        put({
          head: next.revision >= entry.head.revision ? headOf(next) : entry.head,
          step: next,
          // The answer can be older than the event that did not fit.
          elided: entry.elided,
        });
      }
    }
    for (const head of action.revisions) {
      const entry = entries.get(head.id);
      if (!entry || entry.touched <= action.since) announce(head);
    }
  } else {
    applyEvent(action.event, entries, put, announce);
  }

  if (!changed) return state;
  const turns = new Map(state.turns);
  turns.delete(turnId);
  turns.set(turnId, { entries, attached, stoppedAt });
  // The oldest turns go first. A running turn stays.
  for (const [id, other] of state.turns) {
    if (turns.size <= TURN_LIMIT) break;
    if (id !== turnId && (other.stoppedAt !== undefined || !isOpen(other))) turns.delete(id);
  }
  return { ...state, seq, turns };
}

function applyEvent(
  event: SseEvent,
  entries: ReadonlyMap<string, StepEntry>,
  put: (entry: Omit<StepEntry, 'touched'>) => void,
  announce: (head: StepRevision) => void,
): void {
  if (event.type === 'step.updated') {
    const step = event.step as TranscriptStep;
    if (event.previous) announce(event.previous as StepRevision);
    const entry = entries.get(step.id);
    if (!entry || step.revision > entry.head.revision ||
        (step.revision === entry.head.revision && isStale(entry))) {
      put({ head: headOf(step), step });
    }
    return;
  }
  if (event.type === 'event.elided') {
    const id = event.step_id;
    if (typeof id !== 'string') return;
    const entry = entries.get(id);
    const head: StepRevision = entry?.head ??
      { id, position: positionOf(id), revision: 0, status: 'running' };
    put({ head, step: entry?.step, elided: true });
    return;
  }
  if (event.type === 'block.updated' || event.type === 'step.text') {
    const id = event.step_id as string;
    const revision = event.revision as number;
    const entry = entries.get(id);
    if (entry && revision <= entry.head.revision) return;
    const head: StepRevision = {
      id,
      position: entry?.head.position ?? positionOf(id),
      revision,
      status: entry?.head.status ?? 'running',
    };
    const held = entry && !isStale(entry) && entry.step?.revision === event.base_revision
      ? entry.step
      : undefined;
    put({ head, step: (held && withChange(held, event)) ?? entry?.step });
    return;
  }
  if ((TURN_TERMINAL_EVENTS as readonly string[]).includes(event.type)) {
    if (Array.isArray(event.steps)) (event.steps as StepRevision[]).forEach(announce);
  }
}

/** A step id is `<turn id>:<position>`. */
const positionOf = (id: string): number => Number(id.slice(id.lastIndexOf(':') + 1));

/** The step after one `step.text` or `block.updated`. Undefined: the held step misses data. */
function withChange(step: TranscriptStep, event: SseEvent): TranscriptStep | undefined {
  const next = event.type === 'step.text' ? withText(step, event) : withBlock(step, event);
  const run = event.run as TraceRun | undefined;
  return next && { ...next, revision: event.revision as number, ...(run ? { run } : {}) };
}

/** `step` after each event that continues its revision. */
function withEvents(step: TranscriptStep, events: readonly SseEvent[]): TranscriptStep {
  let next = step;
  for (const event of events) {
    if (event.step_id !== step.id || event.base_revision !== next.revision) continue;
    if (event.type !== 'step.text' && event.type !== 'block.updated') continue;
    next = withChange(next, event) ?? next;
  }
  return next;
}

/** `text` replaces all held text after `offset` (UTF-16). Undefined: the held text is too short. */
function withText(step: TranscriptStep, event: SseEvent): TranscriptStep | undefined {
  const field = event.field as 'thinking' | 'assistant_prose';
  const current = step[field] ?? '';
  const offset = event.offset as number;
  if (offset > current.length) return undefined;
  return { ...step, [field]: current.slice(0, offset) + (event.text as string) };
}

/** Replace one block. Undefined: its Activity names a row that is neither held nor sent. */
function withBlock(step: TranscriptStep, event: SseEvent): TranscriptStep | undefined {
  let block = event.block as TranscriptBlock;
  const index = step.blocks.findIndex((held) => held.id === block.id);
  if (Array.isArray(event.row_ids) && block.activity) {
    const activity = withRows(block.activity, step.blocks[index]?.activity, event.row_ids as string[]);
    if (!activity) return undefined;
    block = { ...block, activity };
  }
  const blocks = [...step.blocks];
  if (index >= 0) blocks[index] = block;
  else blocks.splice(blocks.filter((held) => held.index < block.index).length, 0, block);
  return { ...step, blocks };
}

function withRows(
  sent: ActivityProjection,
  held: ActivityProjection | undefined,
  ids: readonly string[],
): ActivityProjection | undefined {
  const rows = new Map([...(held?.rows ?? []), ...sent.rows].map((row) => [row.id, row]));
  const merged = ids.map((id) => rows.get(id));
  if (merged.some((row) => !row)) return undefined;
  return { ...sent, rows: merged as ActivityProjection['rows'] };
}

const shownSteps = new WeakMap<StepEntry, TranscriptStep>();

/**
 * The held step with the status that the gateway named. A block cannot run in a closed step:
 * until the read, it takes the status of the step, as the gateway closes it.
 * The same object until the entry changes.
 */
function shownStep(entry: StepEntry): TranscriptStep[] {
  const { head, step } = entry;
  if (!step) return [];
  if (step.status === head.status) return [step];
  let shown = shownSteps.get(entry);
  if (!shown) {
    const { status } = head;
    shown = { ...step, status, blocks: status === 'running' ? step.blocks
      : step.blocks.map((block) => block.status === 'running' ? { ...block, status } : block) };
    shownSteps.set(entry, shown);
  }
  return [shown];
}

/** Open work of a turn that does not run: no end is known, so it keeps the time that it had. */
function stillStep(step: TranscriptStep, stoppedAt: number | null): TranscriptStep {
  if (step.status !== 'running') return step;
  const stillBlock = (block: TranscriptBlock): TranscriptBlock => {
    if (block.status !== 'running') return block;
    const seconds = stoppedAt === null || block.started_at === undefined ? 0
      : Math.floor((stoppedAt - block.started_at) / 1_000);
    return {
      ...block, status: 'unknown',
      ...(block.duration_ms === undefined && seconds > 0 ? { duration_ms: seconds * 1_000 } : {}),
      ...(block.activity ? { activity: settleActivity(block.activity, 'idle') } : {}),
    };
  };
  return { ...step, status: 'unknown', blocks: step.blocks.map(stillBlock) };
}

const stepLists = new WeakMap<TurnSteps, readonly TranscriptStep[]>();
const NO_STEPS: readonly TranscriptStep[] = [];

/**
 * The held steps of a turn by position. A held step that is older than the gateway's answer
 * shows the status that the gateway named, so a closed step never shows as running. Nothing
 * runs in a turn that the gateway does not run.
 * The list keeps its identity until the turn changes.
 */
export function transcriptSteps(state: TranscriptState, turnId: string): readonly TranscriptStep[] {
  const turn = state.turns.get(turnId);
  if (!turn) return NO_STEPS;
  let steps = stepLists.get(turn);
  if (!steps) {
    steps = [...turn.entries.values()]
      .flatMap(shownStep)
      .map((step) => turn.stoppedAt === undefined ? step : stillStep(step, turn.stoppedAt))
      .sort((left, right) => left.position - right.position);
    stepLists.set(turn, steps);
  }
  return steps;
}

export interface StaleStep {
  position: number;
  /** Changes when the gateway says something new about the step. */
  touched: number;
}

/** The steps of a turn that need a read, by position. */
export function staleSteps(state: TranscriptState, turnId: string): StaleStep[] {
  return [...(state.turns.get(turnId)?.entries.values() ?? [])]
    .filter(isStale)
    .map(({ head, touched }) => ({ position: head.position, touched }))
    .sort((left, right) => left.position - right.position);
}

/** True when the store has an entry for the step, held or only named. */
export function knowsStep(state: TranscriptState, turnId: string, stepId: string): boolean {
  return !!state.turns.get(turnId)?.entries.has(stepId);
}
