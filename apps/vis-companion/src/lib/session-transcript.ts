/**
 * The transcript steps of one session in this client: the reducer of `transcript-store.ts`,
 * its subscribers and the reads of the steps that it lists as stale. A turn has one read at a
 * time. Automatic reads run only while a screen listens.
 */
import {
  emptyTranscript,
  knowsStep,
  reduceTranscript,
  staleSteps,
  transcriptSteps,
  type StaleStep,
  type TranscriptAction,
  type TranscriptState,
} from './transcript-store';
import type { SseEvent, TranscriptStep, TranscriptTurn, TurnSteps } from './types';

/** `positions` selects steps; without it the read has every step of the turn. */
export type TurnStepsRead = (
  turnId: string,
  positions: readonly number[] | undefined,
  signal?: AbortSignal,
  urgent?: boolean,
) => Promise<TurnSteps>;

const RETRY_MS = [500, 1_000, 2_000, 5_000, 10_000, 30_000];

/** The events of one read that the store keeps. After more events, one more read repairs. */
const DURING_LIMIT = 512;

/** The gateway refused the read. The same request gets the same answer. */
const isRefused = (cause: unknown): boolean => {
  const status = (cause as { status?: unknown } | null)?.status;
  return status === 400 || status === 404 || status === 410;
};

/** A stored row that came without its earlier steps. */
const isWindow = (turn: TranscriptTurn): boolean =>
  turn.status !== 'running' && !(turn as { provisional?: boolean }).provisional &&
  (turn.steps?.length ?? 0) < (turn.revisions?.length ?? 0);

export class SessionTranscript {
  state: TranscriptState = emptyTranscript;
  private readonly read: TurnStepsRead;
  private readonly listeners = new Set<() => void>();
  private readonly flights = new Map<string, Promise<void>>();
  /** The step events that arrive during each read, with the turn of that read. */
  private readonly during = new Map<SseEvent[], string>();
  private readonly retries = new Map<string, ReturnType<typeof setTimeout>>();
  private readonly failures = new Map<string, number>();
  /** Stale steps that a read did not repair. They wait for news from the gateway. */
  private readonly answered = new Map<string, Map<number, number>>();
  private scheduled = false;

  constructor(read: TurnStepsRead) {
    this.read = read;
  }

  get observed(): boolean {
    return this.listeners.size > 0;
  }

  subscribe = (listener: () => void): (() => void) => {
    this.listeners.add(listener);
    this.schedule();
    return () => {
      this.listeners.delete(listener);
      if (this.listeners.size) return;
      for (const timer of this.retries.values()) clearTimeout(timer);
      this.retries.clear();
    };
  };

  dispatch(action: TranscriptAction): void {
    if (action.type === 'event') {
      for (const [events, turnId] of this.during) {
        if (turnId === action.event.turn_id && events.push(action.event) > DURING_LIMIT) events.shift();
      }
    } else if (action.type === 'attach') {
      // The stream is back, so no turn waits for its next try.
      for (const timer of this.retries.values()) clearTimeout(timer);
      this.retries.clear();
      this.failures.clear();
    }
    const next = reduceTranscript(this.state, action, Date.now());
    if (next === this.state) return;
    this.state = next;
    for (const turnId of this.answered.keys()) if (!next.turns.has(turnId)) this.answered.delete(turnId);
    for (const listener of [...this.listeners]) listener();
    this.schedule();
  }

  /**
   * Turns of a transcript read that started when the state had `since`. A window omits
   * earlier steps; they stay unread until a view asks for them.
   */
  page(turns: readonly TranscriptTurn[], since: number): void {
    for (const turn of turns) {
      if (!turn.turn_id || !turn.steps) continue;
      const sent = new Set(turn.steps.map((step) => step.id));
      this.dispatch({
        type: 'read',
        turnId: turn.turn_id,
        since,
        revisions: (turn.revisions ?? []).filter((head) =>
          sent.has(head.id) || knowsStep(this.state, turn.turn_id, head.id)),
        steps: turn.steps,
      });
    }
  }

  steps(turnId: string): readonly TranscriptStep[] {
    return transcriptSteps(this.state, turnId);
  }

  /**
   * `turn` with the held steps. The same object when they are its own. A stored row that shows
   * a window keeps its start: the view adds the earlier steps when the reader can take them.
   */
  withSteps<T extends TranscriptTurn>(turn: T): T {
    const first = isWindow(turn) ? (turn.steps?.[0]?.position ?? Infinity) : 0;
    return this.merged(turn, this.steps(turn.turn_id).filter((step) => step.position >= first));
  }

  /** Rows that arrive now, with every held step, so a turn that was read whole paints whole. */
  wholeRows<T extends TranscriptTurn>(turns: T[]): T[] {
    return turns.map((turn) => this.merged(turn, this.steps(turn.turn_id)));
  }

  private merged<T extends TranscriptTurn>(turn: T, steps: readonly TranscriptStep[]): T {
    if (!steps.length || (steps.length === turn.steps?.length &&
        steps.every((step, index) => step === turn.steps[index]))) return turn;
    return { ...turn, steps: steps as TranscriptStep[] };
  }

  /** `turns` with the held steps. The same array when no turn changes. */
  withAllSteps<T extends TranscriptTurn>(turns: T[]): T[] {
    const next = turns.map((turn) => this.withSteps(turn));
    return next.some((turn, index) => turn !== turns[index]) ? next : turns;
  }

  /** Every step of `turn`, or null when the store does not hold them all. */
  heldSteps(turn: TranscriptTurn): TranscriptStep[] | null {
    const steps = this.steps(turn.turn_id);
    const held = new Map(steps.map((step) => [step.id, step.revision]));
    const complete = (turn.revisions ?? []).every((head) => (held.get(head.id) ?? 0) >= head.revision);
    return steps.length && complete && !staleSteps(this.state, turn.turn_id).length
      ? [...steps] : null;
  }

  /** Every step of `turn`. Only the missing and stale ones are read. */
  async complete(
    turn: Pick<TranscriptTurn, 'turn_id' | 'revisions'>,
    signal?: AbortSignal,
    urgent?: boolean,
  ): Promise<TranscriptStep[]> {
    const flight = this.flights.get(turn.turn_id);
    if (flight) {
      await flight;
      return this.complete(turn, signal, urgent);
    }
    signal?.throwIfAborted();
    const held = new Map(this.steps(turn.turn_id).map((step) => [step.id, step.revision]));
    if (!held.size) return this.readNow(turn.turn_id, undefined, signal, urgent);
    const positions = new Set(staleSteps(this.state, turn.turn_id).map((step) => step.position));
    for (const head of turn.revisions ?? []) {
      if ((held.get(head.id) ?? 0) < head.revision) positions.add(head.position);
    }
    if (!positions.size) return [...this.steps(turn.turn_id)];
    return this.readNow(turn.turn_id, [...positions].sort((a, b) => a - b), signal, urgent);
  }

  /** Read every step of a turn again, after a read on its way. Each caller has its own read and signal. */
  async readAll(
    turnId: string,
    signal?: AbortSignal,
    urgent?: boolean,
  ): Promise<TranscriptStep[]> {
    await this.flights.get(turnId);
    return this.readNow(turnId, undefined, signal, urgent);
  }

  /** Start a read now. A later automatic read of the turn waits for it. */
  private async readNow(
    turnId: string,
    positions?: readonly number[],
    signal?: AbortSignal,
    urgent?: boolean,
  ): Promise<TranscriptStep[]> {
    signal?.throwIfAborted();
    const flight = this.fetch(turnId, positions, signal, urgent);
    const tracked = flight.catch(() => undefined).finally(() => {
      if (this.flights.get(turnId) === tracked) this.flights.delete(turnId);
      this.schedule();
    });
    this.flights.set(turnId, tracked);
    await flight;
    return [...this.steps(turnId)];
  }

  private async fetch(
    turnId: string,
    positions: readonly number[] | undefined,
    signal?: AbortSignal,
    urgent?: boolean,
  ): Promise<void> {
    const since = this.state.seq;
    const during: SseEvent[] = [];
    this.during.set(during, turnId);
    try {
      const answer = await this.read(turnId, positions, signal, urgent);
      signal?.throwIfAborted();
      this.dispatch({ type: 'read', turnId, since, revisions: answer.revisions, steps: answer.steps, during });
    } finally {
      this.during.delete(during);
    }
  }

  private wanted(turnId: string): StaleStep[] {
    const answered = this.answered.get(turnId);
    return staleSteps(this.state, turnId).filter((step) => answered?.get(step.position) !== step.touched);
  }

  private schedule(): void {
    if (this.scheduled || !this.observed) return;
    this.scheduled = true;
    // One batch of events makes one request.
    queueMicrotask(() => {
      this.scheduled = false;
      if (this.observed) for (const turnId of this.state.turns.keys()) this.pump(turnId);
    });
  }

  private pump(turnId: string): void {
    if (this.flights.has(turnId) || this.retries.has(turnId)) return;
    const asked = this.wanted(turnId);
    if (!asked.length) return;
    // News that came during the read differs from `touched`, so it gets a read of its own.
    const noteAnswered = () => {
      this.failures.delete(turnId);
      this.answered.set(turnId, new Map([
        ...(this.answered.get(turnId) ?? []),
        ...asked.map((step): [number, number] => [step.position, step.touched]),
      ]));
    };
    const flight = this.fetch(turnId, asked.map((step) => step.position))
      .then(noteAnswered)
      .catch((cause: unknown) => {
        if (isRefused(cause)) {
          noteAnswered();
          return;
        }
        const failures = this.failures.get(turnId) ?? 0;
        this.failures.set(turnId, failures + 1);
        this.retries.set(turnId, setTimeout(() => {
          this.retries.delete(turnId);
          this.schedule();
        }, RETRY_MS[Math.min(failures, RETRY_MS.length - 1)]));
      })
      .finally(() => {
        this.flights.delete(turnId);
        this.schedule();
      });
    this.flights.set(turnId, flight);
  }
}
