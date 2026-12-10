import { Cause, Data, Effect } from 'effect';
import { activityStreamDecoder } from './activity';
import type { GatewayStreamReason } from './diagnostics';
import {
  applyAgentChanges, ATTACH_RETRY_MS, GatewayError, isAttachAccessError, mergeAgents, nextAttachRetryDelay, queuedTurnFromWire, REQUEST_TIMEOUT_MS,
  taskFromWire, teamChangesFromWire, teamClocksFromWire, teamRowsFromWire, TURN_STREAM_EVENT_TYPES, TURN_TERMINAL_EVENT_TYPES,
  type AgentChange, type AttachControl, type AttachFloor, type BackgroundTask, type GatewayClient, type StreamReady,
} from './gateway';
import { registerMemoryOwner, type MemoryCell } from './perf';
import type { SessionAttached, SseEvent, Subagent, TeamClock } from './types';
import { onAway, onWake } from './wake';

type SessionListener = (event: SseEvent) => void;
/** Frames after which a turn is no longer in the queue. */
const QUEUE_LEAVE_EVENTS = new Set([
  'turn.queued.deleted', 'turn.queued.drained', 'turn.queued.sent',
  'turn.started', 'turn.completed', 'turn.failed', 'turn.cancelled',
]);
type ConnectionListener = (connected: boolean) => void;
type ResumePoint = { after: number; epoch: string };
type Elision = {
  kind: 'elision'; seq: number; epoch: string; type: string; tid: string; iteration?: number; viewId?: string;
  due?: number; attempts: number; parked?: boolean; byIdAttempts?: number;
};
type Receipt = { kind: 'receipt'; tid: string; due?: number };
type Unresolved = Elision | Receipt;
type ColdWindow = { floor?: AttachFloor; held: ReadonlySet<string>; drop: (tid: string) => void };
type ColdReads = {
  seq: number; epoch: string; openTid?: string; gaps: Set<number | undefined>; window?: ColdWindow;
  accepting: boolean; hasScreen: boolean; pending: number; failed: boolean;
};
type ActiveGeneration = { kind: 'attached'; id: number; epoch: string; orderSeq: number; isLive: boolean; hasDetail: boolean };
type PendingGeneration = { kind: 'attaching'; id: number; resume?: ResumePoint; prior?: ActiveGeneration;
  explicit: boolean; proof?: readonly string[]; deadline?: ReturnType<typeof setTimeout>;
  refreshTimer?: ReturnType<typeof setTimeout> };
type Generation =
  | { kind: 'detached'; resume?: ResumePoint; prior?: ActiveGeneration; proof?: readonly string[] }
  | PendingGeneration | ActiveGeneration;
type Session = {
  state: Generation;
  unproven?: boolean;
  crossedBoundary?: boolean;
  solo?: boolean;
  retryAt?: number;
  retryMs?: number;
  snapshotMisses?: number;
  snapshotWaitMs?: number;
  recovery: SessionRecovery;
  listeners: Set<SessionListener>;
  teamListeners: Set<() => void>;
  idleSince?: number;
  decode: ReturnType<typeof activityStreamDecoder>;
  taskChanges: Map<string, { seq: number; row: BackgroundTask | null }>;
  teamChanges: Map<string, AgentChange>;
  teamClockChanges: Map<string, TeamClock>;
  goalChanged: boolean;
  nameChanged: boolean;
};
class ControlFailure extends Data.TaggedError('ControlFailure')<{ readonly cause: unknown }> {}

type Stream = {
  ready: StreamReady;
  signal: AbortSignal;
  lastId: number;
  members: Set<string>;
  detachTimer?: ReturnType<typeof setTimeout>;
  detachMs?: number;
  sending: boolean;
};

const MAX_RECENT_SESSIONS = 7;
const RECENT_IDLE_MS = 5 * 60_000;
const RESYNC_MIN_INTERVAL_MS = 1_000;
const RECONNECT_GRACE_MS = 4_000;
const REPLACE_ATTACH_WAIT_MS = 4_000;
const SUPERVISOR_INTERVAL_MS = 10_000;
const TASK_EVENTS = new Set(['task.started', 'task.updated', 'task.ended']);

function activeGeneration(state: Generation): ActiveGeneration | undefined {
  return state.kind === 'attached' ? state : state.prior;
}

function resumePoint(entry: Session, fromPrior = false): ResumePoint | undefined {
  const { state, recovery } = entry;
  if (recovery.blocksResume || recovery.baselineIncomplete) return undefined;
  if (state.kind === 'attached') return resumePointFor(state);
  return state.prior && (fromPrior || state.resume) ? resumePointFor(state.prior) : state.resume;
}

function resumePointFor(state: ActiveGeneration): ResumePoint {
  return { after: state.orderSeq, epoch: state.epoch };
}

const SUBMIT_ATTACH_WAIT_MS = 15_000;
const ELIDED_START_WAIT_MS = 8_000;
const BY_ID_ATTEMPTS = 3;
const SNAPSHOT_WAIT_MAX_MS = 120_000;
const SNAPSHOT_MISS_LIMIT = 3;
const COLD_RETRY_MS = [400, 800, 1_600];

/** Retry only the failed read of the current cold generation. */
export async function retryColdRead<T>(
  signal: AbortSignal, read: () => Promise<T | null>, retry = true,
): Promise<T | null> {
  for (const delay of [0, ...(retry ? COLD_RETRY_MS : [])]) {
    if (signal.aborted) return null;
    if (delay) await new Promise<void>((resolve) => {
      const finish = () => {
        clearTimeout(timer);
        signal.removeEventListener('abort', finish);
        resolve();
      };
      const timer = setTimeout(finish, delay);
      signal.addEventListener('abort', finish, { once: true });
    });
    if (signal.aborted) return null;
    try {
      const value = await read();
      if (value !== null) return signal.aborted ? null : value;
    } catch { /* Retry only the failed read. */ }
  }
  return null;
}

function queueEvent(type: string): boolean {
  return type.startsWith('turn.queued') || type.startsWith('queue.');
}

function leavesQueue(type: string): boolean {
  return type === 'turn.queued.deleted' || type === 'turn.queued.drained' || type === 'turn.queued.sent';
}

function traceEvent(type: string): boolean {
  return type !== 'turn.started' && TURN_STREAM_EVENT_TYPES.has(type);
}

function byIdEvent(type: string): boolean {
  return traceEvent(type) || TURN_TERMINAL_EVENT_TYPES.has(type);
}

function isReceipt(type: string): boolean {
  return type === 'turn.started' || TURN_TERMINAL_EVENT_TYPES.has(type);
}

/** Keep proof separate from the sequence that orders frames. */
export class SessionRecovery {
  private readonly unresolved = new Map<string, Unresolved>();
  private readonly submissions = new Set<Map<string, 'seen' | 'queued' | 'removed'>>();
  private readonly traces = new Map<string, { signal: AbortSignal; result: Promise<void>; trailing?: () => Promise<void> }>();
  private timer?: ReturnType<typeof setTimeout>;
  private queue?: { controller: AbortController; trailing?: (signal: AbortSignal) => Promise<void> };
  private cold?: ColdReads;
  private incomplete = false;

  get baselineIncomplete(): boolean { return this.incomplete; }
  private explicitSnapshot?: SessionAttached;

  private readonly changed: () => void;

  constructor(changed: () => void) { this.changed = changed; }

  get hasElisions(): boolean {
    return [...this.unresolved.values()].some((item) => item.kind === 'elision');
  }

  get blocksResume(): boolean {
    return [...this.unresolved.values()].some((item) => item.kind === 'elision' && !item.parked);
  }

  elisions(filter: (item: Elision) => boolean): Elision[] {
    return [...this.unresolved.values()].filter((item): item is Elision => item.kind === 'elision' && filter(item));
  }

  noteElision(event: SseEvent, epoch: string): void {
    if (typeof event.seq !== 'number' || typeof event.event_type !== 'string') return;
    const key = `elision:${epoch}:${event.seq}`;
    const previous = this.unresolved.get(key);
    if (previous?.kind === 'elision') {
      previous.iteration ??= typeof event.iteration === 'number' ? event.iteration : undefined;
      return;
    }
    this.unresolved.set(key, { kind: 'elision', seq: event.seq, epoch, type: event.event_type,
      tid: typeof event.turn_id === 'string' ? event.turn_id : '',
      iteration: typeof event.iteration === 'number' ? event.iteration : undefined,
      viewId: typeof event.view_id === 'string' ? event.view_id : undefined,
      due: event.event_type === 'turn.started' ? Date.now() : undefined, attempts: 0 });
    this.changed();
  }

  beginSubmit(): (id?: string) => 'seen' | 'removed' | undefined {
    const seen = new Map<string, 'seen' | 'queued' | 'removed'>();
    this.submissions.add(seen);
    return (id) => {
      if (!this.submissions.delete(seen) || !id) return;
      const proof = seen.get(id);
      if (proof) return proof === 'removed' ? proof : 'seen';
      this.unresolved.set(`submit:${id}`, { kind: 'receipt', tid: id, due: Date.now() + SUBMIT_ATTACH_WAIT_MS });
      this.changed();
    };
  }

  proveReceipt(tid: string): void {
    if (!tid) return;
    for (const seen of this.submissions) if (!seen.has(tid)) seen.set(tid, 'seen');
    if (this.unresolved.delete(`submit:${tid}`)) this.changed();
  }

  private proveQueue(tid: string, present: boolean): void {
    if (!tid) return;
    for (const seen of this.submissions) seen.set(tid, present ? 'queued' : 'removed');
    this.proveReceipt(tid);
  }

  queueElisions(): Elision[] { return this.elisions((item) => queueEvent(item.type)); }

  boundQueueIds(): Set<string> {
    const ids = new Set<string>();
    for (const seen of this.submissions) for (const [id, proof] of seen) if (proof === 'queued') ids.add(id);
    return ids;
  }

  proveQueueRead(ids: readonly string[], covered: ReadonlySet<Elision>, bound: ReadonlySet<string> = new Set()): void {
    const present = new Set(ids);
    for (const tid of present) this.proveQueue(tid, true);
    for (const tid of bound) if (!present.has(tid)) this.proveQueue(tid, false);
    for (const item of covered) if (leavesQueue(item.type) && !present.has(item.tid)) this.proveQueue(item.tid, false);
  }

  proveQueueDelta(tid: string, seq: number | undefined, epoch: string): void {
    if (!tid || seq === undefined) return;
    this.proveElisions((item) => item.epoch === epoch && item.seq < seq && item.tid === tid &&
      (item.type === 'turn.queued' || item.type === 'turn.queued.updated'));
  }

  proveFrame(event: SseEvent, epoch: string): void {
    if (typeof event.seq === 'number') {
      const key = `elision:${epoch}:${event.seq}`;
      const item = this.unresolved.get(key);
      if (item?.kind === 'elision' && item.type === event.type && (!item.tid || item.tid === event.turn_id)) {
        this.unresolved.delete(key);
        this.changed();
      }
    }
    const tid = event.turn_id;
    if (typeof tid !== 'string') return;
    if (leavesQueue(event.type)) this.proveQueue(tid, false);
    else if (event.type === 'turn.queued' || event.type === 'turn.queued.updated') this.proveQueue(tid, true);
    else if (isReceipt(event.type)) this.proveReceipt(tid);
  }

  proveElisions(proof: (item: Elision) => boolean): void {
    let changed = false;
    for (const [key, item] of this.unresolved) {
      if (item.kind === 'elision' && proof(item)) changed = this.unresolved.delete(key) || changed;
    }
    if (changed) this.changed();
  }

  proveSteps(tid: string, positions: ReadonlySet<number>): void {
    this.proveElisions((item) => item.tid === tid && item.iteration !== undefined &&
      positions.has(item.iteration) && traceEvent(item.type));
  }

  traceElisions(tid?: string): Elision[] {
    return this.elisions((item) => !!item.tid && (tid === undefined || item.tid === tid) && traceEvent(item.type));
  }

  byIdElisions(allowParked: boolean): Elision[] {
    return this.elisions((item) => !!item.tid && byIdEvent(item.type) &&
      (allowParked || !item.parked) && (item.byIdAttempts ?? 0) < BY_ID_ATTEMPTS);
  }

  allowsParked(snapshot: SessionAttached): boolean { return this.explicitSnapshot === snapshot; }

  readTrace(tid: string, signal: AbortSignal, read: () => Promise<void>): Promise<void> {
    const run = async () => { if (!signal.aborted) await read().catch(() => {}); };
    const pending = this.traces.get(tid);
    if (pending && !pending.signal.aborted) {
      pending.trailing = run;
      return pending.result;
    }
    const result = run().then(async () => {
      const flight = this.traces.get(tid);
      if (flight?.result === result) await flight.trailing?.();
    }).finally(() => {
      if (this.traces.get(tid)?.result === result) this.traces.delete(tid);
    });
    this.traces.set(tid, { signal, result });
    return result;
  }

  proveStoredTurn(tid: string): void {
    this.proveReceipt(tid);
    this.proveElisions((item) => item.tid === tid &&
      (item.type === 'turn.started' || TURN_TERMINAL_EVENT_TYPES.has(item.type)));
  }

  deliverSnapshot(snapshot: SessionAttached, explicit: boolean, deliver: () => void): void {
    const cold = snapshot.reset ? { seq: snapshot.seq, epoch: snapshot.epoch, openTid: snapshot.turn?.turn_id,
      gaps: new Set(snapshot.turn?.frames.filter((frame) => frame.type === 'event.elided').map((frame) => frame.seq)),
      accepting: true, hasScreen: false, pending: 0, failed: false } : undefined;
    this.cold = cold;
    this.incomplete = !!cold;
    this.explicitSnapshot = explicit ? snapshot : undefined;
    deliver();
    this.explicitSnapshot = undefined;
    if (cold) {
      cold.accepting = false;
      this.finishCold(cold);
    }
  }

  /** Register a read during delivery. An abort or a failed read is not proof. */
  coldRead(isScreen = false): ((ok: boolean, window?: ColdWindow) => void) | undefined {
    const cold = this.cold;
    if (!cold?.accepting) return undefined;
    if (isScreen) cold.hasScreen = true;
    cold.pending++;
    let done = false;
    return (ok, window) => {
      if (done) return;
      done = true;
      if (ok && isScreen) cold.window = window;
      cold.pending--;
      if (!ok) cold.failed = true;
      this.finishCold(cold);
    };
  }

  private finishCold(cold: ColdReads): void {
    if (this.cold !== cold || cold.accepting || cold.pending) return;
    this.cold = undefined;
    if (cold.failed) return;
    this.incomplete = false;
    if (!cold.hasScreen) return;
    const { window } = cold;
    const floor = window?.floor;
    const through = floor?.epoch === cold.epoch ? Math.min(floor.cursor, cold.seq) : cold.seq;
    this.proveElisions((item) => {
      if (item.epoch === cold.epoch && (item.seq > through || cold.gaps.has(item.seq))) return false;
      if (item.type === 'turn.started') return false;
      if (!item.tid || !byIdEvent(item.type)) return true;
      if (!window || item.tid === cold.openTid) return false;
      if (window.held.has(item.tid)) {
        item.parked = true;
        return false;
      }
      window.drop(item.tid);
      return true;
    });
  }

  private attachDue(item: Unresolved, waiting: boolean): number {
    if (item.due === undefined) return Infinity;
    if (item.kind === 'receipt' && this.elisions((elision) => elision.type === 'turn.started' && elision.tid === item.tid).length) {
      return Infinity;
    }
    return item.due + (waiting && (item.kind === 'receipt' || item.attempts === 0) ? REPLACE_ATTACH_WAIT_MS : 0);
  }

  nextAttach(waiting: boolean): number {
    let due = Infinity;
    for (const item of this.unresolved.values()) due = Math.min(due, this.attachDue(item, waiting));
    return due;
  }

  tookAttach(now: number, waiting: boolean): string[] {
    const proof: string[] = [];
    for (const [key, item] of this.unresolved) {
      if (this.attachDue(item, waiting) > now) continue;
      proof.push(key);
      item.due = item.kind === 'elision' && item.attempts++ === 0 ? now + ELIDED_START_WAIT_MS : undefined;
    }
    return proof;
  }

  provedAttach(keys: readonly string[]): boolean {
    return keys.every((key) => !this.unresolved.has(key));
  }

  wakeAt(due: number): void {
    clearTimeout(this.timer);
    this.timer = Number.isFinite(due) ? setTimeout(this.changed, Math.max(0, due - Date.now())) : undefined;
  }

  readQueue(read: (signal: AbortSignal) => Promise<void>): void {
    if (!this.elisions((item) => queueEvent(item.type)).length) return;
    if (this.queue) {
      this.queue.trailing = read;
      return;
    }
    const controller = new AbortController();
    const finish = this.holdQueue(controller);
    void read(controller.signal).catch(() => undefined).finally(finish);
  }

  /** Session meta also supplies queue rows. Share its flight with direct queue reads. */
  holdQueue(controller: AbortController): () => void {
    this.queue = { controller };
    return () => {
      if (this.queue?.controller !== controller) return;
      const { trailing } = this.queue;
      this.queue = undefined;
      if (!controller.signal.aborted && trailing) this.readQueue(trailing);
    };
  }

  abortQueue(): void {
    this.queue?.controller.abort();
    this.queue = undefined;
  }

  stop(): void {
    this.wakeAt(Infinity);
    this.abortQueue();
    this.submissions.clear();
    this.traces.clear();
    this.cold = undefined;
    this.explicitSnapshot = undefined;
    // Keep proof gaps, but stop work owned by the old screen.
    for (const item of this.unresolved.values()) item.due = undefined;
  }
}

/** One stream carries fleet frames and independent session attaches. */
export class SessionSubscriptionHub {
  private readonly client: GatewayClient;
  private readonly sessions = new Map<string, Session>();
  private readonly deleted = new Set<string>();
  private readonly fleetListeners = new Set<SessionListener>();
  private readonly connectionListeners = new Set<ConnectionListener>();
  private readonly sessionConnections = new Map<string, Set<() => void>>();
  private readonly teams = new Map<string, readonly Subagent[]>();
  private readonly clocks = new Map<string, ReadonlyMap<string, TeamClock>>();
  private readonly gone = new Map<string, ReadonlySet<string>>();
  private readonly background = new Map<string, { seq: number; rows: readonly BackgroundTask[] }>();
  private openSid?: string;
  private stream?: Stream;
  private stopStream?: () => void;
  private transportGeneration = 0;
  private pending = false;
  private connected = false;
  private disposed = false;
  private suspended = false;
  private lastResyncAt = -Infinity;
  private graceTimer?: ReturnType<typeof setTimeout>;
  private cancelReconnect?: () => void;
  private retryMs = ATTACH_RETRY_MS;
  private readonly needsSnapshot = new Set<string>();
  private accessBlocked = false;
  private readonly stopWake: () => void;
  private readonly stopAway: () => void;
  private readonly supervisor: ReturnType<typeof setInterval>;
  private readonly stopMemoryReport: () => void;

  constructor(client: GatewayClient) {
    this.client = client;
    this.stopMemoryReport = registerMemoryOwner('session streams', this, (hub) => hub.memoryCells());
    this.stopAway = onAway(() => this.suspend());
    this.stopWake = onWake(() => this.resync('wake'));
    this.supervisor = setInterval(() => {
      this.trimRecent();
      this.scheduleControl();
      this.ensureStream('supervisor');
    }, SUPERVISOR_INTERVAL_MS);
  }

  /** Put the visible session first. A pane can become visible without mounting. */
  setOpenSession(sid: string | undefined): void {
    this.openSid = sid;
    this.scheduleControl();
  }

  recovery(sid: string): SessionRecovery | undefined { return this.sessions.get(sid)?.recovery; }

  /** A screen that mounts needs a snapshot even if this session was kept open. */
  subscribeOpenSession(sid: string, listener: SessionListener): () => void {
    const entry = this.sessions.get(sid);
    if (entry) this.requestAttach(entry);
    const off = this.subscribeSession(sid, listener);
    return () => {
      this.sessions.get(sid)?.recovery.stop();
      off();
    };
  }

  subscribeSession(sid: string, listener: SessionListener, initialSnapshot = true): () => void {
    if (this.deleted.has(sid)) {
      listener({ type: 'session.deleted', session_id: sid });
      return () => {};
    }
    const entry = this.retain(sid);
    entry.listeners.add(listener);
    const state = entry.state;
    if (initialSnapshot && state.kind === 'attached') {
      // A new reader of a View or input needs its own cold read.
      listener({ type: 'session.attached', session_id: sid, attach_id: state.id,
        epoch: state.epoch, seq: state.orderSeq, reset: true, is_live: state.isLive });
    }
    return () => {
      entry.listeners.delete(listener);
      this.release(sid, entry);
    };
  }

  subscribeTeam(sid: string, listener: () => void): () => void {
    if (this.deleted.has(sid)) return () => {};
    const entry = this.retain(sid);
    entry.teamListeners.add(listener);
    return () => {
      entry.teamListeners.delete(listener);
      this.release(sid, entry);
    };
  }

  private retain(sid: string): Session {
    let entry = this.sessions.get(sid);
    if (!entry) {
      entry = {
        state: { kind: 'detached' }, recovery: new SessionRecovery(() => this.scheduleControl()), listeners: new Set(), teamListeners: new Set(),
        decode: activityStreamDecoder(TURN_TERMINAL_EVENT_TYPES),
        taskChanges: new Map(), teamChanges: new Map(), teamClockChanges: new Map(),
        goalChanged: false, nameChanged: false,
      };
    }
    entry.idleSince = undefined;
    this.sessions.delete(sid);
    this.sessions.set(sid, entry);
    this.ensureStream();
    this.scheduleControl();
    return entry;
  }

  private release(sid: string, entry: Session): void {
    if (this.sessions.get(sid) !== entry || entry.listeners.size || entry.teamListeners.size) return;
    entry.idleSince = Date.now();
    this.sessions.delete(sid);
    this.sessions.set(sid, entry);
    this.trimRecent();
    this.scheduleControl();
  }

  private trimRecent(): void {
    let kept = 0;
    for (const [sid, entry] of [...this.sessions].reverse()) {
      if (entry.idleSince === undefined) continue;
      if (++kept <= MAX_RECENT_SESSIONS && Date.now() - entry.idleSince < RECENT_IDLE_MS) continue;
      entry.recovery.stop();
      this.detach(entry);
      this.sessions.delete(sid);
      this.needsSnapshot.delete(sid);
      this.noteSessionConnection(sid);
      this.clearDetail(sid);
    }
    this.retireIfUnused();
  }

  private clearDetail(sid: string): void {
    this.teams.delete(sid);
    this.clocks.delete(sid);
    this.gone.delete(sid);
    this.background.delete(sid);
  }

  team(sid: string): readonly Subagent[] | undefined { return this.teams.get(sid); }
  teamClocks(sid: string): ReadonlyMap<string, TeamClock> | undefined { return this.clocks.get(sid); }
  teamGone(sid: string): ReadonlySet<string> | undefined { return this.gone.get(sid); }
  tasks(sid: string): readonly BackgroundTask[] | undefined { return this.background.get(sid)?.rows; }

  /** Refresh one Task without replacing newer stream updates or its siblings. */
  async refreshTask(sid: string, id: string): Promise<void> {
    const before = this.tasks(sid)?.find((row) => row.id === id);
    if (!before) return;
    const row = await this.client.readTask(sid, id);
    const current = this.background.get(sid);
    const index = current?.rows.findIndex((task) => task.id === id) ?? -1;
    if (!current || current.rows[index] !== before) return;
    const rows = current.rows.slice();
    if (row?.state === 'running') rows[index] = row;
    else rows.splice(index, 1);
    this.background.set(sid, { ...current, rows });
    for (const listener of this.sessions.get(sid)?.listeners ?? []) {
      listener({ type: 'task.refreshed', session_id: sid });
    }
  }

  private noteTask(sid: string, entry: Session, event: SseEvent): void {
    const row = taskFromWire(event.task);
    if (row?.session_id !== sid || typeof event.seq !== 'number') return;
    const next = event.type === 'task.ended' || row.state !== 'running' ? null : row;
    if (entry.state.kind !== 'attached' || !entry.state.hasDetail) {
      entry.taskChanges.set(row.id, { seq: event.seq, row: next });
    }
    const previous = this.background.get(sid);
    if (previous && event.seq <= previous.seq) return;
    const rows = new Map(previous?.rows.map((task) => [task.id, task]));
    if (next) rows.set(row.id, next);
    else rows.delete(row.id);
    this.background.set(sid, { seq: event.seq, rows: [...rows.values()] });
  }

  /**
   * Keep the cached backlog of `sid` in step with its live queue frames, also while no
   * screen shows the session. The next visit then paints the queue at once.
   */
  private noteQueue(sid: string, event: SseEvent): void {
    const tid = typeof event.turn_id === 'string' ? event.turn_id : '';
    if (!tid) return;
    if (event.type === 'turn.queued' || event.type === 'turn.queued.updated') {
      this.client.rememberQueuedTurn?.(sid, queuedTurnFromWire(event as unknown as Record<string, unknown>));
    } else if (QUEUE_LEAVE_EVENTS.has(event.type)) {
      this.client.forgetQueuedTurn?.(sid, tid);
    }
  }

  private teamChanged(sid: string, entry: Session, rows: readonly Subagent[]): void {
    this.teams.set(sid, rows);
    this.client.rememberAgents?.(sid, rows);
    this.client.rememberTeamClocks?.(sid, [...(this.clocks.get(sid)?.values() ?? [])]);
    for (const listener of entry.teamListeners) listener();
  }

  private noteTeam(sid: string, entry: Session, event: SseEvent): void {
    const clocks = teamClocksFromWire(event.team_clocks).map((clock): [string, TeamClock] => [clock.turn_id, clock]);
    const rows = teamRowsFromWire(event.agents) ?? [];
    const changes = teamChangesFromWire(event.changes) ?? [];
    const removed = new Set(Array.isArray(event.removed) ? event.removed.filter((id): id is string => typeof id === 'string') : []);
    if (entry.state.kind !== 'attached' || !entry.state.hasDetail) {
      for (const row of rows) entry.teamChanges.set(row.session_id, { ...row });
      for (const change of changes) entry.teamChanges.set(change.session_id, { ...entry.teamChanges.get(change.session_id), ...change });
      for (const [id, clock] of clocks) entry.teamClockChanges.set(id, clock);
    }
    if (removed.size) this.gone.set(sid, new Set([...(this.gone.get(sid) ?? []), ...removed]));
    if (clocks.length) this.clocks.set(sid, new Map([...(this.clocks.get(sid) ?? []), ...clocks]));
    const previous = this.teams.get(sid);
    if (!previous && (entry.state.kind !== 'attached' || !entry.state.hasDetail)) return;
    const next = applyAgentChanges(mergeAgents(previous ?? [], rows), changes);
    this.teamChanged(sid, entry, next.filter((row) => !removed.has(row.session_id)));
  }

  private noteDetail(sid: string, entry: Session, event: SseEvent): void {
    const seq = typeof event.tasks_seq === 'number' ? event.tasks_seq : 0;
    const rows = new Map<string, BackgroundTask>();
    for (const raw of Array.isArray(event.tasks) ? event.tasks : []) {
      const row = taskFromWire(raw);
      if (row?.session_id === sid && row.state === 'running') rows.set(row.id, row);
    }
    let newest = seq;
    for (const [id, change] of entry.taskChanges) {
      if (change.seq <= seq) continue;
      if (change.row) rows.set(id, change.row);
      else rows.delete(id);
      newest = Math.max(newest, change.seq);
    }
    this.background.set(sid, { seq: newest, rows: [...rows.values()] });
    entry.taskChanges.clear();

    const clocks = new Map(teamClocksFromWire(event.team_clocks).map((clock) => [clock.turn_id, clock]));
    for (const [id, clock] of entry.teamClockChanges) {
      if ((clocks.get(id)?.worked_ms ?? 0) <= clock.worked_ms) clocks.set(id, clock);
    }
    this.clocks.set(sid, clocks);
    const changed = [...entry.teamChanges.values()];
    const agents = applyAgentChanges(mergeAgents(teamRowsFromWire(event.agents) ?? [], changed.flatMap((row) =>
      typeof row.team_id === 'string' && typeof row.status === 'string' ? [row as unknown as Subagent] : [])), changed);
    const gone = this.gone.get(sid);
    entry.teamChanges.clear();
    entry.teamClockChanges.clear();
    this.teamChanged(sid, entry, gone ? agents.filter((row) => !gone.has(row.session_id)) : agents);
    const detail = { ...event };
    if (entry.goalChanged) delete detail.goal;
    if (entry.nameChanged) delete detail.agent_name;
    this.notify(entry, detail);
  }

  get gatewayUrl(): string { return this.client.base; }

  subscribeFleet(listener: SessionListener): () => void {
    this.fleetListeners.add(listener);
    this.ensureStream();
    return () => {
      this.fleetListeners.delete(listener);
      this.retireIfUnused();
    };
  }

  subscribeFleetState(listener: ConnectionListener): () => void {
    return this.subscribeConnection(listener);
  }

  subscribeConnection(listener: ConnectionListener, sid?: string): () => void {
    if (sid === undefined) {
      this.connectionListeners.add(listener);
      listener(this.connected);
      return () => { this.connectionListeners.delete(listener); };
    }
    let last: boolean | undefined;
    const update = () => {
      const entry = this.sessions.get(sid);
      const live = !!entry && !entry.unproven && !entry.crossedBoundary && !!activeGeneration(entry.state);
      if (live === last) return;
      last = live;
      listener(live);
    };
    const listeners = this.sessionConnections.get(sid) ?? new Set();
    this.sessionConnections.set(sid, listeners);
    listeners.add(update);
    update();
    return () => {
      listeners.delete(update);
      if (!listeners.size) this.sessionConnections.delete(sid);
    };
  }

  private noteSessionConnection(sid: string): void {
    for (const update of this.sessionConnections.get(sid) ?? []) update();
  }

  /** Ask for fresh state for one session without retiring the stream. */
  refreshSession(sid: string, { resume = false } = {}): void {
    const entry = this.sessions.get(sid);
    if (!entry) return;
    const state = entry.state;
    if (resume && state.kind === 'attaching') {
      // Let the pending snapshot advance the resume point, but do not wait without a limit.
      state.refreshTimer ??= setTimeout(() => {
        if (entry.state !== state) return;
        this.requestAttach(entry, resumePoint(entry, true));
        this.scheduleControl();
      }, REPLACE_ATTACH_WAIT_MS);
      return;
    }
    this.requestAttach(entry, resume ? resumePoint(entry) : undefined);
    this.scheduleControl();
  }

  private clearControlTimers(state: Generation): void {
    if (state.kind !== 'attaching') return;
    clearTimeout(state.deadline);
    clearTimeout(state.refreshTimer);
  }

  private requestAttach(entry: Session, resume?: ResumePoint): void {
    const prior = activeGeneration(entry.state);
    this.clearControlTimers(entry.state);
    entry.state = { kind: 'detached', resume, prior };
  }

  private detach(entry: Session, resume?: ResumePoint): void {
    this.clearControlTimers(entry.state);
    entry.state = { kind: 'detached', resume };
  }

  private backoff(entry: Session, notBefore = 0): void {
    const delay = entry.retryMs ?? ATTACH_RETRY_MS;
    entry.retryAt = Math.max(Date.now() + delay, notBefore);
    entry.retryMs = nextAttachRetryDelay(delay);
    this.scheduleControl();
  }

  private unknown(sid: string, entry: Session, state: PendingGeneration, noSnapshot: boolean, sentBeforeTimeout?: number): void {
    if (entry.state !== state) return;
    this.clearControlTimers(state);
    entry.unproven = entry.solo = true;
    entry.snapshotWaitMs = Math.min(SNAPSHOT_WAIT_MAX_MS, 2 * (entry.snapshotWaitMs ?? REQUEST_TIMEOUT_MS));
    entry.snapshotMisses = noSnapshot ? (entry.snapshotMisses ?? 0) + 1 : 0;
    this.noteSessionConnection(sid);
    this.backoff(entry, sentBeforeTimeout === undefined ? 0 : sentBeforeTimeout + entry.snapshotWaitMs);
    if (entry.snapshotMisses >= SNAPSHOT_MISS_LIMIT) {
      entry.retryAt = undefined;
      this.reconnectControl([sid]);
    }
  }

  private takeRetryDelay(): number {
    const delay = this.retryMs;
    this.retryMs = nextAttachRetryDelay(delay);
    return delay;
  }

  private reconnectControl(sids: Iterable<string>): void {
    for (const sid of sids) this.needsSnapshot.add(sid);
    this.retireStream();
    this.setConnected(false);
    const reconnect = new AbortController();
    this.cancelReconnect = () => reconnect.abort();
    Effect.runFork(Effect.sleep(this.takeRetryDelay()).pipe(Effect.andThen(Effect.sync(() => {
      this.cancelReconnect = undefined;
      this.ensureStream('http_error');
    }))), { signal: reconnect.signal });
  }

  private blockAccess(): void {
    this.accessBlocked = true;
    this.retireStream();
    this.setConnected(false);
  }

  resync(reason: GatewayStreamReason = 'resync'): void {
    if (this.disposed || (this.accessBlocked && reason === 'wake')) return;
    if (!this.accessBlocked && Date.now() - this.lastResyncAt < RESYNC_MIN_INTERVAL_MS) return;
    this.accessBlocked = false;
    this.lastResyncAt = Date.now();
    this.suspended = false;
    this.replaceStream(reason);
  }

  private replaceStream(reason: GatewayStreamReason): void {
    this.retireStream();
    if (this.connected) {
      clearTimeout(this.graceTimer);
      this.graceTimer = setTimeout(() => this.setConnected(false), RECONNECT_GRACE_MS);
    }
    this.ensureStream(reason);
  }

  private suspend(): void {
    this.suspended = true;
    this.lastResyncAt = -Infinity;
    this.retireStream();
    this.setConnected(false);
  }

  private retireStream(): void {
    this.transportGeneration++;
    this.cancelReconnect?.();
    this.cancelReconnect = undefined;
    this.stopStream?.();
    this.stopStream = undefined;
    this.loseStream();
  }

  private loseStream(): void {
    clearTimeout(this.stream?.detachTimer);
    this.stream = undefined;
    for (const [sid, entry] of this.sessions) {
      entry.recovery.wakeAt(Infinity);
      this.detach(entry, resumePoint(entry, true));
      entry.unproven = entry.crossedBoundary = false;
      entry.snapshotMisses = 0;
      this.noteSessionConnection(sid);
    }
  }

  private hasConsumers(): boolean {
    return this.sessions.size > 0 || this.fleetListeners.size > 0;
  }

  private retireIfUnused(): void {
    if (this.hasConsumers()) return;
    const generation = this.transportGeneration;
    queueMicrotask(() => {
      if (this.disposed || generation !== this.transportGeneration || this.hasConsumers()) return;
      if (this.stopStream) this.retireStream();
      this.setConnected(false);
    });
  }

  private ensureStream(reason: GatewayStreamReason = 'subscribe'): void {
    if (this.disposed || this.suspended || this.accessBlocked || this.stopStream || this.cancelReconnect || !this.hasConsumers()) return;
    const generation = ++this.transportGeneration;
    this.stopStream = this.client.streamAttach(
      (event) => { if (this.transportGeneration === generation && this.stream) this.ingest(event); },
      {
        reason,
        takeRetryDelay: () => this.takeRetryDelay(),
        onReady: (ready, signal) => {
          if (this.transportGeneration !== generation) return;
          this.stream = { ready, signal, lastId: 0, members: new Set(), sending: false };
          this.setConnected(true);
          this.scheduleControl();
          for (const listener of this.fleetListeners) listener({ type: 'stream.ready' });
        },
        onError: (error) => {
          if (this.transportGeneration !== generation) return;
          if (error instanceof GatewayError && isAttachAccessError(error.status)) this.accessBlocked = true;
          this.loseStream();
          this.setConnected(false);
        },
        onClosed: () => {
          if (this.transportGeneration !== generation) return;
          this.stopStream = undefined;
          this.loseStream();
          this.setConnected(false);
        },
      },
    );
  }

  private scheduleControl(): void {
    if (this.pending || this.disposed) return;
    this.pending = true;
    queueMicrotask(() => {
      this.pending = false;
      const stream = this.stream;
      if (stream && !stream.sending) {
        Effect.runFork(this.control(stream).pipe(Effect.catchCause((cause) => Effect.sync(() => {
          if (!Cause.hasInterruptsOnly(cause)) console.warn('Gateway attach control stopped unexpectedly');
        }))), { signal: stream.signal });
      }
    });
  }

  private planControl(stream: Stream) {
    const ids = [...this.sessions.keys()].reverse();
    if (this.openSid && this.sessions.has(this.openSid)) {
      ids.splice(ids.indexOf(this.openSid), 1);
      ids.unshift(this.openSid);
    }
    const attach: [string, Session][] = [];
    let solo: [string, Session] | undefined;
    const now = Date.now();
    const detach = stream.detachTimer === undefined ? [...stream.members].filter((sid) => !this.sessions.has(sid)) : [];
    let free = stream.ready.max_sessions - stream.members.size + detach.length;
    for (const sid of ids) {
      const entry = this.sessions.get(sid)!;
      const replaces = stream.members.has(sid);
      if (!replaces && free <= 0) continue;
      const { state, retryAt } = entry;
      if (!entry.unproven && !entry.crossedBoundary && state.kind === 'detached' && state.prior && state.proof && entry.recovery.provedAttach(state.proof)) {
        entry.state = state.prior;
        entry.retryAt = undefined;
        this.scheduleControl();
        continue;
      }
      const due = retryAt ?? (state.kind === 'detached' ? now : entry.recovery.nextAttach(state.kind === 'attaching'));
      if (due > now) {
        entry.recovery.wakeAt(due);
        continue;
      }
      if (entry.solo) {
        solo ??= [sid, entry];
        continue;
      }
      attach.push([sid, entry]);
      if (!replaces) free--;
    }
    if (attach.length || detach.length) return { attach, detach };
    return { attach: solo ? [solo] : [], detach };
  }

  private control(stream: Stream): Effect.Effect<void> {
    return Effect.scoped(Effect.gen({ self: this }, function* () {
      const plan = this.planControl(stream);
      if (!plan.detach.length && !plan.attach.length) return;
      const body: AttachControl = { attach: [], detach: [] };
      const added = new Set<string>();
      const sent = new Map<string, PendingGeneration>();
      const controller = new AbortController();
      const abort = () => controller.abort();
      stream.signal.addEventListener('abort', abort, { once: true });
      let sentAt = 0;
      let deadline: ReturnType<typeof setTimeout> | undefined;
      let failWait!: (error: Error) => void;
      const timeout = new Promise<never>((_, reject) => { failWait = reject; });
      stream.sending = true;
      yield* Effect.addFinalizer(() => Effect.sync(() => {
        clearTimeout(deadline);
        stream.signal.removeEventListener('abort', abort);
        stream.sending = false;
        if (this.stream === stream) this.scheduleControl();
      }));
      const request = Effect.tryPromise({
        try: () => Promise.race([timeout, this.client.updateAttach(stream.ready.stream_id, () => {
          if (this.stream !== stream || controller.signal.aborted) return null;
          // A read can prove recovery while this request waits for an HTTP slot.
          const { attach, detach } = this.planControl(stream);
          if (!attach.length && !detach.length) return null;
          body.detach = detach;
          sentAt = Date.now();
          deadline = setTimeout(() => {
            failWait(new Error('Attach control timed out'));
            abort();
          }, REQUEST_TIMEOUT_MS);
          for (const [sid, entry] of attach) {
            const before = entry.state;
            const proof = entry.recovery.tookAttach(sentAt, before.kind === 'attaching');
            const explicit = before.kind === 'detached' ? !before.proof : before.kind === 'attaching' && before.explicit;
            const state: PendingGeneration = { kind: 'attaching', id: ++stream.lastId,
              resume: resumePoint(entry), prior: activeGeneration(before), explicit,
              proof: explicit ? undefined : [...(before.kind === 'attached' ? [] : before.proof ?? []), ...proof] };
            this.clearControlTimers(before);
            entry.state = state;
            entry.retryAt = undefined;
            sent.set(sid, state);
            body.attach.push({ session_id: sid, attach_id: state.id, ...state.resume });
            // Count possible watches at admission. Only a clean refusal rolls them back.
            if (!stream.members.has(sid)) added.add(sid);
            stream.members.add(sid);
          }
          return body;
        }, controller.signal)]),
        catch: (cause) => new ControlFailure({ cause }),
      });
      yield* request.pipe(Effect.match({ onSuccess: (result) => {
        if (this.stream !== stream) return;
        for (const sid of body.detach) stream.members.delete(sid);
        if (body.detach.length) stream.detachMs = undefined;
        for (const sid of result?.missing ?? []) {
          if (sent.has(sid)) this.deleteSession(sid, { type: 'session.deleted', session_id: sid });
        }
        for (const [sid, state] of sent) {
          const entry = this.sessions.get(sid);
          if (!entry || entry.state !== state) continue;
          entry.unproven = true;
          state.deadline = setTimeout(() => this.unknown(sid, entry, state, true),
            Math.max(0, sentAt + (entry.snapshotWaitMs ?? REQUEST_TIMEOUT_MS) - Date.now()));
          this.noteSessionConnection(sid);
        }
      }, onFailure: ({ cause: error }) => {
        if (this.stream !== stream || stream.signal.aborted) return;
        // Request diagnostics record HTTP errors; this also covers the hub's own deadline.
        console.debug('Gateway attach control failed');
        const status = error instanceof GatewayError ? error.status : 0;
        if (isAttachAccessError(status)) { this.blockAccess(); return; }
        if (status === 404) {
          this.reconnectControl([...sent].filter(([sid, state]) => this.sessions.get(sid)?.state === state).map(([sid]) => sid));
          return;
        }
        const refused = status === 400 || status === 409 || status === 413;
        const timedOut = status === 0 && Date.now() >= sentAt + REQUEST_TIMEOUT_MS;
        if (refused) for (const sid of added) stream.members.delete(sid);
        for (const [sid, state] of sent) {
          const entry = this.sessions.get(sid);
          if (!entry || entry.state !== state) continue;
          if (!refused) { this.unknown(sid, entry, state, false, timedOut ? sentAt : undefined); continue; }
          this.clearControlTimers(state);
          entry.state = { kind: 'detached', resume: state.resume, prior: state.prior, proof: state.proof };
          entry.snapshotMisses = 0;
          this.backoff(entry);
        }
        if (body.detach.length) {
          const delay = stream.detachMs ?? ATTACH_RETRY_MS;
          stream.detachMs = nextAttachRetryDelay(delay);
          stream.detachTimer = setTimeout(() => {
            stream.detachTimer = undefined;
            this.scheduleControl();
          }, delay);
        }
      } }));
    }));
  }

  private notify(entry: Session, event: SseEvent): void {
    for (const listener of [...entry.listeners]) listener(event);
  }

  private deleteSession(sid: string, event: SseEvent): void {
    if (this.deleted.has(sid)) return;
    this.deleted.add(sid);
    this.client.forgetDeletedSession(sid);
    this.stream?.members.delete(sid);
    this.clearDetail(sid);
    const entry = this.sessions.get(sid);
    this.sessions.delete(sid);
    this.needsSnapshot.delete(sid);
    this.noteSessionConnection(sid);
    if (entry) {
      entry.recovery.stop();
      this.detach(entry);
      for (const listener of entry.teamListeners) listener();
      this.notify(entry, event);
    }
    for (const listener of this.fleetListeners) listener(event);
    this.retireIfUnused();
    this.scheduleControl();
  }

  private ingest(event: SseEvent): void {
    const sid = event.session_id ?? event.sid;
    if (event.type === 'session.deleted' && sid) return this.deleteSession(sid, event);
    if (event.scope === 'fleet') {
      if (event.type === 'settings.changed') this.client.settingsChanged();
      this.noteExtensionReload(event);
      for (const listener of this.fleetListeners) listener(event);
      return;
    }
    const entry = sid ? this.sessions.get(sid) : undefined;
    if (!sid || !entry) return;
    const state = entry.state;
    if (event.type === 'session.attached') {
      const snapshot = event as SessionAttached;
      if (snapshot.epoch !== this.stream?.ready.epoch) return;
      if (state.kind !== 'attaching' || snapshot.attach_id !== state.id) {
        if (snapshot.attach_id > (activeGeneration(state)?.id ?? 0)) {
          // Later frames on this stream no longer belong to the applied snapshot.
          entry.crossedBoundary = true;
          this.noteSessionConnection(sid);
        }
        return;
      }
      entry.decode = activityStreamDecoder(TURN_TERMINAL_EVENT_TYPES);
      entry.taskChanges.clear();
      entry.teamChanges.clear();
      entry.teamClockChanges.clear();
      entry.goalChanged = entry.nameChanged = false;
      if (snapshot.reset) {
        this.clearDetail(sid);
        for (const listener of entry.teamListeners) listener();
      } else {
        for (const missed of snapshot.missed ?? []) {
          if (state.prior?.epoch === snapshot.epoch && typeof missed.seq === 'number' && missed.seq <= state.prior.orderSeq) continue;
          this.applyLive(sid, entry, missed, snapshot.epoch);
        }
      }
      for (const frame of snapshot.turn?.frames ?? []) {
        entry.decode(frame);
        if (frame.type === 'event.elided') {
          entry.recovery.noteElision({ ...frame, iteration: frame.iteration ?? snapshot.turn?.iteration }, snapshot.epoch);
        }
      }
      entry.recovery.deliverSnapshot(snapshot, state.explicit, () => this.notify(entry, snapshot));
      for (const frame of snapshot.turn?.frames ?? []) {
        if (frame.type === 'event.elided' || (snapshot.turn?.is_truncated &&
            (frame.type === 'turn.started' || frame.type === 'content.block.delta'))) continue;
        entry.recovery.proveFrame(frame, snapshot.epoch);
      }
      if (snapshot.turn) {
        const { turn_id: tid, is_truncated: cut } = snapshot.turn;
        entry.recovery.proveReceipt(tid);
        if (!cut) {
          entry.recovery.proveElisions((item) => item.type === 'turn.started' && item.tid === tid);
          if (!snapshot.turn.frames.some((frame) => frame.type === 'event.elided')) {
            entry.recovery.proveSteps(tid, new Set([snapshot.turn.iteration]));
          }
        }
      }
      // A listener can retire the attach during delivery.
      if (entry.state !== state) return;
      clearTimeout(state.deadline);
      entry.state = { kind: 'attached', id: state.id, epoch: snapshot.epoch,
        orderSeq: snapshot.seq, isLive: snapshot.is_live, hasDetail: false };
      this.needsSnapshot.delete(sid);
      if (!this.needsSnapshot.size) this.retryMs = ATTACH_RETRY_MS;
      entry.unproven = entry.solo = entry.crossedBoundary = false;
      entry.retryAt = entry.retryMs = entry.snapshotMisses = entry.snapshotWaitMs = undefined;
      this.noteSessionConnection(sid);
      this.scheduleControl();
      if (state.refreshTimer !== undefined) {
        clearTimeout(state.refreshTimer);
        const complete = entry.state;
        queueMicrotask(() => {
          if (entry.state === complete) this.refreshSession(sid, { resume: true });
        });
      }
      return;
    }
    const active = activeGeneration(state);
    if (!active || entry.crossedBoundary) return;
    if (event.type === 'session.detail') {
      if (event.attach_id !== active.id || active.hasDetail) return;
      active.hasDetail = true;
      this.noteDetail(sid, entry, event);
      return;
    }
    if (typeof event.seq === 'number' && event.seq <= active.orderSeq) return;
    this.applyLive(sid, entry, event, active.epoch);
    if (typeof event.seq === 'number') active.orderSeq = event.seq;
    if (event.type === 'turn.started') active.isLive = true;
    if (TURN_TERMINAL_EVENT_TYPES.has(event.type)) active.isLive = false;
  }

  private noteExtensionReload(event: SseEvent): void {
    if (event.type === 'extensions.reloaded') this.client.extensionsReloaded(typeof event.reload_id === 'string' ? event.reload_id : undefined);
  }

  private applyLive(sid: string, entry: Session, event: SseEvent, epoch: string): void {
    if (event.type === 'event.elided') entry.recovery.noteElision(event, epoch);
    this.noteExtensionReload(event);
    if (TASK_EVENTS.has(event.type)) this.noteTask(sid, entry, event);
    if (event.type === 'session.team_updated') this.noteTeam(sid, entry, event);
    if (event.type === 'session.goal_updated') entry.goalChanged = true;
    if (event.type === 'session.agent_name_updated') entry.nameChanged = true;
    const decoded = entry.decode(event) as SseEvent;
    this.noteQueue(sid, decoded);
    this.notify(entry, decoded);
    entry.recovery.proveFrame(event, epoch);
  }

  dispose(): void {
    this.disposed = true;
    this.suspend();
    this.stopMemoryReport();
    this.stopAway();
    this.stopWake();
    clearInterval(this.supervisor);
    for (const entry of this.sessions.values()) entry.recovery.stop();
    this.sessions.clear();
    this.fleetListeners.clear();
    this.connectionListeners.clear();
    this.sessionConnections.clear();
    this.needsSnapshot.clear();
    this.background.clear();
    this.teams.clear();
    this.clocks.clear();
    this.gone.clear();
    this.deleted.clear();
  }

  private *memoryCells(): Iterable<MemoryCell> {
    yield { source: 'stream hubs', bytes: 0, entries: 1 };
    for (const [sid, entry] of this.sessions) {
      yield { source: 'session attaches', session: sid, bytes: 0, entries: 1 };
      yield { source: 'stream listeners', session: sid, bytes: 0, entries: entry.listeners.size + entry.teamListeners.size };
    }
  }

  private setConnected(next: boolean): void {
    clearTimeout(this.graceTimer);
    if (next === this.connected) return;
    this.connected = next;
    for (const listener of this.connectionListeners) listener(next);
  }
}
