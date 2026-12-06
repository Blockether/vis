import { activityStreamDecoder } from './activity';
import type { GatewayStreamReason } from './diagnostics';
import {
  applyAgentChanges, GatewayError, mergeAgents, taskFromWire, teamChangesFromWire,
  teamClocksFromWire, teamRowsFromWire, TURN_TERMINAL_EVENT_TYPES,
  type AgentChange, type AttachControl, type BackgroundTask, type GatewayClient, type StreamReady,
} from './gateway';
import { registerMemoryOwner, type MemoryCell } from './perf';
import type { SessionAttached, SseEvent, Subagent, TeamClock } from './types';
import { onAway, onWake } from './wake';

type SessionListener = (event: SseEvent) => void;
type ConnectionListener = (connected: boolean) => void;
type ResumePoint = { after: number; epoch: string };
type Generation =
  | { kind: 'detached'; resume?: ResumePoint }
  | { kind: 'attaching'; id: number; resume?: ResumePoint }
  | { kind: 'attached'; id: number; epoch: string; appliedSeq: number; isLive: boolean; hasDetail: boolean };
type Session = {
  state: Generation;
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
type Stream = {
  ready: StreamReady;
  signal: AbortSignal;
  lastId: number;
  registered: Set<string>;
  sending: boolean;
};

const MAX_RECENT_SESSIONS = 7;
const RECENT_IDLE_MS = 5 * 60_000;
const RESYNC_MIN_INTERVAL_MS = 1_000;
const RECONNECT_GRACE_MS = 4_000;
const SUPERVISOR_INTERVAL_MS = 10_000;
const TASK_EVENTS = new Set(['task.started', 'task.updated', 'task.ended']);

function resumePoint(state: Generation): ResumePoint | undefined {
  return state.kind === 'attached' ? { after: state.appliedSeq, epoch: state.epoch } : state.resume;
}

/** One stream carries fleet frames and independent session attaches. */
export class SessionSubscriptionHub {
  private readonly client: GatewayClient;
  private readonly sessions = new Map<string, Session>();
  private readonly deleted = new Set<string>();
  private readonly fleetListeners = new Set<SessionListener>();
  private readonly connectionListeners = new Set<ConnectionListener>();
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

  /** A screen that mounts needs a snapshot even if this session was kept open. */
  subscribeOpenSession(sid: string, listener: SessionListener): () => void {
    const entry = this.sessions.get(sid);
    if (entry) entry.state = { kind: 'detached' };
    return this.subscribeSession(sid, listener);
  }

  subscribeSession(sid: string, listener: SessionListener): () => void {
    if (this.deleted.has(sid)) {
      listener({ type: 'session.deleted', session_id: sid });
      return () => {};
    }
    const entry = this.retain(sid);
    entry.listeners.add(listener);
    const state = entry.state;
    if (state.kind === 'attached') {
      // A new reader of a View or input needs its own cold read.
      listener({ type: 'session.attached', session_id: sid, attach_id: state.id,
        epoch: state.epoch, seq: state.appliedSeq, reset: true, is_live: state.isLive });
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
        state: { kind: 'detached' }, listeners: new Set(), teamListeners: new Set(),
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
      this.sessions.delete(sid);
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

  private teamChanged(sid: string, entry: Session, rows: readonly Subagent[]): void {
    this.teams.set(sid, rows);
    this.client.rememberAgents?.(sid, rows);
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

  subscribeConnection(listener: ConnectionListener): () => void {
    this.connectionListeners.add(listener);
    listener(this.connected);
    return () => { this.connectionListeners.delete(listener); };
  }

  /** Ask for fresh state for one session without retiring the stream. */
  refreshSession(sid: string, { resume = false } = {}): void {
    const entry = this.sessions.get(sid);
    if (!entry || (resume && entry.state.kind !== 'attached')) return;
    entry.state = { kind: 'detached', resume: resume ? resumePoint(entry.state) : undefined };
    this.scheduleControl();
  }

  resync(reason: GatewayStreamReason = 'resync'): void {
    if (this.disposed || Date.now() - this.lastResyncAt < RESYNC_MIN_INTERVAL_MS) return;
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
    this.stopStream?.();
    this.stopStream = undefined;
    this.loseStream();
  }

  private loseStream(): void {
    this.stream = undefined;
    for (const entry of this.sessions.values()) {
      entry.state = { kind: 'detached', resume: resumePoint(entry.state) };
    }
  }

  private hasConsumers(): boolean {
    return this.sessions.size > 0 || this.fleetListeners.size > 0;
  }

  private retireIfUnused(): void {
    if (this.hasConsumers()) return;
    if (this.stopStream) this.retireStream();
    this.setConnected(false);
  }

  private ensureStream(reason: GatewayStreamReason = 'subscribe'): void {
    if (this.disposed || this.suspended || this.stopStream || !this.hasConsumers()) return;
    const generation = ++this.transportGeneration;
    this.stopStream = this.client.streamAttach(
      (event) => { if (this.transportGeneration === generation && this.stream) this.ingest(event); },
      {
        reason,
        onReady: (ready, signal) => {
          if (this.transportGeneration !== generation) return;
          this.stream = { ready, signal, lastId: 0, registered: new Set(), sending: false };
          this.setConnected(true);
          this.scheduleControl();
          for (const listener of this.fleetListeners) listener({ type: 'stream.ready' });
        },
        onError: () => {
          if (this.transportGeneration !== generation) return;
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
      if (stream && !stream.sending) void this.control(stream);
    });
  }

  private async control(stream: Stream): Promise<void> {
    const ids = [...this.sessions.keys()].reverse();
    if (this.openSid && this.sessions.has(this.openSid)) {
      ids.splice(ids.indexOf(this.openSid), 1);
      ids.unshift(this.openSid);
    }
    const body: AttachControl = { attach: [], detach: [] };
    for (const sid of stream.registered) {
      if (!this.sessions.has(sid)) body.detach.push(sid);
    }
    let free = stream.ready.max_sessions - stream.registered.size + body.detach.length;
    for (const sid of ids) {
      const entry = this.sessions.get(sid)!;
      const replaces = stream.registered.has(sid);
      if (entry.state.kind !== 'detached' || (!replaces && free <= 0)) continue;
      const resume = resumePoint(entry.state);
      const id = ++stream.lastId;
      entry.state = { kind: 'attaching', id, resume };
      body.attach.push({ session_id: sid, attach_id: id, ...resume });
      if (!replaces) free--;
    }
    if (!body.detach.length && !body.attach.length) return;
    stream.sending = true;
    // Record registrations before POST: the snapshot may arrive before its reply.
    for (const sid of body.detach) stream.registered.delete(sid);
    for (const item of body.attach) stream.registered.add(item.session_id);
    try {
      const result = await this.client.updateAttach(stream.ready.stream_id, body, stream.signal);
      if (this.stream !== stream) return;
      for (const sid of result.missing) this.deleteSession(sid, { type: 'session.deleted', session_id: sid });
    } catch (error) {
      if (this.stream !== stream || stream.signal.aborted) return;
      if (error instanceof GatewayError && error.status === 404) this.replaceStream('resync');
      else {
        // Retry only the failed control. Do not retire a healthy fleet feed.
        for (const { session_id, attach_id } of body.attach) {
          const entry = this.sessions.get(session_id);
          if (entry?.state.kind === 'attaching' && entry.state.id === attach_id) {
            entry.state = { kind: 'detached', resume: entry.state.resume };
          }
        }
        for (const sid of body.detach) stream.registered.add(sid);
        await new Promise<void>((resolve) => setTimeout(resolve, 400));
      }
    } finally {
      stream.sending = false;
      if (this.stream === stream) this.scheduleControl();
    }
  }

  private notify(entry: Session, event: SseEvent): void {
    for (const listener of [...entry.listeners]) listener(event);
  }

  private deleteSession(sid: string, event: SseEvent): void {
    if (this.deleted.has(sid)) return;
    this.deleted.add(sid);
    this.client.forgetDeletedSession(sid);
    this.stream?.registered.delete(sid);
    this.clearDetail(sid);
    const entry = this.sessions.get(sid);
    this.sessions.delete(sid);
    if (entry) {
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
      if (state.kind !== 'attaching' || event.attach_id !== state.id || event.epoch !== this.stream?.ready.epoch) return;
      const snapshot = event as SessionAttached;
      entry.decode = activityStreamDecoder(TURN_TERMINAL_EVENT_TYPES);
      entry.taskChanges.clear();
      entry.teamChanges.clear();
      entry.teamClockChanges.clear();
      entry.goalChanged = entry.nameChanged = false;
      if (snapshot.reset) {
        this.clearDetail(sid);
        for (const listener of entry.teamListeners) listener();
      } else {
        for (const missed of snapshot.missed ?? []) this.applyLive(sid, entry, missed);
      }
      for (const frame of snapshot.turn?.frames ?? []) entry.decode(frame);
      this.notify(entry, snapshot);
      // A listener can retire the attach during delivery.
      if (entry.state !== state) return;
      entry.state = { kind: 'attached', id: state.id, epoch: snapshot.epoch,
        appliedSeq: snapshot.seq, isLive: snapshot.is_live, hasDetail: false };
      return;
    }
    if (state.kind !== 'attached') return;
    if (event.type === 'session.detail') {
      if (event.attach_id !== state.id || state.hasDetail) return;
      state.hasDetail = true;
      this.noteDetail(sid, entry, event);
      return;
    }
    if (typeof event.seq === 'number' && event.seq <= state.appliedSeq) return;
    this.applyLive(sid, entry, event);
    if (typeof event.seq === 'number') state.appliedSeq = event.seq;
    if (event.type === 'turn.started') state.isLive = true;
    if (TURN_TERMINAL_EVENT_TYPES.has(event.type)) state.isLive = false;
  }

  private noteExtensionReload(event: SseEvent): void {
    if (event.type === 'extensions.reloaded') this.client.extensionsReloaded(typeof event.reload_id === 'string' ? event.reload_id : undefined);
  }

  private applyLive(sid: string, entry: Session, event: SseEvent): void {
    this.noteExtensionReload(event);
    if (TASK_EVENTS.has(event.type)) this.noteTask(sid, entry, event);
    if (event.type === 'session.team_updated') this.noteTeam(sid, entry, event);
    if (event.type === 'session.goal_updated') entry.goalChanged = true;
    if (event.type === 'session.agent_name_updated') entry.nameChanged = true;
    this.notify(entry, entry.decode(event) as SseEvent);
  }

  dispose(): void {
    this.disposed = true;
    this.suspend();
    this.stopMemoryReport();
    this.stopAway();
    this.stopWake();
    clearInterval(this.supervisor);
    this.sessions.clear();
    this.fleetListeners.clear();
    this.connectionListeners.clear();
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
