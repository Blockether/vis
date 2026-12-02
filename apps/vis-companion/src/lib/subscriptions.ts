import type { GatewayStreamReason } from './diagnostics';
import type { BackgroundTask, GatewayClient } from './gateway';
import { approxBytes, registerMemoryOwner, type MemoryCell } from './perf';
import { bufferStreamEvent } from './session-stream';
import { MAX_SUBSCRIBED_SESSIONS } from './storage';
import { onAway, onWake } from './wake';
import type { SseEvent, Subagent, TeamClock } from './types';
import { applyAgentChanges, mergeAgents, REWIND_CURSOR, teamChangesFromWire, teamClocksFromWire, teamRowsFromWire, taskFromWire } from './gateway';

type SessionListener = (event: SseEvent) => void;
type FleetListener = (event: SseEvent) => void;
type FleetStateListener = (streaming: boolean) => void;
type ConnectionListener = (connected: boolean) => void;
type TeamListener = () => void;

const MAX_BUFFERED_EVENTS = 2_048;

// A session the hub has not streamed yet. On the wire a negative cursor is the
// gateway's REWIND request — it resolves to the running turn's first frame and
// replays that whole turn — so this is the honest answer to "where did I get
// to?" and never a cheap live-only subscribe. `GatewayClient` turns it into the
// cursor it last served this device, and `subscription.ready` echoes the cursor
// the gateway actually resumed from before any normal event arrives.
const NO_CURSOR = -1;

// The frames that END a turn. After one of these the turn's story is told by the
// transcript, never by the event buffer.
const TURN_TERMINAL_EVENTS = new Set(['turn.completed', 'turn.failed', 'turn.cancelled']);

// iOS/Android fire visibilitychange, online and pageshow together on wake, and
// each handler calls resync(). Without a floor that is 3 stream teardowns and 3
// reconnects against the gateway in one tick; one is enough.
const RESYNC_MIN_INTERVAL_MS = 1_000;

// A DELIBERATE reconnect (wake, watchdog) replaces a working-enough socket with
// a fresh one and is normally open again in well under a second. Announcing
// `connected = false` for that gap makes the whole app flinch — the header flips
// to "Reconnecting", the "Vis is running: …" ticker is replaced, composer
// affordances change — a visible reflow for something that was never an outage.
// So a graceful restart keeps the last known state and only downgrades if the
// replacement stream has still not opened after this long, i.e. when it really
// IS an outage. Involuntary drops (onError/onClosed) still report immediately.
const RECONNECT_GRACE_MS = 4_000;

// The stream's supervisor tick. `streamSessionEvents` retries on its own, but it
// can still END (the caller aborted, or it gave up); nothing else in the app
// notices, and while you stay inside one session NO wake event ever fires to
// call resync(). Without this the chat you are typing in silently stops
// updating until you leave and re-open it.
const SUPERVISOR_INTERVAL_MS = 10_000;

/**
 * One long-lived, multiplexed gateway subscription for recent visited sessions.
 * Session views may mount/unmount without stopping their stream; a bounded
 * current-turn buffer lets a revisited chat immediately catch up.
 */
export class SessionSubscriptionHub {
  private readonly client: GatewayClient;
  private readonly watched = new Set<string>();
  private readonly cursors = new Map<string, number>();
  private readonly deleted = new Set<string>();
  private readonly sessionListeners = new Map<string, Set<SessionListener>>();
  private readonly fleetListeners = new Set<FleetListener>();
  private readonly fleetStateListeners = new Set<FleetStateListener>();
  private stopFleetStream: (() => void) | null = null;
  private fleetStreaming = false;
  private readonly connectionListeners = new Set<ConnectionListener>();
  private readonly buffers = new Map<string, SseEvent[]>();
  // Sessions whose last seen lifecycle frame ENDED a turn, with that turn's id ('' when
  // the frame named none). Absence means "unknown" (e.g. the hub attached mid-turn),
  // which is treated as in-flight.
  private readonly ended = new Map<string, string>();
  // Sessions whose last `subscription.ready` said that no turn runs, until a turn starts.
  private readonly idle = new Set<string>();
  // The cursor after which this hub received every frame of a session: the lowest
  // `subscription.ready` echo. A hub built later than a cached running-turn bubble
  // resumes at the device's newer cursor, so the frames between them never arrive.
  private readonly coveredFrom = new Map<string, number>();
  // The oldest cached bubble cursor a screen asked for before the first echo came.
  private readonly wantedFrom = new Map<string, number>();
  // Sessions resumed below their delivered frames, until the echo of that resume.
  private readonly replaying = new Set<string>();
  // Sessions with a queued replay. Their frames until then come again in the replay.
  private readonly superseded = new Set<string>();
  // The newest frame given to each session's listeners. A replay below it goes only
  // to the listeners that asked for those frames.
  private readonly delivered = new Map<string, number>();
  private readonly listenerFrom = new WeakMap<SessionListener, number>();
  // The agent team of each session, from its last `subscription.ready` and the
  // `session.team_updated` pushes after it. The hub is the one writer.
  private readonly teams = new Map<string, readonly Subagent[]>();
  // The stored clock of each team of each session, by leader turn, from the same frames.
  private readonly clocks = new Map<string, ReadonlyMap<string, TeamClock>>();
  // The deleted children of each session, from the `removed` of its pushes.
  private readonly gone = new Map<string, ReadonlySet<string>>();
  private readonly teamListeners = new Map<string, Set<TeamListener>>();
  private readonly background = new Map<string, { seq: number; rows: readonly BackgroundTask[] }>();
  private stopStream: (() => void) | null = null;
  private connected = false;
  private disposed = false;
  private suspended = false;
  private lastResyncAt = 0;
  private graceTimer: ReturnType<typeof setTimeout> | null = null;
  private readonly stopWake: () => void;
  private readonly stopAway: () => void;
  private supervisor: ReturnType<typeof setInterval> | null = null;
  private readonly stopMemoryReport: () => void;

  constructor(client: GatewayClient) {
    this.client = client;
    this.stopMemoryReport = registerMemoryOwner('session streams', this, (hub) => hub.memoryCells());
    // The stream is the app's only push channel. Retire it while the webview is
    // still live, BEFORE the OS parks its fetch reader; otherwise a gateway that
    // dies while the app is away leaves WebKit sockets that can block every later
    // request. Wake then opens fresh streams and catches up from their cursors.
    this.stopAway = onAway(() => this.suspend());
    this.stopWake = onWake(() => this.resync('wake'));
    // Second safety net, for the case wake events cannot cover: the app stays
    // in the foreground on one session and the stream dies anyway.
    this.supervisor = setInterval(() => {
      this.ensureStream('supervisor');
      this.ensureFleetStream('supervisor');
    }, SUPERVISOR_INTERVAL_MS);
  }

  watchSessions(sessionIds: Iterable<string>): void {
    let changed = false;
    // Storage lists most recent first. Set insertion order is oldest first so
    // trimming leaves the same recent window alive across visits and reloads.
    for (const sid of Array.from(sessionIds).reverse()) {
      if (!sid || this.deleted.has(sid)) continue;
      if (this.watched.delete(sid)) {
        this.watched.add(sid);
        continue;
      }
      this.watched.add(sid);
      this.cursors.set(sid, NO_CURSOR);
      changed = true;
    }
    for (const sid of this.watched) {
      if (this.watched.size <= MAX_SUBSCRIBED_SESSIONS) break;
      // A mounted screen must keep its event feed even if another visit pushes
      // its session outside the recent window.
      if (this.sessionListeners.get(sid)?.size) continue;
      this.watched.delete(sid);
      this.cursors.delete(sid);
      this.buffers.delete(sid);
      this.ended.delete(sid);
      this.forgetCoverage(sid);
      this.setTeam(sid, undefined);
      this.background.delete(sid);
      changed = true;
    }
    if (changed) this.restart({ reason: 'watch_changed' });
    else this.ensureStream();
  }

  get gatewayUrl(): string {
    return this.client.base;
  }

  isWatching(sid: string): boolean {
    return this.watched.has(sid);
  }

  /**
   * Has the turn this session was streaming already reached a terminal frame?
   *
   * A screen seeding its running-turn bubble from a cache needs to know that the answer
   * it remembers has since finished — the settled row is in the transcript, and
   * repainting the bubble would render it twice. With `turnId`, only that turn's own
   * terminal frame counts: an earlier turn's ending never settles a later turn.
   */
  hasEndedTurn(sid: string, turnId?: string): boolean {
    const ended = this.ended.get(sid);
    if (ended === undefined) return false;
    return !turnId || !ended || ended === turnId;
  }

  /**
   * The agent team of `sid` that this hub streamed, or undefined before the first
   * `subscription.ready` of `sid`. The value keeps its identity until the team changes.
   */
  team(sid: string): readonly Subagent[] | undefined {
    return this.teams.get(sid);
  }

  /**
   * The stored clock of each team of `sid` that this hub streamed, by leader turn, or undefined
   * before the first `subscription.ready` of `sid`. The value keeps its identity until a clock changes.
   */
  teamClocks(sid: string): ReadonlyMap<string, TeamClock> | undefined {
    return this.clocks.get(sid);
  }

  /**
   * The deleted children of `sid` that this hub streamed, or undefined when it knows none. A
   * transcript turn can still hold their rows. The value keeps its identity until a child is deleted.
   */
  teamGone(sid: string): ReadonlySet<string> | undefined {
    return this.gone.get(sid);
  }

  /** Call `listener` after each change of `team(sid)`, `teamClocks(sid)` or `teamGone(sid)`. */
  subscribeTeam(sid: string, listener: TeamListener): () => void {
    let listeners = this.teamListeners.get(sid);
    if (!listeners) {
      listeners = new Set();
      this.teamListeners.set(sid, listeners);
    }
    listeners.add(listener);
    return () => {
      const current = this.teamListeners.get(sid);
      current?.delete(listener);
      if (current?.size === 0) this.teamListeners.delete(sid);
    };
  }

  /** Running Tasks of this session. The row identity stays fixed between Task events. */
  tasks(sid: string): readonly BackgroundTask[] | undefined {
    return this.background.get(sid)?.rows;
  }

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
    for (const listener of this.sessionListeners.get(sid) ?? []) {
      listener({ type: 'task.refreshed', session_id: sid });
    }
  }

  private noteTasks(sid: string, event: SseEvent): void {
    if (event.type === 'subscription.ready') {
      const cursor = event.tasks_seq ?? event.cursor;
      const seq = typeof cursor === 'number' ? cursor : -1;
      const rows = Array.isArray(event.tasks) ? event.tasks.flatMap((raw) => {
        const row = taskFromWire(raw);
        return row?.session_id === sid && row.state === 'running' ? [row] : [];
      }) : [];
      this.background.set(sid, { seq, rows });
      return;
    }
    const previous = this.background.get(sid);
    const row = taskFromWire(event.task);
    if (!previous || typeof event.seq !== 'number' || event.seq <= previous.seq || row?.session_id !== sid) return;
    const rows = previous.rows.slice();
    const index = rows.findIndex((old) => old.id === row.id);
    if (event.type === 'task.ended' || row.state !== 'running') {
      if (index >= 0) rows.splice(index, 1);
    } else if (index >= 0) rows[index] = row;
    else rows.push(row);
    this.background.set(sid, { seq: event.seq, rows });
  }

  private setTeam(sid: string, rows: readonly Subagent[] | undefined): void {
    if (this.teams.get(sid) === rows) return;
    if (rows) this.teams.set(sid, rows);
    else {
      this.teams.delete(sid);
      this.clocks.delete(sid);
    }
    // The device keeps the team for the next app start.
    if (rows) this.client.rememberAgents?.(sid, rows);
    this.teamChanged(sid);
  }

  private teamChanged(sid: string): void {
    for (const listener of [...(this.teamListeners.get(sid) ?? [])]) listener();
  }

  /**
   * The ready frame gives the whole team of `sid`: it replaces the rows, and a frame without
   * `agents` means no team. A `session.team_updated` after it replaces the rows with the same
   * `session_id` and adds the new ones at the end, then applies its `changes` to the known rows.
   * The gateway never replays a push, so a reconnect gets the team again only from its ready frame.
   * The `team_clocks` of the ready frame replace the clocks of `sid`, and each clock of a push
   * replaces the clock of the same leader turn. The row of each deleted child in `removed` of a
   * push goes away.
   */
  private noteTeam(sid: string, event: SseEvent): void {
    const clocks = teamClocksFromWire(event.team_clocks).map((clock): [string, TeamClock] => [clock.turn_id, clock]);
    if (event.type === 'subscription.ready') {
      this.clocks.set(sid, new Map(clocks));
      const rows = event.agents === undefined ? [] : teamRowsFromWire(event.agents);
      if (rows) this.setTeam(sid, rows);
      else this.teamChanged(sid);
      return;
    }
    const base = this.teams.get(sid);
    if (!base) return;
    if (clocks.length) this.clocks.set(sid, new Map([...(this.clocks.get(sid) ?? []), ...clocks]));
    const changed = teamRowsFromWire(event.agents) ?? [];
    const changes = teamChangesFromWire(event.changes) ?? [];
    const removed = new Set(Array.isArray(event.removed) ? event.removed.filter((id): id is string => typeof id === 'string') : []);
    if (removed.size) this.gone.set(sid, new Set([...(this.gone.get(sid) ?? []), ...removed]));
    if (changed.length || changes.length || removed.size) {
      const rows = applyAgentChanges(mergeAgents(base, changed), changes);
      this.setTeam(sid, removed.size ? rows.filter((row) => !removed.has(row.session_id)) : rows);
    } else if (clocks.length) this.teamChanged(sid);
  }

  watchedSessionIds(): ReadonlySet<string> {
    return this.watched;
  }

  /**
   * Deliver one session's frames to `listener`, with the buffered running turn first.
   * `from` is the cursor of a cached bubble that the listener already painted: the hub
   * then also replays every frame after it that this hub never streamed. A negative
   * `from` means that the listener holds nothing of the running turn: the hub then
   * replays that turn from its first frame when its buffer does not start there.
   */
  subscribeSession(
    sid: string,
    listener: SessionListener,
    { replay = true, from }: { replay?: boolean; from?: number } = {},
  ): () => void {
    if (this.deleted.has(sid)) {
      listener({ type: 'session.deleted', session_id: sid });
      return () => {};
    }
    let listeners = this.sessionListeners.get(sid);
    if (!listeners) {
      listeners = new Set();
      this.sessionListeners.set(sid, listeners);
    }
    listeners.add(listener);
    this.watchSessions([sid]);

    // Check the gap first. A replay drops the buffer, which starts after the gap,
    // and streams the turn again in order.
    if (from !== undefined && from >= 0) {
      this.listenerFrom.set(listener, from);
      this.requireFrom(sid, from);
    } else if (from !== undefined && !this.holdsRunningTurn(sid)) {
      this.listenerFrom.set(listener, REWIND_CURSOR);
      this.requireFrom(sid, REWIND_CURSOR);
    }
    if (replay) {
      // A copy: a listener may feed the hub while the replay is still running.
      const buffered = [...(this.buffers.get(sid) ?? [])];
      for (const event of buffered) listener(event);
    }

    return () => {
      this.listenerFrom.delete(listener);
      const current = this.sessionListeners.get(sid);
      current?.delete(listener);
      if (current?.size === 0) this.sessionListeners.delete(sid);
      // Deliberately keep sid watched: visited sessions remain subscribed.
    };
  }

  /** Resume `sid` at `from` when this hub never streamed the frames after it. */
  private requireFrom(sid: string, from: number): void {
    const covered = this.coveredFrom.get(sid);
    if (covered === undefined) {
      this.wantedFrom.set(sid, Math.min(this.wantedFrom.get(sid) ?? from, from));
      return;
    }
    if (from < covered) this.replayFrom(sid, from);
  }

  /** Whether the buffer gives a new listener all of the running turn of `sid`, or no turn runs. */
  private holdsRunningTurn(sid: string): boolean {
    return this.idle.has(sid) || this.ended.has(sid) || this.buffers.get(sid)?.[0]?.type === 'turn.started';
  }

  /** Record the cursor that the gateway resumed `sid` from. */
  private noteCovered(sid: string, cursor: number): void {
    const covered = Math.min(this.coveredFrom.get(sid) ?? cursor, cursor);
    this.coveredFrom.set(sid, covered);
    // A plain resume restarts the count. A replay keeps it, so only its asker gets the frames.
    if (!this.replaying.delete(sid)) this.delivered.set(sid, cursor);
    const wanted = this.wantedFrom.get(sid);
    this.wantedFrom.delete(sid);
    if (wanted === undefined || wanted >= covered) return;
    if (wanted === REWIND_CURSOR && this.holdsRunningTurn(sid)) return;
    // The stream stores this echo as its cursor after this frame, so resume after that.
    this.superseded.add(sid);
    queueMicrotask(() => this.replayFrom(sid, wanted));
  }

  private replayFrom(sid: string, from: number): void {
    this.superseded.delete(sid);
    if (this.disposed || !this.watched.has(sid)) return;
    this.stopStream?.();
    this.stopStream = null;
    this.cursors.set(sid, from);
    this.coveredFrom.set(sid, from);
    this.replaying.add(sid);
    // The replay rebuilds the turn's buffer in order. The old buffer starts after the gap.
    this.buffers.delete(sid);
    this.restart({ graceful: true, reason: 'resync' });
  }

  private forgetCoverage(sid: string): void {
    this.coveredFrom.delete(sid);
    this.wantedFrom.delete(sid);
    this.replaying.delete(sid);
    this.superseded.delete(sid);
    this.delivered.delete(sid);
    this.idle.delete(sid);
  }

  /**
   * EVERY session's lifecycle on this machine, not only visited sessions.
   * The fleet feed shares the session socket while sessions are watched; a list
   * without watched sessions uses its own fleet-only stream. Either way, the
   * feed runs only while somebody is listening.
   *
   * Frames from the multiplexed session stream also reach these listeners.
   */
  subscribeFleet(listener: FleetListener): () => void {
    this.fleetListeners.add(listener);
    if (this.cursors.size > 0) {
      if (this.fleetListeners.size === 1) this.restart({ graceful: true, reason: 'watch_changed' });
    } else {
      this.ensureFleetStream();
    }
    return () => {
      this.fleetListeners.delete(listener);
      if (this.fleetListeners.size === 0) {
        this.stopFleet();
        if (this.cursors.size > 0) this.restart({ graceful: true, reason: 'watch_changed' });
      }
    };
  }

  /**
   * Is the fleet stream delivering right now? A list keeps a poll as its safety
   * net, and this is what tells it whether that net is the only thing holding it
   * up: a live stream earns the slow cadence, a dead one does not.
   */
  subscribeFleetState(listener: FleetStateListener): () => void {
    this.fleetStateListeners.add(listener);
    listener(this.fleetStreaming);
    return () => this.fleetStateListeners.delete(listener);
  }

  subscribeConnection(listener: ConnectionListener): () => void {
    this.connectionListeners.add(listener);
    listener(this.connected);
    return () => this.connectionListeners.delete(listener);
  }

  /**
   * Force the multiplexed SSE stream to reconnect NOW, resuming each watched
   * session at its last-seen cursor. Safety net for iOS/Android backgrounding:
   * a fetch-body reader can silently park on wake with no error firing, so a
   * visibility/online/pageshow handler calls this to guarantee catch-up.
   */
  resync(reason: GatewayStreamReason = 'resync'): void {
    if (this.disposed) return;
    this.suspended = false;
    const now = Date.now();
    if (now - this.lastResyncAt < RESYNC_MIN_INTERVAL_MS) return;
    this.lastResyncAt = now;
    // Reconnect the active transport once: a combined session/fleet stream
    // resubscribes both feeds, while a fleet-only stream refreshes its window.
    if (this.cursors.size === 0) {
      this.restartFleet(reason);
      return;
    }
    // Graceful: this is a precaution, not an observed failure — do not paint one.
    this.restart({ graceful: true, reason });
  }

  /** Retire transports before the native webview itself is suspended. */
  private suspend(): void {
    if (this.disposed) return;
    this.suspended = true;
    this.lastResyncAt = 0;
    this.clearGrace();
    const stop = this.stopStream;
    this.stopStream = null;
    stop?.();
    this.setConnected(false);
    this.stopFleet();
  }

  dispose(): void {
    this.disposed = true;
    this.stopMemoryReport();
    this.stopAway();
    this.stopWake();
    if (this.supervisor) clearInterval(this.supervisor);
    this.supervisor = null;
    this.stopStream?.();
    this.stopStream = null;
    this.setConnected(false);
    this.sessionListeners.clear();
    this.stopFleet();
    this.fleetListeners.clear();
    this.fleetStateListeners.clear();
    this.connectionListeners.clear();
    this.watched.clear();
    this.cursors.clear();
    this.deleted.clear();
    this.buffers.clear();
    this.ended.clear();
    this.idle.clear();
    this.teams.clear();
    this.background.clear();
    this.clocks.clear();
    this.gone.clear();
    this.teamListeners.clear();
  }

  /**
   * Start the stream when it is NOT running — it ended, or never started. The
   * hub owns liveness: `stopStream` is nulled the moment the retry loop exits,
   * so a dead stream is always detectable instead of looking connected.
   */
  private ensureStream(reason: GatewayStreamReason = 'subscribe'): void {
    if (this.disposed || this.suspended || this.stopStream || this.cursors.size === 0) return;
    this.restart({ reason });
  }

  private restart({
    graceful = false,
    reason = 'subscribe',
  }: { graceful?: boolean; reason?: GatewayStreamReason } = {}): void {
    if (this.disposed || this.suspended) return;
    this.stopStream?.();
    this.stopStream = null;
    this.clearGrace();
    if (graceful && this.connected) {
      this.graceTimer = setTimeout(() => {
        this.graceTimer = null;
        this.setConnected(false);
      }, RECONNECT_GRACE_MS);
    } else {
      this.setConnected(false);
    }
    if (this.cursors.size === 0) {
      this.setFleetStreaming(false);
      this.ensureFleetStream(reason);
      return;
    }
    const includeFleet = this.fleetListeners.size > 0;
    if (includeFleet) this.stopFleet();
    const stop = this.client.streamSessionEvents(
      this.cursors,
      (event) => {
        this.noticeReload(event);
        if (event.scope === 'fleet') {
          if (event.type === 'subscription.ready') this.setFleetStreaming(true);
          if (event.type === 'session.deleted') this.ingest(event);
          else for (const listener of [...this.fleetListeners]) listener(event);
        } else {
          this.ingest(event);
        }
      },
      {
        includeFleet,
        reason,
        onOpen: () => this.setConnected(true),
        onError: () => {
          this.setConnected(false);
          if (includeFleet) this.setFleetStreaming(false);
        },
        // Only clear the handle when it is still OURS: a later restart() has
        // already installed its own stream and must not be torn down by the
        // old one's exit.
        onClosed: () => {
          if (this.stopStream !== stop) return;
          this.stopStream = null;
          this.setConnected(false);
          if (includeFleet) this.setFleetStreaming(false);
        },
      },
    );
    this.stopStream = stop;
  }

  /**
   * Start the fleet stream when it is NOT running and somebody is listening. The
   * hub owns its liveness the same way it owns the session stream's: the handle is
   * nulled the moment the retry loop exits, so a dead stream is detectable instead
   * of looking connected.
   */
  private ensureFleetStream(reason: GatewayStreamReason = 'subscribe'): void {
    if (
      this.disposed ||
      this.suspended ||
      this.cursors.size > 0 ||
      this.stopFleetStream ||
      this.fleetListeners.size === 0
    ) {
      return;
    }
    const stop = this.client.streamFleetStatus(
      (event) => {
        this.noticeReload(event);
        if (event.type === 'session.deleted') this.ingest(event);
        else for (const listener of [...this.fleetListeners]) listener(event);
      },
      {
        reason,
        onOpen: () => this.setFleetStreaming(true),
        onError: () => this.setFleetStreaming(false),
        onClosed: () => {
          // Only clear the handle when it is still OURS (see `restart`).
          if (this.stopFleetStream !== stop) return;
          this.stopFleetStream = null;
          this.setFleetStreaming(false);
        },
      },
    );
    this.stopFleetStream = stop;
  }

  private stopFleet(): void {
    this.stopFleetStream?.();
    this.stopFleetStream = null;
    this.setFleetStreaming(false);
  }

  private restartFleet(reason: GatewayStreamReason): void {
    if (this.fleetListeners.size === 0) return;
    this.stopFleet();
    this.ensureFleetStream(reason);
  }

  private setFleetStreaming(streaming: boolean): void {
    if (this.fleetStreaming === streaming) return;
    this.fleetStreaming = streaming;
    for (const listener of [...this.fleetStateListeners]) listener(streaming);
  }

  /**
   * The gateway sends `extensions.reloaded` to every client after each reload, on the
   * fleet feed and on each session stream. Extensions register providers, so the fleet
   * is read again (#393). The client skips a reload id that it already handled.
   */
  private noticeReload(event: SseEvent): void {
    // A setting saved in any client: an open settings view shows the new value.
    if (event.type === 'settings.changed') this.client.settingsChanged();
    if (event.type !== 'extensions.reloaded') return;
    this.client.extensionsReloaded(typeof event.reload_id === 'string' ? event.reload_id : undefined);
  }

  private ingest(event: SseEvent): void {
    const sid = event.session_id ?? event.sid;
    if (!sid || this.deleted.has(sid)) return;
    if (event.type !== 'session.deleted' && !this.watched.has(sid)) return;
    if (event.type === 'session.deleted') {
      this.deleted.add(sid);
      this.client.forgetDeletedSession(sid);
      const wasWatched = this.watched.delete(sid);
      this.cursors.delete(sid);
      this.buffers.delete(sid);
      this.ended.delete(sid);
      this.forgetCoverage(sid);
      this.teams.delete(sid);
      this.clocks.delete(sid);
      this.gone.delete(sid);
      this.background.delete(sid);
      this.teamChanged(sid);
      this.teamListeners.delete(sid);
      for (const listener of [...(this.sessionListeners.get(sid) ?? [])]) listener(event);
      this.sessionListeners.delete(sid);
      for (const listener of [...this.fleetListeners]) listener(event);
      if (wasWatched) this.restart({ graceful: true });
      return;
    }
    // `subscription.ready` is the server's verdict about THIS subscribe, not a
    // transcript frame: it names the turn the daemon is running for the session
    // right now, before any replay. It is therefore handed to the session's
    // listeners directly and never buffered, never counted as lifecycle — a
    // screen uses it to decide whether the turn it paints is still the daemon's,
    // which is the one thing a reconnect cannot infer from its own cursor.
    if (event.type === 'event.elided') {
      this.buffers.delete(sid);
      this.forgetCoverage(sid);
      for (const listener of this.sessionListeners.get(sid) ?? []) listener(event);
      if (typeof event.cursor === 'number') this.delivered.set(sid, event.cursor);
      else if (typeof event.seq === 'number') {
        this.delivered.set(sid, Math.max(event.seq, this.delivered.get(sid) ?? -1));
      }
      return;
    }
    if (event.type === 'subscription.ready') {
      if (event.is_live === false) this.idle.add(sid);
      else this.idle.delete(sid);
      if (!event.is_repair && typeof event.cursor === 'number') this.noteCovered(sid, event.cursor);
      this.noteTeam(sid, event);
      this.noteTasks(sid, event);
      for (const listener of this.sessionListeners.get(sid) ?? []) listener(event);
      return;
    }
    if (event.type === 'task.started' || event.type === 'task.updated' || event.type === 'task.ended') {
      this.noteTasks(sid, event);
      for (const listener of this.sessionListeners.get(sid) ?? []) listener(event);
      return;
    }
    if (event.type === 'session.team_updated') this.noteTeam(sid, event);
    // A `notification` is live only. The gateway never replays it, so the hub never
    // buffers it: a screen that mounts later must not show an old notice again.
    if (event.type === 'notification') {
      const seq = typeof event.seq === 'number' ? event.seq : null;
      if (seq !== null && seq <= (this.delivered.get(sid) ?? -1)) return;
      for (const listener of this.sessionListeners.get(sid) ?? []) listener(event);
      if (seq !== null) this.delivered.set(sid, seq);
      return;
    }
    if (this.superseded.has(sid)) return;

    // The buffer replays the turn that is STILL STREAMING to a screen that was
    // reopened mid-flight. A FINISHED turn must never be replayed: its
    // `turn.started` flips the composer to "running" and its progress frames
    // paint an activity line, so reopening an idle session showed work that had
    // long completed — corrected only by an async refetch, and not at all when
    // the terminal frame itself was missed. So: a turn's frames are buffered
    // between `turn.started` and its terminal frame, and the terminal frame
    // drops the buffer outright.
    if (TURN_TERMINAL_EVENTS.has(event.type)) {
      this.ended.set(sid, typeof event.turn_id === 'string' ? event.turn_id : '');
      this.buffers.delete(sid);
    } else if (event.type === 'turn.started') {
      this.ended.delete(sid);
      this.idle.delete(sid);
      this.buffers.set(sid, [event]);
    } else if (!this.ended.has(sid)) {
      const buffered = this.buffers.get(sid) ?? [];
      // Keep each block's latest text and Activity, not every revision of them: a
      // long turn otherwise buffered thousands of whole-block copies per session.
      bufferStreamEvent(buffered, event);
      if (buffered.length > MAX_BUFFERED_EVENTS) {
        // Trim from the front, but NEVER evict the head `turn.started`: that is
        // the frame which RESETS a replaying screen's running-turn bubble. Drop it and a
        // reconnect replays this turn's deltas onto content the screen already
        // rendered, i.e. the same answer twice.
        const head = buffered[0];
        const isHeadStart = head?.type === 'turn.started';
        buffered.splice(isHeadStart ? 1 : 0, buffered.length - MAX_BUFFERED_EVENTS);
      }
      this.buffers.set(sid, buffered);
    }

    const seq = typeof event.seq === 'number' ? event.seq : null;
    if (seq !== null && seq <= (this.delivered.get(sid) ?? -1)) {
      // A frame that `replayFrom` asked for again: only the listeners behind it take it.
      for (const listener of this.sessionListeners.get(sid) ?? []) {
        const from = this.listenerFrom.get(listener);
        if (from !== undefined && seq > from) listener(event);
      }
      return;
    }
    for (const listener of this.sessionListeners.get(sid) ?? []) listener(event);
    for (const listener of this.fleetListeners) listener(event);
    // The transport can replay a frame if a listener throws. Do not suppress it.
    if (seq !== null) this.delivered.set(sid, seq);
  }

  /** What the hub holds per session, for the memory overlay (`perf.ts`). */
  private *memoryCells(): Iterable<MemoryCell> {
    yield { source: 'stream hubs', bytes: 0, entries: 1 };
    for (const sid of this.watched) {
      const buffered = this.buffers.get(sid) ?? [];
      yield { source: 'watched streams', session: sid, bytes: 0, entries: 1 };
      // Per frame: frames never change, while the buffer changes in place.
      let bytes = 16 + buffered.length * 8;
      for (const frame of buffered) bytes += approxBytes(frame);
      yield { source: 'stream buffer', session: sid, bytes, entries: buffered.length };
      const listeners = this.sessionListeners.get(sid)?.size ?? 0;
      yield { source: 'stream listeners', session: sid, bytes: 0, entries: listeners };
    }
  }

  private clearGrace(): void {
    if (this.graceTimer) clearTimeout(this.graceTimer);
    this.graceTimer = null;
  }

  private setConnected(next: boolean): void {
    // Any definitive verdict settles the pending downgrade, in both directions.
    this.clearGrace();
    if (this.connected === next) return;
    this.connected = next;
    for (const listener of this.connectionListeners) listener(next);
  }
}
