/**
 * The head of the running turn: its request, its clock and what it does now. Its steps
 * are in the transcript store of the session.
 */
import { progressFromEvent, type TurnProgress } from '../../lib/turn-progress';
import { eventString } from '../../lib/session-stream';
import type { AttachTranscript, MessageAuthor, RequestKind, TurnCouncil } from '../../lib/wire.generated';
import type {
  GatewayAttachment,
  SseEvent,
  HeldAttachment,
  HeldRevision,
  HeldStep,
  HeldTurn,
} from '../../lib/types';

export interface RunningTurn {
  id?: string;
  position?: number;
  /** Canonical wall-clock timestamp, distinct from the device's elapsed clock. */
  createdAt?: number;
  request: string;
  author?: MessageAuthor;
  requestKind?: RequestKind;
  council?: TurnCouncil;
  /** The gateway cut the start, and the whole request was not read yet. */
  isStartCut?: true;
  progress?: TurnProgress;
  startedAt: number;
  cancelling?: boolean;
  status: 'running';
  /** Bytes sent by this device; the running-turn wire carries descriptors only. */
  attachments?: GatewayAttachment[];
  /** Paint chips while the separate read gets stored IDs and bytes. */
  imagePreviews?: HeldAttachment[];
  /** Percent of the attachment bytes uploaded, until the gateway accepts the turn. */
  upload?: { percent: number };
  /** A gateway restart continued this turn. Set until its first progress frame. */
  resumed?: boolean;
}

/** A progress that a running block already explains. */
const BLOCK_PROGRESS = new Set([
  'code', 'running-block', 'tool', 'tool-call', 'bash-run', 'bash-bg', 'slash',
]);

function imagePreviews(rows: unknown): HeldAttachment[] | undefined {
  return Array.isArray(rows)
    ? (rows as HeldAttachment[]).filter((row) => typeof row?.filename === 'string' &&
        typeof row.media_type === 'string' && row.media_type.startsWith('image/'))
    : undefined;
}

export function reduceLiveTurn(turn: RunningTurn | null, event: SseEvent): RunningTurn | null {
  if (event.type === 'turn.started') {
    const id = eventString(event, 'turn_id');
    // The bubble that we paint, if this frame names it. It has the image bytes that
    // `turn.started` never has, and our clock.
    const own = turn && (!turn.id || turn.id === id) ? turn : null;
    return {
      id,
      position: typeof event.position === 'number' ? event.position : own?.position,
      createdAt: typeof event.created_at === 'number' ? event.created_at : own?.createdAt,
      request: eventString(event, 'request'),
      author: event.author ?? own?.author,
      requestKind: event.request_kind,
      council: event.council,
      resumed: event.resumed === true || undefined,
      progress: own?.id === id ? own.progress : undefined,
      // `started_at` is the clock of the gateway host. The elapsed time is measured on
      // this device, so an own bubble keeps its clock.
      startedAt: own
        ? own.startedAt
        : typeof event.started_at === 'number'
          ? event.started_at
          : Date.now(),
      status: 'running',
      attachments: own?.attachments,
      imagePreviews: imagePreviews(event.attachments) ?? own?.imagePreviews,
    };
  }
  if (!turn || (turn.id && event.turn_id && event.turn_id !== turn.id)) return turn;
  // The gateway allocates the durable row after `turn.started`. Later frames carry its
  // identity and do not reset the clock of the device.
  if (turn.id && event.turn_id === turn.id) {
    const position = typeof event.position === 'number' ? event.position : turn.position;
    const createdAt = typeof event.created_at === 'number' ? event.created_at : turn.createdAt;
    if ((event.type === 'turn.progress') && (position !== turn.position || createdAt !== turn.createdAt)) {
      turn = { ...turn, position, createdAt };
    }
  }
  switch (event.type) {
    case 'turn.progress':
      return { ...turn, resumed: undefined, progress: progressFromEvent(event) };
    case 'step.updated':
    case 'step.text':
      return turn.progress ? { ...turn, progress: undefined } : turn;
    case 'block.updated': {
      const block = event.block as { status?: string; scope?: string } | undefined;
      if (block?.status !== 'running') {
        return turn.progress ? { ...turn, progress: undefined } : turn;
      }
      if (turn.progress && BLOCK_PROGRESS.has(turn.progress.kind)) return turn;
      const step = String(event.step_id ?? '');
      return {
        ...turn,
        progress: {
          kind: 'code',
          iteration: Number(step.slice(step.lastIndexOf(':') + 1)) || undefined,
          operation: block.scope,
        },
      };
    }
    default:
      return turn;
  }
}

/** The bubble of the turn that `session.attached` reports. `held` is the painted bubble. */
export function attachedLiveTurn(
  held: RunningTurn | null,
  attached: AttachTranscript,
  serverTimeMs: number | undefined,
): RunningTurn {
  const start = attached.start;
  const own = held && (!held.id || held.id === attached.turn_id) ? held : null;
  // A cut start never replaces the whole request that this bubble holds.
  const isCut = attached.is_start_truncated === true;
  const known = isCut && own?.id && !own.isStartCut ? own : null;
  // The gateway samples its clock, so a clock difference never changes the elapsed time.
  const elapsed = typeof start.started_at === 'number' && typeof serverTimeMs === 'number'
    ? Math.max(0, serverTimeMs - start.started_at)
    : 0;
  return {
    id: attached.turn_id,
    position: start.position ?? own?.position,
    createdAt: start.created_at ?? own?.createdAt,
    request: known?.request ?? start.display_request ?? start.request ?? own?.request ?? '',
    author: start.author ?? own?.author,
    requestKind: known?.requestKind ?? start.request_kind ?? own?.requestKind,
    council: known?.council ?? start.council ?? own?.council,
    isStartCut: (isCut && !known) || undefined,
    resumed: start.resumed === true && !attached.progress ? true : undefined,
    progress: attached.progress
      ? progressFromEvent({ ...attached.progress, type: 'turn.progress' } as SseEvent)
      : undefined,
    startedAt: own?.startedAt ?? Date.now() - elapsed,
    cancelling: own?.cancelling,
    status: 'running',
    attachments: own?.attachments,
    imagePreviews: known?.imagePreviews ?? imagePreviews(start.attachments) ?? own?.imagePreviews,
  };
}

/** The bubble with the whole request of its turn, in place of a cut start. */
export function withWholeRequest(turn: RunningTurn, row: Pick<HeldTurn, 'request' | 'request_kind' | 'council' | 'author'>): RunningTurn {
  return {
    ...turn,
    request: row.request ?? turn.request,
    author: row.author ?? turn.author,
    requestKind: row.request_kind ?? turn.requestKind,
    council: row.council ?? turn.council,
    isStartCut: undefined,
  };
}

/** The transcript shape of the running turn, for the message that paints it. */
export function liveTranscriptTurn(
  turn: RunningTurn,
  steps: readonly HeldStep[],
): HeldTurn {
  return {
    turn_id: turn.id ?? 'live',
    position: turn.position,
    created_at: turn.createdAt ?? turn.startedAt,
    request: turn.request,
    author: turn.author,
    request_kind: turn.requestKind,
    council: turn.council,
    status: turn.status,
    steps: steps as HeldStep[],
    revisions: steps.map(({ id, position, revision, status }): HeldRevision =>
      ({ id, position, revision, status })),
    content: [],
  };
}
