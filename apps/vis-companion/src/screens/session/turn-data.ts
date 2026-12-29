import { cachedTerminalTurn, type GatewayClient, type SettledTurn } from '../../lib/gateway';
import type { TurnEndEvent } from '../../lib/session-stream';
import type { TurnTerminalPayload } from '../../lib/wire.generated';
import type { HeldTurn } from '../../lib/types';
import type { RunningTurn } from './live-turn';

// A transcript row is a PLACEHOLDER while its turn runs. The engine stores it at submit
// with `running`, and the gateway overlay calls the same state `streaming`. Neither has
// the answer, so neither may stand in for the running bubble that the user watches.
const IN_FLIGHT_ROW_STATUSES = new Set(['running', 'streaming', 'queued', 'pending']);

export function isRunningRow(turn: HeldTurn): boolean {
  const status = String(turn.status ?? '');
  return status === 'running' || status === 'streaming';
}

export function isSettledRow(turn: HeldTurn): boolean {
  return !IN_FLIGHT_ROW_STATUSES.has(String(turn.status ?? ''));
}

export function rowId(turn: HeldTurn): string {
  return turn.turn_id;
}

/** Whether the transcript or the live bubble shows this turn: it has left the queue. */
export function turnHasStarted(
  turnId: string,
  turns: readonly HeldTurn[],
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
  turns: readonly HeldTurn[] | null,
  turnId: string,
): HeldTurn | null {
  if (!turnId || !turns?.length) return null;
  const row = turns.find((turn) => rowId(turn) === turnId);
  return row && isSettledRow(row) ? row : null;
}

/** The stored row of this turn, not the copy that stands in for it until it is read. */
export function storedTurnRow(
  turns: readonly HeldTurn[] | null,
  turnId: string,
): HeldTurn | null {
  const row = settledTurnRow(turns, turnId);
  return row && !(row as SettledTurn).provisional ? row : null;
}

/** The status a terminal frame gives the turn that it ends. */
export function terminalStatus(type: TurnEndEvent['type']): 'completed' | 'failed' | 'cancelled' | 'interrupted' {
  if (type === 'turn.failed') return 'failed';
  if (type === 'turn.cancelled') return 'cancelled';
  if (type === 'turn.interrupted') return 'interrupted';
  return 'completed';
}

/** The end of a turn, as its frame or a read of the turn gives it. */
export type TurnEnd = Pick<TurnEndEvent, 'type' | 'turn_id'> &
  Partial<Pick<TurnTerminalPayload, 'position' | 'content' | 'steps' | 'error'>>;

/**
 * The row of a finished turn until the stored row is read. The terminal frame is the end
 * of the turn; that claim needs no transcript read.
 */
export function provisionalTurnRow(
  turn: RunningTurn | null,
  held: HeldTurn | undefined,
  terminal: TurnEnd,
): SettledTurn | null {
  const tid = terminal.turn_id;
  const own = turn?.id === tid ? turn : null;
  if (!own && !held) return null;
  const attachments = own?.attachments?.length
    ? own.attachments
    : own?.imagePreviews;
  return {
    ...held,
    turn_id: tid,
    position: terminal.position ?? own?.position ?? held?.position,
    created_at: own?.createdAt ?? held?.created_at ?? own?.startedAt,
    request: own?.request || held?.request || '',
    request_kind: own?.requestKind ?? held?.request_kind,
    council: own?.council ?? held?.council,
    status: terminalStatus(terminal.type),
    content: terminal.content ?? held?.content ?? [],
    attachments: (held?.attachments?.length ? held.attachments : attachments) as HeldTurn['attachments'],
    steps: held?.steps ?? [],
    revisions: terminal.steps ?? held?.revisions ?? [],
    provisional: true,
  };
}

/** Put `row` in place of the row of its turn, or after the last row. */
export function upsertTurn(turns: HeldTurn[], row: HeldTurn): HeldTurn[] {
  const index = turns.findIndex((turn) => turn.turn_id === row.turn_id);
  return index < 0 ? [...turns, row] : turns.map((turn, at) => at === index ? row : turn);
}

export function seedRunningTurn(client: GatewayClient, sid: string): RunningTurn | null {
  const turn = client.cachedRunningTurn<RunningTurn>(sid)?.turn;
  if (!turn) return null;
  if (turn.id && (cachedTerminalTurn(client.base, sid, turn.id) || settledTurnRow(client.cachedTranscript(sid), turn.id))) return null;
  return turn;
}
