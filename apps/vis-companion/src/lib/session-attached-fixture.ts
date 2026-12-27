import type { SessionAttached } from './types';

export function attached(sid: string, fields: Partial<SessionAttached> = {}): SessionAttached {
  return { type: 'session.attached', session_id: sid, attach_id: 1, epoch: 'epoch-1', seq: 0,
    reset: true, server_time_ms: 0, is_live: !!fields.turn, turn: null, ...fields };
}
