import type { EventOf, SseEventType } from './lib/types';
import type { EventPayloads } from './lib/wire.generated';
import type { InputViewEvent, LiveViewEvent } from './lib/view';
import type { ViewInputView, ViewLiveView } from './lib/wire.generated';

/** The events of a View have no plain form: a test gives them whole. */
type PlainType = Exclude<SseEventType, 'view.open' | 'view.close' | 'view.patch'>;

const turn = { turn_id: 't1' };
const ended = { ...turn, status: 'completed' } as const;
const text = { ...turn, step_id: 't1:1', base_revision: 1, revision: 2 };
const task: EventPayloads['task.started'] = {
  task: {
    id: 'p1', session_id: 's1', kind: 'tool', name: 'p1', state: 'running', origin: {},
    started_at: 0, view_ids: [], detached: true,
  },
};

const PLAIN: { [T in PlainType]?: EventPayloads[T] } = {
  'block.updated': { ...text, block: { id: 'b1', index: 0, status: 'running' } },
  'event.elided': { event_type: 'step.updated', reason: 'frame_size' },
  'extensions.reloaded': { reload_id: 'r1' },
  notification: { text: 'Notice', level: 'info', scope: 'session' },
  'provider.limits_changed': { provider_id: 'p1' },
  'queue.paused': { reason: 'turn_failed', held: 1 },
  'queue.resumed': { is_auto: false },
  'session.agent_name_updated': { agent_name: null },
  'session.attached': {
    session_id: 's1', attach_id: 1, epoch: 'epoch-1', seq: 0, reset: true, is_live: false, server_time_ms: 0, turn: null,
  },
  'session.created': {},
  'session.deleted': {},
  'session.detail': {
    session_id: 's1', attach_id: 1, goal: null, tasks: [], tasks_seq: 0, agents: [], team_clocks: [],
  },
  'session.goal_updated': { goal: null },
  'session.model_updated': { provider: null, model: null },
  'session.prompt_suggested': { ...turn, text: '' },
  'session.status': { is_live: false, is_awaiting_input: false, awaiting_input_count: 0, current_turn_id: null },
  'session.team_updated': { team: { active: 0, total: 0 }, agents: [] },
  'session.title_updated': { title: '' },
  'settings.changed': { target: { scope: 'global' } },
  'step.text': { ...text, field: 'assistant_prose', offset: 0, text: '' },
  'step.updated': { ...turn, step: { id: 't1:1', position: 1, revision: 1, status: 'running', blocks: [] } },
  'stream.ready': { stream_id: 'stream-1', epoch: 'epoch-1', max_sessions: 32, server_time_ms: 0 },
  'task.ended': task,
  'task.started': task,
  'task.updated': task,
  'turn.attachment_updated': { ...turn, attachment_id: 'a1', change: 'words' },
  'turn.cancelled': { ...ended, status: 'cancelled' },
  'turn.completed': ended,
  'turn.failed': { ...ended, status: 'failed' },
  'turn.interrupted': { ...ended, status: 'interrupted' },
  'turn.progress': { ...turn, progress: 'thinking' },
  'turn.queued': { ...turn, request: '', deliver: 'turn_end' },
  'turn.queued.deleted': turn,
  'turn.queued.drained': turn,
  'turn.queued.moved': { ...turn, queue: [] },
  'turn.queued.sent': { ...turn, into_turn_id: 't0' },
  'turn.queued.updated': { ...turn, request: '', deliver: 'turn_end' },
  'turn.started': turn,
};

/**
 * One whole frame of the event stream. The gateway sends every required field, so a test
 * names only the fields that it is about.
 */
export function sseEvent<T extends PlainType>(type: T, fields: Partial<EventOf<T>> = {}): EventOf<T> {
  return Object.assign({}, PLAIN[type], fields, { type }) as EventOf<T>;
}

/** The open of an app or of an Activity. A test can leave out what it does not read. */
export function viewOpened(view: { id: string; [key: string]: unknown }, fields: { session_id?: string; seq?: number } = {}): LiveViewEvent {
  return { type: 'view.open', kind: 'live', view_id: view.id, view: view as unknown as ViewLiveView, ...fields };
}

/** The open of a question. */
export function inputOpened(view: { id: string; [key: string]: unknown }, session_id = 's1'): InputViewEvent {
  return { type: 'view.open', kind: 'input', session_id, view_id: view.id, view: view as unknown as ViewInputView };
}

/** The close of an app or of an Activity. */
export function viewClosed(
  view_id: string, fields: Partial<Extract<LiveViewEvent, { type: 'view.close' }>> = {},
): Extract<LiveViewEvent, { type: 'view.close' }> {
  return {
    type: 'view.close', kind: 'live', view_id,
    result: { view_id, is_completed: true, reason: 'completed', is_from_human: false }, ...fields,
  };
}
