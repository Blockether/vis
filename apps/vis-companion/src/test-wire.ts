import type {
  AttachmentPreview,
  IterationAttachment,
  ProjectOverview,
  Session,
  SessionAgent,
  SessionGroup,
} from './lib/wire.generated';

/**
 * Whole wire rows for tests. The gateway sends every required field, so a test names only
 * the fields that it is about.
 */
export function sessionRow(fields: Partial<Session> = {}): Session {
  const id = fields.id ?? 's1';
  return {
    id,
    channel: 'companion',
    agent_name: 'Vis',
    title: null,
    goal: null,
    model: null,
    created_at: 0,
    project_id: null,
    project_name: null,
    project_position: 0,
    group_ids: [],
    favorite_rank: null,
    archived_at: null,
    origin: null,
    status: 'idle',
    live: false,
    is_awaiting_input: false,
    awaiting_input_count: 0,
    current_turn_id: null,
    turn_count: 0,
    answer_count: 0,
    was_interrupted: false,
    was_failed: false,
    team: { active: 0, total: 0 },
    agent: sessionAgent({ session_id: id, leader_id: id }),
    server_time_ms: 0,
    ...fields,
  };
}

export function sessionAgent(fields: Partial<SessionAgent> = {}): SessionAgent {
  return { role: 'leader', session_id: 's1', leader_id: 's1', interactive: true, ...fields };
}

export function sessionGroup(fields: Partial<SessionGroup> = {}): SessionGroup {
  return {
    id: 'g1',
    owner_id: 'local',
    name: 'Space',
    color: 'slate',
    active_at: 0,
    session_count: 0,
    created_at: 0,
    archived_at: null,
    ...fields,
  };
}

type ProjectTally = ProjectOverview['projects'][number];

export function projectTally(fields: Partial<ProjectTally> = {}): ProjectTally {
  return {
    root: '/Users/dev/project',
    project_id: 'p1',
    name: 'project',
    session_count: 0,
    live_count: 0,
    awaiting_count: 0,
    unread_count: 0,
    stopped_count: 0,
    last_activity_ms: 0,
    ...fields,
  };
}

/** A file of a step: its place in the model call `iteration_id` names it. */
export function iterationAttachment(fields: Partial<IterationAttachment> = {}): IterationAttachment {
  const { iteration_id = 'i1', index = 0 } = fields;
  return {
    index,
    attachment_id: `${iteration_id}-${index}`,
    iteration_id,
    tool_call_id: null,
    kind: 'file',
    media_type: 'application/octet-stream',
    filename: null,
    version: 1,
    audience: 'user',
    size: 0,
    ...fields,
  };
}

export function attachmentPreview(fields: Partial<AttachmentPreview> = {}): AttachmentPreview {
  return { filename: 'image.png', media_type: 'image/png', size: 1024, size_label: '1.0KB', ...fields };
}
