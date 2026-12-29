import type {
  ActivityProjection,
  AttachmentPreview,
  CapabilityPush,
  Device,
  GatewayStatus,
  IterationAttachment,
  ProjectOverview,
  ProviderLimitRow,
  ProviderReport,
  RouterModel,
  RouterProvider,
  Session,
  SessionAgent,
  Space,
  ViewInputView,
} from './lib/wire.generated';
import { humanInputRequestFromWire } from './lib/human-input';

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
    space_ids: [],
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

export function spaceRow(fields: Partial<Space> = {}): Space {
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

/** One quota of a limits report. Without an id, the label names it. */
export function limitRow(fields: Partial<ProviderLimitRow> = {}): ProviderLimitRow {
  const { label = 'Limit' } = fields;
  return {
    id: label,
    label,
    scope: 'account',
    kind: 'requests',
    precision: 'exact',
    source: 'provider-api',
    is_unlimited: false,
    ...fields,
  };
}

/** The limits report of a provider with the quotas and the note of `dynamic`. */
export function providerReport(
  dynamic: Partial<ProviderReport['dynamic']> = {},
  fields: Partial<Omit<ProviderReport, 'dynamic'>> = {},
): ProviderReport {
  return { provider_id: 'p1', status: 'ok', fetched_at: 0, static: {}, ...fields, dynamic: { limits: [], ...dynamic } };
}

/** One provider of the fleet, signed out and without models. */
export function routerProvider(fields: Partial<RouterProvider> = {}): RouterProvider {
  const { id = 'p1' } = fields;
  return {
    id,
    label: id,
    is_managed: false,
    auth_kind: 'oauth',
    base_url: null,
    models: [],
    model_details: [],
    is_default: false,
    default_model: null,
    is_fallback: false,
    fallback_model: null,
    reasoning_level: null,
    reasoning_effort: null,
    status: { is_authenticated: false, auth_state: 'unverified' },
    limits: providerReport({}, { provider_id: id }),
    ...fields,
  };
}

/** The options of one text model without a reasoning effort. */
export function routerModel(fields: Partial<RouterModel> = {}): RouterModel {
  return {
    name: 'm1',
    is_reasoning_effort_configurable: false,
    reasoning_effort_options: [],
    verbosity_style: null,
    thinking_display_style: null,
    modalities: { input: ['text'], output: ['text'] },
    ...fields,
  };
}

/** What a machine can wake. Without fields, it has no credentials and no relay. */
export function pushStatus({ apns, fcm, relay, web_push, ...rest }: {
  apns?: Partial<CapabilityPush['apns']>;
  fcm?: Partial<CapabilityPush['fcm']>;
  relay?: Partial<CapabilityPush['relay']>;
  web_push?: Partial<CapabilityPush['web_push']>;
} & Partial<Omit<CapabilityPush, 'apns' | 'fcm' | 'relay' | 'web_push'>> = {}): CapabilityPush {
  return {
    is_available: false,
    provider: 'relay',
    environment: 'production',
    topic: null,
    missing: [],
    devices: 1,
    ...rest,
    apns: { is_available: false, environment: 'production', topic: null, missing: [], key_source: 'file', ...apns },
    fcm: { is_available: false, project_id: null, source: null, missing: [], ...fcm },
    web_push: {
      is_available: false, application_server_key: null, subject: 'mailto:vis@example.com', source: null, missing: [],
      ...web_push,
    },
    relay: { is_available: false, url: null, source: 'none', is_insecure: false, ...relay },
  };
}

/** A device that a machine can wake. */
export function deviceRow(fields: Partial<Device> = {}): Device {
  return {
    token_preview: 'aaaa…aaaa',
    is_relayed: false,
    relay_url: null,
    platform: 'ios',
    environment: 'production',
    client: 'vis-companion',
    client_version: null,
    label: null,
    bundle_id: null,
    registered_at: 0,
    last_seen: 0,
    ...fields,
  };
}

/** The state of a gateway that runs. */
export function gatewayStatus(fields: Partial<GatewayStatus> = {}): GatewayStatus {
  return {
    status: 'running',
    id: 'gateway',
    protocol: { build: null, min_client: 26, min_gateway: 26, protocol: 26, version: 'dev', dev: true },
    pid: 1,
    host: '127.0.0.1',
    port: 7890,
    db: null,
    require_token: false,
    managed: false,
    clients: 0,
    client_leases: 0,
    sse_clients: 0,
    client_registrations_total: 0,
    client_releases_total: 0,
    client_replacements_total: 0,
    client_leases_reaped_total: 0,
    keep_awake: 'inactive',
    running_turns: 0,
    speech_models: { models: [], bytes: 0, limit_bytes: 0 },
    ...fields,
  };
}

/** An Activity from a JSON fixture of the contract, whose words TypeScript reads as plain strings. */
export const activityFrom = (json: unknown) => structuredClone(json) as ActivityProjection;

/** A question as the sheet reads it. A test names only the fields and the nodes that it is about. */
export function inputRequest({ nodes, ...fields }: Partial<Omit<ViewInputView, 'nodes'>> & { nodes: object[] }) {
  return humanInputRequestFromWire({
    id: 'r', title: 'T', submit_label: 'Submit', cancel_label: 'Cancel', is_cancellable: true, timeout_ms: 0,
    created_at: 0, ...fields, nodes: nodes as ViewInputView['nodes'],
  });
}
