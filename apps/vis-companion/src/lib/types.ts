// Wire shapes served by the vis gateway (see `contract/schema/`). Only the fields the
// companion reads are typed; unknown fields are preserved but ignored.

// Type-only, so it is erased at compile time and the `activity` -> `types`
// import stays the one real edge between these two modules.
import type { GOAL_ACTORS, GOAL_REASONS } from './gateway-vocabulary.generated';
import type gatewayAnswers from '../../../../contract/fixtures/gateway-answers.json';
import type { ActivityProjection } from './activity';
import type { LiveViewOwner } from './live-view';

export interface GatewayConn {
  /** Base URL, e.g. http://100.64.0.10:7890 (LAN, Tailscale, or cloudflared). */
  url: string;
  /** Bearer token; required for any non-loopback / --require-token gateway. */
  token?: string;
  /**
   * Label of this machine on this device. Pairing sets it to the host of the
   * address; a person can type another one. Only a typed label wins over `name`:
   * see `machineLabel` in `lib/fleet.ts`.
   */
  label?: string;
  /**
   * Machine name that the gateway reports (`machine_name` of `/healthz`). Its
   * operator sets it with the `machine_name` setting or `VIS_MACHINE_NAME`.
   * Absent when the gateway has no name.
   */
  name?: string;
  /**
   * Stable, opaque gateway instance id reported by `/healthz`. Captured on
   * connect and used to build clean shareable links (`#/s/<sid>?gw=<id>`)
   * instead of embedding the full gateway URL. Never a secret.
   */
  id?: string;
  /**
   * Every other URL the SAME gateway answers on — from the pairing `alt=` /
   * `hosts` list and, later, from what the gateway advertises in
   * `/v1/capabilities`. Persisted: this is how the app can move itself to the
   * Tailscale address after being paired on the LAN, and how it fails over
   * when the current address stops answering. See `lib/endpoints.ts` for the
   * durability order.
   */
  alts?: string[];
  /**
   * The user picked this address by hand in gateway settings. Freezes the
   * automatic upgrade to a more durable address — an explicit choice outranks
   * the ranking.
   */
  pinned?: boolean;
}

export interface GoalTransition {
  changed_at: number;
  status: SessionGoal['status'];
  actor: typeof GOAL_ACTORS[number];
  reason: typeof GOAL_REASONS[number];
  turn_id?: string;
}

export interface SessionGoal {
  history?: readonly GoalTransition[];
  id: string;
  objective: string;
  status: 'active' | 'paused' | 'blocked' | 'budget_limited' | 'complete' | 'cancelled' | 'cleared';
  iteration_budget: number | null;
  iterations_used: number;
  tokens_used: number;
  time_used_ms: number;
  revision: number;
  version: number;
  created_at: number;
  updated_at: number;
}

export interface Subagent {
  session_id: string;
  parent_id: string;
  leader_id: string;
  team_id: string;
  /** The leader turns in which the agent worked, oldest first: the turn that started it, then the turn of each follow-up ping. */
  turn_ids?: string[];
  task: string;
  /** A label from the agents contract, such as `research`. It sets no limit. */
  role?: string;
  /** The task id under its parent, such as `a2`. Absent for a child from before task ids. */
  id?: string;
  /** waiting and blocked tasks did not start: a task in `after` did not complete yet, or never will. */
  status: 'waiting' | 'queued' | 'running' | 'completed' | 'failed' | 'cancelled' | 'budget_limited' | 'blocked';
  /** The task ids that must complete before this task starts. */
  after?: string[];
  iteration_budget: number;
  iterations_used: number;
  provider?: string | null;
  model?: string | null;
  pending_input?: boolean;
  /** How many unanswered requests it is parked on — 0 or absent when none. */
  pending_input_count?: number;
  /** The open question that it asks its parent, while it waits for the answer. */
  question?: string;
  /** The Council entry of the open question. It grows with time, so it orders questions. */
  question_entry_id?: number;
  /** An open request for more iterations. The parent answers it with extend or deny. */
  budget_request?: { iterations?: number; reason?: string };
  /** An open request for file access. The parent answers it with grant or deny. */
  files_request?: { files?: AgentFiles; reason?: string };
  /** The latest Activity line of a queued or running agent, such as `Patched ~/src/a.rs`. */
  activity?: string;
  /** The newest progress note of a queued or running agent, as its leader reads it. */
  note?: string;
  usage?: SessionUsage | null;
  /** A one-line label from `council.run`, 1-60 characters. Without it, people see `#N`. */
  title?: string;
  /** The one-line result of the finished task. */
  result?: string;
  /** The verdict of a finished verify task. */
  outcome?: 'passed' | 'failed';
  /** Epoch ms of the spawn. */
  created_at?: number;
  /** Epoch ms of the start of the current task after a resume, or null. */
  resumed_at?: number | null;
  /** Epoch ms when the current task ended. */
  finished_at?: number;
  /** The earlier tasks, oldest first. A follow-up ping adds the task that ended before it. */
  runs?: AgentRun[];
  /** The time in ms of the tasks that ended. The store adds a task when it ends. */
  worked_ms?: number;
  /** Epoch ms of the first model iteration of the task that runs now. Absent while the agent does not work. */
  busy_started_at?: number;
  /** worked_ms plus the running task, read when the gateway sent the row. A live clock ticks from busy_started_at instead. */
  elapsed_ms?: number;
}

/**
 * The stored time of one team: the agents that worked in one leader turn. The store joins their
 * work and the gateway gives the result, so a client never joins the times of the agent rows.
 */
export interface TeamClock {
  /** The leader turn of the team. */
  turn_id: string;
  /** The time in ms of the work that ended. */
  worked_ms: number;
  /** Epoch ms when the work that runs now started. Absent while no agent of the team works. */
  busy_started_at?: number;
  /** worked_ms plus the running work, read when the gateway sent the clock. A live clock ticks from busy_started_at instead. */
  elapsed_ms?: number;
}

/** One earlier task of an agent, from the agents contract. */
export interface AgentRun {
  start: number;
  end: number;
  status: 'completed' | 'failed' | 'cancelled' | 'budget_limited';
  outcome?: 'passed' | 'failed';
}

/** A subagent file grant: paths or globs. Deny wins over read_only, read_only over write. */
export interface AgentFiles {
  write?: string[];
  read_only?: string[];
  deny?: string[];
}

/** The team summary of a leader session (`$defs.session_team` in the gateway schema). */
export interface SessionTeam {
  active: number;
  total: number;
}

/**
 * The cached version-control state of a session (`$defs.session_vc`): the answer of
 * `GET /v1/sessions/:sid/vc` and the payload of `session.vc`. It never waits for Git.
 * `kind` is `none` without version control. The facts are absent until the first read.
 */
export interface SessionVc {
  kind: string;
  repo?: string;
  branch?: string;
  modified?: number;
  created?: number;
  deleted?: number;
  is_upstream?: boolean;
  ahead?: number;
  behind?: number;
  computed_at: number | null;
  stale: boolean;
  computing: boolean;
}

/** The stored session root only: no Git facts. Read them from `GET /v1/sessions/:sid/vc`. */
interface SessionResumeLocation {
  cursor: number;
  root: string | null;
}

/** The creation receipt. Read the session route for liveness and other state. */
export interface SessionCreated {
  resume?: SessionResumeLocation;
  id: string;
  runtime_id?: string;
  channel: string;
  title: string | null;
  goal: SessionGoal | null;
  external_id: string | null;
  group_id: string | null;
  origin: { kind: 'extension'; extension: string; session_id?: string } | null;
}

export interface Session {
  resume?: SessionResumeLocation & {
    queued_turns: SubmittedTurn[];
    queue_paused: QueuePausedInfo | null;
    running_client_id: string | null;
  };
  id: string;
  runtime_id?: string;
  title?: string;
  /** Gateway-resolved agent identity for this session. */
  agent_name?: string;
  channel?: string;
  /** Explicit objective; null means this session has no goal. */
  goal?: SessionGoal | null;
  /** The leader's team: children that are queued or running now, and all children. */
  team?: SessionTeam | null;
  agent?: { role: 'leader' | 'subagent'; parent_id?: string; leader_id: string };
  /** The session state's ROOT model — a bare name, no provider, not the pin. */
  model?: string;
  /**
   * The session's pinned provider+model, straight off the list row. Absent means
   * "runs on the router default"; carrying it here is what lets a client name the
   * model without a separate read for each session.
   */
  model_pref?: ModelPref | null;
  project_id?: string | null;
  project_name?: string | null;
  project_position?: number | null;
  /**
   * The GROUP the human filed this session under, INSIDE that project — null or
   * absent while it is ungrouped. Only the id rides here: the group aggregate owns
   * its name and its colour, so a rename or a recolour lands on every row at once.
   */
  group_id?: string | null;
  /**
   * The human's STAR, owned by the GATEWAY: the order this session was starred in,
   * or null when it is not starred. A RANK — compare it, never show it — and the
   * ONE place the mark lives, so no two clients of a machine can disagree about it.
   */
  favorite_rank?: number | null;
  /**
   * When the human PUT THIS SESSION AWAY, stamped by the gateway, or null while it is
   * still in the lists. The gateway owns the decision: an archived session leaves every
   * list this machine answers and takes no new work, and no device keeps its own copy.
   */
  archived_at?: number | null;
  status?: 'idle' | 'running' | 'suspended' | string;
  /** The gateway's canonical liveness verdict; never infer it from paint status. */
  live: boolean;
  current_turn_id: string | null;
  /**
   * The run is PARKED on a human-input request nobody has answered yet — the
   * gateway's machine-wide fact, so a session blocked inside another process
   * still says so here. `live` stays true while it waits: the turn holds, and
   * nothing will move it but an answer.
   */
  is_awaiting_input?: boolean;
  /**
   * HOW MANY of those requests are open. One badge for two parked requests is
   * what made answering the first one look like it changed nothing: the flag
   * above stayed true, so the row kept saying INPUT NEEDED with nothing telling
   * the reader a second question was still waiting behind it.
   */
  awaiting_input_count?: number;
  /**
   * The newest turn was cancelled, or a gateway died mid-answer and swept it.
   * The gateway reads this from its store, not the registry-only `status`, which
   * can say "idle" after a restart. A later turn clears the verdict.
   */
  was_interrupted?: boolean;
  /** The newest turn failed (including a local runtime failure), rather than finishing. */
  was_failed?: boolean;
  /** In-flight facts and same-response gateway clock for clock-safe attachment. */
  running_request?: string;
  running_request_kind?: RequestKind;
  running_council?: CouncilRequest;
  running_started_at?: number;
  running_position?: number;
  running_created_at?: number;
  server_time_ms: number;
  turn_count: number;
  /** Settled answers addressed to the human; Council never advances this count. */
  answer_count?: number;
  /**
   * The gateway's own reading mark for this owner: whether answers have landed
   * since this session was last read, and how many. Every surface of the machine
   * paints the same badge from these two fields.
   */
  is_unread?: boolean;
  unread_answers?: number;
  created_at?: string;
  modified_at?: string;
  /** The session root. The gateway omits it when the session has none. */
  root?: string | null;
  [k: string]: unknown;
}

/**
 * One FOLDER on a machine's own disk, straight off `GET /v1/fs`. Directories only:
 * a session runs IN a folder, so a file is never an answer to "which project".
 */
export interface BrowseEntry {
  name: string;
  path: string;
  /** Visible children — enough to tell a full project from an empty shell. `null` while pending. */
  entry_count: number | null;
  /** It is a git working tree, so it is a project and not a place that holds them. */
  is_repo: boolean;
  /** The checked-out branch, when it has one. */
  branch?: string | null;
  /** `pending`: the folder did not answer in time, as while macOS waits for a person to allow access. */
  access?: 'pending';
}

/** One directory of a machine's filesystem, as the browse sheet reads it. */
export interface BrowseListing {
  path: string;
  /** `null` at the filesystem root — the crumb trail simply stops. */
  parent: string | null;
  /** That machine's home, so the trail can show `~` instead of `/Users/someone`. */
  home: string;
  /** The listing was capped; what is shown is a prefix of what is there. */
  is_truncated: boolean;
  entries: BrowseEntry[];
}

/**
 * `GET /v1/sessions/:sid/alert` — the two lines a system notification shows, worded by the
 * gateway. The gateway push service words every alert, whether it is pushed to a phone or raised
 * locally by the desktop app (`lib/desktop-notify.ts`), so a banner reads the same anywhere.
 */
export interface SessionAlert {
  /** The session's own name, or `Action needed — <what was asked>` when a run is parked. */
  title: string;
  /** What vis said, flattened out of markdown and clipped, or the request's own description. */
  body: string;
}

/** One persisted request enriched by gateway session metrics. Clients format only:
 * they never sum breakdown rows, derive budget pressure, percentages or deltas.
 * Missing optional facts remain unknown; derived fields are supplied by /usage.
 */
export interface SessionHealthData {
  last_request_tokens: number;
  budget_tokens?: number;
  reminder_tokens?: number;
  model_input_limit?: number;
  call: number;
  turn?: number;
  iteration?: number;
  measured_at?: number;
  /** The projection moved after this measurement: it awaits the next measured call. */
  stale?: boolean;
  /** Projected input after the last fold. An estimate, never a measurement. */
  projected_input_tokens?: number;
  /** Measured input of the call before the fold this measurement followed. */
  before_fold_input_tokens?: number;
  counted_projection?: 'prepared-request' | 'logical-request';
  budget_state:
    | 'budget-unreported'
    | 'within-budget'
    | 'fold-reminder'
    | 'over-budget'
    | 'input-limit';
  budget_used_percent?: number;
  budget_used_ratio?: number;
  budget_remaining_tokens?: number;
  budget_overage_tokens?: number;
  root_count?: number;
  estimated_root_count?: number;
  breakdown?: { label: string; tokens: number; path?: string }[];
  roots?: {
    path: string;
    guidance?:
      | { status: 'available'; path: string; tokens: number }
      | { status: 'missing' | 'error' };
  }[];
}

/**
 * GET /v1/sessions/:sid/usage — the whole-life rollup for one session. Fetched
 * on demand only and deliberately absent from the session list; the gateway
 * memoizes each decoded iteration's tool-call tally.
 */
export interface SessionUsage {
  health?: SessionHealthData;
  turn_count?: number;
  iteration_count?: number;
  tool_call_count?: number;
  /** Tool calls that ended with an error, a timeout or an unsuccessful result. */
  tool_failure_count?: number;
  fold_count?: number;
  input_tokens?: number;
  input_regular_tokens?: number;
  input_cache_write_tokens?: number;
  input_cache_read_tokens?: number;
  output_tokens?: number;
  output_reasoning_tokens?: number;
  /** Provider cache reads over all logical input: the cost-facing denominator. */
  cache_read_share_percent?: number;
  /** Prior same-route input the previous request could still have left in the cache. */
  prompt_cache_reusable_tokens?: number;
  /** Provider cache reads capped to that reusable prior input. */
  prompt_cache_reused_tokens?: number;
  /** Reused prefix reads over reusable prior input: the architecture-facing denominator. */
  reusable_prefix_coverage_percent?: number;
  reusable_prefix_estimated?: boolean;
  /** How many of the session's LLM calls carried a reuse denominator — the sample behind it. */
  prompt_cache_sample_count?: number;
  /** Reuse denominators derived from rewritten or changed fixed prefixes. */
  prompt_cache_estimated_sample_count?: number;
  /** Calls whose earlier context had been rewritten: a fold or a replaced history. */
  prompt_cache_rebuild_count?: number;
  /** Calls whose prefix survived but had aged out of the provider cache. */
  prompt_cache_expired_count?: number;
  /** The session's own cost, without its child sessions. */
  cost_usd?: number;
  /** The session's own cost plus the costs of its subagents and extension sessions. */
  total_cost_usd?: number;
  /** Every subagent below the session, at any depth. Absent without subagents. */
  subagents?: SubagentUsage;
  /** Every extension child session below this session, at any depth. */
  extensions?: ExtensionUsage;
  duration_ms?: number;
  first_turn_at?: number;
  last_turn_at?: number;
  provider?: string;
  model?: string;
}

/** Summed usage of every subagent below one session, read in one gateway query. */
export interface SubagentUsage {
  agent_count?: number;
  active_count?: number;
  iteration_count?: number;
  input_tokens?: number;
  output_tokens?: number;
  cost_usd?: number;
}

export interface ExtensionUsage {
  session_count: number;
  iteration_count: number;
  input_tokens: number;
  output_tokens: number;
  cost_usd: number;
}

export interface SlashCommand {
  name: string;
  doc: string;
  /** Set by the gateway when the command belongs in the prompt history, such as `/goal`. */
  saveable?: boolean;
}

// One ranked file row from GET /v1/sessions/:sid/suggest?kind=file — the same
// rows the TUI `@` picker renders (relative path + size/age/git-status meta).
export interface FileSuggestion {
  name: string;
  size: string;
  age: string;
  status: string;
}

// The preview of one file from GET /v1/sessions/:sid/fs/file. Its `kind`
// says what it holds: a window of text around the pressed line, a picture, a
// recording or a video that streams from the gateway, or a binary file that has no
// preview. The gateway decides the kind from the file's
// first bytes, not from its name, and bounds each answer.
interface SessionFileBase {
  path: string;
  size_bytes: number;
}

export interface FileWindow extends SessionFileBase {
  kind: 'text';
  /** The file line the window stands at, 1-based. */
  line: number;
  /** The file line `lines[0]` is, 1-based. */
  first_line: number;
  lines: string[];
  /** Lines of the file lie outside the window. */
  is_truncated: boolean;
}

export interface FilePicture extends SessionFileBase {
  kind: 'image';
  media_type: string;
  /** The picture's bytes, base64. */
  data: string;
}

/** A recording or a video. The player streams it from `content_url`, with seek (#449). */
export interface FileMedia extends SessionFileBase {
  kind: 'media';
  /** `audio/...` or `video/...`. */
  media_type: string;
  /**
   * The stream path, relative to the gateway origin. It holds a signed ticket, because a
   * media element cannot send the bearer header.
   */
  content_url: string;
  /** When the ticket in `content_url` stops working, epoch ms. */
  expires_at: number;
}

export interface FileWithoutPreview extends SessionFileBase {
  kind: 'binary';
}

export type SessionFile = FileWindow | FilePicture | FileMedia | FileWithoutPreview;

/** An app of the gateway host that can open a file, from GET /v1/sessions/:sid/fs/openers. */
export interface FileOpener {
  id: string;
  label: string;
}

export interface Project {
  id: string;
  name: string;
  color?: string;
  archived?: boolean;
  [k: string]: unknown;
}

export type SettingValue = string | boolean | number | SettingValue[] | { [key: string]: SettingValue | null };
export type ToggleType = 'boolean' | 'enum' | 'string' | 'number' | 'array' | 'object';
export type SettingEditor =
  | 'switch'
  | 'select'
  | 'text'
  | 'multiline'
  | 'number'
  | 'paths'
  | 'filesystem'
  | 'network'
  | 'list'
  | 'tools'
  | 'secret'
  | 'presets'
  | 'models';

/** One slot or one built-in preset of a presets row. */
export type PresetsEntry = { id: string; label: string; description?: string };

/** The static data of a presets row: its slots, the presets that Vis includes, and limits. */
export type PresetsOptions = {
  slots: PresetsEntry[];
  /** These cannot change. Their ids are also valid slot values. */
  builtin: PresetsEntry[];
  /** Whether `POST /v1/settings/:id/preview` can preview one slot value. */
  is_previewable?: boolean;
  max_custom?: number;
};

/** A preset of the person: one value for each slot id. */
export type CustomPreset = { name: string; slots: { [slot: string]: string } };

/** The value of a presets row. `active` is a built-in id or a custom name. */
export type PresetsValue = { active: string; custom: CustomPreset[] };

/** The answer of `POST /v1/settings/:id/preview`. */
export type SettingPreviewResult = { is_played: boolean };

export type SettingsScope = 'global' | 'project' | 'group' | 'session';

export interface SettingsTarget {
  scope: SettingsScope;
  target_id?: string;
  label?: string;
}

/** The more specific scope that decides a setting for the requested session, and its value there. */
export interface SettingOverride {
  scope: SettingsScope;
  enabled?: boolean;
  value?: SettingValue;
}

/** The closest wider scope that decides an inherited setting. The row is read-only here. */
export interface SettingDecidedIn {
  scope: SettingsScope;
  target_id?: string;
  label?: string;
}

export interface Toggle {
  id: string;
  label: string;
  type: ToggleType;
  description?: string;
  enabled?: boolean;
  is_experimental?: boolean;
  /** Absent on a `secret` row: the gateway never sends a secret value. */
  value?: SettingValue;
  /** Only on a `secret` row: whether a value is saved, never the value. */
  is_set?: boolean;
  choices?: string[];
  choice_labels?: Record<string, string>;
  inheritance?: 'override' | 'restrict';
  max_length?: number;
  /** A string row that accepts a blank value. A blank value removes the saved value. */
  is_optional?: boolean;
  multiline?: boolean;
  scopes?: SettingsScope[];
  scope?: SettingsScope;
  source?: SettingsScope | 'default';
  is_override?: boolean;
  /** The wider scope whose value applies when this target removes its own. */
  inherited_source?: SettingsScope | 'default';
  /** When a change takes effect: `$defs.setting.properties.applies` in gateway.json. */
  applies?: 'immediate' | 'next_call' | 'next_turn' | 'reload' | 'restart';
  /** Present only when the request named a session whose own scopes decide this row. */
  overridden_by?: SettingOverride;
  /** Present only when a wider scope decides this inherited row. */
  decided_in?: SettingDecidedIn;
  /** Present only when no client can change this row. The gateway's words say why. */
  lock_reason?: string;
  editor?: SettingEditor;
  /** Static data for the editor. A `presets` row carries its slots and built-in presets. */
  editor_options?: PresetsOptions;
  /** Values that the editor offers for completion, such as the tool names of a tools row. */
  suggestions?: string[];
  schema?: string;
  /** Id of the setting that this row belongs under. */
  parent?: string;
  /** Settings that belong under this row, in display order. They can have children too. */
  children?: Toggle[];
  /** Present after a write when the extension's change hook or its storage write failed.
   *  The message says when the value is not saved. */
  change_error?: string;
}

/** Where an extension section comes from, and whether its last load worked. */
export interface SettingsExtension {
  name: string;
  origin: 'built_in' | 'global' | 'project';
  /** Project-relative or home-relative file path; built-in extensions have none. */
  path?: string;
  /** `stale`: the last reload failed and the previously loaded version still runs. */
  status: 'loaded' | 'stale' | 'failed';
  error?: string;
  access_review?: { id: string; count: number };
}

export interface ToggleGroup {
  id: string;
  title: string;
  /** Present on extension sections; older gateways omit it. */
  extension?: SettingsExtension;
  toggles: Toggle[];
}

/** One extension scope that a reload scanned: its directories and the extensions it loaded. */
export interface ExtensionReloadScope {
  scope: 'global' | 'project';
  dirs: string[];
  loaded: number;
  failed: number;
  extensions: string[];
}

/** Counts from one explicit extension reload, with each scanned scope. */
export interface ExtensionReload {
  loaded: number;
  failed: number;
  scopes: ExtensionReloadScope[];
  /** The id of the `extensions.reloaded` event for this reload. */
  reload_id: string;
}

export interface SettingsResponse {
  groups: ToggleGroup[];
  scope?: SettingsScope;
  target_id?: string;
  label?: string;
  revision: string;
  /** Project extensions of the context session; only Machine settings receive them. */
  project_extensions?: SettingsProjectExtensions;
}

export interface SettingsProjectExtensions {
  target_id: string;
  label?: string;
  count: number;
  names: string[];
}

/** How a gateway reaches an MCP server. `sse` is the older HTTP+SSE transport. */
export type McpTransport = 'stdio' | 'streamable_http' | 'sse';

/** Sanitized MCP inventory served by one gateway. Secret values never travel here. */
export interface McpServer {
  favicon?: string;
  favicon_pending?: boolean;
  name: string;
  transport: McpTransport;
  enabled: boolean;
  is_connected: boolean;
  /** Live gateway verdict; older gateways may omit it. */
  status?: 'connected' | 'connecting' | 'unhealthy' | 'disabled' | 'killed' | 'disconnected';
  source?: SettingsScope;
  is_override?: boolean;
  /** False when the server comes from a hand-written config tier: listed, but this API never rewrites it. */
  is_managed: boolean;
  tools: number;
  /** True while the server is force-stopped at runtime. Config is untouched; `start` releases it. */
  is_killed: boolean;
  /** HTTP servers only: whether the gateway already holds a usable OAuth token. */
  is_authorized?: boolean;
  /** HTTP servers only: a connect asked for an OAuth sign-in and no token is on file. */
  needs_auth?: boolean;
  /** Names of the stored request headers and environment variables. Values never travel. */
  header_names?: string[];
  env_names?: string[];
  command?: string;
  /** Non-secret rest of the spec, so a client can render an edit form without losing them. */
  args?: string[];
  cwd?: string;
  url?: string;
  timeout_ms?: number;
}

export interface McpServersResponse {
  servers: McpServer[];
}

/**
 * One headless MCP OAuth flow. PKCE and tokens stay on the gateway; the app
 * receives only the browser state/code and posts the return directly to that gateway.
 */
export interface McpAuthFlow extends Omit<SignInFlow, 'expires_at'> {
  flow_id: string;
  server: string;
  kind: 'pkce';
  url: string;
  redirect_uri?: string;
  expires_at?: number;
  status: 'pending' | 'ok' | 'error';
  error?: string;
}

/** Non-secret view of a server's persisted MCP OAuth tokens. */
export interface McpAuthStatus {
  server: string;
  is_authorized: boolean;
  is_expired: boolean;
  has_refresh_token: boolean;
  expires_at?: number;
  scope?: string;
}

export interface McpServerInput {
  transport: McpTransport;
  enabled?: boolean;
  command?: string;
  args?: string[];
  cwd?: string;
  env?: Record<string, string>;
  url?: string;
  headers?: Record<string, string>;
  timeout_ms?: number;
}

/** Stored env or header names whose values the gateway copies into an edit. */
export interface McpKeep {
  keep_env?: string[];
  keep_headers?: string[];
}

export interface McpTestResult {
  name: string;
  is_connected: boolean;
  /** The server answered with an OAuth Bearer challenge: save it, then sign in. */
  needs_auth?: boolean;
  tools: Array<{ name?: string; description?: string }>;
}

// ── Router: providers, models, OAuth ────────────────────────────────
// Wire keys are snake_case strings and boolean flags are `is_<foo>` — these
// mirror the gateway EDN (`:is-authenticated`) mechanically. Never rename a
// field on the way in.

export type ProviderAuthState = 'verified' | 'rejected' | 'degraded' | 'unverified';

export interface ProviderStatus {
  is_authenticated?: boolean;
  /** Live auth evidence, classified daemon-side so every channel paints the same truth. */
  auth_state: ProviderAuthState;
  detail?: string;
  label?: string;
  /** Where the credential came from: `auth-file`, `config`, `env-var`, … */
  source?: string;
  account_type?: string;
  /** Milliseconds until the daemon's credential expires, when it knows. */
  expires_in_ms?: number;
  /** Definitive credential/config failure. */
  error?: string;
  /** Transient live-check failure; the credential remains usable. */
  warning?: string;
  /** Alibaba plans only: whether an Alibaba Cloud sign-in reads the quota from the console. */
  console?: 'linked' | 'available';
}

/**
 * One quota window out of the daemon's limits REPORT — the provider's own
 * payload and the optional display values set by the gateway.
 */
export interface ProviderLimitRow {
  id?: string;
  label?: string;
  kind?: string;
  used?: number;
  limit?: number;
  remaining?: number;
  is_unlimited?: boolean;
  window?: {
    kind?: string;
    unit?: string;
    size?: number;
    resets_at?: number;
  };
  note?: string;
  presentation?: {
    rank: number;
    label: string;
    value: string;
    summary_text: string;
    is_exhausted: boolean;
    percent_left?: number;
    footer?: { rank: number; text: string; group_label?: string; grouped_text?: string };
  };
}

/** Reset allowance belongs to the authenticated ChatGPT account, not a device. */
export type ProviderResetCredits =
  | { status: 'ok'; account_id: string; available_count: number }
  | { status: 'error' | 'unsupported'; account_id?: string; message?: string };

export type ProviderResetOutcome = 'reset' | 'nothing_to_reset' | 'no_credit' | 'already_redeemed';

/**
 * The gateway's limits report for one provider, exactly as `/v1/router` and
 * `/v1/providers/:id/limits` emit it. Rows live under `dynamic.limits`.
 */
export interface ProviderLimits {
  provider_id?: string;
  status?: 'ok' | 'loading' | 'error' | string;
  fetched_at?: number;
  static?: Record<string, unknown>;
  dynamic?: {
    limits?: ProviderLimitRow[];
    note?: string;
    reset_credits?: ProviderResetCredits;
    quota_mark?: string;
  };
  error?: { message?: string };
}

/** Safe model capabilities supplied by the gateway's Svar-normalized router. */
export interface RouterModelDetails {
  recording_inputs?: ('audio' | 'video')[];
  name: string;
  is_reasoning_effort_configurable: boolean;
  verbosity_style: string | null;
  /** Set only for Claude adaptive thinking; an older gateway omits it. */
  thinking_display_style?: string | null;
  /**
   * Exact reasoning levels, lightest first, for the level list when simplified
   * thinking modes are off. Empty when the model has none; an older gateway omits it.
   */
  reasoning_effort_options?: string[];
  /** What the model reads and writes: text, image, pdf, audio, video. An older gateway omits it. */
  modalities?: { input: string[]; output: string[] };
}

export interface RouterProvider {
  id: string;
  label: string;
  /** The registering extension owns this provider; manual removal is not allowed. */
  is_managed: boolean;
  /** How the gateway signs this provider in. An older gateway omits it. */
  auth_kind?: ProviderPreset['auth_kind'] | 'managed';
  base_url?: string;
  models: string[];
  /** Missing metadata is unknown support, never permission to send a wire field. */
  model_details?: RouterModelDetails[];
  is_default: boolean;
  default_model: string | null;
  /** The FALLBACK tag — always a different provider than the default one. */
  is_fallback: boolean;
  fallback_model: string | null;
  /** The default `reasoning_level` of sessions on this provider; null uses the built-in one. */
  reasoning_level?: string | null;
  /** The default `reasoning_effort` rung of sessions on this provider, for exact levels. */
  reasoning_effort?: string | null;
  status?: ProviderStatus;
  limits?: ProviderLimits;
  /**
   * The accounts of this provider in router order, primary first. The gateway router
   * picks among them; a client never does. A gateway without accounts omits it.
   */
  accounts?: ProviderAccount[];
}

/** One account of a provider (`provider_account` in the contract). */
export interface ProviderAccount {
  /** The Vis account id. */
  account: string;
  /** The name the person gave it; no `/` or `@`. */
  label: string;
  /** The id that the provider reports, for display only. */
  provider_account: string | null;
  is_primary: boolean;
  status: ProviderStatus;
  /** The last limits report of this account, or null when none was read. */
  limits?: ProviderLimits | null;
}

/**
 * One row of the "Add provider" picker: a provider this machine knows how to
 * configure and does NOT carry yet (`GET /v1/provider-presets`).
 *
 * `auth_kind` is the second step the client owes the user right after the add —
 * `oauth` starts a flow, `api-key` collects a key, `none` is a local runtime
 * that needs no credential at all — and `is_local` marks the presets whose
 * `base_url` the USER owns, because LM Studio and Ollama listen wherever that
 * machine put them.
 */
export interface ProviderPreset {
  id: string;
  label: string;
  auth_kind: 'oauth' | 'api-key' | 'none' | 'command';
  is_local: boolean;
  base_url?: string;
  api_style?: string;
  /** The catalog the provider ships with; added verbatim. */
  models: string[];
}

export interface ModelPref {
  provider?: string;
  model?: string;
  /** The pinned account, or absent when the router picks it. */
  account?: string | null;
}

/**
 * A live auth flow the daemon is holding open. `kind` decides the UX:
 * `device` shows `user_code` + `verification_uri` and finishes by polling. A
 * device flow with neither is a provider's own sign-in on the gateway: its polls
 * return the lines that sign-in prints as `instructions`;
 * `pkce` opens `url` and polls for browser completion (manual URL fallback);
 * `api-key` shows `instructions` and needs the key typed in.
 * PKCE, device polling capabilities and provider tokens stay on the gateway; a typed API key is sent there directly.
 */
export interface SignInFlow {
  flow_id: string;
  kind: 'pkce' | 'device' | 'api-key';
  url?: string;
  redirect_uri?: string;
  callback_mode?: 'loopback' | 'manual' | 'app';
  user_code?: string;
  verification_uri?: string;
  interval_ms?: number;
  expires_at?: number;
  instructions?: string[];
  /** More inputs of an `api-key` flow. */
  fields?: AuthField[];
  /** `console`: the Alibaba Cloud sign-in that reads an Alibaba plan quota. */
  purpose?: AuthPurpose;
}

/** What a sign-in is for. Without it, the provider credential. */
export type AuthPurpose = 'console';

/** One more input of an `api-key` flow. `auth/complete` takes it by `id`. */
export interface AuthField {
  id: string;
  label: string;
  secret: boolean;
  optional: boolean;
}

export interface AuthFlow extends SignInFlow {
  provider_id: string;
  /** Client side: the account this sign-in is for; absent for the primary path. */
  account?: string;
  /** Client side: the label of that account, for the notes. */
  account_label?: string;
}

export interface AuthVerdict {
  status: 'ok' | 'pending' | 'error' | 'cancelled' | 'logged-out' | 'confirm-account';
  message?: string;
  /** `confirm-account` only: the account that has the same workspace id, and its label. */
  account?: string;
  label?: string;
  /** Poll only: the lines a provider's own sign-in printed so far, such as a fallback URL. */
  instructions?: string[];
}

/** App-local appearance choice: `auto`, or the id of one shipped palette (`themes.generated.ts`). */
export type ThemePref = string;

type GenerationBackend = 'llama.cpp' | 'mlx';

export interface GenerationCatalog {
  models: { id: string; projector: boolean; backend: GenerationBackend; available: boolean }[];
  backends: {
    id: GenerationBackend;
    available: boolean;
    media: boolean;
    devices: string[];
    reason: string | null;
  }[];
}

export type DecisionResidency = 'cold' | 'loading' | 'ready';

export interface DecisionModel {
  model_ref: string;
  revision: string;
  license?: string;
  license_url?: string;
  notice?: string;
  installed: boolean;
  residency: DecisionResidency;
  variants: { int8: { installed: boolean; residency: DecisionResidency } };
}

export interface DecisionAnswer {
  model: string;
  answers: Record<string, unknown>;
}

export interface VoiceModelState {
  status: 'ready' | 'downloading' | 'failed' | 'absent' | 'unavailable';
  progress?: number;
  /** What the 'downloading' status is actually doing right now. */
  phase?: 'downloading' | 'extracting';
  error?: string;
  /** Which engine answered — a machine can have more than one registered. */
  engine?: string;
  /**
   * THE TERMS A DOWNLOAD WOULD TAKE ON, present only while a model that needs them is not on
   * disk yet. A client shows them and names `is_license_accepted=true` in the call that
   * starts the download; without it the gateway refuses to download.
   */
  licenses?: VoiceModelLicense[];
}

/** One model's terms: its licence, the notice that goes with it, and where it comes from. */
export interface VoiceModelLicense {
  asset: string;
  license: string;
  notice?: string;
  source_url?: string;
}

/**
 * What a direction with NO engine means to the settings screen: the 501
 * `engine-unavailable` refusal's message, plus any `reasons` the gateway attaches to
 * that error. `reasons` is the difference between a machine that never carried a voice
 * engine and one whose engine FAILED to load — the second is something a human can fix,
 * so it is never flattened into "unavailable".
 */
export interface VoiceEngineAbsence {
  error?: string;
  reasons?: string[];
}

/**
 * ONE LINE of a recording's transcript, with the stretch of audio it was heard in.
 *
 * The speech engine already timestamps every token it decodes, so the gateway cuts
 * the transcript into sentence-sized spans and ships them beside the plain text.
 * The player uses them to light the line being spoken and to jump to one; anything
 * that only wants the words keeps reading `transcription`.
 */
export interface TranscriptionSegment {
  /** Seconds from the start of the recording where the line begins. */
  start: number;
  /** Seconds from the start of the recording where it ends. */
  end: number;
  /** The words of that stretch. */
  text: string;
}
export interface GatewayAttachment {
  /** Send this recording to the model rather than storing a file only. */
  native_input?: boolean;
  id?: string;
  source?: string;
  size?: number;
  filename: string;
  media_type: string;
  base64: string;
  /** Exact composer marker associated with these image bytes. */
  reference?: string;
  /**
   * What a RECORDING says, in words — transcribed once by the gateway's own speech
   * engine on the turn that carried it, and stored beside the bytes. Absent for
   * everything that is not audio, and for a memo nothing could read. Native recordings carry audio instead.
   */
  transcription?: string;
  /**
   * WHY there are no words, when there are none: `pending` while the speech engine
   * is still working on it, `unavailable` when this machine could not read the
   * recording at all, `silent` when it read the whole thing and nobody spoke. A row
   * that says nothing and a recording nobody could transcribe must not look alike.
   */
  transcription_status?: string;
  /**
   * The same words CUT INTO TIMED LINES, when the engine could place them in the
   * audio — sentence-sized spans in the order they were spoken. The player lights
   * the line being spoken and seeks to one that is pressed; absent for everything
   * older than timed transcripts, and the row falls back to the plain string.
   */
  transcription_segments?: TranscriptionSegment[];
}

/**
 * An attachment as a transcript row holds it. The row leaves the bytes of a large
 * attachment in the gateway's store and keeps its `size`: read them with
 * `GatewayClient.fetchAttachmentBytes`.
 */
export type TranscriptAttachment = Omit<GatewayAttachment, 'base64'> & {
  base64?: string;
  /** Length in seconds and waveform peaks from 0 to 100 for an audio attachment. */
  duration?: number;
  peaks?: number[];
};

/**
 * ONE artifact a tool call PRODUCED (an `attach`ed image/file), as the
 * gateway's byte-free descriptor. It ships identically on the live
 * `step.updated` frame and on the persisted transcript, so a
 * produced image renders the same live and in history. The bytes are lazy:
 * `GatewayClient.attachmentUrl(...)` for media, `attachmentBlob(...)` for text.
 */
export interface IterationAttachment {
  index: number;
  /** Stable row id used by `attachment://<id>` links in assistant prose. */
  attachment_id?: string;
  iteration_id?: string;
  tool_call_id?: string;
  kind?: string;
  media_type?: string;
  filename?: string;
  /**
   * Which cut of THIS name it is, 1-based. Re-attaching a filename is the next
   * version of that artifact rather than a second artifact, so a gallery groups
   * by `filename` and shows the highest version with the rest behind it.
   */
  version?: number;
  size?: number;
  /**
   * `reference` when the file was larger than the attachment limit (#450). The session
   * database keeps no bytes for it: it stays at `path` on the gateway machine, and a
   * client streams it from there. An attachment that the database keeps has no
   * `storage` key.
   */
  storage?: 'reference';
  /** The absolute path of a `reference` attachment on the gateway machine. */
  path?: string;
  /** {@link GatewayAttachment.transcription} for a PRODUCED recording. */
  transcription?: string;
  /** {@link GatewayAttachment.transcription_status} for a PRODUCED recording. */
  transcription_status?: string;
  /** {@link GatewayAttachment.transcription_segments} for a PRODUCED recording. */
  transcription_segments?: TranscriptionSegment[];
  duration?: number;
  peaks?: number[];
  /** Stable identity of the settled live view this artifact is the record of. */
  view_id?: string;
  /** Trusted producer identity for a settled live-view receipt. */
  owner?: LiveViewOwner;
}

/**
 * The signed address of a stored turn attachment or an iteration `reference`
 * attachment. A media element or download link can open it without the gateway token.
 */
export interface AttachmentLink {
  /**
   * The bytes route of the attachment, relative to the gateway origin. Its signed ticket
   * is the authorization. It answers Range requests; `download=1` makes it a download.
   */
  content_url: string;
  /** When the ticket in `content_url` stops working, epoch ms. */
  expires_at: number;
}

/**
 * One row of `GET /v1/sessions/:sid/artifacts` — the byte-free descriptor of
 * [[IterationAttachment]] plus the 1-based `turn` that produced it, counted
 * from the start of the session. The endpoint answers the WHOLE session, so a
 * gallery no longer depends on how far back the reader has paged.
 */
export interface SessionArtifactRow extends IterationAttachment {
  turn?: number;
}

/**
 * Where a secret came from: `user` stored it here or pasted it, `detected` was taken out
 * of text on its way to the model, `config` comes from configuration, and `extension`
 * was stored by an extension.
 */
export type SecretSource = 'user' | 'detected' | 'config' | 'extension';

/**
 * A secret WITHOUT its value. No route returns a value: the gateway substitutes one
 * only into a tool call, so the app shows the name, the class and where it may go.
 * Mirrors `secret_info` in `contract/schema/gateway.json`.
 */
export interface SecretInfo {
  name: string;
  /** A short kebab-case class, such as `github-pat`. */
  kind: string;
  source: SecretSource;
  /** `session`: only this session; `global`: every session. */
  scope: 'session' | 'global';
  /** The hosts a tool call carrying the value may reach; `null` is any host. */
  hosts: string[] | null;
  /** Unix milliseconds. */
  created_at: number;
}

/**
 * The gateway's version contract, mirrored from
 * `contract/schema/gateway.json`. `protocol` is the wire
 * number it speaks; `min_client` / `min_gateway` are the oldest counterparts it
 * still serves; `version` is the human Vis release.
 */
export interface GatewayProtocol {
  protocol?: number;
  min_client?: number;
  min_gateway?: number;
  version?: string;
  /** A build without a release tag. It serves developer tools such as the prompt audit. */
  dev?: boolean;
}

export interface GatewayHealth {
  status?: string;
  id?: string;
  protocol?: GatewayProtocol;
  /** Name that the operator gave this machine. Absent without a name. */
  machine_name?: string | null;
  /** The gateway serves only a request that has its token. */
  require_token?: boolean;
}

/**
 * ONE row of `GET /v1/projects/overview`: a project this gateway holds, with
 * the counts the gateway itself tallied.
 *
 * The app used to derive these by downloading the fleet and grouping it by
 * working directory, so a header and its numbers only settled once every
 * session window had landed — switching gateways repainted projects, then their
 * counts. `root` is the same key a `root=` session window takes, so a header and
 * its page agree by construction; `name` is "" when nothing named the folder and
 * the client's own label rule applies.
 */
export interface ProjectOverview {
  root: string;
  project_id?: string | null;
  name: string;
  session_count: number;
  live_count: number;
  awaiting_count: number;
  /**
   * Conversations in this project holding an answer the reader has not seen: every one
   * the gateway holds, not only the rows a window happened to download. A snapshot saved
   * before the gateway counted NEW does not carry it.
   */
  unread_count?: number;
  /**
   * The part of `unread_count` whose newest turn stopped without a reply (`was_interrupted`
   * or `was_failed`). A header shows it as STOPPED and only the rest as NEW. A snapshot saved
   * before the gateway counted STOPPED does not carry it.
   */
  stopped_count?: number;
  last_activity_ms: number;
}

/**
 * One GROUP inside a project: the human's own division of a project's sessions,
 * as `GET /v1/session-groups` answers it.
 *
 * `color` is a palette TOKEN out of a closed set the gateway keeps
 * (the session group colors in `contract/schema/gateway.json`), never a hex
 * string: the TUI inks a terminal cell and this app fills a theme colour from the
 * same value. `session_count` is the gateway's own tally for the whole group, not
 * the part of it a page happens to show.
 */
export interface SessionGroup {
  id: string;
  project_id: string | null;
  name: string;
  color: string;
  /** When the group last moved, epoch ms. The gateway lists groups by name. */
  active_at?: number;
  session_count: number;
  created_at?: number;
  /**
   * When the human PUT THIS GROUP AWAY, stamped by the gateway, or null while it is still
   * one of the project's bands. An archived group takes its sessions out of sight with it
   * and stamps none of them (`state/list-sessions-page`).
   */
  archived_at?: number | null;
}

/**
 * A WINDOW over a project's WALL OF BANDS: `limit` groups starting at `offset`.
 *
 * Only the ARCHIVED groups are paged: they keep growing as a human puts groups away. Live
 * groups are never paged, because a group gathers sessions and a band off the page hides
 * them. A session read carrying the same window is answered with the rows filed under
 * the bands that window paints, and no others.
 */
export interface BandWindow {
  limit: number;
  offset: number;
}

/**
 * `GET /v1/session-groups?root=[&limit=&offset=]` — one page of a project's groups, in
 * that manual order.
 *
 * `total` counts the whole wall and `has_more` says whether a band stands past this
 * page, which is what a pager over them prints. `session_total` counts the sessions
 * filed across the WHOLE wall, not the part of it this page paints.
 *
 * A read that asks for no window is answered with every band and a null `limit`.
 */
export interface SessionGroupPage {
  project_id: string | null;
  groups: SessionGroup[];
  total: number;
  session_total: number;
  limit: number | null;
  offset: number;
  has_more: boolean;
}

/**
 * WHICH VIEW of a list a read asks for, in the one vocabulary every list route of the
 * gateway reads (`server/archived-views`): the active items, both, or the archive alone —
 * which is what a reveal asks for. Absent is `'exclude'`, so a caller that never heard of
 * the archive reads the active list.
 */
export type ArchiveView = 'exclude' | 'include' | 'only';

/** `GET /v1/projects/overview` — the projects plus the gateway's own totals. */
export interface GatewayOverview {
  projects: ProjectOverview[];
  project_count: number;
  session_count: number;
  live_count: number;
  awaiting_count: number;
  /** Every conversation on this gateway holding an unseen answer, as each project counts it. */
  unread_count?: number;
  /** The part of `unread_count` whose newest turn stopped, as each project counts it. */
  stopped_count?: number;
  server_time_ms?: number;
}

type AttachmentCapabilityFixture = typeof gatewayAnswers.answers['GET /v1/capabilities']['features']['attachments'];
type AttachmentMediaSubsets = 'video_media_types' | 'audio_media_types';
type AttachmentCapabilities = Omit<AttachmentCapabilityFixture, AttachmentMediaSubsets> &
  Partial<Pick<AttachmentCapabilityFixture, AttachmentMediaSubsets>>;

export interface GatewayCapabilities {
  version: number;
  protocol?: GatewayProtocol;
  /**
   * Every base URL this gateway is reachable at, most durable first (Tailscale
   * before LAN). Lets an already-paired app discover the tailnet address
   * without re-scanning a pairing QR. Absent on older gateways.
   */
  addresses?: string[];
  /** The turn read route accepts the optional SDK owner wait. */
  owner_turn_wait?: boolean;
  /** Session event emitted after the gateway stores new attachment metadata. */
  attachment_update_event?: 'turn.attachment_updated';
  /** The gateway's own verdict on the caller that asked. */
  compatibility?: {
    is_compatible?: boolean;
    reason?: string;
    client?: string;
    client_protocol?: number;
    client_version?: string;
  };
  features: {
    chat: { enabled: boolean };
    pastes?: {
      enabled: boolean;
      transport: 'display_request';
      format: 'vis-paste-v1';
      inline_max_chars: number;
      collapsed_by_default: boolean;
    };
    attachments: AttachmentCapabilities;
    voice: {
      enabled: boolean;
      transport: 'audio/wav';
      transcription: 'gateway-local';
      /** Since the job API: POST answers 202 and progress arrives from the job. */
      is_async?: boolean;
      /** Every phase a job can report, in order. */
      phases?: VoicePhase[];
      /** How a job reports: the gateway PUSHES every step on the job's stream. */
      progress?: 'sse';
      /**
       * The `event:` name every frame on that stream carries (`voice.job`). Told,
       * never guessed: it is what separates a job's progress from a session
       * event, and `VOICE_JOB_EVENT` in `./gateway` is this client's copy.
       */
      progress_event?: string;
      model: VoiceModelState;
      /** Every transcription engine this gateway can use. */
      engines?: VoiceEngine[];
      /** Id of the engine a recording is sent to unless one is named. */
      selected?: string | null;
    };
    /**
     * SPEAKING back, which is a separate extension from listening: a gateway can
     * transcribe and not speak, speak and not transcribe, or neither. `is_enabled` is
     * exactly "this gateway has a synthesis engine". Whether a REPLY is spoken is a
     * conversation MODE the client arms, never a machine-wide setting - the old
     * `speech` feature toggle could not say "for this conversation" and is gone.
     */
    speech?: {
      is_enabled: boolean;
      transport?: 'audio/wav';
      synthesis?: 'gateway-local';
      is_async?: boolean;
      progress?: 'sse';
      progress_event?: string;
      phases?: string[];
      /** Above this many characters a synthesis answers a JOB instead of the audio. */
      inline_max_chars?: number;
      /** The longest line this gateway will speak at all. */
      max_chars?: number;
      model: VoiceModelState;
      engines?: SpeechEngine[];
      selected?: string | null;
    };
    push?: PushStatus;
  };
}

export interface VoiceTranscript {
  speechDetected?: boolean;
  text: string;
}

/** One transcription engine as the gateway advertises it. */
export interface VoiceEngine {
  id: string;
  label?: string;
}

/**
 * ONE voice a speaking engine can use. A cloning engine's voice IS a recording, so
 * `is_imported` marks the ones somebody on that machine brought — and those are the
 * only ones that can be taken back.
 */
export interface SpeechVoice {
  id: string;
  label?: string;
  language?: string;
  is_imported?: boolean;
  is_opt_in?: boolean;
  license?: string;
  notice?: string;
  source_url?: string;
  model?: VoiceModelState;
  /**
   * What the sample endpoint can promise for THIS voice. `is_sample_ready` plays at once;
   * `is_sample_preparable` plays after the machine makes one out of very little (a small pack
   * of samples, or one sentence spoken by a model it already has). The UI has one leading
   * action: a non-ready voice model gets Download there first, then these flags decide whether
   * the ready voice gets Play. Neither flag ever turns Play into a large model download.
   */
  is_sample_ready?: boolean;
  is_sample_preparable?: boolean;
}

/** One synthesis engine as the gateway advertises it. */
export interface SpeechEngine {
  id: string;
  label?: string;
  is_default?: boolean;
  /**
   * This engine can LEARN a voice from a recording. It is a fact about the engine, not
   * about the machine's mood: a screen reads it to decide whether to offer the import at
   * all, rather than offering it and being refused with a 409.
   */
  is_voice_import?: boolean;
  voices?: SpeechVoice[];
}

/**
 * `GET /v1/speech/voices` — the MACHINE's catalogue plus whether more may be added.
 * Machine-level, not session-level: an imported clip is stored on the machine and every
 * session on it speaks with the same voices.
 */
export interface SpeechVoices {
  engine: SpeechEngine;
  voices: SpeechVoice[];
}

/** The speech-engine choices this device made. */
export interface SpeechPrefs {
  /** A machine ASR engine id; `null` follows that machine's selected default. */
  asrEngine: string | null;
  /** A machine TTS engine id; `null` means this device's system TTS engine. */
  ttsEngine: string | null;
  /** A `voiceURI` on the web, an engine voice name on Android; `null` is "the default". */
  deviceVoice: string | null;
  /**
   * A voice id from the chosen MACHINE engine. Stored per device on purpose: an id the
   * machine in front of you does not have speaks in the engine's default rather than
   * silencing the reply.
   */
  gatewayVoice: string | null;
  rate: number;
}

/**
 * A synthesis job, for the lines too long to answer in one round trip. Its phases are
 * the speaking direction's own, so `phase` is whatever the gateway published in
 * `features.speech.phases` rather than a transcription phase.
 */
export interface SpeechJob {
  id: string;
  engine?: string;
  phase: string;
  progress: number;
  is_done: boolean;
  error?: string;
}

/**
 * Where a transcription IS.
 *
 * `uploading` is the CLIENT's own phase (bytes still in flight); everything from
 * `queued` on is the gateway's job reporting on itself.
 */
export type VoicePhase = 'uploading' | 'queued' | 'preparing' | 'transcribing' | 'done' | 'failed';

/** A transcription job, as its own `/voice/jobs/:id/events` stream reports it. */
export interface VoiceJob {
  speech_spans?: { start_ms: number; end_ms: number }[];
  id: string;
  engine?: string;
  phase: VoicePhase;
  progress: number;
  is_done: boolean;
  created_at?: number;
  updated_at?: number;
  text?: string;
  error?: string;
}

/** One progress tick handed to a caller of `transcribeVoice`. */
export interface VoiceProgress {
  phase: VoicePhase;
  /** 0..100 within THIS phase. */
  progress: number;
  engine?: string;
}

export interface GatewayStatus {
  keep_awake?: 'active' | 'inactive' | 'unavailable';
  pid?: number;
  url?: string;
  db?: string;
  clients?: number;
  auth?: string;
  [k: string]: unknown;
}

/**
 * Whether THIS gateway can deliver a native push at all: it needs an APNs key,
 * key id, team id and topic. `missing` names what is absent, so the app can say
 * why instead of just failing to notify.
 */
export interface PushStatus {
  is_available: boolean;
  provider: 'apns' | 'fcm' | 'apns+fcm' | 'relay' | 'web';
  /** APNs view, mirrored at the top level for older gateways. */
  environment?: 'sandbox' | 'production';
  topic?: string | null;
  missing?: string[];
  apns?: {
    is_available: boolean;
    environment?: 'sandbox' | 'production';
    topic?: string | null;
    key_source?: string | null;
    missing?: string[];
  };
  /** Firebase Cloud Messaging — the Android half. */
  fcm?: {
    is_available: boolean;
    project_id?: string | null;
    source?: string | null;
    missing?: string[];
  };
  /** This gateway's generated VAPID identity for browser push. */
  web_push?: {
    is_available: boolean;
    application_server_key?: string | null;
    subject?: string | null;
    source?: string | null;
    missing?: string[];
  };
  /** The native push relay, used only by native builds without local credentials. */
  relay?: {
    is_available: boolean;
    url?: string | null;
    source?: string | null;
    /** Named, but over plain http: configured and unusable, not absent. */
    is_insecure?: boolean;
  };
  devices: number;
}

/** One device registered with the gateway. The raw token never leaves it. */
export interface PushDevice {
  token_preview: string;
  platform?: string;
  environment?: 'sandbox' | 'production';
  client?: string;
  client_version?: string;
  label?: string;
  bundle_id?: string;
  /** Set when this device is woken through a relay, which is not a secret. */
  relay_url?: string;
  is_relayed?: boolean;
  registered_at?: number;
  last_seen?: number;
}

/**
 * Body of `POST /v1/devices`. Exactly one of `token` (this gateway pushes with
 * its own credentials) or `grant` (it pushes through the relay) is required.
 */
export interface PushDeviceInput {
  token?: string;
  grant?: string;
  /** The relay that sealed `grant`; it is the only one that can open it. */
  relay_url?: string;
  platform?: string;
  environment?: 'sandbox' | 'production';
  client?: string;
  client_version?: string;
  label?: string;
  bundle_id?: string;
}

export type JsonValue =
  | string
  | number
  | boolean
  | null
  | JsonValue[]
  | { [key: string]: JsonValue };

export interface ContentBlock {
  id: string;
  type:
    | 'prose'
    | 'speech'
    | 'conversation'
    | 'visual'
    | 'silence'
    | 'code'
    | 'tool'
    | 'reasoning'
    | 'error'
    | 'attachment'
    | 'notice';
  phase?: 'progress' | 'answer';
  reason?: 'user_requested';
  markdown?: string;
  text?: string;
  language?: string;
  tool?: string;
  status?: 'pending' | 'running' | 'completed' | 'failed' | 'cancelled' | number;
  input?: JsonValue;
  output?: JsonValue;
  error?: JsonValue;
  code?: string;
  message?: string;
  retryable?: boolean;
  kind?: string;
  title?: string;
  explanation?: string;
  next_step?: string;
  request_id?: string;
  provider?: string;
  attempts?: JsonValue[];
  body?: string;
  visibility?: 'private' | 'visible';
  attachment_id?: string;
  name?: string;
  media_type?: string;
  [key: string]: unknown;
}

/**
 * A queued message the gateway delivered into the running turn at the start of a
 * step (`→`). The engine recorded it as a user message of that step.
 */
export interface DeliveredUserInput {
  queued_turn_id?: string;
  /** Raw request text, exactly as authored. */
  request: string;
  /** Paste-collapsed text to paint instead of `request`, when the two differ. */
  display_request?: string;
  /** Byte-free image chips, `{filename, media_type, size_label}` wire rows. */
  attachment_previews?: Array<Record<string, unknown>>;
  [key: string]: unknown;
}

/**
 * The run of a step, from the gateway (`contract/fixtures/trace-runs.json`). Adjacent
 * steps with the same `head` are one run. `error` is set on a run of kind `error`.
 */
export interface TraceRun {
  head: number;
  kind: 'steps' | 'error';
  error?: Record<string, JsonValue>;
}

/**
 * The gateway sends all but `unknown`. The store shows `unknown` for open work of a turn that the
 * gateway does not run, until a read brings its end.
 */
export type StepStatus = 'running' | 'done' | 'failed' | 'cancelled' | 'interrupted' | 'unknown';

/** One tool call of a step, whole (`step_block` in `contract/schema/gateway.json`). */
export interface TranscriptBlock {
  id: string;
  index: number;
  /** The gateway sets it. `running` is the only open state. */
  status: StepStatus;
  code?: string | null;
  /** Source formatted for display by the runtime. */
  display_code?: string;
  /** A source block of the session runtime. */
  block_kind?: 'code';
  /** Language label for display and highlighting. */
  display_language?: string;
  scope?: string;
  /** Absent in a closed block that never ran. Wall clock in epoch ms when the block started; with `duration_ms` it places the block in time. */
  started_at?: number;
  /** The op of the block, such as `grep`. A code block does not need one. */
  op?: string;
  render_segments?: JsonValue[];
  result_kind?: string;
  result_detail?: Record<string, JsonValue>;
  tag?: string;
  tool_call_id?: string;
  llm_model?: string;
  silent?: boolean;
  stdout?: string;
  error?: string;
  duration_ms?: number;
  activity?: ActivityProjection;
}

/** One step of a turn, whole (`step` in `contract/schema/gateway.json`, docs/TRANSCRIPT.md). */
export interface TranscriptStep {
  /** `<turn id>:<position>`. */
  id: string;
  position: number;
  revision: number;
  status: StepStatus;
  started_at?: number;
  duration_ms?: number;
  thinking?: string;
  assistant_prose?: string;
  presentation_content?: ContentBlock[];
  /** Queued messages the human sent with `→`; they landed at the start of this step. */
  user_input?: DeliveredUserInput[];
  /** Artifacts that the tool calls of this step produced (bytes fetched lazily). */
  attachments?: IterationAttachment[];
  error?: JsonValue;
  llm_model?: string;
  blocks: TranscriptBlock[];
  /** The gateway's run of this step. A step without it is a run of its own. */
  run?: TraceRun;
}

/** The revision of one step, without its data. */
export interface StepRevision {
  id: string;
  position: number;
  revision: number;
  status: StepStatus;
}

/** `GET /v1/sessions/:sid/turns/:tid/steps`: whole steps by position, and every revision. */
export interface TurnSteps {
  turn_id: string;
  revisions: StepRevision[];
  steps: TranscriptStep[];
}

export type RequestKind = 'user' | 'council';

export interface CouncilRequestEntry {
  entry_id: number;
  thread_id: number;
  content: string;
  title?: string | null;
  author_session_id?: string;
  /** The current title of the author's session, when it has one. */
  author_title?: string;
  source?: string;
  reply_required?: boolean;
  note?: string;
}

/** Durable Council entries linked to the turn; never inferred from request text. */
export interface CouncilRequest extends CouncilRequestEntry {
  /** All entries in arrival order when the turn took more than one. */
  entries?: readonly CouncilRequestEntry[];
}

/**
 * One turn of a session, named by the words that opened it, as the gateway lists
 * them for a fork or an outline: oldest first. `answer` is the start of the turn's
 * answer as Markdown, cut with `…`. It is absent when the turn has no prose answer.
 * `status` is the wire status that the transcript gives the same turn. `is_forked` marks
 * a turn that a fork settled: its status is `cancelled`, but nobody cancelled it.
 */
export interface ForkPoint {
  turn_id: string;
  request?: string;
  request_kind?: RequestKind;
  council?: CouncilRequest;
  answer?: string;
  status?: string;
  is_forked?: boolean;
  created_at?: number;
}

export interface TranscriptTurn {
  turn_id: string;
  position?: number;
  request?: string;
  /** Paste-collapsed text to paint instead of `request`, when the two differ. */
  display_request?: string;
  request_kind?: RequestKind;
  council?: CouncilRequest;
  status?: string;
  prior_outcome?: string;
  content?: ContentBlock[];
  attachments?: TranscriptAttachment[];
  /** The held steps by position. A window can omit earlier steps. */
  steps: TranscriptStep[];
  /** Every step of the turn, also those that `steps` omits. */
  revisions: StepRevision[];
  /** The subagents that this turn started, in the row shape of the session detail agents. Absent without subagents. */
  agents?: Subagent[];
  /** The stored clock of the team of this turn. Absent without subagents. */
  team_clock?: TeamClock;
  model?: string;
  provider?: string;
  created_at?: number;
  completed_at?: number;
  duration_ms?: number;
  iteration_count?: number;
  input_tokens?: number;
  input_regular_tokens?: number;
  input_cache_write_tokens?: number;
  input_cache_read_tokens?: number;
  output_tokens?: number;
  output_reasoning_tokens?: number;
  total_cost?: number;
  tokens?: {
    input?: number;
    input_regular?: number;
    cache_created?: number;
    cached?: number;
    output?: number;
    reasoning?: number;
  };
  tokens_per_second?: number;
  meta_summary?: string;
  meta_fallback_note?: string;
  llm_selected?: { provider?: string; model?: string };
  llm_actual?: { provider?: string; model?: string };
  is_llm_fallback?: boolean;
  llm_routing_trace?: Array<Record<string, JsonValue>>;
  cost?:
    | number
    | {
        total_cost?: number;
        model?: string;
        provider?: string;
        [key: string]: unknown;
      };
  [key: string]: unknown;
}

/** A saved app draft that a turn adds (`comments` of the turn request). */
export interface TurnComment {
  view_id: string;
  node_id: string;
  thread_id: string;
  /** The marker of the comment in the turn text, when the text holds it. */
  reference?: string;
}

export interface SubmittedTurn {
  turn_id: string;
  request?: string;
  status?: string;
  started_at?: number;
  /** Set when the gateway enqueued the turn; orders the queue tray. */
  queued_at?: number;
  [key: string]: unknown;
}

/** One image on a queued message — chip metadata only, never pixel bytes. */
export interface QueuedAttachment {
  filename: string;
  mediaType: string;
  sizeLabel: string;
}

/**
 * When the gateway delivers a queued message: as its own turn after the running turn
 * ends (`turn_end`, the default), or into the running turn at its next step
 * (`next_iteration`, after `→`).
 */
export type QueuedTurnDeliver = 'turn_end' | 'next_iteration';

/** A message enqueued behind the running turn, mirrored from the gateway. */
export interface QueuedTurn {
  turnId: string;
  /** Raw request text, exactly as authored — what an edit starts from. */
  request: string;
  /** What the row PAINTS: image paths already collapsed to `🖼 name.png`. */
  preview: string;
  attachments: QueuedAttachment[];
  /** The gateway's delivery mode; a cached row from before the field means `turn_end`. */
  deliver?: QueuedTurnDeliver;
  /** A stand-in shown while the gateway has not named the row; it takes no actions. */
  sending?: boolean;
  /** The turn the gateway named for a stand-in, before its row arrives. */
  boundId?: string;
}

/** The gateway paused distinct queued requests after a turn failed. */
export interface QueuePausedInfo {
  reason: string;
  held: number;
}

export interface ExtensionWait {
  stage: 'waiting' | 'preparing';
  started_at: number;
  package?: string;
}

/** The recording a turn waits on (`attachment-transcription` progress). */
export interface RecordingTranscription {
  recording: number;
  recordings: number;
  percent?: number;
}

export interface SseEvent {
  event_type?: string;
  /** Live close only. Names a late record committed before this frame's sequence. */
  record_turn_id?: string | null;
  /** `turn.attachment_updated` only: the row and its new data. */
  attachment_id?: string;
  change?: 'measures' | 'words';
  reason?: string;
  /** `turn.queued.moved` only: queued turn IDs in their new order. */
  queue?: string[];
  extension_wait?: ExtensionWait;
  transcription?: RecordingTranscription;
  type: string;
  request_kind?: RequestKind;
  council?: CouncilRequest;
  sid?: string;
  session_id?: string;
  seq?: number;
  /** Gateway epoch sampled when this event was emitted. */
  ts?: number;
  current_turn_id?: string | null;
  is_live?: boolean;
  /** `session.status` only: the run is PARKED on an unanswered human-input request. */
  is_awaiting_input?: boolean;
  /** `session.status` only: HOW MANY requests are open, so a badge can count down. */
  awaiting_input_count?: number;
  [k: string]: unknown;
}

/** The running turn at attach (`attach_transcript`). */
export interface AttachedTurn {
  turn_id: string;
  /** The gateway cut `start` to fit the snapshot. Absent when it is whole. */
  is_start_truncated?: true;
  /** The payload of `turn.started`. */
  start: {
    turn_id: string;
    position?: number;
    created_at?: number;
    request?: string | null;
    display_request?: string | null;
    request_kind?: RequestKind;
    council?: CouncilRequest | null;
    started_at?: number;
    is_queued?: boolean;
    resumed?: boolean;
    idempotency_key?: string;
    attachments?: Array<Record<string, unknown>>;
  };
  steps: StepRevision[];
  /** Absent when no step is open or when it does not fit; then the client reads it. */
  open_step?: TranscriptStep;
  /** The payload of the last `turn.progress`. */
  progress?: Record<string, unknown>;
}

export interface SessionAttached extends SseEvent {
  type: 'session.attached';
  session_id: string;
  attach_id: number;
  epoch: string;
  seq: number;
  reset: boolean;
  server_time_ms?: number;
  is_live: boolean;
  missed?: SseEvent[];
  turn: AttachedTurn | null;
}
