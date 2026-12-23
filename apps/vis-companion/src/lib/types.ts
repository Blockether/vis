// Wire shapes served by the vis gateway (see `contract/schema/`). Only the fields the
// companion reads are typed; unknown fields are preserved but ignored.

import type { AttachTranscript, ProtocolInfo, RequestKind, Step, StepBlock, StepRevision, StepStatus, TranscriptTurn, Turn, TurnAttachment, TurnCouncil, TurnProgressPayload, TurnQueuedPayload } from './wire.generated';
import type gatewayAnswers from '../../../../contract/fixtures/gateway-answers.json';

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

export type SettingsScope = 'global' | 'project' | 'session';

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
 * A file of a turn as the app holds it. The gateway leaves out the bytes of a large one and
 * tells its `size`: read them with `GatewayClient.fetchAttachmentBytes`. A file that the
 * composer adds has only the fields that it knows.
 */
export interface HeldAttachment extends Partial<TurnAttachment> {
  filename: string | null;
  media_type: string;
  /** Send this recording to the model, not only its words. */
  native_input?: boolean;
}

/** A file with its bytes, ready to send or to show. */
export interface GatewayAttachment extends HeldAttachment {
  filename: string;
  base64: string;
}

/**
 * A WINDOW over the Spaces of a machine: `limit` groups starting at `offset`.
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
 * WHICH VIEW of a list a read asks for, in the one vocabulary every list route of the
 * gateway reads (`server/archived-views`): the active items, both, or the archive alone —
 * which is what a reveal asks for. Absent is `'exclude'`, so a caller that never heard of
 * the archive reads the active list.
 */
export type ArchiveView = 'exclude' | 'include' | 'only';

type AttachmentCapabilityFixture = typeof gatewayAnswers.answers['GET /v1/capabilities']['features']['attachments'];
type AttachmentMediaSubsets = 'video_media_types' | 'audio_media_types';
type AttachmentCapabilities = Omit<AttachmentCapabilityFixture, AttachmentMediaSubsets> &
  Partial<Pick<AttachmentCapabilityFixture, AttachmentMediaSubsets>>;

export interface GatewayCapabilities {
  version: number;
  protocol?: ProtocolInfo;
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

/**
 * The gateway sends all but `unknown`. The store shows `unknown` for open work of a turn that the
 * gateway does not run, until a read brings its end.
 */
export type HeldStatus = StepStatus | 'unknown';

/** A tool call of a step as the store holds it. */
export interface HeldBlock extends Omit<StepBlock, 'status'> {
  status: HeldStatus;
}

/** A step of a turn as the store holds it. */
export interface HeldStep extends Omit<Step, 'status' | 'blocks'> {
  status: HeldStatus;
  blocks: HeldBlock[];
}

/** The revision of a step as the store holds it. */
export interface HeldRevision extends Omit<StepRevision, 'status'> {
  status: HeldStatus;
}

/**
 * A turn of the transcript as the app holds it: a row of a read, or the running turn that
 * the live events build. Only a read has every field.
 */
export interface HeldTurn extends Partial<Omit<TranscriptTurn, 'steps' | 'revisions' | 'status' | 'attachments'>> {
  turn_id: string;
  status?: TranscriptTurn['status'] | Turn['status'] | 'unknown';
  attachments?: HeldAttachment[];
  /** The held steps by position. A window can omit earlier steps. */
  steps: HeldStep[];
  revisions: HeldRevision[];
}

/** One image on a queued message — chip metadata only, never pixel bytes. */
export interface QueuedAttachment {
  filename: string;
  mediaType: string;
  sizeLabel: string;
}

/** A message enqueued behind the running turn, mirrored from the gateway. */
export interface QueuedTurn {
  turnId: string;
  /** Raw request text, exactly as authored — what an edit starts from. */
  request: string;
  /** What the row PAINTS: image paths already collapsed to `🖼 name.png`. */
  preview: string;
  attachments: QueuedAttachment[];
  /** The gateway's delivery mode; a cached row from before the field means `turn_end`. */
  deliver?: TurnQueuedPayload['deliver'];
  /** A stand-in shown while the gateway has not named the row; it takes no actions. */
  sending?: boolean;
  /** The turn the gateway named for a stand-in, before its row arrives. */
  boundId?: string;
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
  extension_wait?: NonNullable<TurnProgressPayload['extension_wait']>;
  transcription?: NonNullable<TurnProgressPayload['transcription']>;
  type: string;
  request_kind?: RequestKind;
  council?: TurnCouncil;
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
  turn: AttachTranscript | null;
}
