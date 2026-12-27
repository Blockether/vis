// Wire shapes served by the vis gateway (see `contract/schema/`). Only the fields the
// companion reads are typed; unknown fields are preserved but ignored.

import type {
  MessageAuthor,
  ProviderAccount,
  ProviderAuth,
  ProviderReport,
  RequestKind,
  SessionAttached as WireSessionAttached,
  SessionSlashes,
  SessionUsage,
  Settings,
  Step,
  StepBlock,
  StepRevision,
  StepStatus,
  TranscriptTurn,
  Turn,
  TurnAttachment,
  TurnCouncil,
  TurnProgressPayload,
  TurnQueuedPayload,
  VoiceJob,
} from './wire.generated';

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
export type SessionUsageTotals = NonNullable<SessionUsage['usage']> & {
  health?: SessionHealthData;
  /** Provider cache reads over all logical input: the cost-facing denominator. */
  cache_read_share_percent?: number;
  /** Reused prefix reads over reusable prior input: the architecture-facing denominator. */
  reusable_prefix_coverage_percent?: number;
  provider?: string;
  model?: string;
};

export type SlashCommand = SessionSlashes['commands'][number];

// One ranked file row from GET /v1/sessions/:sid/suggest?kind=file — the same
// rows the TUI `@` picker renders (relative path + size/age/git-status meta).
export interface FileSuggestion {
  name: string;
  size: string;
  age: string;
  status: string;
}

/** One section of the settings catalog. */
export type SettingGroup = Settings['groups'][number];

/** The project extensions of the context session. Only Machine settings receive them. */
export type SettingsProjectExtensions = NonNullable<Settings['project_extensions']>;

// ── Router: providers, models, OAuth ────────────────────────────────
// Wire keys are snake_case strings and boolean flags are `is_<foo>` — these
// mirror the gateway EDN (`:is-authenticated`) mechanically. Never rename a
// field on the way in.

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
  /**
   * The live auth evidence, classified by the gateway so that every client shows the
   * same. Only an older gateway sends the fields that this type adds.
   */
  status?: ProviderAccount['status'] & {
    /** Where the credential came from: `auth-file`, `config`, `env-var`, … */
    source?: string;
    account_type?: string;
    /** Milliseconds until the credential expires. */
    expires_in_ms?: number;
    /** A live check that failed for a moment. The credential stays usable. */
    warning?: string;
  };
  limits?: ProviderReport;
  /**
   * The accounts of this provider in router order, primary first. The gateway router
   * picks among them; a client never does. A gateway without accounts omits it.
   */
  accounts?: ProviderAccount[];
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
 * A live provider sign-in that the gateway holds open. `kind` decides the UX:
 * `device` shows `user_code` + `verification_uri` and finishes by polling. A
 * device flow with neither is a provider's own sign-in on the gateway: its polls
 * return the lines that sign-in prints as `instructions`;
 * `pkce` opens `url` and polls for browser completion (manual URL fallback);
 * `api-key` shows `instructions` and needs the key typed in.
 * PKCE, device polling capabilities and provider tokens stay on the gateway; a typed API key is sent there directly.
 */
export type AuthFlow = Extract<ProviderAuth, { flow_id: string }> & {
  /** Client side: the account this sign-in is for; absent for the primary path. */
  account?: string;
  /** Client side: the label of that account, for the notes. */
  account_label?: string;
};

/** One sign-in of a model provider or of an MCP server. */
export type SignInFlow = Pick<AuthFlow, 'flow_id' | 'kind'> &
  Partial<Omit<AuthFlow, 'provider_id' | 'account' | 'account_label'>>;

/** What a provider sign-in answers after its start. */
export type AuthVerdict = Extract<ProviderAuth, { status: string }>;

/** App-local appearance choice: `auto`, or the id of one shipped palette (`themes.generated.ts`). */
export type ThemePref = string;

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

export interface VoiceTranscript {
  speechDetected?: boolean;
  text: string;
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
 * Where a transcription IS. `uploading` is the CLIENT's own phase (bytes still in
 * flight); everything else is the gateway's job reporting on itself.
 */
export type VoicePhase = 'uploading' | NonNullable<VoiceJob['phase']>;

/** One progress tick handed to a caller of `transcribeVoice`. */
export interface VoiceProgress {
  phase: VoicePhase;
  /** 0..100 within THIS phase. */
  progress: number;
  engine?: string;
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
  /** Verified author on `turn.started`. */
  author?: MessageAuthor;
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

/** The `session.attached` frame. The hub reads its missed events as any other event. */
export type SessionAttached = SseEvent & Omit<WireSessionAttached, 'missed'> & { missed?: SseEvent[] };
