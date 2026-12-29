// Wire shapes served by the vis gateway (see `contract/schema/`). Only the fields the
// companion reads are typed; unknown fields are preserved but ignored.

import type {
  BlockUpdatedPayload,
  EventElidedPayload,
  ExtensionsReloadedPayload,
  NotificationPayload,
  ProviderAuth,
  ProviderLimitsChangedPayload,
  QueuePausedPayload,
  QueueResumedPayload,
  SecretsStoredPayload,
  SessionAgentNameUpdatedPayload,
  SessionAttachedPayload,
  SessionCreatedPayload,
  SessionDetailPayload,
  SessionGoalUpdatedPayload,
  SessionModelUpdatedPayload,
  SessionPromptSuggestedPayload,
  SessionSlashes,
  SessionStatusPayload,
  SessionTitleUpdatedPayload,
  Settings,
  SettingsChangedPayload,
  SpeechCommittedPayload,
  SpeechInvalidatedPayload,
  Step,
  StepBlock,
  StepRevision,
  StepStatus,
  StepTextPayload,
  StepUpdatedPayload,
  StreamReadyPayload,
  SubscriptionReadyPayload,
  TaskEventPayload,
  TeamUpdate,
  TranscriptTurn,
  Turn,
  TurnAttachment,
  TurnAttachmentUpdatedPayload,
  TurnProgressPayload,
  TurnQueuedDeletedPayload,
  TurnQueuedDrainedPayload,
  TurnQueuedMovedPayload,
  TurnQueuedPayload,
  TurnQueuedSentPayload,
  TurnQueuedUpdatedPayload,
  TurnStartedPayload,
  TurnTerminalPayload,
  ViewClosePayload,
  ViewOpenPayload,
  ViewPatchPayload,
  VoiceAdmissionPayload,
  VoiceInputOverflowPayload,
  VoiceJob,
  VoicePlaybackPayload,
  VoiceSpeechPayload,
  VoiceUtterancePayload,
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

export type SlashCommand = SessionSlashes['commands'][number];

/** One section of the settings catalog. */
export type SettingGroup = Settings['groups'][number];

/** The project extensions of the context session. Only Machine settings receive them. */
export type SettingsProjectExtensions = NonNullable<Settings['project_extensions']>;

// ── Router: providers, models, OAuth ────────────────────────────────
// Wire keys are snake_case strings and boolean flags are `is_<foo>` — these
// mirror the gateway EDN (`:is-authenticated`) mechanically. Never rename a
// field on the way in.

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
 * tells its `size`: read them with `GatewayClient.fetchAttachmentBlob`. A file that the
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
  /** The gateway's delivery mode. A stand-in has none, and it means `turn_end`. */
  deliver?: TurnQueuedPayload['deliver'];
  /** A stand-in shown while the gateway has not named the row; it takes no actions. */
  sending?: boolean;
  /** The turn the gateway named for a stand-in, before its row arrives. */
  boundId?: string;
}

/**
 * The payload of each event: `x-vis-payload` of the same event in `gateway.json`. The gateway
 * writes a frame from these types, and a frame that is too large comes as `event.elided`.
 */
export interface EventPayloads {
  'block.updated': BlockUpdatedPayload;
  'event.elided': EventElidedPayload;
  'extensions.reloaded': ExtensionsReloadedPayload;
  notification: NotificationPayload;
  'provider.limits_changed': ProviderLimitsChangedPayload;
  'queue.paused': QueuePausedPayload;
  'queue.resumed': QueueResumedPayload;
  'secrets.stored': SecretsStoredPayload;
  'session.agent_name_updated': SessionAgentNameUpdatedPayload;
  'session.attached': Attached;
  'session.created': SessionCreatedPayload;
  /** `SessionDeletedPayload` has no fields. */
  'session.deleted': unknown;
  'session.detail': Detail;
  'session.goal_updated': SessionGoalUpdatedPayload;
  'session.model_updated': SessionModelUpdatedPayload;
  'session.prompt_suggested': SessionPromptSuggestedPayload;
  'session.status': SessionStatusPayload;
  'session.team_updated': TeamUpdate;
  'session.title_updated': SessionTitleUpdatedPayload;
  'settings.changed': SettingsChangedPayload;
  'speech.committed': SpeechCommittedPayload;
  'speech.invalidated': SpeechInvalidatedPayload;
  'step.text': StepTextPayload;
  'step.updated': StepUpdatedPayload;
  'stream.ready': Ready;
  'subscription.ready': SubscriptionReadyPayload;
  'task.ended': TaskEventPayload;
  'task.started': TaskEventPayload;
  'task.updated': TaskEventPayload;
  'turn.attachment_updated': TurnAttachmentUpdatedPayload;
  'turn.cancelled': TurnTerminalPayload;
  'turn.completed': TurnTerminalPayload;
  'turn.failed': TurnTerminalPayload;
  'turn.interrupted': TurnTerminalPayload;
  'turn.progress': TurnProgressPayload;
  'turn.queued': TurnQueuedPayload;
  'turn.queued.deleted': TurnQueuedDeletedPayload;
  'turn.queued.drained': TurnQueuedDrainedPayload;
  'turn.queued.moved': TurnQueuedMovedPayload;
  'turn.queued.sent': TurnQueuedSentPayload;
  'turn.queued.updated': TurnQueuedUpdatedPayload;
  'turn.started': TurnStartedPayload;
  'view.close': ViewClosePayload;
  'view.open': ViewOpenPayload;
  'view.patch': ViewPatchPayload;
  'voice.admission': VoiceAdmissionPayload;
  'voice.input_overflow': VoiceInputOverflowPayload;
  'voice.playback': VoicePlaybackPayload;
  'voice.speech': VoiceSpeechPayload;
  'voice.utterance': VoiceUtterancePayload;
}

/** The hub follows the limit that the gateway names. */
interface Ready extends Omit<StreamReadyPayload, 'max_sessions'> {
  max_sessions: number;
}

/** The hub leaves out the goal and the name when an event already brought a newer one. */
interface Detail extends Omit<SessionDetailPayload, 'goal'> {
  goal?: SessionDetailPayload['goal'];
}

/** The hub reads the missed events as any other event. */
interface Attached extends Omit<SessionAttachedPayload, 'missed'> {
  missed?: SseEvent[];
}

/** The keys that a frame can have beside its payload. */
interface EventEnvelope {
  /** Absent for a frame of the whole gateway and for a frame of the stream itself. */
  session_id?: string;
  /** Absent for a frame of the stream itself. */
  seq?: number;
  /** Gateway epoch sampled when this event was emitted. */
  ts?: number;
  /** The frame came with the feed of the whole gateway. */
  scope?: 'fleet';
}

export type SseEventType = keyof EventPayloads;

/** The event with the type `T`. */
export type EventOf<T extends SseEventType> = { [K in T]: { type: K } & Omit<EventEnvelope, keyof EventPayloads[K]> & EventPayloads[K] }[T];

/** The hub makes this one: a read changed a task. */
interface TaskRefreshed {
  type: 'task.refreshed';
  session_id: string;
  seq?: number;
}

/** One frame of the event stream. */
export type SseEvent = EventOf<SseEventType> | TaskRefreshed;

export type SessionAttached = EventOf<'session.attached'>;
