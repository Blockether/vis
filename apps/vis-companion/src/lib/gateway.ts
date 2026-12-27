// Typed client for the vis gateway HTTP/SSE API. It talks to the SAME daemon the
// TUI and other channels drive, reached over LAN / Tailscale / cloudflared.
//
// Auth: any non-loopback (or --require-token) gateway demands a bearer token;
// we send it on every request. A 401 surfaces as GatewayError so the UI can
// prompt a re-pair.

import { ObjectUrl } from './object-url';
import { hasPasteFence } from './paste';
import { getSpeechPrefs } from './storage';
import { identityLogin, isMemberAt, readerAt, scopeAt, signedFetch, within } from './identity-transport';
import { privateLinkRoute, type PrivateLinkRoute, type ProxyAnswer } from './private-links';
import { activityProjectionFromWire } from './activity';
import taskSchema from '../../../../contract/schema/task.json';
import type gatewaySchema from '../../../../contract/schema/gateway.json';
import {
  GOAL_HISTORY_LIMIT, GOAL_ACTORS, GOAL_REASONS, GOAL_OBJECTIVE_LIMIT, GOAL_STATUSES, SPEECH_JOB_EVENT, TURN_EXECUTION_TERMINAL,
  TURN_SETTLED, TURN_STREAM_EVENTS, TURN_TERMINAL_EVENTS,
} from './gateway-vocabulary.generated';
import type {
  LiveVoiceCapabilities,
  LiveVoiceSnapshot,
  LiveVoiceStart,
} from './live-voice-protocol';
import { unreadTurnCount } from './unread';
import type { PushGateway } from './relay';
import {
  ATTACHMENT_MEMORY_BUDGET,
  cacheVictims,
  readCachedAttachment,
  writeCachedAttachment,
} from './attachment-cache';
import { hasWaveHeader } from './waveform';
import type {
  PromptAuditDecision,
  PromptAuditState,
  PromptAuditVerdict,
} from './prompt-audit';
import {
  clearDraftMessage,
  dirtySessionIds,
  draftMessageKey,
  flushDraftMessages,
  holdSending,
  hydrateDraftMessages,
} from './draft-messages';
import { fileFolders } from './file-folders';
import { approxBytes, registerMemoryOwner, registerMemorySource, type MemoryCell } from './perf';
import { flattenSettings, replaceSetting } from './setting-tree';
import { randomUuid } from './uuid';
import type {
  ActivityProjection,
  AgentsAgent,
  AgentsTeamClock,
  AttachmentLink,
  FileOpeners,
  FilePreview,
  FsEntry,
  FsListing,
  GenerationModels,
  GoalControl,
  Health,
  Project,
  ProjectOverview,
  QueuePausedMarker,
  RequestKind,
  Session,
  SessionAlert,
  SessionArtifactRow,
  SessionCreated,
  SessionForkTurns,
  SessionGoal,
  SessionGoals,
  Space,
  SpacePage,
  SessionModel,
  SessionModelPair,
  SessionModelUpdatedPayload,
  SessionTeam,
  Turn,
  TurnComment,
  TurnCouncil,
  TurnQueuedPayload,
  TurnSteps,
} from './wire.generated';
import type {
  ArchiveView,
  DecisionAnswer,
  DecisionModel,
  AuthFlow,
  AuthPurpose,
  AuthVerdict,
  BandWindow,
  QueuedAttachment,
  QueuedTurn,
  ProviderAccount,
  ProviderLimits,
  ProviderResetOutcome,
  ProviderPreset,
  ProviderStatus,
  RouterModelDetails,
  RouterProvider,
  GatewayAttachment,
  GatewayCapabilities,
  GatewayConn,
  FileSuggestion,
  GatewayStatus,
  SessionUsage,
  SettingsResponse,
  SettingsTarget,
  SlashCommand,
  SseEvent,
  Toggle,
  HeldAttachment,
  HeldStep,
  HeldTurn,
  PushDevice,
  PushDeviceInput,
  PushStatus,
  SpeechJob,
  SpeechVoice,
  SpeechVoices,
  VoiceJob,
  VoiceModelState,
  VoiceProgress,
  VoiceTranscript,
  McpAuthFlow,
  McpAuthStatus,
  McpServer,
  McpKeep,
  McpServerInput,
  McpServersResponse,
  McpTestResult,
  ExtensionReload,
  SettingPreviewResult,
  SettingValue,
} from './types';
import { PROTOCOL_HEADERS } from './compat';
import { SessionTranscript } from './session-transcript';
import { inputViewsFromWire, type HumanInputRequest } from './human-input';
import type { ViewAction, ViewActionOutcome } from './view';
import type { McpAppRpcAnswer } from './mcp-app';
import {
  appSummary,
  applyLivePatch,
  liveViewFromWire,
  liveViewsFromWire,
  type LiveLogPage,
  type LiveView,
} from './live-view';
import type {
  Automation,
  AutomationInput,
  AutomationList,
  AutomationPatch,
  AutomationRun,
  AutomationRunList,
  AutomationSecret,
  AutomationSecretKind,
} from './automations';
import {
  flushSnapshots,
  hydrateSnapshots,
  installSnapshotFlushOnHide,
  scheduleSnapshotFlush,
  type SnapshotStores,
} from './snapshot-store';
import {
  startGatewayRequestDiagnostic,
  type GatewayRequestDiagnostic,
  type GatewayRequestDiagnosticFinish,
  type GatewayRequestDiagnosticStart,
  type GatewayStreamReason,
} from './diagnostics';
import { checkForegroundClock } from './wake';
import { attachmentUploadKey } from './attachment-identity';

export type TaskCancelOutcome =
  | { requested: true }
  | { requested: false; reason: (typeof taskSchema.$defs.cancel.properties.reason.enum)[number] };

export type TurnCancelOutcome =
  | { accepted?: true; status: 'cancelling'; turn_id?: string; also_cancelled?: string[] }
  | { accepted: false; reason: 'no_running_turn' | 'not_running'; turn_id?: string; turn_status?: string };

export class GatewayError extends Error {
  status: number;
  body: unknown;
  constructor(status: number, message: string, body?: unknown) {
    super(message);
    this.name = 'GatewayError';
    this.status = status;
    this.body = body;
  }
}

/**
 * Non-secret sign-in refusals that are safe to display in the sign-in UI. `invalid-address` is
 * local (status 0). `pairing-required` is the gateway's own 401, so its status stays 401.
 */
export class GatewayOAuthError extends GatewayError {
  readonly reason: 'pairing-required' | 'invalid-address';
  constructor(reason: GatewayOAuthError['reason'], status = 0) {
    super(
      status,
      {
        'pairing-required': 'Pair this gateway before starting sign-in.',
        'invalid-address': 'Use an HTTP or HTTPS gateway address for sign-in.',
      }[reason],
    );
    this.reason = reason;
  }
}

/** HTTP status a gateway refuses an unsupported client protocol with. */
export const INCOMPATIBLE_STATUS = 426;

export const ATTACH_RETRY_MS = 400;
export const nextAttachRetryDelay = (ms: number) => Math.min(ms * 2, 5_000);

export function isAttachAccessError(status: number): boolean {
  return status === 401 || status === 403 || status === INCOMPATIBLE_STATUS;
}

let incompatibleListener: ((error: GatewayError) => void) | null = null;

/**
 * Watch for a gateway REFUSING this build's wire protocol.
 *
 * The compatibility verdict is normally read once, from `/healthz` at connect
 * time — but a gateway can raise its floor while this app is already running
 * (someone updates Vis on the machine and bounces the daemon). From that moment
 * every ordinary call answers 426, and without this the app would keep painting
 * them as unrelated request failures instead of the one screen that explains
 * which half is behind and how to fix it.
 *
 * Module-level on purpose: clients are constructed per connection, all over the
 * app, and a 426 from any of them says the same thing about this build.
 */
export function onGatewayIncompatible(listener: (error: GatewayError) => void): () => void {
  incompatibleListener = listener;
  return () => {
    if (incompatibleListener === listener) incompatibleListener = null;
  };
}

const unauthorizedListeners = new Set<(base: string) => void>();

/**
 * Watch for a gateway refusing access with 401 or 403 on attach. `base` is the address
 * of the client that made the call. A gateway can start to ask for a token while
 * the app runs, for example after a restart with `--pair`.
 */
export function onGatewayUnauthorized(listener: (base: string) => void): () => void {
  unauthorizedListeners.add(listener);
  return () => unauthorizedListeners.delete(listener);
}

const turnSubmissionListeners = new Set<(sid: string, gateway: string) => void>();

/**
 * Hear each message that a gateway accepted from this device.
 *
 * The gateway ranks a session by its newest message as soon as it accepts it. A list
 * behind the open session hears this and reads its new order before the reader goes
 * back to it. Module-level on purpose: the composer and the list each hold their own
 * client. The base address identifies the gateway that accepted the message.
 */
export function onTurnSubmitted(listener: (sid: string, gateway: string) => void): () => void {
  turnSubmissionListeners.add(listener);
  return () => {
    turnSubmissionListeners.delete(listener);
  };
}

/** An uploaded attachment as a turn names it. */
interface UploadedAttachment {
  native_input?: boolean;
  upload_id: string;
  filename: string;
  media_type: string;
  size: number;
  reference?: string | null;
}

type AttachmentUploadResult = Pick<UploadedAttachment, 'upload_id' | 'size'>;
type AttachmentUploadProgress = (sent: number, total: number) => void;
// The lifetime of a stored upload on the gateway.
const ATTACHMENT_UPLOAD_TTL_MS = 10 * 60 * 1000;

/** A draft upload that the same client and session can use at Send. */
interface StagedTurnAttachment {
  readonly sid: string;
  readonly result: Promise<AttachmentUploadResult>;
  isUsable: () => boolean;
  discard: (pendingOnly?: boolean) => void;
  observeProgress: (listener: AttachmentUploadProgress) => () => void;
}

// Sends share a queue across client instances for the same gateway and session.
const submissionTails = new Map<string, Promise<void>>();
const turnSendingListeners = new Set<(sid: string, gateway: string, isSending: boolean) => void>();

/**
 * Hear a message before the gateway can see its turn.
 *
 * The gateway answers a message only after it starts the turn, which takes seconds
 * on a cold session, and a recording from a phone can take minutes to upload.
 * `isSending` is true when the send starts, and false only when the message
 * failed: an accepted message is heard by `onTurnSubmitted`.
 */
export function onTurnSending(
  listener: (sid: string, gateway: string, isSending: boolean) => void,
): () => void {
  turnSendingListeners.add(listener);
  return () => {
    turnSendingListeners.delete(listener);
  };
}

// One transcript-search hit inside a session: which SIDE it landed on (the
// user's own request, the assistant's answer, or the reasoning aside it thought
// out loud), a short preview snippet, and when it happened. Several travel per
// session, best band first.
export interface SessionMatchHit {
  turnId?: string;
  turnPosition?: number;
  part?: string;
  side: 'request' | 'reply' | 'thinking';
  requestKind?: RequestKind;
  council?: TurnCouncil;
  snippet: string;
  at: number | null;
}

// Where ONE row of a search answer matched, plus up to a handful of preview
// snippets. Only those small windows travel — never the conversation.
// `requestSnippet`/`replySnippet` are the first hit of each side, kept for
// callers that want a single line.
//
// `rank` is the gateway's own relevance band — 0 the session's TITLE, 1 the
// user's own words, 2 the assistant's answer, 3 its thinking. It says WHERE the
// query hit; where the row sits is the answer's own freshest-first order.
export interface SessionMatch {
  sessionId: string;
  rank: number;
  inTitle: boolean;
  inRequest: boolean;
  inReply: boolean;
  inThinking: boolean;
  requestSnippet: string | null;
  replySnippet: string | null;
  hits: SessionMatchHit[];
}

interface RawSessionMatch {
  rank?: number;
  is_in_title?: boolean;
  is_in_request?: boolean;
  is_in_reply?: boolean;
  is_in_thinking?: boolean;
  request_snippet?: string | null;
  reply_snippet?: string | null;
  hits?: {
    turn_id?: string;
    turn_position?: number;
    part?: string;
    side?: string;
    snippet?: string | null;
    at?: number | null;
    request_kind?: RequestKind;
    council?: TurnCouncil;
  }[];
}

/**
 * One answer of THE session search (`GET /v1/sessions/actions/search`), the one
 * every client asks. A blank query answers the RECENTS, a query the sessions whose
 * title or transcript matched it. `sessions` are `GET /v1/sessions` rows in the
 * gateway's own freshest-first order; `matches` says where each matched row hit,
 * in the same order, and recents carry none. `nextCursor` continues the answer.
 */
export interface SessionSearch {
  sessions: Session[];
  matches: SessionMatch[];
  total: number;
  nextCursor: string | null;
  hasMore: boolean;
}

export interface TranscriptSearchHit {
  turn_id: string;
  turn_position: number;
  side: SessionMatchHit['side'];
  part?: string;
  /** Which match of its part this hit is, from 0. */
  occurrence: number;
  snippet: string;
  offsets: { start: number; end: number }[];
}

export interface TranscriptSearchPage {
  hits: TranscriptSearchHit[];
  total: number;
  next_offset: number | null;
}

export interface TranscriptSearchTarget {
  turnId: string;
  turnPosition?: number;
  side: SessionMatchHit['side'];
  part?: string;
  occurrence?: number;
  terms: readonly string[];
  mode?: FindMode;
}

/** How transcript find reads its query: case, and text or a regular expression. */
export interface FindMode {
  matchCase: boolean;
  regex: boolean;
}

/** A search row's `match`, in the shape the app paints. */
function sessionMatch(sessionId: string, m: RawSessionMatch): SessionMatch {
  return {
    sessionId,
    rank: Number(m.rank ?? 0),
    inTitle: Boolean(m.is_in_title),
    inRequest: Boolean(m.is_in_request),
    inReply: Boolean(m.is_in_reply),
    inThinking: Boolean(m.is_in_thinking),
    requestSnippet: m.request_snippet ?? null,
    replySnippet: m.reply_snippet ?? null,
    hits: (m.hits ?? [])
      .filter((h) => Boolean(h.snippet?.trim()) || h.request_kind === 'council')
      .map((h) => ({
        side:
          h.side === 'request'
            ? ('request' as const)
            : h.side === 'thinking'
              ? ('thinking' as const)
              : ('reply' as const),
        snippet: h.snippet ?? '',
        turnId: h.turn_id,
        turnPosition: h.turn_position,
        part: h.part,
        ...(h.request_kind ? { requestKind: h.request_kind } : {}),
        ...(h.council ? { council: h.council } : {}),
        at: h.at ?? null,
      })),
  };
}

/** Match the gateway's provider quota refresh interval. */
export const ROUTER_TTL_MS = 3 * 60_000;

/**
 * How long a machine's settings payloads stay warm after a sweep.
 *
 * Toggles, MCP servers, capabilities and the device list are read for EVERY
 * paired machine on launch, on wake and whenever the paired list changes. They
 * change about once a week, so without a stamp the sweep would re-ask four
 * questions per machine every time the app came back to the front.
 */
const PANEL_TTL_MS = 5 * 60 * 1000;

/**
 * Hard deadline for ONE gateway request, body included.
 *
 * A suspended iOS/Android webview does not FAIL its in-flight HTTP. The OS
 * freezes the socket and, after the resume, the promise neither resolves nor
 * rejects — ever. Every screen that awaits one then waits forever: the session
 * transcript is the visible casualty, because its loading veil is gated on
 * exactly this call, so a phone that comes back after a few minutes away sits
 * on a spinner that only a force-quit clears. No layer below `fetch` reports
 * that, so the bound lives here. Long enough that a slow phone link never trips
 * it, short enough that a dead one self-heals without the user restarting.
 *
 * The event stream has its own, longer watchdog (a live SSE body is *meant* to
 * stay open); every endpoint reached through `request` answers immediately —
 * `auth/poll` included, which the daemon documents as non-blocking. The bytes of
 * an attachment are the exception: see `TRANSFER_FLOOR_BYTES_PER_SECOND`.
 */
export const REQUEST_TIMEOUT_MS = 30_000;

/**
 * The slowest link on which a transfer of attachment bytes still completes:
 * 128 KiB each second, about 1 Mbit/s.
 *
 * A 33 MB recording took 16.8 s to send at 2 MB each second. With the plain limit
 * of 30 s, a link of 1 MB each second failed the same upload. A request that
 * moves attachment bytes gets more time for each byte at this rate.
 */
const TRANSFER_FLOOR_BYTES_PER_SECOND = 128 * 1024;

/** The longest silence inside the answer to the read of a session that opens. That read tries again. */
const OPEN_BODY_GAP_MS = 5_000;

/**
 * The text of an answer. `onGap` runs when no part of it arrives for `gapMs`: after a change
 * of network the headers can be in while the rest never comes.
 */
async function textWithoutGaps(response: Response, gapMs: number, onGap: () => void): Promise<string> {
  if (!response.body) return response.text();
  const reader = response.body.getReader();
  const decoder = new TextDecoder();
  let text = '';
  for (;;) {
    const timer = window.setTimeout(onGap, gapMs);
    const part = await reader.read().finally(() => window.clearTimeout(timer));
    if (part.done) return text + decoder.decode();
    text += decoder.decode(part.value, { stream: true });
  }
}

/** The deadline of one request that moves `transferBytes` bytes of an attachment. */
function requestDeadlineMs(transferBytes: number): number {
  return REQUEST_TIMEOUT_MS + Math.ceil((transferBytes / TRANSFER_FLOOR_BYTES_PER_SECOND) * 1000);
}

/**
 * The deadline of one answer whose length is not known before it arrives. It starts
 * at `REQUEST_TIMEOUT_MS`, and each part of the body adds the time that its bytes need.
 */
function answerDeadline(): {
  signal: AbortSignal;
  /** The limit now, for the text of a failure. */
  limitMs: () => number;
  /** The same answer with its whole body read; each part moves the deadline. */
  whole: (response: Response) => Promise<Response>;
  clear: () => void;
} {
  const controller = new AbortController();
  const started = Date.now();
  let limitMs = REQUEST_TIMEOUT_MS;
  let isCleared = false;
  let timer = window.setTimeout(() => controller.abort(), limitMs);
  const grow = (receivedBytes: number): void => {
    if (isCleared) return;
    limitMs = requestDeadlineMs(receivedBytes);
    window.clearTimeout(timer);
    timer = window.setTimeout(() => controller.abort(), Math.max(0, started + limitMs - Date.now()));
  };
  return {
    signal: controller.signal,
    limitMs: () => limitMs,
    async whole(response) {
      if (!response.body) return response;
      const reader = response.body.getReader();
      const parts: Uint8Array<ArrayBuffer>[] = [];
      let received = 0;
      for (;;) {
        const part = await reader.read();
        if (part.done) break;
        received += part.value.byteLength;
        grow(received);
        parts.push(part.value);
      }
      const bytes = new Uint8Array(received);
      let at = 0;
      for (const part of parts) {
        bytes.set(part, at);
        at += part.byteLength;
      }
      return new Response(bytes, {
        status: response.status,
        statusText: response.statusText,
        headers: response.headers,
      });
    },
    clear() {
      isCleared = true;
      window.clearTimeout(timer);
    },
  };
}

/**
 * The gateways that said `Accept-Encoding: gzip` in an answer. Such a gateway
 * inflates a gzip request body; an older one does not, and gets plain bytes.
 */
const inflatingGateways = new Set<string>();

/** The floor and the ceiling of an upload that can go as gzip. The packed bytes are a second copy in memory. */
const GZIP_UPLOAD_MIN_BYTES = 1024;
const GZIP_UPLOAD_MAX_BYTES = 32 * 1024 * 1024;

/** The part of an upload that shows if gzip makes it smaller. */
const GZIP_SAMPLE_BYTES = 256 * 1024;

/** Gzip must save this share of the bytes, or the upload goes plain. */
const GZIP_WORTH_RATIO = 0.9;

async function gzipBlob(blob: Blob): Promise<Blob> {
  const packed = blob.stream().pipeThrough(new CompressionStream('gzip'));
  return new Blob([await new Response(packed).arrayBuffer()], { type: blob.type });
}

/**
 * The gzip form of an upload, or null when the plain bytes cost less.
 *
 * A sample from the MIDDLE decides, because a recording, a picture or an archive
 * is compressed already: gzip took 2.3% off a 33 MB recording. The head of such
 * a file misleads; the index tables at the start of an M4A file shrink to 37%.
 */
async function packedUpload(blob: Blob): Promise<Blob | null> {
  if (typeof globalThis.CompressionStream !== 'function') return null;
  if (blob.size < GZIP_UPLOAD_MIN_BYTES || blob.size > GZIP_UPLOAD_MAX_BYTES) return null;
  try {
    const from = Math.max(0, Math.floor((blob.size - GZIP_SAMPLE_BYTES) / 2));
    const sample = blob.slice(from, from + GZIP_SAMPLE_BYTES);
    if ((await gzipBlob(sample)).size > sample.size * GZIP_WORTH_RATIO) return null;
    const packed = await gzipBlob(blob);
    return packed.size <= blob.size * GZIP_WORTH_RATIO ? packed : null;
  } catch {
    return null;
  }
}

/**
 * Bounds for ONE event-stream attempt.
 *
 * A live SSE body is *meant* to stay open, so the body phase gets the long
 * heartbeat-based bound. The CONNECT phase is the dangerous one and used to
 * have no bound at all: a webview resumed onto a frozen keep-alive socket
 * issues the request and never hears back — no headers, no error — so the body
 * watchdog was never armed, the reconnect sat there forever, and the header
 * stayed "connecting" until something else in the app forced a fresh attempt.
 */
const SSE_CONNECT_TIMEOUT_MS = 10_000;
/**
 * How long one try can stay silent before another try starts beside it, and how many
 * silent tries can wait at once: for the event stream and for a read that a reader waits for.
 *
 * A browser keeps a few idle connections to each gateway. After a sleep or a change of
 * network they can be dead without an error, and each try can take the next dead one.
 */
const TRY_GAP_MS = 700;
const MAX_SILENT_TRIES = 4;
/**
 * Ask the event stream for a large app patch without its patch (view.json
 * `patch_event` `is_elided`). Only an opened app needs it, and that app reads its
 * view again. An older gateway ignores the option and sends every patch.
 */
export interface StreamReady extends SseEvent {
  type: 'stream.ready';
  stream_id: string;
  epoch: string;
  max_sessions: number;
}

export interface AttachRequest {
  session_id: string;
  attach_id: number;
  after?: number;
  epoch?: string;
}

export interface AttachControl {
  attach: AttachRequest[];
  detach: string[];
}

export interface AttachControlResult {
  attached: Pick<AttachRequest, 'session_id' | 'attach_id'>[];
  detached: string[];
  missing: string[];
}

/** What a session holds in the sections that stay closed for a member. */
const CLOSED_SECTIONS = {
  live_views: { views: [] }, input_views: { requests: [] }, model_settings: { model: null, default: null },
};
const ATTACH_PATH = '/v1/attach';
const ATTACH_QUERY = 'fleet=true&app_patches=elided&app_opens=summary';
/**
 * The gateway sends a heartbeat after 15 s without a frame (`HEARTBEAT_MS`). A stream that
 * is silent for longer is dead. The other 5 s are for a slow link.
 */
const SSE_STALL_TIMEOUT_MS = 20_000;

/**
 * How long a candidate ADDRESS gets to prove it is still there.
 *
 * `/healthz` is answered before the gateway looks at anything, so an address
 * that cannot produce it in a few seconds is not one the app should move onto.
 * Spending the full request budget on each silent candidate is what made an
 * address sweep cost half a minute per dead address, on every wake.
 */
const PROBE_TIMEOUT_MS = 5_000;

/**
 * How many ordinary requests may be in flight to ONE gateway at once.
 *
 * A webview gives an HTTP/1.1 origin about six sockets. The attach stream and
 * a voice job can each hold one open. A resumed screen fires
 * its whole poll set at once, so those bursts took every socket and the stream
 * reopening behind them never got its headers inside `SSE_CONNECT_TIMEOUT_MS`:
 * the app painted `Reconnecting` while the gateway was healthy and answering
 * every poll. Diagnostics from one phone show the aborted stream opens sitting
 * at a median of thirteen concurrent requests, against six for the ones that
 * connected. So polls queue behind a cap that leaves the streams their sockets.
 *
 * Live streams do NOT pass through the gate — they are the traffic it protects.
 */
const MAX_INFLIGHT_PER_GATEWAY = 4;

/**
 * Slots that only an `urgent` request may take. Background polls fill the rest, so
 * the transcript of the session being opened, and its first traces, never wait for
 * a poll burst to drain: a cold open on a slow phone used to queue them for 250 ms
 * behind settings, artifacts and read-state polls that nobody was looking at.
 */
const URGENT_RESERVE = 2;

/** What a gate counts: requests, or the bytes of attachments, which have a gate for each way. */
type GateKind = 'requests' | 'downloads' | 'uploads';

/**
 * How many go at once, and how many of them may be not urgent. A message with a file does not
 * wait for a recording that loads.
 *
 * Regression, user report (paraphrased: a clicked session sometimes does not load): the
 * pictures of one session took each socket that was free, and the session clicked next
 * waited 8 s behind them on a link of 1 Mbit/s.
 */
const GATE_LIMITS: Record<GateKind, { all: number; background: number }> = {
  requests: { all: MAX_INFLIGHT_PER_GATEWAY, background: MAX_INFLIGHT_PER_GATEWAY - URGENT_RESERVE },
  // A long recording or clip leaves one place to pictures and documents.
  downloads: { all: 2, background: 1 },
  // Two large files, maybe of another session, leave one place to a small one.
  uploads: { all: 3, background: 2 },
};

/** An upload up to this size goes ahead of larger ones. */
const SMALL_UPLOAD_BYTES = 5 * 1024 * 1024;

/** One gate of a gateway: what is on the wire, and who is waiting for a slot. */
type GatewaySlots = {
  limits: { all: number; background: number };
  active: number;
  /** Of `active`, the ones that are not urgent. */
  background: number;
  urgent: Array<() => void>;
  waiting: Array<() => void>;
};
const inflight = new Map<string, GatewaySlots>();

function slotsOf(base: string, kind: GateKind = 'requests'): GatewaySlots {
  const key = `${kind} ${base}`;
  let gate = inflight.get(key);
  if (!gate) {
    gate = { limits: GATE_LIMITS[kind], active: 0, background: 0, urgent: [], waiting: [] };
    inflight.set(key, gate);
  }
  return gate;
}

/** Whether a request of this kind may take a slot on `gate` now. */
function hasRoom(gate: GatewaySlots, urgent: boolean): boolean {
  if (gate.active >= gate.limits.all) return false;
  return urgent || gate.background < gate.limits.background;
}

/** Count one request of this kind against the cap. */
function occupy(gate: GatewaySlots, urgent: boolean): void {
  gate.active += 1;
  if (!urgent) gate.background += 1;
}

/** Give a counted slot back, then admit waiters. Calling it twice is harmless. */
function releaseGatewaySlot(gate: GatewaySlots, urgent: boolean): () => void {
  let isReleased = false;
  return () => {
    if (isReleased) return;
    isReleased = true;
    gate.active -= 1;
    if (!urgent) gate.background -= 1;
    admitWaiting(gate);
  };
}

/**
 * Hand free slots to waiters, urgent ones first. It counts each slot before the
 * waiter resumes, so a newcomer cannot slip in between the release and the waiter.
 */
function admitWaiting(gate: GatewaySlots): void {
  for (const [queue, urgent] of [
    [gate.urgent, true],
    [gate.waiting, false],
  ] as const) {
    while (queue.length && hasRoom(gate, urgent)) {
      occupy(gate, urgent);
      queue.shift()?.();
    }
  }
}

/**
 * Take a slot of `gate` if it has one free RIGHT NOW, synchronously:
 * a request that nothing is holding up must reach the wire in the same tick it
 * was asked for, the way a tap on `Retry` expects.
 */
function takeGatewaySlot(gate: GatewaySlots, urgent: boolean): (() => void) | null {
  if (!hasRoom(gate, urgent)) return null;
  occupy(gate, urgent);
  return releaseGatewaySlot(gate, urgent);
}

/**
 * Wait for this gateway's next free slot, then take it. An `urgent` request is one
 * the reader is waiting on, such as the transcript of the session being opened: it
 * goes ahead of every waiting poll, and it may also use the `URGENT_RESERVE` slots.
 * It still counts against the cap, so the streams keep their sockets. Only while it is
 * silent it can open up to three connections more; see `firstAnswer`.
 *
 * A caller that gives up leaves the queue at once. A gateway that answers nothing holds
 * its slots for the whole request budget, and the callers behind them have shorter limits.
 */
async function awaitGatewaySlot(gate: GatewaySlots, urgent: boolean, signal?: AbortSignal): Promise<() => void> {
  const queue = urgent ? gate.urgent : gate.waiting;
  let resume = () => {};
  const turn = new Promise<void>((resolve) => { resume = resolve; });
  queue.push(resume);
  try {
    await (signal ? raceAbort(turn, signal) : turn);
  } catch (cause) {
    const at = queue.indexOf(resume);
    if (at >= 0) queue.splice(at, 1);
    // Not in the queue: the slot is counted for this request already.
    else releaseGatewaySlot(gate, urgent)();
    throw new GatewayError(0, `network error: ${(cause as Error).message}`);
  }
  // `admitWaiting` already counted this slot; the release only gives it back.
  return releaseGatewaySlot(gate, urgent);
}

/**
 * Deadline for ONE transcription round trip, SCALED to the audio it carries.
 *
 * `transcribeVoice` bypasses `request` (it posts raw WAV bytes, not JSON), so it
 * used to be the one call in the client with no bound at all — and the most
 * exposed one, because it is issued exactly when a dictation ends, which on a
 * phone is often the moment the screen locks. A frozen socket then left
 * `voicePhase` pinned at `transcribing` forever: the mic button disabled, the
 * send button disabled, the audio trapped in a promise that never settles.
 *
 * The bound cannot be a flat 30s: transcription is real work on the daemon and
 * a 15-minute dictation legitimately takes minutes. So it tracks the payload —
 * 16 kHz mono Int16 is 32 kB per second of speech (src/lib/voice.ts).
 */
const VOICE_TIMEOUT_FLOOR_MS = 60_000;
const VOICE_BYTES_PER_SECOND = 32_000;
const VOICE_TIMEOUT_PER_SECOND_MS = 500;

function voiceTimeoutMs(bytes: number): number {
  return (
    VOICE_TIMEOUT_FLOOR_MS + Math.ceil(bytes / VOICE_BYTES_PER_SECOND) * VOICE_TIMEOUT_PER_SECOND_MS
  );
}

/**
 * A job whose stream says nothing for this long is dead, not slow: the gateway
 * pushes a frame per phase and per percentage and a heartbeat comment between
 * them, so a live engine always reaches us.
 */
const VOICE_STALL_TIMEOUT_MS = 120_000;

/**
 * How often a synthesis job is read when its event stream failed. The stream is the
 * normal path: a 400 ms poll cost a request per tick for the whole synthesis.
 */
const SPEECH_JOB_POLL_MS = 400;
const SPEECH_JOB_TIMEOUT_MS = 120_000;

/**
 * SSE `event:` name of every frame on a transcription job's stream.
 *
 * Mirror of the voice job event name in `contract/schema/gateway.json`
 * and of `features.voice.progress_event` in `GET /v1/capabilities`; a
 * cross-channel test pins the two spellings together. It exists because this
 * client reads two unrelated streams: one for session and fleet events, and one
 * for one transcription job. The job stream ends on its terminal frame.
 * The event name keeps a job
 * frame out of the session reducer, and a session event out of the progress
 * notice.
 */
export const VOICE_JOB_EVENT = 'voice.job';

/** Session event types that end a turn, from the gateway contract. */
export const TURN_TERMINAL_EVENT_TYPES: ReadonlySet<string> = new Set(TURN_TERMINAL_EVENTS);

/** Session event types that carry open-step state. */
export const TURN_STREAM_EVENT_TYPES: ReadonlySet<string> = new Set(TURN_STREAM_EVENTS);

/**
 * Read an SSE body and hand every `data:` payload to `onData`, together with
 * its frame's `event:` name (null when the frame named none).
 *
 * Both live streams in this client parse frames by hand, because a native
 * `EventSource` cannot carry the bearer header in a Capacitor webview, so the
 * framing is written once, here. The event NAME is part of that framing: a
 * caller that dropped it would have to guess a frame's meaning from the shape of
 * its JSON, and would accept anything that merely looked like its own payload.
 * `onChunk` fires on every read, heartbeat comments included, which is exactly
 * what a stall watchdog has to count.
 */
async function readSseFrames(
  reader: ReadableStreamDefaultReader<Uint8Array>,
  onData: (json: string, event: string | null) => void | Promise<void>,
  onChunk?: () => void,
  signal?: AbortSignal,
  onHeartbeat?: () => void,
): Promise<void> {
  const decoder = new TextDecoder();
  let buffer = '';
  // A CR at the end of a read can start a CRLF that the next read ends.
  let carriedCr = '';
  for (;;) {
    const { value, done } = await reader.read();
    // A reader retired during a network handoff can wake after its replacement.
    // Its bytes belong to the old attempt and must not reach the current readers.
    if (signal?.aborted) break;
    if (done) break;
    if (value?.byteLength) {
      // After a silent WebView freeze, a read can run before any timer.
      checkForegroundClock();
      onChunk?.();
    }
    let text = carriedCr + decoder.decode(value, { stream: true });
    carriedCr = text.endsWith('\r') ? '\r' : '';
    if (carriedCr) text = text.slice(0, -1);
    buffer += text.replace(/\r\n/g, '\n');
    let boundary: number;
    while ((boundary = buffer.indexOf('\n\n')) >= 0) {
      const frame = buffer.slice(0, boundary);
      buffer = buffer.slice(boundary + 2);
      const lines = frame.split('\n').map((line) => line.trimStart());
      if (lines.some((line) => line.startsWith(':'))) onHeartbeat?.();
      const named = lines.find((line) => line.startsWith('event:'));
      const event = named ? named.slice(6).trim() || null : null;
      const pending = deliverFrame(lines, (json) => onData(json, event));
      if (pending) await pending;
    }
  }
}

// Drain synchronous handlers in the current turn. Resume at the next line only
// after an asynchronous handler accepts its data, keeping stream backpressure.
function deliverFrame(lines: string[], accept: (json: string) => void | Promise<void>) {
  const remaining = lines.values();
  function drain(): void | Promise<void> {
    for (const line of remaining) {
      if (!line.startsWith('data:')) continue;
      const json = line.slice(5).trim();
      if (!json) continue;
      const pending = accept(json);
      if (pending) return pending.then(drain);
    }
  }
  return drain();
}

/** Track stream timing without keeping event data or heartbeat text. */
function trackSseActivity() {
  let phase: 'connect' | 'read' = 'connect';
  let lastByteAt: number | null = null;
  let lastHeartbeatAt: number | null = null;
  return {
    opened() {
      phase = 'read';
    },
    chunk() {
      lastByteAt = Date.now();
    },
    heartbeat() {
      lastHeartbeatAt = Date.now();
    },
    snapshot() {
      const now = Date.now();
      return {
        stream_phase: phase,
        last_byte_age_ms: lastByteAt === null ? null : Math.max(0, now - lastByteAt),
        last_heartbeat_age_ms: lastHeartbeatAt === null ? null : Math.max(0, now - lastHeartbeatAt),
      };
    },
    retryReason(status: number, stalled: boolean, closed: boolean): GatewayStreamReason {
      if (stalled) return phase === 'connect' ? 'connect_timeout' : 'stream_stall';
      if (closed) return 'eof';
      return status >= 400 ? 'http_error' : 'network_error';
    },
  };
}

/** `bytes` as base64, in slices that stay below the argument limit of a call. */
function bytesAsBase64(bytes: Uint8Array): string {
  let binary = '';
  for (let at = 0; at < bytes.length; at += 0x8000) {
    binary += String.fromCharCode(...bytes.subarray(at, at + 0x8000));
  }
  return btoa(binary);
}

/** The gateway's canonical `error.message`, or the bare status when it sent none. */
function errorText(parsed: unknown, status: number): string {
  const message = (parsed as { error?: { message?: unknown } } | undefined)?.error?.message;
  return typeof message === 'string' && message ? message : `HTTP ${status}`;
}

/** Add the engine selector every voice/speech endpoint shares. */
function withEngine(path: string, engine?: string | null): string {
  if (!engine) return path;
  return `${path}${path.includes('?') ? '&' : '?'}engine=${encodeURIComponent(engine)}`;
}

/** Router rows per gateway base URL, shared by every screen and client instance. */
/** The openers of each gateway host, by gateway address. */
const openersCache = new Map<string, FileOpeners['openers'][number][]>();
const routerCache = new Map<string, { at: number; rows: RouterProvider[]; live: boolean }>();

/** The router reads in flight that check each provider, or reuse a recent good check. */
const liveRouterReads = new WeakSet<Promise<RouterProvider[]>>();
/** The router reads in flight that ask every provider now. */
const fullRouterReads = new WeakSet<Promise<RouterProvider[]>>();

/**
 * The router cache key of a gateway, or of one session context on it. A session context
 * reads the providers of that session's project (#410).
 */
function routerKey(base: string, contextSessionId?: string): string {
  return contextSessionId ? `${base}\n${contextSessionId}` : base;
}

/** Every router cache key of the gateway at `base`, with or without a session context. */
function routerKeys(base: string): string[] {
  return [...new Set([...routerCache.keys(), ...routerInflight.keys()])].filter(
    (key) => key === base || key.startsWith(`${base}\n`),
  );
}

/** A provider route; with `account`, the route of that account, else of the primary. */
function providerPath(providerId: string, account: string | undefined, tail: string): string {
  const root = `/v1/providers/${encodeURIComponent(providerId)}`;
  return account ? `${root}/accounts/${encodeURIComponent(account)}/${tail}` : `${root}/${tail}`;
}

/** Add the session whose project decides the providers that only projects register (#410). */
function withContextSession(path: string, contextSessionId?: string): string {
  if (!contextSessionId) return path;
  const join = path.includes('?') ? '&' : '?';
  return `${path}${join}context_session_id=${encodeURIComponent(contextSessionId)}`;
}
const providerAuthListeners = new Map<string, Set<() => void>>();

export function onProviderAuthChange(base: string, receive: () => void): () => void {
  const listeners = providerAuthListeners.get(base) ?? new Set();
  listeners.add(receive);
  providerAuthListeners.set(base, listeners);
  return () => {
    listeners.delete(receive);
    if (!listeners.size) providerAuthListeners.delete(base);
  };
}

const providerLimitsListeners = new Map<
  string,
  Set<(providerId: string, limits: ProviderLimits) => void>
>();
/** Setting writes per gateway base URL, so other mounted screens read the new value. */
const settingListeners = new Map<string, Set<(updated: Toggle) => void>>();

/**
 * Hear every setting write on the gateway at `base`. A row in one screen can change
 * what another screen shows: Settings turns off simplified thinking modes, and the
 * open session's reasoning chip must list the exact levels at once.
 */
export function onSettingChange(base: string, receive: (updated: Toggle) => void): () => void {
  let listeners = settingListeners.get(base);
  if (!listeners) {
    listeners = new Set();
    settingListeners.set(base, listeners);
  }
  listeners.add(receive);
  return () => {
    listeners.delete(receive);
    if (!listeners.size) settingListeners.delete(base);
  };
}
/** Mounted settings views per gateway base URL, told when any client saved a setting. */
const settingsChangedListeners = new Map<string, Set<() => void>>();

/** Hear each `settings.changed` event of the gateway at `base`. Returns the unsubscribe. */
export function onSettingsChanged(base: string, receive: () => void): () => void {
  let listeners = settingsChangedListeners.get(base);
  if (!listeners) {
    listeners = new Set();
    settingsChangedListeners.set(base, listeners);
  }
  listeners.add(receive);
  return () => {
    listeners.delete(receive);
    if (!listeners.size) settingsChangedListeners.delete(base);
  };
}

/** Mounted Space lists per gateway base URL, told when a head carries other Spaces. */
const headSpacesListeners = new Map<string, Set<() => void>>();

/** Hear each new answer of `headSpaces()` of the gateway at `base`. Returns the unsubscribe. */
export function onHeadSpaces(base: string, receive: () => void): () => void {
  let listeners = headSpacesListeners.get(base);
  if (!listeners) {
    listeners = new Set();
    headSpacesListeners.set(base, listeners);
  }
  listeners.add(receive);
  return () => {
    listeners.delete(receive);
    if (!listeners.size) headSpacesListeners.delete(base);
  };
}

/** Mounted provider lists per gateway base URL, given the fleet after an extension reload. */
const routerRefreshListeners = new Map<string, Set<(rows: RouterProvider[], sid?: string) => void>>();
const extensionReloadListeners = new Map<string, Set<(sid?: string) => void>>();

export function onExtensionsReloaded(base: string, receive: () => void, sessionId?: string): () => void {
  const listeners = extensionReloadListeners.get(base) ?? new Set();
  const notify = (sid?: string) => { if (!sid || sid === sessionId) receive(); };
  listeners.add(notify);
  extensionReloadListeners.set(base, listeners);
  return () => {
    listeners.delete(notify);
    if (!listeners.size) extensionReloadListeners.delete(base);
  };
}
/** Recent reload ids per gateway base URL, so each reload refreshes the fleet once. */
const seenReloads = new Map<string, string[]>();
const SEEN_RELOADS_LIMIT = 16;

/**
 * Hear the provider fleet on the gateway at `base` after an extension reload.
 * Extension code registers providers, so a reload can add, change or remove one
 * (#393). A mounted list paints the new rows without waiting for `ROUTER_TTL_MS`.
 */
export function onRouterRefresh(base: string, receive: (rows: RouterProvider[], sid?: string) => void): () => void {
  let listeners = routerRefreshListeners.get(base);
  if (!listeners) {
    listeners = new Set();
    routerRefreshListeners.set(base, listeners);
  }
  listeners.add(receive);
  return () => {
    listeners.delete(receive);
    if (!listeners.size) routerRefreshListeners.delete(base);
  };
}
// A retry on another screen/client still represents the same account operation.
const providerResetInflight = new Map<string, Promise<ProviderResetOutcome>>();
/** In-flight router reads per base URL, so concurrent opens cost one request. */
const routerInflight = new Map<string, Promise<RouterProvider[]>>();

/** When each gateway last answered its stable feature negotiation payload. */
const capabilityReads = new Map<string, number>();

/** One shared capabilities read per gateway, regardless of how many screens mount. */
type CapabilityFlight = {
  controller: AbortController;
  promise: Promise<GatewayCapabilities>;
};
const capabilityFlights = new Map<string, CapabilityFlight>();

/**
 * Last-known payload per gateway+resource, kept for the tab's lifetime so a
 * screen that REMOUNTS — switching tabs, backing out of a session, reopening
 * one — paints its previous frame instead of flashing an empty skeleton.
 * Volatile resources revalidate against their own validator; stable machine
 * facts such as capabilities and devices have an explicit freshness window.
 */
const snapshots = new Map<string, unknown>();

/**
 * One machine's push facts: who it will wake, and whether it can wake anyone.
 */
export interface DevicesState {
  devices: PushDevice[];
  push: PushStatus;
}

/**
 * How long ONE read of a machine's device list answers for every caller.
 *
 * Reported as: every paired machine is hit with four or five requests before a
 * single row is painted. Three of them were this one question asked by three
 * callers — the launch sweep, push registration asking whether the machine can
 * sign for this device at all, and the notifications panel the moment it opens.
 * So it is asked once and shared. A minute is far shorter than anything that
 * can change the answer: only this app puts this device on that list or takes
 * it off, and both of those invalidate the window here.
 */
const DEVICES_FRESH_MS = 60_000;

/** When each gateway's device list was last read, keyed like its snapshot. */
const deviceReads = new Map<string, number>();

/** A device-list read already in the air, so overlapping callers share it. */
const deviceFlights = new Map<string, Promise<DevicesState>>();
/** Background transcript reads already in flight, shared by every client instance. */
const transcriptPrefetches = new Map<string, Promise<boolean>>();
/** Shared reads finish into the cache even when one reader leaves. */
const transcriptReads = new Map<string, Promise<HeldTurn[]>>();
const healthReads = new Map<string, { work: Promise<Health>; controller: AbortController; readers: number }>();
const healthAnswers = new Map<string, { at: number; answer: Health }>();
const asrReads = new Map<string, Promise<VoiceModelState>>();
const asrAnswers = new Map<string, { at: number; state?: VoiceModelState }>();
const ASR_SHARE_MS = 2_000;
interface CreationControls {
  settings: Partial<Record<string, Toggle>>;
  detail: RouterModelDetails | null;
  provider?: string;
}

// A short handoff across clients, not a second persistent settings cache.
const creationControls = new Map<string, CreationControls>();

export type AttachFloor = { epoch: string; cursor: number };

interface SessionViewsAnswer {
  live_views: { views: unknown[] };
  input_views: { requests: unknown[] };
}

interface SessionOpenSnapshot {
  session: Session;
  attach: AttachFloor;
  transcript: HeldTurn[];
  liveViews: LiveView[];
  inputViews: HumanInputRequest[];
  model: SessionModel;
}

/** The download of an attachment that is on its way. */
interface AttachmentDownload {
  owner: GatewayClient;
  key: string;
  controller: AbortController;
  /** No tile shows it any more. */
  isLeft: boolean;
  /** It waits for a place. */
  isQueued: boolean;
}

/** They share the places of their gateway, also with a client that the app replaced. */
const attachmentDownloads = new Set<AttachmentDownload>();

/** One read of a session that opens, for all its readers. */
interface OpenRead {
  /** The attach that it answers, or null for the click. */
  attach: string | null;
  controller: AbortController;
  readers: number;
  answer: Promise<SessionOpenSnapshot>;
  answeredAt?: number;
  /** End the wait between two tries. */
  retryNow?: () => void;
}

/** Waits between failed reads of a session that a reader opened. The last one repeats. */
const OPEN_RETRY_MS = [400, 800, 1_600, 3_000, 5_000];

/** How often the read of an attach can be refused before the last refusal counts. */
const REFUSED_ATTACH_TRIES = 3;

/** An attach that comes later than this reads the session again. */
const OPEN_ANSWER_FRESH_MS = 10_000;

/** The gateway answered and will not change its mind. An overload or a timeout is no refusal. */
function isRefusal(cause: unknown): boolean {
  return cause instanceof GatewayError && cause.status >= 400 && cause.status < 500 &&
    cause.status !== 408 && cause.status !== 429;
}

const sessionModelReads = new Map<string, Promise<SessionModel | null>>();

/** Join a read without letting one caller cancel another. */
function sharedRead<T>(reads: Map<string, Promise<T>>, key: string, start: () => Promise<T>, signal?: AbortSignal): Promise<T> {
  if (signal?.aborted) return Promise.reject(signal.reason);
  let work = reads.get(key);
  if (!work) {
    work = start().finally(() => {
      if (reads.get(key) === work) reads.delete(key);
    });
    reads.set(key, work);
  }
  return signal ? raceAbort(work, signal) : work;
}


/** References from unread rows near the viewport, shared across client instances. */
const retainedTranscripts = new Map<string, number>();

/** Last active-list row a background read completed for, so polls stay cheap. */
const transcriptPrefetchStamps = new Map<string, string>();

/** Session lists that already answered in this run. Only their changes hold a list back. */
const listedSessions = new Set<string>();

/**
 * Freshness stamp of the transcript snapshot we hold, per gateway+session. A
 * long session's transcript is TENS OF MEGABYTES; refetching it on a timer, or
 * on every re-entry, is by far the most expensive thing this client can do. The
 * transcript only moves when a turn is persisted, and that always bumps the meta
 * row — so this string turns a whole-transcript revalidation into a comparison
 * against the tiny `/v1/sessions/:id` payload we already fetch.
 */
const transcriptStamps = new Map<string, string>();

type SessionCreateFields = typeof gatewaySchema.$defs.session_create_request.properties;
type SessionSource = SessionCreateFields['sources']['items']['enum'][number];

/** Only fetch what the screen mounts before its first paint. */
export const FIRST_PAINT_TURNS = 2;

/**
 * The newest steps of each turn in a transcript read. The gateway also cuts a turn at
 * 128 KB, and more than 16 steps seldom fit, so a higher limit completes no more turns.
 */
const TURN_STEP_LIMIT = 16;

/** Older history and catch-up reads use larger pages. */
export const TRANSCRIPT_PAGE = 24;

/** The row of a finished turn that stands in until the stored row is read. */
export type SettledTurn = HeldTurn & { provisional?: true };

/** One windowed transcript response. */
export interface TranscriptPage {
  turns: HeldTurn[];
  /** Turns in the session, not in this page. */
  total: number;
  /** 0-based start of this window in the oldest-first list. */
  offset: number;
  /** Older turns exist before this window. */
  hasMore: boolean;
}

/** How much of a session's history a client currently holds. */
export interface TranscriptWindow {
  offset: number;
  total: number;
}

/**
 * Oldest row held per transcript snapshot, so "load earlier" knows where to
 * continue and the UI can say how much history is still on the gateway.
 */
const transcriptWindows = new Map<string, TranscriptWindow>();

function transcriptStamp(row: Session | null | undefined): string {
  if (!row) return '';
  return `${row.turn_count}\u0000${row.modified_at ?? ''}`;
}

/** Does the session row still name this cached running turn as its live turn? */
function turnStillLive(row: Session | null, turn: HeldTurn): boolean {
  return !!row?.live && !!turn.turn_id && row.current_turn_id === turn.turn_id;
}

function sessionIsActive(row: Session): boolean {
  return row.live;
}

function sessionTurnCount(row: Session): number {
  const count = Number(row.turn_count ?? 0);
  return Number.isFinite(count) && count > 0 ? count : 0;
}

/** Did this row finish an answer after the reader saw its `previous` version? */
function sessionSettled(previous: Session | undefined, next: Session): boolean {
  return (
    !!previous &&
    !sessionIsActive(next) &&
    (sessionIsActive(previous) || sessionTurnCount(next) > sessionTurnCount(previous))
  );
}

/** Does this row show a finished answer that the reader has not opened yet? */
function sessionHasNewAnswer(previous: Session | undefined, next: Session): boolean {
  return !sessionIsActive(next) && (unreadTurnCount(next) > 0 || sessionSettled(previous, next));
}

function transcriptPrefetchStamp(row: Session): string {
  return [transcriptStamp(row), row.live, row.status ?? '', row.current_turn_id ?? ''].join(
    '\u0000',
  );
}

/** Normal transcript budget per machine. Visible unread rows remain protected until they leave the viewport. */
export const SESSION_CACHE_LIMIT = 10;

/**
 * Only resource kinds whose cardinality follows session count need an explicit
 * bound. Machine-wide facts are one row per gateway and must never be evicted by
 * a burst of model or transcript writes.
 */
const SNAPSHOT_KIND_LIMITS = new Map<string, number>([
  ['session', SESSION_CACHE_LIMIT],
  ['transcript', SESSION_CACHE_LIMIT],
  ['queued', SESSION_CACHE_LIMIT],
  ['live', SESSION_CACHE_LIMIT],
  // Streaming bubbles are memory-only but can retain whole generated answers.
  ['running-turn', SESSION_CACHE_LIMIT],
  ['terminal-turn', SESSION_CACHE_LIMIT * 2],
  // The last team of a session, so a switch back or a cold start shows its dock at once.
  ['agents', SESSION_CACHE_LIMIT],
  // The team clocks of that team, so its time shows with it.
  ['team-clocks', SESSION_CACHE_LIMIT],
  // The head list seeds model pins for up to one complete session-list window.
  ['model', 100],
]);

/**
 * Kinds with one group of rows for each scope: a settings target, a session or a
 * draft overlay. Keep the gateway-wide rows and the most recently used scopes only.
 * Before this bound, each session that a person opened kept its settings, and one
 * install held hundreds of rows that it did not read again. They filled the storage
 * budget, and each flush wrote them again.
 */
const SCOPED_SNAPSHOT_LIMITS = new Map<string, number>([
  ['setting', SESSION_CACHE_LIMIT],
  ['settings', SESSION_CACHE_LIMIT],
  ['mcp-servers', SESSION_CACHE_LIMIT],
  ['model-default', SESSION_CACHE_LIMIT],
  // Only the pin of the current draft overlay can answer the next list read.
  ['sessions-pin', 1],
]);

// Kinds keyed by `settingsKey`: `<query>/<id>`, where `<query>` names the target.
const SETTINGS_SNAPSHOT_KINDS = new Set(['setting', 'settings', 'mcp-servers']);

// Validated pages of walls of bands that the static map of `GatewayClient` holds.
const SPACE_WALL_VALIDATOR_LIMIT = 64;

/** The place of `listProjectPage` that holds every Space of the machine. No path equals it. */
export const ALL_SPACES = '\u0000spaces';

/** The saved live Spaces (`listSpaces`). */
type SavedSpaceWall = { key: string; etag?: string; page: SpacePage };

export function filterProjects(
  overview: ProjectOverview,
  keep: (project: ProjectOverview['projects'][number]) => boolean,
): ProjectOverview {
  const projects = overview.projects.filter(keep);
  if (projects.length === overview.projects.length) return overview;
  return {
    ...overview,
    projects,
    project_count: projects.length,
    session_count: projects.reduce((total, entry) => total + entry.session_count, 0),
    live_count: projects.reduce((total, entry) => total + entry.live_count, 0),
    awaiting_count: projects.reduce((total, entry) => total + entry.awaiting_count, 0),
    ...(typeof overview.unread_count === 'number' && {
      unread_count: projects.reduce((total, entry) => total + (entry.unread_count ?? 0), 0),
    }),
    ...(typeof overview.stopped_count === 'number' && {
      stopped_count: projects.reduce((total, entry) => total + (entry.stopped_count ?? 0), 0),
    }),
  };
}

/**
 * A digest of the head rows and the project totals that a session-list ETag was issued
 * for. The ETag and the rows are separate saved items: another tab or an interrupted
 * flush can write one of them only. A cold start uses the saved ETag only for rows and
 * totals with the same digest. Else a 304 could confirm rows that the ETag does not
 * describe, and the list would stay stale.
 */
function listDigest(rows: Session[], overview: ProjectOverview | null): string {
  const text = JSON.stringify([rows, overview]);
  let first = 0x811c9dc5;
  let second = 0x9747b28c;
  for (let index = 0; index < text.length; index += 1) {
    const code = text.charCodeAt(index);
    first = Math.imul(first ^ code, 0x01000193);
    second = Math.imul(second ^ code, 0x5bd1e995);
  }
  return `${text.length}:${(first >>> 0).toString(36)}:${(second >>> 0).toString(36)}`;
}

function snapshotParts(key: string): { base: string; kind: string } {
  const first = key.indexOf('\u0000');
  if (first < 0) return { base: '', kind: key };
  const second = key.indexOf('\u0000', first + 1);
  return {
    base: key.slice(0, first),
    kind: key.slice(first + 1, second < 0 ? key.length : second),
  };
}

/** The scope of a scoped snapshot. `''` is the gateway-wide scope, which is never evicted. */
function snapshotScope(key: string, kind: string): string {
  const second = key.indexOf('\u0000', key.indexOf('\u0000') + 1);
  if (second < 0) return '';
  const rest = key.slice(second + 1);
  if (!SETTINGS_SNAPSHOT_KINDS.has(kind)) return rest;
  const query = rest.split('/', 1)[0] ?? '';
  return query.includes('target_id=') ? query : '';
}

/** Drop whole scopes of one kind, least recently used first, until `limit` stay. */
function trimSnapshotScopes(base: string, kind: string, limit: number): void {
  // Map order is the LRU order, so the last key of a scope tells when it was used.
  const scopes = new Map<string, string[]>();
  for (const candidate of snapshots.keys()) {
    const parts = snapshotParts(candidate);
    if (parts.base !== base || parts.kind !== kind) continue;
    const scope = snapshotScope(candidate, kind);
    if (!scope) continue;
    const keys = scopes.get(scope) ?? [];
    scopes.delete(scope);
    keys.push(candidate);
    scopes.set(scope, keys);
  }
  for (const keys of Array.from(scopes.values()).slice(0, Math.max(0, scopes.size - limit))) {
    for (const key of keys) dropSnapshot(key);
  }
}

function dropSnapshot(key: string): void {
  snapshots.delete(key);
  if (snapshotParts(key).kind !== 'transcript') return;
  transcriptStamps.delete(key);
  transcriptWindows.delete(key);
  transcriptPrefetchStamps.delete(key);
}

/**
 * Keep visible answers before older LRU entries. Only visible rows and the entry that is
 * `written` now can exceed the normal budget.
 */
function trimSnapshotKind(key: string, written?: string): void {
  const target = snapshotParts(key);
  const scopes = SCOPED_SNAPSHOT_LIMITS.get(target.kind);
  if (scopes !== undefined) {
    trimSnapshotScopes(target.base, target.kind, scopes);
    return;
  }
  const limit = SNAPSHOT_KIND_LIMITS.get(target.kind);
  if (limit === undefined) return;
  const matching = Array.from(snapshots.keys()).filter((candidate) => {
    const parts = snapshotParts(candidate);
    return parts.base === target.base && parts.kind === target.kind;
  });
  const expendable = matching.filter((candidate) => candidate !== written &&
    !retainedTranscripts.has(candidate.replace('\u0000session\u0000', '\u0000transcript\u0000')),
  );
  for (const oldest of expendable.slice(0, Math.max(0, matching.length - limit))) {
    dropSnapshot(oldest);
  }
}

function normalizeSnapshotLimits(): void {
  // One trim for each machine and kind: a trim covers all keys of its group.
  const trimmed = new Set<string>();
  for (const key of Array.from(snapshots.keys())) {
    const { base, kind } = snapshotParts(key);
    const group = `${base}\u0000${kind}`;
    if (trimmed.has(group)) continue;
    trimmed.add(group);
    trimSnapshotKind(key);
  }
}
/**
 * The snapshot caches as ONE durable unit (see `snapshot-store.ts`).
 *
 * Hydrated at module load, before any screen can read a cache: the OS kills a
 * backgrounded webview routinely, so "reopening the app" is normally a COLD
 * start, and without this every session re-downloaded its transcript over the
 * phone's network before it could paint a single row. With it, the last known
 * rows are on the first frame and the meta row's stamp decides whether anything
 * has to be fetched at all.
 */
const snapshotStores: SnapshotStores = {
  snapshots,
  stamps: transcriptStamps,
  windows: transcriptWindows,
};
hydrateSnapshots(snapshotStores);
normalizeSnapshotLimits();
installSnapshotFlushOnHide(snapshotStores);

/** Snapshot kinds whose key ends in a session id: the memory heatmap's rows. */
const SESSION_SNAPSHOT_KINDS = new Set([
  'goal',
  'live',
  'model',
  'queued',
  'agents',
  'team-clocks',
  'running-turn',
  'session',
  'transcript',
]);

registerMemorySource('gateway snapshots', function* (): Iterable<MemoryCell> {
  const titles = new Map<string, string>();
  for (const [key, value] of snapshots) {
    const [scope, kind, sid] = key.split('\u0000');
    // Another person on this browser can have saved sessions too.
    const isOwn = scope === scopeAt(scope.split('#')[0]);
    const title = isOwn && kind === 'session' ? (value as Session | null)?.title : undefined;
    if (sid && title) titles.set(sid, title);
  }
  for (const [key, value] of snapshots) {
    const [, kind = key, sid] = key.split('\u0000');
    const session = SESSION_SNAPSHOT_KINDS.has(kind) ? sid : undefined;
    yield {
      source: kind,
      session,
      title: session ? titles.get(session) : undefined,
      bytes: approxBytes(value),
      entries: Array.isArray(value) ? value.length : 1,
    };
  }
});

/** Persist the caches NOW — used when the app is being torn down. */
export function persistGatewayCaches(): void {
  flushSnapshots(snapshotStores);
}

function readSnapshot<T>(key: string): T | null {
  if (!snapshots.has(key)) return null;
  const value = snapshots.get(key) as T;
  // Map iteration order IS the LRU order: re-insert to mark this entry as used.
  snapshots.delete(key);
  snapshots.set(key, value);
  return value;
}

const executionTerminalTurnStatuses = new Set<string>(TURN_EXECUTION_TERMINAL);

export function isTerminalTurnStatus(status: string): boolean {
  return executionTerminalTurnStatuses.has(status);
}

const settledTurnStatuses = new Set([
  ...executionTerminalTurnStatuses,
  ...TURN_SETTLED,
]);

/** A turn read by ID can end a wait without an execution terminal frame. */
export function isSettledTurnStatus(status: string): boolean {
  return settledTurnStatuses.has(status);
}

function terminalTurnKey(base: string, sid: string, tid: string): string {
  return `${base}\u0000terminal-turn\u0000${sid}\u0000${tid}`;
}

/** The exact terminal status read from the registry, shared across screen visits. */
export function cachedTerminalTurn(base: string, sid: string, tid: string): string | null {
  return readSnapshot<string>(terminalTurnKey(base, sid, tid));
}

function writeSnapshot(key: string, value: unknown): void {
  snapshots.delete(key);
  snapshots.set(key, value);
  trimSnapshotKind(key, key);
  scheduleSnapshotFlush(snapshotStores);
}

/**
 * Structural equality over decoded JSON. `JSON.parse` builds a BRAND-NEW object
 * graph for every response, so identity alone reports "changed" for a payload
 * that is byte-for-byte what we already hold — and React then re-renders a whole
 * transcript that did not move.
 */
function sameJson(a: unknown, b: unknown): boolean {
  if (a === b) return true;
  if (typeof a !== 'object' || typeof b !== 'object' || a === null || b === null) return false;
  if (Array.isArray(a) || Array.isArray(b)) {
    if (!Array.isArray(a) || !Array.isArray(b) || a.length !== b.length) return false;
    return a.every((item, index) => sameJson(item, b[index]));
  }
  const left = a as Record<string, unknown>;
  const right = b as Record<string, unknown>;
  const keys = Object.keys(left);
  if (keys.length !== Object.keys(right).length) return false;
  return keys.every(
    (key) => Object.prototype.hasOwnProperty.call(right, key) && sameJson(left[key], right[key]),
  );
}

/**
 * Splice a freshly fetched list onto the one we already painted: KEEP the old
 * object for every row whose content is unchanged, and the old ARRAY when
 * nothing changed at all. React bails out of an identical state write, and
 * `memo`'d rows keep their identity — so re-entering a session or the periodic
 * liveness refetch costs no re-render instead of re-parsing every markdown
 * block in the history.
 */
/**
 * One page of the session list, pinned to the exact rows its ETag was issued for.
 *
 * The gateway hashes the whole record it answers with — the rows, the count and the
 * overview — into the validator, so a 304 revalidates all of it, not just the rows.
 */
type SessionsWindow = {
  etag: string;
  /** The cursor this window was ASKED for; `HEAD_CURSOR` is the top of the list. */
  after: string;
  rows: Session[];
  /** The gateway's own count of the WHOLE list this window is the head of. */
  total: number;
  /** Stable project and fleet totals, present on the head window only. */
  overview: ProjectOverview | null;
  /** The live Spaces, on the head window only; `null` when not known. */
  spaces: Space[] | null;
};

/**
 * ONE PROJECT'S PAGE, exactly as the gateway cut it (`listProjectPage`).
 *
 * `total` is the PROJECT's own count — what the group's header prints — so the
 * pager's arithmetic and the header's are one number, never two.
 */
export interface ProjectPage {
  rows: Session[];
  total: number;

  /** Cursor of this page's last row: what the page AFTER it is asked for, `""` at the end. */
  nextCursor: string;
  /**
   * The project's sessions PARKED on an unanswered human-input request, complete
   * however deep in the project they sit (`state/list-sessions-page`). They stand
   * BESIDE the window rather than in it — the ordering never lifts them, so a page
   * never moves when a turn asks or is answered — and the group pins them above the
   * rows it paints. A parked row that is also IN the window is here too; the group
   * paints it once.
   */
  awaiting: Session[];
  /**
   * The project's sessions FILED in a Space, complete and outside the window
   * (`?spaces=aside`). A Space is a shelf the reader paints whole: painting it
   * from the current page instead showed a filed session as outside every Space until the
   * reader happened to page down to it, and `total`/`nextCursor` above therefore
   * count the LOOSE sessions only.
   *
   * A read that carries a BAND WINDOW is answered with the rows of the bands that
   * window paints and no others: a shelf off the page is nobody's to render
   * (`listProjectPage`).
   */
  spaceSessions: Session[];
  /**
   * The counts of the shelf rows a read with a shelf limit did NOT carry, one entry
   * for each band that holds more than the limit (`?shelf_limit=`). A band paints its
   * held rows and adds these counts to its status and to its `hidden` count. Empty
   * on a read without a shelf limit, and absent from pins written by older clients.
   */
  spaceSessionsRest?: ShelfRest[];
  /** The matching wall on a head read; absent from pins written by older clients. */
  spacePage?: SpacePage | null;
}

/** The facts of the shelf rows one band did not receive (`space_sessions_rest`). */
export interface ShelfRest {
  space_id: string;
  sessions: number;
  live: number;
  awaiting: number;
  unread: number;
  stopped: number;
}
/**
 * The project windows ONE reader is holding, and the validator each was issued
 * under (`listProjectPage`).
 *
 * Deeper windows belong to the project group and disappear when it unmounts.
 * Each project's head is also snapshotted for cold paint; its validator stays
 * attached to the exact gateway, root, page size and draft overlay it answered.
 */
export type ProjectWindows = Map<string, { etag: string; page: ProjectPage }>;

/** The saved first page of one project. `limit` is the number of rows that `key` asked for. */
type SavedProjectHead = { key: string; limit: number; etag: string; page: ProjectPage };

/**
 * How much of a machine's list this device holds: its newest window, and nothing
 * below it.
 *
 * Measured on a 1043-session gateway: the whole list is 825 KB (152 KB gzip), a
 * 100-row window 84.7 KB (16.2 KB gzip) in 446 ms, a 20-row window 19.2 KB
 * (4.6 KB gzip) in 123 ms. A phone paints fifteen rows, so twenty is the screen
 * plus the scroll under it. Nothing deeper needs this window: a project's pages
 * are cut by the gateway at the size the screen measured (`listProjectPage`),
 * the projects and their counts arrive in the overview beside it, and the runs
 * parked on a human arrive there too (see `listSessions`).
 */
const SESSIONS_PAGE = 20;

// Keep one screen-sized head per project, not the wide reads used to jump pages.
const MAX_PROJECT_HEAD_ROWS = 100;

/** The first window of the list: the one page that is asked for with no cursor. */
const HEAD_CURSOR = '';

function reconcileRows<T>(previous: T[] | null, next: T[]): T[] {
  if (!previous) return next;
  let changed = previous.length !== next.length;
  const merged = next.map((row, index) => {
    const old = previous[index];
    if (old !== undefined && sameJson(old, row)) return old;
    changed = true;
    return row;
  });
  return changed ? merged : previous;
}

/** Single-payload variant: keep the cached object when the wire repeats itself. */
function reconcileRow<T>(previous: T | null, next: T): T {
  return previous !== null && sameJson(previous, next) ? previous : next;
}

/** The team summary of a session row or a `session.team_updated` event, or null. */
export function sessionTeamFromWire(raw: unknown): SessionTeam | null {
  if (!raw || typeof raw !== 'object' || Array.isArray(raw)) return null;
  const { active, total } = raw as Record<string, unknown>;
  const count = (value: unknown) => typeof value === 'number' && Number.isInteger(value) && value >= 0;
  return count(active) && count(total) ? { active: active as number, total: total as number } : null;
}

interface ResourceUsage {
  cpu_percent: number | null;
  rss_bytes: number | null;
}

export interface ResourceSnapshot {
  processes: RunningProcess[];
  partial: boolean;
  host_memory_bytes: number | null;
  host_used_bytes: number | null;
  host_cpu_count: number | null;
  host_cpu_percent: number | null;
  host_swap_bytes: number | null;
  host_swap_used_bytes: number | null;
  gateway: ResourceUsage & { pid: number | null };
  other: ResourceUsage;
}

export interface RunningProcess extends ResourceUsage {
  id: string;
  session_id: string;
  label: string;
  pid: number;
  is_tty: boolean;
}

export interface BackgroundTask {
  origin?: { turn?: number | null; iteration?: number | null; block?: string; extension?: string };
  id: string;
  session_id: string;
  name: string;
  kind: string;
  state: string;
  cancel_reason?: string;
  view_ids: readonly string[];
  started_at?: number;
  /** The block does not wait for this Task. */
  detached?: boolean;
  /** The command summary or the full tool name. */
  label?: string;
}

export function taskFromWire(raw: unknown): BackgroundTask | null {
  if (typeof raw !== 'object' || raw === null) return null;
  const { id, session_id, name, kind, state, cancel_reason, view_ids, started_at, label, detached, origin } = raw as Record<string, unknown>;
  if (typeof id !== 'string' || !id || typeof session_id !== 'string' || !session_id || typeof name !== 'string'
    || typeof kind !== 'string' || !taskSchema.$defs.kind.enum.includes(kind)
    || typeof state !== 'string' || !taskSchema.$defs.state.enum.includes(state)
    || (cancel_reason !== undefined && (typeof cancel_reason !== 'string' || !taskSchema.properties.cancel_reason.enum.includes(cancel_reason)))
    || !Array.isArray(view_ids) || !view_ids.every((id): id is string => typeof id === 'string')) return null;
  const extension = origin && typeof origin === 'object' && 'extension' in origin ? origin.extension : undefined;
  const maxLabel = taskSchema.properties.label.maxLength;
  return {
    id, session_id, name, kind, state, cancel_reason, view_ids,
    ...(typeof started_at === 'number' && Number.isInteger(started_at) ? { started_at } : {}),
    ...(typeof label === 'string' && label && Array.from(label).length <= maxLabel ? { label } : {}),
    ...(typeof extension === 'string' && extension ? { origin: { extension } } : {}),
    ...(typeof detached === 'boolean' ? { detached } : {}),
  };
}

/** The agent rows of `session.detail` or `session.team_updated`, or null when they are not usable. */
export function teamRowsFromWire(raw: unknown): AgentsAgent[] | null {
  if (!Array.isArray(raw)) return null;
  const text = (value: unknown) => typeof value === 'string' && value.length > 0;
  const isRow = (row: unknown) => {
    if (!row || typeof row !== 'object' || Array.isArray(row)) return false;
    const { session_id, team_id, status } = row as Record<string, unknown>;
    return text(session_id) && text(team_id) && text(status);
  };
  return raw.every(isRow) ? (raw as AgentsAgent[]) : null;
}

/** The team clocks of `session.detail` or `session.team_updated`; an item that is not a clock is left out. */
export function teamClocksFromWire(raw: unknown): AgentsTeamClock[] {
  if (!Array.isArray(raw)) return [];
  return raw.filter((item): item is AgentsTeamClock => {
    if (!item || typeof item !== 'object' || Array.isArray(item)) return false;
    const { turn_id, worked_ms, busy_started_at } = item as Record<string, unknown>;
    return typeof turn_id === 'string' && turn_id.length > 0 && typeof worked_ms === 'number'
      && (busy_started_at === undefined || typeof busy_started_at === 'number');
  });
}

/**
 * Apply changed agent rows to a team. A row with a known `session_id` replaces that row
 * in place; a row with a new `session_id` goes at the end. A repeated change gives the same rows.
 */
export function mergeAgents(rows: readonly AgentsAgent[], changed: readonly AgentsAgent[]): AgentsAgent[] {
  const next = [...rows];
  for (const row of changed) {
    const at = next.findIndex((one) => one.session_id === row.session_id);
    if (at < 0) next.push(row);
    else next[at] = row;
  }
  return next;
}

/** One `changes` item of `session.team_updated`: the changed keys of one row, null for a removed key. */
export type AgentChange = { session_id: string } & Record<string, unknown>;

/** The row changes of `session.team_updated` (protocol 23), or null when they are not usable. */
export function teamChangesFromWire(raw: unknown): AgentChange[] | null {
  if (!Array.isArray(raw)) return null;
  const isChange = (item: unknown) =>
    !!item && typeof item === 'object' && !Array.isArray(item)
    && typeof (item as Record<string, unknown>).session_id === 'string'
    && ((item as Record<string, unknown>).session_id as string).length > 0;
  return raw.every(isChange) ? (raw as AgentChange[]) : null;
}

/**
 * Apply row changes to a team. Each key of a change goes into the row with the same
 * `session_id`, and a null value removes the key: null and a missing key mean the same. A change
 * of an unknown row changes nothing: the next ready frame has the whole row. A repeated change
 * gives the same rows.
 */
export function applyAgentChanges(rows: readonly AgentsAgent[], changes: readonly AgentChange[]): AgentsAgent[] {
  const next = [...rows];
  for (const change of changes) {
    const at = next.findIndex((one) => one.session_id === change.session_id);
    if (at < 0) continue;
    const row: Record<string, unknown> = { ...next[at] };
    for (const [key, value] of Object.entries(change)) {
      if (value === null) delete row[key];
      else row[key] = value;
    }
    next[at] = row as unknown as AgentsAgent;
  }
  return next;
}

export function sessionGoalFromWire(raw: unknown): SessionGoal | null {
  if (!raw || typeof raw !== 'object' || Array.isArray(raw)) return null;
  const g = raw as Record<string, unknown>;
  if (
    (g.history !== undefined && (
      !Array.isArray(g.history) || g.history.length > GOAL_HISTORY_LIMIT ||
      !g.history.every((item) => item && Number.isSafeInteger(item.changed_at) && item.changed_at >= 0 &&
        item.changed_at <= 8_640_000_000_000_000 &&
        GOAL_STATUSES.some(({ status }) => status === item.status) &&
        GOAL_ACTORS.includes(item.actor) && GOAL_REASONS.includes(item.reason) &&
        (item.turn_id === undefined || (typeof item.turn_id === 'string' && item.turn_id.length > 0)))
    )) ||
    typeof g.id !== 'string' ||
    !g.id ||
    typeof g.objective !== 'string' ||
    !g.objective.trim() ||
    g.objective.length > GOAL_OBJECTIVE_LIMIT ||
    typeof g.status !== 'string' ||
    !GOAL_STATUSES.some(({ status }) => status === g.status) ||
    !(
      g.iteration_budget === null ||
      (Number.isSafeInteger(g.iteration_budget) && (g.iteration_budget as number) > 0)
    ) ||
    !['iterations_used', 'tokens_used', 'time_used_ms', 'created_at', 'updated_at'].every(
      (k) => Number.isSafeInteger(g[k]) && (g[k] as number) >= 0,
    ) ||
    !['revision', 'version'].every((k) => Number.isSafeInteger(g[k]) && (g[k] as number) >= 1)
  )
    return null;
  return g as unknown as SessionGoal;
}

/**
 * Facts the LIST row establishes that a SINGLE-session payload cannot carry.
 *
 * `GET /v1/sessions/:sid` answers a lean row. Measured against a live gateway,
 * every row it serves omits exactly these three keys, which only the list and
 * the project pages carry. Taking such a row wholesale into the cache DELETED
 * them — and a row with no `root` groups under the empty path, so the
 * project it belongs to grew a second, nameless header beside the real one.
 *
 * Only these keys are held. Every OTHER key a payload omits is the gateway
 * saying the field is not set, and must still be allowed to clear the cache.
 */
const LIST_ONLY_SESSION_KEYS = ['root', 'is_unread', 'unread_answers'] as const;

/** Keep what a lean payload cannot carry; everything it does carry still wins. */
function withHeldListFacts(previous: Session | null, next: Session): Session {
  if (!previous) return next;
  const held = LIST_ONLY_SESSION_KEYS.filter((key) => !(key in next) && key in previous);
  if (held.length === 0) return next;
  return {
    ...next,
    root: next.root ?? previous.root,
    is_unread: next.is_unread ?? previous.is_unread,
    unread_answers: next.unread_answers ?? previous.unread_answers,
  };
}

function reconcileSession(
  previous: Session | null,
  next: Session,
  pending?: SessionGoal | null,
): Session {
  const incoming = withHeldListFacts(previous, next);
  const oldGoal = sessionGoalFromWire(previous?.goal);
  const goal = pending && pending.revision > (oldGoal?.revision ?? 0) ? pending : oldGoal;
  const nextGoal = sessionGoalFromWire(incoming.goal);
  const row =
    goal && goal.revision > (nextGoal?.revision ?? 0)
      ? { ...incoming, goal }
      : incoming.goal == null
        ? incoming
        : { ...incoming, goal: nextGoal };
  return reconcileRow(previous, row);
}

/**
 * One live queue delta a screen has already applied: the row as the last live frame
 * left it (`turn.queued`, or `turn.queued.updated` after an edit or a `→` mark), or
 * `null` for a row that LEFT the queue (`turn.queued.drained` / `.deleted` / `.sent`).
 */
export interface QueueDelta {
  at: number;
  row: QueuedTurn | null;
}

export interface QueueOrderDelta {
  at: number;
  order: readonly string[];
}

/** Put known rows in gateway order. Keep any later arrivals at the end. */
export function reorderQueuedTurns(rows: QueuedTurn[], order: readonly string[]): QueuedTurn[] {
  const remaining = new Map(rows.map((row) => [row.turnId, row]));
  const ordered: QueuedTurn[] = [];
  for (const id of order) {
    const row = remaining.get(id);
    if (!row) continue;
    ordered.push(row);
    remaining.delete(id);
  }
  ordered.push(...remaining.values());
  return ordered.length === rows.length && ordered.every((row, index) => row === rows[index])
    ? rows
    : ordered;
}

/** Delivery updates omit display_request. A text edit must drop the old paste. */
export function keepQueuedPaste(previous: QueuedTurn, row: QueuedTurn): QueuedTurn {
  return previous.request === row.request && hasPasteFence(previous.preview) && !hasPasteFence(row.preview)
    ? { ...row, preview: previous.preview }
    : row;
}

/**
 * Fold a `?status=queued` re-read into the deltas that arrived while it was in
 * flight.
 *
 * The queue has two sources and they cross. Rows LEAVE the queue only on live
 * frames — the gateway appends `turn.queued.drained` and `.deleted` with
 * `:store? false`, so no replay, no poll and no snapshot ever repeats them. A
 * backlog read that left before the head drained therefore answers with a row
 * that the drain frame has already removed, and, resolving afterwards, puts it
 * back permanently: the tray shows "Queued" for the turn whose answer is
 * streaming right above it.
 *
 * So a read is authoritative only for rows it could actually have seen. A delta
 * older than the read start is settled (the gateway knew) and is forgotten; a
 * delta NEWER than it wins over the read: a newer row replaces the read's copy in
 * place (an edit, or a `→` mark or unmark), and a newer removal drops it. `forget`
 * names the ids whose removal the read has just written back into the cache, to be
 * dropped there too. The newest move applies to the merged rows if it came
 * during the read.
 *
 * `deltas` is the caller's live journal and is pruned in place.
 */
export function mergeQueueBacklog(
  rows: QueuedTurn[],
  deltas: Map<string, QueueDelta>,
  readStartedAt: number,
  move?: QueueOrderDelta | null,
): { rows: QueuedTurn[]; forget: string[] } {
  const byId = new Map(rows.map((row) => [row.turnId, row]));
  const appended: QueuedTurn[] = [];
  const forget: string[] = [];
  for (const [tid, delta] of [...deltas]) {
    if (delta.at < readStartedAt) {
      deltas.delete(tid);
      continue;
    }
    if (delta.row) {
      const previous = byId.get(tid);
      if (previous) byId.set(tid, keepQueuedPaste(previous, delta.row));
      else appended.push(delta.row);
    } else {
      byId.delete(tid);
      forget.push(tid);
    }
  }
  const kept = rows.flatMap((row) => {
    const current = byId.get(row.turnId);
    return current ? [current] : [];
  });
  const merged = [...kept, ...appended];
  return {
    rows: move && move.at >= readStartedAt ? reorderQueuedTurns(merged, move.order) : merged,
    forget,
  };
}

/** The base address that listeners and snapshots of one gateway are keyed by. */
export function normalizeBase(url: string): string {
  return url.replace(/\/+$/, '');
}
function errorOfDiagnostic(cause: unknown): string {
  return cause instanceof Error ? cause.message : String(cause);
}

function diagnosticGateway(base: string): string {
  try {
    return new URL(base).origin;
  } catch {
    return 'invalid gateway';
  }
}

type GatewayRequestDiagnosticExtras = Omit<
  GatewayRequestDiagnosticStart,
  'gateway' | 'method' | 'path'
>;

function diagnosticPath(path: string): string {
  try {
    return new URL(path, 'https://gateway.invalid').pathname;
  } catch {
    return path.split(/[?#]/u, 1)[0] || '/';
  }
}

function diagnosticSessionId(path: string): string | undefined {
  const encoded = /^\/v1\/sessions\/([^/]+)/u.exec(path)?.[1];
  if (!encoded) return undefined;
  try {
    return decodeURIComponent(encoded);
  } catch {
    return encoded;
  }
}

function startRequestDiagnostic(
  base: string,
  method: string,
  path: string,
  extras: GatewayRequestDiagnosticExtras = { transport: 'fetch' },
): GatewayRequestDiagnostic {
  const safePath = diagnosticPath(path);
  const sessionId = diagnosticSessionId(safePath);
  return startGatewayRequestDiagnostic({
    gateway: diagnosticGateway(base),
    method,
    path: safePath,
    ...(sessionId ? { session_id: sessionId } : {}),
    ...extras,
  });
}

type FinishRequestDiagnosticOptions = {
  status?: number;
  failure?: { cause: unknown };
  signal?: AbortSignal;
  timedOut?: boolean;
  outcome?: GatewayRequestDiagnosticFinish['outcome'];
  stream?: Pick<
    GatewayRequestDiagnosticFinish,
    'stream_phase' | 'last_byte_age_ms' | 'last_heartbeat_age_ms'
  >;
};

function finishRequestDiagnostic(
  diagnostic: GatewayRequestDiagnostic,
  {
    status = 0,
    failure,
    signal,
    timedOut = false,
    outcome: explicitOutcome,
    stream,
  }: FinishRequestDiagnosticOptions,
): void {
  const outcome =
    explicitOutcome ??
    (signal?.aborted
      ? 'cancelled'
      : timedOut
        ? 'timeout'
        : status >= 400
          ? 'http_error'
          : failure
            ? 'network_error'
            : status === 304
              ? 'not_modified'
              : 'success');
  const diagnosticError =
    !failure || outcome === 'cancelled'
      ? undefined
      : outcome === 'http_error'
        ? `HTTP ${status}`
        : errorOfDiagnostic(failure.cause);
  const level =
    outcome === 'success' || outcome === 'not_modified' || outcome === 'cancelled'
      ? 'info'
      : outcome === 'closed'
        ? 'warn'
        : 'error';
  diagnostic.finish(level, {
    status,
    outcome,
    ...(diagnosticError ? { error: diagnosticError } : {}),
    ...stream,
  });
}

/**
 * One gateway queued-turn payload (a `/v1/sessions/:id/turns` row OR a
 * `turn.queued` / `.updated` SSE frame — same keys) → the row the tray paints.
 *
 * The gateway resolves image attachments once, at submit time, so the tray never
 * has to re-derive them: `request_preview` is the path-free prose and
 * `attachment_previews` the byte-free chips. Without this a message authored by
 * dropping a screenshot rendered as its raw `/var/folders/…/clipboard-….png`.
 * `request` stays verbatim so editing a row starts from what was authored.
 */
export function queuedTurnFromWire(row: Record<string, unknown>): QueuedTurn {
  const request = typeof row.request === 'string' ? row.request : '';
  const preview = typeof row.request_preview === 'string' ? row.request_preview : '';
  const rawAttachments = Array.isArray(row.attachment_previews) ? row.attachment_previews : [];
  const attachments: QueuedAttachment[] = rawAttachments.map((entry) => {
    const item = (entry ?? {}) as Record<string, unknown>;
    return {
      filename: typeof item.filename === 'string' ? item.filename : 'image',
      mediaType: typeof item.media_type === 'string' ? item.media_type : 'image',
      sizeLabel: typeof item.size_label === 'string' ? item.size_label : '',
    };
  });
  return {
    turnId: String(row.turn_id ?? ''),
    request,
    preview: typeof row.display_request === 'string' && hasPasteFence(row.display_request)
      ? row.display_request
      : preview || request,
    attachments,
    deliver: row.deliver === 'next_iteration' ? 'next_iteration' : 'turn_end',
  };
}

/**
 * True when a queued message can run only as its own turn: a slash command
 * (`/name …`) or a bang command line (`!cmd`). The gateway refuses `→` on these rows
 * (`409 not-steerable`); the tray mirrors `gateway-contract/command-request?` so it
 * never offers the control. A bare `!` is prose.
 */
export function isCommandRequest(request: string): boolean {
  const text = request.trimStart();
  return /^\/[A-Za-z]/.test(text) || (text.startsWith('!') && text.slice(1).trim() !== '');
}

type InlineAttachmentPayload = Pick<GatewayAttachment, 'base64' | 'media_type'>;

function attachmentPayloadBlob(attachment: InlineAttachmentPayload): Blob {
  const encoded = attachment.base64.startsWith('data:')
    ? attachment.base64.slice(attachment.base64.indexOf(',') + 1)
    : attachment.base64;
  const binary = atob(encoded);
  const bytes = new Uint8Array(binary.length);
  for (let index = 0; index < binary.length; index += 1) bytes[index] = binary.charCodeAt(index);
  return new Blob([bytes], { type: attachment.media_type });
}

// Older gateways stored WAV recordings as binary files, including in the device cache.
async function playableSource(blob: Blob): Promise<ObjectUrl> {
  if ((!blob.type || blob.type === 'application/octet-stream') && hasWaveHeader(await blob.slice(0, 12).arrayBuffer())) {
    blob = blob.slice(0, blob.size, 'audio/wav');
  }
  return new ObjectUrl(blob);
}

export type SessionAppLauncher = {
  extension: string;
  key: string;
  title: string;
  icon: LiveView['icon'] | null;
  view_id: string | null;
};

export type ReviewScope = 'session' | 'all' | 'latest' | 'head' | 'base' | 'checkpoint';

export type ReviewAction = 'read' | 'refresh' | 'undo_file' | 'undo_checkpoint' | 'restore'
  | 'commit' | 'commit_push' | 'push' | 'push_branch' | 'pull' | 'checks' | 'tests' | 'ai' | 'send';

export type ReviewThread = { path: string; line: number; body: string };

export type ReviewRequest = {
  action: ReviewAction;
  scope?: ReviewScope;
  checkpoint?: string;
  path?: string;
  full?: boolean;
  merged?: boolean;
  revision?: string;
  message?: string;
  branch?: string;
  threads?: ReviewThread[];
};

export type ReviewFile = {
  path: string;
  added: number;
  removed: number;
  diff: string;
  before_url?: string;
  after_url?: string;
  preview_note?: string;
};

export type ReviewResponse = {
  revision: string;
  files: ReviewFile[];
  checkpoints: { id: string; label: string }[];
  git?: { branch: string; ahead: number; behind: number };
  findings?: ReviewThread[];
  summary?: string;
  log?: string[];
  message?: string;
};

export class GatewayClient {
  readonly base: string;
  private readonly token?: string;
  // Shared with the snapshot cache: a late read from another client instance must
  // not resurrect a confirmed deletion. Session UUIDs are never reused.
  private static readonly deletedSessions = new Set<string>();
  private static readonly deletedProjects = new Set<string>();
  /** Last canonical queue hold read with this session's backlog. */
  private readonly queuePaused = new Map<string, QueuePausedMarker | null>();
  // (session, iteration, index) → the produced artifact's downloaded Blob and its
  // object URL. Text readers consume the Blob directly; media elements consume the
  // URL. One source owns both so neither path downloads or re-reads the other.
  private readonly attachmentSources = new Map<string, Promise<ObjectUrl>>();
  // What each of those rows actually COSTS, learned when its bytes land. A bound
  // counted in entries alone cannot tell 24 thumbnails from 24 video clips.
  private readonly attachmentSizes = new Map<string, number>();
  // How many MOUNTED tiles are painting each key right now. Eviction REVOKES an
  // object URL, and a revoked URL is a permanently broken `<img>` — so a picture
  // that is on screen must never be the one handed back to the collector.
  private readonly attachmentHolds = new Map<string, number>();
  // Last conditional-GET validator for the session LIST, per gateway: the head
  // window keyed by the cursor it was asked for, plus the rows it was built from.
  // Static because the screens build a throwaway client whenever the connection
  // object changes, and the snapshot cache it pairs with is module-level too.
  // Pinning by IDENTITY is what makes it safe: any other code path that rewrites the
  // sessions snapshot (a local delete, a rename) swaps that array, the pin misses,
  // and the next poll is an unconditional read instead of a 304 restoring stale rows.
  private static readonly sessionsValidators = new Map<
    string,
    { full: Session[]; windows: Map<string, SessionsWindow> }
  >();
  // The page that each wall of bands was answered with last, keyed by `spaceWallKey`.
  // Static for the same reason. The ETag of the gateway covers the whole answer, so a
  // 304 can only confirm the exact page that came with it.
  private static readonly spaceWallValidators = new Map<
    string,
    { etag: string; page: SpacePage }
  >();
  /** Backing store refreshed by the head of every list read. */
  private overview: ProjectOverview | null;
  /** The live Spaces of every project from the last head read, or `null`. */
  private headSpaceRows: Space[] | null = null;
  /** The walls cut from `headSpaceRows`, by root, so one head answers one page object. */
  private headWall: SpacePage | null = null;
  /** Whether this browser signs in here with its own keys. A token goes first. */
  private readonly isSignedIn: boolean;
  /** Whether this person is a guest. The host, its models and its settings stay closed for a guest. */
  readonly isMember: boolean;
  /** Names the saved copies of this gateway. A signed-in person has own ones. */
  private readonly scope: string;
  constructor(conn: GatewayConn) {
    this.base = normalizeBase(conn.url);
    this.token = conn.token;
    const reader = this.token?.trim() ? null : readerAt(this.base);
    this.isSignedIn = reader !== null;
    this.isMember = reader !== null && isMemberAt(this.base);
    this.scope = reader === null ? this.base : scopeAt(this.base);
    this.overview = this.cachedProjectsOverview();
    registerMemoryOwner('gateway client', this, (client) => client.memoryCells());
  }

  /** What this instance holds, for the memory overlay (`perf.ts`). */
  *memoryCells(): Iterable<MemoryCell> {
    yield { source: 'gateway clients', bytes: 0, entries: 1 };
    for (const [key, bytes] of this.attachmentSizes) {
      yield { source: 'attachments', session: key.split('\u0000')[0], bytes, entries: 1 };
    }
    for (const [key, sent] of this.sentAttachments) {
      yield {
        source: 'sent attachments',
        session: key.split('\u0000')[0],
        bytes: approxBytes(sent),
        entries: sent.length,
      };
    }
  }

  /** Cache key for one of this gateway's snapshot-able payloads. */
  private snapshotKey(kind: string, sid?: string): string {
    return sid ? `${this.scope}\u0000${kind}\u0000${sid}` : `${this.scope}\u0000${kind}`;
  }

  private headers(extra?: HeadersInit): Headers {
    const h = new Headers(extra);
    // A blank token is no token: a proxy may add the header itself (#441).
    if (this.token?.trim()) h.set('Authorization', `Bearer ${this.token}`);
    // Announce which wire protocol this build speaks on EVERY request, so a
    // gateway that no longer serves us answers 426 with a real explanation
    // instead of a shape we would misread.
    for (const [k, v] of Object.entries(PROTOCOL_HEADERS)) h.set(k, v);
    return h;
  }

  /** `fetch` for this gateway. The health check is open, so it waits for no login. */
  private send(path: string, init: RequestInit): Promise<Response> {
    const url = this.base + path;
    return path !== '/healthz' && this.isSignedIn ? signedFetch(url, init) : fetch(url, init);
  }

  /** The headers of an upload with the login, because `fetch` cannot make it. */
  private async uploadHeaders(extra?: HeadersInit, signal?: AbortSignal): Promise<Headers> {
    const headers = this.headers(extra);
    const login = await within(identityLogin(), signal);
    if (login) headers.set('Authorization', login);
    return headers;
  }

  /**
   * One request, reported in full: status and validator, not just the parsed
   * body. `304 Not Modified` is NOT an error here — it is the success case of a
   * revalidation, so it returns early, before the body read, with no data.
   * `urgent` queues it ahead of other waiting requests; see `awaitGatewaySlot`.
   * `bodyGapMs` ends an answer that stops in the middle, for a caller that asks again.
   */
  private async requestFull<T>(
    method: string,
    path: string,
    body?: unknown,
    signal?: AbortSignal,
    extraHeaders?: Record<string, string>,
    urgent = false,
    transferBytes = 0,
    prepareBody?: () => unknown,
    deadlineFloorMs = REQUEST_TIMEOUT_MS,
    bodyGapMs?: number,
  ): Promise<{
    status: number;
    data: T | undefined;
    etag: string | null;
    headers: Headers;
  }> {
    const oauth =
      /^\/v1\/(?:providers\/[^/]+|mcp\/servers\/[^/]+)\/auth\/(?:start|complete|poll|cancel)$/.test(
        path,
      );
    // OAuth uses the paired gateway's HTTP(S) transport, like other app requests. The gateway
    // decides about the token: a reverse proxy can add it on the server side (#441).
    if (oauth && !['http:', 'https:'].includes(new URL(this.base).protocol)) {
      throw new GatewayOAuthError('invalid-address');
    }
    // Queue for one of this gateway's few sockets BEFORE the clock starts: the
    // wait is this app's own backpressure, not a slow gateway, and reporting it
    // as a timeout would blame the machine for the app's own burst.
    const gate = slotsOf(this.base);
    const release = takeGatewaySlot(gate, urgent) ?? (await awaitGatewaySlot(gate, urgent, signal));
    if (prepareBody) {
      try {
        body = prepareBody();
      } catch (error) {
        release();
        throw error;
      }
      if (body === null) {
        release();
        return { status: 0, data: undefined, etag: null, headers: new Headers() };
      }
    }
    const diagnostic = startRequestDiagnostic(this.base, method, path.startsWith(`${ATTACH_PATH}/`) ? `${ATTACH_PATH}/:stream_id` : path);
    let exchangeStatus = 0;
    let exchangeFailure: { cause: unknown } | undefined;
    const headers = this.headers(extraHeaders);
    // A Blob is a RECORDING (or any raw upload) and travels as itself: it carries its
    // own media type and JSON-encoding it would destroy it.
    const isRaw = body instanceof Blob;
    if (body !== undefined && !isRaw) headers.set('Content-Type', 'application/json');
    // Bound the whole exchange, not just the connect: a resumed request usually
    // parks on the BODY read, with its headers already delivered.
    const deadline = new AbortController();
    const timeoutMs = Math.max(deadlineFloorMs, requestDeadlineMs(isRaw ? (body as Blob).size : transferBytes));
    const timer = window.setTimeout(() => deadline.abort(), timeoutMs);
    // A caller that aborted (screen unmounted, session switched) is not a stall,
    // and must keep reporting itself as one.
    const stalled = () => deadline.signal.aborted && !signal?.aborted;
    let seconds = Math.round(timeoutMs / 1000);
    const attempt = linkSignals(signal ? [signal, deadline.signal] : [deadline.signal]);
    const attemptSignal = attempt.signal;
    try {
      let res: Response;
      try {
        const send = (trySignal: AbortSignal, isFirst = true) => this.send(path, {
          method,
          headers,
          body: body === undefined ? undefined : isRaw ? (body as Blob) : JSON.stringify(body),
          signal: trySignal,
          ...(oauth ? { redirect: 'error' as const } : {}),
          // Chromium holds a GET until an equal one ends, unless it skips the cache.
          ...(oauth || !isFirst ? { cache: 'no-store' as const } : {}),
        });
        res = await raceAbort(
          urgent && method === 'GET' ? firstAnswer(send, attemptSignal) : send(attemptSignal),
          attemptSignal,
        );
        exchangeStatus = res.status;
        if (/\bgzip\b/i.test(res.headers.get('Accept-Encoding') ?? '')) inflatingGateways.add(this.base);
      } catch (e) {
        throw stalled()
          ? new GatewayError(0, `gateway did not answer within ${seconds}s`)
          : new GatewayError(0, `network error: ${(e as Error).message}`);
      }
      if (res.status === 304)
        return {
          status: 304,
          data: undefined,
          etag: res.headers.get('ETag'),
          headers: res.headers,
        };
      let text: string;
      try {
        text = await raceAbort(bodyGapMs ? textWithoutGaps(res, bodyGapMs, () => {
          seconds = bodyGapMs / 1000;
          deadline.abort();
        }) : res.text(), attemptSignal);
      } catch (e) {
        throw stalled()
          ? new GatewayError(0, `gateway stopped sending after ${seconds}s`)
          : new GatewayError(0, `network error: ${(e as Error).message}`);
      }
      let parsed: unknown = undefined;
      if (text) {
        try {
          parsed = JSON.parse(text);
        } catch {
          parsed = text;
        }
      }
      if (!res.ok) {
        if (oauth && res.status === 401 && !this.token?.trim()) {
          throw new GatewayOAuthError('pairing-required', 401);
        }
        const error = new GatewayError(res.status, errorText(parsed, res.status), parsed);
        // A refused protocol is not this call's problem, it is the whole
        // connection's: announce it so the app can re-read the verdict and show
        // the screen, rather than let one failed request explain it alone.
        if (res.status === INCOMPATIBLE_STATUS) incompatibleListener?.(error);
        if (res.status === 401 || (res.status === 403 && path.startsWith(`${ATTACH_PATH}/`))) {
          for (const listener of unauthorizedListeners) listener(this.base);
        }
        if (path.startsWith(`${ATTACH_PATH}/`)) throw new GatewayError(res.status, `Attach HTTP ${res.status}`);
        throw error;
      }
      return {
        status: res.status,
        data: parsed as T,
        etag: res.headers.get('ETag'),
        headers: res.headers,
      };
    } catch (cause) {
      if (path.startsWith(`${ATTACH_PATH}/`)) {
        const error = new GatewayError(cause instanceof GatewayError ? cause.status : 0, 'Attach control failed');
        exchangeFailure = { cause: error };
        throw error;
      }
      exchangeFailure = { cause };
      throw cause;
    } finally {
      finishRequestDiagnostic(diagnostic, {
        status: exchangeStatus,
        failure: exchangeFailure,
        signal,
        timedOut: deadline.signal.aborted && !signal?.aborted,
      });
      window.clearTimeout(timer);
      attempt.release();
      release();
    }
  }

  private async request<T>(
    method: string,
    path: string,
    body?: unknown,
    signal?: AbortSignal,
    urgent = false,
  ): Promise<T> {
    return (await this.requestFull<T>(method, path, body, signal, undefined, urgent)).data as T;
  }

  generationModels(signal?: AbortSignal): Promise<GenerationModels> {
    return this.request('GET', '/v1/generate/models', undefined, signal);
  }

  decisionModels(signal?: AbortSignal): Promise<{ models: DecisionModel[] }> {
    return this.request('GET', '/v1/decisions/models', undefined, signal);
  }

  /** A cold install downloads the weights before this request can answer. */
  async loadDecisionModel(modelRef: string, acceptLicense?: true): Promise<DecisionModel> {
    const path = `/v1/decisions/models/${encodeURIComponent(modelRef)}/load`;
    const body = acceptLicense ? { accept_license: true } : undefined;
    const { data } = await this.requestFull<DecisionModel>(
      'POST', path, body, undefined, undefined, false, 0, undefined, 30 * 60_000,
    );
    return data as DecisionModel;
  }

  testDecisionModel(modelRef: string): Promise<DecisionAnswer> {
    return this.request('POST', '/v1/systemone', {
      model: modelRef, task: 'intent', state: 'What time is it?',
    });
  }

  liveVoiceCapabilities(signal?: AbortSignal): Promise<LiveVoiceCapabilities> {
    return this.request('GET', '/v1/voice/live/capabilities', undefined, signal);
  }

  async startLiveVoice(sid: string, clientId: string, muted: boolean): Promise<LiveVoiceStart> {
    const { asrEngine, ttsEngine } = await getSpeechPrefs();
    const providers = await this.liveVoiceProviders(asrEngine, ttsEngine);
    return this.request('POST', `/v1/sessions/${encodeURIComponent(sid)}/voice/live`, {
      ...providers,
      schema: 1,
      client_id: clientId,
      // Device locale need not match the microphone. Detect speech as for files.
      language: 'auto',
      privacy: Object.keys(providers).length ? 'provider_speech' : 'local_speech',
      muted,
    });
  }

  /** The chosen provider engines that live voice offers now. A stale choice falls back to local speech. */
  private async liveVoiceProviders(
    asrEngine: string | null,
    ttsEngine: string | null,
  ): Promise<{ asr_engine?: string; tts_engine?: string }> {
    if (!asrEngine?.includes('/') && !ttsEngine?.includes('/')) return {};
    const engines = (await this.liveVoiceCapabilities().catch(() => null))?.engines;
    const offered = (list: unknown, engine: string | null) =>
      engine?.includes('/') && Array.isArray(list) && list.includes(engine) ? engine : undefined;
    const asr = offered(engines?.asr?.providers, asrEngine);
    const tts = offered(engines?.tts?.providers, ttsEngine);
    return { ...(asr ? { asr_engine: asr } : {}), ...(tts ? { tts_engine: tts } : {}) };
  }

  liveVoiceSnapshot(sid: string, vid: string): Promise<LiveVoiceSnapshot> {
    return this.request(
      'GET',
      `/v1/sessions/${encodeURIComponent(sid)}/voice/live/${encodeURIComponent(vid)}`,
    );
  }

  endLiveVoice(sid: string, vid: string): Promise<unknown> {
    return this.request(
      'DELETE',
      `/v1/sessions/${encodeURIComponent(sid)}/voice/live/${encodeURIComponent(vid)}`,
    );
  }

  liveVoiceMediaUrl(path: string): string {
    const base = new URL(this.base, window.location.href);
    if (!path.startsWith('/v1/sessions/')) throw new Error('Invalid voice media address.');
    const url = new URL(`${this.base}${path}`, window.location.href);
    if (
      url.origin !== base.origin ||
      url.username ||
      url.password ||
      url.search ||
      url.hash
    )
      throw new Error('Invalid voice media address.');
    url.protocol = base.protocol === 'https:' ? 'wss:' : 'ws:';
    return url.href;
  }

  // ── Health / status ─────────────────────────────────────────────
  status(signal?: AbortSignal): Promise<GatewayStatus> {
    return this.request<GatewayStatus>('GET', '/v1/admin/status', undefined, signal);
  }

  async ping(signal?: AbortSignal): Promise<boolean> {
    // A candidate address gets a SHORT question (`PROBE_TIMEOUT_MS`): this is
    // asked of every address the app knows, including the ones that are simply
    // not on this network any more.
    const deadline = new AbortController();
    const timer = window.setTimeout(() => deadline.abort(), PROBE_TIMEOUT_MS);
    const probe = linkSignals(signal ? [signal, deadline.signal] : [deadline.signal]);
    try {
      await this.health(probe.signal);
      return true;
    } catch (e) {
      // A token-gated gateway still answers /healthz; a 401 means "reachable
      // but unauthorized", which is a connection we should flag distinctly.
      if (e instanceof GatewayError && e.status === 401) throw e;
      return false;
    } finally {
      window.clearTimeout(timer);
      probe.release();
    }
  }

  /**
   * The gateway's stable, opaque instance id — names WHICH gateway this is
   * (deterministic across restarts and independent of LAN/Tailscale/cloudflared
   * host), never grants access. Used to build clean shareable session links.
   */
  async identify(signal?: AbortSignal): Promise<string | null> {
    try {
      return (await this.health(signal)).id ?? null;
    } catch {
      return null;
    }
  }

  /**
   * `/healthz` is open even to a client the gateway refuses to serve, so this
   * is how the app learns WHY it was refused — and how it detects the reverse
   * case, a gateway too old to know it is too old.
   */
  health(signal?: AbortSignal, maxAgeMs = 0): Promise<Health> {
    const key = `${this.base}\u0000${this.token ?? ''}`;
    const held = healthAnswers.get(key);
    if (held && Date.now() - held.at < maxAgeMs && !signal?.aborted) return Promise.resolve(held.answer);
    if (signal?.aborted) return Promise.reject(signal.reason);
    let read = healthReads.get(key);
    if (!read) {
      const controller = new AbortController();
      const work = this.request<Health>('GET', '/healthz', undefined, controller.signal).then((answer) => {
        if (answer && !controller.signal.aborted) healthAnswers.set(key, { answer, at: Date.now() });
        return answer;
      }).finally(() => {
        if (healthReads.get(key)?.controller === controller) healthReads.delete(key);
      });
      read = { work, controller, readers: 0 };
      healthReads.set(key, read);
    }
    const flight = read;
    flight.readers += 1;
    return (signal ? raceAbort(flight.work, signal) : flight.work).finally(() => {
      flight.readers -= 1;
      if (flight.readers || healthReads.get(key) !== flight) return;
      // A probe that times out alone must free its request slot too.
      healthReads.delete(key);
      flight.controller.abort();
    });
  }

  /**
   * Last capabilities payload seen for THIS gateway — the first frame for every
   * session and settings panel. The payload is also durable across an app kill.
   */
  cachedCapabilities(): GatewayCapabilities | null {
    return readSnapshot<GatewayCapabilities>(this.snapshotKey('capabilities'));
  }

  /**
   * Stable feature negotiation for one gateway, shared by every client instance.
   *
   * A fresh answer is reused for the settings-panel cadence instead of asking the
   * same machine whenever a session mounts. Concurrent readers join one request.
   * `force` belongs to address recovery: it must prove the endpoint still answers
   * rather than mistaking a cached payload for network reachability.
   */
  async capabilities(
    signal?: AbortSignal,
    opts?: { force?: boolean },
  ): Promise<GatewayCapabilities> {
    const key = this.snapshotKey('capabilities');
    const held = readSnapshot<GatewayCapabilities>(key);
    if (!opts?.force && held && Date.now() - (capabilityReads.get(key) ?? 0) < PANEL_TTL_MS)
      return held;

    // A client with another token gets another answer, for example a 401.
    const flightKey = `${key}\u0000${this.token ?? ''}`;
    let flight = capabilityFlights.get(flightKey);
    if (flight?.controller.signal.aborted) {
      capabilityFlights.delete(flightKey);
      flight = undefined;
    }
    if (!flight) {
      const controller = new AbortController();
      const promise = this.request<GatewayCapabilities>(
        'GET',
        '/v1/capabilities',
        undefined,
        controller.signal,
      ).then((response) => {
        const answer = reconcileRow(readSnapshot<GatewayCapabilities>(key), response);
        writeSnapshot(key, answer);
        capabilityReads.set(key, Date.now());
        return answer;
      });
      const created = { controller, promise };
      capabilityFlights.set(flightKey, created);
      const forget = () => {
        if (capabilityFlights.get(flightKey) === created) capabilityFlights.delete(flightKey);
      };
      void promise.then(forget, forget);
      flight = created;
    }

    if (opts?.force && signal) {
      // Address recovery DOES own its probe: a wake aborts the socket frozen on
      // the old network and the next force call replaces the aborted flight.
      const cancel = () => flight.controller.abort();
      if (signal.aborted) cancel();
      else {
        signal.addEventListener('abort', cancel, { once: true });
        const detach = () => signal.removeEventListener('abort', cancel);
        void flight.promise.then(detach, detach);
      }
    } else {
      // A session does not own this machine-wide read. Unmounting one composer
      // must not cancel the answer another screen or the launch sweep awaits.
      void signal;
    }
    return flight.promise;
  }

  // ── Projects overview ───────────────────────────────────────────

  // A read started before DELETE can arrive afterwards. A new project in the
  // same folder gets its own id and must remain visible.
  private withoutDeletedProjects(overview: ProjectOverview | null): ProjectOverview | null {
    if (!overview || GatewayClient.deletedProjects.size === 0) return overview;
    return filterProjects(overview, (entry) =>
      !entry.project_id || !GatewayClient.deletedProjects.has(this.snapshotKey('project', entry.project_id)),
    );
  }

  /** Last project totals seen for THIS gateway — paint them before revalidation. */
  cachedProjectsOverview(): ProjectOverview | null {
    return readSnapshot<ProjectOverview>(this.snapshotKey('projects-overview'));
  }

  /** Project totals carried by the most recent session-list head. */
  projectsOverview(): ProjectOverview | null {
    return this.withoutDeletedProjects(this.overview);
  }

  // ── Native push devices ─────────────────────────────────────────
  /**
   * Last device list seen for THIS gateway. The notifications panel is opened over
   * and over on an answer that rarely changes, so it paints this and revalidates
   * instead of asking `Checking…` every time (see `lib/notify-verdict.ts`).
   */
  cachedDevices(): DevicesState | null {
    return readSnapshot(this.snapshotKey('devices'));
  }

  /**
   * `GET /v1/devices` — one question per machine, however many callers ask it.
   *
   * A read younger than `DEVICES_FRESH_MS` is answered from the snapshot and a
   * read already in flight is joined rather than duplicated, so the launch
   * sweep, push registration and the panel that opens on top of them cost the
   * machine a single request between them.
   */
  async devices(signal?: AbortSignal): Promise<DevicesState> {
    const key = this.snapshotKey('devices');
    const held = readSnapshot<DevicesState>(key);
    if (held && Date.now() - (deviceReads.get(key) ?? 0) < DEVICES_FRESH_MS) {
      return held;
    }
    const flight = deviceFlights.get(key);
    if (flight) return flight;
    const reading = this.request<DevicesState>('GET', '/v1/devices', undefined, signal)
      .then((response) => {
        writeSnapshot(key, response);
        writeSnapshot(this.snapshotKey('devices-unsupported'), false);
        deviceReads.set(key, Date.now());
        return response;
      })
      .catch((error: unknown) => {
        // A gateway too old to carry the route answers 404/501, and will answer
        // it again tomorrow. Remembering the refusal is what keeps the panel
        // ABSENT on the next open instead of painting itself and then deleting
        // itself, shoving everything below it up the screen.
        if (error instanceof GatewayError && (error.status === 404 || error.status === 501))
          writeSnapshot(this.snapshotKey('devices-unsupported'), true);
        throw error;
      })
      .finally(() => {
        deviceFlights.delete(key);
      });
    deviceFlights.set(key, reading);
    return reading;
  }

  /** Whether THIS gateway has already said it carries no `/v1/devices`. */
  isDevicesUnsupported(): boolean {
    return readSnapshot<boolean>(this.snapshotKey('devices-unsupported')) === true;
  }

  /**
   * Idempotent: re-registering the same token refreshes it, never duplicates.
   *
   * The answer names the row that was just written, so it is merged into the
   * held list instead of being re-read: the panel reloading after a press asks
   * this machine nothing.
   */
  async registerDevice(input: PushDeviceInput): Promise<{ device: PushDevice; push: PushStatus }> {
    const response = await this.request<{ device: PushDevice; push: PushStatus }>(
      'POST',
      '/v1/devices',
      input,
    );
    const key = this.snapshotKey('devices');
    const held = readSnapshot<DevicesState>(key);
    if (held) {
      writeSnapshot(key, {
        devices: [
          ...held.devices.filter(
            (device) => device.token_preview !== response.device.token_preview,
          ),
          response.device,
        ],
        push: response.push,
      });
    }
    return response;
  }

  /** What the list says has changed, so the next read of it asks again. */
  async unregisterDevice(token: string): Promise<{ is_removed: boolean }> {
    const response = await this.request<{ is_removed: boolean }>(
      'DELETE',
      `/v1/devices/${encodeURIComponent(token)}`,
    );
    deviceReads.delete(this.snapshotKey('devices'));
    return response;
  }

  /**
   * This gateway as push registration sees it (`lib/relay.ts`): whether it can
   * sign a push to this device at all, and the two calls that put the device on
   * its list or take it off again.
   */
  pushTarget(): PushGateway {
    return {
      status: async () => (await this.devices()).push,
      register: (input) => this.registerDevice(input),
      unregister: (id) => this.unregisterDevice(id),
    };
  }

  // ── Engines: whether this MACHINE can listen and speak ──────────
  //
  // Session-less, like the voices below: a model on disk is a fact about the machine, so
  // settings can ask - and start the download - before any conversation exists.

  /**
   * Whether one listening engine is ready, still downloading (with progress), or failed.
   * `start` POSTs instead: prepare that exact engine and begin its download.
   */
  voiceModel({
    start = false,
    signal,
    engine,
  }: {
    start?: boolean;
    signal?: AbortSignal;
    engine?: string | null;
  } = {}): Promise<VoiceModelState> {
    const path = withEngine('/v1/voice/model', engine);
    const key = `${this.base}\u0000${path}\u0000${this.token ?? ''}`;
    const held = asrAnswers.get(key);
    if (!start && held?.state && Date.now() - held.at < ASR_SHARE_MS && !signal?.aborted) {
      return Promise.resolve(held.state);
    }
    const read = () => {
      const answer: { at: number; state?: VoiceModelState } = { at: 0 };
      asrAnswers.set(key, answer);
      return this.request<VoiceModelState>(start ? 'POST' : 'GET', path, undefined, start ? signal : undefined)
        .then((state) => {
          answer.at = Date.now();
          answer.state = state;
          return state;
        });
    };
    if (start) {
      asrReads.delete(key);
      return read();
    }
    return sharedRead(asrReads, key, read, signal);
  }

  /** [[voiceModel]] for the speaking direction, optionally scoped to one voice. */
  speechModel({
    start = false,
    signal,
    engine,
    voice,
    isLicenseAccepted = false,
  }: {
    start?: boolean;
    signal?: AbortSignal;
    engine?: string | null;
    voice?: string;
    isLicenseAccepted?: boolean;
  } = {}): Promise<VoiceModelState> {
    const query = new URLSearchParams();
    if (voice) query.set('voice_id', voice);
    if (isLicenseAccepted) query.set('is_license_accepted', 'true');
    const path = `/v1/speech/model${query.size ? `?${query.toString()}` : ''}`;
    return this.request<VoiceModelState>(
      start ? 'POST' : 'GET',
      withEngine(path, engine),
      undefined,
      signal,
    );
  }

  // ── Voices: what this MACHINE can speak with ────────────────────
  //
  // No session in these paths on purpose. A cloning voice is a stored recording, so it
  // belongs to the machine, and the screen that manages voices is settings — which is
  // reading a machine and not a session.

  /** Every voice one speaking engine can use, plus whether it can learn another one. */
  speechVoices({
    signal,
    engine,
  }: { signal?: AbortSignal; engine?: string | null } = {}): Promise<SpeechVoices> {
    return this.request<SpeechVoices>(
      'GET',
      withEngine('/v1/speech/voices', engine),
      undefined,
      signal,
    );
  }

  /**
   * Create a voice by UPLOADING the recording that is it. The clip travels as the body;
   * everything said ABOUT it travels in the query, including its own transcript — the
   * model is told the words, which is what makes the clone track the voice instead of
   * guessing them.
   */
  async importSpeechVoice(
    clip: Blob,
    about: { name: string; lang?: string; text?: string },
    { signal, engine }: { signal?: AbortSignal; engine?: string | null } = {},
  ): Promise<SpeechVoice> {
    const query = new URLSearchParams({ name: about.name });
    if (about.lang) query.set('lang', about.lang);
    if (about.text) query.set('text', about.text);
    const answer = await this.request<{ voice: SpeechVoice }>(
      'POST',
      withEngine(`/v1/speech/voices?${query.toString()}`, engine),
      clip,
      signal,
    );
    return answer.voice;
  }

  /** Take an imported voice back. 404 means the catalogue on screen is stale. */
  async forgetSpeechVoice(
    id: string,
    { signal, engine }: { signal?: AbortSignal; engine?: string | null } = {},
  ): Promise<void> {
    await this.request(
      'DELETE',
      withEngine(`/v1/speech/voices/${encodeURIComponent(id)}`, engine),
      undefined,
      signal,
    );
  }

  /**
   * The sound of ONE voice, so a catalogue can be heard and not only read.
   *
   * `requestBody` rather than `request`, for the same reason [[speakText]] uses it: a WAV
   * is not text. A 404 here is not a broken client — it is a voice with nothing to play
   * yet, and what to do about that belongs to the screen.
   */
  async speechVoiceSample(
    id: string,
    { signal, engine }: { signal?: AbortSignal; engine?: string | null } = {},
  ): Promise<Blob> {
    return this.requestBody(
      'GET',
      withEngine(`/v1/speech/voices/${encodeURIComponent(id)}/sample`, engine),
      { signal },
      (response) => response.blob(),
    );
  }

  /**
   * Speak a line on the machine and hand back the audio. A null session uses
   * the machine-level route for settings previews, without creating a conversation.
   *
   * Two answers, one call: a short line comes back AS the bytes in a single round
   * trip, a long one answers 202 with a job that is followed to its audio here. The
   * caller only ever wanted the sound, and where the threshold sits is the gateway's
   * to publish (`features.speech.inline_max_chars`), never this client's to guess.
   *
   * `requestBody` rather than `request`: `request` reads every answer as text, and
   * a WAV is not text.
   */
  async speakText(
    sid: string | null,
    text: string,
    {
      voice,
      engine,
      signal,
    }: {
      voice?: string | null;
      engine?: string | null;
      signal?: AbortSignal;
    } = {},
  ): Promise<Blob> {
    const base = sid === null ? '/v1/speech' : `/v1/sessions/${encodeURIComponent(sid)}/speech`;
    const answer = await this.requestBody(
      'POST',
      withEngine(base, engine),
      {
        body: JSON.stringify(voice ? { text, voice } : { text }),
        contentType: 'application/json',
        signal,
      },
      async (response) =>
        response.status === 202
          ? { kind: 'job' as const, job: (await response.json()) as SpeechJob }
          : { kind: 'audio' as const, blob: await response.blob() },
    );
    if (answer.kind === 'audio') return answer.blob;
    const finished = await this.awaitSpeechJob(answer.job, signal);
    const blob = await this.requestBody(
      'GET',
      `/v1/speech/jobs/${encodeURIComponent(finished.id)}/audio`,
      { signal },
      (response) => response.blob(),
    );
    // The audio is ours now, so the machine may forget the job. A failure here costs
    // nothing - finished jobs expire on their own.
    void this.request(
      'DELETE',
      `/v1/speech/jobs/${encodeURIComponent(finished.id)}`,
      undefined,
      signal,
    ).catch(() => undefined);
    return blob;
  }

  /** One fully-consumed request with a caller-selected body decoder. */
  private async requestBody<T>(
    method: string,
    path: string,
    options: { body?: BodyInit; contentType?: string; signal?: AbortSignal },
    read: (response: Response) => Promise<T>,
  ): Promise<T> {
    const diagnostic = startRequestDiagnostic(this.base, method, path);
    const headers = this.headers();
    if (options.contentType) headers.set('Content-Type', options.contentType);
    const deadline = answerDeadline();
    const attempt = linkSignals(
      options.signal ? [options.signal, deadline.signal] : [deadline.signal],
    );
    const attemptSignal = attempt.signal;
    let status = 0;
    let failure: { cause: unknown } | undefined;
    try {
      const res = await raceAbort(
        this.send(path, {
          method,
          headers,
          body: options.body,
          signal: attemptSignal,
        }),
        attemptSignal,
      );
      status = res.status;
      if (!res.ok) {
        const text = await raceAbort(res.text(), attemptSignal).catch(() => '');
        let parsed: unknown;
        try {
          parsed = text ? JSON.parse(text) : undefined;
        } catch {
          parsed = text;
        }
        throw new GatewayError(res.status, errorText(parsed, res.status), parsed);
      }
      return await raceAbort(deadline.whole(res).then(read), attemptSignal);
    } catch (cause) {
      const error =
        deadline.signal.aborted && !options.signal?.aborted
          ? new GatewayError(
              0,
              `gateway did not finish the response within ${Math.round(deadline.limitMs() / 1000)}s`,
            )
          : cause instanceof GatewayError
            ? cause
            : new GatewayError(0, `network error: ${errorOfDiagnostic(cause)}`);
      failure = { cause: error };
      throw error;
    } finally {
      finishRequestDiagnostic(diagnostic, {
        status,
        failure,
        signal: options.signal,
        timedOut: deadline.signal.aborted && !options.signal?.aborted,
      });
      deadline.clear();
      attempt.release();
    }
  }

  /**
   * Follow one synthesis job to its end, or say why it will never get there. The
   * job's own event stream pushes the terminal frame; a failed stream falls back to
   * reading the job resource, so an odd proxy cannot strand the audio.
   */
  private async awaitSpeechJob(job: SpeechJob, signal?: AbortSignal): Promise<SpeechJob> {
    const path = `/v1/speech/jobs/${encodeURIComponent(job.id)}`;
    const deadline = Date.now() + SPEECH_JOB_TIMEOUT_MS;
    let latest = job;
    if (!latest.is_done) {
      try {
        latest = await this.followJobStream<SpeechJob>(
          path,
          job.id,
          { event: SPEECH_JOB_EVENT, stream: 'speech_job', label: 'speech', end: 'the audio' },
          () => undefined,
          signal,
        );
      } catch (cause) {
        if (signal?.aborted) throw cause;
      }
    }
    while (!latest.is_done) {
      if (Date.now() > deadline) {
        throw new GatewayError(0, 'the machine did not finish speaking in time');
      }
      await new Promise((resolve) => setTimeout(resolve, SPEECH_JOB_POLL_MS));
      latest = await this.request<SpeechJob>('GET', path, undefined, signal);
    }
    if (latest.error) throw new GatewayError(0, latest.error);
    return latest;
  }

  /**
   * Upload the recording and get the JOB back (HTTP 202), reporting the bytes as
   * they leave. This is the only part of a transcription the client can measure
   * itself, and on a phone it is the slow half.
   *
   * XHR, not `fetch`: `fetch` still cannot report upload progress in a WebView.
   */
  private async uploadVoice(
    sid: string,
    wav: Blob,
    onUploaded: (percent: number) => void,
    signal?: AbortSignal,
    engine?: string | null,
  ): Promise<VoiceJob> {
    const budget = voiceTimeoutMs(wav.size);
    const seconds = Math.round(budget / 1000);
    // A quiet last sentence after a pause can fall outside the detected speech windows.
    const path = withEngine(`/v1/sessions/${encodeURIComponent(sid)}/voice?preserve_audio=true`, engine);
    const type = { 'Content-Type': 'audio/wav' };
    const headers = this.isSignedIn ? await this.uploadHeaders(type, signal) : this.headers(type);
    return new Promise<VoiceJob>((resolve, reject) => {
      if (signal?.aborted) {
        reject(signal.reason ?? new DOMException('Aborted', 'AbortError'));
        return;
      }
      const diagnostic = startRequestDiagnostic(this.base, 'POST', path, { transport: 'xhr' });
      const xhr = new XMLHttpRequest();
      const onAbort = () => xhr.abort();
      const done = () => signal?.removeEventListener('abort', onAbort);
      const finish = (failure?: { cause: unknown }, timedOut = false) => {
        done();
        finishRequestDiagnostic(diagnostic, {
          status: xhr.status,
          failure,
          signal,
          timedOut,
        });
      };
      xhr.open('POST', `${this.base}${path}`);
      xhr.timeout = budget;
      headers.forEach((value, key) =>
        xhr.setRequestHeader(key, value),
      );
      if (xhr.upload) {
        xhr.upload.onprogress = (event: ProgressEvent) => {
          if (event.lengthComputable && event.total > 0) {
            onUploaded(Math.round((event.loaded / event.total) * 100));
          }
        };
      }
      xhr.onload = () => {
        let parsed: unknown;
        try {
          parsed = xhr.responseText ? JSON.parse(xhr.responseText) : undefined;
        } catch {
          parsed = xhr.responseText;
        }
        if (xhr.status >= 200 && xhr.status < 300) {
          finish();
          onUploaded(100);
          resolve(parsed as VoiceJob);
          return;
        }
        const error = new GatewayError(xhr.status, errorText(parsed, xhr.status), parsed);
        finish({ cause: error });
        reject(error);
      };
      xhr.onerror = () => {
        const error = new GatewayError(0, 'network error: upload failed');
        finish({ cause: error });
        reject(error);
      };
      xhr.ontimeout = () => {
        const error = new GatewayError(0, `transcription did not answer within ${seconds}s`);
        finish({ cause: error }, true);
        reject(error);
      };
      xhr.onabort = () => {
        const error = signal?.reason ?? new DOMException('Aborted', 'AbortError');
        finish({ cause: error });
        reject(error);
      };
      signal?.addEventListener('abort', onAbort, { once: true });
      try {
        xhr.send(wav);
      } catch (cause) {
        finish({ cause });
        reject(cause);
      }
    });
  }

  /**
   * Follow ONE job's own event stream to the end and return the terminal job.
   *
   * Nothing is polled: the gateway pushes a frame the instant the engine moves,
   * and the closing frame carries the transcript, so the percentage a human
   * reads is never a poll interval stale and there is no "ask again" to time.
   */
  private voiceJobStream(
    jobId: string,
    onJob: (job: VoiceJob) => void,
    signal?: AbortSignal,
  ): Promise<VoiceJob> {
    return this.followJobStream<VoiceJob>(
      `/v1/voice/jobs/${encodeURIComponent(jobId)}`,
      jobId,
      { event: VOICE_JOB_EVENT, stream: 'voice_job', label: 'transcription', end: 'the transcript' },
      onJob,
      signal,
    );
  }

  /** Read one job's event stream to its terminal frame; `voiceJobStream` explains why. */
  private async followJobStream<J extends { id: string; is_done: boolean }>(
    resource: string,
    jobId: string,
    kind: { event: string; stream: 'voice_job' | 'speech_job'; label: string; end: string },
    onJob: (job: J) => void,
    signal?: AbortSignal,
  ): Promise<J> {
    const path = `${resource}/events`;
    const diagnostic = startRequestDiagnostic(this.base, 'GET', path, {
      transport: 'sse',
      stream: kind.stream,
    });
    const watchdog = new AbortController();
    // Released by `watchdog.abort()` when the stream ends.
    const streamSignal = signal ? linkSignals([signal, watchdog.signal]).signal : watchdog.signal;
    const seen: { job: J | null } = { job: null };
    let stalled = false;
    let status = 0;
    let failure: { cause: unknown } | undefined;
    let timer: ReturnType<typeof setTimeout> | null = null;
    const armStall = () => {
      if (timer) clearTimeout(timer);
      timer = setTimeout(() => {
        stalled = true;
        watchdog.abort();
      }, VOICE_STALL_TIMEOUT_MS);
    };
    try {
      armStall();
      const response = await raceAbort(
        this.send(path, {
          headers: this.headers({ Accept: 'text/event-stream' }),
          signal: streamSignal,
        }),
        streamSignal,
      );
      status = response.status;
      if (!response.ok || !response.body) {
        let parsed: unknown;
        try {
          parsed = await raceAbort(response.json(), streamSignal);
        } catch {
          parsed = undefined;
        }
        throw new GatewayError(response.status, errorText(parsed, response.status), parsed);
      }
      await raceAbort(
        readSseFrames(
          response.body.getReader(),
          async (json, event) => {
            // This stream carries frames of one name and nothing else. Any other
            // name is not this job's progress and must never be reported as it.
            if (event !== kind.event) return;
            let job: J;
            try {
              job = JSON.parse(json) as J;
            } catch {
              return;
            }
            if (!job || typeof job !== 'object') return;
            if ('is_elided' in job && job.is_elided === true) {
              if (job.id !== undefined && job.id !== jobId) return;
              job = await this.request<J>('GET', resource, undefined, streamSignal);
              if (job.id !== jobId) throw new GatewayError(0, 'Unexpected job snapshot');
            } else if (job.id !== jobId) {
              return;
            }
            seen.job = job;
            onJob(job);
          },
          armStall,
          streamSignal,
        ),
        streamSignal,
      );
      const job = seen.job;
      if (!job?.is_done) {
        throw new GatewayError(0, `${kind.label} ended before ${kind.end}`);
      }
      return job;
    } catch (cause) {
      const error =
        stalled && !signal?.aborted
          ? new GatewayError(
              0,
              `${kind.label} stopped reporting for ${Math.round(VOICE_STALL_TIMEOUT_MS / 1000)}s`,
            )
          : cause;
      failure = { cause: error };
      throw error;
    } finally {
      finishRequestDiagnostic(diagnostic, {
        status,
        failure,
        signal,
        timedOut: stalled && !signal?.aborted,
      });
      if (timer) clearTimeout(timer);
      watchdog.abort();
    }
  }

  /** Drop a collected job. Finished jobs also expire on the gateway by themselves. */
  private async forgetVoiceJob(jobId: string): Promise<void> {
    try {
      await this.request(
        'DELETE',
        `/v1/voice/jobs/${encodeURIComponent(jobId)}`,
      );
    } catch {
      // Housekeeping: the transcript is already in the composer.
    }
  }

  async openDictation(sid: string): Promise<WebSocket> {
    const { media_path, ticket } = await this.request<{ media_path: string; ticket: string }>(
      'POST', `/v1/sessions/${encodeURIComponent(sid)}/voice/dictation`,
    );
    const socket = new WebSocket(this.liveVoiceMediaUrl(media_path), ['vis-voice.v1', `vis-ticket.${ticket}`]);
    return new Promise((resolve, reject) => {
      const failed = () => {
        clearTimeout(timer);
        socket.close();
        reject(new Error('Dictation socket ended before the transcript'));
      };
      const timer = setTimeout(failed, 10000);
      socket.onerror = socket.onclose = failed;
      socket.onopen = () => {
        clearTimeout(timer);
        socket.onerror = socket.onclose = null;
        resolve(socket);
      };
    });
  }

  /**
   * Transcribe a recording, SAYING WHERE IT IS the whole way: `uploading` while
   * the bytes travel, then the gateway job's own `queued` / `preparing` /
   * `transcribing` percentage until the text arrives.
   *
   * The dictation used to be one opaque POST that returned the text minutes
   * later — indistinguishable from a hang, and its socket was the only thing
   * holding the result, so a locked screen lost the words.
   */
  async transcribeVoice(
    sid: string,
    wav: Blob,
    opts: {
      onProgress?: (progress: VoiceProgress) => void;
      signal?: AbortSignal;
      engine?: string | null;
    } = {},
  ): Promise<VoiceTranscript> {
    const { onProgress, signal, engine } = opts;
    // A reporting callback is a UI detail; it can never fail a transcription.
    const report = (progress: VoiceProgress) => {
      try {
        onProgress?.(progress);
      } catch {
        /* ignored */
      }
    };
    report({ phase: 'uploading', progress: 0 });
    const accepted = await this.uploadVoice(
      sid,
      wav,
      (percent) => report({ phase: 'uploading', progress: percent }),
      signal,
      engine,
    );
    report({
      phase: accepted.phase ?? 'queued',
      progress: accepted.progress ?? 0,
      engine: accepted.engine,
    });

    // The upload is the only half this client can measure; the rest is PUSHED
    // from the job's own stream, frame by frame, until the terminal one.
    const job = accepted.is_done
      ? accepted
      : await this.voiceJobStream(
          accepted.id,
          (tick) =>
            report({
              phase: tick.phase,
              progress: tick.progress ?? 0,
              engine: tick.engine,
            }),
          signal,
        );
    void this.forgetVoiceJob(job.id);
    if (job.phase === 'failed' || job.error) {
      throw new GatewayError(0, job.error || 'transcription failed');
    }
    const text = job.text ?? '';
    const voiced = job.speech_spans?.reduce((sum, span) => sum + span.end_ms - span.start_ms, 0) ?? 0;
    return !text.trim() && voiced >= 500 ? { text, speechDetected: true } : { text };
  }

  // ── Settings (shared feature-toggle registry, same as TUI) ──────
  /** Last settings payload seen for this gateway — paint it, then revalidate. */
  private settingsQuery(target?: SettingsTarget): string {
    const query = new URLSearchParams({ scope: target?.scope ?? 'global' });
    if (target?.target_id) query.set('target_id', target.target_id);
    return query.toString();
  }

  private settingsKey(kind: string, target?: SettingsTarget, id = ''): string {
    return this.snapshotKey(kind, `${this.settingsQuery(target)}/${id}`);
  }

  cachedSettings(target?: SettingsTarget): SettingsResponse | null {
    const cached = readSnapshot<SettingsResponse>(this.settingsKey('settings', target));
    return this.hasSettingsCatalogRevision(cached) ? cached : null;
  }

  /** Register paired identities with the primary; its durable order is authoritative. */
  async machineOrder(ids: string[], signal?: AbortSignal): Promise<string[]> {
    if (this.isMember) return ids;
    const response = await this.request<{ machine_ids: string[] }>(
      'POST',
      '/v1/machines/order',
      { machine_ids: ids },
      signal,
    );
    if (
      !Array.isArray(response.machine_ids) ||
      response.machine_ids.some((id) => typeof id !== 'string')
    )
      throw new Error('Invalid machine order response');
    return response.machine_ids;
  }

  async settings(
    signal?: AbortSignal,
    target?: SettingsTarget,
    contextSessionId?: string,
  ): Promise<SettingsResponse> {
    // Naming the open session marks the rows its own scopes decide (`overridden_by`).
    const context = contextSessionId
      ? `&context_session_id=${encodeURIComponent(contextSessionId)}`
      : '';
    const response = await this.request<SettingsResponse>(
      'GET',
      `/v1/settings?channel=all&${this.settingsQuery(target)}${context}`,
      undefined,
      signal,
    );
    this.cacheSettingsCatalog(response, target);
    return response;
  }

  /**
   * One toggle by id, exactly as it was last seen. The composer footer paints
   * this on its FIRST frame: without it the reasoning chip is simply absent
   * until a round trip lands, on every session open, for a value that changes
   * once in a blue moon.
   */
  cachedSetting(id: string, target?: SettingsTarget): Toggle | null {
    return readSnapshot<Toggle>(this.settingsKey('setting', target, id));
  }

  /** Read and cache one setting without asking for the full catalog. */
  async setting(id: string, signal?: AbortSignal, target?: SettingsTarget): Promise<Toggle> {
    const item = (await this.readSettingsItems([id], [], target, signal))?.[id];
    if (item?.setting?.id !== id) {
      const status = item?.status ?? 502;
      throw new GatewayError(status, errorText(item, status), item);
    }
    if (!signal?.aborted) writeSnapshot(this.settingsKey('setting', target, id), item.setting);
    return item.setting;
  }

  private async readSettingsItems(
    ids: readonly string[], globalIds: readonly string[], target?: SettingsTarget, signal?: AbortSignal,
  ): Promise<Record<string, { setting?: Toggle; status?: number; error?: unknown }>> {
    const query = new URLSearchParams(this.settingsQuery(target));
    if (ids.length) query.set('ids', ids.join(','));
    if (globalIds.length) query.set('global_ids', globalIds.join(','));
    const { items } = await this.request<{ items: Record<string, { setting?: Toggle; status?: number; error?: unknown }> }>(
      'GET', `/v1/settings?${query}`, undefined, signal,
    );
    return items;
  }

  async settingsItems(
    ids: readonly string[], globalIds: readonly string[], target: SettingsTarget, signal?: AbortSignal,
  ): Promise<Partial<Record<string, Toggle>>> {
    const items = await this.readSettingsItems(ids, globalIds, target, signal);
    const rows: Partial<Record<string, Toggle>> = {};
    const globals = new Set(globalIds);
    for (const id of [...ids, ...globalIds]) {
      const row = items?.[id]?.setting;
      if (!row || row.id !== id) continue;
      rows[id] = row;
      if (!signal?.aborted) writeSnapshot(this.settingsKey('setting', globals.has(id) ? undefined : target, id), row);
    }
    return rows;
  }

  async setSetting(
    id: string,
    action: 'toggle' | 'cycle' | 'value' | 'inherit',
    value?: SettingValue,
    target?: SettingsTarget,
  ): Promise<Toggle> {
    const updated = await this.request<Toggle>('POST', '/v1/settings', {
      id,
      action,
      value,
      scope: target?.scope ?? 'global',
      target_id: target?.target_id,
    });
    // The by-id seed the composer reads is the same fact, so keep it in step —
    // otherwise cycling reasoning effort here would repaint the OLD word on the
    // next open until the revalidation landed.
    writeSnapshot(this.settingsKey('setting', target, id), updated);
    // Patch the one toggle that changed instead of dropping the snapshot, so
    // reopening the dialog paints the NEW value rather than a blank sheet.
    const cached = this.cachedSettings(target);
    if (cached) {
      writeSnapshot(this.settingsKey('settings', target), {
        ...cached,
        groups: (cached.groups ?? []).map((group) => ({
          ...group,
          toggles: replaceSetting(group.toggles, updated),
        })),
      });
    }
    for (const receive of settingListeners.get(this.base) ?? []) receive(updated);
    return updated;
  }

  /**
   * Plays ONE slot value of a presets row on the gateway machine, before it is saved.
   * For a built-in preset, the value is the id of that preset. Nothing is saved.
   */
  previewSetting(id: string, slot: string, value: string, signal?: AbortSignal): Promise<SettingPreviewResult> {
    return this.request<SettingPreviewResult>(
      'POST',
      `/v1/settings/${encodeURIComponent(id)}/preview`,
      { slot, value },
      signal,
    );
  }

  /**
   * Run trusted extension code again where `target` runs. Machine settings reload
   * machine extensions only. Reading the catalog with `settings` never runs extension
   * code. Gateways without this route answer 404.
   *
   * A reload can change the provider fleet even when some extensions fail, so the
   * router cache goes stale whatever the outcome.
   */
  async reloadExtensions(target?: SettingsTarget): Promise<ExtensionReload> {
    let reloadId: string | undefined;
    try {
      const reload = await this.request<ExtensionReload>('POST', '/v1/extensions/reload', {
        scope: target?.scope ?? 'global',
        target_id: target?.target_id,
      });
      reloadId = reload.reload_id;
      return reload;
    } finally {
      this.extensionsReloaded(reloadId, target?.scope === 'session' ? target.target_id : undefined);
    }
  }

  private hasSettingsCatalogRevision(data: SettingsResponse | null): data is SettingsResponse {
    return (
      !!data &&
      Array.isArray(data.groups) &&
      typeof data.revision === 'string' &&
      !!data.revision.trim()
    );
  }

  private cacheSettingsCatalog(saved: SettingsResponse, target?: SettingsTarget): void {
    if (!this.hasSettingsCatalogRevision(saved))
      throw new GatewayError(
        INCOMPATIBLE_STATUS,
        'This machine returned an invalid settings catalog. Update the gateway and reconnect.',
      );
    writeSnapshot(this.settingsKey('settings', target), saved);
    for (const group of saved.groups) {
      for (const setting of flattenSettings(group.toggles)) {
        writeSnapshot(this.settingsKey('setting', target, setting.id), setting);
      }
    }
  }

  // ── Automations: prompts that run on a schedule or a webhook ────

  /**
   * Whether THIS gateway last answered `/v1/automations`: true or false, or null
   * before its first answer. The Settings band paints from it, so it does not
   * appear a round trip after the bands around it.
   */
  isAutomationsAvailable(): boolean | null {
    return readSnapshot<boolean>(this.snapshotKey('automations-available'));
  }

  async automations(signal?: AbortSignal): Promise<AutomationList> {
    const key = this.snapshotKey('automations-available');
    try {
      const list = await this.request<AutomationList>('GET', '/v1/automations', undefined, signal);
      writeSnapshot(key, Array.isArray(list?.automations));
      return list;
    } catch (error) {
      // An older gateway answers 404/501 again tomorrow; a lost network says nothing.
      if (error instanceof GatewayError && (error.status === 404 || error.status === 501))
        writeSnapshot(key, false);
      throw error;
    }
  }

  createAutomation(input: AutomationInput): Promise<Automation> {
    return this.request('POST', '/v1/automations', input);
  }

  automationRuns(automationId: string, signal?: AbortSignal): Promise<AutomationRunList> {
    const query = new URLSearchParams({ automation_id: automationId, limit: '20' });
    return this.request('GET', `/v1/automations/runs?${query}`, undefined, signal);
  }

  updateAutomation(automationId: string, changes: AutomationPatch): Promise<Automation> {
    return this.request('PATCH', `/v1/automations/${encodeURIComponent(automationId)}`, changes);
  }

  runAutomation(automationId: string): Promise<AutomationRun> {
    return this.request('POST', `/v1/automations/${encodeURIComponent(automationId)}/run`, {});
  }

  /** The only answer that carries a secret value. No other route reads it back. */
  createAutomationSecret(
    automationId: string,
    kind: AutomationSecretKind,
  ): Promise<AutomationSecret> {
    return this.request('POST', `/v1/automations/${encodeURIComponent(automationId)}/secrets`, {
      kind,
    });
  }

  deleteAutomation(automationId: string): Promise<unknown> {
    return this.request('DELETE', `/v1/automations/${encodeURIComponent(automationId)}`);
  }

  // ── Gateway-owned MCP servers ───────────────────────────────────

  /**
   * Last server list seen for THIS gateway — paint it, then revalidate.
   *
   * The panel opened on `null` every single time, so every visit to Settings
   * flashed an empty MCP band and moved the panels under it when the rows
   * landed. A row carries no secret — `McpServer` is the sanitized spec, env
   * and headers stay on the machine — so the answer from the last visit is the
   * honest first frame.
   */
  cachedMcpServers(target?: SettingsTarget): McpServer[] | null {
    return readSnapshot<McpServer[]>(this.settingsKey('mcp-servers', target));
  }

  async mcpServers(signal?: AbortSignal, target?: SettingsTarget): Promise<McpServer[]> {
    const servers =
      (await this.request<McpServersResponse>('GET', `/v1/mcp/servers?${this.settingsQuery(target)}`, undefined, signal))
        .servers ?? [];
    writeSnapshot(this.settingsKey('mcp-servers', target), servers);
    return servers;
  }

  /**
   * Keep the seed in step with a row this device just changed, so reopening the
   * panel paints what the press did instead of the state before it.
   */
  private rememberMcpServer(server: McpServer, target?: SettingsTarget): McpServer {
    const held = this.cachedMcpServers(target);
    if (held)
      writeSnapshot(
        this.settingsKey('mcp-servers', target),
        held.some((row) => row.name === server.name)
          ? held.map((row) => (row.name === server.name ? server : row))
          : [...held, server],
      );
    return server;
  }

  async saveMcpServer(
    name: string,
    server: McpServerInput,
    target?: SettingsTarget,
    keep?: McpKeep,
  ): Promise<McpServer> {
    return this.rememberMcpServer(
      await this.request<McpServer>('POST', '/v1/mcp/servers', { name, server, ...keep, ...target }), target,
    );
  }

  async setMcpServerEnabled(name: string, enabled: boolean, target?: SettingsTarget): Promise<McpServer> {
    return this.rememberMcpServer(
      await this.request<McpServer>(
        'POST',
        `/v1/mcp/servers/${encodeURIComponent(name)}/actions/enable`,
        { enabled, ...target },
      ), target,
    );
  }

  async deleteMcpServer(name: string, target?: SettingsTarget): Promise<void> {
    await this.request('DELETE', `/v1/mcp/servers/${encodeURIComponent(name)}?${this.settingsQuery(target)}`);
    const held = this.cachedMcpServers(target);
    if (held)
      writeSnapshot(
        this.settingsKey('mcp-servers', target),
        held.filter((row) => row.name !== name),
      );
  }

  // Kill/start are RUNTIME ops, not config edits: they work for hand-written
  // servers too, because stopping a runaway child process is not rewriting
  // somebody's `vis.yml`. A kill holds until `startMcpServer`.
  async killMcpServer(name: string): Promise<McpServer> {
    return this.rememberMcpServer(
      await this.request<McpServer>(
        'POST',
        `/v1/mcp/servers/${encodeURIComponent(name)}/actions/kill`,
      ),
    );
  }

  async startMcpServer(name: string): Promise<McpServer> {
    return this.rememberMcpServer(
      await this.request<McpServer>(
        'POST',
        `/v1/mcp/servers/${encodeURIComponent(name)}/actions/start`,
      ),
    );
  }

  // Tokens and PKCE stay here on the paired gateway. Every client takes the
  // loopback callback: a phone's native receiver binds that port and opens the
  // browser itself; web/TUI clients use it directly. No relay option.
  // A scoped server signs in from its own settings target; the tokens stay the machine's.
  async mcpAuthStart(name: string, target?: SettingsTarget): Promise<McpAuthFlow> {
    return this.request<McpAuthFlow>(
      'POST',
      `/v1/mcp/servers/${encodeURIComponent(name)}/auth/start`,
      { callback_mode: 'loopback', ...target },
    );
  }

  async mcpAuthComplete(name: string, flowId: string, input: string): Promise<McpAuthFlow> {
    return this.request<McpAuthFlow>(
      'POST',
      `/v1/mcp/servers/${encodeURIComponent(name)}/auth/complete`,
      { flow_id: flowId, input },
    );
  }

  async mcpAuthPoll(name: string, flowId: string): Promise<McpAuthFlow> {
    return this.request<McpAuthFlow>(
      'POST',
      `/v1/mcp/servers/${encodeURIComponent(name)}/auth/poll`,
      { flow_id: flowId },
    );
  }

  async mcpAuthCancel(name: string, flowId: string): Promise<void> {
    await this.request('POST', `/v1/mcp/servers/${encodeURIComponent(name)}/auth/cancel`, {
      flow_id: flowId,
    });
  }

  async mcpAuthLogout(name: string, target?: SettingsTarget): Promise<McpAuthStatus> {
    return this.request<McpAuthStatus>(
      'POST',
      `/v1/mcp/servers/${encodeURIComponent(name)}/auth/logout`,
      { ...target },
    );
  }

  // The target lets an edit that leaves the credentials blank probe with the stored ones.
  async testMcpServer(
    name: string,
    server: McpServerInput,
    target?: SettingsTarget,
    keep?: McpKeep,
  ): Promise<McpTestResult> {
    return this.request<McpTestResult>('POST', '/v1/mcp/servers/actions/test', {
      name,
      server,
      ...keep,
      ...target,
    });
  }

  /** The proxy of this gateway for private links, or null when the app opens links as before. */
  async privateLinkRoute(signal?: AbortSignal): Promise<PrivateLinkRoute | null> {
    if (this.isMember) return null;
    const answer = await this.request<ProxyAnswer>('GET', '/v1/proxy', undefined, signal);
    return privateLinkRoute(answer, this.base, this.token);
  }

  // ── Router: providers, models, auth ─────────────────────────────
  // `/v1/router` is the WHOLE picker payload in one call — the same one the
  // TUI's router dialog renders. Auth is driven step-by-step over HTTP: the
  // daemon owns the PKCE verifier, the device code, and the credential file,
  // so no token ever reaches this device.
  //
  // Assembling that payload costs the daemon a real auth/limits probe per
  // provider (seconds on a cold gateway), so the answer is cached here for
  // ROUTER_TTL_MS, shared by every screen, and
  // served stale-while-revalidating: opening the picker paints instantly and
  // any refresh lands underneath. Every mutation below drops the entry.

  /**
   * Cached rows at ANY age — paint these first, then revalidate.
   *
   * The memory map is the hot layer; the snapshot under it is all a COLD start
   * has. Without it every relaunch opened Providers on `Checking provider
   * sign-in…` for a payload that only moves when somebody signs in or out.
   */
  cachedRouter(contextSessionId?: string): RouterProvider[] | null {
    // A session context paints the machine rows until its own read lands.
    const own = contextSessionId
      ? routerCache.get(routerKey(this.base, contextSessionId))?.rows
      : undefined;
    return (
      own ??
      routerCache.get(this.base)?.rows ??
      readSnapshot<RouterProvider[]>(this.snapshotKey('router'))
    );
  }

  /** Switching sessions must not restart the clock on a cached reading. */
  routerRefreshAt(contextSessionId?: string): number {
    const entry = routerCache.get(routerKey(this.base, contextSessionId));
    return entry ? entry.at + ROUTER_TTL_MS : 0;
  }

  isRouterFresh(contextSessionId?: string): boolean {
    return this.routerRefreshAt(contextSessionId) > Date.now();
  }

  /** Forget the cached fleet so the next read re-probes the daemon. */
  invalidateRouter(): void {
    for (const key of routerKeys(this.base)) {
      routerCache.delete(key);
      routerInflight.delete(key);
    }
    // The seed goes with it: a provider just signed out of must never paint as
    // signed in on the next open, which is exactly what a kept snapshot would
    // do until the re-probe landed.
    snapshots.delete(this.snapshotKey('router'));
  }

  /**
   * Read the fleet again after an extension reload, and give the rows to mounted
   * provider lists. Settings and the `extensions.reloaded` event both end here.
   *
   * A session reload refreshes only the providers for that session. A `reloadId` that was seen before is skipped.
   *
   * The read asks live only the providers that the reload added or changed, so
   * its cost does not grow with the fleet. Until it lands, the old rows still
   * paint but no longer count as fresh.
   */
  extensionsReloaded(reloadId?: string, sessionId?: string): void {
    const key = this.base;
    if (reloadId) {
      const seen = seenReloads.get(key) ?? [];
      if (seen.includes(reloadId)) return;
      seenReloads.set(key, [...seen, reloadId].slice(-SEEN_RELOADS_LIMIT));
    }
    for (const receive of extensionReloadListeners.get(key) ?? []) receive(sessionId);
    // Session context rows go stale too. Their lists read them again on this refresh.
    for (const stale of sessionId ? [routerKey(key, sessionId)] : routerKeys(key)) {
      const entry = routerCache.get(stale);
      if (entry) routerCache.set(stale, { ...entry, at: 0 });
      // A read that started before the reload can carry the old fleet.
      routerInflight.delete(stale);
    }
    void this.router(undefined, { probe: 'changed', contextSessionId: sessionId })
      .then((rows) => {
        for (const receive of routerRefreshListeners.get(key) ?? []) receive(rows, sessionId);
      })
      .catch(() => undefined);
  }

  /** A client saved a setting on this gateway: mounted settings views read it again. */
  settingsChanged(): void {
    for (const receive of [...(settingsChangedListeners.get(this.base) ?? [])]) receive();
  }

  /**
   * The provider fleet. The gateway reuses its good checks of the last minutes.
   * `probe: 'changed'` asks live only the providers without a verdict for their current
   * definition, and `probe: 'all'` asks every one. `force` skips the cache of this client.
   * `live` accepts a cached or shared answer only when it came from a full read.
   */
  async router(
    signal?: AbortSignal,
    opts?: { force?: boolean; probe?: 'changed' | 'all'; live?: boolean; contextSessionId?: string },
  ): Promise<RouterProvider[]> {
    const context = opts?.contextSessionId;
    const key = routerKey(this.base, context);
    const changedOnly = opts?.probe === 'changed';
    const askAll = opts?.probe === 'all';
    // A refresh leaves the other sessions and the last good snapshot intact.
    // Credential and fleet mutations invalidate them explicitly.
    if (!opts?.force && !opts?.probe) {
      const entry = routerCache.get(key);
      if (entry && Date.now() - entry.at < ROUTER_TTL_MS && (entry.live || !opts?.live))
        return entry.rows;
    }

    // One shared request per gateway: three screens opening at once cost the
    // daemon one probe, and an aborted caller never cancels the others. A live
    // read does not join a partial one, and `all` joins only another `all`.
    let inflight = routerInflight.get(key);
    if (inflight && (opts?.live || opts?.force) && !liveRouterReads.has(inflight)) inflight = undefined;
    if (inflight && askAll && !fullRouterReads.has(inflight)) inflight = undefined;
    if (!inflight) {
      const at = Date.now();
      const path = withContextSession(opts?.probe ? `/v1/router?probe=${opts.probe}` : '/v1/router', context);
      const read: Promise<RouterProvider[]> = this.request<{ providers: RouterProvider[] }>('GET', path)
        .then((response) => {
          const rows = response.providers;
          if (!Array.isArray(rows)) throw new Error('Gateway returned no provider list.');
          // A newer read replaced this one, for example after an extension reload.
          if (routerInflight.get(key) !== read) return rows;
          routerCache.set(key, { at, rows, live: !changedOnly });
          // The cold-start seed holds machine rows only.
          if (!context) writeSnapshot(this.snapshotKey('router'), rows);
          return rows;
        })
        .finally(() => {
          if (routerInflight.get(key) === read) routerInflight.delete(key);
        });
      if (!changedOnly) liveRouterReads.add(read);
      if (askAll) fullRouterReads.add(read);
      inflight = read;
      routerInflight.set(key, inflight);
    }
    // The shared request is deliberately NOT tied to one caller's signal:
    // callers check `signal.aborted` after awaiting instead.
    void signal;
    return inflight;
  }

  // ── Fleet membership ────────────────────────────────────────────
  //
  // Adding a provider is a DAEMON operation: config and credentials live on the
  // machine that talks to the model, so the phone names a preset and the
  // gateway writes it. No key ever travels on these two calls.

  /**
   * Provider presets this machine can still add. The daemon answers with what
   * is NOT configured yet, so the picker can never offer a duplicate.
   */
  async providerPresets(signal?: AbortSignal): Promise<ProviderPreset[]> {
    const response = await this.request<{ presets?: ProviderPreset[] }>(
      'GET',
      '/v1/provider-presets',
      undefined,
      signal,
    );
    return response.presets ?? [];
  }

  /**
   * Put a preset into this machine's fleet. `baseUrl` only means anything for a
   * LOCAL preset, whose address the user owns. The answer IS the new fleet, so
   * the caller repaints from it instead of racing a second read.
   */
  async addProvider(providerId: string, baseUrl?: string, custom?: Pick<ProviderPreset, 'models' | 'api_style'>): Promise<RouterProvider[]> {
    const response = await this.request<{ providers: RouterProvider[] }>('POST', '/v1/providers', {
      id: providerId,
      base_url: baseUrl,
      api_style: custom?.api_style,
      models: custom?.models,
    });
    this.invalidateRouter();
    return response.providers;
  }

  /**
   * Drop a provider AND its stored credential, and answer with the fleet that
   * remains.
   */
  async removeProvider(providerId: string): Promise<RouterProvider[]> {
    const response = await this.request<{ providers: RouterProvider[] }>(
      'DELETE',
      `/v1/providers/${encodeURIComponent(providerId)}`,
    );
    this.invalidateRouter();
    return response.providers;
  }

  /**
   * Set the default thinking of sessions on `provider`. `setting` is
   * `reasoning_level` or `reasoning_effort`; a null `value` removes the default.
   * A session that has its own value keeps it.
   */
  async setProviderThinking(
    provider: string,
    setting: 'reasoning_level' | 'reasoning_effort',
    value: string | null,
  ): Promise<void> {
    await this.request<{ providers: RouterProvider[] }>('PATCH', '/v1/router', {
      role: 'thinking',
      provider,
      setting,
      value: value ?? '',
    });
    this.invalidateRouter();
  }

  /**
   * This session's pinned provider/model as last seen — the header chip's first
   * frame. `null` here means BOTH "no pin" and "never read"; either way the
   * fetch below is still issued and reconciles on top.
   *
   * The session LIST already carries `model_pref` per row (the gateway soul
   * reads it off the same `session_soul` row), so `seedSessionModels` normally
   * fills this before a session is ever opened; the cached list is the fallback
   * for a seed evicted from the snapshot store.
   */
  cachedSessionModel(sid: string): SessionModelPair {
    const seeded = readSnapshot<NonNullable<SessionModelPair>>(this.snapshotKey('model', sid));
    if (seeded) return seeded;
    return this.cachedSessions()?.find((row) => row.id === sid)?.model_pref ?? null;
  }

  /**
   * Record each row's pin as the per-session seed. Rows without one only clear a
   * seed that exists, so an unpinned fleet does not fill the snapshot store with
   * nulls it would then have to persist.
   */
  private seedSessionModels(rows: Session[]): void {
    for (const row of rows) {
      if (!row?.id) continue;
      const key = this.snapshotKey('model', row.id);
      const pref = row.model_pref ?? null;
      if (pref || readSnapshot<NonNullable<SessionModelPair>>(key)) writeSnapshot(key, pref);
    }
  }

  private sessionModelReadKey(sid: string): string {
    return `${this.snapshotKey('model', sid)}\u0000${this.token ?? ''}`;
  }

  cachedCreationControls(sid: string): CreationControls | null {
    return creationControls.get(this.sessionModelReadKey(sid)) ?? null;
  }

  private readSessionModel(sid: string, signal?: AbortSignal): Promise<SessionModel | null> {
    const key = this.sessionModelReadKey(sid);
    return sharedRead(sessionModelReads, key, () => this.request<{ model_settings: SessionModel }>(
      'GET', `/v1/sessions/${encodeURIComponent(sid)}?include=model`,
    ).then(({ model_settings }) => {
      this.noteSessionDefaultModel(sid, model_settings.default ?? null);
      return model_settings;
    }), signal);
  }

  noteSessionDefaultModel(sid: string, pref: SessionModelPair): SessionModelPair {
    const key = this.snapshotKey('model-default', sid);
    const fallback = pref?.model ? pref : null;
    if (fallback || readSnapshot<NonNullable<SessionModelPair>>(key)) writeSnapshot(key, fallback);
    return fallback ?? this.cachedDefaultModel();
  }

  async sessionModel(sid: string, signal?: AbortSignal): Promise<SessionModelPair> {
    return (await this.readSessionModel(sid, signal))?.model ?? null;
  }

  /**
   * Record a pin this client did NOT write — the gateway's own
   * `session.model_updated` broadcast, raised whenever ANOTHER surface repoints
   * the same session (the TUI picker, a second device, an embedded caller).
   *
   * The gateway is the ONE writer of the pin, so the snapshot has to follow its
   * broadcast: it is the header chip's first frame, and leaving it stale paints
   * a reopened session with a model that session no longer runs on.
   *
   * Blank provider AND model = the override was cleared (the gateway labels a
   * cleared pref as empty strings), so store `null` — the chip then falls back
   * to the gateway default instead of rendering an empty pin.
   */
  noteSessionModel(sid: string, pref: SessionModelUpdatedPayload | null): SessionModelPair {
    const provider = pref?.provider?.trim();
    const model = pref?.model?.trim();
    const account = pref?.account?.trim();
    const next = provider && model ? { provider, model, ...(account ? { account } : {}) } : null;
    writeSnapshot(this.snapshotKey('model', sid), next);
    return next;
  }

  // A new session may have a project route. Never flash the gateway route while it loads.
  cachedDefaultModel(sid?: string): SessionModelPair {
    return readSnapshot<NonNullable<SessionModelPair>>(this.snapshotKey('model-default', sid));
  }

  /**
   * The DEFAULT provider+model — what a session with no pin actually runs on.
   * `sessionModel` answers only the explicit pin (null for "default"), so any
   * surface that names the live model needs this fallback.
   *
   * With `sid`, the session's own model settings come first. A project
   * `.vis/config.yml` overlay can set that session's default, and the gateway
   * default does not show it (issue #311). A failed read, or a gateway that names
   * no session default, falls back to the gateway default.
   *
   * The gateway default rides `/v1/router`, which is a real auth/limits probe per
   * provider on a cold daemon — seconds. Hence the snapshot: the chip names the
   * model at once and this answer only ever corrects it.
   */
  async defaultModel(signal?: AbortSignal, sid?: string): Promise<SessionModelPair> {
    // A guest gets no model settings, so these reads have nothing to ask.
    if (this.isMember) return null;
    if (sid) {
      const own = await this.readSessionModel(sid, signal).then(
        (response) => response?.default,
        () => undefined,
      );
      if (signal?.aborted) throw signal.reason;
      if (own?.model) return own;
    }
    const rows = await this.router(signal);
    const row =
      rows.find((p) => p.is_default && p.default_model) ?? rows.find((p) => p.default_model);
    if (!row?.default_model) return null;
    const pref = { provider: row.id, model: row.default_model };
    writeSnapshot(this.snapshotKey('model-default'), pref);
    return pref;
  }

  /** `account` pins one account the person chose; without it the router picks. */
  async setSessionModel(
    sid: string,
    provider: string,
    model: string,
    account?: string,
  ): Promise<SessionModelPair> {
    const response = await this.request<{ model?: NonNullable<SessionModelPair> }>(
      'PATCH',
      `/v1/sessions/${encodeURIComponent(sid)}/model`,
      account ? { provider, model, account } : { provider, model },
    );
    const pref = response.model ?? null;
    writeSnapshot(this.snapshotKey('model', sid), pref);
    return pref;
  }

  /** Auto: drop the pin, so the gateway router picks the model and the account. */
  async clearSessionModel(sid: string): Promise<null> {
    await this.request('PATCH', `/v1/sessions/${encodeURIComponent(sid)}/model`, { provider: null, model: null });
    writeSnapshot(this.snapshotKey('model', sid), null);
    return null;
  }

  /**
   * Begin OAuth. Device and reachable browser callbacks finish through polling. A
   * `contextSessionId` signs in the provider of that session's project (#410).
   */
  startProviderAuth(
    providerId: string,
    contextSessionId?: string,
    purpose?: AuthPurpose,
    account?: string,
  ): Promise<AuthFlow> {
    return this.request<AuthFlow>(
      'POST',
      withContextSession(providerPath(providerId, account, 'auth/start'), contextSessionId),
      purpose ? { purpose } : undefined,
    );
  }

  /** Add an account with the label the person gave it. It starts signed out, last in order. */
  async addProviderAccount(providerId: string, label: string): Promise<ProviderAccount> {
    const account = await this.request<ProviderAccount>(
      'POST',
      `/v1/providers/${encodeURIComponent(providerId)}/accounts`,
      { label },
    );
    this.invalidateRouter();
    return account;
  }

  private finishProviderAuth(verdict: AuthVerdict): AuthVerdict {
    if (verdict?.status !== 'pending') this.invalidateRouter();
    if (verdict?.status === 'ok') {
      for (const receive of providerAuthListeners.get(this.base) ?? []) receive();
    }
    return verdict;
  }

  /** Sign one chosen account out. Other accounts of the provider keep their sign-in. */
  async logoutProviderAccount(providerId: string, account: string): Promise<AuthVerdict> {
    const verdict = await this.request<AuthVerdict>(
      'POST',
      providerPath(providerId, account, 'logout'),
      {},
    );
    return this.finishProviderAuth(verdict);
  }

  /** The limits report of one chosen account. The provider row keeps its own report. */
  async providerAccountLimits(
    providerId: string,
    account: string,
    signal?: AbortSignal,
  ): Promise<ProviderLimits> {
    const response = await this.request<{ report?: ProviderLimits }>(
      'GET',
      providerPath(providerId, account, 'limits'),
      undefined,
      signal,
    );
    return response.report ?? {};
  }

  /** End the Alibaba Cloud sign-in that reads this plan's quota. The API key stays. */
  async disconnectProviderConsole(providerId: string): Promise<AuthVerdict> {
    const verdict = await this.request<AuthVerdict>(
      'POST',
      `/v1/providers/${encodeURIComponent(providerId)}/logout`,
      { purpose: 'console' },
    );
    return this.finishProviderAuth(verdict);
  }

  async completeProviderAuth(
    providerId: string,
    flowId: string,
    redirectUrl: string,
    account?: string,
  ): Promise<AuthVerdict> {
    const verdict = await this.request<AuthVerdict>(
      'POST',
      providerPath(providerId, account, 'auth/complete'),
      { flow_id: flowId, redirect_url: redirectUrl },
    );
    return this.finishProviderAuth(verdict);
  }

  /** Finish an `api-key` flow: the DAEMON persists the key in its own config. */
  async submitProviderKey(
    providerId: string,
    flowId: string,
    apiKey: string,
    fields: Record<string, string> = {},
    account?: string,
  ): Promise<AuthVerdict> {
    const verdict = await this.request<AuthVerdict>(
      'POST',
      providerPath(providerId, account, 'auth/complete'),
      { ...fields, flow_id: flowId, api_key: apiKey },
    );
    return this.finishProviderAuth(verdict);
  }

  /** Answer `confirm-account` with the person's choice: the same account, or a new one. */
  async confirmProviderAccount(
    providerId: string,
    flowId: string,
    confirm: 'same' | 'new',
    account?: string,
  ): Promise<AuthVerdict> {
    const verdict = await this.request<AuthVerdict>(
      'POST',
      providerPath(providerId, account, 'auth/complete'),
      { flow_id: flowId, confirm },
    );
    return this.finishProviderAuth(verdict);
  }

  async pollProviderAuth(providerId: string, flowId: string, account?: string): Promise<AuthVerdict> {
    const verdict = await this.request<AuthVerdict>(
      'POST',
      providerPath(providerId, account, 'auth/poll'),
      { flow_id: flowId },
    );
    return this.finishProviderAuth(verdict);
  }

  cancelProviderAuth(providerId: string, flowId: string, account?: string): Promise<AuthVerdict> {
    return this.request<AuthVerdict>(
      'POST',
      providerPath(providerId, account, 'auth/cancel'),
      { flow_id: flowId },
    );
  }

  /**
   * Re-probe ONE provider's auth state live (`GET /v1/providers/:id/status`).
   *
   * The fleet answer is cached for minutes; a status check is the user asking
   * "is this still signed in RIGHT NOW", so it bypasses that cache and folds
   * the fresh verdict back into the cached row — no full re-probe of every
   * provider, and no screen left painting the stale dot.
   */
  async providerStatus(
    providerId: string,
    signal?: AbortSignal,
    contextSessionId?: string,
  ): Promise<ProviderStatus> {
    const response = await this.request<{ status?: ProviderStatus }>(
      'GET',
      withContextSession(`/v1/providers/${encodeURIComponent(providerId)}/status`, contextSessionId),
      undefined,
      signal,
    );
    const status = response.status;
    if (!status) throw new Error(`Provider status response is missing status for ${providerId}`);
    this.mergeCachedProvider(providerId, { status }, contextSessionId);
    return status;
  }

  /** Live quota report for one provider (`GET /v1/providers/:id/limits`). */
  async providerLimits(
    providerId: string,
    signal?: AbortSignal,
    contextSessionId?: string,
  ): Promise<ProviderLimits> {
    const response = await this.request<{ report?: ProviderLimits }>(
      'GET',
      withContextSession(`/v1/providers/${encodeURIComponent(providerId)}/limits`, contextSessionId),
      undefined,
      signal,
    );
    const limits = response.report ?? {};
    this.mergeCachedProvider(providerId, { limits }, contextSessionId);
    for (const receive of providerLimitsListeners.get(routerKey(this.base, contextSessionId)) ?? []) receive(providerId, limits);
    return limits;
  }

  /** Share live quota reads with mounted provider views on this gateway. */
  onProviderLimits(receive: (providerId: string, limits: ProviderLimits) => void, contextSessionId?: string): () => void {
    const key = routerKey(this.base, contextSessionId);
    let listeners = providerLimitsListeners.get(key);
    if (!listeners) {
      listeners = new Set();
      providerLimitsListeners.set(key, listeners);
    }
    listeners.add(receive);
    return () => {
      listeners.delete(receive);
      if (!listeners.size) providerLimitsListeners.delete(key);
    };
  }

  private providerResetKey(providerId: string, accountId: string): string {
    return `vis.provider-reset:${JSON.stringify([this.base, providerId, accountId])}`;
  }

  hasPendingProviderReset(providerId: string, accountId: string): boolean {
    try {
      return !!localStorage.getItem(this.providerResetKey(providerId, accountId));
    } catch {
      return false;
    }
  }

  /** Persist BEFORE sending: an uncertain response must never become another spend. */
  async consumeProviderResetCredit(
    providerId: string,
    accountId: string,
  ): Promise<ProviderResetOutcome> {
    if (!providerId.trim() || !accountId.trim())
      throw new Error('Select an authenticated account first.');
    const key = this.providerResetKey(providerId, accountId);
    const pending = providerResetInflight.get(key);
    if (pending) return pending;
    let idempotencyKey: string;
    try {
      idempotencyKey = localStorage.getItem(key) || randomUuid();
      localStorage.setItem(key, idempotencyKey);
    } catch {
      throw new Error('Cannot safely save a reset attempt on this device. No reset was requested.');
    }
    const attempt = (async () => {
      try {
        const result = await this.request<{ outcome?: ProviderResetOutcome }>(
          'POST',
          `/v1/providers/${encodeURIComponent(providerId)}/reset-credits/consume`,
          { account_id: accountId, idempotency_key: idempotencyKey },
        );
        if (
          !result.outcome ||
          !['reset', 'nothing_to_reset', 'no_credit', 'already_redeemed'].includes(result.outcome)
        ) {
          throw new Error(
            'Reset could not be confirmed. Retry the same request to check its result.',
          );
        }
        localStorage.removeItem(key);
        return result.outcome;
      } finally {
        this.invalidateRouter();
        providerResetInflight.delete(key);
      }
    })();
    providerResetInflight.set(key, attempt);
    return attempt;
  }

  /** Keep the shared router cache honest after a single-provider re-probe. */
  private mergeCachedProvider(
    providerId: string,
    patch: Partial<RouterProvider>,
    contextSessionId?: string,
  ): void {
    const key = routerKey(this.base, contextSessionId);
    const entry = routerCache.get(key);
    if (!entry) return;
    routerCache.set(key, {
      ...entry,
      rows: entry.rows.map((row) => (row.id === providerId ? { ...row, ...patch } : row)),
    });
  }

  async slashes(sid: string, signal?: AbortSignal): Promise<SlashCommand[]> {
    const response = await this.request<{ slashes: { commands: SlashCommand[] } }>(
      'GET',
      `/v1/sessions/${encodeURIComponent(sid)}?include=slashes&channel=web`,
      undefined,
      signal,
    );
    return response.slashes.commands;
  }

  /**
   * The prompt audit of a session: each variant of its system prompt part by part, the
   * baseline that a person accepted, and the decisions about those parts. The route also
   * names the auditor session once route 5 made one.
   */
  promptAudit(sid: string, signal?: AbortSignal): Promise<PromptAuditState> {
    return this.request(
      'GET',
      `/v1/sessions/${encodeURIComponent(sid)}/prompt-audit`,
      undefined,
      signal,
    );
  }

  /** One verdict about one part. The gateway marks it as the agent's or the person's. */
  promptAuditDecision(
    sid: string,
    input: { variant: string; key: string; verdict: PromptAuditVerdict; note?: string },
  ): Promise<PromptAuditDecision> {
    return this.request('POST', `/v1/sessions/${encodeURIComponent(sid)}/prompt-audit/decisions`, input);
  }

  /** Close one decision with the commit that applied it, or the reason it is dropped. */
  promptAuditResolve(sid: string, id: string, note: string): Promise<PromptAuditDecision> {
    return this.request(
      'POST',
      `/v1/sessions/${encodeURIComponent(sid)}/prompt-audit/decisions/${encodeURIComponent(id)}/resolve`,
      { note },
    );
  }

  /** Write the current parts of every variant as the baseline that a person audited. */
  promptAuditAccept(sid: string, note?: string): Promise<{ variants: string[] }> {
    return this.request('POST', `/v1/sessions/${encodeURIComponent(sid)}/prompt-audit/accept`, note ? { note } : {});
  }

  /** The auditor session of this audit: made once, the same one after that. */
  promptAuditAuditor(sid: string): Promise<{ session_id: string }> {
    return this.request('POST', `/v1/sessions/${encodeURIComponent(sid)}/prompt-audit/auditor`, {});
  }

  /** Queue a user turn in the session that asks the agent to apply the open changes. */
  promptAuditSend(
    sid: string,
    input: { ids?: string[]; note?: string } = {},
  ): Promise<{ turn_id: string }> {
    return this.request('POST', `/v1/sessions/${encodeURIComponent(sid)}/prompt-audit/send`, input);
  }

  // GET /v1/sessions/:sid/suggest?kind=file&q= — the SHARED fuzzy file index
  // (fff) behind the TUI `@` picker and the grep tool. Returns ranked
  // relative paths with size/age/git-status meta.
  async suggestFiles(sid: string, query: string, signal?: AbortSignal, limit?: number, hidden = false, folder?: string): Promise<FileSuggestion[]> {
    if (this.isMember) return [];
    const rows = await this.request<FileSuggestion[]>(
      'GET',
      `/v1/sessions/${encodeURIComponent(sid)}/suggest?kind=file&q=${encodeURIComponent(query)}${limit ? `&limit=${limit}` : ''}${hidden ? '&is_hidden=true' : ''}${folder ? `&folder=${encodeURIComponent(folder)}` : ''}`,
      undefined,
      signal,
    );
    return rows ?? [];
  }

  // POST /v1/sessions/:sid/fs/actions/open — open one file in the
  // editor ON THE MACHINE THAT RUNS THE SESSION. A path in a transcript names a
  // file on that machine, so the press travels back instead of looking for a
  // tree this device does not have.
  // `editor` names an opener from `fileOpeners`; without it the gateway uses
  // VIS_FILE_EDITOR. `line` is where an opener that takes a line stands.
  async openPath(
    sid: string,
    path: string,
    at: { editor?: string; line?: number } = {},
    signal?: AbortSignal,
  ): Promise<{ path: string; is_open: boolean }> {
    return await this.request<{ path: string; is_open: boolean }>(
      'POST',
      `/v1/sessions/${encodeURIComponent(sid)}/fs/actions/open`,
      { path, ...at },
      signal,
    );
  }

  // GET /v1/sessions/:sid/fs/openers — the file manager, editors and terminals
  // installed on the gateway host. They do not change while the app runs, so one
  // answer serves each gateway.
  async fileOpeners(sid: string, signal?: AbortSignal): Promise<FileOpeners['openers'][number][]> {
    const held = openersCache.get(this.base);
    if (held) return held;
    const answer = await this.request<{ openers: FileOpeners['openers'][number][] }>(
      'GET',
      `/v1/sessions/${encodeURIComponent(sid)}/fs/openers`,
      undefined,
      signal,
    );
    const openers = answer.openers ?? [];
    openersCache.set(this.base, openers);
    return openers;
  }

  // GET /v1/sessions/:sid/fs/file — the preview of one file, around the
  // line a pressed path named. The editor opens where the files are; this is what
  // the device doing the reading can show for itself, phone included. `kind` says
  // whether the answer is a bounded text window, a picture or a binary file.
  async readPath(
    sid: string,
    path: string,
    line?: number,
    signal?: AbortSignal,
  ): Promise<FilePreview> {
    const at = line === undefined ? '' : `&line=${encodeURIComponent(String(line))}`;
    return await this.request<FilePreview>(
      'GET',
      `/v1/sessions/${encodeURIComponent(sid)}/fs/file?path=${encodeURIComponent(path)}${at}`,
      undefined,
      signal,
    );
  }

  /**
   * The absolute address of a path that the gateway gave relative to its origin, such as
   * the `content_url` of a media preview. A media element loads it by itself and streams
   * it with range requests, so its bytes never pass through `fetch` (#449).
   */
  gatewayUrl(path: string): string {
    return `${this.base}${path.startsWith('/') ? '' : '/'}${path}`;
  }

  // ── Sessions ────────────────────────────────────────────────────
  //
  // The list, one session's meta, its transcript and its queued backlog are each
  // snapshotted per gateway. A screen reads its snapshot synchronously while
  // mounting (instant frame, no white flash) and these same calls refresh it
  // underneath — so navigation only ever changes what actually changed.

  /** Last session list seen for this gateway. */
  cachedSessions(): Session[] | null {
    const rows = readSnapshot<Session[]>(this.snapshotKey('sessions'));
    return rows ? this.withoutDeletedSessions(rows) : null;
  }

  /** Last meta row seen for ONE session. */
  cachedSession(sid: string): Session | null {
    return this.isSessionDeleted(sid) ? null : readSnapshot<Session>(this.snapshotKey('session', sid));
  }

  /**
   * The fullest row this device holds for one session: its own snapshot, else
   * its row in the list window.
   *
   * A lean payload is reconciled against THIS, not against the per-session
   * snapshot alone. On a cold start that snapshot does not exist yet, so opening
   * a session took the lean row as the whole truth and the facts only the list
   * carries (`LIST_ONLY_SESSION_KEYS`) were missing from the cached row until
   * the next list read landed.
   */
  private heldSessionRow(sid: string): Session | null {
    return this.cachedSession(sid) ?? this.cachedSessions()?.find((row) => row.id === sid) ?? null;
  }

  /** Last transcript seen for ONE session. Reading it renews its LRU position. */
  cachedTranscript(sid: string): HeldTurn[] | null {
    return this.isSessionDeleted(sid)
      ? null
      : readSnapshot<HeldTurn[]>(this.snapshotKey('transcript', sid));
  }

  /**
   * Whether the cached turns of a session can stand for it until a read answers. An empty list
   * cannot when the session has turns by now, for example from another device.
   */
  holdsTranscript(sid: string): boolean {
    const turns = this.cachedTranscript(sid);
    return !!turns && (turns.length > 0 || !this.cachedSession(sid)?.turn_count || !!this.cachedRunningTurn(sid));
  }

  /**
   * Warm one session's newest transcript page. Concurrent list polls and an opening
   * screen share the same flight; a newer row queues one re-check behind an older one.
   * `urgent` reads it ahead of queued polls, for a reader about to open the session.
   */
  private prefetchTranscript(row: Session, urgent = false): Promise<boolean> {
    const key = this.snapshotKey('transcript', row.id);
    const warming = transcriptPrefetches.get(key);
    if (warming) return warming.then(() => this.prefetchTranscript(row, urgent));

    const held = this.cachedSession(row.id);
    const merged = reconcileSession(
      held,
      row,
      readSnapshot<SessionGoal>(this.snapshotKey('goal', row.id)),
    );
    if (merged !== held) writeSnapshot(this.snapshotKey('session', row.id), merged);
    const stamp = transcriptPrefetchStamp(merged);
    // A running placeholder is provisional to an OPEN screen, which must read its
    // newest trace. It is not permission for the list poll to download that page forever.
    if (this.cachedTranscript(row.id) !== null && transcriptPrefetchStamps.get(key) === stamp)
      return Promise.resolve(true);

    const task = this.transcriptIfMoved(row.id, merged, undefined, urgent).then(
      () => {
        transcriptPrefetchStamps.set(key, stamp);
        return true;
      },
      () => false,
    );
    transcriptPrefetches.set(key, task);
    void task.then(() => {
      if (transcriptPrefetches.get(key) === task) transcriptPrefetches.delete(key);
    });
    return task;
  }

  /**
   * Read one session's newest transcript page because the reader is reaching for
   * its row: a pointer resting on it, or a press. The read goes ahead of queued
   * polls, and the screen that opens the session joins it through
   * `openingTranscript` instead of asking a second time.
   */
  warmTranscript(row: Session): void {
    void this.prefetchTranscript(row, true);
  }

  /** Prepare an unread row near the viewport and keep its answer until the row leaves. */
  retainTranscript(row: Session): () => void {
    const key = this.snapshotKey('transcript', row.id);
    retainedTranscripts.set(key, (retainedTranscripts.get(key) ?? 0) + 1);
    void this.prefetchTranscript(row, true);
    let retained = true;
    return () => {
      if (!retained) return;
      retained = false;
      const remaining = (retainedTranscripts.get(key) ?? 1) - 1;
      if (remaining > 0) retainedTranscripts.set(key, remaining);
      else retainedTranscripts.delete(key);
      trimSnapshotKind(key);
      trimSnapshotKind(this.snapshotKey('session', row.id));
      scheduleSnapshotFlush(snapshotStores);
    };
  }

  /** Reserve the cache for visible rows before spending spare slots on list prefetch. */
  private transcriptWarmRows(rows: readonly Session[], accepts: (row: Session) => boolean): Session[] {
    const prefix = `${this.snapshotKey('transcript')}\u0000`;
    const retained = new Set([...retainedTranscripts.keys()].filter((key) => key.startsWith(prefix)));
    let spare = Math.max(0, SESSION_CACHE_LIMIT - retained.size);
    const selected: Session[] = [];
    const seen = new Set<string>();
    for (const row of rows) {
      if (!row.id || seen.has(row.id) || !accepts(row)) continue;
      seen.add(row.id);
      if (!retained.has(this.snapshotKey('transcript', row.id))) {
        if (spare === 0) continue;
        spare -= 1;
      }
      selected.push(row);
    }
    return selected;
  }

  /** Pull active sessions into the rolling cache without displacing visible answers. */
  private prefetchActiveTranscripts(rows: readonly Session[]): void {
    for (const row of this.transcriptWarmRows(rows, sessionIsActive))
      void this.prefetchTranscript(row);
  }

  /**
   * Warm the newest page of each row that shows NEW, within the cache budget. Only a row
   * that settled after the reader's `previous` window holds the list back: the reader
   * already sees that window, so NEW never outruns its transcript there. A failed warm
   * keeps the previous window visible, and the next poll tries again. Other rows warm
   * behind the list, so a first read paints without waiting for every unread answer.
   */
  private async prefetchSettledTranscripts(
    previous: readonly Session[] | null,
    rows: readonly Session[],
  ): Promise<boolean> {
    const before = new Map(previous?.map((row) => [row.id, row]));
    const selected = this.transcriptWarmRows(rows, (row) => sessionHasNewAnswer(before.get(row.id), row));
    const held: Promise<boolean>[] = [];
    for (const row of selected) {
      const warming = this.prefetchTranscript(row);
      if (sessionSettled(before.get(row.id), row)) held.push(warming);
    }
    return (await Promise.all(held)).every(Boolean);
  }
  /** Last queued backlog seen for ONE session. */
  cachedQueuedTurns(sid: string): QueuedTurn[] | null {
    return readSnapshot<QueuedTurn[]>(this.snapshotKey('queued', sid));
  }

  /** Last queue hold paired with `cachedQueuedTurns`, including an explicit clear. */
  cachedQueuePaused(sid: string): QueuePausedMarker | null {
    return this.queuePaused.get(sid) ?? null;
  }

  /** The last painted bubble stays in memory until the next snapshot. */
  cachedRunningTurn<T>(sid: string): { turn: T } | null {
    return readSnapshot<{ turn: T }>(this.snapshotKey('running-turn', sid));
  }

  rememberRunningTurn(sid: string, turn: unknown): void {
    if (this.isSessionDeleted(sid)) return;
    const tid = (turn as { id?: string } | null)?.id;
    if (tid && cachedTerminalTurn(this.base, sid, tid)) return;
    const key = this.snapshotKey('running-turn', sid);
    snapshots.delete(key);
    if (turn === null) return;
    snapshots.set(key, { turn });
    trimSnapshotKind(key);
  }

  /**
   * The image bytes THIS device sent with one turn, by turn id.
   *
   * The live rail and the queue mirror ship attachment DESCRIPTORS, never pixels
   * (`attachment_previews`), so until the turn is persisted and refetched the
   * sender's own copy is the only thing that can paint the picture. It lives on
   * the CLIENT rather than in screen state because leaving the session unmounts
   * the screen: that is why images sent to a still-running turn came back empty
   * after stepping out of the session and back in.
   *
   * Memory only and bounded, like the running-turn bubble: base64 pixels have no
   * business in `localStorage`, and a turn this far back is settled anyway —
   * from then on the persisted row owns its images.
   */
  private readonly sentAttachments = new Map<string, HeldAttachment[]>();
  private static readonly SENT_ATTACHMENT_CACHE = 8;

  rememberSentAttachments(sid: string, tid: string | undefined, sent: HeldAttachment[]): void {
    if (!tid || !sent.length) return;
    const key = `${sid}\u0000${tid}`;
    // Re-insert so the newest turn is always last in iteration order.
    this.sentAttachments.delete(key);
    this.sentAttachments.set(key, sent);
    while (this.sentAttachments.size > GatewayClient.SENT_ATTACHMENT_CACHE) {
      const oldest = this.sentAttachments.keys().next();
      if (oldest.done) break;
      this.sentAttachments.delete(oldest.value);
    }
  }

  cachedSentAttachments(sid: string, tid: string | undefined): HeldAttachment[] | undefined {
    if (!tid) return undefined;
    return this.sentAttachments.get(`${sid}\u0000${tid}`);
  }

  /**
   * A refresh reads descriptors and transcription without downloading bytes.
   * It keeps any inline bytes this device already has. Editing asks for bytes.
   * Requests of the same kind share a read, but an empty result is not cached.
   * An event-triggered read waits for a pending read and asks again: the earlier
   * read could have missed the write that caused the event.
   */
  async fetchTurnAttachments(
    sid: string,
    tid: string | undefined,
    signal?: AbortSignal,
    metadataOnly = false,
    afterPending = false,
    includeUnstoredMedia = false,
  ): Promise<HeldAttachment[]> {
    if (this.isMember) return [];
    if (!tid) return [];
    const cached = this.cachedSentAttachments(sid, tid);
    if (!metadataOnly && cached?.length && cached.every((row) => !!row.base64)) return cached;
    const key = `${sid}\u0000${tid}\u0000${metadataOnly}`;
    const inflight = this.attachmentFetches.get(key);
    if (inflight) {
      if (!afterPending) return inflight;
      await inflight.catch(() => undefined);
      signal?.throwIfAborted();
      return this.fetchTurnAttachments(sid, tid, signal, metadataOnly, true, includeUnstoredMedia);
    }
    const pending = (async () => {
      const path = `/v1/sessions/${encodeURIComponent(sid)}/turns/${encodeURIComponent(tid)}/attachments`;
      const read = async (url: string) =>
        (await this.request<{ attachments?: HeldAttachment[] }>('GET', url, undefined, signal)).attachments ?? [];
      const received = await read(metadataOnly ? `${path}?transcription_only=true` : path);
      const latest = this.cachedSentAttachments(sid, tid) ?? [];
      const sameSlot = (row: HeldAttachment, at: HeldAttachment | undefined) =>
        at && (!row.id || !at.id) && at.filename === row.filename && at.media_type === row.media_type;
      let rows: HeldAttachment[];
      if (!metadataOnly) {
        rows = received.filter((row) => !!row?.base64);
      } else {
        const localById = new Map(latest.flatMap((row) => (row.id ? [[row.id, row] as const] : [])));
        rows = received.length
          ? received.map((row, index) => {
              const at = latest[index];
              const local = (row.id ? localById.get(row.id) : undefined) ?? (sameSlot(row, at) ? at : undefined);
              // A compacted recording can have a new format or size under the same ID.
              const changedRecording = row.media_type.startsWith('audio/') && local &&
                (local.media_type !== row.media_type || (local.size !== undefined && row.size !== undefined && local.size !== row.size));
              return local?.base64 && !changedRecording ? { ...local, ...row, base64: local.base64 } : row;
            })
          : latest;
        // A row without an id has no byte route. Read unstored clips and
        // recordings once to restore a cut start, not on each metadata poll.
        const needsBytes = (row: HeldAttachment) =>
          !row.id && !row.base64 && (includeUnstoredMedia || !/^(audio|video)\//.test(row.media_type ?? ''));
        if (rows.some(needsBytes)) {
          const inline = await read(path);
          rows = rows.map((row, index) => {
            const at = inline[index];
            return needsBytes(row) && sameSlot(row, at) && at.base64 ? { ...row, base64: at.base64 } : row;
          });
        }
      }
      this.rememberSentAttachments(sid, tid, rows);
      return rows;
    })();
    this.attachmentFetches.set(key, pending);
    void pending.then(
      () => this.attachmentFetches.delete(key),
      () => this.attachmentFetches.delete(key),
    );
    return pending;
  }

  private readonly attachmentFetches = new Map<string, Promise<HeldAttachment[]>>();

  /** One stored attachment as base64, for callers that need an inline payload. */
  async fetchAttachmentBytes(
    sid: string,
    tid: string,
    id: string,
    signal?: AbortSignal,
    size = 0,
  ): Promise<string> {
    const payload = await this.readTurnAttachment(sid, tid, id, signal, size);
    return 'response' in payload
      ? bytesAsBase64(new Uint8Array(await payload.response.arrayBuffer()))
      : payload.base64;
  }

  /** A signed streaming URL, or null when the gateway has no link route. */
  async turnAttachmentStreamUrl(sid: string, tid: string, id: string, signal?: AbortSignal): Promise<string | null> {
    const path = `/v1/sessions/${encodeURIComponent(sid)}/turns/${encodeURIComponent(tid)}/attachments/${encodeURIComponent(id)}/link`;
    try {
      const link = await this.request<AttachmentLink>('GET', path, undefined, signal);
      if (typeof link?.content_url !== 'string' || !link.content_url.startsWith('/') || typeof link.expires_at !== 'number') {
        throw new GatewayError(0, 'attachment link: the gateway sent no address');
      }
      return this.gatewayUrl(link.content_url);
    } catch (error) {
      if (error instanceof GatewayError && error.status === 404) return null;
      throw error;
    }
  }

  /** One stored attachment as a Blob, without base64 encoding for playback or sharing. */
  async fetchAttachmentBlob(
    sid: string,
    tid: string,
    id: string,
    signal?: AbortSignal,
    size = 0,
  ): Promise<Blob> {
    const payload = await this.readTurnAttachment(sid, tid, id, signal, size);
    return 'response' in payload ? payload.response.blob() : attachmentPayloadBlob(payload);
  }

  private async readTurnAttachment(
    sid: string,
    tid: string,
    id: string,
    signal: AbortSignal | undefined,
    size: number,
  ): Promise<{ response: Response } | InlineAttachmentPayload> {
    const own = this.cachedSentAttachments(sid, tid)?.find((row) => row.id === id);
    if (own?.base64) return { base64: own.base64, media_type: own.media_type };
    const turn = `/v1/sessions/${encodeURIComponent(sid)}/turns/${encodeURIComponent(tid)}/attachments`;
    try {
      return { response: await this.sessionFile(`${turn}/${encodeURIComponent(id)}`, { signal }) };
    } catch (error) {
      const type = (error as { body?: { error?: { type?: unknown } } }).body?.error?.type;
      if (!(error instanceof GatewayError && error.status === 404 && type === 'not-found')) throw error;
    }
    // An older gateway returns the bytes as base64 in JSON.
    const res = (
      await this.requestFull<{ attachments?: HeldAttachment[] }>(
        'GET',
        `${turn}?id=${encodeURIComponent(id)}`,
        undefined,
        signal,
        undefined,
        false,
        Math.ceil((size * 4) / 3),
      )
    ).data;
    const row = res?.attachments?.find((attachment) => attachment.id === id);
    if (!row?.base64) throw new GatewayError(404, 'The gateway has no bytes for this attachment.');
    return { base64: row.base64, media_type: row.media_type };
  }

  /**
   * Drop ONE row from the cached backlog.
   *
   * A row leaves the queue on `turn.queued.drained` / `.deleted`, and the gateway
   * appends both with `:store? false` — they are LIVE-only frames that no replay
   * and no snapshot ever repeats. So a removal must also be written into the
   * cache the next mount seeds from, or re-entering the session paints a
   * "Queued" row for a turn that is already running.
   */
  forgetQueuedTurn(sid: string, tid: string): void {
    const key = this.snapshotKey('queued', sid);
    const rows = readSnapshot<QueuedTurn[]>(key);
    if (!rows) return;
    const next = rows.filter((row) => row.turnId !== tid);
    if (next.length !== rows.length) writeSnapshot(key, next);
  }

  /**
   * Add or replace ONE row of the cached backlog from a live `turn.queued` or
   * `turn.queued.updated` frame. Without it, a row queued during a visit is missing
   * from the cache the next visit paints first, and pops in only after the queue read.
   */
  rememberQueuedTurn(sid: string, row: QueuedTurn): void {
    if (!row.turnId || this.isSessionDeleted(sid)) return;
    const key = this.snapshotKey('queued', sid);
    const rows = readSnapshot<QueuedTurn[]>(key) ?? [];
    const index = rows.findIndex((held) => held.turnId === row.turnId);
    writeSnapshot(key, index < 0 ? [...rows, row] : rows.map((held, at) => (at === index ? { ...held, ...row } : held)));
  }

  /** Apply the live queue order to the snapshot used when the session opens again. */
  noteQueuedTurnOrder(sid: string, order: readonly string[]): void {
    const key = this.snapshotKey('queued', sid);
    const rows = readSnapshot<QueuedTurn[]>(key);
    if (!rows) return;
    const next = reorderQueuedTurns(rows, order);
    if (next !== rows) writeSnapshot(key, next);
  }

  /** Drop every snapshot of one session — it is gone or is being replaced. */
  forgetSession(sid: string): void {
    fileFolders(this).forget(sid);
    this.forgetProjectHeads(sid, this.cachedSession(sid)?.root ?? undefined);
    const transcriptKey = this.snapshotKey('transcript', sid);
    snapshots.delete(this.snapshotKey('session', sid));
    dropSnapshot(transcriptKey);
    snapshots.delete(this.snapshotKey('queued', sid));
    snapshots.delete(this.snapshotKey('running-turn', sid));
    const verdictPrefix = terminalTurnKey(this.base, sid, '');
    for (const key of snapshots.keys()) {
      if (key.startsWith(verdictPrefix)) snapshots.delete(key);
    }
    snapshots.delete(this.snapshotKey('model', sid));
    snapshots.delete(this.snapshotKey('agents', sid));
    snapshots.delete(this.snapshotKey('team-clocks', sid));
    // A session nothing holds any more has no stream left to resume either.
    for (const key of Array.from(this.sentAttachments.keys())) {
      if (key.startsWith(`${sid}\u0000`)) this.sentAttachments.delete(key);
    }
    for (const key of Array.from(this.attachmentFetches.keys())) {
      if (key.startsWith(`${sid}\u0000`)) this.attachmentFetches.delete(key);
    }
    this.transcripts.delete(sid);
    scheduleSnapshotFlush(snapshotStores);
  }

  /**
   * The session list — this machine's HEAD WINDOW, revalidated rather than
   * re-downloaded.
   *
   * What this device holds of a machine is its newest `SESSIONS_PAGE` rows and
   * nothing below them. It used to be every row: the walk cost one conditional round
   * trip per window — measured against a 1192-session store, 12 serial requests every
   * ten seconds per machine, eleven of them proving nothing had changed — and the
   * ~315 KB it drained in was only ever re-cut into a page of ten. Every number that
   * needed the whole list is answered BESIDE this window now: `total` and the
   * per-project counts in `overview`, and a project's own page from `listProjectPage`.
   * Nothing on this device asks for the
   * fleet any more.
   *
   * - **Conditional GET.** The window carries a weak `ETag`, so an unchanged list
   *   costs one 304 with an empty body: nothing transferred, nothing parsed, nothing
   *   reconciled, and the SAME array handed back, which React bails out on.
   * - **The device's overlay.** `dirty=` names the sessions holding unsent words in
   *   this device's composer — the one thing about its own list the gateway cannot
   *   see — and it is part of the key the validator is pinned under, so a changed
   *   overlay is never answered from a stale window.
   *
   * `total` rides INSIDE the validator (`server/sessions-etag`) together with the
   * overview, so an unchanged head is also the gateway's word that the count printed
   * under every project header is still true.
   */
  async listSessions(signal?: AbortSignal, openSid?: string): Promise<Session[]> {
    // THE ONE FACT THE GATEWAY CANNOT KNOW (see `dirtySessionIds`).
    //
    // Which sessions this list holds, and in what order, is the gateway's own
    // answer now — except for words parked in THIS device's composer, which
    // exist nowhere else. They ride down as `dirty=`, so an untitled session
    // holding unsent work is kept and banded THERE instead of being hidden and
    // rescued back here. Hydration is awaited because a first read that forgot
    // the overlay would paint the list without those rows and move them in a
    // second later; it is one shared promise, and a silent storage bridge
    // answers it with nothing rather than hanging (see `lib/bridge`).
    await hydrateDraftMessages();
    const overlay = dirtySessionIds(this.base).join(',');
    const key = this.snapshotKey('sessions');
    // A VALIDATOR BELONGS TO THE QUESTION IT ANSWERED: an ETag issued for one
    // overlay cannot answer a list asked for with another. So the overlay is
    // part of the key every pin is held under, while the ROWS keep the plain
    // key — a cold start still paints what it has.
    const pinKey = overlay ? `${key}\u0000${overlay}` : key;
    const durablePin = overlay
      ? `${this.snapshotKey('sessions-pin')}\u0000${overlay}`
      : this.snapshotKey('sessions-pin');
    const cached = this.cachedSessions();
    // Rows saved by an earlier run only paint the cold start (see the warm below).
    const listed = listedSessions.has(key);
    let pinned = GatewayClient.sessionsValidators.get(pinKey);
    // A webview kill clears the in-memory pin but not the rows it described. Put the
    // durable head ETag back onto those exact rows, so the first cold-start request
    // can be a 304 instead of re-downloading the window.
    if (!pinned && cached?.length) {
      const persisted = readSnapshot<{
        etag?: unknown;
        total?: unknown;
        digest?: unknown;
        spaces?: unknown;
      }>(durablePin);
      // The rows on disk have to BE the window that validator was issued for: the
      // head of a list of `total`, which is the whole of a short list and
      // `SESSIONS_PAGE` of a long one. The digest also proves that they are the same
      // rows and totals, not rows that another tab or an older flush saved.
      if (
        typeof persisted?.etag === 'string' &&
        persisted.etag &&
        typeof persisted.total === 'number' &&
        cached.length === Math.min(SESSIONS_PAGE, persisted.total) &&
        persisted.digest === listDigest(cached, this.overview)
      ) {
        pinned = {
          full: cached,
          windows: new Map([
            [
              HEAD_CURSOR,
              {
                etag: persisted.etag,
                after: HEAD_CURSOR,
                rows: cached,
                total: persisted.total,
                overview: this.overview,
                // The validator covers the walls too, so a 304 confirms the saved ones.
                spaces: Array.isArray(persisted.spaces)
                  ? (persisted.spaces as Space[])
                  : null,
              },
            ],
          ]),
        };
        GatewayClient.sessionsValidators.set(pinKey, pinned);
      }
    }
    // Only ever ask conditionally when a 304 can actually be ANSWERED from the rows
    // that validator was issued for.
    const known =
      pinned && pinned.full === cached ? pinned.windows : new Map<string, SessionsWindow>();

    const fetchWindow = async (after: string): Promise<SessionsWindow> => {
      const pin = known.get(after);
      const res = await this.requestFull<{
        sessions?: Session[];
        total?: number;
        overview?: ProjectOverview;
        spaces?: Space[];
      }>(
        'GET',
        `/v1/sessions?order=recent&limit=${SESSIONS_PAGE}${
          after ? `&after=${encodeURIComponent(after)}` : ''
        }${overlay ? `&dirty=${encodeURIComponent(overlay)}` : ''}`,
        undefined,
        signal,
        pin ? { 'If-None-Match': pin.etag } : undefined,
      );
      if (res.status === 304 && pin) return pin;
      const rows = res.data?.sessions ?? [];
      const overview = after === HEAD_CURSOR ? this.withoutDeletedProjects(res.data?.overview ?? null) : null;
      if (after === HEAD_CURSOR) {
        this.overview = overview;
        writeSnapshot(this.snapshotKey('projects-overview'), overview);
      }
      // Every row names the model it runs on, so opening any of them paints the
      // right chip on the FIRST frame instead of after a per-session round trip.
      this.seedSessionModels(rows);
      return {
        etag: res.etag ?? '',
        after,
        rows,
        total: res.data?.total ?? rows.length,
        overview,
        spaces:
          after === HEAD_CURSOR && Array.isArray(res.data?.spaces)
            ? res.data.spaces
            : null,
      };
    };

    const head = await fetchWindow(HEAD_CURSOR);
    listedSessions.add(key);
    // The stable project totals ride BESIDE the window and are complete there,
    // whatever depth this device is holding.
    this.overview = this.withoutDeletedProjects(head.overview);
    if (head.spaces !== this.headSpaceRows) {
      this.headSpaceRows = head.spaces;
      this.headWall = null;
      for (const receive of headSpacesListeners.get(this.base) ?? []) receive();
    }
    // Active work warms in the background. A row that FINISHED while this run watched
    // is different: wait for its newest page before returning it, so NEW never outruns
    // its transcript. Rows seen for the first time, and rows saved by an earlier run,
    // warm behind the list: a cold start that waited for them painted seconds late.
    const visible = openSid ? head.rows.filter((row) => row.id !== openSid) : head.rows;
    this.prefetchActiveTranscripts(visible);
    if (!(await this.prefetchSettledTranscripts(listed ? cached : null, visible)))
      return this.withoutDeletedSessions(cached ?? []);

    // AN UNCHANGED WINDOW IS THE SAME ARRAY, NOT AN EQUAL ONE.
    //
    // A 304 is answered from the pin, so `head` IS the pinned window and its rows are
    // the very objects the screen is already rendering. Handing them back is what lets
    // React bail out of the whole list: a poll that changed nothing re-renders no row.
    const headPin = known.get(HEAD_CURSOR);
    if (headPin && head === headPin) return this.withoutDeletedSessions(headPin.rows);

    const rows = reconcileRows(cached, this.withoutDeletedSessions(head.rows));
    writeSnapshot(key, rows);
    // Pin the window onto the RECONCILED rows, so a later 304 restores the identities
    // the screen is rendering instead of the raw wire copies.
    if (head.etag) {
      GatewayClient.sessionsValidators.set(pinKey, {
        full: rows,
        windows: new Map([[HEAD_CURSOR, { ...head, rows }]]),
      });
      writeSnapshot(durablePin, {
        etag: head.etag,
        total: head.total,
        digest: listDigest(rows, this.overview),
        spaces: head.spaces,
      });
    } else {
      GatewayClient.sessionsValidators.delete(pinKey);
      writeSnapshot(durablePin, null);
    }
    return rows;
  }

  /**
   * ONE PROJECT'S PAGE, CUT BY WHOEVER OWNS THE ORDER.
   *
   * `root` names the project, `limit` is the page the SCREEN measured
   * (`useSessionsPerPage`) and `after` is the cursor of the row the page before it
   * ended on — the same keyset window the fleet walk uses
   * (`state/list-sessions-page`). Back come the rows, the project's own `total`,
   * and the cursor of the page after this one.
   *
   * The pager used to print arithmetic over rows this device had filtered and
   * re-ordered for itself: the gateway counted 1034 sessions in a project this
   * list painted 763 of, which put its last page 27 pages beyond the pager's, and
   * the reader saw the last page paint three rows and swap them for ten. The
   * device decides nothing about the list any more — `dirty=` is the one fact it
   * adds — so a header's count and the pages under it are one arithmetic again,
   * and no page needs the whole fleet downloaded first.
   *
   * A JUMP IS STILL ONE REQUEST. A cursor names a ROW, so a page can only be asked
   * for from a row the page before it ended on; a reader who taps a number they
   * have not walked to is served from the deepest cursor their group HOLDS, with a
   * `limit` spanning the gap, and paints the tail of that answer. The gateway
   * decorates only the window it cuts, so one wide window is what a walk of
   * conditional round trips would have cost.
   *
   * THE VALIDATORS BELONG TO THE READER. `pins` is the group's own store
   * (`ProjectWindows`): the window is pinned there under the question it answered —
   * this gateway, this project, this page size, this cursor, this device's overlay —
   * so a page the reader walks back to costs one 304 with no body and hands back the
   * SAME rows array. Prefetching the pages ahead writes into that store.
   * `persistHead` marks the visible first page, not a wider read for a page jump.
   * That bounded head survives unmount and restart, one snapshot per project.
   *
   * `archived` is the VIEW this read asks for: a reveal reads `'only'`, which is another
   * list — its own pages, its own validators, and never the head this device keeps of the
   * project's active first page.
   *
   * `bands` is the window over the project's GROUPS this read paints, the same one
   * `listSpaces` cut: `spaceSessions` then holds those bands' rows alone. It belongs to
   * the question a window answered, so a page held for another page of bands is not an
   * answer to this one.
   *
   * `warmTranscripts` prepares recent answers for a visible page. Reads ahead and
   * administrative walks leave it off, so they cannot evict the visible transcript cache.
   *
   * `shelfLimit` is the number of rows ONE band paints. The gateway then sends the
   * first `shelfLimit` rows of each shelf and only the counts of the rest
   * (`spaceSessionsRest`). Without it each shelf is whole: one band of 615 sessions made
   * each poll of its project about 560 KB, for a band that paints 60 rows.
   */
  async listProjectPage(
    root: string,
    limit: number,
    after: string,
    pins: ProjectWindows,
    signal?: AbortSignal,
    persistHead = false,
    archived: ArchiveView = 'exclude',
    bands?: BandWindow,
    warmTranscripts = false,
    shelfLimit?: number,
  ): Promise<ProjectPage> {
    // The overlay rides down here too: a session holding words typed on THIS device
    // is in this device's list and in nobody else's, so a page cut without it is a
    // page short (see `dirtySessionIds`).
    await hydrateDraftMessages();
    const overlay = dirtySessionIds(this.base).join(',');
    const key = this.projectWindowKey(root, limit, after, archived, bands, shelfLimit);
    // Only the window this reader already shows can hold its next answer back.
    const seen = pins.get(key);
    const pin = this.heldProjectWindow(root, limit, after, pins, archived, bands, shelfLimit);
    const res = await this.requestFull<{
      sessions?: Session[];
      awaiting?: Session[];
      space_sessions?: Session[] | null;
      space_page?: SpacePage;
      space_sessions_rest?: ShelfRest[];
      total?: number;
      next_cursor?: string | null;
    }>(
      'GET',
      `/v1/sessions?order=recent${root === ALL_SPACES ? '' : `&root=${encodeURIComponent(root)}`}&limit=${limit}${
        after ? `&after=${encodeURIComponent(after)}` : ''
      }${overlay ? `&dirty=${encodeURIComponent(overlay)}` : ''}${
        archived === 'exclude' ? '' : `&archived=${archived}`
      }&spaces=aside${bands ? `&space_limit=${bands.limit}&space_offset=${bands.offset}` : ''}${
        shelfLimit === undefined ? '' : `&shelf_limit=${shelfLimit}`
      }`,
      undefined,
      signal,
      pin?.etag ? { 'If-None-Match': pin.etag } : undefined,
    );
    const remember = async (window: { etag: string; page: ProjectPage }): Promise<ProjectPage> => {
      window = { ...window, page: this.withoutDeletedProjectSessions(window.page) };
      if (warmTranscripts) {
        const visible = [...window.page.rows, ...window.page.awaiting, ...window.page.spaceSessions];
        // Only a row that settled in front of this reader waits for its answer. A first
        // read, also one answered from the saved head of a cold start, publishes at once.
        const previous = seen ? [...seen.page.rows, ...seen.page.awaiting, ...seen.page.spaceSessions] : null;
        this.prefetchActiveTranscripts(visible);
        if (!(await this.prefetchSettledTranscripts(previous, visible)) && seen)
          return this.withoutDeletedProjectSessions(seen.page);
      }
      // The saved head is the project's ACTIVE first page: a reveal is a look at another
      // list, and a cold start must not paint the archive in its place.
      if (persistHead && !after && archived === 'exclude' && limit <= MAX_PROJECT_HEAD_ROWS) {
        writeSnapshot(this.snapshotKey('project-head', root), { key, limit, ...window } satisfies SavedProjectHead);
        if (root === ALL_SPACES && window.page.spacePage && !bands)
          this.saveOpeningWall(this.spaceWallKey(archived), window.page.spacePage);
      }
      if (window.etag) pins.set(key, window);
      else pins.delete(key);
      return window.page;
    };
    if (res.status === 304 && pin) return remember(pin);
    // A row the wire repeated keeps the object the group is already rendering, so a
    // page that only gained a title does not re-render every row on it.
    const rows = reconcileRows(pin?.page.rows ?? null, res.data?.sessions ?? []);
    const awaiting = reconcileRows(pin?.page.awaiting ?? null, res.data?.awaiting ?? []);
    // The shelves ride with the HEAD window alone, so a tail answer OMITS the key.
    // Absent means "unchanged here"; an empty array means the project really has no
    // bands. Collapsing the two wiped the shelves as soon as a reader paged.
    const shelved = res.data?.space_sessions;
    const spaceSessions = shelved
      ? reconcileRows(pin?.page.spaceSessions ?? null, shelved)
      : (pin?.page.spaceSessions ?? []);
    // Every row names the model it runs on, so opening any of them paints the right
    // chip on the FIRST frame instead of after a per-session round trip.
    this.seedSessionModels(rows);
    this.seedSessionModels(awaiting);
    this.seedSessionModels(spaceSessions);
    const page: ProjectPage = {
      rows,
      total: res.data?.total ?? rows.length,
      nextCursor: res.data?.next_cursor ?? '',
      awaiting,
      spaceSessions,
      // Like the shelves, the counts ride with the HEAD window alone.
      spaceSessionsRest: shelved ? (res.data?.space_sessions_rest ?? []) : (pin?.page.spaceSessionsRest ?? []),
      spacePage: !after ? (res.data?.space_page ?? null) : null,
    };
    return remember({ etag: res.etag ?? '', page });
  }

  /**
   * The page this reader ALREADY holds for that question, or `null`.
   *
   * A prefetched window is a real answer, not a promise of one: painting it the
   * instant a page is turned is what makes the turn cost no wait, and the
   * conditional read that follows either confirms it with a 304 — the same rows, the
   * same objects, no repaint — or replaces it with what actually changed.
   *
   * A longer saved head gives its first `limit` rows. That page is only for the first
   * paint: it has no `nextCursor`, and `total` tells if more rows follow.
   */
  heldProjectPage(
    root: string,
    limit: number,
    after: string,
    pins: ProjectWindows,
    archived: ArchiveView = 'exclude',
    bands?: BandWindow,
    shelfLimit?: number,
  ): ProjectPage | null {
    const held = this.heldProjectWindow(root, limit, after, pins, archived, bands, shelfLimit)?.page;
    return held ? this.withoutDeletedProjectSessions(held) : null;
  }

  private heldProjectWindow(
    root: string,
    limit: number,
    after: string,
    pins: ProjectWindows,
    archived: ArchiveView = 'exclude',
    bands?: BandWindow,
    shelfLimit?: number,
  ): { etag: string; page: ProjectPage } | null {
    const key = this.projectWindowKey(root, limit, after, archived, bands, shelfLimit);
    const pin = pins.get(key);
    if (pin) return pin;
    if (after) return null;
    const saved = readSnapshot<SavedProjectHead>(this.snapshotKey('project-head', root));
    if (!saved || saved.key === key) return saved;
    // The list was longer when it was saved: its first rows still answer a shorter question.
    // The validator belongs to the longer answer, and so does the cursor of its last row.
    const isLonger = saved.limit > limit &&
      saved.key === this.projectWindowKey(root, saved.limit, after, archived, bands, shelfLimit);
    if (!isLonger) return null;
    const { page } = saved;
    return page.rows.length <= limit
      ? { etag: '', page }
      : { etag: '', page: { ...page, rows: page.rows.slice(0, limit), nextCursor: '' } };
  }

  /** A local mutation must not reappear from a project's saved head after restart. */
  private forgetProjectHeads(sid: string, root?: string): void {
    const prefix = `${this.snapshotKey('project-head')}\u0000`;
    for (const [key, value] of snapshots) {
      if (!key.startsWith(prefix)) continue;
      const { page } = value as { page: ProjectPage };
      if (
        (root && key === this.snapshotKey('project-head', root)) ||
        page.rows.some((row) => row.id === sid) ||
        page.awaiting.some((row) => row.id === sid) ||
        (page.spaceSessions ?? []).some((row) => row.id === sid)
      )
        snapshots.delete(key);
    }
  }

  /** The question a project window answered, as one string. */
  private projectWindowKey(
    root: string,
    limit: number,
    after: string,
    archived: ArchiveView,
    bands?: BandWindow,
    shelfLimit?: number,
  ): string {
    return [
      this.scope,
      root,
      String(limit),
      after,
      archived,
      bands ? `${bands.limit}:${bands.offset}` : '',
      dirtySessionIds(this.base).join(','),
      // A page held for whole shelves answers no shelf limit, and the other way round.
      ...(shelfLimit === undefined ? [] : [`shelf:${shelfLimit}`]),
    ].join('\u0000');
  }
  /**
   * THE session search every surface asks: `GET /v1/sessions/actions/search`.
   *
   * A blank query answers the RECENTS, a query the sessions whose title or transcript
   * matched it. The gateway decides those rows and their order once, for every client,
   * and sends the rows IN the answer: a hit further down the paged list needs no
   * second read. Each matched row carries its `match` (the band it hit in plus a few
   * snippets), so the UI previews the conversation without fetching it. `dirty=` rides
   * along as on the list (see `listSessions`), so an untitled session holding unsent
   * words on this device still counts as recent work. A query also reads the archive
   * (`archived=include`): a session put away is still found by what was said in it,
   * while the recents stay the active work.
   */
  async searchSessions(
    query: string,
    signal?: AbortSignal,
    scope: { projectId?: string; root?: string; spaceIds?: readonly string[]; limit?: number; after?: string } = {},
  ): Promise<SessionSearch> {
    await hydrateDraftMessages();
    const overlay = dirtySessionIds(this.base).join(',');
    const filters = new URLSearchParams();
    if (scope.projectId !== undefined) filters.set('project_id', scope.projectId);
    if (scope.root !== undefined) filters.set('root', scope.root);
    if (scope.spaceIds !== undefined) filters.set('space_ids', scope.spaceIds.join(','));
    if (scope.limit !== undefined) filters.set('limit', String(scope.limit));
    if (scope.after) filters.set('after', scope.after);
    const res = await this.request<{
      sessions?: (Session & { match?: RawSessionMatch | null })[];
      total?: number;
      next_cursor?: string | null;
      has_more?: boolean;
    }>(
      'GET',
      `/v1/sessions/actions/search?q=${encodeURIComponent(query.trim())}${
        overlay ? `&dirty=${encodeURIComponent(overlay)}` : ''
      }${query.trim() ? '&archived=include' : ''}${filters.size ? `&${filters}` : ''}`,
      undefined,
      signal,
    );
    const rows = (res.sessions ?? []).filter((row) => !this.isSessionDeleted(row.id));
    // Every row names the model it runs on, exactly as a list row does.
    this.seedSessionModels(rows);
    return {
      sessions: rows,
      matches: rows.flatMap((row) => (row.match ? [sessionMatch(row.id, row.match)] : [])),
      total: res.total ?? rows.length,
      nextCursor: res.next_cursor ?? null,
      hasMore: res.has_more === true,
    };
  }

  transcriptSearch(sid: string, query: string, mode: FindMode, offset: number, signal?: AbortSignal): Promise<TranscriptSearchPage> {
    const params = new URLSearchParams({ q: query, offset: String(offset) });
    if (mode.matchCase) params.set('case', 'true');
    if (mode.regex) params.set('regex', 'true');
    return this.request('GET', `/v1/sessions/${encodeURIComponent(sid)}/transcript/search?${params}`, undefined, signal);
  }

  /** The search catalog, including archived and empty projects and Spaces. */
  async listProjectCatalog(signal?: AbortSignal): Promise<{
    projects: Project[];
    spaces: Space[] | null;
  }> {
    const answer = await this.request<{ projects?: Project[]; spaces?: Space[] }>(
      'GET', '/v1/projects?archived=include&include=spaces', undefined, signal,
    );
    return { projects: answer.projects ?? [], spaces: answer.spaces ?? null };
  }

  /**
   * Start a session. `spaceId` starts it INSIDE that Space, so a reader who
   * asked for it on a Space's band sees the new row there and not loose in the
   * project (the gateway files it as it mints the soul).
   *
   * `idempotencyKey` makes a retry safe: the gateway answers a repeated key with the
   * session that the first request made, also when that request is still running.
   */
  async createSession(opts: {
    title?: string;
    channel?: string;
    root?: string;
    spaceId?: string;
    sources?: readonly SessionSource[];
    extensions?: readonly string[];
    runtimeId?: string;
    idempotencyKey?: string;
  }): Promise<SessionCreated> {
    if (this.isMember) {
      // The gateway puts the session into the own project of the member.
      return this.request<SessionCreated>('POST', '/v1/sessions', {
        title: opts.title,
        channel: 'web',
        idempotency_key: opts.idempotencyKey,
      } satisfies Partial<Record<keyof SessionCreateFields, unknown>>);
    }
    const session = await this.request<SessionCreated & {
      model_settings: SessionModel;
      response_controls?: CreationControls;
    }>('POST', '/v1/sessions?include=model', {
      title: opts.title,
      channel: opts.channel ?? 'web',
      root: opts.root,
      space_ids: opts.spaceId ? [opts.spaceId] : undefined,
      sources: opts.sources,
      extensions: opts.extensions,
      runtime_id: opts.runtimeId,
      idempotency_key: opts.idempotencyKey,
    } satisfies Partial<Record<keyof SessionCreateFields, unknown>>);
    if (session.response_controls) {
      const key = this.sessionModelReadKey(session.id);
      const controls = {
        ...session.response_controls,
        provider: (session.model_settings.model ?? session.model_settings.default)?.provider ?? undefined,
      };
      creationControls.set(key, controls);
      setTimeout(() => {
        if (creationControls.get(key) === controls) creationControls.delete(key);
      }, 10_000);
    }
    // With a section asked for, the receipt is the full row. Keep it, so the new
    // session opens knowing its project instead of reading it again.
    if ('root' in session) {
      const { model_settings: _model, response_controls: _controls, ...row } = session as typeof session & Session;
      this.absorbSessionRow(session.id, row);
    }
    // Seed both routes before the caller opens the new session.
    this.noteSessionModel(session.id, session.model_settings.model ?? null);
    this.noteSessionDefaultModel(session.id, session.model_settings.default ?? null);
    return session;
  }

  /**
   * The FOLDERS under `path` on this machine — the browse behind "Switch project…".
   * `path` is optional (the machine's own home answers) and understands a leading
   * `~`, so the app never has to know where a machine keeps its home.
   */
  browse(path?: string, signal?: AbortSignal): Promise<FsListing> {
    const query = path ? `?path=${encodeURIComponent(path)}` : '';
    return this.request<FsListing>('GET', `/v1/fs${query}`, undefined, signal);
  }

  /** Create ONE folder inside `path`, and answer with the folder itself. */
  createDirectory(path: string, name: string): Promise<FsEntry> {
    return this.request<FsEntry>('POST', '/v1/fs/actions/mkdir', {
      path,
      name,
    });
  }

  /**
   * Fork `sid` into a NEW INDEPENDENT session. `throughTurnId` is the LAST turn
   * the fork keeps; omitted, it copies the whole conversation. The source session
   * is untouched, and the answer is the fork's own row, ready to open.
   */
  async forkSession(sid: string, throughTurnId?: string): Promise<Session> {
    const res = await this.request<{ session: Session }>(
      'POST',
      `/v1/sessions/${encodeURIComponent(sid)}/forks`,
      throughTurnId ? { through_turn_id: throughTurnId } : {},
    );
    return res.session;
  }

  /**
   * Every turn of `sid`, oldest first, named by the words that opened it. The rows
   * carry no answers, so a long session's turns can be listed without paging the
   * whole transcript.
   */
  async forkPoints(sid: string, signal?: AbortSignal): Promise<SessionForkTurns['turns'][number][]> {
    const res = await this.request<{ turns?: SessionForkTurns['turns'][number][] }>(
      'GET',
      `/v1/sessions/${encodeURIComponent(sid)}/forks`,
      undefined,
      signal,
    );
    return res.turns ?? [];
  }

  /** The last team that this device knew for `sid`, or null when it knows none. */
  cachedAgents(sid: string): AgentsAgent[] | null {
    return this.isSessionDeleted(sid) ? null : readSnapshot<AgentsAgent[]>(this.snapshotKey('agents', sid));
  }

  /**
   * Keep the team of `sid` for the next app start. Only the session hub writes it, from the
   * ready frame and the pushes of its stream. An empty team keeps no row.
   */
  rememberAgents(sid: string, rows: readonly AgentsAgent[]): void {
    if (this.isSessionDeleted(sid)) return;
    const key = this.snapshotKey('agents', sid);
    if (rows.length) writeSnapshot(key, rows);
    else if (snapshots.delete(key)) scheduleSnapshotFlush(snapshotStores);
  }

  /** The last team clocks that this device knew for `sid`, or null when it knows none. */
  cachedTeamClocks(sid: string): AgentsTeamClock[] | null {
    return this.isSessionDeleted(sid) ? null : readSnapshot<AgentsTeamClock[]>(this.snapshotKey('team-clocks', sid));
  }

  /** Keep the team clocks of `sid` beside its team, so a visit shows the time at once. */
  rememberTeamClocks(sid: string, clocks: readonly AgentsTeamClock[]): void {
    if (this.isSessionDeleted(sid)) return;
    const key = this.snapshotKey('team-clocks', sid);
    if (clocks.length) writeSnapshot(key, clocks);
    else if (snapshots.delete(key)) scheduleSnapshotFlush(snapshotStores);
  }

  async session(sid: string, signal?: AbortSignal, includeQueued = false): Promise<Session> {
    const response = await this.request<Session>(
      'GET',
      `/v1/sessions/${encodeURIComponent(sid)}${includeQueued ? '?include=queued' : ''}`,
      undefined,
      signal,
    );
    const { queued_turns: queuedTurns, queue_paused: queuePaused, ...row } = response;
    if (includeQueued && !Array.isArray(queuedTurns)) {
      throw new Error('Gateway response omitted queued_turns');
    }
    const merged = this.storeSessionDetail(sid, row);
    if (queuedTurns) {
      this.storeQueuedTurns(sid, queuedTurns);
      this.queuePaused.set(sid, queuePaused ?? null);
    }
    return merged;
  }

  private storeSessionDetail(sid: string, row: Session): Session {
    const merged = reconcileSession(this.heldSessionRow(sid), row, readSnapshot<SessionGoal>(this.snapshotKey('goal', sid)));
    writeSnapshot(this.snapshotKey('session', sid), merged);
    return merged;
  }

  /**
   * The opening read of each session: one in flight, or the answer to a click until an attach
   * takes it. The answer to an attach is not kept, because attach ids start again on a new stream.
   */
  private readonly openReads = new Map<string, OpenRead>();

  /**
   * Read a session as soon as its reader opens it. The live stream can be slow or dead, and a
   * session with nothing to paint must not wait for it. `sessionOpen` takes the same answer
   * for the attach when no event came in between, so a healthy open costs one read.
   *
   * It reads until the gateway answers, refuses or `signal` ends. `onFailure` gets each failed
   * try and the number of tries before it.
   */
  async openSession(
    sid: string, signal: AbortSignal, onFailure?: (cause: unknown, tries: number) => void,
  ): Promise<SessionOpenSnapshot> {
    signal.throwIfAborted();
    const held = this.openReads.get(sid);
    return this.joinOpen(sid, held && held.answeredAt === undefined ? held
      : this.startOpen(sid, null, undefined, onFailure), signal);
  }

  /** All consumers of a reset share the same pre-read replay floor and HTTP response. */
  async sessionOpen(sid: string, reset: SseEvent, signal: AbortSignal): Promise<SessionOpenSnapshot> {
    signal.throwIfAborted();
    const attach = JSON.stringify([reset.epoch, reset.attach_id, reset.seq]);
    const early = this.openReads.get(sid);
    if (early?.attach === null) {
      // The attach came, so the gateway answers again.
      early.retryNow?.();
      const opened = await this.joinOpen(sid, early, signal).catch(() => null);
      signal.throwIfAborted();
      // The gateway takes the cursor before it reads: the answer has each event up to it.
      if (opened && opened.attach.epoch === reset.epoch && opened.attach.cursor >= (reset.seq ?? Infinity) &&
          Date.now() - early.answeredAt! < OPEN_ANSWER_FRESH_MS) {
        this.dropOpen(sid, early);
        return opened;
      }
    }
    const held = this.openReads.get(sid);
    return this.joinOpen(sid, held?.attach === attach ? held : this.startOpen(sid, attach, reset.epoch), signal);
  }

  private startOpen(
    sid: string, attach: string | null, epoch: unknown, onFailure?: (cause: unknown, tries: number) => void,
  ): OpenRead {
    this.openReads.get(sid)?.controller.abort();
    const controller = new AbortController();
    const answer = this.retrySessionOpen(sid, epoch, controller.signal, (cause, tries, retryNow) => {
      read.retryNow = retryNow;
      onFailure?.(cause, tries);
    });
    const read: OpenRead = { attach, controller, readers: 0, answer };
    this.openReads.set(sid, read);
    answer.then(() => {
      read.answeredAt = Date.now();
      if (attach !== null) this.dropOpen(sid, read);
    }, () => this.dropOpen(sid, read));
    return read;
  }

  private dropOpen(sid: string, read: OpenRead): void {
    if (this.openReads.get(sid) === read) this.openReads.delete(sid);
  }

  /** Wait for `read`. It ends when its last reader leaves, and gives its request slot back. */
  private joinOpen(sid: string, read: OpenRead, signal: AbortSignal): Promise<SessionOpenSnapshot> {
    read.readers += 1;
    signal.addEventListener('abort', () => {
      read.readers -= 1;
      if (read.readers) return;
      read.controller.abort();
      this.dropOpen(sid, read);
    }, { once: true });
    return raceAbort(read.answer, signal);
  }

  private async retrySessionOpen(
    sid: string, epoch: unknown, signal: AbortSignal,
    onFailure: (cause: unknown, tries: number, retryNow: () => void) => void,
  ): Promise<SessionOpenSnapshot> {
    for (let tries = 0; ; tries += 1) {
      const asked = new AbortController();
      try {
        return await this.readSessionOpen(sid, epoch, signal);
      } catch (cause) {
        signal.throwIfAborted();
        // The attach works, so one refusal of its read can come from a proxy or an update.
        if (isRefusal(cause) && (epoch === undefined || tries >= REFUSED_ATTACH_TRIES)) throw cause;
        onFailure(cause, tries, () => asked.abort());
      }
      const wait = linkSignals([signal, asked.signal]);
      await abortableDelay(OPEN_RETRY_MS[Math.min(tries, OPEN_RETRY_MS.length - 1)], wait.signal);
      wait.release();
      signal.throwIfAborted();
    }
  }

  private async readSessionOpen(sid: string, epoch: unknown, signal: AbortSignal): Promise<SessionOpenSnapshot> {
    const archivedAt = this.cachedSession(sid)?.archived_at;
    const sections = this.isMember ? 'queued,transcript' : 'queued,transcript,live_views,input_views,model';
    const path = `/v1/sessions/${encodeURIComponent(sid)}?include=${sections}&limit=${FIRST_PAINT_TURNS}&iteration_limit=${TURN_STEP_LIMIT}&attachments=descriptors&summary=true`;
    const since = this.sessionTranscript(sid).state.seq;
    const { data } = await this.requestFull<Session & SessionViewsAnswer & {
      attach: AttachFloor; queued_turns: Turn[]; queue_paused: QueuePausedMarker | null;
      transcript: { turns: HeldTurn[]; total: number; offset: number; has_more: boolean };
      model_settings: SessionModel;
    }>('GET', path, undefined, signal, undefined, true, 0, undefined, undefined, OPEN_BODY_GAP_MS);
    signal.throwIfAborted();
    const { attach, queued_turns, queue_paused, transcript, live_views, input_views, model_settings, ...row } =
      this.isMember ? { ...data!, ...CLOSED_SECTIONS } : data!;
    if (typeof attach?.epoch !== 'string' || !Number.isSafeInteger(attach.cursor) ||
        !Array.isArray(queued_turns) || !Array.isArray(transcript?.turns) ||
        !Array.isArray(live_views?.views) || !Array.isArray(input_views?.requests) || !model_settings) {
      throw new Error('Gateway response omitted a session snapshot section');
    }
    if (typeof epoch === 'string' && attach.epoch !== epoch) throw new Error('Gateway event epoch changed during attach');
    const currentArchive = this.cachedSession(sid)?.archived_at;
    // Keep an archive change already confirmed while the read was in flight.
    const session = this.storeSessionDetail(sid, currentArchive === archivedAt ? row : { ...row, archived_at: currentArchive ?? null });
    const history = await this.storeTranscriptPage(sid, {
      turns: transcript.turns, offset: transcript.offset, total: transcript.total, hasMore: transcript.has_more,
    }, since, true, signal);
    signal.throwIfAborted();
    this.storeQueuedTurns(sid, queued_turns);
    this.queuePaused.set(sid, queue_paused ?? null);
    return { session, attach, transcript: history, liveViews: liveViewsFromWire(live_views.views).map(appSummary),
      inputViews: inputViewsFromWire(input_views.requests), model: model_settings };
  }

  /**
   * Whole-life usage rollup for ONE session. On-demand only: it is absent from
   * `listSessions` and snapshots, fetched when a row expands, and is `null` for
   * a session that has no turns yet. The gateway memoizes each decoded iteration.
   */
  async sessionUsage(sid: string, signal?: AbortSignal): Promise<SessionUsage | null> {
    const res = await this.request<{ usage: SessionUsage | null }>(
      'GET',
      `/v1/sessions/${encodeURIComponent(sid)}/usage`,
      undefined,
      signal,
    );
    return res.usage ?? null;
  }

  async sessionReview(sid: string, input: ReviewRequest, signal?: AbortSignal): Promise<ReviewResponse> {
    const path = `/v1/sessions/${encodeURIComponent(sid)}/review`;
    // Language checks and model calls may take longer than an ordinary API request.
    const runsTools = input.action === 'checks' || input.action === 'tests' || input.action === 'ai';
    const { data } = await this.requestFull<ReviewResponse>(
      'POST', path, input, signal, undefined, true, 0, undefined, runsTools ? 600_000 : undefined,
    );
    if (!data || typeof data.revision !== 'string' || !Array.isArray(data.files) || !Array.isArray(data.checkpoints)) {
      throw new Error('The gateway did not return a Review snapshot.');
    }
    return data;
  }

  async deleteSession(sid: string): Promise<unknown> {
    const result = await this.request('DELETE', `/v1/sessions/${encodeURIComponent(sid)}`);
    this.forgetDeletedSession(sid);
    return result;
  }

  /** Forget a confirmed local or remote deletion without issuing another DELETE. */
  forgetDeletedSession(sid: string): void {
    this.forgetSession(sid);
    GatewayClient.deletedSessions.add(this.snapshotKey('session', sid));
    clearDraftMessage(draftMessageKey(this.base, sid));
    void flushDraftMessages();
    // Keep every other row warm rather than replacing the list with a skeleton.
    const rows = this.cachedSessions();
    if (rows)
      writeSnapshot(
        this.snapshotKey('sessions'),
        rows.filter((row) => row.id !== sid),
      );
  }

  isSessionDeleted(sid: string): boolean {
    return GatewayClient.deletedSessions.has(this.snapshotKey('session', sid));
  }

  private withoutDeletedSessions(rows: Session[]): Session[] {
    return rows.some((row) => this.isSessionDeleted(row.id))
      ? rows.filter((row) => !this.isSessionDeleted(row.id))
      : rows;
  }

  private withoutDeletedProjectSessions(page: ProjectPage): ProjectPage {
    const rows = this.withoutDeletedSessions(page.rows);
    const awaiting = this.withoutDeletedSessions(page.awaiting);
    // A head snapshot written before Space shelves existed carries no `spaceSessions`,
    // and a restored page is handed straight to the list.
    const spaceSessions = this.withoutDeletedSessions(page.spaceSessions ?? []);
    if (rows === page.rows && awaiting === page.awaiting && spaceSessions === page.spaceSessions) return page;
    // `total` counts the WINDOW's own rows - the parked strip and the group
    // shelves stand beside it - so only a deleted row of this page moves it.
    const deleted = new Set(
      page.rows.filter((row) => this.isSessionDeleted(row.id)).map((row) => row.id),
    );
    return {
      ...page,
      rows,
      awaiting,
      spaceSessions,
      total: Math.max(0, page.total - deleted.size),
    };
  }

  /** Add an empty project root to the gateway's project inventory, idempotently. */
  async ensureProject(root: string): Promise<Project> {
    return this.request<Project>('POST', '/v1/projects/actions/ensure', { root });
  }

  /**
   * Rename a project, or move it and its sessions to another folder on the machine.
   * The gateway answers 400 for a folder that does not exist and 409 for a folder
   * another project already uses.
   */
  async updateProject(pid: string, change: { name?: string; root?: string }): Promise<void> {
    await this.request('PATCH', `/v1/projects/${encodeURIComponent(pid)}`, change);
  }

  /**
   * Delete a project AND every session in it.
   *
   * Plain `DELETE /v1/projects/:pid` only drops the row and scatters its members
   * to project-less, so the blast radius is explicit on the wire: `is_recursive`
   * is the destructive one, and it answers with the ids it deleted so the caches
   * can be pruned here instead of racing a re-read.
   */
  async deleteProject(pid: string): Promise<string[]> {
    const res = await this.request<{ deleted_session_ids?: string[] }>(
      'DELETE',
      `/v1/projects/${encodeURIComponent(pid)}?is_recursive=true`,
    );
    GatewayClient.deletedProjects.add(this.snapshotKey('project', pid));
    this.overview = this.withoutDeletedProjects(this.overview);
    const saved = this.cachedProjectsOverview();
    if (saved) writeSnapshot(this.snapshotKey('projects-overview'), this.withoutDeletedProjects(saved));
    const ids = res?.deleted_session_ids ?? [];
    for (const sid of ids) this.forgetDeletedSession(sid);
    return ids;
  }

  /**
   * Write a row the gateway just echoed into BOTH snapshots, so the list and the
   * session header repaint from cache with what it says instead of the stale row.
   */
  private absorbSessionRow(sid: string, row: Session): Session {
    const merged = reconcileSession(
      this.heldSessionRow(sid),
      row,
      readSnapshot<SessionGoal>(this.snapshotKey('goal', sid)),
    );
    this.forgetProjectHeads(sid, merged.root ?? undefined);
    writeSnapshot(this.snapshotKey('session', sid), merged);
    const rows = this.cachedSessions();
    if (rows) {
      writeSnapshot(
        this.snapshotKey('sessions'),
        rows.map((entry) => (entry.id === sid ? reconcileSession(entry, merged) : entry)),
      );
    }
    return merged;
  }

  /** Apply the gateway's current identity to the open session and its cached row. */
  noteSessionAgentName(sid: string, agentName: string): void {
    const previous = this.cachedSession(sid);
    if (previous) this.absorbSessionRow(sid, { ...previous, agent_name: agentName });
  }

  /** Apply the team summary of a live `session.team_updated` event to the cached row. */
  noteSessionTeam(sid: string, raw: unknown): Session | null {
    const previous = this.cachedSession(sid);
    const team = sessionTeamFromWire(raw);
    if (!previous || !team) return previous;
    return this.absorbSessionRow(sid, { ...previous, team });
  }

  /** Apply a live goal without allowing replay or an older HTTP snapshot to rewind it. */
  noteSessionGoal(sid: string, raw: unknown): Session | null {
    const previous = this.cachedSession(sid);
    const goal = sessionGoalFromWire(raw);
    if (!goal) return previous;
    const key = this.snapshotKey('goal', sid);
    const held = readSnapshot<SessionGoal>(key);
    if (!held || goal.revision > held.revision) writeSnapshot(key, goal);
    if (!previous) return null;
    return this.absorbSessionRow(sid, { ...previous, goal });
  }

  /** Pause or clear the goal at once. This is not a message and starts no turn. */
  async controlGoal(sid: string, action: GoalControl['action']): Promise<void> {
    this.noteSessionGoal(sid, await this.request('POST', `/v1/sessions/${encodeURIComponent(sid)}/goal`, { action }));
  }

  /** The latest goals of a session, oldest first. The last one is the present goal. */
  async sessionGoals(sid: string): Promise<SessionGoal[]> {
    const { goals } = await this.request<SessionGoals>('GET', `/v1/sessions/${encodeURIComponent(sid)}/goals`);
    return goals.flatMap((goal) => sessionGoalFromWire(goal) ?? []);
  }

  async switchSessionProject(sid: string, root: string | null, projectId: string | null): Promise<Session> {
    const path = `/v1/sessions/${encodeURIComponent(sid)}`;
    // Changing the root also moves a filed session. Loose sessions need a separate assignment.
    if (root) {
      const previous = this.cachedSession(sid);
      const row = await this.request<Session>('PATCH', path, { root });
      fileFolders(this).forget(sid);
      this.forgetProjectHeads(sid, previous?.root ?? undefined);
      const updated = this.absorbSessionRow(sid, row);
      if (row.project_id === projectId) return updated;
    }
    return this.absorbSessionRow(sid, await this.request<Session>('PATCH', path, { project_id: projectId }));
  }

  /** Rename a session. The gateway echoes the updated meta row. */
  async renameSession(sid: string, title: string): Promise<Session> {
    return this.absorbSessionRow(
      sid,
      await this.request<Session>('PATCH', `/v1/sessions/${encodeURIComponent(sid)}`, { title }),
    );
  }

  /**
   * Star or unstar a session. The star is the GATEWAY's fact, not this device's:
   * the reply carries the `favorite_rank` it allocated, every other client of the
   * machine reads the same one, and nothing local is kept that could disagree.
   */
  async setSessionFavorite(sid: string, isFavorite: boolean): Promise<Session> {
    return this.absorbSessionRow(
      sid,
      await this.request<Session>('PATCH', `/v1/sessions/${encodeURIComponent(sid)}`, {
        is_favorite: isFavorite,
      }),
    );
  }

  /**
   * Put a session away, or take it back. The stamp is the GATEWAY's: the reply carries the
   * `archived_at` it wrote, both snapshots take it, and every other client of the machine
   * reads the same decision — nothing local is kept that could disagree.
   *
   * A session still holding work is refused with 409 `session-busy`; taking one back is never
   * refused.
   */
  async setSessionArchived(sid: string, archived: boolean): Promise<Session> {
    return this.absorbSessionRow(
      sid,
      await this.request<Session>('PATCH', `/v1/sessions/${encodeURIComponent(sid)}`, {
        archived,
      }),
    );
  }

  /**
   * Put many sessions away in one request (#387). `scope` names them as the gateway counts
   * them: a project `root` (blank is `No project`), with `loose` only the rows outside a Space,
   * or the `ids` a search answered. The gateway never archives a session that is still
   * working; it answers it under `working`. With `dryRun` nothing changes, and `archived`
   * lists what a real call would archive.
   */
  async archiveSessions(
    scope: { root?: string; ids?: readonly string[]; loose?: boolean },
    dryRun = false,
  ): Promise<{ archived: string[]; working: string[] }> {
    const answer = await this.request<{ archived?: string[]; working?: string[] }>(
      'POST',
      '/v1/sessions/actions/archive',
      { ...scope, dry_run: dryRun },
    );
    return { archived: answer.archived ?? [], working: answer.working ?? [] };
  }
  /**
   * The Spaces of this machine, by name. They belong to no project.
   *
   * `archived` picks the view: `'only'` answers the Spaces that were put away.
   * `bands` cuts one page, and the answer then carries `total` and `has_more`.
   */
  async listSpaces(
    signal?: AbortSignal,
    archived: ArchiveView = 'exclude',
    bands?: BandWindow,
  ): Promise<SpacePage> {
    const query = new URLSearchParams();
    if (archived !== 'exclude') query.set('archived', archived);
    if (bands) {
      query.set('limit', String(bands.limit));
      query.set('offset', String(bands.offset));
    }
    const wall = this.spaceWallKey(archived, bands);
    const opens = archived === 'exclude' && (bands?.offset ?? 0) === 0;
    const durable = this.snapshotKey('spaces-wall', ALL_SPACES);
    const saved = opens ? (snapshots.get(durable) as SavedSpaceWall | undefined) : undefined;
    // Each reader polls every wall that it paints (see the gateway handler). Ask with the
    // validator of the page held for this question, so a poll with no change is a 304.
    // A cold start takes the validator from the saved wall.
    const pin =
      GatewayClient.spaceWallValidators.get(wall) ??
      (saved?.key === wall && saved.etag ? { etag: saved.etag, page: saved.page } : undefined);
    const res = await this.requestFull<SpacePage>(
      'GET',
      `/v1/spaces${query.size > 0 ? `?${query.toString()}` : ''}`,
      undefined,
      signal,
      pin ? { 'If-None-Match': pin.etag } : undefined,
    );
    const held = res.status === 304 && pin ? pin : null;
    const page = held ? held.page : (res.data as SpacePage);
    const etag = held ? held.etag : res.etag;
    const validators = GatewayClient.spaceWallValidators;
    validators.delete(wall);
    if (etag && Array.isArray(page?.spaces)) {
      validators.set(wall, { etag, page });
      if (validators.size > SPACE_WALL_VALIDATOR_LIMIT)
        validators.delete(validators.keys().next().value!);
    }
    if (opens && Array.isArray(page?.spaces)) this.saveOpeningWall(wall, page, etag);
    return page;
  }

  /**
   * The live Spaces as the last head of the session list carried them, or `null` when that
   * head carried none (a head held from disk). It is the page `listSpaces()` answers,
   * so a fleet read needs no `/v1/spaces` read of its own.
   */
  headSpaces(): SpacePage | null {
    if (this.headWall) return this.headWall;
    const spaces = this.headSpaceRows;
    if (!spaces) return null;
    const page: SpacePage = {
      spaces,
      total: spaces.length,
      session_total: spaces.reduce((sum, space) => sum + (space.session_count ?? 0), 0),
      limit: null,
      offset: 0,
      has_more: false,
    };
    this.headWall = page;
    this.saveOpeningWall(this.spaceWallKey('exclude'), page);
    return page;
  }

  /**
   * Save the live Spaces, so the next cold start names their bands before a read comes
   * back (`heldSpaces`). The same page is not written again.
   */
  private saveOpeningWall(wall: string, page: SpacePage, etag?: string | null): void {
    const durable = this.snapshotKey('spaces-wall', ALL_SPACES);
    const current = snapshots.get(durable) as SavedSpaceWall | undefined;
    if (current?.key !== wall || current.page !== page || current.etag !== (etag ?? undefined))
      writeSnapshot(durable, etag ? { key: wall, etag, page } : { key: wall, page });
  }

  /** The Spaces this reader was answered last time, or `null`. Only the live page is kept. */
  heldSpaces(archived: ArchiveView = 'exclude', bands?: BandWindow): SpacePage | null {
    const saved = readSnapshot<{ key: string; page: SpacePage }>(
      this.snapshotKey('spaces-wall', ALL_SPACES),
    );
    return saved?.key === this.spaceWallKey(archived, bands) ? saved.page : null;
  }

  /** The question a page of the Spaces answered, as one string. */
  private spaceWallKey(archived: ArchiveView, bands?: BandWindow): string {
    return [this.scope, archived, bands ? `${bands.limit}:${bands.offset}` : ''].join('\u0000');
  }

  /** A Space changed on this device must not be painted from a page saved before the change. */
  private forgetSpaceWalls(): void {
    snapshots.delete(this.snapshotKey('spaces-wall', ALL_SPACES));
    snapshots.delete(this.snapshotKey('project-head', ALL_SPACES));
  }

  /** Create a Space. It belongs to no project, and two Spaces can have one name. */
  async createSpace(name: string, color?: string): Promise<Space> {
    const space = await this.request<Space>(
      'POST',
      '/v1/spaces',
      color ? { name, color } : { name },
    );
    this.forgetSpaceWalls();
    return space;
  }

  /** Rename, recolour, archive or restore a Space. */
  async updateSpace(
    gid: string,
    fields: { name?: string; color?: string; archived?: boolean },
  ): Promise<Space> {
    const space = await this.request<Space>(
      'PATCH',
      `/v1/spaces/${encodeURIComponent(gid)}`,
      fields,
    );
    this.forgetSpaceWalls();
    return space;
  }

  /**
   * Drop a Space and say what becomes of its members. `'detach'` (the default) leaves
   * every session where it is; `'with-sessions'` also deletes the sessions that are in no
   * other Space — the second answer the delete dialog offers. The gateway names both
   * lists, so the rows this device holds lose the Space they were filed under, or
   * disappear, without racing a re-read.
   */
  async deleteSpace(
    gid: string,
    sessions: 'detach' | 'with-sessions' = 'detach',
  ): Promise<{ detached: string[]; deleted: string[] }> {
    const res = await this.request<{
      scattered_session_ids?: string[];
      deleted_session_ids?: string[];
    }>(
      'DELETE',
      `/v1/spaces/${encodeURIComponent(gid)}${
        sessions === 'with-sessions' ? '?sessions=delete' : ''
      }`,
    );
    this.forgetSpaceWalls();
    const detached = res?.scattered_session_ids ?? [];
    const deleted = res?.deleted_session_ids ?? [];
    for (const sid of detached) {
      const row = this.cachedSession(sid);
      if (row) this.absorbSessionRow(sid, { ...row, space_ids: row.space_ids?.filter((id) => id !== gid) });
    }
    for (const sid of deleted) this.forgetDeletedSession(sid);
    return { detached, deleted };
  }

  /**
   * Add a session to a Space, or take it out. Its project and its other Spaces stay. The
   * gateway echoes the refreshed row, so the bands paint its answer and not a guess.
   */
  async setSessionInSpace(sid: string, gid: string, isMember: boolean): Promise<Session> {
    const row = await this.request<Session>(
      isMember ? 'PUT' : 'DELETE',
      `/v1/sessions/${encodeURIComponent(sid)}/spaces/${encodeURIComponent(gid)}`,
    );
    this.forgetSpaceWalls();
    return this.absorbSessionRow(sid, row);
  }

  /**
   * Tell the gateway how far the reader has got in this session. The mark is the
   * GATEWAY's, not this device's: the TUI, this app and another phone clear the
   * same badge, and it never moves backwards. Leaving `seenAnswers` out marks
   * every settled answer read.
   *
   * Housekeeping, like `forgetVoiceJob`: a failed mark is nothing to report,
   * because the next time this session is on screen it is marked again.
   */
  async markSessionRead(sid: string, seenAnswers?: number): Promise<void> {
    try {
      const mark = await this.request<{ is_unread?: boolean; seen_answers?: number }>(
        'PUT',
        `/v1/sessions/${encodeURIComponent(sid)}/read`,
        seenAnswers === undefined ? {} : { seen_answers: seenAnswers },
      );
      const previous = this.cachedSession(sid);
      if (!previous) return;
      // Paint the answer straight into the cached row, so a cold start from the
      // snapshot does not show a badge the gateway has already retired.
      const isUnread = mark?.is_unread === true;
      const behind = Number(previous.answer_count ?? 0) - Number(mark?.seen_answers ?? 0);
      this.absorbSessionRow(sid, {
        ...previous,
        is_unread: isUnread,
        unread_answers: isUnread ? Math.max(0, behind) : 0,
      });
    } catch {
      // The reader's position is sent again the next time the session is open.
    }
  }

  /**
   * Merge a freshly fetched slice onto the rows we already hold, BY TURN ID.
   * Windowed fetches overlap (the newest page re-covers turns we painted an hour
   * ago), so positional splicing would duplicate or reorder them; matching on id
   * keeps one row per turn and reuses the old object whenever the wire repeated
   * itself, which is what makes the memoised usage fold and `memo`'d rows hit.
   */
  private mergeTurns(
    previous: HeldTurn[] | null,
    incoming: HeldTurn[],
    where: 'tail' | 'head',
  ): HeldTurn[] {
    if (!previous?.length) return incoming;
    if (!incoming.length) return previous;
    // Refreshing the same page needs neither a full history index nor a copy.
    const start = where === 'tail' ? previous.length - incoming.length : 0;
    const aligned = start >= 0 && incoming.every((turn, i) => previous[start + i]?.turn_id === turn.turn_id);
    const index = aligned ? null : new Map(previous.map((turn, at) => [turn.turn_id, at]));
    let merged = previous;
    const fresh: HeldTurn[] = [];
    for (let i = 0; i < incoming.length; i++) {
      const turn = incoming[i];
      const at = index ? index.get(turn.turn_id) : start + i;
      if (at === undefined) {
        fresh.push(turn);
      } else if (turn.status === 'running' && (merged[at] as SettledTurn).provisional) {
        // The page was read before the turn ended.
        continue;
      } else if (!sameJson(merged[at], turn)) {
        if (merged === previous) merged = previous.slice();
        merged[at] = turn;
      }
    }
    if (!fresh.length) return merged;
    return where === 'head' ? fresh.concat(merged) : merged.concat(fresh);
  }

  /**
   * One windowed transcript request. `limit`/`offset` are sliced by the gateway
   * BEFORE it hydrates iterations and attachments, which is the whole saving: a
   * 247-turn session costs ~750 ms and 40 MB whole, ~50 ms and 4 MB for the
   * newest 30 — and the gateway caps a page in BYTES too, so it may answer with
   * FEWER rows than asked and a HIGHER `offset` than the one requested. Page
   * from the returned `offset`; it is the only cursor that is true. A gateway
   * too old to know the params answers with the full
   * transcript and no `total`, so we synthesise the window from what arrived and
   * everything below still works.
   */
  private async fetchTranscriptPage(
    sid: string,
    query: Record<string, number>,
    signal?: AbortSignal,
    urgent = false,
  ): Promise<TranscriptPage> {
    const search = new URLSearchParams();
    for (const [key, value] of Object.entries(query)) search.set(key, String(value));
    search.set('iteration_limit', String(TURN_STEP_LIMIT));
    search.set('attachments', 'descriptors');
    const suffix = search.toString();
    const response = await this.request<{
      turns?: HeldTurn[];
      total?: number;
      offset?: number;
      has_more?: boolean;
    }>(
      'GET',
      `/v1/sessions/${encodeURIComponent(sid)}/transcript${suffix ? `?${suffix}` : ''}`,
      undefined,
      signal,
      urgent,
    );
    const turns = response.turns ?? [];
    const total = typeof response.total === 'number' ? response.total : turns.length;
    const offset =
      typeof response.offset === 'number' ? response.offset : Math.max(0, total - turns.length);
    return {
      turns,
      total,
      offset,
      hasMore: typeof response.has_more === 'boolean' ? response.has_more : offset > 0,
    };
  }

  /** Read one durable Activity window without adding it to the transcript cache. */
  async activityPage(
    sid: string,
    id: string,
    after = 0,
    q = '',
    signal?: AbortSignal,
  ): Promise<ActivityProjection> {
    const query = new URLSearchParams({ after: String(after), limit: '32' });
    if (q) query.set('q', q);
    const raw = await this.request<unknown>(
      'GET',
      `/v1/sessions/${encodeURIComponent(sid)}/activity/${encodeURIComponent(id)}?${query}`,
      undefined,
      signal,
    );
    const page = activityProjectionFromWire(raw);
    if (!page?.history || page.history.id !== id || page.history.after !== after) {
      throw new Error('Activity response does not match the requested history window.');
    }
    return page;
  }

  /** Explicit whole-file export; unlike normal navigation this allocates a Blob. */
  async activityExport(
    sid: string,
    id: string,
    signal?: AbortSignal,
    revision?: number,
  ): Promise<Blob> {
    const path = `/v1/sessions/${encodeURIComponent(sid)}/activity/${encodeURIComponent(id)}/export`;
    const query = revision === undefined ? '' : `?revision=${encodeURIComponent(revision)}`;
    const response = await this.sessionFile(path + query, { signal });
    const blob = await response.blob();
    const incomplete = '\n\nINCOMPLETE EXPORT: Activity changed. Reload and retry.\n';
    // The server can mark a failed stream after HTTP 200 has already been sent.
    // Inspect only its ASCII trailer, not a second copy of the entire export.
    if ((await blob.slice(-incomplete.length).text()) === incomplete)
      throw new Error('Activity changed. Reload and retry.');
    return blob;
  }

  /**
   * One request that carries a whole session file. It has no deadline: a long session takes
   * the time that it needs. A refusal carries the words of the gateway.
   */
  private async sessionFile(path: string, init: RequestInit = {}): Promise<Response> {
    let response: Response;
    try {
      response = await this.send(path, { ...init, headers: this.headers(init.headers) });
    } catch (cause) {
      if (init.signal?.aborted) throw cause;
      throw new GatewayError(0, `network error: ${errorOfDiagnostic(cause)}`);
    }
    if (!response.ok) {
      const body: unknown = await response.json().catch(() => undefined);
      throw new GatewayError(response.status, errorText(body, response.status), body);
    }
    return response;
  }

  /** One whole export file as a Blob. */
  private async exportBlob(path: string, signal?: AbortSignal): Promise<Blob> {
    return (await this.sessionFile(path, { signal })).blob();
  }

  /** The session as one HTML page that opens in a browser without a gateway. */
  transcriptHtml(sid: string, signal?: AbortSignal): Promise<Blob> {
    return this.exportBlob(`/v1/sessions/${encodeURIComponent(sid)}/transcript.html`, signal);
  }

  /** The session as one Markdown file. */
  transcriptMarkdown(sid: string, signal?: AbortSignal): Promise<Blob> {
    return this.exportBlob(`/v1/sessions/${encodeURIComponent(sid)}/transcript.md`, signal);
  }

  /** The `.vissnap` bytes of the session, which Vis imports as a new session. */
  sessionSnapshot(sid: string, signal?: AbortSignal): Promise<Blob> {
    return this.exportBlob(`/v1/sessions/${encodeURIComponent(sid)}/snapshot`, signal);
  }

  /** The session and its child trajectories as an ATIF file. */
  sessionTrajectory(sid: string, signal?: AbortSignal): Promise<Blob> {
    return this.exportBlob(`/v1/sessions/${encodeURIComponent(sid)}/trajectory.json`, signal);
  }

  /**
   * Import a snapshot or an ATIF file as a new session and answer its row. `root` is the
   * project folder of the new session, and `spaceId` puts it in that Space.
   */
  async importSession(file: Blob, to: { root?: string; spaceId?: string } = {}): Promise<Session> {
    const query = new URLSearchParams();
    if (to.root) query.set('root', to.root);
    if (to.spaceId) query.set('space_id', to.spaceId);
    const response = await this.sessionFile(`/v1/sessions/actions/import?${query}`, {
      method: 'POST',
      headers: { 'Content-Type': 'application/octet-stream' },
      body: file,
    });
    return (await response.json()) as Session;
  }

  /** How much of `sid`'s transcript we hold, and how much older history exists. */
  transcriptWindow(sid: string): TranscriptWindow {
    return (
      transcriptWindows.get(this.snapshotKey('transcript', sid)) ?? {
        offset: 0,
        total: this.cachedTranscript(sid)?.length ?? 0,
      }
    );
  }

  /**
   * The NEWEST page of a session's transcript, merged onto whatever we already
   * hold (so earlier pages the user pulled in stay loaded). `urgent` reads it
   * ahead of queued polls; see `awaitGatewaySlot`.
   */
  async transcript(
    sid: string,
    signal?: AbortSignal,
    limit: number = FIRST_PAINT_TURNS,
    urgent = false,
  ): Promise<HeldTurn[]> {
    if (signal?.aborted) throw new DOMException('Aborted', 'AbortError');
    const key = `${this.snapshotKey('transcript', sid)}:${limit}`;
    const pending = transcriptReads.get(key);
    if (pending) return pending;
    const read = this.readTranscript(sid, limit, urgent).finally(() => {
      if (transcriptReads.get(key) === read) transcriptReads.delete(key);
    });
    transcriptReads.set(key, read);
    return read;
  }

  private async readTranscript(
    sid: string,
    limit: number,
    urgent: boolean,
  ): Promise<HeldTurn[]> {
    const since = this.sessionTranscript(sid).state.seq;
    const page = await this.fetchTranscriptPage(sid, { limit }, undefined, urgent);
    return this.storeTranscriptPage(sid, page, since, urgent);
  }

  /** Put the steps of read turns in the store and take from it the steps of each turn. */
  private holdSteps(sid: string, turns: HeldTurn[], since: number): HeldTurn[] {
    const store = this.sessionTranscript(sid);
    store.page(turns, since);
    return store.wholeRows(turns);
  }

  private async storeTranscriptPage(
    sid: string,
    page: TranscriptPage,
    since: number,
    urgent: boolean,
    signal?: AbortSignal,
  ): Promise<HeldTurn[]> {
    const key = this.snapshotKey('transcript', sid);
    const compose = () => {
      const cached = this.cachedTranscript(sid);
      const held = transcriptWindows.get(key);
      const heldOffset = cached?.length ? (held?.offset ?? 0) : page.offset;
      // We hold rows [heldOffset, heldOffset + cached.length). A newest page that
      // starts BEYOND that runs past a GAP: the session grew by more than one page
      // since we last looked (app backgrounded while the TUI kept working), and
      // concatenating would paint turn 123 straight into turn 223 — a hole no
      // "load earlier" can reach, because it only ever walks back from turn 123.
      // Drop the stale rows and restart the window at this page instead.
      const adjoins = !cached?.length || page.offset <= heldOffset + cached.length;
      // Both sides are contiguous slices with a known offset, so split the page at
      // our oldest row instead of trusting "unseen id ⇒ newer": a page that reaches
      // FURTHER BACK than we hold (a deleted turn, a smaller earlier limit) would
      // otherwise append ancient turns to the BOTTOM of the transcript.
      const before = adjoins
        ? Math.max(0, Math.min(page.turns.length, heldOffset - page.offset))
        : 0;
      return {
        turns: adjoins
          ? this.mergeTurns(
              this.mergeTurns(cached, page.turns.slice(before), 'tail'),
              page.turns.slice(0, before),
              'head',
            )
          : page.turns,
        windowOffset: adjoins ? Math.min(heldOffset, page.offset) : page.offset,
      };
    };
    const fetched = this.holdSteps(sid, page.turns, since);
    page = { ...page, turns: fetched };
    let { turns, windowOffset } = compose();
    // A 'running' row we hold from BEFORE this page is a placeholder that no newest
    // page covers again: the byte cap can answer with ONE large newest turn (a
    // long trace can fill the page). Kept, it told the screen that turn never
    // ended, so the finished answer painted as an empty row below everything.
    // Read each such row by its own index; one row always comes back.
    const stale = [...turns.entries()].filter(
      ([at, row]) => row.status === 'running' && windowOffset + at < page.offset,
    );
    if (stale.length) {
      const repaired = await Promise.all(
        stale.map(([at, row]) =>
          this.fetchTranscriptPage(sid, { offset: windowOffset + at, limit: 1 }, signal, urgent)
            // Indexes move when a turn is deleted: take only the row we asked about.
            .then((older) => older.turns.filter((turn) => turn.turn_id === row.turn_id))
            // The newest page is still an answer; the next read tries the row again.
            .catch(() => []),
        ),
      );
      // Another read can write the cache during these requests: compose again from
      // it, so this write does not put back rows that read replaced.
      ({ turns, windowOffset } = compose());
      const held = new Set(turns.map((turn) => turn.turn_id));
      turns = this.mergeTurns(
        turns,
        this.holdSteps(sid, repaired.flat().filter((turn) => held.has(turn.turn_id)), since),
        'tail',
      );
    }
    signal?.throwIfAborted();
    writeSnapshot(key, turns);
    // The window starts at the OLDEST row we hold, which may predate this page.
    transcriptWindows.set(key, { offset: windowOffset, total: page.total });
    // Stamp with the freshest meta row we hold, so a caller that already knows
    // the session did not move can skip the next fetch entirely — but ONLY when
    // that row is describing THIS body. The row is a SEPARATE observation of the
    // session, and the settle path deliberately refreshes it while the transcript
    // page is still in flight: stamping a body that is one turn short with a row
    // that already counts that turn is how a transcript stopped revalidating
    // while it was missing the newest answer.
    const meta = this.cachedSession(sid);
    transcriptStamps.set(
      key,
      typeof meta?.turn_count === 'number' && meta.turn_count !== page.total
        ? ''
        : transcriptStamp(meta),
    );
    return turns;
  }

  /**
   * The newest transcript page for a screen that opens with nothing to paint. It
   * joins a read already in flight for this session — `warmTranscript` starts one
   * when the reader reaches for its row — so the click costs no second request.
   * Without one, it reads the page ahead of queued polls.
   */
  async openingTranscript(sid: string, signal?: AbortSignal): Promise<HeldTurn[]> {
    const warming = transcriptPrefetches.get(this.snapshotKey('transcript', sid));
    if (warming && (await warming)) {
      const rows = this.cachedTranscript(sid);
      if (rows) return rows;
    }
    return this.transcript(sid, signal, FIRST_PAINT_TURNS, true);
  }

  /**
   * Pull the page of history immediately BEFORE the oldest row we hold. Returns
   * `null` when the beginning is already loaded, so the caller can hide its
   * "load earlier" affordance without a round-trip.
   */
  async transcriptEarlier(
    sid: string,
    signal?: AbortSignal,
    limit: number = TRANSCRIPT_PAGE,
    urgent = false,
  ): Promise<HeldTurn[] | null> {
    const key = this.snapshotKey('transcript', sid);
    const window = this.transcriptWindow(sid);
    if (window.offset <= 0) return null;
    const offset = Math.max(0, window.offset - limit);
    const since = this.sessionTranscript(sid).state.seq;
    const page = await this.fetchTranscriptPage(
      sid,
      { offset, limit: window.offset - offset },
      signal,
      urgent,
    );
    const turns = this.mergeTurns(
      this.cachedTranscript(sid), this.holdSteps(sid, page.turns, since), 'head');
    writeSnapshot(key, turns);
    transcriptWindows.set(key, { offset: page.offset, total: page.total });
    return turns;
  }

  /**
   * EVERY artifact this session ever produced, in ONE byte-free request.
   *
   * The transcript arrives newest-page-first, so a gallery derived from the
   * rows we hold listed only what the reader had already paged back to. The
   * gateway indexes the whole session instead; the bytes stay lazy behind
   * `attachmentUrl`.
   */
  /**
   * Forget one stored secret. `false` when no stored secret had the name; a name that
   * configuration owns refuses instead (`409 secret-in-config`).
   */
  deleteSessionSecret(sid: string, name: string): Promise<boolean> {
    return this.request<boolean>(
      'DELETE',
      `/v1/sessions/${encodeURIComponent(sid)}/secrets/${encodeURIComponent(name)}`,
    );
  }

  async sessionArtifacts(sid: string, signal?: AbortSignal): Promise<SessionArtifactRow[]> {
    if (this.isMember) return [];
    const response = await this.request<{ artifacts?: SessionArtifactRow[] }>(
      'GET',
      `/v1/sessions/${encodeURIComponent(sid)}/artifacts`,
      undefined,
      signal,
    );
    return response.artifacts ?? [];
  }

  /**
   * Revalidate the transcript against a session meta row and fetch ONLY when
   * that row says a turn was actually persisted. Returns `null` when the cached
   * rows are still current — the caller keeps its state, its scroll, and its
   * rendered markdown, and the body never crosses the wire. `urgent` reads the page
   * ahead of queued polls.
   */
  async transcriptIfMoved(
    sid: string,
    row: Session | null,
    signal?: AbortSignal,
    urgent = false,
  ): Promise<HeldTurn[] | null> {
    const key = this.snapshotKey('transcript', sid);
    const warming = transcriptPrefetches.get(key);
    if (warming) {
      const prepared = await warming;
      if (signal?.aborted) return null;
      const expected = row && transcriptPrefetchStamp(row);
      if (prepared && expected && transcriptPrefetchStamps.get(key) === expected)
        return this.cachedTranscript(sid);
    }
    const stamp = transcriptStamp(row);
    const cached = this.cachedTranscript(sid);
    // A cached transcript holding a 'running' row is PROVISIONAL: that row is a
    // placeholder the gateway persists while a turn is in flight, and it carries
    // no outcome. The stamp cannot see the turn end (`modified_at` is the newest
    // turn's START), so the row decides: once it no longer names that turn as
    // live, read again, or the caller paints a spinner for work that is over.
    // While it still does, the turn's own events drive the reread; reading the
    // page on every 5 s reconcile tick of a running turn was pure waste.
    const provisional = !!cached?.some(
      (turn) => (turn as SettledTurn).provisional ||
        (turn.status === 'running' && !turnStillLive(row, turn)),
    );
    // …and the rows we hold have to ACCOUNT for the row we are revalidating
    // against. `total` is the gateway's own count of this session's turns — the
    // same population `turn_count` counts — so a row that counts more turns than
    // the body holds is describing an answer the body is missing, whatever the
    // stamp says. Without this check one poisoned stamp (see `transcript`) made
    // every later revalidation answer "nothing moved" for the rest of the
    // session's life: the list showed an answer, and opening the session painted
    // the transcript from before it. The stamp is persisted, so this is also the
    // repair path for a snapshot written by an older build.
    const short =
      typeof row?.turn_count === 'number' && row.turn_count > this.transcriptWindow(sid).total;
    if (stamp && cached !== null && !provisional && !short && transcriptStamps.get(key) === stamp)
      return null;
    const turns = await this.transcript(sid, signal, FIRST_PAINT_TURNS, urgent);
    if (stamp) transcriptStamps.set(key, stamp);
    return turns;
  }

  async transcriptMd(sid: string, signal?: AbortSignal): Promise<string> {
    return this.requestBody(
      'GET',
      `/v1/sessions/${encodeURIComponent(sid)}/transcript.md`,
      { signal },
      (response) => response.text(),
    );
  }

  /**
   * The banner this session would raise right now, worded by the GATEWAY: the same two lines
   * the gateway push service sends a phone. The desktop app has no push channel and raises its own
   * alerts (`lib/desktop-notify.ts`), so it reads what they say from here rather than keeping
   * a second wording of its own.
   */
  sessionAlert(
    sid: string,
    reason: 'answer' | 'question',
    signal?: AbortSignal,
  ): Promise<SessionAlert> {
    return this.request<SessionAlert>(
      'GET',
      `/v1/sessions/${encodeURIComponent(sid)}/alert?reason=${reason}`,
      undefined,
      signal,
    );
  }

  /**
   * ONE produced artifact's retained source —
   * `GET /v1/sessions/:sid/iterations/:iid/attachments/:idx`, the endpoint the
   * step and transcript descriptors index. `<img src>` cannot
   * carry the bearer header a token-gated gateway demands, so the bytes are
   * fetched WITH the auth headers and retained as both a Blob and an object URL.
   *
   * THREE TIERS, and the network is the LAST one: the source this document
   * already made; else the bytes this DEVICE already downloaded, from the
   * persistent store in `attachment-cache`; else, and only then, the gateway.
   * An artifact is immutable, so every consumer shares exactly one download.
   */
  private attachmentSource(
    sid: string,
    iterationId: string,
    index: number,
    isLong: boolean,
  ): Promise<ObjectUrl> {
    const key = GatewayClient.attachmentKey(sid, iterationId, index);
    const cached = this.attachmentSources.get(key);
    if (cached) {
      // Map insertion order IS the eviction order, so a source asked for AGAIN
      // has to re-insert or the artifacts back on screen stay first in line.
      this.attachmentSources.delete(key);
      this.attachmentSources.set(key, cached);
      return cached;
    }
    const endpoint = this.attachmentEndpoint(sid, iterationId, index);
    const saved = this.scope === this.base ? endpoint : `${endpoint}?reader=${encodeURIComponent(this.scope)}`;
    const left = new AbortController();
    const download: AttachmentDownload = { owner: this, key, controller: left, isLeft: false, isQueued: false };
    const pending = (async () => {
      const stored = await readCachedAttachment(saved);
      if (stored) {
        this.attachmentSizes.set(key, stored.size);
        return playableSource(stored);
      }
      let blob: Blob | null = null;
      // The live descriptor can beat the durable attachment row by a few hundred
      // milliseconds. A 404 here means "not landed yet", not "this picture is
      // broken"; each retry is its own diagnostic request.
      const landingDelays = [60, 140, 300, 600];
      for (let attempt = 0; ; attempt += 1) {
        const gate = slotsOf(this.base, 'downloads');
        let release = takeGatewaySlot(gate, !isLong);
        if (!release) {
          download.isQueued = true;
          this.endLeftDownloads();
          release = await awaitGatewaySlot(gate, !isLong, left.signal);
          download.isQueued = false;
        }
        const diagnostic = startRequestDiagnostic(this.base, 'GET', endpoint, {
          transport: 'fetch',
          attempt: attempt + 1,
        });
        const deadline = answerDeadline();
        const limit = linkSignals([left.signal, deadline.signal]);
        let status = 0;
        let failure: { cause: unknown } | undefined;
        try {
          const response = await raceAbort(
            this.send(endpoint.slice(this.base.length), { headers: this.headers(), signal: limit.signal }),
            limit.signal,
          );
          status = response.status;
          if (response.ok) {
            blob = await raceAbort(
              deadline.whole(response).then((answer) => answer.blob()),
              limit.signal,
            );
          } else {
            const error = new GatewayError(response.status, `HTTP ${response.status}`);
            failure = { cause: error };
            if (response.status !== 404 || attempt >= landingDelays.length) throw error;
          }
        } catch (cause) {
          const error = deadline.signal.aborted
            ? new GatewayError(0, 'attachment download timed out')
            : cause instanceof GatewayError
              ? cause
              : new GatewayError(0, `network error: ${errorOfDiagnostic(cause)}`);
          failure = { cause: error };
          throw error;
        } finally {
          finishRequestDiagnostic(diagnostic, {
            status,
            failure,
            timedOut: deadline.signal.aborted,
          });
          deadline.clear();
          limit.release();
          release();
        }
        if (blob) break;
        await new Promise<void>((resolve) => window.setTimeout(resolve, landingDelays[attempt]));
      }
      this.attachmentSizes.set(key, blob.size);
      // Keeping it is best-effort and never blocks the source it just produced.
      void writeCachedAttachment(saved, blob);
      return playableSource(blob);
    })().finally(() => attachmentDownloads.delete(download));
    pending.catch(() => {
      if (this.attachmentSources.get(key) === pending) this.attachmentSources.delete(key);
    });
    this.attachmentSources.set(key, pending);
    attachmentDownloads.add(download);
    // Twice: once for the COUNT bound, which is knowable immediately, and again
    // when the bytes have landed and the SIZE bound finally has numbers to add.
    this.evictAttachmentSources();
    void pending.then(
      () => this.evictAttachmentSources(),
      () => undefined,
    );
    return pending;
  }

  private attachmentDownload(key: string): AttachmentDownload | undefined {
    return Array.from(attachmentDownloads).find((download) =>
      download.owner === this && download.key === key && !download.controller.signal.aborted);
  }

  /**
   * End the downloads that no tile shows any more, but only when another one needs a place:
   * a reader who comes back to a clip finds it further on, not at its start.
   */
  private endLeftDownloads(): void {
    const downloads = Array.from(attachmentDownloads).filter(({ owner, controller }) =>
      owner.base === this.base && !controller.signal.aborted);
    const isPlaceNeeded = downloads.some((download) => download.isQueued && !download.isLeft);
    for (const { owner, key, controller, isLeft, isQueued } of downloads) {
      if (!isLeft || !(isPlaceNeeded || isQueued)) continue;
      const source = owner.attachmentSources.get(key);
      owner.attachmentSources.delete(key);
      controller.abort();
      // Bytes from the store of the device can still come after this.
      void source?.then((late) => late.dispose(), () => undefined);
    }
  }

  /**
   * The retained object URL used by image, audio, video, PDF, and frame elements. `isLong` is
   * a recording or a clip that loads by itself, so it leaves a place to the rest.
   */
  attachmentUrl(sid: string, iterationId: string, index: number, isLong = false): Promise<string> {
    return this.attachmentSource(sid, iterationId, index, isLong).then((source) => source.url);
  }

  /** The same retained download, read directly without fetching its object URL. */
  attachmentBlob(sid: string, iterationId: string, index: number): Promise<Blob> {
    // A save goes on after its tile is gone.
    const release = this.retainAttachment(sid, iterationId, index);
    return this.attachmentSource(sid, iterationId, index, false).then((source) => source.blob).finally(release);
  }

  /**
   * A signed address of a `reference` attachment (#451) —
   * `GET /v1/sessions/:sid/iterations/:iid/attachments/:idx/link`. The file stays on the
   * gateway machine, so its bytes never pass through `attachmentSource`: a PDF reader
   * reads parts of it, and a download link or another app opens the address itself.
   */
  async attachmentLink(
    sid: string,
    iterationId: string,
    index: number,
    signal?: AbortSignal,
  ): Promise<AttachmentLink> {
    const link = await this.request<Partial<AttachmentLink>>(
      'GET',
      `/v1/sessions/${encodeURIComponent(sid)}/iterations/${encodeURIComponent(iterationId)}/attachments/${index}/link`,
      undefined,
      signal,
    );
    if (typeof link?.content_url !== 'string' || typeof link.expires_at !== 'number') {
      throw new GatewayError(0, 'attachment link: the gateway sent no address');
    }
    return { content_url: link.content_url, expires_at: link.expires_at };
  }

  /** Where ONE artifact is served from — its identity in every tier of cache. */
  attachmentEndpoint(sid: string, iterationId: string, index: number): string {
    return `${this.base}/v1/sessions/${encodeURIComponent(sid)}/iterations/${encodeURIComponent(iterationId)}/attachments/${index}`;
  }

  visualizationState(sid: string, iterationId: string, index: number, edits?: readonly unknown[]) {
    const path = `/v1/sessions/${encodeURIComponent(sid)}/iterations/${encodeURIComponent(iterationId)}/attachments/${index}/visualization`;
    return this.request<{ edits?: unknown[] }>(edits ? 'PUT' : 'GET', path, edits ? { edits } : undefined);
  }

  /**
   * Keep the state that an HTML page tells the model. The model reads it with the
   * next user message. A new note replaces the old one, and a blank text removes it.
   */
  async setPageAgentNote(sid: string, iterationId: string, index: number, text: string): Promise<void> {
    await this.request<unknown>(
      'PUT',
      `/v1/sessions/${encodeURIComponent(sid)}/iterations/${encodeURIComponent(iterationId)}/attachments/${index}/agent-note`,
      { text },
    );
  }

  /**
   * Send one MCP request of an MCP App view to the server that opened it. The
   * answer has `result`, or an `error` that the host gives to the view.
   */
  mcpAppRpc(sid: string, server: string, method: string, params: unknown): Promise<McpAppRpcAnswer> {
    return this.request<McpAppRpcAnswer>('POST', `/v1/sessions/${encodeURIComponent(sid)}/mcp-apps/rpc`, {
      server,
      method,
      params: params ?? {},
    });
  }

  private static attachmentKey(sid: string, iterationId: string, index: number): string {
    return `${sid}\u0000${iterationId}\u0000${index}`;
  }

  /**
   * Claim one artifact's object URL for as long as a tile is painting it; the
   * returned function gives the claim back.
   *
   * Leaving a session and coming back re-mounts the WHOLE transcript at once, so
   * every artifact is requested in the same tick. Without a claim the newest
   * fetches push the cache over its bound and revoke the URLs of the pictures
   * still decoding right next to them: those tiles fire `error`, re-request,
   * evict each other in turn, and after two rounds give up as `✗ name`. That is
   * the "my images are gone when I re-open the session" report — the bytes were
   * always on the gateway, the app revoked them from under itself.
   */
  retainAttachment(
    sid: string,
    iterationId: string,

    index: number,
  ): () => void {
    const key = GatewayClient.attachmentKey(sid, iterationId, index);
    this.attachmentHolds.set(key, (this.attachmentHolds.get(key) ?? 0) + 1);
    const running = this.attachmentDownload(key);
    if (running) running.isLeft = false;
    let released = false;
    return () => {
      if (released) return;
      released = true;
      const left = (this.attachmentHolds.get(key) ?? 1) - 1;
      if (left > 0) {
        this.attachmentHolds.set(key, left);
        return;
      }
      this.attachmentHolds.delete(key);
      // The screen just let go of this one: now the bound can be honoured.
      this.evictAttachmentSources();
      // A tile that mounts again in the same commit takes its hold before this runs.
      queueMicrotask(() => {
        const download = this.attachmentDownload(key);
        if (!download || this.attachmentHolds.has(key)) return;
        download.isLeft = true;
        this.endLeftDownloads();
      });
    };
  }

  /**
   * Bring the object-URL tier back inside its budget — by SIZE and by NUMBER,
   * through `cacheVictims`, the same policy the persistent tier is held to.
   *
   * Every live entry pins full DECODED bytes for the lifetime of the document,
   * and a long session of figures is exactly the memory curve iOS answers by
   * killing the webview. A bound counted in entries alone could not tell 24
   * thumbnails from 24 clips, so what each artifact landed with is counted too.
   * Held keys are SKIPPED, never merely deferred: the tier may sit over its
   * bound while that many pictures are genuinely on screen, which is the honest
   * trade (a visible image beats a freed URL).
   *
   * Cheap, now that the bytes survive on disk: a revoked URL costs a decode when
   * that figure scrolls back into view, never another download.
   */
  private evictAttachmentSources(): void {
    const entries = Array.from(this.attachmentSources.keys()).map((key, at) => ({
      url: key,
      bytes: this.attachmentSizes.get(key) ?? 0,
      used: at,
      pinned: this.attachmentHolds.has(key),
    }));
    for (const key of cacheVictims(entries, ATTACHMENT_MEMORY_BUDGET)) {
      const stale = this.attachmentSources.get(key);
      this.attachmentSources.delete(key);
      this.attachmentSizes.delete(key);
      void stale?.then((source) => source.dispose()).catch(() => undefined);
    }
  }

  /**
   * The correlation id each session's last submission from THIS client carried.
   *
   * A session is shared, so the gateway refuses a tid-less cancel that cannot name
   * the turn it means (409 `:not-owner`): `cancel-current` proves ownership with
   * the very `idempotency_key` the submit sent, and nothing else.
   */
  private readonly submissionKeys = new Map<string, string>();

  async submitTurn(
    sid: string,
    request: string,
    options: {
      model?: string;
      displayRequest?: string;
      attachments?: GatewayAttachment[];
      extraBody?: Record<string, unknown>;
      turnFeatures?: Record<string, boolean>;
      /** Reuse the key of an earlier attempt, so the gateway takes a retry as the same turn. */
      idempotencyKey?: string;
      /** Saved app drafts that the turn adds. The gateway removes them when it accepts the turn. */
      comments?: TurnComment[];
      /** Percent of all attachment bytes sent. Given, the uploads report their progress. */
      onUploadProgress?: (percent: number) => void;
    } = {},
  ): Promise<Turn> {
    const clientId = options.idempotencyKey ?? `companion:${randomUuid()}`;
    const key = draftMessageKey(this.base, sid);
    // Send clears the draft at once, but the gateway may not count the turn until
    // this POST answers. Keep an untitled session in the list overlay until then,
    // or its row drops out and comes back. Its text names the row until the title.
    const releaseSending = holdSending(key, options.displayRequest ?? request);
    // The gateway answers only after it starts the turn, so the list hears the send now.
    const previous = submissionTails.get(key);
    let release!: () => void;
    const tail = new Promise<void>((resolve) => { release = resolve; });
    submissionTails.set(key, tail);
    try {
      for (const listener of turnSendingListeners) listener(sid, this.base, true);
      if (previous) await previous;
      this.submissionKeys.set(sid, clientId);
      const files = options.attachments ?? [];
      if (!files.length) return await this.postTurn(sid, request, options, clientId, []);
      for (let attempt = 0; ; attempt += 1) {
        const batch = await this.uploadTurnAttachments(sid, files, options.onUploadProgress);
        try {
          const rows = batch.map(({ row }) => row);
          const submitted = await this.postTurn(sid, request, options, clientId, rows);
          for (const { upload } of batch) upload.discard();
          return submitted;
        } catch (cause) {
          const error = cause instanceof GatewayError && cause.status === 400
            ? (cause.body as { error?: { type?: string; upload_ids?: string[] } } | null)?.error
            : undefined;
          if (error?.type !== 'invalid-upload') {
            // A retry can still use the uploads that the gateway accepted.
            throw cause;
          }
          const ids = Array.isArray(error.upload_ids) ? new Set(error.upload_ids) : undefined;
          const missing = ids ? batch.filter(({ row }) => ids.has(row.upload_id)) : [];
          // Older gateways do not identify the files. Refresh all IDs in that case.
          for (const { upload } of missing.length ? missing : batch) upload.discard();
          if (attempt > 0) throw cause;
        }
      }
    } catch (cause) {
      for (const listener of turnSendingListeners) listener(sid, this.base, false);
      throw cause;
    } finally {
      // Even a failed upload or retry must let the next send proceed.
      if (submissionTails.get(key) === tail) submissionTails.delete(key);
      release();
      releaseSending();
    }
  }

  // An accepted draft upload can outlive the screen, but not its attachment bytes.
  private readonly draftUploads = new WeakMap<object, StagedTurnAttachment>();

  /** Upload a picked file now. It does not become part of a turn until Send. */
  stageTurnAttachment(sid: string, attachment: GatewayAttachment): void {
    this.draftUpload(sid, attachment, true);
  }

  private draftUpload(
    sid: string,
    attachment: GatewayAttachment,
    trackProgress: boolean,
  ): StagedTurnAttachment {
    const key = attachmentUploadKey(attachment);
    const previous = this.draftUploads.get(key);
    if (previous?.sid === sid && previous.isUsable()) return previous;
    previous?.discard();
    const controller = new AbortController();
    const listeners = new Set<AttachmentUploadProgress>();
    let sent = 0;
    let total = 0;
    let expiresAt: number | undefined;
    const forget = () => {
      if (this.draftUploads.get(key) === staged) this.draftUploads.delete(key);
    };
    const result = this.uploadTurnAttachment(
      sid,
      attachment,
      trackProgress ? (bytes, size) => {
        sent = bytes;
        total = size;
        for (const listener of listeners) listener(sent, total);
      } : undefined,
      controller.signal,
    ).then((uploaded) => {
      expiresAt = Date.now() + ATTACHMENT_UPLOAD_TTL_MS;
      if (!trackProgress) {
        sent = uploaded.size;
        total = uploaded.size;
      }
      return uploaded;
    });
    // There may never be a Send. If there is one, its await still sees this error.
    void result.catch(forget);
    const staged: StagedTurnAttachment = {
      sid,
      result,
      isUsable: () => !controller.signal.aborted && (expiresAt === undefined || Date.now() < expiresAt),
      discard(pendingOnly = false) {
        if (pendingOnly && expiresAt !== undefined) return;
        forget();
        if (expiresAt === undefined) controller.abort();
      },
      observeProgress(listener) {
        listeners.add(listener);
        listener(sent, total);
        return () => {
          listeners.delete(listener);
        };
      },
    };
    this.draftUploads.set(key, staged);
    return staged;
  }

  /** On exit, stop transfers but keep accepted uploads for the same draft. */
  discardDraftUpload(sid: string, attachment: GatewayAttachment, pendingOnly = false): void {
    const upload = this.draftUploads.get(attachmentUploadKey(attachment));
    if (upload?.sid !== sid) return;
    upload.discard(pendingOnly);
  }

  /** Upload the attachments of one message; the turn names them by `upload_id`. */
  private async uploadTurnAttachments(
    sid: string,
    files: GatewayAttachment[],
    onUploadProgress?: (percent: number) => void,
  ): Promise<{ row: UploadedAttachment; upload: StagedTurnAttachment }[]> {
    const sent = files.map(() => 0);
    const totals = files.map(() => 0);
    const report = () => {
      const total = totals.reduce((sum, size) => sum + size, 0);
      if (!onUploadProgress || total <= 0) return;
      try {
        onUploadProgress(Math.round((sent.reduce((sum, size) => sum + size, 0) / total) * 100));
      } catch {
        // A progress line is a UI detail; it can never fail a message.
      }
    };
    return Promise.all(
      files.map(async (attachment, index) => {
        const progress: AttachmentUploadProgress | undefined = onUploadProgress && ((bytes, size) => {
          const hadProgress = sent[index] > 0;
          sent[index] = bytes;
          totals[index] = size;
          if (hadProgress || bytes > 0) report();
        });
        const wait = async (upload: StagedTurnAttachment) => {
          const stop = progress && upload.observeProgress(progress);
          try {
            return await upload.result;
          } finally {
            stop?.();
          }
        };
        const early = this.draftUploads.get(attachmentUploadKey(attachment));
        let upload = this.draftUpload(sid, attachment, Boolean(progress));
        let uploaded: AttachmentUploadResult;
        try {
          uploaded = await wait(upload);
        } catch (cause) {
          if (upload !== early) throw cause;
          // Retry a failed pick-time upload once at Send.
          upload = this.draftUpload(sid, attachment, Boolean(progress));
          uploaded = await wait(upload);
        }
        return {
          row: {
            upload_id: uploaded.upload_id,
            native_input: attachment.native_input,
            filename: attachment.filename,
            media_type: attachment.media_type,
            size: uploaded.size,
            reference: attachment.reference,
            origin: attachment.origin,
          },
          upload,
        };
      }),
    );
  }

  private async uploadTurnAttachment(
    sid: string,
    attachment: GatewayAttachment,
    onProgress?: AttachmentUploadProgress,
    signal?: AbortSignal,
  ): Promise<AttachmentUploadResult> {
    const query = new URLSearchParams({
      filename: attachment.filename,
      media_type: attachment.media_type,
    });
    const plain = attachmentPayloadBlob(attachment);
    const packed = inflatingGateways.has(this.base) ? await packedUpload(plain) : null;
    signal?.throwIfAborted();
    const body = packed ?? plain;
    const path = `/v1/sessions/${encodeURIComponent(sid)}/attachments?${query.toString()}`;
    const headers = packed ? { 'Content-Encoding': 'gzip' } : undefined;
    onProgress?.(0, body.size);
    const uploaded = onProgress
      ? await this.uploadWithProgress<AttachmentUploadResult>(
          path, body, headers, (bytes) => onProgress(bytes, body.size), signal,
        )
      : ((await this.requestFull<AttachmentUploadResult>('POST', path, body, signal, headers))
          .data as AttachmentUploadResult);
    onProgress?.(body.size, body.size);
    return uploaded;
  }

  /**
   * POST one raw upload, reporting the bytes as they leave. XHR, not `fetch`:
   * `fetch` still cannot report upload progress in a WebView.
   */
  private async uploadWithProgress<T>(
    path: string,
    body: Blob,
    extraHeaders: Record<string, string> | undefined,
    onSent: (bytes: number) => void,
    signal?: AbortSignal,
  ): Promise<T> {
    const gate = slotsOf(this.base, 'uploads');
    const isSmall = body.size <= SMALL_UPLOAD_BYTES;
    const release = takeGatewaySlot(gate, isSmall) ?? (await awaitGatewaySlot(gate, isSmall, signal));
    const budget = requestDeadlineMs(body.size);
    const headers = !this.isSignedIn ? this.headers(extraHeaders) :
      await this.uploadHeaders(extraHeaders, signal).catch((error: unknown) => {
        release();
        throw error;
      });
    // The caller can cancel while the login is on its way.
    if (signal?.aborted) {
      release();
      throw new DOMException('Aborted', 'AbortError');
    }
    return new Promise<T>((resolve, reject) => {
      const diagnostic = startRequestDiagnostic(this.base, 'POST', path, { transport: 'xhr' });
      const xhr = new XMLHttpRequest();
      const abort = () => xhr.abort();
      const finish = (failure?: { cause: unknown }, timedOut = false) => {
        signal?.removeEventListener('abort', abort);
        finishRequestDiagnostic(diagnostic, { status: xhr.status, failure, timedOut });
      };
      const fail = (error: unknown, timedOut = false) => {
        finish({ cause: error }, timedOut);
        reject(error);
      };
      xhr.open('POST', `${this.base}${path}`);
      xhr.timeout = budget;
      headers.forEach((value, key) => xhr.setRequestHeader(key, value));
      if (xhr.upload) {
        xhr.upload.onprogress = (event: ProgressEvent) => {
          if (event.lengthComputable) onSent(Math.min(event.loaded, body.size));
        };
      }
      xhr.onload = () => {
        let parsed: unknown;
        try {
          parsed = xhr.responseText ? JSON.parse(xhr.responseText) : undefined;
        } catch {
          parsed = xhr.responseText;
        }
        if (xhr.status >= 200 && xhr.status < 300) {
          finish();
          resolve(parsed as T);
          return;
        }
        fail(new GatewayError(xhr.status, errorText(parsed, xhr.status), parsed));
      };
      xhr.onerror = () => fail(new GatewayError(0, 'network error: upload failed'));
      xhr.ontimeout = () =>
        fail(new GatewayError(0, `gateway did not answer within ${Math.round(budget / 1000)}s`), true);
      xhr.onabort = () => fail(new DOMException('Aborted', 'AbortError'));
      signal?.addEventListener('abort', abort, { once: true });
      try {
        xhr.send(body);
      } catch (cause) {
        fail(cause);
      }
    }).finally(release);
  }

  private async postTurn(
    sid: string,
    request: string,
    options: Parameters<GatewayClient['submitTurn']>[2] & object,
    clientId: string,
    attachments: UploadedAttachment[],
  ): Promise<Turn> {
    const path = `/v1/sessions/${encodeURIComponent(sid)}/turns`;
    const text = { request, display_request: options.displayRequest };
    // A member sends only text. The model and the features are a choice of the owner.
    const submitted = await this.request<Turn>('POST', path, this.isMember ? { ...text, idempotency_key: clientId } : {
      ...text,
      model: options.model,
      attachments,
      extra_body: options.extraBody,
      turn_features: options.turnFeatures,
      idempotency_key: clientId,
      ...(options.comments?.length ? { comments: options.comments } : {}),
    });
    // A screen that opens next must not take this session for an empty one.
    const row = this.cachedSession(sid);
    if (row && !row.turn_count) writeSnapshot(this.snapshotKey('session', sid), { ...row, turn_count: 1 });
    for (const listener of turnSubmissionListeners) listener(sid, this.base);
    return submitted;
  }

  /** Stop a turn we know the id of — the addressed route, open to every channel. */
  cancelTurn(sid: string, tid: string): Promise<TurnCancelOutcome> {
    return this.request(
      'POST',
      `/v1/sessions/${encodeURIComponent(sid)}/turns/${encodeURIComponent(tid)}/cancel`,
    );
  }

  /**
   * Stop the turn we submitted here without knowing its id yet (Stop pressed before
   * `turn.started` landed). It names itself with the submission's correlation id;
   * without one the gateway would have to guess, and refuses.
   */
  cancelCurrentTurn(sid: string): Promise<TurnCancelOutcome> {
    return this.request('POST', `/v1/sessions/${encodeURIComponent(sid)}/cancel-current`, {
      idempotency_key: this.submissionKeys.get(sid),
    });
  }

  runningProcesses(signal: AbortSignal): Promise<ResourceSnapshot> {
    return this.request('GET', '/v1/resources', undefined, signal);
  }

  cancelTask(sid: string, id: string): Promise<TaskCancelOutcome> {
    return this.request(
      'POST', `/v1/sessions/${encodeURIComponent(sid)}/tasks/${encodeURIComponent(id)}/cancel`,
    );
  }

  async readTask(sid: string, id: string): Promise<BackgroundTask | null> {
    try {
      const { task } = await this.request<{ task: unknown }>(
        'GET', `/v1/sessions/${encodeURIComponent(sid)}/tasks/${encodeURIComponent(id)}`,
      );
      const row = taskFromWire(task);
      if (row?.session_id === sid && row.id === id) return row;
      throw new GatewayError(0, 'Unexpected Task row');
    } catch (error) {
      if (error instanceof GatewayError && error.status === 404) return null;
      throw error;
    }
  }

  /** The tail of a Task's output, oldest first; null when the Task keeps no output. */
  async taskLog(sid: string, id: string, signal?: AbortSignal): Promise<readonly string[] | null> {
    const { lines } = await this.request<{ lines: unknown }>(
      'GET', `/v1/sessions/${encodeURIComponent(sid)}/tasks/${encodeURIComponent(id)}/log`,
      undefined, signal,
    );
    if (lines === null) return null;
    if (Array.isArray(lines) && lines.every((line): line is string => typeof line === 'string')) return lines;
    throw new GatewayError(0, 'Unexpected Task output');
  }

  // ── Queue (shared server-side backlog, same as the TUI) ─────────
  // A busy-time submitTurn is enqueued by the gateway and mirrored to every
  // channel via turn.queued/.updated/.deleted/.drained. These edit that backlog.

  async editQueuedTurn(
    sid: string,
    tid: string,
    token: string,
    action: 'hold' | 'cancel' | 'save',
    change?: { request: string; displayRequest: string; attachments: GatewayAttachment[] },
  ): Promise<QueuedTurn> {
    const batch = change ? await this.uploadTurnAttachments(sid, change.attachments) : [];
    const path = `/v1/sessions/${encodeURIComponent(sid)}/turns/${encodeURIComponent(tid)}`;
    const result = await this.request<Record<string, unknown>>('PATCH', path, {
      edit_action: action,
      edit_token: token,
      ...(change && {
        request: change.request,
        display_request: change.displayRequest,
        attachments: batch.map(({ row }) => row),
      }),
    });
    for (const { upload } of batch) upload.discard();
    if (change || action === 'hold') this.sentAttachments.delete(`${sid}\u0000${tid}`);
    if (change) this.rememberSentAttachments(sid, tid, change.attachments);
    return queuedTurnFromWire(result);
  }

  /** Move a queued turn to a 1-based place in the session queue. */
  moveQueuedTurn(sid: string, tid: string, queuePosition: number): Promise<unknown> {
    return this.request(
      'PATCH',
      `/v1/sessions/${encodeURIComponent(sid)}/turns/${encodeURIComponent(tid)}`,
      { queue_position: queuePosition },
    );
  }

  /**
   * `→` on one queued row: `next_iteration` delivers it into the running turn at
   * its next step, `turn_end` keeps it for the turn end. The gateway mirrors the
   * change to every channel with `turn.queued.updated`.
   */
  markQueuedTurn(sid: string, tid: string, deliver: TurnQueuedPayload['deliver']): Promise<unknown> {
    return this.request(
      'PATCH',
      `/v1/sessions/${encodeURIComponent(sid)}/turns/${encodeURIComponent(tid)}`,
      { deliver },
    );
  }

  /** `→ Send now` on the queue header: mark every markable queued row at once. */
  sendQueueNow(sid: string): Promise<unknown> {
    return this.request('POST', `/v1/sessions/${encodeURIComponent(sid)}/queue/send-now`);
  }

  /** Drop a queued turn before it ever runs. */
  deleteQueuedTurn(sid: string, tid: string): Promise<unknown> {
    return this.request(
      'DELETE',
      `/v1/sessions/${encodeURIComponent(sid)}/turns/${encodeURIComponent(tid)}`,
    );
  }

  /**
   * The session's queued backlog AS THE GATEWAY KNOWS IT. The tray never
   * invents rows, and SSE only carries the deltas that happen while we are
   * subscribed — so a session opened (or reloaded, or backgrounded by iOS)
   * while messages sit queued must read the backlog back from here. Same
   * source the TUI resumes from (`chat/resume-session`).
   *
   * `?status=queued` keeps this poll cheap: the current gateway returns only the
   * queued rows instead of the session's entire turn history and content.
   */
  private storeQueuedTurns(sid: string, turns: unknown[]): QueuedTurn[] {
    const fetched = turns
      .filter(
        (turn): turn is Record<string, unknown> =>
          turn !== null && typeof turn === 'object' && !Array.isArray(turn),
      )
      .map(queuedTurnFromWire)
      .filter((row) => row.turnId !== '');
    const rows = reconcileRows(this.cachedQueuedTurns(sid), fetched);
    writeSnapshot(this.snapshotKey('queued', sid), rows);
    return rows;
  }

  async queuedTurns(
    sid: string,
    signal?: AbortSignal,
  ): Promise<{ turns: QueuedTurn[]; paused: QueuePausedMarker | null }> {
    const response = await this.request<{
      turns: Turn[];
      queue_paused?: QueuePausedMarker | null;
    }>('GET', `/v1/sessions/${encodeURIComponent(sid)}/turns?status=queued`, undefined, signal);
    const paused = response.queue_paused ?? null;
    this.queuePaused.set(sid, paused);
    return { turns: this.storeQueuedTurns(sid, response.turns), paused };
  }

  private readonly sessionViewReads = new Map<string, {
    controller: AbortController;
    readers: number;
    answer: Promise<SessionViewsAnswer>;
  }>();

  /** Batch reads started by the same event, not repairs that need a newer snapshot. */
  private async sessionViews(sid: string, signal?: AbortSignal): Promise<SessionViewsAnswer> {
    signal?.throwIfAborted();
    let batch = this.sessionViewReads.get(sid);
    if (!batch || batch.controller.signal.aborted) {
      const controller = new AbortController();
      const answer = Promise.resolve().then(() => {
        if (this.sessionViewReads.get(sid)?.controller === controller) this.sessionViewReads.delete(sid);
        controller.signal.throwIfAborted();
        return this.request<SessionViewsAnswer>(
          'GET', `/v1/sessions/${encodeURIComponent(sid)}?include=live_views,input_views&summary=true`,
          undefined, controller.signal,
        );
      });
      batch = { controller, readers: 0, answer };
      this.sessionViewReads.set(sid, batch);
    }
    const active = batch;
    active.readers += 1;
    const drop = () => {
      if (--active.readers === 0) active.controller.abort();
    };
    signal?.addEventListener('abort', drop, { once: true });
    try {
      return await (signal ? raceAbort(active.answer, signal) : active.answer);
    } finally {
      signal?.removeEventListener('abort', drop);
      if (!signal?.aborted) drop();
    }
  }

  async inputViews(sid: string, signal?: AbortSignal): Promise<HumanInputRequest[]> {
    const { input_views } = await this.sessionViews(sid, signal);
    return inputViewsFromWire(input_views.requests);
  }

  /** Apply one closed operator action to either View kind. */
  viewAction(sid: string, viewId: string, action: ViewAction): Promise<ViewActionOutcome> {
    return this.request<ViewActionOutcome>(
      'POST',
      `/v1/sessions/${encodeURIComponent(sid)}/views/${encodeURIComponent(viewId)}/actions`,
      action,
    );
  }

  async sessionAppLaunchers(sid: string, signal?: AbortSignal): Promise<SessionAppLauncher[]> {
    // The gateway starts no app for a guest.
    if (this.isMember) return [];
    const response = await this.request<{ apps: SessionAppLauncher[] }>(
      'GET', `/v1/sessions/${encodeURIComponent(sid)}/app-launchers`, undefined, signal,
    );
    return Array.isArray(response.apps) ? response.apps : [];
  }

  launchSessionApp(sid: string, extension: string, key: string): Promise<{ view_id: string }> {
    return this.request('POST', `/v1/sessions/${encodeURIComponent(sid)}/app-launchers`, { extension, key });
  }

  async liveViews(sid: string, signal?: AbortSignal): Promise<LiveView[]> {
    const { live_views } = await this.sessionViews(sid, signal);
    return liveViewsFromWire(live_views.views).map(appSummary);
  }

  /** Apply changes since the held sequence, or use the replacement picture. */
  private async readView(path: string, signal?: AbortSignal, held?: LiveView | null): Promise<LiveView | null> {
    if (held && !held.is_summary) {
      const response = await this.request<{ view?: unknown; patches?: unknown }>(
        'GET',
        `${path}?since=${held.seq}`,
        undefined,
        signal,
      );
      if (!Array.isArray(response.patches)) return liveViewFromWire(response.view);
      const folded = response.patches.reduce<LiveView>((view, frame) => applyLivePatch(view, frame), held);
      if (!folded.is_stale) return folded;
    }
    const response = await this.request<{ view: unknown }>('GET', path, undefined, signal);
    return liveViewFromWire(response.view);
  }

  /**
   * One live view or app, also a closed app. `null` when the gateway cannot paint it.
   * `held` is the view that the caller has: see `readView`.
   */
  liveView(sid: string, viewId: string, signal?: AbortSignal, held?: LiveView | null): Promise<LiveView | null> {
    return this.readView(
      `/v1/sessions/${encodeURIComponent(sid)}/views/live/${encodeURIComponent(viewId)}`,
      signal,
      held,
    );
  }

  /**
   * The global apps of this gateway, oldest first: apps that belong to no session.
   * The list is empty while the person turns global apps off.
   */
  async globalApps(signal?: AbortSignal): Promise<LiveView[]> {
    const response = await this.request<{ views: unknown[] }>('GET', '/v1/apps?summary=true', undefined, signal);
    return liveViewsFromWire(response.views).map(appSummary);
  }

  /**
   * One global app, also a closed one. `null` when the gateway cannot paint it.
   * `held` is the view that the caller has: see `readView`.
   */
  globalApp(viewId: string, signal?: AbortSignal, held?: LiveView | null): Promise<LiveView | null> {
    return this.readView(`/v1/apps/${encodeURIComponent(viewId)}`, signal, held);
  }

  /** Apply one operator action to a global app. */
  globalAppAction(viewId: string, action: ViewAction): Promise<ViewActionOutcome> {
    return this.request<ViewActionOutcome>('POST', `/v1/apps/${encodeURIComponent(viewId)}/actions`, action);
  }

  /**
   * One page of a log node's RECORD — what scrolled off the window it shows.
   *
   * The record is a file the engine appends to, so this reads a RANGE of it
   * rather than the whole run: a phone must not have to hold 100 000 lines to
   * look at the twenty before the ones on screen.
   */
  liveViewLog(
    sid: string,
    viewId: string,
    nodeId: string,
    from: number,
    limit: number,
    search = '',
    signal?: AbortSignal,
  ): Promise<LiveLogPage> {
    // The node rides the query string: node ids are free text a surface chose and may
    // hold `/`, which the gateway refuses inside a path segment.
    const query = `?node=${encodeURIComponent(nodeId)}&from=${encodeURIComponent(from)}&limit=${encodeURIComponent(limit)}&query=${encodeURIComponent(search)}`;
    return this.request<LiveLogPage>(
      'GET',
      `/v1/sessions/${encodeURIComponent(sid)}/views/live/${encodeURIComponent(viewId)}/log${query}`,
      undefined,
      signal,
    );
  }

  /**
   * Status of ONE turn as the gateway REGISTRY knows it — `null` when this
   * daemon's live registry has no such row.
   *
   * This is the transport-independent liveness probe: the running-turn bubble normally
   * settles on the terminal SSE frame, but a reconnect gap (or a backgrounded
   * tab whose stream was torn down mid-turn) can swallow that one frame, and
   * then the bubble streams forever for a turn the gateway finished minutes
   * ago. Asking the registry costs one direct map lookup and never hydrates history.
   *
   * A still-`running`/`queued` turn is REPORTED, never flattened to `null`: a
   * caller that cannot tell "still working" from "never heard of it" has to
   * assume the worst about every quiet moment. A long tool call can hold its
   * iteration open without sending a frame. That assumption closed the SSE
   * stream every few seconds while the tool was still working.
   */
  async turnStatus(
    sid: string,
    tid: string,
    signal?: AbortSignal,
  ): Promise<Pick<HeldTurn, 'status' | 'content' | 'request' | 'request_kind' | 'council'> | null> {
    try {
      const row = await this.request<Partial<Turn>>(
        'GET',
        `/v1/sessions/${encodeURIComponent(sid)}/turns/${encodeURIComponent(tid)}`,
        undefined,
        signal,
      );
      const status = row.status;
      if (!status || (typeof row.turn_id === 'string' && row.turn_id !== tid)) return null;
      if (isTerminalTurnStatus(status) && !this.isSessionDeleted(sid)) {
        // This read can finish after its screen unmounts. Keep the verdict here,
        // and retire only the bubble that belongs to the same turn.
        const key = terminalTurnKey(this.base, sid, tid);
        snapshots.delete(key);
        snapshots.set(key, status);
        trimSnapshotKind(key);
        if (this.cachedRunningTurn<{ id?: string }>(sid)?.turn.id === tid) {
          snapshots.delete(this.snapshotKey('running-turn', sid));
        }
      }
      return {
        status,
        request: typeof row.display_request === 'string' ? row.display_request
          : typeof row.request === 'string' ? row.request : undefined,
        ...(row.request_kind === 'user' || row.request_kind === 'council' ? { request_kind: row.request_kind } : {}),
        ...(row.council && typeof row.council === 'object' ? { council: row.council } : {}),
        content: Array.isArray(row.content) ? row.content : undefined,
      };
    } catch (error) {
      if (error instanceof GatewayError && error.status === 404) return null;
      throw error;
    }
  }

  /**
   * Put the row of a finished turn in the cached window and keep its verdict. It replaces
   * the row of its turn, or follows the last row when the positions meet.
   */
  settleTurn(sid: string, row: SettledTurn): HeldTurn[] | null {
    if (this.isSessionDeleted(sid)) return null;
    const verdict = terminalTurnKey(this.base, sid, row.turn_id);
    snapshots.delete(verdict);
    snapshots.set(verdict, row.status ?? 'completed');
    trimSnapshotKind(verdict);
    if (this.cachedRunningTurn<{ id?: string }>(sid)?.turn.id === row.turn_id) {
      snapshots.delete(this.snapshotKey('running-turn', sid));
    }
    const key = this.snapshotKey('transcript', sid);
    const held = this.cachedTranscript(sid) ?? [];
    const window = transcriptWindows.get(key);
    if (!window) return null;
    const index = held.findIndex((turn) => turn.turn_id === row.turn_id);
    const tail = held.at(-1);
    const append = index < 0 && window.offset + held.length === window.total &&
      (tail ? typeof tail.position === 'number' && row.position === tail.position + 1
        : window.total === 0 && (row.position === 0 || row.position === 1));
    if (index < 0 && !append) return null;
    const turns = append ? [...held, row] : held.map((turn, at) => at === index ? row : turn);
    writeSnapshot(key, turns);
    if (append) transcriptWindows.set(key, { ...window, total: window.total + 1 });
    // The turn is proven, but the stored row and the session metadata are not read.
    transcriptStamps.delete(key);
    return turns;
  }

  /** The transcript stores by session, in least recently used order. */
  private readonly transcripts = new Map<string, SessionTranscript>();

  /** The one holder of the steps of a session. A cached transcript seeds it. */
  sessionTranscript(sid: string): SessionTranscript {
    let store = this.transcripts.get(sid);
    this.transcripts.delete(sid);
    if (!store) {
      store = new SessionTranscript((turnId, positions, signal, urgent) =>
        this.readTurnSteps(sid, turnId, positions, signal, urgent));
      store.page(this.cachedTranscript(sid) ?? [], store.state.seq);
    }
    this.transcripts.set(sid, store);
    for (const [held, other] of this.transcripts) {
      if (this.transcripts.size <= SESSION_CACHE_LIMIT) break;
      if (!other.observed) this.transcripts.delete(held);
    }
    return store;
  }

  private async readTurnSteps(
    sid: string,
    tid: string,
    positions?: readonly number[],
    signal?: AbortSignal,
    urgent = false,
  ): Promise<TurnSteps> {
    const query = positions?.length ? `?positions=${positions.join(',')}` : '';
    const answer = await this.request<TurnSteps>(
      'GET',
      `/v1/sessions/${encodeURIComponent(sid)}/turns/${encodeURIComponent(tid)}/steps${query}`,
      undefined,
      signal,
      urgent,
    );
    if (!Array.isArray(answer?.revisions) || !Array.isArray(answer.steps)) {
      throw new Error('Could not load turn steps.');
    }
    return answer;
  }

  /** Every step of a turn. Only the missing and stale ones are read. */
  turnSteps(sid: string, tid: string, signal?: AbortSignal, urgent = false): Promise<HeldStep[]> {
    const row = this.cachedTranscript(sid)?.find((turn) => turn.turn_id === tid);
    return this.sessionTranscript(sid).complete(row ?? { turn_id: tid, revisions: [] }, signal, urgent);
  }

  /** Every step of `turn`, or null when the store does not hold them all. */
  heldTurnSteps(sid: string, turn: HeldTurn): HeldStep[] | null {
    return this.sessionTranscript(sid).heldSteps(turn);
  }

  /**
   * Resume a queue the gateway paused after a provider failure — retries the
   * held head immediately and clears the failure counter/circuit breaker.
   */
  resumeQueue(sid: string): Promise<unknown> {
    return this.request('POST', `/v1/sessions/${encodeURIComponent(sid)}/resume-queue`);
  }

  async updateAttach(
    streamId: string,
    control: AttachControl | (() => AttachControl | null),
    signal?: AbortSignal,
  ): Promise<AttachControlResult | undefined> {
    const path = `${ATTACH_PATH}/${encodeURIComponent(streamId)}`;
    const prepareBody = typeof control === 'function' ? control : undefined;
    return (await this.requestFull<AttachControlResult>('POST', path, prepareBody ? undefined : control,
      signal, undefined, true, 0, prepareBody)).data;
  }

  streamAttach(
    onEvent: (event: SseEvent) => void,
    opts: {
      signal?: AbortSignal;
      reason?: GatewayStreamReason;
      onReady?: (ready: StreamReady, signal: AbortSignal) => void;
      onError?: (error: unknown) => void;
      takeRetryDelay?: () => number;
      /** Fired once the retry loop has ENDED — the stream is no longer running. */
      onClosed?: () => void;
    } = {},
  ): () => void {
    const controller = new AbortController();
    // Released by `controller.abort()` when the subscription closes.
    const signal = opts.signal
      ? linkSignals([opts.signal, controller.signal]).signal
      : controller.signal;

    void (async () => {
      let retryMs = ATTACH_RETRY_MS;
      let attemptNumber = 0;
      let reason: GatewayStreamReason = opts.reason ?? 'subscribe';
      while (!signal.aborted) {
        const attempt = new AbortController();
        // Released by `attempt.abort()` when this attempt ends.
        const attemptSignal = linkSignals([signal, attempt.signal]).signal;
        const diagnostic = startRequestDiagnostic(this.base, 'GET', ATTACH_PATH, {
          transport: 'sse',
          stream: 'sessions',
          attempt: ++attemptNumber,
          reason,
        });
        const activity = trackSseActivity();
        let status = 0;
        let failure: { cause: unknown } | undefined;
        let stallExpired = false;
        let closed = false;
        let retryAfterMs = 0;
        let reader: ReadableStreamDefaultReader<Uint8Array> | undefined;
        let stallTimer: ReturnType<typeof setTimeout> | null = null;
        const armStall = (ms: number) => {
          if (stallTimer) clearTimeout(stallTimer);
          stallTimer = setTimeout(() => {
            stallExpired = true;
            attempt.abort();
          }, ms);
        };
        try {
          armStall(SSE_CONNECT_TIMEOUT_MS);
          const response = await raceAbort(
            firstAnswer((trySignal, isFirst) => this.send(`${ATTACH_PATH}?${ATTACH_QUERY}`, {
              headers: this.headers({ Accept: 'text/event-stream' }),
              signal: trySignal,
              // Chromium holds a GET until an equal one ends, unless it skips the cache.
              ...(isFirst ? {} : { cache: 'no-store' as const }),
            }), attemptSignal),
            attemptSignal,
          );
          status = response.status;
          if (!response.ok || !response.body) {
            const error = new GatewayError(response.status, `SSE HTTP ${response.status}`);
            if (response.status === INCOMPATIBLE_STATUS) incompatibleListener?.(error);
            if (response.status === 401 || response.status === 403) {
              for (const listener of unauthorizedListeners) listener(this.base);
            }
            throw error;
          }

          activity.opened();
          let ready = false;
          reader = response.body.getReader();

          await raceAbort(
            readSseFrames(
              reader,
              (json, frameName) => {
                if (frameName === VOICE_JOB_EVENT || attemptSignal.aborted) return;
                let event: SseEvent;
                try {
                  event = JSON.parse(json) as SseEvent;
                } catch {
                  // The frame can contain private transcript text.
                  console.warn('Gateway attach stream sent an invalid JSON frame');
                  return;
                }
                if (!ready) {
                  if (event?.type !== 'stream.ready' || typeof event.stream_id !== 'string' ||
                    typeof event.epoch !== 'string' || typeof event.max_sessions !== 'number') return;
                  ready = true;
                  retryMs = ATTACH_RETRY_MS;
                  armStall(SSE_STALL_TIMEOUT_MS);
                  opts.onReady?.(event as StreamReady, attemptSignal);
                } else if (event && typeof event.type === 'string') {
                  onEvent(event);
                }
              },
              () => {
                activity.chunk();
                if (ready) armStall(SSE_STALL_TIMEOUT_MS);
              },
              attemptSignal,
              activity.heartbeat,
            ),
            attemptSignal,
          );
          if (!signal.aborted) {
            closed = true;
            throw new GatewayError(0, 'attach stream closed');
          }
        } catch (error) {
          failure = { cause: error };
          if (signal.aborted) break;
          opts.onError?.(error);
          if (isAttachAccessError(status)) break;
          retryAfterMs = opts.takeRetryDelay?.() ?? retryMs;
          retryMs = nextAttachRetryDelay(retryMs);
        } finally {
          finishRequestDiagnostic(diagnostic, {
            status,
            failure,
            signal,
            timedOut: stallExpired && !signal.aborted,
            ...(closed ? { outcome: 'closed' as const } : {}),
            stream: activity.snapshot(),
          });
          if (stallTimer) clearTimeout(stallTimer);
          attempt.abort();
          // WebKit can leave cancel pending after a handoff. Release without waiting.
          void reader?.cancel?.().catch((error: unknown) => {
            if (error instanceof DOMException && error.name === 'AbortError') return;
            console.warn('Gateway attach reader cancellation failed', error);
          });
          try {
            reader?.releaseLock?.();
          } catch (error) {
            // Older WebKit refuses to release a reader while a read is pending.
            console.warn('Gateway attach reader release failed', error);
          }
        }
        reason = activity.retryReason(status, stallExpired, closed);
        if (retryAfterMs > 0) await abortableDelay(retryAfterMs, signal);
      }
    })().finally(() => {
      controller.abort();
      opts.onClosed?.();
    }).catch((error: unknown) => console.warn('Gateway attach stream stopped unexpectedly', error));

    return () => controller.abort();
  }
}

/**
 * The first answer of several equal tries of one GET. While all tries are silent, another
 * one starts each `TRY_GAP_MS`; the answer ends the tries that lost.
 *
 * A lost try of the event stream costs the gateway one empty stream: it has no session until
 * the client sends an attach request with its stream id, and nobody reads that id here. A
 * failed try counts only when no other try waits, so a refused connection still reports at once.
 */
function firstAnswer(
  open: (signal: AbortSignal, isFirst: boolean) => Promise<Response>,
  signal: AbortSignal,
): Promise<Response> {
  return new Promise((resolve, reject) => {
    const silent = new Set<AbortController>();
    const start = (isFirst: boolean) => {
      const own = new AbortController();
      silent.add(own);
      open(linkSignals([signal, own.signal]).signal, isFirst).then((response) => {
        if (!silent.delete(own)) return;
        clearInterval(timer);
        for (const lost of silent) lost.abort();
        silent.clear();
        resolve(response);
      }, (error: unknown) => {
        if (!silent.delete(own) || silent.size > 0) return;
        clearInterval(timer);
        reject(error);
      });
    };
    const timer = setInterval(() => {
      if (signal.aborted) clearInterval(timer);
      else if (silent.size < MAX_SILENT_TRIES) start(false);
    }, TRY_GAP_MS);
    start(true);
  });
}

/**
 * End an await when its signal aborts even if WebKit leaves the underlying promise pending.
 *
 * Safari normally rejects `fetch` and `reader.read()` on abort. After an iPhone changes
 * network interfaces while suspended, however, either promise can remain pending forever.
 * Racing the signal itself makes our deadline real; aborting the transport is then only the
 * resource cleanup, not the mechanism on which reconnect liveness depends.
 */
function raceAbort<T>(work: PromiseLike<T> | T, signal: AbortSignal): Promise<T> {
  if (signal.aborted) {
    // The caller already STARTED `work` — an in-flight fetch or body read. Returning
    // without touching it leaves its own abort rejection with no handler, which Node
    // reports as an unhandled rejection and which fails a whole test run whose every
    // case passed. Swallow only that abandoned tail; the caller still sees the abort.
    void Promise.resolve(work).catch(() => undefined);
    return Promise.reject(signal.reason ?? new DOMException('Aborted', 'AbortError'));
  }
  return new Promise<T>((resolve, reject) => {
    let settled = false;
    const cleanup = () => signal.removeEventListener('abort', onAbort);
    const onAbort = () => {
      if (settled) return;
      settled = true;
      cleanup();
      reject(signal.reason ?? new DOMException('Aborted', 'AbortError'));
    };
    signal.addEventListener('abort', onAbort, { once: true });
    Promise.resolve(work).then(
      (value) => {
        if (settled) return;
        settled = true;
        cleanup();
        resolve(value);
      },
      (error: unknown) => {
        if (settled) return;
        settled = true;
        cleanup();
        reject(error);
      },
    );
  });
}

/** Wait `ms`, or less if `signal` aborts first; the signal keeps no listener after. */
export function abortableDelay(ms: number, signal: AbortSignal): Promise<void> {
  return new Promise((resolve) => {
    if (signal.aborted) {
      resolve();
      return;
    }
    const done = () => {
      window.clearTimeout(timer);
      signal.removeEventListener('abort', done);
      resolve();
    };
    const timer = window.setTimeout(done, ms);
    signal.addEventListener('abort', done, { once: true });
  });
}

/** A signal that follows several others, and the call that stops it following them. */
export interface LinkedSignal {
  signal: AbortSignal;
  release: () => void;
}

/**
 * A signal that aborts when any input aborts. A long-lived input (a caller's signal
 * across requests, a stream's across reconnects) must not keep a listener per call, so
 * call `release` once the work is over, unless it ended by aborting an input.
 * `AbortSignal.any` links weakly by itself. The fallback for older WebViews holds its
 * links until an input aborts or `release` runs, so no abort is lost to a collected
 * signal while its work still runs.
 */
export function linkSignals(signals: AbortSignal[]): LinkedSignal {
  if (typeof AbortSignal.any === 'function') {
    return { signal: AbortSignal.any(signals), release: () => {} };
  }
  const ctrl = new AbortController();
  const release = () => {
    for (const input of signals) input.removeEventListener('abort', onAbort);
  };
  function onAbort() {
    release();
    ctrl.abort();
  }
  if (signals.some((input) => input.aborted)) ctrl.abort();
  else for (const input of signals) input.addEventListener('abort', onAbort);
  return { signal: ctrl.signal, release };
}
