import { downloadArtifact } from '../lib/artifact-share';
import { createReading, paintReading } from '../lib/dictation-preview';
import { readPlace, savePlace, placeLine, type TranscriptPlace } from '../lib/transcript-place';
import { writeParked } from '../lib/parked';
import {
  startTransition,
  useCallback,
  useEffect,
  useEffectEvent,
  useLayoutEffect,
  useImperativeHandle,
  useMemo,
  useRef,
  type ReactNode,
  useState,
  type ClipboardEvent as ReactClipboardEvent,
  type DragEvent as ReactDragEvent,
  type MouseEvent as ReactMouseEvent,
  type KeyboardEvent as ReactKeyboardEvent,
  type Ref,
  type SetStateAction,
} from 'react';
import { TraceGrowthContext } from '../components/trace-growth';
import {
  AssistantMessage,
  TurnPhaseLine,
  ProviderSettingsContext,
  earlierStepsPendingInView,
  transcriptEnterClass,
  UserMessage,
} from '../components/ChatContent';
import { TRANSCRIPT_SCROLLER_CLASS } from '../components/transcript-layout';
import {
  StoredTurnRow,
  transcriptColumnClass,
  TurnChunks,
} from '../components/TranscriptRows';
import { ArtifactsSheet } from '../components/ArtifactsSheet';
import { PromptAudit } from '../components/PromptAudit';
import { TurnAgents, agentsByTurn, currentTurn, dockTeams, leaderLane, storedAgents, storedClocks, storedLeaderLane, useAgentTeam, waitLine, type LeaderLane } from '../components/AgentTeam';
import { agentHop, arrowsTaken } from '../components/agent-navigation';
import { agentPath } from '../components/AgentCrumb';
import { SessionSidebar } from '../components/SessionSidebar';
import { SessionReview } from '../components/SessionReview';
import type { TranscriptSearchTarget } from '../lib/gateway';
import { useSessionActive } from '../lib/session-active';
import { AgentDock } from '../components/AgentDock';
import { ScopedSettingsScreen } from './settings/ScopedSettingsScreen';
import {
  ComposerAttachmentPicker,
  type ComposerAttachmentCommands,
  type ComposerAttachmentSource,
} from '../components/ComposerAttachmentPicker';
import {
  ComposerPayloadShelf,
  type ComposerPayloadCommands,
} from '../components/ComposerPayloadShelf';
import {
  ComposerResponseControls,
  type ComposerResponseControlsModel,
} from '../components/ComposerResponseControls';
import { ActivityHistoryContext } from '../components/ActivityPanel';
import { ComposerSuggestions, composerSuggestionListId } from '../components/ComposerSuggestions';
import {
  SessionHeader,
  type SessionHeaderCommands,
  type SessionHeaderModel,
} from '../components/SessionHeader';
import {
  artifactsFromIndex,
  collapseArtifactVersions,
  collectArtifacts,
  findArtifactByAttachmentId,
  mergeArtifacts,
} from '../lib/artifacts';
import type { SessionArtifact } from '../lib/artifacts';
import { ArtifactLinkContext } from '../lib/artifact-links';
import { DraftVoiceContext } from '../lib/draft-voice';
import { PreviewSession, VisualizationPrompt } from '../lib/visualization-prompt';
import { CodeCommentsContext } from '../components/code-comments';
import { disclosureAnchor, isDisclosureMoving } from '../lib/clamp-motion';
import { holdWidthWhileResizing } from '../lib/settled-width';
import { dropOverlayHandovers } from '../lib/sticky-overlay';
import { BrandLogo } from '../components/BrandLogo';
import { Alert } from '@/components/ui/alert';
import { Button, ButtonBase, CloseButton, LoadMore } from '@/components/ui/button';
import { Spinner } from '@/components/ui/spinner';
import { ArrowDownIcon, LiveVoiceIcon, MicIcon, SendIcon, StopIcon } from '../components/icons';
import { useCommands } from '../lib/commands';
import { isLiveVoiceActive, isLiveVoiceOf, useLiveVoice } from '../lib/live-voice-owner';
import { AppRevealContext, SessionAppsReadContext, SessionAppViewsContext } from '../components/AppAttachment';
import { SessionAppSlot } from '../components/SessionAppSlot';
import { SessionArchivedBar } from '../components/SessionArchived';
import { fileFolders } from '../lib/file-folders';
import { useVisitState } from '../lib/review-memory';
import { APP_REVEAL_WAIT_MS, pickedSessionApp, revealedApp, sessionApps, type AppReveal } from '../lib/app-surfaces';
import { canOpenApp } from '../lib/app-view';
import { FilePreview } from '../components/FilePreview';
import { FilePanel } from '../components/FilePanel';
import { fileComment, type FileComment } from '../lib/file-comments';
import { nextActiveFile, withOpenFile, type OpenFile } from '../lib/open-files';
import { HumanInputPrompt } from '../components/HumanInputPrompt';
import { PasteEditor } from '../components/PasteEditor';
import { SlashCatalog } from '../components/slash-catalog';
import { NativeRecorder } from '../components/NativeRecorder';
import { ComposerEditor, type ComposerEditorElement } from '../components/ComposerEditor';
import { type ComposerMark, type ComposerMarkCommands } from '../components/ComposerMarks';
import { BackgroundTasks } from '../components/BackgroundTasks';
import { QueueEditDialog, type QueueEdit } from '../components/QueueEditDialog';
import { QueuedTurnsTray } from '../components/QueuedTurnsTray';
import { useSessionViews } from '../lib/session-views';
import { LivePanel, ResizablePanel } from '../components/LivePanel';
import { useMediaMatch } from '../lib/fit-rows';
import { livePlacement, type LiveView } from '../lib/live-view';
import {
  composerComments,
  dropCommentReference,
  insertCommentReferences,
  type ComposerComment,
} from '../lib/composer-comments';
import { foldAttachedTurn, markPartialStep, mergeStoredPrefix, reduceRunningTurnEvent, withStoredSteps, type RunningTurn } from '../lib/running-turn';
import { eventString, sessionEventBatch } from '../lib/session-stream';
import { speechOutput } from '../lib/speech';
import { splitScreen } from '../lib/split-screen';
import { ProviderRouterDialog, type PickerKnob } from './RouterScreen';
import { ProviderMark } from '../components/ProviderMark';
import { routeText } from '../lib/provider-accounts';
import {
  ATTACHMENTS_UNAVAILABLE,
  attachmentLimits,
  attachmentsFromFiles,
  capturePhotoAttachment,
  dragCarriesFiles,
  editedAttachment,
  isVideoMediaType,
  hasAttachmentBytes,
  pickDocumentAttachments,
  pendingFromGateway,
  pickMediaAttachments,
  rejectionNotice,
  type AttachmentLimits,
  type PendingAttachment,
  type PickAttachmentResult,
} from '../lib/attachments';
import {
  detachLostReferences,
  insertImageReferences,
  referencedAttachments,
  restoreImageReferences,
} from '../lib/composer-images';
import { sheetDismissed } from '../lib/image-file';
import { AttachImageContext } from '../lib/attach-image';
import type { GatewayClient } from '../lib/gateway';
import { attachmentUploadKey } from '../lib/attachment-identity';
import { holdKeyboardAcrossSheet, isSubmitEnter, keepKeyboard } from '../lib/keyboard';
import {
  isCaretOnFirstLine,
  isCaretOnLastLine,
  promptHistory,
  stepPromptRecall,
  type PromptHistorySource,
  type PromptRecall,
} from '../lib/prompt-history';
import { isLayerUp } from '../lib/edge-back';
import { shellHost } from '../lib/host';
import { isFavorite } from '../lib/favorites';
import {
  cachedTerminalTurn,
  FIRST_PAINT_TURNS,
  GatewayError,
  TRANSCRIPT_PAGE,
  TURN_STREAM_EVENT_TYPES,
  TURN_TERMINAL_EVENT_TYPES,
  isSettledTurnStatus,
  isTerminalTurnStatus,
  keepQueuedPaste,
  mergeQueueBacklog,
  onExtensionsReloaded,
  onSettingChange,
  queuedTurnFromWire,
  sessionGoalFromWire,
  reorderQueuedTurns,
  type QueueDelta,
  type QueueOrderDelta,
} from '../lib/gateway';
import { noticeOf } from '../lib/notification';
import { useNotices } from '../lib/use-notices';
import type { AnchorBox } from '../lib/anchored-menu';
import { NoticeToast } from '../components/NoticeToast';
import { useSessionExport } from '../components/SessionExportMenu';
import { type SessionRecovery, type SessionSubscriptionHub } from '../lib/subscriptions';
import {
  collapsePastePlaceholders,
  createComposerPaste,
  designAnnotation,
  designLabel,
  expandPastePlaceholders,
  fileReferences,
  insertPasteReference,
  shouldCollapsePaste,
  type ComposerPaste,
} from '../lib/paste';
import {
  draftMessageKey,
  sessionTitle,
  flushDraftMessages,
  peekDraftMessage,
  readDraftMessage,
  watchDraftMessageExits,
  watchRecordingErrors,
  writeDraftMessage,
} from '../lib/draft-messages';
import { watchComposerInputDiagnostics } from '../lib/diagnostics';
import {
  appendSharedText,
  hydratePendingShare,
  onSharedText,
  peekPendingShare,
  takePendingShare,
} from '../lib/share-intake';
import { attachmentsFromSharedFiles } from '../lib/share-files';
import { clearPendingVoice, readPendingVoice, savePendingVoice } from '../lib/pending-voice';
import {
  noteReaderGesture,
  readerMayBeScrolling,
  readerOwnsScroll,
  releaseReaderScroll,
  scrollInMotion,
  untilScrollRests,
} from '../lib/reader-gesture';
import { glideTo } from '../lib/scroll-glide';
import { clearTranscriptHit as unpaintTranscriptHit, holdTranscriptHit, revealRenderedHit, type TranscriptHit } from '../lib/transcript-hit';
import {
  arrivedAtEnd,
  bottomOf,
  endCameUpToReader,
  followEnd,
  heightSettler,
  isAtBottom,
  isCorrectionEcho,
  messagesBelow,
  readerRetreatedFrom,
  shouldOfferLatest,
} from '../lib/reading-position';
import { JUMP_MARGIN, isLeaderCancelNotice, transcriptRows as rowsOfColumn } from '../lib/transcript-outline';
import type {
  ContentBlock,
  GatewayCapabilities,
  FileSuggestion,
  QueuedTurn,
  QueuePausedInfo,
  Session,
  SlashCommand,
  SessionAttached,
  SseEvent,
  SubmittedTurn,
  TranscriptIteration,
  TranscriptTurn,
  VoiceModelState,
  VoiceProgress,
  ModelPref,
  RouterProvider,
  RouterModelDetails,
  Toggle,
  GatewayAttachment,
  TranscriptAttachment,
} from '../lib/types';
import {
  startWavRecording,
  voiceProgressLabel,
  voiceProgressPercent,
  type WavRecording,
} from '../lib/voice';
import { DictationSocket } from '../lib/dictation-socket';
import { showDictation } from '../lib/dictation-notice';
import { onWake } from '../lib/wake';
import {
  applyScrollAnchor,
  applyScrollAnchorGrowth,
  ballastHeight,
  isKeyboardInputElement,
  isViewportRotating,
  onViewportRotation,
  resizeBallast,
  scrollAnchorFor,
  type ScrollAnchor,
  seatScroller,
  shellViewportHeight,
  useSafeBottomStyle,
  watchKeyboardInset,
} from '../lib/viewport';
import { visibleAnsweredTurnCount } from '../lib/unread';
import { App } from '@capacitor/app';

import { OpenPathContext, ReviewPathContext } from '../lib/open-path';
import { OpenSessionContext, SessionLinksContext } from '../lib/open-session';
import { projectPath, sessionIsArchived } from '../lib/fleet';
import { WelcomeProjectPicker } from '../components/WelcomeProjectPicker';
import { rootRelativePath } from '../lib/path';
import { SessionRootsContext } from '../lib/session-roots';
import { randomUuid } from '../lib/uuid';
import { cn } from '@/lib/utils';

// The floating transcript action returns to the newest messages.
const JUMP_TO_LATEST_CLASS =
  'inline-flex min-h-6 items-center gap-(--layout-xs) rounded-none border border-edge bg-input px-(--layout-sm) face-app type-session-caption emphasis-strong text-dialog-foreground hover:bg-hover transition-[opacity,transform,translate,scale,rotate,background-color] duration-150 after:absolute after:inset-x-0 after:-top-2 after:-bottom-2 after:content-[""] focus-visible:outline-none focus-visible:ring-2 focus-visible:ring-accent/60 active:scale-[0.97] starting:translate-y-2 starting:opacity-0 motion-reduce:transition-none mouse:after:content-none';

const RUNNING_TURN_BODY_THROTTLE_MS = 150;
/** The share of the transcript's height that Page Up or Page Down moves, as Chromium pages it. */
const PAGE_KEY_STEP = 0.9;
/** Reads of a pending recording's transcription before it waits for a wake: about 7.5 minutes. */
const RECORDING_READS = 20;

/** The wait between reads of a recording that waits only for its duration and waveform. */
const RECORDING_MEASURES_READ_MS = 2000;
const RECORDING_EVENT_SAFETY_READ_MS = 60_000;
const ATTACHMENT_ROW_CACHE_LIMIT = 8;

function withDictation(draft: string, words: string): string {
  return `${draft.trimEnd()}${draft.trim() ? ' ' : ''}${words}`;
}

/**
 * The wait after read `attempt` of a pending recording: 1, 2, 4 … 30 s while words
 * are pending. The compactor measures a 45-minute memo in about 3 s, so a recording
 * that waits only for its measures is read every 2 s.
 */
function recordingReadDelay(attempt: number, wordsPending: boolean): number {
  return wordsPending ? Math.min(30_000, 1000 * 2 ** (attempt - 1)) : RECORDING_MEASURES_READ_MS;
}

/** A recording whose words the gateway is still making. */
function recordingAwaitsWords(row: TranscriptAttachment): boolean {
  return (
    !!row.media_type?.startsWith('audio/') &&
    !row.transcription?.trim() &&
    (!row.transcription_status || row.transcription_status === 'pending')
  );
}

/** A recording that has no words yet, or no duration and waveform from the compactor yet. */
function recordingAwaitsGateway(row: TranscriptAttachment): boolean {
  return recordingAwaitsWords(row) || (!!row.media_type?.startsWith('audio/') && row.duration == null);
}

/** Keep fields an earlier read did not see. */
function mergeRecordingRow(row: TranscriptAttachment, current: TranscriptAttachment): TranscriptAttachment {
  const measured = current.duration != null && row.duration == null;
  const transcriptionReady = !row.transcription && (
    !!current.transcription || (recordingAwaitsWords(row) && !recordingAwaitsWords(current))
  );
  if (!measured && !transcriptionReady) return row;
  const { transcription, transcription_segments, transcription_status } = transcriptionReady ? current : row;
  return { ...(measured ? current : row), transcription, transcription_segments, transcription_status };
}

/** Keep data a transcript read found that an earlier metadata read did not. */
function recordingRows(
  read: TranscriptAttachment[] | undefined,
  stored: TranscriptAttachment[] | undefined,
): TranscriptAttachment[] | undefined {
  if (!read?.length || !stored?.length) return read ?? stored;
  return read.map((row) => {
    const current = row.id && stored.find((item) => item.id === row.id);
    return current ? mergeRecordingRow(row, current) : row;
  });
}

/** Keep the byte-free read for a loaded turn even after the recent cache drops its rows. */
function overlayRecordingMetadata(
  rows: TranscriptAttachment[] | undefined,
  recordings: TranscriptAttachment[] | undefined,
): TranscriptAttachment[] | undefined {
  if (!recordings?.length) return rows;
  if (!rows?.length) return recordings;
  let slot = 0;
  return rows.map((row) => {
    if (!row.media_type.startsWith('audio/')) return row;
    const candidate = recordings[slot++];
    const recording = recordings.find((item) => row.id && item.id === row.id) ??
      (candidate?.filename === row.filename ? candidate : undefined);
    if (!recording) return row;
    return mergeRecordingRow(recording, row);
  });
}

/** Retain metadata for loaded turns and a small window of turns not yet in history. */
function trimRecordingMetadata(
  rows: ReadonlyMap<string, TranscriptAttachment[]>,
  heldTurns: ReadonlySet<string | undefined>,
): ReadonlyMap<string, TranscriptAttachment[]> {
  const outside = [...rows.keys()].filter((tid) => !heldTurns.has(tid));
  if (outside.length <= ATTACHMENT_ROW_CACHE_LIMIT) return rows;
  const next = new Map(rows);
  for (const tid of outside.slice(0, -ATTACHMENT_ROW_CACHE_LIMIT)) next.delete(tid);
  return next;
}

type AttachmentRows = ReadonlyMap<string, TranscriptAttachment[]>;

interface AttachmentRowCache {
  scope: ReadonlySet<string | undefined>;
  recent: AttachmentRows;
  metadata: AttachmentRows;
}

/** Retain attachment reads across a stale transcript read or the turn handover. */
function rememberRows(held: AttachmentRowCache, tid: string, rows: TranscriptAttachment[]): AttachmentRowCache {
  const recent = new Map(held.recent);
  recent.delete(tid);
  recent.set(tid, rows);
  if (recent.size > ATTACHMENT_ROW_CACHE_LIMIT) recent.delete(recent.keys().next().value!);
  const recordings = rows.filter((row) => row.id && row.media_type?.startsWith('audio/'))
    .map(({ base64: _base64, ...row }) => row);
  if (!recordings.length) return { ...held, recent };
  const metadata = new Map(held.metadata);
  metadata.delete(tid);
  metadata.set(tid, recordingRows(recordings, held.metadata.get(tid)) ?? recordings);
  return { ...held, recent, metadata: trimRecordingMetadata(metadata, held.scope) };
}

/** Whether the running turn reads its rows again after read number `reads`. */
function runningRecordingsPending(rows: TranscriptAttachment[], reads: number): boolean {
  return rows.some(recordingAwaitsWords) || (reads < RECORDING_READS && rows.some(recordingAwaitsGateway));
}

// A body frame may wait for stable rotation geometry, but lifecycle truth may
// not: a terminal must stop the spinner/settle immediately and a new start must
// replace any cached bubble without being painted as the previous turn.
function forcesRunningTurnFlushDuringRotation(event: SseEvent): boolean {
  return TURN_TERMINAL_EVENT_TYPES.has(event.type) || event.type === 'turn.started' || event.type === 'turn.attachment_updated';
}

// How often the jump button counts the messages below the reader while it shows. The
// count reads each turn below the fold, so its cost grows with the distance from the end.
// Measured on a 3 900-step session: counted in each frame, it was the largest cost of
// the scroll handler.
const JUMP_COUNT_INTERVAL_MS = 200;

// A settle's transcript refetch only has to pick up the ONE row the finished
// turn just persisted, on top of a snapshot that already holds the tail. Four
// rows cover that with slack (a turn and its neighbours, a queued row that
// drained meanwhile) at a fraction of a full 24-turn page's bytes and hydration.
const SETTLE_TAIL_TURNS = 4;

// Backoff between settle's transcript reads while the finished turn's row is
// still being written. Escalating and early-exiting: the first retry lands long
// before the old flat 300 ms sleep did, and a slow write (or a fetch that
// threw) gets four chances across ~1.1 s instead of one, so the 5 s reconcile
// tick stays a backstop rather than the thing that swaps a finished bubble for
// its persisted row.
const SETTLE_RETRY_MS = [70, 150, 300, 600];
const INITIAL_VISIBLE_TURNS = 8;
// Assistant turns can contain thousands of syntax-highlighted nodes. Twenty-four
// such turns is still enough DOM to make keyboard resize and momentum scrolling
// hitch on a phone, even when React does not re-render them. Keep the mounted
// window deliberately small; scrolling up to the oldest turn loads older ones.
// Do not spend the next frame after opening a session mounting a second screenful
// of markdown. A small ramp leaves input focus, keyboard animation, and scrolling
// a chance to paint between batches.
const HYDRATE_TURNS_PER_FRAME = 2;
// A history turn can cost many frames of render work. As a transition, React renders it
// in slices between frames, so a scroll does not stop on it. An urgent update starts that
// render again. When a busy stream holds the turns back this long, they mount as urgent work.
const HYDRATE_PATIENCE_MS = 1000;
// How long the opening veil may wait for that ramp to FINISH. Every chunk it
// hydrates grows the transcript by thousands of pixels and the corrector's
// re-pin is a frame behind the growth, so a transcript revealed after its first
// two turns paints a different slice of the conversation on each of the ramp's
// frames — measured on a 48 000 px session, 12 frames over ~340ms — which is
// the flicker a reader sees when a session opens. Hold the veil across the ramp
// instead, and cap the wait so a device dropping frames still gets its
// transcript well before the last-resort watchdog below.
const OPENING_RAMP_MAX_MS = 800;
// How far above the screen the oldest bubble starts the next earlier load. The margin
// is the distance of one flick: the turns mount before the reader gets to them.
const LOAD_EARLIER_MARGIN = '600%';
// A reader above the oldest bubble sees only the ballast. The load continues for them.
const LOAD_EARLIER_REACH_BELOW = '1000000px';
// The ballast expects each earlier turn at the mean height of the mounted turns, and
// holds this much more. Turn heights differ by two orders of magnitude.
const BALLAST_SPARE = 1.5;
const BALLAST_MAX = 500_000;

/** The room that `earlier` turns are expected to take above the mounted turns. */
function ballastRoomFor(transcript: HTMLElement, mounted: number, earlier: number): number {
  if (earlier <= 0) return 0;
  const mean = transcript.offsetHeight / Math.max(1, mounted);
  return Math.min(BALLAST_MAX, Math.ceil(earlier * mean * BALLAST_SPARE));
}
// Last-resort reveal for the loading veil. The veil is dropped by whoever
// finishes first — the transcript read, or the scroll effect one animation
// frame after the first paint — and BOTH can be lost on mobile: a webview that
// is frozen at that moment runs no animation frame, and a request suspended
// with the app can settle never. The pending flag is consumed either way, so
// nothing re-arms the reveal and the session looks permanently stuck. Reveal
// unconditionally after this: a transcript that is still loading paints when it
// lands, and an unreachable gateway shows its error instead of a spinner.
const LOADING_VEIL_MAX_MS = 12_000;

// WebKit acquisition and cleanup can outlive the screen that started them.
let dictationAudioWork: Promise<void> = Promise.resolve();
function trackDictationAudio(work: Promise<void>): void {
  // An earlier failure stops one handoff only. It must not fail the work that follows.
  const earlier = dictationAudioWork.catch(() => undefined);
  dictationAudioWork = Promise.all([earlier, work]).then(() => undefined);
  void dictationAudioWork.catch(() => undefined);
}
/** Keep what a dictation captured in the outbox; true when there was speech to keep. */
async function shelveDictation(recording: WavRecording & { socket?: DictationSocket }, mailbox: string): Promise<boolean> {
  const wav = await recording.stop().catch(async () => {
    await recording.cancel();
    return null;
  });
  recording.socket?.close();
  if (!wav?.size) return false;
  await savePendingVoice(mailbox, wav);
  return true;
}
/** Wait for the tracked microphone work. A failed release rejects once, then clears. */
async function dictationAudioSettled(): Promise<void> {
  const work = dictationAudioWork;
  try {
    await work;
  } catch (cause) {
    if (dictationAudioWork === work) dictationAudioWork = Promise.resolve();
    throw cause;
  }
}

// Hands-free voice loads at its first request. A session that never starts it does not load it.
const liveVoicePanel = splitScreen(
  () => import('../components/LiveVoicePanel').then((module) => module.LiveVoicePanel),
  null,
);
const LiveVoicePanel = liveVoicePanel.Screen;

// How long a following reader is carried across a HANDOVER. The running-turn bubble
// leaving and its persisted row arriving is ONE transaction spread over frames: the
// row's own pixels — markdown, highlighted code, images — land after the swap has
// committed. A transcript still resizing this long afterwards is a stream, not a
// swap, and the observers own it again.
const HANDOVER_FOLLOW_MAX_MS = 1_500;

// A transcript row is a PLACEHOLDER while its turn runs. The engine persists it
// at SUBMIT with `running` (`/transcript` ships the engine row verbatim) and the
// gateway overlay calls the same state `streaming`. Neither carries the answer, so neither may ever stand in
// for the running-turn bubble the user is watching.
const IN_FLIGHT_ROW_STATUSES = new Set(['running', 'streaming', 'queued', 'pending']);

/** Decide queue ownership from the returned turn status, never lagging local state. */
/** The stand-ins that no row of the queue answers yet; the same array when none ended. */
function endedStandIns(queued: QueuedTurn[], standIns: QueuedTurn[]): QueuedTurn[] {
  const ids = new Set(queued.map((row) => row.turnId));
  const texts = queued.map((row) => row.request);
  const left = standIns.filter((row) => {
    if (row.boundId) return !ids.has(row.boundId);
    const at = texts.indexOf(row.request);
    if (at < 0) return true;
    texts.splice(at, 1);
    return false;
  });
  return left.length === standIns.length ? standIns : left;
}

function isQueuedSubmission(turn: SubmittedTurn): boolean {
  const status = String(turn.status ?? '');
  if (status) return status === 'queued';
  return turn.queued_at != null && turn.started_at == null;
}

function isRunningRow(turn: TranscriptTurn): boolean {
  const status = String(turn.status ?? '');
  return status === 'running' || status === 'streaming';
}

function isSettledRow(turn: TranscriptTurn): boolean {
  return !IN_FLIGHT_ROW_STATUSES.has(String(turn.status ?? ''));
}

function proveTranscriptSteps(recovery: SessionRecovery, tid: string, row: TranscriptTurn): void {
  const offset = row.iterations_offset ?? 0;
  const steps = row.iterations?.flatMap((step, index) => step.partial ? [] :
    [step.position ?? offset + index + 1]) ?? [];
  if (steps.length && steps.length === row.iterations?.length && offset === 0 &&
      steps.length === (row.iterations_total ?? steps.length)) {
    const covered = new Set(recovery.traceElisions(tid));
    recovery.proveElisions((item) => covered.has(item));
  } else {
    recovery.proveSteps(tid, new Set(steps));
  }
}

// Each selected turn can need one row and one trace request.
const BY_ID_TURNS_PER_BATCH = 4;

async function recoverHeldTurns(
  client: GatewayClient,
  sid: string,
  recovery: SessionRecovery | undefined,
  rows: readonly TranscriptTurn[],
  signal: AbortSignal,
  apply: (tid: string, patch: Partial<TranscriptTurn>) => void,
  snapshot?: SessionAttached,
  allowParked = false,
): Promise<void> {
  if (!recovery || signal.aborted) return;
  const held = new Map(rows.map((row) => [rowId(row), row]));
  const targets = new Map<string, Set<ReturnType<SessionRecovery['byIdElisions']>[number]>>();
  const candidates = recovery.byIdElisions(allowParked).sort((a, b) => (a.byIdAttempts ?? 0) - (b.byIdAttempts ?? 0));
  for (const item of candidates) {
    if (!held.has(item.tid) || item.tid === snapshot?.turn?.turn_id) continue;
    if (item.epoch === snapshot?.epoch && item.seq > snapshot.seq) continue;
    let covered = targets.get(item.tid);
    if (!covered) {
      if (targets.size === BY_ID_TURNS_PER_BATCH) continue;
      targets.set(item.tid, covered = new Set());
    }
    covered.add(item);
  }
  await Promise.all([...targets].map(([tid, covered]) => recovery.readTrace(tid, signal, async () => {
    const pending = new Set(recovery.byIdElisions(allowParked).filter((item) => covered.has(item)));
    if (!pending.size) return;
    for (const item of pending) item.byIdAttempts = (item.byIdAttempts ?? 0) + 1;
    const row = held.get(tid)!;
    const isSettledTranscript = isSettledRow(row);
    const stored = isSettledTranscript ? row : await client.turnStatus(sid, tid, signal);
    if (signal.aborted || !stored || (!isSettledTranscript && !isSettledTurnStatus(stored.status ?? ''))) return;
    if (stored !== row) {
      const { status, content, request, request_kind, council } = stored;
      apply(tid, { status, content: content ?? row.content, request: request ?? row.request,
        request_kind: request_kind ?? row.request_kind, council: council ?? row.council });
    }
    recovery.proveStoredTurn(tid);
    const traces = new Set(recovery.traceElisions(tid).filter((item) => pending.has(item)));
    if (!traces.size) return;
    const steps = client.cachedTurnTrace(sid, row) || await client.turnTrace(sid, tid, signal, row);
    const total = stored.iteration_count ?? row.iterations_total ?? (row.iterations_offset ?? 0) + (row.iterations?.length ?? 0);
    if (signal.aborted || !steps?.length || steps.length < total || steps.some((step) => step.partial)) return;
    const positions = new Set(steps.map((step, index) => step.position ?? index + 1));
    if ([...traces].some((item) => item.iteration !== undefined && !positions.has(item.iteration))) return;
    apply(tid, { iterations: steps, iterations_offset: 0 });
    recovery.proveElisions((item) => traces.has(item));
  })));
}

function rowId(turn: TranscriptTurn): string {
  return turn.turn_id;
}

/** Whether the transcript or the live bubble shows this turn: it has left the queue. */
function turnHasStarted(
  turnId: string,
  turns: readonly TranscriptTurn[],
  liveTurnId: string | undefined,
): boolean {
  if (!turnId) return false;
  return (
    liveTurnId === turnId ||
    turns.some((turn) => rowId(turn) === turnId && turn.status !== 'queued')
  );
}

/** The settled durable row for this exact canonical turn id. */
function settledTurnRow(
  turns: readonly TranscriptTurn[] | null,
  turnId: string,
): TranscriptTurn | null {
  if (!turnId || !turns?.length) return null;
  const row = turns.find((turn) => rowId(turn) === turnId);
  return row && isSettledRow(row) ? row : null;
}

/** Does a transcript hold the record artifact of the closed live view `viewId`? */
function transcriptShowsRecord(turns: readonly TranscriptTurn[] | null | undefined, viewId: string): boolean {
  return (
    !!viewId &&
    !!turns?.some((turn) =>
      turn.iterations?.some((step) => step.attachments?.some((entry) => entry.view_id === viewId)),
    )
  );
}

type FiledView = { viewId: string; turnId: string; seq: number; step: TranscriptIteration };

/** A stored view record can arrive before a transcript read includes it. */
function addFiledView<T extends { iterations?: TranscriptIteration[] }>(turn: T, { step: filed, viewId }: FiledView): T {
  const steps = turn.iterations ?? [];
  if (steps.some((step) => step.attachments?.some((row) => row.view_id === viewId))) return turn;
  const held = steps.find((step) => (filed.id && step.id === filed.id) || step.position === filed.position);
  if (held?.id && filed.id && held.id !== filed.id) return turn;
  const added = filed.attachments?.filter((row) => row.view_id === viewId) ?? [];
  if (!held) return { ...turn, iterations: [...steps, { ...filed, attachments: added }].sort((a, b) => (a.position ?? 0) - (b.position ?? 0)) };
  return added.length ? { ...turn, iterations: steps.map((step) => step === held
    ? { ...step, attachments: [...(step.attachments ?? []), ...added] } : step) } : turn;
}

function applyFiledViews(turns: TranscriptTurn[], records: ReadonlyMap<string, FiledView>): TranscriptTurn[] {
  const next = turns.map((turn) => {
    let row = turn;
    for (const record of records.values()) {
      if (rowId(turn) === record.turnId) row = addFiledView(row, record);
    }
    return row;
  });
  return next.some((row, i) => row !== turns[i]) ? next : turns;
}

/** The status a terminal frame gives the turn it ends. */
function terminalStatus(type: string): RunningTurn['status'] {
  if (type === 'turn.failed') return 'failed';
  if (type === 'turn.cancelled') return 'cancelled';
  return 'completed';
}

/**
 * The finished turn whose bubble the NEXT turn just took, while its durable row has
 * not landed yet. A queue drain, an automation or a Council wake starts that turn in
 * the same breath as the terminal frame, and the row is a round trip behind it.
 * Without this copy the whole finished turn left the transcript for that round
 * trip: the page shrank under a reader at its end and threw them up to the turn
 * before it.
 */
function retiredTurnAwaitingRow(
  previous: RunningTurn | null,
  next: RunningTurn | null,
  batch: readonly SseEvent[],
  turns: readonly TranscriptTurn[],
): RunningTurn | null {
  if (!previous?.id || !next || next.id === previous.id) return null;
  if (settledTurnRow(turns, previous.id)) return null;
  let terminal: SseEvent | undefined;
  for (let index = batch.length - 1; index >= 0 && !terminal; index -= 1) {
    const event = batch[index];
    if (TURN_TERMINAL_EVENT_TYPES.has(event.type) && eventString(event, 'turn_id') === previous.id) {
      terminal = event;
    }
  }
  // Without its terminal frame the turn is not over: it is not ours to keep.
  if (!terminal) return previous.status === 'running' ? null : previous;
  const content = Array.isArray(terminal.content) ? (terminal.content as ContentBlock[]) : [];
  return {
    ...previous,
    status: terminalStatus(terminal.type),
    progress: undefined,
    cancelling: false,
    content: terminalTurnContent(previous, content),
  };
}

function paintedTurnContent(turn: RunningTurn): ContentBlock[] {
  return turn.content ?? (turn.answer ? [{ id: 'live-answer', type: 'prose', markdown: turn.answer }] : []);
}

function terminalTurnContent(turn: RunningTurn, blocks: ContentBlock[] | undefined): ContentBlock[] | undefined {
  if (!blocks?.length) return turn.content;
  return blocks.every(isLeaderCancelNotice) ? [...paintedTurnContent(turn), ...blocks] : blocks;
}

/**
 * The streamed reply text of a running step, as the prose of that step. It paints above
 * the step's digest, where the step's note lands when the step ends. Painted as the
 * answer, it stood under the digest and jumped above it at the end of the step.
 */
function streamedProseInStep(turn: RunningTurn): RunningTurn {
  if (turn.status !== 'running' || turn.content || !turn.answer?.trim()) return turn;
  const index = turn.iterations.findIndex((step) => step.position === turn.answerStep);
  const step = turn.iterations[index];
  if (!step || step.presentation_content || step.assistant_prose?.trim()) return turn;
  const iterations = [...turn.iterations];
  // A note opens a run (`trace_run.rs`), so the step leaves the digest of the run before it.
  const run = step.run?.kind === 'steps' && typeof step.position === 'number'
    ? { ...step.run, head: step.position }
    : step.run;
  iterations[index] = { ...step, assistant_prose: turn.answer, run };
  return { ...turn, answer: '', iterations };
}

/** The transcript shape of a running-turn bubble, for the message that paints it. */
function runningTurnAsTranscriptTurn(running: RunningTurn): TranscriptTurn {
  const turn = streamedProseInStep(running);
  return {
    turn_id: turn.id ?? 'live',
    position: turn.position,
    created_at: turn.createdAt ?? turn.startedAt,
    request: turn.request,
    request_kind: turn.requestKind,
    council: turn.council,
    status: turn.status,
    iterations: turn.iterations,
    iterations_offset: turn.iterationsOffset,
    content: paintedTurnContent(turn),
  };
}

function compactLabel(value: string, fallback: string): string {
  const label = value.split('\n', 1)[0].trim();
  if (!label) return fallback;
  return label.length > 64 ? `${label.slice(0, 61)}…` : label;
}

function commandPhase(request: string, agentName: string): string | null {
  const text = request.trim();
  if (text.startsWith('!&')) {
    return `${agentName} is starting: ${compactLabel(text.slice(2), '…')}`;
  }
  if (text.startsWith('!')) {
    return `${agentName} is running: ${compactLabel(text.slice(1), '…')}`;
  }
  if (text.startsWith('/')) {
    return `${agentName} is running: ${compactLabel(text.split(/\s+/, 1)[0], 'command')}`;
  }
  return null;
}

function runningTurnPhase(
  turn: RunningTurn,
  connected: boolean,
  sessionRoots: readonly (string | null | undefined)[],
  watching: string | null,
  agentName: string,
): string {
  if (!connected) return 'Reconnecting — checking turn status';
  if (turn.cancelling) return `${agentName} is cancelling`;

  const last = turn.iterations.at(-1);
  const progress = turn.progress;
  const iteration = Math.max(
    turn.iterations.length,
    last?.position ?? 0,
    turn.latestIteration ?? 0,
    progress?.iteration == null ? 0 : progress.iteration,
  );

  const wait = progress?.extensionWait;
  if (wait?.stage === 'waiting') return 'Waiting for extensions';
  if (wait?.stage === 'preparing') {
    return wait.package
      ? `Preparing extensions ${compactLabel(wait.package, '…')}`
      : 'Preparing extensions';
  }
  if (!progress && last?.error != null) return `${agentName} is retrying`;
  if (turn.resumed) return `${agentName} is continuing after a gateway restart`;
  // Nothing has arrived from the engine yet. The message IS sent — that is the
  // one thing this screen knows for certain — and the clock beside this line
  // says how long ago. `${agentName} is waiting for an update` put the waiting on Vis
  // while the request was still in flight, and read as a hang from the first
  // second (measured: no turn on this machine reaches its first token in under
  // one second; the median is 6.4s).
  // The gateway has no turn until every attachment is uploaded; a phone recording
  // can take minutes, and "sent your message" read as a hang for all of them.
  if (turn.upload && !turn.id) {
    const recording = turn.attachments?.some((file) => file.media_type.startsWith('audio/'));
    return `Sending ${recording ? 'the recording' : 'attachments'} · ${turn.upload.percent}%`;
  }
  if (iteration === 0) {
    if (turn.requestKind === 'council') return `${agentName} received a Council message`;
    return commandPhase(turn.request, agentName) ?? `${agentName} sent your message`;
  }

  const suffix = `(iter ${iteration})`;

  // A run SHOWING its work is not thinking: the panel under this row is live and
  // yours to stop. `${agentName} is thinking (iter 30)... 10m 1s` over an open CI run read
  // as a hang for as long as the run took, with the answer already on screen.
  if (watching)
    return `${agentName} is showing ${compactLabel(watching, 'a live view')} — live ${suffix}`;
  switch (progress?.kind) {
    case 'bash-run':
      return `${agentName} is running: ${compactLabel(progress.command ?? '', '…')}`;
    case 'bash-bg':
      return `${agentName} is starting: ${compactLabel(progress.command ?? '', '…')}`;
    case 'slash':
      return `${agentName} is running: ${compactLabel(progress.command ?? '', 'command')}`;
    case 'attachment-transcription': {
      const wait = progress.transcription;
      const which =
        wait && wait.recordings > 1 ? `recording ${wait.recording} of ${wait.recordings}` : 'the recording';
      return `${agentName} is transcribing ${which}${wait?.percent == null ? '' : ` · ${wait.percent}%`}`;
    }
    case 'running-block':
      return `${agentName} is running ${progress.displayLanguage ? `${progress.displayLanguage} ` : ''}code ${suffix}`;
    case 'provider-wait':
      // The model is silent. The line under this one says for how long and what comes next.
      return `${agentName} is waiting for ${progress.model ?? 'the provider'} ${suffix}`;
    case 'provider-call':
      // Naming the model is what makes this line change during the longest
      // silence of the turn: "sent" -> "calling claude-opus-5" -> "thinking".
      return `${agentName} is calling ${progress.model ?? 'the provider'} ${suffix}`;
    case 'response-parse':
      return `${agentName} is parsing the model response ${suffix}`;
    case 'code':
      return `${agentName} is running code ${suffix}`;
    case 'tool':
    case 'tool-call': {
      if (progress.phrase) return `${agentName} is ${progress.phrase} ${suffix}`;
      const label = rootRelativePath(progress.label, sessionRoots);
      return `${agentName} is running: ${progress.operation || 'tool'}${label ? ` ${compactLabel(label, '')}` : ''} ${suffix}`;
    }
    default:
      break;
  }

  // Reasoning and forms are historical content, not evidence of the current phase.
  return `${agentName} is working ${suffix}`;
}

const FALLBACK_SLASHES: SlashCommand[] = [
  {
    name: '/new-session',
    doc: 'Create a new session. Optional text starts its first turn.',
  },
  { name: '/sessions', doc: 'Return to the session list.' },
  { name: '/rename', doc: "Rename this session's title." },
  {
    name: '/cd',
    doc: "Show or change the session's filesystem root (the directory Vis works in).",
  },
  {
    name: '/reload',
    doc: 'Reload extensions, skills, prompts, and context files.',
  },
];

function mergeSlashCommands(remote: SlashCommand[]): SlashCommand[] {
  const byName = new Map<string, SlashCommand>();
  for (const command of [...FALLBACK_SLASHES, ...remote]) {
    if (command.name !== '/help') byName.set(command.name, command);
  }
  return [...byName.values()].sort((a, b) => a.name.localeCompare(b.name));
}

function slashCommandMatches(command: SlashCommand, query: string): boolean {
  const name = command.name.toLowerCase();
  if (name.startsWith(query)) return true;
  if (!name.startsWith('/skill:') || !query.startsWith('/')) return false;
  return name.slice('/skill:'.length).startsWith(query.slice(1));
}

// `@` file-mention trigger, mirroring the TUI trigger rule
// VERBATIM: the `@` must begin a word (start of text or right after whitespace),
// and `@@` escapes to a literal `@`. `head` is the input text up to the caret.
const FILE_MENTION_REGEX = /(?:^|\s)@(?!@)(\S*)$/;

function fileMentionAt(head: string): { query: string; at: number } | null {
  const match = FILE_MENTION_REGEX.exec(head);
  if (!match) return null;
  const query = match[1] ?? '';
  return { query, at: head.length - query.length - 1 };
}

// Only a picker selection creates a file directive. Insert it visibly so drafts,
// edits and submissions share the same text; arbitrary `@words` stay literal.
function applyFileMention(
  text: string,
  caret: number,
  path: string,
): { text: string; caret: number } {
  const head = text.slice(0, caret);
  const mention = fileMentionAt(head);
  if (!mention) return { text, caret };
  const before = text.slice(0, mention.at);
  const after = text.slice(caret);
  const token = `[Attached File: ${path}]${/^\s/.test(after) ? '' : ' '}`;
  return { text: before + token + after, caret: before.length + token.length };
}

// Mirrors the TUI's content-loading treatment, but names BOTH phases of a cold
// open: the network has not answered yet, or a known number of recent turns is
// being mounted and positioned. The count is deliberately turns, the unit the
// session list already teaches; DOM nodes and markdown chunks are implementation.
function LoadingSession({ ready, total }: { ready: number; total: number }) {
  const preparing = total > 0;
  const label = preparing
    ? `Preparing ${Math.min(ready, total)} of ${total} recent turns…`
    : 'Loading recent turns…';
  return (
    <div
      // A fast open drops the veil before the label shows, so the label never flashes.
      className="flex min-h-[55vh] items-center justify-center face-app type-session-copy text-white transition-opacity delay-500 duration-200 starting:opacity-0 motion-reduce:duration-0"
      role="status"
      aria-label="Loading recent turns"
    >
      <Spinner />
      <span>&nbsp;&nbsp;{label}</span>
    </div>
  );
}

/**
 * Restore the cached running bubble on first paint and retain it until the matching
 * persisted turn replaces it.
 */

/** The work one iteration record can SHOW: prose, thinking, steps, delivered input or an error. */
function iterationCarriesOutput(iteration: TranscriptIteration): boolean {
  return Boolean(
    iteration.presentation_content?.some((block) => block.type !== 'silence') ||
      (!iteration.presentation_content && iteration.assistant_prose?.trim()) ||
      iteration.thinking?.trim() ||
      iteration.forms?.length ||
      iteration.user_input?.length ||
      iteration.error,
  );
}

function runningTurnCarriesOutput(turn: RunningTurn | null): boolean {
  return Boolean(
    turn &&
      (turn.answer.trim() ||
        turn.content?.length ||
        turn.iterations.some(iterationCarriesOutput)),
  );
}

/** Keep the streamed tail that cancellation deliberately leaves out of persistence. */
function cancelledTurnWithStreamedOutput(
  row: TranscriptTurn,
  streamed: RunningTurn,
): TranscriptTurn {
  // BLO-170, cancel: the durable row lands as `interrupted` with `content: []` AND
  // HOLLOW iteration records — the very positions the reader was watching, holding
  // no prose, no thinking and no steps. Position alone cannot say which copy to
  // keep, so the hollow one won and the stopped turn emptied out under the reader:
  // the work on screen vanished and the transcript lost its height with it. The
  // copy that still CARRIES the work wins each position now.
  const durable = row.iterations ?? [];
  const durablePositions = new Set(durable.map((iteration) => iteration.position));
  const streamedByPosition = new Map(
    streamed.iterations.map((iteration) => [iteration.position, iteration] as const),
  );
  const iterations = [
    ...durable.map((iteration) =>
      iterationCarriesOutput(iteration)
        ? iteration
        : (streamedByPosition.get(iteration.position) ?? iteration),
    ),
    ...streamed.iterations.filter((iteration) => !durablePositions.has(iteration.position)),
  ];
  const streamedContent = streamed.content?.length
    ? streamed.content
    : streamed.answer
      ? [
          {
            id: `cancelled-answer-${row.turn_id}`,
            type: 'prose' as const,
            markdown: streamed.answer,
          },
        ]
      : [];

  return {
    ...row,
    content: row.content?.length ? row.content : streamedContent,
    iterations,
  };
}

/** A row of a turn that was stopped: it persists without the work that it streamed. */
function stoppedTurnRow(row: TranscriptTurn): boolean {
  return row.status === 'interrupted' || row.status === 'cancelled' || row.prior_outcome === 'cancelled';
}

/**
 * The snapshots, with the streamed copy of a stopped turn kept. Every path that retires
 * that copy comes through here: the terminal frame, a reconcile that brings in the hollow
 * row first, and a queued turn that takes the bubble. A path that skipped it lost the
 * stopped work, and the transcript shrank under the reader.
 */
function withStoppedWork(
  current: ReadonlyMap<string, RunningTurn>,
  streamed: RunningTurn | null,
): ReadonlyMap<string, RunningTurn> {
  const id = streamed?.id;
  if (!id || !runningTurnCarriesOutput(streamed) || current.get(id) === streamed) return current;
  const next = new Map(current);
  next.set(id, streamed);
  return next;
}

function cancelledTurnSeed(client: GatewayClient, sid: string): ReadonlyMap<string, RunningTurn> {
  const cached = client.cachedRunningTurn<RunningTurn>(sid)?.turn;
  return cached?.id && cached.status === 'cancelled' && runningTurnCarriesOutput(cached)
    ? new Map([[cached.id, cached]])
    : new Map();
}
type ScreenRunningTurn = RunningTurn & { terminalConfirmed?: true };

function seedRunningTurn(client: GatewayClient, sid: string): ScreenRunningTurn | null {
  const turn = client.cachedRunningTurn<ScreenRunningTurn>(sid)?.turn;
  if (!turn) return null;
  if (turn.id && (cachedTerminalTurn(client.base, sid, turn.id) || settledTurnRow(client.cachedTranscript(sid), turn.id))) return null;
  return turn.status === 'running' || turn.terminalConfirmed || runningTurnCarriesOutput(turn) ? turn : null;
}

/** The hub's state now: `subscribeConnection` reports it before it returns. */
function currentConnection(subscriptions: SessionSubscriptionHub, sid: string): boolean {
  let connected = false;
  subscriptions.subscribeConnection((live) => {
    connected = live;
  }, sid)();
  return connected;
}

/** The settings that the composer's response controls read. */
const SCOPED_RESPONSE_CONTROL_SETTINGS = [
  'reasoning_level',
  'verbosity',
  'thinking_summary',
  'codex_fast_mode',
  'reasoning_effort',
] as const;
const GLOBAL_RESPONSE_CONTROL_SETTINGS = ['simplified_thinking_modes'] as const;
const RESPONSE_CONTROL_SETTINGS = new Set<string>([...SCOPED_RESPONSE_CONTROL_SETTINGS, ...GLOBAL_RESPONSE_CONTROL_SETTINGS]);
type CycleControl = 'verbosity' | 'codex_fast_mode';
/**
 * The rung of `options` that a turn sends for `wanted`, as Svar picks it: `wanted`
 * when the model offers it, else the strongest offered rung below it, else the
 * weakest. `ladder` orders every rung.
 */
function nearestRung(
  ladder: readonly string[],
  options: readonly string[],
  wanted: string,
): string | null {
  if (options.includes(wanted)) return wanted;
  const rank = ladder.indexOf(wanted);
  if (rank < 0 || options.length === 0) return null;
  const below = options.filter((option) => ladder.indexOf(option) < rank);
  return below[below.length - 1] ?? options[0];
}

/**
 * What the reasoning chip lists for `model`, as the TUI picker does. Simplified
 * thinking modes list `reasoning_level`. With them off, a model with exact rungs
 * lists those rungs through `reasoning_effort`, and `current` is the rung that the
 * next turn sends for the saved effort. A model without rungs keeps the modes.
 */
function reasoningChoices(
  model: RouterModelDetails | undefined,
  level: Toggle | null,
  effort: Toggle | null,
  simplified: Toggle | null,
): {
  setting: Toggle;
  choices: readonly string[];
  current: string | null;
} | null {
  const options = model?.reasoning_effort_options ?? [];
  if (simplified?.enabled === false && effort && options.length > 0) {
    const wanted = typeof effort.value === 'string' ? effort.value : null;
    return {
      setting: effort,
      choices: options,
      current: wanted === null ? null : nearestRung(effort.choices ?? [], options, wanted),
    };
  }
  const choices = level?.choices ?? [];
  if (!level || choices.length === 0) return null;
  return {
    setting: level,
    choices,
    current: typeof level.value === 'string' ? level.value : null,
  };
}

/** Whether the gateway refused a turn because the session, or its group, is archived. */
function isArchivedRefusal(cause: unknown): boolean {
  return (
    cause instanceof GatewayError &&
    cause.status === 409 &&
    (cause.body as { error?: { type?: string } } | null)?.error?.type === 'session-archived'
  );
}

function composerAttachmentIntake(limits: AttachmentLimits | null, attached: number) {
  if (!limits) return { accept: '', disabled: true, refusal: ATTACHMENTS_UNAVAILABLE } as const;
  const accept = limits.mediaTypes.join(',');
  const maximum = limits.maxFiles;
  const remaining = maximum - attached;
  if (remaining <= 0) {
    return { accept, disabled: true, refusal: `You can attach up to ${maximum} files` } as const;
  }
  return { accept, disabled: false, maximum, options: { ...limits, maxFiles: remaining } } as const;
}

export type { TranscriptHit } from '../lib/transcript-hit';
export type SessionScreenHandle = {
  revealHit(hit: TranscriptHit): Promise<boolean>;
  clearHit(): void;
};

export function SessionScreen({
  client,
  subscriptions,
  sid,
  onBack,
  navigation,
  onOpenSession,
  onParent,
  onOpenParent,
  onManageProviders,
  fresh = false,
  talk,
  ref,
  searchTarget,
}: {
  ref?: Ref<SessionScreenHandle>;
  client: GatewayClient;
  subscriptions: SessionSubscriptionHub;
  sid: string;
  searchTarget?: TranscriptSearchTarget;
  onBack: () => void;
  navigation?: ReactNode;
  onOpenSession: (sid: string, fresh?: boolean) => void;
  /** Says the parent of this session, or null: the shell's way back from a subagent session goes there. */
  onParent?: (sid: string, parentId: string | null) => void;
  onOpenParent?: (sid: string) => void;
  /** Open this gateway's settings, where provider accounts and OAuth live; an id focuses one provider. */
  onManageProviders?: (providerId?: string) => void;
  fresh?: boolean;
  /** The nonce of a Talk link (the Action Button). A new value requests hands-free voice once. */
  talk?: string;
}) {
  // The device rotates freely here. A flip is survived rather than forbidden:
  // `lib/viewport.ts` holds a rotation window open for the whole animation, and
  // every measurement in this screen (the `ResizeObserver` below, the thinking
  // bands in `ChatContent`) simply stops running inside it — the intermediate
  // widths are transitional and every answer taken from them is thrown away.
  // Every screen-level snapshot is seeded from the client's cache: reopening a
  // session paints its last known transcript on the FIRST frame and revalidates
  // underneath, instead of holding the loading sheet over ready-to-paint rows.
  const activityHistorySource = useMemo(
    () => ({
      load: (id: string, after: number, query: string, signal: AbortSignal) =>
        client.activityPage(sid, id, after, query, signal),
      exportText: async (id: string, revision: number, signal: AbortSignal) =>
        (await client.activityExport(sid, id, signal, revision)).text(),
    }),
    [client, sid],
  );
  const openingTranscript = useMemo(() => client.cachedTranscript(sid), [client, sid]);
  const [session, setSession] = useState<Session | null>(() => client.cachedSession(sid));
  const [transcriptRows, setTurns] = useState<TranscriptTurn[]>(() => openingTranscript ?? []);
  const [filedViews, setFiledViews] = useState<{
    client: GatewayClient; sid: string; records: ReadonlyMap<string, FiledView>;
  }>();
  // Transcript requests can finish out of order. An absent record in their rows
  // never overrides a view close that the gateway has already filed.
  const turns = useMemo(() => filedViews?.client === client && filedViews.sid === sid
    ? applyFiledViews(transcriptRows, filedViews.records) : transcriptRows, [client, sid, filedViews, transcriptRows]);
  // Whether the turns on screen were confirmed against the gateway during THIS
  // visit. Cached rows paint the first frame, but a cached 'running' row is a
  // placeholder with no outcome: rendered before confirmation it spins and
  // counts elapsed time for a turn that may already be cancelled or done.
  const [turnsFresh, setTurnsFresh] = useState(false);
  // The composer holds a DRAFT MESSAGE, not a keystroke buffer: unsent text
  // survives leaving for the session list, backgrounding, and killing the app.
  // The seed is synchronous off the in-memory mirror so a revisit paints what you
  // typed on the FIRST frame; the effect below covers the cold start, where
  // storage still has to be read.
  const draftMessageId = draftMessageKey(client.base, sid);
  const previewSession = useMemo(() => ({ key: draftMessageId, sid, client }), [draftMessageId, sid, client]);
  // An archived session is read-only: the gateway takes no new turn in it.
  const [refusedDraft, setRefusedDraft] = useState<string | null>(null);
  const isArchived = refusedDraft === draftMessageId || (session !== null && sessionIsArchived(session));
  const [isUnarchiving, setUnarchiving] = useState(false);
  const [unarchiveError, setUnarchiveError] = useState<{ key: string; message: string } | null>(null);
  const archiveRevisionRef = useRef(0);
  // Dictated audio waiting for a transcript is filed under the SAME identity as
  // the draft message, because that is what it becomes: unsent words belonging
  // to this gateway's copy of this session.
  const voiceMailboxId = draftMessageId;
  // The composer footer carries `--safe-bottom` itself; see `useSafeBottomStyle`.
  const safeBottomStyle = useSafeBottomStyle();
  const composerRef = useRef<ComposerEditorElement>(null);
  // Staged files are part of the unsent message, not a side effect of the screen:
  // they are seeded from the stored draft message on the FIRST frame, exactly like
  // its text, so leaving and reopening a session does not eat the picture.
  const [attachments, setAttachmentsSnapshot] = useState<PendingAttachment[]>(() => [
    ...peekDraftMessage(draftMessageId).attachments,
  ]);
  const attachmentsRef = useRef(attachments);
  const imageCounterRef = useRef(peekDraftMessage(draftMessageId).imageCounter ?? 0);
  // This snapshot drives suggestions, not the native editor. Typing updates it
  // at transition priority so the screen cannot block the next keyboard event.
  const predictionTurn = useRef<string | null>(null);
  const suggestion = useMemo(() => subscriptions.promptSuggestion?.(sid), [subscriptions, sid]);
  const [prediction, setPrediction] = useState(() => suggestion?.text ?? '');
  const [prompt, setPromptSnapshot] = useState(() => peekDraftMessage(draftMessageId).text);
  // The editor shows the hypothesis, but only confirmed words belong in storage.
  const provisional = useRef<{ draft: string; shown: string; host: HTMLElement } | null>(null);
  const confirmedText = useCallback((value: string) => {
    const preview = provisional.current;
    return preview?.shown === value ? preview.draft : value;
  }, []);
  const dismissPrediction = useCallback(() => {
    predictionTurn.current = null;
    subscriptions.dismissPromptSuggestion?.(sid);
    setPrediction('');
  }, [subscriptions, sid]);
  const setPrompt = useCallback(
    (change: SetStateAction<string>) => {
      const textarea = composerRef.current;
      const current = confirmedText(textarea?.value ?? peekDraftMessage(draftMessageId).text);
      provisional.current?.host.remove();
      provisional.current = null;
      const next = typeof change === 'function' ? change(current) : change;
      // Application edits are immediate, even if the rendering snapshot is behind
      // (including an empty snapshot while sending a newly typed message).
      if (textarea && textarea.value !== next) textarea.value = next;
      // Programmatic rewrites land here too: dictation, slash handling, restores.
      // A lost token DETACHES its payload instead of destroying bytes the human
      // may not be able to pick again; `removeAttachment` and deleting the marker
      // itself stay the only deletions.
      const detached = detachLostReferences(next, attachmentsRef.current);
      if (detached !== attachmentsRef.current) {
        attachmentsRef.current = detached;
        setAttachmentsSnapshot(detached);
        if (!detached.some((attachment) => attachment.reference)) imageCounterRef.current = 0;
      }
      setPromptSnapshot(next);
    },
    [confirmedText, draftMessageId],
  );
  const [readyDraft, setReadyDraft] = useState<string>();
  const draftMessageReady = readyDraft === draftMessageId;
  // Input handlers need the current status even before the next render.
  const draftMessageReadyRef = useRef<string | null>(null);
  const [error, setError] = useState<string | null>(null);
  // The toasts of this session: the `vis.notice` notices and the result of an export.
  const notices = useNotices();
  const { push: pushNotice, clear: clearNotices } = notices;
  useEffect(() => {
    const stop = subscriptions.subscribeSession(sid, (event) => {
      const next = noticeOf(event);
      if (next) pushNotice(next);
    });
    return () => {
      stop();
      clearNotices();
    };
  }, [subscriptions, sid, pushNotice, clearNotices]);
  const sessionExport = useSessionExport(notices);
  const surfaceRef = useRef<HTMLElement>(null);
  // The session's provider/model pick. Seeded from the client's snapshot so the
  // header chip names the model on the FIRST frame instead of reading "model"
  // until the gateway answers, then written through by authoritative events and picks.
  const [modelPref, setModelPref] = useState<ModelPref | null>(() =>
    client.cachedSessionModel(sid),
  );
  // An initial GET may finish after a gateway model event. The revision makes that
  // older read observational only instead of letting it roll the session backward.
  const modelPrefRevisionRef = useRef(0);
  const commitModelPref = useCallback((pref: ModelPref | null) => {
    modelPrefRevisionRef.current += 1;
    setModelPref(pref);
  }, []);
  // The default route of THIS session, shown when it pins nothing: a project
  // `.vis/config.yml` overlay can set it. Same seed: resolving the gateway
  // default costs a `/v1/router` probe on a cold daemon.
  const [defaultPref, setDefaultPref] = useState<ModelPref | null>(() =>
    client.cachedDefaultModel(sid),
  );
  const [modelFleet, setModelFleet] = useState<RouterProvider[] | null>(() =>
    client.cachedRouter(),
  );
  const [routerOpen, setRouterOpen] = useState(false);
  const [routerAnchor, setRouterAnchor] = useState<HTMLElement | null>(null);
  const modelSelection = useRef<{ start: number; end: number } | null>(null);
  // A cached transcript is already the honest first frame. Reserve the veil for
  // a genuinely cold open while its first transcript page crosses the network.
  const [loading, setLoading] = useState(() => !fresh && openingTranscript === null);
  // Open on the hub's real state: a first frame that says "Reconnecting" over a live
  // socket flashes in the header on every switch.
  const [detailLabels, setDetailLabels] = useState<{ sid: string; agentName?: string; goal?: Session['goal'] } | null>(null);
  const sessionAgentName = (detailLabels?.sid === sid ? detailLabels.agentName : undefined) ?? session?.agent_name;
  const sessionGoal = detailLabels?.sid === sid && detailLabels.goal !== undefined ? detailLabels.goal : session?.goal;
  const [connected, setConnected] = useState(() => currentConnection(subscriptions, sid));
  // A turn that was already running when the screen opened is restored, not new.
  const [openedAt] = useState(() => Date.now());
  // The bubble this screen re-enters with, resolved ONCE at mount.
  const [runningTurnSeed] = useState(() => seedRunningTurn(client, sid));
  const [running, setRunning] = useState(runningTurnSeed?.status === 'running');
  const [runningTurn, setRunningTurn] = useState<RunningTurn | null>(runningTurnSeed ?? null);
  const [cancelledTurnSnapshots, setCancelledTurnSnapshots] = useState<
    ReadonlyMap<string, RunningTurn>
  >(() => cancelledTurnSeed(client, sid));
  // A finished turn painted from its bubble until its durable row lands. See
  // `retiredTurnAwaitingRow`. The ref lets `settle` hand it over without a stale read.
  const [settlingTurn, setSettlingTurn] = useState<RunningTurn | null>(null);
  const settlingTurnRef = useRef<RunningTurn | null>(null);
  const attachmentScope = useMemo(() => new Set([...turns.map((turn) => turn.turn_id), runningTurn?.id, settlingTurn?.id]),
    [turns, runningTurn?.id, settlingTurn?.id]);
  const [attachmentCache, setAttachmentCache] = useState<AttachmentRowCache>(() => ({
    scope: attachmentScope, recent: new Map(), metadata: new Map(),
  }));
  if (attachmentCache.scope !== attachmentScope) {
    setAttachmentCache({ ...attachmentCache, scope: attachmentScope,
      metadata: trimRecordingMetadata(attachmentCache.metadata, attachmentScope),
    });
  }
  const { recent: attachmentRows, metadata: recordingMetadata } = attachmentCache;
  const rememberAttachmentRows = useCallback((tid: string, rows: TranscriptAttachment[]) => {
    if (rows.length) setAttachmentCache((held) => rememberRows(held, tid, rows));
  }, []);
  const [queued, setQueued] = useState<QueuedTurn[]>(() => client.cachedQueuedTurns(sid) ?? []);
  // Queue reads can race newer live removals. Accept a row only when its last live
  // delta predates the read that returned it. Count changes, not milliseconds.
  const queueRevisionRef = useRef(0);
  const queueDeltasRef = useRef(new Map<string, QueueDelta>());
  const queueOrderRef = useRef<QueueOrderDelta | null>(null);
  // Preview a move without changing the order used to recover from a refusal.
  const [queueMove, setQueueMove] = useState<{ order: string[]; preview: boolean } | null>(null);
  // A queued send clears the composer at once, but the gateway names the row later. Its
  // stand-in keeps the tray in place meanwhile, so the transcript does not slide down and back.
  const [sendingQueued, setSendingQueued] = useState<QueuedTurn[]>([]);
  const sendingQueuedCountRef = useRef(0);
  const orderedQueue = queueMove?.preview ? reorderQueuedTurns(queued, queueMove.order) : queued;
  const visibleQueue = sendingQueued.length ? [...orderedQueue, ...sendingQueued] : orderedQueue;
  // A row the gateway shows, by a frame or a read, ends its stand-in for good: by id once
  // the reply named it, else the first unnamed stand-in with the same text.
  if (sendingQueued.length) {
    const left = endedStandIns(queued, sendingQueued);
    if (left !== sendingQueued) setSendingQueued(left);
  }
  const noteQueueDelta = useCallback(
    (tid: string, row: QueuedTurn | null) => {
      if (!tid) return;
      queueDeltasRef.current.set(tid, { at: ++queueRevisionRef.current, row });
      // The gateway's word on a turn replaces its stand-in: by id once the reply named it,
      // else the first unnamed one with the same text.
      setSendingQueued((current) => {
        if (!current.length) return current;
        const at = current.findIndex((item) => item.boundId === tid);
        const match = at >= 0 ? at : row ? current.findIndex((item) => !item.boundId && item.request === row.request) : -1;
        return match < 0 ? current : current.filter((_, index) => index !== match);
      });
      if (!row) client.forgetQueuedTurn(sid, tid);
    },
    [client, sid],
  );
  const noteQueueOrder = useCallback(
    (order: readonly string[]) => {
      queueOrderRef.current = { at: ++queueRevisionRef.current, order };
      client.noteQueuedTurnOrder(sid, order);
      setQueued((current) => reorderQueuedTurns(current, order));
    },
    [client, sid],
  );
  const acceptQueueBacklog = useCallback(
    (rows: QueuedTurn[], readStartedAt: number) => {
      const move = queueOrderRef.current;
      const merged = mergeQueueBacklog(rows, queueDeltasRef.current, readStartedAt, move);
      // The read has just rewritten the snapshot with the stale rows in it.
      for (const tid of merged.forget) client.forgetQueuedTurn(sid, tid);
      if (move && move.at >= readStartedAt) client.noteQueuedTurnOrder(sid, move.order);
      setQueued(merged.rows);
      return merged.rows;
    },
    [client, sid],
  );
  // A turn that the transcript or the bubble shows has left the queue. The frame that
  // says so, `turn.queued.drained`, is live-only, and the queue read after a wake can
  // fail or wait. The durable row is the proof that a wake and a cold start always hold.
  const [drained, setDrained] = useState<{ sid: string; ids: Set<string> }>();
  if (queued.length) {
    const ids = new Set(queued.filter((row) => turnHasStarted(row.turnId, turns, runningTurn?.id))
      .map((row) => row.turnId));
    if (ids.size) {
      setQueued(queued.filter((row) => !ids.has(row.turnId)));
      setDrained({ sid, ids });
    }
  }
  useLayoutEffect(() => {
    if (drained?.sid !== sid) return;
    for (const id of drained.ids) {
      queueDeltasRef.current.set(id, { at: ++queueRevisionRef.current, row: null });
      client.forgetQueuedTurn(sid, id);
    }
  }, [client, drained, sid]);
  const [queuePaused, setQueuePaused] = useState<QueuePausedInfo | null>(null);
  // In-flight snapshots must not undo a newer live pause or resume.
  const queuePausedRevisionRef = useRef(0);
  const [showJump, setShowJump] = useState(false);
  const [remainingMessages, setRemainingMessages] = useState(0);
  // The transcript row that TOOK OVER from the running-turn bubble this visit. It mounts
  // holding pixels the reader is already looking at, so it mounts WHOLE — see
  // `IterationTrace`'s `whole` in `ChatContent`.
  const [handedOverRowId, setHandedOverRowId] = useState('');
  const [visibleTurnCount, setVisibleTurnCount] = useState(INITIAL_VISIBLE_TURNS);
  // How much of that window is actually mounted right now. Ramps to
  // `visibleTurnCount` off the critical path; never shrinks the window itself,
  // so the history boundary stays stable while it fills.
  const [hydratedTurnCount, setHydratedTurnCount] = useState(FIRST_PAINT_TURNS);
  // BLO-170: the window counts back from the NEWEST turn, so admitting the finished
  // turn's durable row pushes the oldest mounted row out of it in the very commit
  // the new row arrives. The transcript loses that row's height for one frame, the
  // scroller clamps the reader into the shorter page, and the anchor cannot put
  // them back while the content is too short to hold their position — the jump at
  // the end of a turn. A row on screen stays on screen: widen the window by the row
  // that landed, in the SAME batch as the swap, so the short frame never exists.
  // The window keeps it for the rest of the visit, the way "load earlier" keeps
  // what it revealed; reopening the session starts from `INITIAL_VISIBLE_TURNS`.
  const widenWindowForHandover = useCallback(() => {
    setVisibleTurnCount((count) => count + 1);
    setHydratedTurnCount((count) => count + 1);
  }, []);
  // Opening a conversation reads every answer the gateway has already settled, even
  // when this device has not fetched the session detail or transcript yet. Later marks
  // name only answers actually visible here, including a terminal bubble awaiting its row.
  const markedOpenRef = useRef(false);
  const readTurns = useMemo(
    () => visibleAnsweredTurnCount(session, turns, runningTurn?.status, runningTurn?.requestKind),
    [session, turns, runningTurn],
  );
  // A screen in the background is not read: it is marked when it comes to the front.
  const isActive = useSessionActive();
  useEffect(() => {
    if (!isActive) return;
    if (!markedOpenRef.current) {
      markedOpenRef.current = true;
      void client.markSessionRead(sid);
    } else if (document.visibilityState !== 'hidden') {
      void client.markSessionRead(sid, readTurns);
    }
    // A mounted session may stay in the background through a suspend. Waking is a read.
    return onWake(() => void client.markSessionRead(sid, readTurns));
  }, [client, sid, readTurns, isActive]);
  // Turns that exist on the gateway BEFORE the window we hold. The transcript is
  // fetched newest-page-first (a long session is tens of megabytes whole), so
  // "earlier" can mean rows we have but hide, or rows we have not read yet.
  const [earlierRemaining, setEarlierRemaining] = useState(
    () => client.transcriptWindow(sid).offset,
  );
  const [artifactsOpen, setArtifactsOpen] = useState(false);
  const [promptAuditSid, setPromptAuditSid] = useState<string | null>(null);
  // The prompt audit is a developer tool: only a gateway built without a release tag serves it.
  const [devGateway, setDevGateway] = useState(false);
  useEffect(() => {
    const ctrl = new AbortController();
    client.health(ctrl.signal, 60_000)
      .then((health) => { if (!ctrl.signal.aborted) setDevGateway(health?.protocol?.dev === true); })
      .catch(() => {});
    return () => ctrl.abort();
  }, [client]);
  const [linkedAttachmentId, setLinkedAttachmentId] = useState<string | null>(null);
  const [artifactLookup, setArtifactLookup] = useState<{ name: string; fallback?: () => void } | null>(null);
  // Read the full index only for the gallery or an unresolved file link.
  const [indexedArtifacts, setIndexedArtifacts] = useState<SessionArtifact[]>([]);
  const artifactIndex = useRef<{ client: GatewayClient; sid: string; turns: number; rows: SessionArtifact[] } | null>(null);
  useEffect(() => {
    if (!artifactsOpen && !artifactLookup) {
      artifactIndex.current = null;
      return;
    }
    const control = new AbortController();
    const held = artifactIndex.current;
    const read = held?.client === client && held.sid === sid && held.turns === turns.length
      ? Promise.resolve(held.rows)
      : client.sessionArtifacts(sid, control.signal).then(artifactsFromIndex);
    void read.then((rows) => {
      if (control.signal.aborted) return;
      artifactIndex.current = { client, sid, turns: turns.length, rows };
      setIndexedArtifacts(rows);
      if (!artifactLookup) return;
      setArtifactLookup(null);
      const match = rows.find((row) => row.name === artifactLookup.name && row.attachmentId);
      if (match?.attachmentId) {
        setLinkedAttachmentId(match.attachmentId);
        setArtifactsOpen(true);
      } else {
        artifactLookup.fallback?.();
      }
    }).catch(() => {
      if (control.signal.aborted || !artifactLookup) return;
      setArtifactLookup(null);
      artifactLookup.fallback?.();
    });
    return () => control.abort();
  }, [artifactLookup, artifactsOpen, client, sid, turns.length]);
  // Everything this session PRODUCED, flattened out of the turns that made it,
  // then collapsed so a NAME is one artifact with a version history rather than
  // one row per file written. The transcript paints each artifact where it was
  // made, which is right and is also why "show me that chart again" is otherwise
  // a scroll hunt.
  const artifacts = useMemo(
    () =>
      collapseArtifactVersions(
        mergeArtifacts(collectArtifacts(turns, earlierRemaining), indexedArtifacts),
      ),
    [turns, earlierRemaining, indexedArtifacts],
  );
  const linkedArtifact = useMemo(
    () => (linkedAttachmentId ? findArtifactByAttachmentId(artifacts, linkedAttachmentId) : null),
    [artifacts, linkedAttachmentId],
  );
  const openLinkedArtifact = useCallback((attachmentId: string) => {
    setLinkedAttachmentId(attachmentId);
    setArtifactsOpen(true);
  }, []);
  // Keep the provider stable while the byte-free index fills in; a link reads
  // the latest name map when pressed rather than remounting the transcript.
  const artifactLinks = useMemo(
    () => ({
      byName: new Map<string, string>(),
      open: openLinkedArtifact,
      openByName: (name: string, fallback?: () => void) => setArtifactLookup({ name, fallback }),
    }),
    [openLinkedArtifact],
  );
  useLayoutEffect(() => {
    artifactLinks.byName.clear();
    for (const artifact of artifacts) {
      if (artifact.attachmentId) artifactLinks.byName.set(artifact.name, artifact.attachmentId);
    }
  }, [artifacts, artifactLinks]);
  const closeArtifacts = useCallback(() => {
    setArtifactsOpen(false);
    setLinkedAttachmentId(null);
  }, []);
  const [loadingEarlier, setLoadingEarlier] = useState(false);
  // A failed earlier page stops the scroll mark until the reader retries.
  const [earlierFailed, setEarlierFailed] = useState(false);
  // The session that a late earlier page must still belong to.
  const earlierSidRef = useRef(sid);
  const [catalog, setCatalog] = useState<{ sid: string; commands: SlashCommand[] } | null>(null);
  const slashCommands = catalog?.sid === sid ? catalog.commands : FALLBACK_SLASHES;
  const [slashIndex, setSlashIndex] = useState(0);
  const [slashDismissed, setSlashDismissed] = useState(false);
  // Earlier prompts for ↑/↓ recall, and the current recall position (#372).
  const recallHistory = useMemo(() => {
    const saveable = new Set(
      slashCommands
        .filter((command) => command.saveable)
        .map((command) => command.name.replace(/^\//, '').toLowerCase()),
    );
    const sources: PromptHistorySource[] = [...turns];
    if (runningTurn && !turns.some((turn) => turn.turn_id === runningTurn.id))
      sources.push({ turn_id: runningTurn.id, request: runningTurn.request, request_kind: runningTurn.requestKind });
    return promptHistory(sources, saveable);
  }, [slashCommands, turns, runningTurn]);
  const promptRecallRef = useRef<PromptRecall | null>(null);
  // The draft's attachments that the first ↑ put aside, given back with its text.
  const recallDraftRef = useRef<{ attachments: PendingAttachment[]; counter: number } | null>(null);
  const [caret, setCaret] = useState(0);
  const [fileSuggestions, setFileSuggestions] = useState<FileSuggestion[]>([]);
  const [fileIndex, setFileIndex] = useState(0);
  const [fileDismissed, setFileDismissed] = useState(false);
  // Capabilities are a per-GATEWAY fact (attachment limits, media types, whether
  // voice exists at all) that the composer is built out of. Starting from `null`
  // meant every re-entry painted a composer whose `+` and microphone only
  // appeared once the round-trip landed — the icons visibly popping in on a
  // screen that otherwise restored instantly. Seed from the last payload this
  // gateway answered: same paint-then-revalidate rule as session/transcript.
  const [capabilities, setCapabilities] = useState<GatewayCapabilities | null>(() =>
    client.cachedCapabilities(),
  );
  const intakeGenerationRef = useRef(0);
  useLayoutEffect(() => {
    intakeGenerationRef.current += 1;
    return () => {
      intakeGenerationRef.current += 1;
      for (const attachment of attachmentsRef.current) {
        client.discardDraftUpload(sid, attachment, true);
      }
    };
  }, [client, draftMessageId, isActive, sid]);
  const setAttachments = useCallback(
    (update: SetStateAction<PendingAttachment[]>, outgoing: PendingAttachment[] = []) => {
      const previous = attachmentsRef.current;
      const next = typeof update === 'function' ? update(previous) : update;
      // Send takes ownership of its uploads before the draft is cleared.
      const keep = new Set([...next, ...outgoing].map(attachmentUploadKey));
      for (const attachment of previous) {
        if (!keep.has(attachmentUploadKey(attachment))) client.discardDraftUpload(sid, attachment);
      }
      attachmentsRef.current = next;
      setAttachmentsSnapshot(next);
    },
    [client, sid],
  );
  const stageAttachments = useCallback(
    (incoming: PendingAttachment[], maximum: number) => {
      const editor = composerRef.current;
      const text = editor?.value ?? '';
      const staged = insertImageReferences(
        text,
        editor?.selectionStart ?? text.length,
        incoming.slice(0, maximum - attachmentsRef.current.length),
        imageCounterRef.current,
      );
      imageCounterRef.current = staged.counter;
      setAttachments([...attachmentsRef.current, ...staged.attachments]);
      setPrompt(staged.text);
      editor?.setSelectionRange(staged.caret, staged.caret);
      if (sid && isActive && !isArchived && staged.attachments.length && currentConnection(subscriptions, sid)) {
        for (const attachment of staged.attachments) {
          client.stageTurnAttachment(sid, attachment);
        }
      }
    },
    [client, isActive, isArchived, setAttachments, setPrompt, sid, subscriptions],
  );
  // Native hides two distinct acts behind one composer control, so the plus has
  // to ask which one: the OS gallery sheet never opens a shutter.
  const [pastes, setPastes] = useState<Map<number, ComposerPaste>>(
    () => new Map(peekDraftMessage(draftMessageId).pastes.map((paste) => [paste.id, paste])),
  );
  // A paste chip is a HANDLE on its payload, not a tombstone: tapping it opens the
  // content for editing. The selected domain object stays here; the editor owns its
  // unsaved textarea draft and reports content only when the user commits it.
  const [editingPaste, setEditingPaste] = useState<ComposerPaste | null>(null);
  // The paste editor is absolute inside this screen's positioned root, so it
  // inherits the app shell's keyboard pin without a second viewport listener or
  // a lagging fixed WebKit layer.
  const [notice, setComposerNotice] = useState<string | { settingId?: string; message: string; recording?: Blob } | null>(null);
  const composerNotice = typeof notice === 'string' ? notice : notice?.message;
  // A drag carrying files is over the composer: the box has to say so, or the
  // reader is guessing where to let go with a file already in hand.
  const [dropActive, setDropActive] = useState(false);
  // Seeded from the same cached capabilities as the composer above, so the mic
  // button is there on the first frame instead of arriving a round-trip late.
  const securePage = window.isSecureContext !== false;
  const [voiceEnabled, setVoiceEnabled] = useState(
    () => client.cachedCapabilities()?.features.voice.enabled ?? false,
  );
  const voiceSupported = securePage && voiceEnabled;
  // Dictation starts capture on press, so the first word is not lost. The click
  // that follows the release must not stop it again.
  const dictationPressRef = useRef<((tap: boolean) => void) | null>(null);
  const dictationPressedRef = useRef(false);
  const settleDictationPress = (tap: boolean) => {
    dictationPressRef.current?.(tap);
    dictationPressRef.current = null;
  };
  const [voiceModel, setVoiceModel] = useState<VoiceModelState | null>(
    () => client.cachedCapabilities()?.features.voice.model ?? null,
  );
  const [voicePhase, setVoicePhase] = useState<'idle' | 'recording' | 'transcribing'>('idle');
  const [dictationPreview, setVoicePreview] = useState('');
  const readingRef = useRef<{ pending?: Promise<void>; words?: string; bytes?: number } | null>(null);
  const voicePhaseRef = useRef(voicePhase);
  const jumpPagingRef = useRef<{ id: string; index: number; attempted: boolean } | null>(null);
  const outlineLandingRef = useRef<{ seat: () => void; expires: number } | null>(null);
  const scrollAnchorRef = useRef<ScrollAnchor | null>(null);
  const retryPendingVoiceRef = useRef<(() => Promise<void>) | null>(null);
  const [liveVoiceActive, setLiveVoiceActive] = useState(false);
  const [voiceToolbar, setVoiceToolbar] = useState<HTMLDivElement | null>(null);
  const [voiceControlsTarget, setVoiceControlsTarget] = useState<HTMLDivElement | null>(null);
  const [voiceStarting, setVoiceStarting] = useState(false);
  const voiceAcquisitionRef = useRef<{ cancelled: boolean } | null>(null);
  const voiceHandoffRef = useRef<object | null>(null);
  const voiceVisitRef = useRef(0);
  const voiceMountedRef = useRef(true);
  const [liveVoiceRequest, setLiveVoiceRequest] = useState({ sid, count: 0 });
  // The device voice outlives this screen: it shows here again on return.
  const deviceVoice = useLiveVoice();
  const isVoiceHere = isLiveVoiceOf(deviceVoice, client.base, sid);
  const isVoiceElsewhere = isLiveVoiceActive(deviceVoice) && !isVoiceHere;
  const isVoicePanelShown = (liveVoiceRequest.sid === sid && liveVoiceRequest.count > 0) || isVoiceHere;
  // Where the transcription IS, straight from the gateway job. Null means the
  // engine has not reported yet (the bytes are still leaving this phone).
  const [voiceProgress, setVoiceProgress] = useState<VoiceProgress | null>(null);
  const [voiceRequested, setVoiceRequested] = useState(false);
  const scrollRef = useRef<HTMLDivElement>(null);
  // A native glide owns its position until it reaches the exact turn geometry.
  const outlineGlidingRef = useRef(false);
  const transcriptRef = useRef<HTMLDivElement>(null);
  // One user activation, one post-commit reveal. Keeping this as state (rather than
  // calling scrollToEnd inside send) lets React mount the prompt or queue row before
  // the scroller measures its new end.
  const [submitScrollRequest, setSubmitScrollRequest] = useState(0);
  // While the browser owns that smooth movement, the ordinary follow correctors must
  // stand down: one eager `auto` write cancels CSSOM smooth scrolling outright.
  const submitScrollActiveRef = useRef(false);
  const recordingRef = useRef<(WavRecording & { socket?: DictationSocket }) | null>(null);
  // The outbox of the session that started the recording, not of the one on screen.
  const recordingMailboxRef = useRef('');
  // Leaving the screen used to cancel the recording: the words were lost and the mic went
  // quiet with no notice. A dev Fast Refresh did the same on every edit. Keep the audio in
  // its session's outbox. A screen that stays mounted transcribes it at once.
  const shelveRecording = useCallback((stayed: boolean) => {
    const recording = recordingRef.current;
    recordingRef.current = null;
    if (!recording) return;
    const shelved = shelveDictation(recording, recordingMailboxRef.current);
    trackDictationAudio(shelved.then(() => undefined));
    void shelved.then((saved) => {
      if (!stayed || !voiceMountedRef.current) return;
      voicePhaseRef.current = 'idle';
      setVoicePhase('idle');
      setVoicePreview('');
      if (!saved) return;
      setComposerNotice('Dictation stopped when the screen reloaded — transcribing what was said.');
      void retryPendingVoiceRef.current?.();
    });
  }, []);
  const pasteCounterRef = useRef(peekDraftMessage(draftMessageId).counter);
  const disclosureScrollFrameRef = useRef<number | null>(null);
  const scrollMetricsFrameRef = useRef<number | null>(null);
  // A rotation has one terminal scroll write: keep observers and stale scroll
  // events from competing with that write until it has landed.
  const rotationRestorePendingRef = useRef(false);
  // The SSE effect installs its current queue drain here. Rotation invokes it one
  // paint before restoring the captured scroll anchor, so the restore targets the
  // final streamed transcript rather than the pre-rotation body.
  const flushRunningTurnEventsBeforeRotationRestoreRef = useRef<(() => void) | null>(null);
  // Last measured height of the scroller itself, so a box that shrinks under a
  // parked reader can hand the lost pixels back (see the ResizeObserver below).
  const viewportHeightRef = useRef<number | null>(null);
  // The shell (window / visual viewport) height, so a scroller resize can be told
  // apart from a keyboard or rotation: same shell, different scroller = the
  // composer autosized.
  const shellHeightRef = useRef<number | null>(null);
  // Dictation that was already captured but not yet turned into text. A
  // backgrounded webview loses the network mid-request, and dropping the blob
  // there would throw away a finished sentence.
  const pendingVoiceRef = useRef<Blob | null>(null);
  const [voiceFailures, setVoiceFailures] = useState(0);
  // Scroll ownership is explicit: a pin is one correction, never a timed fight with
  // the browser's layout or the reader's finger.
  const followingRef = useRef(true);
  // A wake after a real absence owes the reader the newest turn, not the pixel
  // they left on. The wake pins immediately, but the catch-up transcript lands
  // one round trip later and grows the scroller under them — so the intent has
  // to survive until that data arrives.
  const resumePinRef = useRef(false);
  const showJumpRef = useRef(false);
  const remainingMessagesRef = useRef(0);
  const runningTurnRef = useRef<ScreenRunningTurn | null>(runningTurnSeed ?? null);
  const updateRunningTurn = useCallback((update: (turn: ScreenRunningTurn | null) => ScreenRunningTurn | null) => {
    const next = update(runningTurnRef.current);
    runningTurnRef.current = next;
    setRunningTurn(next);
  }, []);
  // The sid whose bubble the cache effect last wrote, so a session switch never
  // stores the outgoing bubble under the incoming id.
  const runningTurnSidRef = useRef(sid);
  // Turns that this screen settled from a terminal frame or a registry verdict. They
  // really ended, so a stale `live` session row must never reopen their bubbles.
  const endedTurnIdsRef = useRef(new Set<string>());
  // turn id -> what THIS device authored for a message it queued behind the running
  // turn. A user cancel drops the whole pre-cancel backlog server-side
  // (`drop-cancelled-backlog!`), so without a local copy the text, its pastes and its
  // images would simply be gone. Keyed by turn id, so rows queued from the TUI or
  // another device are absent here and stay THEIR editor's business.
  const authoredQueueRef = useRef<
    Map<
      string,
      {
        request: string;
        attachments: PendingAttachment[];
        pastes: Map<number, ComposerPaste>;
      }
    >
  >(new Map());
  const rememberQueued = (
    turnId: string | undefined,
    authored: {
      request: string;
      attachments: PendingAttachment[];
      pastes: Map<number, ComposerPaste>;
    },
  ) => {
    if (!turnId) return;
    const map = authoredQueueRef.current;
    map.set(turnId, authored);
    // Bounded like `sentAttachmentsRef`: a backlog this long is not coming back.
    while (map.size > 16) {
      const oldest = map.keys().next();
      if (oldest.done) break;
      map.delete(oldest.value);
    }
  };
  // Turn ids whose text has already been pulled back into the composer by a cancel.
  // A user cancel drops the pre-cancel backlog server-side and broadcasts one
  // `turn.queued.deleted` (reason `cancelled`) per row, while `cancel()` on THIS
  // device also restores its own tray straight away — this set is what stops the
  // same words landing in the box twice.
  const restoredQueueRef = useRef<Set<string>>(new Set());
  // Stop means stop, but the words the user already wrote are theirs. Every row a
  // cancel dropped comes back into the composer draft — whoever queued it, and
  // whichever channel pressed stop — appended after whatever is already typed and
  // never auto-sent. The draft is persisted per session, so leaving the screen (or
  // the app) does not lose it. Same contract the TUI honours in `:sync-queued-turn`
  // / `:restore-pending-to-input`.
  const restoreComposerImages = useCallback(
    (text: string, incoming: PendingAttachment[], prepend = false) => {
      const current = composerRef.current?.value ?? '';
      const restored = restoreImageReferences(
        current,
        attachmentsRef.current,
        text,
        incoming,
        imageCounterRef.current,
      );
      imageCounterRef.current = restored.counter;
      setPrompt(
        prepend
          ? [restored.text, current].filter(Boolean).join('\n\n')
          : [current.trimEnd(), restored.text].filter(Boolean).join('\n\n'),
      );
      setAttachments(restored.attachments);
    },
    [setPrompt, setAttachments],
  );

  // A recalled prompt comes back with the images it was sent with; leaving the
  // recall gives the draft its own attachments back.
  const recallAttachments = (recall: PromptRecall | null, text: string) => {
    const draft = recallDraftRef.current;
    if (!recall) {
      recallDraftRef.current = null;
      setAttachments(draft?.attachments ?? []);
      imageCounterRef.current = draft?.counter ?? 0;
      return;
    }
    const aside = draft?.attachments ?? [];
    const apply = (rows: TranscriptAttachment[]) => {
      const incoming = rows.filter(hasAttachmentBytes).map(pendingFromGateway);
      const restored = restoreImageReferences('', [], text, incoming, 0);
      imageCounterRef.current = restored.counter;
      setAttachments(restored.attachments, aside);
    };
    const turnId = recallHistory[recall.index]?.turnId;
    const cached = turnId ? client.cachedSentAttachments(sid, turnId) : undefined;
    const rows = cached?.length
      ? cached
      : (turnsRef.current.find((turn) => turn.turn_id === turnId)?.attachments ?? []);
    apply(rows);
    if (!turnId || !rows.length || rows.every(hasAttachmentBytes)) return;
    // The transcript holds descriptors only; the bytes come from the gateway.
    void client
      .fetchTurnAttachments(sid, turnId)
      .then((read) => {
        const still = promptRecallRef.current;
        if (still?.index !== recall.index || composerRef.current?.value !== text) return;
        apply(read);
      })
      .catch(() => undefined);
  };

  const restoreCancelledQueued = useCallback((
    turnId: string | undefined,
    request: string,
    images: PendingAttachment[] = [],
  ) => {
    if (!turnId) return;
    const done = restoredQueueRef.current;
    if (done.has(turnId)) return;
    done.add(turnId);
    while (done.size > 64) {
      const oldest = done.values().next();
      if (oldest.done) break;
      done.delete(oldest.value);
    }
    // What THIS device authored wins over the wire text: only the local copy still
    // has the pastes and the image bytes that never travel on the queue mirror.
    const authored = authoredQueueRef.current.get(turnId);
    authoredQueueRef.current.delete(turnId);
    const text = (authored?.request || request || '').trim();
    // Without the authored copy (the screen was opened again, or the stop came from
    // another channel) the client still holds the bytes it sent. Without them a
    // restored `[IMAGE #1]` is a marker with no picture behind it.
    const attachments =
      authored?.attachments ??
      (images.length
        ? images
        : (client.cachedSentAttachments(sid, turnId) ?? []).filter(hasAttachmentBytes).map(pendingFromGateway));
    if (text || attachments.length) {
      restoreComposerImages(text, attachments);
    }
    if (authored?.pastes.size) {
      setPastes((current) => {
        const next = new Map(current);
        for (const [id, paste] of authored.pastes) if (!next.has(id)) next.set(id, paste);
        return next;
      });
    }
  }, [client, sid, restoreComposerImages]);

  const [queueEdit, setQueueEdit] = useState<QueueEdit | null>(null);
  const editing = useRef(false);
  if (queueEdit && queueEdit.sid !== sid) setQueueEdit(null);
  useEffect(() => {
    editing.current = false;
  }, [sid]);
  const editQueued = async (item: QueuedTurn) => {
    if (editing.current || queueEdit) return;
    editing.current = true;
    const visit = intakeGenerationRef.current;
    const token = randomUuid();
    const tid = item.turnId;
    await client.editQueuedTurn(sid, tid, token, 'hold').then(async (held) => {
      if (visit !== intakeGenerationRef.current) {
        await client.editQueuedTurn(sid, tid, token, 'cancel');
        return;
      }
      setQueueEdit({ sid, item: held, token });
    }).finally(() => {
      if (visit === intakeGenerationRef.current) editing.current = false;
    });
  };
  const moveQueued = (item: QueuedTurn, position: number) => {
    if (queueMove) return;
    const visit = intakeGenerationRef.current;
    const previous = queueOrderRef.current;
    const order = queued.filter((row) => row.turnId !== item.turnId).map((row) => row.turnId);
    order.splice(position - 1, 0, item.turnId);
    setQueueMove({ order, preview: true });
    void client.moveQueuedTurn(sid, item.turnId, position)
      .then(() => {
        if (visit === intakeGenerationRef.current && queueOrderRef.current === previous) {
          noteQueueOrder(order);
        }
      })
      .catch((cause: unknown) => {
        if (visit === intakeGenerationRef.current) setError((cause as Error).message);
      })
      .finally(() => {
        if (visit === intakeGenerationRef.current) setQueueMove(null);
      });
  };
  // The bytes are kept on the CLIENT, not in this screen: leaving the session
  // unmounts `SessionScreen`, and a running turn whose images lived only in screen
  // state came back text-only until the persisted row landed on top.
  const rememberSent = (turnId: string | undefined, sent: GatewayAttachment[]) => {
    client.rememberSentAttachments(sid, turnId, sent);
  };
  // Do not retire an optimistic bubble while its submit request is still in flight;
  // an overlapping registry read describes the state before that submission.
  const submitsInFlightRef = useRef(0);
  const [hidePendingPrompt, setHidePendingPrompt] = useState(false);
  const turnsRef = useRef<TranscriptTurn[]>([]);
  const cancelRef = useRef<() => void>(() => undefined);
  // Reuse the keys and session when the same `/new-session` fails.
  // This prevents a second session or a duplicate message.
  const newSessionAttemptRef = useRef<{
    request: string;
    createKey: string;
    turnKey: string;
    sid?: string;
  } | null>(null);
  // A cold open stays covered until its first transcript page has been placed. A
  // cached re-entry still runs the same positioning pass, but paints immediately.
  const placeKey = JSON.stringify(['transcript', client.base, sid]);
  const [restoring, setReadingPlace] = useState<TranscriptPlace | null>(() => fresh ? null : readPlace(placeKey));
  const [jumpTarget, setJumpTarget] = useState<string | null>(() => restoring?.id ?? null);
  // A highlighted range needs its row even after the async reveal has finished.
  const [searchHit, setSearchHit] = useState<{ id: string; pending: boolean } | null>(null);
  const revealTarget = searchHit?.pending ? searchHit.id : null;
  const initialScrollPendingRef = useRef(!fresh);
  // Replaying the layout effect must not re-arm the opening pin for a reader
  // who has already scrolled away from the bottom.
  const placedVisitRef = useRef(`${sid}\u0000${String(fresh)}\u0000${draftMessageId}`);
  // Mirror the latest render values for async callbacks. Written in an effect so
  // render itself stays pure.
  useEffect(() => {
    turnsRef.current = turns;
  });


  // Keep the last painted bubble in memory until a new snapshot replaces it.
  useEffect(() => {
    if (runningTurnSidRef.current !== sid) return;
    client.rememberRunningTurn(sid, runningTurn);
  }, [client, sid, runningTurn]);

  // Clear transient state before painting the next visit.
  const [visitState, setVisitState] = useState({ draftMessageId, fresh });
  const changingVisit = visitState.draftMessageId !== draftMessageId || visitState.fresh !== fresh;
  if (changingVisit) {
    setVisitState({ draftMessageId, fresh });
    if (visitState.draftMessageId !== draftMessageId) setReadyDraft(undefined);
    setSendingQueued([]);
    setDrained(undefined);
    setError(null);
    setQueuePaused(null);
    setVoicePreview('');
    setVoicePhase('idle');
    setVoiceRequested(false);
    setVoiceFailures(0);
    setQueueMove(null);
    setComposerNotice(null);
    const savedPlace = fresh ? null : readPlace(placeKey);
    setJumpTarget(savedPlace?.id ?? null);
    setSearchHit(null);
    const cached = client.cachedTranscript(sid);
    const seed = seedRunningTurn(client, sid);
    const draft = peekDraftMessage(draftMessageId);
    setTurns(cached ?? []);
    setAttachmentCache((held) => ({ ...held, recent: new Map(), metadata: new Map() }));
    setTurnsFresh(false);
    setEarlierRemaining(client.transcriptWindow(sid).offset);
    setLoadingEarlier(false);
    setEarlierFailed(false);
    setRunningTurn(seed);
    setRunning(seed?.status === 'running');
    setCancelledTurnSnapshots(cancelledTurnSeed(client, sid));
    setSettlingTurn(null);
    setQueued(client.cachedQueuedTurns(sid) ?? []);
    setSession(client.cachedSession(sid));
    setAttachmentsSnapshot([...draft.attachments]);
    setPastes(new Map(draft.pastes.map((paste) => [paste.id, paste])));
    setEditingPaste(null);
    setLoading(!fresh && cached === null);
    setReadingPlace(savedPlace);
    setVisibleTurnCount(INITIAL_VISIBLE_TURNS);
    setHydratedTurnCount(FIRST_PAINT_TURNS);
    setShowJump(false);
    setRemainingMessages(0);
    setHandedOverRowId('');
    setRouterOpen(false);
    setModelPref(client.cachedSessionModel(sid));
    setDefaultPref(client.cachedDefaultModel(sid));
    if (visitState.draftMessageId !== draftMessageId) {
      setPromptSnapshot(draft.text);
      setPrediction(suggestion?.text ?? '');
    }
  }

  // Switching session identity resets this screen's whole view state. React's
  // alternative is remounting via `key`, which would also tear down the live SSE
  // subscription mid-stream, so the reset stays explicit here.
  useLayoutEffect(() => {
    const visit = `${sid}\u0000${String(fresh)}\u0000${draftMessageId}`;
    const isNewVisit = placedVisitRef.current !== visit;
    placedVisitRef.current = visit;
    // A gesture belongs to the scroller it moved, never the session replacing it.
    releaseReaderScroll();
    // An artifact overlay only hands itself over to the row that replaces it as a
    // turn settles. Changing session is not that: nothing here may re-open.
    dropOverlayHandovers();
    voiceVisitRef.current++;
    if (voiceAcquisitionRef.current) voiceAcquisitionRef.current.cancelled = true;
    voiceHandoffRef.current = null;
    shelveRecording(false);
    pendingVoiceRef.current = null;
    earlierSidRef.current = sid;
    // Re-entering a session that is STILL streaming keeps its bubble: dropping it
    // here is what made the reader land on the previous turn's ending and wait for
    // a snapshot before the in-flight answer came back.
    const seed = seedRunningTurn(client, sid);
    settlingTurnRef.current = null;
    queueDeltasRef.current.clear();
    queueOrderRef.current = null;
    runningTurnRef.current = seed ?? null;
    endedTurnIdsRef.current = new Set(seed?.terminalConfirmed && seed.id ? [seed.id] : []);
    runningTurnSidRef.current = sid;
    const draft = peekDraftMessage(draftMessageId);
    attachmentsRef.current = [...draft.attachments];
    pasteCounterRef.current = draft.counter;
    imageCounterRef.current = draft.imageCounter ?? 0;
    readingRef.current = null;
    speechOutput.stop();
    modelPrefRevisionRef.current += 1;
    // A replay of this effect must not re-arm the opening pin after placement.
    if (isNewVisit) {
      outlineLandingRef.current = null;
      scrollAnchorRef.current = null;
      if (ballastRef.current) ballastRef.current.style.height = '';
      followingRef.current = true;
      initialScrollPendingRef.current = !fresh;
      showJumpRef.current = false;
      remainingMessagesRef.current = 0;
    }
  }, [sid, fresh, draftMessageId, client, shelveRecording]);

  // A session the person just made opens ready to type in. Only where a keyboard
  // is already on screen: on a phone, the focus raises the virtual keyboard. The
  // Android and iOS apps never focus: a mouse or a trackpad can make them report a
  // fine pointer.
  useEffect(() => {
    if (!fresh || shellHost() === 'native' || window.matchMedia?.('(pointer: coarse)').matches) return;
    composerRef.current?.focus({ preventScroll: true });
  }, [sid, fresh]);

  // Reasoning effort is the other per-turn dial you change mid-session, so it
  // rides the composer footer right next to the model chip — it is the ONLY
  // control for it (the model picker deliberately has none). The gateway keeps
  // it out of `/v1/settings` (`:settings? false`) because each channel owns its
  // own control.
  // A cycle belongs to this visit, even if another machine uses the same session id.
  const settingsTarget = useMemo(() => ({ scope: 'session' as const, target_id: sid }), [client, sid]);
  const activeSettingsTarget = useRef<typeof settingsTarget | null>(null);
  const [pendingCycles, setPendingCycles] = useState<Partial<Record<CycleControl, {
    target: typeof settingsTarget;
    value: string | undefined;
  }>>>({});
  const verbosityCycle = pendingCycles.verbosity?.target === settingsTarget ? pendingCycles.verbosity : undefined;
  const speedCycle = pendingCycles.codex_fast_mode?.target === settingsTarget ? pendingCycles.codex_fast_mode : undefined;
  const [settingsOpen, setSettingsOpen] = useState(false);
  const creation = useMemo(() => fresh ? client.cachedCreationControls(sid) : null, [client, fresh, sid]);
  const [reasoning, setReasoning] = useState<Toggle | null>(() =>
    creation?.settings.reasoning_level ?? client.cachedSetting('reasoning_level', settingsTarget),
  );
  const [pendingReasoning, setPendingReasoning] = useState<{ target: typeof settingsTarget; level: string | null }>();
  const reasoningBusy = pendingReasoning?.target === settingsTarget;
  const pendingLevel = reasoningBusy ? pendingReasoning.level : null;
  // With simplified thinking modes off, the chip lists the model's exact levels and
  // saves the pick in `reasoning_effort`.
  const [reasoningEffort, setReasoningEffort] = useState<Toggle | null>(() =>
    creation?.settings.reasoning_effort ?? client.cachedSetting('reasoning_effort', settingsTarget),
  );
  // Only the gateway sets simplified thinking modes, so a session reads the global row.
  const [simplifiedThinking, setSimplifiedThinking] = useState<Toggle | null>(() =>
    creation?.settings.simplified_thinking_modes ?? client.cachedSetting('simplified_thinking_modes'),
  );
  const [verbosity, setVerbosity] = useState<Toggle | null>(() =>
    creation?.settings.verbosity ?? client.cachedSetting('verbosity', settingsTarget),
  );
  const [codexSpeed, setCodexSpeed] = useState<Toggle | null>(() =>
    creation?.settings.codex_fast_mode ?? client.cachedSetting('codex_fast_mode', settingsTarget),
  );
  const [thinkingSummary, setThinkingSummary] = useState<Toggle | null>(() =>
    creation?.settings.thinking_summary ?? client.cachedSetting('thinking_summary', settingsTarget),
  );
  // Switch writes in flight, by setting id. The screen applies their answers itself, so
  // their change notice does not read every control again.
  const ownSwitchWrites = useRef(new Map<string, number>());
  // The latest tap of each switch. Only its answer replaces what the switch shows.
  const switchTaps = useRef(new Map<string, number>());

  // The mount read goes over HTTP, so the first connect after open repeats it for
  // nothing. Count only a connect after a drop, or after a failed control read.
  const controlsFailedRef = useRef(false);
  const controlsConnectRef = useRef({ previous: connected, seen: connected });
  const reconnectControls = useRef<() => void>(() => undefined);

  useEffect(() => {
    ownSwitchWrites.current = new Map();
    switchTaps.current.clear();
  }, [settingsTarget]);

  // A failed read is not a model capability. Retry the control data on reconnect,
  // wake and session/picker changes, without clearing the last successful values.
  useEffect(() => {
    activeSettingsTarget.current = settingsTarget;
    let controller: AbortController | undefined;
    // A complete creation snapshot needs no settings read until the first refresh.
    const seeded = creation && [...RESPONSE_CONTROL_SETTINGS].every((id) => creation.settings[id]?.id === id);
    // The open read already names the default, so the mount refresh skips that read.
    const refresh = (readDefault = true) => {
      controller?.abort();
      controller = new AbortController();
      const { signal } = controller;
      controlsFailedRef.current = false;
      const fail = () => {
        if (!signal.aborted) controlsFailedRef.current = true;
      };
      if (readDefault || !seeded) {
        void client.settingsItems(SCOPED_RESPONSE_CONTROL_SETTINGS, GLOBAL_RESPONSE_CONTROL_SETTINGS, settingsTarget, signal)
          .then((rows) => {
            if (signal.aborted) return;
            for (const [id, receive] of [
              ['reasoning_level', setReasoning],
              ['verbosity', setVerbosity],
              ['thinking_summary', setThinkingSummary],
              ['codex_fast_mode', setCodexSpeed],
              ['reasoning_effort', setReasoningEffort],
              ['simplified_thinking_modes', setSimplifiedThinking],
            ] as const) {
              const toggle = rows[id];
              if (toggle) receive(toggle);
            }
          }).catch(fail);
      }
      void client.router(signal).then((fleet) => {
        if (signal.aborted) return;
        setModelFleet(fleet);
        if (!readDefault) return;
        // The router read refreshes limits, and the gateway routes an unpinned session
        // past a model that ran out. Read the session's route again so the chip names it.
        void client.defaultModel(signal, settingsTarget.target_id).then((pref) => {
          if (!signal.aborted && pref?.model) setDefaultPref(pref);
        }).catch(() => undefined);
      }).catch(fail);
    };
    let lastWake = -Infinity;
    reconnectControls.current = () => {
      if (controlsFailedRef.current || Date.now() - lastWake > 1_000) refresh();
    };
    refresh(false);
    const stopWake = onWake(() => {
      lastWake = Date.now();
      refresh();
    });
    // Settings can change a response control while this session is open, for example
    // when it turns off simplified thinking modes. Read the controls again at once.
    const stopSettings = onSettingChange(client.base, (updated) => {
      if (RESPONSE_CONTROL_SETTINGS.has(updated.id) && !ownSwitchWrites.current.get(updated.id))
        refresh();
    });
    return () => {
      activeSettingsTarget.current = null;
      stopWake();
      stopSettings();
      controller?.abort();
      reconnectControls.current = () => undefined;
    };
  }, [client, settingsTarget, creation]);

  useEffect(() => {
    const state = controlsConnectRef.current;
    const isRecovery = connected && !state.previous && (state.seen || controlsFailedRef.current);
    controlsConnectRef.current = { previous: connected, seen: state.seen || connected };
    if (isRecovery) reconnectControls.current();
  }, [connected]);

  function clearSettingNotice(id: string) {
    setComposerNotice((current) => typeof current === 'object' && current?.settingId === id ? null : current);
  }

  // Optimistic: the switch shows the new state at once. The write names the exact value,
  // so a repeated tap ends in the state that the switch shows.
  async function flipSwitch(
    setting: Toggle,
    shown: boolean,
    receive: (toggle: Toggle) => void,
  ) {
    const { id } = setting;
    const tap = (switchTaps.current.get(id) ?? 0) + 1;
    switchTaps.current.set(id, tap);
    receive({ ...setting, enabled: !shown });
    const writes = ownSwitchWrites.current;
    writes.set(id, (writes.get(id) ?? 0) + 1);
    const isCurrentTap = () => activeSettingsTarget.current === settingsTarget && switchTaps.current.get(id) === tap;
    try {
      const saved = await client.setSetting(id, 'value', !shown, settingsTarget);
      if (isCurrentTap()) {
        receive(saved);
        clearSettingNotice(id);
      }
    } catch (e) {
      if (isCurrentTap()) {
        receive(setting);
        setComposerNotice({ settingId: id, message: (e as Error).message });
      }
    }
    const left = (writes.get(id) ?? 1) - 1;
    if (left > 0) writes.set(id, left);
    else writes.delete(id);
  }

  // With simplified thinking modes off, one tap opens the list and one row picks the
  // level. A list beats a cycle once a model offers its exact levels: the chip lists
  // the model's own rungs through `reasoning_effort`, not quick, balanced and deep.
  async function chooseReasoning(setting: Toggle, value: string) {
    if (reasoningBusy) return;
    // Optimistic: the chip shows the pick at once, and the gateway's answer below
    // replaces it — a disagreement re-keys the word and plays the swap again.
    setPendingReasoning({ target: settingsTarget, level: value });
    await client.setSetting(setting.id, 'value', value, settingsTarget).then((saved) => {
      if (activeSettingsTarget.current !== settingsTarget) return;
      if (setting.id === 'reasoning_effort') setReasoningEffort(saved);
      else setReasoning(saved);
      clearSettingNotice(setting.id);
    }).catch((e: unknown) => {
      if (activeSettingsTarget.current !== settingsTarget) return;
      setComposerNotice({ settingId: setting.id, message: (e as Error).message });
    }).finally(() => {
      if (activeSettingsTarget.current !== settingsTarget) return;
      setPendingReasoning(undefined);
    });
  }

  // Simplified thinking modes have three levels, so a tap steps to the next one.
  async function cycleReasoning(setting: Toggle, choices: readonly string[], current: string) {
    if (reasoningBusy) return;
    // Optimistic like `chooseReasoning`: the gateway's answer replaces the guess.
    const at = choices.indexOf(current);
    setPendingReasoning({ target: settingsTarget, level: choices[(at + 1) % choices.length] ?? null });
    await client.setSetting(setting.id, 'cycle', undefined, settingsTarget).then((saved) => {
      if (activeSettingsTarget.current !== settingsTarget) return;
      setReasoning(saved);
      clearSettingNotice(setting.id);
    }).catch((e: unknown) => {
      if (activeSettingsTarget.current !== settingsTarget) return;
      setComposerNotice({ settingId: setting.id, message: (e as Error).message });
    }).finally(() => {
      if (activeSettingsTarget.current !== settingsTarget) return;
      setPendingReasoning(undefined);
    });
  }

  async function cycleResponseControl(
    id: CycleControl,
    setting: Toggle,
    receive: (toggle: Toggle) => void,
  ) {
    if (pendingCycles[id]?.target === settingsTarget) return;
    const choices = setting.choices ?? [];
    const at = typeof setting.value === 'string' ? choices.indexOf(setting.value) : -1;
    const value = choices.length ? choices[(at + 1) % choices.length] : undefined;
    // Only the chip previews the change. The gateway still cycles its own saved value.
    setPendingCycles((current) => ({ ...current, [id]: { target: settingsTarget, value } }));
    await client.setSetting(setting.id, 'cycle', undefined, settingsTarget).then((saved) => {
      if (activeSettingsTarget.current === settingsTarget) {
        receive(saved);
        clearSettingNotice(setting.id);
      }
    }).catch((e: unknown) => {
      if (activeSettingsTarget.current === settingsTarget) {
        setComposerNotice({ settingId: setting.id, message: (e as Error).message });
      }
    }).finally(() => {
      setPendingCycles((current) => current[id]?.target === settingsTarget
        ? { ...current, [id]: undefined }
        : current);
    });
  }

  // The picker's foot names the exact value, so a tap ends in the value it shows.
  async function chooseResponseValue(setting: Toggle, value: string, receive: (toggle: Toggle) => void) {
    try {
      const saved = await client.setSetting(setting.id, 'value', value, settingsTarget);
      if (activeSettingsTarget.current === settingsTarget) {
        receive(saved);
        clearSettingNotice(setting.id);
      }
    } catch (e) {
      if (activeSettingsTarget.current === settingsTarget) {
        setComposerNotice({ settingId: setting.id, message: (e as Error).message });
      }
    }
  }

  const activeProvider = modelPref?.provider ?? defaultPref?.provider;
  const codexSpeedAvailable = activeProvider === 'openai-codex' ? codexSpeed : null;
  const selectedModel = modelPref?.model ?? defaultPref?.model;
  // Match the TUI resolver: session provider/model, then the provider's default.
  // Capabilities belong to the model's wire, never to a provider name.
  const modelProvider =
    modelFleet?.find((row) => row.id === activeProvider) ??
    modelFleet?.find((row) => row.is_default) ??
    modelFleet?.[0];
  const modelInfo =
    modelProvider?.model_details?.find((model) => model.name === selectedModel) ??
    (creation?.provider === activeProvider && creation?.detail?.name === selectedModel ? creation?.detail : null) ??
    modelProvider?.model_details?.find((model) => model.name === modelProvider.default_model) ??
    modelProvider?.model_details?.[0];
  // What the chip lists and SAYS: the optimistic pick while the write is in flight,
  // the gateway's own value the rest of the time. Never empty — that is the whole
  // point of the swap.
  const reasoningPick = reasoningChoices(modelInfo, reasoning, reasoningEffort, simplifiedThinking);
  const reasoningLevel = pendingLevel ?? reasoningPick?.current ?? 'default';
  const verbosityAvailable = modelInfo?.verbosity_style != null ? verbosity : null;
  // Only Claude adaptive thinking can show or omit its summary; Z.ai GLM cannot.
  const thinkingSummaryAvailable = modelInfo?.thinking_display_style != null && thinkingSummary;

  // Keep the existing offer behavior, but measure the number of message bubbles
  // below the viewport whenever scroll, growth, or layout changes its geometry.
  const jumpCountTimerRef = useRef<number | null>(null);
  const countRemaining = useCallback(() => {
    jumpCountTimerRef.current = null;
    const viewport = scrollRef.current;
    const remaining =
      viewport && showJumpRef.current ? messagesBelow(viewport, transcriptRef.current) : 0;
    if (remainingMessagesRef.current === remaining) return;
    remainingMessagesRef.current = remaining;
    setRemainingMessages(remaining);
  }, []);
  useEffect(
    () => () => {
      if (jumpCountTimerRef.current !== null) window.clearTimeout(jumpCountTimerRef.current);
    },
    [],
  );
  // The offer is one comparison and follows each frame. The count is not: the button
  // gets it when it appears, and then once in each `JUMP_COUNT_INTERVAL_MS`.
  const syncJump = useCallback(() => {
    const viewport = scrollRef.current;
    const offer = shouldOfferLatest(viewport, followingRef.current);
    const appeared = offer && !showJumpRef.current;
    if (showJumpRef.current !== offer) {
      showJumpRef.current = offer;
      setShowJump(offer);
    }
    if (!offer || appeared) {
      if (jumpCountTimerRef.current !== null) window.clearTimeout(jumpCountTimerRef.current);
      countRemaining();
    } else if (jumpCountTimerRef.current === null) {
      jumpCountTimerRef.current = window.setTimeout(countRemaining, JUMP_COUNT_INTERVAL_MS);
    }
  }, [countRemaining]);

  // Where the corrector last left `scrollTop`. Every correction below records it,
  // because a scroll event that finds the scroller on this pixel is the echo of
  // that correction and carries no reader intent at all.
  const correctedTopRef = useRef(-1);
  // Where `handleScroll` last SAW the scroller. A scroll event that finds it on
  // this pixel reports growth underneath a position this screen already owns.
  const seenTopRef = useRef(-1);
  // ...and where its END was then — the largest `scrollTop` the box could hold.
  // Content that LEAVES (a card collapsed, a running-turn bubble replaced by its shorter
  // row) and a viewport that GROWS (the keyboard going back down) both lower that
  // limit, and the browser clamps the reader to it: an upward move nobody made.
  const seenBottomRef = useRef(-1);
  // The end the reader is REACHING FOR. Re-aimed on every scroll event that
  // finds them more than a screen away, and FROZEN once they are inside that
  // last screen: from there on, a running turn's growth is not distance they chose
  // to keep, and measuring it as such is what stopped a streaming session from
  // ever following its own newest turn again. Read by `arrivedAtEnd`.
  const aimedEndRef = useRef(0);
  // ...and the LOWEST that end passed through since that measurement. Both observers
  // below run before paint and see ends `handleScroll`'s batched read never does: a
  // handover drops the bubble and mounts its row in stages, so the transcript DIPS
  // and grows back between two scroll events while the browser clamps the reader on
  // the way through. Credited against the end as it stands by then, that clamp read
  // as a retreat, dropped the follow, and the anchor put the reader back onto the
  // turn ABOVE the one that had just finished (BLO-170).
  const lowestEndRef = useRef(-1);
  const markLowestEnd = useCallback((box: HTMLElement | null) => {
    if (!box) return;
    const end = bottomOf(box);
    if (lowestEndRef.current < 0 || end < lowestEndRef.current) lowestEndRef.current = end;
  }, []);
  // ...and whether ANYTHING under the scroller changed since that measurement. The
  // browser clamps `scrollTop` only while the layout moves, and a commit can shrink
  // the transcript for one forced layout and grow it back in the same task: that dip
  // reaches no observer, only the clamp it left behind does. A transcript at rest
  // cannot move the reader, so whatever moves it then was the reader's doing.
  const layoutChangedRef = useRef(false);

  // A smooth move glides only its last screen (lib/scroll-glide). Returns the function
  // that stops listening for the end of that glide.
  const scrollToEnd = useCallback(
    (behavior: ScrollBehavior = 'auto', onEnd?: () => void): (() => void) => {
      const viewport = scrollRef.current;
      if (!viewport) return () => {};
      followingRef.current = true;
      let stop = () => {};
      if (behavior === 'smooth') stop = glideTo(viewport, () => viewport.scrollHeight, onEnd);
      else viewport.scrollTo({ top: viewport.scrollHeight, behavior });
      correctedTopRef.current = viewport.scrollTop;
      syncJump();
      return stop;
    },
    [syncJump],
  );

  // A trace can grow in a child commit before the resize observer runs.
  const followTraceGrowth = useCallback(() => {
    const viewport = scrollRef.current;
    if (!viewport || submitScrollActiveRef.current || outlineGlidingRef.current ||
        isViewportRotating() || rotationRestorePendingRef.current) return;
    if (!followingRef.current) {
      // The next animation frame can run before ResizeObserver. Account for
      // the new steps in this commit, preserving any motion from the reader.
      const before = viewport.scrollTop;
      applyScrollAnchorGrowth(viewport, scrollAnchorRef.current, ballastRef.current);
      if (viewport.scrollTop !== before) correctedTopRef.current = viewport.scrollTop;
    } else if (!readerOwnsScroll() && followEnd(viewport)) correctedTopRef.current = viewport.scrollTop;
  }, []);

  // A reader who is following when a turn ENDS has to be carried across the whole
  // handover. The content observer is the only thing that re-pins them, and it stands
  // down for the reader's gesture grace — so a nudge of the wheel while the bubble is
  // swapped for its persisted row vetoes exactly the frames that row's pixels land in,
  // and nothing re-measures once the grace expires. Measured on a long session: the
  // swap grew the transcript by 388 px, the pin never moved, and the reader was left
  // looking at the answer of the PREVIOUS turn (BLO-170).
  // So hold the follow for the length of the swap: re-pin every frame no hand is on
  // the scroller, keep watching while one is, and stop once the transcript's own
  // height has held still with no gesture left to wait out.
  const handoverFollowFrameRef = useRef<number | null>(null);
  const followThroughHandover = useCallback(() => {
    if (handoverFollowFrameRef.current !== null || !followingRef.current) return;
    const settled = heightSettler();
    const startedAt = Date.now();
    const step = () => {
      handoverFollowFrameRef.current = null;
      const viewport = scrollRef.current;
      // Only the reader ends this: `handleScroll` clears the follow for a real
      // retreat, and a follow they never dropped outlives the swap.
      if (!viewport || !followingRef.current) return;
      const quiet = settled(viewport.scrollHeight);
      const readerOwns = readerOwnsScroll();
      if (!readerOwns && !submitScrollActiveRef.current && !isViewportRotating()) {
        followEnd(viewport);
        correctedTopRef.current = viewport.scrollTop;
        syncJump();
      }
      // A height that holds still is settled only once nobody is touching it: the
      // pixels that landed under a gesture still have to be billed after it.
      if ((quiet && !readerOwns) || Date.now() - startedAt > HANDOVER_FOLLOW_MAX_MS) return;
      handoverFollowFrameRef.current = window.requestAnimationFrame(step);
    };
    handoverFollowFrameRef.current = window.requestAnimationFrame(step);
  }, [syncJump]);

  // Sending is a transition into the newly authored turn, not a correction. The old
  // eager pin ran before React mounted that turn, did no useful movement, and the
  // content observer then snapped to the new end. Start one smooth movement from the
  // committed DOM instead; reduced-motion readers still land there immediately.
  useLayoutEffect(() => {
    if (!submitScrollRequest) return;
    const viewport = scrollRef.current;
    if (!viewport) return;
    const reduceMotion =
      typeof window.matchMedia === 'function' &&
      window.matchMedia('(prefers-reduced-motion: reduce)').matches;
    if (reduceMotion) {
      submitScrollActiveRef.current = false;
      scrollToEnd('auto');
      return;
    }

    const start = viewport.scrollTop;
    const end = Math.max(0, viewport.scrollHeight - viewport.clientHeight);
    submitScrollActiveRef.current = Math.abs(start - end) >= 1;
    const finish = () => {
      submitScrollActiveRef.current = false;
      if (followingRef.current && !readerOwnsScroll()) {
        followEnd(viewport);
        correctedTopRef.current = viewport.scrollTop;
        syncJump();
      }
    };
    const stop = scrollToEnd('smooth', finish);
    return () => {
      stop();
      submitScrollActiveRef.current = false;
    };
  }, [scrollToEnd, submitScrollRequest, syncJump]);

  // Without a saved place, follow the newest turn through hydration.
  const pinToEnd = useCallback(() => {
    scrollToEnd('auto');
  }, [scrollToEnd]);

  // A jump clamped at the end follows layout changes, not the next reader gesture.
  const jumpToEndRef = useRef(false);
  const releasePin = useCallback(() => {
    jumpToEndRef.current = false;
    outlineLandingRef.current = null;
  }, []);

  // Rotation reflows the whole transcript: every wrapped line changes width, so
  // the pixel `scrollTop` you were reading at stops pointing at the same turn
  // and the reader lands somewhere else entirely. The browser's own scroll
  // anchoring cannot rescue it — this scroller runs `[overflow-anchor:none]` so
  // that loading earlier turns stays stable — so anchor it ourselves: remember
  // the turn at the top edge before the flip and put it back after, or simply
  // stay pinned to the bottom when that is where the reader was.
  // The frame in which `handleScroll` read the anchor. The observer below asks for the
  // same reading in the same frame, and the transcript is deep: one reading is enough.
  const anchorFrameRef = useRef(-1);
  // Empty room above the transcript. It takes the height of turns that land above the
  // reader, so they can mount in a flick: see `ScrollBallast`.
  const ballastRef = useRef<HTMLDivElement>(null);
  // The turns above the oldest mounted turn, and the mounted turns: the ballast's measure.
  const earlierTurnsRef = useRef(0);
  const mountedTurnsRef = useRef(0);

  const captureScrollAnchor = useCallback(() => {
    const viewport = scrollRef.current;
    const transcript = transcriptRef.current;
    if (!viewport || !transcript) return;
    // A scroller sitting exactly where the corrector left it means nothing the
    // reader did moved it: every scroll event since was the echo of a
    // correction, and re-reading the fold there re-anchors onto history that
    // landed above the reader in the same frame — React commits the next chunk
    // from a task, before the frame this would run in, so that push is never
    // billed. Measured, it leaked 14 477 px of a 33 425 px "↑ Load earlier".
    // An anchor whose element was UNMOUNTED still holds the pixel the reader
    // chose, and the corrector above stands on that pixel while the replacement
    // row mounts: re-reading the fold there is how the reader's line was lost at
    // the end of a turn (BLO-170). Connected or not, a scroller sitting where the
    // corrector left it has not been touched by the reader.
    if (scrollAnchorRef.current && isCorrectionEcho(viewport, correctedTopRef.current)) return;
    // A gesture moves the scroller between two readings, and history that a commit
    // landed above the reader in between is in the next reading already. Bill that
    // growth from the held anchor first, or no corrector ever sees it.
    // Momentum is the reader's motion too, long after the gesture grace.
    if (!followingRef.current && (readerOwnsScroll() || scrollInMotion()))
      applyScrollAnchorGrowth(viewport, scrollAnchorRef.current, ballastRef.current);
    // Following the running turn needs no anchor: the bottom IS the anchor.
    scrollAnchorRef.current = followingRef.current ? null : scrollAnchorFor(viewport, transcript);
  }, []);

  const restoreScrollAnchor = useCallback(() => {
    const viewport = scrollRef.current;
    if (!viewport) return;
    if (applyScrollAnchor(viewport, scrollAnchorRef.current, ballastRef.current)) return;
    if (followingRef.current) scrollToEnd('auto');
  }, [scrollToEnd]);

  // Sizes the ballast for the earlier turns that are left, and removes it after the
  // last one. It writes the scroll position, so it runs only when the transcript rests
  // or when the reader gets to room that no turn will fill.
  const settleBallast = useCallback(() => {
    const viewport = scrollRef.current;
    const transcript = transcriptRef.current;
    const ballast = ballastRef.current;
    if (!viewport || !transcript || !ballast) return;
    const held = ballastHeight(ballast);
    const room = ballastRoomFor(transcript, mountedTurnsRef.current, earlierTurnsRef.current);
    const seesContent = held <= 0 || viewport.scrollTop + viewport.clientHeight > held;
    // The estimate changes with each turn that mounts. Do not follow it step by step.
    if (seesContent && (room > 0 ? held >= room / 2 && held <= room * 2 : held === 0)) return;
    resizeBallast(viewport, ballast, room);
    correctedTopRef.current = -1;
    captureScrollAnchor();
    correctedTopRef.current = viewport.scrollTop;
    syncJump();
  }, [captureScrollAnchor, syncJump]);

  // THE one owner of "the reader keeps their line". Rows land above the fold from
  // three directions — history prepends, the backfill that refills the render
  // window, and traces ramping their segments — and each corrector that
  // compensated its own growth billed the same frame again: measured, a
  // 39 730 px "↑ Load earlier" walked the scroller 59 910 px. A content-box
  // observer sees every one of those mutations in the frame it lands, before
  // paint, and re-seating an anchored child is idempotent — whoever ran first
  // fixed the frame and the next entry measures zero.
  useEffect(() => {
    const viewport = scrollRef.current;
    const transcript = transcriptRef.current;
    if (!viewport || !transcript || typeof ResizeObserver === 'undefined') return;
    let frame: number | null = null;
    // `captureScrollAnchor` already ignores the echo of our own corrections.
    // Rotation is its own transaction and owns the anchor for its duration.
    const busy = () => isViewportRotating() || rotationRestorePendingRef.current;
    const recapture = (now?: number) => {
      frame = null;
      if (now !== undefined && anchorFrameRef.current === now) return;
      if (!busy()) captureScrollAnchor();
    };
    const handleViewportScroll = () => {
      if (frame === null) frame = window.requestAnimationFrame(recapture);
    };
    const noteLayoutChange = () => {
      layoutChangedRef.current = true;
    };
    const mutations =
      typeof MutationObserver === 'undefined' ? null : new MutationObserver(noteLayoutChange);
    const observer = new ResizeObserver(() => {
      // Before any early return: a dip this callback sees is a clamp the reader's
      // next scroll event must not read as a retreat of their own.
      markLowestEnd(viewport);
      noteLayoutChange();
      if (busy() || outlineGlidingRef.current) return;
      const landing = outlineLandingRef.current;
      if (landing && Date.now() <= landing.expires && !readerMayBeScrolling()) {
        landing.seat();
        return;
      }
      outlineLandingRef.current = null;
      const readerOwns = readerOwnsScroll();
      // The send transition is already carrying this viewport to the end. Any direct
      // correction here would turn that one movement into the reported snap.
      if (submitScrollActiveRef.current && !readerOwns) return;
      // The end is its own anchor, and a hand on the glass owns the scroller: in
      // both cases the reader's line is wherever they just put it, so re-read it.
      // Under a hand, `captureScrollAnchor` first bills growth that landed above it.
      // A flick is the reader's motion too. `captureScrollAnchor` bills the growth
      // without the reader's own move, which a restore of their pixel would undo.
      if (followingRef.current || jumpToEndRef.current || readerOwns || scrollInMotion()) {
        // For a reader following the end, the end IS the anchor. This callback
        // sees every content change before paint, regardless of whether a stream
        // flush adds one line or mounts a whole tool/result card. Only a real
        // reader gesture may surrender that follow.
        if ((followingRef.current || jumpToEndRef.current) && !readerOwns) {
          followEnd(viewport);
          correctedTopRef.current = viewport.scrollTop;
          syncJump();
        }
        captureScrollAnchor();
        return;
      }
      // Otherwise hold the line the reader chose. `captureScrollAnchor` refuses
      // to re-read the fold while the scroller sits where this left it, so the
      // anchor survives the whole growth window and every pixel that lands
      // above it is billed exactly once: measured, a 33 417 px "↑ Load earlier"
      // moved the scroller 33 416 px and the reader's turn 1 px.
      // The element can also be GONE: a finished turn hands its place to the
      // persisted row, which mounts in stages, so for a frame or two the
      // transcript is SHORTER than either of them and the browser clamps the
      // reader towards an end that came up to meet them. Re-reading the fold
      // there froze that clamp as the line they had chosen, and the turn they
      // were reading ended by moving under them (BLO-170). The pixel they chose
      // outlives the element they chose it by: put them back on it, and re-read
      // the fold only once the transcript is tall enough to honour it again.
      if (!applyScrollAnchor(viewport, scrollAnchorRef.current, ballastRef.current)) {
        const chosenTop = scrollAnchorRef.current?.top;
        if (chosenTop === undefined) captureScrollAnchor();
        else {
          seatScroller(viewport, chosenTop);
          if (Math.abs(viewport.scrollTop - chosenTop) < 1) captureScrollAnchor();
        }
      }
      correctedTopRef.current = viewport.scrollTop;
    });
    observer.observe(transcript);
    mutations?.observe(transcript, { childList: true, characterData: true, subtree: true });
    viewport.addEventListener('scroll', handleViewportScroll, {
      passive: true,
    });
    recapture();
    return () => {
      observer.disconnect();
      mutations?.disconnect();
      viewport.removeEventListener('scroll', handleViewportScroll);
      if (frame !== null) window.cancelAnimationFrame(frame);
    };
  }, [captureScrollAnchor, markLowestEnd, syncJump]);

  // A window drag or a panel drag lays the prose out one time, when it stops.
  useLayoutEffect(() => {
    const viewport = scrollRef.current;
    const transcript = transcriptRef.current;
    if (!viewport || !transcript) return;
    return holdWidthWhileResizing(transcript, viewport);
  }, []);

  // Rotation is one transaction: snapshot before intermediate reflows, then wait
  // two paint frames after the final viewport measurement before restoring once.
  // `settle` is intentionally ignored; it only says the OS geometry is still in
  // motion and replaying an anchor there makes the transcript jump.
  useEffect(() => {
    let firstFrame: number | null = null;
    let finalFrame: number | null = null;
    const stop = onViewportRotation((phase) => {
      if (phase === 'start') {
        rotationRestorePendingRef.current = true;
        captureScrollAnchor();
        return;
      }
      if (phase !== 'end') return;
      if (firstFrame !== null) window.cancelAnimationFrame(firstFrame);
      if (finalFrame !== null) window.cancelAnimationFrame(finalFrame);
      firstFrame = window.requestAnimationFrame(() => {
        firstFrame = null;
        // Fold any body frames intentionally held during the animation while
        // there is still a full paint left before the one terminal scroll write.
        flushRunningTurnEventsBeforeRotationRestoreRef.current?.();
        finalFrame = window.requestAnimationFrame(() => {
          finalFrame = null;
          restoreScrollAnchor();
          rotationRestorePendingRef.current = false;
          // The transaction that owned the scroller is over, and the geometry it
          // landed on is the first honest one since the turn began.
          syncJump();
        });
      });
    });
    return () => {
      stop();
      if (firstFrame !== null) window.cancelAnimationFrame(firstFrame);
      if (finalFrame !== null) window.cancelAnimationFrame(finalFrame);
      rotationRestorePendingRef.current = false;
    };
  }, [captureScrollAnchor, restoreScrollAnchor, syncJump]);

  // The offer answers a geometric question, so ask it whenever the geometry moves.
  // A scroll event cannot be the only answer: the scroller shrinks under a grown
  // composer, the transcript grows under a running turn, a fold closes above — and a
  // rotation, whose scroll events this screen drops wholesale, can set the reader
  // down exactly ON the end. That is how an iPad turned to landscape came to sit at
  // the newest turn while still being offered a way to it.
  useEffect(() => {
    const viewport = scrollRef.current;
    const transcript = transcriptRef.current;
    if (!viewport || typeof ResizeObserver === 'undefined') return;
    let frame: number | null = null;
    const measure = () => {
      frame = null;
      // Rotation owns the scroller until its own terminal restore, which measures.
      if (isViewportRotating() || rotationRestorePendingRef.current) return;
      syncJump();
    };
    const observer = new ResizeObserver(() => {
      if (frame === null) frame = window.requestAnimationFrame(measure);
    });
    observer.observe(viewport);
    if (transcript) observer.observe(transcript);
    return () => {
      observer.disconnect();
      if (frame !== null) window.cancelAnimationFrame(frame);
    };
  }, [syncJump]);

  // WebKit can lay out the transcript while React is replacing an answer's DOM.
  // Hold the old scroll range through that commit so it cannot clamp the reader
  // to the end of the history before the replacement has been laid out.
  const holdTranscriptHeight = useCallback(() => {
    const column = transcriptRef.current;
    if (column && !column.style.minHeight) column.style.minHeight = `${column.offsetHeight}px`;
  }, []);
  useLayoutEffect(() => {
    const column = transcriptRef.current;
    if (!column?.style.minHeight) return;
    void column.offsetHeight;
    column.style.minHeight = '';
  }, [runningTurn, settlingTurn, turns]);

  const handOverSettledRow = useCallback(
    (row: TranscriptTurn) => {
      const streamed = runningTurnRef.current;
      const tid = rowId(row);
      if (!streamed || streamed.id !== tid) return;
      if (stoppedTurnRow(row)) {
        setCancelledTurnSnapshots((current) => withStoppedWork(current, streamed));
      }
      holdTranscriptHeight();
      endedTurnIdsRef.current.add(tid);
      runningTurnRef.current = null;
      client.rememberRunningTurn(sid, null);
      setRunning(false);
      // The durable row inherits the streamed trace in the same render.
      setHandedOverRowId(tid);
      widenWindowForHandover();
      setRunningTurn(null);
      followThroughHandover();
    },
    [client, sid, holdTranscriptHeight, widenWindowForHandover, followThroughHandover],
  );

  const handOverRetainedRow = useCallback((row: TranscriptTurn) => {
    const held = settlingTurnRef.current;
    if (!held || held.id !== row.turn_id) return;
    if (stoppedTurnRow(row)) setCancelledTurnSnapshots((current) => withStoppedWork(current, held));
    holdTranscriptHeight();
    setHandedOverRowId(row.turn_id);
    settlingTurnRef.current = null;
    setSettlingTurn(null);
  }, [holdTranscriptHeight]);

  const proveHistory = useCallback((rows: readonly TranscriptTurn[] | null) => {
    const recovery = subscriptions.recovery(sid);
    if (!recovery || !rows) return;
    for (const row of rows) {
      if (!isSettledRow(row)) continue;
      const tid = rowId(row);
      if (runningTurnRef.current && !runningTurnRef.current.id &&
          recovery.elisions((item) => item.type === 'turn.started' && item.tid === tid).length) {
        // Do not assign an unknown row to this send. Hide the pending prompt until its reply.
        setHidePendingPrompt(true);
      }
      recovery.proveStoredTurn(tid);
      proveTranscriptSteps(recovery, tid, row);
    }
  }, [sid, subscriptions]);

  const transcriptProofSignal = useRef<AbortSignal | undefined>(undefined);
  const recoverTraces = useCallback((rows: readonly TranscriptTurn[], signal: AbortSignal, snapshot?: SessionAttached, allowParked = false) =>
    recoverHeldTurns(client, sid, subscriptions.recovery(sid), rows, signal, (tid, patch) => {
      setTurns((current) => current.some((row) => rowId(row) === tid)
        ? current.map((row) => rowId(row) === tid ? { ...row, ...patch } : row)
        : current);
    }, snapshot, allowParked), [client, sid, subscriptions]);

  // Pass the session's meta `row` and the transcript is re-read ONLY when that
  // row says a turn was persisted since the copy already on screen — a long
  // session's transcript is tens of megabytes, so a blind re-read is the most
  // expensive thing this screen can do. Called with no row it reads the newest page,
  // joining a read the session list already started when the reader reached for it.
  const loadTranscript = useCallback(
    async (row?: Session | null, signal?: AbortSignal, snapshot?: TranscriptTurn[]) => {
      const read = () =>
        snapshot ?? (row === undefined
          ? client.openingTranscript(sid, signal)
          : client.transcriptIfMoved(sid, row, signal));
      const settle = (received: TranscriptTurn[] | null) => {
        // This screen deliberately survives a sid change. Its outgoing read may
        // still settle after the next session is already painted (some WebViews
        // do not stop a fetch promptly), so cancellation guards the state as well
        // as the transport.
        if (signal?.aborted) return null;
        // A background warm can replace the cache while this screen holds older rows.
        // "Unchanged" confirms that cache, not necessarily the transcript already painted.
        const next = received ?? client.cachedTranscript(sid);
        proveHistory(next);
        const finished = settledTurnRow(next, runningTurnRef.current?.id ?? '');
        if (finished) handOverSettledRow(finished);
        const retained = settledTurnRow(next, settlingTurnRef.current?.id ?? '');
        if (retained) handOverRetainedRow(retained);
        if (!next || next === turnsRef.current) {
          setTurnsFresh(true);
          // Unchanged: keep the painted turns, their object identities, and the
          // scroll position exactly as they are.
          if (!turnsRef.current.length) {
            initialScrollPendingRef.current = false;
            setLoading(false);
          }
          return turnsRef.current;
        }
        setTurns(next);
        setTurnsFresh(true);
        setEarlierRemaining(client.transcriptWindow(sid).offset);
        setError(null);
        // With turns present, the scroll effect drops the overlay only after it
        // pins the viewport to the bottom; an empty transcript has nothing to
        // scroll, so reveal it immediately.
        if (!next.length) {
          initialScrollPendingRef.current = false;
          setLoading(false);
        }
        return next;
      };
      const fail = (cause: unknown) => {
        if (signal?.aborted) return null;
        setError((cause as Error).message);
        initialScrollPendingRef.current = false;
        setLoading(false);
        return null;
      };
      try {
        return settle(await read());
      } catch (cause) {
        return fail(cause);
      }
    },
    [client, sid, handOverSettledRow, handOverRetainedRow, proveHistory],
  );
  // Activity is transcript-native, like in the TUI. Resolve its live picture before
  // building either row owner so optimistic and persisted handoff paints one slot.
  const revealFiledLiveRecord = useCallback(
    async (viewId: string, turnId: string | undefined, signal: AbortSignal, seq = -1) => {
      if (!turnId) return transcriptShowsRecord(turnsRef.current, viewId)
        || transcriptShowsRecord(await loadTranscript(undefined, signal), viewId);
      const findRecord = (steps: TranscriptIteration[] | undefined) =>
        steps?.find((step) => step.attachments?.some((entry) => entry.view_id === viewId));
      const shown = findRecord(turnsRef.current.find((row) => rowId(row) === turnId)?.iterations);
      const filed = shown ?? findRecord(await client.filedViewTrace(sid, turnId, signal).catch(() => undefined));
      if (signal.aborted) return false;
      const step = filed ?? findRecord((await loadTranscript(undefined, signal))
        ?.find((row) => rowId(row) === turnId)?.iterations);
      if (!step || signal.aborted) return false;
      const record = { viewId, turnId, seq, step };
      setFiledViews((current) => {
        const records = new Map(current?.client === client && current.sid === sid ? current.records : undefined);
        if ((records.get(viewId)?.seq ?? -Infinity) >= seq) return current;
        records.set(viewId, record);
        return { client, sid, records };
      });
      updateRunningTurn((turn) => turn?.id === turnId ? addFiledView(turn, record) : turn);
      return true;
    },
    [client, sid, loadTranscript, updateRunningTurn],
  );
  const { sessionLiveViews, sessionAppViews, isAppsRead } = useSessionViews(client, sid, subscriptions, revealFiledLiveRecord, true);
  // Comments that were sent or removed stay hidden until the gateway's list shows the change.
  const [hiddenComments, setHiddenComments] = useState<{
    views: readonly LiveView[];
    keys: ReadonlySet<string>;
  } | null>(null);

  /** Hide `comments` until the list of apps changes: the gateway removes them. */
  function hideComments(comments: readonly ComposerComment[]) {
    setHiddenComments({
      views: sessionLiveViews,
      keys: new Set(comments.map((comment) => comment.key)),
    });
  }
  const pendingComments = useMemo(() => {
    const all = composerComments(sessionLiveViews);
    return hiddenComments?.views === sessionLiveViews
      ? all.filter((comment) => !hiddenComments.keys.has(comment.key))
      : all;
  }, [sessionLiveViews, hiddenComments]);

  // Keep the reader's scroll position when the app returns to the foreground.
  useEffect(() => {
    const RESUME_AT_END_AFTER_MS = 60_000;
    let wakeGeometryFrame: number | null = null;
    const reconcileWakeGeometry = () => {
      wakeGeometryFrame = null;
      const viewport = scrollRef.current;
      if (!viewport) return;
      // WebKit can emit a scroll while its background viewport is collapsed, then
      // restore the exact bottom before foregrounding without emitting the matching
      // scroll. Geometry is authoritative on wake: never leave a stale “Latest”
      // offer pointing at the pixel already under the reader.
      if (isAtBottom(viewport)) {
        followingRef.current = true;
        aimedEndRef.current = viewport.scrollHeight;
        correctedTopRef.current = viewport.scrollTop;
      }
      syncJump();
    };
    const stopWake = onWake(({ awayMs }) => {
      reconcileWakeGeometry();
      // Native resume can precede WebKit's final viewport restoration by one paint.
      // Measure once more after that paint rather than trusting the suspended box.
      if (wakeGeometryFrame !== null) window.cancelAnimationFrame(wakeGeometryFrame);
      wakeGeometryFrame = window.requestAnimationFrame(reconcileWakeGeometry);
      if (followingRef.current && awayMs >= RESUME_AT_END_AFTER_MS) {
        resumePinRef.current = true;
        pinToEnd();
      }
    });
    return () => {
      if (wakeGeometryFrame !== null) window.cancelAnimationFrame(wakeGeometryFrame);
      stopWake();
    };
  }, [pinToEnd, syncJump]);

  const [prefixRead, setPrefixRead] = useState<{
    sid: string; tid: string; before: number; replace: ReadonlySet<number>;
  } | null>(null);
  const pendingPrefix = useRef<typeof prefixRead>(null);
  const [openingPrefix, setOpeningPrefix] = useState<typeof prefixRead>(null);
  useEffect(() => {
    if (!prefixRead || prefixRead.sid !== sid) return;
    const held = runningTurnRef.current;
    const { tid, before, replace } = prefixRead;
    if (held?.id !== tid) return;
    const complete = new Set(held.iterations.flatMap((step) => {
      const position = step.position ?? 0;
      return !step.partial && position > 0 && position < before ? [position] : [];
    }));
    const reveal = () => setOpeningPrefix((held) => held === prefixRead ? null : held);
    if (complete.size === before - 1 && [...replace].every((position) => complete.has(position))) {
      reveal();
      return;
    }
    const controller = new AbortController();
    pendingPrefix.current = prefixRead;
    const timer = window.setTimeout(reveal, OPENING_RAMP_MAX_MS);
    void client.turnTrace(sid, tid, controller.signal, undefined, true).then((rows) => {
      if (controller.signal.aborted || runningTurnRef.current?.id !== tid) return;
      updateRunningTurn((turn) => turn?.id === tid ? mergeStoredPrefix(turn, rows, before, replace) : turn);
      for (const [index, row] of rows.entries()) {
        const position = row.position ?? index + 1;
        if (!row.partial && position > 0 && position < before) complete.add(position);
      }
      subscriptions.recovery(sid)?.proveSteps(tid, complete);
    }).catch(() => undefined).finally(() => {
      if (controller.signal.aborted) return;
      window.clearTimeout(timer);
      pendingPrefix.current = null;
      reveal();
    });
    return () => {
      window.clearTimeout(timer);
      pendingPrefix.current = null;
      controller.abort();
    };
  }, [client, prefixRead, sid, subscriptions, updateRunningTurn]);

  // The composer and the session menu share the session’s command list.
  const slashMode = prompt.trimStart().startsWith('/');
  const slashRead = useRef<AbortController | null>(null);
  const refreshSlashCommands = useCallback(() => {
    slashRead.current?.abort();
    const controller = new AbortController();
    slashRead.current = controller;
    void client.slashes(sid, controller.signal).then((commands) => {
      if (!controller.signal.aborted) setCatalog({ sid, commands: mergeSlashCommands(commands) });
    }).catch(() => undefined);
  }, [client, sid]);
  useEffect(() => {
    if (!isActive) return;
    const off = onExtensionsReloaded(client.base, refreshSlashCommands, sid);
    return () => {
      off();
      slashRead.current?.abort();
    };
  }, [client.base, isActive, refreshSlashCommands, sid]);
  useEffect(() => {
    if (isActive && slashMode) refreshSlashCommands();
  }, [isActive, slashMode, refreshSlashCommands]);

  const chosenAsrEngine = useCallback(
    async (snapshot?: GatewayCapabilities | null): Promise<string | null> => {
      const requested = (await speechOutput.settings()).asrEngine;
      if (!requested) return null;
      const engines = snapshot?.features.voice.engines;
      return engines && !engines.some((engine) => engine.id === requested) ? null : requested;
    },
    [],
  );
  // Capabilities belong to the MACHINE, not this session. The client shares one
  // fresh answer (and one in-flight read) across every composer; reconnecting only
  // gives this mounted screen a chance to consume a refresh from the fleet cache.
  useEffect(() => {
    const controller = new AbortController();
    let active = true;
    // Probe the live answer first, then a voice-model answer, then the cache.
    const probe = async () => {
      const next = await client.capabilities(controller.signal);
      if (active && next) setCapabilities(next);
      const engine = await chosenAsrEngine(next);
      const model = engine
        ? await client.voiceModel({ signal: controller.signal, engine })
        : next.features.voice.model;
      return { next, model };
    };
    const fallback = async () => {
      const engine = await chosenAsrEngine(client.cachedCapabilities());
      return client.voiceModel({ signal: controller.signal, engine });
    };
    void probe()
      .then(({ next, model }) => {
        if (!active) return;
        setVoiceEnabled(next.features.voice.enabled);
        setVoiceModel(model);
      })
      .catch(() =>
        fallback()
          .then((model) => {
            if (!active) return;
            // An ANSWER of `unavailable` is the gateway saying it has no voice
            // extension — that one is authoritative and does hide the mic.
            setVoiceEnabled(model.status !== 'unavailable');
            setVoiceModel(model);
          })
          .catch(() => {
            if (!active) return;
            // Both probes failed to ARRIVE: that is a transport verdict about the
            // network, not about the gateway's features. Keep the last answer this
            // gateway actually gave instead of inventing "voice is gone".
            const cached = client.cachedCapabilities()?.features.voice;
            setVoiceEnabled(cached?.enabled ?? false);
            setVoiceModel(cached?.model ?? { status: 'unavailable' });
          }),
      );
    return () => {
      active = false;
      controller.abort();
    };
  }, [chosenAsrEngine, client, connected]);

  // WHICH machine speaks, for as long as this session is the one on screen.
  //
  // The router in `speech.ts` is device-global and has no idea which conversation is
  // open, so the screen that does hands it a speaker and takes it back on the way out.
  // Nothing here decides WHETHER the machine speaks - that is the reader's stored
  // choice - and a machine that cannot speak right now falls back to this device, which
  // is why the notice goes to the composer rather than to a thrown error.
  useEffect(() => {
    speechOutput.setGateway(
      {
        speak: (text, voiceId, engineId) =>
          client.speakText(sid, text, { voice: voiceId, engine: engineId }),
      },
      setComposerNotice,
    );
    return () => speechOutput.setGateway(null);
  }, [client, sid]);

  useEffect(() => {
    if (!isActive || !voiceSupported || voiceModel?.status !== 'downloading') return;
    let inflight = false;
    const timer = window.setInterval(() => {
      // Same anti-stacking rule as the reconcile poll: one request in flight,
      // and nothing at all while the app is backgrounded.
      if (inflight || document.visibilityState === 'hidden') return;
      inflight = true;
      void chosenAsrEngine(capabilities)
        .then((engine) => client.voiceModel({ engine: engine ?? capabilities?.features.voice.selected }))
        .then(setVoiceModel)
        .catch(() => undefined)
        .finally(() => {
          inflight = false;
        });
    }, 2000);
    return () => window.clearInterval(timer);
  }, [capabilities, chosenAsrEngine, client, isActive, voiceModel?.status, voiceSupported]);

  // After programmatic dictation, place and reveal the caret only after autosizing.
  // Preserve focus so mobile keyboards appear only when the user requested one.
  const revealComposerEnd = useCallback(() => {
    requestAnimationFrame(() => {
      const textarea = composerRef.current;
      if (!textarea) return;
      const end = textarea.value.length;
      textarea.setSelectionRange(end, end);
      setCaret(end);
      textarea.scrollTop = textarea.scrollHeight;
    });
  }, []);

  // True after a transcription put words in the composer. The lock screen (iOS) and the
  // notice (Android) then say "Transcribed" until the next transcription starts.
  const [voiceTranscribed, setVoiceTranscribed] = useState(false);

  const liveView = isVoiceHere && isLiveVoiceActive(deviceVoice) ? deviceVoice.view : null;
  const inVoice = liveVoiceActive || !!liveView;
  const voicePreview = liveView?.transcript ?? (voicePhase === 'idle' ? '' : dictationPreview);
  const previewActive = !!voicePreview;
  useLayoutEffect(() => {
    const editor = composerRef.current;
    if (!editor || !previewActive) return;
    return () => {
      const reading = provisional.current;
      if (reading && editor.value === reading.shown) {
        reading.host.remove();
        editor.value = reading.draft;
      }
      provisional.current = null;
    };
  }, [previewActive, prompt, sid]);
  useLayoutEffect(() => {
    const editor = composerRef.current;
    if (!editor || !voicePreview) return;
    const previous = provisional.current;
    const draft = previous?.draft ?? editor.value;
    const shown = withDictation(draft, voicePreview);
    const host = previous?.host ?? createReading();
    if (host.parentNode !== editor) {
      editor.value = draft.trimEnd();
      editor.append(host);
    }
    const words = shown.slice(draft.trimEnd().length);
    paintReading(host, words);
    provisional.current = { draft, shown, host };
    editor.scrollTop = editor.scrollHeight;
  }, [voicePreview, prompt, sid]);
  const dictatedRef = useRef(false);
  const appendDictation = useCallback((words: string) => {
    const text = words.trim();
    if (!text) return;
    setPrompt((current) => withDictation(current, text));
    dictatedRef.current = true;
    setVoiceTranscribed(true);
    revealComposerEnd();
  }, [setPrompt, revealComposerEnd]);

  // Turn captured audio into composer text. Kept apart from the mic button
  // because the button is no longer the only thing that ends a recording.
  const transcribeVoice = useCallback(
    async (wav: Blob, options: { isOutboxRetry?: boolean; socket?: DictationSocket } = {}) => {
      const visit = voiceVisitRef.current;
      if (options.isOutboxRetry) {
        dictatedRef.current = false;
        setVoiceTranscribed(false);
      }
      // Durable BEFORE a new request, never only after it fails: iOS tears the
      // webview down mid-flight (reclaim, crash, reload) and audio that lives in
      // this closure alone dies with it. A retry uses the row already there;
      // writing it again would renew its seven-day lifetime on every wake.
      pendingVoiceRef.current = wav;
      if (!options.isOutboxRetry) await savePendingVoice(voiceMailboxId, wav);
      const decode = async () => {
        const engine = await chosenAsrEngine(capabilities);
        const transcript = options.socket ? await options.socket.finish(wav) : await client.transcribeVoice(sid, wav, {
          onProgress: (progress) => {
            if (visit === voiceVisitRef.current) setVoiceProgress(progress);
          },
          engine,
        });
        if (visit !== voiceVisitRef.current) return;
        const text = transcript.text.trim();
        // A transcript that comes back empty is a REAL outcome (a muted or
        // hijacked mic records perfect silence), so it has to say so: dropping it
        // silently is what makes the button feel dead.
        // Stop covers the entire unfinished phrase. A retry owns a separate recording.
        const reading = options.isOutboxRetry ? null : readingRef.current;
        if (!text && reading?.pending) {
          await reading.pending.catch(() => undefined);
          if (visit !== voiceVisitRef.current) return;
        }
        appendDictation(text || reading?.words || '');
        pendingVoiceRef.current = null;
        setVoiceFailures(0);
        if (options.isOutboxRetry) setComposerNotice(null);
        void clearPendingVoice(voiceMailboxId);
        if (!text && transcript.speechDetected) {
          setComposerNotice({ message: 'Speech detected. The transcript may be incomplete.', recording: wav });
        } else if (!dictatedRef.current) {
          setComposerNotice('No speech recognised — nothing was captured.');
        }
      };
      try {
        await decode();
        if (visit !== voiceVisitRef.current) return;
      } catch (cause) {
        if (visit !== voiceVisitRef.current) return;
        const message = (cause as Error).message;
        const unreachable =
          // WebKit can reject the response stream with a bare TypeError: Load failed.
          (cause instanceof TypeError && /load failed|failed to fetch|network|terminated/i.test(message)) ||
          message.startsWith('network error') ||
          message.includes('did not answer') ||
          message.includes('stopped sending') ||
          message.includes('stopped reporting') ||
          message.includes('ended before the transcript');
        const status = cause instanceof GatewayError ? cause.status : 0;
        const retryableStatus =
          status === 408 || status === 425 || status === 429 || (status >= 500 && status < 600);
        const retryable = unreachable || retryableStatus;
        setVoiceFailures((count) => retryable ? count + 1 : 0);
        if (!retryable) {
          // A non-retryable failure cannot be fixed by waking and submitting the
          // same WAV again, so it must leave both copies of the outbox instead
          // of waking this session into an endless loop.
          pendingVoiceRef.current = null;
          await clearPendingVoice(voiceMailboxId);
        }
        if (visit !== voiceVisitRef.current) return;
        setComposerNotice(
          unreachable
            ? 'Saved what you said — it transcribes as soon as the gateway is reachable.'
            : message,
        );
      }
      readingRef.current = null;
      setVoicePreview('');
      setVoicePhase('idle');
      setVoiceProgress(null);
    },
    [appendDictation, capabilities, chosenAsrEngine, client, sid, voiceMailboxId],
  );

  // End dictation and transcribe what WAS captured. Every path that takes the
  // microphone away lands here, not just the mic button: iOS suspends the
  // webview the moment the app leaves the foreground, so `onaudioprocess` stops
  // firing while the composer still reads "Listening…" and the recorder is never
  // stopped — the words spoken up to that point are simply lost. Finishing here
  // puts them in the composer draft, which is persisted, so they survive even a
  // webview the OS kills outright.
  const finishVoice = useCallback(
    async (options?: { notice?: string }) => {
      const recording = recordingRef.current;
      if (!recording) return;
      const visit = voiceVisitRef.current;
      recordingRef.current = null;
      setVoicePhase('transcribing');
      if (options?.notice) setComposerNotice(options.notice);
      let wav: Blob;
      try {
        wav = await recording.stop();
      } catch (cause) {
        recording.socket?.close();
        if (visit !== voiceVisitRef.current) return;
        setComposerNotice((cause as Error).message);
        setVoicePhase('idle');
        return;
      }
      if (visit !== voiceVisitRef.current) {
        recording.socket?.close();
        if (wav.size) await savePendingVoice(voiceMailboxId, wav);
        return;
      }
      if (!wav.size) {
        recording.socket?.close();
        void clearPendingVoice(voiceMailboxId);
        if (!dictatedRef.current) setComposerNotice('No speech recognised — nothing was captured.');
        setVoicePhase('idle');
        return;
      }
      await transcribeVoice(wav, { socket: recording.socket }).finally(() => recording.socket?.close());
    },
    [transcribeVoice, voiceMailboxId],
  );

  const finishVoiceRef = useRef(finishVoice);
  useEffect(() => {
    finishVoiceRef.current = finishVoice;
  });

  // The lock screen (iOS) and the notice (Android) show a dictation, the progress of its
  // transcription and its outcome. Their Stop finishes the dictation.
  const [dictationOwner] = useState(() => ({}));
  useEffect(() => {
    if (voicePhase === 'transcribing') {
      showDictation(dictationOwner, voicePhase, undefined, {
        detail: voiceProgressLabel(voiceProgress),
        progress: voiceProgressPercent(voiceProgress),
      });
    } else if (voicePhase === 'idle' && voiceTranscribed) {
      showDictation(dictationOwner, 'transcribed');
    } else {
      showDictation(dictationOwner, voicePhase, () => void finishVoiceRef.current());
    }
  }, [dictationOwner, voicePhase, voiceProgress, voiceTranscribed]);
  useEffect(() => () => showDictation(dictationOwner, 'idle'), [dictationOwner]);

  // iOS background dictation requires both audio background mode and a play-and-record
  // session. Settle on page teardown, and verify capture on foreground return in case the
  // OS interrupted it.
  useEffect(() => {
    if (voicePhase !== 'recording') return;
    const finish = (notice: string) => {
      void finishVoiceRef.current({ notice });
    };
    const onPageHide = () => {
      finish('Dictation ended when the app closed — transcribing what was said.');
    };
    window.addEventListener('pagehide', onPageHide);
    let removed = false;
    let sub: { remove: () => void } | null = null;
    try {
      void App.addListener('appStateChange', ({ isActive }) => {
        if (!isActive) return;
        if (recordingRef.current && !recordingRef.current.isCapturing()) {
          finish('Dictation stopped while the app was away — transcribing what was said.');
        }
      })
        .then((handle) => {
          if (removed) handle.remove();
          else sub = handle;
        })
        .catch(() => undefined);
    } catch {
      /* plugin unavailable */
    }
    return () => {
      window.removeEventListener('pagehide', onPageHide);
      removed = true;
      sub?.remove();
    };
  }, [voicePhase]);

  // Audio the gateway has not turned into text yet — because the webview was
  // backgrounded mid-request, because the phone had no link, or because the app
  // was killed between the two. Drain it whenever the app is live again.
  useEffect(() => {
    voicePhaseRef.current = voicePhase;
  });
  const retryPendingVoice = useCallback(async () => {
    if (voicePhaseRef.current !== 'idle' || voiceAcquisitionRef.current || recordingRef.current) return;
    // The ref is only a fast path: after a cold start it is empty and the
    // outbox is the sole record that anything was ever said.
    const visit = voiceVisitRef.current;
    const wav = pendingVoiceRef.current ?? (await readPendingVoice(voiceMailboxId));
    if (!wav || visit !== voiceVisitRef.current || voicePhaseRef.current !== 'idle' ||
        voiceAcquisitionRef.current || recordingRef.current) return;
    // Claim synchronously: wake and the retry timer can fire in the same turn.
    voicePhaseRef.current = 'transcribing';
    setVoicePhase('transcribing');
    await transcribeVoice(wav, { isOutboxRetry: true });
  }, [transcribeVoice, voiceMailboxId]);
  useEffect(() => onWake(() => void retryPendingVoice()), [retryPendingVoice]);
  const retryOnTimer = useEffectEvent(retryPendingVoice);
  // A gateway can recover without a browser online event or an app wake.
  useEffect(() => {
    if (!voiceFailures || voicePhase !== 'idle' || !pendingVoiceRef.current) return;
    const delay = Math.min(30_000, 1000 * 2 ** (voiceFailures - 1));
    const timer = setTimeout(() => void retryOnTimer(), delay);
    return () => clearTimeout(timer);
  }, [voiceFailures, voicePhase]);
  // Cold start / session switch: adopt whatever this session still owes.
  useEffect(() => {
    void retryPendingVoice();
  }, [retryPendingVoice]);
  useEffect(() => {
    retryPendingVoiceRef.current = retryPendingVoice;
  });

  useEffect(() => {
    voiceMountedRef.current = true;
    return () => {
      voiceMountedRef.current = false;
      voiceVisitRef.current++;
      if (voiceAcquisitionRef.current) voiceAcquisitionRef.current.cancelled = true;
      voiceHandoffRef.current = null;
      // A dev Fast Refresh runs this cleanup and mounts the screen again.
      shelveRecording(true);
      speechOutput.stop();
    };
  }, []);

  const reportSessionParent = useEffectEvent((row: Session) => {
    const parent = row.agent?.role === 'subagent' ? row.agent.parent_id : null;
    onParent?.(sid, parent ?? null);
  });
  const pinAfterColdRead = useEffectEvent(() => {
    if (resumePinRef.current) requestAnimationFrame(() => pinToEnd());
    resumePinRef.current = false;
  });

  useEffect(() => {
    let disposed = false;
    const attachmentReads = new AbortController();
    transcriptProofSignal.current = attachmentReads.signal;
    let coldReads: AbortController | undefined;
    let requestRead: AbortController | undefined;
    let prefix: typeof prefixRead = null;
    const elidedSteps = new Set<number>();
    let labels: { sid: string; agentName?: string; goal?: Session['goal'] } = { sid };
    const applyLabels = (event: SseEvent) => {
      const name = eventString(event, 'agent_name');
      const goal = sessionGoalFromWire(event.goal);
      if (name) {
        labels = { ...labels, agentName: name };
        client.noteSessionAgentName(sid, name);
      }
      if (goal || event.goal === null) {
        if (!goal || !labels.goal || goal.revision >= labels.goal.revision) labels = { ...labels, goal };
        client.noteSessionGoal(sid, event.goal);
      }
      setDetailLabels(labels);
    };
    const applyQueue = (rows: QueuedTurn[], paused: QueuePausedInfo | null, startedAt: number, pauseRevision: number) => {
      flushEvents(true);
      const merged = acceptQueueBacklog(rows, startedAt);
      if (queuePausedRevisionRef.current === pauseRevision) setQueuePaused(paused);
      return merged.map((row) => row.turnId);
    };
    const readQueue = () => {
      const recovery = subscriptions.recovery(sid);
      recovery?.readQueue(async (signal) => {
        flushEvents(true);
        const covered = new Set(recovery.queueElisions());
        const startedAt = ++queueRevisionRef.current;
        const pauseRevision = queuePausedRevisionRef.current;
        const { turns, paused } = await client.queuedTurns(sid, signal);
        if (signal.aborted) return;
        const ids = applyQueue(turns, paused, startedAt, pauseRevision);
        recovery.proveQueueRead(ids, covered);
        recovery.proveElisions((item) => covered.has(item));
      });
    };
    const readCold = async (controller: AbortController, snapshot: SessionAttached) => {
      const { signal } = controller;
      const recovery = subscriptions.recovery(sid);
      const finishQueue = recovery?.holdQueue(controller);
      const covered = new Set(recovery?.queueElisions());
      const bound = recovery?.boundQueueIds();
      const readStartedAt = ++queueRevisionRef.current;
      const pauseRevision = queuePausedRevisionRef.current;
      const modelRevision = modelPrefRevisionRef.current;
      const archiveRevision = archiveRevisionRef.current;
      return client.sessionOpen(sid, snapshot, signal).catch(() => null)
        .then(async (opened) => {
          if (signal.aborted || !opened) return null;
          const ids = applyQueue(client.cachedQueuedTurns(sid) ?? [], client.cachedQueuePaused(sid), readStartedAt, pauseRevision);
          recovery?.proveQueueRead(ids, covered, bound);
          reportSessionParent(opened.session);
          const archiveMoved = archiveRevision !== archiveRevisionRef.current;
          setSession((current) => archiveMoved ? { ...opened.session, archived_at: current?.archived_at } : opened.session);
          if (!archiveMoved) setRefusedDraft(null);
          if (modelRevision === modelPrefRevisionRef.current) {
            const pref = opened.model.model ?? null;
            client.noteSessionModel(sid, pref);
            setModelPref(pref);
          }
          setDefaultPref(client.noteSessionDefaultModel(sid, opened.model.default ?? null));
          const history = await loadTranscript(opened.session, signal, opened.transcript);
          if (!history || signal.aborted) return null;
          pinAfterColdRead();
          return { history, floor: opened.attach };
        }).finally(finishQueue);
    };
    const settleFromRow = async (tid: string, signal: AbortSignal): Promise<boolean> => {
      if (endedTurnIdsRef.current.has(tid)) return false;
      const row = await client.turnStatus(sid, tid, signal).catch(() => null);
      if (disposed || signal.aborted || endedTurnIdsRef.current.has(tid) || !row?.status || !isTerminalTurnStatus(row.status)) return false;
      const type = row.status === 'failed' ? 'turn.failed' :
        row.status === 'cancelled' ? 'turn.cancelled' : 'turn.completed';
      const retained = settlingTurnRef.current;
      if (retained?.id === tid) {
        const next = { ...retained, status: terminalStatus(type), content: terminalTurnContent(retained, row.content) };
        settlingTurnRef.current = next;
        setSettlingTurn(next);
        if (next.status === 'cancelled') setCancelledTurnSnapshots((held) => withStoppedWork(held, next));
      }
      const recovery = subscriptions.recovery(sid);
      const owns = retained?.id === tid || runningTurnRef.current?.id === tid;
      const stored = settle({ type, turn_id: tid, content: row.content }, false);
      if (owns) recovery?.proveStoredTurn(tid);
      await stored;
      return !signal.aborted && !disposed &&
        (owns || !recovery?.elisions((item) => item.tid === tid && item.type === 'turn.started').length);
    };
    async function settle(event: SseEvent, readDetail = true) {
      if (disposed) return;
      const type = event.type;
      // Capture the terminal turn ID before awaiting persistence; queue draining may start
      // another turn meanwhile, which must not be settled by this callback.
      const finishedId = eventString(event, 'turn_id');
      if (!finishedId) return;
      subscriptions.recovery(sid)?.proveReceipt(finishedId);
      endedTurnIdsRef.current.add(finishedId);
      const ownsTerminal = (turn: RunningTurn | null) => turn?.id === finishedId;
      const streamedTurn = runningTurnRef.current;
      if (type === 'turn.cancelled' && ownsTerminal(streamedTurn)) {
        setCancelledTurnSnapshots((current) => withStoppedWork(current, streamedTurn));
      }
      const terminalBlocks = Array.isArray(event.content)
        ? (event.content as ContentBlock[])
        : undefined;
      if (!runningTurnRef.current || ownsTerminal(runningTurnRef.current)) setRunning(false);
      // Settle the running-turn bubble ITSELF, synchronously. The transcript refetch below
      // is a network round-trip and may fail outright, and until it lands the
      // bubble still reads `status: 'running'` — spinner up, "Vis is thinking",
      // the last thinking band alive — for a turn the gateway already finished.
      // The terminal frame IS the end of the turn; that claim needs no transcript.
      // Mirrors the TUI's independent terminal path.
      if (streamedTurn && ownsTerminal(streamedTurn) && !streamedTurn.terminalConfirmed) {
        holdTranscriptHeight();
        const next: ScreenRunningTurn = {
          ...streamedTurn,
          status: terminalStatus(type),
          terminalConfirmed: true,
          progress: undefined,
          cancelling: false,
          // Completion can overtake the 150 ms body-delta queue in a browser.
          // The terminal frame therefore carries canonical prose plus speech;
          // paint it immediately instead of settling to a bare meta/footer row.
          // A leader stop with no answer ships only its notice: add it to the streamed
          // blocks, because it does not replace them.
          content: terminalTurnContent(streamedTurn, terminalBlocks),
        };
        runningTurnRef.current = next;
        client.rememberRunningTurn(sid, next);
        setRunningTurn(next);
      }
      // Keep the streamed running turn on screen until the finished turn is
      // actually persisted in the transcript, otherwise it vanishes for a frame
      // (the persisted row lags the terminal event) and the view jumps.
      // `finishedId` was captured above, before the awaits.
      // Fetch the finished transcript WITHOUT touching state, then apply the
      // turns and drop the running-turn bubble in ONE synchronous (React-batched) update.
      // The durable row and streamed bubble share one id, so the swap below can
      // identify exactly which row replaces which bubble.
      const signal = attachmentReads.signal;
      const coveringRow = (turns: TranscriptTurn[] | null) => settledTurnRow(turns, finishedId);
      let next = client.cachedTranscript(sid);
      if (readDetail && !coveringRow(next)) {
        const row = await client.turnForSettle(sid, finishedId, signal).catch(() => null);
        if (disposed || signal.aborted) return;
        // Request attachments are not part of the detail reply. Those turns, and a
        // window that missed other turns, still need the history page to hand over.
        const hasAttachments = ownsTerminal(streamedTurn) && !!streamedTurn?.attachments?.length;
        next = row && !hasAttachments ? client.rememberSettledTurn(sid, row) : null;
      }
      if (!coveringRow(next)) {
        const cached = client.cachedTranscript(sid);
        const held = cached?.length ? client.transcriptWindow(sid) : null;
        const limit = held && held.offset + cached!.length >= held.total ? SETTLE_TAIL_TURNS : TRANSCRIPT_PAGE;
        for (const delay of [0, ...SETTLE_RETRY_MS]) {
          if (delay) await new Promise((resolve) => window.setTimeout(resolve, delay));
          if (disposed) return;
          next = await client.transcript(sid, signal, limit).catch(() => next);
          if (disposed) return;
          if (coveringRow(next)) break;
        }
      }
      if (next) {
        proveHistory(next);
        setTurns(next);
        void recoverTraces(next, attachmentReads.signal);
        // This read WAS confirmed against the gateway this visit, so a running
        // row in it is real and may paint. Without the flag `visibleTurns`
        // filtered the placeholder row out while the running-turn bubble was being
        // dropped below — the turn left the screen entirely.
        setTurnsFresh(true);
        setError(null);
        setLoading(false);
        // Drop the running-turn bubble ONLY against a settled row that carries the
        // answer. Against the still-`running` placeholder (or an id that never
        // matches) this deleted the finished turn outright.
        // …and only while the bubble on screen is still THIS turn's: a queued row
        // that drained during the fetch owns the rail now.
        const landed = coveringRow(next);
        if (landed && ownsTerminal(runningTurnRef.current)) {
          handOverSettledRow(landed);
        } else if (landed) {
          handOverRetainedRow(landed);
        }
      }
      if (type === 'turn.failed') {
        // The settled turn carries the gateway's OWN error card (rate limit, auth,
        // transport) and the transcript refresh above already renders it. A second
        // banner reading "The turn failed." is duplicate noise on top of it.
        const blocks = event.content;
        if (!Array.isArray(blocks) || blocks.length === 0) {
          setError(
            eventString(event, 'message') || eventString(event, 'error') || 'The turn failed.',
          );
        }
      }
    }

    // Match the TUI's 150 ms live-body throttle. One reducer pass and one React
    // state update replace hundreds of token-level updates during fast streams.
    const eventQueue: SseEvent[] = [];
    let queueEpoch = '';
    const proveQueueDelta = (event: SseEvent, tid: string) =>
      subscriptions.recovery(sid)?.proveQueueDelta(tid, event.seq, queueEpoch);
    let timerId: number | null = null;
    const flushEvents = (force = false) => {
      if (timerId !== null) window.clearTimeout(timerId);
      timerId = null;
      // Streaming Markdown repeatedly reflows the transcript. During an OS
      // rotation those intermediate widths are throwaway geometry, and every
      // commit both burns the frame budget and moves the live bottom underneath
      // the frozen scroll transaction. Keep body frames queued until the final
      // viewport is known; lifecycle frames still punch through immediately.
      if (!force && isViewportRotating() && !eventQueue.some(forcesRunningTurnFlushDuringRotation)) return;
      const drained = eventQueue.splice(0);
      const batch = sessionEventBatch(drained);
      if (!batch.length) return;

      // Queue-mirror + pause control frames (channel-agnostic, same events the
      // TUI consumes). Not running-turn events, so handle them outside the reducer.
      for (const event of batch) {
        const tid = eventString(event, 'turn_id');
        if (event.type === 'turn.started' || event.type === 'turn.queued' || TURN_TERMINAL_EVENT_TYPES.has(event.type)) {
          predictionTurn.current = event.type === 'turn.completed' ? tid : null;
          setPrediction('');
        }
        if (event.type === 'session.prompt_suggested' && tid && tid === predictionTurn.current) {
          setPrediction(eventString(event, 'text'));
        }
        switch (event.type) {
          case 'turn.queued': {
            const row = queuedTurnFromWire(event as unknown as Record<string, unknown>);
            noteQueueDelta(tid, row);
            setQueued((current) =>
              current.some((item) => item.turnId === tid) ? current : [...current, row],
            );
            break;
          }
          case 'turn.queued.updated': {
            // The frame carries the WHOLE row; note it so an older queue read cannot
            // put back the text or the delivery mode it replaced.
            const row = queuedTurnFromWire(event as unknown as Record<string, unknown>);
            noteQueueDelta(tid, row);
            proveQueueDelta(event, tid);
            setQueued((current) =>
              current.some((item) => item.turnId === tid)
                ? current.map((item) => (item.turnId === tid ? keepQueuedPaste(item, row) : item))
                : [...current, row],
            );
            break;
          }
          case 'turn.queued.moved': {
            if (!Array.isArray(event.queue)) break;
            const order = event.queue.filter((id) => typeof id === 'string');
            noteQueueOrder(order);
            setQueueMove((current) => current ? { ...current, preview: false } : current);
            break;
          }
          case 'turn.queued.deleted':
            proveQueueDelta(event, tid);
            noteQueueDelta(tid, null);
            setQueued((current) => current.filter((item) => item.turnId !== tid));
            break;
          // A turn that started or ended is not queued. These frames are stored, so a
          // resumed attach includes them when it missed `turn.queued.drained`.
          case 'turn.started':
          case 'turn.completed':
          case 'turn.failed':
          case 'turn.cancelled':
          case 'turn.queued.drained':
            proveQueueDelta(event, tid);
            noteQueueDelta(tid, null);
            setQueued((current) => current.filter((item) => item.turnId !== tid));
            break;
          // `→` delivered the row into the running turn; the `turn.input` frame that
          // follows places the message in the transcript, so the queue row just goes.
          case 'turn.queued.sent':
            proveQueueDelta(event, tid);
            noteQueueDelta(tid, null);
            setQueued((current) => current.filter((item) => item.turnId !== tid));
            break;
          case 'queue.paused':
            queuePausedRevisionRef.current += 1;
            setQueuePaused({
              reason: eventString(event, 'reason') || 'turn_failed',
              held: Number(event.held ?? 0),
            });
            break;
          case 'queue.resumed':
            queuePausedRevisionRef.current += 1;
            setQueuePaused(null);
            break;
          // Someone ELSE repointed this session — the TUI picker, another
          // device, an embedded caller. The gateway broadcasts the new pin, and
          // it is the single writer of that fact, so follow the frame instead of
          // trusting this screen's last local pick until a reopen (the TUI
          // projects the same event onto its footer chip). Blank provider AND
          // model means the override was cleared.
          case 'session.model_updated':
            commitModelPref(
              client.noteSessionModel(sid, {
                provider: eventString(event, 'provider'),
                model: eventString(event, 'model'),
                account: eventString(event, 'account') || null,
              }),
            );
            break;
          case 'session.agent_name_updated':
          case 'session.goal_updated':
            applyLabels(event);
            break;
          // A child of this leader changed. The row gets the new summary;
          // `useAgentTeam` applies the changed agent rows.
          case 'session.team_updated': {
            const row = client.noteSessionTeam(sid, event.team);
            if (row) setSession(row);
            break;
          }
          default:
            break;
        }
      }

      // The composer follows the batch's LAST lifecycle frame, and it is decided
      // AFTER `settle` below: a terminal and the `turn.started` of the queued row
      // it drained can share one throttle window, and settle's `setRunning(false)`
      // must not be the final word when a new turn is already running.
      // Reduced against the REF, not inside the updater. React runs an updater
      // during the render it schedules, so a `runningTurnRef` written in there is
      // still the PREVIOUS batch's bubble when `settle` reads it three lines
      // below — and settle decides both who owns the terminal frame and what
      // this bubble had already painted from exactly that read.
      const previous = runningTurnRef.current;
      const reduced = batch.reduce(reduceRunningTurnEvent, previous);
      runningTurnRef.current = reduced;
      setRunningTurn(reduced);
      const retired = retiredTurnAwaitingRow(previous, reduced, batch, turnsRef.current);
      if (retired) {
        settlingTurnRef.current = retired;
        setSettlingTurn(retired);
        // Any read can bring in its row and end this copy, so a stopped turn keeps its work now.
        if (retired.status === 'cancelled') {
          setCancelledTurnSnapshots((current) => withStoppedWork(current, retired));
        }
        // Widen now, not when the row lands: whichever read brings that row in, the
        // oldest row on screen must not leave the window in the same commit.
        widenWindowForHandover();
      }

      let terminal: SseEvent | undefined;
      for (let index = batch.length - 1; index >= 0; index -= 1) {
        if (TURN_TERMINAL_EVENT_TYPES.has(batch[index].type)) {
          terminal = batch[index];
          break;
        }
      }
      if (terminal) void settle(terminal);
      let lifecycle: SseEvent | undefined;
      for (let index = batch.length - 1; index >= 0; index -= 1) {
        const type = batch[index].type;
        if (TURN_TERMINAL_EVENT_TYPES.has(type) || type === 'turn.started') {
          lifecycle = batch[index];
          break;
        }
      }
      if (lifecycle?.type === 'turn.started') setRunning(true);

      const changedTurns = new Set(
        batch.filter((event) => event.type === 'turn.attachment_updated').map((event) => eventString(event, 'turn_id')),
      );
      for (const tid of changedTurns) {
        if (!tid) continue;
        void client.fetchTurnAttachments(sid, tid, attachmentReads.signal, true, true)
          .then((rows) => { if (!disposed) rememberAttachmentRows(tid, rows); })
          .catch(() => undefined);
      }
    };

    const flushBeforeRotationRestore = () => flushEvents(true);
    flushRunningTurnEventsBeforeRotationRestoreRef.current = flushBeforeRotationRestore;

    const unsubscribeConnection = subscriptions.subscribeConnection(setConnected, sid);
    const unsubscribeEvents = subscriptions.subscribeOpenSession(sid, (event) => {
      if (event.type === 'session.deleted') {
        draftMessageReadyRef.current = null;
        runningTurnSidRef.current = '';
        eventQueue.length = 0;
        disposed = true;
        attachmentReads.abort();
        coldReads?.abort();
        requestRead?.abort();
        onBack();
        return;
      }
      if (event.type === 'session.detail') {
        flushEvents(true);
        applyLabels(event);
        return;
      }
      if (event.type === 'session.attached') {
        const snapshot = event as SessionAttached;
        queueEpoch = snapshot.epoch;
        const recovery = subscriptions.recovery(sid);
        coldReads?.abort();
        coldReads = new AbortController();
        const { signal } = coldReads;
        if (snapshot.reset) {
          eventQueue.length = 0;
          flushEvents(true);
          queueDeltasRef.current.clear();
          queueOrderRef.current = null;
          queuePausedRevisionRef.current++;
          setQueuePaused(null);
          // Keep the cached rows until the cold read answers; an empty tray here made
          // the queue pop in on every visit.
          setQueued(client.cachedQueuedTurns(sid) ?? []);
          setQueueMove(null);
          labels = { sid };
          setDetailLabels(null);
          recovery?.abortQueue();
          const finished = recovery?.coldRead(true);
          const allowParked = recovery?.allowsParked(snapshot) ?? false;
          void readCold(coldReads, snapshot).then((opened) => {
            if (!opened || signal.aborted) { finished?.(false); return; }
            void recoverTraces(opened.history, signal, snapshot, allowParked);
            finished?.(true, {
              floor: opened.floor,
              held: new Set(opened.history.map(rowId)),
              drop: (tid) => {
                if (settlingTurnRef.current?.id !== tid) return;
                settlingTurnRef.current = null;
                setSettlingTurn(null);
              },
            });
          }, () => finished?.(false));
        } else {
          flushEvents(true);
          if (recovery?.allowsParked(snapshot)) void recoverTraces(turnsRef.current, signal, snapshot, true);
        }
        const held = runningTurnRef.current;
        const next = snapshot.turn ? foldAttachedTurn(held, snapshot.turn, snapshot.server_time_ms) : null;
        // The outgoing turn stays visible until its stored row can replace it.
        if (held?.id && held.id !== next?.id && !settledTurnRow(turnsRef.current, held.id)) {
          const frozen = { ...held, status: held.status === 'running' ? 'completed' as const : held.status,
            cancelling: false, progress: undefined };
          settlingTurnRef.current = frozen;
          setSettlingTurn(frozen);
          widenWindowForHandover();
          const byId = snapshot.reset && recovery?.elisions((item) => item.tid === held.id &&
            (TURN_STREAM_EVENT_TYPES.has(item.type) || TURN_TERMINAL_EVENT_TYPES.has(item.type)) && item.type !== 'turn.started').length;
          if (held.status === 'running' && !byId) {
            void settleFromRow(held.id, signal);
          }
        }
        for (const { tid } of recovery?.elisions((item) => item.type === 'turn.started' && !!item.tid) ?? []) {
          if (settledTurnRow(turnsRef.current, tid)) recovery?.proveStoredTurn(tid);
          else if (tid !== next?.id && tid !== held?.id) {
            void settleFromRow(tid, signal);
          }
        }
        const pending = !next && held?.status === 'running' && !held.id && submitsInFlightRef.current > 0 ? held : null;
        runningTurnRef.current = next ?? pending;
        setRunningTurn(next ?? pending);
        setRunning(!!(next ?? pending));
        requestRead?.abort();
        if (next?.id && snapshot.turn?.is_truncated) {
          const tid = next.id;
          requestRead = new AbortController();
          const { signal } = requestRead;
          // A cut start can omit request data and attachment rows.
          const request = client.turnStatus(sid, tid, signal).then((row) => {
            if (signal.aborted || !row || runningTurnRef.current?.id !== tid) return false;
            updateRunningTurn((turn) => turn?.id === tid ? {
              ...turn,
              request: row.request ?? turn.request,
              requestKind: row.request_kind ?? turn.requestKind,
              council: row.council ?? turn.council,
            } : turn);
            return typeof row.request === 'string';
          });
          const attachments = client.fetchTurnAttachments(sid, tid, signal, true, true, true)
            .then((rows) => { if (!signal.aborted) rememberAttachmentRows(tid, rows); });
          void Promise.all([request, attachments]).then(([hasRequest]) => {
            const applied = !signal.aborted && hasRequest;
            if (applied) recovery?.proveElisions((item) => item.type === 'turn.started' && item.tid === tid);
          }).catch(() => undefined);
        }
        elidedSteps.clear();
        prefix = next?.id && snapshot.turn && snapshot.turn.iteration > 1
          ? { sid, tid: next.id, before: snapshot.turn.iteration, replace: new Set(next.iterations.flatMap((row) =>
            row.partial && row.position !== undefined && row.position < snapshot.turn!.iteration ? [row.position] : [])) } : null;
        // The opening page can cut through a digest. Wait for its head, not
        // for the live step. Never hide history already shown on reconnect.
        const sameTurn = held?.id === next?.id;
        setOpeningPrefix(sameTurn ? null : prefix);
        setPrefixRead(prefix);
        if (snapshot.turn?.is_truncated) elidedSteps.add(snapshot.turn.iteration);
        for (const frame of snapshot.turn?.frames ?? []) {
          if (frame.type === 'event.elided' && snapshot.turn) elidedSteps.add(snapshot.turn.iteration);
        }
        return;
      }
      if (event.type === 'task.refreshed' || disposed) return;
      if (event.type === 'event.elided') {
        const tid = eventString(event, 'turn_id');
        if (event.event_type && TURN_TERMINAL_EVENT_TYPES.has(event.event_type)) {
          flushEvents(true);
          const target = tid || runningTurnRef.current?.id;
          if (target) void settleFromRow(target, attachmentReads.signal);
        } else if (event.event_type === 'turn.attachment_updated' && tid) {
          const recovery = subscriptions.recovery(sid);
          const covered = new Set(recovery?.elisions((item) => item.type === event.event_type && item.tid === tid));
          void client.fetchTurnAttachments(sid, tid, attachmentReads.signal, true, true).then((rows) => {
            if (disposed || attachmentReads.signal.aborted) return;
            rememberAttachmentRows(tid, rows);
            recovery?.proveElisions((item) => covered.has(item));
          }).catch(() => undefined);
        } else if (event.event_type?.startsWith('turn.queued') || event.event_type?.startsWith('queue.')) {
          readQueue();
        } else if (TURN_STREAM_EVENT_TYPES.has(event.event_type ?? '')) {
          flushEvents(true);
          const held = runningTurnRef.current;
          const iteration = Number(event.iteration ?? Math.max(held?.progress?.iteration ?? 0,
            held?.latestIteration ?? 0, held?.iterations.at(-1)?.position ?? 0));
          if (tid && tid === held?.id && iteration > 0) {
            elidedSteps.add(iteration);
            updateRunningTurn((turn) => turn?.id === tid ? markPartialStep(turn, iteration) : turn);
          }
        }
        return;
      }
      if (event.type === 'iteration.completed') {
        const tid = eventString(event, 'turn_id');
        const completed = Number(event.iteration ?? 0);
        const replace = new Set([...elidedSteps].filter((step) => step <= completed));
        if (tid && (replace.size || prefix?.tid === tid)) {
          // A slow trace can span many completions. Only a new gap needs a wider read.
          const before = Math.max(prefix?.tid === tid ? prefix.before : 0, ...Array.from(replace, (step) => step + 1));
          if (!prefix || prefix.tid !== tid || prefix.before !== before || pendingPrefix.current !== prefix) {
            if (prefix?.tid === tid) for (const step of prefix.replace) replace.add(step);
            prefix = { sid, tid, before, replace };
            setPrefixRead(prefix);
          }
        }
      }
      // A turn may have moved an unpinned session to another account of its provider.
      if (event.type === 'turn.completed' || event.type === 'turn.failed') {
        void client.defaultModel(undefined, sid).then((pref) => {
          if (!disposed && pref?.model) setDefaultPref(pref);
        }).catch(() => undefined);
      }
      if (event.type === 'turn.started') {
        const tid = eventString(event, 'turn_id');
        if (endedTurnIdsRef.current.has(tid) || cachedTerminalTurn(client.base, sid, tid) || settledTurnRow(turnsRef.current, tid)) return;
        // The gateway picks an unpinned session's model when the turn starts. Show that pick.
        void client.defaultModel(undefined, sid).then((pref) => {
          if (!disposed && pref?.model) setDefaultPref(pref);
        }).catch(() => undefined);
      }
      // Restore a cancelled message before a reset can drop the pending batch.
      // The deleted queue row can no longer supply its text or bytes.
      if (event.type === 'turn.queued.deleted' && event.reason === 'cancelled') {
        const rows = Array.isArray(event.attachments) ? (event.attachments as GatewayAttachment[]) : [];
        restoreCancelledQueued(
          eventString(event, 'turn_id'),
          eventString(event, 'request'),
          rows.filter((row) => !!row?.base64).map(pendingFromGateway),
        );
      }
      eventQueue.push(event);
      const forceFlush = forcesRunningTurnFlushDuringRotation(event);
      if (forceFlush && timerId !== null) {
        window.clearTimeout(timerId);
        timerId = null;
      }
      if (timerId !== null || (isViewportRotating() && !forceFlush)) return;
      // `turn.started` also flushes immediately: on re-entry it is the frame
      // that replaces a cached bubble whose turn has since been superseded, and
      // holding it for a throttle window paints the previous answer twice.
      const delay = forceFlush ? 0 : RUNNING_TURN_BODY_THROTTLE_MS;
      timerId = window.setTimeout(() => flushEvents(), delay);
    });

    return () => {
      disposed = true;
      attachmentReads.abort();
      transcriptProofSignal.current = undefined;
      if (flushRunningTurnEventsBeforeRotationRestoreRef.current === flushBeforeRotationRestore) {
        flushRunningTurnEventsBeforeRotationRestoreRef.current = null;
      }
      coldReads?.abort();
      requestRead?.abort();
      if (timerId !== null) window.clearTimeout(timerId);
      eventQueue.length = 0;
      unsubscribeEvents();
      unsubscribeConnection();
      setConnected(false);
    };
  }, [
    client,
    commitModelPref,
    loadTranscript,
    proveHistory,
    recoverTraces,
    acceptQueueBacklog,
    sid,
    subscriptions,
    onBack,
    noteQueueDelta,
    noteQueueOrder,
    restoreCancelledQueued,
    handOverSettledRow,
    handOverRetainedRow,
    holdTranscriptHeight,
    rememberAttachmentRows,
    updateRunningTurn,
  ]);

  // Drop the veil once the transcript underneath it HOLDS STILL. Whoever asks
  // gets the same single watcher: the first caller owns the frame loop, and the
  // reveal effect below cancels it whenever the ramp moves again, so a chunk
  // landing late restarts the quiet count instead of being revealed mid-growth.
  const revealFrameRef = useRef<number | null>(null);
  const cancelReveal = useCallback(() => {
    if (revealFrameRef.current === null) return;
    window.cancelAnimationFrame(revealFrameRef.current);
    revealFrameRef.current = null;
  }, []);
  const revealWhenSettled = useCallback(() => {
    if (revealFrameRef.current !== null) return;
    const settled = heightSettler();
    const step = () => {
      const scroller = scrollRef.current;
      // A long turn in view grows when its earlier steps land: reveal it whole.
      const isQuiet = settled(scroller?.scrollHeight ?? 0);
      if (isQuiet && !(scroller && earlierStepsPendingInView(scroller))) {
        revealFrameRef.current = null;
        setLoading(false);
        return;
      }
      revealFrameRef.current = window.requestAnimationFrame(step);
    };
    revealFrameRef.current = window.requestAnimationFrame(step);
  }, []);

  // Use the outline paging path to bring a saved turn into the mounted window.
  const openingReady = !!(turns.length || (restoring && restoring.id === runningTurn?.id)) &&
    hydratedTurnCount >= Math.min(FIRST_PAINT_TURNS, turns.length);
  if (!changingVisit && openingReady && restoring && loading) setLoading(false);
  useLayoutEffect(() => {
    if (initialScrollPendingRef.current && openingReady) {
      initialScrollPendingRef.current = false;
      if (restoring) {
        followingRef.current = false;
        jumpPagingRef.current = { id: restoring.id, index: restoring.index, attempted: false };
        return;
      }
      pinToEnd();
      // A long turn in view reads its earlier steps next and grows. Hold the sheet
      // over that read, also for a cached session that opens without the sheet.
      const scroller = scrollRef.current;
      if (scroller && earlierStepsPendingInView(scroller)) setLoading(true);
      // Reveal one frame after the opening window is placed — but only when it
      // is already WHOLE. A session whose ramp is still running is revealed by
      // the effect below, once it stops repainting itself (OPENING_RAMP_MAX_MS).
      if (hydratedTurnCount >= Math.min(visibleTurnCount, turns.length)) revealWhenSettled();
      return;
    }
    // Not while the reader is dragging. `followingRef` is a measurement from the
    // last frame, and this effect runs once per backfilled chunk — i.e. every
    // frame — so catching up here would undo the drag AND re-assert following on
    // the way out, teaching the next chunk to do it again. Stand down and let
    // `handleScroll` say where the gesture actually left them.
    if (followingRef.current && !submitScrollActiveRef.current && !readerOwnsScroll())
      scrollToEnd('auto');
  }, [
    turns,
    restoring,
    openingReady,
    visibleTurnCount,
    hydratedTurnCount,
    runningTurn?.id,
    openingPrefix,
    scrollToEnd,
    pinToEnd,
    revealWhenSettled,
  ]);

  // Fill the render window back up to the turns ACTUALLY in hand, a chunk per
  // frame. Waiting on the network is not hydration: advancing to the requested
  // window while `turns` was empty made the first honest progress reading jump
  // straight to "5 of 5" even though none of those rows had been prepared yet.
  // Rows land ABOVE the viewport, so a reader at the bottom sees nothing; a reader
  // who scrolled up is held by the scroller's one anchor observer.
  useEffect(() => {
    const target = Math.min(visibleTurnCount, turns.length);
    if (hydratedTurnCount >= target) return;
    // A queued transition can run after a jump has mounted a larger window.
    const advance = (count: number) => count >= target ? count : Math.min(target, count + HYDRATE_TURNS_PER_FRAME);
    let frame: number | null = window.requestAnimationFrame(() => {
      frame = null;
      startTransition(() => setHydratedTurnCount(advance));
    });
    const overdue = window.setTimeout(() => setHydratedTurnCount(advance), HYDRATE_PATIENCE_MS);
    return () => {
      if (frame !== null) window.cancelAnimationFrame(frame);
      window.clearTimeout(overdue);
    };
  }, [hydratedTurnCount, visibleTurnCount, turns.length]);

  // The opening ramp repaints the transcript on every frame it hydrates; the
  // reader should meet it settled, not mid-whip. The mounted turn COUNT is not
  // that moment — the pixels of the last chunk keep landing after it (see
  // `heightSettler`) — so hand the reveal to the scroller's own height and cap
  // the wait at OPENING_RAMP_MAX_MS.
  useEffect(() => {
    if (!loading || initialScrollPendingRef.current) return;
    if (hydratedTurnCount >= Math.min(visibleTurnCount, turns.length)) revealWhenSettled();
    const timer = window.setTimeout(() => setLoading(false), OPENING_RAMP_MAX_MS);
    return () => {
      cancelReveal();
      window.clearTimeout(timer);
    };
  }, [loading, hydratedTurnCount, visibleTurnCount, turns.length, revealWhenSettled, cancelReveal]);

  // The loading sheet can never outlive the watchdog (see LOADING_VEIL_MAX_MS).
  useEffect(() => {
    if (!loading) return;
    const timer = window.setTimeout(() => setLoading(false), LOADING_VEIL_MAX_MS);
    return () => window.clearTimeout(timer);
  }, [loading]);

  // The SCROLLER itself must be observed, independently of the transcript content
  // observer above. Focusing the composer raises the keyboard, which shrinks the
  // shell and therefore the scroller's `clientHeight` while the transcript's own
  // height never changes — so a content-only observer stays silent, `scrollTop` is
  // left where it was, and the bottom of the conversation slides under the keyboard.
  // That is the "I tapped the input and got scrolled up" jump: nothing scrolled, the
  // window shrank around a reader who was pinned to the end.
  useEffect(() => {
    const viewport = scrollRef.current;
    if (!viewport || typeof ResizeObserver === 'undefined') return;
    viewportHeightRef.current = viewport.clientHeight;
    shellHeightRef.current = shellViewportHeight();
    // Another session's transcript, another end: a dip recorded against the one that
    // just left must not forgive a clamp in this one.
    lowestEndRef.current = -1;

    // Only the composer's keyboard re-pins the end. A field elsewhere keeps the lines.
    const keyboardBelongsElsewhere = () => {
      const active = document.activeElement;
      return isKeyboardInputElement(active) && active !== composerRef.current;
    };
    // A field over the session (a sheet) lets the scroller reach under its keyboard.
    // The box then keeps its height, so no follow moves the lines and no clamp
    // moves them back when the keyboard falls. A live turn grew the transcript
    // under a one-time code sheet, and its close moved the lines by the keyboard.
    // The composer gives up its safe bottom under a keyboard, so the reach is
    // shorter by that much. Only a keyboard that rises for such a field reaches.
    let fieldOverSession = false;
    let lastInset = 0;
    const reachUnder = (inset: number) => {
      const reaches = inset > 0 && (lastInset === 0 ? fieldOverSession : viewport.hasAttribute('data-under-keyboard'));
      lastInset = inset;
      viewport.toggleAttribute('data-under-keyboard', reaches);
      viewport.style.marginBottom = reaches ? `calc(env(safe-area-inset-bottom) - ${inset}px)` : '';
    };
    const stopReaching = watchKeyboardInset(reachUnder);
    const noteKeyboardOwner = (event: FocusEvent) => {
      const field = event.target;
      if (!(field instanceof Element) || !isKeyboardInputElement(field)) return;
      fieldOverSession = field !== composerRef.current && !viewport.contains(field);
      // The composer's keyboard takes the scroller's bottom at once.
      if (!fieldOverSession && viewport.hasAttribute('data-under-keyboard')) {
        viewport.removeAttribute('data-under-keyboard');
        viewport.style.marginBottom = '';
      }
    };
    document.addEventListener('focusin', noteKeyboardOwner);
    const observer = new ResizeObserver(() => {
      // The keyboard going down GROWS this box and lowers its end under the reader:
      // the same clamp the content observer records, from the viewport's side.
      markLowestEnd(viewport);
      // Composer-only height changes consume the scroller bottom and need no correction.
      // Shell/keyboard resizing and rotation retain their separate snapshot handling.
      if (isViewportRotating() || rotationRestorePendingRef.current) {
        const box = scrollRef.current;
        if (box) viewportHeightRef.current = box.clientHeight;
        shellHeightRef.current = shellViewportHeight();
        return;
      }
      const box = scrollRef.current;
      let composerOnly = false;
      if (box) {
        const previous = viewportHeightRef.current;
        const height = box.clientHeight;
        viewportHeightRef.current = height;
        const shell = shellViewportHeight();
        const shellMoved =
          shellHeightRef.current === null || Math.abs(shell - shellHeightRef.current) > 1;
        shellHeightRef.current = shell;
        // A field over the session (a one-time code sheet) owns the keyboard. Reported
        // on an iPhone: the transcript above the sheet scrolled by the keyboard, and
        // then by the safe bottom that the composer gave up. Every change here comes
        // off the bottom edge, so lines that stay put are correct.
        if (previous !== null && previous !== height && keyboardBelongsElsewhere()) return;
        if (previous !== null && previous !== height) {
          // ...unless the reader is parked at the END. Those pixels come off the
          // scroller's bottom edge, so the last streamed line slides under the
          // grown composer and simply stays there: following is silently broken
          // until the next chunk snaps the view back by the whole accumulated
          // gap. Re-pin in the frame it grew — one line, not a leap.
          // The footer grew (queue, draft): a reader at the end stays at the end.
          if (!shellMoved) {
            const wasAtEnd = box.scrollHeight - box.scrollTop - previous <= 64;
            if (!followingRef.current && wasAtEnd && previous > height && !readerOwnsScroll()) {
              followingRef.current = true;
              followEnd(box);
            }
            composerOnly = !followingRef.current;
          }
          else if (followingRef.current && !submitScrollActiveRef.current && !readerOwnsScroll()) {
            // Pin in THIS callback, not in the frame after it. A
            // `ResizeObserver` still runs before the browser paints, so writing
            // the end here lands in the very frame the keyboard shrank the
            // shell. Deferring it to the next animation frame paints one frame
            // of the OLD `scrollTop` against the NEW
            // height — the newest turn sitting a keyboard's height above the
            // bottom — and then snaps it down: the small jump a reader sees
            // every time the composer is tapped (measured on iOS: 274 px).
            followEnd(box);
          }
          // A reader parked in HISTORY gets nothing, for the same reason the
          // composer case gets nothing: the keyboard takes its pixels off the
          // scroller's bottom edge, so every line already on screen keeps its
          // exact y and their page is still correct. Moving them by the shell's
          // whole delta is what a tap reads as "the transcript shot off" — and
          // a tap anywhere outside the composer is exactly what takes the
          // keyboard DOWN, so a stray tap in the middle of the screen threw the
          // reader 274 px (of a 568 px screen, measured on an iPhone 17 Pro)
          // through a transcript they were reading.
        }
      }
      if (
        composerOnly ||
        !followingRef.current ||
        submitScrollActiveRef.current ||
        readerOwnsScroll()
      )
        return;
      // The opening correction owns the scroller until it places the first useful
      // paint, so a viewport correction must not race it.
      if (initialScrollPendingRef.current || !box) return;
      // Keep a followed viewport pinned when its own box changes size. Transcript
      // growth belongs exclusively to the content observer above; letting this
      // observer watch both boxes gave one mutation two competing scroll writers.
      followEnd(box);
    });
    observer.observe(viewport);

    return () => {
      observer.disconnect();
      document.removeEventListener('focusin', noteKeyboardOwner);
      stopReaching();
      viewport.removeAttribute('data-under-keyboard');
      viewport.style.marginBottom = '';
      if (disclosureScrollFrameRef.current !== null) {
        window.cancelAnimationFrame(disclosureScrollFrameRef.current);
        disclosureScrollFrameRef.current = null;
      }
      if (scrollMetricsFrameRef.current !== null) {
        window.cancelAnimationFrame(scrollMetricsFrameRef.current);
        scrollMetricsFrameRef.current = null;
      }
      if (handoverFollowFrameRef.current !== null) {
        window.cancelAnimationFrame(handoverFollowFrameRef.current);
        handoverFollowFrameRef.current = null;
      }
    };
  }, [markLowestEnd, sid]);

  // Seed only on a session change. A deferred typing snapshot must never write
  // back over newer native text, marked text or an unreported iOS correction.
  useLayoutEffect(() => {
    predictionTurn.current = suggestion?.tid ?? null;
    const textarea = composerRef.current;
    const text = peekDraftMessage(draftMessageId).text;
    provisional.current?.host.remove();
    provisional.current = null;
    if (textarea && textarea.value !== text) textarea.value = text;
  }, [draftMessageId, suggestion]);

  useEffect(() => {
    const textarea = composerRef.current;
    if (textarea) return watchComposerInputDiagnostics(textarea, sid);
  }, [sid]);

  // Cold start: read the stored draft message and adopt it only while the
  // composer is still untouched, so typing that raced the read is never
  // overwritten. Until it resolves nothing is recorded — writing the empty
  // initial composer first would erase the very message we are about to restore.
  useEffect(() => {
    let cancelled = false;
    draftMessageReadyRef.current = null;
    watchDraftMessageExits();
    const stopWatching = watchRecordingErrors((key) => {
      if (key === draftMessageId) setError('Could not save this recording. Send it before closing the app.');
    });
    void readDraftMessage(draftMessageId).then((message) => {
      if (cancelled) return;
      if (message.missingRecording) setError('An unsent recording could not be restored.');
      if (message.text || message.attachments.length > 0) {
        setPrompt((current) => current || message.text);
        setPastes((current) =>
          current.size ? current : new Map(message.pastes.map((paste) => [paste.id, paste])),
        );
        setAttachments((current) => (current.length ? current : [...message.attachments]));
        pasteCounterRef.current = Math.max(pasteCounterRef.current, message.counter);
        imageCounterRef.current = Math.max(imageCounterRef.current, message.imageCounter ?? 0);
      }
      draftMessageReadyRef.current = draftMessageId;
      setReadyDraft(draftMessageId);
    });
    // Leaving the screen is one of the moments the message must be on disk.
    return () => {
      stopWatching();
      cancelled = true;
      void flushDraftMessages();
    };
  }, [draftMessageId, setAttachments, setPrompt]);

  // Keep the memory draft current before yielding to React. Disk writes remain
  // debounced by the store; leaving/backgrounding must not save an older snapshot.
  const recordComposerDraft = useCallback(
    (text: string) => {
      if (draftMessageReadyRef.current !== draftMessageId) return;
      writeDraftMessage(draftMessageId, {
        text,
        pastes: pastes.values(),
        attachments: attachmentsRef.current,
        imageCounter: imageCounterRef.current,
        counter: pasteCounterRef.current,
      });
    },
    [draftMessageId, pastes],
  );

  // Hydration, application edits and payload changes also update the draft. Read
  // the editor, not a typing snapshot whose transition may have been interrupted.
  useEffect(() => {
    if (!draftMessageReady) return;
    recordComposerDraft(confirmedText(composerRef.current?.value ?? ''));
  }, [attachments, confirmedText, draftMessageReady, prompt, recordComposerDraft]);

  // Every chooser ends the same way — the OS sheet, then the ONE gate, then the
  // composer's own notice — so only the picker itself varies. Keeping that shape
  // in one place is what lets a third door (Files) exist without a third idea of
  // what is acceptable or a third way of reporting a refusal.
  const advertisedAttachmentLimits = attachmentLimits(capabilities?.features?.attachments);
  const startRecording = useRef<(kind: 'audio' | 'camera' | 'screen') => void>(null);
  const [nativeBusy, setRecorderBusy] = useState(false);
  const recordingModels = useMemo(() => (modelFleet ?? []).flatMap((provider) => {
    const status = provider.status;
    if (status?.auth_state === 'rejected') return [];
    if (status?.is_authenticated === false && !(provider.id === activeProvider && status.auth_state === 'unverified')) return [];
    const offered = new Set(provider.models);
    return (provider.model_details ?? []).filter((model) => offered.has(model.name) && model.recording_inputs?.length)
      .map((model) => ({ provider: provider.id, model: model.name, inputs: new Set(model.recording_inputs) }));
  }), [modelFleet, activeProvider]);
  const currentRecorder = recordingModels.find((route) => route.provider === (activeProvider ?? modelProvider?.id)
    && route.model === (selectedModel ?? modelProvider?.default_model));
  const nativeAudio = securePage && !!currentRecorder?.inputs.has('audio') && !!advertisedAttachmentLimits?.maxAudioBytes
    && advertisedAttachmentLimits.mediaTypes.includes('audio/wav');
  const needsAudio = attachments.some((file) => file.native_input && file.media_type.startsWith('audio/'));
  const videoRoute = securePage && advertisedAttachmentLimits?.maxVideoBytes && advertisedAttachmentLimits.mediaTypes.includes('video/mp4')
    ? currentRecorder?.inputs.has('video') ? currentRecorder : recordingModels.find((route) =>
      route.inputs.has('video') && (!needsAudio || route.inputs.has('audio')))
    : undefined;
  const canAttach = advertisedAttachmentLimits !== null;
  const attachmentIntake = composerAttachmentIntake(advertisedAttachmentLimits, attachments.length);

  async function chooseAttachments(
    pick: (limits: AttachmentLimits) => Promise<PickAttachmentResult>,
    dismissedNotice: string,
  ) {
    const generation = intakeGenerationRef.current;
    if (attachmentIntake.disabled) {
      setComposerNotice(attachmentIntake.refusal);
      return;
    }
    const { maximum, options } = attachmentIntake;

    // Take the keyboard down HERE, before the sheet: the composer keeps DOM focus
    // across a native sheet, so on cancel nothing puts the keyboard back, and on
    // delivery iOS raises it again itself. Blur first, refocus once it settles.
    const restoreKeyboard = holdKeyboardAcrossSheet(composerRef.current);
    await pick(options)
      .then((result) => {
        if (generation !== intakeGenerationRef.current) return;
        stageAttachments(result.attachments, maximum);
        setComposerNotice(rejectionNotice(result.rejected));
      })
      .catch((cause: unknown) => {
        // A dismissed sheet is a decision, not a failure.
        setComposerNotice(sheetDismissed(cause) ? dismissedNotice : (cause as Error).message);
      });
    restoreKeyboard();
  }

  const drainShare = useEffectEvent(() => {
    const destination = { gateway: client.base, sid };
    if (!canAttach && peekPendingShare(destination)?.files?.length) {
      setComposerNotice(ATTACHMENTS_UNAVAILABLE);
      return;
    }
    const share = takePendingShare(destination);
    if (!share) return;
    setPrompt((current) => appendSharedText(current, share));
    const files = share.files ?? [];
    if (files.length) {
      void chooseAttachments(
        (limits) => attachmentsFromSharedFiles(files, limits),
        'Nothing was shared.',
      );
    }
  });

  // Wait for the composer before taking the one-time handoff.
  useEffect(() => {
    if (!draftMessageReady) return;
    let cancelled = false;
    const drain = () => {
      if (!cancelled) drainShare();
    };
    // Warm: already parked, or dropped while this screen is open.
    drain();
    const stop = onSharedText(drain);
    // Cold: the share outlived the webview and is still coming off storage.
    void hydratePendingShare().then(drain);
    return () => {
      cancelled = true;
      stop();
    };
  }, [draftMessageReady, draftMessageId, canAttach]);

  async function pickNativeAttachments(source: ComposerAttachmentSource) {
    const [pick, dismissedNotice]: [
      (limits: AttachmentLimits) => Promise<PickAttachmentResult>,
      string,
    ] =
      source === 'camera'
        ? [capturePhotoAttachment, 'No photo taken.']
        : source === 'files'
          ? [pickDocumentAttachments, 'No files selected.']
          : [pickMediaAttachments, 'No files selected.'];
    await chooseAttachments(pick, dismissedNotice);
  }

  async function attachRecording(file: File) {
    const generation = intakeGenerationRef.current;
    const revision = modelPrefRevisionRef.current;
    const target = file.type === 'video/mp4' ? videoRoute : currentRecorder;
    if (!target || attachmentIntake.disabled) return 'Cannot attach a recording here.';
    const result = await attachmentsFromFiles([file], attachmentIntake.options);
    if (generation !== intakeGenerationRef.current) return null;
    if (!result.attachments.length) return rejectionNotice(result.rejected) ?? 'Could not attach the recording.';
    if (target !== currentRecorder) {
      if (revision !== modelPrefRevisionRef.current) return 'Model changed. Try again.';
      const pref = await client.setSessionModel(sid, target.provider, target.model);
      if (generation !== intakeGenerationRef.current) return null;
      if (pref?.provider !== target.provider || pref.model !== target.model) return 'Could not switch to a video model.';
      commitModelPref(pref);
    }
    stageAttachments(result.attachments.map((row) => ({ ...row, native_input: true })), attachmentIntake.maximum);
    setComposerNotice(null);
    return null;
  }

  async function addBrowserFiles(files: File[]) {
    const generation = intakeGenerationRef.current;
    if (attachmentIntake.disabled) {
      setComposerNotice(attachmentIntake.refusal);
      return;
    }
    const { maximum, options } = attachmentIntake;
    try {
      const result = await attachmentsFromFiles(files, options);
      if (generation !== intakeGenerationRef.current) return;
      stageAttachments(result.attachments, maximum);
      setComposerNotice(rejectionNotice(result.rejected));
    } catch (cause) {
      setComposerNotice((cause as Error).message);
    }
  }

  // A file dropped anywhere ELSE in the window must not make the browser open
  // it: that replaces the whole app, and the draft goes with it. The composer's
  // own handler has already claimed the event by the time this one runs.
  useEffect(() => {
    const swallow = (event: globalThis.DragEvent) => {
      if (dragCarriesFiles(event.dataTransfer)) event.preventDefault();
    };
    window.addEventListener('dragover', swallow);
    window.addEventListener('drop', swallow);
    return () => {
      window.removeEventListener('dragover', swallow);
      window.removeEventListener('drop', swallow);
    };
  }, []);

  // DRAG AND DROP, the way a desk hands a file to an app. The pointer that can
  // drag a spreadsheet onto this box is exactly the one with no share sheet and
  // no gallery behind the paperclip — and the files land in the SAME gate the
  // paperclip uses, so a drop is refused for the same reasons, in the same
  // words, one line per file.
  function handleDragOver(event: ReactDragEvent<HTMLDivElement>) {
    if (!dragCarriesFiles(event.dataTransfer)) return;
    // Claiming the drag is what shows the copy cursor and what makes the drop
    // event fire here at all.
    event.preventDefault();
    event.dataTransfer.dropEffect = 'copy';
    setDropActive(true);
  }

  function handleDragLeave(event: ReactDragEvent<HTMLDivElement>) {
    // Moving over a CHILD fires `dragleave` on the box; only the pointer
    // actually leaving it ends the highlight.
    if (event.currentTarget.contains(event.relatedTarget as Node | null)) return;
    setDropActive(false);
  }

  function handleDrop(event: ReactDragEvent<HTMLDivElement>) {
    if (!dragCarriesFiles(event.dataTransfer)) return;
    event.preventDefault();
    setDropActive(false);
    const files = Array.from(event.dataTransfer.files);
    if (files.length) void addBrowserFiles(files);
  }

  const recordingDisabled = attachmentIntake.disabled || voicePhase !== 'idle' || liveVoiceActive || isArchived;
  const attachmentCommands: ComposerAttachmentCommands = {
    addBrowserFiles,
    pickNative: pickNativeAttachments,
    record: isActive && (nativeAudio || videoRoute) ? (kind) => startRecording.current?.(kind) : undefined,
    recordAudio: nativeAudio,
    recordVideo: !!videoRoute,
    recordingDisabled: recordingDisabled || nativeBusy,
  };
  function replaceComposerToken(token: string, replacement: string) {
    const editor = composerRef.current;
    const text = editor?.value ?? '';
    const mapOffset = (at: number) => text.slice(0, at).split(token).join(replacement).length;
    const start = mapOffset(editor?.selectionStart ?? 0);
    const end = mapOffset(editor?.selectionEnd ?? 0);
    setPrompt((current) => current.split(token).join(replacement));
    editor?.setSelectionRange(start, end);
  }

  function removeAttachment(id: string) {
    const attachment = attachmentsRef.current.find((item) => item.id === id);
    if (attachment?.reference) {
      const reference = attachment.reference;
      replaceComposerToken(reference, '');
    }
    setAttachments((current) => current.filter((item) => item.id !== id));
    setComposerNotice(null);
  }

  function removePaste(id: number) {
    const paste = pastes.get(id);
    if (!paste) return;
    replaceComposerToken(paste.token, '');
    setPastes((current) => {
      const next = new Map(current);
      next.delete(id);
      return next;
    });
    if (editingPaste?.id === id) setEditingPaste(null);
  }

  function openPasteEditor(id: number) {
    const paste = pastes.get(id);
    if (!paste) return;
    setEditingPaste(paste);
  }

  function closePasteEditor() {
    // Focus must travel INPUT -> INPUT. Unmounting the dialog first drops focus
    // to <body>, iOS takes the keyboard down with its full animation, and the
    // deferred composer focus drags it straight back up — the shell bounces
    // twice for a plain cancel. Focus the composer while the dialog is STILL
    // mounted and the keyboard is handed over without a frame of "nothing is
    // focused"; `preventScroll` keeps the transcript where it is.
    composerRef.current?.focus({ preventScroll: true });
    setEditingPaste(null);
  }

  function savePasteEdit(content: string) {
    const editing = editingPaste;
    if (!editing) return;
    const previous = pastes.get(editing.id);
    if (!previous) {
      closePasteEditor();
      return;
    }
    if (!content.trim()) {
      removePaste(editing.id);
      closePasteEditor();
      return;
    }
    // The token carries the line/byte count, so an edit rewrites it. Swap the OLD
    // token for the new one in place — literal split/join, never a pattern, so a
    // token containing regex metacharacters can never corrupt the prompt.
    if (!shouldCollapsePaste(content)) {
      // Edited down to something that reads fine inline: drop the chip and let the
      // text live in the composer, exactly as if it had been typed.
      replaceComposerToken(previous.token, content);
      setPastes((current) => {
        const next = new Map(current);
        next.delete(editing.id);
        return next;
      });
      closePasteEditor();
      return;
    }
    const updated = designLabel(editing.token) ? { ...editing, content } : createComposerPaste(editing.id, content);
    replaceComposerToken(previous.token, updated.token);
    setPastes((current) => new Map(current).set(updated.id, updated));
    closePasteEditor();
  }

  // A page of a DOCUMENT arrives here as fresh PNG bytes named after the page it
  // came from (`report-p3.png`). It becomes a NEW pending attachment rather than
  // replacing anything: `attach` keeps the PDF or the HTML page itself off
  // the wire, so the captured — and possibly drawn-on — picture is the only
  // thing that can carry its content to the model, and the name is what says
  // which page that was. A refusal THROWS because the human is still standing in
  // the viewer: the message belongs there, not only in the composer behind it.
  const attachCapturedImage = useCallback(
    async (image: Blob, filename: string) => {
      const generation = intakeGenerationRef.current;
      const limits = attachmentLimits(capabilities?.features?.attachments);
      if (!limits) throw new Error(ATTACHMENTS_UNAVAILABLE);
      const maximum = limits.maxFiles;
      if (attachments.length >= maximum) throw new Error(`You can attach up to ${maximum} files`);
      const result = await attachmentsFromFiles(
        [new File([image], filename, { type: image.type || 'image/png' })],
        { ...limits, maxFiles: 1 },
      );
      if (generation !== intakeGenerationRef.current)
        throw new Error('The original message is no longer open');
      const attached = result.attachments[0];
      if (!attached) throw new Error(result.rejected[0] ?? 'This page could not be attached');
      stageAttachments([attached], maximum);
      setComposerNotice(`${attached.filename} is attached to your message`);
    },
    [attachments.length, capabilities, stageAttachments],
  );

  // A picture that has not been sent yet is still EDITABLE: the viewer flattens
  // the annotations into fresh bytes and they go back into the same composer
  // slot, so "paste a screenshot, circle the bug, send" stays one gesture chain
  // and the model never receives the un-annotated copy alongside it.
  async function applyAttachmentEdit(id: string, edited: Blob) {
    const target = attachments.find((entry) => entry.id === id);
    if (!target) return;
    const intake = advertisedAttachmentLimits;
    if (!intake) {
      setComposerNotice(ATTACHMENTS_UNAVAILABLE);
      return;
    }
    try {
      const next = await editedAttachment(target, edited, intake);
      setAttachments((current) => current.map((entry) => (entry.id === id ? next : entry)));
      setComposerNotice(null);
    } catch (cause) {
      setComposerNotice(`${target.filename}: ${(cause as Error).message}`);
    }
  }

  const markCommands: ComposerMarkCommands = {
    openPaste: openPasteEditor,
    removePaste,
    editAttachment: applyAttachmentEdit,
    removeAttachment,
  };

  const payloadCommands: ComposerPayloadCommands = {
    editAttachment: applyAttachmentEdit,
    removeAttachment,
    removeComment,
  };

  function removeComment(comment: ComposerComment) {
    hideComments([comment]);
    setPrompt(dropCommentReference(composerRef.current?.value ?? prompt, comment));
    client
      .viewAction(sid, comment.view_id, {
        action: 'draft',
        node_id: comment.node_id,
        thread_id: comment.thread_id,
        body: null,
      })
      .catch((cause: unknown) => {
        setHiddenComments(null);
        setError((cause as Error).message);
      });
  }

  /** Only an explicit chip deletion drops the last copy's payload. */
  function dropDeletedAttachments(deletedText: string, text: string) {
    const remaining = attachmentsRef.current.filter(({ reference }) =>
      !reference || !deletedText.includes(reference) || text.includes(reference),
    );
    if (remaining.length === attachmentsRef.current.length) return;
    setAttachments(remaining);
    if (!remaining.some((item) => item.reference)) imageCounterRef.current = 0;
  }

  /** A paste replaces the selection, chips included, as typing does. */
  function deleteComposerSelection(input: ComposerEditorElement) {
    const start = input.selectionStart ?? 0;
    const end = input.selectionEnd ?? start;
    if (start === end) return;
    const text = input.value.slice(0, start) + input.value.slice(end);
    dropDeletedAttachments(input.value.slice(start, end), text);
    setPrompt(text);
    input.setSelectionRange(start, start);
  }

  function handlePaste(event: ReactClipboardEvent<ComposerEditorElement>) {
    // Media paste (screenshots, copied pictures, a clip) — works on web and in
    // the iOS/Android WKWebView, which surface pasted media as clipboard files.
    // The gateway's own list is the authority; this only keeps text out.
    const mediaFiles = Array.from(event.clipboardData.files).filter(
      (file) => file.type.startsWith('image/') || isVideoMediaType(file.type),
    );
    if (mediaFiles.length) {
      event.preventDefault();
      deleteComposerSelection(event.currentTarget);
      void addBrowserFiles(mediaFiles);
      return;
    }

    const content = event.clipboardData.getData('text/plain').replace(/\r\n?/g, '\n');
    if (!content || !shouldCollapsePaste(content)) return;
    event.preventDefault();

    const id = ++pasteCounterRef.current;
    const paste = createComposerPaste(id, content);
    const input = event.currentTarget;
    deleteComposerSelection(input);
    const { text, caret } = insertPasteReference(input, paste, attachmentsRef.current);
    setPastes((current) => new Map(current).set(id, paste));
    setPrompt(text);
    input.setSelectionRange(caret, caret);
  }

  // The composer shows a long paste as its token. Copy and cut carry the pasted text.
  function handleComposerCopy(event: ReactClipboardEvent<ComposerEditorElement>) {
    const input = event.currentTarget;
    const start = input.selectionStart ?? 0;
    const end = input.selectionEnd ?? start;
    const selected = input.value.slice(start, end);
    const copied = expandPastePlaceholders(selected, pastes);
    if (copied === selected) return;
    event.preventDefault();
    event.clipboardData.setData('text/plain', copied);
    if (event.type !== 'cut') return;
    setPrompt(`${input.value.slice(0, start)}${input.value.slice(end)}`);
    input.setSelectionRange(start, start);
  }

  async function toggleVoice(press?: Promise<boolean>) {
    if (liveVoiceActive || voiceAcquisitionRef.current || voiceHandoffRef.current) return;
    if (isVoiceElsewhere) {
      setComposerNotice('Hands-free voice is live in another session. End it before you use the microphone here.');
      return;
    }
    setVoiceRequested(true);
    setComposerNotice(null);

    if (recordingRef.current) {
      await finishVoice();
      return;
    }

    if (pendingVoiceRef.current) {
      // A new recording would overwrite the only outbox slot for this session.
      setComposerNotice('Retrying your saved recording before starting another.');
      await retryPendingVoice();
      return;
    }
    if (voiceModel?.status === 'downloading') {
      setComposerNotice('Voice model is still downloading — dictation starts when it lands.');
      return;
    }

    // The microphone is acquired FIRST, inside the press's own user-gesture
    // window. iOS/WKWebView only honours getUserMedia + AudioContext.resume()
    // there; probing the model first put a network round trip in between, and
    // the context then came up suspended — onaudioprocess never fired, the WAV
    // was silence, and the empty transcript looked like a dead button. That
    // round trip is slowest exactly while a turn streams, which is when this
    // was reported.
    const operation = { cancelled: false };
    const visit = voiceVisitRef.current;
    dictatedRef.current = false;
    setVoiceTranscribed(false);
    setVoicePreview('');
    voiceAcquisitionRef.current = operation;
    setVoiceStarting(true);
    let recording: WavRecording | null = null;
    readingRef.current = {};
    let socket: DictationSocket | undefined;
    const streamPreview = async (pcm: Int16Array, offset: number, signal: AbortSignal) => {
      const reading = readingRef.current;
      await acquisition;
      const stale = () => signal.aborted || operation.cancelled || visit !== voiceVisitRef.current || reading !== readingRef.current;
      if (!reading || stale()) return;
      if (!socket) throw new Error('Use the selected speech provider');
      const text = await socket.preview(pcm, offset);
      // An unchanged reading belongs to the earliest samples that produced it.
      if (!text || stale() || text === reading.words) return;
      reading.bytes = 44 + (offset + pcm.length) * 2;
      reading.words = text;
      setVoicePreview(text);
    };
    const decode = async (wav: Blob, signal: AbortSignal, preview: boolean) => {
      const reading = readingRef.current;
      // Frames can arrive while the voice model is still being checked.
      await acquisition;
      const stale = () => signal.aborted || operation.cancelled || visit !== voiceVisitRef.current;
      if (stale()) throw new DOMException('Dictation ended', 'AbortError');
      if (socket && preview) return;
      const engine = await chosenAsrEngine(capabilities);
      const transcript = socket ? await socket.finish(wav) : await client.transcribeVoice(sid, wav, { signal, engine });
      if (stale()) throw new DOMException('Dictation ended', 'AbortError');
      const words = transcript.text.trim();
      if (preview) {
        if (words) {
          if (!reading || reading !== readingRef.current) return;
          reading.bytes = wav.size;
          reading.words = words;
          setVoicePreview(words);
        }
        return;
      }
      if (!words && reading?.pending) {
        await reading.pending.catch(() => undefined);
        if (stale()) throw new DOMException('Dictation ended', 'AbortError');
      }
      // Rejecting keeps this audio in DictationBuffer for a longer decode or Stop.
      if (!words && transcript.speechDetected) {
        if (!socket) throw new Error('Speech detected without words.');
        setComposerNotice({ message: 'Speech detected. The transcript may be incomplete.', recording: wav });
      }
      // Only reuse words fully covered by this PCM segment.
      const fallback = reading?.bytes && reading.bytes <= wav.size ? reading.words : '';
      appendDictation(words || fallback || '');
      readingRef.current = {};
      setVoicePreview('');
    };
    const acquire = async () => {
      recording = await startWavRecording({
        waitForInput: true,
        onPending: (wav) => savePendingVoice(voiceMailboxId, wav),
        onStream: (pcm, offset, signal) => {
          const pending = streamPreview(pcm, offset, signal);
          if (readingRef.current) readingRef.current.pending = pending;
          return pending;
        },
        onPreview: (wav, signal) => {
          const pending = decode(wav, signal, true);
          if (readingRef.current) readingRef.current.pending = pending;
          return pending;
        },
        onSegment: (wav, signal) => decode(wav, signal, false),
        // The mic can die without ending the turn: suspension, a call, another
        // app. Close the sentence on the spot instead of leaving a recorder
        // nobody will ever stop.
        onInterrupted: (reason) => {
          if (!operation.cancelled) void finishVoiceRef.current({ notice: reason });
        },
      });
      // Capture locally from press, but only a tap may send audio to the gateway.
      if (press && !(await press)) operation.cancelled = true;
      if (operation.cancelled) return;
      // A gateway we cannot REACH is not a reason to refuse dictation: capture,
      // resampling and WAV encoding are entirely local, and the result queues in
      // the voice outbox until the link is back. Only a gateway that ANSWERS
      // "not ready" can stop a recording.
      let model = voiceModel;
      if (model?.status !== 'ready') {
        let reachable = true;
        try {
          const engine = await chosenAsrEngine(capabilities);
          if (operation.cancelled) return;
          model = await client.voiceModel({ start: true, engine });
          if (operation.cancelled) return;
          setVoiceModel(model);
        } catch {
          reachable = false;
        }
        if (operation.cancelled) return;
        if (!reachable) {
          setComposerNotice(
            'Gateway unreachable — recording anyway; it transcribes once it answers.',
          );
        } else if (model && model.status !== 'ready') {
          setComposerNotice(
            model.status === 'downloading'
              ? 'Downloading the voice model — dictation starts when it lands.'
              : model.status === 'failed'
                ? `Voice model failed${model.error ? ` · ${model.error}` : ''}`
                : 'Voice model is not ready yet.',
          );
          return;
        }
      }
      if (operation.cancelled) return;
      const engine = await chosenAsrEngine(capabilities) ?? model?.engine ?? capabilities?.features.voice.selected;
      if (operation.cancelled) return;
      if (engine === 'gigaam-local') {
        socket = new DictationSocket(() => client.openDictation(sid));
      }
      recordingRef.current = { ...recording, socket };
      recordingMailboxRef.current = voiceMailboxId;
      recording = null;
      setVoicePhase('recording');
    };
    const acquisition = acquire()
      .catch((cause: unknown) => {
        if (!operation.cancelled) {
          setVoicePhase('idle');
          setComposerNotice((cause as Error).message);
        }
      })
      .then(() => recording?.cancel())
      .finally(() => {
        if (voiceAcquisitionRef.current === operation) voiceAcquisitionRef.current = null;
        if (voiceMountedRef.current) setVoiceStarting(false);
      });
    trackDictationAudio(acquisition);
    await acquisition.catch(() => {
      if (!operation.cancelled) setComposerNotice('Microphone cleanup failed. Try again.');
    });
  }

  function showSendRefusal(cause: unknown) {
    if (!isArchivedRefusal(cause)) {
      setError((cause as Error).message);
      return;
    }
    // A refusal gives no timestamp. Keep the draft hidden while we read the row.
    setRefusedDraft(draftMessageId);
    setUnarchiveError(null);
    const visit = intakeGenerationRef.current;
    const revision = ++archiveRevisionRef.current;
    void client.session(sid).then((row) => {
      if (visit !== intakeGenerationRef.current || revision !== archiveRevisionRef.current) return;
      setSession(row);
      setRefusedDraft(null);
    }, () => {
      // The footer still offers Unarchive offline.
    });
  }

  // Unarchive is the way back to work: the gateway answers the row it stamped.
  async function unarchive() {
    const visit = intakeGenerationRef.current;
    setUnarchiving(true);
    setUnarchiveError(null);
    await client.setSessionArchived(sid, false).then((row) => {
      if (visit !== intakeGenerationRef.current) return;
      archiveRevisionRef.current += 1;
      setSession(row);
      setRefusedDraft(null);
    }).catch((cause: unknown) => {
      if (visit === intakeGenerationRef.current) setUnarchiveError({ key: draftMessageId, message: (cause as Error).message });
    }).finally(() => {
      setUnarchiving(false);
    });
  }

  async function send() {
    // iOS may commit an autocorrection into the native textarea before React has
    // delivered the matching change event. Read the control at the press boundary
    // so the turn carries the text the operator can actually see.
    const authoredRequest = (composerRef.current?.value ?? prompt).trim();
    const ownedAttachments = referencedAttachments(
      composerRef.current?.value ?? prompt,
      attachmentsRef.current,
    );
    const request =
      expandPastePlaceholders(authoredRequest, pastes) ||
      (ownedAttachments.length ? 'Please inspect the attached file(s).' : '');
    // The fallback exists only to give the model a non-blank turn. The transcript
    // shows what the human actually authored: for attachment-only turns, the media.
    const displayRequest = collapsePastePlaceholders(authoredRequest, pastes);
    // Saved app comments go with the message, and may be all that it holds.
    const comments = pendingComments;
    const sentComments = comments.map(({ view_id, node_id, thread_id, reference }) => ({
      view_id,
      node_id,
      thread_id,
      ...(authoredRequest.includes(reference) ? { reference } : {}),
    }));
    if (inVoice || (!request && !comments.length) || voicePhase !== 'idle' || nativeBusy || isArchived) return;
    if (ownedAttachments.some((file) => file.native_input &&
      !currentRecorder?.inputs.has(isVideoMediaType(file.media_type) ? 'video' : 'audio'))) {
      setComposerNotice('Choose a model that supports the attached recording.');
      return;
    }

    const [command = '', ...argParts] = authoredRequest.split(/\s+/);
    const args = argParts.join(' ');

    const visit = intakeGenerationRef.current;
    const submitEnded = (id: string) => endedTurnIdsRef.current.has(id) ||
      cachedTerminalTurn(client.base, sid, id) || settledTurnRow(turnsRef.current, id);

    if (command === '/sessions') {
      setPrompt('');
      onBack();
      return;
    }

    if (command === '/new-session') {
      setPrompt('');
      setError(null);
      setRunning(true);
      const attempt =
        newSessionAttemptRef.current?.request === authoredRequest
          ? newSessionAttemptRef.current
          : {
              request: authoredRequest,
              createKey: `companion:${randomUuid()}`,
              turnKey: `companion:${randomUuid()}`,
            };
      newSessionAttemptRef.current = attempt;
      const start = async () => {
        let createdId = attempt.sid;
        if (!createdId) {
          // Start in THIS session's project, as the TUI command does. Without a root,
          // the gateway used its own launch folder, which can be another project.
          const origin = session ?? (await client.session(sid));
          const created = await client.createSession({
            channel: 'web',
            root: projectPath(origin) || undefined,
            idempotencyKey: attempt.createKey,
          });
          createdId = created.id;
          // The message belongs to the session that the gateway answered with, also on a retry.
          attempt.sid = createdId;
        }
        if (args) await client.submitTurn(createdId, args, { idempotencyKey: attempt.turnKey });
        newSessionAttemptRef.current = null;
        onOpenSession(createdId, true);
      };
      await start().catch((cause: unknown) => {
        setPrompt(request);
        setError((cause as Error).message);
      });
      setRunning(false);
      return;
    }

    const pendingAttachments = ownedAttachments;
    const pendingPastes = pastes;
    const sent: GatewayAttachment[] = pendingAttachments;
    // A queue row shrinks the viewport. At the live edge, follow that resize
    // immediately rather than blocking its correction with a smooth scroll.
    const enqueue = running || runningTurn || queued.length;
    if (enqueue && scrollRef.current && isAtBottom(scrollRef.current)) pinToEnd();
    else setSubmitScrollRequest((request) => request + 1);
    if (enqueue) {
      setAttachments([], pendingAttachments);
      setPrompt('');
      setPastes(new Map());
      setComposerNotice(null);
      setSlashDismissed(false);
      setError(null);
      const previous = runningTurnRef.current;
      const checkAttach = subscriptions.recovery(sid)?.beginSubmit() ?? (() => undefined);
      const standIn: QueuedTurn = {
        turnId: `sending:${++sendingQueuedCountRef.current}`,
        request: authoredRequest,
        preview: displayRequest,
        attachments: sent.map((attachment) => ({
          filename: attachment.filename,
          mediaType: attachment.media_type,
          sizeLabel: '',
        })),
        sending: true,
      };
      const dropStandIn = () => setSendingQueued((current) => current.filter((row) => row.turnId !== standIn.turnId));
      setSendingQueued((current) => [...current, standIn]);
      const send = async () => {
        const submitted = await client.submitTurn(sid, request, {
          displayRequest,
          attachments: sent,
          comments: sentComments,
        }).catch((cause: unknown) => {
          dropStandIn();
          throw cause;
        });
        if (visit !== intakeGenerationRef.current) return;
        if (comments.length) hideComments(comments);
        const queuedId = submitted.turn_id;
        const proof = checkAttach(queuedId);
        // A queued row keeps its stand-in until the gateway's own frame or read names it.
        if (!isQueuedSubmission(submitted) || proof === 'removed' || queueDeltasRef.current.has(queuedId)) dropStandIn();
        else
          setSendingQueued((current) =>
            current.map((row) => (row.turnId === standIn.turnId ? { ...row, boundId: queuedId } : row)),
          );
        if (proof === 'removed' && isQueuedSubmission(submitted)) return;
        rememberSent(queuedId, sent);
        // Keep the AUTHORED shape (raw text, pastes, image bytes) so a cancel can
        // hand it straight back to the composer instead of losing it with the
        // backlog the gateway drops.
        rememberQueued(queuedId, {
          request: authoredRequest,
          attachments: pendingAttachments,
          pastes: pendingPastes,
        });
        // The gateway can start the send instead of queuing it. Do not replace a
        // turn that the stream has already shown, or a rail that changed owners.
        const current = runningTurnRef.current;
        const sameOwner = current === previous || (!!previous?.id && current?.id === previous.id);
        if (!isQueuedSubmission(submitted) && sameOwner && current?.id !== queuedId && !proof && !submitEnded(queuedId)) {
          setRunning(true);
          const started: RunningTurn = {
            id: queuedId,
            request: displayRequest,
            answer: '',
            iterations: [],
            startedAt: Date.now(),
            status: 'running',
            attachments: sent.length ? sent : undefined,
          };
          runningTurnRef.current = started;
          setRunningTurn(started);
        }
        if (composerRef.current?.value === '' && !attachmentsRef.current.length) {
          imageCounterRef.current = 0;
          recordComposerDraft('');
        }
      };
      await send().catch((cause: unknown) => {
        if (visit !== intakeGenerationRef.current) return;
        restoreComposerImages(authoredRequest, pendingAttachments, true);
        setPastes((current) => new Map([...pendingPastes, ...current]));
        showSendRefusal(cause);
        requestAnimationFrame(() => composerRef.current?.focus());
      }).finally(() => checkAttach());
      return;
    }

    setAttachments([], pendingAttachments);
    setPrompt('');
    setPastes(new Map());
    setComposerNotice(null);
    setSlashDismissed(false);
    setError(null);
    setRunning(true);
    // Mirrored into the ref in the same breath. The ref is what every async
    // path — `settle`, the reconcile tick, the liveness probe — reads to know
    // WHICH turn is on the rail, and leaving it behind is how a terminal frame
    // for the PREVIOUS turn reached a screen whose ref still said nothing was
    // live at all.
    setHidePendingPrompt(false);
    let optimistic: RunningTurn = {
      request: displayRequest,
      answer: '',
      iterations: [],
      startedAt: Date.now(),
      status: 'running',
      attachments: sent.length ? sent : undefined,
    };
    runningTurnRef.current = optimistic;
    setRunningTurn(optimistic);

    const checkAttach = subscriptions.recovery(sid)?.beginSubmit() ?? (() => undefined);
    submitsInFlightRef.current += 1;
    await client
      .submitTurn(sid, request, {
          displayRequest,
          attachments: sent,
          comments: sentComments,
          onUploadProgress: (percent) =>
            updateRunningTurn((turn) => {
              if (turn !== optimistic || turn.upload?.percent === percent) return turn;
              optimistic = { ...turn, upload: { percent } };
              return optimistic;
            }),
      })
      .then((submitted) => {
        if (visit !== intakeGenerationRef.current) return;
        if (comments.length) hideComments(comments);
        const submittedId = submitted.turn_id;
        const proof = checkAttach(submittedId);
        if (proof !== 'removed') rememberSent(submittedId, sent);
        if (isQueuedSubmission(submitted)) {
          // The gateway QUEUED us: a turn started between our liveness read and this
          // POST (another channel, or a queued row draining). A queued message is
          // the tray's alone, so the optimistic bubble goes — left up it showed the
          // message as SENT while the same text sat in the tray, on top of a rail it
          // had already taken from the turn actually running.
          if (proof !== 'removed') {
            rememberQueued(submittedId, {
              request: authoredRequest,
              attachments: pendingAttachments,
              pastes: pendingPastes,
            });
          }
          if (runningTurnRef.current === optimistic) {
            updateRunningTurn(() => null);
            setRunning(false);
          }
        } else if (runningTurnRef.current === optimistic) {
          // Only the optimistic rail belongs to the reply. A live frame owns its ID.
          const ended = !!submitEnded(submittedId);
          updateRunningTurn(() => ended ? null : { ...optimistic, id: submittedId, upload: undefined });
          setRunning(!ended);
        }
        if (composerRef.current?.value === '' && !attachmentsRef.current.length) {
          imageCounterRef.current = 0;
          recordComposerDraft('');
        }
      })
      .catch((cause: unknown) => {
        if (visit !== intakeGenerationRef.current) return;
        if (runningTurnRef.current === optimistic) {
          setRunning(false);
          updateRunningTurn(() => null);
        }
        restoreComposerImages(authoredRequest, pendingAttachments, true);
        setPastes((current) => new Map([...pendingPastes, ...current]));
        showSendRefusal(cause);
        requestAnimationFrame(() => composerRef.current?.focus());
      }).finally(() => {
        checkAttach();
        submitsInFlightRef.current -= 1;
      });
  }

  // Cancel is "stop", not "stop and then run the rest": the gateway terminally drops
  // every turn queued BEFORE a user cancel and mirrors each drop back as a
  // `turn.queued.deleted` with reason `cancelled`. `restoreCancelledQueued` is the
  // ONE place that puts those words back in the composer; the local pass below only
  // gets there first (and carries this device's pastes and image bytes).

  async function cancel() {
    // One stop is one stop. A second press (button re-tap, Escape) while the
    // request is in flight would re-announce a state the transcript is already
    // showing as "Vis is cancelling".
    if (runningTurnRef.current?.cancelling) return;
    // Snapshot BEFORE the request: every row queued from here on is the opposite
    // intent ("stop that, run THIS"), survives the drop server-side and drains on
    // its own — stealing it into the composer would send it twice.
    const backlog = queued;

    updateRunningTurn((turn) => {
      const next = turn ? { ...turn, cancelling: true, progress: undefined } : turn;
      return next;
    });
    const stop = async () => {
      // Prefer the id-addressed route: the turn id every channel learns from
      // `turn.started` needs no ownership proof, and it survives a reload that
      // forgot which correlation id this client submitted under.
      const liveTid = runningTurnRef.current?.id;
      const outcome = liveTid
        ? await client.cancelTurn(sid, liveTid)
        : await client.cancelCurrentTurn(sid);
      if (outcome && 'accepted' in outcome && outcome.accepted === false) {
        updateRunningTurn((turn) => {
          if (!turn || turn.id !== liveTid) return turn;
          const next = { ...turn, cancelling: false };
          return next;
        });
        subscriptions.refreshSession(sid);
        return;
      }
      // The gateway dropped these rows when it accepted the stop. Take them out of the
      // tray with their text, so the words never show in two places at once. A row
      // whose image bytes this client never held comes back through the
      // `turn.queued.deleted` frame instead, which carries them.
      const restored = new Set(backlog.map((row) => row.turnId));
      for (const row of backlog) {
        if (
          !row.attachments.length ||
          authoredQueueRef.current.has(row.turnId) ||
          client.cachedSentAttachments(sid, row.turnId)?.length
        ) {
          restoreCancelledQueued(row.turnId, row.request);
        }
        noteQueueDelta(row.turnId, null);
      }
      if (restored.size) setQueued((current) => current.filter((item) => !restored.has(item.turnId)));
      requestAnimationFrame(() => composerRef.current?.focus());
    };
    await stop().catch((cause: unknown) => {
      // The stop never landed, so the affordance has to come back.
      updateRunningTurn((turn) => {
        const next = turn ? { ...turn, cancelling: false } : turn;
        return next;
      });
      setError((cause as Error).message);
    });
  }

  useEffect(() => {
    cancelRef.current = () => void cancel();
  });

  function handleDisclosureClick(event: ReactMouseEvent<HTMLDivElement>) {
    const target = event.target;
    const viewport = scrollRef.current;
    if (!(target instanceof Element) || !viewport) return;

    const disclosure = target.closest('summary, [data-disclosure-toggle]');
    if (!disclosure || !viewport.contains(disclosure)) return;

    // A body under its toggle opens downward; see `disclosureAnchor`.
    const anchor = disclosureAnchor(viewport, disclosure);
    const anchorTop = anchor.getBoundingClientRect().top;
    followingRef.current = false;
    // The transcript observer holds its own reading anchor while the body slides. One read
    // before a running turn grew is stale, and its first correction undid `preserveAnchor`.
    correctedTopRef.current = -1;
    captureScrollAnchor();
    correctedTopRef.current = viewport.scrollTop;
    if (disclosureScrollFrameRef.current !== null) {
      window.cancelAnimationFrame(disclosureScrollFrameRef.current);
    }

    const preserveAnchor = () => {
      const activeViewport = scrollRef.current;
      if (!activeViewport || !anchor.isConnected) return;
      const shift = anchor.getBoundingClientRect().top - anchorTop;
      if (Math.abs(shift) > 0.5) activeViewport.scrollTop += shift;
    };

    // Keep the anchor for two frames, and for every frame of a body still in motion.
    const settle = (frames: number) => {
      disclosureScrollFrameRef.current = window.requestAnimationFrame(() => {
        disclosureScrollFrameRef.current = null;
        preserveAnchor();
        if (frames > 1 || (disclosure.isConnected && isDisclosureMoving(disclosure))) {
          settle(frames - 1);
          return;
        }
        const activeViewport = scrollRef.current;
        if (!activeViewport) return;
        followingRef.current = isAtBottom(activeViewport);
        syncJump();
      });
    };
    settle(2);
  }

  // Measure before the keyboard takes space from the transcript.
  // A reader in history keeps their position.
  function pinBeforeComposerGrowth() {
    const viewport = scrollRef.current;
    if (!viewport) return;
    if (!followingRef.current && !isAtBottom(viewport)) return;
    pinToEnd();
  }

  function handleScroll() {
    // Scroll fires faster than the screen can paint. Batch its geometry reads and
    // anchor scan into one frame to avoid forcing repeated transcript layouts.
    if (scrollMetricsFrameRef.current !== null) return;
    scrollMetricsFrameRef.current = window.requestAnimationFrame((now) => {
      scrollMetricsFrameRef.current = null;
      anchorFrameRef.current = -1;
      const viewport = scrollRef.current;
      if (!viewport) return;
      // Rotation owns the scroll position through its terminal anchor restore.
      // A stale scroll event from a reflow must not change following or overwrite
      // the snapshot while that transaction is pending.
      if (isViewportRotating() || rotationRestorePendingRef.current) return;
      checkEarlierRef.current?.();
      // The one opening correction has already happened; subsequent scroll events
      // belong to the reader and are measured normally — but only the ones that
      // MOVED the scroller. A scroll event that finds it on the same pixel as the
      // last one reports the transcript growing underneath a position this screen
      // already owns, and while a session opens history lands every frame: the
      // measurement then answers "not at the bottom" about a scroller our own pin
      // put at the end, drops `followingRef` and vetoes every later catch-up.
      // Measured on a 46 373 px transcript, the session opened 6 917 px above its
      // newest turn with "↓ Latest" painted over the composer.
      const previousTop = seenTopRef.current;
      const previousBottom = seenBottomRef.current;
      // ...and the lowest end since, including the dips only the observers caught.
      // Consumed and re-armed on every measurement, echo or not: the baseline below
      // moves with it.
      const lowestEnd = lowestEndRef.current < 0 ? bottomOf(viewport) : lowestEndRef.current;
      lowestEndRef.current = bottomOf(viewport);
      const layoutChanged = layoutChangedRef.current || bottomOf(viewport) !== previousBottom;
      layoutChangedRef.current = false;
      const settled = isCorrectionEcho(viewport, previousTop);
      seenTopRef.current = viewport.scrollTop;
      seenBottomRef.current = bottomOf(viewport);
      if (settled) return;
      // A move UP that no reader input can account for, made while the layout under
      // it changed, is the browser clamping the scroller to an end that dipped — often
      // for one forced layout inside a commit, which no observer above ever sees. Read
      // as a retreat, it dropped the follow as a running session opened, leaving its
      // live row under the fold and every later flush unfollowed, and again when a
      // finished turn handed over to its persisted row. Nobody moved: the follow
      // stands, and a reader following the end is put back on it.
      if (viewport.scrollTop < previousTop && layoutChanged && !readerMayBeScrolling()) {
        if (followingRef.current && !submitScrollActiveRef.current && followEnd(viewport)) {
          correctedTopRef.current = viewport.scrollTop;
          seenTopRef.current = viewport.scrollTop;
          seenBottomRef.current = bottomOf(viewport);
        }
        syncJump();
        captureScrollAnchor();
        anchorFrameRef.current = now;
        return;
      }
      // The bottom tolerance only helps a downward gesture ARRIVE at a live end.
      // An upward gesture means “hold this line”, even when it moved less than
      // that tolerance; leaving follow armed there lets the next stream flush
      // snap the scroller straight back after gesture ownership expires.
      const readerOwns = readerOwnsScroll();
      // Native WebKit momentum can outlive touchcancel and the gesture grace. A real
      // upward move still proves retreat; the end-aware reading excludes a clamp.
      const readerRetreated = readerRetreatedFrom(
        viewport,
        previousTop,
        previousBottom,
        lowestEnd,
      );
      // The same clamp read from the other side. Content that LEAVES can only
      // carry the reader TOWARDS the end, and arriving there is something a
      // reader DOES: a position handed to them by a transcript shrinking under
      // their eyes is not an arrival. Counting it as one re-armed the follow on
      // someone reading the middle of the turn that had just finished, and the
      // next catch-up took them to its last line — BLO-170, once per turn.
      const endCameUp = endCameUpToReader(viewport, previousTop, previousBottom, lowestEnd);
      // Being at the end IS following; leaving it is only ever the reader's own
      // doing. `reader-gesture.ts` is the one place that knows the difference,
      // and a scroll event raised by growth, by a clamp or by one of this
      // screen's own catch-ups carries no intent: measuring it cleared the
      // follow on a scroller our own pin had put at the end, and from then on
      // every later catch-up was vetoed.
      // The end that counts is the one they were reaching for; see the ref.
      if (
        viewport.scrollHeight - viewport.scrollTop - viewport.clientHeight >
        viewport.clientHeight
      )
        aimedEndRef.current = viewport.scrollHeight;
      if (readerRetreated) followingRef.current = false;
      // An arrival the reader did not make decides NOTHING: a clamp carries no
      // intent either way, so a follow that was already on survives it and one
      // that was off is not switched on under someone reading further up.
      else if (arrivedAtEnd(viewport, aimedEndRef.current)) {
        if (!endCameUp) followingRef.current = true;
      } else if (readerOwns) followingRef.current = false;
      if (!restoring && followingRef.current && isAtBottom(viewport)) writeParked(placeKey, null);
      syncJump();
      // Keep the rotation anchor fresh: iOS can deliver the orientation signal
      // AFTER the reflow, and by then the top-most turn is already unreadable.
      // Scrolls during a rotation are the reflow's own, never the reader's.
      if (!isViewportRotating()) {
        captureScrollAnchor();
        if (!restoring && !followingRef.current && !outlineGlidingRef.current &&
            !isCorrectionEcho(viewport, correctedTopRef.current)) {
          savePlace(placeKey, viewport, transcriptRef.current, scrollAnchorRef.current?.el);
        }
        anchorFrameRef.current = now;
      }
    });
  }

  // ESCAPE STOPS THE TURN ONLY WHEN NOTHING ABOVE THE SCREEN WANTS IT. Reported: Escape
  // in the session search, opened while a turn ran, stopped the turn and left the dialog
  // open. A dialog, a sheet or an opened artifact owns the key while it is up, and so
  // does a control that already answered it, such as a picker or the composer's menus.
  // The layer is read in the capture phase, as the key arrives, because a dialog's own
  // listener can take the dialog down before this one runs.
  // A subagent session has no stop: the stop of its leader also stops it.
  const stopsTurn = running && session?.agent?.role !== 'subagent';
  useEffect(() => {
    if (!isActive || !stopsTurn) return;
    let forLayer: KeyboardEvent | null = null;
    const onKeyArrives = (event: KeyboardEvent) => {
      forLayer = event.key === 'Escape' && isLayerUp() ? event : null;
    };
    const onKeyDown = (event: KeyboardEvent) => {
      if (event.key !== 'Escape' || event.defaultPrevented || event === forLayer) return;
      event.preventDefault();
      cancelRef.current();
    };
    window.addEventListener('keydown', onKeyArrives, true);
    window.addEventListener('keydown', onKeyDown);
    return () => {
      window.removeEventListener('keydown', onKeyArrives, true);
      window.removeEventListener('keydown', onKeyDown);
    };
  }, [stopsTurn, isActive]);

  const slashText = prompt.trimStart();
  const slashOpen =
    !slashDismissed &&
    slashText.startsWith('/') &&
    !slashText.startsWith('//') &&
    !slashText.includes('\n');
  const slashQuery = slashText.toLowerCase();
  const slashMatches = slashOpen
    ? slashCommands.filter((command) => slashCommandMatches(command, slashQuery))
    : [];
  const selectedSlash = slashMatches[Math.min(slashIndex, Math.max(0, slashMatches.length - 1))];

  function completeSlash(command: SlashCommand) {
    const noArgs = command.name === '/sessions';
    const completed = command.name + (noArgs ? '' : ' ');
    setPrompt(completed);
    setSlashIndex(0);
    setSlashDismissed(noArgs);
    requestAnimationFrame(() => {
      const element = composerRef.current;
      if (!element) return;
      // Park the caret at the end of the completed command. Mirrors completeFile:
      // without this, iOS keeps the native selection where "/" was (inside the
      // freshly written word), so the virtual keyboard fires autocorrect and
      // inserts at the wrong spot when a command is tapped rather than Enter-ed.
      element.setSelectionRange(completed.length, completed.length);
      setCaret(completed.length);
    });
  }

  // `@` file-mention picker — the SAME fuzzy index the TUI composer uses,
  // served by GET /v1/sessions/:sid/suggest. The trigger smarts live here (never
  // the gateway), so a literal `@@` is never endangered.
  const caretPos = Math.min(caret, prompt.length);
  const fileMention = !slashOpen ? fileMentionAt(prompt.slice(0, caretPos)) : null;
  const fileOpen = fileMention !== null && !fileDismissed;
  const fileQuery = fileMention?.query ?? '';
  const fileMatches = fileOpen ? fileSuggestions : [];
  const selectedFile = fileMatches[Math.min(fileIndex, Math.max(0, fileMatches.length - 1))];

  useEffect(() => {
    // `fileMatches` above already renders nothing while the menu is closed, so
    // this effect never has to clear suggestion state.
    if (!fileOpen) return;
    const controller = new AbortController();
    const timer = window.setTimeout(() => {
      void client
        .suggestFiles(sid, fileQuery, controller.signal)
        .then((rows) => setFileSuggestions(rows))
        .catch(() => {
          /* keep the last rows on a transient failure */
        });
    }, 90);
    return () => {
      controller.abort();
      window.clearTimeout(timer);
    };
  }, [client, sid, fileOpen, fileQuery]);

  function completeFile(path: string) {
    const textarea = composerRef.current;
    const spliced = applyFileMention(
      textarea?.value ?? prompt,
      textarea?.selectionStart ?? caretPos,
      path,
    );
    setPrompt(spliced.text);
    setFileIndex(0);
    setFileDismissed(true);
    requestAnimationFrame(() => {
      const element = composerRef.current;
      if (element?.value !== spliced.text) return;
      element.setSelectionRange(spliced.caret, spliced.caret);
      setCaret(spliced.caret);
    });
  }

  const pasteMarkers = new Set(prompt.match(/\[Pasted #\d+: [^\]]*\]/g));
  const activePastes = Array.from(pastes.values()).filter((paste) => pasteMarkers.has(paste.token));
  // A picture or paste whose marker is in the text is a chip there; only the rest stay on the shelf.
  const promptImages = new Set(prompt.match(/\[IMAGE #\d+\]/g));
  const isChip = (attachment: PendingAttachment) =>
    Boolean(attachment.reference && promptImages.has(attachment.reference) && attachment.media_type.startsWith('image/'));
  const composerMarks: ComposerMark[] = [
    ...Array.from(fileReferences(prompt), ({ token, path }): ComposerMark => ({ kind: 'file', token, name: path })),
    ...attachments.filter(isChip).map((attachment): ComposerMark => ({
      kind: 'image',
      id: attachment.id,
      token: attachment.reference ?? '',
      name: attachment.filename,
      src: attachment.previewUrl,
    })),
    ...activePastes.map((paste): ComposerMark => ({
      kind: 'paste',
      id: paste.id,
      token: paste.token,
      name: designLabel(paste.token) ?? `pasted block ${paste.id}`,
    })),
  ];
  const shelvedAttachments = attachments.filter((attachment) => !isChip(attachment));
  // provider@label/model when the provider has several accounts: the account the session runs on.
  const modelLabel = routeText(modelPref?.model ? modelPref : defaultPref, modelFleet) ?? selectedModel;
  const speedValue = speedCycle?.value ?? (typeof codexSpeedAvailable?.value === 'string'
    ? codexSpeedAvailable.value
    : codexSpeedAvailable?.enabled ? 'fast' : 'normal');
  const verbosityValue = verbosityCycle?.value ?? (typeof verbosityAvailable?.value === 'string'
    ? verbosityAvailable.value
    : 'default');
  const hasVerbosity = !!verbosityAvailable?.choices?.length;
  const responseControls: ComposerResponseControlsModel = {
    model: {
      value: modelLabel ?? 'model',
      title: modelLabel ?? 'Change provider and model',
      mark: modelProvider ? <ProviderMark provider={modelProvider} /> : undefined,
      choose: (anchor) => {
        // iOS keeps a focused textarea's caret above the model sheet even though
        // the sheet covers the composer. Dismiss its keyboard before opening it.
        const editor = composerRef.current;
        modelSelection.current = editor && editor.ownerDocument.activeElement === editor
          ? { start: editor.selectionStart, end: editor.selectionEnd }
          : null;
        editor?.blur();
        setRouterAnchor(anchor);
        setRouterOpen(true);
      },
      follow: setRouterAnchor,
    },
    reasoning: !reasoningPick
      ? undefined
      : reasoningPick.setting.id === 'reasoning_level'
        ? {
            label: reasoningPick.setting.label,
            value: reasoningLevel,
            busy: reasoningBusy,
            cycle: () =>
              cycleReasoning(reasoningPick.setting, reasoningPick.choices, reasoningLevel),
          }
        : {
            label: reasoningPick.setting.label,
            value: reasoningLevel,
            choices: reasoningPick.choices,
            busy: reasoningBusy,
            choose: (value: string) => chooseReasoning(reasoningPick.setting, value),
          },
    verbosity:
      verbosityAvailable && hasVerbosity
        ? {
            label: verbosityAvailable.label,
            value: verbosityValue,
            busy: Boolean(verbosityCycle),
            cycle: () => cycleResponseControl('verbosity', verbosityAvailable, setVerbosity),
          }
        : undefined,
    thinking: thinkingSummaryAvailable
      ? {
          enabled: thinkingSummaryAvailable.enabled ?? true,
          busy: false,
          toggle: () =>
            flipSwitch(
              thinkingSummaryAvailable,
              thinkingSummaryAvailable.enabled ?? true,
              setThinkingSummary,
            ),
        }
      : undefined,
    speed: codexSpeedAvailable
      ? {
          label: 'Speed',
          value: speedValue,
          busy: Boolean(speedCycle),
          cycle: () => codexSpeedAvailable.type === 'boolean'
            ? flipSwitch(codexSpeedAvailable, codexSpeedAvailable.enabled ?? false, setCodexSpeed)
            : cycleResponseControl('codex_fast_mode', codexSpeedAvailable, setCodexSpeed),
        }
      : undefined,
  };
  const isSwitch = codexSpeedAvailable?.type === 'boolean';
  const speedKnob: PickerKnob | null = codexSpeedAvailable ? {
    id: 'speed',
    label: 'Speed',
    value: speedValue,
    choices: isSwitch ? ['normal', 'fast'] : codexSpeedAvailable.choices ?? [],
    busy: Boolean(speedCycle),
    choose: async (value) => {
      if (!isSwitch) return chooseResponseValue(codexSpeedAvailable, value, setCodexSpeed);
      const on = codexSpeedAvailable.enabled ?? false;
      if ((value === 'fast') !== on) await flipSwitch(codexSpeedAvailable, on, setCodexSpeed);
    },
  } : null;
  const verbosityKnob: PickerKnob | null = verbosityAvailable && hasVerbosity ? {
    id: 'verbosity',
    label: verbosityAvailable.label,
    value: verbosityValue,
    choices: verbosityAvailable.choices ?? [],
    busy: Boolean(verbosityCycle),
    choose: (value) => chooseResponseValue(verbosityAvailable, value, setVerbosity),
  } : null;
  const shown = thinkingSummaryAvailable ? thinkingSummaryAvailable.enabled ?? true : false;
  const thinkingKnob: PickerKnob | null = thinkingSummaryAvailable ? {
    id: 'thinking',
    label: 'Thinking summary',
    value: shown ? 'summarized' : 'omitted',
    choices: ['summarized', 'omitted'],
    busy: false,
    choose: async (value) => {
      if ((value === 'summarized') !== shown) await flipSwitch(thinkingSummaryAvailable, shown, setThinkingSummary);
    },
  } : null;
  const pickerKnobs = [
    ...(codexSpeedAvailable ? [speedKnob!] : []),
    ...(verbosityAvailable && hasVerbosity ? [verbosityKnob!] : []),
    ...(thinkingSummaryAvailable ? [thinkingKnob!] : []),
  ];
  const title = sessionTitle(session?.title, prompt, runningTurn?.request);
  const runningTurnId = runningTurn?.id;
  // Which turns can be PAINTED at all, measured BEFORE the render window.
  //
  // A running turn is ALSO persisted as a bare 'running' row, and that row is
  // never drawn — the running-turn bubble owns it. Counting it in `turns.length`
  // still slid the window by one the moment the gateway wrote it, about five
  // seconds after send: the oldest turn on screen was unmounted, its markdown and
  // highlighting thrown away, and the transcript lost that turn's pixels under a
  // reader pinned to the end. That read as the whole screen flashing mid-send.
  const preservedTurns = useMemo(
    () =>
      turns.map((turn) => {
        const streamed = cancelledTurnSnapshots.get(turn.turn_id);
        const projected = streamed ? cancelledTurnWithStreamedOutput(turn, streamed) : turn;
        const rows = overlayRecordingMetadata(
          recordingRows(attachmentRows.get(turn.turn_id), projected.attachments),
          recordingMetadata.get(turn.turn_id),
        );
        return rows !== projected.attachments ? { ...projected, attachments: rows } : projected;
      }),
    [turns, cancelledTurnSnapshots, attachmentRows, recordingMetadata],
  );
  // A boolean, not `runningTurn`: that object changes with each streamed delta, and a new
  // list of every turn each time also rebuilt the outline and walked every row.
  const hasRunningTurn = runningTurn != null;
  const paintableTurns = useMemo(
    () =>
      preservedTurns.filter((turn) => {
        // A persisted 'running' row is a placeholder, not a result. Painted from
        // the cache — reopening a session you already left — it resurrects the
        // working spinner and its elapsed clock for a turn that has since been
        // cancelled or finished, until the refetch lands seconds later. Only a
        // transcript confirmed against the gateway this visit may show one.
        if (isRunningRow(turn) && !turnsFresh) return false;
        if (!hasRunningTurn) return true;
        // The running-turn bubble owns the one persisted row with its canonical id.
        if (runningTurnId && turn.turn_id === runningTurnId) return false;
        if (isRunningRow(turn)) return false;
        return true;
      }),
    [preservedTurns, hasRunningTurn, runningTurnId, turnsFresh],
  );
  // The attach owns the open step. The stored row can fill earlier steps.
  const paintedRunningTurn = useMemo(() => {
    if (!runningTurn) return null;
    const row = turns.find((turn) => turn.turn_id === runningTurn.id);
    if (row?.iterations_offset && openingPrefix === prefixRead && openingPrefix?.sid === sid &&
        openingPrefix.tid === runningTurn.id) return runningTurn;
    return withStoredSteps(runningTurn, row);
  }, [runningTurn, turns, openingPrefix, prefixRead, sid]);
  // A retained finished turn holds the window slot its row takes when it lands, so
  // neither its retention nor that landing moves the oldest row on screen.
  const settlingShown = !!settlingTurn?.id && !settledTurnRow(turns, settlingTurn.id);
  const windowedTurns = paintableTurns.length + (settlingShown ? 1 : 0);
  // A highlighted row must survive both the history window and the hydration
  // ramp, including a delayed update from before the search loaded its page.
  const pinnedTurnId = jumpTarget ?? searchHit?.id;
  const pinnedIndex = pinnedTurnId ? paintableTurns.findIndex((turn) => turn.turn_id === pinnedTurnId) : -1;
  const firstRequired = pinnedIndex < 0 ? windowedTurns : pinnedIndex;
  const visibleStart = Math.min(firstRequired, Math.max(0, windowedTurns - visibleTurnCount));
  const renderStart = Math.min(firstRequired, Math.max(visibleStart, windowedTurns - hydratedTurnCount));
  // Everything older than the first bubble on screen, wherever it lives.
  const earlierTotal = visibleStart + earlierRemaining;
  const visibleTurns = useMemo(
    () => paintableTurns.slice(renderStart),
    [paintableTurns, renderStart],
  );
  useEffect(() => {
    earlierTurnsRef.current = earlierTotal;
    mountedTurnsRef.current = visibleTurns.length;
  });
  // Memoized rows keep their element IDENTITY across composer keystrokes
  // (prompt/caret state), so React bails out of the whole transcript subtree
  // instead of re-reconciling every turn wrapper on each keypress — that
  // reconciliation was what made `/` and `@` completion typing lag.
  // A persisted row can be stale relative to the gateway terminal frame. The
  // gateway's current-turn state is the sole liveness authority; transcript rows
  // are durable content and never keep work alive on their own.
  const turnsSettled = !running && (!runningTurn || runningTurn.status !== 'running');
  // What the composer may advertise as in-flight. `running` on its own is a latch:
  // set optimistically at submit, cleared by the terminal frame or the 5s
  // reconcile. Pairing it with the bubble's own status means a settled turn can
  // never leave a spinner and a growing elapsed counter in the footer.
  const activeWork = running && (!runningTurn || runningTurn.status === 'running');
  // Only ONE turn can be in flight per session, and when a running-turn bubble exists it
  // owns it. With a queue draining, the gateway starts the next turn while the
  // persisted row of the PREVIOUS one still reads `running` — rendered naively
  // that finished row kept its live ticker ("Vis is thinking (iter N)") alive
  // right above its own model/usage footer, so the ticker looked like it had
  // flown into the finished turn's meta line. A row is therefore live-eligible
  // only when it is the LAST visible row and no running-turn bubble is painting.
  // `hasRunningTurn` (above) is a boolean, not `runningTurn`, so streaming frames don't re-run the memo.
  // Subagents belong to the turn that started them, so each turn shows its own. The transcript
  // turn holds its team, so the team paints with its turn. The stream gives the current team.
  const stored = useMemo(() => storedAgents(turns), [turns]);
  const storedTimes = useMemo(() => storedClocks(turns), [turns]);
  const team = useAgentTeam(client, sid, stored, storedTimes);
  const agents = team.agents;
  const clocks = team.clocks;
  const teams = useMemo(() => agentsByTurn(agents), [agents]);
  // A team stands in the dock while its turn runs or an agent of it still works; then in its turn.
  const docked = useMemo(
    () => new Set(dockTeams(agents, sid, runningTurnId).map((members) => currentTurn(members[0]))),
    [agents, sid, runningTurnId],
  );
  // The leader lane of the running turn heads the chart of the dock.
  const runningLeader = useMemo(
    () => (runningTurn ? leaderLane(runningTurn.createdAt ?? runningTurn.startedAt, undefined, runningTurn.iterations) : undefined),
    [runningTurn],
  );
  const teamFor = useCallback(
    (turnId: string | undefined, leader?: LeaderLane) => {
      const members = turnId && !docked.has(turnId) ? teams.get(turnId) : undefined;
      return members ? (
        <TurnAgents
          agents={members}
          onOpen={onOpenSession}
          leader={leader}
          clock={clocks.get(turnId ?? '')}
        />
      ) : undefined;
    },
    [teams, clocks, docked, onOpenSession],
  );
  // A new comment puts its marker at the caret of the message, so the human can
  // place it in the text. A marker that is already there stays.
  const placedCommentsRef = useRef(new Set<string>());
  useEffect(() => {
    const placed = placedCommentsRef.current;
    const editor = composerRef.current;
    const current = editor?.value ?? prompt;
    const fresh = [];
    // A file name or title may itself contain a closing bracket.
    const markers = Array.from(current.matchAll(/\[COMMENT /g), (match) => match.index);
    for (const comment of pendingComments) {
      if (placed.has(comment.key)) continue;
      placed.add(comment.key);
      if (!markers.some((at) => current.startsWith(comment.reference, at))) fresh.push(comment);
    }
    if (!fresh.length) return;
    const staged = insertCommentReferences(current, editor?.selectionStart ?? current.length, fresh);
    setPrompt(staged.text);
    editor?.setSelectionRange(staged.caret, staged.caret);
  }, [pendingComments, prompt, setPrompt]);
  // An inline view stands in its turn. A panel view stands beside the transcript.
  const liveViews = useMemo(
    () => sessionLiveViews.filter((view) => livePlacement(view) === 'inline'),
    [sessionLiveViews],
  );
  // The turn also gets the open apps: its step lists one before the block ends (#429).
  const traceViews = useMemo(
    () => sessionLiveViews.filter((view) => livePlacement(view) !== 'panel'),
    [sessionLiveViews],
  );
  const panelViews = useMemo(
    () => sessionLiveViews.filter((view) => livePlacement(view) === 'panel'),
    [sessionLiveViews],
  );
  // A tablet or a desk docks the panel beside the transcript. A phone opens it as a sheet.
  const docksPanel = useMediaMatch('(min-width: 48rem)');
  // Let the transcript paint first. A quick switch never starts a directory read.
  useEffect(() => {
    if (!isActive || !session?.root) return;
    const timer = setTimeout(() => {
      void fileFolders(client).read(sid, false, '.').catch(() => {});
    }, 250);
    return () => clearTimeout(timer);
  }, [client, sid, isActive, session?.root]);
  const panelKey = JSON.stringify([client.base, sid, 'sidebar']);
  const [sideTab, setSideTab] = useVisitState(`${panelKey}:tab`, 'files');
  const [panelChoice, setPanelChoice] = useVisitState<boolean | null>(`${panelKey}:open`, null);
  const [backgroundPanel, setBackgroundPanel] = useState<{ id: string; press: number }>();
  // The session apps of the header menu. The list follows settings, so a saved app
  // setting moves an opened app or takes it out.
  const listedApps = useMemo(() => sessionApps(sessionAppViews), [sessionAppViews]);
  const [appsAsked, setAppsAsked] = useState(0);
  const [launchers, setLaunchers] = useState<Awaited<ReturnType<GatewayClient['sessionAppLaunchers']>>>([]);
  const refreshAppLaunchers = useCallback((signal?: AbortSignal) => {
    // Discovery is optional; the menu still lists open Views.
    return client.sessionAppLaunchers?.(sid, signal).then((apps) => {
      if (!signal?.aborted) setLaunchers(apps);
    }).catch(() => undefined);
  }, [client, sid]);
  useEffect(() => {
    const controller = new AbortController();
    void refreshAppLaunchers(controller.signal);
    return () => controller.abort();
  }, [refreshAppLaunchers]);
  const launcherItems = launchers.map((app) => ({
    ...app, id: app.view_id ?? JSON.stringify([app.extension, app.key]), icon: app.icon ?? undefined,
  }));
  const menuApps = [
    ...listedApps.filter((view) => !launcherItems.some((app) => app.id === view.id)),
    ...launcherItems.filter((app) => !app.view_id || listedApps.some((view) => view.id === app.view_id)
      || !sessionAppViews.some((view) => view.id === app.view_id)),
  ];
  const appKey = JSON.stringify([client.base, sid, 'picked-app']);
  const [savedAppId, rememberApp] = useVisitState<string | null>(appKey, null);
  // Only restore an app that is still available. After a press it stays open
  // even when it disconnects.
  const [selection, selectApp] = useState({ key: appKey, id: savedAppId, restoring: !!savedAppId });
  const setPickedAppId = useCallback((id: string | null) => {
    selectApp({ key: appKey, id, restoring: false });
  }, [appKey]);
  if (selection.key !== appKey) {
    selectApp({ key: appKey, id: savedAppId, restoring: !!savedAppId });
  } else if (selection.restoring) {
    const restored = sessionAppViews.find((one) => one.id === selection.id);
    if (restored && !canOpenApp(restored)) setPickedAppId(null);
    else if (isAppsRead) setPickedAppId(selection.id);
  }
  useEffect(() => {
    rememberApp(selection.id);
  }, [rememberApp, selection.id]);
  const pickedApp = pickedSessionApp(sessionAppViews, selection.id, docksPanel);
  // A press opens only an app that can open. An open app stays open when it disconnects.
  const openApp = useCallback(
    (id: string) => {
      const app = launcherItems.find((one) => one.id === id);
      if (app) {
        void client.launchSessionApp(sid, app.extension, app.key).then(({ view_id }) => {
          setLaunchers((rows) => rows.map((row) => row.key === app.key && row.extension === app.extension
            ? { ...row, view_id } : row));
          setPickedAppId(view_id);
        }).catch((cause: Error) => setComposerNotice(cause.message));
        return;
      }
      const view = sessionAppViews.find((one) => one.id === id);
      if (view && canOpenApp(view)) setPickedAppId(id);
    },
    [client, sid, launcherItems, sessionAppViews, setPickedAppId],
  );
  // A press that reveals another app shows it once its owner opens it, or gives up.
  // The deadline is set at the press: app patches change the list often, and they
  // must not extend the wait.
  const [reveal, setReveal] = useState<(AppReveal & { until: number }) | null>(null);
  const revealApp = useCallback(
    (asked: AppReveal) => setReveal({ ...asked, until: Date.now() + APP_REVEAL_WAIT_MS }),
    [],
  );
  const shownApp = reveal && revealedApp(listedApps, reveal);
  if (shownApp) {
    setPickedAppId(shownApp);
    setReveal(null);
  }
  useEffect(() => {
    if (!reveal) return;
    const timer = setTimeout(() => setReveal(null), Math.max(0, reveal.until - Date.now()));
    return () => clearTimeout(timer);
  }, [reveal]);
  const reviewAvailable = !!session && session.agent?.role !== 'subagent';
  const isPanelOpen = (panelChoice ?? (docksPanel && panelViews.length > 0)) && pickedApp?.slot !== 'sidebar';
  const selectedTab = panelChoice === null && panelViews.length > 0 ? 'live' : sideTab;
  const [reviewTarget, setReviewTarget] = useState<{ path: string; handled: () => void }>();
  const openReviewPath = useCallback((path: string) => {
    setPickedAppId(null);
    setPanelChoice(true);
    setSideTab('review');
    setReviewTarget({ path, handled: () => setReviewTarget(undefined) });
  }, [setPickedAppId, setPanelChoice, setSideTab]);
  const toggleReview = useCallback(() => {
    if (pickedApp?.slot === 'sidebar') setPickedAppId(null);
    setPanelChoice(!(isPanelOpen && selectedTab === 'review'));
    setSideTab('review');
  }, [pickedApp?.slot, setPickedAppId, isPanelOpen, selectedTab, setPanelChoice, setSideTab]);
  const reviewShortcut = useEffectEvent(toggleReview);
  useEffect(() => {
    if (!reviewAvailable || !isActive) return;
    const onReviewKey = (event: KeyboardEvent) => {
      if (event.defaultPrevented || event.isComposing || event.repeat || event.altKey || event.shiftKey) return;
      if (!(event.metaKey || event.ctrlKey) || event.key.toLowerCase() !== 'd') return;
      event.preventDefault();
      reviewShortcut();
    };
    window.addEventListener('keydown', onReviewKey);
    return () => window.removeEventListener('keydown', onReviewKey);
  }, [reviewAvailable, isActive]);
  const watching = liveViews.at(-1)?.title ?? null;
  // The sender's own copy of a recording has its bytes but not the local transcript
  // the gateway started at upload. Revalidate while that transcript is pending; the
  // player below keeps its DOM identity while only the words underneath catch up.
  const receivesAttachmentUpdates = connected && capabilities?.attachment_update_event === 'turn.attachment_updated';
  const runningTurnAttachments = useMemo(() => runningTurnId ? overlayRecordingMetadata(
    recordingRows(attachmentRows.get(runningTurnId), runningTurn?.attachments),
    recordingMetadata.get(runningTurnId),
  ) : undefined, [attachmentRows, recordingMetadata, runningTurnId, runningTurn?.attachments]);
  const runningTurnHasPendingRecording = runningTurnAttachments?.some(recordingAwaitsGateway) ?? false;
  const runningTurnNeedsAttachmentRefresh = !runningTurnAttachments?.length || runningTurnHasPendingRecording;
  useEffect(() => {
    if (!runningTurnId || !runningTurnNeedsAttachmentRefresh) return;
    const controller = new AbortController();
    let cancelled = false;
    let timer: number | undefined;
    // An older gateway never sends a duration: stop asking for it after a bound.
    let reads = 0;
    const applyRows = (rows: TranscriptAttachment[]) => {
      if (cancelled) return;
      rememberAttachmentRows(runningTurnId, rows);
      reads += 1;
      // A read just before the turn lands has no durable ID yet. An outcome
      // present at insert does not send an event, so give that read a safety retry.
      const beforeInsert = receivesAttachmentUpdates && runningTurnHasPendingRecording &&
        !rows.some((row) => row.id) && reads < RECORDING_READS;
      if (beforeInsert || runningRecordingsPending(rows, reads)) {
        timer = window.setTimeout(refresh, receivesAttachmentUpdates ? RECORDING_EVENT_SAFETY_READ_MS : 1000);
      }
    };
    const refresh = async () => {
      try {
        applyRows(await client.fetchTurnAttachments(sid, runningTurnId, controller.signal, true));
      } catch {
        // A reconnect or transcript reload gets another chance; the recording remains playable.
      }
    };
    void refresh();
    return () => {
      cancelled = true;
      controller.abort();
      if (timer !== undefined) window.clearTimeout(timer);
    };
  }, [client, sid, runningTurnId, runningTurnNeedsAttachmentRefresh, runningTurnHasPendingRecording, receivesAttachmentUpdates, rememberAttachmentRows]);

  // A recording can finish after its turn, or while this screen is closed.
  // Use the transcript to start recovery. The bounded row cache can evict a
  // result; that must not start a new read loop for the evicted turn.
  const pendingRecordingTurns = turns
    .filter((turn) => turn.turn_id !== runningTurnId && turn.attachments?.some(recordingAwaitsGateway))
    .map((turn) => turn.turn_id)
    .join('|');
  useEffect(() => {
    if (!pendingRecordingTurns) return;
    const controller = new AbortController();
    let timer: number | undefined;
    let remaining = pendingRecordingTurns.split('|');
    // Check once for outcomes that were already stored when the turn landed.
    // With a live stream, further reads are only a safety net for lost events.
    // Older gateways still need the fast backoff loop.
    let attempt = 0;
    let reading = false;
    // A transcript row can be without bytes. It must not replace a copy that has them.
    const pending = new Set(remaining);
    for (const turn of turnsRef.current) {
      if (
        pending.has(turn.turn_id) &&
        turn.attachments?.length &&
        !client.cachedSentAttachments(sid, turn.turn_id)?.length
      ) {
        client.rememberSentAttachments(sid, turn.turn_id, turn.attachments);
      }
    }
    const refresh = async () => {
      timer = undefined;
      if (document.visibilityState === 'hidden') return;
      attempt += 1;
      reading = true;
      // `null` is a failed read, which earns another try; a 404 is a turn that is gone.
      const updates = await Promise.all(
        remaining.map(async (id): Promise<readonly [string, TranscriptAttachment[] | null]> => {
          try {
            return [
              id,
              await client.fetchTurnAttachments(sid, id, controller.signal, true),
            ] as const;
          } catch (error) {
            return [id, error instanceof GatewayError && error.status === 404 ? [] : null] as const;
          }
        }),
      );
      reading = false;
      if (controller.signal.aborted) return;
      for (const [id, rows] of updates) {
        if (rows) rememberAttachmentRows(id, rows);
      }
      remaining = updates
        .filter(
          ([, rows]) => rows === null || rows.some(recordingAwaitsGateway),
        )
        .map(([id]) => id);
      const wordsPending = updates.some(([, rows]) => rows === null || rows.some(recordingAwaitsWords));
      if (remaining.length && attempt < RECORDING_READS)
        timer = window.setTimeout(refresh, receivesAttachmentUpdates
          ? RECORDING_EVENT_SAFETY_READ_MS
          : recordingReadDelay(attempt, wordsPending));
    };
    void refresh();
    // A wake resumes a paused or spent loop with a fresh budget.
    const stopWake = onWake(() => {
      if (!remaining.length || timer !== undefined || reading) return;
      attempt = 0;
      void refresh();
    });
    return () => {
      controller.abort();
      stopWake();
      if (timer !== undefined) window.clearTimeout(timer);
    };
  }, [client, sid, pendingRecordingTurns, receivesAttachmentUpdates, rememberAttachmentRows]);

  // The turn a fork is being cut through, so its own verb can say so while the
  // gateway copies the conversation. The fork is a session of its own; the app
  // goes straight into it and this one stays exactly as it was.
  const [forkingTurnId, setForkingTurnId] = useState<string | null>(null);
  const forkThrough = useCallback(
    async (turnId: string) => {
      setForkingTurnId(turnId);
      setError(null);
      try {
        const forked = await client.forkSession(sid, turnId);
        onOpenSession(forked.id, true);
      } catch (cause) {
        setError((cause as Error).message);
      }
      setForkingTurnId(null);
    },
    [client, sid, onOpenSession],
  );

  const turnRows = useMemo(
    () =>
      visibleTurns.map((turn, index) => (
        <StoredTurnRow
          key={turn.turn_id}
          turn={turn}
          feedPosition={earlierRemaining + renderStart + index + 1}
          feedSize={earlierRemaining + paintableTurns.length + Number(!!runningTurnId || settlingShown)}
          agentName={sessionAgentName}
          onFork={turn.turn_id ? () => void forkThrough(turn.turn_id) : undefined}
          isForking={forkingTurnId === turn.turn_id}
          settled={turnsSettled || hasRunningTurn || index < visibleTurns.length - 1}
          // The row that just replaced the running-turn bubble inherits a trace the
          // reader is looking at: it mounts whole instead of ramping the
          // transcript back down to a screenful and up again.
          searching={revealTarget === turn.turn_id}
          whole={handedOverRowId !== '' && rowId(turn) === handedOverRowId}
          client={client}
          sid={sid}
          onOpenAttachment={openLinkedArtifact}
          team={teamFor(turn.turn_id, storedLeaderLane(turn))}
        />
      )),
    [
      teamFor,
      visibleTurns,
      revealTarget,
      paintableTurns.length,
      earlierRemaining,
      renderStart,
      runningTurnId,
      settlingShown,
      turnsSettled,
      hasRunningTurn,
      handedOverRowId,
      client,
      sid,
      openLinkedArtifact,
      forkThrough,
      forkingTurnId,
      sessionAgentName,
    ],
  );

  // A path is shortened the same way wherever it appears, so the screen resolves
  // the roots ONCE: the live ticker's own label reads them here, and the activity
  // axis, four memoized components below, reads the same roots from the context.
  const sessionRoots = useMemo(
    () => [session?.root],
    [session?.root],
  );
  // A PATH IN THIS TRANSCRIPT IS READ HERE, AND OPENED THERE. The device reading the
  // session rarely holds the tree the row names, so the press first shows the file
  // itself — the gateway reads a bounded window and the sheet stands at the line the
  // press named. The editor on the machine that ran the step is one band button
  // further in, where it helps whoever is sitting at that machine.
  // A wide screen opens the file in a tab of the side panel, beside the transcript.
  const [previewed, setPreviewed] = useState<{ path: string; line?: number } | null>(null);
  const [openFiles, setOpenFiles] = useVisitState<OpenFile[]>(`${panelKey}:files`, []);
  const [activeFile, setActiveFile] = useVisitState<string | null>(`${panelKey}:active`, null);
  const openPath = useCallback((path: string, line?: number) => {
    setError(null);
    if (!docksPanel) {
      setPreviewed({ path, line });
      return;
    }
    setPickedAppId(null);
    setSideTab('files');
    setPanelChoice(true);
    setOpenFiles((files) => withOpenFile(files, { path, line }));
    setActiveFile(path);
  }, [docksPanel, setPreviewed, setOpenFiles, setActiveFile, setPickedAppId, setPanelChoice, setSideTab]);
  const closeFile = (path: string) => {
    setActiveFile(nextActiveFile(openFiles, path, activeFile));
    setOpenFiles(openFiles.filter((file) => file.path !== path));
  };
  // Comments on lines of open files. They stay when a tab closes; a prompt takes them all.
  const [fileComments, setFileComments] = useState<FileComment[]>([]);
  const addFileComment = useCallback((comment: Omit<FileComment, 'id'>) => {
    const next = fileComment(comment);
    setFileComments((comments) => [...comments, next]);
  }, []);
  const dropFileComment = useCallback((id: string) => {
    setFileComments((comments) => comments.filter((comment) => comment.id !== id));
  }, []);
  const appendToPrompt = useCallback((text: string) => {
    setPrompt((current) => [current.trimEnd(), text].filter(Boolean).join('\n\n'));
    requestAnimationFrame(() => composerRef.current?.focus());
  }, [setPrompt]);
  const promptFileComments = useCallback((text: string) => {
    appendToPrompt(text);
    setFileComments([]);
  }, [appendToPrompt]);
  const codeComments = useMemo(() => ({
    comments: fileComments, onAdd: addFileComment, onDrop: dropFileComment, onPrompt: promptFileComments,
  }), [fileComments, addFileComment, dropFileComment, promptFileComments]);
  const promptDesign = useCallback((text: string, label: string) => {
    closeArtifacts();
    const annotation = designAnnotation(++pasteCounterRef.current, text, label);
    setPastes(current => new Map(current).set(annotation.id, annotation));
    setPrompt(current => current.trim() === text ? annotation.token :
      [current.trimEnd(), annotation.token].filter(Boolean).join(' '));
    requestAnimationFrame(() => composerRef.current?.focus());
  }, [closeArtifacts, setPrompt]);
  // Every live view is now a view. Protocol 7 gave Activity to the form that
  // produced it, so no picture below the transcript is a Python slot's twin and
  // nothing has to be held back from the rail to avoid painting it twice.
  // A terminal frame already carries the complete answer. Waiting for its persisted
  // replacement row is internal bookkeeping and must not look like another response
  // phase; keep the settled bubble still while the handover runs in the background.

  const liveRow = useMemo(() => {
    if (!runningTurn) return null;
    // A screenshot just sent lives only in this device's memory until the turn
    // is persisted: the live rail and the queue tray ship no attachment bytes.
    // Before the gateway names the turn, the rail's own copy draws the chips, so the
    // message does not show the bare marker first and wrap again when the id comes.
    const cached = runningTurnAttachments?.length ? runningTurnAttachments : client.cachedSentAttachments(sid, runningTurn.id);
    const liveAttachments = cached?.length ? cached
      : runningTurn.attachments?.length ? runningTurn.attachments : runningTurn.imagePreviews;
    // A restored turn lands still, like the transcript it joins. Only a turn that starts
    // while the reader watches enters with the live animation.
    const restored = runningTurn.createdAt !== undefined && runningTurn.createdAt < openedAt;
    return (
      <article
        className={restored ? undefined : transcriptEnterClass}
        data-live="true"
        tabIndex={-1}
        aria-posinset={earlierRemaining + paintableTurns.length + 1}
        aria-setsize={earlierRemaining + paintableTurns.length + 1}
        data-turn-id={runningTurn.id}
      >
        {(!hidePendingPrompt || !!runningTurn.id) &&
          runningTurn.requestKind !== 'council' && (runningTurn.request || (liveAttachments?.length ?? 0) > 0) && (
          <UserMessage
            position={runningTurn.position}
            createdAt={runningTurn.createdAt ?? runningTurn.startedAt}
            attachments={liveAttachments}
            client={client}
            sid={sid}
            turnId={runningTurn.id}
          >
            {runningTurn.request}
          </UserMessage>
        )}
        {openingPrefix?.sid === sid && openingPrefix.tid === runningTurn.id && (
          <div aria-hidden="true" data-anchor="skip" data-earlier-steps="" />
        )}
        <AssistantMessage
          agentName={sessionAgentName}
          turn={runningTurnAsTranscriptTurn(paintedRunningTurn ?? runningTurn)}
          streaming={runningTurn.status === 'running'}
          awaitingFooter={runningTurn.status === 'completed'}
          phaseInFooter
          client={client}
          sid={sid}
          onOpenAttachment={openLinkedArtifact}
          liveViews={traceViews}
          team={teamFor(runningTurn.id)}
        />
      </article>
    );
  }, [
    teamFor,
    earlierRemaining,
    paintableTurns.length,
    runningTurn,
    runningTurnId,
    openingPrefix,
    paintedRunningTurn,
    hidePendingPrompt,
    openedAt,
    client,
    sid,
    runningTurnAttachments,
    traceViews,
    openLinkedArtifact,
    sessionAgentName,
  ]);
  const settlingRow = useMemo(() => {
    if (!settlingShown || !settlingTurn?.id) return null;
    const available =
      overlayRecordingMetadata(
        recordingRows(attachmentRows.get(settlingTurn.id), settlingTurn.attachments),
        recordingMetadata.get(settlingTurn.id),
      ) ??
      client.cachedSentAttachments(sid, settlingTurn.id);
    const attachments = available?.length ? available : settlingTurn.imagePreviews;
    return (
      <article
        data-settling="true"
        tabIndex={-1}
        aria-posinset={earlierRemaining + paintableTurns.length + 1}
        aria-setsize={earlierRemaining + paintableTurns.length + 1}
        data-turn-id={settlingTurn.id}
      >
        {settlingTurn.requestKind !== 'council' && (settlingTurn.request || (attachments?.length ?? 0) > 0) && (
          <UserMessage
            position={settlingTurn.position}
            createdAt={settlingTurn.createdAt ?? settlingTurn.startedAt}
            attachments={attachments}
            client={client}
            sid={sid}
            turnId={settlingTurn.id}
          >
            {settlingTurn.request}
          </UserMessage>
        )}
        <AssistantMessage
          agentName={sessionAgentName}
          turn={runningTurnAsTranscriptTurn(settlingTurn)}
          startedAt={settlingTurn.startedAt}
          client={client}
          sid={sid}
          onOpenAttachment={openLinkedArtifact}
          liveViews={traceViews}
          team={teamFor(settlingTurn.id)}
        />
      </article>
    );
  }, [
    teamFor,
    earlierRemaining,
    paintableTurns.length,
    settlingShown,
    settlingTurn,
    attachmentRows,
    recordingMetadata,
    client,
    sid,
    traceViews,
    openLinkedArtifact,
    sessionAgentName,
  ]);
  // A row that lands by another read (the reconcile tick, a reopen) retires the copy too.
  if (settlingTurn && !settlingShown) setSettlingTurn(null);
  useEffect(() => {
    if (!settlingTurn) settlingTurnRef.current = null;
  }, [settlingTurn]);
  // Rows are about to land ABOVE the viewport. Stopping the follow is all this
  // has to do: the anchor observer holds the reader's line for every mutation.
  const anchorPrepend = () => {
    followingRef.current = false;
  };
  // The scroll mark loads a window shorter than the screen with the reader at its
  // end. That reader still follows: a running turn keeps its latest line in view.
  const prependEarlier = () => {
    const scroller = scrollRef.current;
    if (scroller && scroller.scrollHeight - scroller.scrollTop - scroller.clientHeight <= 1) return;
    anchorPrepend();
  };

  // Do not fetch hidden traces. Each visible trace reads its own missing steps.
  const revealingEarlierRef = useRef('');

  // "Earlier" has two sources: rows already fetched but hidden by the render
  // window, and history still on the gateway. Reveal local rows first, and read
  // the next gateway page while some of them are still left, so a reader
  // scrolling up does not wait at the top for the network.
  const loadEarlierTurns = () => {
    if (visibleStart <= 0) {
      // The window can be wider than the turns in hand: a session can open with fewer
      // turns than the window takes. Close it to them, or the page would mount into
      // the spare room at once, above a reader who is in motion.
      setVisibleTurnCount((count) => Math.min(count, windowedTurns));
      readEarlierPage();
      return;
    }
    if (revealingEarlierRef.current === sid) return;
    if (visibleStart <= 2 * INITIAL_VISIBLE_TURNS) readEarlierPage();
    const asked = sid;
    revealingEarlierRef.current = asked;
    // The turns land above the reader. The ballast takes their height, so they can
    // mount in a flick. Without that room they wait until the transcript stops moving.
    // Measured on an iOS simulator: turns that mounted in a flick with a scroll write
    // showed the transcript some hundred pixels away from its line for one frame, at
    // each step of the ramp.
    void (ballastHoldsReveal() ? Promise.resolve() : untilScrollRests())
      .then(() => {
        if (revealingEarlierRef.current === asked) revealingEarlierRef.current = '';
        if (earlierSidRef.current !== asked) return;
        prependEarlier();
        setVisibleTurnCount((count) => Math.min(turns.length, count + INITIAL_VISIBLE_TURNS));
      });
  };
  // True when the ballast has room for the turns that one reveal mounts.
  const ballastHoldsReveal = () => {
    const transcript = transcriptRef.current;
    const held = ballastHeight(ballastRef.current);
    if (!transcript || held <= 0) return false;
    const turns = Math.min(earlierTurnsRef.current, INITIAL_VISIBLE_TURNS);
    return held >= ballastRoomFor(transcript, mountedTurnsRef.current, turns);
  };
  // A page only joins the held rows: the window counts from the newest turn, so
  // nothing on screen moves. The mark then reveals them as it reveals each held row.
  const readEarlierPage = () => {
    if (loadingEarlier || earlierFailed || earlierRemaining <= 0) return;
    setLoadingEarlier(true);
    const asked = sid;
    const signal = transcriptProofSignal.current;
    void client
      .transcriptEarlier(sid, signal, undefined, true)
      .then((older) => {
        if (earlierSidRef.current !== asked) return;
        // No page means the window already starts at the first turn.
        if (older && !signal?.aborted) {
          proveHistory(older);
          setTurns(older);
          if (signal) void recoverTraces(older, signal);
        }
        setEarlierRemaining(client.transcriptWindow(sid).offset);
      })
      .catch((cause: unknown) => {
        if (signal?.aborted || earlierSidRef.current !== asked) return;
        // A failed page waits for the reader's retry, not for the next scroll past it.
        setEarlierFailed(true);
        setError((cause as Error).message);
      })
      .finally(() => setLoadingEarlier(false));
  };

  // INFINITE SCROLL. A mark above the oldest bubble loads earlier turns when it
  // comes within LOAD_EARLIER_MARGIN of the screen. The observer is made again
  // after each load: its first report measures the mark where the load left it,
  // so a page too short to push the mark away loads the next one. It waits for
  // the opening sheet and for the ramp to mount the window, or one sight of the
  // mark would reveal the whole held history before its rows had any height.
  const checkEarlierRef = useRef<(() => void) | null>(null);
  const earlierMarkRef = useRef<HTMLDivElement>(null);
  const loadEarlierRef = useRef(loadEarlierTurns);
  useEffect(() => {
    loadEarlierRef.current = loadEarlierTurns;
  });
  const earlierArmed =
    !restoring &&
    !loading &&
    !earlierFailed &&
    renderStart === visibleStart &&
    (visibleStart > 0 || (earlierRemaining > 0 && !loadingEarlier));
  useEffect(() => {
    const mark = earlierMarkRef.current;
    const scroller = scrollRef.current;
    if (!earlierArmed || !mark || !scroller) return;
    // The observer and the scroll frame can both see the same edge. Claim it once.
    const load = () => {
      if (checkEarlierRef.current !== check) return;
      checkEarlierRef.current = null;
      observer?.disconnect();
      loadEarlierRef.current();
    };
    // A flick can pass the mark into the ballast without an intersection report.
    // Check again when a page lands, even if the reader has stopped scrolling.
    const check = () => {
      const height = scroller.clientHeight;
      if (height > 0 && scroller.scrollTop <= ballastHeight(ballastRef.current) + height) load();
    };
    const observer = typeof IntersectionObserver === 'undefined' ? null : new IntersectionObserver(
      (entries) => {
        if (entries.some((entry) => entry.isIntersecting)) load();
      },
      { root: scroller, rootMargin: `${LOAD_EARLIER_MARGIN} 0px ${LOAD_EARLIER_REACH_BELOW} 0px` },
    );
    checkEarlierRef.current = check;
    observer?.observe(mark);
    check();
    return () => {
      checkEarlierRef.current = null;
      observer?.disconnect();
    };
  }, [earlierArmed, visibleStart, earlierRemaining]);

  // THE BALLAST KEEPS ITS SIZE IN A FLICK AND GETS A NEW ONE AT REST. A change of its
  // size writes the scroll position, see `settleBallast`. The one exception is room
  // left after the last earlier turn: a reader who gets to it is at the first turn.
  useEffect(() => {
    const viewport = scrollRef.current;
    if (loading || !viewport) return;
    const stop = new AbortController();
    let waiting = false;
    const settleAtRest = () => {
      if (waiting) return;
      waiting = true;
      void untilScrollRests(stop.signal).then(() => {
        waiting = false;
        if (!stop.signal.aborted) settleBallast();
      });
    };
    const handleBallastScroll = () => {
      if (earlierTurnsRef.current <= 0 && viewport.scrollTop < ballastHeight(ballastRef.current))
        settleBallast();
      else settleAtRest();
    };
    viewport.addEventListener('scroll', handleBallastScroll, { passive: true });
    settleAtRest();
    return () => {
      stop.abort();
      viewport.removeEventListener('scroll', handleBallastScroll);
    };
  }, [loading, earlierTotal, settleBallast]);

  // THE OUTLINE'S JUMP (Blockether/vis#316). The turn can be anywhere in the session:
  // on screen, held outside the render window, or still on the gateway. The target
  // waits until the layout effect below finds its row mounted, and then puts it at
  // the top of the transcript. A turn still on the gateway is paged in first.
  const revealRef = useRef<{ hit: TranscriptHit; done: (found: boolean) => void; stop: AbortController } | null>(null);
  const feedFocusRef = useRef<string | null>(null);
  // Reads only refs and state setters, so one function serves every render.
  const cancelSearchReveal = useCallback(() => {
    const pending = revealRef.current;
    if (!pending) return;
    revealRef.current = null;
    pending.stop.abort();
    pending.done(false);
    if (jumpPagingRef.current?.id === pending.hit.turnId) jumpPagingRef.current = null;
    setJumpTarget((current) => current === pending.hit.turnId ? null : current);
    setSearchHit(null);
  }, []);
  const clearTranscriptHit = useCallback(() => {
    cancelSearchReveal();
    setSearchHit(null);
    unpaintTranscriptHit();
  }, [cancelSearchReveal]);
  useEffect(() => () => {
    const pending = revealRef.current;
    revealRef.current = null;
    pending?.stop.abort();
    pending?.done(false);
    unpaintTranscriptHit();
  }, [sid]);
  // The turn a jump glides to. Its chunk stays mounted until the glide ends, or the
  // chunk empties as the band leaves it behind and the glide loses its row.
  const glidingRowRef = useRef<HTMLElement | null>(null);
  // Stops listening for the end of the last jump's glide.
  const stopJumpGlideRef = useRef<(() => void) | null>(null);
  useEffect(() => () => stopJumpGlideRef.current?.(), []);
  // A missing turn or a stalled read must never trap the reader behind the sheet.
  useEffect(() => {
    if (!restoring) return;
    const timer = window.setTimeout(() => {
      jumpPagingRef.current = null;
      setJumpTarget(null);
      setReadingPlace(null);
      pinToEnd();
    }, 5000);
    return () => window.clearTimeout(timer);
  }, [restoring, pinToEnd]);
  const jumpToTurn = (id: string, index: number, intent?: 'reveal' | 'focus') => {
    setReadingPlace(null);
    releasePin();
    releaseReaderScroll();
    if (disclosureScrollFrameRef.current !== null) {
      window.cancelAnimationFrame(disclosureScrollFrameRef.current);
      disclosureScrollFrameRef.current = null;
    }
    if (intent !== 'reveal') clearTranscriptHit();
    if (intent !== 'focus') feedFocusRef.current = null;
    jumpPagingRef.current = { id, index, attempted: false };
    setJumpTarget(id);
  };
  const readJumpPage = useEffectEvent((id: string, index: number) => {
    setLoadingEarlier(true);
    const paging = jumpPagingRef.current;
    const signal = transcriptProofSignal.current;
    void (async () => {
      let older: TranscriptTurn[] | null = null;
      // Ask for one page that reaches the turn. The byte cap of the gateway can send
      // fewer turns, so ask again until the turn is held or no page moves the window.
      for (let remaining = earlierRemaining; remaining > 0; ) {
        const limit = Math.max(INITIAL_VISIBLE_TURNS, remaining - index);
        const page = await client.transcriptEarlier(sid, signal, limit);
        if (!page || signal?.aborted) break;
        older = page;
        const left = client.transcriptWindow(sid).offset;
        if (left >= remaining || page.some((turn) => turn.turn_id === id)) break;
        remaining = left;
      }
      if (!older || signal?.aborted || earlierSidRef.current !== sid) return false;
      anchorPrepend();
      proveHistory(older);
      setTurns(older);
      if (signal) void recoverTraces(older, signal);
      setEarlierRemaining(client.transcriptWindow(sid).offset);
      return older.some((turn) => turn.turn_id === id);
    })()
      .catch((cause: unknown) => {
        if (!signal?.aborted) setError((cause as Error).message);
        return false;
      })
      .then((found) => {
        if (found || !paging || jumpPagingRef.current !== paging) return;
        if (revealRef.current?.hit.turnId === id) cancelSearchReveal();
        jumpPagingRef.current = null;
        setJumpTarget((current) => current === id ? null : current);
      })
      .finally(() => setLoadingEarlier(false));
  });
  // Pages in and mounts the turn, opens the part that holds the hit, seats the
  // first match and paints it. Resolves false when the text is not in the turn.
  const revealTranscriptHit = (hit: TranscriptHit) => {
    clearTranscriptHit();
    return new Promise<boolean>((done) => {
      revealRef.current = { hit, done, stop: new AbortController() };
      setSearchHit({ id: hit.turnId, pending: true });
      jumpToTurn(hit.turnId, hit.turnPosition ?? 0, 'reveal');
    });
  };
  useImperativeHandle(ref, () => ({ clearHit: clearTranscriptHit, revealHit: revealTranscriptHit }));

  function handleFeedKey(event: ReactKeyboardEvent<HTMLDivElement>) {
    const target = event.target;
    if (!(target instanceof Element) || target.closest('input,textarea,select,[contenteditable=true]') ||
      event.altKey || event.shiftKey || event.ctrlKey || event.metaKey || event.defaultPrevented) return;
    const step = event.key === 'PageDown' ? 1 : event.key === 'PageUp' ? -1 : 0;
    if (!step) return;
    const row = target.closest<HTMLElement>('[data-turn-id]');
    if (!row) return;
    const index = row.dataset.turnId === runningTurnId
      ? paintableTurns.length : paintableTurns.findIndex((turn) => turn.turn_id === row.dataset.turnId);
    if (index < 0) return;
    const next = index + step;
    const id = paintableTurns[next]?.turn_id ?? (next === paintableTurns.length ? runningTurnId : null);
    if (!id) {
      if (next !== -1 || earlierRemaining <= 0) return;
      event.preventDefault();
      const position = earlierRemaining - 1;
      const signal = transcriptProofSignal.current;
      void client.forkPoints(sid, signal).then((points) => {
        const prior = points[position]?.turn_id;
        if (!prior || signal?.aborted || !row.contains(document.activeElement)) return;
        feedFocusRef.current = prior;
        jumpToTurn(prior, position, 'focus');
      }).catch(() => {});
      return;
    }
    event.preventDefault();
    feedFocusRef.current = id;
    jumpToTurn(id, Math.max(0, next + earlierRemaining), 'focus');
  }

  const jumpIndex = jumpTarget ? pinnedIndex : -1;
  // Mount every row down from the target before measuring its position.
  if (!changingVisit && jumpTarget && (jumpIndex >= 0 || runningTurnId === jumpTarget) && (!restoring || openingReady)) {
    const need = Math.max(jumpIndex < 0 ? 0 : windowedTurns - jumpIndex,
      restoring ? Math.min(visibleTurnCount, windowedTurns) : 0);
    if (visibleTurnCount < need) setVisibleTurnCount(need);
    if (hydratedTurnCount < need) setHydratedTurnCount(need);
  }
  useLayoutEffect(() => {
    if (restoring && !openingReady) return;
    if (!jumpTarget) {
      if (restoring && jumpPagingRef.current?.id !== restoring.id && !initialScrollPendingRef.current && !loading && !loadingEarlier && turns.length) {
        setReadingPlace(null);
        pinToEnd();
      }
      return;
    }
    const index = jumpIndex;
    // The transcript can arrive before the live row and its stored steps.
    if (restoring?.id === jumpTarget) {
      if (openingPrefix?.sid === sid && openingPrefix.tid === jumpTarget) return;
      if (!runningTurnId && (session?.current_turn_id === jumpTarget ||
          turns.some((turn) => turn.turn_id === jumpTarget && isRunningRow(turn)))) return;
    }
    if (index < 0 && runningTurnId !== jumpTarget) {
      // Not held yet: wait while a page is on its way, and give up when none is.
      if (!loading && !loadingEarlier) queueMicrotask(() => {
        const pending = jumpPagingRef.current;
        if (pending?.id !== jumpTarget || pending.attempted) return;
        if (earlierRemaining > 0) {
          pending.attempted = true;
          readJumpPage(pending.id, pending.index);
          return;
        }
        jumpPagingRef.current = null;
        if (revealRef.current?.hit.turnId === jumpTarget) cancelSearchReveal();
        setJumpTarget((current) => current === jumpTarget ? null : current);
      });
      return;
    }
    const viewport = scrollRef.current;
    const row = rowsOfColumn(transcriptRef.current).find((child) => child.dataset.turnId === jumpTarget);
    if (!viewport || !row) {
      setJumpTarget(null);
      if (revealRef.current?.hit.turnId === jumpTarget) queueMicrotask(cancelSearchReveal);
      return;
    }
    if (restoring?.id === jumpTarget) {
      const seat = () => {
        if (!row.isConnected || followingRef.current) return false;
        const { el, offset } = placeLine(row, restoring);
        const top = viewport.scrollTop + el.getBoundingClientRect().top - viewport.getBoundingClientRect().top - offset;
        seatScroller(viewport, Math.max(0, Math.min(top, bottomOf(viewport))));
        correctedTopRef.current = seenTopRef.current = viewport.scrollTop;
        seenBottomRef.current = bottomOf(viewport);
        scrollAnchorRef.current = { el, offset, top: viewport.scrollTop, below: [] };
        syncJump();
        return Math.abs(viewport.scrollTop - top) < 1 && (!restoring.step || el !== row);
      };
      followingRef.current = false;
      // The row may be present while its saved step is still outside the
      // mounted tail. Keep the chunk pinned until the step can be placed.
      let frame = 0;
      const start = performance.now();
      const place = () => {
        if (!seat() && performance.now() - start < OPENING_RAMP_MAX_MS) {
          frame = window.requestAnimationFrame(place);
          return;
        }
        outlineLandingRef.current = { seat, expires: Date.now() + 2000 };
        setJumpTarget(null);
        setReadingPlace(null);
      };
      place();
      return () => window.cancelAnimationFrame(frame);
    }
    const pending = revealRef.current;
    if (pending?.hit.turnId === jumpTarget) {
      stopJumpGlideRef.current?.();
      outlineGlidingRef.current = false;
      queueMicrotask(() => {
        const { signal } = pending.stop;
        if (signal.aborted) return;
        glidingRowRef.current = null;
        setJumpTarget((target) => target === jumpTarget ? null : target);
        void revealRenderedHit(row, pending.hit, signal).then((ranges) => {
          if (signal.aborted || revealRef.current !== pending) return;
          revealRef.current = null;
          setSearchHit(ranges.length ? { id: jumpTarget, pending: false } : null);
          if (!ranges.length) return pending.done(false);
          if (disclosureScrollFrameRef.current !== null) {
            window.cancelAnimationFrame(disclosureScrollFrameRef.current);
            disclosureScrollFrameRef.current = null;
          }
          followingRef.current = false;
          scrollAnchorRef.current = null;
          const active = holdTranscriptHit(row, pending.hit, ranges) ?? ranges[0];
          seatScroller(viewport, viewport.scrollTop + active.getBoundingClientRect().top -
            viewport.getBoundingClientRect().top - JUMP_MARGIN);
          correctedTopRef.current = -1;
          captureScrollAnchor();
          correctedTopRef.current = viewport.scrollTop;
          syncJump();
          pending.done(true);
        }, () => {
          if (revealRef.current === pending) cancelSearchReveal();
        });
      });
      return;
    }
    if (feedFocusRef.current === jumpTarget) {
      feedFocusRef.current = null;
      // Only a feed key rings its row (`index.css`); a click or Tab must not.
      row.dataset.feedFocus = '';
      row.addEventListener('blur', () => delete row.dataset.feedFocus, { once: true });
      row.focus({ preventScroll: true });
    }
    if (glidingRowRef.current === row) return;
    glidingRowRef.current = row;
    followingRef.current = false;
    scrollAnchorRef.current = null;
    const lineOf = () =>
      viewport.scrollTop + row.getBoundingClientRect().top - viewport.getBoundingClientRect().top - JUMP_MARGIN;
    stopJumpGlideRef.current?.();
    outlineGlidingRef.current = true;
    stopJumpGlideRef.current = glideTo(viewport, lineOf, () => {
      stopJumpGlideRef.current = null;
      outlineGlidingRef.current = false;
      glidingRowRef.current = null;
      setJumpTarget((target) => target === jumpTarget ? null : target);
      if (!row.isConnected) return;
      // A replacement may change the line while the native glide is moving.
      // Re-read the live row, not the height that stood in for it before mount.
      const seat = () => {
        if (!row.isConnected) return;
        const end = viewport.scrollHeight - viewport.clientHeight;
        const requested = lineOf();
        const line = Math.max(0, Math.min(requested, end));
        jumpToEndRef.current = requested >= end &&
          (jumpTarget === runningTurnId || (!runningTurnId && index === paintableTurns.length - 1));
        if (Math.abs(viewport.scrollTop - line) >= 0.5) seatScroller(viewport, line);
        scrollAnchorRef.current = {
          el: row,
          offset: row.getBoundingClientRect().top - viewport.getBoundingClientRect().top,
          top: viewport.scrollTop,
          below: [],
        };
        correctedTopRef.current = viewport.scrollTop;
        syncJump();
      };
      if (!readerOwnsScroll()) {
        // WebKit can deliver a new layout one frame after the programmatic scroll.
        // The target, not that transient scroll position, owns the short landing.
        outlineLandingRef.current = { seat, expires: Date.now() + 1_000 };
        seat();
      }
    });
  }, [
    jumpTarget,
    jumpIndex,
    openingReady,
    openingPrefix,
    session?.current_turn_id,
    sid,
    turns,
    restoring,
    pinToEnd,
    paintableTurns,
    windowedTurns,
    runningTurnId,
    loading,
    loadingEarlier,
    earlierRemaining,
    visibleTurnCount,
    hydratedTurnCount,
    captureScrollAnchor,
    syncJump,
  ]);

  // The live voice button starts hands-free voice.
  const requestHandsFreeVoice = async () => {
    if (liveVoiceActive) return;
    if (isVoiceElsewhere) {
      setComposerNotice('Hands-free voice is live in another session. End it before you use the microphone here.');
      return;
    }
    if (Boolean(composerRef.current?.value.trim()) || attachments.length > 0 || pastes.size > 0) {
      setComposerNotice('Send or clear the current message before starting hands-free voice.');
      return;
    }
    if (voiceHandoffRef.current) return;
    const handoff = {};
    const visit = voiceVisitRef.current;
    voiceHandoffRef.current = handoff;
    if (voiceAcquisitionRef.current) voiceAcquisitionRef.current.cancelled = true;
    liveVoicePanel.warm();
    speechOutput.stop();
    if (recordingRef.current) {
      recordingRef.current.socket?.close();
      trackDictationAudio(recordingRef.current.cancel());
      recordingRef.current = null;
      setVoicePhase('idle');
    }
    await dictationAudioSettled()
      .then(() => {
        if (
          !voiceMountedRef.current ||
          voiceVisitRef.current !== visit ||
          voiceHandoffRef.current !== handoff
        ) return;
        setComposerNotice(null);
        setLiveVoiceRequest((previous) => ({ sid, count: previous.count + 1 }));
      })
      .catch(() => {
        if (voiceMountedRef.current && voiceVisitRef.current === visit) {
          setComposerNotice('Microphone cleanup failed. Try again.');
        }
      });
    if (voiceHandoffRef.current === handoff) voiceHandoffRef.current = null;
  };

  // Preserve a recording when a mode gesture finishes it.
  const switchVoiceMode = async () => {
    // Words already spoken belong to the user. A switch gesture during a recording
    // only finishes it, so the words reach the box and the mode stays.
    if (recordingRef.current) {
      await toggleVoice();
      return;
    }
    await requestHandsFreeVoice();
  };

  // A Talk link requests the same voice mode once, after voice support is known.
  const requestHandsFreeVoiceRef = useRef(requestHandsFreeVoice);
  useEffect(() => {
    requestHandsFreeVoiceRef.current = requestHandsFreeVoice;
  });
  const handledTalkRef = useRef<string | undefined>(undefined);
  useEffect(() => {
    if (!talk || !voiceSupported || handledTalkRef.current === talk) return;
    handledTalkRef.current = talk;
    void requestHandsFreeVoiceRef.current();
  }, [talk, voiceSupported]);

  // Recorded audio for a model comes from the + menu. The microphone only dictates.
  const recordAudio = nativeAudio && voicePhase === 'idle';
  const voiceControl = (
    <>
      {voiceSupported && (
        <Button
          variant={voicePhase === 'recording' ? 'composer-recording' : voiceStarting ? 'composer-starting' : 'composer'}
          onMouseDown={keepKeyboard}
          onPointerDown={(event) => {
            dictationPressedRef.current = false;
            if (event.button !== 0 || recordingRef.current || dictationPressRef.current || !voiceSupported) return;
            const press = new Promise<boolean>((resolve) => { dictationPressRef.current = resolve; });
            void toggleVoice(press);
          }}
          onPointerUp={() => {
            if (!dictationPressRef.current) return;
            settleDictationPress(true);
            dictationPressedRef.current = true;
          }}
          onPointerLeave={() => settleDictationPress(false)}
          onPointerCancel={() => settleDictationPress(false)}
          onClick={() => {
            if (dictationPressedRef.current) {
              dictationPressedRef.current = false;
              return;
            }
            void toggleVoice();
          }}
          disabled={liveVoiceActive || voicePhase === 'transcribing' || voiceModel?.status === 'downloading'}
          aria-label={
            voiceStarting
              ? 'Starting microphone'
              : voicePhase === 'recording'
                ? 'Finish dictation'
                : 'Dictate message'
          }
          title="Dictate message"
        >
          <MicIcon />
        </Button>
      )}
      {/* Hands-free voice has its own button; the microphone only dictates. */}
      {voiceSupported && (
        <Button
          variant="composer"
          onMouseDown={keepKeyboard}
          onClick={() => void switchVoiceMode()}
          disabled={isArchived}
          aria-label="Start hands-free voice"
          title="Hands-free voice"
        >
          <LiveVoiceIcon />
        </Button>
      )}
    </>
  );

  // A subagent session takes no input. Its header names its path from the leader.
  const isSubagent = session?.agent?.role === 'subagent';
  // A subagent task with `after` starts when those tasks complete. Until then, its screen says which.
  const selfAgent = isSubagent ? team.agents.find((agent) => agent.session_id === sid) : undefined;
  const waitNote = selfAgent ? waitLine(selfAgent, team.agents) : undefined;
  const headerModel: SessionHeaderModel = {
    title,
    sessionId: sid,
    connected,
    artifacts: {
      count: artifacts.length,
      hasHistory: earlierRemaining > 0 || (session?.turn_count ?? 0) > 0,
      isOpen: artifactsOpen,
    },
    goal: sessionGoal,
    // Only a route on one of several accounts names one (`provider@label/model`).
    route: modelLabel?.includes('@') ? modelLabel : null,
    agentPath: isSubagent && session?.agent ? agentPath(sid, session.agent, team.agents, title) : undefined,
  };
  // The export formats hang under `anchor`: the header menu gives its own control. The key and
  // the palette use the header, or the top of the pane.
  const askExport = (anchor?: AnchorBox) => {
    const surface = surfaceRef.current?.getBoundingClientRect();
    const header = surfaceRef.current?.querySelector('[data-session-header]')?.getBoundingClientRect();
    const top = surface && { top: surface.top, bottom: surface.top, right: surface.right };
    sessionExport.open(client, { id: sid, title: session?.title?.trim() ?? '' }, anchor ?? header ?? top ?? null);
  };
  // A session without turns has nothing to export.
  const canExport = turns.length > 0;
  const revealSearchTarget = useEffectEvent((hit: TranscriptSearchTarget) => void revealTranscriptHit(hit));
  const shownSearchTarget = useRef<TranscriptSearchTarget | undefined>(undefined);
  useEffect(() => {
    if (!isActive || loading || !searchTarget || shownSearchTarget.current === searchTarget) return;
    shownSearchTarget.current = searchTarget;
    revealSearchTarget(searchTarget);
  }, [isActive, loading, searchTarget]);
  const headerCommands: SessionHeaderCommands = {
    exportSession: canExport ? askExport : undefined,
    onMenuOpen: () => { refreshSlashCommands(); void refreshAppLaunchers(); },
    promptAudit: devGateway ? () => setPromptAuditSid(sid) : undefined,
    settings: () => setSettingsOpen(true),
    // The verbs of the session row, in the title menu too. Each gateway answer is the new row.
    pin: session && !isSubagent ? {
      isPinned: isFavorite(session),
      toggle: () => void client.setSessionFavorite(sid, !isFavorite(session)).then(setSession, (cause: Error) => setError(cause.message)),
    } : undefined,
    rename: isSubagent ? undefined : (next: string) =>
      void client.renameSession(sid, next).then(setSession, (cause: Error) => setError(cause.message)),
    fork: canExport && !isSubagent ? () =>
      void client.forkSession(sid).then((forked) => onOpenSession(forked.id, true), (cause: Error) => setError(cause.message)) : undefined,
    archive: session && !isSubagent ? {
      isArchived,
      toggle: () => void client.setSessionArchived(sid, !isArchived).then((row) => {
        archiveRevisionRef.current += 1;
        setRefusedDraft(null);
        setUnarchiveError(null);
        setSession(row);
      }, (cause: Error) => setError(cause.message)),
    } : undefined,
    remove: isSubagent ? undefined : () =>
      void client.deleteSession(sid).then(() => onBack(), (cause: Error) => setError(cause.message)),
    toggleArtifacts: () => {
      setLinkedAttachmentId(null);
      setArtifactsOpen((was) => !was);
    },
  };
  const togglePanel = () => {
    if (pickedApp?.slot === 'sidebar') setPickedAppId(null);
    setPanelChoice(!isPanelOpen);
  };
  const closeApp = () => setPickedAppId(null);
  // The command toggles the only app. With more apps it asks the menu.
  const askApps = () => {
    const only = menuApps.length === 1 ? menuApps[0] : undefined;
    if (only) {
      if (only.id === pickedApp?.view.id) closeApp();
      else openApp(only.id);
    }
    else setAppsAsked((count) => count + 1);
  };
  // The C-x keys and the command palette run the same actions as the controls above.
  const parentId = isSubagent ? session?.agent?.parent_id : undefined;
  useCommands({
    recenter: () => scrollToEnd('smooth'),
    'live-panel': panelViews.length > 0 && (() => { setSideTab('live'); setPickedAppId(null); setPanelChoice(!(isPanelOpen && selectedTab === 'live')); }),
    'session-apps': menuApps.length > 0 && askApps,
    providers: onManageProviders && (() => onManageProviders()),
    'toggle-voice-recording': voiceSupported && (() => void toggleVoice()),
    'toggle-voice-conversation': voiceSupported && (() => void switchVoiceMode()),
    'session-settings': () => setSettingsOpen(true),
    'export-session': canExport && (() => askExport()),
    'agent-parent': !!parentId && (() => onOpenSession(parentId)),
  });
  // ← opens the leader, → the subagent that works, else the newest one.
  const hopTeam = useEffectEvent((event: KeyboardEvent) => {
    if (event.defaultPrevented || event.altKey || event.ctrlKey || event.metaKey || event.shiftKey) return;
    if (arrowsTaken(event.target)) return;
    const target = agentHop(event.key, sid, parentId, agents);
    if (!target) return;
    event.preventDefault();
    if (target === parentId) (onOpenParent ?? onOpenSession)(target);
    else onOpenSession(target);
  });
  useEffect(() => {
    if (!isActive) return;
    window.addEventListener('keydown', hopTeam);
    return () => window.removeEventListener('keydown', hopTeam);
  }, [isActive]);

  const rightPanel = (processes: ReactNode) => (
    <SessionSidebar key={JSON.stringify([panelKey, session?.root])} under={docksPanel ? undefined : surfaceRef}
      client={client} sid={sid} selected={selectedTab} processes={processes}
      onSelect={(id) => { setSideTab(id); setPanelChoice(true); }} onClose={() => setPanelChoice(false)}
      onOpen={openPath}
      files={openFiles.length > 0 && docksPanel ? (
        <FilePanel
                client={client}
                sid={sid}
                files={openFiles}
                active={activeFile}
                onSelect={setActiveFile}
                onCloseFile={closeFile}
                onClose={() => setOpenFiles([])}
                comments={fileComments}
                onAddComment={addFileComment}
                onDropComment={dropFileComment}
                onPrompt={promptFileComments}
              />
      ) : null}
      review={reviewAvailable ? <SessionReview key={sid} client={client} sid={sid} target={reviewTarget} /> : null}
      live={panelViews.length ? (
        <LivePanel
                key={backgroundPanel?.press}
                initialViewId={backgroundPanel?.id}
                views={panelViews}
                client={client}
                sid={sid}
                onClose={() => setPanelChoice(false)}
              />
      ) : null}
    />
  );
  const canSuggest = !!prediction && !running && !queued.length && !attachments.length &&
    voicePhase === 'idle' && !inVoice && !isArchived;
  const showPrediction = canSuggest && !prompt;
  function acceptPrediction() {
    if (!showPrediction || composerRef.current?.value) return;
    dismissPrediction();
    setPrompt(prediction);
    composerRef.current?.focus();
  }

  const screen = (
    <AttachImageContext.Provider value={attachCapturedImage}>
      <SessionAppViewsContext.Provider value={sessionAppViews}>
      <SessionAppsReadContext.Provider value={isAppsRead}>
      <AppRevealContext.Provider value={revealApp}>
      <SessionRootsContext.Provider value={sessionRoots}>
        <div className="relative flex h-full min-h-0 w-full">
        <section
          // Every layer that belongs to THIS session — an opened run, the paste editor —
          // stands in here, so it covers the pane and never the desk beside it. The pane
          // has no entry fade: every switch remounts it, and a fade from blank is a flicker.
          data-session-surface
          ref={surfaceRef}
          // A hover note, such as the task of an agent, stays in this pane below its header.
          data-hover-note-bounds
          className={`relative flex h-full min-h-0 min-w-0 flex-1 flex-col overflow-hidden bg-ink`}
        >
          {/* A run BLOCKED on the operator (`vis.request_human_input`) parks until it
           is answered. Its overlay stands in THIS pane, so a waiting question
           never covers the desk beside it — the TUI shows the same form. */}
          <HumanInputPrompt client={client} subscriptions={subscriptions} sid={sid} withSessionOpen />
          {sessionExport.menu}
          {settingsOpen && (
            <ScopedSettingsScreen client={client} target={{ ...settingsTarget, label: headerModel.title }} onClose={() => setSettingsOpen(false)} />
          )}
          {promptAuditSid === sid && (
            <PromptAudit client={client} sid={sid} onClose={() => setPromptAuditSid(null)} />
          )}
          <SessionHeader
              navigation={navigation}
              model={headerModel}
              commands={headerCommands}
              panel={{ isOpen: isPanelOpen, onToggle: togglePanel }}
              apps={
                menuApps.length > 0
                  ? { items: menuApps, openId: pickedApp?.view.id ?? null, onPick: openApp, onClose: closeApp, asked: appsAsked }
                  : undefined
              }
            />
          {pickedApp?.slot === 'sheet' && (
            <SessionAppSlot client={client} sid={sid} view={pickedApp.view} slot="sheet" onClose={closeApp} />
          )}
          {routerOpen && (
            <ProviderRouterDialog
              client={client}
              sid={sid}
              onClose={() => {
                setRouterOpen(false);
                const selection = modelSelection.current;
                modelSelection.current = null;
                const editor = composerRef.current;
                if (editor && selection) {
                  editor.focus({ preventScroll: true });
                  editor.setSelectionRange(selection.start, selection.end);
                }
              }}
              pin={modelPref}
              onPicked={commitModelPref}
              anchor={routerAnchor}
              knobs={pickerKnobs}
              reasoning={reasoningPick ? {
                label: reasoningPick.setting.label,
                value: reasoningLevel,
                choices: reasoningPick.choices,
                busy: reasoningBusy,
                choose: (value: string) => chooseReasoning(reasoningPick.setting, value),
              } : undefined}
            />
          )}

          {editingPaste && (
            <PasteEditor
              key={editingPaste.id}
              paste={editingPaste}
              onDismiss={closePasteEditor}
              onSave={savePasteEdit}
            />
          )}

          <div className="relative flex min-h-0 flex-1 flex-col">
            {/* Toasts float over the top-left corner of the transcript rectangle, outside
            the scroller, so they stay put while the transcript scrolls and never cover the
            sidebar. */}
            {notices.page && (
              <div className="pointer-events-none absolute top-3 left-3 z-20 flex w-[calc(100%-1.5rem)] max-w-sm flex-col">
                <NoticeToast notices={notices} />
              </div>
            )}
            {/* The gallery belongs to this session but not to this transcript rectangle:
            it portals into the viewport-pinned shell, so its full-screen contract includes
            the session header and every detail opened from it inherits the whole glass. */}
            {artifactsOpen && (
              <ArtifactsSheet
                client={client}
                sid={sid}
                artifacts={artifacts}
                initialArtifact={linkedArtifact}
                voiceControl={isVoicePanelShown ? <div ref={setVoiceControlsTarget} /> : undefined}
                onClose={closeArtifacts}
              />
            )}
            {/* The scroller is deliberately NOT a live region. role="log" implies
            aria-live="polite", and WebKit answers that by keeping an AXLiveRegionNode
            set for the subtree and re-diffing it on every mutation: with a whole
            transcript inside, a streaming turn pegged the WebContent process at ~100%
            CPU indefinitely (sampled on device: 3505 of 3609 main-thread samples in
            -[UIKitWebAccessibilityObjectWrapper _performLiveRegionUpdate] ->
            -[AXLiveRegionNode isEqual:]). Streaming is announced instead by the small
            sr-only role="status" node each turn renders, which is what a screen reader
            actually wants: one short phase message, not the entire log re-scanned. */}
            <div
              ref={scrollRef}
              className={`${TRANSCRIPT_SCROLLER_CLASS} bg-ink`}
              data-keeps-reading-position
              onClickCapture={handleDisclosureClick}
              onScroll={handleScroll}
              onPointerDown={releasePin}
              onWheel={releasePin}
              onTouchMove={releasePin}
              role="region"
              aria-label="Transcript"
            >
              <div ref={ballastRef} aria-hidden="true" data-scroll-ballast="" />
              <div
                ref={transcriptRef}
                role="feed"
                aria-label="Session turns"
                aria-busy={loading || loadingEarlier || jumpTarget !== null || revealTarget !== null}
                onKeyDown={handleFeedKey}
                className={transcriptColumnClass({ empty: !turns.length && !runningTurn })}
              >
                {error && <Alert variant="destructive">{error}</Alert>}

                <>
                  {/* Keep the new-session cue fluid: it shares the scroller's available
                height, including when a software keyboard changes it. */}
                  {!turns.length && !runningTurn && isSubagent ? (
                    // A subagent takes no input, so it has no new-session cue: the foot of its
                    // transcript says why it did not start.
                    waitNote ? (
                      <p className="mt-auto type-session-copy text-dialog-hint first-letter:casing-heading" role="status" data-agent-wait="">
                        {waitNote}
                      </p>
                    ) : null
                  ) : !turns.length && !runningTurn && !isArchived ? (
                    <div className="flex min-h-0 flex-1 flex-col items-center justify-center px-(--layout-md) text-center transition-[opacity,transform,translate,scale,rotate] duration-300 starting:translate-y-2 starting:opacity-0 motion-reduce:transition-none">
                      <BrandLogo className="h-14 max-w-full object-contain sm:h-16" />
                      <div className="mt-(--layout-lg) max-w-md">
                        {session ? (
                          <WelcomeProjectPicker key={sid} client={client} session={session} onChange={setSession} />
                        ) : (
                          <h2 className="type-page emphasis-heading text-balance text-dialog-foreground">What's next?</h2>
                        )}
                        <p className="mt-(--layout-xs) type-session-copy text-balance text-dialog-hint">
                          Describe a change, ask about the code, or paste a screenshot.
                        </p>
                      </div>
                    </div>
                  ) : null}

                  {earlierTotal > 0 && (
                    // Not anchorable: this row is pinned above the history it loads, so
                    // its own top never moves and anchoring on it would hold nothing
                    // while 40 000 px lands underneath it.
                    <div ref={earlierMarkRef} data-anchor="skip" data-earlier-turns="">
                      {earlierFailed && (
                        <LoadMore
                          aria-label="Try loading earlier turns again"
                          variant="destructive"
                          onClick={() => {
                            setEarlierFailed(false);
                            setError(null);
                          }}
                        >
                          Try again
                        </LoadMore>
                      )}
                    </div>
                  )}

                  <TraceGrowthContext.Provider value={followTraceGrowth}>
                    <TurnChunks turns={visibleTurns} rows={turnRows} pinnedTurnId={pinnedTurnId} />
                    {settlingRow}
                    {liveRow}
                  </TraceGrowthContext.Provider>
                </>
              </div>
            </div>
            {pickedApp?.slot === 'chat' && (
              <SessionAppSlot client={client} sid={sid} view={pickedApp.view} slot="chat" onClose={closeApp} />
            )}
            {(restoring || (loading && (!runningTurn || (openingPrefix?.sid === sid && openingPrefix.tid === runningTurn.id)) && !settlingTurn)) && (
              <div className="absolute inset-0 z-10 flex items-center justify-center bg-ink">
                <LoadingSession
                  ready={Math.min(hydratedTurnCount, visibleTurnCount, turns.length)}
                  total={Math.min(visibleTurnCount, turns.length)}
                />
              </div>
            )}
          </div>

          {/* `sm:pt-(--layout-sm)`, never `sm:py-(--layout-sm)`: the `sm` variant is emitted after the base
            rules, so a shorthand there would drop `--safe-bottom` — and `sm` is
            exactly where a phone lands when it is turned on its side, home
            indicator included.

            It is HIDDEN while the artifacts sheet is open. The sheet is the whole box
            then, and a composer standing under a screen of thumbnails is a band of
            chrome for a message nobody is writing — on a tablet it is the biggest thing
            on a screen that is not about it. Hidden rather than unmounted, so the draft,
            the caret and the queued turns survive a look at what the session made. */}
          <footer
            style={safeBottomStyle}
            className={`relative z-10 shrink-0 ${isArchived && !isSubagent ? 'bg-panel-2' : 'bg-ink'} ${isSubagent || isArchived ? 'pb-layout-bottom pl-(--layout-safe-left) pr-(--layout-safe-right)' : 'border-t border-edge pt-(--layout-sm) pb-layout-bottom-extra pl-(--layout-safe-left-plus-sm) pr-(--layout-safe-right-plus-sm) sm:pl-(--layout-safe-left-plus-md) sm:pr-(--layout-safe-right-plus-md)'} ${artifactsOpen ? 'hidden' : ''}`}
          >
            {/* The composer fills the footer edge to edge and top to bottom. The footer's
              top line is its one border; focus shows as an accent line inside it. It takes the
              footer's ground, so the card, the footer and the buttons read as one surface. */}
            {/* Anchored to the footer's top edge, so it always clears the queue
              tray and composer no matter how tall they grow. Hidden while a
              completion list occupies the same strip. */}
            {showJump && !fileMatches.length && !slashMatches.length && (
              <Button
                variant="plain"
                nativeClick
                className={cn(JUMP_TO_LATEST_CLASS, 'absolute bottom-full left-1/2 z-20 mb-(--layout-sm) -translate-x-1/2')}
                onClick={() => scrollToEnd('smooth')}
              >
                <ArrowDownIcon className="size-3" />
                {remainingMessages} {remainingMessages === 1 ? 'message' : 'messages'}
              </Button>
            )}

            {runningTurn?.status === 'running' && (
              <div data-live-phase className="w-full min-w-0 pb-(--layout-sm)">
                <TurnPhaseLine
                  docked
                  phase={runningTurnPhase(
                    paintedRunningTurn ?? runningTurn,
                    connected,
                    sessionRoots,
                    watching,
                    sessionAgentName ?? 'Vis',
                  )}
                  wait={connected && !runningTurn.cancelling ? runningTurn.progress?.wait : undefined}
                  busy={connected && !runningTurn.cancelling ? runningTurn.progress?.busy : undefined}
                  startedAt={
                    (connected && !runningTurn.cancelling
                      ? runningTurn.progress?.extensionWaitStartedAt
                      : undefined) ?? runningTurn.startedAt
                  }
                />
              </div>
            )}

            {/* The live team of this session, above the composer. */}
            <AgentDock
              agents={agents}
              clocks={clocks}
              sid={sid}
              runningTurnId={runningTurnId}
              onOpen={onOpenSession}
              leader={runningLeader}
            />

            {/* A subagent session takes no input: its leader gives it work. */}
            {!isSubagent && (
              <>

              {isArchived && (
                <SessionArchivedBar
                  archivedAt={session?.archived_at}
                  isUnarchiving={isUnarchiving}
                  error={unarchiveError?.key === draftMessageId ? unarchiveError.message : null}
                  onUnarchive={() => void unarchive()}
                />
              )}
              {/* Keep the draft mounted while the footer replaces the input controls. */}
              <div className={isArchived ? 'hidden' : 'contents'} hidden={isArchived}>
              {isVoicePanelShown && (
                <div className="mb-(--layout-compact) empty:hidden">
                  <LiveVoicePanel
                    key={`${client.base}:${sid}`}
                    client={client}
                    sid={sid}
                    title={title}
                    startRequest={liveVoiceRequest.sid === sid ? liveVoiceRequest.count : 0}
                    controlsTarget={voiceControlsTarget}
                    toolbar={voiceToolbar}
                    disabled={voiceStarting || voicePhase !== 'idle'}
                    onActive={setLiveVoiceActive}
                    onBegin={() => speechOutput.stop()}
                  />
                </div>
              )}

              {queueEdit?.sid === sid && (
                <QueueEditDialog
                  edit={queueEdit}
                  client={client}
                  limits={advertisedAttachmentLimits}
                  onClose={() => setQueueEdit(null)}
                  onSaved={(row, authored) => {
                    if (queueDeltasRef.current.get(row.turnId)?.row === null) return;
                    rememberQueued(row.turnId, authored);
                    noteQueueDelta(row.turnId, row);
                    setQueued((rows) => rows.map((item) => item.turnId === row.turnId ? { ...item, ...row } : item));
                  }}
                />
              )}
              <QueuedTurnsTray
                key={sid}
                client={client}
                sid={sid}
                queued={visibleQueue}
                paused={queuePaused}
                running={running}
                moving={queueMove !== null}
                onMove={moveQueued}
                onEdit={editQueued}
                onError={setError}
              />
              {/* The composer card: the draft and its controls. Its own ground and frame set
                it apart from the transcript; focus lights the frame. The queue and the
                completion lists join its top edge, so its top corners go square under them. */}
              <div data-composer-card className="relative border border-edge bg-input transition-colors"
              >
                <ComposerSuggestions
                  kind="files"
                  items={fileMatches}
                  selectedIndex={fileIndex}
                  onSelect={(file) => completeFile(file.name)}
                />
                <ComposerSuggestions
                  kind="slashes"
                  items={slashMatches}
                  selectedIndex={slashIndex}
                  onSelect={completeSlash}
                />

              {/* The C-x band stands above this frame, as wide as it. */}
              <div
                data-chord-anchor
                onDragEnter={handleDragOver}
                onDragOver={handleDragOver}
                onDragLeave={handleDragLeave}
                onDrop={handleDrop}
                className={`relative border-0 bg-transparent transition-colors ${dropActive ? 'ring-1 ring-accent ring-inset' : ''}`}
              >
                <ComposerPayloadShelf
                  attachments={shelvedAttachments}
                  comments={pendingComments}
                  commands={payloadCommands}
                />

                {(composerNotice ||
                  (securePage && voiceModel?.status === 'downloading') ||
                  (voiceRequested && voiceModel?.status !== 'ready')) && (
                  <div className="pointer-events-none absolute bottom-full left-0 mb-(--layout-sm) flex max-w-full items-center gap-(--layout-xs) whitespace-pre-line border border-dialog-edge bg-panel px-(--layout-sm) py-(--layout-hairline) face-app type-session-badge text-dialog-hint transition-[opacity,transform,translate,scale,rotate] duration-150 starting:translate-y-1 starting:opacity-0 motion-reduce:transition-none">
                    {composerNotice ? (
                      <>
                        <span className="min-w-0 break-words">{composerNotice}</span>
                        {typeof notice === 'object' && notice?.recording && (
                          <ButtonBase
                            type="button"
                            className="pointer-events-auto shrink-0 underline"
                            onClick={() => { if (notice.recording) downloadArtifact(notice.recording, 'dictation.wav'); }}
                          >
                            Save audio
                          </ButtonBase>
                        )}
                        <CloseButton
                          type="button"
                          size="sm"
                          className="pointer-events-auto size-5 mouse:size-5"
                          aria-label="Dismiss notice"
                          onMouseDown={keepKeyboard}
                          onClick={() => setComposerNotice(null)}
                        />
                      </>
                    ) : voiceModel?.status === 'downloading' ? (
                      <>
                        {voiceModel.phase === 'extracting'
                          ? 'Unpacking voice model'
                          : 'Downloading voice model'}
                        {voiceModel.progress == null ? '…' : ` · ${Math.round(voiceModel.progress)}%`}
                      </>
                    ) : voiceModel?.status === 'failed' ? (
                      <>
                        Voice model failed
                        {voiceModel.error ? ` · ${voiceModel.error}` : ''}
                      </>
                    ) : voiceModel?.status === 'absent' ? (
                      <>Tap the microphone to install the local voice model</>
                    ) : null}
                  </div>
                )}

                {/* The draft on top; attach and voice on the left under it, then the
                  model, stop and send on the right. 12px at the sides, 8px above and below.
                  A full-width rule parts the draft from the controls. */}
                <div className="flex flex-col gap-(--layout-compact) px-(--layout-control) py-(--layout-compact) sm:gap-(--layout-gap) sm:px-(--layout-md) sm:py-(--layout-sm)">
                  {/* A suggestion is ghost text in the empty box, as in Codex. Box and ghost
                    share one grid cell, so the box grows to the ghost's height. */}
                  <div className="grid min-w-0">
                  <ComposerEditor
                    editorRef={composerRef}
                    marks={composerMarks}
                    slashCompleted={slashDismissed}
                    commands={markCommands}
                    disabled={inVoice || voicePhase === 'recording' || (voicePhase === 'transcribing' && !!voicePreview) || isArchived}
                    placeholder={
                      inVoice
                        ? !liveView || liveView.phase === 'starting'
                          ? 'Connecting…'
                          : liveView.muted
                            ? 'Microphone muted'
                            : liveView.state?.output === 'playing' && !liveView.outputMuted
                              ? 'Speaking…'
                              : 'Listening…'
                        : showPrediction
                        ? ''
                        : voicePhase === 'recording'
                        ? 'Listening…'
                        : voiceStarting
                          ? 'Starting microphone…'
                          : running
                          ? `Message ${sessionAgentName ?? 'Vis'} — queues next`
                          : `Message ${sessionAgentName ?? 'Vis'} or type / or @`
                    }
                    aria-label={`Message ${sessionAgentName ?? 'Vis'}`}
                    // Both completion menus are anchored to this box and are mutually
                    // exclusive (`fileMention` is only computed while the slash menu is shut),
                    // so the announced popup must name whichever one is actually open.
                    aria-controls={
                      fileMatches.length
                        ? composerSuggestionListId('files')
                        : slashMatches.length
                          ? composerSuggestionListId('slashes')
                          : undefined
                    }
                    aria-autocomplete="list"
                    aria-haspopup="listbox"
                    // The box grows with its text up to 80px, then scrolls. Its own height is
                    // one line: 16px between 8px paddings, 28px with a mouse.
                    className="col-start-1 row-start-1 block max-h-[calc(4lh+1rem)] mouse:max-h-[calc(4lh+0.75rem)] min-h-8 w-full cursor-text overflow-y-auto overscroll-y-contain whitespace-pre-wrap break-words border-0 bg-transparent pr-(--layout-xs) pl-0 py-(--layout-sm) type-composer text-dialog-foreground outline-none empty:before:pointer-events-none empty:before:relative empty:before:-top-px mouse:empty:before:-top-[0.5px] empty:before:whitespace-nowrap empty:before:text-dialog-hint empty:before:content-[attr(data-placeholder)] aria-disabled:text-cancelled-foreground mouse:min-h-7 mouse:py-(--layout-compact)"
                    onPaste={handlePaste}
                    onCopy={handleComposerCopy}
                    onFocus={pinBeforeComposerGrowth}
                    onCaret={(editor) => {
                      const position = editor.selectionStart;
                      startTransition(() => setCaret(position));
                    }}
                    onEdit={(editor, deletedText) => {
                      const text = editor.value;
                      const position = editor.selectionStart;
                      if (deletedText) dropDeletedAttachments(deletedText, text);
                      const detached = detachLostReferences(text, attachmentsRef.current);
                      if (detached !== attachmentsRef.current) {
                        setAttachments(detached);
                        if (!detached.some((attachment) => attachment.reference))
                          imageCounterRef.current = 0;
                      }
                      recordComposerDraft(text);
                      startTransition(() => {
                        setPromptSnapshot(confirmedText(text));
                        setCaret(position);
                        setSlashIndex(0);
                        setSlashDismissed(false);
                        setFileIndex(0);
                        setFileDismissed(false);
                      });
                    }}
                    onKeyDown={(event) => {
                      if (event.defaultPrevented) return;
                      if (showPrediction && event.key === 'Tab' && !event.shiftKey && !event.ctrlKey && !event.altKey && !event.metaKey) {
                        event.preventDefault();
                        acceptPrediction();
                        return;
                      }
                      const enterSends = isSubmitEnter(event.nativeEvent);
                      if (fileMatches.length) {
                        if (event.key === 'ArrowDown' || event.key === 'ArrowUp') {
                          event.preventDefault();
                          const delta = event.key === 'ArrowDown' ? 1 : -1;
                          setFileIndex(
                            (current) => (current + delta + fileMatches.length) % fileMatches.length,
                          );
                          return;
                        }
                        if (
                          (event.key === 'Tab' || enterSends) &&
                          selectedFile
                        ) {
                          event.preventDefault();
                          completeFile(selectedFile.name);
                          return;
                        }
                        if (event.key === 'Escape') {
                          event.preventDefault();
                          setFileDismissed(true);
                          return;
                        }
                      }
                      if (
                        slashMatches.length &&
                        (event.key === 'ArrowDown' || event.key === 'ArrowUp')
                      ) {
                        event.preventDefault();
                        const delta = event.key === 'ArrowDown' ? 1 : -1;
                        setSlashIndex(
                          (current) => (current + delta + slashMatches.length) % slashMatches.length,
                        );
                        return;
                      }
                      if (slashMatches.length && event.key === 'Tab' && selectedSlash) {
                        event.preventDefault();
                        completeSlash(selectedSlash);
                        return;
                      }
                      if (slashMatches.length && event.key === 'Escape') {
                        event.preventDefault();
                        setSlashDismissed(true);
                        return;
                      }
                      if (
                        event.key === 'Escape' && canSuggest && event.currentTarget.value &&
                        !event.nativeEvent.isComposing && !isLayerUp()
                      ) {
                        event.preventDefault();
                        setPrompt('');
                        return;
                      }
                      // Page Up and Page Down page the transcript, as they do with the
                      // focus in it. A text field keeps these keys for its caret, so the
                      // composer, which holds the focus on desktop and web, swallowed them.
                      if (
                        (event.key === 'PageUp' || event.key === 'PageDown') &&
                        !event.nativeEvent.isComposing &&
                        !event.altKey &&
                        !event.ctrlKey &&
                        !event.metaKey &&
                        !event.shiftKey &&
                        scrollRef.current
                      ) {
                        event.preventDefault();
                        noteReaderGesture();
                        const viewport = scrollRef.current;
                        const page = viewport.clientHeight * PAGE_KEY_STEP;
                        viewport.scrollBy({ top: event.key === 'PageUp' ? -page : page, behavior: 'smooth' });
                        return;
                      }
                      // Shell-like recall (#372): ↑ on the first line brings back the
                      // previous prompt, ↓ on the last line steps forward to the draft.
                      // The open menus above own the arrows first.
                      if (
                        (event.key === 'ArrowUp' || event.key === 'ArrowDown') &&
                        !event.nativeEvent.isComposing &&
                        !event.altKey &&
                        !event.ctrlKey &&
                        !event.metaKey &&
                        !event.shiftKey
                      ) {
                        const editor = event.currentTarget;
                        const value = editor.value;
                        const up = event.key === 'ArrowUp';
                        const atEdge = (up ? isCaretOnFirstLine : isCaretOnLastLine)(
                          value,
                          editor.selectionStart,
                          editor.selectionEnd,
                        );
                        // A send or an edit ends the recall: the shown text is no longer
                        // the recalled prompt.
                        const recall =
                          promptRecallRef.current &&
                          recallHistory[promptRecallRef.current.index]?.text === value
                            ? promptRecallRef.current
                            : null;
                        const step = atEdge
                          ? stepPromptRecall(recallHistory.map((entry) => entry.text), recall, up ? -1 : 1, value)
                          : null;
                        if (step) {
                          event.preventDefault();
                          if (!recall) {
                            recallDraftRef.current = {
                              attachments: attachmentsRef.current,
                              counter: imageCounterRef.current,
                            };
                          }
                          promptRecallRef.current = step.recall;
                          setPrompt(step.text);
                          recallAttachments(step.recall, step.text);
                          editor.setSelectionRange(step.text.length, step.text.length);
                          recordComposerDraft(step.text);
                          // A recalled command does not open the menus; the draft does.
                          const recalled = step.recall !== null;
                          startTransition(() => {
                            setCaret(step.text.length);
                            setSlashIndex(0);
                            setSlashDismissed(recalled);
                            setFileIndex(0);
                            setFileDismissed(recalled);
                          });
                          return;
                        }
                      }
                      if (enterSends) {
                        event.preventDefault();
                        if (
                          selectedSlash &&
                          slashText.toLowerCase() !== selectedSlash.name.toLowerCase()
                        ) {
                          completeSlash(selectedSlash);
                        } else {
                          void send();
                        }
                      }
                    }}
                  />
                  {showPrediction && (
                    <span
                      data-suggestion
                      className="pointer-events-none col-start-1 row-start-1 line-clamp-4 break-words py-(--layout-sm) pr-(--layout-xs) type-composer text-dialog-hint mouse:py-(--layout-compact)"
                    >
                      {prediction}{' '}
                      {/* One box: inline-block keeps it from breaking over two lines. Touch has no
                        Tab, so the pill itself accepts; a tap on the ghost only focuses the box. */}
                      <ButtonBase
                        type="button"
                        className="app-focus-ring pointer-events-auto inline-block whitespace-nowrap bg-hover px-(--layout-compact) py-(--layout-hairline) align-[1px] type-session-badge rhythm-badge text-dialog-hint hover:text-dialog-foreground"
                        aria-label={`Suggestion: ${prediction}`}
                        onMouseDown={keepKeyboard}
                        onClick={acceptPrediction}
                      >
                        <span className="mouse:hidden">Tap to accept</span>
                        <span className="hidden mouse:inline">Tab to accept</span>
                      </ButtonBase>
                    </span>
                  )}
                  </div>

                  {/* No control carries a box of its own: one gap spaces both groups. */}
                  <div className="flex items-center gap-(--layout-lg)">
                  {/* +, microphone and live voice carry no box of their own: the gap spaces them. */}
                  <div className="flex items-center gap-(--layout-lg)">
                  <ComposerAttachmentPicker
                    accept={attachmentIntake.accept}
                    disabled={attachmentIntake.disabled}
                    commands={attachmentCommands}
                  />
                  {/* The microphone dictates; live voice sits beside it. Recording is in the + menu. */}
                  {!inVoice && voiceControl}
                  <div className="contents" ref={setVoiceToolbar} />
                  </div>
                  {isActive && (nativeAudio || videoRoute) && (
                    <NativeRecorder
                      key={sid}
                      trigger={startRecording}
                      compactAudio={currentRecorder?.provider === 'openai-codex' && advertisedAttachmentLimits?.mediaTypes.includes('audio/mp4')}
                      maxAudioBytes={advertisedAttachmentLimits?.maxAudioBytes}
                      maxVideoBytes={advertisedAttachmentLimits?.maxVideoBytes}
                      audio={recordAudio}
                      video={!!videoRoute}
                      switchTo={videoRoute && videoRoute !== currentRecorder ? `${videoRoute.provider}/${videoRoute.model}` : undefined}
                      disabled={recordingDisabled}
                      onFile={attachRecording}
                      onError={setComposerNotice}
                      onBusy={setRecorderBusy}
                    />
                  )}
                  <div className="min-w-0 flex-1" />
                  <ComposerResponseControls controls={responseControls} />
                  {/* The stop affordance retires the moment the cancel is
                    accepted: the running-turn bubble then carries the single "Vis is
                    cancelling" line, and the finished turn carries "Cancelled by
                    user." — one state at a time, never a button offering to cancel a
                    cancel. */}
                  {/* Stop shows only while a turn runs; the draft has its own row, so the
                    rail may change width without moving the caret. */}
                  {activeWork && !runningTurn?.cancelling && (
                  <div className="grid shrink-0 place-items-center">
                      <Button
                        variant="composer-stop"
                        onMouseDown={keepKeyboard}
                        onClick={cancel}
                        aria-label="Stop response"
                      >
                        <StopIcon className="text-err" />
                      </Button>
                  </div>
                  )}
                  <Button
                    variant="composer-send"
                    // The one filled control in the card: send is the main action.
                    className="text-accent-ink enabled:hover:text-white disabled:text-muted"
                    onMouseDown={keepKeyboard}
                    onClick={() => {
                      // The composer stays focused, so iOS keeps one stable keyboard and
                      // viewport while the answer starts streaming.
                      void send();
                    }}
                    // Native keyboard edits can precede React's change event. An
                    // empty React snapshot must not block the press that reads the
                    // live textarea; send() already rejects genuinely empty input.
                    disabled={inVoice || voicePhase !== 'idle' || nativeBusy || isArchived}
                    aria-label={running ? 'Queue message' : 'Send message'}
                    title={running ? 'Queue behind the running turn' : 'Send'}
                  >
                    <SendIcon />
                  </Button>
                  </div>
                </div>
              </div>
              </div>
              </div>
              </>
            )}
          </footer>
        </section>
          {pickedApp?.slot === 'sidebar' && (
            <SessionAppSlot client={client} sid={sid} view={pickedApp.view} slot="sidebar" onClose={closeApp} />
          )}
          <BackgroundTasks key={JSON.stringify([client.base, sid])} client={client} subscriptions={subscriptions}
            sid={sid} views={sessionLiveViews} enabled={!!subscriptions && isActive && !artifactsOpen && !isSubagent}
            open={isPanelOpen && selectedTab === 'processes'} onClose={() => setPanelChoice(false)}
            onOpen={() => {
              if (pickedApp?.slot === 'sidebar') setPickedAppId(null);
              setSideTab('processes');
              setPanelChoice(true);
            }}
            onOpenView={(view) => {
              if (livePlacement(view) === 'panel') {
                if (pickedApp?.slot === 'sidebar') setPickedAppId(null);
                setSideTab('live');
                setBackgroundPanel((held) => ({ id: view.id, press: (held?.press ?? 0) + 1 }));
                setPanelChoice(true);
              } else {
                const target = surfaceRef.current?.querySelector<HTMLElement>(`[data-live-view-id="${CSS.escape(view.id)}"]`);
                target?.scrollIntoView({ block: 'nearest' });
                target?.focus({ preventScroll: true });
              }
            }}>
            {(processes) => isPanelOpen && (docksPanel ? (
              <ResizablePanel panelKey={panelKey}>{rightPanel(processes)}</ResizablePanel>
            ) : rightPanel(processes))}
          </BackgroundTasks>
        </div>
      </SessionRootsContext.Provider>
      </AppRevealContext.Provider>
      </SessionAppsReadContext.Provider>
      </SessionAppViewsContext.Provider>
    </AttachImageContext.Provider>
  );
  return (
    <ActivityHistoryContext.Provider value={activityHistorySource}>
      <OpenPathContext.Provider value={openPath}>
        <OpenSessionContext.Provider value={onOpenSession}>
        <ArtifactLinkContext.Provider value={artifactLinks}>
        <CodeCommentsContext.Provider value={codeComments}>
          <ProviderSettingsContext.Provider value={onManageProviders}>
            <ReviewPathContext value={reviewAvailable ? openReviewPath : null}>
              <SessionLinksContext.Provider value={client}>
                <VisualizationPrompt.Provider value={isArchived || isSubagent ? null : promptDesign}>
                  <PreviewSession.Provider value={previewSession}>
                    <DraftVoiceContext.Provider value={previewSession}>
                      <SlashCatalog.Provider value={slashCommands}>{screen}</SlashCatalog.Provider>
                    </DraftVoiceContext.Provider>
                  </PreviewSession.Provider>
                </VisualizationPrompt.Provider>
              </SessionLinksContext.Provider>
            </ReviewPathContext>
          </ProviderSettingsContext.Provider>
        </CodeCommentsContext.Provider>
        </ArtifactLinkContext.Provider>
        </OpenSessionContext.Provider>
        {previewed ? (
          <FilePreview
            client={client}
            sid={sid}
            path={previewed.path}
            line={previewed.line}
            onClose={() => setPreviewed(null)}
          />
        ) : null}
      </OpenPathContext.Provider>
    </ActivityHistoryContext.Provider>
  );
}
