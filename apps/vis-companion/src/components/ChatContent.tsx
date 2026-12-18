import { flushSync } from 'react-dom';
import {
  Children,
  createContext,
  Fragment,
  isValidElement,
  memo,
  useCallback,
  useContext,
  useDeferredValue,
  useEffect,
  useLayoutEffect,
  useMemo,
  useRef,
  useState,
  type ComponentProps,
  type CSSProperties,
  type PointerEvent as ReactPointerEvent,
  type ReactNode,
} from 'react';
import { CODE_DEFAULT_CLASS, highlightSegments, type SyntaxSegment } from '../lib/syntax';
import { fetchArtifact } from '../lib/artifact-fetch';
import { useClock } from '../lib/clock';
import { ChunkHoldContext, useChunkDisclosure, useHoldChunk } from '../lib/chunk-hold';
import { ArtifactLinkContext } from '../lib/artifact-links';
import { councilRequestContent, councilSender } from '../lib/council-request';
import { DataTable } from './DataTable';
import { DocPreview, DocStack, docStackSummary } from './DocArtifact';
import { McpAppAttachment } from './McpApp';
import { LiveRunDialog, LiveRunRow, liveRunName } from './LiveArtifact';
import { AppAttachmentRow } from './AppAttachment';
import { LiveView } from './LiveView';
import { MermaidBlock } from './MermaidBlock';
import { JustifiedProse } from './JustifiedProse';
import {
  APP_ATTACHMENT_MEDIA,
  liveOwnerMatches,
  livePlacement,
  type LiveView as LiveViewModel,
  type LiveViewOwner,
} from '../lib/live-view';
import {
  ActivityPanel,
  ActivityAttachmentContext,
  ActivityTally,
  activityCostParts,
  activityStatePart,
} from './ActivityPanel';
import {
  failedVerdicts,
  mergeActivity,
  settleActivity,
  type ActivityProjection,
} from '../lib/activity';
import {
  formCodeLanguage,
  isRuntimeCodeBlock,
  useCodeShown,
  useStepsSummarized,
} from '../lib/transcript-display';
import { isForkNotice, isLeaderCancelNotice, outlineEntry, PREVIEW_WIDTH } from '../lib/transcript-outline';
import { useStickyOverlay } from '../lib/sticky-overlay';
import {
  advanceSplit,
  blockStartsOf,
  remarkMessageGfm,
  wholeSplit,
  type SplitPiece,
} from '../lib/markdown-trees';
import { AlertIcon, ArrowOutIcon, CheckIcon, ChevronIcon, ImageIcon, MoreIcon, PasteIcon, PauseIcon, PlayIcon, ReplyIcon } from './icons';
import { archiveOpenVerb, keepArchive } from '../lib/artifact-open';
import { artifactShareVerb, shareArtifact } from '../lib/artifact-share';
import {
  artifactMedia,
  isDocMedia,
  isZipMedia,
  attachmentBytes,
  attachmentIsApp,
  attachmentIsMcpApp,
  attachmentIsAudio,
  attachmentIsDoc,
  attachmentIsImage,
  attachmentIsLive,
  attachmentIsPlayable,
  attachmentIsReference,
  attachmentIsVideo,
  collapseAttachmentVersions,
  pageBySize,
  RAIL_PAGE,
} from '../lib/artifacts';
import { ReferenceAttachment } from './ReferenceAttachment';
import { captionsFor, parseSubtitles, subtitleSegments } from '../lib/subtitles';
import {
  Button,
  CloseButton,
  InlineButton,
  LoadMore,
} from '@/components/ui/button';
import { THINKING_LABEL } from '@/components/ui/classes';
import { CollapsibleTrigger, CollapsibleContent } from '@/components/ui/collapsible';
import { CopyButton } from '@/components/ui/copy-button';
import { Item } from '@/components/ui/item';
import { Spinner } from '@/components/ui/spinner';
import { PROSE, Text } from '@/components/ui/text';
import { defaultUrlTransform } from 'react-markdown';
import { markdownRenderer } from '../lib/markdown-render';
import remarkBreaks from 'remark-breaks';
import { councilMarkdown } from '../lib/council-markdown';
import { inlineChip } from './ui/inline-chip-variants';
import { FileReferenceChip } from './FileReferenceChip';
import { CommandChip, leadingCommand, SlashCatalog } from './CommandChip';
import { copyWithPastes, parseUserMessage, pasteChipLabel, type UserMessagePart } from '../lib/paste';
import { useMediaMatch } from '../lib/fit-rows';
import { NARROW_SCREEN } from '../lib/transcript-outline';
import { MENU_WIDTH } from './ui/menu-sizes';
import { framedPosition, menuPosition, type MenuPosition } from '../lib/anchored-menu';
import { Popover, PopoverContent } from '@/components/ui/popover';
import { linkedSessionId, remarkBareLinks } from '../lib/message-links';
import { fileLinkLabel, fileLocation } from '../lib/file-links';
import { TEXT_LINK as MARKDOWN_LINK, fileUrlLink, linkedText, SessionLink, WebLink, type OpenPath } from './linked-text';
import { repeatsUrl } from '../lib/web-links';
import { useOpenPath } from '../lib/open-path';
import { sessionWasStopped } from '../lib/fleet';
import { SessionEventsContext } from '../lib/session-events';
import { useOpenSession } from '../lib/open-session';
import { formatCost, formatTokens, turnUsage } from '../lib/usage';
import { isViewportRotating, onViewportRotation } from '../lib/viewport';
import { untilScrollRests } from '../lib/reader-gesture';
import type {
  ContentBlock,
  GatewayAttachment,
  DeliveredUserInput,
  QueuedTurn,
  IterationAttachment,
  JsonValue,
  TranscriptAttachment,
  TranscriptForm,
  TranscriptIteration,
  TranscriptTurn,
  TranscriptionSegment,
  CouncilRequest,
} from '../lib/types';
import type { GatewayClient } from '../lib/gateway';
import { candidateMediaType, hasAttachmentBytes } from '../lib/attachments';
import {
  providerWaitDetail,
  blockBusyDetail,
  waitClock,
  type ProviderWait,
  type BlockBusy,
} from '../lib/running-turn';
import { speechOutput } from '../lib/speech';
import { wavePeaks } from '../lib/waveform';
import type { SpokenTrack } from '../lib/speech';
import { ExpandableImage, ImageViewer } from './ImageViewer';
import {
  blobPictureSize,
  inlinePictureSize,
  type PictureSize,
  mediaContentClass,
  mediaGroupLayout,
  mediaPendingClass,
  mediaTileContentClass,
  type MediaLayout,
} from '../lib/media-frame';
import { mediaStreamSrc } from '../lib/media-stream';
import {
  AudioWaveform,
  ClipVideo,
  MediaGrid,
  MediaPlate,
  MediaRecording,
  MediaShareButton,
  MediaTile,
  RecordingPlayer,
  mediaMeta,
  mediaSummary,
} from './Media';
import { cn } from '@/lib/utils';

// Inline code flows with the line. A value longer than the column continues on the next
// line, and the tint follows each fragment, so no box grows to the full column width.
// Move a short identifier to the next line before breaking inside it.
// It never gets a hyphen that the author did not write.
const INLINE_CODE_CLASS =
  'mx-px box-decoration-clone hyphens-manual rounded-none bg-result-path px-0.5 py-px font-mono font-medium text-result-path-foreground wrap-break-word';
// Transcript nodes the stream appends rise + fade in instead of popping into
// place. A keyframe animation (see `--animate-transcript-*` in index.css) plays
// exactly once — on the element's first paint after insertion — so a re-render
// can never replay it. Only live subtrees pass `live`, so replaying history (or
// a finished turn re-keyed out of the live slot into the turn list) stays
// perfectly still. Inside a live trace, only steps streamed after mount enter.
export const transcriptEnterClass = 'animate-transcript-enter motion-reduce:animate-none';

// For nodes that land INSIDE a bubble that is already on screen (a new tool
// form, a result card joining the grid). They only rise: a second opacity ramp
// nested in the first is what read as a wash-out, and content that is still
// streaming must never fade.
export const transcriptRiseClass = 'animate-transcript-rise motion-reduce:animate-none';

// Finished turns use their measured height for paint skipping; guessed intrinsic sizes
// cause scroll drift. Keep containment at turn granularity, retain the bounded transcript
// window, and stage newly mounted trace segments without inventing height.

type DiffLineKind = 'add' | 'del' | 'ctx';
type DiffLine =
  | { kind: 'meta'; text: string }
  | {
      kind: DiffLineKind;
      beforeLine: number | null;
      afterLine: number | null;
      marker: '+' | '-' | ' ';
      text: string;
    };

function unifiedDiff(value: string): DiffLine[] {
  const rows: DiffLine[] = [];
  let beforeLine: number | null = null;
  let afterLine: number | null = null;

  for (const line of value.split('\n')) {
    const hunk = /^@@ -(\d+)(?:,\d+)? \+(\d+)(?:,\d+)? @@/.exec(line);
    if (hunk) {
      beforeLine = Number(hunk[1]);
      afterLine = Number(hunk[2]);
      rows.push({ kind: 'meta', text: line });
    } else if (line.startsWith('---') || line.startsWith('+++')) {
      rows.push({ kind: 'meta', text: line });
    } else if (line.startsWith('-')) {
      rows.push({
        kind: 'del',
        beforeLine,
        afterLine: null,
        marker: '-',
        text: line.slice(1),
      });
      beforeLine = beforeLine === null ? null : beforeLine + 1;
    } else if (line.startsWith('+')) {
      rows.push({
        kind: 'add',
        beforeLine: null,
        afterLine,
        marker: '+',
        text: line.slice(1),
      });
      afterLine = afterLine === null ? null : afterLine + 1;
    } else if (line.startsWith(' ')) {
      rows.push({
        kind: 'ctx',
        beforeLine,
        afterLine,
        marker: ' ',
        text: line.slice(1),
      });
      beforeLine = beforeLine === null ? null : beforeLine + 1;
      afterLine = afterLine === null ? null : afterLine + 1;
    } else {
      rows.push({ kind: 'meta', text: line });
    }
  }

  return rows;
}

function diffLineClass(kind: DiffLineKind): string {
  if (kind === 'add') return 'bg-code-ok text-code-success';
  if (kind === 'del') return 'bg-code-err text-code-error';
  return 'bg-code text-code-foreground';
}

// A diff cell NEVER clips its own text: the block's horizontal scroller (below) is
// what reveals a long line, and `overflow-hidden`/`text-ellipsis` here silently ate
// the tail of every wide hunk with nothing left to scroll to.
// Unified diffs spend the narrow companion viewport on ONE content column. The
// two fixed gutters retain both source coordinates without halving every line.
function DiffLineView({
  line,
  className = '',
}: {
  line: Exclude<DiffLine, { kind: 'meta' }>;
  className?: string;
}) {
  const lineNumber = line.kind === 'add' ? line.afterLine : line.beforeLine;
  const label =
    `${line.kind === 'add' ? 'Added' : line.kind === 'del' ? 'Removed' : 'Unchanged'} line ${lineNumber ?? ''}`.trim();

  return (
    <span
      className={`flex w-max min-w-full whitespace-pre py-px ${diffLineClass(line.kind)} ${className}`}
      aria-label={label}
    >
      <span className="w-8 shrink-0 select-none pr-1 text-right text-code-duration">
        {line.beforeLine ?? ''}
      </span>
      <span className="w-8 shrink-0 select-none pr-1 text-right text-code-duration">
        {line.afterLine ?? ''}
      </span>
      <span className="w-4 shrink-0 select-none text-center" aria-hidden="true">
        {line.marker}
      </span>
      <span className="pr-3">{line.text || ' '}</span>
    </span>
  );
}

const DiffBlock = memo(function DiffBlock({
  value,
  compact,
  frameless = false,
}: {
  value: string;
  compact: boolean;
  frameless?: boolean;
}) {
  const rows = unifiedDiff(value);
  return (
    <div
      className={`${compact ? 'my-2' : 'my-3'} relative overflow-hidden bg-code ${frameless ? '' : 'border border-edge-strong'}`}
      aria-label="Unified diff"
    >
      {!frameless && (
        <div
          className={`absolute right-0 z-10 bg-code pr-2 ${compact ? 'top-0 mouse:top-0.5' : 'top-0.5 mouse:top-1'}`}
        >
          <CopyButton value={value} label="Copy code" />
        </div>
      )}
      <div
        className={`${compact ? 'text-meta' : 'text-ui'} max-w-full overflow-x-auto overscroll-x-contain ${frameless ? '' : 'py-2'} font-mono`}
      >
        <div className="w-max min-w-full">
          {rows.map((row, index) => {
            // The copy chip floats over the top-right corner; only the first row keeps
            // its tail clear. Long lines remain available through this block's scroller.
            const clearance = !frameless && index === 0 ? ' pr-16' : '';
            return row.kind === 'meta' ? (
              <span
                className={`flex w-max min-w-full whitespace-pre px-2 py-px text-code-syntax-keyword${clearance}`}
                key={`${index}-${row.text}`}
              >
                {row.text || ' '}
              </span>
            ) : (
              <DiffLineView
                line={row}
                className={clearance}
                key={`${index}-${row.kind}-${row.text}`}
              />
            );
          })}
        </div>
      </div>
    </div>
  );
});

// Split a flat segment stream into per-line segment arrays, preserving the
// class of tokens (e.g. block comments) that span multiple newlines.
// Split a flat segment stream into per-line segment arrays, preserving the
// class of tokens (e.g. block comments) that span multiple newlines.
//
// Adjacent segments that ask for the SAME class are merged as they land.
// Prism hands back long runs of them — the plain text either side of every
// token, and every token whose children all fall back to the default — and one
// element per run instead of one per piece is worth tens of thousands of spans
// in a transcript of tool output: measured 68,450 spans in a six-turn session,
// 34,282 of them carrying nothing but the default colour.
function segmentsToLines(segments: SyntaxSegment[]): SyntaxSegment[][] {
  const lines: SyntaxSegment[][] = [[]];
  const push = (text: string, className: string): void => {
    if (!text) return;
    const line = lines[lines.length - 1];
    const last = line[line.length - 1];
    if (last && last.className === className) last.text += text;
    else line.push({ text, className });
  };
  for (const segment of segments) {
    const parts = segment.text.split('\n');
    parts.forEach((part, index) => {
      if (index > 0) lines.push([]);
      push(part, segment.className);
    });
  }
  return lines;
}

const GUTTER_LINE = /^(\s*\d+) {2}(.*)$/;
const GUTTER_DIVIDER = /^(\s*\u{22ef})\s*$/u;

// `cat` bodies arrive as a numbered gutter (` 12 <code>`) fenced with the
// file language. Feeding those line numbers to Prism poisons the grammar, so
// peel the gutter off, highlight the code, and restore the gutter uncolored —
// exactly what the TUI does.
function splitGutter(value: string): { gutters: string[]; code: string } | null {
  const rawLines = value.split('\n');
  const gutters: string[] = [];
  const codeLines: string[] = [];
  let numbered = 0;
  for (const line of rawLines) {
    const match = GUTTER_LINE.exec(line);
    if (match) {
      numbered += 1;
      gutters.push(match[1]);
      codeLines.push(match[2]);
      continue;
    }
    const divider = GUTTER_DIVIDER.exec(line);
    if (divider) {
      gutters.push(divider[1]);
      codeLines.push('');
      continue;
    }
    if (line === '') {
      gutters.push('');
      codeLines.push('');
      continue;
    }
    return null;
  }
  if (numbered < 2) return null;
  return { gutters, code: codeLines.join('\n') };
}

// memo: during a live stream the turn re-renders every ~150 ms flush; memoized
// leaves make every UNCHANGED block bail out instead of re-running Prism /
// ReactMarkdown over the whole accumulated body (that main-thread churn is
// what made typing during streaming lag).
export const SyntaxCodeBlock = memo(function SyntaxCodeBlock({
  value,
  language,
  compact,
  copyValue,
  bare = false,
  frameless = false,
  padded = true,
  startLine,
  lineMarks,
}: {
  value: string;
  language: string;
  compact: boolean;
  copyValue?: string;
  /** Drop this block's own frame + margin so a parent can own the chrome. */
  bare?: boolean;
  /** Keep the spacing but drop the frame: an enclosing card already draws one. */
  frameless?: boolean;
  /** Omit vertical code padding when the enclosing band owns its spacing. */
  padded?: boolean;
  startLine?: number;
  lineMarks?: number[];
}) {
  const hasLineDetail = startLine !== undefined || Boolean(lineMarks?.length);
  const gutter = hasLineDetail ? null : splitGutter(value);
  const marks = extractMarks(gutter ? gutter.code : value);
  const source = marks.text;
  const lines = segmentsToLines(applyMarks(highlightSegments(source, language), marks.ranges));
  const lineWidth = startLine === undefined ? 0 : String(startLine + lines.length - 1).length;
  const marked = lineMarks?.length ? new Set(lineMarks) : undefi
… stdout clipped …
st_kind === 'council' ? 'max-sm:mt-1' : ''}`}
      aria-busy={streaming}
      ref={paintSkip}
      data-transcript-message
      data-search-side="reply"
    >
      <div
        className={`mb-2 ${turn.request_kind === 'council' ? 'max-sm:mb-0' : ''} flex min-h-11 sm:flex-wrap items-center justify-between gap-2 font-mono text-meta leading-4 font-bold mouse:min-h-7 mouse:text-ui ${cancelled ? 'text-dialog-hint' : 'text-vis-role'}`}
      >
        <span className="flex min-w-0 max-sm:flex-1 items-center gap-[1ch]">
          <span className="max-sm:truncate max-sm:shrink-0 max-sm:max-w-1/3">{agentName}</span>
          {turn.request_kind === 'council' && <CouncilReply turn={turn} client={client} compact={compact} />}
        </span>
        <div className="ml-auto flex max-sm:shrink-0 sm:flex-wrap items-center justify-end gap-x-[1ch] gap-y-1">
          <TurnStamp compact={compact} position={turn.position} createdAt={turn.created_at ?? startedAt} />
        </div>
      </div>
      <div className="min-w-0 [&>:first-child]:mt-0">
        <TurnTrace
          key={turn.turn_id}
          turn={turn}
          answered={answered}
          answeredIds={answeredIds}
          live={streaming}
          whole={whole || searching}
          searching={searching}
          client={client}
          sid={sid}
          liveViews={liveViews}
          beforeCard={team != null}
        />
        {team}
        {/* Messages share the reading scale with the composer and session title: 12px on
            touch, 13px with a mouse. Controls and tool payloads stay compact. */}
        {(shownBlocks.length > 0 || fallback || emptyStatus) && (
          <div
            className={`space-y-2.5 bg-answer text-body mouse:text-title ${cancelled ? 'italic text-cancelled-foreground' : 'text-answer-foreground'}`}
            data-transcript-part
          >
            {shownBlocks.map((block) => (
              <ContentBlockView key={block.id} block={block} streaming={inFlight} onOpenAttachment={onOpenAttachment} searchText />
            ))}
            {fallback && <Markdown streaming={inFlight} onOpenAttachment={onOpenAttachment}>{fallback}</Markdown>}
            {emptyStatus && <span>{emptyStatus}</span>}
          </div>
        )}
        {streaming ? (
          <TurnPhaseLine
            phase={progressLabel ?? `${agentName} is working`}
            startedAt={startedAt}
            wait={providerWait}
            busy={blockBusy}
          />
        ) : cancelled ? (
          <TurnPhaseLine phase={settleNotice?.message ?? 'Cancelled by user.'} terminal />
        ) : pending ? (
          <TurnPhaseLine phase={pending} />
        ) : turn.status === 'running' ? (
          // A row this screen has stopped following still reads `running`, so it
          // still says so: the spinner and the elapsed clock go (they are what
          // made a finished turn look alive), the words stay. Rendering nothing
          // here left the reader a bare "Vis" for the whole turn.
          <TurnPhaseLine
            phase={runningTurnPhase(turn, agentName)}
            startedAt={turn.created_at}
            still={settled}
          />
        ) : awaitingFooter && !meta ? (
          <div className="mt-5 h-(--text-ui--line-height)" aria-hidden="true" />
        ) : null}
        {(meta || (!inFlight && (copyText || onFork))) && (
          <div className="mt-2 flex min-w-0 items-center gap-3">
            {!inFlight && <MessageActions text={copyText} onFork={onFork} isForking={isForking} />}
            {meta && (
              <footer className="ml-auto min-w-0 text-right font-mono text-meta leading-4 text-footer-muted mouse:text-ui">
                <div className="overflow-hidden text-ellipsis whitespace-nowrap max-sm:hidden" title={meta}>
                  {footerSummary(meta)}
                </div>
                <PhoneFooterStats meta={meta} />
                {fallbackNote && (
                  <div
                    className="overflow-hidden text-ellipsis whitespace-nowrap italic text-footer-muted"
                    title={fallbackNote}
                  >
                    {fallbackNote}
                  </div>
                )}
              </footer>
            )}
          </div>
        )}
      </div>
    </article>
  );
});

// A user attachment carries its own bytes, already base64 — persisted, so the
// picture survives a restart after the clipboard or temp file it came from is
// gone. Some rows store the data URL whole and some only its payload.
function bytesSrc(mediaType: string, base64: string): string {
  return base64.startsWith('data:') ? base64 : `data:${mediaType};base64,${base64}`;
}

function attachmentSrc(att: GatewayAttachment): string {
  return bytesSrc(att.media_type, att.base64);
}

// Metadata catches up while a recording plays. Identity belongs to its content
// slot, not to a database id that arrives later and would replace the player.
function attachmentKey(att: TranscriptAttachment, index: number): string {
  return `${index}:${att.media_type}:${att.filename}:${att.size ?? att.base64?.length ?? 0}`;
}

/** Clips and files of at most this size load with their rows. Recordings always wait for Play. */
const AUTO_LOAD_ATTACHMENT_BYTES = 8 * 1024 * 1024;

type StoredBytesState = 'loading' | 'failed';

type StoredAttachment = { blob: Blob; url: string; pictureSize: PictureSize | null };
type AttachmentRead = {
  controller: AbortController;
  result: Promise<StoredAttachment>;
  url?: string;
};

function releaseAttachmentRead(entry: AttachmentRead) {
  entry.controller.abort();
  if (entry.url) URL.revokeObjectURL(entry.url);
}

/** The bytes that the transcript rows of one message left in the gateway's store. */
interface StoredBytes {
  canLoad: (att: TranscriptAttachment) => boolean;
  state: (att: TranscriptAttachment) => StoredBytesState | undefined;
  asset: (att: TranscriptAttachment) => StoredAttachment | undefined;
  load: (att: TranscriptAttachment) => Promise<Blob>;
  resolveRecording: (att: TranscriptAttachment, signal: AbortSignal) => Promise<string>;
}

function isStoredAttachment(att: TranscriptAttachment): boolean {
  return !!att.id && (!att.base64 || att.media_type.startsWith('audio/'));
}

/** A picture and a small file load with their row. A recording only reads its metadata. */
function useStoredBytes(
  attachments: TranscriptAttachment[],
  client: GatewayClient | undefined,
  sid: string | undefined,
  turnId: string | undefined,
): StoredBytes {
  const source = useMemo(() => (client && sid && turnId ? { client, sid, turnId } : null), [client, sid, turnId]);
  const reads = useRef<Map<string, AttachmentRead> | null>(null);
  const [snapshot, setSnapshot] = useState<{
    source: typeof source;
    rows: Map<string, StoredAttachment | StoredBytesState>;
  }>();
  useLayoutEffect(() => {
    setSnapshot(undefined);
    return () => {
      const active = reads.current;
      active?.forEach(releaseAttachmentRead);
      active?.clear();
      reads.current = null;
    };
  }, [source]);
  useLayoutEffect(() => {
    const ids = new Set(attachments.filter(isStoredAttachment).map((att) => att.id));
    const active = reads.current;
    if (active) {
      for (const [id, entry] of active) {
        if (ids.has(id)) continue;
        active.delete(id);
        releaseAttachmentRead(entry);
      }
    }
    setSnapshot((current) => {
      if (!current || [...current.rows.keys()].every((id) => ids.has(id))) return current;
      return { ...current, rows: new Map([...current.rows].filter(([id]) => ids.has(id))) };
    });
  }, [attachments]);

  const read = useCallback(
    (id: string, size = 0): Promise<StoredAttachment> => {
      if (!source) return Promise.reject(new Error('The attachment has no bytes to read.'));
      const active = reads.current ?? new Map<string, AttachmentRead>();
      reads.current = active;
      const reading = active.get(id);
      if (reading) return reading.result;
      const show = (value: StoredAttachment | StoredBytesState) => {
        setSnapshot((current) => ({
          source,
          rows: new Map(current?.source === source ? current.rows : undefined).set(id, value),
        }));
      };
      const controller = new AbortController();
      const result = source.client.fetchAttachmentBlob(source.sid, source.turnId, id, controller.signal, size)
        .then(async (blob) => {
          const pictureSize = blob.type.startsWith('image/') ? await blobPictureSize(blob) : null;
          controller.signal.throwIfAborted();
          const url = URL.createObjectURL(blob);
          entry.url = url;
          const asset = { blob, url, pictureSize };
          show(asset);
          return asset;
        })
        .catch((error: unknown) => {
          if (active.get(id) === entry) {
            active.delete(id);
            show('failed');
          }
          throw error;
        });
      const entry: AttachmentRead = { controller, result };
      active.set(id, entry);
      show('loading');
      return result;
    },
    [source],
  );
  const load = useCallback(
    (att: TranscriptAttachment): Promise<Blob> =>
      att.id
        ? read(att.id, att.size ?? 0).then((asset) => asset.blob)
        : Promise.reject(new Error('The attachment has no bytes to read.')),
    [read],
  );
  const resolveRecording = async (att: TranscriptAttachment, signal: AbortSignal) => {
    if (!source || !att.id) throw new Error('The recording has no bytes to read.');
    const url = await source.client.turnAttachmentStreamUrl(source.sid, source.turnId, att.id, signal);
    signal.throwIfAborted();
    return url ? mediaStreamSrc(url) : (await read(att.id, att.size ?? 0)).url;
  };
  const canLoad = (att: TranscriptAttachment) => !!source && isStoredAttachment(att);
  const isEager = (att: TranscriptAttachment) =>
    !att.media_type.startsWith('audio/') &&
    (att.media_type.startsWith('image/') || (att.size ?? 0) <= AUTO_LOAD_ATTACHMENT_BYTES);
  const eager = attachments
    .filter((att) => canLoad(att) && isEager(att))
    .map((att) => `${att.id}:${att.size ?? 0}`)
    .join('|');
  useEffect(() => {
    if (!eager) return;
    for (const row of eager.split('|')) {
      const at = row.lastIndexOf(':');
      void read(row.slice(0, at), Number(row.slice(at + 1))).catch(() => {});
    }
  }, [eager, read]);

  const row = (att: TranscriptAttachment) =>
    att.id && isStoredAttachment(att) && snapshot?.source === source ? snapshot?.rows.get(att.id) : undefined;
  return {
    canLoad,
    state: (att) => {
      const current = row(att);
      if (typeof current === 'string') return current;
      return !current && canLoad(att) && isEager(att) ? 'loading' : undefined;
    },
    asset: (att) => {
      const current = row(att);
      return typeof current === 'object' ? current : undefined;
    },
    load,
    resolveRecording,
  };
}

/**
 * Stands where the bytes of an attachment go while the gateway's store still has
 * them: a pulse during the load, else the control that starts it.
 */
function StoredBytesCue({
  attachment,
  noun,
  stored,
}: {
  attachment: TranscriptAttachment;
  /** What the control calls the attachment, e.g. `recording`. */
  noun: string;
  stored: StoredBytes;
}) {
  const state = stored.state(attachment);
  if (state === 'loading') {
    return <div role="status" aria-label={`Loading ${noun}`} className="h-11 w-full animate-pulse bg-thinking-surface" />;
  }
  return (
    <div className="flex min-h-11 w-full items-center px-2">
      <Button variant="link" onClick={() => void stored.load(attachment).catch(() => {})}>
        {state === 'failed' ? `Could not load the ${noun}. Try again` : `Load ${noun}`}
      </Button>
    </div>
  );
}

// Keep the player when the gateway fills in the ID, size or format of this slot.
function recordingKey(attachment: TranscriptAttachment, index: number): string {
  return `${index}:${attachment.filename}`;
}

function UserRecording({ attachment, stored }: { attachment: TranscriptAttachment; stored: StoredBytes }) {
  const name = attachment.filename || 'recording';
  const shareName = attachment.media_type === 'audio/mp4' && !/\.(m4a|mp4)$/i.test(name)
    ? `${name.replace(/\.[^.]+$/, '')}.m4a`
    : name;
  const inline = hasAttachmentBytes(attachment) ? attachmentSrc(attachment) : undefined;
  const canLoad = stored.canLoad(attachment);
  const load = canLoad
    ? () => stored.load(attachment)
    : inline ? async () => (await fetchArtifact(inline)).blob() : undefined;
  return (
    <MediaRecording
      name={attachment.filename}
      meta={mediaMeta(attachment)}
      transcription={attachment.transcription}
      transcriptionSegments={attachment.transcription_segments}
      transcriptionStatus={attachment.transcription_status}
      action={load ? (
        <MediaShareButton
          name={shareName}
          mediaType={attachment.media_type}
          noun="Recording"
          load={load}
        />
      ) : null}
    >
      <RecordingPlayer
        duration={attachment.duration}
        peaks={attachment.peaks}
        resolveSrc={canLoad
          ? (signal) => stored.resolveRecording(attachment, signal)
          : inline ? () => Promise.resolve(inline) : undefined}
      />
    </MediaRecording>
  );
}

/** User files keep their original bytes and a usable action in the transcript. */
function UserFileAttachment({
  attachment,
  asset,
  onLoad,
  isLoadFailed = false,
}: {
  attachment: TranscriptAttachment;
  asset?: StoredAttachment;
  /** Reads the bytes that the transcript row left in the store. Absent when nothing can. */
  onLoad?: (attachment: TranscriptAttachment) => Promise<Blob>;
  isLoadFailed?: boolean;
}) {
  const [busy, setBusy] = useState(false);
  const [notice, setNotice] = useState('');
  const name = attachment.filename || 'Attachment';
  const media = attachment.media_type;
  const url = asset?.url ?? (hasAttachmentBytes(attachment) ? attachmentSrc(attachment) : null);
  const size = attachmentBytes(attachment.size);
  const needed = useCallback(() => {
    if (!url && onLoad) void onLoad(attachment).catch(() => {});
  }, [url, onLoad, attachment]);
  if (isDocMedia(media, name)) {
    return (
      <DocPreview
        name={name}
        mime={media}
        sizeLabel={size}
        url={url}
        failed={!url && (!onLoad || isLoadFailed)}
        onNeeded={needed}
      />
    );
  }
  const archive = isZipMedia(media, name);
  const verb = archive ? archiveOpenVerb() : artifactShareVerb(name, media);
  return (
    <div>
      <Item
        disabled={busy || (!url && !onLoad)}
        aria-label={`${verb} ${name}`}
        onClick={async () => {
          if (!url && !onLoad) return;
          setBusy(true);
          setNotice('');
          try {
            let blob: Blob | undefined;
            if (asset) blob = asset.blob;
            if (blob == null) {
              if (url) blob = await (await fetchArtifact(url)).blob();
              else blob = await onLoad!(attachment);
            }
            if (archive) setNotice(await keepArchive(blob, name, media));
            else setNotice(await shareArtifact(blob, name, media));
          } catch {
            setNotice(archive ? 'Could not save archive. Try again.' : 'Could not share file. Try again.');
          }
          setBusy(false);
        }}
      >
        <span className="min-w-0 flex-1">
          <span className="block truncate font-mono text-title text-dialog-foreground" title={name}>
            {name}
          </span>
          <span className="block font-mono text-ui text-dialog-hint">
            {[artifactMedia(attachment), size].filter(Boolean).join(' · ')}
          </span>
        </span>
        <span className="font-mono text-ui text-accent-ink">{busy ? 'Preparing…' : verb}</span>
      </Item>
      {(notice || (!url && !onLoad)) && (
        <p role="status" className="px-3 pb-2 font-mono text-ui text-dialog-hint">
          {!url && !onLoad ? 'File bytes unavailable.' : notice}
        </p>
      )}
    </div>
  );
}

/** Council requests and wakes are agent Markdown; each authored line is its own block. */
function CouncilRequestBody({ children }: { children: string }) {
  return (
    <div className="flow-root whitespace-normal [&>:first-child]:mt-0 [&>:last-child]:mb-0">
      {children && <Markdown hardBreaks>{councilMarkdown(children)}</Markdown>}
    </div>
  );
}

function CouncilPreview({ turn }: { turn: TranscriptTurn }) {
  const { council, position } = turn;
  const content = councilRequestContent(council) || turn.display_request || turn.request;
  const { answer } = outlineEntry(turn);
  return (
    <div className="min-h-0 overflow-auto overscroll-contain px-3 py-2.5 font-normal">
      <p className="pr-7 text-meta uppercase tracking-[0.08em] text-dialog-hint">
        {position != null && position > 0 && `T${position} · `}Council
      </p>
      <div data-council-body className={`mt-1 text-body italic text-dialog-foreground ${PROSE}`}>
        <UserCouncilMessageBody council={council} content={content || 'Council message unavailable.'} />
      </div>
      {answer && (
        <JustifiedProse className="mt-2 line-clamp-6 text-justify text-ui text-dialog-hint">
          {answer}
        </JustifiedProse>
      )}
    </div>
  );
}

function CouncilReply({ turn, client, compact }: { turn: TranscriptTurn; client?: GatewayClient; compact: boolean }) {
  const { council } = turn;
  const openSession = useOpenSession();
  const sender = councilSender(council) ?? { short: 'Council', full: 'Council' };
  const sid = council?.author_session_id;
  const linked = openSession && sid;
  return (
    <>
      {' '}
      {!linked && <span className="whitespace-nowrap font-normal text-you-role">{compact ? <ReplyIcon className="size-3.5" /> : 'in reply to '}</span>}
      <InlineChip kind="council" label={linked ? 'in reply to' : sender.short} muted={!!linked} replyIcon={compact && !!linked}>
        <CouncilPreview turn={turn} />
      </InlineChip>
      {linked && (
        <>
          {' '}
          <Button variant="plain" nativeClick
            type="button"
            title={sender.full}
            className="ml-0.5 inline-flex min-w-0 items-center font-normal italic max-sm:max-w-[16ch] max-sm:text-[0.95em] text-accent-ink hover:underline focus-visible:outline-accent"
            onClick={() => openSession(sid)}
          >
            <span className="truncate">{compact ? sender.full : sender.short}</span>
          </Button>
          {!compact && client && <CouncilStatus key={sid} client={client} sid={sid} />}
        </>
      )}
    </>
  );
}

const councilStates = {
  Running: 'text-result-path-foreground',
  Completed: 'text-code-success',
  Failed: 'text-code-error',
} as const;

function CouncilStatus({ client, sid }: { client: GatewayClient; sid: string }) {
  const hub = useContext(SessionEventsContext);
  const [status, setStatus] = useState<keyof typeof councilStates>();
  useEffect(() => {
    if (!hub) return;
    let read: AbortController | undefined;
    const refresh = () => {
      read?.abort();
      read = new AbortController();
      const { signal } = read;
      void client.session(sid, signal).then((row) => {
        if (!signal.aborted) setStatus(row.live ? 'Running' : sessionWasStopped(row) ? 'Failed' : 'Completed');
      }).catch(() => {
        if (!signal.aborted) setStatus(undefined);
      });
    };
    refresh();
    const stop = hub.subscribeFleet((event) => {
      if (event.type === 'stream.ready' || event.type === 'event.elided') return refresh();
      if ((event.session_id ?? event.sid) !== sid) return;
      if (event.type === 'session.deleted') {
        read?.abort();
        setStatus(undefined);
      } else if (event.type === 'session.status') {
        // The fleet frame reports liveness, not how the turn ended.
        if (!event.is_live) return refresh();
        read?.abort();
        setStatus('Running');
      }
    });
    return () => {
      read?.abort();
      stop();
    };
  }, [client, hub, sid]);
  if (!status) return null;
  return (
    <span className={`inline-flex h-[1em] shrink-0 items-center border-l border-field-edge pl-2 font-normal ${councilStates[status]}`}>
      {status}
    </span>
  );
}

function UserRequestText({ text, openPath }: { text: string; openPath: OpenPath | null }) {
  // Keep authored breaks and literal spacing. Native justification keeps ordinary lines
  // aligned without collapsing their spaces.
  // Indentation, tabs and fences mark literal lines, which stay left-aligned.
  let fence = '';
  // Authored lines never reorder; a repeated line counts its copies for its key.
  const seen = new Map<string, number>();
  return text.split(/\r?\n/).map((line) => {
    const copy = seen.get(line) ?? 0;
    seen.set(line, copy + 1);
    const key = `${copy}:${line}`;
    const marker = /^ {0,3}(`{3,}|~{3,})/.exec(line);
    const literal = Boolean(fence || marker);
    if (marker) {
      if (!fence) {
        fence = marker[1];
      } else if (
        marker[1][0] === fence[0] &&
        marker[1].length >= fence.length &&
        !line.slice(marker[0].length).trim()
      ) {
        fence = '';
      }
    }
    const ordinarySpacing = !/[ \t]{2}|\t|\r/.test(line.replace(/([.!?…]["')\]]?) {2,}/gu, '$1 '));
    const prose = line && !literal && line.trim() === line && !/[\t\r]/.test(line);
    return prose && ordinarySpacing ? (
      <JustifiedProse key={key} className={`${PROSE} whitespace-normal break-words`}>
        {linkedText(line, openPath)}
      </JustifiedProse>
    ) : (
      <p
        key={key}
        className={`min-h-[1lh] whitespace-pre-wrap break-words ${prose ? PROSE : 'text-left'}`}
      >
        {literal ? line : linkedText(line, openPath)}
      </p>
    );
  });
}

const NO_USER_PICTURES: TranscriptAttachment[] = [];
const NO_UNMARKED_PICTURES: ReturnType<typeof unmarkedPictures> = [];

/**
 * The parts of one user message: prose, image chips and collapsed pastes. The request
 * bubble and a queued message that a running turn received paint them the same way.
 */
function UserMessageParts({
  parts, pictures = NO_USER_PICTURES, stored, sid, turnId,
}: {
  parts: UserMessagePart[];
  /** The pictures the person sent, in order: the nth image chip opens the nth picture. */
  pictures?: TranscriptAttachment[];
  stored?: StoredBytes;
  sid?: string;
  turnId?: string;
}) {
  'use no memo'; // Plain requests need no cache of the intermediate render data.

  const openPath = useOpenPath();
  // A composer marker such as `[IMAGE #1]` becomes the chip of the picture it names, in place.
  const marked = pictures.length ? markedPictures(parts, pictures) : null;
  const shown = marked?.parts ?? parts;
  const catalog = useContext(SlashCatalog);
  const first = shown[0];
  const command = first?.type === 'text' ? leadingCommand(first.text, catalog) : undefined;
  const unclaimed = marked ? pictures.filter((picture) => !marked.claimed.has(picture)) : pictures;
  // Match the other authored image markers to the remaining stored pictures in order.
  const markers = unclaimed.length
    ? shown.filter((part) => part.type === 'image' && !marked?.byKey.has(part.key))
    : [];
  const attachmentByPart = new Map(marked?.byKey);
  markers.forEach((part, ordinal) => {
    if (unclaimed[ordinal]) attachmentByPart.set(part.key, unclaimed[ordinal]);
  });
  const imageCount = markers.length + (marked?.claimed.size ?? 0);
  // A picture with no `[Image #N]` in the text still becomes a chip, after the words.
  const rest = unclaimed.slice(markers.length);
  const extra = rest.length ? unmarkedPictures(rest) : NO_UNMARKED_PICTURES;
  const separateChips = extra.length > 0 && shown.some((part) => part.type !== 'text' || part.text.trim());
  // Image and paste chips stay in their authored position within the text.
  const hasInlineChip = shown.some((part) => part.type !== 'text');
  return (
    <div className="contents" onCopy={copyWithPastes}>
      {shown.map((part, index) =>
        part.type === 'text' ? (
          index === 0 && command ? (
            <span key={part.key}>
              {part.text.slice(0, part.text.indexOf(command.name))}
              <CommandChip command={command} />
              {linkedText(part.text.trimStart().slice(command.name.length), openPath)}
            </span>
          ) : hasInlineChip || !part.text ? (
            <span key={part.key}>
              {index > 0 && shown[index - 1].type !== 'text' && /^[\p{L}\p{N}]/u.test(part.text) ? ' ' : null}
              {linkedText(part.text, openPath)}
            </span>
          ) : (
            <UserRequestText key={part.key} text={part.text} openPath={openPath} />
          )
        ) : part.type === 'file' ? (
          <FileReferenceChip key={part.key} token={part.text} path={part.path} />
        ) : part.type === 'image' ? (
          <StoredImageChip
            key={part.key}
            summary={part.summary}
            attachment={attachmentByPart.get(part.key)}
            stored={stored}
            sid={sid}
            turnId={turnId}
          />
        ) : (
          <PasteChip key={part.key} summary={part.summary} content={part.content} />
        ),
      )}
      {extra.map(({ attachment, key, ordinal }) => (
        <Fragment key={key}>
          {separateChips ? ' ' : null}
          <StoredImageChip
            summary={`Image #${imageCount + ordinal}`}
            attachment={attachment}
            stored={stored}
            sid={sid}
            turnId={turnId}
          />
        </Fragment>
      ))}
    </div>
  );
}

/** A composer image marker, as the composer writes it: `[IMAGE #1]`. */
const COMPOSER_IMAGE = /\[IMAGE #(\d+)\]/g;

/**
 * The composer markers of a user message that name a sent picture, cut out of its text as
 * image parts. A picture stored without its marker takes the next marker in order.
 */
function markedPictures(parts: UserMessagePart[], pictures: TranscriptAttachment[]) {
  const byReference = new Map(pictures.flatMap((picture) => (picture.reference ? [[picture.reference, picture] as const] : [])));
  const loose = pictures.filter((picture) => !picture.reference);
  const byMarker = new Map<string, TranscriptAttachment>();
  const byKey = new Map<string, TranscriptAttachment>();
  const claimed = new Set<TranscriptAttachment>();
  const out = parts.flatMap((part): UserMessagePart[] => {
    if (part.type !== 'text') return [part];
    const split: UserMessagePart[] = [];
    let offset = 0;
    let index = 0;
    for (const match of part.text.matchAll(COMPOSER_IMAGE)) {
      const picture = byReference.get(match[0]) ?? byMarker.get(match[0]) ?? loose.shift();
      if (!picture) continue;
      byMarker.set(match[0], picture);
      const start = match.index ?? 0;
      if (start > offset)
        split.push({ type: 'text', text: part.text.slice(offset, start), key: `${part.key}-m${index++}` });
      const key = `${part.key}-m${index++}`;
      split.push({ type: 'image', summary: `Image #${match[1]}`, key });
      byKey.set(key, picture);
      claimed.add(picture);
      offset = start + match[0].length;
    }
    if (!split.length) return [part];
    if (offset < part.text.length)
      split.push({ type: 'text', text: part.text.slice(offset), key: `${part.key}-m${index}` });
    return split;
  });
  return byKey.size ? { parts: out, byKey, claimed } : null;
}

/** Legacy pictures can lack IDs. Count copies of each descriptor, not positions in the list. */
function unmarkedPictures(pictures: TranscriptAttachment[]) {
  const copies = new Map<string, number>();
  return pictures.map((attachment, index) => {
    const descriptor = attachment.id ? `id:${attachment.id}` : JSON.stringify([
      attachment.reference, attachment.filename, attachment.media_type, attachment.size,
    ]);
    const copy = copies.get(descriptor) ?? 0;
    copies.set(descriptor, copy + 1);
    return { attachment, key: `${descriptor}:${copy}`, ordinal: index + 1 };
  });
}

/**
 * A chip in the line of a user message that opens its content in a panel as wide as the
 * message. The panel starts at the foot of the chip's line and has one close button.
 */
function InlineChip({
  label, icon, kind, children, hidden, onOpen, muted, replyIcon,
}: {
  label: string;
  icon?: ReactNode;
  /** `paste`, `image` or `council`: the data attribute that copy and tests find the chip by. */
  kind: 'paste' | 'image' | 'council';
  muted?: boolean;
  replyIcon?: boolean;
  onOpen?: () => void;
  children: ReactNode;
  /** Kept in the DOM beside the chip, e.g. the pasted text for `copyWithPastes`. */
  hidden?: ReactNode;
}) {
  const [at, setAt] = useState<MenuPosition | null>(null);
  // A press pins the peek unless the chip opens its own viewer.
  const [pinned, setPinned] = useState(false);
  useHoldChunk(at !== null);
  const chipRef = useRef<HTMLSpanElement>(null);
  const panelRef = useRef<HTMLDivElement>(null);
  const hoverTimer = useRef<number | undefined>(undefined);
  const close = () => {
    window.clearTimeout(hoverTimer.current);
    setAt(null);
    if (pinned) chipRef.current?.focus({ preventScroll: true });
    setPinned(false);
  };
  useLayoutEffect(() => {
    if (at && pinned) panelRef.current?.focus({ preventScroll: true });
  }, [at, pinned]);
  useEffect(() => () => window.clearTimeout(hoverTimer.current), []);
  // A chip inside the page selection paints as selected, like the composer's chips.
  const [selected, setSelected] = useState(false);
  useEffect(() => {
    const moved = () => {
      const chip = chipRef.current;
      const selection = document.getSelection();
      setSelected(!!chip && !!selection && !selection.isCollapsed && selection.rangeCount > 0 && selection.getRangeAt(0).intersectsNode(chip));
    };
    document.addEventListener('selectionchange', moved);
    return () => document.removeEventListener('selectionchange', moved);
  }, []);
  const later = (ms: number, act: () => void) => {
    window.clearTimeout(hoverTimer.current);
    hoverTimer.current = window.setTimeout(act, ms);
  };
  const leave = (event: ReactPointerEvent<HTMLElement>) => {
    if (event.pointerType === 'mouse' && !pinned) later(HOVER_CLOSE_MS, () => setAt(null));
  };
  // The panel spans the column of the message, so text wraps and justifies
  // like the words around it. A narrower panel broke short lines into wide gaps.
  // It opens under the whole line of the chip, so it never cuts the next line in half.
  // Outside the transcript, a `data-chip-frame` host (the queue) gives the column.
  const place = (chip: HTMLElement): MenuPosition => {
    const box = chip.getBoundingClientRect();
    const columnElement = chip.closest('[data-transcript-user-input], article, [data-chip-frame]') ?? chip.parentElement ?? chip;
    const column = columnElement.getBoundingClientRect();
    const line = Number.parseFloat(getComputedStyle(chip.parentElement ?? chip).lineHeight) || box.height;
    const lineBottom = Math.max(box.bottom, (box.top + box.bottom) / 2 + line / 2);
    const width = kind === 'council' ? Math.min(PREVIEW_WIDTH, column.width) : column.width;
    const framed = framedPosition({ top: box.top, right: box.right, bottom: lineBottom }, { left: column.left, width });
    // Below the chip, the panel starts at the foot of the line: a gap would show the tops of the next line.
    return framed.top !== undefined && framed.top >= box.bottom ? { ...framed, top: Math.round(lineBottom) } : framed;
  };
  return (
    <span data-paste={kind === 'paste' ? '' : undefined} data-image={kind === 'image' ? '' : undefined} data-council={kind === 'council' ? '' : undefined} className={kind === 'council' && !muted ? 'inline max-sm:min-w-0' : 'inline'}>
      <InlineButton
        aria-label={replyIcon ? label : undefined}
        ref={chipRef}
        aria-haspopup="dialog"
        aria-expanded={at !== null}
        data-selected={selected || undefined}
        onPointerEnter={(event) => {
          if (event.pointerType !== 'mouse' || pinned) return;
          const chip = event.currentTarget;
          later(at ? 0 : HOVER_OPEN_MS, () => setAt(place(chip)));
        }}
        onPointerLeave={leave}
        onPress={() => {
          const chip = chipRef.current;
          window.clearTimeout(hoverTimer.current);
          if (onOpen) {
            close();
            onOpen();
            return;
          }
          if (pinned) {
            close();
            return;
          }
          if (!chip) return;
          setAt(place(chip));
          setPinned(true);
        }}
        className={kind === 'council'
          ? `whitespace-nowrap max-sm:max-w-full max-sm:truncate max-sm:min-h-11 hover:underline focus-visible:outline-accent ${muted ? 'font-normal text-you-role' : 'font-semibold text-accent-ink'}`
          : inlineChip({ className: `mr-0.5 hover:underline aria-expanded:underline focus-visible:outline-2 focus-visible:outline-accent ${SELECTED_CHIP}` })}
      >
        {icon}
        {replyIcon ? <ReplyIcon className="size-3.5" /> : label}
      </InlineButton>
      {hidden}
      <Popover open={at !== null} onOpenChange={(open) => !open && close()}>
        <PopoverContent
          ref={panelRef}
          size="browse"
          label={label}
          at={at}
          passive={!pinned}
          tabIndex={-1}
          onPointerEnter={() => window.clearTimeout(hoverTimer.current)}
          onPointerLeave={leave}
          onKeyDown={(event) => {
            if (event.key !== 'Escape') return;
            event.preventDefault();
            event.stopPropagation();
            close();
          }}
          className={kind === 'council' ? 'border-dialog-edge/40 shadow-md outline-none' : 'outline-none'}
        >
          <CloseButton
            aria-label={`Close ${label}`}
            size="sm"
            onClick={close}
            className="absolute right-1 top-1 z-10"
          />
          {children}
        </PopoverContent>
      </Popover>
    </span>
  );
}

/** A hover peeks after a short rest, so a pointer passing over a chip opens nothing. */
const HOVER_OPEN_MS = 250;
/** Time to cross from the chip into its panel. */
const HOVER_CLOSE_MS = 150;

const CHIP_ICON = 'size-3';

// A selected chip paints one band with the words: the selection colour on its box and
// on its right margin, no rounded gap, no second band on its own label. iOS paints its
// own band, so it only drops the chip background there.
const SELECTED_CHIP = [
  'data-[selected]:selection:bg-transparent',
  'not-supports-[-webkit-touch-callout:none]:data-[selected]:rounded-none',
  'not-supports-[-webkit-touch-callout:none]:data-[selected]:bg-primary',
  'not-supports-[-webkit-touch-callout:none]:data-[selected]:text-primary-foreground',
  'not-supports-[-webkit-touch-callout:none]:data-[selected]:shadow-[2px_0_0_var(--primary)]',
  'supports-[-webkit-touch-callout:none]:data-[selected]:bg-transparent',
].join(' ');

/**
 * One folded paste, as a chip in the line where it was pasted. The panel shows the text
 * justified like the message. The hidden `code` keeps the text for `copyWithPastes`,
 * so copying the message copies the paste, never its label.
 */
function PasteChip({ summary, content }: { summary: string; content: string }) {
  const openPath = useOpenPath();
  const label = pasteChipLabel(summary);
  return (
    <InlineChip
      kind="paste"
      label={label}
      icon={<PasteIcon className={CHIP_ICON} />}
      hidden={<code hidden>{content}</code>}
    >
      {/* Only the first line leaves room for close; every other line keeps the full width. */}
      <div
        data-paste-body
        className={`min-h-0 flex-1 overflow-auto overscroll-contain whitespace-pre-wrap break-words px-3 py-2 text-ui [&>:first-child]:pr-7 mouse:text-title text-you-message-foreground ${PROSE}`}
      >
        <UserRequestText text={content.replace(/\r?\n$/, '')} openPath={openPath} />
      </div>
    </InlineChip>
  );
}

/**
 * A picture the person sent, as a chip in the line. They already saw it, so the message
 * names it; the panel shows it, and a press on it opens the full-screen viewer.
 */
function ImageChip({
  label, src, alt, overlayId, cue,
}: {
  label: string;
  src: string | null;
  alt: string;
  overlayId?: string;
  /** What the panel shows while the bytes are not read yet. */
  cue?: ReactNode;
}) {
  const overlayKey = useMemo(() => overlayId ? `image:attachment:${overlayId}` : `image:${src}`, [overlayId, src]);
  const [open, setOpen] = useStickyOverlay(overlayKey);
  useHoldChunk(open);
  return (
    <>
      <InlineChip
        kind="image"
        label={label}
        icon={<ImageIcon className={CHIP_ICON} />}
        onOpen={src ? () => setOpen(true) : undefined}
      >
        <div data-image-body className="flex min-h-0 flex-1 items-center justify-center overflow-auto px-3 pb-3 pt-9">
          {src ? (
            <img src={src} alt={alt} className="max-h-[60vh] max-w-full object-contain" />
          ) : (
            cue ?? <p className="text-meta text-dialog-hint">The picture is not stored with this message.</p>
          )}
        </div>
      </InlineChip>
      {open && src && <ImageViewer src={src} name={alt} onClose={() => setOpen(false)} />}
    </>
  );
}

/** The chip of one stored picture of a user message. */
function StoredImageChip({
  summary, attachment, stored, sid, turnId,
}: {
  summary: string;
  attachment?: TranscriptAttachment;
  stored?: StoredBytes;
  sid?: string;
  turnId?: string;
}) {
  const number = /^\[?Image #(\d+)/i.exec(summary)?.[1];
  const src = attachment
    ? stored?.asset(attachment)?.url ?? (hasAttachmentBytes(attachment) ? attachmentSrc(attachment) : null)
    : null;
  return (
    <ImageChip
      label={number ? `Image #${number}` : 'Image'}
      src={src}
      alt={attachment?.filename || summary}
      overlayId={attachment?.id && sid && turnId ? `${sid}/${turnId}/${attachment.id}` : undefined}
      cue={attachment && stored ? <StoredBytesCue attachment={attachment} noun="picture" stored={stored} /> : undefined}
    />
  );
}

function UserAttachments({
  attachments, stored, sid, turnId,
}: {
  attachments: TranscriptAttachment[];
  stored: StoredBytes;
  sid?: string;
  turnId?: string;
}) {
  // Pictures are chips in the message line; clips, recordings and files stay below it.
  const media = attachments.filter((att) =>
    att.media_type.startsWith('audio/') || ((att.base64 || stored.canLoad(att)) && att.media_type.startsWith('video/')),
  );
  const files = attachments.filter((att) => !/^(image|video|audio)\//.test(att.media_type));
  return (
    <>
      <UserFileAttachments files={files} stored={stored} />
      <UserMediaAttachments attachments={media} stored={stored} sid={sid} turnId={turnId} />
    </>
  );
}

function UserFileAttachments({ files, stored }: { files: TranscriptAttachment[]; stored: StoredBytes }) {
  if (!files.length) return null;
  return (
    <div className="mt-2.5 min-w-0">
      <DocStack>
        {files.map((attachment, index) => (
          <UserFileAttachment
            key={attachmentKey(attachment, index)}
            attachment={attachment}
            asset={stored.asset(attachment)}
            onLoad={stored.canLoad(attachment) ? stored.load : undefined}
            isLoadFailed={stored.state(attachment) === 'failed'}
          />
        ))}
      </DocStack>
    </div>
  );
}

function UserMediaAttachments({
  attachments: mediaAttachments, stored, sid, turnId,
}: {
  attachments: TranscriptAttachment[];
  stored: StoredBytes;
  sid?: string;
  turnId?: string;
}) {
  if (!mediaAttachments.length) return null;
  // The very rule the assistant rail follows (`mediaGroupLayout`): ONE picture
  // is a plate with its own caption, several are a gallery. A clip always keeps
  // the plate, since the platform's controls do not fit a gallery tile, and a
  // recording is a row of its own because it has nothing to paint.
  const recordings = mediaAttachments.filter((a) => Boolean(a.media_type?.startsWith('audio/')));
  const clips = mediaAttachments.filter((a) => Boolean(a.media_type?.startsWith('video/')));
  const pictures = mediaAttachments.filter(
    (a) => !a.media_type?.startsWith('video/') && !a.media_type?.startsWith('audio/'),
  );
  const layout = mediaGroupLayout(pictures.length);
  // These bytes are inline, so there is no pulse to swap out — but a picture
  // whose box is its own decoded size still reserves NOTHING until it decodes,
  // and on iOS that decode happens as the bubble nears the viewport, i.e.
  // mid-scroll. Same reserved frame as a produced artifact, for the same
  // reason — and the frame is the PLATE's, never a class list on the zoom
  // trigger, which spells `border-0 bg-transparent` on itself. Inline bytes also
  // carry their header, so a wide picture's plate takes the picture's own ratio
  // before anything decodes (`inlinePictureSize`).
  const picture = (att: TranscriptAttachment, index: number, fill: boolean) => {
    const src = stored.asset(att)?.url ?? (hasAttachmentBytes(att) ? attachmentSrc(att) : null);
    return src ? (
      <ExpandableImage
        src={src}
        overlayId={att.id && sid && turnId ? `${sid}/${turnId}/${att.id}` : undefined}
        alt={att.filename ?? 'attachment'}
        galleryAt={index}
        frameClassName="h-full w-full"
        className={fill ? mediaTileContentClass : mediaContentClass}
      />
    ) : (
      <StoredBytesCue attachment={att} noun="picture" stored={stored} />
    );
  };
  return (
    <div className="mt-2.5 min-w-0">
      {/* The clip the user sent replays from the SAME DB-owned bytes as a
          picture, so it survives a restart after the source file is gone. */}
      {/* A recording the user sent replays from those same bytes — it just
          has no picture, so it stands as a row rather than on a plate. */}
      {recordings.map((att, index) => (
        <UserRecording key={recordingKey(att, index)} attachment={att} stored={stored} />
      ))}
      {clips.map((att, index) => {
        const asset = stored.asset(att);
        const src = asset?.url ?? (hasAttachmentBytes(att) ? attachmentSrc(att) : null);
        return (
          <MediaPlate
            key={att.id ?? attachmentKey(att, index)}
            name={att.filename}
            meta={mediaMeta(att)}
            action={
              src ? (
                <MediaShareButton
                  name={att.filename || 'video'}
                  mediaType={att.media_type}
                  noun="Video"
                  load={async () => asset?.blob ?? (await fetchArtifact(src)).blob()}
                />
              ) : null
            }
          >
            {src ? (
              <ClipVideo src={src} controls className={mediaContentClass} />
            ) : (
              <StoredBytesCue attachment={att} noun="video" stored={stored} />
            )}
          </MediaPlate>
        );
      })}
      {layout === 'grid' ? (
        <MediaGrid summary={mediaSummary(pictures)}>
          {pictures.map((att, index) => (
            <MediaTile key={att.id ?? attachmentKey(att, index)}>{picture(att, index, true)}</MediaTile>
          ))}
        </MediaGrid>
      ) : (
        pictures.map((att, index) => (
          <MediaPlate
            key={att.id ?? attachmentKey(att, index)}
            name={att.filename}
            meta={mediaMeta(att)}
            size={att.base64 ? inlinePictureSize(att.base64) : stored.asset(att)?.pictureSize}
          >
            {picture(att, index, false)}
          </MediaPlate>
        ))
      )}
    </div>
  );
}

/** Who, copy and when: a request is short, so a row of its own under it was mostly margin. Copy stands by `You`. */
function UserMessageHeading({ position, createdAt, parts }: {
  position?: number;
  createdAt?: number;
  parts: UserMessagePart[];
}) {
  const compact = useMediaMatch(NARROW_SCREEN);
  return (
    <div className="mb-1 flex min-h-11 flex-wrap items-center justify-between gap-2 font-mono text-meta leading-4 font-bold text-you-role mouse:min-h-7 mouse:text-ui">
      <div className="flex items-center gap-4">
        <span>You</span>
        <MessageActions text={userCopyText(parts)} />
      </div>
      <div className="ml-auto flex items-center justify-end gap-x-[1ch]">
        <TurnStamp compact={compact} position={position} createdAt={createdAt} />
      </div>
    </div>
  );
}

function userCopyText(parts: UserMessagePart[]): string {
  return parts.map((part) => {
    if (part.type === 'paste') return part.content;
    return part.type === 'image' ? part.summary : part.text;
  }).join('');
}

function UserCouncilMessageBody({ council, content }: { council?: CouncilRequest; content: string }) {
  if (!council?.entries?.length) return <CouncilRequestBody>{content}</CouncilRequestBody>;
  return (
    <>
      {council.entries.map((entry, index) => (
        <div key={entry.entry_id} className={index ? 'mt-2' : undefined}>
          <CouncilRequestBody>{entry.content}</CouncilRequestBody>
        </div>
      ))}
    </>
  );
}

type UserMessageProps = {
  children: string;
  attachments?: TranscriptAttachment[];
  position?: number;
  createdAt?: number;
  /** With `sid` and `turnId`: reads the bytes that a transcript row left in the store. */
  client?: GatewayClient;
  sid?: string;
  turnId?: string;
};

/**
 * Most requests are words alone. They mount no store of attachment
 * bytes: on 2 000 turns those hooks were a tenth of the fibers and state of a turn.
 */
export const UserMessage = memo(function UserMessage(props: UserMessageProps) {
  'use no memo'; // UserMessage is already memoized by its props.

  const { children, attachments, position, createdAt, sid, turnId } = props;
  const hasUserAttachments = attachments?.some((a) => (a.source ?? 'user') === 'user') ?? false;
  if (hasUserAttachments) return <RichUserMessage {...props} />;
  const parts = parseUserMessage(children);
  if (parts.some((part) => part.type !== 'text')) return <RichUserMessage {...props} />;
  return (
    <article className="w-full pt-[2lh]" data-transcript-message data-search-side="request">
      <UserMessageHeading position={position} createdAt={createdAt} parts={parts} />
      <div
        className={`block whitespace-pre-wrap break-words text-body mouse:text-title text-you-message-foreground ${PROSE}`}
        data-search-text
      >
        <UserMessageParts parts={parts} sid={sid} turnId={turnId} />
      </div>
    </article>
  );
});

function RichUserMessage({
  children,
  attachments,
  position,
  createdAt,
  client,
  sid,
  turnId,
}: UserMessageProps) {
  'use no memo'; // UserMessage is already memoized by its props.

  const parts = parseUserMessage(children);
  const words = parts.some((part) => part.type !== 'text' || part.text.trim() !== '');
  // Persisted user images re-render from DB-owned base64 (survives a restart even
  // after the original clipboard/temp source file is gone). Tool artifacts render
  // in the assistant trace, so only the `user` rail belongs in the user bubble.
  const userAttachments = useMemo(
    () => (attachments ?? []).filter((a) => (a.source ?? 'user') === 'user'),
    [attachments],
  );
  // An empty request still parses to ONE empty text part, so "is there a body?" is
  // a question about the WORDS, never about the array's length. A message with
  // nothing at all in it keeps its bubble, because that empty paper is all there
  // is of it; a message whose whole content is the file it carries does not,
  // because the attachment below already stands for it.
  const hasBody = words || userAttachments.length === 0 || userAttachments.some((att) => att.media_type.startsWith('image/'));
  // The person already saw the pictures they sent: each one is a chip in the line, never a plate.
  const stored = useStoredBytes(userAttachments, client, sid, turnId);
  const pictures = userAttachments.filter((att) => att.media_type.startsWith('image/'));
  // The bubble uses the same prose rule as answers. Its raw text can contain
  // paths and URLs that the renderer cannot scope separately, so `break-words` remains
  // the last-resort overflow guard while hyphenation keeps the rag even.
  return (
    <article className="w-full pt-[2lh]" data-transcript-message data-search-side="request">
      <UserMessageHeading position={position} createdAt={createdAt} parts={parts} />
      {hasBody ? (
        <div
          className={`block whitespace-pre-wrap break-words text-body mouse:text-title text-you-message-foreground ${PROSE}`}
        data-search-text
        >
          <UserMessageParts parts={parts} pictures={pictures} stored={stored} sid={sid} turnId={turnId} />
        </div>
      ) : null}
      {userAttachments.length > 0 && (
        <UserAttachments attachments={userAttachments} stored={stored} sid={sid} turnId={turnId} />
      )}
    </article>
  );
}
