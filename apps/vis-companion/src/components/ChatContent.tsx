import { TimeLabel } from './ui/time-label';
import { PhaseMeta } from './ui/phase-meta';
import { Dialog, DialogContent } from './ui/dialog';
import { useTranscriptFold } from '../lib/transcript-fold';
import { useStepDisclosure } from '../lib/step-disclosure';
import { showPanelStart } from '../lib/step-heading';
import { createTimer } from '../lib/timers';
import { keyed } from '../lib/keyed';
import { TraceGrowthContext, TraceOpeningContext } from './trace-growth';
import { flushSync } from 'react-dom';
import {
  Children,
  Fragment,
  isValidElement,
  memo,
  useCallback,
  createContext,
  useContext,
  useEffect,
  useEffectEvent,
  useId,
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
import { ChunkHoldContext, useHoldChunk } from '../lib/chunk-hold';
import { ArtifactLinkContext } from '../lib/artifact-links';
import { councilRequestContent, councilSender } from '../lib/council-request';
import { Tabs } from './ui/tabs';
import { DataTable } from './DataTable';
import { DocPreview, DocStack } from './DocArtifact';
import { docStackSummary } from './doc-bridge';
import { McpAppAttachment } from './McpApp';
import { LiveRunDialog, LiveRunRow } from './LiveArtifact';
import { liveRunName } from './live-record';
import { AppAttachmentRow, type AppFile } from './AppAttachment';
import { LiveView } from './LiveView';
import { MermaidBlock } from './MermaidBlock';
import { JustifiedProse } from './JustifiedProse';
import {
  liveOwnerMatches,
  livePlacement,
  type LiveView as LiveViewModel,
  type LiveViewOwner,
} from '../lib/live-view';
import { ActivityPanel, ActivityTally } from './ActivityPanel';
import { ActivityAttachmentContext, activityCostParts, activityStatePart } from './activity-parts';
import { failedVerdicts, mergeActivity, settleActivity } from '../lib/activity';
import {
  formCodeLanguage,
  isRuntimeCodeBlock,
} from '../lib/transcript-display';
import { isForkNotice, isLeaderCancelNotice } from '../lib/transcript-outline';
import { useStickyOverlay } from '../lib/sticky-overlay';
import {
  advanceSplit,
  blockStartsOf,
  remarkMessageGfm,
  wholeSplit,
  type SplitPiece,
} from '../lib/markdown-trees';
import { digestCaption } from '../lib/digest-caption';
import { useLiveText } from '../lib/use-live-text';
import { LiveText } from './LiveText';
import { ShareToCouncil } from './ShareToCouncil';
import { AlertIcon, CircleCheckIcon, CircleXIcon, NewSpaceIcon, OutputIcon, ThinkingLevelIcon, ArrowOutIcon, LoadingIcon, CheckIcon, ChevronIcon, ImageIcon, MoreIcon, PasteIcon, PauseIcon, PlayIcon, ReplyIcon } from './icons';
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
import { FOOTER_TITLE, THINKING_LABEL, iconSize } from '@/components/ui/classes';
import { CollapsibleTrigger, CollapsibleContent } from '@/components/ui/collapsible';
import { CopyButton } from '@/components/ui/copy-button';
import { Item } from '@/components/ui/item';
import { PROSE, Text } from '@/components/ui/text';
import { defaultUrlTransform } from 'react-markdown';
import { markdownRenderer } from '../lib/markdown-render';
import remarkBreaks from 'remark-breaks';
import { councilMarkdown } from '../lib/council-markdown';
import { inlineChip } from './ui/inline-chip-variants';
import { FileReferenceChip } from './FileReferenceChip';
import { leadingCommand, SlashCatalog } from './slash-catalog';
import { CommandChip } from './CommandChip';
import { copyWithPastes, parseUserMessage, pasteChipLabel, type UserMessagePart } from '../lib/paste';
import { useMediaMatch } from '../lib/fit-rows';
import { NARROW_SCREEN } from '../lib/transcript-outline';
import { MENU_WIDTH } from './ui/menu-sizes';
import { framedPosition, menuPosition, type MenuPosition } from '../lib/anchored-menu';
import { Popover, PopoverContent } from '@/components/ui/popover';
import { linkedSessionId, messageLinkParts, remarkBareLinks } from '../lib/message-links';
import { fileLinkLabel, fileLocation } from '../lib/file-links';
import { TEXT_LINK as MARKDOWN_LINK, FileUrlLink, LinkedText, SessionLink, WebLink, type OpenPath } from './linked-text';
import { ProseLanguage, textLanguage } from '../lib/text-language';
import { repeatsUrl } from '../lib/web-links';
import { useOpenPath } from '../lib/open-path';
import { sessionWasStopped } from '../lib/fleet';
import { SessionEventsContext } from '../lib/session-events';
import { useOpenSession } from '../lib/open-session';
import { formatCost, formatTokens, turnUsage } from '../lib/usage';
import { isViewportRotating } from '../lib/viewport';
import { untilScrollRests } from '../lib/reader-gesture';
import type {
  ActivityProjection,
  ContentBlock,
  IterationAttachment,
  JsonValue,
  Step,
  TranscriptionSegment,
  TurnCouncil,
  AttachmentPreview,
} from '@/lib/wire.generated';
import type {
  GatewayAttachment,
  QueuedTurn,
  HeldAttachment,
  HeldBlock,
  HeldStep,
  HeldTurn,
} from '../lib/types';
import type { GatewayClient } from '../lib/gateway';
import { candidateMediaType, hasAttachmentBytes, originLabel } from '../lib/attachments';
import {
  providerWaitDetail,
  blockBusyDetail,
  waitClock,
  type ProviderWait,
  type BlockBusy,
} from '../lib/turn-progress';
import { speechOutput } from '../lib/speech';
import { wavePeaks } from '../lib/waveform';
import type { SpokenTrack } from '../lib/speech';
import { ExpandableImage, ImageViewer } from './ImageViewer';
import { GalleryOpenedContext } from '../lib/gallery-state';
import {
  mediaContentClass,
  mediaGroupLayout,
  mediaPendingClass,
  mediaTileContentClass,
  type PictureSize,
  type MediaLayout,
} from '../lib/media-frame';
import { mediaStreamSrc } from '../lib/media-stream';
import {
  AudioWaveform,
  ClipVideo,
  MediaCarousel,
  MediaPlate,
  MediaRecording,
  MediaShareButton,
  MediaTile,
  RecordingPlayer,
} from './Media';
import { mediaMeta, mediaSummary } from './media-info';
import { cn } from '@/lib/utils';
import {
  observeBox,
  scheduleBoxes,
  parkBox,
  unparkBox,
  ProviderSettingsContext,
  answeredProse,
} from './chat-content';

// Inline code flows with the line. A value longer than the column continues on the next
// line, and the tint follows each fragment, so no box grows to the full column width.
// Move a short identifier to the next line before breaking inside it.
// It never gets a hyphen that the author did not write.
const INLINE_CODE_CLASS =
  'mx-(--layout-pixel) box-decoration-clone hyphens-manual rounded-none bg-result-path px-(--layout-hairline) py-(--layout-pixel) face-app emphasis-label text-result-path-foreground wrap-break-word';
// Transcript nodes the stream appends rise + fade in instead of popping into
// place. A keyframe animation (see `--animate-transcript-*` in index.css) plays
// exactly once — on the element's first paint after insertion — so a re-render
// can never replay it. Only live subtrees pass `live`, so replaying history (or
// a finished turn re-keyed out of the live slot into the turn list) stays
// perfectly still. Inside a live trace, only steps streamed after mount enter.
// Streamed text does not use it: `LiveText` writes it in letter by letter.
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
      className={`flex w-max min-w-full whitespace-pre py-(--layout-pixel) ${diffLineClass(line.kind)} ${className}`}
      aria-label={label}
    >
      <span className="w-8 shrink-0 select-none pr-(--layout-xs) text-right text-code-duration">
        {line.beforeLine ?? ''}
      </span>
      <span className="w-8 shrink-0 select-none pr-(--layout-xs) text-right text-code-duration">
        {line.afterLine ?? ''}
      </span>
      <span className="w-4 shrink-0 select-none text-center" aria-hidden="true">
        {line.marker}
      </span>
      <span className="pr-(--layout-md)">{line.text || ' '}</span>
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
      className={`${compact ? 'my-(--layout-sm)' : 'my-(--layout-md)'} relative overflow-hidden bg-code ${frameless ? '' : 'border border-edge-strong'}`}
      aria-label="Unified diff"
    >
      {!frameless && (
        <div className="absolute right-(--layout-sm) top-(--layout-sm) z-10 bg-code">
          <CopyButton className="[&_svg]:size-(--vis-icon-action)" value={value} label="Copy code" />
        </div>
      )}
      <div
        className={`${compact ? 'type-trace-caption' : 'type-trace-detail'} max-w-full overflow-x-auto overscroll-x-contain ${frameless ? '' : 'py-(--layout-sm)'} face-code`}
      >
        <div className="w-max min-w-full">
          {keyed(rows, (row) => `${row.kind}:${row.text}`).map(({ item: row, key }, index) => {
            // The copy chip floats over the top-right corner; only the first row keeps
            // its tail clear. Long lines remain available through this block's scroller.
            const clearance = !frameless && index === 0 ? ' pr-(--layout-panel)' : '';
            return row.kind === 'meta' ? (
              <span
                className={`flex w-max min-w-full whitespace-pre px-(--layout-sm) py-(--layout-pixel) text-code-syntax-keyword${clearance}`}
                key={key}
              >
                {row.text || ' '}
              </span>
            ) : (
              <DiffLineView
                line={row}
                className={clearance}
                key={key}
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

function codeLines(value: string, language: string, startLine?: number, lineMarks?: number[]) {
  const hasLineDetail = startLine !== undefined || Boolean(lineMarks?.length);
  const gutter = hasLineDetail ? null : splitGutter(value);
  const marks = extractMarks(gutter ? gutter.code : value);
  const source = marks.text;
  const lines = segmentsToLines(applyMarks(highlightSegments(source, language), marks.ranges));
  const lineWidth = startLine === undefined ? 0 : String(startLine + lines.length - 1).length;
  const marked = lineMarks?.length ? new Set(lineMarks) : undefined;
  return { hasLineDetail, gutter, source, lines, lineWidth, marked };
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
  const { hasLineDetail, gutter, source, lines, lineWidth, marked } =
    codeLines(value, language, startLine, lineMarks);

  return (
    <div
      data-view-code={hasLineDetail || undefined}
      className={`relative overflow-hidden ${bare ? '' : `${compact ? 'my-(--layout-sm)' : 'my-(--layout-md)'} ${frameless ? '' : 'border border-edge-strong bg-code'}`}`}
    >
      {/* An enclosing card (a tool result) owns ONE copy control for the whole
          body, so a frameless block does not add a second, third, … chip. */}
      {!frameless && (
        <div className="absolute right-(--layout-sm) top-(--layout-sm) z-10 bg-code">
          <CopyButton className="[&_svg]:size-(--vis-icon-action)" value={copyValue ?? source} label="Copy code" />
        </div>
      )}
      {/* Long lines wrap instead of scrolling sideways. Reported: scrolling a session with long
          code blocks was slow and painted white boxes. Each sideways scroller is its own compositor
          layer, and WebKit draws it only once it enters the screen. */}
      <pre
        className={`${compact ? 'type-trace-caption' : 'type-trace-detail'} ${padded ? (compact ? 'py-(--layout-sm)' : 'py-(--layout-control)') : ''} m-0 max-w-full text-left face-app text-code-foreground`}
        role={frameless ? 'group' : 'region'}
        aria-label={language ? `${language} code` : 'Code'}
        tabIndex={0}
      >
        <code className="block [tab-size:2]">
          {lines.map((segments, index) => {
            const number = (startLine ?? 1) + index;
            const isMarked = marked?.has(number) ?? false;
            return (
              <div
                key={number}
                data-code-mark={isMarked ? number : undefined}
                className={`flex whitespace-pre-wrap ${frameless && !padded ? 'pr-(--layout-md)' : frameless ? 'px-(--layout-md)' : 'px-(--layout-md) first:pr-(--layout-panel)'}${isMarked ? ' bg-err-surface' : ''}`}
              >
                {startLine !== undefined && (
                  <span
                    data-code-number
                    aria-hidden="true"
                    className={`mr-(--layout-sm) shrink-0 select-none border-r pr-(--layout-sm) text-right figures-table ${isMarked ? 'border-err-edge text-err' : 'border-edge text-code-duration'}`}
                    style={{ width: `calc(${lineWidth}ch + 0.5rem + 1px)` }}
                  >
                    {number}
                  </span>
                )}
                {gutter && (
                  <span
                    className="mr-(--layout-md) shrink-0 select-none text-right text-code-duration"
                    aria-hidden="true"
                  >
                    {gutter.gutters[index] ?? ''}
                  </span>
                )}
                <span className="min-w-0 [overflow-wrap:anywhere]">
                  {segments.length === 0
                    ? ' '
                    : segments.map((segment, segmentIndex) =>
                        // A default-coloured run inherits the `<pre>`'s own class:
                        // wrapping it in a span buys nothing and costs a box to
                        // style, lay out, and paint on every scroll frame.
                        segment.className === CODE_DEFAULT_CLASS ? (
                          <Fragment key={segmentIndex}>{segment.text}</Fragment>
                        ) : (
                          <span className={segment.className} key={segmentIndex}>
                            {segment.text}
                          </span>
                        ),
                      )}
                </span>
              </div>
            );
          })}
        </code>
      </pre>
    </div>
  );
});

type OpenAttachment = (attachmentId: string) => void;

const ATTACHMENT_HREF =
  /^attachment:(?:\/\/)?([0-9a-f]{8}-[0-9a-f]{4}-[0-9a-f]{4}-[0-9a-f]{4}-[0-9a-f]{12})$/i;
function attachmentIdFromHref(href: string): string | null {
  return ATTACHMENT_HREF.exec(href)?.[1] ?? null;
}

/** The text of a Markdown node without its marks. */
function hastText(node: HastNode | undefined): string {
  if (!node) return '';
  return node.type === 'text' ? (node.value ?? '') : (node.children ?? []).map(hastText).join('');
}

/**
 * Keep a canonical attachment id and a `file:///` URL beyond react-markdown's safe URL
 * schemes. A file URL never becomes a real link: the `a` renderer opens it in the file
 * preview of the app (#449).
 */
function markdownUrlTransform(url: string): string {
  return attachmentIdFromHref(url) || fileLocation(url) ? url : defaultUrlTransform(url);
}

/** Messages parse as GitHub markdown. */
const MARKDOWN_PLUGINS = [remarkMessageGfm, remarkBareLinks];
const HARD_BREAK_PLUGINS = [remarkMessageGfm, remarkBareLinks, remarkBreaks];

type HastNode = {
  type: string;
  tagName?: string;
  value?: string;
  properties?: Record<string, unknown>;
  children?: HastNode[];
};

/**
 * Marks an image that is the only content of its paragraph or list item. Such an image is a
 * figure; an image between words is an inline picture, such as an item sprite in a list.
 */
function rehypeStandaloneImages() {
  const visit = (node: HastNode) => {
    const content = (node.children ?? []).filter(
      (child) => !(child.type === 'text' && !child.value?.trim()) && child.tagName !== 'br',
    );
    if (
      (node.tagName === 'p' || node.tagName === 'li') &&
      content.length > 0 &&
      content.every((child) => child.tagName === 'img')
    )
      for (const image of content) image.properties = { ...image.properties, dataStandalone: true };
    node.children?.forEach(visit);
  };
  return visit;
}

const IMAGE_PLUGINS = [rehypeStandaloneImages];

/** A message: GitHub markdown, with figures and the links that this app opens. */
const MESSAGE_MARKDOWN = markdownRenderer({
  remarkPlugins: MARKDOWN_PLUGINS,
  rehypePlugins: IMAGE_PLUGINS,
  urlTransform: markdownUrlTransform,
});
/**
 * A newline the model authored is a HARD break in reasoning: the engine's
 * `reasoning->ast` emits `[:br]` for it and the TUI paints it as its own row.
 * CommonMark would otherwise flow those lines into one paragraph.
 */
const HARD_BREAK_MARKDOWN = markdownRenderer({
  remarkPlugins: HARD_BREAK_PLUGINS,
  rehypePlugins: IMAGE_PLUGINS,
  urlTransform: markdownUrlTransform,
});
/** Marks within one line (see `InlineMarkdown`); other elements unwrap to their text. */
const INLINE_MARKDOWN = markdownRenderer({
  remarkPlugins: MARKDOWN_PLUGINS,
  allowedElements: ['p', 'strong', 'em', 'del', 'code'],
  unwrapDisallowed: true,
});
/** Marks within one line with HTTP(S) links; raw HTML drops. */
const INLINE_LINK_MARKDOWN = markdownRenderer({
  remarkPlugins: MARKDOWN_PLUGINS,
  allowedElements: ['p', 'strong', 'em', 'del', 'code', 'a'],
  skipHtml: true,
  unwrapDisallowed: true,
});
/** A figure keeps its proportions inside the column and at most a phone screen of height. */
const FIGURE_IMAGE_CLASS = 'my-(--layout-sm) block h-auto max-h-80 w-auto max-w-full object-contain';
/** A picture in running text, such as an item sprite, keeps the line height of its text. */
const INLINE_IMAGE_CLASS =
  'inline-block h-auto max-h-[1lh] w-auto max-w-full object-contain align-top';

/** Relative links are local names, not routes in the Companion web application. */
function isLocalHref(href: string): boolean {
  return !/^(?:[a-z][a-z0-9+.-]*:|\/|#|\?)/i.test(href);
}

/** The filename at the end of a local image path, such as `/tmp/plot.png` or `plots/a%20b.png`. */
function localFilename(path: string): string {
  const base = path.split(/[?#]/)[0].split(/[\\/]/).pop() ?? '';
  try {
    return decodeURIComponent(base);
  } catch {
    return base;
  }
}

/** The picture a `vis-image` fence names: summary, host path, mime, `WxH` and size, one per line. */
function imageFence(body: string): { name: string; path: string; meta: string } {
  const [summary = '', path = '', mime = '', dims = '', size = ''] = body
    .split('\n')
    .map((line) => line.trim());
  const name =
    /^\[Image(?: #\d+)?: (.+?)(?: \d+[×x]\d+)?(?:,[^\]]*)?\]$/.exec(summary)?.[1] ||
    localFilename(path);
  const meta = [mediaMeta({ filename: name, media_type: mime }), dims, size].filter(Boolean);
  return { name, path, meta: meta.join(' · ') };
}

// Shared files cannot resolve links against the reader's session or fetch remote images.
const InlinePreview = createContext(false);

/** How a markdown text renders. All pieces of one text render with the same options. */
type MarkdownOptions = {
  streaming?: boolean;
  compact?: boolean;
  hardBreaks?: boolean;
  /** Compose authored reasoning lines separately while retaining their hard breaks. */
  justifyHardBreaks?: boolean;
  /** The enclosing result owns the frame and padding of nested code and diffs. */
  nested?: boolean;
  onOpenAttachment?: OpenAttachment;
  /** Embedded result dividers share the level below their enclosing step. */
  headingLevel?: 1 | 2 | 3 | 4 | 5 | 6;
};

/** One piece of a markdown text: whole top-level blocks, without the frame of the text. */
const MarkdownPiece = memo(function MarkdownPiece({
  children,
  streaming,
  compact = false,
  hardBreaks = false,
  justifyHardBreaks = false,
  nested = false,
  onOpenAttachment,
  headingLevel,
}: MarkdownOptions & { children: string }) {
  // Tool and activity prose stays on the same compact scale as its tables and code.
  // Only transcript messages use the full-size reading column.
  const artifactLinks = useContext(ArtifactLinkContext);
  const openPath = useOpenPath();
  const inlinePreview = useContext(InlinePreview);
  const runningText = nested ? 'type-trace-caption text-left' : PROSE;
  // A heading inside a tool result card is a STRUCTURAL divider — one file in a
  // multi-file `cat`, one occurrence in an index, one step in a batch — not a
  // document hierarchy. The card body is `text-meta` (10px), so `### path · L12-30`
  // rendered at `text-body`/`text-title` towered over the very rows it labels. Nested
  // headings therefore step DOWN to the card's own scale and separate by weight,
  // case and rule instead of by size.
  const heading = (nestedClass: string, compactClass: string, fullClass: string) =>
    `markdown-heading ${nested ? nestedClass : compact ? compactClass : fullClass}`;
  // An artifact named in prose opens in the reader instead of navigating to an app URL.
  const artifactButton = (attachmentId: string, label: ReactNode, title?: string, local = false, lookup?: () => void) => {
    const open = lookup ?? onOpenAttachment ?? artifactLinks?.open;
    if (!open) return <span className={MARKDOWN_LINK}>{label}</span>;
    return (
      <Button
        variant="plain"
        nativeClick
        // An artifact link opens from its place in the prose.
        type="button"
        title={title}
        className={cn('inline text-left', MARKDOWN_LINK)}
        onPointerDown={local ? (event) => event.stopPropagation() : undefined}
        onPointerUp={local ? (event) => event.stopPropagation() : undefined}
        onClick={() => open(attachmentId)}
      >
        {label}
      </Button>
    );
  };
  return (hardBreaks ? HARD_BREAK_MARKDOWN : MESSAGE_MARKDOWN)(children, {
    a: ({ children, href, title, node }) => {
      if (inlinePreview) return <span>{children}</span>;
      // A link to a file shows `name · L12`, as the TUI does (contract file-links.json).
      // `JustifiedProse` splits a link across lines: each part then shows only its own text.
      const whole = hastText(node);
      const shown = extractText(children);
      const isPart = shown !== '' && shown !== whole && whole.includes(shown);
      const text = isPart ? shown : whole;
      const sid = href && linkedSessionId(href);
      if (sid) return <SessionLink sid={sid} label={text} />;
      const label = (!isPart && href && fileLinkLabel(href, text)) || children;
      const local = href && isLocalHref(href);
      const attachmentId =
        attachmentIdFromHref(href ?? '') ||
        (local ? artifactLinks?.byName.get(href) : undefined);
      if (attachmentId) return artifactButton(attachmentId, label, title, Boolean(local));
      const location = href && fileLocation(href);
      if (location) {
        if (local && artifactLinks?.openByName && !location.line && !location.path.includes('/')) {
          return <FileUrlLink path={location.path} label={label} openPath={(path) => {
            artifactLinks.openByName?.(path, () => openPath?.(path));
          }} />;
        }
        return <FileUrlLink path={location.path} label={label} openPath={openPath} line={location.line} />;
      }
      if (!href || local || /^\/(?!\/)/.test(href)) return <span>{label}</span>;
      // A link to GitHub shows its mark. A short bare URL stays whole; one that the author
      // marked, `<url>` or `[url](url)`, gets its short name. A long URL is always short.
      const isMarked = !node?.properties?.dataBare;
      return <WebLink href={href} label={repeatsUrl(text, href) ? text : label} title={title} isShortened={isMarked} hasMark={!isPart || whole.startsWith(shown)} />;
    },
    // A model names the image it attached by the path it wrote, which is on the
    // gateway host. Only a web image loads here; a session artifact opens in the reader.
    // Send no Referer: image hosts with hotlink protection (Fandom and others) answer 404
    // to a foreign app origin, but serve the same URL without one.
    img: ({ src, alt, title, node }) => {
      if (inlinePreview) return <span>{alt || 'image'}</span>;
      const source = typeof src === 'string' ? src : '';
      if (/^https?:/i.test(source))
        return (
          <img
            src={source}
            alt={alt ?? ''}
            title={title}
            referrerPolicy="no-referrer"
            className={
              node?.properties?.dataStandalone ? FIGURE_IMAGE_CLASS : INLINE_IMAGE_CLASS
            }
          />
        );
      const name = localFilename(source);
      const attachmentId =
        attachmentIdFromHref(source) ||
        artifactLinks?.byName.get(source) ||
        (name ? artifactLinks?.byName.get(name) : undefined);
      const label = alt || name || 'image';
      if (attachmentId) return artifactButton(attachmentId, label, title, true);
      if (name && artifactLinks?.openByName && (isLocalHref(source) || /^\/(?!\/)/.test(source))) {
        return artifactButton('', label, title, true, () => artifactLinks.openByName?.(name));
      }
      return <span className="text-dialog-hint">{label}</span>;
    },
    blockquote: ({ children: quote }) => (
      <blockquote
        className={`${compact ? 'my-(--layout-sm) pl-(--layout-md)' : 'my-(--layout-md) pl-(--layout-lg)'} border-l border-edge-strong text-dialog-hint`}
      >
        {quote}
      </blockquote>
    ),
    code: ({ children: inline }) => (
      <code className={INLINE_CODE_CLASS}>{inline}</code>
    ),
    h1: ({ children: heading1 }) => (
      <h1
        aria-level={headingLevel}
        className={`${heading('mb-(--layout-xs) mt-(--layout-md) type-group', 'mb-(--layout-compact) mt-(--layout-lg) type-markdown-title', 'mb-(--layout-sm) mt-(--layout-xxl) type-markdown-title')} emphasis-heading spacing-headline text-heading-1`}
      >
        {heading1}
      </h1>
    ),
    h2: ({ children: heading2 }) => (
      <h2
        aria-level={headingLevel}
        className={`${heading('mb-(--layout-xs) mt-(--layout-md) type-group', 'mb-(--layout-xs) mt-(--layout-wide) type-heading', 'mb-(--layout-compact) mt-(--layout-xl) type-heading')} emphasis-heading spacing-heading text-heading-2`}
      >
        {heading2}
      </h2>
    ),
    h3: ({ children: heading3 }) => (
      <h3
        aria-level={headingLevel}
        className={`${heading('mb-(--layout-hairline) mt-(--layout-control) type-description-compact', 'mb-(--layout-xs) mt-(--layout-md) type-section', 'mb-(--layout-xs) mt-(--layout-lg) type-section')} emphasis-heading text-heading-3`}
      >
        {heading3}
      </h3>
    ),
    h4: ({ children: heading4 }) => (
      <h4
        aria-level={headingLevel}
        className={`${heading('mb-(--layout-hairline) mt-(--layout-sm) type-description-compact', 'mb-(--layout-hairline) mt-(--layout-control) type-section', 'mb-(--layout-xs) mt-(--layout-wide) type-group')} emphasis-heading text-heading-3`}
      >
        {heading4}
      </h4>
    ),
    h5: ({ children: heading5 }) => (
      <h5
        aria-level={headingLevel}
        className={`${heading('mb-(--layout-hairline) mt-(--layout-sm) type-eyebrow casing-heading spacing-band', 'mb-(--layout-hairline) mt-(--layout-control) type-group', 'mb-(--layout-xs) mt-(--layout-md) type-description-compact')} emphasis-heading text-heading-3`}
      >
        {heading5}
      </h5>
    ),
    h6: ({ children: heading6 }) => (
      <h6
        aria-level={headingLevel}
        className={`${heading('mb-(--layout-hairline) mt-(--layout-sm) type-eyebrow', 'mb-(--layout-hairline) mt-(--layout-control) type-description-compact', 'mb-(--layout-xs) mt-(--layout-md) type-description-compact')} emphasis-heading casing-heading spacing-group text-heading-3`}
      >
        {heading6}
      </h6>
    ),
    hr: () => null,
    // A task item shows its box in the marker column, as the TUI shows `[✓]`.
    li: ({ children: item, className }) => (
      <JustifiedProse
        as="li"
        enabled={!nested}
        className={`my-(--layout-hairline) ${runningText} ${className?.includes('task-list-item') ? 'before:!content-none' : ''}`}
      >
        {item}
      </JustifiedProse>
    ),
    // A task of a list: the box shows its state, and a screen reader reads it as
    // a checkbox that a person cannot change.
    input: ({ type, checked }) =>
      type === 'checkbox' ? (
        <span
          role="checkbox"
          aria-checked={Boolean(checked)}
          aria-disabled="true"
          aria-label={checked ? 'Done' : 'Not done'}
          className={`absolute left-0 top-[0.25lh] inline-flex size-[1.5ch] items-center justify-center border border-field-edge ${checked ? 'bg-accent text-accent-foreground' : 'opacity-70'}`}
        >
          {checked && <CheckIcon aria-hidden="true" className={iconSize.mark} />}
        </span>
      ) : null,
    ol: ({ children: list, node, start }) => {
      // The markers share one column, so the widest number in the list sizes it:
      // "9." fits three characters, "10." four and "100." five.
      const items = node?.children.filter((child) => child.type === 'element').length ?? 0;
      const last = (start ?? 1) + Math.max(items - 1, 0);
      return (
        <ol
          start={start}
          role="list"
          style={{ '--marker-column': `${String(last).length + 2}ch` } as CSSProperties}
          className={`${compact ? 'my-(--layout-sm)' : 'my-(--layout-md)'} markdown-list space-y-(--layout-hairline) mouse:pl-(--layout-xs)`}
        >
          {list}
        </ol>
      );
    },
    p: ({ children: paragraph }) => {
      const paragraphClass = `${compact ? 'my-(--layout-sm)' : 'my-(--layout-control)'} ${runningText}`;
      if (justifyHardBreaks && hardBreaks && !nested) {
        const lines: ReactNode[][] = [[]];
        for (const part of Children.toArray(paragraph)) {
          if (isValidElement(part) && part.type === 'br') {
            lines.push([]);
          } else {
            const line = lines[lines.length - 1];
            // The Markdown break also carries a newline text node; its line is
            // already represented by the next paragraph, not a leading space.
            line.push(
              typeof part === 'string' && lines.length > 1 && !line.length
                ? part.replace(/^\r?\n/, '')
                : part,
            );
          }
        }
        if (lines.length > 1)
          return (
            <div className={paragraphClass}>
              {keyed(lines, (line) => line.filter((part) => typeof part === 'string').join('')).map(({ item: line, key }) => (
                <JustifiedProse key={key} className={`my-0 min-h-[1lh] ${runningText}`}>
                  {line}
                </JustifiedProse>
              ))}
            </div>
          );
      }
      return (
        <JustifiedProse enabled={!nested} className={paragraphClass}>
          {paragraph}
        </JustifiedProse>
      );
    },
    pre: ({ children: codeNode, node }) => {
      const raw = extractText(codeNode).replace(/\n$/, '');
      const language = codeLanguage(codeNode);
      if (language === 'diff' || language === 'patch' || language === 'udiff') {
        return <DiffBlock value={stripMarks(raw)} compact={compact} frameless={nested} />;
      }
      // A CSV/TSV artifact is DATA: `attach` fences it as `vis-table` and
      // both surfaces paint a real grid — the TUI's table dialog, this table.
      if (language === 'vis-table') {
        return <DataTable body={stripMarks(raw)} compact={compact} frameless={nested} />;
      }
      // A `mermaid` fence is a PICTURE: the TUI draws it with box-drawing
      // glyphs, this surface draws the same source as an SVG with Pele.
      // Anything Pele cannot draw falls back to the fence text.
      if (
        language.toLowerCase() === 'mermaid' ||
        (!language && /^\s*sequenceDiagram[ \t]*\r?\n/.test(raw))
      ) {
        // Markdown also emits a code node at EOF, before the closing fence arrives.
        if (streaming && node?.position) {
          const { start, end } = node.position;
          const block = children.slice(start.offset, end.offset);
          const marker = /^(`+|~+)/.exec(block)?.[0];
          const lastLine = block.slice(block.lastIndexOf('\n') + 1);
          const close = /^[> \t]*(`+|~+)[ \t]*$/.exec(lastLine)?.[1];
          if (marker && !close?.startsWith(marker)) {
            return <div className="type-trace-caption text-dialog-hint">Waiting for diagram…</div>;
          }
        }
        return (
          <MermaidBlock
            source={stripMarks(raw)}
            compact={compact}
            frameless={nested}
            fallback={
              <SyntaxCodeBlock
                value={raw}
                language={language}
                compact={compact}
                frameless={nested}
                padded={!nested}
              />
            }
          />
        );
      }
      // A PDF or a note is a DOCUMENT: it never reaches the model, and the
      // fence carries a descriptor only. The attachment rail below the block
      // already shows that artifact as an openable tile, so painting the
      // fence too put the same file on screen twice — the fence itself is
      // rendered as nothing.
      if (language === 'vis-doc') return null;
      // A picture fence names a file on the gateway host, which this app cannot load.
      // Like the TUI card, it is its own block with the name and size, apart from the prose.
      if (language === 'vis-image') {
        const picture = imageFence(stripMarks(raw));
        const attachmentId =
          artifactLinks?.byName.get(picture.name) ||
          artifactLinks?.byName.get(localFilename(picture.path));
        return (
          <div
            role="group"
            aria-label={picture.name}
            className={`${compact ? 'my-(--layout-sm)' : 'my-(--layout-md)'} border border-edge-strong bg-code px-(--layout-md) py-(--layout-sm) face-app type-trace-caption text-code-foreground`}
          >
            <div className="emphasis-heading">
              {attachmentId
                ? artifactButton(attachmentId, picture.name, undefined, true)
                : picture.name}
            </div>
            <div className="text-dialog-hint">{picture.meta}</div>
          </div>
        );
      }
      return (
        <SyntaxCodeBlock
          value={raw}
          language={language}
          compact={compact}
          frameless={nested}
          padded={!nested}
        />
      );
    },
    strong: ({ children: strong }) => <strong className="emphasis-heading">{strong}</strong>,
    table: ({ children: table }) => (
      <div
        role="region"
        aria-label="Table"
        tabIndex={0}
        className={`${compact ? 'my-(--layout-sm)' : 'my-(--layout-md)'} max-w-full overflow-x-auto overscroll-x-contain border border-edge-strong`}
      >
        {/* The table sits on the SAME step as the surrounding prose — hardcoding
            `type-trace-detail` made a tool result's table one step BIGGER than the compact
            code blocks (`type-trace-caption`) in the very same card.
            A CELL IS NOT RUNNING PROSE. Links can carry `break-all`,
            which gives the auto layout a one-character column it is free to starve.
            the auto layout is free to starve. Measured at 390px: the file column got
            58px of a 366px bubble and painted `manifest.json` down six lines, while
            the scroller around this table had nothing left to scroll. Word-break goes
            back to `normal` here — the inherited `overflow-wrap: break-word` still
            breaks a token too long for a line of its own — so a column asks for the
            width its content needs and a wide table reaches for the scroller. */}
        {/* The scroll viewport owns the frame; separate cell borders stay inside
            it in WebKit, including the bottom edge and partly visible columns. */}
        <table
          className={`w-full border-separate border-spacing-0 ${compact ? 'type-trace-caption' : 'type-answer'} [&_a]:[word-break:normal] [&_code]:[word-break:normal]`}
        >
          {table}
        </table>
      </div>
    ),
    // `align-top`: one wrapping cell makes the whole row tall, and middle-aligned
    // neighbours then float in the middle of that emptiness. Rows read as rows
    // when every cell starts on the first line.
    td: ({ children: cell }) => (
      <td
        className={`${compact ? 'px-(--layout-compact) py-(--layout-xs)' : 'px-(--layout-sm) py-(--layout-compact)'} border-r border-t border-edge text-left align-top last:border-r-0`}
      >
        {cell}
      </td>
    ),
    th: ({ children: cell }) => (
      <th
        className={`${compact ? 'px-(--layout-compact) py-(--layout-xs)' : 'px-(--layout-sm) py-(--layout-compact)'} border-r border-edge bg-code text-left align-top emphasis-heading last:border-r-0`}
      >
        {cell}
      </th>
    ),
    ul: ({ children: list }) => (
      <ul
        role="list"
        className={`${compact ? 'my-(--layout-sm)' : 'my-(--layout-md)'} markdown-list space-y-(--layout-hairline) mouse:pl-(--layout-xs)`}
      >
        {list}
      </ul>
    ),
  });
});

/**
 * The pieces of a text that grows by appending. A closed piece keeps its text and its
 * key, so its render stays. A text that changes in another way is one piece again.
 */
function useMarkdownPieces(text: string): readonly SplitPiece[] {
  const [split, setSplit] = useState(() => wholeSplit(text));
  let current = split;
  if (split.text !== text) {
    current = advanceSplit(split, text, blockStartsOf);
    setSplit(current);
  }
  return current.pieces;
}

/**
 * A STREAMED ANSWER RENDERS ONLY ITS OPEN BLOCKS AGAIN. Each flush of a stream used to
 * parse and render the whole answer, so a long answer lagged more with each flush. The
 * text renders in pieces of whole top-level blocks (see `advanceSplit`). A closed piece
 * keeps its props, so memo skips it. Only the last piece parses again.
 */
export const Markdown = memo(function Markdown({
  children,
  searchPart,
  searchText,
  ...options
}: MarkdownOptions & { children: string; searchPart?: string; searchText?: boolean }) {
  const pieces = useMarkdownPieces(children);
  const language = textLanguage(children);
  return (
    <ProseLanguage value={language}>
      <div lang={language} data-markdown="" data-search-parts={searchPart} data-search-text={searchText ? '' : undefined} className="min-w-0 break-words [&>:first-child]:mt-0 [&>:last-child]:mb-0">
        {pieces.map((piece, index) => (
          <Fragment key={piece.start}>
            {/* The whole text also separates its blocks with a newline. */}
            {index > 0 && '\n'}
            <MarkdownPiece {...options}>{piece.text}</MarkdownPiece>
          </Fragment>
        ))}
      </div>
    </ProseLanguage>
  );
});

function extractText(node: ReactNode): string {
  if (typeof node === 'string' || typeof node === 'number') return String(node);
  if (Array.isArray(node)) return node.map(extractText).join('');
  if (node && typeof node === 'object' && 'props' in node) {
    return extractText((node as { props: { children?: ReactNode } }).props.children);
  }
  return '';
}

function codeLanguage(node: ReactNode): string {
  if (!isValidElement<{ className?: string }>(node)) return '';
  return /(?:^|\s)language-([^\s]+)/.exec(node.props.className ?? '')?.[1] ?? '';
}

function jsonText(value: JsonValue | unknown): string {
  if (typeof value === 'string') return value;
  if (value == null) return '';
  try {
    return JSON.stringify(value, null, 2);
  } catch {
    return String(value);
  }
}

function stripAnsi(value: string): string {
  return value.replace(/\u001b\[[0-?]*[ -/]*[@-~]/g, '');
}

// The engine paints grep needles with reverse video (`ESC[7m … ESC[27m`), exactly
// like the TUI. Markdown cannot carry SGR, so the pair is rewritten into private-use
// sentinels that survive fence parsing and are turned back into a highlighted span
// by the code renderer (and dropped everywhere else).
const MARK_OPEN = '\u0091';
const MARK_CLOSE = '\u0092';
const MARK_SENTINELS = /[\u0091\u0092]/g;
const MARK_CLASS = 'bg-accent text-accent-foreground';

function markAnsiHighlights(value: string): string {
  const marked = value
    .replace(MARK_SENTINELS, '')
    .replace(/\u001b\[([0-9;]*)m/g, (match, params: string) => {
      const codes = params === '' ? ['0'] : params.split(';');
      if (codes.includes('7')) return MARK_OPEN;
      if (codes.includes('27') || codes.includes('0')) return MARK_CLOSE;
      return match;
    });
  return stripAnsi(marked);
}

function stripMarks(value: string): string {
  return value.replace(MARK_SENTINELS, '');
}

// Pull the sentinels back out, leaving clean text plus the [from, to) offsets that
// were highlighted — so Prism only ever sees real source.
function extractMarks(value: string): {
  text: string;
  ranges: [number, number][];
} {
  if (!value.includes(MARK_OPEN) && !value.includes(MARK_CLOSE)) return { text: value, ranges: [] };
  const ranges: [number, number][] = [];
  let text = '';
  let open: number | null = null;
  for (const char of value) {
    if (char === MARK_OPEN) {
      if (open == null) open = text.length;
      continue;
    }
    if (char === MARK_CLOSE) {
      if (open != null && text.length > open) ranges.push([open, text.length]);
      open = null;
      continue;
    }
    text += char;
  }
  if (open != null && text.length > open) ranges.push([open, text.length]);
  return { text, ranges };
}

// Re-cut syntax segments so every highlighted range becomes its own segment; the
// match class replaces the token class outright (reverse video wins, like the TUI).
function applyMarks(segments: SyntaxSegment[], ranges: [number, number][]): SyntaxSegment[] {
  if (ranges.length === 0) return segments;
  const out: SyntaxSegment[] = [];
  let offset = 0;
  for (const segment of segments) {
    const start = offset;
    const end = start + segment.text.length;
    offset = end;
    let cursor = start;
    for (const [from, to] of ranges) {
      if (to <= cursor || from >= end) continue;
      const hitFrom = Math.max(from, cursor);
      const hitTo = Math.min(to, end);
      if (hitFrom > cursor) {
        out.push({
          text: segment.text.slice(cursor - start, hitFrom - start),
          className: segment.className,
        });
      }
      out.push({
        text: segment.text.slice(hitFrom - start, hitTo - start),
        className: MARK_CLASS,
      });
      cursor = hitTo;
    }
    if (cursor < end)
      out.push({
        text: segment.text.slice(cursor - start),
        className: segment.className,
      });
  }
  return out;
}

function formatDuration(value?: number): string | null {
  if (value == null || !Number.isFinite(value) || value < 0) return null;
  const milliseconds = Math.trunc(value);
  if (milliseconds < 1) return '<1ms';
  if (milliseconds < 1_000) return `${milliseconds}ms`;
  if (milliseconds < 60_000) return `${(milliseconds / 1_000).toFixed(1)}s`;
  const minutes = Math.floor(milliseconds / 60_000);
  return `${minutes}m ${Math.floor((milliseconds % 60_000) / 1_000)}s`;
}

const META_SEPARATOR = ' · ';
// Wire statuses a transcript row carries while its turn has NOT finished (the
// engine persists the row at submit; the gateway overlay renames `running` to
// `streaming`). Mirrors `IN_FLIGHT_ROW_STATUSES` in `SessionScreen`.
const IN_FLIGHT_STATUSES = new Set(['running', 'streaming', 'queued', 'pending']);
/** The client-only status of a turn that does not run and whose end is not read yet. */
const UNKNOWN_END = 'unknown';

function modelPair(value?: { provider?: string | null; model?: string | null } | null): string | null {
  const provider = value?.provider?.replace(/^:/, '').trim();
  const model = value?.model?.trim().replaceAll('/', '-');
  if (provider && model) return `${provider}/${model}`;
  return model || provider || null;
}

function turnRouting(turn: HeldTurn) {
  return {
    selected: turn.llm_selected,
    actual: turn.llm_actual,
    fallback: turn.is_llm_fallback ?? false,
    trace: turn.llm_routing_trace ?? [],
  };
}

function footerLines(meta: string, note: string | null) {
  const [route, ...stats] = meta.split(/\s+·\s+/).map(part => part.trim());
  const model = route.slice(route.lastIndexOf('/') + 1);
  const tokens = stats.find(part => part.includes('→'))?.split(' ↺')[0];
  const cost = stats.find(part => /^~?\$/.test(part));
  const duration = stats.find(part => /^(<1ms|\d+(\.\d+)?(ms|s)|\d+m \d+s)$/.test(part));
  const line = (...parts: (string | null | undefined)[]) => parts.filter(Boolean).join(', ');
  return [...new Set([
    line(route, ...stats, note),
    line(route, ...stats),
    line(route, tokens, cost, duration),
    line(route, cost, duration),
    line(model, cost, duration),
    line(model, cost),
    model,
    line(cost, duration),
    cost || duration || '',
    '',
  ])];
}

// Messages with the same actions share the space left in a transcript column.
// Observe only one mounted row, handing off when it leaves the virtual window.
type FooterBudget = { full: number; compact: number };
type FooterGroup = {
  rows: Map<HTMLElement, (budget: FooterBudget) => void>;
  budget?: FooterBudget;
  observer?: ResizeObserver;
};
const footerGroups = new WeakMap<Element, Map<number, FooterGroup>>();

function subscribeFooter(row: HTMLElement, actions: number, receive: (budget: FooterBudget) => void) {
  const column = row.closest('.transcript-column') ?? row;
  let groups = footerGroups.get(column);
  if (!groups) {
    groups = new Map();
    footerGroups.set(column, groups);
  }
  const group: FooterGroup = groups.get(actions) ?? { rows: new Map() };
  groups.set(actions, group);
  group.rows.set(row, receive);

  function measure() {
    const first = group.rows.keys().next().value;
    if (!first) return;
    const width = first.clientWidth;
    const { width: unit, height: reserved } = first.firstElementChild!.getBoundingClientRect();
    if (!width || !unit) return;
    const full = Math.floor(width / unit);
    const compact = Math.floor(Math.max(0, width - reserved) / unit);
    if (group.budget?.full === full && group.budget.compact === compact) return;
    group.budget = { full, compact };
    for (const update of group.rows.values()) update(group.budget);
  }

  function observe(first: HTMLElement) {
    group.observer?.observe(first);
    group.observer?.observe(first.firstElementChild!);
  }
  if (group.rows.size === 1) {
    if (typeof ResizeObserver !== 'undefined') group.observer = new ResizeObserver(measure);
    observe(row);
    measure();
  } else if (group.budget) receive(group.budget);

  return () => {
    const first = group.rows.keys().next().value;
    group.rows.delete(row);
    if (first !== row) return;
    group.observer?.disconnect();
    const next = group.rows.keys().next().value;
    if (next) observe(next);
    else groups.delete(actions);
  };
}

const MIN_DETAILS_WIDTH = 160;

function FooterStats({ meta, note, actions }: { meta: string; note: string | null; actions: number }) {
  const [at, setAt] = useState<MenuPosition | null>(null);
  const [anchor, setAnchor] = useState<DOMRect | null>(null);
  const panel = useRef<HTMLDivElement>(null);
  const lines = useMemo(() => footerLines(meta, note), [meta, note]);
  const full = lines[0];
  const row = useRef<HTMLDivElement>(null);
  const [budget, setBudget] = useState<FooterBudget | undefined>(undefined);
  useLayoutEffect(() => subscribeFooter(row.current!, actions, setBudget), [actions]);
  const index = budget
    ? lines.findIndex((text, i) => text.length <= (i ? budget.compact : budget.full))
    : 0;
  const more = index > 0;
  // The full line fits again: close the details, so they stay closed when it stops fitting.
  if (!more && anchor) {
    setAt(null);
    setAnchor(null);
  }
  // Anchor the details to the icon even when the panel wraps on a phone.
  useLayoutEffect(() => {
    const width = panel.current?.offsetWidth;
    if (anchor && width) setAt(menuPosition(anchor, width));
  }, [anchor]);
  return (
    <div ref={row} className="relative flex min-w-0 items-center justify-end gap-(--layout-xs) whitespace-nowrap" title={full}>
      {/* Measure one character across and the details icon plus its gap vertically. */}
      <span aria-hidden="true" className="invisible absolute w-[1ch] h-[calc(var(--layout-md)+var(--layout-xs))]" />
      {lines[index] && <span className="truncate">{lines[index]}</span>}
      {more && <Button
        variant="ghost"
        size="icon"
        className={`${messageAction} dots-flush-end`}
        aria-label="Usage details"
        aria-haspopup="dialog"
        aria-expanded={!!at}
        onClick={(event) => {
          const box = event.currentTarget.getBoundingClientRect();
          setAnchor(box);
          setAt(menuPosition(box, MIN_DETAILS_WIDTH));
        }}
      >
        <MoreIcon className="rotate-90" />
      </Button>}
      {at && more && (
        <Popover open onOpenChange={(open) => { if (!open) { setAt(null); setAnchor(null); } }}>
          <PopoverContent ref={panel} size="menu" label="Usage details" at={at} className="w-max max-w-[calc(100vw-1.5rem)] px-(--layout-md) py-(--layout-sm) face-app type-trace-caption rhythm-note text-footer-muted">
            <div className="wrap-anywhere">{full}</div>
          </PopoverContent>
        </Popover>
      )}
    </div>
  );
}

function turnMetaSummary(turn: HeldTurn): string | null {
  const summary = turn.meta_summary?.trim();
  if (summary) return summary.replace(/\(cached ([^)]+)\)/, '↺ $1');

  const routing = turnRouting(turn);
  const model =
    modelPair(routing.actual) ??
    modelPair({
      provider: turn.provider,
      model: turn.model,
    });
  const usage = turnUsage(turn);
  const tokens = formatTokens(usage);
  const rate = turn.tokens_per_second;
  const speed = rate != null && Number.isFinite(rate) && rate > 0 ? `${rate.toFixed(1)} tok/s` : null;
  const price = formatCost(usage.cost);
  const duration = formatDuration(turn.duration_ms);
  const parts = [model, tokens, speed, price, duration].filter((part): part is string => Boolean(part));
  return parts.length ? parts.join(META_SEPARATOR) : null;
}

function turnFallbackNote(turn: HeldTurn): string | null {
  if (turn.meta_fallback_note?.trim()) return turn.meta_fallback_note.trim();
  const routing = turnRouting(turn);
  const fallbackTypes = new Set([
    'llm.routing/provider-fallback',
    'llm.routing/model-fallback',
    'llm.routing/format-fallback',
  ]);
  const cacheBreakingTypes = new Set([
    'llm.routing/provider-fallback',
    'llm.routing/model-fallback',
  ]);
  // The wire key is `event_type`. Accept `type` too so old persisted traces remain legible.
  const eventType = (item: Record<string, JsonValue>) => String(item.event_type ?? item.type ?? '');
  const scopeOf = (item: Record<string, JsonValue>) => String(item.scope ?? '').replace(/^:/, '');
  const retryEvents = routing.trace.filter(
    (item) => eventType(item) === 'llm.routing/provider-retry',
  );
  if (!routing.fallback && !retryEvents.length) return null;

  // A `session-pick` event records that the SESSION was repointed off a dead
  // credential, not how this turn was routed: it is reported at the end of the line,
  // never as the reason the turn moved (issue #154).
  const pickMove = routing.trace.find((item) => scopeOf(item) === 'session-pick');
  const fallbackEvent = routing.trace.find(
    (item) => fallbackTypes.has(eventType(item)) && scopeOf(item) !== 'session-pick',
  );
  // A changed provider or model means the peer never saw the cache the previous route
  // built, so every following request re-sends the whole context.
  const cacheLost = routing.trace.some((item) => cacheBreakingTypes.has(eventType(item)));
  // A trace value is JSON: an unnamed half of the pair arrives as `null`, which reads
  // as "not named" to `modelPair` only once it is undefined.
  const nameOf = (value: JsonValue | undefined) =>
    typeof value === 'string' && value.trim() ? value : undefined;
  const movedTo = pickMove
    ? modelPair({
        provider: nameOf(pickMove.to_provider),
        model: nameOf(pickMove.to_model),
      })
    : null;
  const event = fallbackEvent ?? retryEvents.at(-1);
  const retries = retryEvents.length;
  const from = modelPair(routing.selected) ?? 'previous model';
  const status = event?.status;
  const reason = event?.reason;
  const error = event?.error;
  const why =
    status != null
      ? String(status)
      : reason != null
        ? String(reason).replace(/^:/, '')
        : error != null
          ? typeof error === 'string'
            ? error
            : jsonText(error)
          : null;
  const tail = [
    why,
    retries > 0 ? `retried ${retries}×` : null,
    cacheLost ? 'prompt cache lost' : null,
    movedTo ? `session now on ${movedTo}` : null,
  ].filter((part): part is string => Boolean(part));
  return `↳ from ${from}${tail.length ? ` — ${tail.join(', ')}` : ''}`;
}

function assistantUsage(turn: HeldTurn): boolean {
  const usage = turnUsage(turn);
  return usage.input > 0 || usage.output > 0 || usage.cost > 0;
}

function commandTurn(turn: HeldTurn): boolean {
  const request = (turn.request ?? '').trimStart();
  if (turn.request_kind === 'council') return false;
  return request.startsWith('/') || request.startsWith('!');
}

// A fenced block must not be closable by the content it wraps: file text, tool
// stdout, and pretty-printed JSON can all carry ``` runs of their own, and a
// fixed triple-backtick wrapper then closes EARLY — the rest of the payload
// renders as prose (headings, blockquotes) instead of code. CommonMark allows
// longer fences; pick the shortest safe one. Mirrors `strutil/fenced`.
function fenced(body: string, lang = ''): string {
  const longest = (body.match(/`+/g) ?? []).reduce((max, run) => Math.max(max, run.length), 0);
  const delimiter = '`'.repeat(Math.max(3, longest + 1));
  return `${delimiter}${lang}\n${body}\n${delimiter}`;
}

/**
 * A closed block without a start never ran: its step ended first. A duration or an operation
 * proves work, because older stored blocks have no start.
 */
function neverRan(block: HeldBlock): boolean {
  return isStopped(block) && block.started_at === undefined && block.duration_ms === undefined &&
    !hasOperations(block.activity);
}

/** Cancelled, or interrupted by a gateway stop. */
function isStopped({ status }: HeldBlock): boolean {
  return status === 'cancelled' || status === 'interrupted';
}

const statusWord = (status: string) => status.charAt(0).toUpperCase() + status.slice(1);

function resultBody(block: HeldBlock): string {
  if (isStopped(block)) return '';
  if (block.error != null) return block.error;

  const stdout = block.stdout?.trimEnd();
  if (!stdout) return '';
  const rendered = ['````vis-image', '````vis-doc', '````vis-table'].some((marker) =>
    stdout.includes(marker),
  )
    ? stdout
    : fenced(stdout);
  return markAnsiHighlights(rendered);
}

// Slash blocks are persisted so history and resume retain the command, but their
// answer band owns the visible output. A `!cmd` turn is different: its visible
// block owns the one canonical stdout body.
const HIDDEN_BLOCK_TAGS = new Set(['user-slash']);

/** A block the trace paints nothing for: explicit engine chrome or a slash command. */
function hiddenBlock(block: HeldBlock): boolean {
  return Boolean(block.silent) || HIDDEN_BLOCK_TAGS.has(String(block.tag ?? ''));
}

// Every visible block is its own card; stdout belongs to that block and is never fanned out.
function toolCards(block: HeldBlock): HeldBlock[] {
  return hiddenBlock(block) ? [] : [block];
}

const INLINE_MARK = /[*_`~[]/;

/**
 * ONE LINE A HUMAN WROTE, WITH ITS MARKS — `code`, **bold**, _italic_, ~~struck~~.
 *
 * It renders no element of its own, so the row that carries it keeps its layout,
 * its size and its colour and a mark only changes the WORDS. Block markdown has
 * no inline meaning — a heading, a fence, a list or a table would fight the row
 * it sits in — so the element list is CLOSED and anything else is unwrapped to
 * its text. Links are inert unless the caller explicitly enables summary links;
 * that mode admits only HTTP(S) targets, never media or block elements.
 *
 * A string carrying no mark never reaches the parser at all — the same fast path
 * the terminal takes (`live_view/markdown-mark`), which is what makes this
 * affordable once per table cell.
 */
export const InlineMarkdown = memo(function InlineMarkdown({
  children,
  links = false,
}: {
  children: string;
  links?: boolean;
}) {
  if (!links && !INLINE_MARK.test(children)) return <>{children}</>;
  return (links ? INLINE_LINK_MARKDOWN : INLINE_MARKDOWN)(children, {
    p: ({ children: content }) => <>{content}</>,
    strong: ({ children: content }) => <strong className="emphasis-strong">{content}</strong>,
    em: ({ children: content }) => <em>{content}</em>,
    del: ({ children: content }) => <del>{content}</del>,
    // The code span inherits the line's font size.
    code: ({ children: code }) => <code className={INLINE_CODE_CLASS}>{code}</code>,
    a: ({ children: label, href }) =>
      href && /^https?:\/\//i.test(href) ? (
        <a
          href={href}
          className="emphasis-label text-inherit underline underline-offset-3 hover:text-code-result"
          target="_blank"
          rel="noopener noreferrer"
          onClick={(event) => event.stopPropagation()}
        >
          {label}
        </a>
      ) : (
        <>{label}</>
      ),
  });
});

function ToolSummary({ children, className }: { children: string; className: string }) {
  return (
    <span className={`min-w-0 flex-1 truncate type-trace-badge emphasis-label ${className}`} title={children}>
      <InlineMarkdown>{children}</InlineMarkdown>
    </span>
  );
}

/**
 * THE HEADER BAND OF A TRANSCRIPT CARD, and there is exactly one of it.
 *
 * A tool result with no body, a tool result that opens, and a program's own header
 * are the same row read three times in one column: a name, a state, a duration and
 * — where there is something to take — the `Copy` chip. So the band owns the height
 * (`min-h-8`, the app's compact step) and the side inset, and it CENTRES what it
 * carries: a 24px `CopyChip` gets 4px of air above and below without the row spelling
 * padding, and a 32px `Disclosure` fills the band instead of adding its own height to
 * it. That padding is exactly what left one program header 41px tall beside a 33px
 * one, while a chip in a third header stood rule-to-rule with no air at all.
 */
const CARD_BAND = 'flex min-h-8 items-center gap-(--layout-compact)';

function toolResult(block: HeldBlock) {
  const stopped = isStopped(block);
  const failed = block.status === 'failed';
  // Work without an end has no outcome to show.
  const running = block.status === 'running' || block.status === 'unknown';
  const stateLabel = stopped ? statusWord(neverRan(block) ? 'not run' : block.status) : '';
  const body = resultBody(block);
  const duration = formatDuration(block.duration_ms);
  const stateClass = stopped
    ? 'text-dialog-hint'
    : running
      ? 'text-code-result'
      : 'text-accent-ink';
  return { failed, running, body, duration, stateLabel, stateClass };
}

const ToolCard = memo(function ToolCard({
  block,
  isCopyable = true,
  searchPart,
}: {
  searchPart?: string;
  block: HeldBlock;
  isCopyable?: boolean;
}) {
  const { failed, running, body, duration, stateLabel, stateClass } = toolResult(block);
  // A COLLAPSED result body is not in the DOM at all. Measured on device on a
  // real transcript: those bodies were 52k of the screen's 72k elements, and
  // WebKit computes style for them even though a closed <details> paints
  // nothing — 307ms of style recalc and 653ms to first paint when the session
  // opens, against 100ms/145ms once they are unmounted. `content-visibility`
  // cannot help here: it defers layout and paint, never style. The flag is
  // one-way, so re-collapsing keeps the parsed body for the next open, and
  // "Copy result" copies `body` (the string), never the DOM.
  const [wasOpened, setWasOpened] = useState(false);
  const [resultOpen, setResultOpen] = useState(false);
  useHoldChunk(resultOpen);
  if (failed)
    return (
      <div
        data-search-parts={searchPart}
        data-code-result
        className="min-w-0 bg-result px-(--layout-md) pb-(--layout-xs) type-trace-caption text-code-error-result"
      >
        <div className="flex min-h-7 items-center gap-(--layout-gap) mouse:min-h-6">
          <CollapsibleTrigger
            open={resultOpen}
            variant="execution"
            inlineChevron
            className="min-w-0"
            aria-label={resultOpen ? 'Collapse error details' : 'Expand error details'}
            data-search-toggle
            onClick={() => setResultOpen((open) => !open)}
          >
            <Text variant="band-label" ink="error">Failed</Text>
          </CollapsibleTrigger>
          {duration && (
            <span className="ml-auto face-app type-trace-detail text-code-duration">{duration}</span>
          )}
          {resultOpen && isCopyable && (
            <CopyButton value={body} label="Copy result" size="sm" variant="edge" />
          )}
        </div>
        <CollapsibleContent isInstant open={resultOpen}>{() => <pre className="m-0 whitespace-pre-wrap break-words face-app">{body}</pre>}</CollapsibleContent>
      </div>
    );
  const headline = (
    <div className="flex min-w-0 flex-1 items-baseline gap-(--layout-compact)">
      {stateLabel ? (
        <ToolSummary className={stateClass}>{stateLabel}</ToolSummary>
      ) : (
        !running && <Text variant="band-label" className="min-w-0 flex-1">RESULT</Text>
      )}
      {duration && (
        <span className="ml-auto shrink-0 face-app type-compact-control figures-table text-code-duration">
          {duration}
        </span>
      )}
    </div>
  );

  if (!body) {
    return (
      <div
        className={`${CARD_BAND} ${isCopyable ? 'px-(--layout-sm)' : 'pl-(--layout-fixed-33) sm:pl-(--layout-fixed-35) pr-0'} bg-result`}
      >
        {headline}
      </div>
    );
  }

  return (
    <details
      data-search-parts={searchPart}
      className="group min-w-0 bg-result"
      onToggle={(event) => {
        if (event.currentTarget.open) setWasOpened(true);
      }}
    >
      <summary
        className={`${CARD_BAND} ${isCopyable ? 'px-(--layout-sm)' : 'pl-(--layout-fixed-15) sm:pl-(--layout-fixed-17) pr-0'} list-none cursor-pointer select-none text-code-result mouse:hover:text-accent-ink [&::-webkit-details-marker]:hidden`}
      >
        <ChevronIcon
          className="size-(--vis-icon-mark) shrink-0 group-open:rotate-90 text-accent-ink"
        />
        {headline}
        {isCopyable && <CopyButton value={body} label="Copy result" className="shrink-0" />}
      </summary>
      {/* Tool payloads retain the compact code/diff scale, below message prose. */}
      {wasOpened && (
        <div
          className="min-w-0 overflow-hidden border-t border-edge bg-result px-(--layout-control) py-(--layout-compact) type-trace-caption text-code-result"
        >
          <Markdown compact nested>
            {body}
          </Markdown>
        </div>
      )}
    </details>
  );
});

function isFailure(block: HeldBlock) {
  return block.status === 'failed';
}

function FailureMessages({ failures }: { failures: HeldBlock[] }) {
  return (
    <div className="min-w-0 divide-y divide-edge border-l border-err-ink/50 px-(--layout-sm) type-trace-caption text-code-error-result">
      {failures.map((block) => (
        <pre key={block.id} className="m-0 grid min-h-6 items-center py-(--layout-hairline) face-app whitespace-pre-wrap mouse:min-h-5 [overflow-wrap:anywhere]">
          {resultBody(block) || 'Execution failed'}
        </pre>
      ))}
    </div>
  );
}

function blockCode(block: HeldBlock): string {
  // The canonical formatted surface, falling back to the source. A block is the
  // program the model wrote; there is no second dialect.
  return (block.display_code ?? block.code ?? '').trim();
}

// Source is eligible for display unless the block belongs to hidden engine chrome
// or a slash command. The device preference controls the runtime code details.
function showBlockCode(block: HeldBlock, code: string): boolean {
  return Boolean(code) && !hiddenBlock(block);
}

const OUTPUT_PREVIEW_CHARS = 2048;
const OUTPUT_PREVIEW_LINES = 5;

// Bound the scan even when a tool prints a whole document on one line.
function outputPreview(text: string) {
  const head = text.slice(0, OUTPUT_PREVIEW_CHARS);
  let start = 0;
  for (let line = 0; line < OUTPUT_PREVIEW_LINES; line++) {
    const end = head.indexOf('\n', start);
    if (end < 0) break;
    if (line === OUTPUT_PREVIEW_LINES - 1) return head.slice(0, end);
    start = end + 1;
  }
  return head.endsWith('\r') || /[\uD800-\uDBFF]$/.test(head) ? head.slice(0, -1) : head;
}

// Rotating each SVG path invalidates layout on every frame when a run opens.
const traceChevron = '[&>.lucide-chevron-right>path]:transition-none';

function BlockCode({ value, language, stop }: {
  value: string;
  language: string;
  /** How the block stopped, when it did. */
  stop?: string;
}) {
  return (
    <section className="relative isolate min-w-0 px-(--layout-sm) [&_pre]:rhythm-trace" data-execution-code>
      <div data-code-body>
        <SyntaxCodeBlock value={value} language={language} compact bare frameless />
      </div>
      {stop && <Text variant="tally">({stop})</Text>}
    </section>
  );
}

const ExecutionResult = memo(function ExecutionResult({ block }: { block: HeldBlock }) {
  const code = blockCode(block);
  const stdout = block.stdout?.trimEnd() ?? '';
  const preview = outputPreview(stdout);
  const bodyRef = useRef<HTMLSpanElement>(null);
  const clipped = preview.length < stdout.length;
  const [wrapped, setWrapped] = useState(false);
  const [requested, setRequested] = useState(false);
  const expandable = clipped || wrapped;
  const full = expandable && requested;
  useHoldChunk(full);

  // The inner span keeps its natural height even when the preview stops at five rows.
  useLayoutEffect(() => {
    const body = bodyRef.current;
    if (!body || clipped) return;
    const stop = observeBox(body, () => {
      if (isPaintSkipped(body)) return;
      const line = Number.parseFloat(getComputedStyle(body).lineHeight) || 14;
      const over = body.offsetHeight > Math.round(line * OUTPUT_PREVIEW_LINES);
      return () => setWrapped(over);
    });
    scheduleBoxes([body]);
    return stop;
  }, [clipped, preview]);

  if (!code && !stdout) return null;
  const toggle = expandable && (
    <Button variant="plain" nativeClick
      className="mx-(--layout-sm) min-h-6 whitespace-nowrap type-trace-caption rhythm-tab text-accent-ink hover:underline"
      aria-expanded={full}
      data-disclosure-toggle
      data-search-toggle
      onClick={() => setRequested(!full)}
    >
      {full ? 'Show less' : 'Show more'}
    </Button>
  );
  return (
    <section className="min-w-0 border-l border-edge-strong" data-execution-result>
      {code && <BlockCode value={code} language={formCodeLanguage(block)} 
        stop={neverRan(block) ? 'not run' : isStopped(block) ? block.status : undefined} />}
      {stdout && (
        <pre
          data-code-result
          className={`mx-(--layout-sm) my-(--layout-xs) overflow-clip whitespace-pre-wrap face-app type-trace-caption rhythm-tab text-code-result [overflow-wrap:anywhere] ${full ? '' : 'max-h-[5lh]'}`}
        >
          <span ref={bodyRef} className="block">{full ? stdout : preview}</span>
        </pre>
      )}
      {toggle}
    </section>
  );
});

const CardGrid = memo(function CardGrid({
  cards,
  rises = false,
  bare = false,
  isCopyable = true,
}: {
  cards: HeldBlock[];
  rises?: boolean;
  bare?: boolean;
  isCopyable?: boolean;
}) {
  // A running block has no outcome to show yet: its card would be an empty frame.
  const shown = cards.filter((card) => !toolResult(card).running);
  if (!shown.length) return null;

  // ONE framed stack per RUN of op-cards, whatever produced them: a Python block
  // that printed several operation receipts, or a run of consecutive execution-only
  // steps (see `StepTrace`). A frame per call is what read as "some cards are
  // joined, some are not" - one run of work, one frame.
  return (
    <div
      className={`grid grid-cols-[minmax(0,1fr)] gap-(--layout-pixel)${bare ? '' : ' overflow-hidden border border-edge-strong bg-edge'}${rises ? ` ${transcriptRiseClass}` : ''}`}
      aria-label={`${shown.length} ${shown.length === 1 ? 'result' : 'results'}`}
    >
      {shown.map((card) => (
        <ToolCard
          key={card.id}
          block={card}
          isCopyable={isCopyable}
        />
      ))}
    </div>
  );
});

/**
 * A closed block runs nothing. Activity rows that its stored snapshot left open take the
 * outcome of the block: failed after a failure, else cancelled.
 */
function blockActivity({ activity, status }: HeldBlock): ActivityProjection | undefined {
  if (!activity || status === 'running') return activity;
  return settleActivity(activity, status === 'failed' ? 'failed' : 'cancelled');
}

function hasOperations(activity?: ActivityProjection) {
  return Boolean(activity && (activity.rows.length || activity.history?.total ||
    Object.values(activity.counts).some((count) => count > 0)));
}

/** A running block that has named no operation. */
function isUnnamedRun(block: HeldBlock): boolean {
  return block.status === 'running' && !hasOperations(block.activity);
}

/** The status of the blocks of one execution group: running, then failed, then stopped. `not run` when none ran. */
function groupStatus(blocks: HeldBlock[]): HeldBlock['status'] | 'not run' {
  const first = blocks.find((block) => block.status === 'running')
    ?? blocks.find((block) => block.status === 'failed')
    ?? blocks.find((block) => isStopped(block) && !neverRan(block));
  if (first) return first.status;
  return blocks.length > 0 && blocks.every(neverRan) ? 'not run' : 'done';
}

/** The live views and recorded runs that these blocks started. */
function blockRuns(
  blocks: HeldBlock[],
  liveViews: LiveViewModel[],
  attachments: IterationAttachment[],
): { views: LiveViewModel[]; runs: IterationAttachment[] } {
  const owns = (owner?: LiveViewOwner) =>
    blocks.some((source) => liveOwnerMatches(owner, source.activity));
  return {
    views: liveViews.filter((view) => owns(view.owner)),
    runs: collapseAttachmentVersions(
      attachments.filter(
        (attachment) =>
          attachmentIsLive(attachment) && attachment.iteration_id && owns(attachment.owner),
      ),
    ).map((thread) => thread[0]),
  };
}

/** The live views and recorded runs of an execution, each run in its own section. */
function OwnedRuns({
  views,
  runs,
  client,
  sid,
}: {
  views: LiveViewModel[];
  runs: IterationAttachment[];
  client: GatewayClient;
  sid: string;
}) {
  return (
    <>
      <LiveView views={views} client={client} sid={sid} />
      {runs.map((attachment) => (
        <section
          key={`run-${attachment.iteration_id ?? 'iter'}-${attachment.index}`}
          data-execution-run
        >
          <LiveRunRow client={client} sid={sid} attachment={attachment} embedded />
        </section>
      ))}
    </>
  );
}

const BlockTrace = memo(function BlockTrace({
  blocks,
  live = false,
  rises = false,
  liveViews,
  attachments,
  client,
  sid,
  panel,
}: {
  blocks: HeldBlock[];
  live?: boolean;
  panel: DigestPanel;
  /** Rise into place. Only a call streamed while the reader watches rises. */
  rises?: boolean;
  liveViews: LiveViewModel[];
  attachments: IterationAttachment[];
  client?: GatewayClient;
  sid?: string;
}) {
  const state = groupStatus(blocks);
  const running = state === 'running';
  const detectedActivity = blocks.some((block) => hasOperations(block.activity));
  const { views: ownedViews, runs: ownedAttachments } = blockRuns(blocks, liveViews, attachments);
  // The digest already names the block. Only real operations get labels here.
  const pending = live && blocks.some(isUnnamedRun);
  const hasActivity = [detectedActivity, pending, ownedViews.length, ownedAttachments.length].some(Boolean);
  return (
    <div className={rises ? `min-w-0 ${transcriptRiseClass}` : 'min-w-0'}>
      {panel === 'results' && (
        <div className="grid min-w-0 gap-(--layout-compact)">
          {blocks.map((block) => <ExecutionResult key={block.id} block={block} />)}
        </div>
      )}
      <div
        hidden={panel !== 'activity' && panel !== 'single'}
        className="relative min-w-0"
        data-execution-group={hasActivity || undefined}
      >
        <div
          data-execution-activity={hasActivity || undefined}
          role={running ? 'status' : 'group'}
          aria-live={running ? 'polite' : undefined}
          aria-label="Execution trace"
        >
          {!running && state !== 'done' && <span className="sr-only">{statusWord(state)}</span>}
          {detectedActivity && (
            <ActivityPanel
              activity={blocks.flatMap((block) => blockActivity(block) ?? [])}
              counted
              inline
            />
          )}
          {pending && (
            <span aria-label="Running" className="flex min-h-6 items-center justify-end">
              <LoadingIcon className="size-(--vis-icon-row)" />
            </span>
          )}
        </div>
        {client && sid && (
          <OwnedRuns views={ownedViews} runs={ownedAttachments} client={client} sid={sid} />
        )}
      </div>
    </div>
  );
});

const ENCRYPTED_REASONING_PLACEHOLDER =
  '[provider returned encrypted reasoning; plaintext reasoning is unavailable]';

/** The same reasoning text rules as the terminal client. */
function normalizeReasoning(value: string): string {
  return value
    .replace(/[ \t\r\f\v]+\r?\n/g, '\n')
    .replace(/(?:\r?\n){2,}/g, '\n')
    .replace(/([.!?…]["')\]]?)\r?\n(?=\S)/g, '$1\n\n')
    .trim();
}

/** Reasoning a reader can see: trimmed, and never the encrypted placeholder. */
function shownReasoning(value: string | null | undefined): string {
  const text = value?.trim() ?? '';
  return text === ENCRYPTED_REASONING_PLACEHOLDER ? '' : text;
}

const REASONING_PREVIEW_LINES = 3;
// The terminal client uses the same limit (3).
// A disclosure that buys back one or two clipped rows is pure friction — you
// uncollapse just to read one more line — so a barely-overflowing trace renders
// inline, in full, with no toggle at all. Same rule as the TUI band and the
// transcript export; keep the three in step.
const REASONING_COLLAPSE_MIN_HIDDEN = 3;

/** The last skip state that the engine reported for each box. */
const skipStates = new WeakMap<Element, boolean>();
let skipStatesWatched = false;

function watchSkipStates() {
  if (skipStatesWatched || typeof document === 'undefined') return;
  skipStatesWatched = true;
  // The event does not bubble. A capture listener on the document still gets it.
  document.addEventListener(
    'contentvisibilityautostatechange',
    (event) => {
      if (event.target instanceof Element)
        skipStates.set(event.target, (event as Event & { skipped: boolean }).skipped);
    },
    true,
  );
}

/**
 * True while the engine is SKIPPING this subtree for `content-visibility:auto`.
 *
 * Nothing inside a skipped box is laid out, so every metric it reports is the
 * placeholder that was written for it — believing one is how a measurement
 * decays back into a guess.
 */
function isPaintSkipped(box: Element): boolean {
  // The engine reports a change only, and not again when the same box is armed again. So
  // the last report stays, and it is true only while the box is armed.
  const armed = box instanceof HTMLElement && box.style.contentVisibility === 'auto';
  const known = armed ? skipStates.get(box) : undefined;
  if (known === true) return true;
  if (typeof box.checkVisibility === 'function' && !box.checkVisibility({ contentVisibilityAuto: true }))
    return true;
  if (known === false || !armed) return false;
  // The box that holds `content-visibility:auto` stays visible itself; only its contents
  // are skipped. Chromium answers so. This read lays out a skipped subtree, so the
  // engine's own event answers first.
  const inner = box.firstElementChild;
  return (
    inner !== null &&
    typeof inner.checkVisibility === 'function' &&
    inner.checkVisibility() &&
    !inner.checkVisibility({ contentVisibilityAuto: true })
  );
}

const ThinkingBand = memo(function ThinkingBand({
  children,
  railed = false,
  live = false,
  searchPart,
}: {
  searchPart?: string;
  children: string;
  /** The reasoning can still grow. */
  live?: boolean;
  /** Align this band with the code and Activity surfaces inside a trace. */
  railed?: boolean;
}) {
  const normalized = normalizeReasoning(children);
  const bodyRef = useRef<HTMLDivElement>(null);
  useLiveText(bodyRef, { live });
  const [isExpandRequested, setExpandRequested] = useState(false);
  useHoldChunk(isExpandRequested);
  const [hiddenRows, setHiddenRows] = useState(0);

  useLayoutEffect(() => {
    const body = bodyRef.current;
    if (!body) return;

    const measure = () => {
      // A band inside a turn WebKit is skipping has no laid-out content:
      // `scrollHeight` reads 0, and the disclosure would retire itself — on
      // rotation, for every collapsed band in the transcript at once. A skipped
      // band is measured when it is rendered again, never before.
      if (isPaintSkipped(body)) return;
      const lineHeight = Number.parseFloat(window.getComputedStyle(body).lineHeight) || 20;
      const previewHeight = lineHeight * REASONING_PREVIEW_LINES;
      const hiddenHeight = Math.max(0, body.scrollHeight - previewHeight);
      const nextHiddenRows = Math.ceil(hiddenHeight / lineHeight);
      setHiddenRows(nextHiddenRows >= REASONING_COLLAPSE_MIN_HIDDEN ? nextHiddenRows : 0);
    };

    measure();
    return observeBox(body, measure);
  }, [normalized]);

  // Collapsing is derived, not stored: a block with nothing hidden is never expanded.
  const expanded = isExpandRequested && hiddenRows > 0;
  if (!normalized || normalized === ENCRYPTED_REASONING_PLACEHOLDER) return null;
  const collapsible = hiddenRows >= REASONING_COLLAPSE_MIN_HIDDEN;

  return (
    // A step's reasoning and code share one edge with no margin between them.
    // Standalone bands retain their spacing among other message blocks.
    // The trace is a quiet aside: it keeps the ui type step on every surface
    // instead of matching the answer body on larger screens, where quiet ink
    // would read as loud type.
    <section
      data-search-side="thinking"
      data-search-parts={searchPart}
      className={`min-w-0 border-l border-edge-strong px-(--layout-md) py-(--layout-hairline) type-thinking text-dialog-hint ${railed ? 'relative z-0' : 'my-(--layout-sm) first:mt-0'}`}
    >
      {/* The `+N more` tally rides AFTER the chevron, never inside the label span: at its
          own smaller step it stretched that span's line box, and the centred row then set
          the word THINKING half a pixel lower whenever the count was there — the label
          stepped under the cursor that clicked it. Same order as CODE and RESULT. */}
      {collapsible ? (
        <CollapsibleTrigger
          open={expanded}
          variant="thinking"
          inlineChevron
          className="min-h-6 mouse:min-h-5"
          tally={!expanded ? <Text variant="tally"> +{hiddenRows} more</Text> : undefined}
          data-search-toggle
          onClick={() => setExpandRequested((value) => !value)}
        >
          <span className="min-w-0 truncate">THINKING</span>
        </CollapsibleTrigger>
      ) : (
        <div className={`flex min-h-6 items-center mouse:min-h-5 ${THINKING_LABEL}`}>THINKING</div>
      )}
      {/* Sentences that normalization makes into paragraphs keep a 4px gap, not a blank line;
          consecutive authored lines in a paragraph keep zero gap. The collapsed
          peek clamps at REASONING_PREVIEW_LINES 16px line boxes. */}
      <div
        ref={bodyRef}
        data-search-peek={collapsible && !expanded ? '' : undefined}
        className={`${collapsible && !expanded ? 'max-h-[3rem] overflow-hidden' : ''} min-w-0 slant-aside [&>div>p]:my-(--layout-xs)`}
      >
        <Markdown compact hardBreaks justifyHardBreaks>
          {normalized}
        </Markdown>
      </div>
    </section>
  );
});

// ONE artifact a tool call produced (an `attach`ed image or file). The gateway
// ships descriptors only, never bytes, so the picture is pulled from the
// attachment endpoint near the viewport — with the auth headers an
// `<img src>` cannot carry, hence the object URL. This is the app's twin of the
// TUI's inline image: the SAME produced artifact, painted where it was made.
type AttachmentTileProps = {
  client: GatewayClient;
  sid: string;
  attachment: IterationAttachment;
  // A lone artifact is a PLATE with its own caption; from the second one the
  // rail is a carousel and this is one tile in it (`mediaGroupLayout`).
  layout: MediaLayout;
  // Where this picture sits in the rail's gallery, so the viewer it opens can
  // step to the ones beside it.
  galleryAt?: number;
  // The subtitle file of a recording, from the same step. Its cues become the
  // player's timed lines when the gateway gave the recording none of its own.
  captions?: IterationAttachment;
};

function useAttachmentMedia({ client, sid, attachment, captions }: AttachmentTileProps) {
  const [url, setUrl] = useState<string | null>(null);
  const placeholderRef = useRef<HTMLDivElement>(null);
  const [isSeen, setIsSeen] = useState(() => typeof IntersectionObserver === 'undefined');
  // The viewer steps through the whole gallery, also the pictures not scrolled to yet.
  const isGalleryOpened = useContext(GalleryOpenedContext);
  const visible = isSeen || isGalleryOpened;
  // Bumped when the browser refuses the URL we handed it — the client's object
  // URL cache is bounded, so a picture parked off-screen long enough can have
  // been revoked under it. Re-asking repopulates the cache; it is not a retry
  // loop, because a genuinely broken artifact gives up after the second try.
  const [attempt, setAttempt] = useState(0);
  const [failed, setFailed] = useState(false);
  const iterationId = attachment.iteration_id ?? '';
  const index = attachment.index ?? 0;
  const isVideo = attachmentIsVideo(attachment);
  const isAudio = attachmentIsAudio(attachment);
  const isPlayable = isVideo || isAudio || attachmentIsImage(attachment);
  useEffect(() => {
    const node = placeholderRef.current;
    if (visible || !node || typeof IntersectionObserver === 'undefined') return;
    const observer = new IntersectionObserver((entries) => {
      if (entries.some((entry) => entry.isIntersecting)) {
        setIsSeen(true);
        observer.disconnect();
      }
    }, { rootMargin: '200px' });
    observer.observe(node);
    return () => observer.disconnect();
  }, [visible]);

  useEffect(() => {
    if (!visible || !isPlayable || !iterationId || !sid) return;
    let alive = true;
    // Hold this artifact's object URL for as long as the tile is mounted. The
    // client's cache is bounded and REVOKES what it evicts, and re-entering a
    // session re-mounts every tile in one tick — without the hold the newest
    // fetches revoke the pictures still decoding beside them and the transcript
    // comes back as `✗ name` placeholders. Released on unmount, so the bound
    // still applies to everything off screen.
    const release = client.retainAttachment(sid, iterationId, index);
    client
      .attachmentUrl(sid, iterationId, index, isAudio || isVideo)
      .then((next) => {
        if (alive) setUrl(next);
      })
      .catch(() => {
        if (alive) setFailed(true);
      });
    return () => {
      alive = false;
      release();
    };
  }, [client, sid, iterationId, index, isAudio, isVideo, isPlayable, attempt, visible]);

  const wavPeaks = useRecordingPeaks(client, sid, attachment, url);
  const { hasOwnLines, captionLines } = useAttachmentCaptions(client, sid, attachment, captions, visible);
  return {
    url, setUrl, placeholderRef, attempt, setAttempt, failed, setFailed, iterationId, index,
    isAudio, isVideo, isPlayable, wavPeaks, hasOwnLines, captionLines,
  };
}

function useRecordingPeaks(client: GatewayClient, sid: string, attachment: IterationAttachment, url: string | null) {
  const iterationId = attachment.iteration_id ?? '';
  const index = attachment.index ?? 0;
  const isAudio = attachmentIsAudio(attachment);
  const [wavPeaks, setWavPeaks] = useState<number[]>([]);
  const measureWave = isAudio && !attachment.peaks?.length && (
    artifactMedia(attachment) === 'WAV' || /^audio\/(?:x-|vnd\.)?wave?(?:;|$)/i.test(attachment.media_type ?? '')
  );
  useEffect(() => {
    if (!url || !measureWave) return;
    // The retained URL and blob share one cache entry. Playback does not wait for the bars.
    let alive = true;
    client.attachmentBlob(sid, iterationId, index)
      .then((blob) => blob.arrayBuffer())
      .then((bytes) => {
        if (alive) setWavPeaks(wavePeaks(bytes, 240).map((peak) => peak * 100));
      })
      .catch(() => {
        // A missing preview must not hide a playable recording.
      });
    return () => { alive = false; };
  }, [client, sid, iterationId, index, url, measureWave]);

  return wavPeaks;
}

function useAttachmentCaptions(
  client: GatewayClient, sid: string, attachment: IterationAttachment,
  captions: IterationAttachment | undefined, visible: boolean,
) {
  const [captionLines, setCaptionLines] = useState<TranscriptionSegment[] | null>(null);
  const captionsIteration = captions?.iteration_id ?? '';
  const captionsIndex = captions?.index ?? 0;
  const hasOwnLines = (attachment.transcription_segments ?? []).length > 0;
  useEffect(() => {
    if (!visible || !captionsIteration || !sid || hasOwnLines) return;
    let alive = true;
    client
      .attachmentBlob(sid, captionsIteration, captionsIndex)
      .then((blob) => blob.text())
      .then((text) => {
        if (alive) setCaptionLines(subtitleSegments(parseSubtitles(text)));
      })
      .catch(() => {
        // Without readable subtitles the recording keeps its own transcription.
      });
    return () => {
      alive = false;
    };
  }, [client, sid, captionsIteration, captionsIndex, hasOwnLines, visible]);

  return { hasOwnLines, captionLines };
}

type MediaTileProps = AttachmentTileProps & { media: ReturnType<typeof useAttachmentMedia>; name: string };

function RecordingTile({ client, sid, attachment, name, media }: MediaTileProps) {
  const { hasOwnLines, captionLines, failed, iterationId, index, url, placeholderRef, wavPeaks, setFailed } = media;
  return (
    <MediaRecording
      name={name}
      meta={mediaMeta(attachment)}
      transcription={attachment.transcription}
      transcriptionSegments={hasOwnLines ? attachment.transcription_segments : (captionLines ?? undefined)}
      transcriptionStatus={attachment.transcription_status}
      action={
        failed ? null : (
          <MediaShareButton
            name={name}
            mediaType={attachment.media_type}
            noun="Recording"
            load={() => client.attachmentBlob(sid, iterationId, index)}
          />
        )
      }
    >
      {failed ? (
        <span className="flex min-w-0 items-center gap-(--layout-compact) face-app type-trace-badge text-footer-muted">
          <AlertIcon className="size-(--vis-icon-mark)" />
          <span className="min-w-0 truncate">{name}</span>
        </span>
      ) : !url ? (
        <div ref={placeholderRef} className="h-11 w-full animate-pulse motion-reduce:animate-none bg-thinking-surface" aria-hidden="true" />
      ) : (
        <RecordingPlayer
          src={url}
          durationMs={attachment.duration_ms}
          peaks={attachment.peaks?.length ? attachment.peaks : wavPeaks}
          onError={() => setFailed(true)}
        />
      )}
    </MediaRecording>
  );
}

// ONE reserved box for the whole life of the slot — see `lib/media-frame`. A
// failure that arrives after the bytes were requested says so INSIDE the box
// it already holds: collapsing to a text line here would shove the reader
// just as hard as growing did. The box belongs to `MediaPlate`/`MediaTile`,
// which is why nothing below can change it.
function PictureContent({ name, media, layout, galleryAt, onSize }: MediaTileProps & { onSize: (size: PictureSize) => void }) {
  const { failed, url, placeholderRef, isVideo, setFailed, attempt, setUrl, setAttempt } = media;
  const isTile = layout === 'carousel';
  if (failed) return (
    <div
      className={`flex h-full w-full items-center gap-(--layout-compact) bg-thinking-surface face-app type-trace-badge text-footer-muted ${
        isTile ? 'justify-center' : 'px-(--layout-sm)'
      }`}
    >
      <AlertIcon className="size-(--vis-icon-mark)" />
      {isTile ? null : <span className="min-w-0 truncate">{name}</span>}
    </div>
  );
  if (!url) return (
    <div ref={placeholderRef} className={mediaPendingClass} aria-hidden="true" />
  );
  return isVideo ? (
    // A clip PLAYING from an authenticated artifact URL is already a local Blob: the
    // client had to fetch every byte before it could make that URL. `ClipVideo`
    // makes WebKit paint its first frame instead of a grey plate.
    <ClipVideo
      src={url}
      controls
      onError={() => setFailed(true)}
      className={mediaContentClass}
    />
  ) : (
    <ExpandableImage
      src={url}
      alt={name}
      galleryAt={galleryAt}
      loading="lazy"
      decoding="async"
      frameClassName="h-full w-full"
      onError={() => {
        if (attempt >= 2) {
          setFailed(true);
          return;
        }
        setUrl(null);
        setAttempt((current) => current + 1);
      }}
      onSize={onSize}
      className={mediaTileContentClass}
    />
  );
}

function PictureTile(props: MediaTileProps) {
  const { client, sid, attachment, name, media, layout } = props;
  const { failed, isVideo, iterationId, index } = media;
  const isTile = layout === 'carousel';
  const [size, setSize] = useState<PictureSize | null>(null);
  const body = <PictureContent {...props} onSize={setSize} />;

  if (isTile) return <MediaTile size={size}>{body}</MediaTile>;
  return (
    <MediaPlate
      name={name}
      meta={mediaMeta(attachment)}
      size={isVideo ? undefined : size}
      action={
        isVideo && !failed ? (
          <MediaShareButton
            name={name}
            mediaType={attachment.media_type}
            noun="Video"
            load={() => client.attachmentBlob(sid, iterationId, index)}
          />
        ) : null
      }
    >
      {body}
    </MediaPlate>
  );
}

const AttachmentTile = memo(function AttachmentTile(props: AttachmentTileProps) {
  const { attachment } = props;
  const media = useAttachmentMedia(props);
  const { isPlayable, iterationId, isAudio } = media;
  const name = attachment.filename || 'attachment';

  // A non-visual artifact reaching a tile is the failure path only — the rail
  // below routes files into the collapsed recorded-files row. Decided at mount
  // and never revisited, so this branch cannot resize anything.
  if (!isPlayable || !iterationId) {
    return (
      <div className="mt-(--layout-sm) flex min-w-0 items-center gap-(--layout-compact) face-app type-trace-badge text-footer-muted">
        <ArrowOutIcon className="size-(--vis-icon-mark)" />
        <span className="min-w-0 truncate">{name}</span>
      </div>
    );
  }

  // A RECORDING is a ROW, not a plate: there is no picture to reserve a box for,
  // and the reader's whole question about it is answered by its name and the one
  // control that starts it.
  return isAudio
    ? <RecordingTile {...props} media={media} name={name} />
    : <PictureTile {...props} media={media} name={name} />;
});

// Non-image artifacts (a csv, a zip, a report a tool attached) are RECORDED,
// not painted: `attach` writes them to the session DB and they NEVER enter the
// provider conversation — only images replay. One naked line per file buried the transcript, so
// they collapse to a single disclosure row ("↗ name +N more") that opens into
// the full recorded list with media type and size.
type RecordedFile = {
  key: string;
  name: string;
  media: string;
  size?: number;
  count: number;
  /** The first copy, whose bytes the row shares. */
  attachment: IterationAttachment;
};

// Same file written by three attempts of the same block is ONE recorded thing
// with a count, not three identical rows.
function recordedFiles(attachments: IterationAttachment[]): RecordedFile[] {
  const byIdentity = new Map<string, RecordedFile>();
  attachments.forEach((attachment) => {
    const name = attachment.filename || 'attachment';
    const key = `${name}:${attachment.size ?? 0}`;
    const seen = byIdentity.get(key);
    if (seen) seen.count += 1;
    else {
      byIdentity.set(key, {
        key,
        name,
        // A row stored as octet-stream still names its type by the contract table.
        media: candidateMediaType(name, attachment.media_type),
        size: attachment.size,
        count: 1,
        attachment,
      });
    }
  });
  return [...byIdentity.values()];
}

// The reader for a document artifact. The bytes are fetched once the tile is on
// screen and land inside `DocPreview`'s sandboxed frame, which is a separate
// document with its own CSS scope and an opaque origin — untrusted markup can
// neither restyle the app nor read its storage. See `DocArtifact`.
const AttachmentDocTile = memo(function AttachmentDocTile({
  client,
  sid,
  attachment,
  versions,
}: {
  client: GatewayClient;
  sid: string;
  attachment: IterationAttachment;
  /** Every cut of this name in the step, newest first and this one included. */
  versions: IterationAttachment[];
}) {
  // The bytes on screen, with the cut that they belong to.
  const [result, setResult] = useState<{ request: object; url: string | null }>();
  const [attempt, setAttempt] = useState(0);
  // The ROW is always the newest cut. The reader may go back through the band's
  // own version cell, and then it is that cut's bytes the tile fetches.
  const [shownAt, setShownAt] = useState(0);
  const cut = versions[shownAt] ?? attachment;
  const iterationId = cut.iteration_id ?? '';
  const index = cut.index ?? 0;
  const name = attachment.filename || 'document';
  const needed = useCallback(() => setAttempt(n => n + 1), []);
  const request = useMemo(() => ({ client, sid, iterationId, index, attempt }), [client, sid, iterationId, index, attempt]);
  const current = result?.request === request ? result : null;
  const source = current?.url ? { url: current.url, iterationId, index } : null;
  const failed = current?.url === null;

  useEffect(() => {
    if (!attempt || !iterationId || !sid) return;
    let alive = true;
    const release = client.retainAttachment(sid, iterationId, index);
    client
      .attachmentUrl(sid, iterationId, index)
      .then((next) => {
        if (alive) setResult({ request, url: next });
      })
      .catch(() => {
        if (alive) setResult({ request, url: null });
      });
    return () => {
      alive = false;
      release();
    };
  }, [client, sid, iterationId, index, attempt, request]);

  // An HTML page's note belongs to the cut whose bytes are on screen. Just after a
  // pick, the shown bytes can still be those of the cut before it.
  const shownIteration = source?.iterationId ?? '';
  const shownIndex = source?.index ?? 0;
  const saveNote = useCallback(
    (text: string) => {
      client.setPageAgentNote(sid, shownIteration, shownIndex, text).catch((error: unknown) => {
        console.warn('page note: save failed', { sid, iterationId: shownIteration, index: shownIndex, error });
      });
    },
    [client, sid, shownIteration, shownIndex],
  );

  if (!iterationId) return null;

  return (
    <DocPreview
      name={name}
      mime={cut.media_type ?? ''}
      sizeLabel={attachmentBytes(attachment.size)}
      url={source?.url ?? null}
      failed={failed}
      onNeeded={needed}
      versions={versions}
      shownAt={shownAt}
      onPick={setShownAt}
      onAgentNote={shownIteration ? saveNote : undefined}
    />
  );
});

export const AttachmentRail = memo(function AttachmentRail({
  client,
  sid,
  attachments: given,
  openApps = NO_APPS,
}: {
  client: GatewayClient;
  sid: string;
  attachments: IterationAttachment[];
  /** The open apps of the step that have no durable row yet. */
  openApps?: AppFile[];
}) {
  const [open, setOpen] = useState(false);
  const artifactLinks = useContext(ArtifactLinkContext);
  // Keep each page small. Fetch playable artifacts only near the viewport,
  // so hidden media cannot delay a session switch on a slow connection.
  const [pages, setPages] = useState(1);
  useHoldChunk(open || pages > 1);
  if (!given.length && !openApps.length) return null;
  // A FILE THAT THE SESSION DATABASE DOES NOT KEEP is never downloaded (#450). It
  // leaves the rail before anything below can ask for its bytes: a tile, a document
  // reader, the captions of a recording and the share control of a recorded file all
  // download the whole file. It streams or opens from the gateway instead.
  const references = given.filter(attachmentIsReference);
  const attachments = references.length
    ? given.filter((entry) => !attachmentIsReference(entry))
    : given;
  // ONE ROW PER ARTIFACT, NOT PER CUT.
  //
  // Regression, user report: commenting on a note and saving it turned one
  // attached document into two rows. Re-attaching a filename is the NEXT VERSION
  // of that artifact — the gallery has collapsed those threads ever since
  // `collapseArtifactVersions` — but this rail painted a row per descriptor, so
  // the human's own revision arrived as a second row under the same name and the
  // group header summed both cuts ("2 documents · 25.6KB" over one 12.7KB note).
  // The newest cut is the row; the rest is the history the reader opens.
  const threads = collapseAttachmentVersions(
    attachments.filter((entry) => attachmentIsPlayable(entry) || attachmentIsDoc(entry)),
  );
  const media = threads.map((thread) => thread[0]);
  const threadOf = new Map(media.map((head, at) => [head, threads[at]]));
  // Pictures are never paged: their row has one height, and each one loads when it
  // scrolls into view. The rest stacks down the column, so it keeps its pages.
  const isPicture = (entry: IterationAttachment) =>
    attachmentIsPlayable(entry) && !attachmentIsVideo(entry) && !attachmentIsAudio(entry);
  const pictures = media.filter(isPicture);
  const page = pageBySize(media.filter((entry) => !isPicture(entry)), (entry) => entry.size, pages, RAIL_PAGE);
  const playable = page.shown.filter(attachmentIsPlayable);
  // A clip is never a gallery tile: at ~183px the platform's own controls do not
  // fit, and a still frame with no way to start it is a picture that lies. Clips
  // keep the plate; the pictures beside them still become the carousel. A recording
  // has no frame at all, so it leaves the picture rail entirely.
  const recordings = playable.filter(attachmentIsAudio);
  const clips = playable.filter(attachmentIsVideo);
  const layout = mediaGroupLayout(pictures.length);
  const gallery = pictures.map((attachment, at) => (
    <AttachmentTile
      key={`${attachment.iteration_id ?? 'iter'}-${attachment.index}`}
      client={client}
      sid={sid}
      attachment={attachment}
      layout={layout}
      galleryAt={at}
    />
  ));
  // A tile with no iteration to fetch from paints nothing, so it must not count
  // towards the stack's own report either.
  const docs = page.shown.filter((entry) => attachmentIsDoc(entry) && entry.iteration_id);
  // A SETTLED RUN IS A ROW OF THE TRACE, NOT A RECORDED FILE.
  //
  // Reported from the app: a finished `gh` watch read as "1 file ·
  // release.live.ndjson" under the recorded-files disclosure — an unnamed line,
  // while the record behind it holds the picture the run ended on and its whole
  // log. It is an artifact this app can open, so it gets an artifact's row.
  const runs = collapseAttachmentVersions(
    attachments.filter((entry) => attachmentIsLive(entry) && entry.iteration_id),
  ).map((thread) => thread[0]);
  // An app is one row that opens it, also when the step attached it twice.
  const apps: AppFile[] = [
    ...attachments.filter(
      (entry, at) =>
        attachmentIsApp(entry) &&
        entry.view_id &&
        attachments.findIndex((other) => other.view_id === entry.view_id) === at,
    ),
    ...openApps,
  ];
  // An MCP App renders in place, as the tool call that opened it.
  const mcpApps = attachments.filter((entry) => attachmentIsMcpApp(entry) && entry.iteration_id);
  const files = recordedFiles(
    attachments.filter(
      (entry) =>
        !attachmentIsPlayable(entry) &&
        !attachmentIsDoc(entry) &&
        !attachmentIsLive(entry) &&
        !attachmentIsApp(entry) &&
        !attachmentIsMcpApp(entry),
    ),
  );
  const total = files.reduce((sum, file) => sum + file.count, 0);
  const head = files[0];
  const rest = head ? total - head.count : 0;

  return (
    <>
      {references.map((attachment) => (
        <ReferenceAttachment
          key={`ref-${attachment.iteration_id ?? 'iter'}-${attachment.index}`}
          client={client}
          sid={sid}
          attachment={attachment}
        />
      ))}
      {recordings.map((attachment) => (
        <AttachmentTile
          key={`rec-${attachment.iteration_id ?? 'iter'}-${attachment.index}`}
          client={client}
          sid={sid}
          attachment={attachment}
          layout="plate"
          captions={captionsFor(attachment, media)}
        />
      ))}
      {clips.map((attachment) => (
        <AttachmentTile
          key={`${attachment.iteration_id ?? 'iter'}-${attachment.index}`}
          client={client}
          sid={sid}
          attachment={attachment}
          layout="plate"
        />
      ))}
      {layout === 'carousel' ? (
        <MediaCarousel summary={mediaSummary(pictures)}>{gallery}</MediaCarousel>
      ) : (
        gallery
      )}
      {docs.length > 0 && (
        // One frame for the step's documents, and the header only when there is a
        // GROUP to report: a single document is one row and no header at all.
        // `docs` are ARTIFACTS, one per name, so a revised note never becomes a
        // group of its own cuts.
        <DocStack summary={docs.length > 1 ? docStackSummary(docs) : undefined}>
          {docs.map((attachment) => (
            <AttachmentDocTile
              key={`doc-${attachment.iteration_id ?? 'iter'}-${attachment.index}`}
              client={client}
              sid={sid}
              attachment={attachment}
              versions={threadOf.get(attachment) ?? [attachment]}
            />
          ))}
        </DocStack>
      )}
      {runs.length > 0 && (
        // The same frame the documents stand in, and the same rule: a run is a
        // ROW that opens, never a panel painted in place — a run that logged
        // thousands of lines would stand taller than the turn that made it.
        <DocStack>
          {runs.map((attachment) => (
            <LiveRunRow
              key={`run-${attachment.iteration_id ?? 'iter'}-${attachment.index}`}
              client={client}
              sid={sid}
              attachment={attachment}
            />
          ))}
        </DocStack>
      )}
      {apps.length > 0 && (
        <DocStack>
          {apps.map((attachment) => (
            <AppAttachmentRow
              key={`app-${attachment.view_id}`}
              client={client}
              sid={sid}
              attachment={attachment}
            />
          ))}
        </DocStack>
      )}
      {mcpApps.map((attachment) => (
        <McpAppAttachment
          key={`mcp-${attachment.iteration_id ?? 'iter'}-${attachment.index}`}
          client={client}
          sid={sid}
          attachment={attachment}
        />
      ))}
      {page.rest.length > 0 && (
        <LoadMore
          aria-label={`Load ${page.restLabel} of attachments`}
          onClick={() => setPages((current) => current + 1)}
        >
          Load {page.restLabel}
        </LoadMore>
      )}
      {head && (
        <div className="mt-(--layout-sm) min-w-0">
          <CollapsibleTrigger open={open} onClick={() => setOpen((current) => !current)}>
            <ArrowOutIcon className="size-(--vis-icon-mark) shrink-0 opacity-70" />
            <span className="min-w-0 truncate">
              {head.name}
              {head.count > 1 ? ` ×${head.count}` : ''}
            </span>
            {rest > 0 && <span className="shrink-0 opacity-70">+{rest} more</span>}
          </CollapsibleTrigger>
          <CollapsibleContent open={open}>
            <ul className="grid min-w-0 gap-(--layout-hairline) pl-(--layout-lg)">
              {files.map((file) => {
                const iterationId = file.attachment.iteration_id;
                const attachmentId = file.attachment.attachment_id;
                const label = [
                  file.count > 1 ? `${file.name} ×${file.count}` : file.name,
                  file.media,
                  attachmentBytes(file.size),
                ]
                  .filter(Boolean)
                  .join(' · ');
                // A ZIP archive opens in the artifact sheet, which lists its files.
                const opensArchive =
                  artifactLinks && attachmentId && isZipMedia(file.attachment.media_type, file.name);
                return (
                  <li
                    key={file.key}
                    className="flex min-w-0 items-center gap-(--layout-gap) face-app type-trace-badge text-footer-muted"
                  >
                    {opensArchive ? (
                      <Button
                        variant="link-token"
                        aria-label={`Open ${file.name}`}
                        className="flex-1"
                        onClick={() => artifactLinks.open(attachmentId)}
                      >
                        {label}
                      </Button>
                    ) : (
                      <span className="min-w-0 flex-1 truncate">{label}</span>
                    )}
                    {iterationId ? (
                      <MediaShareButton
                        name={file.name}
                        mediaType={file.media}
                        load={() =>
                          client.attachmentBlob(sid, iterationId, file.attachment.index ?? 0)
                        }
                      />
                    ) : null}
                  </li>
                );
              })}
            </ul>
          </CollapsibleContent>
        </div>
      )}
    </>
  );
});

// One turn can be 400+ tool calls, and mounting every segment of it in the frame
// that opens the session IS the open: measured on device, the click-to-paint gap
// was one 509 ms blocked frame, ~250 ms of it remark parsing prose and code that
// lands hundreds of screens above the fold. The transcript opens PINNED TO THE
// BOTTOM, so the tail is the only part anyone can see. Mount that tail, then ramp
// the rest a chunk per frame, holding the reader's pixel while the page grows
// above them (`overflow-anchor` is off on this scroller, so nobody else will).
const SEGMENT_FIRST_PAINT = 8;
// Bound synchronous top-ups even when some steps render no visible content. A taller view
// gets a higher bound, so it is full too: the shortest step row takes more than 24 px.
const SEGMENT_VIEWPORT_LIMIT = 64;
const SEGMENT_MIN_HEIGHT_PX = 24;
// Ramp whole trace segments with a measured end-to-end budget. Grow quickly under the
// target and halve only after a genuinely long step.
const SEGMENT_RAMP_START = 16;
const SEGMENT_RAMP_MIN = 8;
const SEGMENT_RAMP_MAX = 128;
/** Each whole step multiplies by this, so a 400-call turn lands in ~10 frames. */
const RAMP_GROWTH = 3;
/** A step is allowed to cost this much end to end; under it, grow. */
const RAMP_STEP_TARGET_MS = 100;
/** Over this the step really did hurt the scroll: halve and re-learn. */
const RAMP_STEP_LONG_MS = 200;

// Only the bottom-most expanding trace ramps at once, avoiding competing layout work.
const rampQueue: symbol[] = [];

/** True when this trace is the bottom-most one still ramping. */
function claimRamp(id: symbol): boolean {
  if (!rampQueue.includes(id)) rampQueue.push(id);
  return rampQueue[rampQueue.length - 1] === id;
}

function releaseRamp(id: symbol): void {
  const at = rampQueue.indexOf(id);
  if (at >= 0) rampQueue.splice(at, 1);
}

/** Stable empty answer, for a trace painted with no answer beside it. */
const NOTHING_ANSWERED: ReadonlySet<string> = new Set<string>();

/**
 * The commentary this step paints INSIDE the trace, minus any copy of the
 * settled answer.
 *
 * Regression, issue #145: the model narrates its answer and then hands the SAME
 * text to `done(...)`, so the row carries it both as the step's
 * `assistant_prose` (`prose-beyond-code` only strips prose restating the CODE)
 * and as the turn's answer block — and the reader saw one answer twice, at the
 * trace's width and again at the answer band's. The match is exact on the
 * trimmed text, so commentary that merely resembles the answer survives.
 */
function traceProse(step: HeldStep, answered: ReadonlySet<string>): string {
  if (step.presentation_content) return '';
  const raw = step.assistant_prose?.trim() ?? '';
  if (answered.has(raw)) return '';
  // Older Astra traces lost message boundaries. Only split joined sentences in plain prose.
  const prose = step.llm_model?.includes('astra') && !/[`/\\]/.test(raw)
    ? raw.replace(/(\p{Ll}{3,}[.!?])(?=\p{Lu}\p{Ll}{2,}\b)/gu, '$1\n\n')
    : raw;
  return answered.has(prose) ? '' : prose.replace(/^(?::|&(?![A-Za-z][A-Za-z0-9]*;))[ \t]*(?=\p{L})/u, '');
}

function traceEntry(
  step: HeldStep,
  answered: ReadonlySet<string>,
  seenPresentation: Set<string>,
) {
  const presentation = (step.presentation_content ?? []).filter((block) => {
    if (seenPresentation.has(block.id)) return false;
    seenPresentation.add(block.id);
    return block.type !== 'silence';
  });
  return {
    step,
    thinking: shownReasoning(step.thinking),
    prose: traceProse(step, answered),
    presentation,
    blocks: step.blocks,
    attachments: step.attachments ?? [],
    userInput: step.user_input ?? [],
  };
}

type TraceEntry = ReturnType<typeof traceEntry>;
type TraceSegmentData = {
  key: string;
  head: TraceEntry;
  items: TraceEntry[];
};
type Chunk =
  | {
      kind: 'code';
      key: string;
      step: number;
      blocks: HeldBlock[];
      isRuntimeCode: boolean;
    }
  | { kind: 'cards'; key: string; step: number; cards: HeldBlock[] };

/** The run of a step: the gateway's `run.head`, else the step alone (it heads its own run). */
function runHead({ step }: TraceEntry): number {
  return step.run?.head ?? step.position;
}

// Reasoning folds into the digest like code does, so it never paints loose first.
function digested(entry: TraceEntry): boolean {
  return entry.step.run?.kind === 'steps' && (entry.blocks.length > 0 || !!entry.thinking);
}

// A page of the transcript can hold a run without its head step. Two digests with
// nothing between them read as one: a step that paints nothing above its digest joins
// the segment before it. Error runs and steps without a gateway run never join.
function joinsDigest(open: TraceSegmentData, entry: TraceEntry): boolean {
  return (
    open.items.every((item) => item.step.run?.kind === 'steps') &&
    open.items.some(digested) &&
    digested(entry) &&
    !entry.prose &&
    !entry.presentation.length &&
    !entry.userInput.length
  );
}

function buildSegments(
  steps: HeldStep[],
  answered: ReadonlySet<string> = NOTHING_ANSWERED,
  answeredIds: ReadonlySet<string> = NOTHING_ANSWERED,
): TraceSegmentData[] {
  const seenPresentation = new Set(answeredIds);
  const visible = steps
    .map((step) => traceEntry(step, answered, seenPresentation))
    .filter(
      ({ thinking, prose, presentation, blocks, attachments, userInput }) =>
        thinking ||
        prose ||
        presentation.length ||
        attachments.length ||
        userInput.length ||
        blocks.some((block) => showBlockCode(block, blockCode(block)) || toolCards(block).length),
    );

  const segments: TraceSegmentData[] = [];
  let lastHead: number | undefined;
  visible.forEach((entry) => {
    const head = runHead(entry);
    const open = segments.at(-1);
    if (open && (head === lastHead || joinsDigest(open, entry))) open.items.push(entry);
    else {
      segments.push({
        key: entry.step.id,
        head: entry,
        items: [entry],
      });
    }
    lastHead = head;
  });
  return segments;
}

// Memoize segments by their stable step entries, not rebuilt segment wrappers, so
// streaming and ramp counters do not re-render settled cards.
type TraceSegmentProps = {
  segment: TraceSegmentData;
  live: boolean;
  /** The newest step that the trace restored at mount. Only later steps enter. */
  restoredThrough: number;
  client?: GatewayClient;
  sid?: string;
  liveViews: LiveViewModel[];
  /** Views that no renderable block of the trace owns. Only the last segment gets them. */
  strayViews: LiveViewModel[];
  /** Open apps of the session. A step lists each app that it owns. */
  appViews: LiveViewModel[];
  /**
   * A finished step of the running turn: it is its own paint skip box. A finished turn
   * is one box as a whole, so its steps are not.
   */
  settled: boolean;
  /** The next step begins with its digest row. A closed row then trims the gap between them. */
  beforeDigest: boolean;
};

/**
 * Same step, same trace: `thinking`/`prose` carry the `answered` set's
 * effect, and `blocks`/`attachments` come straight off the step this entry
 * was built from.
 */
function sameTraceEntry(a: TraceEntry, b: TraceEntry): boolean {
  return (
    a.step === b.step &&
    a.thinking === b.thinking &&
    a.prose === b.prose &&
    a.presentation.length === b.presentation.length &&
    a.presentation.every((block, index) => block === b.presentation[index])
  );
}

function sameTraceSegment(a: TraceSegmentProps, b: TraceSegmentProps): boolean {
  if (
    a.live !== b.live ||
    a.restoredThrough !== b.restoredThrough ||
    a.client !== b.client ||
    a.sid !== b.sid ||
    a.liveViews !== b.liveViews ||
    a.strayViews !== b.strayViews ||
    a.appViews !== b.appViews ||
    a.beforeDigest !== b.beforeDigest
  )
    return false;
  const before = a.segment;
  const after = b.segment;
  if (before === after) return true;
  return (
    before.key === after.key &&
    before.items.length === after.items.length &&
    sameTraceEntry(before.head, after.head) &&
    before.items.every((entry, index) => sameTraceEntry(entry, after.items[index]))
  );
}

type DigestPanel = 'activity' | 'thinking' | 'results' | 'failures' | 'single';

function digestContent(chunks: Chunk[], hasRun: boolean, thinking: boolean, live: boolean) {
  let activity = hasRun;
  let pending = false;
  let code = false;
  let results = false;
  const failures: HeldBlock[] = [];
  for (const chunk of chunks) {
    if (chunk.kind === 'cards') continue;
    for (const block of chunk.blocks) {
      if (isFailure(block)) failures.push(block);
      const history = block.activity?.history;
      activity ||= Boolean(block.activity?.rows.length ||
        (history && history.total > 0 && (history.after > 0 || history.next_after !== null)));
      pending ||= live && isUnnamedRun(block);
      code ||= Boolean(blockCode(block));
      results ||= Boolean(block.stdout?.trimEnd()) && !hiddenBlock(block);
    }
  }
  const choices = [
    { id: 'activity', label: 'Activity', available: activity, icon: <NewSpaceIcon /> },
    { id: 'thinking', label: 'Thinking', available: thinking, icon: <ThinkingLevelIcon /> },
    { id: 'results', label: 'Output', available: code || results, icon: <OutputIcon /> },
    { id: 'failures', label: 'Failures', available: failures.length, icon: <CircleXIcon /> },
  ] as const;
  const tabs = choices.filter((choice) => choice.available);
  const tabbed = tabs.length > 1 || code || results || failures.length > 0;
  return { tabs, tabbed, results, failures, preferOutput: pending && !activity && results };
}

function DigestPanels({ chunks, hasRun, thinking, live, onLeave, onShown, children }: {
  /** Before the panel changes, and when the next one stands. */
  onLeave: () => void;
  onShown: () => void;
  live: boolean;
  chunks: Chunk[];
  hasRun: boolean;
  thinking: string;
  children: (panel: DigestPanel) => ReactNode;
}) {
  const [selected, setSelected] = useState<string | undefined>(undefined);
  const hasThinking = Boolean(thinking);
  const { tabs, tabbed, results, failures, preferOutput } = useMemo(
    () => digestContent(chunks, hasRun, hasThinking, live),
    [chunks, hasRun, hasThinking, live],
  );
  // Keep diagnostics first for a failed step that printed nothing.
  const current = tabs.find((choice) => choice.id === selected)
    ?? tabs.find((choice) => preferOutput && choice.id === 'results')
    ?? tabs.find((choice) => results || choice.id !== 'results')
    ?? tabs[0];
  const panel = tabbed && current ? current.id : 'single';
  const start = useRef<HTMLDivElement>(null);
  const picked = useRef(false);
  // Deep in a long panel the tabs are stuck. The next panel then starts under them.
  const shown = useEffectEvent(() => {
    if (!picked.current) return;
    picked.current = false;
    onShown();
    if (start.current) showPanelStart(start.current);
  });
  useLayoutEffect(() => shown(), [selected]);
  return (
    <Tabs
      ref={start}
      label="Step view"
      digest
      choices={tabbed ? tabs : []}
      selected={panel}
      onSelect={(id) => {
        picked.current = id !== selected;
        if (picked.current) onLeave();
        setSelected(id);
      }}
      className={tabbed ? 'mt-(--layout-xs) grid gap-(--layout-xs) space-y-0' : 'mt-(--layout-xs) space-y-0'}
    >
      <div className="grid min-w-0 gap-(--layout-xs)">
        {panel === 'failures' && <FailureMessages failures={failures} />}
        {panel === 'thinking' && (
          <LiveText as="section" live={live} data-search-side="thinking" className="min-w-0 border-l border-edge-strong py-(--layout-xs) pl-(--layout-md) type-thinking text-dialog-hint slant-aside">
            <Markdown compact hardBreaks justifyHardBreaks searchText>{normalizeReasoning(thinking)}</Markdown>
          </LiveText>
        )}
        {thinking && panel === 'single' && <ThinkingBand railed live={live}>{thinking}</ThinkingBand>}
        {children(panel)}
      </div>
    </Tabs>
  );
}

/** The measured time of the steps, plus the time since the start of each step that still runs. */
function DigestTime({ blocks, live, divided }: { blocks: HeldBlock[]; live: boolean; divided: boolean }) {
  // Total measured time of the blocks, not wall time across concurrent calls.
  const measured = blocks.reduce(
    (total, block) => total + (formatDuration(block.duration_ms) == null ? 0 : block.duration_ms!),
    0,
  );
  const starts = live
    ? blocks.flatMap((block) =>
        block.status === 'running' && block.started_at !== undefined ? [block.started_at] : [])
    : [];
  const now = useClock(starts.length > 0);
  const total = starts.reduce((sum, start) => sum + Math.max(0, now - start), measured);
  // The shared clock moves in whole seconds, so a short step shows no time until its result.
  const duration = starts.length > 0 && total >= 1_000
    ? waitClock(total)
    : measured > 0 ? formatDuration(measured) : null;
  if (!duration) return null;
  return <TimeLabel transcript clock divided={divided} className="ml-auto">{duration}</TimeLabel>;
}

/**
 * One summary row for the steps under a note. It names their Activity and counts running and
 * failed steps, including executions without Activity. Failures and stops color only their count.
 * The time stays on the right and counts while a step runs. The row keeps its live control when open.
 * Open the row to see thinking, code, Activity and errors. Mirrors `render/step-digest-entries`.
 */
function StepDigest({
  thinking,
  attachments,
  chunks,
  live,
  enters,
  body,
  isOpen,
  onToggle,
  children,
}: {
  thinking: string;
  attachments: IterationAttachment[];
  chunks: Chunk[];
  live: boolean;
  /** The row lands while the reader watches. */
  enters: boolean;
  body: string;
  isOpen: boolean;
  onToggle: (button: HTMLElement) => void;
  /** The live control follows the counts in both disclosure states. */
  children?: ReactNode;
}) {
  const blocks = chunks.flatMap((chunk) => (chunk.kind === 'code' ? chunk.blocks : chunk.cards));
  const activities = blocks.map(blockActivity);
  const activity = mergeActivity(activities.flatMap((item) => item ?? []));
  // Count a block only when its Activity does not count it already.
  const uncounted = (index: number) =>
    !activities[index]?.counts.failed && !activities[index]?.counts.cancelled;
  const counts = {
    ...activity.counts,
    running:
      activity.counts.running +
      blocks.filter((block, index) => block.status === 'running' && !activities[index]?.counts.running).length,
    failed:
      activity.counts.failed +
      failedVerdicts(activity) +
      blocks.filter((block, index) => isFailure(block) && uncounted(index)).length,
    cancelled:
      activity.counts.cancelled +
      blocks.filter((block, index) => isStopped(block) && !neverRan(block) && uncounted(index)).length,
    notRun: blocks.filter(neverRan).length,
  };
  // A gateway stop is no cancel.
  const stopWord = blocks.some((block) => block.status === 'interrupted') ? 'interrupted' : 'cancelled';
  // The shimmer of the title shows work in progress, so no mark counts the running steps.
  const parts = [
    ...activityCostParts(activity),
    ...(['failed', 'cancelled'] as const).flatMap((state) =>
      counts[state]
        ? [activityStatePart(counts[state], state === 'cancelled' ? stopWord : state, 'text-err-ink')]
        : [],
    ),
    ...(counts.notRun ? [activityStatePart(counts.notRun, 'not run')] : []),
  ];
  const title = digestCaption(thinking, activity.rows, blocks, attachments, counts);
  return (
    <div
      className={cn(
        'isolate flex min-w-0 items-center gap-x-(--layout-gap) py-(--layout-fixed-7) mouse:py-(--layout-fixed-5)',
        // An open step can be many screens long. Its row stays in reach to close it.
        isOpen && 'sticky top-0 z-10 h-(--step-row-height) bg-ink',
        enters && transcriptEnterClass,
      )}
      data-digest-row
    >
      <CollapsibleTrigger
        variant="chronology"
        alignsWithMarks
        size="lg"
        open={isOpen}
        className={`${traceChevron} relative flex-1 min-h-6 rhythm-row after:absolute after:inset-x-0 after:-inset-y-2.5 after:-z-10 after:content-[""] mouse:after:inset-y-0`}
        inlineChevron
        tally={parts.length > 0 && (
          <span className="ml-auto max-w-[65%] shrink-0 pl-(--layout-sm) text-right [&>span>span]:whitespace-nowrap">
            <ActivityTally parts={parts} />
          </span>
        )}
        title={title}
        aria-label={[
          `${isOpen ? 'Collapse' : 'Expand'} steps`,
          title,
          [...parts.map((part) => part.text), ...(counts.running ? [`${counts.running} running`] : [])].join(' · '),
        ]
          .filter(Boolean)
          .join(': ')}
        aria-controls={body}
        data-step-digest
        onClick={(event) => onToggle(event.currentTarget)}
      >
        <LiveText as="span" live={live} rewrites className={cn('min-w-0 truncate', counts.running ? 'shimmer-text text-white' : 'text-code-duration')}>{title}</LiveText>
      </CollapsibleTrigger>
      {children}
      {counts.running ? <span className="sr-only">{counts.running} running</span> : null}
      {/* The live control continues the counts, so only the time stands at the right. */}
      <DigestTime blocks={blocks} live={live} divided={parts.length > 0} />
    </div>
  );
}

/**
 * The digest keeps its live control beside the counts, even when the steps are open.
 * Several entries show `X live`. The control opens the newest running view, or the newest recording.
 * Mirrors the TUI (`render/step-digest-entries`).
 */
function DigestLive({
  views,
  records,
  client,
  sid,
}: {
  views: LiveViewModel[];
  records: IterationAttachment[];
  client: GatewayClient;
  sid: string;
}) {
  const view = views.at(-1);
  const record = records.at(-1);
  if (!view && !record) return null;
  // Keyed by the view or the record, not by this row: a settling turn re-mounts the row,
  // and an opened run must stay open. A new target mounts a closed control: an interrupted
  // or finished view hands the control its recording, and only a click opens that.
  const target = view
    ? `live:${view.id}`
    : `run:${record?.iteration_id ?? ''}:${record?.index ?? 0}`;
  return (
    <DigestLiveControl
      key={target}
      target={target}
      view={view}
      record={record}
      count={views.length + records.length}
      client={client}
      sid={sid}
    />
  );
}

/** The `live` control of one target, and the dialog that it opens. */
function DigestLiveControl({
  target,
  view,
  record,
  count,
  client,
  sid,
}: {
  target: string;
  view?: LiveViewModel;
  record?: IterationAttachment;
  count: number;
  client: GatewayClient;
  sid: string;
}) {
  const [opened, setOpened] = useStickyOverlay(target);
  useHoldChunk(opened);
  const close = useCallback(() => setOpened(false), [setOpened]);
  return (
    <>
      {/* A flex item drops a plain leading space, so the separator uses no-break spaces. */}
      <Text variant="tally">
        {'\u00a0·\u00a0'}
        <Button
          variant="link-tally"
          aria-label={
            view
              ? `Open running live view: ${view.title}`
              : `Open live recording: ${liveRunName(record?.filename)}`
          }
          onClick={() => setOpened(true)}
        >
          {count > 1 ? `${count} live` : 'live'}
        </Button>
      </Text>
      {opened && view && <LiveView views={[view]} client={client} sid={sid} onClose={close} />}
      {opened && !view && record && (
        <LiveRunDialog client={client} sid={sid} attachment={record} onClose={close} />
      )}
    </>
  );
}

/** What a delivered message paints: the paste-collapsed text when the gateway made one. */
function deliveredText(message: NonNullable<Step['user_input']>[number]): string {
  return message.display_request?.trim() ? message.display_request : message.request;
}

/** Reads of a delivered message's pictures before its chips stay: the first and three more. */
const DELIVERED_PICTURE_READS = 4;

/** What names a file of a message before its bytes. */
type DeliveredPreview = Pick<AttachmentPreview, 'filename' | 'media_type' | 'reference'>;

/**
 * The stored pictures of one message sent with `→`, read by its queued turn id. The
 * step stores them just after the gateway publishes the message, so an early read
 * can come back short: the hook asks again, a second later each time, then stops.
 */
function useDeliveredPictures(
  client: GatewayClient | undefined,
  sid: string | undefined,
  message: { queued_turn_id?: string; attachment_previews?: DeliveredPreview[] },
): GatewayAttachment[] {
  const [pictures, setPictures] = useState<GatewayAttachment[]>([]);
  const tid = message.queued_turn_id;
  const expected = (message.attachment_previews ?? []).filter(
    (preview) => preview.media_type.startsWith('image/'),
  ).length;
  useEffect(() => {
    if (!client || !sid || !tid || expected === 0) return undefined;
    const controller = new AbortController();
    const timer = createTimer();
    const read = async (attempt: number) => {
      const rows = await client
        .fetchTurnAttachments(sid, tid, controller.signal)
        .catch((): HeldAttachment[] => []);
      if (controller.signal.aborted) return;
      const found = rows
        .filter(hasAttachmentBytes)
        .filter((att) => (att.source ?? 'user') === 'user' && att.media_type.startsWith('image/'));
      if (found.length > 0) setPictures(found);
      if (found.length < expected && attempt + 1 < DELIVERED_PICTURE_READS)
        timer.schedule(() => void read(attempt + 1), 1000 * (attempt + 1));
    };
    void read(0);
    return () => {
      controller.abort();
      timer.cancel();
    };
  }, [client, sid, tid, expected]);
  return pictures;
}

/** The pictures of a delivered message: each image preview, with its stored bytes once read. */
function deliveredPictures(
  previews: DeliveredPreview[],
  fetched: GatewayAttachment[],
): HeldAttachment[] {
  const images = previews.filter((preview) => preview.media_type.startsWith('image/'));
  if (!images.length) return fetched;
  const left = [...fetched];
  return images.map(({ filename, media_type, reference }) => {
    const at = left.findIndex((att) => (reference && att.reference === reference) || att.filename === filename);
    if (at >= 0) return left.splice(at, 1)[0];
    return { filename, media_type, source: 'user', ...(reference ? { reference } : {}) };
  });
}

/** Keep the queue's short preview, but open its pictures like a delivered message. */
export function QueuedPreview({ item, client, sid }: { item: QueuedTurn; client: GatewayClient; sid: string }) {
  const previews: DeliveredPreview[] = item.attachments.map(({ filename, mediaType }) => ({ filename, media_type: mediaType }));
  const fetched = useDeliveredPictures(client, sid, {
    queued_turn_id: item.sending ? undefined : item.turnId,
    attachment_previews: previews,
  });
  return <UserMessageParts parts={parseUserMessage(item.preview)} pictures={deliveredPictures(previews, fetched)} />;
}

/** One delivered message: its text, its stored pictures once read, else its chips. */
function DeliveredMessage({
  message,
  index,
  client,
  sid,
}: {
  message: NonNullable<Step['user_input']>[number];
  index: number;
  client?: GatewayClient;
  sid?: string;
}) {
  const fetched = useDeliveredPictures(client, sid, message);
  const previews = message.attachment_previews ?? [];
  // Each picture is its chip from the first frame: the preview names it, the bytes come later.
  const pictures = deliveredPictures(previews, fetched);
  const painted = new Set(pictures.map((att) => att.filename));
  const chips = previews.filter((preview) => !painted.has(preview.filename));
  return (
    <div
      className={`min-w-0 whitespace-pre-wrap break-words ${PROSE} ${index > 0 ? 'mt-(--layout-sm) border-t border-edge pt-(--layout-sm)' : ''}`}
    >
      {/* The person already saw these pictures: each is a chip in the line, like a paste. */}
      <UserMessageParts parts={parseUserMessage(deliveredText(message))} pictures={pictures} />
      {chips.map((preview, previewIndex) => {
        return (
          <Fragment key={previewIndex}>
            {' '}
            <ImageChip label={`Image #${pictures.length + previewIndex + 1}`} src={null} alt={preview.filename} cue={<p className="type-trace-caption text-dialog-hint">The picture is still on its way.</p>} />
          </Fragment>
        );
      })}
    </div>
  );
}

const requestBand = 'min-w-0 rounded-none bg-code bleed-band py-(--layout-sm) text-you-message-foreground';
const requestArticle = `${requestBand} mt-(--layout-xxl) mouse:mt-(--layout-double-line)`;
const requestText = `block whitespace-pre-wrap break-words type-request ${PROSE}`;

/**
 * Queued messages the human sent with `→` while this turn ran. They landed at the
 * start of `step`, so they paint above that step's reasoning. They look like the
 * request bubble, under one `Queued` header with the step they reached.
 */
function DeliveredUserInputBand({
  messages,
  step,
  client,
  sid,
}: {
  messages: NonNullable<Step['user_input']>[number][];
  step: number;
  client?: GatewayClient;
  sid?: string;
}) {
  return (
    <div className={`${requestBand} mb-(--layout-xs)`} data-search-side="request" data-transcript-user-input>
      <div className="mb-(--layout-hairline) flex min-h-6 items-center gap-(--layout-gap) face-app type-turn-meta emphasis-strong">
        <span className="text-code-syntax-number">You</span>
        <span className="text-accent-ink">Queued</span>
        <span className="emphasis-regular text-dialog-hint"> · sent now · iter {step}</span>
      </div>
      <div className="type-request" data-search-text>
        {keyed(messages, (message) => message.queued_turn_id ?? deliveredText(message)).map(({ item: message, key }, index) => (
          <DeliveredMessage
            key={key}
            message={message}
            index={index}
            client={client}
            sid={sid}
          />
        ))}
      </div>
    </div>
  );
}

function useTraceDigest(
  segment: TraceSegmentData, liveViews: LiveViewModel[], strayViews: LiveViewModel[],
  appViews: LiveViewModel[], open: boolean,
) {
  // One memo for everything the segment derives from its steps: each hook is a fiber
  // slot and a dependency array, kept for every segment of every turn of the session.
  // Consecutive runtime blocks share Activity. Each keeps its own output.
  const chunks = useMemo(() => {
    const built: Chunk[] = [];
    segment.items.forEach((entry) => {
      const step = entry.step.position;
      entry.blocks.forEach((block) => {
        if (hiddenBlock(block)) return;
        const key = block.id;
        const isRuntimeCode = isRuntimeCodeBlock(block);
        // A failed call can have stdout and a diagnostic even without source.
        if (showBlockCode(block, blockCode(block)) || isFailure(block)) {
          const pool = built.at(-1);
          if (
            isRuntimeCode &&
            pool?.kind === 'code' &&
            pool.isRuntimeCode
          ) pool.blocks.push(block);
          else built.push({ kind: 'code', key, step, blocks: [block], isRuntimeCode });
          return;
        }
        const cards = toolCards(block);
        if (!cards.length) return;
        const pool = built.at(-1);
        if (pool?.kind === 'cards') pool.cards.push(...cards);
        else built.push({ kind: 'cards', key, step, cards: [...cards] });
      });
    });
    return built;
  }, [segment]);
  const attachments = useMemo(() => segment.items.flatMap((entry) => entry.attachments), [segment]);
  // #429: an app that waits for the person keeps its block open, and its durable row lands
  // only when the block ends. Until then the owning step lists the open app itself.
  const appRows = useMemo(() => {
    if (!appViews.length) return NO_APPS;
    const blocks = segment.items.flatMap((entry) => entry.blocks);
    const rows = appViews
      .filter(
        (view) =>
          !attachments.some((entry) => entry.view_id === view.id) &&
          blocks.some((block) => liveOwnerMatches(view.owner, block.activity)),
      )
      .map((view) => appAttachment(view));
    return rows.length ? rows : NO_APPS;
  }, [appViews, attachments, segment]);
  // A run already has its own section (live now or retained beside Activity). Do not
  // list earlier record files from the same execution as a second stack of RUN rows.
  // Without a section, the recorded artifact remains the reload-safe fallback. A closed
  // digest opens its recordings from its live control.
  const runOwners = [
    ...liveViews.map((view) => view.owner),
    ...attachments
      .filter((entry) => attachmentIsLive(entry) && entry.iteration_id)
      .map((entry) => entry.owner),
  ];
  const hasRun = chunks.some(
    (chunk) =>
      chunk.kind === 'code' &&
      chunk.blocks.some((block) => runOwners.some((owner) => liveOwnerMatches(owner, block.activity))),
  );
  // A summarized run reads the reasoning of all its steps as one band.
  const thinking = useMemo(
    () =>
      segment.items
        .map((entry) => entry.thinking)
        .filter(Boolean)
        .join('\n\n'),
    [segment],
  );
  const digest = chunks.length > 0 || !!thinking;
  const expanded = !digest || open;
  // The digest keeps one control for its live views and recordings in both disclosure states.
  // Mirrors the TUI (`render/step-digest-lives`).
  const lives = useMemo(() => {
    const blocks = chunks.flatMap((chunk) => (chunk.kind === 'code' ? chunk.blocks : []));
    // The stray views stay in session order, so the control still opens the newest view.
    const stray = new Set(strayViews);
    const views = liveViews.filter(
      (view) =>
        (chunks.length > 0 && stray.has(view)) ||
        blocks.some((block) => liveOwnerMatches(view.owner, block.activity)),
    );
    const records = collapseAttachmentVersions(
      attachments.filter(
        (entry) =>
          attachmentIsLive(entry) &&
          entry.iteration_id &&
          !views.some((view) => view.id === entry.view_id),
      ),
    ).map((thread) => thread[0]);
    return { views, records };
  }, [chunks, liveViews, strayViews, attachments]);

  const railAttachments = useMemo(
    () => (hasRun || !expanded ? attachments.filter((entry) => !attachmentIsLive(entry)) : attachments),
    [hasRun, expanded, attachments],
  );

  return { digest, thinking, attachments, chunks, lives, hasRun, railAttachments, appRows };
}

function TraceIntroduction({ segment, client, sid, live, enters }:
  Pick<TraceSegmentProps, 'segment' | 'client' | 'sid' | 'live'> & { enters: boolean }) {
  return (
    <>
      {segment.head.userInput.length > 0 && (
        <DeliveredUserInputBand
          messages={segment.head.userInput}
          step={segment.head.step.position}
          client={client}
          sid={sid}
        />
      )}
      {segment.head.presentation.map((block) => (
        <LiveText key={block.id} live={live} enters={enters} data-search-parts={block.id} className="py-(--layout-xs) type-progress text-vis-message first:pt-0 last:pb-0">
          <ContentBlockView block={block} />
        </LiveText>
      ))}
      {segment.head.prose && (
        // The trace owns outer gaps; prose only separates bands within this segment.
        <LiveText live={live} enters={enters} className="py-(--layout-xs) type-progress text-vis-message first:pt-0 last:pb-0 [&+*]:mt-0">
          <Markdown searchText>{segment.head.prose}</Markdown>
        </LiveText>
      )}
    </>
  );
}

function TraceMedia({ client, sid, strayViews, railAttachments, openApps, showStrays, enters }: {
  enters: boolean;
  client: GatewayClient;
  sid: string;
  strayViews: LiveViewModel[];
  railAttachments: IterationAttachment[];
  openApps: AppFile[];
  showStrays: boolean;
}) {
  return (
    <>
      {/* Without a digest or its code, the views that no form owns stay one-line runs. */}
      {/* Most turns have no stray view and no attachment: mount neither, a fiber and its
          hooks for each turn of a long session. */}
      {showStrays && strayViews.length > 0 && (
        <LiveView views={strayViews} client={client} sid={sid} />
      )}
      {(railAttachments.length > 0 || openApps.length > 0) && (
        // Files stand as far from the step above as from the text below.
        <div className={cn('mb-(--layout-md) empty:hidden [&>:first-child]:mt-(--layout-xs)', enters && transcriptEnterClass)} data-trace-media>
          <AttachmentRail
            client={client}
            sid={sid}
            attachments={railAttachments}
            openApps={openApps}
          />
        </div>
      )}
    </>
  );
}

function traceSectionClass({ segment, digest, isOpen, beforeDigest, enters }:
  Pick<TraceSegmentProps, 'segment' | 'beforeDigest'> & { digest: boolean; isOpen: boolean; enters: boolean }) {
  return `relative flow-root min-w-0 ${digest && !segment.head.prose && !segment.head.userInput.length ? 'not-first:-mt-(--layout-md)' : ''} ${digest && !isOpen && beforeDigest ? '-mb-(--layout-xs)' : ''} ${enters ? transcriptEnterClass : ''}`;
}

/** Nothing stands above the digest row of this segment. */
function startsWithDigest({ head, items }: TraceSegmentData): boolean {
  return !head.prose && !head.userInput.length && !head.presentation.length &&
    items.some((entry) => entry.thinking || entry.blocks.some((block) => !hiddenBlock(block)));
}

const TraceSegment = memo(function TraceSegment({
  segment,
  live,
  restoredThrough,
  client,
  sid,
  liveViews,
  strayViews,
  appViews,
  settled,
  beforeDigest,
}: TraceSegmentProps) {

  const body = useId();
  const { fold, hold, closeBody, settle } = useTranscriptFold();
  const { open, waiting, ready, toggle } = useStepDisclosure(`trace:${segment.key}`);
  // The running turn is never skipped, so without this each resize lays out and paints
  // every step of a long turn. Only the newest step still moves.
  const paintSkip = useMeasuredPaintSkip(!settled);
  const { digest, thinking, attachments, chunks, lives, hasRun, railAttachments, appRows } =
    useTraceDigest(segment, liveViews, strayViews, appViews, open);
  // A session switch, the ramp and a late history page mount restored steps. Only a step
  // streamed while the reader watches enters.
  const enters = live && segment.head.step.position > restoredThrough;
  // One fade per insertion. A message from the user lands with its whole segment. Without
  // one the prose is written in, and the digest and the files fade in when they land.
  const sectionEnters = enters && segment.head.userInput.length > 0;
  const partEnters = enters && !sectionEnters;
  const [hadDigest] = useState(digest);

  return (
    <section
      ref={paintSkip}
      // A bare digest already has 12px above its icon. Count that inset only once. No `:has(+ …)`
      // in CSS for the next row: WebKit then matches all rows again each time one mounts.
      className={traceSectionClass({ segment, digest, isOpen: open, beforeDigest, enters: sectionEnters })}
      aria-busy={waiting || undefined}
      data-search-wait={waiting || undefined}
      data-transcript-part
      data-search-parts={segment.items.map((entry) => entry.step.id).join(' ')}
    >
      <TraceIntroduction segment={segment} client={client} sid={sid} live={live} enters={partEnters} />
      {digest && (
        // The sticky headings leave with this box, before the next prose.
        <div data-step-fold>
          <StepDigest
            thinking={thinking}
            attachments={attachments}
            chunks={chunks}
            live={live}
            enters={live && (partEnters || !hadDigest)}
            body={body}
            isOpen={open}
            onToggle={button => {
              if (ready) closeBody();
              toggle(button);
            }}
          >
            {client && sid && (
              <DigestLive views={lives.views} records={lives.records} client={client} sid={sid} />
            )}
          </StepDigest>
          <CollapsibleContent isInstant ref={fold} id={body} open={ready} onOpened={settle} className="flow-root pb-(--layout-md)">
            {() => (
              <DigestPanels
                live={live}
                chunks={chunks}
                hasRun={Boolean(client && sid && hasRun)}
                thinking={thinking}
                onLeave={hold}
                onShown={settle}
              >
                {(panel) => chunks.map((chunk) => {
                  return (
                    <div key={chunk.key} hidden={panel === 'failures'} className="relative min-w-0">
                      {chunk.kind === 'code' ? (
                        <BlockTrace
                          blocks={chunk.blocks}
                          live={live}
                          rises={live && chunk.step > restoredThrough}
                          liveViews={liveViews}
                          attachments={attachments}
                          client={client}
                          sid={sid}
                          panel={panel}
                        />
                      ) : (
                        <CardGrid cards={chunk.cards} rises={live && chunk.step > restoredThrough} />
                      )}
                    </div>
                  );
                })}
              </DigestPanels>
            )}
          </CollapsibleContent>
        </div>
      )}
      {segment.items.slice(1).map(entry => entry.prose && (
        <LiveText key={entry.step.id} live={live} enters={live && entry.step.position > restoredThrough} className="py-(--layout-xs) type-progress text-vis-message">
          <Markdown searchText>{entry.prose}</Markdown>
        </LiveText>
      ))}
      {client && sid && (
        <TraceMedia
          client={client}
          sid={sid}
          strayViews={strayViews}
          railAttachments={railAttachments}
          openApps={appRows}
          showStrays={!digest || chunks.length === 0}
          enters={partEnters}
        />
      )}
    </section>
  );
}, sameTraceSegment);

const NO_LIVE_VIEWS: LiveViewModel[] = [];
const NO_APPS: AppFile[] = [];

/** The transcript row of an open app, until its durable row lands. */
function appAttachment(view: LiveViewModel): AppFile {
  return { filename: view.title, view_id: view.id };
}

/** Split session views into the views that a trace places and the open apps. */
function splitAppViews(views: LiveViewModel[]): [LiveViewModel[], LiveViewModel[]] {
  const apps = views.filter((view) => livePlacement(view) === 'attachment');
  if (!apps.length) return [views, NO_LIVE_VIEWS];
  const placed = views.filter((view) => livePlacement(view) !== 'attachment');
  return [placed.length ? placed : NO_LIVE_VIEWS, apps];
}

/** Activity attachment IDs resolve only against this turn's own steps. */
function stepAttachment(
  steps: HeldStep[],
  client?: GatewayClient,
  sid?: string,
): (id: string) => ReactNode {
  return (id) => {
    const attachment = steps
      .flatMap((step) => step.attachments ?? [])
      .find((item) => item.attachment_id === id);
    return attachment && client && sid ? (
      <AttachmentRail client={client} sid={sid} attachments={[attachment]} />
    ) : null;
  };
}

export const StepTrace = memo(function StepTrace({
  steps,
  answered = NOTHING_ANSWERED,
  answeredIds = NOTHING_ANSWERED,
  live = false,
  isNewTurn = false,
  whole = false,
  client,
  sid,
  liveViews: sessionViews = NO_LIVE_VIEWS,
  beforeCard = false,
}: {
  steps: HeldStep[];
  /** Prose the ANSWER band already paints — see `answeredProse`. */
  answered?: ReadonlySet<string>;
  /** Canonical blocks already displayed in the answer. */
  answeredIds?: ReadonlySet<string>;
  live?: boolean;
  /** The turn began while the reader watches, so its first step enters too. */
  isNewTurn?: boolean;
  /** Preserve all segments when a settled trace replaces the live rendering. */
  whole?: boolean;
  client?: GatewayClient;
  sid?: string;
  liveViews?: LiveViewModel[];
  /** A card follows the trace, so its last step row keeps no blank space under the text. */
  beforeCard?: boolean;
}) {
  const [liveViews, appViews] = useMemo(() => splitAppViews(sessionViews), [sessionViews]);
  // Identity in the ramp queue, so only the bottom-most trace backfills at once.
  const [rampId] = useState(() => Symbol('trace-ramp'));
  useEffect(() => () => releaseRamp(rampId), [rampId]);
  // Adaptive ramp step: how many segments the next frame mounts, and when the
  // current one started (0 = none in flight).
  const stepRef = useRef({ size: SEGMENT_RAMP_START, startedAt: 0 });

  const segments = useMemo(
    () => buildSegments(steps, answered, answeredIds),
    [steps, answered, answeredIds],
  );

  // The newest step when the trace mounts. A session switch mounts a running turn again,
  // and its restored steps must not replay their entrance. Steps streamed later enter.
  // The first step of a new turn can come in the same commit as the trace.
  const [restoredThrough] = useState(() =>
    (isNewTurn && steps.length <= 1 ? [] : steps).reduce(
      (newest, step) => Math.max(newest, step.position),
      Number.NEGATIVE_INFINITY,
    ),
  );

  // How many segments at the START of the trace are still held back. The ramp
  // shrinks it unless history grows at the start. On a turn that is still
  // being written: counted from the END instead, every segment the agent
  // streams would slide the mounted window down by one and DROP the oldest
  // segment on screen — content above the reader leaving the scroller for a
  // frame and coming back, with the screen's anchor corrector chasing it both
  // ways. Measured on the simulator as a -294 px write followed by +294 px
  // 39 ms later, on a transcript nobody was touching.
  const first = segments[0]?.key;
  const initialHeld = Math.max(0, segments.length - SEGMENT_FIRST_PAINT);
  const [ramp, setRamp] = useState(() => ({
    first,
    held: whole ? 0 : initialHeld,
  }));

  // The settled row can mount before the running bubble leaves. Honor `whole`
  // on that later handover too, and keep the steps mounted when the flag leaves.
  const shifted = first !== ramp.first;
  let hidden = Math.min(initialHeld, ramp.held);
  if (whole) hidden = 0;
  else if (shifted) {
    // A page can prepend history and append live steps in the same commit. Locate the
    // previous start (possibly inside a joined digest), not the change in length.
    const prefix = segments.findIndex((segment) =>
      segment.items.some((entry) => entry.step.id === ramp.first),
    );
    hidden = prefix < 0 ? initialHeld : Math.min(initialHeld, ramp.held + prefix);
  }

  // Eight short digests may not cover the reader. Fill the missing height before
  // paint, then let the frame queue handle only the older, offscreen prefix.
  const rail = useRef<HTMLDivElement>(null);
  const mounted = segments.length - hidden;
  const onGrowth = useContext(TraceGrowthContext);
  const previousHidden = useRef(hidden);
  const oldestShown = useRef<Element | null>(null);
  useLayoutEffect(() => {
    const list = rail.current;
    const was = oldestShown.current;
    if (onGrowth && (hidden < previousHidden.current || shifted))
      onGrowth(list && was?.isConnected ? was.getBoundingClientRect().top - list.getBoundingClientRect().top : 0);
    previousHidden.current = hidden;
    oldestShown.current = list?.firstElementChild ?? null;
  }, [hidden, onGrowth, shifted]);
  useLayoutEffect(() => {
    let held = hidden;
    if (held && rail.current) {
      const port = scrollerOf(rail.current)?.clientHeight ?? 0;
      const limit = Math.max(SEGMENT_VIEWPORT_LIMIT, Math.ceil(port / SEGMENT_MIN_HEIGHT_PX));
      const height = port && mounted < limit ? rail.current.offsetHeight : 0;
      if (height > 0 && height < port) {
        const need = Math.max(SEGMENT_FIRST_PAINT, Math.ceil(mounted * (port / height - 1)));
        held = Math.max(0, held - Math.min(need, limit - mounted));
      }
    }
    if (shifted || held !== ramp.held) {
      stepRef.current = { size: SEGMENT_RAMP_START, startedAt: 0 };
      setRamp({ first, held });
    }
  }, [first, hidden, mounted, ramp, shifted]);

  // The ramp mounts every segment: no trace folds its earlier steps. Digests keep a long
  // Compact turn short, and separate steps show every step, as in the TUI.
  const rampDone = hidden === 0;

  // A chunk per frame, so the work the first paint skipped never lands as one
  // long frame either.
  useEffect(() => {
    if (rampDone) {
      releaseRamp(rampId);
      return;
    }
    let frame = 0;
    let waited = false;
    const tick = () => {
      // Wait our turn: a trace below is still backfilling, and two ramps in one
      // frame is what makes both of them look expensive.
      if (!claimRamp(rampId)) {
        waited = true;
        frame = window.requestAnimationFrame(tick);
        return;
      }
      // One rAF to the next spans the previous step end to end, paint included.
      // After waiting, that span is somebody else's work: do not price on it.
      const step = stepRef.current;
      if (step.startedAt > 0 && !waited) {
        const frameCost = performance.now() - step.startedAt;
        const next =
          frameCost > RAMP_STEP_LONG_MS
            ? Math.floor(step.size / 2)
            : frameCost < RAMP_STEP_TARGET_MS
              ? step.size * RAMP_GROWTH
              : step.size;
        step.size = Math.min(SEGMENT_RAMP_MAX, Math.max(SEGMENT_RAMP_MIN, next));
      }

      step.startedAt = performance.now();
      setRamp((current) => ({ ...current, held: Math.max(0, current.held - step.size) }));
    };
    frame = window.requestAnimationFrame(tick);
    return () => window.cancelAnimationFrame(frame);
  }, [hidden, rampDone, rampId]);

  const shown = hidden > 0 ? segments.slice(hidden) : segments;
  // A live view belongs to the block that owns it, also while the ramp still holds that block
  // back. The last segment takes the views that no renderable block owns. Every view is one
  // click away, and no view paints its picture inline.
  const strayViews = useMemo(() => {
    const strays = liveViews.filter(
      (view) =>
        !segments.some((segment) =>
          segment.items.some((entry) =>
            entry.blocks.some(
              (block) =>
                showBlockCode(block, blockCode(block)) &&
                liveOwnerMatches(view.owner, block.activity),
            ),
          ),
        ),
    );
    return strays.length > 0 ? strays : NO_LIVE_VIEWS;
  }, [liveViews, segments]);
  if (!segments.length) return null;
  const list = (
      <div ref={rail} className="mb-(--layout-xs) flex flex-col gap-(--layout-xs)" data-trace-ramping={hidden > 0 || undefined} data-before-card={beforeCard || undefined}>
        {shown.map((segment, index) => (
          <TraceSegment
            key={segment.key}
            segment={segment}
            live={live}
            restoredThrough={restoredThrough}
            client={client}
            sid={sid}
            liveViews={liveViews}
            strayViews={index === shown.length - 1 ? strayViews : NO_LIVE_VIEWS}
            appViews={appViews}
            settled={!live || index < shown.length - 1}
            beforeDigest={index < shown.length - 1 && startsWithDigest(shown[index + 1])}
          />
        ))}
      </div>
  );
  // Most turns carry no attachment, and a missing lookup resolves nothing either.
  return steps.some((step) => step.attachments?.length) ? (
    <ActivityAttachmentContext.Provider value={stepAttachment(steps, client, sid)}>
      {list}
    </ActivityAttachmentContext.Provider>
  ) : list;
});

const speechDuration = (text: string) =>
  Math.max(1, text.trim().split(/\s+/).filter(Boolean).length / 2.5);

const speechTime = (seconds: number) => {
  const whole = Math.max(0, Math.round(seconds));
  return `${Math.floor(whole / 60)}:${String(whole % 60).padStart(2, '0')}`;
};

const speechFrom = (text: string, position: number) => {
  if (position <= 0) return text;
  const approximate = Math.min(text.length - 1, Math.floor(text.length * position));
  const boundary = text.indexOf(' ', approximate);
  return text.slice(boundary < 0 ? approximate : boundary + 1).trimStart();
};

export function SpeechBlock({ text }: { text: string }) {
  const [open, setOpen] = useState(true);
  const [speaking, setSpeaking] = useState(false);
  const [position, setPosition] = useState(0);
  const [track, setTrack] = useState<SpokenTrack | null>(null);
  const [error, setError] = useState<string | null>(null);
  useHoldChunk(!open || speaking || position > 0 || track !== null || error !== null);
  const positionRef = useRef(0);
  const runRef = useRef(0);
  const playbackOwnerRef = useRef<object>({});
  const startedAtRef = useRef(0);
  const fromRef = useRef(0);
  const measuredRef = useRef(false);
  // A measured reply says how long it is; a reply nobody has synthesised yet is
  // counted from its own words, which is a guess and is replaced the moment the
  // machine hands over audio.
  const duration = track?.duration ?? speechDuration(text);
  const durationRef = useRef(duration);
  useLayoutEffect(() => {
    durationRef.current = duration;
  }, [duration]);

  const rememberPosition = useCallback((next: number) => {
    const clamped = Math.max(0, Math.min(1, next));
    positionRef.current = clamped;
    setPosition(clamped);
  }, []);

  const stop = useCallback(() => {
    runRef.current += 1;
    speechOutput.stop(playbackOwnerRef.current);
    setSpeaking(false);
  }, []);

  const play = useCallback(
    (position?: number) => {
      const requested = position === undefined ? positionRef.current : position;
      const from = requested >= 0.995 ? 0 : requested;
      const spoken = speechFrom(text, from);
      const run = runRef.current + 1;
      runRef.current = run;
      speechOutput.stop();
      fromRef.current = from;
      measuredRef.current = false;
      rememberPosition(from);
      startedAtRef.current = performance.now() - from * durationRef.current * 1000;
      setError(null);
      setSpeaking(true);
      void speechOutput
        .speak(
          spoken,
          {
            // Only a run that speaks the WHOLE reply may draw the whole reply: audio for
            // a tail is the shape of that tail, and the bars are a claim about samples.
            onTrack: (measured) => {
              if (runRef.current !== run || from > 0) return;
              setTrack(measured);
            },
            onProgress: (seconds) => {
              if (runRef.current !== run) return;
              measuredRef.current = true;
              rememberPosition(fromRef.current + seconds / durationRef.current);
            },
          },
          playbackOwnerRef.current,
        )
        .then(() => {
          if (runRef.current === run) rememberPosition(1);
        })
        .catch((cause: unknown) => {
          if (runRef.current === run) setError((cause as Error).message);
        })
        .finally(() => {
          if (runRef.current === run) setSpeaking(false);
        });
    },
    [text, rememberPosition],
  );

  useEffect(() => {
    if (!speaking) return;
    const timer = window.setInterval(() => {
      // The device engine reports nothing, so the position is estimated until real
      // audio starts reporting its own clock - and then never again.
      if (measuredRef.current) return;
      rememberPosition(
        Math.min(0.995, (performance.now() - startedAtRef.current) / (duration * 1000)),
      );
    }, 200);
    return () => window.clearInterval(timer);
  }, [duration, speaking, rememberPosition]);

  useEffect(() => () => stop(), [stop]);

  const seek = (next: number) => {
    rememberPosition(next);
    if (speaking) play(next);
  };
  const language = /[ąćęłńóśźż]/i.test(text) ? 'pl' : 'en';

  return (
    <div className="my-(--layout-sm)">
      {/* The name stands OUTSIDE the frame, over its top-left corner. Inside it, a
          word competed with the very thing it names: the block IS the transport —
          one row of wave and clock — and the reader opens it for the text, so the
          name is the app's field caption, caps at chip size, and keeps its chevron
          because it still opens something. */}
      <CollapsibleTrigger open={open} variant="caption" onClick={() => setOpen((was) => !was)}>
        Transcript
      </CollapsibleTrigger>
      <section className="border border-edge-strong bg-panel">
        {/* ONE band, and everything the reader can PRESS rides in it. The transport
            LEADS the row: the gesture comes before the shape it moves, and the clock
            it produces ends the row. */}
        <div
          data-speech-header
          className="flex min-h-12 items-center gap-(--layout-gap) pl-(--layout-xs) pr-(--layout-control) mouse:min-h-9"
        >
          <Button
            size="icon"
            aria-label={speaking ? 'Pause' : 'Play'}
            variant="ghost"
            onClick={() => (speaking ? stop() : play())}
          >
            {speaking ? <PauseIcon /> : <PlayIcon />}
          </Button>
          <AudioWaveform
            className="flex-1"
            peaks={track?.peaks ?? []}
            value={position}
            label="Speech position"
            onSeek={seek}
          />
          <span className="shrink-0 face-app type-trace-badge figures-table text-dialog-hint">
            {speechTime(position * duration)}
            <span className="hidden sm:inline"> / {speechTime(duration)}</span>
          </span>
        </div>
        <CollapsibleContent open={open}>
          <div className="border-t border-edge">
            <p
              lang={language}
              className={`${PROSE} px-(--layout-control) py-(--layout-control) type-transcript text-dialog-foreground`}
            >
              {text}
            </p>
            {error && <p className="px-(--layout-control) pb-(--layout-sm) face-app type-trace-caption text-err">{error}</p>}
          </div>
        </CollapsibleContent>
      </section>
    </div>
  );
}

function errorText(value: unknown): string | undefined {
  if (typeof value !== 'string') return undefined;
  const text = value.trim();
  return text || undefined;
}

function providerAttemptText(value: unknown): string | undefined {
  if (value == null || typeof value !== 'object' || Array.isArray(value)) {
    return undefined;
  }
  const attempt = value as Record<string, unknown>;
  const provider = errorText(attempt.provider);
  const model = errorText(attempt.model);
  const status =
    typeof attempt.status === 'number' || typeof attempt.status === 'string'
      ? String(attempt.status).trim()
      : '';
  const reason = errorText(attempt.reason);
  const route = [provider, model].filter(Boolean).join('/');
  const verdict = [status, reason].filter(Boolean).join(' ');
  return [route, verdict].filter(Boolean).join(': ') || undefined;
}

type ErrorBlock = Extract<ContentBlock, { type: 'error' }>;

/** One failure, with the human decision first and machine evidence on demand. */
function failureDetails(block: ErrorBlock) {
  const structuredTitle = errorText(block.title);
  const title = structuredTitle ?? 'Turn failed';
  const explanation = structuredTitle ? errorText(block.explanation) : errorText(block.message);
  const nextStep = errorText(block.next_step);
  const provider = errorText(block.provider);
  const requestId = errorText(block.request_id);
  const logId = errorText(block.log_id);
  const status = typeof block.status === 'number' ? String(block.status) : undefined;
  const attempts = (block.attempts ?? [])
    .map(providerAttemptText)
    .filter((one): one is string => Boolean(one));
  const code = errorText(block.code);
  const body = errorText(block.body);
  const hasFacts = Boolean(status || provider || requestId || logId);
  const hasDiagnostics = Boolean(code || attempts.length > 0 || body);
  const providerLabel = block.kind === 'unroutable' ? 'Route' : 'Provider';
  const headingId = `failure-${block.id}`;

  return {
    title, explanation, nextStep, provider, requestId, logId, status, attempts, code, body,
    hasFacts, hasDiagnostics, providerLabel, headingId,
  };
}

export function ErrorBlockCard({ block }: { block: ErrorBlock }) {
  const [diagnosticsOpen, setDiagnosticsOpen] = useState(false);
  useHoldChunk(diagnosticsOpen);
  const manageProviders = useContext(ProviderSettingsContext);
  const {
    title, explanation, nextStep, provider, requestId, logId, status, attempts, code, body,
    hasFacts, hasDiagnostics, providerLabel, headingId,
  } = failureDetails(block);

  return (
    <section
      role="alert"
      aria-labelledby={headingId}
      className="my-(--layout-md) border-l border-warn-edge bg-warn-surface text-answer-foreground"
    >
      <div className="flex items-start gap-(--layout-control) px-(--layout-md) py-(--layout-md)">
        <span aria-hidden="true" className="mt-(--layout-hairline) shrink-0 text-err">
          <AlertIcon />
        </span>
        <div className="min-w-0">
          <h3 id={headingId} className="type-trace-copy emphasis-heading text-err">
            {title}
          </h3>
          {explanation && (
            <p className={`${PROSE} mt-(--layout-xs) type-trace-copy text-answer-foreground`}>{explanation}</p>
          )}
        </div>
      </div>

      {nextStep && (
        <div className="border-t border-edge px-(--layout-md) py-(--layout-control)">
          <p className={`${PROSE} type-trace-copy emphasis-label text-answer-foreground`}>{nextStep}</p>
        </div>
      )}

      {block.kind === 'auth' && manageProviders && (
        <div className="px-(--layout-md) pb-(--layout-md)">
          <Button variant="default" size="sm" onClick={() => manageProviders(provider)}>
            Sign in
          </Button>
        </div>
      )}

      {hasFacts && (
        <dl className="flex flex-wrap gap-x-(--layout-xl) gap-y-(--layout-xs) border-t border-edge px-(--layout-md) py-(--layout-sm) face-app type-trace-caption">
          {status && (
            <div>
              <dt className="inline text-dialog-hint">HTTP</dt>{' '}
              <dd className="inline emphasis-heading text-err">{status}</dd>
            </div>
          )}
          {provider && (
            <div>
              <dt className="inline text-dialog-hint">{providerLabel}</dt>{' '}
              <dd className="inline">{provider}</dd>
            </div>
          )}
          {requestId && (
            <div className="min-w-0">
              <dt className="inline text-dialog-hint">Request</dt>{' '}
              <dd className="inline break-all">{requestId}</dd>
            </div>
          )}
          {logId && (
            <div className="min-w-0">
              <dt className="inline text-dialog-hint">Log id</dt>{' '}
              <dd className="inline break-all">{logId}</dd>
            </div>
          )}
        </dl>
      )}

      {hasDiagnostics && (
        <div className="border-t border-edge px-(--layout-xs)">
          <CollapsibleTrigger
            open={diagnosticsOpen}
            variant="caption"
            data-search-toggle
            onClick={() => setDiagnosticsOpen((open) => !open)}
          >
            Diagnostics
          </CollapsibleTrigger>
          <CollapsibleContent open={diagnosticsOpen}>
            <div className="space-y-(--layout-sm) px-(--layout-sm) pb-(--layout-md) face-app type-trace-caption text-dialog-hint">
              {code && (
                <p>
                  Error code <span className="text-err">{code}</span>
                </p>
              )}
              {attempts.length > 0 && (
                <div>
                  <p className="emphasis-heading casing-heading spacing-label">Providers tried</p>
                  <ul className="mt-(--layout-xs) grid gap-(--layout-hairline)">
                    {attempts.map((attempt, index) => (
                      <li
                        key={`${index}-${attempt}`}
                        className="break-words text-answer-foreground"
                      >
                        {attempt}
                      </li>
                    ))}
                  </ul>
                </div>
              )}
              {body && (
                <div>
                  <p className="emphasis-heading casing-heading spacing-label">Provider response</p>
                  <pre className="mt-(--layout-xs) whitespace-pre-wrap break-words text-answer-foreground">
                    {body}
                  </pre>
                </div>
              )}
            </div>
          </CollapsibleContent>
        </div>
      )}
    </section>
  );
}
function BlockResult({ block }: { block: ContentBlock }) {
  switch (block.type) {
    case 'tool': {
      const output = block.output == null ? '' : jsonText(block.output);
      const status = typeof block.status === 'string' ? block.status.trim() : '';
      const stdout = [status, output].filter(Boolean).join('\n');
      const error = block.error == null ? undefined : errorText(block.error) ?? jsonText(block.error);
      const call: HeldBlock = {
        id: block.id,
        index: 0,
        status: error === undefined ? 'done' : 'failed',
        op: block.tool ?? undefined,
        stdout: stdout || undefined,
        error,
      };
      return <ToolCard block={call} searchPart={block.id} />;
    }
    case 'error':
      return <ErrorBlockCard block={block} />;
    case 'attachment':
      return (
        <div className="my-(--layout-sm) flex w-fit items-center gap-(--layout-compact) border border-field-edge bg-panel px-(--layout-control) py-(--layout-compact) face-app type-trace-caption text-dialog-foreground">
          <ArrowOutIcon />
          <span className="min-w-0 truncate">{block.name ?? 'Attachment'}</span>
          <small className="text-dialog-hint">{block.media_type}</small>
        </div>
      );
    case 'notice':
      return (
        <div className="my-(--layout-sm) border border-edge-strong bg-panel px-(--layout-control) py-(--layout-sm) face-app type-trace-caption text-dialog-hint">
          {block.message}
        </div>
      );
    default:
      return null;
  }
}

export const ContentBlockView = memo(function ContentBlockView({
  block,
  streaming,
  onOpenAttachment,
  searchText,
}: {
  block: ContentBlock;
  streaming?: boolean;
  onOpenAttachment?: OpenAttachment;
  /** Find in transcript searches this block: the answer, not a tool's output. */
  searchText?: boolean;
}) {
  const text = searchText ? '' : undefined;
  switch (block.type) {
    case 'prose':
    case 'visual':
      return block.markdown ? (
        <Markdown streaming={streaming} searchPart={block.id} searchText={searchText && block.type === 'prose'} onOpenAttachment={onOpenAttachment}>{block.markdown}</Markdown>
      ) : null;
    case 'conversation':
      return block.text ? <p data-search-parts={block.id} data-search-text={text} className="whitespace-pre-wrap break-words">{block.text}</p> : null;
    case 'speech':
      return block.text ? <div data-search-parts={block.id} data-search-text={text} className="contents"><SpeechBlock text={block.text} /></div> : null;
    case 'code':
      return (
        <Markdown searchPart={block.id} onOpenAttachment={onOpenAttachment}>
          {fenced(block.text ?? '', block.language ?? '')}
        </Markdown>
      );
    case 'reasoning':
      return block.text ? <ThinkingBand searchPart={block.id}>{block.text}</ThinkingBand> : null;
    default:
      return <BlockResult block={block} />;
  }
});

function runningTurnPhase(turn: HeldTurn, agentName: string): string {
  const count = turn.revisions.length;
  const request = (turn.request ?? '').trim();
  if (count === 0) {
    if (turn.request_kind === 'council') return `${agentName} received a Council message`;
    if (request.startsWith('!&')) return `${agentName} is starting a command`;
    if (request.startsWith('!')) return `${agentName} is running a command`;
    if (request.startsWith('/')) return `${agentName} is running: ${request.split(/\s+/, 1)[0]}`;
    return `${agentName} is waiting for an update`;
  }
  if (turn.steps.at(-1)?.error != null) return `${agentName} is retrying`;
  // Persisted reasoning and blocks cannot identify what the live turn is doing now.
  return `${agentName} is working`;
}

/** The line under a ticking phase: the wait of the model, else the busy Python block. */
function waitDetail(now: number, wait?: ProviderWait, busy?: BlockBusy): string | null {
  if (wait) return providerWaitDetail(wait, now);
  return busy ? blockBusyDetail(busy, now) : null;
}

/**
 * The phase line under a turn that has not answered yet.
 *
 * `still` is the same line with the shimmer and the clock taken off: the screen
 * has stopped FOLLOWING this turn (see `settled`), which is never a reason to
 * stop SAYING what it is. Silence there is what put a bare "Vis" — no phase, no
 * clock, no trace — under a message that had just been sent.
 */
export function TurnPhaseLine({
  docked = false,
  phase,
  iteration,
  startedAt,
  wait,
  busy,
  still = false,
  terminal = false,
}: {
  docked?: boolean;
  phase: string;
  /** The model step of the turn, shown before the clock. */
  iteration?: number;
  /** When the work in `phase` began. Without it the slot carries NO clock. */
  startedAt?: number;
  /** The silence of the model under a ticking phase: how long, and what Svar does next. */
  wait?: ProviderWait;
  /** A Python block under a ticking phase: how long without a tool call, and when it stops. */
  busy?: BlockBusy;
  still?: boolean;
  /** A final phase keeps the same slot but has no in-progress punctuation. */
  terminal?: boolean;
}) {
  const ticking = !still && !terminal;
  // The shared clock renders this line once a second, together with the other clocks.
  const now = useClock(ticking && startedAt !== undefined);

  // A phase with no start is a WAIT, not a run. The slot that says a finished turn
  // is being fetched used to print the whole turn's clock: "Loading latest
  // changes... 137m 42s", over an answer that had been on the screen for hours.
  const elapsed = startedAt === undefined ? null : waitClock(now - startedAt);

  return (
    <>
      <div
        className={`${docked ? '' : terminal ? 'mt-(--layout-xs)' : 'mt-(--layout-xl)'} flex select-none items-center gap-(--layout-gap) ${FOOTER_TITLE} text-vis-message`}
        aria-hidden="true"
      >
        <span className={cn('min-w-0 truncate', ticking && 'shimmer-text')}>
          {phase}
          {terminal ? null : '...'}
        </span>
        <PhaseMeta iteration={terminal ? undefined : iteration} time={ticking ? elapsed : null} />
      </div>
      {ticking && (wait || busy) ? (
        <div
          className="mt-(--layout-xs) select-none truncate whitespace-nowrap face-app type-trace-detail text-footer-muted"
          aria-hidden="true"
        >
          {waitDetail(now, wait, busy)}
        </div>
      ) : null}
      <span className="sr-only select-none" role="status">
        {phase}
      </span>
    </>
  );
}

// A turn is armed only once its size has HELD STILL for this long. A freshly
// mounted turn paints its prose before its code blocks, pictures and tables
// land, and a skip armed on that halfway height freezes the turn there: the
// content keeps arriving into a subtree WebKit is no longer laying out, so
// nothing reports the change. Measured on the simulator, arming on first sight:
// a 24-turn transcript that really stands 443 315 px measured 100 701 px.
const PAINT_SKIP_QUIET_MS = 400;

// Keep the observed turn and one neighbor on each side warm; IntersectionObserver avoids
// forced layout on the scroll path.
const PAINT_SKIP_NEAR_MARGIN = '100%';

/** Find and cache the transcript scroller used as the observer root. */
const boxScrollers = new WeakMap<Element, Element | null>();

function scrollerOf(box: Element): Element | null {
  const wrapper = box.parentElement;
  if (!wrapper) return null;
  if (boxScrollers.has(wrapper)) return boxScrollers.get(wrapper) ?? null;
  // The transcript names its scroller. Each turn has its own wrapper, and the style
  // walk below forced a style recalculation for each turn while a session opened.
  let scroller: Element | null = wrapper.closest('[data-keeps-reading-position]');
  if (!scroller && typeof window !== 'undefined') {
    for (let parent: Element | null = wrapper; parent; parent = parent.parentElement) {
      const overflow = window.getComputedStyle(parent).overflowY;
      if (overflow === 'auto' || overflow === 'scroll') {
        scroller = parent;
        break;
      }
    }
  }
  boxScrollers.set(wrapper, scroller);
  return scroller;
}

type PaintSkipReport = (near: boolean | 'reveal') => void;

/** Track visibility and warm neighbors for all turns sharing one scroller. */
type Neighbourhood = {
  observer: IntersectionObserver;
  /** Every turn of this scroller, and whether the band can see it. */
  seen: Map<Element, boolean>;
  /** What each turn was last told, so nothing is told it twice. */
  told: Map<Element, boolean>;
  report: Map<Element, PaintSkipReport>;
  /** Outermost boxes, including live owners that never skip themselves. */
  roots: Element[] | null;
  /** The turns top to bottom, from the last sort; new turns wait at the end. */
  order: Element[];
  /** The turns grouped by the turn that holds them, or null after a turn came or went. */
  groups: Element[][] | null;
  /** A settle is queued for the end of this task. */
  queued: boolean;
  /** The targets the observer has now. */
  watched: Set<Element>;
  /** The turn that holds each part, by markup. */
  ownerOf: Map<Element, Element>;
  /** The parts of each turn. */
  parts: Map<Element, Set<Element>>;
  /** Parts placed at the end of the commit, once their turn has registered. */
  unplaced: Set<Element>;
};

const scrollerNeighbourhoods = new WeakMap<Element, Neighbourhood>();
let windowNeighbourhood: Neighbourhood | null = null;

/** The turns of one scroller, top to bottom. */
function inDocumentOrder(boxes: Element[]): Element[] {
  return boxes.sort((a, b) =>
    a.compareDocumentPosition(b) & Node.DOCUMENT_POSITION_FOLLOWING ? -1 : 1,
  );
}

/**
 * The turns grouped as siblings, cached until a turn comes or goes. A stream changes what
 * the band sees many times a second, and sorting every turn by DOM position each time was
 * most of the main thread while a long transcript streamed. The last order is kept and new
 * turns are appended, so the sort meets an almost sorted list and compares about once a turn.
 */
function siblingGroups(hood: Neighbourhood): Element[][] {
  if (hood.groups) return hood.groups;
  hood.order = inDocumentOrder(hood.order.filter((box) => hood.seen.has(box)));
  // Neighbours are siblings: the steps of one turn, or the turns. Else the turn above the
  // one on screen had the last step of that turn as its neighbour, and stayed skipped.
  const siblings = new Map<Element | null, Element[]>();
  for (const box of hood.order) {
    let owner = box.parentElement;
    while (owner && !hood.seen.has(owner)) owner = owner.parentElement;
    const group = siblings.get(owner);
    if (group) group.push(box);
    else siblings.set(owner, [box]);
  }
  hood.groups = [...siblings.values()];
  return hood.groups;
}

function settle(hood: Neighbourhood): void {
  hood.queued = false;
  const warm = new Set<Element>();
  for (const group of siblingGroups(hood)) {
    group.forEach((box, at) => {
      if (!hood.seen.get(box)) return;
      const before = group[at - 1];
      const after = group[at + 1];
      warm.add(box);
      if (before) warm.add(before);
      if (after) warm.add(after);
    });
  }
  for (const box of hood.order) {
    const near = warm.has(box);
    if (hood.told.get(box) === near) continue;
    hood.told.set(box, near);
    hood.report.get(box)?.(near);
  }
}

/** Reveal the destination before paint, rather than waiting for the observer and its next frame. */
function revealOnScroll(root: Element, hood: Neighbourhood): void {
  let lastTop = root.scrollTop;
  root.addEventListener('scroll', () => {
    const top = root.scrollTop;
    const delta = top - lastTop;
    lastTop = top;
    // The observer's 100% margin is one root width on every side. A small
    // scroll stays inside that band and needs no synchronous walk.
    const distance = Math.abs(delta);
    if (isViewportRotating()) return;
    const port = root.getBoundingClientRect();
    // Scroll events precede animation callbacks. Keep the next step of a fling warm as
    // well. Cap the extra work so an outline jump does not reveal the whole transcript.
    const ahead = Math.min(distance, port.height * 3);
    const low = port.top - (delta < 0 ? ahead : 0);
    const high = port.bottom + (delta > 0 ? ahead : 0);
    mountLandingChunks(root, low, high);
    if (distance <= root.clientWidth) return;
    hood.roots ??= [...new Set([...hood.seen.keys(), ...hood.parts.keys()])]
      .filter((box) => !hood.ownerOf.has(box));
    let level = hood.roots;
    while (level.length) {
      const visible = level.filter((box) => {
        const rect = box.getBoundingClientRect();
        return rect.bottom > low && rect.top < high;
      });
      // A skipped parent's children have no layout. Drop skips in a batch before
      // reading the next level, so we never read a child's placeholder position.
      for (const box of visible) hood.report.get(box)?.('reveal');
      level = visible.flatMap((box) => [...(hood.parts.get(box) ?? [])]);
    }
  }, { passive: true });
}

function neighbourhoodFor(root: Element | null): Neighbourhood | null {
  if (typeof IntersectionObserver === 'undefined') return null;
  const known = root ? scrollerNeighbourhoods.get(root) : windowNeighbourhood;
  if (known) return known;
  const seen = new Map<Element, boolean>();
  const told = new Map<Element, boolean>();
  const report: Neighbourhood['report'] = new Map();
  const observer = new IntersectionObserver(
    (entries) => {
      const moved: Element[] = [];
      for (const entry of entries) {
        const box = entry.target;
        if (!hood.watched.has(box) || !seen.has(box)) continue;
        if (seen.get(box) !== entry.isIntersecting && hood.parts.has(box)) moved.push(box);
        seen.set(box, entry.isIntersecting);
      }
      for (const owner of moved) {
        for (const part of hood.parts.get(owner) ?? []) placePart(hood, part);
      }
      settle(hood);
    },
    { root, rootMargin: PAINT_SKIP_NEAR_MARGIN },
  );
  const hood: Neighbourhood = {
    observer, seen, told, report, roots: null, order: [], groups: null, queued: false,
    watched: new Set(), ownerOf: new Map(), parts: new Map(), unplaced: new Set(),
  };
  if (root) {
    scrollerNeighbourhoods.set(root, hood);
    if (root.hasAttribute('data-keeps-reading-position')) revealOnScroll(root, hood);
  } else windowNeighbourhood = hood;
  return hood;
}

/**
 * Report whether the reader has this turn in hand: inside the band, or beside
 * a turn that is. Nothing is reported until the observer's first answer, so a
 * turn counts as far away until proven otherwise — that answer lands frames
 * before the quiet period the skip waits out, and warmth gates nothing but
 * arming.
 */
function watch(hood: Neighbourhood, box: Element): void {
  if (hood.watched.has(box)) return;
  hood.watched.add(box);
  hood.observer.observe(box);
}

function unwatch(hood: Neighbourhood, box: Element): void {
  if (hood.watched.delete(box)) hood.observer.unobserve(box);
}

/**
 * A part lies inside its turn, and both use one root and one margin: while the turn is
 * outside the band, so is the part. The observer then follows only the turn. Measured in
 * Chromium on 2 000 turns, every part watched on every frame was the largest main-thread cost.
 * Returns true when the part stopped being seen.
 */
function placePart(hood: Neighbourhood, part: Element): boolean {
  const owner = hood.ownerOf.get(part);
  if (!owner || !hood.seen.has(owner) || hood.seen.get(owner)) {
    watch(hood, part);
    unparkBox(part);
    return false;
  }
  unwatch(hood, part);
  parkBox(part);
  const was = hood.seen.get(part);
  hood.seen.set(part, false);
  // A turn of a chunk that left the band takes its own parts out with it.
  let lost = was === true;
  for (const inner of hood.parts.get(part) ?? []) if (placePart(hood, inner)) lost = true;
  return lost;
}

/** Place the parts of this commit after every turn of it has registered. */
function queuePlacement(hood: Neighbourhood, parts: Iterable<Element>): void {
  const wasEmpty = hood.unplaced.size === 0;
  for (const part of parts) hood.unplaced.add(part);
  if (!wasEmpty || hood.unplaced.size === 0) return;
  queueMicrotask(() => {
    let lost = false;
    for (const part of hood.unplaced) {
      if (hood.seen.has(part) && placePart(hood, part)) lost = true;
    }
    hood.unplaced.clear();
    if (lost) settle(hood);
  });
}

function observeNear(box: Element, report: PaintSkipReport): () => void {
  const hood = neighbourhoodFor(scrollerOf(box));
  if (!hood) return () => {};
  if (!hood.seen.has(box)) hood.order.push(box);
  hood.seen.set(box, false);
  hood.report.set(box, report);
  hood.groups = null;
  hood.roots = null;
  // A part registers before its turn, and a turn before its chunk: layout effects run
  // from the leaves up.
  const owner = box.parentElement?.closest('[data-transcript-message], [data-turn-chunk]');
  if (owner) {
    hood.ownerOf.set(box, owner);
    const parts = hood.parts.get(owner);
    if (parts) parts.add(box);
    else hood.parts.set(owner, new Set([box]));
    queuePlacement(hood, [box]);
  } else {
    watch(hood, box);
  }
  const ownParts = hood.parts.get(box);
  if (ownParts) queuePlacement(hood, ownParts);
  return () => {
    unwatch(hood, box);
    hood.seen.delete(box);
    hood.told.delete(box);
    hood.report.delete(box);
    hood.groups = null;
    hood.roots = null;
    if (owner) {
      const parts = hood.parts.get(owner);
      parts?.delete(box);
      if (parts?.size === 0) hood.parts.delete(owner);
      hood.ownerOf.delete(box);
    }
    // A turn that goes while its parts stay leaves them to the observer.
    const left = hood.parts.get(box);
    if (left) queuePlacement(hood, left);
    // A page of turns unmounts in one commit: settle once for all of them, not once each.
    if (hood.queued) return;
    hood.queued = true;
    queueMicrotask(() => settle(hood));
  };
}
/**
 * Arm paint skipping only for a stable, measured, finished turn. Width, mutations, media
 * loads or size mismatches disarm it before remeasurement. `flow-root` keeps geometry
 * identical across the switch, and nearby turns remain warm before reveal.
 */
/**
 * The armed size of each turn whose chunk emptied while it was skipped, by turn id. The
 * turn comes back skipped at this size, as it stood before: the chunk that a fling mounts
 * ahead of the reader is then not laid out, and is not measured again over the quiet
 * period. Measured on 2 000 turns, each remounted chunk otherwise laid out all its turns
 * in the scroll that mounted it.
 */
const rememberedSkips = new Map<string, { width: number; height: number }>();
/** The armed size of each mounted box, and the key it is remembered by. */
const armedSizes = new WeakMap<Element, { width: number; height: number }>();
const skipKeys = new WeakMap<Element, string>();

/** Keep the armed size of each turn in `box`, which is about to empty. */
function rememberSkips(box: Element): void {
  for (const article of Array.from(box.querySelectorAll('[data-transcript-message]'))) {
    const key = skipKeys.get(article);
    const size = armedSizes.get(article);
    if (key !== undefined && size) rememberedSkips.set(key, size);
  }
}

function observeTurnContent(box: HTMLElement, unarm: () => void) {
  // Attributes are left out on purpose: arming writes two of this box's
  // own, and a turn nobody is painting is a turn nobody can toggle. A
  // picture that finishes loading mutates no DOM at all, so its `load`
  // is caught on the way through instead.
  const content = new MutationObserver(unarm);
  content.observe(box, {
    subtree: true,
    childList: true,
    characterData: true,
  });
  box.addEventListener('load', unarm, true);
  return () => {
    content.disconnect();
    box.removeEventListener('load', unarm, true);
  };
}

function useMeasuredPaintSkip(live: boolean, memoryKey?: string) {
  const ref = useRef<HTMLElement | null>(null);

  useLayoutEffect(() => {
    const box = ref.current;
    if (!box) return;
    watchSkipStates();

    type Size = { width: number; height: number };
    /** The size the skip is armed with, or null while the turn is still open. */
    let armed: Size | null = null;
    /** The last size seen unarmed, and when this size was first seen. */
    let seen: (Size & { at: number }) | null = null;
    /** The width reported under an ARMED skip while it was still moving, and when. */
    let moving: { width: number; at: number } | null = null;
    const recheck = createTimer();
    let stopWatching: (() => void) | null = null;

    /** True while this turn is within a screenful of what the reader sees. */
    let near = false;

    const same = (a: Size, b: Size) =>
      Math.abs(a.width - b.width) < 0.5 && Math.abs(a.height - b.height) < 0.5;

    /** Look again after the quiet period: nothing else will report stillness. */
    const soon = () => {
      if (recheck.pending || typeof window === 'undefined') return;
      recheck.schedule(() => {
        scheduleBoxes([box]);
      }, PAINT_SKIP_QUIET_MS);
    };

    const unwatch = () => {
      stopWatching?.();
      stopWatching = null;
    };

    const drop = () => {
      unwatch();
      armed = null;
      armedSizes.delete(box);
      seen = null;
      moving = null;
      box.style.contentVisibility = '';
      box.style.containIntrinsicSize = '';
    };

    /** Something moved under the skip: measure the turn again, from scratch. */
    const unarm = () => {
      if (!armed) return;
      drop();
      scheduleBoxes([box]);
    };

    const watchContent = () => {
      if (stopWatching || typeof MutationObserver === 'undefined') return;
      stopWatching = observeTurnContent(box, unarm);
    };

    if (live) {
      drop();
      if (memoryKey !== undefined) rememberedSkips.delete(memoryKey);
      return;
    }

    if (memoryKey !== undefined) skipKeys.set(box, memoryKey);
    const remembered = memoryKey === undefined ? undefined : rememberedSkips.get(memoryKey);
    if (remembered) {
      rememberedSkips.delete(memoryKey!);
      armed = remembered;
      armedSizes.set(box, remembered);
      box.style.containIntrinsicSize = `auto ${remembered.width}px auto ${remembered.height}px`;
      box.style.contentVisibility = 'auto';
      watchContent();
    }

    const measure = () => {
      const width = box.offsetWidth;

      // The reader's own neighbourhood is never skipped, and a turn that walked
      // into it gives its skip back: from here it is one reveal away, and a
      // reveal is not a moment to be laying a turn out in.
      if (near) {
        if (!armed && !seen) return;
        return drop;
      }

      if (isPaintSkipped(box)) {
        // Everything a skipped turn reports is the placeholder it was given —
        // except the WIDTH, which is still the layout's own answer.
        if (!armed || Math.abs(width - armed.width) < 0.5) {
          moving = null;
          return;
        }
        // A width still MOVING is not a width to measure at. The desk rail rides off
        // its seam over a fifth of a second, and dropping the skip on the first frame
        // of that ride puts every turn in the session back into layout for the rest
        // of it — and hands the transcript's height, which the placeholders were
        // holding up, back a frame at a time under the reader's thumb. The
        // placeholder stands until the width comes to rest.
        if (!moving || Math.abs(moving.width - width) >= 0.5) {
          moving = { width, at: Date.now() };
          soon();
          return;
        }
        if (Date.now() - moving.at < PAINT_SKIP_QUIET_MS) {
          soon();
          return;
        }
        return () => {
          drop();
          scheduleBoxes([box]);
        };
      }

      const height = box.getBoundingClientRect().height;
      // 0 is "not laid out" — a detached or hidden subtree — never "empty".
      if (height <= 0) return;
      const size = { width, height };

      if (armed) {
        if (same(armed, size)) return;
        return () => {
          drop();
          scheduleBoxes([box]);
        };
      }

      if (!seen || !same(seen, size)) {
        seen = { ...size, at: Date.now() };
        soon();
        return;
      }
      if (Date.now() - seen.at < PAINT_SKIP_QUIET_MS) {
        soon();
        return;
      }
      return () => {
        armed = size;
        armedSizes.set(box, size);
        // The one-size shorthand applies the tall turn's HEIGHT to both axes. An
        // off-screen 20 000 px turn then advertises a 20 000 px intrinsic WIDTH,
        // widening the transcript until the whole app is rendered as a thin strip.
        box.style.containIntrinsicSize = `auto ${width}px auto ${height}px`;
        box.style.contentVisibility = 'auto';
        watchContent();
      };
    };

    const unwatchNear = observeNear(box, (change) => {
      if (change === 'reveal') return unarm();
      if (change === near) return;
      near = change;
      scheduleBoxes([box]);
    });

    const stop = observeBox(box, measure);
    scheduleBoxes([box]);
    return () => {
      recheck.cancel();
      stop();
      unwatchNear();
      drop();
    };
  }, [live, memoryKey]);

  return ref;
}

/**
 * How far around the screen a chunk keeps its turns mounted. Out of this band a chunk
 * stands empty at its measured height, so the turns a session has shown do not stay in
 * memory: measured on 2 000 turns, 97% of the heap was the DOM, styles and fibers of
 * turns nobody looked at.
 */
// A compositor fling can advance by several screens before JS sees a scroll.
const CHUNK_MOUNT_MARGIN_PX = 9000;
const CHUNK_MOUNT_MARGIN = `${CHUNK_MOUNT_MARGIN_PX}px 0px`;
/** The mean height of a settled turn, for a turn that was never measured. */
let turnHeightGuess = 240;
let settledTurns = 0;
/** The height of each settled turn, by turn id. */
const turnHeights = new Map<string, number>();

/**
 * Remember the height of a settled turn. Only a turn whose paint skip is armed counts: it
 * kept one size over the quiet period. Measured on the iOS simulator, a chunk that a fling
 * mounted and dropped within a few frames held turns that had drawn only their newest
 * steps, about 30 px each against 370 px whole. Learned from them, 2 000 turns stood in
 * 17 000 px, every placeholder came into the band at once and 1 100 turns mounted in one
 * frame of 800 ms.
 */
function rememberTurnHeight(id: string, height: number): void {
  if (!Number.isFinite(height) || height <= 0) return;
  const known = turnHeights.get(id);
  if (known === undefined) {
    settledTurns += 1;
    turnHeightGuess += (height - turnHeightGuess) / settledTurns;
  }
  turnHeights.set(id, height);
}

/** The height a turn stands for while it is not drawn. */
function turnHeightOf(id: string): number {
  return turnHeights.get(id) ?? turnHeightGuess;
}

/** A turn row whose answer kept its size over the quiet period. */
function isSettledRow(row: HTMLElement): boolean {
  const answer = row.lastElementChild;
  return answer instanceof HTMLElement && answer.style.contentVisibility === 'auto' &&
    !row.querySelector('[data-trace-ramping], [data-earlier-steps]');
}

/**
 * The height an emptied chunk keeps. An armed chunk kept its size over the quiet period,
 * so its own size holds. Else each turn counts once settled; a turn still growing counts
 * at least the height it is known or guessed to have.
 */
function chunkHeight(box: HTMLElement, measured: number): number {
  let estimate = 0;
  for (const row of Array.from(box.children as HTMLCollectionOf<HTMLElement>)) {
    const id = row.dataset.turnId;
    if (id === undefined) continue;
    const height = row.getBoundingClientRect().height;
    if (isSettledRow(row)) {
      rememberTurnHeight(id, height);
      estimate += height;
      continue;
    }
    // A turn still growing teaches the guess nothing, but it is at least this tall: a
    // placeholder that is too tall costs a scrollbar step, one too short mounts chunks
    // by the dozen.
    estimate += Math.max(height, turnHeightOf(id));
  }
  // A guessed fraction carries arbitrary rounding into every later row. Only a
  // measured chunk may put the following rows on a fractional pixel.
  return estimate <= measured ? measured : Math.ceil(estimate);
}

/** True while the reader has focus, a selection or an open disclosure in `box`. */
function holdsReader(box: Element): boolean {
  if (typeof document === 'undefined') return false;
  const active = document.activeElement;
  if (active && active !== document.body && box.contains(active)) return true;
  const selection = document.getSelection();
  if (selection && !selection.isCollapsed && selection.rangeCount > 0) {
    const range = selection.getRangeAt(0);
    if (range.intersectsNode(box)) return true;
  }
  if (box.querySelector('details[open], [contenteditable=true]')) return true;
  return Array.from(box.querySelectorAll('input, textarea, select')).some((control) => {
    if (control instanceof HTMLInputElement)
      return control.value !== control.defaultValue || control.checked !== control.defaultChecked;
    if (control instanceof HTMLTextAreaElement) return control.value !== control.defaultValue;
    if (!(control instanceof HTMLSelectElement)) return false;
    const options = [...control.options];
    const implicit = !control.multiple && !options.some((option) => option.defaultSelected);
    return options.some((option, index) => option.selected !== (option.defaultSelected || (implicit && index === 0)));
  });
}

/** `distance` is how far the chunk stands from the screen, when the observer knows it. */
type ChunkReport = (near: boolean, distance?: number) => void;
const chunkReports = new WeakMap<Element, ChunkReport>();

/** A fling can outrun the observer. Mount the destination before this scroll paints. */
function mountLandingChunks(root: Element, low: number, high: number): void {
  const column = root.querySelector(':scope > .transcript-column') ?? root;
  const empty = Array.from(column.children).filter((chunk) => chunk.hasAttribute('data-empty-turn-chunk'));
  const port = root.getBoundingClientRect();
  while (empty.length) {
    const landing = empty.filter((chunk) => {
      const rect = chunk.getBoundingClientRect();
      return rect.bottom > low && rect.top < high;
    });
    if (!landing.length) break;
    flushSync(() => {
      for (const chunk of landing) chunkReports.get(chunk)?.(true);
    });
    // Real heights may expose a new hole, but don't chase the lookahead band.
    low = port.top;
    high = port.bottom;
    for (const chunk of landing) empty.splice(empty.indexOf(chunk), 1);
  }
}
const chunkObservers = new WeakMap<Element, IntersectionObserver>();
let windowChunkObserver: IntersectionObserver | null = null;

/** How long a scroller must stand still before far chunks empty. */
const CHUNK_RELEASE_REST_MS = 1000;
/** When each scroller last moved. */
const lastScroll = new WeakMap<EventTarget, number>();
/** Chunks waiting to empty until their scroller rests, by scroller. */
const pendingReleases = new Map<EventTarget, Set<() => void>>();
let releaseTimer: ReturnType<typeof setTimeout> | null = null;

function watchScrolling(root: EventTarget): void {
  root.addEventListener('scroll', () => lastScroll.set(root, Date.now()), { passive: true });
}

/**
 * Empty a far chunk now, or once its scroller rests. Measured on 2 000 turns, a fling
 * that emptied each chunk it left paid for the unmount, a forced layout to measure the
 * chunk and the mount again on the way back, all while the compositor needed the frame.
 */
function releaseWhenResting(root: EventTarget, release: () => void): void {
  const moved = lastScroll.get(root);
  if (moved === undefined || Date.now() - moved >= CHUNK_RELEASE_REST_MS) {
    release();
    return;
  }
  let waiting = pendingReleases.get(root);
  if (!waiting) pendingReleases.set(root, (waiting = new Set()));
  waiting.add(release);
  scheduleReleases(CHUNK_RELEASE_REST_MS);
}

function scheduleReleases(delay: number): void {
  if (releaseTimer !== null) return;
  releaseTimer = setTimeout(() => {
    releaseTimer = null;
    const now = Date.now();
    let wait = 0;
    for (const [root, waiting] of pendingReleases) {
      const rest = CHUNK_RELEASE_REST_MS - (now - (lastScroll.get(root) ?? 0));
      if (rest > 0) {
        wait = Math.max(wait, rest);
        continue;
      }
      pendingReleases.delete(root);
      for (const release of waiting) release();
    }
    if (pendingReleases.size) scheduleReleases(Math.max(16, wait));
  }, delay);
}

/** Report whether the chunk is within the mount band of its scroller. */
function observeChunk(box: Element, report: ChunkReport): () => void {
  if (typeof IntersectionObserver === 'undefined') return () => {};
  const root = scrollerOf(box);
  let observer = root ? chunkObservers.get(root) : windowChunkObserver;
  if (!observer) {
    observer = new IntersectionObserver(
      (entries) => {
        for (const entry of entries) {
          // `rootBounds` holds the band's margin; the screen is the box inside it.
          const band = entry.rootBounds;
          const rect = entry.boundingClientRect;
          const top = band ? band.top + CHUNK_MOUNT_MARGIN_PX : 0;
          const bottom = band ? band.bottom - CHUNK_MOUNT_MARGIN_PX : 0;
          // Screens away from the scroller's own box.
          const distance = band && bottom > top
            ? Math.max(0, top - rect.bottom, rect.top - bottom) / (bottom - top)
            : undefined;
          chunkReports.get(entry.target)?.(entry.isIntersecting, distance);
        }
      },
      { root, rootMargin: CHUNK_MOUNT_MARGIN },
    );
    if (typeof window !== 'undefined') watchScrolling(root ?? window);
    if (root) chunkObservers.set(root, observer);
    else windowChunkObserver = observer;
  }
  chunkReports.set(box, report);
  observer.observe(box);
  const watching = observer;
  return () => {
    watching.unobserve(box);
    chunkReports.delete(box);
  };
}

/**
 * A run of stored turns that the engine lays out and paints as one box while the reader
 * is far away. Measured in Chromium on 2 000 turns, every frame of a stream walked every
 * turn: the column's flex layout, the compositing inputs of each skipped turn and the
 * intersection of each watched turn. A chunk stands for its turns in all three, and its
 * turns are watched only while the chunk is in the band. `flex-col` keeps each turn its
 * own formatting context, as in the column, so no margin moves.
 *
 * Further out, past `CHUNK_MOUNT_MARGIN`, the chunk unmounts its turns and keeps their
 * height. The transcript's anchor bills any change of that height above the reader. A
 * chunk stays mounted while it is live or pinned, or while the reader has focus, a
 * selection or an open part in it.
 */
export function TranscriptChunk({
  live,
  children,
  turnIds,
  pinned = false,
  deferred = false,
}: {
  live: boolean;
  children: ReactNode;
  /** The turns of the chunk, to size it before it was ever drawn. */
  turnIds?: readonly string[];
  /** Mount the turns whatever the band says: a jump is on its way to one of them. */
  pinned?: boolean;
  /** Start empty: the turns mount when the chunk first comes near the reader. */
  deferred?: boolean;
}) {
  const paintSkip = useMeasuredPaintSkip(live || pinned);
  // Without an observer nothing would ever mount a deferred chunk.
  const [isMounted, setMounted] = useState(!deferred || typeof IntersectionObserver === 'undefined');
  // The height that the chunk had when it emptied, and holds since.
  const [height, setHeight] = useState<number | null>(null);
  const state = useRef({ holds: 0, far: false, shown: false, mounted: false });
  // Keep a pinned chunk through the first scroll event after the jump.
  if (pinned && !isMounted) setMounted(true);
  const shown = isMounted || live || pinned;
  useLayoutEffect(() => {
    state.current.shown = shown && !live && !pinned;
    state.current.mounted = shown;
  }, [live, pinned, shown]);

  // Empty a far chunk unless the reader left something in it.
  const release = useCallback(() => {
    const box = paintSkip.current;
    const { holds, far } = state.current;
    if (!box || !state.current.shown || !far || holds > 0) return;
    const port = scrollerOf(box)?.getBoundingClientRect();
    const rect = box.getBoundingClientRect();
    if ((port && rect.bottom > port.top && rect.top < port.bottom) || holdsReader(box)) return;
    const measured = rect.height;
    if (measured <= 0) return;
    setHeight(chunkHeight(box, measured));
    rememberSkips(box);
    setMounted(false);
  }, [paintSkip]);

  useEffect(() => {
    if (!pinned && !live) queueMicrotask(release);
  }, [live, pinned, release]);

  const hold = useMemo(
    () => ({
      disclosures: new Map<string, boolean>(),
      hold: () => {
        state.current.holds += 1;
        let released = false;
        return () => {
          if (released) return;
          released = true;
          state.current.holds -= 1;
          release();
        };
      },
    }),
    [release],
  );

  useEffect(() => {
    const box = paintSkip.current;
    if (!box) return;
    const root: EventTarget | null = scrollerOf(box) ?? (typeof window === 'undefined' ? null : window);
    return observeChunk(box, (near) => {
      state.current.far = !near;
      if (near) setMounted(true);
      else if (root) releaseWhenResting(root, release);
      else release();
    });
  }, [paintSkip, release]);

  const placeholder = height ?? Math.ceil(turnIds?.reduce((sum, id) => sum + turnHeightOf(id), 0) ?? turnHeightGuess);
  return (
    <ChunkHoldContext.Provider value={hold}>
      <section
        ref={paintSkip}
        className="flex flex-col bleed"
        style={shown ? undefined : { height: placeholder }}
        data-turn-chunk
        // The first turn, for a reader whose line falls in the chunk while it stands empty.
        data-first-turn={turnIds?.[0]}
        data-empty-turn-chunk={shown ? undefined : ''}
      >
        {shown ? children : null}
      </section>
    </ChunkHoldContext.Provider>
  );
}

/**
 * `toLocaleString('en-GB', { hourCycle: 'h23' })` with the fields that it adds itself.
 * Each call of `toLocaleString` builds a new formatter; a remounted chunk stamps 32 turns.
 */
const turnStampFormat = new Intl.DateTimeFormat('en-GB', {
  hourCycle: 'h23', year: 'numeric', month: 'numeric', day: 'numeric',
  hour: 'numeric', minute: 'numeric', second: 'numeric',
});

const desktopClock = new Intl.DateTimeFormat('en-GB', { hourCycle: 'h23', hour: '2-digit', minute: '2-digit', second: '2-digit' });
const clockFormat = new Intl.DateTimeFormat('en-GB', { hourCycle: 'h23', hour: '2-digit', minute: '2-digit' });

function TapTime({ date }: { date: Date }) {
  const [at, setAt] = useState<MenuPosition | null>(null);
  return (
    <>
      <Button variant="plain" nativeClick
        type="button"
        className="relative min-h-6 after:absolute after:inset-x-0 after:-inset-y-2.5 after:content-['']"
        aria-haspopup="dialog"
        aria-expanded={!!at}
        onClick={(event) => setAt(menuPosition(event.currentTarget.getBoundingClientRect(), MENU_WIDTH))}
      >
        <time dateTime={date.toISOString()}><TimeLabel transcript>{clockFormat.format(date)}</TimeLabel></time>
      </Button>
      {at && (
        <Popover open onOpenChange={(open) => !open && setAt(null)}>
          <PopoverContent size="menu" label="Turn time" at={at} className="p-(--layout-md) text-center">
            {turnStampFormat.format(date)}
          </PopoverContent>
        </Popover>
      )}
    </>
  );
}

// No box: the button is its icon and the row gap spaces them. The invisible reach
// stays inside half the 16px gap, so a tap never lands on the neighbour.
const messageAction =
  'relative size-auto min-h-0 min-w-0 rounded-none p-0 text-dialog-hint after:h-(--vis-touch-target) after:w-8 hover:bg-transparent hover:text-accent-ink mouse:size-auto [&_svg]:size-(--vis-icon-row) [&_.fork-mark]:size-(--vis-icon-row)';

/** Copy and fork as small icons right under a message; the header keeps only who and when. */
function MessageActions({ text, base, onFork, isForking = false }: {
  text: string;
  /** The gateway of an agent answer. Only an answer can go to a Council. */
  base?: string;
  onFork?: () => void;
  isForking?: boolean;
}) {
  if (!text && !onFork) return null;
  return (
    <div className="flex shrink-0 items-center icon-row" data-message-actions>
      {text && <CopyButton value={text} label="Copy message" size="sm" className={messageAction} />}
      {text && base && <ShareToCouncil text={text} base={base} className={messageAction} />}
      {onFork && (
        <Button
          variant="ghost"
          size="icon"
          onClick={onFork}
          disabled={isForking}
          className={messageAction}
          aria-label="Fork from this turn"
          title={isForking ? 'Forking...' : 'Fork from this turn'}
        >
          <span className="fork-mark" aria-hidden />
        </Button>
      )}
    </div>
  );
}

function TurnStamp({ position, createdAt, compact }: { position?: number; createdAt?: number; compact: boolean }) {

  const date = createdAt == null ? null : new Date(createdAt);
  const hasDate = date != null && Number.isFinite(date.getTime());
  const hasPosition = position != null && Number.isInteger(position) && position > 0;
  if (!hasPosition && !hasDate) return null;
  return (
    <TimeLabel transcript className="shrink-0 text-dialog-hint">
      {hasDate && (compact ? <TapTime date={date} /> : (
        <time dateTime={date.toISOString()} title={turnStampFormat.format(date)}>
          {desktopClock.format(date)}
        </time>
      ))}
      {hasPosition && hasDate && ' · '}
      {hasPosition && `T${position}`}
    </TimeLabel>
  );
}

/** The read history of a window. A newer step of the turn replaces its older copy. */
function withHistory(turn: HeldTurn, history: HeldStep[] | null): HeldStep[] {
  if (!history) return turn.steps;
  const steps = new Map(history.map((step) => [step.id, step]));
  for (const step of turn.steps) {
    if (step.revision >= (steps.get(step.id)?.revision ?? 0)) steps.set(step.id, step);
  }
  return [...steps.values()].sort((a, b) => a.position - b.position);
}

function EarlierStepsButton({ failed, onClick }: { failed: boolean; onClick: () => void }) {
  return (
    <LoadMore aria-label={failed ? 'Try loading earlier steps again' : 'Load earlier steps'}
      variant={failed ? 'destructive' : undefined} onClick={onClick}>
      {failed ? 'Try again' : 'Load earlier steps'}
    </LoadMore>
  );
}

type TurnTraceProps = Omit<ComponentProps<typeof StepTrace>, 'steps'> & {
  turn: HeldTurn;
  searching?: boolean;
};

// Read a turn's earlier steps while its mark is still two screens above the view,
// so the last two screens are whole before the reader scrolls to them.
const EARLIER_STEPS_REACH = '200% 0px 0px 0px';

function TurnTrace(props: TurnTraceProps) {
  // A turn whose whole trace is here has no earlier steps to read: it skips the window's
  // state, refs and effects, ten hooks for each turn of a long session.
  const isWhole = props.turn.steps.length >= props.turn.revisions.length;
  // A trace that mounted as a window stays one, so later steps never remount what is painted.
  const [asWhole, setAsWhole] = useState(isWhole);
  if (asWhole && !isWhole) setAsWhole(false);
  if (asWhole && isWhole) {
    const { turn, searching: _searching, ...rest } = props;
    return <StepTrace {...rest} steps={turn.steps} />;
  }
  return <WindowedTurnTrace {...props} />;
}

function WindowedTurnTrace({ turn, searching, ...props }: TurnTraceProps) {

  // A trace that an earlier visit read paints the whole turn at once, so the turn never grows in view.
  const [history, setHistory] = useState(() =>
    props.client && props.sid ? props.client.heldTurnSteps(props.sid, turn) : null);
  const [cachedAtMount] = useState(history !== null);
  // A visit that opens at the end paints the newest steps over the whole view first. The older
  // ones mount above it in batches, as on a first visit: 300 steps in one task held the click
  // for 460 ms. A reader who comes back to a place in the turn, or scrolls to it, needs it whole.
  const opensAtEnd = useContext(TraceOpeningContext);
  const [mountsWhole] = useState(cachedAtMount && (!opensAtEnd || !!props.live));
  const onGrowth = useContext(TraceGrowthContext);
  useLayoutEffect(() => {
    if (history && !cachedAtMount) onGrowth?.(0);
  }, [history, cachedAtMount, onGrowth]);
  const [historyError, setHistoryError] = useState('');
  const markRef = useRef<HTMLDivElement>(null);
  const reading = useRef(false);
  // A read ends with its turn: a session switch must not keep downloading hidden steps.
  const historyRead = useRef<AbortController | null>(null);
  useEffect(() => () => {
    historyRead.current?.abort();
    historyRead.current = null;
  }, []);
  const steps = useMemo(() => withHistory(turn, history), [history, turn]);
  const canRead = !history && turn.steps.length < turn.revisions.length && !!props.client && !!props.sid;
  const readHistory = async () => {
    if (reading.current || !props.client || !props.sid) return;
    const controller = historyRead.current ?? new AbortController();
    historyRead.current = controller;
    const { signal } = controller;
    reading.current = true;
    setHistoryError('');
    try {
      // The reader waits for these steps, so their read goes ahead of the polls.
      const rows = await props.client.turnSteps(props.sid, turn.turn_id, signal, true);
      // The steps land above the reader, so wait until the transcript stops moving.
      if (!searching) await untilScrollRests(signal);
      if (!signal.aborted) setHistory(rows);
    } catch (cause) {
      if (!signal.aborted) setHistoryError((cause as Error).message);
    }
    reading.current = false;
  };
  const reach = useRef(readHistory);
  useEffect(() => {
    reach.current = readHistory;
  });
  useEffect(() => {
    if (searching && canRead && !historyError) void reach.current();
  }, [searching, canRead, historyError]);
  // A failed read waits for the reader's retry, not for the next scroll past it.
  const canObserve = typeof IntersectionObserver !== 'undefined';
  const isArmed = canRead && !historyError && canObserve;
  useEffect(() => {
    const mark = markRef.current;
    if (!isArmed || !mark) return;
    let watching = true;
    const observer = new IntersectionObserver(
      (entries) => {
        if (watching && entries.some((entry) => entry.isIntersecting)) void reach.current();
      },
      { root: scrollerOf(mark), rootMargin: EARLIER_STEPS_REACH },
    );
    observer.observe(mark);
    return () => {
      watching = false;
      observer.disconnect();
    };
  }, [isArmed]);
  return (
    <>
      {/* The mark sits above the steps it loads, so it never anchors the reader. */}
      {isArmed && (
        <div ref={markRef} aria-hidden="true" data-anchor="skip" data-earlier-steps="" data-search-wait={searching || undefined} className="h-px" />
      )}
      {canRead && !isArmed && <EarlierStepsButton failed={!!historyError} onClick={() => void readHistory()} />}
      {historyError && <p role="alert" className="type-trace-detail text-err-ink">{historyError}</p>}
      <StepTrace {...props} steps={steps} whole={props.whole || mountsWhole} />
    </>
  );
}

type AssistantMessageProps = {
  turn: HeldTurn;
  /** The turn began while the reader watches: nothing in it is restored. */
  isNewTurn?: boolean;
  agentName?: string;
  streaming?: boolean;
  /** Keep the phase line’s space until the saved turn supplies its footer. */
  awaitingFooter?: boolean;
  phaseInFooter?: boolean;
  progressLabel?: string;
  /** The silence of the model in the running provider attempt. */
  providerWait?: ProviderWait;
  /** The running code block when it has not called a tool for a while. */
  blockBusy?: BlockBusy;
  /** A settled running-turn bubble is waiting for its authoritative transcript row. */
  pending?: string;
  startedAt?: number;
  /** This row's trace is already on screen — see `StepTrace`'s `whole`. */
  whole?: boolean;
  searching?: boolean;
  /**
   * The caller KNOWS this row's turn is over (the gateway is not running this
   * session, or its terminal frame already landed) even though the persisted
   * row still reads `running` — persistence lags the terminal event. Without
   * it the placeholder row paints the live ticker, and "Vis is thinking..."
   * kept spinning at the bottom for a turn that had long finished. It stops the
   * TICKER, never the words: the row still names its phase (see `still`).
   */
  settled?: boolean;
  client?: GatewayClient;
  sid?: string;
  /** Live views are placed in their owning execution, or an unmatched fallback. */
  liveViews?: LiveViewModel[];
  /** Opens the artifact named by a safe `attachment://<uuid>` answer link. */
  onOpenAttachment?: OpenAttachment;
  /** Fork through this persisted turn, including its answer. Absent before persistence. */
  onFork?: () => void;
  isForking?: boolean;
  /** The subagents that this turn started, under its activity and above its answer. */
  team?: ReactNode;
};

function answerContent(turn: HeldTurn, streaming: boolean) {
  const blocks = turn.content ?? [];
  const cancelled = turn.status === 'cancelled' || turn.prior_outcome === 'cancelled';
  const interrupted = turn.status === 'interrupted' && !cancelled;
  // A fork settles the copy of a turn that still ran in the source with a notice, and a
  // leader stop settles a subagent turn with one (`content/fork-notice` and
  // `content/leader-cancel-notice` in the engine). The phase line says it; no person
  // cancelled the turn.
  const settleNotice = cancelled
    ? blocks.filter((block) => block.type === 'notice').find((block) => isForkNotice(block) || isLeaderCancelNotice(block))
    : undefined;
  const shownBlocks = settleNotice ? blocks.filter((block) => block !== settleNotice) : blocks;
  const copyText = shownBlocks.map((block) => {
    switch (block.type) {
      case 'prose':
      case 'visual':
        return block.markdown;
      case 'conversation':
      case 'speech':
        return block.text;
      case 'code':
        return fenced(block.text ?? '', block.language ?? '');
      default:
        return '';
    }
  }).filter(Boolean).join('\n\n');
  const emptyStatus =
    !streaming &&
    !blocks.length &&
    !cancelled &&
    !interrupted &&
    turn.status !== 'completed' &&
    turn.status !== 'running' &&
    turn.status !== UNKNOWN_END
      ? (turn.status ?? 'No response')
      : null;
  return { cancelled, interrupted, settleNotice, shownBlocks, copyText, emptyStatus };
}

function answerMetadata(turn: HeldTurn, streaming: boolean, cancelled: boolean) {
  // A row still IN FLIGHT has no footer to show. Usage, cost and duration only
  // exist once the turn ends, so mid-turn the summary degrades to a bare
  // `provider/model` (the gateway stamps it from the last completed iteration's
  // routing) — a finished-looking meta line under a turn that is still working.
  // A turn without a known end has none either.
  const inFlight = streaming || turn.status === UNKNOWN_END || IN_FLIGHT_STATUSES.has(String(turn.status ?? ''));
  // /goal starts a model turn. Keep its recorded usage despite the command prefix.
  const meta =
    !inFlight && (assistantUsage(turn) || (!commandTurn(turn) && !cancelled))
      ? turnMetaSummary(turn)
      : null;
  const fallbackNote = meta && !cancelled ? turnFallbackNote(turn) : null;
  return { inFlight, meta, fallbackNote };
}

type AnswerContent = ReturnType<typeof answerContent>;
type AnswerMetadata = ReturnType<typeof answerMetadata>;

function AssistantHeading({ turn, startedAt, agentName = 'Vis', client, cancelled }:
  Pick<AssistantMessageProps, 'turn' | 'startedAt' | 'agentName' | 'client'> & { cancelled: boolean }) {
  const compact = useMediaMatch(NARROW_SCREEN);
  return (
    <div
      className={`mb-(--layout-hairline) ${turn.request_kind === 'council' ? 'max-sm:mb-0' : ''} flex min-h-6 sm:flex-wrap items-center justify-start gap-(--layout-gap) face-app type-turn-meta emphasis-strong ${cancelled ? 'text-dialog-hint' : 'text-vis-role'}`}
    >
      <span className="min-w-0 truncate">{agentName}</span>
      {turn.request_kind === 'council' && (
        <span className="flex min-w-0 max-sm:flex-1 items-center gap-(--layout-character)">
          <CouncilReply turn={turn} client={client} compact={compact} />
        </span>
      )}
      <div className="ml-auto">
        <TurnStamp compact={compact} position={turn.position} createdAt={turn.created_at ?? startedAt} />
      </div>
    </div>
  );
}

function AnswerBlocks({ answer, live, enters, inFlight, onOpenAttachment }: {
  live: boolean;
  /** The answer starts while the reader watches. */
  enters: boolean;
  answer: AnswerContent;
  inFlight: boolean;
  onOpenAttachment?: OpenAttachment;
}) {
  const { shownBlocks, emptyStatus, cancelled } = answer;
  if (!shownBlocks.length && !emptyStatus) return null;
  return (
    <LiveText
      live={live}
      enters={enters}
      className={`space-y-(--layout-control) bg-answer type-answer ${cancelled ? 'slant-aside text-cancelled-foreground' : 'text-answer-foreground'}`}
      data-transcript-part
    >
      {shownBlocks.map((block) => (
        <ContentBlockView key={block.id} block={block} streaming={inFlight} onOpenAttachment={onOpenAttachment} searchText />
      ))}
      {emptyStatus && <span>{emptyStatus}</span>}
    </LiveText>
  );
}

function AssistantPhase({ message, answer }: {
  message: AssistantMessageProps;
  answer: AnswerContent;
}) {
  const {
    turn, streaming, phaseInFooter, progressLabel, agentName = 'Vis', startedAt,
    providerWait, blockBusy, pending, settled = false,
  } = message;
  const { cancelled, interrupted, settleNotice } = answer;
  if (streaming) return phaseInFooter ? null : (
    <TurnPhaseLine
      phase={progressLabel ?? `${agentName} is working`}
      startedAt={startedAt}
      wait={providerWait}
      busy={blockBusy}
    />
  );
  if (cancelled) return (
    <TurnPhaseLine phase={settleNotice?.message ?? 'Cancelled by user.'} terminal />
  );
  if (interrupted) return (
    <TurnPhaseLine phase="Vis stopped before this turn ended." terminal />
  );
  if (pending) return (
    <TurnPhaseLine phase={pending} />
  );
  if (turn.status === 'running') return (
    // A row this screen has stopped following still reads `running`, so it
    // still says so: the spinner and the elapsed clock go (they are what
    // made a finished turn look alive), the words stay. Rendering nothing
    // here left the reader a bare "Vis" for the whole turn.
    <TurnPhaseLine
      phase={runningTurnPhase(turn, agentName)}
      iteration={turn.revisions.length}
      startedAt={turn.created_at}
      still={settled}
    />
  );
  return null;
}

function AssistantFooter({ metadata, copyText, base, onFork, isForking = false, awaitingFooter }:
  Pick<AssistantMessageProps, 'onFork' | 'isForking' | 'awaitingFooter'> & { metadata: AnswerMetadata; copyText: string; base?: string }) {
  const { inFlight, meta, fallbackNote } = metadata;
  if (!meta && (inFlight || (!copyText && !onFork && !awaitingFooter))) return null;
  return (
    <div className="mt-(--layout-sm) flex min-h-5 min-w-0 items-center gap-(--layout-md)">
      {!inFlight && <MessageActions text={copyText} base={base} onFork={onFork} isForking={isForking} />}
      {meta && (
        <footer className="ml-auto min-w-0 flex-1 text-right face-app type-turn-meta text-footer-muted">
          <FooterStats meta={meta} note={fallbackNote} actions={inFlight ? 0 : Number(!!copyText) + Number(!!onFork)} />
        </footer>
      )}
    </div>
  );
}

export const AssistantMessage = memo(function AssistantMessage(props: AssistantMessageProps) {
  const {
    turn, streaming = false, isNewTurn = false, whole = false, searching = false, client, sid, liveViews,
    onOpenAttachment, onFork, isForking, team, agentName, startedAt, phaseInFooter,
  } = props;
  const answer = answerContent(turn, streaming);
  const { cancelled, copyText } = answer;
  const [hadAnswer] = useState(!isNewTurn && answer.shownBlocks.length > 0);
  const metadata = answerMetadata(turn, streaming, cancelled);
  // One answer, one copy: the trace never repeats prose the answer band under it
  // already paints (issue #145).
  const answered = useMemo(() => answeredProse(turn.content), [turn.content]);
  const answeredIds = useMemo(() => new Set(turn.content?.map((block) => block.id)), [turn.content]);
  // The footer already names the phase, so a heading over an empty reply says nothing.
  const waiting = useMemo(
    () => streaming && !!phaseInFooter && turn.request_kind !== 'council' && !team &&
      turn.steps.length >= turn.revisions.length && !answer.shownBlocks.length &&
      !buildSegments(turn.steps, answered, answeredIds).length,
    [streaming, phaseInFooter, turn, team, answer.shownBlocks.length, answered, answeredIds],
  );
  // A finished turn is one skippable paint box, sized by `useMeasuredPaintSkip`
  // from its own measured height. The running turn is never skipped: it is the row
  // being read, and its height is still moving. The box is a `flow-root` so that
  // arming it cannot change the height it was armed with.
  const revision = turn.revisions.reduce((total, step) => total + step.revision, 0);
  const paintSkip = useMeasuredPaintSkip(streaming || searching, `${turn.turn_id}\n${revision}`);

  return (
    <article
      className={`flow-root bleed mt-(--layout-lg) ${turn.request_kind === 'council' ? 'max-sm:mt-(--layout-xs)' : ''}`}
      aria-busy={streaming}
      ref={paintSkip}
      data-transcript-message
      data-search-side="reply"
    >
      {!waiting && <AssistantHeading turn={turn} startedAt={startedAt} agentName={agentName} client={client} cancelled={cancelled} />}
      <div className="min-w-0 [&>:first-child]:mt-0">
        <TurnTrace
          key={turn.turn_id}
          turn={turn}
          answered={answered}
          answeredIds={answeredIds}
          live={streaming}
          isNewTurn={isNewTurn}
          whole={whole || searching}
          searching={searching}
          client={client}
          sid={sid}
          liveViews={liveViews}
          beforeCard={team != null}
        />
        {team}
        <AnswerBlocks answer={answer} live={streaming} enters={streaming && !hadAnswer} inFlight={metadata.inFlight} onOpenAttachment={onOpenAttachment} />
        <AssistantPhase message={props} answer={answer} />
        <AssistantFooter awaitingFooter={props.awaitingFooter} metadata={metadata} copyText={copyText} base={client?.base} onFork={onFork} isForking={isForking} />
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
function attachmentKey(att: HeldAttachment, index: number): string {
  return `${index}:${att.media_type}:${att.filename}:${att.size ?? att.base64?.length ?? 0}`;
}

/** Larger clips wait for an explicit request. */
const AUTO_LOAD_CLIP_BYTES = 8 * 1024 * 1024;

type StoredBytesState = 'loading' | 'failed';

type StoredAttachment = { blob: Blob; url: string };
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
  canLoad: (att: HeldAttachment) => boolean;
  state: (att: HeldAttachment) => StoredBytesState | undefined;
  asset: (att: HeldAttachment) => StoredAttachment | undefined;
  load: (att: HeldAttachment) => Promise<Blob>;
  resolveRecording: (att: HeldAttachment, signal: AbortSignal) => Promise<string>;
}

function isStoredAttachment(att: HeldAttachment): boolean {
  return !!att.id && (!att.base64 || att.media_type.startsWith('audio/'));
}

/** Request previews near the viewport. A file without a preview waits for Save. */
function useStoredBytes(
  attachments: HeldAttachment[],
  client: GatewayClient | undefined,
  sid: string | undefined,
  turnId: string | undefined,
): StoredBytes {
  const source = useMemo(() => (client && sid && turnId ? { client, sid, turnId } : null), [client, sid, turnId]);
  const reads = useRef<Map<string, AttachmentRead> | null>(null);
  const [snapshot, setSnapshot] = useState<{
    source: typeof source;
    rows: Map<string, StoredAttachment | StoredBytesState>;
  } | undefined>(undefined);
  const ids = useMemo(() => new Set(attachments.filter(isStoredAttachment).map((att) => att.id)), [attachments]);
  if (snapshot && snapshot.source !== source) setSnapshot(undefined);
  else if (snapshot && [...snapshot.rows.keys()].some((id) => !ids.has(id))) {
    setSnapshot({ source, rows: new Map([...snapshot.rows].filter(([id]) => ids.has(id))) });
  }
  useLayoutEffect(() => {
    return () => {
      const active = reads.current;
      active?.forEach(releaseAttachmentRead);
      active?.clear();
      reads.current = null;
    };
  }, [source]);
  useLayoutEffect(() => {
    const active = reads.current;
    if (active) {
      for (const [id, entry] of active) {
        if (ids.has(id)) continue;
        active.delete(id);
        releaseAttachmentRead(entry);
      }
    }
  }, [ids]);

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
        .then((blob) => {
          controller.signal.throwIfAborted();
          const url = URL.createObjectURL(blob);
          entry.url = url;
          const asset = { blob, url };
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
    (att: HeldAttachment): Promise<Blob> =>
      att.id
        ? read(att.id, att.size ?? 0).then((asset) => asset.blob)
        : Promise.reject(new Error('The attachment has no bytes to read.')),
    [read],
  );
  const resolveRecording = async (att: HeldAttachment, signal: AbortSignal) => {
    if (!source || !att.id) throw new Error('The recording has no bytes to read.');
    const url = await source.client.turnAttachmentStreamUrl(source.sid, source.turnId, att.id, signal);
    signal.throwIfAborted();
    return url ? mediaStreamSrc(url) : (await read(att.id, att.size ?? 0)).url;
  };
  const canLoad = (att: HeldAttachment) => !!source && isStoredAttachment(att);
  const row = (att: HeldAttachment) =>
    att.id && isStoredAttachment(att) && snapshot?.source === source ? snapshot?.rows.get(att.id) : undefined;
  return {
    canLoad,
    state: (att) => {
      const current = row(att);
      return typeof current === 'string' ? current : undefined;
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
  attachment: HeldAttachment;
  /** What the control calls the attachment, e.g. `recording`. */
  noun: string;
  stored: StoredBytes;
}) {
  const state = stored.state(attachment);
  const placeholder = useRef<HTMLDivElement>(null);
  const isPicture = noun === 'picture';
  const automatic = stored.canLoad(attachment) && (isPicture || (attachment.size ?? 0) <= AUTO_LOAD_CLIP_BYTES);
  const load = stored.load;
  useEffect(() => {
    if (!automatic || state) return;
    const start = () => { void load(attachment).catch(() => {}); };
    // A picture cue mounts only inside the open preview. Clips also appear in history.
    if (isPicture || !placeholder.current || typeof IntersectionObserver === 'undefined') {
      start();
      return;
    }
    let watching = true;
    const observer = new IntersectionObserver((entries) => {
      if (!watching || !entries.some((entry) => entry.isIntersecting)) return;
      watching = false;
      observer.disconnect();
      start();
    }, { rootMargin: '400px 0px' });
    observer.observe(placeholder.current);
    return () => {
      watching = false;
      observer.disconnect();
    };
  }, [attachment, automatic, isPicture, load, state]);
  if (state === 'loading' || (!state && automatic)) {
    return <div ref={placeholder} role="status" aria-label={`Loading ${noun}`} className="h-11 w-full animate-pulse motion-reduce:animate-none bg-thinking-surface" />;
  }
  return (
    <div className="flex min-h-11 w-full items-center px-(--layout-sm)">
      <Button variant="link" onClick={() => void stored.load(attachment).catch(() => {})}>
        {state === 'failed' ? `Could not load the ${noun}. Try again` : `Load ${noun}`}
      </Button>
    </div>
  );
}

// Keep the player when the gateway fills in the ID, size or format of this slot.
function recordingKey(attachment: HeldAttachment, index: number): string {
  return `${index}:${attachment.filename}`;
}

function UserRecording({ attachment, stored }: { attachment: HeldAttachment; stored: StoredBytes }) {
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
      name={attachment.filename ?? undefined}
      meta={mediaMeta(attachment)}
      transcription={attachment.transcription ?? undefined}
      transcriptionSegments={attachment.transcription_segments ?? undefined}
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
        durationMs={attachment.duration_ms}
        peaks={attachment.peaks}
        resolveSrc={canLoad
          ? (signal) => stored.resolveRecording(attachment, signal)
          : inline ? () => Promise.resolve(inline) : undefined}
      />
    </MediaRecording>
  );
}

/** User files keep their original bytes and a usable action in the transcript. */
function fileAttachmentUrl(attachment: HeldAttachment, asset?: StoredAttachment) {
  return asset?.url ?? (hasAttachmentBytes(attachment) ? attachmentSrc(attachment) : null);
}

function UserFileAttachment({
  attachment,
  asset,
  onLoad,
  isLoadFailed = false,
}: {
  attachment: HeldAttachment;
  asset?: StoredAttachment;
  /** Reads the bytes that the transcript row left in the store. Absent when nothing can. */
  onLoad?: (attachment: HeldAttachment) => Promise<Blob>;
  isLoadFailed?: boolean;
}) {
  const [busy, setBusy] = useState(false);
  const [notice, setNotice] = useState('');
  const name = attachment.filename || 'Attachment';
  const media = attachment.media_type;
  const url = fileAttachmentUrl(attachment, asset);
  const size = attachmentBytes(attachment.size);
  const origin = originLabel(attachment);
  const needed = useCallback(() => {
    if (!url && onLoad) void onLoad(attachment).catch(() => {});
  }, [url, onLoad, attachment]);
  if (isDocMedia(media, name)) {
    return (
      <DocPreview
        name={name}
        mime={media}
        sizeLabel={[size, origin].filter(Boolean).join(' · ')}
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
          <span className="block truncate face-app type-trace-title text-dialog-foreground" title={name}>
            {name}
          </span>
          <span className="block face-app type-trace-detail text-dialog-hint">
            {[artifactMedia(attachment), size, origin].filter(Boolean).join(' · ')}
          </span>
        </span>
        <span className="face-app type-trace-detail text-accent-ink">{busy ? 'Preparing…' : verb}</span>
      </Item>
      {(notice || (!url && !onLoad)) && (
        <p role="status" className="px-(--layout-md) pb-(--layout-sm) face-app type-trace-detail text-dialog-hint">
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
      {children && <Markdown compact hardBreaks>{councilMarkdown(children)}</Markdown>}
    </div>
  );
}

function CouncilPreview({ turn }: { turn: HeldTurn }) {
  const { council } = turn;
  const content = councilRequestContent(council) || turn.display_request || turn.request;
  return (
    <div className="min-h-0 overflow-auto overscroll-contain px-(--layout-md) py-(--layout-control) emphasis-regular">
      <div data-council-body className={`pr-(--layout-rail) type-detail text-dialog-foreground ${PROSE}`}>
        <UserCouncilMessageBody council={council} content={content || 'Council message unavailable.'} />
      </div>
    </div>
  );
}

function CouncilReply({ turn, client, compact }: { turn: HeldTurn; client?: GatewayClient; compact: boolean }) {
  const { council } = turn;
  const openSession = useOpenSession();
  const sender = councilSender(council) ?? { short: 'Council', full: 'Council' };
  const sid = council?.author_session_id;
  const linked = openSession && sid;
  return (
    <>
      {' '}
      <InlineChip
        kind="council"
        label={linked ? 'in reply to' : sender.short}
        replyIcon={compact}
        sender={linked && (
          <Button variant="plain" nativeClick
            type="button"
            className="inline-flex min-w-0 items-center emphasis-regular max-sm:max-w-[16ch] text-accent-ink group-hover/reply:underline focus-visible:outline-accent-edge"
            onClick={() => openSession(sid)}
          >
            <span className="truncate">{compact ? sender.full : sender.short}</span>
          </Button>
        )}
      >
        <CouncilPreview turn={turn} />
      </InlineChip>
      {linked && !compact && client && <CouncilStatus key={sid} client={client} sid={sid} />}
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
  const [status, setStatus] = useState<keyof typeof councilStates | undefined>(undefined);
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
  const Icon = status === 'Running' ? LoadingIcon : status === 'Failed' ? CircleXIcon : CircleCheckIcon;
  return (
    <span role="img" aria-label={status} title={status} className={`inline-flex shrink-0 ${councilStates[status]}`}>
      <Icon className={iconSize.row} />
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
  const lines = text.split(/\r?\n/);
  while (lines.length && !lines[lines.length - 1].trim()) lines.pop();
  return lines.map((line) => {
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
        {/* `JustifiedProse` reads strings, not a component: a line without links stays a string. */}
        {messageLinkParts(line).some((part) => typeof part !== 'string')
          ? <LinkedText text={line} openPath={openPath} />
          : line}
      </JustifiedProse>
    ) : (
      <p
        key={key}
        className={`min-h-[1lh] whitespace-pre-wrap break-words ${prose ? PROSE : 'text-left'} ${literal ? 'type-literal' : ''}`}
      >
        {literal ? line : <LinkedText text={line} openPath={openPath} />}
      </p>
    );
  });
}

const NO_USER_PICTURES: HeldAttachment[] = [];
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
  pictures?: HeldAttachment[];
  stored?: StoredBytes;
  sid?: string;
  turnId?: string;
}) {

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
              <LinkedText text={part.text.trimStart().slice(command.name.length)} openPath={openPath} />
            </span>
          ) : hasInlineChip || !part.text ? (
            <span key={part.key}>
              {index > 0 && shown[index - 1].type !== 'text' && /^[\p{L}\p{N}]/u.test(part.text) ? ' ' : null}
              <LinkedText text={part.text} openPath={openPath} />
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
function markedPictures(parts: UserMessagePart[], pictures: HeldAttachment[]) {
  const byReference = new Map(pictures.flatMap((picture) => (picture.reference ? [[picture.reference, picture] as const] : [])));
  const loose = pictures.filter((picture) => !picture.reference);
  const byMarker = new Map<string, HeldAttachment>();
  const byKey = new Map<string, HeldAttachment>();
  const claimed = new Set<HeldAttachment>();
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
function unmarkedPictures(pictures: HeldAttachment[]) {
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

type ChipKind = 'paste' | 'image' | 'council';

/** A Council preview is short, so the conversation under it stays in view. */
const COUNCIL_MAX_HEIGHT = 320;

/**
 * The panel spans the column of the message, so text wraps and justifies
 * like the words around it. A narrower panel broke short lines into wide gaps.
 * It opens under the whole line of the chip, so it never cuts the next line in half.
 * Outside the transcript, a `data-chip-frame` host (the queue) gives the column.
 */
function chipPanelPosition(chip: HTMLElement, kind: ChipKind): MenuPosition {
  const box = chip.getBoundingClientRect();
  const columnElement = chip.closest('[data-transcript-user-input], article, [data-chip-frame]') ?? chip.parentElement ?? chip;
  const column = columnElement.getBoundingClientRect();
  const line = Number.parseFloat(getComputedStyle(chip.parentElement ?? chip).lineHeight) || box.height;
  const lineBottom = Math.max(box.bottom, (box.top + box.bottom) / 2 + line / 2);
  const framed = framedPosition({ top: box.top, right: box.right, bottom: lineBottom }, { left: column.left, width: column.width });
  if (kind === 'council') framed.maxHeight = Math.min(framed.maxHeight ?? Infinity, COUNCIL_MAX_HEIGHT);
  // Below the chip, the panel starts at the foot of the line: a gap would show the tops of the next line.
  return framed.top !== undefined && framed.top >= box.bottom ? { ...framed, top: Math.round(lineBottom) } : framed;
}

/** A chip inside the page selection paints as selected, like the composer's chips. */
function useSelectedChip(chipRef: React.RefObject<HTMLElement | null>) {
  const [selected, setSelected] = useState(false);
  useEffect(() => {
    const moved = () => {
      const chip = chipRef.current;
      const selection = document.getSelection();
      setSelected(!!chip && !!selection && !selection.isCollapsed && selection.rangeCount > 0 && selection.getRangeAt(0).intersectsNode(chip));
    };
    document.addEventListener('selectionchange', moved);
    return () => document.removeEventListener('selectionchange', moved);
  }, [chipRef]);
  return selected;
}

function chipFace(council: boolean, hasSender: boolean) {
  if (!council) return inlineChip({ className: `mr-(--layout-hairline) hover:underline data-[expanded=true]:underline ${SELECTED_CHIP}` });
  return `whitespace-nowrap max-sm:max-w-full max-sm:truncate max-sm:min-h-11 group-hover/reply:underline focus-visible:outline-accent-edge ${hasSender ? 'shrink-0 max-sm:inline-flex max-sm:items-center' : 'text-accent-ink'}`;
}

/**
 * A chip in the line of a user message that opens its content in a panel as wide as the
 * message. The panel starts at the foot of the chip's line and has one close button.
 */
function InlineChip({
  label, icon, kind, children, hidden, onOpen, sender, replyIcon,
}: {
  label: string;
  icon?: ReactNode;
  /** `paste`, `image` or `council`: the data attribute that copy and tests find the chip by. */
  kind: ChipKind;
  sender?: ReactNode;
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
  const chipRef = useRef<HTMLLabelElement>(null);
  const panelRef = useRef<HTMLDivElement>(null);
  const hoverTimer = useRef<number | undefined>(undefined);
  const close = () => {
    window.clearTimeout(hoverTimer.current);
    setAt(null);
    if (pinned) chipRef.current?.control?.focus({ preventScroll: true });
    setPinned(false);
  };
  useLayoutEffect(() => {
    if (at && pinned) panelRef.current?.focus({ preventScroll: true });
  }, [at, pinned]);
  useEffect(() => () => window.clearTimeout(hoverTimer.current), []);
  const selected = useSelectedChip(chipRef);
  const later = (ms: number, act: () => void) => {
    window.clearTimeout(hoverTimer.current);
    hoverTimer.current = window.setTimeout(act, ms);
  };
  const leave = (event: ReactPointerEvent<HTMLElement>) => {
    if (event.pointerType === 'mouse' && !pinned) later(HOVER_CLOSE_MS, () => setAt(null));
  };
  const council = kind === 'council';
  return (
    <span
      data-paste={kind === 'paste' ? '' : undefined}
      data-image={kind === 'image' ? '' : undefined}
      data-council={council ? '' : undefined}
      className={council ? 'group/reply inline-flex min-w-0 items-center gap-(--layout-character) emphasis-regular text-you-role' : 'inline'}
      onPointerEnter={(event) => {
        if (event.pointerType !== 'mouse' || pinned) return;
        const chip = chipRef.current;
        if (chip) later(at ? 0 : HOVER_OPEN_MS, () => setAt(chipPanelPosition(chip, kind)));
      }}
      onPointerLeave={leave}
    >
      {council && !sender && (
        <span className="whitespace-nowrap group-hover/reply:underline">{replyIcon ? <ReplyIcon className="size-(--vis-icon-row)" /> : 'in reply to '}</span>
      )}
      <InlineButton
        aria-label={replyIcon && sender ? label : undefined}
        ref={chipRef}
        aria-haspopup="dialog"
        aria-expanded={at !== null}
        data-selected={selected || undefined}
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
          setAt(chipPanelPosition(chip, kind));
          setPinned(true);
        }}
        className={chipFace(council, !!sender)}
      >
        {icon}
        {replyIcon && sender ? <ReplyIcon className="size-(--vis-icon-row)" /> : label}
      </InlineButton>
      {sender && <>{' '}{sender}</>}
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
          className={kind === 'council' ? 'border-dialog-edge/40 shadow-float outline-none' : 'outline-none'}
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

const CHIP_ICON = 'size-(--vis-icon-mark)';

// A selected chip paints one band with the words: the selection colour on its box and
// on its right margin, with no gap or second band on its own label. iOS paints its
// own band, so it only drops the chip background there.
const SELECTED_CHIP = [
  'data-[selected]:selection:bg-transparent',
  'not-supports-[-webkit-touch-callout:none]:data-[selected]:rounded-none',
  'not-supports-[-webkit-touch-callout:none]:data-[selected]:bg-primary',
  'not-supports-[-webkit-touch-callout:none]:data-[selected]:text-primary-foreground',
  'not-supports-[-webkit-touch-callout:none]:data-[selected]:shadow-[2px_0_0_var(--vis-color-primary)]',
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
        className={`min-h-0 flex-1 overflow-auto overscroll-contain whitespace-pre-wrap break-words px-(--layout-md) py-(--layout-sm) type-request [&>:first-child]:pr-(--layout-rail) text-you-message-foreground ${PROSE}`}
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
  label, src, alt, overlayId, cue, canLoad,
}: {
  label: string;
  src: string | null;
  alt: string;
  overlayId?: string;
  canLoad?: boolean;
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
        onOpen={src || canLoad ? () => setOpen(true) : undefined}
      >
        <div data-image-body className="flex min-h-0 flex-1 items-center justify-center overflow-auto px-(--layout-md) pb-(--layout-md) pt-(--layout-row)">
          {src ? (
            <img src={src} alt={alt} className="max-h-[60vh] max-w-full object-contain" />
          ) : (
            cue ?? <p className="type-trace-caption text-dialog-hint">The picture is not stored with this message.</p>
          )}
        </div>
      </InlineChip>
      {open && !src && canLoad && (
        <Dialog open onOpenChange={setOpen}>
          <DialogContent title={alt} manageFocus onClose={() => setOpen(false)}>{cue}</DialogContent>
        </Dialog>
      )}
      {open && src && <ImageViewer src={src} name={alt} onClose={() => setOpen(false)} />}
    </>
  );
}

/** The chip of one stored picture of a user message. */
function StoredImageChip({
  summary, attachment, stored, sid, turnId,
}: {
  summary: string;
  attachment?: HeldAttachment;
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
      canLoad={attachment && stored?.canLoad(attachment)}
      cue={attachment && stored ? <StoredBytesCue attachment={attachment} noun="picture" stored={stored} /> : undefined}
    />
  );
}

function UserAttachments({
  attachments, stored,
}: {
  attachments: HeldAttachment[];
  stored: StoredBytes;
}) {
  // Pictures are chips in the message line; clips, recordings and files stay below it.
  const media = attachments.filter((att) =>
    att.media_type.startsWith('audio/') || ((att.base64 || stored.canLoad(att)) && att.media_type.startsWith('video/')),
  );
  const files = attachments.filter((att) => !/^(image|video|audio)\//.test(att.media_type));
  return (
    <div className="min-w-0">
      <UserFileAttachments files={files} stored={stored} />
      <UserMediaAttachments attachments={media} stored={stored} />
    </div>
  );
}

function UserFileAttachments({ files, stored }: { files: HeldAttachment[]; stored: StoredBytes }) {
  if (!files.length) return null;
  return (
    <div className="mt-(--layout-control) min-w-0">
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
  attachments: mediaAttachments, stored,
}: {
  attachments: HeldAttachment[];
  stored: StoredBytes;
}) {
  if (!mediaAttachments.length) return null;
  const recordings = mediaAttachments.filter((a) => Boolean(a.media_type?.startsWith('audio/')));
  const clips = mediaAttachments.filter((a) => Boolean(a.media_type?.startsWith('video/')));
  return (
    <div className="mt-(--layout-control) min-w-0">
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
            name={att.filename ?? undefined}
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
    </div>
  );
}

function UserMessageHeading({ position, createdAt, parts }: {
  position?: number;
  createdAt?: number;
  parts: UserMessagePart[];
}) {
  const compact = useMediaMatch(NARROW_SCREEN);
  return (
    <div className="mb-(--layout-hairline) flex min-h-6 flex-wrap items-center justify-start gap-(--layout-gap) face-app type-turn-meta emphasis-strong text-code-syntax-number">
      <span>You</span>
      <MessageActions text={userCopyText(parts)} />
      <div className="ml-auto">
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

function UserCouncilMessageBody({ council, content }: { council?: TurnCouncil; content: string }) {
  if (!council?.entries?.length) return <CouncilRequestBody>{content}</CouncilRequestBody>;
  return (
    <>
      {council.entries.map((entry, index) => (
        <div key={entry.entry_id} className={index ? 'mt-(--layout-sm)' : undefined}>
          <CouncilRequestBody>{entry.content}</CouncilRequestBody>
        </div>
      ))}
    </>
  );
}

type UserMessageProps = {
  children: string;
  attachments?: HeldAttachment[];
  position?: number;
  createdAt?: number;
  /** With `sid` and `turnId`: reads the bytes that a transcript row left in the store. */
  client?: GatewayClient;
  sid?: string;
  turnId?: string;
};

/** The words of a request, marked with their language. */
function RequestText({ parts, children }: { parts: UserMessagePart[]; children: ReactNode }) {
  const language = textLanguage(parts.map((part) => (part.type === 'text' ? part.text : '')).join(' '));
  return (
    <ProseLanguage value={language}>
      <div lang={language} className={requestText} data-search-text>{children}</div>
    </ProseLanguage>
  );
}

/**
 * Most requests are words alone. They mount no store of attachment
 * bytes: on 2 000 turns those hooks were a tenth of the fibers and state of a turn.
 */
export const UserMessage = memo(function UserMessage(props: UserMessageProps) {

  const { children, attachments, position, createdAt, sid, turnId } = props;
  const hasUserAttachments = attachments?.some((a) => (a.source ?? 'user') === 'user') ?? false;
  if (hasUserAttachments) return <RichUserMessage {...props} />;
  const parts = parseUserMessage(children);
  if (parts.some((part) => part.type !== 'text')) return <RichUserMessage {...props} />;
  return (
    <article className={requestArticle} data-transcript-message data-search-side="request">
      <UserMessageHeading position={position} createdAt={createdAt} parts={parts} />
      <RequestText parts={parts}>
        <UserMessageParts parts={parts} sid={sid} turnId={turnId} />
      </RequestText>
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

  const parts = parseUserMessage(children);
  // Tool artifacts render in the assistant trace.
  const userAttachments = useMemo(
    () => (attachments ?? []).filter((a) => (a.source ?? 'user') === 'user'),
    [attachments],
  );
  return (
    <article className={requestArticle} data-transcript-message data-search-side="request">
      <UserMessageHeading position={position} createdAt={createdAt} parts={parts} />
      <RichMessageBody parts={parts} attachments={userAttachments} client={client} sid={sid} turnId={turnId} />
    </article>
  );
}

/** The caller supplies authorized inline bytes. This view has no session to read from. */
export function ConversationAttachment({ attachment }: { attachment: HeldAttachment }) {
  if (!hasAttachmentBytes(attachment)) return null;
  return (
    <LocalAttachmentPreview>
      <RichMessageBody parts={[]} attachments={[attachment]} />
    </LocalAttachmentPreview>
  );
}

export function LocalAttachmentPreview({ children }: { children: ReactNode }) {
  return (
    <InlinePreview.Provider value>
      <ArtifactLinkContext.Provider value={null}>{children}</ArtifactLinkContext.Provider>
    </InlinePreview.Provider>
  );
}

function RichMessageBody({
  parts, attachments, client, sid, turnId,
}: Pick<UserMessageProps, 'client' | 'sid' | 'turnId'> & {
  parts: UserMessagePart[];
  attachments: HeldAttachment[];
}) {
  const words = parts.some((part) => part.type !== 'text' || part.text.trim() !== '');
  // An empty request still parses to ONE empty text part, so "is there a body?" is
  // a question about the WORDS, never about the array's length. A message with
  // nothing at all in it keeps its bubble, because that empty paper is all there
  // is of it; a message whose whole content is the file it carries does not,
  // because the attachment below already stands for it.
  // The person already saw the pictures they sent: each one is a chip in the line, never a plate.
  const stored = useStoredBytes(attachments, client, sid, turnId);
  const pictures = attachments.filter((att) => att.media_type.startsWith('image/'));
  const hasBody = words || attachments.length === 0 || pictures.length > 0;
  // The bubble uses the same prose rule as answers. Its raw text can contain
  // paths and URLs that the renderer cannot scope separately, so `break-words` remains
  // the last-resort overflow guard while hyphenation keeps the rag even.
  return (
    <>
      {hasBody ? (
        <RequestText parts={parts}>
          <UserMessageParts parts={parts} pictures={pictures} stored={stored} sid={sid} turnId={turnId} />
        </RequestText>
      ) : null}
      {attachments.length > 0 && (
        <UserAttachments attachments={attachments} stored={stored} />
      )}
    </>
  );
}
