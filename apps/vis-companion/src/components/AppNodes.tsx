/**
 * The review nodes of an app attachment: a `diff` with threads on its lines, and
 * a `thread` of its own. Both read the same host state and save through the same
 * `draft` action. Without an app the threads are read only.
 */

import { ToggleGroup, ToggleGroupItem } from '@/components/ui/toggle-group';
import { Fragment, useCallback, useContext, useEffect, useMemo, useRef, useState, useSyncExternalStore, type CSSProperties, type PointerEvent as ReactPointerEvent, type ReactNode } from 'react';
import { createPortal, flushSync } from 'react-dom';

import type { AppActionResult, AppActionStatus } from '../lib/app-actions';
import {
  anchorKey,
  anchorLines,
  anchorRange,
  lineOrders,
  startOf,
  inSpan,
  fileChange,
  filterDiffFiles,
  type DiffSearchMatch,
  fileStat,
  hiddenLinesBefore,
  diffShape,
  strayThreads,
  fileTree,
  splitRows,
  wrappedLines,
  type AppDiffFile,
  type AppDiffHunk,
  type AppDiffLine,
  type DiffSpan,
  type SplitRow,
} from '../lib/app-diff';
import { useMediaMatch } from '../lib/fit-rows';
import {
  type LiveDiffPreview,
  type LiveInputNode,
  type LiveNode,
  type LiveNodeOf,
} from '../lib/live-view';
import {
  ChevronIcon,
  DiffChangeIcon,
  RefreshIcon,
  ReviewFileIcon,
  RenameArrowIcon,
  WhitespaceIcon,
  TestFilesIcon,
  PlusIcon,
  CollapseAllIcon,
  ExpandAllIcon,
  FileTreeIcon,
  SideBySideIcon,
  UnifiedDiffIcon,
  ViewOptionsIcon,
  WrapIcon,
} from './icons';
import { COMMAND_ICONS } from './command-icons';
import { DiffSearch } from './AppDiffSearch';
import { useDiffSearch } from './diff-search';
import { ImageNodeView } from './AppImage';
import { MediaNodeView } from './AppMedia';
import { ariaShortcut } from '../lib/app-shortcuts';
import { BandActionsContext, BandSlotContext } from '@/components/ui/band-slot';
import { Button } from '@/components/ui/button';
import { iconSize } from '@/components/ui/classes';
import { CollapsibleContent } from '@/components/ui/collapsible';
import { CopyButton } from '@/components/ui/copy-button';
import { DropdownMenu, type DropdownMenuEntry } from '@/components/ui/dropdown-menu';
import { ActionStatus, DraftEditor } from './ReviewDraft';
import { cn } from '@/lib/utils';
import { useReviewPref, useReviewState } from '../lib/review-memory';
import { CODE_DEFAULT_CLASS, highlightSegments, languageOfPath, type SyntaxSegment } from '../lib/syntax';
import type { ViewAnchor, ViewMessage, ViewShortcut, ViewThread } from '../lib/wire.generated';

/** What an app gives its review nodes. Absent, the nodes are read only. */
export interface AppNodeActions {
  /**
   * Save the draft of one thread, or start a thread on `anchor` or on the canvas
   * item `itemId`. The next message of the session adds each saved draft. A null
   * body removes the draft.
   */
  draft: (
    nodeId: string,
    target: { threadId?: string; anchor?: ViewAnchor; itemId?: string; body: string | null },
    baseSeq?: number,
  ) => Promise<AppActionResult>;
  /** A local draft needs an explicit action to move it to the composer. */
  draftLabel?: (id: string) => string;
  /** The version of the draft shown by the app. */
  baseSeq?: number;
  /** The app is closed or its owner is not connected: show, do not act. */
  isReadOnly: boolean;
}

function authorWord(message: ViewMessage): string {
  if (message.author.name) return message.author.name;
  return { human: 'Human', agent: 'Agent', extension: 'Extension' }[message.author.kind];
}

interface MessagesProps {
  messages: readonly ViewMessage[];
}

function Messages({ messages }: MessagesProps) {
  if (messages.length === 0) return null;
  return (
    <ol className="space-y-(--layout-sm)">
      {messages.map((message) => (
        <li key={message.id} className="min-w-0" data-message-id={message.id}>
          <span className="block face-app type-detail emphasis-strong text-dialog-foreground">
            {authorWord(message)}
          </span>
          <p className="whitespace-pre-wrap face-app type-copy text-white [overflow-wrap:anywhere]">
            {message.body}
          </p>
        </li>
      ))}
    </ol>
  );
}

function ThreadDraft({ draft, isFinding, label }: { draft: string; isFinding: boolean; label?: string }) {
  return (
    <div className="min-w-0">
      <span className="block face-app type-detail text-dialog-hint">
        {label ?? (isFinding ? 'In the next message' : 'Comment · in the next message')}
      </span>
      {draft !== '' && (
        <p className="whitespace-pre-wrap face-app type-copy text-dialog-foreground [overflow-wrap:anywhere]">
          {draft}
        </p>
      )}
    </div>
  );
}

interface ThreadBlockProps {
  thread: ViewThread;
  nodeId: string;
  actions?: AppNodeActions;
  title?: string;
}

/**
 * One thread. A thread without messages is a comment of the human, and the next
 * message of the session adds its draft. A thread with messages is a finding: its
 * messages stay as text, and "Add to message" adds them, with an optional note.
 */
function ThreadActions({ nodeId, thread, actions, isAdded, isFinding, onEdit }: ThreadBlockProps & {
  isAdded: boolean;
  isFinding: boolean;
  onEdit: () => void;
}) {
  const [status, setStatus] = useState<AppActionStatus>('idle');
  const remove = async () => {
    if (!actions) return;
    setStatus('saving');
    const result = await actions.draft(nodeId, { threadId: thread.id, body: null });
    setStatus(result.status === 'saved' ? 'idle' : result.status);
  };
  return (
    <div className="flex flex-wrap items-center gap-(--layout-gap)">
      <Button variant="outline" size="sm" onClick={onEdit}>
        {!isAdded ? 'Add to message' : isFinding ? 'Edit note' : 'Edit'}
      </Button>
      {isAdded && (
        <Button
          variant="outline"
          size="sm"
          disabled={status === 'saving'}
          onClick={() => void remove()}
        >
          Remove
        </Button>
      )}
      <ActionStatus status={status} />
    </div>
  );
}

function ThreadBlock({ thread, nodeId, actions, title }: ThreadBlockProps) {
  const [isEditing, setEditing] = useReviewState(`${nodeId}:${thread.id}:editing`, false);
  const isFinding = thread.messages.length > 0;
  const isAdded = thread.draft !== undefined;
  const draft = thread.draft ?? '';
  const canEdit = Boolean(actions) && !actions?.isReadOnly;
  return (
    <section
      className="comment-panel space-y-(--layout-sm)"
      aria-label={title ?? 'Thread'}
      data-thread-id={thread.id}
    >
      <Messages messages={thread.messages} />
      {isAdded && !isEditing && <ThreadDraft draft={draft} isFinding={isFinding} label={actions?.draftLabel?.(thread.id)} />}
      {isEditing && actions ? (
        <DraftEditor
          memoryId={`${nodeId}:${thread.id}:${draft}`}
          label={isFinding ? 'Note' : 'Edit comment'}
          saved={draft}
          placeholder={isFinding ? 'Add a note (optional)…' : undefined}
          submitLabel={isFinding && !isAdded ? 'Add to message' : 'Save'}
          isBlankAllowed={isFinding}
          onSave={(body) => actions.draft(nodeId, { threadId: thread.id, body })}
          onClose={() => setEditing(false)}
        />
      ) : (
        canEdit && (
          <ThreadActions {...{ nodeId, thread, actions, isAdded, isFinding }} onEdit={() => setEditing(true)} />
        )
      )}
    </section>
  );
}

interface ThreadNodeViewProps {
  node: LiveNodeOf<'thread'>;
  actions?: AppNodeActions;
}

/** A thread node: one discussion. */
export function ThreadNodeView({ node, actions }: ThreadNodeViewProps) {
  const thread: ViewThread = {
    id: node.id,
    messages: node.messages,
    ...(node.draft === undefined ? {} : { draft: node.draft }),
  };
  return (
    <div className="min-w-0">
      <ThreadBlock thread={thread} nodeId={node.id} actions={actions} title={node.label} />
    </div>
  );
}

/**
 * A gutter reserves three character slots, and a smaller one for single digits. After
 * the number it keeps two characters free, where the Add comment control stands.
 */
function numberWidth(digits: number): number {
  return digits === 1 ? 41.11 : Math.max(48.94, (digits + 3.25) * 7.83);
}

/** One pointer drag over the diff lines. A `comment` drag opens an editor on its lines when it ends. */
interface LineDrag {
  kind: 'select' | 'comment';
  pointerId: number;
  pivot: ViewAnchor;
  current: ViewAnchor;
}

/**
 * The line under the pointer, in the file of the drag. Like `@pierre/diffs`, the point
 * decides, so the code of a row and the gutter of a row both count. A split row has two
 * lines: the column under the pointer gives the side.
 */
function lineAt(event: PointerEvent, drag: LineDrag): ViewAnchor | null {
  const hit =
    document.elementFromPoint?.(event.clientX, event.clientY) ??
    (event.target instanceof Element ? event.target : null);
  const cells = [...(hit?.closest('tr')?.querySelectorAll<HTMLElement>('[data-line-number]') ?? [])].filter(
    (cell) => cell.dataset.linePath === drag.pivot.path,
  );
  const cell = [...cells].reverse().find((one) => one.getBoundingClientRect().left <= event.clientX) ?? cells[0];
  if (!cell) return null;
  const side = cell.dataset.lineSide === 'old' ? 'old' : 'new';
  return { path: drag.pivot.path, side, line: Number(cell.dataset.lineNumber) };
}

interface GutterProps {
  line: AppDiffLine;
  digits: number;
  canComment: boolean;
  path: string;
  /** `isExtended` is a Shift click: it selects the lines from the last picked line. */
  onActivate: (line: AppDiffLine, isExtended: boolean) => void;
  /** A pointer press on the number or on the control starts a drag over the lines. */
  onPress: (line: AppDiffLine, kind: LineDrag['kind'], event: ReactPointerEvent) => void;
  side?: 'old' | 'new';
  /** The line is the last line of the selection. It holds the Add comment control. */
  selected: boolean;
  /** An editor is open in this diff. The hover control then stays away. */
  isDrafting: boolean;
  onComment: (line: AppDiffLine) => void;
}

/** The number stays visible while the file scrolls sideways. */
function Gutter({
  line,
  digits,
  canComment,
  path,
  onActivate,
  onPress,
  side = 'new',
  selected,
  isDrafting,
  onComment,
}: GutterProps) {
  return (
    <td
      data-kind={line.kind}
      className="diff-gutter"
      style={{ width: numberWidth(digits) }}
      data-line-path={line.anchor.path}
      data-line-side={line.anchor.side}
      data-line-number={line.anchor.line}
    >
      {canComment ? (
        <Button
          type="button"
          variant="plain"
          nativeClick
          // The line number is also the selection target in the gutter.
          className="diff-line-button app-focus-ring"
          aria-label={`Comment on ${path} ${line.anchor.side === 'old' ? 'old ' : ''}line ${line.anchor.line}`}
          onClick={(event) => onActivate(line, event.shiftKey)}
          onPointerDown={(event) => {
            if (event.button === 0 && !event.shiftKey && event.pointerType !== 'touch') onPress(line, 'select', event);
          }}
        >
          {side === 'old' ? line.old_line : line.anchor.line}
        </Button>
      ) : side === 'old' ? (
        line.old_line
      ) : (
        line.anchor.line
      )}
      {/* A pointer gets the control on the line under it. The keyboard and a touch
          screen select the line first, through its number, and then get the control. */}
      {canComment && (selected || !isDrafting) && (
        <Button
          type="button"
          variant="plain"
          nativeClick
          // The gutter sets when this comment action is visible.
          className="diff-add-comment app-focus-ring"
          data-keep-draft
          {...(selected ? { 'aria-label': 'Add comment' } : { 'aria-hidden': true, tabIndex: -1, 'data-hover-only': '' })}
          onClick={() => onComment(line)}
          onPointerDown={(event) => {
            if (event.button === 0) onPress(line, 'comment', event);
          }}
        >
          <PlusIcon className="size-(--vis-icon-action)" />
        </Button>
      )}
    </td>
  );
}

interface SearchTextProps {
  text: string;
  offset: number;
  match?: DiffSearchMatch;
}

/** The current search occurrence does not erase a changed word's tint. */
function SearchText({ text, offset, match }: SearchTextProps) {
  if (!match || match.end <= offset || match.start >= offset + text.length) return text;
  const start = Math.max(0, match.start - offset);
  const end = Math.min(text.length, match.end - offset);
  return (
    <>
      {text.slice(0, start)}
      <mark data-search-hit>{text.slice(start, end)}</mark>
      {text.slice(end)}
    </>
  );
}

/**
 * The pieces of one changed word in their code colours. Word and colour edges both
 * cut the text, so a coloured token that a change splits keeps its colour on both
 * sides of the change.
 */
function paintedRuns(
  words: readonly DiffSpan[],
  colours: readonly SyntaxSegment[],
): { text: string; start: number; isChanged: boolean; className: string }[][] {
  const edges: { end: number; className: string }[] = [];
  let at = 0;
  for (const colour of colours) {
    at += colour.text.length;
    edges.push({ end: at, className: colour.className });
  }
  let start = 0;
  let edge = 0;
  return words.map((word) => {
    const end = start + word.text.length;
    const runs: { text: string; start: number; isChanged: boolean; className: string }[] = [];
    let from = start;
    while (from < end) {
      while (edge < edges.length && edges[edge]!.end <= from) edge += 1;
      const colour = edges[edge];
      const to = Math.min(end, colour?.end ?? end);
      runs.push({
        text: word.text.slice(from - start, to - start),
        start: from,
        isChanged: word.isChanged,
        className: colour?.className ?? CODE_DEFAULT_CLASS,
      });
      from = to;
    }
    start = end;
    return runs;
  });
}

interface LineCodeProps {
  line: AppDiffLine;
  words?: readonly DiffSpan[];
  match?: DiffSearchMatch;
  /** The Prism language of the file; '' draws the code in one colour. */
  language: string;
}

/** Changed words and code colours retain the same line box as the surrounding code. */
function LineCode({ line, words, match, language }: LineCodeProps) {
  const parts = words ?? [{ text: line.text, isChanged: false }];
  const colours = language ? highlightSegments(line.text, language) : [];
  return (
    <td data-kind={line.kind} className="diff-code">
      {line.kind !== 'context' && (
        <span className="sr-only">{line.kind === 'add' ? 'Added: ' : 'Removed: '}</span>
      )}
      {paintedRuns(parts, colours).map((runs, at) => {
        const pieces = runs.map((run) => {
          const text = <SearchText text={run.text} offset={run.start} match={match} />;
          return run.className === CODE_DEFAULT_CLASS ? (
            <Fragment key={run.start}>{text}</Fragment>
          ) : (
            <span key={run.start} className={run.className}>
              {text}
            </span>
          );
        });
        return parts[at]!.isChanged ? (
          <span key={at} className="diff-word">
            {pieces}
          </span>
        ) : (
          <Fragment key={at}>{pieces}</Fragment>
        );
      })}
    </td>
  );
}

interface HunkProps {
  hunk: AppDiffHunk;
  layout: ChunkLayout;
  /** The anchor keys of the open editor, the current match and the selection: their chunks stay mounted. */
  pinned: ReadonlySet<string>;
  file: AppDiffFile;
  at: number;
  digits: number;
  words: ReadonlyMap<string, DiffSpan[]>;
  split: boolean;
  nodeId: string;
  byAnchor: ReadonlyMap<string, ViewThread[]>;
  opened: ViewAnchor | null;
  selected: ViewAnchor | null;
  searchAnchor: string | undefined;
  searchMatch: DiffSearchMatch | undefined;
  onComment: (line: AppDiffLine) => void;
  actions?: AppNodeActions;
  onActivate: (line: AppDiffLine, isExtended: boolean) => void;
  onPress: (line: AppDiffLine, kind: LineDrag['kind'], event: ReactPointerEvent) => void;
  /** The position of each line in its file, for the rows of a range. */
  orders: ReadonlyMap<string, number>;
  onClose: () => void;
}

interface LineThreadsProps {
  lines: AppDiffLine[];
  model: HunkProps;
}

/** A thread occupies the file width, rather than the code's scroll width. */
function LineThreads({ lines, model }: LineThreadsProps) {
  const threads = lines.flatMap((line) => model.byAnchor.get(anchorKey(line.anchor)) ?? []);
  const opened = lines.some((line) => model.opened && anchorKey(line.anchor) === anchorKey(model.opened))
    ? model.opened
    : null;
  if (!threads.length && !opened) return null;
  return (
    <tr>
      <td colSpan={model.split ? 4 : 2} className="p-0">
        <div className="diff-threads space-y-(--layout-sm) px-(--layout-sm) py-(--layout-sm)">
          {threads.map((thread) => (
            <ThreadBlock
              key={thread.id}
              thread={thread}
              nodeId={model.nodeId}
              actions={model.actions}
              title={`Thread on ${model.file.path} ${thread.anchor ? anchorLines(thread.anchor) : 'line'}`}
            />
          ))}
          {opened && model.actions && (
            <div className="comment-panel">
              <DraftEditor
                memoryId={`${model.nodeId}:${anchorKey(startOf(opened))}:${anchorKey(opened)}`}
                label={`Comment on ${model.file.path} ${anchorLines(opened)}`}
                saved=""
                submitLabel="Comment"
                onSave={(body) =>
                  model.actions!.draft(model.nodeId, {
                    anchor: opened,
                    body,
                  })
                }
                onClose={model.onClose}
              />
            </div>
          )}
        </div>
      </td>
    </tr>
  );
}

/**
 * Both modes put the rows of a hunk inside the file's shared scroller, one table for
 * each chunk. A chunk away from the viewport is a gap of its height.
 */
function HunkView(model: HunkProps) {
  const cell = (line: AppDiffLine | undefined, side: 'old' | 'new') =>
    line ? (
      <>
        <Gutter
          line={line}
          digits={model.digits}
          path={model.file.path}
          canComment={Boolean(model.actions) && !model.actions?.isReadOnly}
          onActivate={model.onActivate}
          onPress={model.onPress}
          side={side}
          selected={Boolean(model.selected && anchorKey(line.anchor) === anchorKey(model.selected))}
          isDrafting={model.opened !== null}
          onComment={model.onComment}
        />
        <LineCode
          line={line}
          words={model.words.get(anchorKey(line.anchor))}
          language={languageOfPath(model.file.path)}
          match={
            model.searchMatch && anchorKey(line.anchor) === model.searchAnchor ? model.searchMatch : undefined
          }
        />
      </>
    ) : (
      <>
        <td className="diff-gutter diff-empty" style={{ width: numberWidth(model.digits) }} />
        <td className="diff-empty" />
      </>
    );
  const chunks = hunkChunks(model.file.path, model.at, model.hunk, model.split);
  return (
    <div className="diff-hunk-block min-w-0">
      <HunkSeparator hunks={model.file.hunks} at={model.at} />
      {chunks.map((chunk) => (
        <NearChunk
          key={chunk.key}
          layout={model.layout}
          chunk={chunk.key}
          isPinned={chunk.anchors.some((key) => model.pinned.has(key))}
          estimate={(columns) =>
            chunk.rows.reduce((sum, { row }) => sum + rowLines([row.old, row.new], columns), 0) * DIFF_ROW_HEIGHT +
            chunk.anchors.reduce(
              (sum, key) => sum + (model.byAnchor.get(key) ?? []).reduce((height, thread) => height + threadHeight(thread, columns), 0),
              0,
            )
          }
        >
          <table className="diff-table" data-diff-lines>
            <tbody>
              {chunk.rows.map(({ row, old, lines }) => (
                <DiffRow key={anchorKey(lines[0].anchor)} old={old} next={row.new} split={model.split} lines={lines} model={model} cell={cell} />
              ))}
            </tbody>
          </table>
        </NearChunk>
      ))}
    </div>
  );
}

interface DiffRowProps {
  old?: AppDiffLine;
  next?: AppDiffLine;
  split: boolean;
  lines: AppDiffLine[];
  model: HunkProps;
  cell: (line: AppDiffLine | undefined, side: 'old' | 'new') => ReactNode;
}

function DiffRow({ old, next, split, lines, model, cell }: DiffRowProps) {
  const isSelected = lines.some((line) => inSpan(model.selected, line.anchor, model.orders));
  const selection = model.selected?.start_line === undefined ? 'single' : 'range';
  return (
    <>
      <tr
        data-anchor={next ? anchorKey(next.anchor) : undefined}
        data-search-current={lines.some((line) => anchorKey(line.anchor) === model.searchAnchor) || undefined}
        data-line-kind={!split ? next?.kind : undefined}
        data-selected-line={isSelected ? selection : undefined}
      >
        {split && cell(old, 'old')}
        {cell(next, 'new')}
      </tr>
      <LineThreads lines={lines} model={model} />
    </>
  );
}

const CHANGE_MARK: Record<ReturnType<typeof fileChange>, { letter: string; word: string; ink: string }> = {
  added: { letter: 'A', word: 'Added', ink: 'text-ok-ink' },
  deleted: { letter: 'D', word: 'Deleted', ink: 'text-err-ink' },
  renamed: { letter: 'R', word: 'Renamed', ink: 'text-link-fg' },
  modified: { letter: 'M', word: 'Modified', ink: 'text-link-fg' },
};

interface DiffStatProps {
  additions: number;
  deletions: number;
  isFile?: boolean;
  review?: boolean;
}

/** Review puts additions first and omits empty sides. */
function DiffStat({ additions, deletions, isFile = false, review }: DiffStatProps) {
  if (review && !additions && !deletions) return null;
  const showZeros = !review && (!isFile || additions === deletions);
  const added = (showZeros || additions > 0) && <span className="text-ok-ink">+{additions}</span>;
  const removed = (showZeros || deletions > 0) && <span className="text-err-ink">-{deletions}</span>;
  return (
    <span className="diff-stat flex shrink-0 items-center gap-(--layout-xs) face-app figures-table">
      {review ? <>{added}{removed}</> : <>{removed}{added}</>}
    </span>
  );
}

interface FileHeaderProps {
  file: AppDiffFile;
  review: boolean;
  canFold: boolean;
  isOpen: boolean;
  onToggle: () => void;
}

/**
 * The band of one file: chevron, change mark, path, copy and the line counts. It
 * stays at the top while its lines scroll by, and a press folds the file.
 */
function FileHeader({ file, review, canFold, isOpen, onToggle }: FileHeaderProps) {
  const kind = fileChange(file);
  const change = CHANGE_MARK[kind];
  const renamed = file.old_path && file.new_path && file.old_path !== file.new_path;
  const slash = file.path.lastIndexOf('/');
  const stat = !file.binary && <DiffStat {...fileStat(file)} isFile review={review} />;
  const mark = `${iconSize.row} shrink-0 diff-change-${kind}`;
  const header = cn('diff-file-header', review && 'border-b border-edge/60');
  const label = (
    <>
      {review ? <ReviewFileIcon path={file.path} className={mark} /> : <DiffChangeIcon kind={kind} className={mark} />}
      <span className="sr-only">{change.word}</span>
      <span className="diff-file-path" title={renamed ? `${file.old_path} → ${file.path}` : file.path}>
        {renamed && (
          <>
            <span className="diff-old-path">{file.old_path}</span>
            <RenameArrowIcon className="size-(--vis-icon-row)" />
          </>
        )}
        {review ? <>
          <span className="min-w-0 emphasis-heading">{file.path.slice(slash + 1)}</span>
          {slash > 0 && <span className="min-w-0 shrink-[100] type-control-detail text-dialog-hint @max-[29rem]:hidden">{file.path.slice(0, slash)}</span>}
        </> : <span>{file.path}</span>}
      </span>
    </>
  );
  if (!canFold) {
    return (
      <header className={header}>
        <div className="diff-fold">
          <span className="size-(--vis-icon-row) shrink-0" aria-hidden />
          {label}
        </div>
        <CopyButton
          value={file.path}
          label={`Copy path ${file.path}`}
          title="Copy file path"
          size="sm"
          className="diff-copy"
        />
        <span className="flex-1" />
        {stat}
      </header>
    );
  }
  return (
    <header className={cn(header, isOpen && 'is-open')}>
      <Button
        type="button"
        variant="plain"
        nativeClick
        // The file header sets the fold target.
        className="diff-fold app-focus-ring"
        aria-expanded={isOpen}
        aria-label={`${isOpen ? 'Fold' : 'Unfold'} ${file.path}`}
        onClick={onToggle}
      >
        <ChevronIcon open={isOpen} className="size-(--vis-icon-row) text-dialog-hint" />
        {label}
      </Button>
      <CopyButton
        value={file.path}
        label={`Copy path ${file.path}`}
        title="Copy file path"
        size="sm"
        className="diff-copy"
      />
      <span className="flex-1" />
      {stat}
    </header>
  );
}

interface HunkSeparatorProps {
  hunks: readonly AppDiffHunk[];
  at: number;
}

/** The quiet bar between two hunks: how many unchanged lines the diff leaves out. */
function HunkSeparator({ hunks, at }: HunkSeparatorProps) {
  const hidden = hiddenLinesBefore(hunks, at);
  if (hidden === 0) return null;
  const header = hunks[at].header;
  const unit = hidden === 1 ? 'line' : 'lines';
  return (
    <ContextBand
      reach={at === 0 ? 'up' : 'both'}
      title={`${header}; source context is not included in this patch`}
      label={hidden === null ? header : `${hidden} unmodified ${unit}`}
    />
  );
}

interface ContextBandProps {
  label: string;
  title: string;
  reach: 'up' | 'down' | 'both';
}

/**
 * A patch cannot reveal lines that its producer did not include. The mark points to
 * where the left-out lines are: up above the first hunk, both ways
 * between two hunks, down after the last.
 */
function ContextBand({ label, title, reach }: ContextBandProps) {
  return (
    <div className="diff-context" title={title}>
      <span className="diff-context-marker" aria-hidden>
        {reach === 'both' ? (
          <ExpandAllIcon className="size-(--vis-icon-row)" />
        ) : (
          <ChevronIcon open={reach === 'down'} className={reach === 'up' ? 'size-(--vis-icon-row) [&>path]:-rotate-90' : 'size-(--vis-icon-row)'} />
        )}
      </span>
      <span className="diff-hunk">{label}</span>
    </div>
  );
}

/**
 * The lines that a diff mounts at once: more than a tall screen shows. The chunks after them mount
 * only near the viewport, and the first report of the viewport unmounts the eager rows far from it.
 */
const DIFF_EAGER_LINES = 240;
/** A phone shows about 45 rows and builds rows slower, so it mounts fewer lines at once. */
const DIFF_EAGER_LINES_PHONE = 160;
/** A tablet or a desk. A narrower screen is a phone. */
const WIDE_SCREEN = '(min-width: 48rem)';
/** How far outside its scroller a chunk mounts, so that a scroll meets rows and not a gap. */
const DIFF_NEAR_MARGIN = 1200;
const DIFF_ROW_HEIGHT = 20;
const DIFF_HUNK_HEIGHT = 28;
const DIFF_FILE_HEADER_HEIGHT = 40;

/** The height of a file whose rows are not mounted, before the browser measured it. */
function estimatedFileHeight(file: AppDiffFile, columns: number | null = null): number {
  const lines = file.hunks.reduce(
    (count, hunk) => count + hunk.lines.reduce((sum, line) => sum + rowLines([line], columns), 0),
    0,
  );
  return DIFF_FILE_HEADER_HEIGHT + lines * DIFF_ROW_HEIGHT + file.hunks.length * DIFF_HUNK_HEIGHT;
}

/** The lines on screen of a row: its longest side wrapped at `columns`, or one line without wrap. */
function rowLines(sides: readonly (AppDiffLine | undefined)[], columns: number | null): number {
  if (!columns) return 1;
  return Math.max(1, ...sides.map((line) => (line ? wrappedLines(line.text, columns) : 1)));
}

/** The rows of a hunk that mount or wait as one. A chunk of a long file costs a few milliseconds. */
const DIFF_CHUNK_ROWS = 64;
/** The frame of one thread under a row of an unpainted chunk, without its text. */
const DIFF_THREAD_HEIGHT = 56;
/** The columns of a thread line when the code does not wrap. */
const DIFF_THREAD_COLUMNS = 80;

/** The height that a thread stands in for: its frame and the lines of its messages and draft. */
function threadHeight(thread: ViewThread, columns: number | null): number {
  const texts = [...thread.messages.map((message) => message.body), thread.draft ?? ''];
  const lines = texts
    .filter((text) => text !== '')
    .flatMap((text) => text.split('\n'))
    .reduce((sum, line) => sum + wrappedLines(line, columns ?? DIFF_THREAD_COLUMNS), 0);
  return DIFF_THREAD_HEIGHT + lines * DIFF_ROW_HEIGHT;
}

/** One row of a chunk: the row, its old line with an old anchor, and the lines that threads and the selection name. */
interface ChunkRow {
  row: SplitRow;
  old?: AppDiffLine;
  lines: AppDiffLine[];
}

interface DiffChunk {
  key: string;
  rows: ChunkRow[];
  /** The anchor keys of the lines of the rows. */
  anchors: string[];
}

function chunkKey(path: string, hunk: number, chunk: number): string {
  return `${path}\u0000${hunk}\u0000${chunk}`;
}

/** The key of the rows of a whole file: a far file mounts none of its chunks. */
function fileChunkKey(path: string): string {
  return `${path}\u0000`;
}

function oldSide(line: AppDiffLine): AppDiffLine {
  return { ...line, anchor: { ...line.anchor, side: 'old', line: line.old_line! } };
}

function hunkRows(hunk: AppDiffHunk, split: boolean): SplitRow[] {
  return split ? splitRows(hunk.lines) : hunk.lines.map((line) => ({ new: line }));
}

/** The rows of a hunk, cut into chunks. */
function hunkChunks(path: string, at: number, hunk: AppDiffHunk, split: boolean): DiffChunk[] {
  const rows = hunkRows(hunk, split);
  const chunks: DiffChunk[] = [];
  for (let start = 0; start < rows.length; start += DIFF_CHUNK_ROWS) {
    const anchors: string[] = [];
    const cut = rows.slice(start, start + DIFF_CHUNK_ROWS).map((row): ChunkRow => {
      const old = row.old?.kind === 'context' ? oldSide(row.old) : row.old;
      const contextOld = row.new?.kind === 'context' ? oldSide(row.new) : undefined;
      const lines = [split ? old : contextOld, row.new].filter((line): line is AppDiffLine => Boolean(line));
      for (const line of lines) anchors.push(anchorKey(line.anchor));
      return { row, old, lines };
    });
    chunks.push({ key: chunkKey(path, at, start / DIFF_CHUNK_ROWS), rows: cut, anchors });
  }
  return chunks;
}

/** The first chunks of a diff in this layout, to the eager lines. They paint before the observer reports. */
function eagerChunks(files: readonly AppDiffFile[], split: boolean, eagerLines: number): Set<string> {
  const keys = new Set<string>();
  let lines = 0;
  for (const file of files) {
    for (const [at, hunk] of file.hunks.entries()) {
      if (lines >= eagerLines) return keys;
      const { length } = hunkRows(hunk, split);
      for (let start = 0; start < length && lines < eagerLines; start += DIFF_CHUNK_ROWS) {
        keys.add(fileChunkKey(file.path));
        keys.add(chunkKey(file.path, at, start / DIFF_CHUNK_ROWS));
        lines += Math.min(DIFF_CHUNK_ROWS, length - start);
      }
    }
  }
  return keys;
}

function scrollerOf(el: Element | undefined): Element | null {
  for (let parent = el?.parentElement ?? null; parent; parent = parent.parentElement) {
    const overflow = getComputedStyle(parent).overflowY;
    if (overflow === 'auto' || overflow === 'scroll') return parent;
  }
  return null;
}

function isSkipped(el: HTMLElement): boolean {
  return typeof el.checkVisibility === 'function' && !el.checkVisibility({ contentVisibilityAuto: true });
}

/**
 * Which chunks of a diff are near the viewport, and the painted height of each chunk
 * that left. One observer watches every chunk element, rows or gap. A report renders
 * only the chunks that it changes, never the whole diff.
 */
class ChunkStore {
  private observer: IntersectionObserver | null = null;
  private readonly elements = new Set<HTMLElement>();
  private readonly listeners = new Map<string, Set<() => void>>();
  private readonly near = new Map<string, boolean>();
  /** The painted height of each chunk, and the estimate of the rows that it measured. */
  private readonly heights = new Map<string, { height: number; estimate: number }>();
  private readonly layoutListeners = new Set<() => void>();
  /** False in an engine that cannot observe: it mounts every chunk. */
  readonly isObserved: boolean;
  readonly split: boolean;
  readonly eagerLines: number;
  private readonly wrap: boolean;
  private columns: number | null = null;
  private resizer: ResizeObserver | null = null;
  private width: number | null = null;
  /** The element of the diff. Its width wraps the rows, and the focus and the selection are in it. */
  private content: HTMLElement | null = null;
  /** The chunks around the focus: Tab and Shift+Tab move to rows, and a focused row stays when it scrolls away. */
  private focused = new Set<string>();
  private isFocusDue = false;
  /** The chunks inside a selection while the browser copies it. */
  private readonly copied = new Set<string>();

  constructor(split: boolean, eagerLines: number, isObserved: boolean, wrap: boolean) {
    this.split = split;
    this.eagerLines = eagerLines;
    this.isObserved = isObserved;
    this.wrap = wrap;
  }

  /** The columns of one line of a wrapped code cell, once the first rows painted. Null without wrap. */
  wrapColumns(): number | null {
    return this.columns;
  }

  readonly subscribeLayout = (listener: () => void) => {
    this.layoutListeners.add(listener);
    return () => this.layoutListeners.delete(listener);
  };

  /** Wrapped rows are as many lines high as their text fills, so the gaps wait for the width of a code cell. */
  private measureWrap(chunk: HTMLElement) {
    if (!this.wrap || this.columns !== null) return;
    const cell = chunk.querySelector<HTMLElement>('.diff-code');
    if (!cell) return;
    const probe = document.createElement('span');
    probe.style.cssText = 'position:absolute;visibility:hidden;width:1ch';
    cell.append(probe);
    const ch = probe.getBoundingClientRect().width;
    probe.remove();
    const style = getComputedStyle(cell);
    const width = cell.clientWidth - (parseFloat(style.paddingLeft) || 0) - (parseFloat(style.paddingRight) || 0);
    if (!(ch > 0 && width > 0)) return;
    this.columns = Math.max(1, Math.floor(width / ch));
    queueMicrotask(() => {
      for (const listener of this.layoutListeners) listener();
    });
  }

  isNear(key: string, eager: boolean): boolean {
    return !this.isObserved || (this.near.get(key) ?? eager) || this.focused.has(key) || this.copied.has(key);
  }

  keepFiles(files: readonly AppDiffFile[]) {
    if (!this.near.size) return;
    const paths = new Set(files.map((file) => file.path));
    for (const key of this.near.keys()) {
      if (paths.has(key.slice(0, key.indexOf('\u0000')))) continue;
      this.near.delete(key);
      this.heights.delete(key);
    }
  }

  private notify(keys: Iterable<string>) {
    for (const key of keys) for (const listener of this.listeners.get(key) ?? []) listener();
  }

  /** Holds the chunks that contain the focus, and the nearest row chunks before and after it. */
  private readonly refocus = () => {
    this.isFocusDue = false;
    const content = this.content;
    const active = document.activeElement;
    const next = new Set<string>();
    if (content && active && content.contains(active)) {
      let before: HTMLElement | null = null;
      let after: HTMLElement | null = null;
      for (const el of content.querySelectorAll<HTMLElement>('[data-diff-chunk]')) {
        if (el.contains(active)) next.add(el.dataset.diffChunk ?? '');
        else if (el.compareDocumentPosition(active) & Node.DOCUMENT_POSITION_FOLLOWING) before = el;
        else if (!el.querySelector('[data-diff-chunk]')) {
          after = el;
          break;
        }
      }
      // A chunk mounts only inside a mounted file chunk. A file chunk that mounts adds its own chunks
      // and observes them, so the next pass reaches its first rows.
      for (let el of [before, after]) {
        for (; el && content.contains(el); el = el.parentElement?.closest<HTMLElement>('[data-diff-chunk]') ?? null) {
          next.add(el.dataset.diffChunk ?? '');
        }
      }
    }
    const changed = [...next, ...this.focused].filter((key) => next.has(key) !== this.focused.has(key));
    this.focused = next;
    this.notify(changed);
  };

  /** The focus leaves before it arrives: read it after the move. */
  private readonly focusLeft = () => {
    window.setTimeout(this.refocus);
  };

  /**
   * The browser copies only the rows in the page, so a copy mounts the gaps inside the selection
   * first. A gap of a file mounts gaps of its chunks, so it repeats. The rows go after the copy.
   */
  readonly copySelection = () => {
    const content = this.content;
    const selection = document.getSelection();
    if (!content || !selection || selection.rangeCount === 0 || selection.isCollapsed) return;
    const range = selection.getRangeAt(0);
    // Expanding a gap above the viewport can move the reader during native copy.
    const scroller = scrollerOf(content);
    const top = scroller?.scrollTop;
    for (let depth = 0; depth < 3; depth++) {
      const keys = [...content.querySelectorAll<HTMLElement>('.diff-chunk-gap')]
        .filter((gap) => range.intersectsNode(gap))
        .map((gap) => gap.dataset.diffChunk ?? '');
      if (keys.length === 0) break;
      flushSync(() => {
        for (const key of keys) this.copied.add(key);
        this.notify(keys);
      });
    }
    if (this.copied.size === 0) return;
    if (scroller && top !== undefined && scroller.scrollTop !== top) scroller.scrollTop = top;
    window.setTimeout(() => {
      const keys = [...this.copied];
      this.copied.clear();
      this.notify(keys);
    });
  };

  /** The painted height of the chunk, unless its rows changed since: other threads or other columns. */
  heightOf(key: string, estimate: number): number | undefined {
    const held = this.heights.get(key);
    return held?.estimate === estimate ? held.height : undefined;
  }

  subscribe(key: string, listener: () => void): () => void {
    const held = this.listeners.get(key) ?? new Set();
    held.add(listener);
    this.listeners.set(key, held);
    return () => {
      held.delete(listener);
      if (held.size === 0) this.listeners.delete(key);
    };
  }

  readonly observe = (el: HTMLElement | null) => {
    if (!el) return;
    this.measureWrap(el);
    this.elements.add(el);
    this.observer?.observe(el);
    if (this.focused.size > 0 && !this.isFocusDue) {
      this.isFocusDue = true;
      queueMicrotask(this.refocus);
    }
    return () => {
      this.elements.delete(el);
      this.observer?.unobserve(el);
    };
  };

  start(root: Element | null, content: HTMLElement | null) {
    this.content = content;
    content?.addEventListener('focusin', this.refocus);
    content?.addEventListener('focusout', this.focusLeft);
    this.refocus();
    this.observer = new IntersectionObserver(
      (entries) => {
        const changed = new Set<string>();
        for (const entry of entries) {
          const el = entry.target as HTMLElement;
          const key = el.dataset.diffChunk ?? '';
          // Rows that leave keep their height in the gap, so the scroll length stays. A file that
          // the engine skips for `content-visibility` has no layout: WebKit gives its rows no height.
          if (!entry.isIntersecting && !el.classList.contains('diff-chunk-gap') && !isSkipped(el)) {
            const height = entry.boundingClientRect.height;
            const estimate = Number(el.dataset.diffEstimate);
            const held = this.heights.get(key);
            if (held?.height !== height || held.estimate !== estimate) {
              this.heights.set(key, { height, estimate });
              changed.add(key);
            }
          }
          if (entry.isIntersecting) this.measureWrap(el);
          if (entry.isIntersecting === this.near.get(key)) continue;
          this.near.set(key, entry.isIntersecting);
          changed.add(key);
        }
        this.notify(changed);
      },
      { root, rootMargin: `${DIFF_NEAR_MARGIN}px 0px` },
    );
    for (const el of this.elements) this.observer.observe(el);
    if (typeof ResizeObserver === 'undefined') return;
    this.resizer = new ResizeObserver(([entry]) => {
      const width = entry.contentRect.width;
      if (this.width !== null && width !== this.width) this.relayout();
      this.width = width;
    });
    // The scroller and the diff keep their width when the file list opens beside the files, so watch the files.
    this.resizer.observe(content?.querySelector('.diff-files') ?? content ?? root ?? document.documentElement);
  }

  /** Another width wraps the rows and the threads again, so the measured heights and columns are old. */
  private relayout() {
    this.heights.clear();
    this.columns = null;
    for (const el of this.elements) {
      if (!el.classList.contains('diff-chunk-gap')) this.measureWrap(el);
    }
    for (const held of this.listeners.values()) for (const listener of held) listener();
  }

  stop() {
    this.content?.removeEventListener('focusin', this.refocus);
    this.content?.removeEventListener('focusout', this.focusLeft);
    this.content = null;
    this.observer?.disconnect();
    this.observer = null;
    this.resizer?.disconnect();
    this.resizer = null;
    this.width = null;
  }
}

/**
 * A long diff mounts its rows only near the viewport, a
 * chunk at a time: all rows at once block the page. 19,000 lines are 139,000 elements,
 * and one file of 7,000 lines took 4 seconds to paint and scrolled at 15 frames a
 * second in WebKit. Keep measured heights and mounted rows across patch updates.
 */
type ChunkLayout = { store: ChunkStore; eager: ReadonlySet<string> };

function useChunkLayout(
  files: readonly AppDiffFile[],
  split: boolean,
  wrap: boolean,
  container: { current: HTMLElement | null },
): ChunkLayout {
  const eagerLines = useMediaMatch(WIDE_SCREEN) ? DIFF_EAGER_LINES : DIFF_EAGER_LINES_PHONE;
  const isObserved = typeof IntersectionObserver !== 'undefined';
  // The layout cuts and measures the chunks, so a new layout starts a new store.
  const store = useMemo(
    () => new ChunkStore(split, eagerLines, isObserved, wrap),
    [split, wrap, eagerLines, isObserved],
  );
  const eager = useMemo(() => eagerChunks(files, store.split, store.eagerLines), [files, store]);
  useEffect(() => store.keepFiles(files), [store, files]);
  useEffect(() => {
    if (!store.isObserved) return;
    store.start(scrollerOf(container.current ?? undefined), container.current);
    return () => store.stop();
  }, [store, container]);
  return { store, eager };
}

interface NearChunkProps {
  layout: ChunkLayout;
  chunk: string;
  /** The chunk mounts wherever the scroll is: it has the open editor, the current match or the selection. */
  isPinned: boolean;
  /** The height of the gap before the browser measured the rows, for the columns of a wrapped line. */
  estimate: (columns: number | null) => number;
  /** The rows. */
  children: ReactNode;
}

/** The rows of a chunk near the viewport, else a gap of their height. */
function NearChunk({ layout: { store, eager }, chunk, isPinned, estimate, children }: NearChunkProps) {
  const subscribe = (listener: () => void) => store.subscribe(chunk, listener);
  const isNear = useSyncExternalStore(subscribe, () => store.isNear(chunk, eager.has(chunk)));
  const columns = useSyncExternalStore(store.subscribeLayout, () => store.wrapColumns());
  const estimated = estimate(columns);
  const height = useSyncExternalStore(subscribe, () => store.heightOf(chunk, estimated));
  const isShown = isNear || isPinned;
  // One element holds the rows or the gap: WebKit moved the scroll by thousands of pixels when a
  // node on the screen was replaced, even at the same height.
  return (
    <div
      ref={(el) => store.observe(el)}
      data-diff-chunk={chunk}
      data-diff-estimate={estimated}
      className={isShown ? undefined : 'diff-chunk-gap'}
      aria-hidden={isShown ? undefined : true}
      style={isShown ? undefined : { height: height ?? estimated }}
    >
      {isShown && children}
    </div>
  );
}

type ReviewContextControl = { full: boolean; onFull: () => void; shortcut: string };

interface DiffNodeViewProps {
  node: LiveNodeOf<'diff'>;
  /** The session sidebar owns a single fixed row above the diff. */
  review?: ReviewContextControl;
  /** The name of the diff. It is the first word of the toolbar, so it stays in view with it. */
  heading?: ReactNode;
  actions?: AppNodeActions;
  /** The click and keys of the toolbar buttons. Absent, they are read only. */
  commands?: DiffCommandActions;
}

function useDiffSelection(nodeId: string, sourceFiles: Parameters<typeof lineOrders>[0]) {
  const [opened, setOpened] = useReviewState<ViewAnchor | null>(`${nodeId}:opened`, null);
  const [selected, setSelected] = useReviewState<ViewAnchor | null>(`${nodeId}:selected`, null);
  const orders = useMemo(() => lineOrders(sourceFiles), [sourceFiles]);

  // The line where a Shift click starts its range.
  const pivot = useRef<ViewAnchor | null>(null);
  const drag = useRef<LineDrag | null>(null);
  // The click that follows a press is part of the drag, not a second action.
  const isClickSkipped = useRef(false);
  const clickTimer = useRef<number | undefined>(undefined);
  const skipClick = useCallback(() => {
    window.clearTimeout(clickTimer.current);
    isClickSkipped.current = true;
    clickTimer.current = window.setTimeout(() => {
      isClickSkipped.current = false;
    });
  }, []);
  // The pending click outlives the drag listeners.
  useEffect(() => () => window.clearTimeout(clickTimer.current), []);
  const [isDragging, setDragging] = useState(false);

  useEffect(() => {
    if (!isDragging) return;
    const move = (event: PointerEvent) => {
      const held = drag.current;
      if (!held || event.pointerId !== held.pointerId) return;
      event.preventDefault();
      const at = lineAt(event, held);
      if (!at || anchorKey(at) === anchorKey(held.current)) return;
      held.current = at;
      setSelected(anchorRange(held.pivot, at, orders));
    };
    const end = (event: PointerEvent) => {
      const held = drag.current;
      if (!held || event.pointerId !== held.pointerId) return;
      drag.current = null;
      setDragging(false);
      if (event.type === 'pointercancel') return;
      const range = anchorRange(held.pivot, lineAt(event, held) ?? held.current, orders);
      setSelected(range);
      if (held.kind === 'comment') setOpened(range);
      skipClick();
    };
    document.addEventListener('pointermove', move);
    document.addEventListener('pointerup', end);
    document.addEventListener('pointercancel', end);
    return () => {
      document.removeEventListener('pointermove', move);
      document.removeEventListener('pointerup', end);
      document.removeEventListener('pointercancel', end);
    };
  }, [isDragging, setSelected, setOpened, orders, skipClick]);

  const press = (line: AppDiffLine, kind: LineDrag['kind'], event: ReactPointerEvent) => {
    event.preventDefault();
    // The control on a line of the selection drags the end of the selection.
    const held = kind === 'comment' && selected && inSpan(selected, line.anchor, orders) ? selected : null;
    const start = held ? startOf(held) : line.anchor;
    const current = held ? { path: held.path, side: held.side, line: held.line } : line.anchor;
    drag.current = { kind, pointerId: event.pointerId, pivot: start, current };
    pivot.current = start;
    setSelected(anchorRange(start, current, orders));
    setOpened(null);
    setDragging(true);
  };

  return { opened, setOpened, selected, setSelected, orders, pivot, isClickSkipped, isDragging, press };
}

/** Unified and split diffs share anchored comments, file controls and one scroller per file. */
export function DiffNodeView({ node, heading, actions, commands, review }: DiffNodeViewProps) {
  // A new thread or a resent node with the same patch does not parse the patch again.
  const shape = useMemo(() => diffShape(node.patch), [node.patch]);
  const { files: sourceFiles, words, digits, columns, total } = shape;
  const elsewhere = useMemo(() => strayThreads(shape, node.threads), [shape, node.threads]);

  const { opened, setOpened, selected, setSelected, orders, pivot, isClickSkipped, isDragging, press } = useDiffSelection(node.id, sourceFiles);
  const [folded, setFolded] = useReviewState<ReadonlySet<string>>(`${node.id}:folded`, () => new Set());
  const [split, setSplit] = useReviewPref(`${node.id}:split`, false);
  const isReview = !!review;
  const [wrap, setWrap] = useReviewPref(`${node.id}:wrap`, isReview);
  const [tree, setTree] = useReviewPref(`${node.id}:tree`, false);
  const [pickedFile, setPickedFile] = useReviewState<string | null>(`${node.id}:pickedFile`, null);
  const [treeFolded, setTreeFolded] = useReviewState<ReadonlySet<string>>(`${node.id}:treeFolded`, () => new Set());
  const [hideTests, setHideTests] = useReviewPref(`${node.id}:hideTests`, false);
  const [hideWhitespace, setHideWhitespace] = useReviewPref(`${node.id}:hideWhitespace`, false);

  const files = useMemo(
    () => filterDiffFiles(sourceFiles, hideTests, hideWhitespace),
    [sourceFiles, hideTests, hideWhitespace],
  );
  const visibleTotal = useMemo(() => {
    if (!isReview || (!hideTests && !hideWhitespace)) return total;
    const sum = { additions: 0, deletions: 0 };
    for (const file of files) {
      const stat = fileStat(file);
      sum.additions += stat.additions;
      sum.deletions += stat.deletions;
    }
    return sum;
  }, [files, hideTests, hideWhitespace, isReview, total]);

  const refs = useRef(new Map<string, HTMLElement>());
  const container = useRef<HTMLDivElement>(null);

  const search = useDiffSearch(files, container, (line) => {
    if (line)
      setFolded((held) => {
        const next = new Set(held);
        next.delete(line.anchor.path);
        return next;
      });
  });

  const { searchAnchor, currentResult } = search;

  const byAnchor = useMemo(() => {
    const map = new Map<string, ViewThread[]>();
    for (const thread of node.threads) {
      if (!thread.anchor) continue;
      const key = anchorKey(thread.anchor);
      map.set(key, [...(map.get(key) ?? []), thread]);
    }
    return map;
  }, [node.threads]);

  const layout = useChunkLayout(files, split, wrap, container);
  const pinnedAnchors = [opened, selected, currentResult?.line.anchor].filter((anchor) => anchor != null);
  const pinned = new Set(pinnedAnchors.map(anchorKey));

  const toggle = (path: string) =>
    setFolded((held) => {
      const next = new Set(held);
      if (next.has(path)) next.delete(path);
      else next.add(path);
      return next;
    });

  const previews = useMemo(() => {
    const byPath = new Map<string, LiveDiffPreview['node'][]>();
    for (const { path, node: preview } of node.previews ?? []) {
      const held = byPath.get(path);
      if (held) held.push(preview);
      else byPath.set(path, [preview]);
    }
    return byPath;
  }, [node.previews]);
  const canFold = (file: AppDiffFile) => file.hunks.length > 0 || previews.has(file.path);
  const foldable = files.filter(canFold);
  const allFolded = foldable.length > 0 && foldable.every((file) => folded.has(file.path));
  const display: DiffDisplayProps = {
    split, wrap, tree, allFolded, hideTests, hideWhitespace, total: visibleTotal,
    onTests: () => setHideTests(!hideTests),
    onWhitespace: () => setHideWhitespace(!hideWhitespace),
    onSplit: setSplit,
    onWrap: () => setWrap(!wrap),
    onTree: () => setTree(!tree),
    onFold: () => setFolded(allFolded ? new Set() : new Set(foldable.map((file) => file.path))),
  };

  return (
    <div
      ref={container}
      role="region"
      aria-label="File differences"
      tabIndex={0}
      className="app-diff min-w-0 space-y-(--layout-md) app-focus-ring"
      data-wrap={wrap}
      data-split={split}
      data-dragging={isDragging || undefined}
      onCopy={layout.store.copySelection}
      onKeyDown={(event) => {
        if (event.nativeEvent.isComposing || event.keyCode === 229 || event.altKey) return;
        if (event.key.toLowerCase() === 'f' && !event.shiftKey && (event.metaKey || event.ctrlKey)) {
          event.preventDefault();
          event.stopPropagation();
          search.show();
        } else if (search.findOpen && event.key.toLowerCase() === 'g' && (event.metaKey || event.ctrlKey)) {
          event.preventDefault();
          event.stopPropagation();
          search.moveMatch(event.shiftKey ? -1 : 1);
        } else if (search.findOpen && event.key === 'Escape') {
          event.preventDefault();
          event.stopPropagation();
          search.closeFind();
        }
      }}
    >
      <DiffSearch search={search} />
      {review ? <ReviewControls {...display} {...review} /> : <DiffToolbar
        {...display}
        onFind={search.show}
        count={files.length}
        base={node.old_revision}
        heading={heading}
        nodes={node.children ?? []}
        commands={commands}
      />}
      <div className={`min-w-0 ${tree ? 'diff-with-tree' : ''}`}>
        {tree && (
          <nav className="diff-file-tree" aria-label="Changed files">
            <div className="diff-tree-header">
              Files <span>{files.length}</span>
            </div>
            {fileTree(files, treeFolded).map((row) =>
              row.kind === 'folder' ? (
                <Button
                  type="button"
                  aria-label={`Folder ${row.key}`}
                  aria-expanded={!treeFolded.has(row.key)}
                  onClick={() =>
                    setTreeFolded((held) => {
                      const next = new Set(held);
                      if (next.has(row.key)) next.delete(row.key);
                      else next.add(row.key);
                      return next;
                    })
                  }
                  key={row.key}
                  variant="plain"
                  nativeClick
                  // The tree stylesheet gives folder rows their mark.
                  className="diff-tree-folder app-focus-ring"
                  style={{ paddingLeft: `calc(var(--layout-sm) + min(var(--layout-depth-limit), ${row.depth} * var(--layout-indent)))` }}
                >
                  <ChevronIcon open={!treeFolded.has(row.key)} className="size-(--vis-icon-mark)" />
                  {row.name}
                </Button>
              ) : (
                <Button
                  key={row.key}
                  type="button"
                  aria-label={`Open ${row.file.path}`}
                  aria-current={pickedFile === row.file.path ? true : undefined}
                  variant="plain"
                  nativeClick
                  // The tree stylesheet marks the current file.
                  className={cn('diff-tree-file app-focus-ring', `diff-tree-${fileChange(row.file)}`)}
                  style={{ paddingLeft: `calc(var(--layout-sm) + min(var(--layout-depth-limit), ${row.depth} * var(--layout-indent)))` }}
                  onClick={() => {
                    setPickedFile(row.file.path);
                    setFolded((held) => {
                      const next = new Set(held);
                      next.delete(row.file.path);
                      return next;
                    });
                    refs.current.get(row.file.path)?.scrollIntoView({ block: 'nearest' });
                  }}
                >
                  <ReviewFileIcon path={row.file.path} className="size-(--vis-icon-row)" />
                  <span className="min-w-0 flex-1 truncate" title={row.file.path}>
                    {row.name}
                  </span>
                  <span className="diff-tree-status">{CHANGE_MARK[fileChange(row.file)].letter}</span>
                </Button>
              ),
            )}
          </nav>
        )}
        <div className="diff-files min-w-0">
          {!files.length && <p className="diff-no-changes">No net changes in this selection.</p>}
          {files.map((file) => (
            <section
              key={file.path}
              ref={(el) => {
                if (el) refs.current.set(file.path, el);
                else refs.current.delete(file.path);
              }}
              className="diff-file min-w-0"
              style={
                {
                  '--diff-number-width': `${numberWidth(digits.get(file.path) ?? 1)}px`,
                  '--diff-code-columns': columns.get(file.path) ?? 0,
                  // The height that an unpainted file stands in for until it is painted once.
                  '--diff-file-height': `${folded.has(file.path) ? DIFF_FILE_HEADER_HEIGHT : estimatedFileHeight(file)}px`,
                } as CSSProperties
              }
              aria-label={file.path}
            >
              <FileHeader file={file} review={isReview} canFold={canFold(file)} isOpen={!folded.has(file.path)} onToggle={() => toggle(file.path)} />
              <CollapsibleContent open={!folded.has(file.path)}>{() => (<>
              {previews.get(file.path)?.map((preview, at) => (
                <div key={`${preview.id}:${at}`} className="p-(--layout-sm)">
                  {preview.type === 'image' ? <ImageNodeView node={preview} /> : <MediaNodeView node={preview} />}
                </div>
              ))}
              {file.hunks.length > 0 && (
                <NearChunk
                  layout={layout}
                  chunk={fileChunkKey(file.path)}
                  isPinned={pinnedAnchors.some((anchor) => anchor.path === file.path)}
                  estimate={(columns) => estimatedFileHeight(file, columns) - DIFF_FILE_HEADER_HEIGHT}
                >
                <div className="diff-file-scroll" data-diff-scroll>
                  {file.hunks.map((hunk, at) => (
                    <HunkView
                      key={`${hunk.header}:${at}`}
                      hunk={hunk}
                      layout={layout}
                      pinned={pinned}
                      file={file}
                      at={at}
                      digits={digits.get(file.path) ?? 1}
                      words={words}
                      split={split}
                      nodeId={node.id}
                      byAnchor={byAnchor}
                      opened={opened}
                      actions={actions}
                      onActivate={(line, isExtended) => {
                        if (isClickSkipped.current) return;
                        const from = pivot.current ?? (selected && startOf(selected));
                        if (isExtended && from) {
                          setSelected(anchorRange(from, line.anchor, orders));
                        } else {
                          pivot.current = line.anchor;
                          setSelected(line.anchor);
                        }
                        setOpened(null);
                      }}
                      onPress={press}
                      orders={orders}
                      selected={selected}
                      searchAnchor={searchAnchor}
                      searchMatch={currentResult}
                      onComment={(line) => {
                        if (isClickSkipped.current) return;
                        // The control on a line of the selection comments on all its lines.
                        const anchor = selected && inSpan(selected, line.anchor, orders) ? selected : line.anchor;
                        if (anchor === line.anchor) pivot.current = line.anchor;
                        setSelected(anchor);
                        setOpened(anchor);
                      }}
                      onClose={() => {
                        // A closed editor ends the comment, so its lines are no longer selected.
                        setOpened(null);
                        setSelected(null);
                        pivot.current = null;
                      }}
                    />
                  ))}
                  {fileChange(file) === 'modified' && (
                    <ContextBand
                      reach="down"
                      label="More unchanged context may be available"
                      title="Source context is not included in this patch"
                    />
                  )}
                </div>
                </NearChunk>
              )}
              </>)}</CollapsibleContent>
            </section>
          ))}
        </div>
      </div>
      {elsewhere.length > 0 && (
        <div className="space-y-(--layout-sm)">
          {elsewhere.map((thread) => (
            <ThreadBlock key={thread.id} thread={thread} nodeId={node.id} actions={actions} />
          ))}
        </div>
      )}
    </div>
  );
}


/** What the toolbar of a diff needs from its view: the click and the key of each button. */
export interface DiffCommandActions {
  onActivate?: (id: string) => Promise<void> | void;
  keys?: ReadonlyMap<string, ViewShortcut>;
  isSettled: boolean;
  renderToggle?: (node: LiveInputNode) => ReactNode;
}

function menuItems(nodes: readonly LiveNode[], keys?: ReadonlyMap<string, ViewShortcut>): DropdownMenuEntry[] {
  return nodes.flatMap<DropdownMenuEntry>((node) => {
    if (node.type === 'divider') return [{ id: node.id, label: '', hint: node.hint, isSeparator: true }];
    if (node.type !== 'menu' && node.type !== 'button') return [];
    const Icon = node.icon && COMMAND_ICONS[node.icon];
    const item = { id: node.id, label: node.label, hint: node.hint, icon: Icon && <Icon className="size-(--vis-icon-row) shrink-0" /> };
    if (node.type === 'menu') return [{ ...item, children: menuItems(node.children, keys) }];
    const shortcut = keys?.get(node.id);
    return [{ ...item, disabled: node.is_disabled, checked: node.is_selected, variant: node.variant === 'destructive' ? 'destructive' : undefined, shortcut: shortcut && ariaShortcut(shortcut.key) }];
  });
}

export function AppCommandMenu({ node, isSettled, onActivate, keys }: DiffCommandActions & { node: LiveNodeOf<'menu'> }) {
  const [pending, setPending] = useState(false);
  const Icon = node.icon && COMMAND_ICONS[node.icon];
  return (
    <DropdownMenu
      nodeId={node.id}
      hint={node.hint}
      label={node.label}
      icon={Icon && <Icon className="size-(--vis-icon-action)" />}
      items={menuItems(node.children, keys)}
      disabled={isSettled || pending || !onActivate}
      onSelect={async (id) => {
        if (!onActivate || pending) return;
        setPending(true);
        await (async () => {
          await onActivate(id);
        })().finally(() => {
          setPending(false);
        });
      }}
    />
  );
}

function commandTooltip(node: LiveNodeOf<'button'>, shortcut?: ViewShortcut) {
  return node.hint ?? (shortcut ? `${node.label} (${shortcut.key})` : node.label);
}

function DiffCommand({ node, commands }: { node: LiveNode; commands?: DiffCommandActions }) {
  const [pending, setPending] = useState(false);
  if (node.type === 'toggle') return <span data-view-control title={node.hint} className="min-w-0">{commands?.renderToggle?.(node)}</span>;
  if (node.type === 'menu') return <span data-view-control className="min-w-0"><AppCommandMenu node={node} isSettled={commands?.isSettled ?? true} keys={commands?.keys} onActivate={commands?.onActivate} /></span>;
  if (node.type !== 'button') return null;
  const Icon = node.icon && COMMAND_ICONS[node.icon];
  const shortcut = commands?.keys?.get(node.id);
  return (
    <Button
      type="button"
      nativeClick
      // A command with a label can shrink and truncate in the diff toolbar.
      {...(Icon ? { variant: 'ghost', size: 'icon' } : { variant: 'plain', className: 'diff-command app-focus-ring' })}
      data-node-id={node.id}
      data-variant={node.variant}
      aria-label={Icon ? node.label : undefined}
      aria-pressed={node.is_selected}
      title={commandTooltip(node, shortcut)}
      aria-keyshortcuts={shortcut ? ariaShortcut(shortcut.key) : undefined}
      aria-busy={pending}
      disabled={commands?.isSettled || !commands?.onActivate || pending || node.is_disabled}
      onClick={async () => {
        const onActivate = commands?.onActivate;
        if (!onActivate || pending) return;
        setPending(true);
        await (async () => {
          await onActivate(node.id);
        })().finally(() => {
          setPending(false);
        });
      }}
    >
      {Icon === RefreshIcon ? <RefreshIcon isBusy={pending} className="size-(--vis-icon-action)" /> : Icon ? (
        <Icon className="size-(--vis-icon-action)" />
      ) : <span className="min-w-0 truncate">{node.label}</span>}
    </Button>
  );
}

interface DiffDisplayProps {
  split: boolean;
  wrap: boolean;
  tree: boolean;
  allFolded: boolean;
  total: { additions: number; deletions: number };
  onSplit: (split: boolean) => void;
  onWrap: () => void;
  onTree: () => void;
  onFold: () => void;
  hideTests: boolean;
  hideWhitespace: boolean;
  onTests: () => void;
  onWhitespace: () => void;
}

interface DiffToolbarProps extends DiffDisplayProps {
  /** The app's own commands (`view.json` `diff` `children`). */
  nodes: readonly LiveNode[];
  commands?: DiffCommandActions;
  onFind: () => void;
  count: number;
  /** The revision that the diff compares against, if the producer names it. */
  base?: string;
  heading?: ReactNode;
}

/**
 * The header row of a diff, laid out as a review panel: its name, the app's
 * menus, the base it compares against and the line counts on the left; the app's
 * icon commands and the display toggles on the right; the app's icon menus last.
 */
function toolbarGroups(nodes: DiffToolbarProps['nodes']) {
  const icon = (node: LiveNode) => (node.type === 'menu' || node.type === 'button' ? node.icon : undefined);
  const menus = nodes.filter((node) => !icon(node));
  const iconActions = nodes.filter((node) => icon(node) && node.type === 'button');
  const iconMenus = nodes.filter((node) => icon(node) && node.type === 'menu');
  return { menus, iconActions, iconMenus };
}

function FoldAll({ allFolded, onFold }: Pick<DiffDisplayProps, 'allFolded' | 'onFold'>) {
  const label = allFolded ? 'Expand all' : 'Collapse all';
  return (
    <Button
      type="button"
      variant="ghost" size="icon"
      aria-label={label}
      title={label}
      onClick={onFold}
    >
      {allFolded ? <ExpandAllIcon className="size-(--vis-icon-action)" /> : <CollapseAllIcon className="size-(--vis-icon-action)" />}
    </Button>
  );
}

function ToolbarSummary({ stat, isInBand, heading, count, reviewCommands }: Pick<DiffToolbarProps, 'heading' | 'count'> & {
  stat: ReactNode;
  isInBand: boolean;
  reviewCommands: ReactNode;
}) {
  return (
    <span className="diff-toolbar-summary">
      {heading}
      {isInBand ? null : reviewCommands || (
        <span className="shrink-0">
          {count} {count === 1 ? 'file' : 'files'}
        </span>
      )}
      {stat}
    </span>
  );
}

/** Keep the session controls outside the scrolling files, beside the Git scope. */
function ReviewControls({
  total, allFolded, onFold, split, onSplit, wrap, onWrap, full, onFull, shortcut,
  tree, onTree, hideWhitespace, onWhitespace, hideTests, onTests,
}: DiffDisplayProps & ReviewContextControl) {
  const band = useContext(BandSlotContext);
  if (!band) return null;
  const options: (DropdownMenuEntry & { select?: () => void })[] = [
    { id: 'unified', label: 'Unified', icon: <UnifiedDiffIcon className={iconSize.row} />, indicator: 'radio', checked: !split, select: () => onSplit(false) },
    { id: 'split', label: 'Split', icon: <SideBySideIcon className={iconSize.row} />, indicator: 'radio', checked: split, select: () => onSplit(true) },
    { id: 'layout', label: '', isSeparator: true },
    { id: 'wrap', label: 'Wrap lines', icon: <WrapIcon className={iconSize.row} />, indicator: 'checkbox', checked: wrap, select: onWrap },
    { id: 'full', label: 'Full context', icon: <ExpandAllIcon className={iconSize.row} />, indicator: 'checkbox', checked: full, shortcut, select: onFull },
    { id: 'tree', label: 'File tree', icon: <FileTreeIcon className={iconSize.row} />, indicator: 'checkbox', checked: tree, select: onTree },
    { id: 'filters', label: '', isSeparator: true },
    { id: 'whitespace', label: 'Ignore whitespace', icon: <WhitespaceIcon className={iconSize.row} />, indicator: 'checkbox', checked: hideWhitespace, select: onWhitespace },
    { id: 'tests', label: 'Hide tests', icon: <TestFilesIcon className={iconSize.row} />, indicator: 'checkbox', checked: hideTests, select: onTests },
  ];
  return createPortal(<>
    {(total.additions > 0 || total.deletions > 0) && <>
      <DiffStat {...total} review />
      <span aria-hidden className="h-(--vis-icon-row) w-px shrink-0 bg-edge" />
    </>}
    <div className="flex shrink-0 items-center icon-row">
      <FoldAll {...{ allFolded, onFold }} />
      <DropdownMenu align="end" label="View options" icon={<ViewOptionsIcon className={iconSize.action} />}
        items={options} onSelect={(id) => options.find((item) => item.id === id)?.select?.()} />
    </div>
  </>, band);
}

function DiffToolbar({
  nodes,
  commands,
  onFind,
  split,
  wrap,
  tree,
  allFolded,
  count,
  total,
  base,
  heading,
  onSplit,
  onWrap,
  onTree,
  onFold,
  hideTests,
  hideWhitespace,
  onTests,
  onWhitespace,
}: DiffToolbarProps) {
  const { menus, iconActions, iconMenus } = toolbarGroups(nodes);
  // The file headers stick below the toolbar, so the diff knows its height.
  const bar = useRef<HTMLDivElement>(null);
  useEffect(() => {
    const node = bar.current;
    // The scroller takes it too: its scrollbar starts below the toolbar.
    const diff = node?.closest<HTMLElement>('[data-app-surface]') ?? node?.parentElement;
    if (!node || !diff || typeof ResizeObserver === 'undefined') return;
    const watch = new ResizeObserver(() =>
      diff.style.setProperty('--diff-toolbar-height', `${node.offsetHeight}px`),
    );
    watch.observe(node);
    return () => watch.disconnect();
  }, []);
  // In an app frame the menus stand at the right end of its header, so the
  // toolbar keeps one row of controls (user report: the menus took a row of their own).
  const band = useContext(BandSlotContext);
  const actionsSlot = useContext(BandActionsContext);
  const isInBand = band !== null && menus.length > 0;
  const reviewCommands = menus.length > 0 && (
    <span className="diff-commands" data-diff-band={isInBand || undefined} role="group" aria-label="Review commands">
      {menus.map((node) => (
        <DiffCommand key={node.id} node={node} commands={commands} />
      ))}
      {base && (
        <span className="diff-base min-w-0 truncate" title={`Compared with ${base}`}>
          vs {base}
        </span>
      )}
    </span>
  );
  const stat = (total.additions > 0 || total.deletions > 0) && <DiffStat {...total} />;
  const hasSummary = !isInBand || heading != null;
  return (
    <div ref={bar} className="diff-toolbar" role="toolbar" aria-label="Diff display">
      {isInBand && createPortal(reviewCommands, band)}
      {hasSummary && <ToolbarSummary {...{ stat, isInBand, heading, count, reviewCommands }} />}
      <div className="diff-toolbar-controls icon-row">
        <Button variant="plain" nativeClick
          type="button"
          className="sr-only"
          data-diff-find
          tabIndex={-1}
          aria-label="Find in diff"
          aria-keyshortcuts="Meta+f Control+f"
          onClick={onFind}
        />
        {actionsSlot ? createPortal(
          <div className="flex items-center icon-row text-dialog-hint">
            {[...iconActions, ...iconMenus].map((node) => <DiffCommand key={node.id} node={node} commands={commands} />)}
          </div>, actionsSlot,
        ) : iconActions.map((node) => (
          <DiffCommand key={node.id} node={node} commands={commands} />
        ))}
        <FoldAll {...{ allFolded, onFold }} />
        <ToggleGroup type="single" variant="plain" className="diff-layout shrink-0 icon-row" aria-label="Diff layout"
          value={split ? 'split' : 'unified'} onValueChange={(value) => onSplit(value === 'split')}>
          <ToggleGroupItem value="unified" asChild>
            <Button variant="ghost" size="icon" aria-label="Unified" title="Stacked">
              <UnifiedDiffIcon className="size-(--vis-icon-action)" />
            </Button>
          </ToggleGroupItem>
          <ToggleGroupItem value="split" asChild>
            <Button variant="ghost" size="icon" aria-label="Split" title="Split">
              <SideBySideIcon className="size-(--vis-icon-action)" />
            </Button>
          </ToggleGroupItem>
        </ToggleGroup>
        <Button
          type="button"
          variant="ghost" size="icon"
          aria-label="Wrap"
          title="Wrap lines"
          aria-pressed={wrap}
          onClick={onWrap}
        >
          <WrapIcon className="size-(--vis-icon-action)" />
        </Button>
        <Button
          type="button"
          variant="ghost" size="icon"
          aria-label="Hide whitespace changes"
          title={hideWhitespace ? 'Show whitespace changes' : 'Hide whitespace changes'}
          aria-pressed={hideWhitespace}
          onClick={onWhitespace}
        >
          <WhitespaceIcon className="size-(--vis-icon-action)" />
        </Button>
        <Button
          type="button"
          variant="ghost" size="icon"
          aria-label="Hide test files"
          title={hideTests ? 'Show test files' : 'Hide test files'}
          aria-pressed={hideTests}
          onClick={onTests}
        >
          <TestFilesIcon className="size-(--vis-icon-action)" />
        </Button>
        <Button
          type="button"
          variant="ghost" size="icon"
          aria-label="Files"
          title="File tree"
          aria-pressed={tree}
          onClick={onTree}
        >
          <FileTreeIcon className="size-(--vis-icon-action)" />
        </Button>
        {!actionsSlot && iconMenus.map((node) => (
          <DiffCommand key={node.id} node={node} commands={commands} />
        ))}
        {!hasSummary && stat}
      </div>
    </div>
  );
}
