import { archiveRefusal, STILL_WORKING } from './archive-refusal';
import {
  memo,
  useCallback,
  useEffect,
  useMemo,
  useRef,
  useState,
  type DragEvent,
  type MouseEvent,
  type ReactNode,
} from 'react';

import { Alert } from '@/components/ui/alert';
import { CollapsibleContent } from '@/components/ui/collapsible';
import { Button } from '@/components/ui/button';
import { Checkbox } from '@/components/ui/checkbox';
import { ItemConfirm } from '@/components/ui/item';
import { LIST_EDGE } from '@/components/ui/text';
import { SessionHealth } from './SessionHealth';
import {
  EditableNameField,
  HeaderActions,
  HeaderTitle,
  LIST_EDGE_END,
  RowDisclosure,
  SectionHeader,
  sessionStatusTone,
} from './SessionNavigator';
import { SwipeActions, type SwipeAction } from './SwipeActions';
import {
  ArchiveIcon,
  CopyIcon,
  DownloadIcon,
  FolderPlusIcon,
  ForkIcon,
  LoadingIcon,
  PencilIcon,
  ProjectsIcon,
  PinIcon,
  TrashIcon,
} from './icons';
import { GatewayClient } from '../lib/gateway';
import type { GatewayConn, Session, SessionGroup, SessionUsage } from '../lib/types';
import { draftMessageHasUnsent, sessionTitle, type DraftMessage } from '../lib/draft-messages';
import { unreadAfterVisit } from '../lib/unread';
import { isFavorite } from '../lib/favorites';
import { groupSwatch } from '../lib/group-colors';
import {
  sessionInputCount,
  sessionIsArchived,
  sessionIsLive,
  sessionNeedsInput,
  sessionWasStopped,
  compactAge,
} from '../lib/fleet';
import { hasHardwarePointer } from '../lib/pointer';
import { SESSION_DRAG_MIME, useSessionLift } from '../lib/session-drag';
import { copiedSessionId } from '../lib/session-id';
import { cn } from '@/lib/utils';

const transcriptRows = new Map<Element, (near: boolean) => void>();
let transcriptObserver: IntersectionObserver | null = null;

/** Share one observer across rows. Collapsed groups register no rows. */
function observeTranscriptRow(element: Element, changed: (near: boolean) => void): () => void {
  if (typeof IntersectionObserver === 'undefined') return () => {};
  transcriptObserver ??= new IntersectionObserver((entries) => {
    for (const entry of entries) transcriptRows.get(entry.target)?.(entry.isIntersecting);
  }, { rootMargin: '120px 0px' });
  transcriptRows.set(element, changed);
  transcriptObserver.observe(element);
  return () => {
    transcriptRows.delete(element);
    transcriptObserver?.unobserve(element);
    if (transcriptRows.size === 0) {
      transcriptObserver?.disconnect();
      transcriptObserver = null;
    }
  };
}

// Same frames as the session transcript's spinner and the TUI's
// `paint-content-loading!` — one vocabulary for "working" across the product.
// Two placeholder projects with ragged title widths: an even grid reads as a
// rendered table, a ragged one reads as text that has not arrived yet.
const SKELETON_GROUPS = [
  ['w-3/5', 'w-2/5', 'w-1/2'],
  ['w-1/2', 'w-2/3'],
];

// How long a mouse pointer rests on a row before its transcript is read ahead of
// the click. Shorter also reads the rows a pointer merely crosses; longer gives
// back the head start a deliberate click leaves between arriving and pressing.
const INTENT_DWELL_MS = 80;

export type SessionRowAction = {
  mode: 'delete';
  session: Session;
  conn: GatewayConn;
  /** Every session one confirm deletes when a selection is held; absent for one row. */
  ids?: string[];
  /** The measured height of each row in `ids`, so one confirm stands for all of them. */
  heights?: Record<string, number>;
};

export type SessionRowCommands = {
  /**
   * Put the session away, or take it back — `away` says which — and answer the row the
   * gateway echoed. OPTIONAL: a row painted only because the GROUP holding it is archived
   * has nothing of its own to put away, so the band that paints it passes no verb.
   */
  archive?: (session: Session, conn: GatewayConn, away: boolean) => Promise<Session>;
  /** Open anchored group choices for this session in its project list, when available. */
  moveToGroup?: (session: Session, conn: GatewayConn, anchor: HTMLElement) => void;
  open: (conn: GatewayConn, sid: string, fresh?: boolean) => void | Promise<void>;
  /** Remember the answers visible on this row before opening its transcript. */
  read?: (conn: GatewayConn, session: Session) => void;
  /** Start reading this session's transcript: the reader is reaching for its row. */
  warm?: (conn: GatewayConn, session: Session) => void;
  /** Keep an unread answer ready while its row is near the viewport. */
  retain?: (conn: GatewayConn, session: Session) => () => void;
  rename: (session: Session, conn: GatewayConn, title: string) => Promise<void>;
  /** Copy the entire conversation and open the fork; absent in standalone rows. */
  fork?: (session: Session, conn: GatewayConn) => Promise<void>;
  /** Show the export formats of this session under `anchor`; absent in standalone rows. */
  exportSession?: (session: Session, conn: GatewayConn, anchor: HTMLElement) => void;
  /** Ask to delete the session, or the whole selection `ids` with its measured row `heights`. */
  requestDelete: (
    session: Session,
    conn: GatewayConn,
    ids?: string[],
    heights?: Record<string, number>,
  ) => void;
  toggleStar: (session: Session, conn: GatewayConn) => void;
  /**
   * Take the session straight out of its group, with nothing to choose. OPTIONAL, and
   * offered INSTEAD of `moveToGroup`: the only group its project has is the one it is
   * already in, so there is nowhere left to move it.
   */
  ungroup?: (session: Session, conn: GatewayConn) => void;
};

/** One stable contract shared by every feature that renders session rows. */
export type SessionListActions = {
  commands: SessionRowCommands;
  deletion: {
    target: Extract<SessionRowAction, { mode: 'delete' }> | null;
    isBusy: boolean;
    error: string | null;
    confirm: () => void;
    cancel: () => void;
  };
};

export type SessionRowDeletion =
  | (Omit<SessionListActions['deletion'], 'target'> & {
      /** Sessions the confirm deletes; more than one asks for the whole selection. */
      count?: number;
      /** The summed height of every row the confirm deletes, in px. */
      height?: number;
    })
  | null;

/**
 * The row's slab keeps one geometry while its title changes from ink to a field.
 *
 * `data-row-surface` names it as the row's pressable half, so `SwipeActions` paints
 * the press across the whole row — chevron and menu cell included — instead of
 * stopping at this button's edge.
 *
 * The press is the row's own state, marked with `data-pressed` on pointer down and
 * cleared on release, rather than the browser's `:active`: every cell of the row is
 * painted from it, and a test can hold one press open and read what each cell wears.
 *
 * The paper arrives and leaves at once, with no transition on it. The row's other
 * cells take it instantly, so a button that eased its own background over 150ms was
 * still lit after they had let go, and the light appeared to wipe across the row.
 *
 * A mouse pointer resting on the row, or any press, calls `onIntent` before the
 * click lands, so the transcript read starts while the reader is still reaching
 * instead of after the screen mounts behind its own burst of requests.
 */
function SessionRowSurface({
  inProject,
  isEditing,
  isCurrent,
  isPreviewed = false,
  isSelected,
  sessionId,
  onOpen,
  onIntent,
  onSelectionClick,
  children,
}: {
  inProject: boolean;
  isEditing: boolean;
  /** This session is the one standing open in the pane beside the list. */
  isCurrent: boolean;
  /** A search shows this session's matching messages in the pane beside the list. */
  isPreviewed?: boolean;
  isSelected: boolean;
  sessionId: string;
  onOpen: () => void;
  /** The reader is reaching for this row: a mouse pointer rests on it, or it is pressed. */
  onIntent?: () => void;
  onSelectionClick?: (event: MouseEvent<HTMLButtonElement>) => boolean;
  children: ReactNode;
}) {
  // The project inset (8px) and row padding (20px) align titles with the folder name.
  const layout = cn(
    'flex session-row-height min-w-0 flex-1 items-center py-(--layout-xs) text-left mouse:py-0',
    inProject
      ? 'pl-layout-rail-wide pr-(--layout-xs) mouse:pr-(--layout-sm) mouse:group-hover/session:pr-(--layout-xs) mouse:group-focus-within/session:pr-(--layout-xs)'
      : 'pl-layout-rail-regular pr-(--layout-wide) mouse:pr-(--layout-lg)',
  );
  const [isPressed, setIsPressed] = useState(false);
  useEffect(() => {
    if (!isPressed) return;
    // A drag swallows the pointer, so `dragend` is the release that arrives instead.
    const release = () => setIsPressed(false);
    window.addEventListener('pointerup', release);
    window.addEventListener('pointercancel', release);
    window.addEventListener('dragend', release);
    return () => {
      window.removeEventListener('pointerup', release);
      window.removeEventListener('pointercancel', release);
      window.removeEventListener('dragend', release);
    };
  }, [isPressed]);
  const intentTimer = useRef<number | undefined>(undefined);
  useEffect(() => () => window.clearTimeout(intentTimer.current), []);
  if (isEditing) {
    return (
      <div className={layout} data-session-id={sessionId}>
        {children}
      </div>
    );
  }
  return (
    <Button
      variant="plain"
      nativeClick
      // Keep the press fill during a drag until the pointer releases.
      type="button"
      aria-current={isCurrent ? 'page' : isPreviewed ? 'true' : undefined}
      aria-pressed={onSelectionClick ? isSelected : undefined}
      className={cn('data-pressed:bg-hover active:bg-hover focus-visible:bg-hover focus-visible:outline-none', layout)}
      data-session-id={sessionId}
      data-row-surface=""
      data-pressed={isPressed ? '' : undefined}
      onPointerEnter={(event) => {
        if (event.pointerType !== 'mouse' || !onIntent) return;
        window.clearTimeout(intentTimer.current);
        intentTimer.current = window.setTimeout(onIntent, INTENT_DWELL_MS);
      }}
      onPointerLeave={() => window.clearTimeout(intentTimer.current)}
      onPointerDown={(event) => {
        if (event.button !== 0) return;
        setIsPressed(true);
        window.clearTimeout(intentTimer.current);
        onIntent?.();
      }}
      onClick={(event) => {
        if (!onSelectionClick?.(event)) onOpen();
      }}
    >
      {children}
    </Button>
  );
}

/**
 * Give WebKit an opaque picture instead of letting it photograph the list layer. For a
 * selection, copy every visible selected row from this project, not just the picked row
 * with a count: the first card stays under the pointer and the other cards follow it.
 */
function carryRows(row: HTMLElement, event: DragEvent<HTMLElement>, ids: readonly string[]): void {
  if (typeof event.dataTransfer.setDragImage !== 'function') return;
  const box = row.getBoundingClientRect();
  const scope = row.closest('[data-project-root][data-machine]') ?? document;
  const candidates = ids.length > 1
    ? Array.from(scope.querySelectorAll<HTMLElement>('[data-session-row]'))
    : [];
  const rows = [
    row,
    ...ids.filter((id) => id !== row.dataset.sessionRow)
      .map((id) => candidates.find((candidate) => candidate.dataset.sessionRow === id))
      .filter((candidate): candidate is HTMLElement => candidate !== undefined),
  ];
  const copies = rows.map((source) => {
    const copy = source.cloneNode(true) as HTMLElement;
    // These are pictures, not extra sessions for selectors or accessibility to find.
    copy.removeAttribute('data-session-row');
    copy.querySelectorAll('[data-session-id]').forEach((mark) => mark.removeAttribute('data-session-id'));
    // Each row needs its own opaque paper and container query outside the list.
    copy.className = `${copy.className} @container pointer-events-none overflow-hidden bg-panel ring-1 ring-edge ring-inset`;
    copy.style.width = `${box.width}px`;
    copy.style.height = `${source.getBoundingClientRect().height}px`;
    return copy;
  });
  const picture = copies.length === 1 ? copies[0] : document.createElement('div');
  if (copies.length > 1) {
    picture.className = '@container pointer-events-none bg-panel';
    picture.append(...copies);
  }
  picture.setAttribute('aria-hidden', 'true');
  if (ids.length > 1) {
    const badge = document.createElement('span');
    badge.className = 'absolute right-2 top-1 border border-field-edge bg-panel px-(--layout-sm) face-app type-navigation-caption emphasis-strong text-accent-ink';
    badge.textContent = `${ids.length} sessions`;
    picture.append(badge);
  }
  const height = rows.reduce((sum, source) => sum + source.getBoundingClientRect().height, 0);
  picture.style.position = 'fixed';
  // Keep as much of a tall selection in the viewport as possible for WebKit's snapshot.
  picture.style.top = `${rows.length > 1 ? Math.max(0, Math.min(box.top, window.innerHeight - height)) : box.top}px`;
  picture.style.left = `${box.left}px`;
  picture.style.width = `${box.width}px`;
  picture.style.height = `${height}px`;
  picture.style.zIndex = '9999';
  document.body.append(picture);
  event.dataTransfer.setDragImage(picture, event.clientX - box.left, event.clientY - box.top);
  // WebKit takes the picture as this event returns. Retire it before the next frame.
  window.setTimeout(() => picture.remove(), 0);
}

/**
 * A ROW OUT OF SIGHT SKIPS ITS LAYOUT AND PAINT. Each row's swipe track is a scroller,
 * and Chromium gave every one of them a compositor layer: with 124 rows it spent about
 * 95 ms (CPU slowed 4x) sorting those layers in each frame where the list's structure
 * changed, including the first frames back from a session. `content-visibility:auto`
 * leaves only the rows near the screen in that work.
 *
 * The list turns it on (`data-rows-settled` on its scroller) only where the engine keeps
 * rows drawn past the scroller's edges, and only after one full layout, so every row
 * first remembers its real height (`contain-intrinsic-height: auto`) and a
 * restored scroll position measures true offsets. The fixed heights, below the row's
 * one-pixel separator, are the touch and mouse rows, stacked or on one line in a wide
 * list; only a row never drawn uses them. A delete confirmation stays unskipped because
 * its border reaches one pixel above the row. Drag pictures copy the row into the page
 * body, outside the list, so they never skip.
 */
const OFFSCREEN_ROW_CLASS =
  '[contain-intrinsic-height:auto_50px] mouse:[contain-intrinsic-height:auto_46px] mouse:@3xl:[contain-intrinsic-height:auto_32px] in-data-rows-settled:[content-visibility:auto]';

function SessionStatusDot({ status }: { status: string }) {
  const pulse = status === 'LIVE' || status.startsWith('HITL');
  return (
    <span
      data-session-status-dot
      aria-hidden="true"
      className={cn(
        'size-1.5',
        status === 'IDLE' ? 'border border-current' : 'bg-current',
        pulse && 'animate-pulse motion-reduce:animate-none',
      )}
    />
  );
}

function SessionStatusMark({ status, inProject, renameBusy }: {
  status: string;
  inProject: boolean;
  renameBusy: boolean;
}) {
  if (inProject && status === 'IDLE') return null;
  const inputDescription =
    !renameBusy && status.startsWith('HITL') ? status.replace('HITL', 'Input needed') : undefined;
  return (
    <span
      data-session-status
      title={
        status === 'DIRTY'
          ? "Unsent message waiting in this session's composer"
          : inputDescription ?? status
      }
      className={`grid shrink-0 place-items-center ${inProject ? 'size-3.5' : 'size-1.5'} ${sessionStatusTone(status)}`}
    >
      {inProject && status === 'LIVE' ? (
        <LoadingIcon className="size-3.5 text-dialog-hint" />
      ) : (
        <SessionStatusDot status={status} />
      )}
      {status !== 'IDLE' && (
        <span className="sr-only" aria-hidden={inputDescription ? true : undefined}>{status}</span>
      )}
      {inputDescription && <span className="sr-only">{inputDescription}</span>}
    </span>
  );
}

// Project rows put status after the title. Other lists keep their fixed columns.
function SessionRowContent({
  inProject, status, isStarred, renameBusy, timestamp, children,
}: {
  inProject: boolean;
  status: string;
  isStarred: boolean;
  renameBusy: boolean;
  timestamp?: string;
  children: ReactNode;
}) {
  const statusMark = <SessionStatusMark status={status} inProject={inProject} renameBusy={renameBusy} />;
  return (
    <span className={inProject ? 'flex min-w-0 flex-1 items-center gap-(--layout-xs)' : 'grid min-w-0 flex-1 grid-cols-[minmax(0,1fr)_auto_auto] items-center gap-x-(--layout-fixed-27) gap-y-(--layout-hairline)'}>
      <span className={cn(
        'col-start-1 row-start-1 flex min-w-0 flex-1 items-center gap-(--layout-control)',
        inProject && 'mr-auto max-w-[var(--project-title-width)]',
      )}>
        {!inProject && statusMark}
        {children}
      </span>
      {(!inProject || isStarred || renameBusy) && (
        <span className="col-start-2 row-start-1 inline-flex shrink-0 items-center gap-(--layout-gap) justify-self-end">
          <span
            data-session-favorite-slot
            className="grid size-3.5 shrink-0 place-items-center"
            aria-hidden={!isStarred}
          >
            {isStarred && (
              <>
                <PinIcon filled className="size-3" />
                <span className="sr-only">Pinned</span>
              </>
            )}
          </span>
          {renameBusy && (
            <span role="status" className="face-app type-navigation-badge emphasis-strong spacing-group text-dialog-hint">
              Saving
            </span>
          )}
        </span>
      )}
      <span
        data-session-age
        className={cn('col-start-3 row-start-1 justify-self-end whitespace-nowrap face-app type-navigation-caption text-dialog-hint figures-table', inProject && 'mouse:hidden mouse:group-hover/session:block mouse:group-focus-within/session:block')}
        title={formatExact(timestamp)}
      >
        {rowAge(timestamp)}
      </span>
      {inProject && statusMark}
    </span>
  );
}

export const SessionRow = memo(function SessionRow({
  session,
  group,
  draft,
  conn,
  commands,
  deletion,
  isOpen = false,
  isPreviewed = false,
  seenAnswers,
  isSelected = false,
  onPick,
  onSelectionClick,
  dragIds,
  isDraggable,
  inProject = false,
  paper = 'panel',
}: {
  session: Session;
  /**
   * The GROUP this session is filed under — null while it is ungrouped, or while the
   * list has not read the groups yet. The row's mark and its name come from HERE: the
   * group owns both, so a rename or a recolour reaches every row wearing it at once.
   */
  group: SessionGroup | null;
  /** This device's unsent composer content for the session; EMPTY when there is none. */
  draft: DraftMessage;
  conn: GatewayConn;
  needle: string;
  commands: SessionRowCommands;
  deletion: SessionRowDeletion;
  /**
   * This session is the one the pane beside the list is showing. The row wears the
   * standing paper — never a second rail down the leading edge, which belongs to the
   * group's colour and would read as two marks on one filed row.
   */
  isOpen?: boolean;
  /**
   * A search shows this session's matching messages in the pane beside the list. The
   * row wears the same standing paper as an open row: it is the one that pane is about.
   */
  isPreviewed?: boolean;
  /** Answers this device has already visited while the list awaits a read mark. */
  seenAnswers?: number;
  /** Only project lists support Shift-click selection; other rows still open normally. */
  isSelected?: boolean;
  /** Section select mode replaces the row's actions with a checkbox. */
  onPick?: (id: string) => void;
  /** Takes the row's id, so one handler serves every row and memoized rows keep it. */
  onSelectionClick?: (id: string, event: MouseEvent<HTMLButtonElement>) => boolean;
  /** The current project's selected rows, in their displayed order. */
  dragIds?: readonly string[];
  /**
   * Let a reader DRAG this row onto something that takes it — a group's band. The row
   * carries its own session id; lists that have nowhere to drop it leave this off.
   */
  isDraggable?: boolean;
  /** Project sessions use their set's paper; other lists keep their panel paper. */
  inProject?: boolean;
  paper?: 'panel' | 'set-sessions';
}) {
  const timestamp = session.modified_at ?? session.created_at;
  // DIRTY: this device is holding composer content nobody has sent — words, a
  // picture, a file. When the session has no title of its own, that content names
  // the row, which otherwise reads "Untitled session" with nothing on screen to
  // say why it is worth opening. It is also the row's STATUS: the mark on the
  // right reads DIRTY where it would otherwise read IDLE, because a session
  // holding words you have not sent is not idle.
  // A message on its way keeps that name until the gateway titles the session.
  const hasUnsent = draftMessageHasUnsent(draft);
  const [renameDraft, setRenameDraft] = useState<string | null>(null);
  const [renameBusy, setRenameBusy] = useState(false);
  const { title, unread, isPutAway, status, hasRail } = sessionRowStatus({
    renameBusy, renameDraft, session, hasUnsent, draft, isOpen, seenAnswers, group,
  });
  // The right chevron is a real DISCLOSURE, not decoration: it opens this
  // session's usage rollup in place. It stays a sibling of the open-session
  // button, never nested inside it, so "tell me more" cannot navigate away.
  // The rollup fetches on mount and aborts on unmount: `Fold` mounts it at the open
  // and lets it go when the close motion ends.
  const [statsOpen, setStatsOpen] = useState(false);
  const toggleStats = useCallback(() => setStatsOpen((open) => !open), []);
  const {
    renameError, setRenameError, renameInputRef, skipRenameBlurRef, selectRenameOnFocusRef, beginRename,
    cancelRename, commitRename,
  } = useRowRename({
    setRenameDraft, session, renameDraft, setRenameBusy, commands, conn,
  });

  const {
    setForkError, setCopyError, forkBusy, forkError, forkSession, copyError, copySessionId,
  } = useSessionTransfer({ commands, session, conn });
  const isStarred = isFavorite(session);
  // A star moves the row into the gateway's starred band at the top of the list.
  const toggleFavorite = useCallback(
    () => commands.toggleStar(session, conn),
    [commands, session, conn],
  );
  // WHICH SIDE OF THE ARCHIVE THIS ROW IS ON, and the verb that moves it to the other one.
  // A session still working keeps its row and is told so here, with nothing sent: archiving
  // it would hide work a human is waiting on, and the gateway refuses it for that same
  // reason (409 `session-busy`), which the row reads back the same way.
  const { archiveError, setArchiveError, archiving, filing } = useRowArchive({ group, session, commands, isPutAway, conn });
  const rowRef = useRef<HTMLDivElement>(null);
  const retain = commands.retain;
  const hasUnread = unread > 0;
  useEffect(() => {
    const element = rowRef.current;
    if (!element || !retain || !hasUnread) return;
    let release: (() => void) | undefined;
    const stop = observeTranscriptRow(element, (near) => {
      if (near && !release) release = retain(conn, session);
      else if (!near) {
        release?.();
        release = undefined;
      }
    });
    return () => {
      stop();
      release?.();
    };
  }, [conn, hasUnread, retain, session]);
  const [standingHeight, setStandingHeight] = useState<number | undefined>(undefined);
  const requestDelete = useCallback(() => {
    setStandingHeight(rowRef.current?.clientHeight);
    commands.requestDelete(session, conn);
  }, [commands, session, conn]);

  // A phone raises no drag events either, so a finger that RESTS on the row picks it
  // up instead (`lib/session-drag`); the row stays behind, dimmed, while it is out.
  const isCarried = useSessionLift(session.id, rowRef, Boolean(isDraggable));
  const disclosure = (
    <RowDisclosure
      isOpen={statsOpen}
      label={`${statsOpen ? 'Hide' : 'Show'} details for ${title}`}
      onClick={toggleStats}
    />
  );

  const { actions } = useRowActions({
    onPick, isStarred, toggleFavorite, beginRename, commands, forkBusy, forkSession, session, conn,
    copySessionId, filing, archiving, requestDelete,
  });
  return (
    <div
      ref={rowRef}
      data-session-row={session.id}
      draggable={isDraggable}
      onDragStart={
        isDraggable
          ? (event) => {
              const ids = isSelected && dragIds?.length ? dragIds : [session.id];
              event.dataTransfer.setData('text/plain', session.id);
              if (ids.length > 1) event.dataTransfer.setData(SESSION_DRAG_MIME, JSON.stringify(ids));
              event.dataTransfer.effectAllowed = 'move';
              if (rowRef.current) carryRows(rowRef.current, event, ids);
            }
          : undefined
      }
      className={rowClass(inProject, isSelected, isOpen || isPreviewed, isCarried, Boolean(deletion))}
    >
      {/* Rename is direct manipulation: the row stays put and only its title becomes ink
          with a caret. Metadata, status, and disclosure do not blink out around it. */}
      {deletion ? (
        <DeleteRow {...{ deletion, title, standingHeight }} />
      ) : (
        <SwipeActions
          compactMenu
          paper={paper}
          label={title}
          isCurrent={isOpen || isPreviewed}
          isSelected={isSelected}
          actions={actions}
          trailing={
            <RowEnd {...{ onPick, disclosure, title, isSelected, session, inProject, statsOpen }} />
          }
        >
          {/* Hover changes the title ink; status marks retain their own meaning. */}
          <div className={`group flex items-stretch ${hasRail ? '[--row-rail:0.25rem]' : ''}`}>
            <GroupRail {...{ hasRail, group }} />
            <SessionRowSurface
              inProject={inProject}
              isEditing={renameDraft !== null && !renameBusy}
              isCurrent={isOpen}
              isPreviewed={isPreviewed}
              isSelected={isSelected}
              sessionId={session.id}
              onOpen={() => {
                commands.read?.(conn, session);
                void commands.open(conn, session.id);
              }}
              onIntent={
                isOpen || !commands.warm ? undefined : () => commands.warm?.(conn, session)
              }
              onSelectionClick={rowSelection(session.id, onPick, onSelectionClick)}
            >
              <SessionRowContent
                inProject={inProject}
                status={status}
                isStarred={isStarred}
                renameBusy={renameBusy}
                timestamp={timestamp}
              >
                <RowTitle {...{
                  renameDraft, renameBusy, renameInputRef, title, skipRenameBlurRef, commitRename,
                  selectRenameOnFocusRef, setRenameDraft, setRenameError, cancelRename, session,
                }} />
              </SessionRowContent>
            </SessionRowSurface>
          </div>
        </SwipeActions>
      )}
      <RowErrors {...{
        renameError, forkError, copyError, archiveError, deletion, setRenameError, setForkError,
        setCopyError, setArchiveError,
      }} />
      <CollapsibleContent open={statsOpen}>{() => <SessionStats session={session} conn={conn} />}</CollapsibleContent>
    </div>
  );
});

// The expanded half of a session row: everything the list cannot afford to
// carry for every session at once. It is fetched HERE only when the row opens,
// and aborted if the row closes first; the gateway memoizes decoded tool tallies.
function SessionStats({ session, conn }: { session: Session; conn: GatewayConn }) {
  const [result, setResult] = useState<{ conn: GatewayConn; id: string; usage?: SessionUsage | null }>();
  const current = result?.conn === conn && result.id === session.id ? result : null;

  useEffect(() => {
    const controller = new AbortController();
    new GatewayClient(conn)
      .sessionUsage(session.id, controller.signal)
      .then((next) => {
        if (controller.signal.aborted) return;
        setResult({ conn, id: session.id, usage: next });
      })
      .catch(() => {
        if (!controller.signal.aborted) setResult({ conn, id: session.id });
      });
    return () => controller.abort();
  }, [conn, session.id]);

  return <SessionStatsPanel session={session} usage={current?.usage ?? null}
    phase={!current ? 'loading' : current.usage === undefined ? 'error' : 'ready'} />;
}

/** The deterministic paint surface behind the row's on-demand usage read. */
export function SessionStatsPanel({
  session,
  usage,
  phase,
  wide = false,
}: {
  session: Pick<Session, 'model' | 'model_pref'>;
  usage: SessionUsage | null;
  phase: 'loading' | 'ready' | 'error';
  /** Fill the column it stands in, as the transcript export does, not the list's 2xl width. */
  wide?: boolean;
}) {
  return (
    <div
      className={`${wide ? 'w-full' : 'max-w-2xl'} border-t border-edge-strong bg-panel-2 py-(--layout-lg) face-app ${LIST_EDGE} ${LIST_EDGE_END}`}
    >
      {phase === 'loading' && (
        <p role="status" className="type-navigation-detail text-dialog-hint">
          Reading session metrics…
        </p>
      )}
      {phase === 'error' && (
        <p role="alert" className="type-navigation-detail text-warn">
          Session metrics unavailable. Close and reopen details to retry.
        </p>
      )}
      {phase === 'ready' && !usage && (
        <p className="type-navigation-detail text-dialog-hint">
          No measured calls yet. Metrics appear after the first model response.
        </p>
      )}
      {phase === 'ready' && usage && (
        <>
          <SessionHealth snapshot={usage.health} />
          <h3 className="border-t border-edge-strong pt-(--layout-lg) type-navigation-title emphasis-strong text-white">
            Session totals
          </h3>
          <dl className="mt-(--layout-md) grid grid-cols-4 gap-x-(--layout-md) gap-y-(--layout-md)">
            <Stat label="Input" value={compactCount(usage.input_tokens)} />
            <Stat label="Output" value={compactCount(usage.output_tokens)} />
            <Stat
              label={usage.subagents || usage.extensions ? 'Session cost' : 'Cost'}
              value={formatUsd(usage.cost_usd)}
            />
            <Stat label="Folds" value={compactCount(usage.fold_count)} />
            <Stat label="Turns" value={compactCount(usage.turn_count)} />
            <Stat label="Calls" value={compactCount(usage.iteration_count)} />
            <Stat label="Tools" value={compactCount(usage.tool_call_count)} />
            <Stat label="Failures" value={compactCount(usage.tool_failure_count)} />
          </dl>
          <UsageSources {...{ usage }} />
          <PromptCache usage={usage} />
          <dl className="mt-(--layout-control) flex flex-wrap items-baseline gap-x-(--layout-md) gap-y-(--layout-xs) border-t border-edge pt-(--layout-sm)">
            {/* `/usage` names the model the session actually RAN on, but only
                once a turn has finished stamping it — a live session's newest
                turn has none. The pin (list row) and the state's root model are
                the standing answers, so fall back to those instead of a dash. */}
            <Meta
              label="Model"
              value={usage.model || session.model_pref?.model || session.model || '—'}
              title={usage.provider || session.model_pref?.provider}
            />
            <Meta
              label="Active"
              value={formatDuration(usage.duration_ms)}
              title="Time spent inside turns"
            />
          </dl>
        </>
      )}
    </div>
  );
}

function PromptCache({ usage }: { usage: SessionUsage }) {
  const cacheReadShare = usage.cache_read_share_percent;
  const reuseCoverage = usage.reusable_prefix_coverage_percent;
  // The coverage number is only as good as the calls it was measured on, so the
  // card prints its sample beside it: a bold percentage over an undisclosed
  // denominator is the trick this pair exists to refuse.
  const reuseSamples = usage.prompt_cache_sample_count;
  const reuseIsEstimated = usage.reusable_prefix_estimated;

  return (
    <dl
      aria-label="Prompt cache"
      className="mt-(--layout-control) grid grid-cols-2 gap-(--layout-md) border-t border-edge pt-(--layout-sm)"
    >
      <CacheStat
        label="Cached input"
        value={typeof cacheReadShare === 'number' ? `${cacheReadShare}%` : '—'}
        explanation="Input read from cache"
      />
      <CacheStat
        label="Reuse coverage"
        value={
          typeof reuseCoverage === 'number'
            ? `${reuseIsEstimated ? '≈' : ''}${reuseCoverage}%`
            : '—'
        }
        explanation={
          typeof reuseSamples === 'number'
            ? `${reuseIsEstimated ? 'Estimated reuse' : 'Reused'} prior input · ${compactCount(reuseSamples)} of ${compactCount(usage.iteration_count)} calls`
            : `${reuseIsEstimated ? 'Estimated reuse' : 'Reused'} prior input`
        }
      />
    </dl>
  );
}

function Stat({ label, value }: { label: string; value: string }) {
  return (
    <div className="min-w-0">
      <dt className="type-navigation-detail text-dialog-hint">{label}</dt>
      <dd className="mt-(--layout-xs) type-navigation-copy emphasis-strong figures-table text-white">{value}</dd>
    </div>
  );
}

function CacheStat({
  label,
  value,
  explanation,
}: {
  label: string;
  value: string;
  explanation: string;
}) {
  return (
    <div className="min-w-0">
      <dt className="type-navigation-detail text-dialog-hint">{label}</dt>
      <dd className="mt-(--layout-xs) type-navigation-copy emphasis-strong figures-table text-white">{value}</dd>
      <dd className="mt-(--layout-xs) text-pretty type-navigation-detail text-dialog-hint">{explanation}</dd>
    </div>
  );
}

// The grid above answers "how much"; this row answers "of what, for how long".
// It reuses the grid's dim-key/strong-value grammar so the two facts read as
// labelled data instead of one faint unlabelled sentence.
function Meta({ label, value, title }: { label: string; value: string; title?: string }) {
  return (
    <div className="flex min-w-0 items-baseline gap-(--layout-compact)" title={title}>
      <dt className="shrink-0 type-navigation-detail text-dialog-hint">{label}</dt>
      <dd className="min-w-0 break-all type-navigation-detail emphasis-strong text-white">{value}</dd>
    </div>
  );
}

function compactCount(value?: number): string {
  const n = Number(value ?? 0);
  if (!Number.isFinite(n)) return '—';
  if (n < 1_000) return String(n);
  if (n < 1_000_000) return `${(n / 1_000).toFixed(n < 10_000 ? 1 : 0)}k`;
  if (n < 1_000_000_000) return `${(n / 1_000_000).toFixed(n < 10_000_000 ? 1 : 0)}M`;
  return `${(n / 1_000_000_000).toFixed(1)}B`;
}

// Sub-cent totals must not read as "$0.00" — a session that cost something is
// never free.
function formatUsd(value?: number): string {
  const n = Number(value ?? 0);
  if (!Number.isFinite(n) || n <= 0) return '$0';
  if (n < 0.01) return '<$0.01';
  if (n < 1_000) return `$${n.toFixed(2)}`;
  return `$${Math.round(n).toLocaleString()}`;
}

function formatDuration(value?: number): string {
  const ms = Number(value ?? 0);
  if (!Number.isFinite(ms) || ms <= 0) return '0s';
  const seconds = Math.round(ms / 1_000);
  if (seconds < 60) return `${seconds}s`;
  const minutes = seconds / 60;
  if (minutes < 60) return `${Math.round(minutes)}m`;
  const hours = minutes / 60;
  return hours < 24 ? `${hours.toFixed(1)}h` : `${(hours / 24).toFixed(1)}d`;
}

// The list has nothing to paint yet. Two rules keep this honest:
//
// 1. Colour: the previous skeleton was drawn in panel tints — and `--panel2`
//    EQUALS `--surface` in the shipped themes (light: both #faf3eb), so it
//    rendered as invisible boxes. Bars use `--color-muted`, a mid grey that
//    separates from every gateway surface, and the Braille spinner says it in
//    words — the same one the transcript and the TUI use.
// 2. GEOMETRY: a placeholder that is not the exact height of the thing it
//    stands for makes the whole list jump when data lands. The skeleton mirrors
//    the compact 36px mouse project header and the session rows' density steps.
//    Each bar is centred inside an INVISIBLE glyph of the real type step, so its
//    line box — not a bare decorative bar — determines the same vertical rhythm.
// 3. ONE OWNER PER SEAM. The filter owns the line above the list, each skeleton
//    header owns the line below itself, sibling rows own their internal lines,
//    and the rows wrapper closes the group. No top border or negative margin is
//    needed, so loading and loaded states cannot stack adjacent rules.
function SkeletonBar({
  type,
  width,
  baz,
  tone,
}: {
  type: string;
  width: string;
  baz: string;
  tone: string;
}) {
  return (
    <span className={`grid ${width}`}>
      <span className={`col-start-1 row-start-1 invisible face-app ${type}`}>&nbsp;</span>
      <span className={`col-start-1 row-start-1 self-center ${baz} ${tone}`} />
    </span>
  );
}

export function NavigatorSkeleton() {
  return (
    <div role="status" aria-live="polite" aria-label="Loading sessions">
      <div className="animate-pulse motion-reduce:animate-none" aria-hidden="true">
        {SKELETON_GROUPS.map((rows, group) => (
          <div key={group}>
            {/* The list's OWN header band, so a loading screen can never stand at a
                different height from the screen it turns into. */}
            <SectionHeader>
              {/* Two lines, because the header it stands in for is two: a name over
                  the path that qualifies it. A one-line skeleton grew by a line the
                  moment data landed, which is a layout jump on every cold open — so
                  the bars go through the same `name`/`qualifier` slots the real
                  header uses rather than a hand-stacked pair. */}
              <HeaderTitle
                name={<SkeletonBar type="type-navigation-title" width="w-28" baz="h-2.5" tone="bg-muted/40" />}
                qualifier={
                  <SkeletonBar type="type-navigation-badge" width="w-40" baz="h-1.5" tone="bg-muted/20" />
                }
              />
              <HeaderActions>
                <SkeletonBar type="type-navigation-badge" width="w-14" baz="h-1.5" tone="bg-muted/25" />
              </HeaderActions>
            </SectionHeader>
            {/* Mirrors `SessionRow` — the SAME grid, the same leading edge, the same
                trailing column — because a skeleton that stands anywhere else is a
                layout jump the user pays for on every cold open. It used to carry an
                `invisible` chevron and `px-(--layout-md)`, indenting its bars 32px in a list whose
                real rows started their titles at 8px. */}
            <div>
              {rows.map((width, row) => (
                <div
                  key={row}
                  className={`flex min-h-12 w-full items-center py-(--layout-compact) [&+&]:border-t [&+&]:border-edge mouse:min-h-8 mouse:py-(--layout-xs) ${LIST_EDGE}`}
                >
                  <span className="grid min-w-0 flex-1 grid-cols-[minmax(0,1fr)_auto_auto] items-center gap-x-(--layout-md) gap-y-(--layout-xs) mouse:@3xl:grid-cols-[minmax(0,1fr)_5.5rem_4.5rem_4.5rem_7.25rem_6rem] mouse:@3xl:gap-y-0">
                    <span className="col-start-1 row-start-1 mouse:@3xl:col-start-auto mouse:@3xl:row-start-auto">
                      <SkeletonBar type="type-navigation-caption" width={width} baz="h-2.5" tone="bg-muted/30" />
                    </span>
                    <span className="col-start-1 row-start-2 flex items-center gap-x-(--layout-gap) mouse:@3xl:contents">
                      <SkeletonBar type="type-navigation-badge" width="w-14" baz="h-1.5" tone="bg-muted/20" />
                      <SkeletonBar type="type-navigation-badge" width="w-10" baz="h-1.5" tone="bg-muted/20" />
                    </span>
                    {/* The flag column a real row keeps for `NEW`.
                        Nothing is loading in it, but the track has to exist or the
                        columns shift the moment the rows arrive. */}
                    <span className="col-start-2 row-start-1 mouse:@3xl:col-start-auto mouse:@3xl:row-start-auto" />
                    <span className="col-start-3 row-start-1 justify-self-end mouse:@3xl:col-start-auto mouse:@3xl:row-start-auto mouse:@3xl:justify-self-start">
                      <SkeletonBar type="type-navigation-badge" width="w-12" baz="h-1.5" tone="bg-muted/25" />
                    </span>
                    <span className="col-start-3 row-start-2 block justify-self-end mouse:@3xl:col-start-auto mouse:@3xl:row-start-auto mouse:@3xl:justify-self-start">
                      <SkeletonBar type="type-navigation-badge" width="w-12" baz="h-1.5" tone="bg-muted/20" />
                    </span>
                  </span>
                  <HeaderActions>
                    <span className="w-7 sm:w-8 mouse:w-6" />
                  </HeaderActions>
                </div>
              ))}
            </div>
          </div>
        ))}
      </div>
    </div>
  );
}

export function shortId(id: string): string {
  return id.split('-')[0]?.slice(0, 8) || id.slice(0, 8);
}

function statusLabel(session: Session, stopped: boolean, hasUnsent: boolean, unread: number, isPutAway: boolean): string {
  // The DEMAND outranks liveness: a parked run is still live, and "LIVE" is
  // exactly what made the row look like it was getting on with it.
  // PUT AWAY outranks everything below: an archived session takes no new work at the
  // gateway, so whatever the row was doing when it was filed is no longer news.
  if (isPutAway) return 'ARCHIVED';
  if (sessionNeedsInput(session)) {
    // …and HOW MANY are open: answering one of two has to show, or the badge
    // reads exactly the same as it did before the answer.
    const open = sessionInputCount(session);
    return open > 1 ? `HITL ×${open}` : 'HITL';
  }
  if (sessionIsLive(session)) return 'LIVE';
  if (stopped) return 'STOPPED';
  // The gateway's own count of answers that landed since this reader last read the
  // session. It stands where IDLE and DIRTY stand, because it is the same fact about
  // the row: what this conversation is holding for you.
  if (unread > 0) return unread > 1 ? `NEW ×${unread}` : 'NEW';
  // Unsent words outrank IDLE and nothing else. What the session is doing is
  // news about the session; this is news about you, and it waits its turn.
  if (hasUnsent) return 'DIRTY';
  return 'IDLE';
}

export function draftSearchText(draft: DraftMessage | undefined): string {
  if (!draft) return '';
  return [draft.text, ...draft.attachments.map((attachment) => attachment.filename)]
    .join(' ')
    .toLowerCase();
}

function dateMillis(value?: string): number {
  if (!value) return 0;
  const millis = new Date(value).getTime();
  return Number.isFinite(millis) ? millis : 0;
}

/** The row's age in one short token ("3m"), or "-" when the stamp is unreadable. */
function rowAge(value?: string): string {
  const millis = dateMillis(value);
  return millis ? compactAge(millis) : '-';
}

function formatExact(value?: string): string {
  const millis = dateMillis(value);
  return millis ? new Date(millis).toLocaleString() : '';
}

function sessionRowStatus({ renameBusy, renameDraft, session, hasUnsent, draft, isOpen, seenAnswers, group }: {
  renameBusy: boolean;
  renameDraft: string | null;
  session: Session;
  hasUnsent: boolean;
  draft: DraftMessage;
  isOpen: boolean;
  seenAnswers: number | undefined;
  group: SessionGroup | null;
}) {
  const title = sessionTitle(
    (renameBusy && renameDraft?.trim()) || session.title,
    hasUnsent || draft.sending ? draft.text : '',
  );
  const live = sessionIsLive(session);
  // Opening a session marks its answers read on the gateway. Its list row and its
  // project page can still hold the old NEW until their next read; the visit counts
  // locally until then, without hiding any answer that arrived afterwards.
  const unread = isOpen ? 0 : unreadAfterVisit(session, seenAnswers);
  // STOPPED: the newest turn failed, was cancelled, or was swept after a
  // gateway died mid-answer. The gateway owns each persisted verdict. Gated on the
  // unread mark so the flag is BOUNDED: it reports something you have not
  // seen, and opening the session retires it exactly the way it retires "new".
  // Ungated it would sit on the row until that session's next turn, which for an
  // abandoned session never comes. STOPPED takes the status mark for itself, ahead
  // of the NEW that mark would otherwise carry, so a cut-off row never says both.
  const stopped = !live && sessionWasStopped(session) && unread > 0;
  const isPutAway = sessionIsArchived(session) || group?.archived_at != null;
  const status = statusLabel(session, stopped, hasUnsent, unread, isPutAway);
  // A grouped row carries its group's colour as a 4px leading rail.
  const hasRail = typeof session.group_id === 'string' && session.group_id !== '';
  return { title, unread, isPutAway, status, hasRail };
}

function useSessionTransfer({ commands, session, conn }: {
  commands: SessionRowCommands;
  session: Session;
  conn: GatewayConn;
}) {
  const [forkBusy, setForkBusy] = useState(false);
  const [forkError, setForkError] = useState('');
  const forkingRef = useRef(false);
  const forkSession = useCallback(async () => {
    if (!commands.fork || forkingRef.current) return;
    forkingRef.current = true;
    setForkBusy(true);
    setForkError('');
    try {
      await commands.fork(session, conn);
    } catch (cause) {
      setForkError(cause instanceof Error ? cause.message : 'Session could not be forked.');
    }
    forkingRef.current = false;
    setForkBusy(false);
  }, [commands, conn, session, setForkError]);

  // The menu closes under the press, so a copy that worked says nothing; only a
  // refused clipboard speaks, in the row's own banner. Same marked id as the header.
  const [copyError, setCopyError] = useState('');
  const copySessionId = useCallback(async () => {
    setCopyError('');
    try {
      await navigator.clipboard.writeText(copiedSessionId(session.id));
    } catch {
      setCopyError('Could not copy the session id.');
    }
  }, [session.id, setCopyError]);

  // The star is the GATEWAY's, and the row is holding the only copy of it there is:
  // `favorite_rank`, straight off this session. No device-side store can disagree
  // with it — which is what used to leave one screen starred and another plain.
  return { setForkError, setCopyError, forkBusy, forkError, forkSession, copyError, copySessionId };
}

function filingActions({ commands, groupIsArchived, isPutAway, toggleArchive, session, conn }: {
  commands: SessionRowCommands;
  groupIsArchived: boolean;
  isPutAway: boolean;
  toggleArchive: () => void;
  session: Session;
  conn: GatewayConn;
}) {
  const archiving: SwipeAction[] = commands.archive && !groupIsArchived
    ? [
        {
          key: 'archive',
          menuGroup: 3,
          label: isPutAway ? 'Unarchive' : 'Archive',
          icon: <ArchiveIcon className="size-4" />,
          onSelect: toggleArchive,
        },
      ]
    : [];
  // THE ROW'S FILING VERB opens anchored choices when another group could take it.
  // When the only group is the one it already belongs to, Ungroup acts directly.
  const filing: SwipeAction[] = commands.ungroup
    ? [
        {
          key: 'group',
          menuGroup: 1,
          label: 'Ungroup',
          icon: <ProjectsIcon className="size-4" />,
          onSelect: () => commands.ungroup?.(session, conn),
        },
      ]
    : commands.moveToGroup
      ? [
          {
            key: 'group',
            menuGroup: 1,
            label: 'Move...',
            name: 'Move',
            icon: <FolderPlusIcon className="size-4" />,
            onSelect: (anchor) => commands.moveToGroup?.(session, conn, anchor),
          },
        ]
      : [];
  // WHAT THIS ROW STANDS, measured as the question is asked. The two answers carry
  // a 48px floor of their own, and this row is TALLER than that floor whenever its
  // metadata stacks under the title — 52px on a phone — so the list lost those
  // pixels the moment the confirmation took the row's place. The trash verb is the
  // only way into that confirmation, so the row is still on screen right here, and
  // `clientHeight` is the height it stands inside the list's own rule.
  return { archiving, filing };
}

function UsageSources({ usage }: {
  usage: SessionUsage;
}) {
  return (
    <>
      {usage.subagents && (
        <section aria-label="Subagents" className="mt-(--layout-lg) border-t border-edge-strong pt-(--layout-lg)">
          <h3 className="type-navigation-title emphasis-strong text-white">Subagents</h3>
          <p className="mt-(--layout-xs) type-navigation-detail text-dialog-hint">
            Every subagent below this session, at any depth.
          </p>
          <dl className="mt-(--layout-md) grid grid-cols-4 gap-x-(--layout-md) gap-y-(--layout-md)">
            <Stat
              label="Subagents"
              value={`${compactCount(usage.subagents.agent_count)} · ${compactCount(usage.subagents.active_count)} active`}
            />
            <Stat label="Calls" value={compactCount(usage.subagents.iteration_count)} />
            <Stat label="Total input" value={compactCount(usage.subagents.input_tokens)} />
            <Stat label="Total output" value={compactCount(usage.subagents.output_tokens)} />
            <Stat label="Subagent cost" value={formatUsd(usage.subagents.cost_usd)} />
          </dl>
        </section>
      )}
      {usage.extensions && (
        <section aria-label="Extensions" className="mt-(--layout-lg) border-t border-edge-strong pt-(--layout-lg)">
          <h3 className="type-navigation-title emphasis-strong text-white">Extensions</h3>
          <p className="mt-(--layout-xs) type-navigation-detail text-dialog-hint">
            Every extension child session below this session, at any depth.
          </p>
          <dl className="mt-(--layout-md) grid grid-cols-4 gap-x-(--layout-md) gap-y-(--layout-md)">
            <Stat label="Sessions" value={compactCount(usage.extensions.session_count)} />
            <Stat label="Calls" value={compactCount(usage.extensions.iteration_count)} />
            <Stat label="Total input" value={compactCount(usage.extensions.input_tokens)} />
            <Stat label="Total output" value={compactCount(usage.extensions.output_tokens)} />
            <Stat label="Extension cost" value={formatUsd(usage.extensions.cost_usd)} />
          </dl>
        </section>
      )}
      {(usage.subagents || usage.extensions) && (
        <dl className="mt-(--layout-lg) border-t border-edge-strong pt-(--layout-lg)">
          <Stat label="Total cost" value={formatUsd(usage.total_cost_usd)} />
        </dl>
      )}
    </>
  );
}

function useRowArchive({ group, session, commands, isPutAway, conn }: {
  group: SessionGroup | null;
  session: Session;
  commands: SessionRowCommands;
  isPutAway: boolean;
  conn: GatewayConn;
}) {
  const groupIsArchived = group?.archived_at != null;
  const [archiveError, setArchiveError] = useState('');
  // The refusal says the session is still working, so it ends when that work ends.
  const isWorking = sessionIsLive(session) || sessionNeedsInput(session);
  // A busy reply can arrive before the list sees the new turn.
  const [wasWorking, setWasWorking] = useState(isWorking);
  if (wasWorking !== isWorking) {
    setWasWorking(isWorking);
    if (!isWorking && archiveError === STILL_WORKING) setArchiveError('');
  }
  const toggleArchive = () => {
    const archive = commands.archive;
    if (!archive) return;
    if (!isPutAway && (sessionIsLive(session) || sessionNeedsInput(session))) {
      setArchiveError(STILL_WORKING);
      return;
    }
    setArchiveError('');
    void (async () => {
      try {
        await archive(session, conn, !isPutAway);
      } catch (cause) {
        setArchiveError(archiveRefusal(cause, isPutAway));
      }
    })();
  };
  const { archiving, filing } = filingActions({ commands, groupIsArchived, isPutAway, toggleArchive, session, conn });
  return { archiveError, setArchiveError, archiving, filing };
}

function RowTitle({
  renameDraft, renameBusy, renameInputRef, title, skipRenameBlurRef, commitRename,
  selectRenameOnFocusRef, setRenameDraft, setRenameError, cancelRename, session,
}: {
  renameDraft: string | null;
  renameBusy: boolean;
  renameInputRef: React.RefObject<HTMLInputElement | null>;
  title: string;
  skipRenameBlurRef: React.RefObject<boolean>;
  commitRename: () => Promise<void>;
  selectRenameOnFocusRef: React.RefObject<boolean>;
  setRenameDraft: React.Dispatch<React.SetStateAction<string | null>>;
  setRenameError: React.Dispatch<React.SetStateAction<string>>;
  cancelRename: () => void;
  session: Session;
}) {
  return (
    <>
      {renameDraft !== null && !renameBusy ? (
        <EditableNameField
          ref={renameInputRef}
          autoFocus
          aria-label={`Rename ${title}`}
          autoCapitalize="sentences"
          autoCorrect="off"
          face="type-navigation-detail emphasis-label text-white placeholder:text-white/45"
          fit="track"
          placeholder="Untitled session"
          value={renameDraft}
          onBlur={() => {
            if (skipRenameBlurRef.current) {
              skipRenameBlurRef.current = false;
              return;
            }
            void commitRename();
          }}
          onFocus={(event) => {
            if (!selectRenameOnFocusRef.current) return;
            selectRenameOnFocusRef.current = false;
            const field = event.currentTarget;
            const end = field.value.length;
            if (!hasHardwarePointer()) {
              field.setSelectionRange(end, end);
              return;
            }
            field.setSelectionRange(0, end, 'backward');
            requestAnimationFrame(() => {
              if (renameInputRef.current === field) field.scrollLeft = 0;
            });
          }}
          onChange={(event) => {
            setRenameDraft(event.target.value);
            setRenameError('');
          }}
          onKeyDown={(event) => {
            if (event.key === 'Enter') {
              event.preventDefault();
              void commitRename();
            }
            if (event.key === 'Escape') {
              event.preventDefault();
              skipRenameBlurRef.current = true;
              cancelRename();
            }
          }}
        />
      ) : (
        <span
          title={title}
          className={`min-w-0 truncate type-navigation-detail emphasis-label mouse:group-hover:text-accent-ink ${
            session.title?.trim() ? 'text-white' : 'text-white/45'
          }`}
        >
          {title}
        </span>
      )}
    </>
  );
}

function RowErrors({
  renameError, forkError, copyError, archiveError, deletion, setRenameError, setForkError,
  setCopyError, setArchiveError,
}: {
  renameError: string;
  forkError: string;
  copyError: string;
  archiveError: string;
  deletion: SessionRowDeletion;
  setRenameError: React.Dispatch<React.SetStateAction<string>>;
  setForkError: React.Dispatch<React.SetStateAction<string>>;
  setCopyError: React.Dispatch<React.SetStateAction<string>>;
  setArchiveError: React.Dispatch<React.SetStateAction<string>>;
}) {
  return (
    <>
      {(renameError || forkError || copyError || archiveError || deletion?.error) && (
        <div className="px-(--layout-md) pb-(--layout-sm)">
          <Alert
            variant="destructive"
            dismiss={{
              label: 'Dismiss message',
              onClick: () => {
                setRenameError('');
                setForkError('');
                setCopyError('');
                setArchiveError('');
                if (deletion?.error) deletion.cancel();
              },
            }}
          >
            {renameError || forkError || copyError || archiveError || deletion?.error}
          </Alert>
        </div>
      )}
    </>
  );
}

function useRowRename({ setRenameDraft, session, renameDraft, setRenameBusy, commands, conn }: {
  setRenameDraft: React.Dispatch<React.SetStateAction<string | null>>;
  session: Session;
  renameDraft: string | null;
  setRenameBusy: React.Dispatch<React.SetStateAction<boolean>>;
  commands: SessionRowCommands;
  conn: GatewayConn;
}) {
  const [renameError, setRenameError] = useState('');
  const renameInputRef = useRef<HTMLInputElement>(null);
  const renameSavingRef = useRef(false);
  const skipRenameBlurRef = useRef(false);
  const selectRenameOnFocusRef = useRef(false);
  const beginRename = useCallback(() => {
    if (renameSavingRef.current) return;
    skipRenameBlurRef.current = false;
    selectRenameOnFocusRef.current = true;
    setRenameError('');
    setRenameDraft(session.title?.trim() ?? '');
  }, [session.title, setRenameDraft, setRenameError]);
  const cancelRename = useCallback(() => {
    selectRenameOnFocusRef.current = false;
    setRenameError('');
    setRenameDraft(null);
  }, [setRenameDraft, setRenameError]);
  const commitRename = useCallback(async () => {
    if (renameDraft === null || renameSavingRef.current) return;
    const next = renameDraft.trim();
    if (!next) {
      setRenameError('A session name cannot be empty.');
      return;
    }
    if (next === (session.title?.trim() ?? '')) {
      cancelRename();
      return;
    }

    renameSavingRef.current = true;
    setRenameBusy(true);
    setRenameError('');
    try {
      await commands.rename(session, conn, next);
      setRenameDraft(null);
    } catch (cause) {
      setRenameError(cause instanceof Error ? cause.message : 'Session could not be renamed.');
      requestAnimationFrame(() => renameInputRef.current?.focus());
    }
    renameSavingRef.current = false;
    setRenameBusy(false);
  }, [cancelRename, commands, conn, renameDraft, session, setRenameBusy, setRenameDraft, setRenameError]);
  return {
    renameError, setRenameError, renameInputRef, skipRenameBlurRef, selectRenameOnFocusRef, beginRename,
    cancelRename, commitRename,
  };
}

function GroupRail({ hasRail, group }: {
  hasRail: boolean;
  group: SessionGroup | null;
}) {
  return (
    <>
      {hasRail && (
        <span className="flex shrink-0 items-stretch">
          <span aria-hidden className={`w-1 ${groupSwatch(group?.color ?? null)}`} />
          <span className="sr-only">{`In group ${group?.name ? group.name : 'unnamed'}`}</span>
        </span>
      )}
    </>
  );
}

function useRowActions({
  onPick, isStarred, toggleFavorite, beginRename, commands, forkBusy, forkSession, session, conn,
  copySessionId, filing, archiving, requestDelete,
}: {
  onPick: ((id: string) => void) | undefined;
  isStarred: boolean;
  toggleFavorite: () => void;
  beginRename: () => void;
  commands: SessionRowCommands;
  forkBusy: boolean;
  forkSession: () => Promise<void>;
  session: Session;
  conn: GatewayConn;
  copySessionId: () => Promise<void>;
  filing: SwipeAction[];
  archiving: SwipeAction[];
  requestDelete: () => void;
}) {
  const actions = useMemo<SwipeAction[]>(() => onPick ? [] : [
      {
        key: 'favorite',
        label: isStarred ? 'Unpin' : 'Pin',
        icon: <PinIcon filled={isStarred} className="size-4" />,
        // The favorite keeps its accent fill; the caption uses readable ink.
        tone: 'accent',
        onSelect: toggleFavorite,
      },
      {
        key: 'rename',
        label: 'Rename',
        icon: <PencilIcon className="size-4" />,
        onSelect: beginRename,
      },
      ...(commands.fork
        ? [
            {
              key: 'fork',
              menuGroup: 2,
              label: forkBusy ? 'Forking...' : 'Fork',
              icon: <ForkIcon className="size-4" />,
              onSelect: () => void forkSession(),
            },
          ]
        : []),
      // A session without turns has nothing to export.
      ...(commands.exportSession && session.turn_count > 0
        ? [
            {
              key: 'export',
              label: 'Export',
              icon: <DownloadIcon className="size-4" />,
              onSelect: (anchor: HTMLElement) => commands.exportSession?.(session, conn, anchor),
            },
          ]
        : []),
      {
        key: 'copy-id',
        label: 'Copy ID',
        name: 'Copy session id',
        icon: <CopyIcon className="size-4" />,
        onSelect: () => void copySessionId(),
      },
      ...filing,
      ...archiving,
      {
        key: 'delete',
        menuGroup: 3,
        label: 'Delete',
        icon: <TrashIcon className="size-4" />,
        tone: 'danger',
        onSelect: requestDelete,
      },
  ], [
    onPick, isStarred, toggleFavorite, beginRename, commands, forkBusy, forkSession,
    session, conn, copySessionId, filing, archiving, requestDelete,
  ]);
  return { actions };
}

function DeleteRow({ deletion, title, standingHeight }: {
  deletion: NonNullable<SessionRowDeletion>;
  title: string;
  standingHeight: number | undefined;
}) {
  return (
    <ItemConfirm
      question={
        deletion.count && deletion.count > 1
          ? `Delete ${deletion.count} selected sessions?`
          : `Delete ${title}?`
      }
      confirmLabel={deletion.isBusy ? 'Deleting...' : 'Yes, delete'}
      isBusy={deletion.isBusy}
      rowHeight={deletion.height ?? standingHeight}
      onKeep={deletion.cancel}
      onConfirm={deletion.confirm}
    />
  );
}

function RowEnd({ onPick, disclosure, title, isSelected, session, inProject, statsOpen }: {
  onPick: ((id: string) => void) | undefined;
  disclosure: React.JSX.Element;
  title: string;
  isSelected: boolean;
  session: Session;
  inProject: boolean;
  statsOpen: boolean;
}) {
  return (
    onPick ? (
      <span className={`flex shrink-0 items-center gap-(--layout-gap) mouse:gap-(--layout-hairline) ${LIST_EDGE_END}`}>
        {disclosure}
        <Checkbox
          variant="icon"
          aria-label={`Select ${title}`}
          checked={isSelected}
          onCheckedChange={() => onPick(session.id)}
        />
      </span>
    ) : inProject ? (
      <span className={cn('flex items-center pr-(--layout-sm)', !statsOpen && 'mouse:sr-only mouse:group-hover/session:not-sr-only mouse:group-focus-within/session:not-sr-only')}>
        {disclosure}
      </span>
    ) : <HeaderActions align="center">{disclosure}</HeaderActions>
  );
}

function rowSelection(
  id: string,
  pick?: (id: string) => void,
  select?: (id: string, event: MouseEvent<HTMLButtonElement>) => boolean,
) {
  if (!pick && !select) return undefined;
  return (event: MouseEvent<HTMLButtonElement>) => {
    // Modifier clicks keep their range and toggle behavior in pick mode.
    if (!pick || (select && (event.shiftKey || event.metaKey || event.ctrlKey))) {
      return select?.(id, event) ?? false;
    }
    pick(id);
    return true;
  };
}

function rowClass(inProject: boolean, selected: boolean, current: boolean, carried: boolean, deleting: boolean) {
  return cn(
    inProject && 'group/session mx-(--layout-sm)',
    selected ? 'bg-accent/15' : current && 'bg-standing',
    carried && 'opacity-40',
    !deleting && OFFSCREEN_ROW_CLASS,
  );
}
