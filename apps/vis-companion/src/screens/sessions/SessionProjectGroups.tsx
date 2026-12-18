/** One project's band, its session rows, and how that project is paged. */

import {
  memo,
  useCallback,
  useEffect,
  useId,
  useLayoutEffect,
  useMemo,
  useRef,
  useState,
  type DragEvent,
  type MouseEvent,
  type ReactNode,
  type Ref,
} from 'react';

import {
  archiveRefusal,
  SessionRow,
  type SessionListActions,
  type SessionRowCommands,
  type SessionRowDeletion,
} from '../../components/SessionList';
import {
  EditableNameField,
  HeaderActions,
  HeaderTally,
  HEADER_COUNTS,
  ICON_END,
  LIST_MARK,
  Pager,
  ProjectCrumb,
  ProjectStatusCounts,
  SectionHeader,
  sessionStatusTone,
} from '../../components/SessionNavigator';
import { Checkbox } from '@/components/ui/checkbox';
import { DropdownMenu, DropdownMenuContent, DropdownMenuItem, DropdownMenuNote } from '@/components/ui/dropdown-menu';
import { MENU_WIDTH, PANEL_SIZES } from '@/components/ui/menu-sizes';
import { ScopedSettingsScreen } from '../settings/ScopedSettingsScreen';
import type { SettingsTarget } from '../../lib/types';
import {
  ArchiveIcon,
  ChevronIcon,
  CopyIcon,
  DotsIcon,
  FolderPlusIcon,
  LoadingIcon,
  PlusIcon,
  NewGroupIcon,
  NewSessionIcon,
  PaletteIcon,
  PencilIcon,
  SelectIcon,
  ProjectsIcon,
  SettingsIcon,
  TrashIcon,
  UploadIcon,
} from '../../components/icons';
import { CollapsibleContent } from '@/components/ui/collapsible';
import { Button, LoadMore } from '@/components/ui/button';
import { Input } from '@/components/ui/input';
import { menuPosition, pointerAnchor, type AnchorBox, type MenuPosition } from '../../lib/anchored-menu';
import {
  draftMessageKey,
  EMPTY_DRAFT_MESSAGE,
  sessionTitle,
  type DraftMessageStore,
} from '../../lib/draft-messages';
import { isFavorite } from '../../lib/favorites';
import {
  machineKey,
  sessionIsArchived,
  sessionIsLive,
  sessionMillis,
  sessionNeedsInput,
  sessionRowKey,
  sessionWasStopped,
  type FleetMachine,
  type ProjectGroupView,
} from '../../lib/fleet';
import {
  GatewayError,
  type GatewayClient,
  type ProjectWindows,
  type ShelfRest,
} from '../../lib/gateway';
import { GROUP_COLORS, groupColor, groupSwatch } from '../../lib/group-colors';
import { isIosAppOnMac } from '../../lib/host';
import { MOTION_KEY, useListMotion } from '../../lib/list-motion';
import { hasHardwarePointer } from '../../lib/pointer';
import {
  groupFoldKey,
  projectFoldKey,
  projectRevealKey,
  readProjectFold,
  writeProjectFold,
} from '../../lib/project-fold';
import { SESSION_DRAG_MIME, useSessionDropTarget } from '../../lib/session-drag';
import type {
  ArchiveView,
  BandWindow,
  GatewayConn,
  Session,
  SessionGroup,
  SessionGroupPage,
} from '../../lib/types';
import { unreadAfterVisit } from '../../lib/unread';
import { isKeyboardInputElement } from '../../lib/viewport';
import { SHELF_ROWS, nestAgentSessions, shelfRows, type NestedSession } from './agent-nesting';
import { creationKey } from './creation-key';
import { cn } from '@/lib/utils';

// Put the focus ring inside the group band.
const GROUP_DISCLOSURE_CLASS =
  'flex min-w-0 items-center gap-0 py-1.5 pl-3 text-left focus-visible:outline-none focus-visible:ring-1 focus-visible:ring-inset focus-visible:ring-white';

// null names the loose Sessions set; group ids name their own bands.
type SelectionSection = string | null;

/** Where inside the group sheet the reader is standing (`ProjectGroup`). */
type MenuStep =
  | { kind: 'root' }
  | { kind: 'sessions' }
  | { kind: 'bulk'; section: SelectionSection }
  | { kind: 'bulk-move'; section: SelectionSection }
  | { kind: 'new'; from?: 'project' }
  | { kind: 'group'; id: string }
  | { kind: 'delete'; id: string }
  | { kind: 'colour'; id: string }
  | { kind: 'project' }
  | { kind: 'drop-project' }
  | { kind: 'archive-all'; ids?: string[]; preview: string[]; working: number }
  | { kind: 'archived-all'; archived: number; working: number }

/** One group as a band paints it: the gateway's row, or what a row itself said. */
type GroupBandView = {
  id: string;
  name: string;
  color: string | null;
  count: number;
  archived: boolean;
};

type GroupStatusCounts = {
  awaiting: number;
  live: number;
  /** Unread rows whose newest turn stopped. They do not also count as NEW. */
  stopped: number;
  unread: number;
};

/**
 * A name this band just gave a row: the title the stale copy wears, and the new one
 * (`ProjectGroup`).
 */
type Retitle = { from: Session['title']; to: string };

/**
 * Whether a project paints its Groups set (only when it has groups to show, and not
 * during a query), and whether its own menu holds the group verbs instead.
 */
function groupSet(
  searching: boolean,
  hasGroups: boolean,
  isRevealing: boolean,
  pageCount: number,
): { isPainted: boolean; hasHeader: boolean; isInProjectMenu: boolean } {
  const hasSet = hasGroups || isRevealing || pageCount > 1;
  // The bands carry their own colour, so a Groups caption only earns its place when it
  // holds something: a pager or the archived switch. Its verbs live in the project menu.
  const hasHeader = isRevealing || pageCount > 1;
  return { isPainted: !searching && hasSet, hasHeader: !searching && hasHeader, isInProjectMenu: !hasHeader };
}

/** Whether the open menu step belongs to the project's own menu, besides its root. */
function fromProjectMenu(step: MenuStep | undefined): boolean {
  return step?.kind === 'drop-project' || (step?.kind === 'new' && step.from === 'project');
}

/** Where the new-group form goes back to, and where it goes after it creates the group. */
function newGroupReturn(
  step: Extract<MenuStep, { kind: 'new' }>,
  project: string,
): { label: string; back: MenuStep; next: MenuStep | 'close' } {
  return step.from
    ? { label: `Back to ${project}`, back: { kind: 'project' }, next: 'close' }
    : { label: `Back to groups in ${project}`, back: { kind: 'root' }, next: { kind: 'root' } };
}

/** The group verbs of a project menu when the project paints no Groups set. */
function FirstGroupVerbs({ isShown, onNew, onReveal }: {
  isShown: boolean;
  onNew: () => void;
  onReveal: () => void;
}) {
  if (!isShown) return null;
  return (
    <>
      <DropdownMenuItem title="New group" icon={<NewGroupIcon className="size-3.5" />} onSelect={onNew} />
      <DropdownMenuItem title="Show archived groups" icon={<ArchiveIcon className="size-3.5" />} onSelect={onReveal} />
    </>
  );
}

/**
 * The row to paint for one session: what the list holds, unless this band has just
 * re-filed it, put it away or renamed it and the list's own window has not caught up yet
 * (`ProjectGroup`).
 */
function settled(
  session: Session,
  local: Map<string, Session>,
  refiled: ReadonlyMap<string, Session>,
  retitled: ReadonlyMap<string, Retitle>,
): Session {
  const current = local.get(session.id) ?? session;
  const held = refiled.get(session.id);
  const moved =
    held !== undefined &&
    (held.group_id !== current.group_id || sessionIsArchived(held) !== sessionIsArchived(current));
  const row = moved ? held : current;
  // Only the copy read before the rename is stale. Any other title is a newer read.
  const name = retitled.get(session.id);
  return name && row.title === name.from ? { ...row, title: name.to } : row;
}

/** What a session is called in a list of choices. */
function rowTitle(session: Session): string {
  return sessionTitle(session.title);
}

/** Running rows, newest first regardless of favorite or draft ordering. */
function liveRuns(rows: Iterable<Session>): Session[] {
  return Array.from(rows)
    .filter((row) => sessionIsLive(row) && !sessionNeedsInput(row) && !sessionIsArchived(row))
    .sort((a, b) => sessionMillis(b) - sessionMillis(a));
}

/**
 * Keep the objects that a read did not change, and the list when no item changed.
 * Each revalidation answers with fresh copies of the same groups and rows. Those
 * copies re-rendered every row of a band, and that blocked a fast scroll.
 */
function keepUnchanged<T extends { id: string }>(current: T[], incoming: T[]): T[] {
  const previousById = new Map(current.map((item) => [item.id, item]));
  const next = incoming.map((item) => {
    const previous = previousById.get(item.id);
    return previous && JSON.stringify(previous) === JSON.stringify(item) ? previous : item;
  });
  return current.length === next.length && current.every((item, index) => item === next[index])
    ? current
    : next;
}

/** A group's colour where no rail carries it: one mark, beside a group's name in a menu. */
function Swatch({ color }: { color: string | null }) {
  return <span aria-hidden className={`size-2.5 shrink-0 ${groupSwatch(color)}`} />;
}

/** The one field a group action needs, committed by Enter or by the cell beside it. */
function NameForm({
  label,
  backLabel,
  value,
  commit,
  isBusy,
  onBack,
  onChange,
  onCommit,
}: {
  /** What is being typed, for a reader who cannot see the field: `Group name`. */
  label: string;
  backLabel: string;
  value: string;
  /** The verb on the commit: `Create`. */
  commit: string;
  isBusy: boolean;
  onBack: () => void;
  onChange: (value: string) => void;
  onCommit: () => void;
}) {
  return (
    <form
      className="flex items-center gap-2 border-b border-edge px-3 py-1.5 mouse:py-1"
      onSubmit={(event) => {
        event.preventDefault();
        if (value.trim() !== '') onCommit();
      }}
    >
      <Button size="icon" aria-label={backLabel} variant="outline" onClick={onBack}>
        <ChevronIcon back className="size-3.5" />
      </Button>
      <Input
        autoFocus
        aria-label={label}
        placeholder={label}
        value={value}
        className="flex-1"
        onChange={(event) => onChange(event.target.value)}
      />
      <Button type="submit" variant="default" disabled={isBusy || value.trim() === ''}>
        {commit}
      </Button>
    </form>
  );
}

/** Read a desktop batch, or the single id a one-row drag carries. */
function droppedIds(event: DragEvent<HTMLElement>): string[] {
  const single = event.dataTransfer.getData('text/plain');
  const batch = event.dataTransfer.getData(SESSION_DRAG_MIME);
  if (!batch) return single ? [single] : [];
  try {
    const ids: unknown = JSON.parse(batch);
    return Array.isArray(ids) && ids.length > 0 && ids.every((id) => typeof id === 'string' && id)
      ? ids
      : [];
  } catch {
    return [];
  }
}

/** A place that takes a dragged row from a browser pointer or the touch carrier. */
function useSessionDrop(onDropSession?: (sids: string[]) => void) {
  const [isOver, setIsOver] = useState(false);
  // A finger raises no drag events at all, so the touch carry (`lib/session-drag`)
  // reports the same hover and hands over the same session id: one place, and either
  // hand files a row into it.
  const carried = useSessionDropTarget(onDropSession ? (sid) => onDropSession([sid]) : undefined);
  return {
    isOver: (isOver || carried.isOver) && Boolean(onDropSession),
    dropProps: {
      ...carried.targetProps,
      onDragOver: (event: DragEvent<HTMLElement>) => {
        if (!onDropSession) return;
        event.preventDefault();
        event.dataTransfer.dropEffect = 'move';
        setIsOver(true);
      },
      onDragLeave: (event: DragEvent<HTMLElement>) => {
        const next = event.relatedTarget;
        if (next instanceof Node && event.currentTarget.contains(next)) return;
        setIsOver(false);
      },
      onDrop: (event: DragEvent<HTMLElement>) => {
        if (!onDropSession) return;
        event.preventDefault();
        setIsOver(false);
        const ids = droppedIds(event);
        if (ids.length > 0) onDropSession(ids);
      },
    },
  };
}

/** The band, rows and open space of one set all take the same drop. */
function SessionDropArea({
  onDropSession,
  areaRef,
  minHeight,
  motionKey,
  children,
}: {
  onDropSession?: (sids: string[]) => void;
  areaRef?: Ref<HTMLDivElement>;
  minHeight?: number;
  /** Names this area to `useListMotion`, so it slides when the groups above it change. */
  motionKey?: string;
  children: ReactNode;
}) {
  const { isOver, dropProps } = useSessionDrop(onDropSession);
  return (
    <div
      ref={areaRef}
      style={{ minHeight }}
      className={isOver ? 'bg-white/10' : undefined}
      {...(motionKey ? { [MOTION_KEY]: motionKey } : {})}
      {...dropProps}
    >
      {children}
    </div>
  );
}

/**
 * The name of ONE SET inside a project: the groups a reader filed, and the sessions
 * that are in none of them. A filed session stands under its band and NOWHERE else, so
 * without these two words the shelves and the page under them read as a single list
 * that happens to wear a coloured stripe on some of its rows.
 */
function SetHeader({
  label,
  navigation,
  action,
  selection,
  isArchived = false,
}: {
  label: 'Groups' | 'Sessions';
  /**
   * THIS SET'S OWN STEPS, on the trailing edge of its band. The bands and the loose
   * sessions under them are two lists cut apart, so each set carries the pager that
   * moves it: one pair of arrows in the project header above them moved whichever of
   * the two the reader was not looking at.
   */
  navigation?: ReactNode;
  /** The menu owned by this set, after its page controls. */
  action?: ReactNode;
  selection?: SectionSelection;
  /** Whether this set shows its archived entries instead of active ones. */
  isArchived?: boolean;
}) {
  const headerRef = useRef<HTMLDivElement>(null);
  useLayoutEffect(() => {
    const header = headerRef.current;
    const set = header?.parentElement;
    if (label !== 'Groups' || !header || !set) return;
    // Archived labels and page controls can change the height of the Groups header.
    const measure = () => set.style.setProperty('--groups-header-height', `${header.offsetHeight}px`);
    measure();
    const observer = new ResizeObserver(measure);
    observer.observe(header);
    return () => {
      observer.disconnect();
      set.style.removeProperty('--groups-header-height');
    };
  }, [label]);

  // A set with nothing under its header adds no rule: the rule after it closes the set.
  return (
    <div
      ref={headerRef}
      className="sticky top-[var(--project-header-height,3.5rem)] z-5 flex min-h-9 flex-wrap items-center gap-x-2 gap-y-0 bg-panel pl-10 mouse:static mouse:min-h-7"
    >
      {/* Sessions is drawn as a group band without a colour: the loose rows are the set
          that belongs to no group. A 1px strong rule cuts it from the last group. */}
      <span className="flex items-center font-mono text-meta font-medium text-dialog-hint">
        {label}
        {selection && <SelectedCount count={selection.count} />}
      </span>
      {isArchived && <span className="font-mono text-meta text-dialog-hint">Archived</span>}
      {/* The set menu follows its own page controls on the trailing edge. The pointer pager
          uses a 24px step beside the menu's 28px button; a 4px gap lines its chevron
          up with the session row disclosure without moving either icon off its target. */}
      {(action || navigation) && (
        <span className={`ml-auto flex shrink-0 items-center gap-2 self-stretch mouse:gap-1 ${ICON_END}`}>
          {navigation}
          {action}
          {selection && <SelectAll name={label} selection={selection} />}
        </span>
      )}
    </div>
  );
}

type SectionSelection = {
  count: number;
  total: number;
  toggleAll: () => void;
};

function SelectedCount({ count }: { count: number }) {
  return <span className="ml-2 shrink-0 whitespace-nowrap font-mono text-chip font-normal text-dialog-hint">{count} selected</span>;
}

function SelectAll({ name, selection }: { name: string; selection: SectionSelection }) {
  return (
    <Checkbox
      variant="icon"
      aria-label={`Select all in ${name}`}
      checked={selection.count === 0 ? false : selection.count === selection.total ? true : 'indeterminate'}
      disabled={selection.total === 0}
      onCheckedChange={selection.toggleAll}
    />
  );
}

/** A group's or a project's name becomes a field in its own band, without another sheet. */
function NameField({
  name,
  noun = 'group',
  face = 'font-mono text-body font-medium text-white',
  onRename,
  onCancel,
}: {
  name: string;
  /** What the name belongs to, as its errors say it. */
  noun?: 'group' | 'project';
  /** The type the field wears: the band's own name type. */
  face?: string;
  onRename: (name: string) => Promise<void>;
  onCancel: () => void;
}) {
  const [draft, setDraft] = useState(name);
  const [busy, setBusy] = useState(false);
  const [error, setError] = useState('');
  const inputRef = useRef<HTMLInputElement>(null);
  const saving = useRef(false);
  const skipBlur = useRef(false);
  const selectOnFocus = useRef(true);
  const commit = async () => {
    if (saving.current) return;
    const next = draft.trim();
    if (!next) {
      setError(`A ${noun} name cannot be empty.`);
      inputRef.current?.focus();
      return;
    }
    if (next === name.trim()) {
      onCancel();
      return;
    }
    saving.current = true;
    setBusy(true);
    setError('');
    try {
      await onRename(next);
      onCancel();
    } catch (cause) {
      setError(
        cause instanceof GatewayError && cause.status === 409 && noun === 'group'
          ? 'This project already has a group with that name.'
          : 'That did not reach the machine. Try again.',
      );
      requestAnimationFrame(() => inputRef.current?.focus());
    }
    saving.current = false;
    setBusy(false);
  };
  if (busy) return <span aria-busy="true" className={cn('min-w-0 truncate', face)}>{draft.trim()}</span>;
  return (
    <span className="flex min-w-0 flex-1 flex-col justify-center py-1.5">
      <EditableNameField
        ref={inputRef}
        autoFocus
        aria-label={`Rename ${name}`}
        autoCapitalize="sentences"
        autoCorrect="off"
        face={face}
        fit="track"
        value={draft}
        onFocus={(event) => {
          if (!selectOnFocus.current) return;
          selectOnFocus.current = false;
          const field = event.currentTarget;
          const end = field.value.length;
          if (!hasHardwarePointer()) {
            field.setSelectionRange(end, end);
            return;
          }
          field.setSelectionRange(0, end, 'backward');
          requestAnimationFrame(() => {
            if (inputRef.current === field) field.scrollLeft = 0;
          });
        }}
        onChange={(event) => {
          setDraft(event.target.value);
          setError('');
        }}
        onBlur={() => {
          if (skipBlur.current) {
            skipBlur.current = false;
            return;
          }
          void commit();
        }}
        onKeyDown={(event) => {
          if (event.key === 'Enter') {
            event.preventDefault();
            void commit();
          }
          if (event.key === 'Escape' && !busy) {
            event.preventDefault();
            skipBlur.current = true;
            onCancel();
          }
        }}
      />
      {error && <span role="status" className="font-mono text-meta text-err">{error}</span>}
    </span>
  );
}

/**
 * One group's own band, inside its project's list.
 *
 * A level quieter than the project header above it, and deliberately so: the project owns
 * the boundary rule, while a group owns its name, its colour and its own fold. The gateway
 * reads a band whole, and the band paints at most `SHELF_ROWS` rows until the reader asks
 * for more. Live bands are never paged; only the ARCHIVED wall is, and its steps stand on
 * the `Groups` header.
 */
function GroupBand({
  name,
  color,
  status,
  isOpen,
  isRenaming,
  selection,
  onToggle,
  onActions,
  onRename,
  onCancelRename,
}: {
  name: string;
  color: string | null;
  status: GroupStatusCounts;
  isOpen: boolean;
  isRenaming: boolean;
  selection?: SectionSelection;
  onToggle: () => void;
  onActions: (anchor: HTMLElement, point?: { x: number; y: number }) => void;
  onRename: (name: string) => Promise<void>;
  onCancelRename: () => void;
}) {
  const statusId = useId();
  const statuses = [
    {
      label: 'HITL',
      count: status.awaiting,
      description: `${status.awaiting} ${status.awaiting === 1 ? 'session needs' : 'sessions need'} input.`,
    },
    {
      label: 'LIVE',
      count: status.live,
      description: `${status.live} live ${status.live === 1 ? 'session' : 'sessions'}.`,
    },
    {
      label: 'STOPPED',
      count: status.stopped,
      description: `${status.stopped} stopped ${status.stopped === 1 ? 'session' : 'sessions'}.`,
    },
    {
      label: 'NEW',
      count: status.unread,
      description: `${status.unread} ${status.unread === 1 ? 'session' : 'sessions'} with new answers.`,
    },
  ].filter((item) => item.count > 0);
  // The set header supplies the first top edge. A group with visible rows closes
  // its own heading; otherwise the next group or set supplies that boundary.
  return (
    <div
      className="sticky top-[calc(var(--project-header-height,3.5rem)+var(--groups-header-height,0px))] z-1 flex items-stretch bg-panel mouse:static"
      onContextMenu={(event) => {
        if (!hasHardwarePointer() || event.target instanceof HTMLInputElement) return;
        event.preventDefault();
        onActions(event.currentTarget, { x: event.clientX, y: event.clientY });
      }}
    >
      {/* The band and its rows share one coloured edge, so a group reads as a place
          rather than as a caption. That rail is the ONLY place this colour is painted
          in the list: a dot beside the name repeated what the edge already says. */}
      <span aria-hidden className={`w-1 shrink-0 ${groupSwatch(color)}`} />
      <Button
        variant="plain"
        nativeClick
        type="button"
        aria-expanded={isOpen}
        aria-label={`${isOpen ? 'Collapse' : 'Expand'} ${name}`}
        aria-describedby={!isRenaming && statuses.length > 0 ? statusId : undefined}
        onClick={onToggle}
        className={cn(GROUP_DISCLOSURE_CLASS, isRenaming ? undefined : 'flex-1')}
      >
        {/* The child fold sits beside the leading rail; its name lines up with the project title. */}
        <span className={`mr-2 ${LIST_MARK}`}>
          <ChevronIcon open={isOpen} className="size-3 justify-self-start text-dialog-hint" />
        </span>
        {!isRenaming && (
          <span className="flex min-w-0 flex-1 items-center gap-2">
            <span className="flex min-w-0 flex-1 items-center">
              <span className="min-w-0 truncate font-mono text-body font-medium text-white" title={name}>{name}</span>
              {selection && <SelectedCount count={selection.count} />}
            </span>
            {statuses.length > 0 && (
              <span className={HEADER_COUNTS}>
                <span id={statusId} className="sr-only">
                  {statuses.map((item) => item.description).join(' ')}
                </span>
                {statuses.map((item, index) => (
                  <span key={item.label} aria-hidden="true" className="inline-flex items-center gap-1 whitespace-nowrap mouse:gap-2">
                    {index > 0 && <span aria-hidden="true">·</span>}
                    <span className={`font-semibold ${sessionStatusTone(item.label)}`}>
                      {item.count} {item.label}
                    </span>
                  </span>
                ))}
              </span>
            )}
          </span>
        )}
      </Button>
      {isRenaming && <NameField name={name} onRename={onRename} onCancel={onCancelRename} />}
      <HeaderActions align="center">
        <Button
          size="icon"
          aria-label={`Actions for ${name}`}
          variant="ghost"
          aria-haspopup="dialog"
          onClick={(event) => onActions(event.currentTarget)}
        >
          <DotsIcon className="size-3.5" />
        </Button>
        {/* Select all stands in the column of the row checkboxes, after the menu. */}
        {selection && <SelectAll name={name} selection={selection} />}
      </HeaderActions>
    </div>
  );
}

type SessionClient = (conn: GatewayConn) => GatewayClient;

/** Stable services and view facts every session row in these bands shares. */
export type SessionRowsContext = {
  getClient: SessionClient;
  drafts: DraftMessageStore;
  /** The row whose matching messages the search pane shows; null outside a search. */
  previewId: string | null;
  /**
   * Show a row's matching messages in the search pane. Set only while a search is up:
   * then a press on another row previews it, and a press on the previewed row opens it.
   */
  preview: ((sid: string) => void) | null;
  needle: string;
  actions: SessionListActions;
  /**
   * The session the pane beside this list is showing, as `sessionRowKey` names it —
   * null while nothing is open. A STRING, never the connection: this context is
   * memoised, and a fresh object per paint re-renders every row of a long list.
   */
  openRow: string | null;
  /** Answers visited here, before a project's own paged row catches up. */
  readFloors?: ReadonlyMap<string, number>;
};

/** The reader agreement shared by every project on one machine. */
export type ProjectGroupReading = {
  pageSize: number;
  isVisible: boolean;
  /** Ask this project to read its page again. */
  revision?: number;
  /**
   * Every accepted snapshot of this machine, moved or not. The gateway owns the session
   * groups and announces no frame for them, so the list's own read is the only safety net
   * a renamed, added or removed band has. It checks the wall, not the page windows.
   */
  reads?: number;
  /** Check pages occasionally for edits outside the machine's window. */
  pageCheck?: number;
  /**
   * Reads asked for ONE project, by its root: a session was created or forked there. Each
   * step reads that project's page and wall again, and leaves the other projects alone.
   */
  nudges?: ReadonlyMap<string, number>;
  /** The last "collapse all" or "expand all": every project takes it once. */
  foldAll?: { open: boolean; at: number };
};

/** One project-creation lifecycle, shared so headers report the request they started. */
export type ProjectCreation = {
  state: { at: string | null; label: string } | null;
  /** `groupId` starts the session inside that group, not loose in the project. */
  start: (conn: GatewayConn, root: string, groupId?: string) => Promise<void>;
  /** Import a session file into `root` and, if given, `groupId`. */
  importSnapshot: (conn: GatewayConn, root: string, groupId?: string) => void;
};

/**
 * What a project's own menu asks of the screen that holds its machine. The folder
 * browser and the fleet read live there, not in one project's band.
 */
export type ProjectActions = {
  /** Give the project a new name; resolves once the list has read it again. */
  rename: (conn: GatewayConn, group: ProjectGroupView, name: string) => Promise<void>;
  /** Open the folder browser that moves the project, where its menu stood. */
  move: (conn: GatewayConn, group: ProjectGroupView, at: MenuPosition) => void;
  /** Delete the project and every session in it. */
  remove: (conn: GatewayConn, group: ProjectGroupView) => Promise<void>;
};

/**
 * The projects of one machine that the reader selected, to delete them together. Shift
 * and Command (Control off Apple) clicks on a project header select, as on session rows.
 */
export type ProjectPicking = {
  /** Selected roots in list order; empty when nothing is selected. */
  roots: readonly string[];
  /** Every project of the machine in list order, so a range and a batch share one order. */
  groups: readonly ProjectGroupView[];
  /** Replace the selection; an empty list ends it. */
  setRoots: (roots: string[]) => void;
  /** The root that a Shift click extends from. */
  readAnchor: () => string | null;
  setAnchor: (root: string | null) => void;
};

const NO_ROOTS: readonly string[] = [];

// A page whose read has not answered yet paints nothing rather than rows from
// another place in the project (`ProjectGroup`).
const NO_ROWS: Session[] = [];
const NO_REST: ShelfRest[] = [];
const NO_GROUPS: SessionGroup[] = [];

/** Two project pages are read ahead after the visible page answers. */
const PAGES_AHEAD = 2;

/**
 * How many of a project's ARCHIVED groups stand on one page of them.
 *
 * Live groups are never paged: a group gathers sessions, and a band off the page hides
 * them, so the live wall is read whole. The archive keeps growing as groups are put away,
 * so it alone is cut into pages, at the TUI's step (`state/archived-groups-page-size`).
 */
const ARCHIVED_GROUPS_PAGE = 15;

// Memoised: a 5.5s poll that changes nothing returns the SAME row objects
// (`reconcileSessions`), so an unchanged group must not re-render its rows.
export const ProjectGroup = memo(function ProjectGroup({
  group,
  machine,
  context,
  reading,
  creation,
  initiallyOpen,
  projectActions,
  picking,
}: {
  /** Canonical gateway-owned project identity, counts, and held preview rows. */
  group: ProjectGroupView;
  /** The machine is the project namespace and owns the list validator. */
  machine: Pick<FleetMachine, 'conn' | 'sessions'>;
  context: SessionRowsContext;
  reading: ProjectGroupReading;
  creation: ProjectCreation;
  /** Only the first project in the machine's own order opens by default. */
  initiallyOpen: boolean;
  /** The project's own verbs; without them its menu offers only its settings. */
  projectActions?: ProjectActions;
  /** The machine's project selection; without it a header click only folds. */
  picking?: ProjectPicking;
}) {
  const { label: project, root, sessions, tally } = group;
  const { conn } = machine;
  // Read this project's page when its rows or counts change, not for a change in
  // a different project.
  const ownRows = useMemo(() => JSON.stringify(sessions), [sessions]);
  const { getClient, drafts, needle, actions: rowActions, openRow, previewId, preview, readFloors } = context;
  const { pageSize, isVisible, nudges } = reading;
  const nudge = nudges?.get(root) ?? 0;
  // The overview counts the whole project, including rows outside the fleet window.
  const revision = useMemo(
    () => JSON.stringify([tally, reading.revision, nudge]) + ownRows,
    [tally, reading.revision, nudge, ownRows],
  );
  const pageCheck = reading.pageCheck;
  const reads = (reading.reads ?? 0) + nudge;
  const { state: creating, start: onNewSession, importSnapshot } = creation;
  const base = useMemo(() => getClient(conn).base, [conn, getClient]);
  const pendingDeleteId =
    rowActions.deletion.target && machineKey(rowActions.deletion.target.conn) === machineKey(conn)
      ? rowActions.deletion.target.session.id
      : null;

  // A PROJECT'S PAGE IS CUT BY WHOEVER OWNS THE LIST.
  //
  // What this group paints is the gateway's answer to `?root=&limit=&after=` —
  // this project, at the size this screen measured, ordered and banded there
  // (`GatewayClient.listProjectPage`). It used to be a slice of an array this
  // device had downloaded, re-filtered and re-ordered for itself: the gateway
  // counted 1034 sessions in a project this list painted 763 of, page one
  // therefore disagreed with every page after it, and the last page painted its
  // three real rows and swapped them 119ms later for an unrelated ten.
  //
  // A PAGE IS A PLACE IN THE PROJECT, NOT A NUMBER. The step belongs to the
  // screen (`useSessionsPerPage`), so it changes when the device is rotated or
  // the window opened wider — and page 77 of 102 then names a different stretch
  // of the history. What the reader is holding is the FIRST ROW on screen, so its
  // INDEX is what is kept and the page is asked for from there again at the new
  // step; keeping the number would have sent a reader deep in a project back to
  // page one through the clamp below.
  const [first, setFirst] = useState(0);
  const page = Math.floor(first / pageSize) + 1;
  // Each set remembers its own archive view. A search shows every matching row without
  // changing either saved choice; clearing it restores both views.
  const groupRevealKey = projectRevealKey(machineKey(conn), root, 'groups');
  const sessionRevealKey = projectRevealKey(machineKey(conn), root, 'sessions');
  const [isGroupRevealed, setIsGroupRevealed] = useState(
    () => readProjectFold(groupRevealKey) ?? false,
  );
  const [isSessionRevealed, setIsSessionRevealed] = useState(
    () => readProjectFold(sessionRevealKey) ?? false,
  );
  const isGroupRevealing = isGroupRevealed && needle === '';
  const isSessionRevealing = isSessionRevealed && needle === '';
  const archived: ArchiveView = isSessionRevealing ? 'only' : 'exclude';
  const groupArchived: ArchiveView = isGroupRevealing ? 'only' : 'exclude';
  // ONLY THE ARCHIVED WALL OF BANDS IS PAGED, and by a NUMBER rather than a cursor: the
  // gateway orders groups by name, so the third page of them names the same shelves
  // tomorrow (`state/list-session-groups-page`).
  // The live wall is never paged: every live group is read, with every session filed under it.
  const [groupPage, setGroupPage] = useState(1);
  // One window cuts both the group names and their rows. The live wall is not paged.
  const bandWindow = useMemo<BandWindow | undefined>(
    () =>
      groupArchived === 'only'
        ? { limit: ARCHIVED_GROUPS_PAGE, offset: (groupPage - 1) * ARCHIVED_GROUPS_PAGE }
        : undefined,
    [groupArchived, groupPage],
  );
  // Where that window starts: `0` for the live wall, which no window cuts.
  const bandOffset = bandWindow?.offset ?? 0;
  // The page that index FALLS IN, from its first row: the reader keeps a ROW, and
  // the page is the grid that row lands on at the step the screen now holds.
  const start = (page - 1) * pageSize;
  // WHERE A PAGE BEGINS IS A ROW, NOT A COUNT: first row index → the cursor of the
  // row before it, learned one answer at a time as the project is walked. Index 0
  // is the top of the project and needs no cursor at all. A cursor NAMES a row, so
  // the place survives everything the fleet does under the reader, which an offset
  // into an ordering recomputed per request could not (`state/list-sessions-page`).
  const [initialCursors] = useState(() => new Map<number, string>([[0, '']]));
  const cursors = useRef(initialCursors);
  const readAheadAt = useRef<number | null>(null);
  // Deeper windows belong to this group. The client also snapshots each project's
  // head, so projects outside the machine's head window survive a remount.
  const pins = useRef<ProjectWindows>(new Map());
  // The question the last read asked, so a page TURN paints what is already held and a
  // poll that only moved the list under an unchanged page repaints nothing.
  const asked = useRef('');
  // How many rows each shelf paints; more only when the reader asks (`SHELF_ROWS`).
  const [shelfLimits, setShelfLimits] = useState<Record<string, number>>({});
  // THE GATEWAY SENDS A SHELF AS DEEP AS IT IS PAINTED. One read serves every band, so it
  // asks for the deepest shelf the reader opened; the rest of each band arrives as counts
  // (`groupedRest`). A band of 615 sessions made each poll of its project about 560 KB.
  const shelfLimit = Math.max(SHELF_ROWS, ...Object.values(shelfLimits));
  // The page LAST ANSWERED, whichever it is: its place, rows, and the project's own
  // count travel together. A slow answer must never put one page's number over another's rows.
  const [paged, setPaged] = useState<{
    start: number;
    rows: Session[];
    total: number;
    awaiting: Session[];
    grouped: Session[];
    groupedRest: ShelfRest[];
    bandOffset: number;
    view: ArchiveView;
    read: number;
  } | null>(() => {
    // Only the active session page is available in the held window.
    if (readProjectFold(projectRevealKey(machineKey(conn), root, 'sessions'))) return null;
    const held = getClient(conn).heldProjectPage(
      root, pageSize, '', new Map(), 'exclude', bandWindow, shelfLimit,
    );
    return held
      ? {
          start: 0,
          rows: held.rows,
          total: held.total,
          awaiting: held.awaiting,
          grouped: held.grouped ?? NO_ROWS,
          groupedRest: held.groupedRest ?? NO_REST,
          bandOffset,
          view: 'exclude',
          read: 0,
        }
      : null;
  });
  // A project FOLDS, and only the top one starts open: the screen's job is to show
  // the work that moved last, not four checkouts' history at once. What the reader
  // folds afterwards is theirs and outlives this component — see `lib/project-fold`.
  const foldKey = projectFoldKey(machineKey(conn), root);
  const [isOpen, setIsOpen] = useState(() => readProjectFold(foldKey) ?? initiallyOpen);
  // A fold is a DECISION, not a frame: it is written where it was made, so the next
  // screen built from nothing starts where this reader left it.
  const fold = (open: boolean) => {
    writeProjectFold(foldKey, open);
    setIsOpen(open);
  };
  const foldAll = reading.foldAll;
  useEffect(() => {
    if (!foldAll) return;
    writeProjectFold(foldKey, foldAll.open);
    setIsOpen(foldAll.open);
  }, [foldAll, foldKey]);
  // THE WALL THIS READER WAS SHOWN LAST TIME, held by the client beside the project's head:
  // a cold start names its bands from it on the first frame instead of after a round trip,
  // and the read below confirms or replaces it (`heldSessionGroups`).
  const [heldWall] = useState(() =>
    getClient(conn).heldSessionGroups(root, groupArchived, bandWindow),
  );
  // THE WALL'S OWN TALLIES, as the gateway counted them: how many bands this project
  // holds, and how many sessions are filed across ALL of them. Both count the wall and
  // not the page of it on screen, so the steps over the bands and the counts beside them
  // do not move while the reader walks it.
  const [groupTotal, setGroupTotal] = useState(heldWall?.total ?? 0);
  const [groupSessionTotal, setGroupSessionTotal] = useState(heldWall?.session_total ?? 0);
  const [groupsRead, setGroupsRead] = useState(0);
  const [groupsReady, setGroupsReady] = useState<{
    view: ArchiveView;
    offset: number;
    read: number;
  } | null>(null);
  // A page of bands and its shelves are one picture. Keep the last complete picture
  // until both independent reads answer for the same window and refresh. A cold start
  // opens on the picture held from the last run: the saved wall over the saved head.
  const [presentedGroups, setPresentedGroups] = useState<{
    view: ArchiveView;
    offset: number;
    groups: SessionGroup[];
    rows: Session[];
    rest: ShelfRest[];
  } | null>(() =>
    heldWall
      ? {
          view: groupArchived,
          offset: bandOffset,
          groups: heldWall.groups,
          rows:
            paged?.view === groupArchived && paged.bandOffset === bandOffset
              ? paged.grouped
              : NO_ROWS,
          rest:
            paged?.view === groupArchived && paged.bandOffset === bandOffset
              ? paged.groupedRest
              : NO_REST,
        }
      : null,
  );
  // The gateway leaves the sessions unstamped when it archives their group. Hold its
  // answer until both the next page and group reads arrive, then defer to fresh reads.
  const [groupArchive, setGroupArchive] = useState<{
    id: string;
    archived: boolean;
    refresh: number;
  } | null>(null);
  const refreshed = useRef({ page: -1, groups: -1 });
  const noteRefresh = useCallback((part: 'page' | 'groups', read: number) => {
    refreshed.current[part] = read;
    if (refreshed.current.page === read && refreshed.current.groups === read)
      setGroupArchive((held) => (held && held.refresh <= read ? null : held));
  }, []);
  const revealGroups = (on: boolean) => {
    writeProjectFold(groupRevealKey, on);
    setIsGroupRevealed(on);
    // The group wall owns its page; leave the loose session cursor and page alone.
    setGroupPage(1);
    // If the main page now supplies the grouped sidecar, revalidate it: a group
    // may have moved between views since that loose-session page was last read.
    if ((on ? 'only' : 'exclude') === archived) setGroupsRead((read) => read + 1);
    fold(true);
  };
  const revealSessions = (on: boolean) => {
    writeProjectFold(sessionRevealKey, on);
    setIsSessionRevealed(on);
    // Cursors and the held page name this session view, not the other one.
    cursors.current = new Map([[0, '']]);
    readAheadAt.current = null;
    asked.current = '';
    setPaged(null);
    setFirst(0);
    fold(true);
  };
  // Even an empty project can have archived groups or start a new session.
  // A FILTER is a fleet-wide question and its answer may not sit behind a fold: while
  // a query is on, every project that still has rows shows them. The fold the reader
  // set is untouched and is back the moment the query is.
  const isShowing = isOpen || needle !== '';
  const searching = needle !== '';
  // THE PAGE IS ASKED FOR, NOT SLICED.
  //
  // A folded group asks for nothing — the read IS the paint, and a project nobody
  // opened has no page to be wrong. A query is the one answer this device holds
  // COMPLETE (the search fanout narrows a list it was given), so its pages are cut
  // below instead of read here.
  //
  // A page turn may warm the next cursors. Routine checks read only the page on screen.
  //
  // A HIDDEN LIST READS ONLY FOR A MOVE. Behind an open session a page is read only
  // for a `revision` that no page read answered yet: the read after a sent message.
  // The reader then goes back to the new order. Hiding the list reads nothing, and a
  // hidden read warms no transcript and reads no page ahead.
  // Only a head in the wall's own view can answer it. Remember an absent page too:
  // an older gateway needs a separate wall read, which can then run in parallel.
  const readGroupsAside = groupArchived !== archived || start > 0;
  const [answeredWall, setAnsweredWall] = useState<{
    page: SessionGroupPage | null;
    view: ArchiveView;
    offset: number;
    read: number;
  } | null>(null);
  const answerWall = useCallback((page: SessionGroupPage | null, view: ArchiveView, offset: number, read: number) => {
    setAnsweredWall((held) => held?.page === page && held.view === view && held.offset === offset && held.read === read
      ? held : { page, view, offset, read });
  }, []);
  const sessionSetRef = useRef<HTMLDivElement>(null);
  const pageLayout = `${pageSize}\u0000${archived}\u0000${needle}`;
  const [pageFootprint, setPageFootprint] = useState<{ layout: string; height: number } | null>(
    null,
  );
  const goToPage = (next: number) => {
    // A shorter page must not shrink the scroller and push the reader back into Groups.
    // Reserve this set's outgoing height, not the groups above it. A different page size,
    // search or archive view starts with its own natural height.
    const set = sessionSetRef.current;
    if (set) setPageFootprint({ layout: pageLayout, height: set.getBoundingClientRect().height });
    const offset = (next - 1) * pageSize;
    readAheadAt.current = offset;
    setFirst(offset);
  };
  const pageRevision = useRef(revision);
  useEffect(() => {
    if (!isShowing || searching) return;
    if (!isVisible && revision === pageRevision.current) return;
    const control = new AbortController();
    let live = true;
    // The deepest place this group has walked to that is not past the one asked
    // for. Page one needs no cursor; a number tapped out of nowhere is asked for
    // from there with a `limit` spanning the gap, and the TAIL of that one answer
    // is the page — a cursor can only ever be the row a page ended on.
    let from = start;
    while (from > 0 && !cursors.current.has(from)) from -= 1;
    const after = cursors.current.get(from) ?? '';
    const limit = start - from + pageSize;
    const api = getClient(conn);
    // A page this group already HOLDS paints in the frame of the tap that asked for
    // it. Only when the question changed: a poll that moved the list under an unchanged
    // page must not repaint it from a validator that is about to be revalidated anyway.
    // The window over the BANDS is part of that question: the shelves are the other half
    // of this answer, so turning their page repaints from the page held for it.
    const question = `${limit}\u0000${after}\u0000${bandWindow ? bandOffset : ''}\u0000${shelfLimit}`;
    if (question !== asked.current) {
      asked.current = question;
      const held = api.heldProjectPage(root, limit, after, pins.current, archived, bandWindow, shelfLimit);
      if (held)
        setPaged({
          start,
          rows: held.rows.slice(start - from),
          total: held.total,
          awaiting: held.awaiting,
          grouped: held.grouped ?? NO_ROWS,
          groupedRest: held.groupedRest ?? NO_REST,
          bandOffset,
          view: archived,
          read: groupsRead,
        });
    }
    const answersWall = !readGroupsAside && !after;
    const noteWall = (page: SessionGroupPage | null | undefined) => {
      answerWall(page ?? null, archived, bandOffset, groupsRead);
      noteRefresh('page', groupsRead);
    };
    const readAhead = async (startAt: number, nextCursor: string) => {
      if (!isVisible || readAheadAt.current !== start) return;
      readAheadAt.current = null;
      let at = startAt;
      let cursor = nextCursor;
      for (let ahead = 0; isVisible && ahead < PAGES_AHEAD && cursor; ahead += 1) {
        const next = await api.listProjectPage(
          root, pageSize, cursor, pins.current, control.signal, false, archived, bandWindow,
          false, shelfLimit,
        );
        if (!live) return;
        if (next.rows.length === 0) break;
        if (next.nextCursor) cursors.current.set(at + next.rows.length, next.nextCursor);
        at += next.rows.length;
        cursor = next.nextCursor;
      }
    };
    void (async () => {
      try {
        const answer = await api.listProjectPage(
          root,
          limit,
          after,
          pins.current,
          control.signal,
          start === 0,
          archived,
          bandWindow,
          isVisible,
          shelfLimit,
        );
        if (!live) return;
        pageRevision.current = revision;
        if (answer.nextCursor) cursors.current.set(from + answer.rows.length, answer.nextCursor);
        setPaged((held) => ({
          start,
          rows: keepUnchanged(held?.rows ?? NO_ROWS, answer.rows.slice(start - from)),
          total: answer.total,
          awaiting: answer.awaiting,
          // The gateway ships the shelves with the HEAD window alone. A tail read
          // therefore answers without them, and the bands already on screen for this
          // same view and band window stay exactly as the head painted them.
          grouped:
            after === '' || held?.view !== archived || held?.bandOffset !== bandOffset
              ? keepUnchanged(held?.grouped ?? NO_ROWS, answer.grouped)
              : held.grouped,
          groupedRest:
            after === '' || held?.view !== archived || held?.bandOffset !== bandOffset
              ? (answer.groupedRest ?? NO_REST)
              : held.groupedRest,
          bandOffset,
          view: archived,
          read: groupsRead,
        }));
        if (answersWall) noteWall(answer.groupPage);
        await readAhead(from + answer.rows.length, answer.nextCursor);
      } catch {
        // A read that failed, or one this effect replaced, leaves the page already
        // on screen standing: an unreachable machine is said once, by its own band.
      }
    })();
    return () => {
      live = false;
      control.abort();
    };
  }, [
    conn, root, start, pageSize, isVisible, isShowing, searching, archived, bandWindow,
    bandOffset, getClient, groupsRead, revision, pageCheck, noteRefresh, readGroupsAside, answerWall,
    shelfLimit,
  ]);
  // Tail pages omit grouped rows. Read them separately there and when archive views differ.
  // The limit applies to loose rows; grouped rows cover the complete band window.
  const [groupedPage, setGroupedPage] = useState<{
    view: ArchiveView;
    offset: number;
    rows: Session[];
    rest: ShelfRest[];
    read: number;
  } | null>(null);
  // The same rule as the page above: a hidden list reads only for an unanswered move.
  const asideRevision = useRef(revision);
  useEffect(() => {
    if (!isShowing || searching || !readGroupsAside) return;
    if (!isVisible && revision === asideRevision.current) return;
    const control = new AbortController();
    let live = true;
    void getClient(conn)
      .listProjectPage(
        root, 1, '', pins.current, control.signal, false, groupArchived, bandWindow, isVisible, shelfLimit,
      )
      .then((answer) => {
        if (!live) return;
        asideRevision.current = revision;
        setGroupedPage((held) => ({
          view: groupArchived,
          offset: bandOffset,
          rows: keepUnchanged(held?.rows ?? NO_ROWS, answer.grouped),
          rest: answer.groupedRest ?? NO_REST,
          read: groupsRead,
        }));
        answerWall(answer.groupPage ?? null, groupArchived, bandOffset, groupsRead);
        noteRefresh('page', groupsRead);
      })
      .catch(() => {
        // Keep the last matching view if the machine is temporarily unavailable.
      });
    return () => {
      live = false;
      control.abort();
    };
  }, [
    conn, root, isVisible, isShowing, searching, groupArchived, readGroupsAside, bandWindow,
    bandOffset, getClient, groupsRead, revision, pageCheck, noteRefresh, answerWall, shelfLimit,
  ]);
  // The count under the header and the pages beside it are ONE number — the
  // project's own total, as the gateway counted it. Under a query the complete
  // answer is on this device, and then what is on screen is the honest count.
  const total = searching ? sessions.length : (paged?.total ?? tally.count);
  const pageCount = Math.max(1, Math.ceil(Math.max(total, 1) / pageSize));
  const shownPage = searching
    ? Math.min(page, pageCount)
    : Math.min(paged ? Math.floor(paged.start / pageSize) + 1 : 1, pageCount);
  // The archived bands are paged out of the archive's own total, the same way: the steps
  // over them print how many pages of ARCHIVED GROUPS this project has, not how many are
  // on screen. The live wall is never paged, so it is always one page.
  const groupPageCount = bandWindow
    ? Math.max(1, Math.ceil(Math.max(groupTotal, 1) / ARCHIVED_GROUPS_PAGE))
    : 1;
  const shownGroupPage = Math.min(
    presentedGroups?.view === groupArchived
      ? Math.floor(presentedGroups.offset / ARCHIVED_GROUPS_PAGE) + 1
      : 1,
    groupPageCount,
  );
  // A PAGE ARRIVES OVER THE ONE BEFORE IT, NEVER OVER A HOLE. The read a step takes
  // lands a beat after the tap, and a group that painted nothing meanwhile lost its
  // rows, its height AND the pager the thumb had just pressed — the reflow this seam
  // exists to end. The last page answered therefore stays on the glass until the next
  // one lands, and its number stays attached to those rows for that whole wait. Only
  // page ONE has something else to open on: what this device holds of this project,
  // out of the machine's own window.
  const pageRows = paged?.rows ?? null;
  // Those held rows are a HEAD, not a page — a project deeper than the machine's window
  // has none of them — so they are only painted when they can fill the page. A group
  // that would otherwise paint three rows and swap them for twelve waits the one read
  // out instead, which is the reflow this seam exists to end.
  const held = sessions.slice(0, pageSize);
  // AND THE MACHINE'S HEAD WINDOW IS THE ACTIVE LIST. A reveal has only its own read to
  // paint from, so it waits that read out rather than opening on the rows it is not about.
  const headFills =
    !isSessionRevealing && start === 0 && held.length >= Math.min(pageSize, tally.count);
  const painting = searching
    ? sessions.slice((shownPage - 1) * pageSize, shownPage * pageSize)
    : (pageRows ?? (headFills ? held : NO_ROWS));
  // A ROW THIS DEVICE JUST CHANGED IS THE ROW IT PAINTS. A star or a rename is
  // echoed into the list this screen holds the moment the gateway answers the
  // PATCH; the window carrying it is a read of its own and lands a beat later, so
  // a page takes the held copy of any row it has one for — the same row, the same
  // identity the rest of the screen is rendering, wearing the mark the tap just
  // made. Order is never taken from there: WHERE a row sits is the answer above.
  const local = useMemo(
    () => new Map(sessions.map((session) => [session.id, session])),
    [sessions],
  );
  // A ROW THIS BAND JUST RE-FILED IS PAINTED WHERE IT NOW BELONGS. The gateway's
  // answer is the truth of it, and the machine's own window carries that truth on the
  // next poll — 5.5s later. Until then the move is held here, or a row would sit in
  // the band it just left for a whole cycle after the tap that moved it.
  const [refiled, setRefiled] = useState<ReadonlyMap<string, Session>>(() => new Map());
  // A RENAMED ROW WEARS ITS NEW NAME AT ONCE. The screen echoes a rename into the machine's
  // window only, and a filed row is rarely in it, so the shelf painted the old name until
  // the next read. The name is held here over that stale copy.
  const [retitled, setRetitled] = useState<ReadonlyMap<string, Retitle>>(() => new Map());
  const [groups, setGroups] = useState<SessionGroup[]>([]);
  const shownGroups = presentedGroups?.view === groupArchived ? presentedGroups.groups : NO_GROUPS;
  const archivedGroupIds = useMemo(
    () => new Set(shownGroups.filter((group) => group.archived_at != null).map((group) => group.id)),
    [shownGroups],
  );
  const [pendingBulk, setPendingBulk] = useState<ReadonlySet<string> | null>(null);
  const [pendingArchives, setPendingArchives] = useState<ReadonlySet<string>>(() => new Set());
  const paints = useCallback(
    (session: Session) => {
      if (searching) return true;
      if (pendingArchives.has(session.id) || pendingBulk?.has(session.id)) return false;
      const gid = typeof session.group_id === 'string' ? session.group_id : '';
      if (!gid) return sessionIsArchived(session) === isSessionRevealing;
      const archivedByGroup =
        groupArchive && groupArchive.id === gid
          ? groupArchive.archived
          : archivedGroupIds.has(gid);
      return (sessionIsArchived(session) || archivedByGroup) === isGroupRevealing;
    },
    [searching, pendingArchives, pendingBulk, groupArchive, archivedGroupIds, isGroupRevealing, isSessionRevealing],
  );
  // Keep the gateway order as liveness and content recency change on this page.
  const rows = useMemo(() => {
    const api = getClient(conn);
    const shown = painting
      .filter((session) => !api.isSessionDeleted(session.id))
      .map((session) => settled(session, local, refiled, retitled))
      .filter(paints);
    if (searching) return shown;
    // A RUN PARKED ON A HUMAN IS SAID WHERE IT LIVES, however deep it sits. The
    // gateway carries the project's parked sessions BESIDE every window it cuts
    // (`ProjectPage.awaiting`) instead of lifting them into the order, so they are
    // pinned above the page here: the header said `1 needs input` while the row
    // it counted sat forty pages down and no page showed INPUT NEEDED. A parked row
    // the page already holds is painted once, in its place.
    const onPage = new Set(shown.map((session) => session.id));
    const parked = (paged?.awaiting ?? NO_ROWS)
      .filter((session) => !onPage.has(session.id) && !api.isSessionDeleted(session.id))
      .map((session) => settled(session, local, refiled, retitled))
      .filter(paints);
    return parked.length === 0 ? shown : [...parked, ...shown];
  }, [searching, painting, local, refiled, retitled, paints, paged, getClient, conn, ownRows]);
  // Each response can land first: never put a new band's name over the previous page's
  // sessions, or create an unnamed band from rows whose own page has not arrived yet.
  const matchedRows =
    !readGroupsAside
      ? paged?.view === groupArchived &&
        paged.bandOffset === bandOffset &&
        paged.read === groupsRead
        ? paged.grouped
        : null
      : groupedPage?.view === groupArchived &&
          groupedPage.offset === bandOffset &&
          groupedPage.read === groupsRead
        ? groupedPage.rows
        : null;
  // The counts of the shelf rows the same answer did not carry.
  const matchedRest =
    matchedRows === null
      ? NO_REST
      : !readGroupsAside
        ? (paged?.groupedRest ?? NO_REST)
        : (groupedPage?.rest ?? NO_REST);
  // A BAND IS NEVER CUT BY THE SESSION PAGE. The gateway answers the FILED sessions of
  // the bands on this page complete and beside the window (`?grouped=aside`), because a
  // group is a shelf a reader reads whole: bands cut from the current page printed a name
  // with `none on this page` under it while its sessions sat four pages down, and a
  // session filed from the sheet left the very band that had just taken it. What IS paged
  // is the ARCHIVED wall of bands, and a shelf off that page is not painted here at all
  // (`&group_limit=`). The live wall is never paged, so every live shelf is painted. A
  // shelf shows its first `SHELF_ROWS` rows and a `Show more` rule under them.
  //
  // AND A FILED ROW NEVER FALLS BETWEEN TWO READS. The page and its shelves are one answer,
  // but the shelves are painted only once the groups read that names them has landed too:
  // a row that answer has just filed has already left the page, so it stands on its shelf
  // from that answer meanwhile. A row dropped onto a band painted there, vanished from the
  // whole project for the groups roundtrip, then came back.
  const shelved = useMemo(() => {
    const api = getClient(conn);
    // A query is answered over the whole project already; its hits are the list.
    if (searching) return NO_ROWS;
    if (presentedGroups?.view !== groupArchived) return NO_ROWS;
    const shown = new Set(presentedGroups.rows.map((session) => session.id));
    const landed =
      matchedRows !== null && presentedGroups.offset === bandOffset
        ? matchedRows.filter((session) => !shown.has(session.id))
        : NO_ROWS;
    return [...presentedGroups.rows, ...landed]
      .filter((session) => !api.isSessionDeleted(session.id))
      .map((session) => settled(session, local, refiled, retitled))
      .filter(paints);
  }, [
    searching, presentedGroups, groupArchived, matchedRows, bandOffset, local, refiled, retitled,
    paints, getClient, conn,
  ]);
  // Every row this project is painting: the shelves, and the page under them. A verb
  // aimed at a row - a drop, a `Move...` - has to find it wherever it stands.
  const [pendingMoves, setPendingMoves] = useState<ReadonlyMap<string, string | null>>(() => new Map());
  const painted = useMemo(() => {
    const all = [...shelved, ...rows];
    if (!pendingMoves.size) return all;
    return all.map((row) => {
      const gid = pendingMoves.get(row.id);
      return gid === undefined ? row : { ...row, group_id: gid };
    });
  }, [shelved, rows, pendingMoves]);
  useEffect(() => {
    // The project shrank under the pager (a deletion, a smaller step): the page that
    // no longer exists becomes the first one rather than the last one a reader never
    // asked for.
    if (page > pageCount) setFirst(0);
  }, [page, pageCount]);
  useEffect(() => {
    // The wall shrank under its own steps (a band deleted, a band put away): the same
    // rule as the page above, on the other list.
    if (groupPage > groupPageCount) setGroupPage(1);
  }, [groupPage, groupPageCount]);
  // Stars change the mark, not recency or paging. Keep the changed row visible
  // on its current page, including when it is starred from a later page.
  // Observe only rows present before and after: turning a page is not an unstar.
  const marks = useMemo(
    () => new Map(rows.map((session) => [session.id, isFavorite(session)])),
    [rows],
  );
  const wasMarked = useRef(marks);
  const rowsRef = useRef<HTMLDivElement>(null);
  const following = useRef<string | null>(null);
  // Observe the mark before paint so the changed row can stay under the eye.
  useLayoutEffect(() => {
    const before = wasMarked.current;
    wasMarked.current = marks;
    // One tap flips one visible row; keep its page and recover its visibility.
    let flipped: string | null = null;
    for (const [id, marked] of marks) {
      const was = before.get(id);
      if (was !== undefined && was !== marked) flipped = id;
    }
    if (!flipped) return;
    following.current = flipped;
  }, [marks]);
  // Bring the row into view on its current page without an animation.
  // scrollIntoView also reaches the row's mandatory swipe track. On iOS, a smooth
  // scroll can leave that drawer covering the mark after Star has sent it home.
  useEffect(() => {
    const id = following.current;
    if (!id || !rows.some((session) => session.id === id)) return;
    following.current = null;
    rowsRef.current?.querySelector(`[data-session-id="${CSS.escape(id)}"]`)?.scrollIntoView({
      block: 'nearest',
      inline: 'nearest',
      behavior: 'auto',
    });
  }, [rows]);

  // THE GROUPS INSIDE THIS PROJECT, and they are the GATEWAY's rather than this
  // device's: the TUI files a session under one with the same call, so a band that
  // exists here is a band every client of the machine paints. Read as soon as the
  // project is on screen, so a project that opens paints its bands already named.
  // The gateway owns the groups and their archive stamps, not this device.
  // A matching project head carries the wall with its rows. The fleet head can
  // update live group names without reading the project. Older gateways may need
  // a separate read. Showing the list again does not ask for that read by itself.
  const matching = answeredWall?.page && answeredWall.view === groupArchived &&
    answeredWall.offset === bandOffset && answeredWall.read === groupsRead ? answeredWall : null;
  const needsLegacyWall = answeredWall?.page === null;
  const wallAsked = useRef('');
  const wallRead = useRef(0);
  const wallAnswer = useRef<typeof matching>(null);
  const wasVisible = useRef(isVisible);
  useEffect(() => {
    const isBack = isVisible && !wasVisible.current;
    wasVisible.current = isVisible;
    if (!isVisible) return;
    const question = `${machineKey(conn)}\u0000${root}\u0000${groupArchived}\u0000${bandOffset}\u0000${groupsRead}\u0000${reads}`;
    const newPage = matching?.page && matching !== wallAnswer.current ? matching : null;
    if (!newPage && (question === wallAsked.current || (isBack && wallAsked.current !== ''))) return;
    const api = getClient(conn);
    const take = (answer: SessionGroupPage | null) => {
      wallAsked.current = question;
      wallRead.current = groupsRead;
      setGroups((current) => keepUnchanged(current, answer?.groups ?? []));
      setGroupTotal(answer?.total ?? 0);
      setGroupSessionTotal(answer?.session_total ?? 0);
      setGroupsReady({ view: groupArchived, offset: bandOffset, read: groupsRead });
      noteRefresh('groups', groupsRead);
    };
    if (newPage) {
      wallAnswer.current = newPage;
      take(newPage.page);
      return;
    }
    const carried =
      groupArchived === 'exclude' && !bandWindow && wallRead.current === groupsRead
        ? api.headSessionGroups(root)
        : null;
    if (carried || matching?.page) {
      take(carried ?? matching?.page ?? null);
      return;
    }
    // Wait for the matching head before falling back. If no project page is
    // needed (a folded project or search), only the catalog can supply its wall.
    if (isShowing && !searching && !needsLegacyWall) return;
    const control = new AbortController();
    let live = true;
    void (async () => {
      try {
        const answer = await api.listSessionGroups(root, control.signal, groupArchived, bandWindow);
        if (live) take(answer);
      } catch {
        // A project whose groups cannot be read paints as an ungrouped one. Nothing
        // else in this band depends on them, and an unreachable machine is said once,
        // by its own band.
      }
    })();
    return () => {
      live = false;
      control.abort();
    };
  }, [
    conn, root, isVisible, groupArchived, bandWindow, bandOffset, getClient, groupsRead, reads,
    noteRefresh, isShowing, searching, matching, needsLegacyWall,
  ]);
  useEffect(() => {
    if (
      groupsReady?.view !== groupArchived ||
      groupsReady.offset !== bandOffset ||
      groupsReady.read !== groupsRead ||
      matchedRows === null
    ) return;
    setPresentedGroups((current) =>
      current?.view === groupArchived &&
      current.offset === bandOffset &&
      current.groups === groups &&
      current.rows === matchedRows &&
      current.rest === matchedRest
        ? current
        : { view: groupArchived, offset: bandOffset, groups, rows: matchedRows, rest: matchedRest },
    );
  }, [groupsReady, groupsRead, groupArchived, bandOffset, groups, matchedRows, matchedRest]);
  // A band for every group on this page of the wall. A group only a ROW names is not
  // painted under a stand-in name while this device reads it: the row waits for the
  // band that names it (`askedForGroup` below).
  const bands = useMemo<GroupBandView[]>(
    () =>
      shownGroups
        .map((group) => ({
          id: group.id,
          name: group.name,
          color: group.color,
          count: group.session_count,
          archived: groupArchive?.id === group.id ? groupArchive.archived : group.archived_at != null,
        }))
        // A REVEAL PAINTS THE ARCHIVE'S OWN BANDS AND NOTHING ELSE. A session archived inside
        // a group that is still active belongs to THAT group's reveal, not to a band here.
        .filter((group) => group.archived === isGroupRevealing),
    [shownGroups, isGroupRevealing, groupArchive],
  );
  // A deleted, archived or new group moves the bands and sessions below it. They slide to
  // their new places instead of jumping there.
  useListMotion(rowsRef, bands.map((band) => band.id));
  // Both sides of the project header count the sets currently on display.
  const visibleCount = total + groupSessionTotal;
  // A ROW WEARS ITS GROUP'S COLOUR, NEVER A COPY OF IT. The rail down a row and the band
  // over it read the SAME group, so a recolour lands on both in the same paint.
  // Reported in this Vis session with a screenshot (paraphrased: choosing a colour changed
  // some of the rows and left the others alone) — the rows were painting a copy stamped on
  // them when the gateway read them, which a later recolour could not reach.
  const groupById = useMemo(
    () => new Map(shownGroups.map((group) => [group.id, group])),
    [shownGroups],
  );
  // WHERE EACH ROW IS FILED, AND WHICH OF THE TWO SETS IT IS IN. A group's rows stay
  // CONTIGUOUS under its own name, and a filed row is NOT in the list below the bands —
  // which keeps the project's own order. It is the shape the TUI's navigator paints
  // (`tui/dialogs`), so one list is not two different pictures.
  const filed = useMemo(() => {
    const banded = new Set(bands.map((band) => band.id));
    const byGroup = new Map<string, Session[]>();
    const statuses = new Map<string, GroupStatusCounts>(
      bands.map((band) => [band.id, { awaiting: 0, live: 0, stopped: 0, unread: 0 }]),
    );
    const loose: Session[] = [];
    // The groups rows name that this page of the wall does not hold.
    const unread = new Set<string>();
    const seen = new Set<string>();
    // The shelves first, then the page: a row the reader just filed is on both until
    // the next poll lands, and it belongs to its band either way.
    for (const session of painted) {
      if (seen.has(session.id)) continue;
      seen.add(session.id);
      const gid = typeof session.group_id === 'string' ? session.group_id : '';
      if (banded.has(gid)) {
        const held = byGroup.get(gid);
        if (held) held.push(session);
        else byGroup.set(gid, [session]);
        // Count complete, deduplicated group rows, not the loose page or expanded rows.
        const counts = statuses.get(gid)!;
        if (!sessionIsArchived(session) && groupById.get(gid)?.archived_at == null) {
          if (sessionNeedsInput(session)) counts.awaiting += 1;
          else if (sessionIsLive(session)) counts.live += 1;
          const key = sessionRowKey(conn, session.id);
          if (key !== openRow && unreadAfterVisit(session, readFloors?.get(key)) > 0) {
            if (sessionWasStopped(session)) counts.stopped += 1;
            else counts.unread += 1;
          }
        }
        continue;
      }
      // Only the live wall can miss a group: a group is made live. On the archived wall a
      // row filed under a live group is expected, and asking again finds no band for it.
      if (gid !== '' && !groupById.has(gid) && groupArchived === 'exclude') unread.add(gid);
      // A FILED ROW WAITS FOR ITS BAND rather than standing under a name nobody gave it.
      // A run parked on the reader is never held back: it is said among the loose ones.
      if (gid === '' || sessionNeedsInput(session)) loose.push(session);
    }
    // The rows a shelf limit kept on the gateway count with the rows this band holds.
    const rest = new Map<string, ShelfRest>();
    if (!searching && presentedGroups?.view === groupArchived) {
      for (const part of presentedGroups.rest) {
        if (!banded.has(part.group_id)) continue;
        rest.set(part.group_id, part);
        if (groupById.get(part.group_id)?.archived_at != null) continue;
        const counts = statuses.get(part.group_id)!;
        counts.awaiting += part.awaiting;
        counts.live += part.live;
        counts.stopped += part.stopped;
        counts.unread += part.unread;
      }
    }
    return { byGroup, statuses, loose, unread, rest };
  }, [painted, bands, groupById, conn, openRow, readFloors, searching, presentedGroups, groupArchived]);
  // A ROW CAN NAME A GROUP THIS DEVICE HAS NOT READ: it was made on another client after
  // this page of the wall was read. Ask for the groups again ONCE per such id, and only
  // after the reads under way have answered: asking while they were still out cancelled
  // the very reads that were bringing the names.
  const askedForGroup = useRef(new Set<string>());
  const isPictured =
    groupsReady?.view === groupArchived &&
    groupsReady.offset === bandOffset &&
    groupsReady.read === groupsRead &&
    presentedGroups?.groups === groups &&
    presentedGroups.rows === matchedRows;
  useEffect(() => {
    if (!isPictured) return;
    let missing = false;
    for (const gid of filed.unread) {
      if (askedForGroup.current.has(gid)) continue;
      askedForGroup.current.add(gid);
      missing = true;
    }
    if (missing) setGroupsRead((read) => read + 1);
  }, [filed, isPictured]);
  // A GROUP FOLDS ON ITS OWN, out of the store the project's fold lives in, so a band
  // this reader shut stays shut on the next screen. A group nobody shut is open: a
  // name and a count with nothing under them say less than the rows do.
  const [groupFolds, setGroupFolds] = useState<Record<string, boolean>>({});
  // A GROUP STARTS FOLDED. Opening a project shows its group names, not every filed row:
  // the reader opens the group they came for. A fold the reader chose is kept per device.
  const isGroupOpen = (gid: string) =>
    groupFolds[gid] ?? readProjectFold(groupFoldKey(machineKey(conn), root, gid)) ?? false;
  const foldGroup = (gid: string, open: boolean) => {
    if (!open) {
      // Folding hides only this band's rows; a selection in another band stays put.
      const hidden = new Set((filed.byGroup.get(gid) ?? NO_ROWS).map((row) => row.id));
      setSelection((held) => {
        if (!held || held.scope !== selectionScope) return held;
        if (held.section !== undefined) return held.section === gid ? null : held;
        const remaining = held.ids.filter((id) => !hidden.has(id));
        if (remaining.length === held.ids.length) return held;
        return remaining.length > 0 ? { ...held, ids: remaining } : null;
      });
      if (anchor.current && hidden.has(anchor.current.id)) anchor.current = null;
    }
    writeProjectFold(groupFoldKey(machineKey(conn), root, gid), open);
    setGroupFolds((held) => ({ ...held, [gid]: open }));
  };
  // A range belongs to what this project actually paints, not to rows on another page
  // or a folded shelf. Keep its anchor even though the first plain click opens a session.
  const listed = searching ? painted : filed.loose;
  const groupShelf = (id: string) =>
    shelfRows(nestAgentSessions(filed.byGroup.get(id) ?? NO_ROWS), shelfLimits[id] ?? SHELF_ROWS);
  // Subagent sessions stand under the session that started them, in shift-selection order too.
  const visibleIds = searching
    ? nestAgentSessions(listed).map(({ session }) => session.id)
    : [
        ...bands.flatMap((band) =>
          isGroupOpen(band.id)
            ? nestAgentSessions(filed.byGroup.get(band.id) ?? NO_ROWS).map(({ session }) => session.id)
            : [],
        ),
        ...nestAgentSessions(listed).map(({ session }) => session.id),
      ];
  const selectionScope = JSON.stringify([
    page, groupPage, pageSize, needle, archived, groupArchived, isShowing,
  ]);
  const anchor = useRef<{ id: string; scope: string } | null>(null);
  const clearAnchor = () => { anchor.current = null; };
  const [selection, setSelection] = useState<{
    scope: string;
    ids: string[];
    section?: SelectionSection;
  } | null>(null);
  // Keep the source selection until the batch settles, even if every row has left it.
  const [movingSelection, setMovingSelection] = useState<typeof selection>(null);
  const section = selection?.section;
  const sectionRows = section === null ? nestAgentSessions(listed)
    : section !== undefined && !searching && bands.some((band) => band.id === section) && isGroupOpen(section)
      ? groupShelf(section).shown : [];
  const sectionIds = sectionRows.map(({ session }) => session.id);
  const selectedIds = selection?.scope === selectionScope
    ? (section === undefined ? visibleIds : sectionIds).filter((id) => selection.ids.includes(id))
    : [];
  const selecting = selection?.scope === selectionScope && sectionIds.length > 0 &&
    (selection.ids.length === 0 || selectedIds.length > 0) ? section : undefined;
  const selectedSet = new Set(selectedIds);
  const latestDeleteSelection = useRef<() => boolean>(() => false);
  // A project selection and a session selection never stand together, so one Delete key
  // has one batch to ask about.
  const pickedRoots = picking?.roots ?? NO_ROOTS;
  const hasPicks = pickedRoots.length > 0;
  const clearPicks = () => {
    if (picking && picking.roots.length > 0) picking.setRoots([]);
  };

  const exitSelectMode = () => {
    setSelection(null);
    clearAnchor();
  };
  const togglePick = (id: string) => {
    if (selecting === undefined || !sectionIds.includes(id)) return;
    anchor.current = { id, scope: selectionScope };
    setSelection((held) => {
      if (!held || held.scope !== selectionScope || held.section !== selecting) return held;
      const had = new Set(held.ids);
      const ids = sectionIds.filter((sid) => sid === id ? !had.has(sid) : had.has(sid));
      return ids.length > 0 ? { ...held, ids } : null;
    });
  };
  const sectionSelection: SectionSelection | undefined = selecting === undefined ? undefined : {
    count: selectedIds.length,
    total: sectionIds.length,
    toggleAll: () => {
      if (selectedIds.length > 0) exitSelectMode();
      else setSelection({ scope: selectionScope, section: selecting, ids: sectionIds });
    },
  };

  // A SEARCH PREVIEWS BEFORE IT OPENS. The pane beside the list shows one row's matching
  // messages: a press on another row moves the pane to it, and a press on the row it
  // already shows opens that session. The terminal switcher does the same with its
  // cursor and Enter.
  const previews = (id: string): boolean => {
    if (!preview || previewId === id) return false;
    preview(id);
    return true;
  };
  // Rows of one selectable section, in the order a range runs.
  const sectionIdsOf = (target: SelectionSection): string[] =>
    (target === null ? nestAgentSessions(listed) : groupShelf(target).shown).map(({ session }) => session.id);
  const sectionOf = (id: string): SelectionSection | undefined => {
    if (new Set(sectionIdsOf(null)).has(id)) return null;
    if (searching) return undefined;
    return bands.find((band) => isGroupOpen(band.id) && new Set(sectionIdsOf(band.id)).has(id))?.id;
  };
  // Command (Control off Apple) or Shift on a row starts the same select mode as the
  // menu, in that row's own group or in the loose sessions.
  const onSelectionClick = (id: string, event: MouseEvent<HTMLButtonElement>): boolean => {
    // On Apple hardware Command selects; Control is the row's context-menu gesture.
    const isApple = isIosAppOnMac() || /Mac|iP(ad|hone|od)/.test(navigator.platform || navigator.userAgent);
    const isPointer = hasHardwarePointer();
    if (isPointer && isApple && event.ctrlKey) return true;
    if (!isPointer || !((isApple ? event.metaKey : event.ctrlKey) || event.shiftKey)) {
      anchor.current = { id, scope: selectionScope };
      if (selecting === undefined) setSelection(null);
      return previews(id);
    }
    event.preventDefault();
    clearPicks();
    const target = sectionOf(id);
    if (target === undefined) return true;
    const ids = sectionIdsOf(target);
    const inSection = new Set(ids);
    const held = selection?.scope === selectionScope && selection.section === target
      ? selection.ids.filter((sid) => inSection.has(sid))
      : [];
    let next: string[];
    if (event.shiftKey) {
      const start = anchor.current?.scope === selectionScope ? ids.indexOf(anchor.current.id) : -1;
      const end = ids.indexOf(id);
      const from = start < 0 ? end : start;
      if (start < 0) anchor.current = { id, scope: selectionScope };
      next = ids.slice(Math.min(from, end), Math.max(from, end) + 1);
    } else {
      anchor.current = { id, scope: selectionScope };
      next = held.includes(id) ? held.filter((sid) => sid !== id) : [...held, id];
    }
    const picked = new Set(next);
    setSelection(next.length > 0
      ? { scope: selectionScope, section: target, ids: ids.filter((sid) => picked.has(sid)) }
      : null);
    return true;
  };
  // `SessionRow` is memoized, and a closure made per row per render re-rendered every row
  // whenever this list rendered. Rows share one handler for the life of the list, which
  // runs this render's selection through a ref.
  const latestSelectionClick = useRef(onSelectionClick);
  const latestPick = useRef(togglePick);
  const latestSelectedIds = useRef(selectedIds);
  const latestPainted = useRef(painted);
  const latestBatchDelete = useRef<(ids: string[], target: GatewayConn) => boolean>(() => false);
  // One confirm on the first selected row deletes every selected session. It stands the
  // height of every selected row, and the other selected rows step aside while it asks.
  const requestBatchDelete = (ids: string[], target: GatewayConn): boolean => {
    const first = latestPainted.current.find((session) => session.id === ids[0]);
    if (!first) return false;
    const heights = Object.fromEntries(
      ids.map((id) => [
        id,
        document.querySelector<HTMLElement>(`[data-session-row="${id}"]`)?.clientHeight ?? 0,
      ]),
    );
    rowActions.commands.requestDelete(first, target, ids, heights);
    return true;
  };
  const deleteSelection = (): boolean => {
    if (selectedIds.length === 0 || !requestBatchDelete(selectedIds, conn)) return false;
    if (selecting !== undefined) exitSelectMode();
    return true;
  };
  useLayoutEffect(() => {
    latestSelectionClick.current = onSelectionClick;
    latestPick.current = togglePick;
    latestSelectedIds.current = selectedIds;
    latestPainted.current = painted;
    latestDeleteSelection.current = deleteSelection;
    latestBatchDelete.current = requestBatchDelete;
  });
  useEffect(() => {
    if (!hasPicks) return;
    setSelection(null);
    clearAnchor();
  }, [hasPicks]);
  useEffect(() => {
    if (selecting === undefined && selectedIds.length === 0) return;
    const onKey = (event: KeyboardEvent) => {
      if (event.key === 'Escape') {
        event.preventDefault();
        setSelection(null);
        clearAnchor();
        return;
      }
      // Delete, or the Mac delete key (Backspace), asks to delete the whole selection.
      // A key typed into a field still edits that field.
      if (event.key !== 'Delete' && event.key !== 'Backspace') return;
      if (event.metaKey || event.ctrlKey || event.altKey) return;
      if (isKeyboardInputElement(event.target as Element | null)) return;
      if (latestDeleteSelection.current()) event.preventDefault();
    };
    window.addEventListener('keydown', onKey);
    return () => window.removeEventListener('keydown', onKey);
  }, [selecting, selectedIds.length]);
  const [onRowPick] = useState(() => (id: string) => latestPick.current(id));
  const [onRowSelectionClick] = useState(
    () => (id: string, event: MouseEvent<HTMLButtonElement>) => latestSelectionClick.current(id, event),
  );
  // Group names edit in their bands; the sheet holds only actions that need a choice.
  const [renamingGroupId, setRenamingGroupId] = useState<string | null>(null);
  const [settingsTarget, setSettingsTarget] = useState<SettingsTarget | null>(null);
  const [menu, setMenu] = useState<{
    at: MenuPosition;
    anchor: AnchorBox;
    point?: { x: number; y: number };
    step: MenuStep;
  } | null>(null);
  const bulkMenu = menu?.step.kind === 'bulk' || menu?.step.kind === 'bulk-move' ? menu.step : null;
  const isBulkMenu = bulkMenu !== null;
  // A section whose rows left (a fold, a page, a search) ends its select mode and its menu.
  // Both settle in this render, so the stale section never paints.
  if (section !== undefined && selecting === undefined && selection !== movingSelection) setSelection(null);
  if (bulkMenu && bulkMenu.section !== selecting) setMenu(null);
  const startSelectMode = (target: SelectionSection) => {
    clearPicks();
    clearAnchor();
    if (target !== null && !isGroupOpen(target)) foldGroup(target, true);
    setSelection({ scope: selectionScope, section: target, ids: [] });
    setMenu(null);
  };
  const runBulk = (act: (ids: string[]) => void) => {
    if (selecting === undefined || selectedIds.length === 0) return;
    exitSelectMode();
    setMenu(null);
    act(selectedIds);
  };
  const [typed, setTyped] = useState('');
  const [failure, setFailure] = useState<string | null>(null);
  const [isBusy, setIsBusy] = useState(false);
  const [isRenamingProject, setIsRenamingProject] = useState(false);
  const openMenu = useCallback((anchor: HTMLElement, step: MenuStep, point?: { x: number; y: number }) => {
    const box = anchor.getBoundingClientRect();
    const at = menuPosition(point ? pointerAnchor(point, MENU_WIDTH) : box, MENU_WIDTH);
    if (!at) return;
    setFailure(null);
    setMenu({ at, anchor: box, point, step });
  }, []);
  const goTo = (step: MenuStep) => {
    setFailure(null);
    setMenu((held) => (held ? { ...held, step } : held));
  };
  // ESCAPE BELONGS TO THE OPEN MENU. The key closes the menu before a listener under it
  // reads it. A bulk menu and its select mode close together.
  const isMenuOpen = menu !== null;
  useEffect(() => {
    if (!isMenuOpen || isBusy) return;
    const onKey = (event: KeyboardEvent) => {
      if (event.key !== 'Escape') return;
      event.preventDefault();
      event.stopPropagation();
      setMenu(null);
      if (isBulkMenu) setSelection(null);
    };
    window.addEventListener('keydown', onKey, true);
    return () => window.removeEventListener('keydown', onKey, true);
  }, [isMenuOpen, isBusy, isBulkMenu]);
  // A refused action stays in its sheet. A name collision and a busy member are
  // different 409s: archiving the whole shelf must explain why it stayed put.
  const attempt = async (act: () => Promise<unknown>, next: MenuStep | 'close') => {
    setIsBusy(true);
    setFailure(null);
    try {
      await act();
      setGroupsRead((count) => count + 1);
      if (next === 'close') setMenu(null);
      else goTo(next);
    } catch (failed) {
      const errorType =
        failed instanceof GatewayError
          ? (failed.body as { error?: { type?: string } } | null)?.error?.type
          : null;
      setFailure(
        errorType === 'session-busy'
          ? 'A session in this group is still active. Archive it once its turn is done.'
          : failed instanceof GatewayError && failed.status === 409
            ? 'This project already has a group with that name.'
            : 'That did not reach the machine. Try again.',
      );
    }
    setIsBusy(false);
  };
  // Deleting a group answers what becomes of its sessions; the menu returns to its root.
  const deleteGroup = (id: string, sessions: 'detach' | 'with-sessions') =>
    void attempt(async () => {
      const { detached, deleted } = await getClient(conn).deleteSessionGroup(id, sessions);
      setRefiled((kept) => {
        const next = new Map(kept);
        for (const sid of [...detached, ...deleted]) next.delete(sid);
        return next;
      });
    }, { kind: 'root' });
  // ARCHIVE ALL ASKS FIRST (#387). A dry run of the same scope gives the count: under a query
  // the rows that it matched, otherwise this project's sessions outside a group. The gateway
  // never archives a working session; the sheet says how many stay.
  const archiveAll = async (ids?: string[], preview?: string[]) => {
    const dryRun = preview === undefined;
    if (preview) setPendingBulk(new Set(preview));
    setIsBusy(true);
    setFailure(null);
    const scope = ids ? { ids } : { root, loose: true };
    await (async () => {
      try {
        const done = await getClient(conn).archiveSessions(scope, dryRun);
        if (dryRun) {
          goTo({ kind: 'archive-all', ids, preview: done.archived, working: done.working.length });
          return;
        }
        // Hold the rows as archived until the list reads them again, as one row's Archive does.
        const gone = new Set(done.archived);
        const at = Date.now();
        setRefiled((held) => {
          const next = new Map(held);
          for (const row of [...sessions, ...painted]) {
            if (gone.has(row.id)) next.set(row.id, { ...row, archived_at: at });
          }
          return next;
        });
        setGroupsRead((read) => read + 1);
        if (done.working.length > 0) {
          goTo({ kind: 'archived-all', archived: done.archived.length, working: done.working.length });
        } else {
          setMenu(null);
        }
      } catch {
        setFailure('That did not reach the machine. Try again.');
      }
    })().finally(() => {
      setPendingBulk(null);
      setIsBusy(false);
    });
  };
  // A project's verbs run on the screen that holds its machine. A refusal stays in this
  // sheet; a partial delete says how many sessions stayed.
  const runProject = async (act: () => Promise<void>) => {
    setIsBusy(true);
    setFailure(null);
    try {
      await act();
      setMenu(null);
    } catch (failed) {
      const errorType =
        failed instanceof GatewayError
          ? (failed.body as { error?: { type?: string } } | null)?.error?.type
          : null;
      setFailure(
        errorType === 'session-busy'
          ? 'A session in this project is still active. Try again once its turn is done.'
          : failed instanceof Error && !(failed instanceof GatewayError) && failed.message
            ? failed.message
            : 'That did not reach the machine. Try again.',
      );
    }
    setIsBusy(false);
  };
  // SELECTING PROJECTS. Shift or Command (Control off Apple) on the header selects it like a
  // session row; a plain click folds it and ends the selection. Delete asks once, on the
  // header of the first selected project, for every selected project.
  const isPicked = pickedRoots.includes(root);
  const isPickLead = isPicked && pickedRoots[0] === root;
  const batch =
    isPicked && picking && pickedRoots.length > 1
      ? picking.groups.filter((one) => pickedRoots.includes(one.root))
      : null;
  const onPickClick = (event: MouseEvent<HTMLButtonElement>): boolean => {
    if (!picking || !projectActions || !hasHardwarePointer()) return false;
    const isApple = isIosAppOnMac() || /Mac|iP(ad|hone|od)/.test(navigator.platform || navigator.userAgent);
    if (isApple && event.ctrlKey) return true;
    const order = picking.groups.map((one) => one.root);
    if ((isApple ? event.metaKey : event.ctrlKey) && !event.shiftKey) {
      event.preventDefault();
      picking.setAnchor(root);
      const next = new Set(picking.roots);
      if (next.has(root)) next.delete(root);
      else next.add(root);
      picking.setRoots(order.filter((one) => next.has(one)));
      return true;
    }
    if (event.shiftKey) {
      event.preventDefault();
      const end = order.indexOf(root);
      if (end < 0) return true;
      const first = picking.readAnchor();
      const start = first ? order.indexOf(first) : -1;
      const from = start < 0 ? end : start;
      if (start < 0) picking.setAnchor(root);
      picking.setRoots(order.slice(Math.min(from, end), Math.max(from, end) + 1));
      return true;
    }
    picking.setAnchor(root);
    clearPicks();
    return false;
  };
  // The confirm stands on this header, so this project goes last: a refusal keeps it,
  // its note and the other refused projects selected, and Yes retries only those.
  const removePicked = async (picked: readonly ProjectGroupView[]) => {
    if (!projectActions || !picking) return;
    const kept: string[] = [];
    for (const other of picked.filter((one) => one.root !== root)) {
      try {
        await projectActions.remove(conn, other);
      } catch {
        kept.push(other.root);
      }
    }
    if (kept.length > 0) {
      picking.setRoots(picking.groups.map((one) => one.root).filter((one) => one === root || kept.includes(one)));
      throw new Error(`${kept.length} of ${picked.length} projects could not be deleted.`);
    }
    await projectActions.remove(conn, group);
    picking.setRoots([]);
  };
  const sectionRef = useRef<HTMLElement>(null);
  const latestAskPicked = useRef<() => void>(() => {});
  useLayoutEffect(() => {
    latestAskPicked.current = () => {
      const header = sectionRef.current?.querySelector<HTMLElement>('header');
      if (header) openMenu(header, { kind: 'drop-project' });
    };
  });
  useEffect(() => {
    if (!isPickLead || !picking) return;
    const onKey = (event: KeyboardEvent) => {
      if (event.key === 'Escape') {
        event.preventDefault();
        picking.setRoots([]);
        picking.setAnchor(null);
        return;
      }
      // Delete, or the Mac delete key (Backspace). A key typed into a field still edits it.
      if (event.key !== 'Delete' && event.key !== 'Backspace') return;
      if (event.metaKey || event.ctrlKey || event.altKey) return;
      if (isKeyboardInputElement(event.target as Element | null)) return;
      event.preventDefault();
      latestAskPicked.current();
    };
    window.addEventListener('keydown', onKey);
    return () => window.removeEventListener('keydown', onKey);
  }, [isPickLead, picking]);
  // Overlay only the destination. On refusal the latest row (including live updates) wins.
  const filing = useRef(new Set<string>());
  const assignGroup = useCallback(
    async (session: Session, gid: string | null) => {
      const id = session.id;
      if (filing.current.has(id)) throw new Error('Already moving this session.');
      filing.current.add(id);
      setPendingMoves((held) => new Map(held).set(id, gid));
      try {
        const moved = await getClient(conn).assignSessionGroup(id, gid);
        setRefiled((held) => new Map(held).set(id, moved));
      } finally {
        filing.current.delete(id);
        setPendingMoves((held) => {
          const next = new Map(held);
          next.delete(id);
          return next;
        });
      }
    },
    [conn, getClient],
  );
  // A row's Archive applies to the whole selection.
  const putAway = rowActions.commands.archive;
  const putAwaySession = putAway ? async (session: Session, rowConn: GatewayConn, away: boolean) => {
    setPendingArchives((ids) => new Set(ids).add(session.id));
    try {
      const moved = await putAway(session, rowConn, away);
      setRefiled((held) => new Map(held).set(moved.id, moved));
      return moved;
    } finally {
      setPendingArchives((ids) => {
        const next = new Set(ids);
        next.delete(session.id);
        return next;
      });
    }
  } : undefined;
  const archiveSelected = putAwaySession ? async (session: Session, rowConn: GatewayConn, away: boolean) => {
    const held = latestSelectedIds.current;
    const others = held.length > 1 && held.includes(session.id)
      ? latestPainted.current.filter(
          (row) => row.id !== session.id && held.includes(row.id) && sessionIsArchived(row) !== away,
        )
      : [];
    // An archive changes the project's page and its count (#387). Read both again after the
    // batch, also after a refusal, so that the rows below move up without a poll.
    return (async () => {
      setDropFailure(null);
      const results = await Promise.allSettled(
        [session, ...others].map((row) => putAwaySession(row, rowConn, away)),
      );
      const failed = results.filter((result) => result.status === 'rejected').length;
      const first = results[0];
      if (failed > 0) {
        const verb = away ? 'archived' : 'unarchived';
        const message = results.length === 1 && first.status === 'rejected'
          ? archiveRefusal(first.reason, !away)
          : `${failed} of ${results.length} sessions could not be ${verb}.`;
        // The row that opened the menu may no longer be mounted.
        if (!searching || first.status === 'fulfilled') setDropFailure(message);
        throw new Error(message);
      }
      if (first.status === 'rejected') throw first.reason;
      return first.value;
    })().finally(() => {
      setGroupsRead((read) => read + 1);
    });
  } : undefined;
  // The row's Move action opens the same anchored popup on a phone and a desktop.
  const [moveMenu, setMoveMenu] = useState<{ id: string; at: MenuPosition } | null>(null);
  const [moveFailure, setMoveFailure] = useState<string | null>(null);
  const [moveBusy, setMoveBusy] = useState(false);
  const moving = useRef(false);
  // Keep the popup outside the moving row so a refusal can offer the same choices.
  const moveSource = moveMenu && (rows.find((row) => row.id === moveMenu.id) ??
    shelved.find((row) => row.id === moveMenu.id));
  const moveChoicesRef = useRef<HTMLDivElement>(null);
  useEffect(() => {
    if (moveMenu) moveChoicesRef.current?.querySelector('button')?.focus();
  }, [moveMenu]);
  const moveSession = async (session: Session, gid: string | null) => {
    if (moving.current) return;
    moving.current = true;
    setMoveBusy(true);
    setMoveFailure(null);
    try {
      await assignGroup(session, gid);
      setGroupsRead((read) => read + 1);
      setMoveMenu(null);
    } catch {
      setMoveFailure('That did not reach the machine. Try again.');
      requestAnimationFrame(() => moveChoicesRef.current?.querySelector('button')?.focus());
    }
    moving.current = false;
    setMoveBusy(false);
  };
  // One session's row, wherever it stands: inside a group's area, or under the
  // project itself with everything nobody filed. A drop onto either area runs the
  // same filing verb as the row's `Move...` action.
  const [dropFailure, setDropFailure] = useState<string | null>(null);
  const dropping = useRef(false);
  const archiveBulk = async (ids: string[]) => {
    if (!putAwaySession) return;
    const chosen = new Set(ids);
    const rows = painted.filter((row) => chosen.has(row.id) && !sessionIsArchived(row));
    setDropFailure(null);
    const results = await Promise.allSettled(rows.map((row) => putAwaySession(row, conn, true)));
    const failed = results.filter((result) => result.status === 'rejected').length;
    if (rows.length > 0) setGroupsRead((read) => read + 1);
    if (failed > 0) setDropFailure(`${failed} of ${rows.length} sessions could not be archived. Try again.`);
  };
  const dropSessions = async (ids: string[], gid: string | null) => {
    if (dropping.current) return;
    const known = new Map(painted.map((session) => [session.id, session]));
    // A project takes its own visible sessions, never foreign ids or rows from a stale page.
    if (ids.some((id) => !known.has(id))) return;
    const unique = [...new Set(ids)];
    const moving = unique
      .map((id) => known.get(id)!)
      .filter((session) => (session.group_id ?? null) !== gid);
    if (moving.length === 0) return;
    dropping.current = true;
    setMovingSelection(selection);
    setDropFailure(null);
    const completed = new Set(unique.filter((id) => (known.get(id)!.group_id ?? null) === gid));
    await (async () => {
      const results = await Promise.allSettled(moving.map((session) => assignGroup(session, gid)));
      results.forEach((result, index) => {
        if (result.status === 'fulfilled') completed.add(moving[index].id);
      });
      const failed = unique.length - completed.size;
      // Keep a successful visible move selected. A partial failure keeps only the
      // failed rows for retry; a closed destination cannot display moved rows.
      const targetOpen = gid === null || isGroupOpen(gid);
      // A whole move keeps its rows selected in the section they moved to.
      if (completed.size > 0 && failed === 0 && targetOpen) {
        setSelection((held) =>
          held && held === selection && held.scope === selectionScope && held.section !== undefined ? { ...held, section: gid } : held,
        );
      }
      if (completed.size > 0 && (failed > 0 || !targetOpen)) {
        setSelection((held) => {
          if (!held || held !== selection || held.scope !== selectionScope) return held;
          const remaining = held.ids.filter((id) => !completed.has(id));
          return remaining.length > 0 ? { ...held, ids: remaining } : null;
        });
      }
      if (completed.size > unique.length - moving.length) setGroupsRead((read) => read + 1);
      if (failed > 0)
        setDropFailure(`${failed} of ${moving.length} sessions could not be moved. Try again.`);
    })().finally(() => {
      setMovingSelection(null);
      dropping.current = false;
    });
  };
  const retainTranscript = useCallback(
    (rowConn: GatewayConn, session: Session) => getClient(rowConn).retainTranscript(session),
    [getClient],
  );
  // A fold that closes unmounts its rows, and that releases what they hold. Keying `retain` on
  // the fold gave every row new commands, so a collapse rendered each row once more first.
  const retain = isVisible ? retainTranscript : undefined;
  // A row's own Delete inside a held selection asks for the whole selection.
  const requestDelete = (session: Session, target: GatewayConn) => {
    const held = latestSelectedIds.current;
    if (held.length > 1 && held.includes(session.id) && latestBatchDelete.current(held, target)) return;
    rowActions.commands.requestDelete(session, target);
  };
  // Rows keep their handlers across paging and folds, even without the compiler.
  const archiveRef = useRef(archiveSelected);
  const deleteRef = useRef(requestDelete);
  useLayoutEffect(() => {
    archiveRef.current = archiveSelected;
    deleteRef.current = requestDelete;
  });
  const [deleteRow] = useState(
    () => (session: Session, target: GatewayConn) => deleteRef.current(session, target),
  );
  const [archiveRow] = useState(
    () => async (session: Session, target: GatewayConn, away: boolean) => {
      const archive = archiveRef.current;
      if (!archive) return session;
      return archive(session, target, away);
    },
  );
  const archiveSession = putAway ? archiveRow : undefined;
  const renameRow = useCallback(
    async (session: Session, rowConn: GatewayConn, title: string) => {
      await rowActions.commands.rename(session, rowConn, title);
      setRetitled((held) => new Map(held).set(session.id, { from: session.title, to: title }));
    },
    [rowActions.commands],
  );
  // The row's own verb opens an anchored popup only when there is a group to choose.
  const rowCommands = useMemo<SessionRowCommands>(
    () => ({
      ...rowActions.commands,
      requestDelete: deleteRow,
      rename: renameRow,
      archive: archiveSession,
      retain,
      ...(bands.length > 0 && {
        moveToGroup: (session: Session, _conn: GatewayConn, anchor: HTMLElement) => {
          if (moving.current) return;
          const at = menuPosition(anchor.getBoundingClientRect(), MENU_WIDTH);
          if (!at) return;
          setMoveFailure(null);
          setMoveMenu((held) => (held?.id === session.id ? null : { id: session.id, at }));
        },
      }),
    }),
    [archiveSession, bands.length, renameRow, deleteRow, retain, rowActions.commands],
  );
  // The project's only group is the one this row is under, so there is no other
  // destination to choose: Ungroup acts directly. A refused move leaves the row put.
  const ungroupSession = useCallback(
    (session: Session) =>
      void (async () => {
        try {
          setDropFailure(null);
          await assignGroup(session, null);
          setGroupsRead((read) => read + 1);
        } catch {
          setDropFailure('Could not ungroup this session. Try again.');
        }
      })(),
    [assignGroup],
  );
  const soleGroupCommands = useMemo<SessionRowCommands>(
    () => ({
      ...rowActions.commands,
      requestDelete: deleteRow,
      rename: renameRow,
      archive: archiveSession,
      ungroup: ungroupSession,
      retain,
    }),
    [archiveSession, renameRow, deleteRow, retain, rowActions.commands, ungroupSession],
  );
  const row = (session: Session) => {
    const pending = pendingDeleteId === session.id;
    // Nowhere to move it: this project has ONE group and the row is filed under it.
    const soleGroup = bands.length === 1 && bands[0].id === session.group_id;
    const target = rowActions.deletion.target;
    // A batch confirm stands on its first row; the other rows it deletes step aside.
    if (
      target?.ids?.includes(session.id) &&
      !pending &&
      machineKey(target.conn) === machineKey(conn)
    ) {
      return null;
    }
    const height = pending
      ? target?.ids?.reduce((sum, id) => sum + (target.heights?.[id] ?? 0), 0)
      : undefined;
    const deletion: SessionRowDeletion = pending
      ? {
          isBusy: rowActions.deletion.isBusy,
          count: target?.ids?.length,
          height: height || undefined,
          error: rowActions.deletion.error,
          confirm: rowActions.deletion.confirm,
          cancel: rowActions.deletion.cancel,
        }
      : null;
    const isMoving = moveMenu?.id === session.id;
    const isPicking = selecting !== undefined && sectionIds.includes(session.id);
    return (
      <SessionRow
        key={session.id}
        session={session}
        paper="panel"
        group={groupById.get(typeof session.group_id === 'string' ? session.group_id : '') ?? null}
        draft={drafts[draftMessageKey(base, session.id)] ?? EMPTY_DRAFT_MESSAGE}
        conn={conn}
        isPreviewed={previewId === session.id}
        needle={needle}
        commands={soleGroup ? soleGroupCommands : rowCommands}
        deletion={deletion}
        isOpen={openRow !== null && openRow === sessionRowKey(conn, session.id)}
        seenAnswers={readFloors?.get(sessionRowKey(conn, session.id))}
        isSelected={selectedSet.has(session.id)}
        onPick={isPicking ? onRowPick : undefined}
        onSelectionClick={onRowSelectionClick}
        dragIds={selectedSet.has(session.id) ? selectedIds : undefined}
        isDraggable={(!isPicking || hasHardwarePointer()) && !isMoving && (session.group_id ? !isGroupRevealing : !isSessionRevealing)}
      />
    );
  };
  // A subagent row steps in under its parent; the rule on its left edge joins the team.
  const nestedRow = ({ session, depth }: NestedSession) =>
    depth === 0 ? row(session) : (
      <div key={session.id} style={{ paddingLeft: `${depth}rem` }} className="border-l border-edge" data-agent-depth={depth}>
        {row(session)}
      </div>
    );

  const pager =
    pageCount > 1 ? (
      <Pager
        page={shownPage}
        pageCount={pageCount}
        onPage={goToPage}
        label={`${project} sessions`}
      />
    ) : null;

  // The archived bands' own steps, over the set they move. The live wall, and an archive
  // that fits on one page, show none of this (`Pager`).
  const groupPager =
    groupPageCount > 1 ? (
      <Pager
        page={shownGroupPage}
        pageCount={groupPageCount}
        onPage={setGroupPage}
        label={`${project} groups`}
      />
    ) : null;
  // Use the same open command as a row. The gateway's count covers the whole project,
  // so a run outside the loaded window must remain reachable from a collapsed band.
  const running = Math.max(0, tally.live - (tally.awaiting ?? 0));
  const [isOpeningLive, setIsOpeningLive] = useState(false);
  const [liveFailure, setLiveFailure] = useState<string | null>(null);
  const liveRequest = useRef<AbortController | null>(null);
  useEffect(
    () => () => liveRequest.current?.abort(),
    [conn, root, isVisible, isGroupRevealing, isSessionRevealing],
  );
  const openLive = async () => {
    if (liveRequest.current) return;
    setLiveFailure(null);
    const held = liveRuns(sessions);
    if (held.length >= running && held[0]) {
      void rowActions.commands.open(conn, held[0].id);
      return;
    }

    const control = new AbortController();
    liveRequest.current = control;
    setIsOpeningLive(true);
    const findLive = async () => {
      const api = getClient(conn);
      const windows: ProjectWindows = new Map();
      const found = new Map<string, Session>();
      const visited = new Set<string>();
      let after = '';
      do {
        visited.add(after);
        const answer = await api.listProjectPage(root, 100, after, windows, control.signal);
        if (control.signal.aborted) return;
        // Without a band window, the sidecar includes every group's rows too.
        for (const row of liveRuns([...answer.rows, ...answer.grouped])) found.set(row.id, row);
        after = answer.nextCursor;
      } while (found.size < running && after && !visited.has(after));
      return liveRuns(found.values())[0];
    };
    await (async () => {
      try {
        const target = await findLive();
        if (control.signal.aborted) return;
        if (target) void rowActions.commands.open(conn, target.id);
        else setLiveFailure('No sessions are running in this project now.');
      } catch {
        if (!control.signal.aborted) setLiveFailure('Could not open the live session. Try again.');
      }
    })().finally(() => {
      if (liveRequest.current === control) {
        liveRequest.current = null;
        setIsOpeningLive(false);
      }
    });
  };

  const counts = (
    <>
      {/* Archive choices can differ; count the two sets currently in view. */}
      <HeaderTally
        count={isGroupRevealing || isSessionRevealing ? visibleCount : tally.count}
        unit="session"
      />
      {isGroupRevealing || isSessionRevealing ? (
        <span className="inline-flex items-center gap-1 whitespace-nowrap mouse:gap-2">
          <span aria-hidden="true">·</span>
          <span className="font-bold">
            {isGroupRevealing && isSessionRevealing ? 'ARCHIVED' : 'MIXED VIEWS'}
          </span>
        </span>
      ) : (
        <ProjectStatusCounts
          live={tally.live}
          awaiting={tally.awaiting}
          stopped={tally.stopped}
          unread={tally.unread}
          isAfterTotal
          renderLive={(label) => (
            <Button
              variant="link-tally"
              className="pointer-events-auto relative shrink-0 whitespace-nowrap"
              aria-label={
                running === 1
                  ? 'Open the live session'
                  : `Open the newest of ${running} live sessions`
              }
              disabled={isOpeningLive}
              aria-busy={isOpeningLive}
              onClick={() => void openLive()}
            >
              {label}
            </Button>
          )}
        />
      )}
    </>
  );

  // The project paints two sets: groups and loose sessions. A project without groups
  // hides the Groups set; its header menu then creates the first group. A query
  // shows one session set.
  const hasGroups = bands.length > 0;
  const groupView = groupSet(searching, hasGroups, isGroupRevealing, groupPageCount);
  // `listed` was computed above so selection and the rendered list share one order.
  // Each archive answers for its own set, including when the other set has rows.
  const emptyGroups =
    isGroupRevealing &&
    groupsReady?.view === groupArchived &&
    groupsReady.offset === bandOffset &&
    groupTotal === 0 &&
    !hasGroups;
  const emptySessions = isSessionRevealing && paged !== null && listed.length === 0;
  const paintsSets = isShowing;

  return (
    <>
      {/* The rail's index finds this band by the two facts that identify it, and the
        only two a jump can be sure of: which machine, and which root. */}
      <section
        ref={sectionRef}
        // Adjacent projects meet at the next header rule, without empty page between them.
        aria-label={`${project} sessions${isPicked ? ', selected' : ''}`}
        data-selected={isPicked || undefined}
        data-machine={machineKey(conn)}
        data-project-root={root}
      >
        {/* The header names the project and nothing else: its folder is a setting of the
            project, changed from this menu, never a second line under the name. */}
        <SectionHeader
          isExpanded={isShowing}
          isSelected={isPicked}
          onContextMenu={(event) => {
            if (!hasHardwarePointer() || event.target instanceof HTMLInputElement) return;
            event.preventDefault();
            openMenu(event.currentTarget, { kind: 'project' }, { x: event.clientX, y: event.clientY });
          }}
        >
          {isRenamingProject && projectActions ? (
            <span className="flex min-w-0 flex-1 items-center pl-4 pr-2 mouse:pr-2.5">
              <span aria-hidden className={`mr-2 ${LIST_MARK}`}>
                <ChevronIcon open={isShowing} className="size-3.5 text-dialog-hint" />
              </span>
              <NameField
                name={project}
                noun="project"
                face="text-body font-bold text-white"
                onRename={(name) => projectActions.rename(conn, group, name)}
                onCancel={() => setIsRenamingProject(false)}
              />
            </span>
          ) : (
            <ProjectCrumb
              name={project}
              counts={counts}
              disclosure={{
                isOpen: isShowing,
                onToggle: (event) => {
                  if (!onPickClick(event)) fold(!isShowing);
                },
                label: `${isShowing ? 'Collapse' : 'Expand'} ${project}`,
              }}
            />
          )}
          <HeaderActions align="center">
            {/* The plus is on the project itself: starting work is never behind a menu. */}
            <Button
              size="icon"
              variant="ghost"
              aria-label={`New session in ${project}`}
              disabled={creating?.at === creationKey(base, root)}
              aria-busy={creating?.at === creationKey(base, root) || undefined}
              onClick={() => void onNewSession(conn, root)}
            >
              {creating?.at === creationKey(base, root)
                ? <LoadingIcon className="size-3.5" />
                : <PlusIcon className="size-3.5" />}
            </Button>
            <Button
              size="icon"
              aria-label={`Actions for ${project}`}
              variant="ghost"
              aria-haspopup="dialog"
              aria-expanded={menu?.step.kind === 'project' || fromProjectMenu(menu?.step)}
              onClick={(event) => openMenu(event.currentTarget, { kind: 'project' })}
            >
              <DotsIcon className="size-3.5" />
            </Button>
          </HeaderActions>
        </SectionHeader>
        {liveFailure && !isGroupRevealing && !isSessionRevealing && (
          <p
            role="alert"
            className="border-b border-edge px-4 py-3 font-mono text-meta text-dialog-hint"
          >
            {liveFailure}
          </p>
        )}
        {dropFailure && (
          <p role="alert" className="border-b border-edge px-4 py-3 font-mono text-meta text-danger">
            {dropFailure}
          </p>
        )}
        {/* Rows own their internal dividers; the wrapper closes the final session. */}
        <CollapsibleContent open={paintsSets}>
          <div
            ref={rowsRef}
            className="bg-set-sessions pb-2"
          >
            {groupView.isPainted && (
              <div>
                {groupView.hasHeader && <SetHeader
                  label="Groups"
                  isArchived={isGroupRevealing}
                  navigation={groupPager}
                  action={
                    <Button
                      size="icon"
                      aria-label={`Actions for groups in ${root}`}
                      variant="ghost"
                      aria-haspopup="dialog"
                      aria-expanded={menu?.step.kind === 'root'}
                      onClick={(event) => openMenu(event.currentTarget, { kind: 'root' })}
                    >
                      <DotsIcon className="size-3.5" />
                    </Button>
                  }
                />}
                {emptyGroups && (
                  <p className="bg-set-groups px-4 py-3 font-mono text-meta text-dialog-hint">
                    No archived groups in this project.
                  </p>
                )}
                {bands.map((band) => {
                  const held = filed.byGroup.get(band.id) ?? NO_ROWS;
                  const isBandOpen = isGroupOpen(band.id);
                  return (
                    <SessionDropArea
                      key={band.id}
                      motionKey={`group:${band.id}`}
                      onDropSession={isGroupRevealing ? undefined : (ids) => void dropSessions(ids, band.id)}
                    >
                      <GroupBand
                        name={band.name}
                        color={band.color}
                        status={filed.statuses.get(band.id)!}
                        isOpen={isBandOpen}
                        isRenaming={renamingGroupId === band.id}
                        selection={selecting === band.id ? sectionSelection : undefined}
                        onToggle={() => foldGroup(band.id, !isBandOpen)}
                        onActions={(anchor, point) => openMenu(anchor, selecting === band.id
                          ? { kind: 'bulk', section: band.id }
                          : { kind: 'group', id: band.id }, point)}
                        onRename={async (name) => {
                          const changed = await getClient(conn).updateSessionGroup(band.id, { name });
                          const rename = (rows: SessionGroup[]) =>
                            rows.map((row) => row.id === changed.id ? changed : row);
                          setGroups(rename);
                          setPresentedGroups((current) => current && { ...current, groups: rename(current.groups) });
                          setGroupsRead((read) => read + 1);
                        }}
                        onCancelRename={() => setRenamingGroupId(null)}
                      />
                      <CollapsibleContent open={isBandOpen}>{() => {
                        const shelf = groupShelf(band.id);
                        // The rows the gateway kept back are hidden as well.
                        const hidden = shelf.hidden + (filed.rest.get(band.id)?.sessions ?? 0);
                        return (<>
                      {shelf.shown.map(nestedRow)}
                      {hidden > 0 && (
                        <LoadMore
                          aria-label={`Show ${Math.min(hidden, SHELF_ROWS)} more sessions in ${band.name}`}
                          onClick={() =>
                            setShelfLimits((limits) => ({
                              ...limits,
                              [band.id]: (limits[band.id] ?? SHELF_ROWS) + SHELF_ROWS,
                            }))
                          }
                        >
                          Show {Math.min(hidden, SHELF_ROWS)} more · {hidden} hidden
                        </LoadMore>
                      )}
                        </>);
                      }}</CollapsibleContent>
                    </SessionDropArea>
                  );
                })}
              </div>
            )}
            <SessionDropArea
              areaRef={sessionSetRef}
              motionKey="sessions"
              minHeight={
                pageCount > 1 && pageFootprint?.layout === pageLayout
                  ? pageFootprint.height
                  : undefined
              }
              onDropSession={
                hasGroups && !isSessionRevealing ? (ids) => void dropSessions(ids, null) : undefined
              }
            >
              {/* A band files into itself; this area takes a session back out. */}
              <SetHeader
                label="Sessions"
                selection={selecting === null ? sectionSelection : undefined}
                isArchived={isSessionRevealing}
                navigation={pager}
                action={
                  <Button
                    size="icon"
                    aria-label={`Actions for sessions in ${root}`}
                    variant="ghost"
                    aria-haspopup="dialog"
                    aria-expanded={menu?.step.kind === 'sessions' || bulkMenu?.section === null}
                    onClick={(event) => openMenu(event.currentTarget, selecting === null
                      ? { kind: 'bulk', section: null }
                      : { kind: 'sessions' })}
                  >
                    <DotsIcon className="size-3.5" />
                  </Button>
                }
              />
              {nestAgentSessions(listed).map(nestedRow)}
              {emptySessions && (
                <p className="px-4 py-3 font-mono text-meta text-dialog-hint">
                  No archived sessions in this project.
                </p>
              )}
            </SessionDropArea>
          </div>
        </CollapsibleContent>
      </section>
      {moveSource && moveMenu && (
        <DropdownMenu open onOpenChange={() => {
          if (!moving.current) setMoveMenu(null);
        }}>
          <DropdownMenuContent
            label={`Move ${rowTitle(moveSource)} to group`}
            at={moveMenu.at}
          >
            <div
              ref={moveChoicesRef}
              onKeyDown={(event) => {
                if (event.key === 'Escape' && !moveBusy) {
                  event.preventDefault();
                  setMoveMenu(null);
                }
              }}
              onBlur={(event) => {
                // Only focus taken by ANOTHER element closes the popup. WebKit never focuses
                // a pressed button, so a press on a choice blurs to nothing before its click
                // lands; the paper around the popup answers presses outside it.
                const next = event.relatedTarget;
                if (!moving.current && next !== null && !event.currentTarget.contains(next)) {
                  setMoveMenu(null);
                }
              }}
            >
              {bands.filter((band) => band.id !== moveSource.group_id).map((band) => (
                <DropdownMenuItem
                  key={band.id}
                  title={band.name}
                  icon={<Swatch color={band.color} />}
                  disabled={moveBusy}
                  onSelect={() => void moveSession(moveSource, band.id)}
                />
              ))}
              {moveSource.group_id && (
                <DropdownMenuItem
                  title="Take out of its group"
                  icon={<ProjectsIcon className="size-3.5" />}
                  disabled={moveBusy}
                  onSelect={() => void moveSession(moveSource, null)}
                />
              )}
              {moveFailure && <p role="status" className="px-3 py-2 font-mono text-meta text-err">{moveFailure}</p>}
            </div>
          </DropdownMenuContent>
        </DropdownMenu>
      )}
      {settingsTarget && <ScopedSettingsScreen key={`${settingsTarget.scope}:${settingsTarget.target_id}`} client={getClient(conn)} target={settingsTarget} onClose={() => setSettingsTarget(null)} />}
      {menu && (
        <DropdownMenu open onOpenChange={() => setMenu(null)}>
        <DropdownMenuContent
          label={
            bulkMenu ? (bulkMenu.section === null ? 'Sessions' : bands.find((band) => band.id === bulkMenu.section)?.name ?? 'Group')
            : menu.step.kind === 'project' || menu.step.kind === 'drop-project'
              ? project
              : `${
                  menu.step.kind === 'sessions' ||
                  menu.step.kind === 'archive-all' ||
                  menu.step.kind === 'archived-all'
                    ? 'Sessions'
                    : 'Groups'
                } in ${project}`
          }
          at={menu.at}
        >
          {(() => {
            const step = menu.step;
            if (step.kind === 'bulk' || step.kind === 'bulk-move') {
              if (step.section !== selecting) return null;
              const choices = bands.filter((band) => band.id !== step.section);
              const hasSelection = selectedIds.length > 0;
              if (step.kind === 'bulk-move') return (
                <>
                  <DropdownMenuItem title="Back" variant="back" onSelect={() => goTo({ kind: 'bulk', section: step.section })} />
                  {choices.map((band) => (
                    <DropdownMenuItem
                      key={band.id}
                      title={band.name}
                      icon={<Swatch color={band.color} />}
                      disabled={!hasSelection}
                      onSelect={() => runBulk((ids) => void dropSessions(ids, band.id))}
                    />
                  ))}
                </>
              );
              return (
                <>
                  <DropdownMenuItem
                    title="Move to group…"
                    icon={<FolderPlusIcon className="size-3.5" />}
                    isNavigation
                    disabled={!hasSelection || choices.length === 0}
                    onSelect={() => goTo({ kind: 'bulk-move', section: step.section })}
                  />
                  {step.section !== null && (
                    <DropdownMenuItem
                      title="Ungroup"
                      icon={<ProjectsIcon className="size-3.5" />}
                      disabled={!hasSelection}
                      onSelect={() => runBulk((ids) => void dropSessions(ids, null))}
                    />
                  )}
                  <DropdownMenuItem
                    title="Archive"
                    icon={<ArchiveIcon className="size-3.5" />}
                    disabled={!hasSelection || !putAwaySession || !painted.some((row) => selectedSet.has(row.id) && !sessionIsArchived(row))}
                    onSelect={() => runBulk((ids) => void archiveBulk(ids))}
                  />
                  <DropdownMenuItem
                    title="Delete"
                    icon={<TrashIcon className="size-3.5" />}
                    variant="destructive"
                    disabled={!hasSelection}
                    onSelect={() => runBulk((ids) => requestBatchDelete(ids, conn))}
                  />
                </>
              );
            }
            // Each set opens its own actions; group rows keep their own verbs.
            if (step.kind === 'root')
              return (
                <>
                  <DropdownMenuItem
                    title="New group"
                    icon={<NewGroupIcon className="size-3.5" />}
                    onSelect={() => {
                      setTyped('');
                      goTo({ kind: 'new' });
                    }}
                  />
                  <DropdownMenuItem
                    title={isGroupRevealed ? 'Hide archived groups' : 'Show archived groups'}
                    icon={<ArchiveIcon className="size-3.5" />}
                    onSelect={() => {
                      revealGroups(!isGroupRevealed);
                      setMenu(null);
                    }}
                  />
                  {failure && <DropdownMenuNote>{failure}</DropdownMenuNote>}
                </>
              );
            if (step.kind === 'sessions')
              return (
                <>
                  <DropdownMenuItem
                    title="New session"
                     icon={<NewSessionIcon className="size-3.5" />}
                    disabled={creating?.at === creationKey(base, root)}
                    onSelect={() => {
                      setMenu(null);
                      void onNewSession(conn, root);
                    }}
                  />
                  <DropdownMenuItem
                    title="Select sessions"
                    icon={<SelectIcon className="size-3.5" />}
                    disabled={listed.length === 0}
                    onSelect={() => startSelectMode(null)}
                  />
                  <DropdownMenuItem
                    title="Import snapshot"
                    note="(.vissnap, or ATIF .json)"
                    icon={<UploadIcon className="size-3.5" />}
                    onSelect={() => {
                      setMenu(null);
                      importSnapshot(conn, root);
                    }}
                  />
                  <DropdownMenuItem
                    title={isSessionRevealed ? 'Hide archived sessions' : 'Show archived sessions'}
                    icon={<ArchiveIcon className="size-3.5" />}
                    onSelect={() => {
                      revealSessions(!isSessionRevealed);
                      setMenu(null);
                    }}
                  />
                  {rowActions.commands.archive && !isSessionRevealing && (
                    <DropdownMenuItem
                      title={searching ? 'Archive all matches' : 'Archive all'}
                      icon={<ArchiveIcon className="size-3.5" />}
                      disabled={isBusy}
                      onSelect={() =>
                        void archiveAll(searching ? sessions.map((session) => session.id) : undefined)
                      }
                    />
                  )}
                  {failure && <DropdownMenuNote>{failure}</DropdownMenuNote>}
                </>
              );
            if (step.kind === 'archive-all') {
              const count = step.preview.length;
              const stay =
                step.working > 0
                  ? `${step.working} working ${step.working === 1 ? 'session stays' : 'sessions stay'} in the list.`
                  : null;
              return (
                <>
                  <DropdownMenuItem
                    title={count > 0 ? 'Keep them' : 'Back'}
                    icon={<ArchiveIcon className="size-3.5" />}
                    disabled={isBusy}
                    onSelect={() => goTo({ kind: 'sessions' })}
                  />
                  {count > 0 ? (
                    <DropdownMenuItem
                      title={isBusy ? 'Archiving...' : `Archive ${count} ${count === 1 ? 'session' : 'sessions'}`}
                      variant="destructive"
                      icon={<ArchiveIcon className="size-3.5" />}
                      disabled={isBusy}
                      onSelect={() => void archiveAll(step.ids, step.preview)}
                    />
                  ) : (
                    <DropdownMenuNote>No sessions to archive.</DropdownMenuNote>
                  )}
                  {stay && <DropdownMenuNote>{stay}</DropdownMenuNote>}
                  {failure && <DropdownMenuNote>{failure}</DropdownMenuNote>}
                </>
              );
            }
            if (step.kind === 'archived-all')
              return (
                <DropdownMenuNote>
                  {`Archived ${step.archived} ${step.archived === 1 ? 'session' : 'sessions'}. `}
                  {`${step.working} working ${step.working === 1 ? 'session stays' : 'sessions stay'} in the list.`}
                </DropdownMenuNote>
              );
            if (step.kind === 'new')
              return (
                <>
                  <NameForm
                    label="Group name"
                    backLabel={newGroupReturn(step, project).label}
                    onBack={() => goTo(newGroupReturn(step, project).back)}
                    value={typed}
                    commit="Create"
                    isBusy={isBusy}
                    onChange={setTyped}
                    onCommit={() =>
                      void attempt(
                        () => getClient(conn).createSessionGroup(root, typed.trim()),
                        newGroupReturn(step, project).next,
                      )
                    }
                  />
                  {failure && <DropdownMenuNote>{failure}</DropdownMenuNote>}
                </>
              );
            // THE PROJECT'S OWN VERBS. Renaming edits the name in its header, like a group's;
            // the folder is chosen in the machine's folder browser; deleting asks first.
            if (step.kind === 'project')
              return (
                <>
                  {projectActions && group.projectId && (
                    <>
                      <DropdownMenuItem
                        title="Rename project"
                        icon={<PencilIcon className="size-3.5" />}
                        onSelect={() => {
                          setMenu(null);
                          setIsRenamingProject(true);
                        }}
                      />
                      <DropdownMenuItem
                        title="Change folder"
                        icon={<ProjectsIcon className="size-3.5" />}
                        onSelect={() => {
                          // Place the wider browser from the same trigger, not the narrower menu's position.
                          const width = PANEL_SIZES.browse.width;
                          const at = menuPosition(
                            menu.point ? pointerAnchor(menu.point, width) : menu.anchor,
                            width,
                          );
                          setMenu(null);
                          if (at) projectActions.move(conn, group, at);
                        }}
                      />
                    </>
                  )}
                  <FirstGroupVerbs
                    isShown={groupView.isInProjectMenu}
                    onNew={() => {
                      setTyped('');
                      goTo({ kind: 'new', from: 'project' });
                    }}
                    onReveal={() => {
                      revealGroups(true);
                      setMenu(null);
                    }}
                  />
                  <DropdownMenuItem
                    title="Copy path"
                    icon={<CopyIcon className="size-3.5" />}
                    onSelect={() =>
                      void navigator.clipboard.writeText(root).then(
                        () => setMenu(null),
                        () => setFailure('Could not copy the project path.'),
                      )
                    }
                  />
                  <DropdownMenuItem title="Settings" icon={<SettingsIcon className="size-3.5" />} onSelect={() => { setMenu(null); setSettingsTarget({ scope: 'project', target_id: root, label: project }); }} />
                  {projectActions && (
                    <DropdownMenuItem
                      title={batch ? `Delete ${batch.length} projects` : 'Delete project'}
                      variant="destructive"
                      icon={<TrashIcon className="size-3.5" />}
                      onSelect={() => goTo({ kind: 'drop-project' })}
                    />
                  )}
                  {failure && <DropdownMenuNote>{failure}</DropdownMenuNote>}
                </>
              );
            if (step.kind === 'drop-project')
              return (
                <>
                  <DropdownMenuItem
                    title={batch ? 'Keep them' : 'Keep the project'}
                    icon={<ProjectsIcon className="size-3.5" />}
                    disabled={isBusy}
                    onSelect={() => goTo({ kind: 'project' })}
                  />
                  {projectActions && (() => {
                    const count = batch
                      ? batch.reduce((sum, one) => sum + one.tally.count, 0)
                      : tally.count;
                    return (
                      <DropdownMenuItem
                        title={
                          isBusy
                            ? 'Deleting...'
                            : batch
                              ? `Delete ${batch.length} projects and their sessions`
                              : 'Delete it and its sessions'
                        }
                        meta={`${count} ${count === 1 ? 'session' : 'sessions'}`}
                        variant="destructive"
                        icon={<TrashIcon className="size-3.5" />}
                        disabled={isBusy}
                        onSelect={() =>
                          void runProject(() =>
                            batch ? removePicked(batch) : projectActions.remove(conn, group),
                          )
                        }
                      />
                    );
                  })()}
                  {failure && <DropdownMenuNote>{failure}</DropdownMenuNote>}
                </>
              );
            const band = bands.find((one) => one.id === step.id);
            // The group was deleted under the sheet, or by another client of the
            // machine: the step says so instead of offering verbs with nothing behind them.
            if (!band) return <DropdownMenuNote>That group is gone.</DropdownMenuNote>;
            const here: MenuStep = { kind: 'group', id: band.id };
            const bandArchived = band.archived;
            // DELETING ASKS. A group is a folder to some people and a batch of work to
            // others, so both answers are offered and the destructive one is second, in
            // the app's red behind the bin. Like the verbs this step was chosen from, it
            // wears no band spelling the name the reader just pressed, and no sentence
            // under a title that already says what the row does.
            if (step.kind === 'delete') {
              const drop = (sessions: 'detach' | 'with-sessions') => deleteGroup(band.id, sessions);
              return (
                <>
                  <DropdownMenuItem
                    title="Keep its sessions"
                    icon={<ProjectsIcon className="size-3.5" />}
                    onSelect={() => drop('detach')}
                  />
                  <DropdownMenuItem
                    title="Delete its sessions too"
                    variant="destructive"
                    icon={<TrashIcon className="size-3.5" />}
                    onSelect={() => drop('with-sessions')}
                  />
                  {failure && <DropdownMenuNote>{failure}</DropdownMenuNote>}
                </>
              );
            }
            // COLOUR IS A PALETTE, NOT A COLUMN. Eight named rows stood as tall as the
            // verbs above them and read as eight more of them; a tile says what it does
            // by BEING the colour, so the choice is two rows of four and the group's own
            // is the one wearing the accent frame (the pen strip in `AnnotationLayer`).
            // Nothing is titled over it, either: a strip of colours under the row that
            // asked for them needs no band spelling this group's name a third time, and
            // a tile both picks and returns, so the step keeps its own way out.
            if (step.kind === 'colour')
              return (
                <>
                  <div
                    role="group"
                    aria-label={`Colour for ${band.name}`}
                    className="grid grid-cols-4 justify-items-center gap-1 p-2"
                  >
                    {GROUP_COLORS.map((color) => (
                      <Button
                        key={color}
                        variant="plain"
                        nativeClick
                        // The palette tile gives the swatch room for a touch target.
                        className="flex min-h-11 min-w-11 shrink-0 items-center justify-center mouse:min-h-9 mouse:min-w-9"
                        type="button"
                        aria-label={`${color[0].toUpperCase()}${color.slice(1)}`}
                        aria-pressed={color === groupColor(band.color)}
                        onClick={() =>
                          void attempt(
                            () => getClient(conn).updateSessionGroup(band.id, { color }),
                            here,
                          )
                        }
                      >
                        <span
                          className={`size-7 rounded-none border border-field-edge ${groupSwatch(color)} ${
                            color === groupColor(band.color) ? 'ring-2 ring-inset ring-accent' : ''
                          }`}
                        />
                      </Button>
                    ))}
                  </div>
                  {failure && <DropdownMenuNote>{failure}</DropdownMenuNote>}
                </>
              );
            // A group starts its own sessions from the same menu as its other actions.
            return (
              <>
                {!bandArchived && (
                  <DropdownMenuItem
                    title="New session"
                     icon={<NewSessionIcon className="size-3.5" />}
                    disabled={creating?.at === creationKey(base, root, band.id)}
                    onSelect={() => {
                      setMenu(null);
                      void onNewSession(conn, root, band.id);
                    }}
                  />
                )}
                <DropdownMenuItem
                  title="Select sessions"
                  icon={<SelectIcon className="size-3.5" />}
                  disabled={!filed.byGroup.get(band.id)?.length}
                  onSelect={() => startSelectMode(band.id)}
                />
                {!bandArchived && (
                  <DropdownMenuItem
                    title="Import snapshot"
                    note="(.vissnap, or ATIF .json)"
                    icon={<UploadIcon className="size-3.5" />}
                    onSelect={() => {
                      setMenu(null);
                      importSnapshot(conn, root, band.id);
                    }}
                  />
                )}
                <DropdownMenuItem
                  title="Rename group"
                  icon={<PencilIcon className="size-3.5" />}
                  onSelect={() => {
                    setMenu(null);
                    setRenamingGroupId(band.id);
                  }}
                />
                <DropdownMenuItem
                  title="Choose colour"
                  icon={<PaletteIcon className="size-3.5" />}
                  onSelect={() => goTo({ kind: 'colour', id: band.id })}
                />
                <DropdownMenuItem
                  title={bandArchived ? 'Unarchive group' : 'Archive group'}
                  icon={<ArchiveIcon className="size-3.5" />}
                  onSelect={() =>
                    void attempt(async () => {
                      const changed = await getClient(conn).updateSessionGroup(band.id, {
                        archived: !bandArchived,
                      });
                      setGroups((current) =>
                        current.map((group) => (group.id === changed.id ? changed : group)),
                      );
                      setGroupArchive({
                        id: band.id,
                        archived: !bandArchived,
                        refresh: groupsRead + 1,
                      });
                    }, 'close')
                  }
                />
                <DropdownMenuItem title="Settings" icon={<SettingsIcon className="size-3.5" />} onSelect={() => { setMenu(null); setSettingsTarget({ scope: 'group', target_id: band.id, label: band.name }); }} />
                <DropdownMenuItem
                  title="Delete group"
                  variant="destructive"
                  icon={<TrashIcon className="size-3.5" />}
                  // An empty group, archived sessions included, has nothing to ask about (#361).
                  onSelect={() =>
                    band.count === 0
                      ? deleteGroup(band.id, 'detach')
                      : goTo({ kind: 'delete', id: band.id })
                  }
                />
                {failure && <DropdownMenuNote>{failure}</DropdownMenuNote>}
              </>
            );
          })()}
        </DropdownMenuContent>
        </DropdownMenu>
      )}
    </>
  );
});
