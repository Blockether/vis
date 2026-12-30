import {
  useCallback,
  useEffect,
  useId,
  useLayoutEffect,
  useRef,
  useState,
  type DragEvent,
  type ReactNode,
  type Ref,
} from 'react';
import { EditableNameField } from '@/components/EditableName/EditableName';
import { HeaderActions, SectionHeader } from '@/components/SectionHeader/SectionHeader';
import { HEADER_COUNTS, HOVER_MARK, CONTEXT_TRIGGER, LIST_MARK } from '@/lib/ui/navigator-style';
import { ProjectCrumb } from '@/components/ProjectCrumb/ProjectCrumb';
import { LIST_EDGE_END, sessionStatusTone } from '@/lib/ui/navigator-style';
import { Checkbox } from '@/components/Checkbox/Checkbox';
import { ChevronIcon, DotsIcon, LoadingIcon, FolderIcon, NewSessionIcon } from '@/components/Icons/Icons';
import { Button, LoadMore } from '@/components/Button/Button';
import { ALL_SPACES } from '@/lib/gateway';
import { machineKey } from '@/lib/fleet';
import { Users, MessageSquare } from 'lucide-react';
import type { SharedSpace } from '@/lib/identity-chat';
import { spaceSwatch } from '@/lib/space-colors';
import { MOTION_KEY } from '@/lib/list-motion';
import { hasHardwarePointer } from '@/lib/pointer';
import { projectFoldKey, readProjectFold, writeProjectFold } from '@/lib/project-fold';
import { SESSION_DRAG_MIME, useSessionDropTarget } from '@/lib/session-drag';
import { onSpaceReveal } from '@/lib/space-changes';
import { SHELF_ROWS, nestAgentSessions } from './agent-nesting';
import { creationKey, isCreatingInSpace } from './creation-key';
import { cn } from '@/lib/utils';
import { fromProjectMenu } from './project-actions';
import { SharedSpaceProjectSessions } from './SharedProjects';
import type { Space } from '@/lib/wire.generated';
import type { SpaceStatusCounts } from './project-rows';
import type { SectionSelection } from './project-selection';
import type { ProjectView } from './SessionProjectGroups';

// Put the focus ring inside the Space band.
const SPACE_LABEL_CLASS =
  'flex min-w-0 items-center gap-0 py-(--layout-xs) pl-(--layout-md) text-left focus-visible:outline-none focus-visible:ring-(length:--focus-thin-width) focus-visible:ring-inset focus-visible:ring-white';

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
  label,
  children,
}: {
  onDropSession?: (sids: string[]) => void;
  /** Names an area that has no caption of its own. */
  label?: string;
  areaRef?: Ref<HTMLDivElement>;
  minHeight?: number;
  /** Names this area to `useListMotion`, so it slides when the Spaces above it change. */
  motionKey?: string;
  children: ReactNode;
}) {
  const { isOver, dropProps } = useSessionDrop(onDropSession);
  return (
    <div
      ref={areaRef}
      style={{ minHeight }}
      className={isOver ? 'bg-white/10' : undefined}
      {...(label ? { role: 'group', 'aria-label': label } : {})}
      {...(motionKey ? { [MOTION_KEY]: motionKey } : {})}
      {...dropProps}
    >
      {children}
    </div>
  );
}

/**
 * The name of ONE SET inside a project: the Spaces a reader filed, and the sessions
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
  label: 'Spaces' | 'Sessions';
  /**
   * THIS SET'S OWN STEPS, on the trailing edge of its band. The bands and the loose
   * sessions under them are two lists cut apart, so each set carries the pager that
   * moves it: one pair of arrows in the project header above them moved whichever of
   * the two the reader was not looking at.
   */
  navigation?: ReactNode;
  /** The menu owned by this set, after its page controls. */
  action?: {
    label: string;
    expanded: boolean;
    open: (anchor: HTMLElement, point?: { x: number; y: number }) => void;
  };
  selection?: SectionSelection;
  /** Whether this set shows its archived entries instead of active ones. */
  isArchived?: boolean;
}) {
  const headerRef = useRef<HTMLDivElement>(null);
  useLayoutEffect(() => {
    const header = headerRef.current;
    const set = header?.parentElement;
    if (label !== 'Spaces' || !header || !set) return;
    // Archived labels and page controls can change the height of the Spaces header.
    const measure = () => set.style.setProperty('--spaces-header-height', `${header.offsetHeight}px`);
    measure();
    const observer = new ResizeObserver(measure);
    observer.observe(header);
    return () => {
      observer.disconnect();
      set.style.removeProperty('--spaces-header-height');
    };
  }, [label]);

  // A set with nothing under its header adds no rule: the rule after it closes the set.
  return (
    <div
      ref={headerRef}
      onContextMenu={(event) => {
        if (!action || !hasHardwarePointer()) return;
        event.preventDefault();
        action.open(event.currentTarget, { x: event.clientX, y: event.clientY });
      }}
      className="sticky top-[var(--project-header-height,3.5rem)] z-5 flex project-row-height flex-wrap items-center gap-x-(--layout-gap) gap-y-0 bg-panel pl-(--layout-button) mouse:static"
    >
      {/* Sessions is drawn as a Space band without a colour: the loose rows are the set
          that belongs to no group. A 1px strong rule cuts it from the last group. */}
      <span className="flex items-center face-app type-caption emphasis-label text-dialog-hint">
        {label}
        {selection && <SelectedCount count={selection.count} />}
      </span>
      {isArchived && <span className="face-app type-caption text-dialog-hint">Archived</span>}
      {(action || navigation) && (
        <span className={`ml-auto flex shrink-0 items-center icon-row self-stretch ${LIST_EDGE_END}`}>
          {navigation}
          {action && (
            <Button
              size="icon"
              className={CONTEXT_TRIGGER}
              aria-label={action.label}
              variant="ghost"
              aria-haspopup="dialog"
              aria-expanded={action.expanded}
              onClick={(event) => action.open(event.currentTarget)}
            >
              <DotsIcon className="size-(--icon-action)" />
            </Button>
          )}
          {selection && <SelectAll name={label} selection={selection} />}
        </span>
      )}
    </div>
  );
}

/**
 * The end of a project's loaded rows. It asks for the next step when it scrolls into
 * view, and stays a plain button for a reader without a scroll (or a test).
 */
function GrowOnReach({ onReach }: { onReach: () => void }) {
  const ref = useRef<HTMLButtonElement | HTMLDivElement>(null);
  const asked = useRef(false);
  const reach = useRef(onReach);
  useEffect(() => {
    reach.current = onReach;
  }, [onReach]);
  const ask = useCallback(() => {
    if (asked.current) return;
    asked.current = true;
    reach.current();
  }, []);
  useEffect(() => {
    const node = ref.current;
    if (!node || typeof IntersectionObserver === 'undefined') return;
    const observer = new IntersectionObserver(
      (entries) => {
        if (entries.some((entry) => entry.isIntersecting)) ask();
      },
      { root: node.closest('.project-list'), rootMargin: '0px 0px 320px 0px' },
    );
    observer.observe(node);
    return () => observer.disconnect();
  }, [ask]);
  return (
    <LoadMore ref={ref} aria-label="Show more sessions" onClick={ask}>
      Show more sessions
    </LoadMore>
  );
}

function SelectedCount({ count }: { count: number }) {
  return <span className="ml-(--layout-sm) shrink-0 whitespace-nowrap face-app type-badge emphasis-regular text-dialog-hint">{count} selected</span>;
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

/** A Space's or a project's name becomes a field in its own band, without another sheet. */
function NameField({
  name,
  noun = 'Space',
  face = 'face-app type-copy emphasis-label text-white',
  onRename,
  onCancel,
}: {
  name: string;
  /** What the name belongs to, as its errors say it. */
  noun?: 'Space' | 'project';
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
    } catch {
      setError(
        'That did not reach the machine. Try again.',
      );
      requestAnimationFrame(() => inputRef.current?.focus());
    }
    saving.current = false;
    setBusy(false);
  };
  if (busy) return <span aria-busy="true" className={cn('min-w-0 truncate', face)}>{draft.trim()}</span>;
  return (
    <span className="flex min-w-0 flex-1 flex-col justify-center py-(--layout-compact)">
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
      {error && <span role="status" className="face-app type-caption text-err">{error}</span>}
    </span>
  );
}

function SpaceBand({
  shared,
  name,
  isOpen,
  onToggle,
  color,
  status,
  create,
  isRenaming,
  selection,
  onActions,
  onRename,
  onCancelRename,
}: {
  name: string;
  isOpen: boolean;
  onToggle: () => void;
  color: string | null;
  shared?: boolean;
  status: SpaceStatusCounts;
  create?: ReactNode;
  isRenaming: boolean;
  selection?: SectionSelection;
  onActions?: (anchor: HTMLElement, point?: { x: number; y: number }) => void;
  onRename?: (name: string) => Promise<void>;
  onCancelRename?: () => void;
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
  // The set header supplies the first top edge. A Space with visible rows closes
  // its own heading; otherwise the next Space or set supplies that boundary.
  return (
    <div
      className="group/header sticky top-[calc(var(--project-header-height,3.5rem)+var(--spaces-header-height,0px))] z-1 flex project-row-height items-stretch bg-panel mouse:static"
      onContextMenu={(event) => {
        if (!onActions || !hasHardwarePointer() || event.target instanceof HTMLInputElement) return;
        event.preventDefault();
        onActions(event.currentTarget, { x: event.clientX, y: event.clientY });
      }}
    >
      {/* The band and its rows share one coloured edge, so a Space reads as a place
          rather than as a caption. That rail is the ONLY place this colour is painted
          in the list: a dot beside the name repeated what the edge already says. */}
      <span aria-hidden className={`w-1 shrink-0 ${spaceSwatch(color)}`} />
      <Button
        variant="plain"
        nativeClick
        type="button"
        aria-expanded={isOpen}
        aria-label={`Space ${name}`}
        aria-describedby={!isRenaming && statuses.length > 0 ? statusId : undefined}
        onClick={onToggle}
        className={cn(SPACE_LABEL_CLASS, isRenaming ? undefined : 'flex-1')}
      >
        {!isRenaming && (
          <span className="flex min-w-0 flex-1 items-center gap-(--layout-gap)">
            <span className="flex min-w-0 flex-1 items-center">
              {shared && <Users aria-label="Shared Space" className="mr-(--layout-sm) size-(--icon-row) shrink-0 text-dialog-hint" />}
              <span className="min-w-0 truncate face-app type-copy emphasis-label text-white" title={name}>{name}</span>
              <span aria-hidden className={cn(LIST_MARK, isOpen && HOVER_MARK)}>
                <ChevronIcon open={isOpen} className="size-(--icon-row) text-dialog-hint" />
              </span>
              {selection && <SelectedCount count={selection.count} />}
            </span>
            {statuses.length > 0 && (
              <span className={HEADER_COUNTS}>
                <span id={statusId} className="sr-only">
                  {statuses.map((item) => item.description).join(' ')}
                </span>
                {statuses.map((item, index) => (
                  <span key={item.label} aria-hidden="true" className="inline-flex items-center gap-(--layout-xs) whitespace-nowrap mouse:gap-(--layout-gap)">
                    {index > 0 && <span aria-hidden="true">·</span>}
                    <span className={`emphasis-heading ${sessionStatusTone(item.label)}`}>
                      {item.count} {item.label}
                    </span>
                  </span>
                ))}
              </span>
            )}
          </span>
        )}
      </Button>
      {isRenaming && onRename && onCancelRename && <NameField name={name} onRename={onRename} onCancel={onCancelRename} />}
      {onActions && <HeaderActions align="center">
        {create}
        <Button
          size="icon"
          className={CONTEXT_TRIGGER}
          aria-label={`Actions for ${name}`}
          variant="ghost"
          aria-haspopup="dialog"
          onClick={(event) => onActions(event.currentTarget)}
        >
          <DotsIcon className="size-(--icon-action)" />
        </Button>
        {/* Select all stands in the column of the row checkboxes, after the menu. */}
        {selection && <SelectAll name={name} selection={selection} />}
      </HeaderActions>}
    </div>
  );
}

export function ProjectHeader({ view }: { view: ProjectView }) {
  const { group, projectActions } = view.props;
  const { project, root, conn, creating, onNewSession, base, getClient } = view.projectSource;
  // A guest cannot rename, move or delete a project.
  const isGuest = getClient(conn).isMember;
  const { fold, isShowing } = view.disclosure;
  const { menu, isRenamingProject, setIsRenamingProject, openMenu } = view.spaceActionsMenu;
  const { isPicked, onPickClick } = view.projectPicks;
  const { hasNews } = view.projectLayout;
  return (
    <SectionHeader
      isExpanded={isShowing}
      isSelected={isPicked}
      onContextMenu={(event) => {
        if (isGuest || !hasHardwarePointer() || event.target instanceof HTMLInputElement) return;
        event.preventDefault();
        openMenu(event.currentTarget, { kind: 'project' }, { x: event.clientX, y: event.clientY });
      }}
    >
      {isRenamingProject && projectActions ? (
        <span className="flex min-w-0 flex-1 items-center pl-(--layout-gutter) pr-(--layout-xs)">
          <span aria-hidden className={`mr-(--layout-gap) ${LIST_MARK} [&_svg]:size-(--icon-row)`}>
            <FolderIcon open={isShowing} />
          </span>
          <NameField
            name={project}
            noun="project"
            face="type-navigation-detail emphasis-heading text-white"
            onRename={(name) => projectActions.rename(conn, group, name)}
            onCancel={() => setIsRenamingProject(false)}
          />
        </span>
      ) : (
        <ProjectCrumb
          name={project}
          hasNews={hasNews}
          disclosure={{
            isOpen: isShowing,
            onToggle: (event) => {
              if (isGuest || !onPickClick(event)) fold(!isShowing);
            },
            label: `${isShowing ? 'Collapse' : 'Expand'} ${project}`,
          }}
        />
      )}
      <span className="flex shrink-0 items-center icon-row pr-(--layout-gutter)">
        <Button
          size="icon"
          variant="ghost"
          aria-label={`New session in ${project}`}
          disabled={creating?.at === creationKey(base, root)}
          aria-busy={creating?.at === creationKey(base, root) || undefined}
          onClick={() => void onNewSession(conn, root, undefined, group.projectId)}
        >
          {creating?.at === creationKey(base, root)
            ? <LoadingIcon className="size-(--icon-action)" />
            : <NewSessionIcon className="size-(--icon-action)" />}
        </Button>
        {!isGuest && <Button
          size="icon"
          className={CONTEXT_TRIGGER}
          aria-label={`Actions for ${project}`}
          variant="ghost"
          aria-haspopup="dialog"
          aria-expanded={menu?.step.kind === 'project' || fromProjectMenu(menu?.step)}
          onClick={(event) => openMenu(event.currentTarget, { kind: 'project' })}
        >
          <DotsIcon className="size-(--icon-action)" />
        </Button>}
      </span>
    </SectionHeader>
  );
}

export type SharedNavigation = {
  spaces: SharedSpace[];
  openSession: (id: string) => void;
  active?: string | null;
  open: (id: string) => void;
};

function SharedDetails({ base, space, navigation, shown }: {
  base: string; space: SharedSpace; navigation: SharedNavigation; shown?: Set<string>;
}) {
  const people = space.people ?? [];
  return <div className="min-w-0 bg-panel">
    <div className="px-(--layout-gutter) pb-(--layout-xs) type-ui text-muted wrap-anywhere">
      {space.owner && <p dir="auto">Shared by {space.owner}</p>}
      {people.length > 0 && <p aria-label="Participants">{people.map((person, i) => <span key={person.id}>
        {i > 0 && ', '}<bdi>{person.name}</bdi>{person.mine && ' (you)'}
      </span>)}</p>}
    </div>
    <Button variant="plain" nativeClick aria-label={`Chat in ${space.name}`}
      aria-current={space.id === navigation.active ? 'page' : undefined}
      className="session-row-height flex w-full items-center justify-start gap-(--layout-sm) px-(--layout-gutter) type-navigation-detail hover:bg-panel-2 aria-current:bg-panel-2"
      onClick={() => navigation.open(space.id)}>
      <MessageSquare aria-hidden className="size-(--icon-row)" />Chat
    </Button>
    {space.pins?.filter(pin => !shown?.has(pin.id)).map(pin => (
      <Button key={pin.id} variant="plain" nativeClick onClick={() => navigation.openSession(pin.id)}
        className="session-row-height flex w-full min-w-0 justify-start px-(--layout-gutter) type-navigation-detail hover:bg-panel-2">
        <bdi className="truncate">{pin.title?.trim() || 'Untitled session'}</bdi>
      </Button>
    ))}
    <SharedSpaceProjectSessions base={base} space={space.id}
      exclude={new Set([...(shown ?? []), ...(space.pins?.map(pin => pin.id) ?? [])])} />
  </div>;
}

export function ProjectBands({ view, shared }: { view: ProjectView; shared?: SharedNavigation }) {
  const { conn, getClient, creating, base, hasOwnerControls } = view.projectSource;
  const { isSpaceRevealing, setShelfLimits } = view.pageWindow;
  const { setSpacesRead, setPresentedSpaces, setSpaces } = view.spacePages;
  const { bands } = view.spaceBands;
  const { filed } = view.filedRows;
  const { spaceShelf } = view.selectionScope;
  const { selecting, sectionSelection } = view.rowSelection;
  const { renamingSpaceId, setRenamingSpaceId, menu, openMenu } = view.spaceActionsMenu;
  const { fileSessions } = view.bulkDrop;
  const { nestedRow } = view.sessionRows;
  const { spacePager, spaceView, emptySpaces } = view.projectLayout;
  // Each Space folds on its own, and the fold is kept with the project folds.
  const foldKey = projectFoldKey(machineKey(conn), ALL_SPACES);
  const [folds, setFolds] = useState<Readonly<Record<string, boolean>>>({});
  const isSpaceOpen = (id: string) => folds[id] ?? readProjectFold(`${foldKey}\u0000${id}`) ?? true;
  const foldSpace = useCallback((id: string, open: boolean) => {
    writeProjectFold(`${foldKey}\u0000${id}`, open);
    setFolds((held) => ({ ...held, [id]: open }));
  }, [foldKey]);
  // The list finds the Space and scrolls to it. This only opens it.
  useEffect(() => onSpaceReveal((id) => {
    if (bands.some((band) => band.id === id)) foldSpace(id, true);
    return false;
  }), [bands, foldSpace]);
  const navigation = isSpaceRevealing ? undefined : shared;
  const local = new Map(navigation?.spaces.filter(space => space.local).map(space => [space.local, space]));
  const standalone = navigation?.spaces.filter(space => !space.local || !bands.some(band => band.id === space.local));
  if ((!spaceView.isPainted || emptySpaces) && !standalone?.length) return null;
  return (
    <div role="group" aria-label="Spaces">
      {spaceView.hasHeader && <SetHeader
        label="Spaces"
        isArchived={isSpaceRevealing}
        navigation={spacePager}
        action={hasOwnerControls ? {
          label: 'Actions for archived Spaces',
          expanded: menu?.step.kind === 'root',
          open: (anchor, point) => openMenu(anchor, { kind: 'root' }, point),
        } : undefined}
      />}
      {navigation && standalone?.map(space => {
        const key = `shared:${space.id}`;
        const open = isSpaceOpen(key);
        return <div key={key}>
          <SpaceBand name={space.name} shared isOpen={open} onToggle={() => foldSpace(key, !open)}
            color={null} status={{ awaiting: 0, live: 0, stopped: 0, unread: 0 }} isRenaming={false} />
          {open && <SharedDetails base={base} space={space} navigation={navigation} />}
        </div>;
      })}
      {bands.map((band) => {
        const chat = local.get(band.id);
        const shelf = spaceShelf(band.id);
        const hidden = shelf.hidden + (filed.rest.get(band.id)?.sessions ?? 0);
        const busy = isCreatingInSpace(creating?.at, base, band.id);
        const isOpen = isSpaceOpen(band.id);
        return (
          <SessionDropArea
            key={band.id}
            motionKey={`space:${band.id}`}
            onDropSession={hasOwnerControls && !isSpaceRevealing ? (ids) => void fileSessions(ids, band.id, true) : undefined}
          >
            <SpaceBand
              shared={!!chat}
              name={band.name}
              isOpen={isOpen}
              onToggle={() => foldSpace(band.id, !isOpen)}
              color={band.color}
              status={filed.statuses.get(band.id)!}
              create={hasOwnerControls && !band.archived && !shelf.shown.length && !hidden && (
                <Button size="icon" variant="ghost" aria-label={`New session in ${band.name}`}
                  disabled={busy} aria-busy={busy || undefined} aria-haspopup="dialog"
                  onClick={(event) => openMenu(event.currentTarget, { kind: 'pick-project', id: band.id, to: 'create' })}>
                  {busy ? <LoadingIcon className="size-(--icon-action)" /> : <NewSessionIcon className="size-(--icon-action)" />}
                </Button>
              )}
              isRenaming={renamingSpaceId === band.id}
              selection={selecting === band.id ? sectionSelection : undefined}
              onActions={(anchor, point) => openMenu(anchor, selecting === band.id
                ? { kind: 'bulk', section: band.id }
                : { kind: 'space', id: band.id }, point)}
              onRename={async (name) => {
                const changed = await getClient(conn).updateSpace(band.id, { name });
                const rename = (rows: Space[]) =>
                  rows.map((row) => row.id === changed.id ? changed : row);
                setSpaces(rename);
                setPresentedSpaces((current) => current && { ...current, spaces: rename(current.spaces) });
                setSpacesRead((read) => read + 1);
              }}
              onCancelRename={() => setRenamingSpaceId(null)}
            />
            {isOpen && chat && navigation && <SharedDetails base={base} space={chat} navigation={navigation} shown={new Set(shelf.shown.map(({ session }) => session.id))} />}
            {isOpen && shelf.shown.map(nestedRow(band.id))}
            {isOpen && hidden > 0 && (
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
          </SessionDropArea>
        );
      })}
    </div>
  );
}

export function LooseSessions({ view }: { view: ProjectView }) {
  const { root } = view.projectSource;
  const { setSteps, depth, isSessionRevealing } = view.pageWindow;
  const { isShowing } = view.disclosure;
  const { hasMore } = view.pageBounds;
  const { listed } = view.selectionScope;
  const { selecting, sectionSelection } = view.rowSelection;
  const { bulkMenu, openMenu } = view.spaceActionsMenu;
  const { nestedRow } = view.sessionRows;
  const { emptySessions } = view.projectLayout;
  return (
    <SessionDropArea
      motionKey="sessions"
      label="Sessions outside Spaces"
    >
      {/* The loose rows carry no caption. A header shows only while it has
          something to say: a selection, or the archived view. */}
      {(selecting === null || (isSessionRevealing && !emptySessions)) && (
        <SetHeader
          label="Sessions"
          selection={selecting === null ? sectionSelection : undefined}
          isArchived={isSessionRevealing}
          action={selecting === null ? {
            label: `Actions for sessions in ${root}`,
            expanded: bulkMenu?.section === null,
            open: (anchor, point) => openMenu(anchor, { kind: 'bulk', section: null }, point),
          } : undefined}
        />
      )}
      {nestAgentSessions(listed).map(nestedRow())}
      {hasMore && isShowing && (
        <GrowOnReach key={depth} onReach={() => setSteps((held) => held + 1)} />
      )}
    </SessionDropArea>
  );
}
