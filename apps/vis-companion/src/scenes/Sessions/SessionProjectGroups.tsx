import { memo, useCallback, useEffect, useMemo, useRef, useState } from 'react';
import { SessionRow, type SessionListActions, type SessionRowDeletion } from '@/components/SessionRow/SessionRow';
import { CONTEXT_TRIGGER, HOVER_MARK, LIST_MARK } from '@/lib/ui/navigator-style';
import { HeaderActions } from '@/components/SectionHeader/SectionHeader';
import { Pager } from '@/components/Pager/Pager';
import { ScopedSettingsScreen } from '@/scenes/Settings/ScopedSettingsScreen';
import { ChevronIcon, DotsIcon } from '@/components/Icons/Icons';
import { CollapsibleContent } from '@/components/Collapsible/Collapsible';
import { Button } from '@/components/Button/Button';
import { draftMessageKey, EMPTY_DRAFT_MESSAGE, type DraftMessageStore } from '@/lib/draft-messages';
import { machineKey, projectLabel, sessionRowKey, sessionSpaces, type FleetMachine, type ProjectGroupView } from '@/lib/fleet';
import { hasHardwarePointer } from '@/lib/pointer';
import { readProjectFold, writeProjectFold } from '@/lib/project-fold';
import {
  useProjectSource,
  usePageWindow,
  useDisclosure,
  useSpacePages,
  useProjectPage,
  getPageBounds,
} from './project-pages';
import {
  useProjectRows,
  getMatchingShelves,
  useVisibleRows,
  useFollowStar,
  useSpaceCatalog,
  useMatchedSpaces,
  useSpaceBands,
  useFiledRows,
  useMissingSpaces,
} from './project-rows';
import { useSelectionScope, getRowSelection, useSelectionEvents } from './project-selection';
import { useSpaceActionsMenu, getSpaceActions, useProjectPicks } from './project-actions';
import { useSessionFiling, useSpaceMenu, useBulkDrop, useRowCommands } from './session-filing';
import { ProjectHeader, ProjectBands, LooseSessions, type SharedNavigation } from './ProjectBands';
import { ProjectActionsMenu, SessionSpacesMenu } from './ProjectMenus';
import type { MenuPosition } from '@/lib/anchored-menu';
import { ALL_SPACES, type GatewayClient } from '@/lib/gateway';
import { forgetListScroll } from '@/lib/list-scroll';
import { MOTION_KEY } from '@/lib/list-motion';
import { onSpaceReveal } from '@/lib/space-changes';
import type { Session } from '@/lib/wire.generated';
import type { GatewayConn } from '@/lib/types';
import type { NestedSession } from './agent-nesting';

/**
 * Whether the Spaces are painted (only when there are some, and not during a query), and
 * whether a header stands over them for the archive and its pager.
 */
function spaceSet(
  searching: boolean,
  hasSpaces: boolean,
  isRevealing: boolean,
  pageCount: number,
): { isPainted: boolean; hasHeader: boolean } {
  const hasSet = hasSpaces || isRevealing || pageCount > 1;
  const hasHeader = isRevealing || pageCount > 1;
  return { isPainted: !searching && hasSet, hasHeader: !searching && hasHeader };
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

/** Where this device keeps whether Pinned is folded. */
const PINNED_FOLD_KEY = 'pinned';

/** A starred session and the machine it lives on. */
export type PinnedRow = { conn: GatewayConn; session: Session };

/**
 * The sessions a human starred, above every project. A star is a decision, so the
 * row stands here rather than in its project, where recency would move it.
 */
export function PinnedSessions({ rows, context }: { rows: PinnedRow[]; context: SessionRowsContext }) {
  const [isOpen, setIsOpen] = useState(() => readProjectFold(PINNED_FOLD_KEY) ?? true);
  if (rows.length === 0) return null;
  const { drafts, actions, openRow, readFloors, getClient } = context;
  const target = actions.deletion.target;
  const toggle = () => {
    writeProjectFold(PINNED_FOLD_KEY, !isOpen);
    setIsOpen(!isOpen);
  };
  return (
    <section aria-label="Pinned">
      <div className="group/header relative flex project-row-height items-center bg-panel px-(--layout-gutter) mouse:hover:bg-hover">
        <Button
          variant="plain"
          nativeClick
          type="button"
          className="absolute inset-0 focus-visible:outline-none focus-visible:ring-(length:--focus-thin-width) focus-visible:ring-inset focus-visible:ring-white"
          aria-expanded={isOpen}
          aria-label={`${isOpen ? 'Collapse' : 'Expand'} pinned sessions`}
          onClick={toggle}
        />
        <span className="pointer-events-none face-app type-navigation-section emphasis-label text-dialog-hint">Pinned</span>
        <span className={`pointer-events-none ml-(--layout-sm) ${LIST_MARK} ${HOVER_MARK}`}>
          <ChevronIcon open={isOpen} className="size-(--icon-row) text-dialog-hint" />
        </span>
        <span className="pointer-events-none ml-auto min-w-3.5 text-center face-app type-badge text-dialog-hint">{rows.length}</span>
      </div>
      {isOpen && rows.map(({ conn, session }) => {
        const key = sessionRowKey(conn, session.id);
        const pending =
          target !== null && target.session.id === session.id && machineKey(target.conn) === machineKey(conn);
        return (
          <SessionRow
            key={key}
            session={session}
            space={null}
            draft={drafts[draftMessageKey(getClient(conn).base, session.id)] ?? EMPTY_DRAFT_MESSAGE}
            conn={conn}
            needle=""
            commands={actions.commands}
            deletion={pending ? {
              isBusy: actions.deletion.isBusy,
              error: actions.deletion.error,
              confirm: actions.deletion.confirm,
              cancel: actions.deletion.cancel,
            } : null}
            isOpen={openRow === key}
            seenAnswers={readFloors?.get(key)}
          />
        );
      })}
    </section>
  );
}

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
  /** `spaceId` starts the session inside that Space, not loose in the project. */
  start: (conn: GatewayConn, root: string, spaceId?: string, projectId?: string | null) => Promise<void>;
  /** Import a session file into `root` and, if given, `spaceId`. */
  importSnapshot: (conn: GatewayConn, root: string, spaceId?: string) => void;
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
  remove: (conn: GatewayConn, target: ProjectGroupView | ProjectGroupView[]) => void;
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

export type ProjectGroupProps = {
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
};

function getSessionRows(
  {
    conn, drafts, needle, rowActions, openRow, previewId, readFloors, base, pendingDeleteId, hasOwnerControls,
  }: ReturnType<typeof useProjectSource>,
  { isSpaceRevealing, isSessionRevealing }: ReturnType<typeof usePageWindow>,
  { spaceById }: ReturnType<typeof useSpaceBands>,
  { sectionIds, selectedIds, selecting, selectedSet }: ReturnType<typeof getRowSelection>,
  { onRowPick, onRowSelectionClick }: ReturnType<typeof useSelectionEvents>,
  { spaceMenu }: ReturnType<typeof useSpaceMenu>,
  { rowCommands }: ReturnType<typeof useRowCommands>,
) {
  const row = (session: Session, depth: number, space?: string) => {
    const pending = pendingDeleteId === session.id;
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
    const isMoving = spaceMenu?.id === session.id;
    const isPicking = selecting !== undefined && sectionIds.includes(session.id);
    return (
      <SessionRow
        key={session.id}
        session={session}
        inProject
        // A Space stands outside its project, so its sessions name theirs. Agents follow their leader.
        project={depth === 0 && space !== undefined ? projectLabel([session]) : undefined}
        space={space === undefined ? null : spaceById.get(space) ?? null}
        draft={drafts[draftMessageKey(base, session.id)] ?? EMPTY_DRAFT_MESSAGE}
        conn={conn}
        isPreviewed={previewId === session.id}
        needle={needle}
        commands={rowCommands}
        deletion={deletion}
        isOpen={openRow !== null && openRow === sessionRowKey(conn, session.id)}
        seenAnswers={readFloors?.get(sessionRowKey(conn, session.id))}
        // The same session can stand in another Space; only the pressed one is selected.
        isSelected={selectedSet.has(session.id) && (space === undefined || space === selecting)}
        onPick={isPicking ? onRowPick : undefined}
        onSelectionClick={onRowSelectionClick}
        dragIds={selectedSet.has(session.id) ? selectedIds : undefined}
        isDraggable={hasOwnerControls && (!isPicking || hasHardwarePointer()) && !isMoving && (space === undefined ? !isSessionRevealing : !isSpaceRevealing)}
      />
    );
  };
  // A subagent row steps in under its parent; the rule on its left edge joins the team.
  const nestedRow = (space?: string) => ({ session, depth }: NestedSession) =>
    depth === 0 ? row(session, depth, space) : (
      <div key={session.id} style={{ paddingLeft: `calc(min(var(--layout-depth-limit), ${depth} * var(--layout-indent)) - var(--layout-pixel))` }} className="border-l border-edge" data-agent-depth={depth}>
        {row(session, depth, space)}
      </div>
    );
  return {
    nestedRow,
  };
}

function getProjectLayout(
  { tally }: ReturnType<typeof useProjectSource>,
  {
    isSpaceRevealing, isSessionRevealing, spacesArchived, setSpacePage, bandOffset, paged,
  }: ReturnType<typeof usePageWindow>,
  { spaceTotal, spacesReady }: ReturnType<typeof useSpacePages>,
  { isShowing, searching }: ReturnType<typeof useDisclosure>,
  { spacePageCount, shownSpacePage }: ReturnType<typeof getPageBounds>,
  { bands }: ReturnType<typeof useSpaceBands>,
  { listed }: ReturnType<typeof useSelectionScope>,
) {
  // The archived bands' own steps, over the set they move. The live wall, and an archive
  // that fits on one page, show none of this (`Pager`).
  const spacePager =
    spacePageCount > 1 ? (
      <Pager
        page={shownSpacePage}
        pageCount={spacePageCount}
        onPage={setSpacePage}
        label="Archived Spaces"
      />
    ) : null;
  // A HEADER SAYS ONLY THAT SOMETHING IS NEW. Work running is the normal state and
  // needs no word; how many sessions a project holds is not what a reader looks for.
  // An answer to read, or a question waiting on the human, marks the project.
  const hasNews = !isSpaceRevealing && !isSessionRevealing
    && ((tally.unread ?? 0) > 0 || (tally.awaiting ?? 0) > 0);
  // The project paints two sets: Spaces and loose sessions. A project without Spaces
  // hides the Spaces set; its header menu then creates the first Space. A query
  // shows one session set.
  const hasSpaces = bands.length > 0;
  const spaceView = spaceSet(searching, hasSpaces, isSpaceRevealing, spacePageCount);
  // `listed` was computed above so selection and the rendered list share one order.
  // Each archive answers for its own set, including when the other set has rows.
  const emptySpaces =
    isSpaceRevealing &&
    spacesReady?.view === spacesArchived &&
    spacesReady.offset === bandOffset &&
    spaceTotal === 0 &&
    !hasSpaces;
  const emptySessions = isSessionRevealing && paged !== null && listed.length === 0;
  const paintsSets = isShowing;
  return {
    spacePager, hasNews, hasSpaces, spaceView, emptySpaces, emptySessions, paintsSets,
  };
}

function useProjectView(props: ProjectGroupProps) {
  const projectSource = useProjectSource(props);
  const pageWindow = usePageWindow(projectSource);
  const disclosure = useDisclosure(props, projectSource);
  const spacePages = useSpacePages(projectSource, pageWindow, disclosure);
  const projectPage = useProjectPage(projectSource, pageWindow, spacePages, disclosure);
  const pageBounds = getPageBounds(projectSource, pageWindow, spacePages, disclosure);
  const projectRows = useProjectRows(projectSource, pageWindow, spacePages, disclosure, pageBounds);
  const matchingShelves = getMatchingShelves(pageWindow, spacePages);
  const visibleRows = useVisibleRows(projectSource, pageWindow, spacePages, disclosure, projectRows, matchingShelves);
  const followStar = useFollowStar(projectRows);
  useSpaceCatalog(projectSource, pageWindow, spacePages, disclosure, projectPage);
  useMatchedSpaces(pageWindow, spacePages, matchingShelves);
  const spaceBands = useSpaceBands(pageWindow, spacePages, projectRows, followStar);
  const filedRows = useFiledRows(projectSource, pageWindow, spacePages, disclosure, visibleRows, spaceBands);
  useMissingSpaces(pageWindow, spacePages, matchingShelves, filedRows);
  const selectionScope = useSelectionScope(projectSource, pageWindow, disclosure, visibleRows, spaceBands, filedRows);
  const rowSelection = getRowSelection(props, projectSource, disclosure, spaceBands, selectionScope);
  const selectionEvents = useSelectionEvents(projectSource, visibleRows, selectionScope, rowSelection);
  const spaceActionsMenu = useSpaceActionsMenu(spacePages, selectionScope, rowSelection);
  const spaceActions = getSpaceActions(projectSource, spacePages, projectRows, visibleRows, spaceActionsMenu);
  const projectPicks = useProjectPicks(props, projectSource, rowSelection, spaceActionsMenu);
  const sessionFiling = useSessionFiling(
    projectSource, spacePages, disclosure, projectRows, visibleRows, selectionEvents,
  );
  const spaceMenu = useSpaceMenu(projectRows, visibleRows);
  const bulkDrop = useBulkDrop(projectSource, spacePages, visibleRows, selectionScope, sessionFiling);
  const rowCommands = useRowCommands(
    projectSource, projectRows, selectionEvents, sessionFiling, spaceMenu,
  );
  const sessionRows = getSessionRows(
    projectSource, pageWindow, spaceBands, rowSelection, selectionEvents, spaceMenu, rowCommands,
  );
  const projectLayout = getProjectLayout(
    projectSource, pageWindow, spacePages, disclosure, pageBounds, spaceBands, selectionScope,
  );
  return {
    props, projectSource, pageWindow, disclosure, spacePages, pageBounds, projectRows, visibleRows,
    followStar, spaceBands, filedRows, selectionScope, rowSelection, selectionEvents, spaceActionsMenu, spaceActions,
    projectPicks, sessionFiling, spaceMenu, bulkDrop, sessionRows, projectLayout,
  };
}

export type ProjectView = ReturnType<typeof useProjectView>;

// Memoised: a 5.5s poll that changes nothing returns the SAME row objects
// (`reconcileSessions`), so an unchanged Space must not re-render its rows.
export const ProjectGroup = memo(function ProjectGroup(props: ProjectGroupProps) {
  const view = useProjectView(props);
  const { project, root, conn, getClient } = view.projectSource;
  const { rowsRef } = view.followStar;
  const { settingsTarget, setSettingsTarget } = view.spaceActionsMenu;
  const { isPicked, sectionRef } = view.projectPicks;
  const { dropFailure } = view.sessionFiling;
  const { paintsSets } = view.projectLayout;
  return (
    <>
      {/* The rail's index finds this band by the two facts that identify it, and the
        only two a jump can be sure of: which machine, and which root. */}
      <section
        ref={sectionRef}
        // Keep 80px for status, age and actions.
        className="@container bg-panel [--project-title-width:calc(100cqw-var(--layout-nested)-80px)]"
        aria-label={`${project} sessions${isPicked ? ', selected' : ''}`}
        data-selected={isPicked || undefined}
        data-machine={machineKey(conn)}
        data-project-root={root}
      >
        <ProjectHeader view={view} />
        {dropFailure && (
          <p role="alert" className="border-b border-edge px-(--layout-lg) py-(--layout-md) face-app type-caption text-danger">
            {dropFailure}
          </p>
        )}
        {/* Rows own their internal dividers; the wrapper closes the final session. */}
        <CollapsibleContent open={paintsSets}>
          <div
            ref={rowsRef}
            data-project-rows=""
            className="bg-panel"
          >
            <LooseSessions view={view} />
          </div>
        </CollapsibleContent>
      </section>
      <SessionSpacesMenu view={view} />
      {settingsTarget && <ScopedSettingsScreen key={`${settingsTarget.scope}:${settingsTarget.target_id}`} client={getClient(conn)} target={settingsTarget} onClose={() => setSettingsTarget(null)} />}
      <ProjectActionsMenu view={view} />
    </>
  );
});

type MachineSpacesProps = Pick<ProjectGroupProps, 'machine' | 'context' | 'reading' | 'creation'> & {
  shared?: SharedNavigation;
  /** The projects of the machine; their counts tell when to read the Spaces again. */
  projects: readonly ProjectGroupView[];
};

/** Every Space of one machine, over its projects. A session shows in each of its Spaces. */
export const MachineSpaces = memo(function MachineSpaces({ projects, shared, ...props }: MachineSpacesProps) {
  const group = useMemo<ProjectGroupView>(() => {
    const sum = (count: (tally: ProjectGroupView['tally']) => number | undefined) =>
      projects.reduce((total, project) => total + (count(project.tally) ?? 0), 0);
    return {
      root: ALL_SPACES,
      label: 'Spaces',
      projectId: '',
      sessions: props.machine.sessions?.filter((session) => sessionSpaces(session).length > 0) ?? [],
      tally: {
        count: sum((tally) => tally.count),
        live: sum((tally) => tally.live),
        unread: sum((tally) => tally.unread),
        awaiting: sum((tally) => tally.awaiting),
      },
    };
  }, [projects, props.machine.sessions]);
  const view = useProjectView({ ...props, group, initiallyOpen: true });
  const { isVisible } = props.reading;
  const { rowsRef } = view.followStar;
  const { menu, openMenu } = view.spaceActionsMenu;
  const { dropFailure } = view.sessionFiling;
  const [open, setOpen] = useState(() => readProjectFold('spaces') ?? true);
  const [asked, ask] = useState<{ id: string }>();
  const revealed = useRef<{ id: string }>(undefined);
  const find = useCallback(
    (id: string) => rowsRef.current?.querySelector(`[${MOTION_KEY}="${CSS.escape(`space:${id}`)}"]`),
    [rowsRef],
  );
  useEffect(() => onSpaceReveal((id) => {
    if (!find(id)) return false;
    setOpen(true);
    ask({ id });
    return true;
  }), [find]);
  // A list behind a session gets its old scroll position back when it returns.
  // Wait for that, then scroll to the Space, once.
  useEffect(() => {
    if (!asked || !isVisible || revealed.current === asked) return;
    revealed.current = asked;
    forgetListScroll();
    find(asked.id)?.scrollIntoView({ block: 'center' });
  }, [asked, isVisible, find]);
  return (
    <section aria-label="Spaces" className="@container">
      <div
        className="group/header flex project-row-height items-stretch bg-panel"
        onContextMenu={(event) => {
          if (!hasHardwarePointer()) return;
          event.preventDefault();
          openMenu(event.currentTarget, { kind: 'root' }, { x: event.clientX, y: event.clientY });
        }}
      >
        <Button
          variant="plain"
          className="flex min-w-0 flex-1 items-center gap-(--layout-xs) px-(--layout-gutter) face-app type-navigation-section emphasis-label text-dialog-hint"
          aria-label={open ? 'Collapse Spaces' : 'Expand Spaces'}
          aria-expanded={open}
          onClick={() => {
            writeProjectFold('spaces', !open);
            setOpen(!open);
          }}
        >
          Spaces
          <ChevronIcon open={open} className="size-(--icon-row)" />
        </Button>
        <HeaderActions align="center">
          <Button
            size="icon"
            className={CONTEXT_TRIGGER}
            aria-label="Actions for Spaces"
            variant="ghost"
            aria-haspopup="dialog"
            aria-expanded={menu?.step.kind === 'root'}
            onClick={(event) => openMenu(event.currentTarget, { kind: 'root' })}
          >
            <DotsIcon className="size-(--icon-action)" />
          </Button>
        </HeaderActions>
      </div>
      {dropFailure && (
        <p role="alert" className="border-b border-edge px-(--layout-lg) py-(--layout-md) face-app type-caption text-danger">
          {dropFailure}
        </p>
      )}
      <div ref={rowsRef} hidden={!open} className="[--project-header-height:0px]">
        <ProjectBands view={view} shared={shared} />
      </div>
      <SessionSpacesMenu view={view} />
      <ProjectActionsMenu view={view} />
    </section>
  );
});
