import { hidesSession, hidesProject, useRemovals } from './sessions/background-delete';
import { ExportChoices } from '../components/SessionExportMenu';
import { SessionImport } from '../components/SessionImport';
import { useCallback, useEffect, useLayoutEffect, useMemo, useRef, useState, type ReactNode } from 'react';
import { createPortal } from 'react-dom';
import { Button } from '@/components/ui/button';
import { menuPosition } from '../lib/anchored-menu';
import { PANEL_SIZES } from '@/components/ui/menu-sizes';
import { Alert } from '@/components/ui/alert';
import { overlayLayer } from '@/components/ui/layers';
import { Text } from '@/components/ui/text';
import { NoticeToast } from '../components/NoticeToast';
import {
  MachineGap,
  MachineProjectsButton,
  MachineSwitcher,
  MachineTab,
  NewSessionRow,
  SearchRow,
  ProjectsHeader,
  PullToSearchHint,
} from '../components/SessionNavigator';
import { ChevronIcon } from '../components/icons';
import { MOTION_KEY } from '../lib/list-motion';
import { onSpaceReveal } from '../lib/space-changes';
import { readProjectFold, writeProjectFold } from '../lib/project-fold';
import { NavigatorSkeleton } from '../components/SessionList';
import {
  PinnedSessions,
  ProjectGroup,
  type PinnedRow,
  type SessionRowsContext,
  type ProjectActions,
  type ProjectPicking,
  type ProjectCreation,
  type ProjectGroupReading,
} from './sessions/SessionProjectGroups';
import { answeredTurnCount, unreadAfterVisit } from '../lib/unread';
import {
  applyListScroll,
  forgetListScroll,
  parkedListScroll,
  rowOffset,
  useListScrollPark,
} from '../lib/list-scroll';
import { usePullToSearch, type PullPhase } from '../lib/pull-to-search';
import { keepWheelSpin } from '../lib/wheel-spin';
import { ProjectFolderSheet } from '../components/ProjectFolderSheet';
import { useDeskRail, useFitRows, useMouseDensity } from '../lib/fit-rows';
import { machineOutage } from '../lib/fleet-outage';
import { shareSummary, type SharedPayload } from '../lib/share-intake';
import { favoriteRank, isFavorite } from '../lib/favorites';
import {
  fleetError,
  machineCounts,
  machineLastActivity,
  machineKey,
  machineLabel,
  machineRead,
  projectGroups,
  readSinceCounted,
  stoppedReadSinceCounted,
  scopedMachines,
  sessionIsLive,
  sessionIsArchived,
  sessionRowKey,
  machineProject,
  type FleetMachine,
  type ProjectGroupView,
} from '../lib/fleet';
import { creationKey } from './sessions/creation-key';
import { clientFor, useFleet, useReadMarks } from './sessions/fleet-state';
import { useSearch, useSearchStatus, useMatches, useSearchSelection } from './sessions/session-search';
import { useMachineReader, useRetries } from './sessions/fleet-reader';
import { usePollReader, usePolling, useStream } from './sessions/fleet-polling';
import {
  useForget,
  useProjectUpdates,
  useFavorite,
  useRowActions,
  useSessionCommands,
} from './sessions/session-actions';
import { SearchSessions } from './sessions/SearchSessions';
import type { TranscriptSearchTarget } from '../lib/gateway';
import type { SessionSubscriptionHub } from '../lib/subscriptions';
import type { GatewayConn, Session } from '../lib/types';

/**
 * Derive project page size from measured screen geometry. Touch retains useful row
 * density; pointer layouts keep a smaller emergency floor, and each layout reserves a
 * peek at the following project.
 */
const LIST_PEEK = 40;
const LIST_FOOT = 16;
const LIST_GEOMETRY = {
  // Outside the desk rail, numeric pages occupy their own line in the project band.
  touch: { row: 49, chrome: 211 + 44 + LIST_PEEK, min: 15 },
  mouse: { row: 33, chrome: 149 + 40 + LIST_FOOT + LIST_PEEK, min: 3 },
  // The wider desk rail shows row metadata, inline pages and its own 28px footer.
  desk: { row: 49, chrome: 149 + 28 + LIST_PEEK, min: 3 },
} as const;

/** Page size sent to the gateway for the current measured layout. */
function useSessionsPerPage(): number {
  const isMouse = useMouseDensity();
  const isDesk = useDeskRail();
  const geometry = isDesk
    ? LIST_GEOMETRY.desk
    : isMouse
      ? LIST_GEOMETRY.mouse
      : LIST_GEOMETRY.touch;
  return useFitRows(geometry);
}

export type Props = {
  /** Every paired machine, in pairing order. This screen renders the FLEET. */
  conns: GatewayConn[];
  /** The machine that leads and initially owns the sessions scope. */
  primary?: GatewayConn | null;
  /** The search the dialog asks. It is empty while the dialog is closed. */
  query: string;
  onQuery: (next: string) => void;
  subscriptions: SessionSubscriptionHub | null;
  /** No machine is answering at all — the shell decides what to show instead. */
  onUnreachable?: (message: string | null) => void;
  onOpen: (conn: GatewayConn, sid: string, fresh?: boolean, target?: TranscriptSearchTarget) => void | Promise<void>;
  /**
   * The session standing open in the pane beside this list, so the row it belongs to
   * can say so. `fresh` identifies a session this device just created, including a
   * fork made in the transcript rather than through the list. `null` while nothing
   * is open — and on a phone, where the transcript replaces the list.
   */
  openSession?: { conn: GatewayConn; sid: string; fresh?: boolean } | null;
  /**
   * Whether this screen is the one on the glass. It stays MOUNTED behind an open
   * transcript — its rows, scope, scroll position and expanded projects are the
   * reader's own frame — and everything below reads this to keep fleet-wide work
   * off a screen nobody can see.
   */
  isVisible: boolean;
  machineActions?: ReactNode;
  /**
   * Open the search dialog — the same door the app bar's glass is. It is `null`
   * while the dialog is ALREADY open, which stands the list's pull-down gesture
   * (`lib/pull-to-search`) down: a hint promising a dialog the reader is already
   * in is the screen lying to them.
   */
  onSearch: (() => void) | null;
  /** Whether the search dialog stands over the app. The list under it never filters. */
  isSearchOpen: boolean;
  /** Leave the search dialog. The shell clears the query with it. */
  onCloseSearch: () => void;
  /**
   * A share the OS handed over that no composer has taken yet. THIS LIST IS THE
   * CHOOSER — only the human knows whether a voice memo belongs to a session
   * that is already running or to a new one — so while a payload is parked the
   * list says what is waiting and every row is a destination.
   */
  share?: SharedPayload | null;
  /** Throw the parked share away, staged files included. */
  onDiscardShare?: () => void;
}

function useScroll(
  { isVisible, onSearch }: Props,
  { fleetState, listRef }: ReturnType<typeof useFleet>,
) {
  const hintRef = useRef<HTMLDivElement>(null);
  // How far the finger has pulled the top of the list down, in the only three
  // steps the screen paints. It changes at most twice per gesture, never per frame.
  const [pullPhase, setPullPhase] = useState<PullPhase>('none');
  // The reading position is put back at most once per mount, and never after the
  // reader has taken the scroller over.
  const restoredRef = useRef(false);
  // A phone keeps this list mounted behind a session, but the hidden webview
  // may reset its scroller. Restore the last visible mark when it comes back,
  // once the rows are ready; a fresh gesture always takes precedence.
  const wasVisibleRef = useRef(isVisible);
  useLayoutEffect(() => {
    if (isVisible && !wasVisibleRef.current) restoredRef.current = false;
    wasVisibleRef.current = isVisible;
  }, [isVisible]);
  useLayoutEffect(() => {
    if (restoredRef.current || !isVisible) return;
    const mark = parkedListScroll();
    if (!mark) {
      restoredRef.current = true;
      return;
    }
    const viewport = listRef.current;
    if (!viewport) return;
    // A mark that cannot fit after every machine answered names rows that are
    // gone; retrying it on later paints would fight the reader.
    if (applyListScroll(viewport, mark, (id) => rowOffset(viewport, id)) || fleetState !== 'reading') {
      restoredRef.current = true;
      forgetListScroll();
    }
  });

  // The reader scrolling is the reader deciding: stop trying to restore.
  useListScrollPark(
    listRef,
    () => {
      restoredRef.current = true;
    },
    isVisible,
  );

  // AT THE TOP OF THE LIST, A PULL IS A QUESTION ABOUT SEARCH. The glass that opens
  // the search dialog sits in the far top corner of the app bar; the thumb already
  // reading this list has a gesture for it, and every native list answers it.
  usePullToSearch(listRef, hintRef, setPullPhase, onSearch);

  // A wheel spun over the transcript keeps moving the transcript when the pointer
  // drifts onto this list before the spin stops.
  useEffect(() => {
    const element = listRef.current;
    return element ? keepWheelSpin(element) : undefined;
  }, [listRef]);
  return {
    hintRef, pullPhase,
  };
}

export type ListedSessions = ReturnType<typeof useListed>;

function useListed(
  { openSession = null }: Props,
  { machines, scope, fleetState, listRef }: ReturnType<typeof useFleet>,
) {
  const inScope = useMemo(() => scopedMachines(machines, scope), [machines, scope]);

  // What there is to paint, which is not the same question as whether the gateway has
  // spoken. Saved rows go up in the first frame, so a cold start opens on the picture it
  // closed on (`SessionsScreen.paging.test`, `SessionsScreen.ordering.test`), and only a
  // scope with no rows at all and nothing answered yet has nothing to show. `null` is
  // that state: the skeleton stands in for rows nobody has, never for rows nobody has
  // confirmed yet. A scope that is no longer reading has its answer, empty or not.
  const sessions = useMemo(() => {
    if (machines.length === 0) return [];
    const rows = inScope.flatMap((machine) => machine.sessions ?? []);
    return inScope.some((machine) => machine.sessions !== null) || fleetState !== 'reading'
      ? rows
      : null;
  }, [inScope, machines.length, fleetState]);

  // ROWS SKIP LAYOUT OFF SCREEN ONLY AFTER ONE FULL LAYOUT, AND ONLY WHERE THE ENGINE
  // DRAWS AHEAD (see `SessionRow`). Every row records its real height on its first layout,
  // so `data-rows-settled` can turn on `content-visibility:auto` without a scroll restore
  // measuring placeholders. Chromium keeps about a screen of rows drawn past this
  // scroller's edges. WebKit draws only the rows inside it: on an iOS 18 simulator, fast
  // flings then showed more frames with rows not yet drawn at the leading edge, for 5-10 ms
  // saved on the way back. So one row half a screen below the fold asks the engine first,
  // and the flag goes on only when the engine draws that row. A list too short to hold such a row
  // waits for more rows: another machine's sessions or an opened group. The flag is DOM
  // state, so it renders nothing.
  const isListShown = sessions !== null;
  useEffect(() => {
    const viewport = listRef.current;
    if (!isListShown || !viewport) return;
    let frame = 0;
    const afterTwoFrames = (then: () => void) => {
      cancelAnimationFrame(frame);
      frame = requestAnimationFrame(() => {
        frame = requestAnimationFrame(then);
      });
    };
    // The row that is asking the engine right now, so an unmount can clean it.
    let asking: HTMLElement | null = null;
    const settle = () => {
      const edge = viewport.getBoundingClientRect().bottom + viewport.clientHeight / 2;
      const probe = Array.from(viewport.querySelectorAll<HTMLElement>('[data-session-row]')).find(
        (row) => row.getBoundingClientRect().top >= edge,
      );
      if (!probe) return;
      rowsAdded.disconnect();
      // The row skips its contents, so the row's first child is the one that knows.
      const cell = probe.firstElementChild;
      if (!cell || typeof cell.checkVisibility !== 'function') return;
      // ONE ROW ASKS, NOT THE LIST. The flag on the scroller restyles every row, and WebKit,
      // which answers no, spent one long task of about 0.6 s on 526 rows to turn it on and off.
      asking = probe;
      probe.style.contentVisibility = 'auto';
      afterTwoFrames(() => {
        const isDrawnAhead = cell.checkVisibility({ contentVisibilityAuto: true });
        probe.style.removeProperty('content-visibility');
        asking = null;
        if (isDrawnAhead) viewport.setAttribute('data-rows-settled', '');
      });
    };
    const rowsAdded = new MutationObserver(() => afterTwoFrames(settle));
    rowsAdded.observe(viewport, { childList: true, subtree: true });
    afterTwoFrames(settle);
    return () => {
      rowsAdded.disconnect();
      cancelAnimationFrame(frame);
      asking?.style.removeProperty('content-visibility');
      viewport.removeAttribute('data-rows-settled');
    };
  }, [isListShown, listRef]);

  // THE LIST NEVER FILTERS. It shows every session on each machine in scope, in the
  // gateway's order; a search answers in its own dialog (`SessionSearchDialog`), so the
  // list's rows, scroll position and open projects stay as the reader left them.
  const removals = useRemovals();
  const listed = useMemo(
    () =>
      inScope.map((machine) => ({
        machine,
        sessions: (machine.sessions ?? []).filter(
          (session) => !clientFor(machine.conn).isSessionDeleted(session.id) &&
            !hidesSession(removals, clientFor(machine.conn).base, session),
        ),
      })),
    [inScope, removals],
  );

  // The row the transcript beside this list belongs to, named the way a row names
  // itself. A STRING in the row context rather than the connection it came from:
  // that context is memoised, and an object would re-render every row per paint.
  const openRow = openSession ? sessionRowKey(openSession.conn, openSession.sid) : null;
  const openSid = openSession?.sid ?? null;

  // Apply every canonical response immediately, including live and recent arrivals.
  const visible = useMemo(
    () => (sessions === null ? null : listed.flatMap((entry) => entry.sessions)),
    [listed, sessions],
  );
  return {
    inScope, sessions, listed, openRow, openSid, visible, removals,
  };
}

function useMachineBadges(
  { primaryKey, machines, setScopePick, scope, connsRef }: ReturnType<typeof useFleet>,
  { readFloors }: ReturnType<typeof useReadMarks>,
  { loadMachine }: ReturnType<typeof useMachineReader>,
  { openRow }: ReturnType<typeof useListed>,
) {
  // A visit remains read after the pane closes, even if a paged row or a fleet read
  // still carries the old NEW. Later answers are counted above that visit's floor.
  const isRowUnread = useCallback(
    (conn: GatewayConn, session: Session) =>
      sessionRowKey(conn, session.id) !== openRow &&
      unreadAfterVisit(session, readFloors.get(sessionRowKey(conn, session.id))) > 0,
    [openRow, readFloors],
  );
  // A row read to its newest answer HERE: open beside the list, or visited since. The
  // gateway keeps counting it as new until its read mark returns with the next overview.
  const isRowSeen = useCallback(
    (conn: GatewayConn, session: Session) => {
      const key = sessionRowKey(conn, session.id);
      return key === openRow || (readFloors.get(key) ?? -1) >= answeredTurnCount(session);
    },
    [openRow, readFloors],
  );
  // Per-machine tallies for the strip and the machine headers.
  const tallies = useMemo(
    () =>
      new Map(
        machines.map((machine) => [
          machineKey(machine.conn),
          machineCounts(
            machine,
            sessionIsLive,
            (session) => isRowUnread(machine.conn, session),
            readSinceCounted(machine, (session) => isRowSeen(machine.conn, session)),
          ),
        ]),
      ),
    [machines, isRowUnread, isRowSeen],
  );
  const scopeMachine = scope
    ? (machines.find((machine) => machineKey(machine.conn) === scope) ?? null)
    : null;

  // Hide repeated failures without changing the saved order or stopping recovery probes.
  const switcherMachines = useMemo(() => {
    const ordered = machines.filter((machine) => !machine.isHidden);
    const primaryIndex = primaryKey
      ? ordered.findIndex((machine) => machineKey(machine.conn) === primaryKey)
      : -1;
    if (primaryIndex > 0) ordered.unshift(...ordered.splice(primaryIndex, 1));
    return ordered;
  }, [machines, primaryKey]);

  // A machine the reader turns to is read at once. Its rows on screen can be one poll old,
  // and that poll is the news the reader came for.
  const selectScope = useCallback(
    (next: string | null) => {
      setScopePick(next);
      const conn = connsRef.current.find((paired) => machineKey(paired) === next);
      if (conn && machineOutage(machineKey(conn)) === null) void loadMachine(conn);
    },
    [loadMachine, setScopePick, connsRef],
  );
  return {
    isRowUnread, isRowSeen, tallies, scopeMachine, switcherMachines, selectScope,
  };
}

function useSections(
  { isVisible }: Props,
  { machineReads }: ReturnType<typeof useMachineReader>,
  { pageCheck }: ReturnType<typeof usePolling>,
  { projectNudges }: ReturnType<typeof useProjectUpdates>,
  { readFloors }: ReturnType<typeof useReadMarks>,
  { draftMessages }: ReturnType<typeof useFleet>,
  { listed, openRow, removals }: ReturnType<typeof useListed>,
  { isRowUnread, isRowSeen }: ReturnType<typeof useMachineBadges>,
  { rowActions }: ReturnType<typeof useSessionCommands>,
) {
  const pageSize = useSessionsPerPage();
  // The last "collapse all" or "expand all" from the Projects header.
  const [foldAll, setFoldAll] = useState<{ open: boolean; at: number }>();

  // The list builds its groups from the gateway's project overviews, and the search dialog
  // builds them from the complete local match set. Both stay inside their own machine.
  const sections = useMemo(
    () =>
      listed.map((entry) => ({
        machine: entry.machine,
        // Carry page agreement with each machine entry.
        reading: {
          pageSize,
          isVisible,
          reads: machineReads.get(machineKey(entry.machine.conn)) ?? 0,
          pageCheck,
          nudges: projectNudges.get(machineKey(entry.machine.conn)),
          foldAll,
        },
        // Keep canonical gateway paths for identity and creation; shorten only for paint.
        groups: projectGroups(
          entry.machine.overview,
          entry.sessions,
          (session) => isRowUnread(entry.machine.conn, session),
          readSinceCounted(entry.machine, (session) => isRowSeen(entry.machine.conn, session)),
          stoppedReadSinceCounted(entry.machine, (session) => isRowSeen(entry.machine.conn, session)),
        ).filter((group) => !hidesProject(removals, clientFor(entry.machine.conn).base, group)),
      })),
    [listed, removals, pageSize, isVisible, isRowUnread, isRowSeen, machineReads, pageCheck, projectNudges, foldAll],
  );

  // The list's rows answer no query: the search has its own rows, in its own dialog.
  // Starred sessions of the machines in scope, by the order their stars were given.
  const pinned = useMemo<PinnedRow[]>(
    () =>
      listed
        .flatMap(({ machine, sessions: rows }) =>
          rows
            .filter((session) => isFavorite(session) && !sessionIsArchived(session))
            .map((session) => ({ conn: machine.conn, session })),
        )
        .sort((a, b) => (favoriteRank(a.session) ?? 0) - (favoriteRank(b.session) ?? 0)),
    [listed],
  );
  const rowContext = useMemo<SessionRowsContext>(
    () => ({
      getClient: clientFor,
      drafts: draftMessages,
      needle: '',
      actions: rowActions,
      openRow,
      readFloors,
      previewId: null,
      preview: null,
    }),
    [draftMessages, rowActions, openRow, readFloors],
  );
  return {
    setFoldAll, sections, pinned, rowContext,
  };
}

function useLayout(
  { machines }: ReturnType<typeof useFleet>,
  { creating, projectFolder, openProjectFolder, createSession }: ReturnType<typeof useProjectUpdates>,
  { scopeMachine }: ReturnType<typeof useMachineBadges>,
) {
  // THE DESK STANDS THIS LIST IN A SIDEBAR. `App` puts it in a fixed 26rem column beside the
  // transcript — the list is always there, the conversation fills the rest — so what
  // the phone paints is what the desk paints: projects above the machine switch,
  // flush to the column's edges. The page inset, the second fleet index that
  // stood beside a 1400px table and the table's own fixed columns all went with it; a
  // row answers its width to the list it is in (`@container`), not to the window.
  const isDesk = useDeskRail();
  // A thumb reaches the bottom of the glass; a pointer reads the list from the top.
  const newSessionAtTop = useMouseDensity();

  const showStrip = machines.length > 0;

  // ONE VERB, ONE PLACE: the Projects header over the list it adds to. It adds to the
  // machine the switch has picked.
  const projectsVerb =
    scopeMachine && !scopeMachine.error ? (
      <MachineProjectsButton
        machine={machineLabel(scopeMachine.conn)}
        onPress={(anchor) => openProjectFolder(scopeMachine, anchor)}
      />
    ) : null;
  // A new session starts in the project the picked machine moved in last.
  const newSessionRoot =
    scopeMachine && !scopeMachine.error ? (machineProject(scopeMachine)?.path ?? null) : null;
  const newSessionRow =
    newSessionRoot && scopeMachine ? (
      <NewSessionRow
        where={newSessionRoot.split('/').filter(Boolean).pop() ?? newSessionRoot}
        isBusy={creating?.at === creationKey(clientFor(scopeMachine.conn).base, newSessionRoot)}
        disabled={creating !== null}
        onPress={() => void createSession(scopeMachine.conn, newSessionRoot)}
      />
    ) : null;
  // The folder browser's machine, read from the fleet on each render, so its known
  // roots follow the list.
  const folderMachine = projectFolder
    ? machines.find((machine) => machineKey(machine.conn) === machineKey(projectFolder.conn))
    : undefined;
  return {
    isDesk, newSessionAtTop, showStrip, projectsVerb, newSessionRow, folderMachine,
  };
}

function useSessionsView(props: Props) {
  const fleet = useFleet(props);
  const readMarks = useReadMarks(props, fleet);
  const search = useSearch(props, fleet);
  const machineReader = useMachineReader(fleet, readMarks, search);
  const retries = useRetries(machineReader);
  const pollReader = usePollReader(machineReader, fleet, retries);
  const forget = useForget(fleet);
  const projectUpdates = useProjectUpdates(props, fleet, pollReader, forget);
  const favorite = useFavorite(fleet, machineReader, projectUpdates);
  const stream = useStream(props, machineReader, fleet, projectUpdates, pollReader, forget);
  const polling = usePolling(props, fleet, stream, machineReader, pollReader);
  const scroll = useScroll(props, fleet);
  const searchStatus = useSearchStatus(props, search);
  const listed = useListed(props, fleet);
  const matches = useMatches(props, search, fleet, searchStatus, listed);
  const machineBadges = useMachineBadges(fleet, readMarks, machineReader, listed);
  const rowActions = useRowActions(fleet, forget);
  const commands = useSessionCommands(props, fleet, projectUpdates, rowActions, readMarks, favorite, pollReader);
  const sections = useSections(
    props, machineReader, polling, projectUpdates, readMarks, fleet, listed, machineBadges, commands,
  );
  const searchSelection = useSearchSelection(props, search, searchStatus, listed, matches, commands);
  const layout = useLayout(fleet, projectUpdates, machineBadges);
  return {
    props, fleet, search, retries, pollReader, projectUpdates, scroll, searchStatus, listed, matches,
    machineBadges, commands, sections, searchSelection, layout,
  };
}

export type SessionsView = ReturnType<typeof useSessionsView>;

function Spaces({ target, isVisible }: { target: (element: HTMLDivElement | null) => void; isVisible: boolean }) {
  const [open, setOpen] = useState(() => readProjectFold('spaces') ?? true);
  const [present, setPresent] = useState(false);
  const [asked, ask] = useState<{ id: string }>();
  const revealed = useRef<{ id: string }>(undefined);
  const holder = useRef<HTMLDivElement | null>(null);
  const find = (id: string) => holder.current?.querySelector(`[${MOTION_KEY}="${CSS.escape(`group:${id}`)}"]`);
  useEffect(() => onSpaceReveal(id => {
    if (!find(id)) return false;
    setOpen(true);
    ask({ id });
    return true;
  }), []);
  // A list behind a session gets its old scroll position back when it returns.
  // Wait for that, then scroll to the Space, once.
  useEffect(() => {
    if (!asked || !isVisible || revealed.current === asked) return;
    revealed.current = asked;
    forgetListScroll();
    find(asked.id)?.scrollIntoView({ block: 'center' });
  }, [asked, isVisible]);
  const bind = useCallback((element: HTMLDivElement | null) => {
    target(element);
    holder.current = element;
    if (!element) return;
    const sync = () => setPresent(element.childElementCount > 0);
    const observer = new MutationObserver(sync);
    observer.observe(element, { childList: true });
    sync();
    return () => {
      observer.disconnect();
      target(null);
    };
  }, [target]);
  return (
    <section aria-label="Spaces" hidden={!present}>
      <Button
        variant="plain"
        className="flex project-row-height w-full items-center gap-(--layout-xs) bg-panel px-(--layout-gutter) face-app type-navigation-section emphasis-label text-dialog-hint mouse:min-h-8"
        aria-label={open ? 'Collapse Spaces' : 'Expand Spaces'}
        aria-expanded={open}
        onClick={() => {
          writeProjectFold('spaces', !open);
          setOpen(!open);
        }}
      >
        Spaces
        <ChevronIcon open={open} className="size-3.5" />
      </Button>
      <div ref={bind} hidden={!open} className="[--project-header-height:0px]" />
    </section>
  );
}

function ProjectsList({ view }: { view: SessionsView }) {
  const [spaces, setSpaces] = useState<HTMLDivElement | null>(null);
  const { onSearch } = view.props;
  const { listRef } = view.fleet;
  const { sessions, visible } = view.listed;
  const { projectActions } = view.projectUpdates;
  const { projectCreation } = view.commands;
  const { setFoldAll, sections, pinned, rowContext } = view.sections;
  const { isDesk, newSessionAtTop, showStrip, projectsVerb, newSessionRow } = view.layout;
  return (
    <div
      ref={listRef}
      className={`@container project-list min-h-0 flex-1 touch-pan-y overflow-x-hidden overflow-y-auto overscroll-contain [overflow-anchor:auto] [scrollbar-color:color-mix(in_srgb,var(--dialog-hint)_12%,transparent)_transparent] ${showStrip ? 'pb-(--layout-md)' : 'pb-(--layout-safe-bottom-plus-md)'} ${isDesk ? '[scrollbar-width:none] [&::-webkit-scrollbar]:hidden' : '[scrollbar-gutter:stable_both-edges]'}`}
    >
      {/* The caption over every project, with the plus that adds one. Above it, the
          one verb a person opens this list for: start a session, no menu in the way. */}
      {newSessionAtTop && newSessionRow}
      {/* On a desk the search is the glass beside the app's name over the list. */}
      {!isDesk && <SearchRow onPress={onSearch} />}
      {/* Starred sessions stand over every project, under the verb that starts one. */}
      {sessions !== null && <PinnedSessions rows={pinned} context={rowContext} />}
      {sessions !== null && <Spaces target={setSpaces} isVisible={view.props.isVisible} />}
      <div className="sticky top-0 z-20">
        <ProjectsHeader onFoldAll={(open) => setFoldAll({ open, at: Date.now() })}>
          {projectsVerb}
        </ProjectsHeader>
      </div>
      {sessions === null ? (
        <NavigatorSkeleton />
      ) : visible?.length === 0 && sections.every(({ groups }) => groups.length === 0) ? (
        // An empty project still renders its own header and New session action.
        <Text as="p" variant="description" className="px-(--layout-gutter) py-(--layout-xxl) text-center">No projects yet</Text>
      ) : (
        <MachineSections
          spaces={spaces}
          sections={sections}
          context={rowContext}
          creation={projectCreation}
          projectActions={projectActions}
        />
      )}
    </div>
  );
}

function MachineBar({ view }: { view: SessionsView }) {
  const { machineActions } = view.props;
  const { scope } = view.fleet;
  const { creating } = view.projectUpdates;
  const { retries, retryMachine } = view.retries;
  const { tallies, switcherMachines, selectScope } = view.machineBadges;
  const { showStrip } = view.layout;
  // ONE MACHINE SWITCH under the list. The search dialog offers the same choice as a
  // picker (`searchMachine`), because a search asks the machine the switch has picked.
  const machineSwitch = (
    <div role="group" aria-label="Machines" className="flex min-w-0 flex-1">
      <MachineSwitcher>
        {/* The machine tabs are the groups, and exactly one is always active. */}
        {switcherMachines.map((machine) => {
          const key = machineKey(machine.conn);
          const tally = tallies.get(key);
          const name = machineLabel(machine.conn);
          // Before the hiding threshold, a failed machine remains available for retry.
          // A successful response restores a hidden machine to its saved position.
          const isDown = machineRead(machine) === 'down';
          const retry = isDown ? retries.get(key) : undefined;
          return (
            <MachineTab
              key={key}
              isOn={scope === key}
              unread={tally?.unread ?? 0}
              lastActivityAt={machineLastActivity(machine)}
              isDown={isDown}
              note={retry === 'busy' ? 'Reconnecting…' : retry === 'failed' ? 'Unable to connect' : null}
              isNoteError={retry === 'failed'}
              label={isDown ? `Reconnect to ${name}` : undefined}
              title={isDown ? `${name} is not answering — ${machine.error}` : undefined}
              onClick={() => (isDown ? void retryMachine(machine.conn) : selectScope(key))}
            >
              {name}
            </MachineTab>
          );
        })}
      </MachineSwitcher>
    </div>
  );
  if (!showStrip) return null;
  return (
    <div role="group" aria-label="Machine bar" className="relative z-10 flex min-h-13 shrink-0 flex-wrap items-center gap-x-(--layout-gap) gap-y-(--layout-gap) border-t border-edge-strong bg-panel-2 pt-(--layout-control) pr-(--layout-sm) pb-(--layout-control) pl-(--layout-lg) mouse:pr-(--layout-control)">
      {machineSwitch}
      <div className="flex shrink-0 items-center gap-(--layout-gap)">
        {/* Only when no button can speak for it: a create started from this row's
            own menu belongs to no project header. Every header-started create
            wears its word INSIDE the button that was pressed. */}
        {creating && creating.at === null && (
          <span aria-live="polite" className="face-app type-navigation-badge text-dialog-hint">
            {creating.label}
          </span>
        )}
        {machineActions}
      </div>
    </div>
  );
}

function ProjectFolder({ view }: { view: SessionsView }) {
  const { projectFolder, setProjectFolder } = view.projectUpdates;
  const { load } = view.pollReader;
  const { folderMachine } = view.layout;
  if (!projectFolder || !folderMachine) return null;
  return (
    <ProjectFolderSheet
      label={machineLabel(projectFolder.conn)}
      mode={projectFolder.project ? 'move' : 'add'}
      at={projectFolder.at}
      client={clientFor(projectFolder.conn)}
      // A move opens beside the project's own folder; an add, beside the current one.
      startAt={projectFolder.fromHome ? null : projectFolder.project?.root ?? machineProject(folderMachine)?.path ?? null}
      knownRoots={
        new Set(
          projectGroups(folderMachine.overview, folderMachine.sessions ?? [])
            .map((group) => group.root)
            .filter(Boolean),
        )
      }
      onCancel={() => setProjectFolder(null)}
      onChoose={async (root: string) => {
        const { conn, project } = projectFolder;
        if (project) await clientFor(conn).updateProject(project.projectId, { root });
        else await clientFor(conn).ensureProject(root);
        await load();
        setProjectFolder(null);
      }}
    />
  );
}

export function SessionsScreen(props: Props) {
  const view = useSessionsView(props);
  const { onDiscardShare, share = null } = view.props;
  const { createError, setCreateError } = view.fleet;
  const failedMachine = createError?.missingRoot
    ? view.fleet.machines.find((machine) => machineKey(machine.conn) === createError.key)
    : undefined;
  const failedProject = failedMachine && projectGroups(failedMachine.overview, failedMachine.sessions ?? [])
    .find((group) => group.root === createError?.missingRoot && group.projectId);
  const { hintRef, pullPhase } = view.scroll;
  const { notices, sessionImport, sessionExport } = view.commands;
  const loadError = fleetError(view.fleet.machines);
  const { newSessionAtTop, newSessionRow } = view.layout;
  if (loadError) return null;
  return (
    <section
      aria-label="Sessions"
      className={`relative flex h-full min-h-0 w-full flex-col pl-(--layout-safe-left) pr-(--layout-safe-right) pt-0 transition-[opacity,transform,translate,scale,rotate] duration-200 starting:translate-y-1 starting:opacity-0 motion-reduce:transition-none`}
    >
      {/* A pending share belongs to the whole fleet, not the selected machine. */}
      {share && (
        <div className="shrink-0 px-(--layout-gutter) pt-(--layout-md)">
          <Alert
            variant="default"
            title="Sharing"
            dismiss={
              onDiscardShare ? { label: 'Discard the share', onClick: onDiscardShare } : undefined
            }
          >
            {shareSummary(share)} — pick a session, or start a new one
          </Alert>
        </div>
      )}
      {/* ON A PHONE THE CARD IS THE PAGE, AND IT DOES NOT BREATHE.
            It used to be `mx-(--layout-md)` with a full box and a height that followed its content,
            so every page of the pager resized the frame under the finger (page 74 has 1
            row) and the whole screen jumped; its two side rules also stole 12px of a
            390px glass for nothing. Full bleed, no vertical rules, and `h-full` keep the
            frame fixed while the rows scroll inside it. The final machine closes the list with
            one neutral 2px rule exactly where its content ends; machine identity stays in the
            switcher instead of becoming another frame around every section.
            At `sm` the card detaches from the viewport edges but still fills the
            available height. Its list owns overflow; the document never grows a second
            scrollbar or leaves an intrinsic-height strip above empty desktop paper. */}
      {/* AND IT IS NEVER A CARD ITSELF: it is the PAGE the project sheets stand on,
            on the glass exactly as on the desk. It keeps no frame — a container that
            holds objects with their own edges is not itself an object — and takes the
            derived page paper, one step under the sheet in either palette. THAT STEP
            IS WHAT A CORNER IS CUT OUT OF: for as long as this card carried the
            sheet's own paper on a phone, a round there would have cut paper out of
            the same paper, so the projects were square on the glass and sheets on the
            desk for no reason a reader could see. */}
      {/* Overlay the viewport edge so it stays visible while headers scroll underneath.
          Sharing the first header's pixel avoids a doubled rule or a layout shift. */}
      <div className="relative flex h-full min-h-0 flex-col overflow-hidden bg-page before:pointer-events-none before:absolute before:inset-x-0 before:top-0 before:z-20 before:border-t before:border-edge-strong sm:max-h-full">
        {/* The pull reports itself where the search door lives: it takes over the app bar
            until the finger releases, instead of inserting a new band above the list.

            IT HANGS IN THE APP'S OVERLAY LAYER, NOT IN THIS SCREEN. The band is pinned to
            the glass, which holds only while nothing above it is transformed — and the back
            swipe out of a session (`lib/edge-back`) drags this whole pane. A `fixed` element
            inside a transformed ancestor is pinned to THAT ancestor, so the band's resting
            place, one band height above the top, landed back on the glass under the app bar
            for the length of every stroke. */}
        {createPortal(<PullToSearchHint phase={pullPhase} ref={hintRef} />, overlayLayer().host)}
        {sessionExport.menu && <ExportChoices {...sessionExport.menu} />}
        <SessionImport {...sessionImport.input} />
        {/* The export toast hangs in the overlay layer too, so it shows above the session
            search, whose rows have the same export action. */}
        {notices.page &&
          createPortal(
            <div
              className={`pointer-events-none ${overlayLayer().position} top-[calc(0.75rem+env(safe-area-inset-top))] left-3 z-[60] flex w-[calc(100%-1.5rem)] max-w-sm flex-col`}
            >
              <NoticeToast notices={notices} />
            </div>,
            overlayLayer().host,
          )}
        {/* A create that failed has no button left to speak from once the order's own
            popover is gone, so the word lands on the paper the list is about to fill. */}
        {createError && (
          <div className="border-b border-edge bg-panel-2 px-(--layout-gutter) py-(--layout-sm)">
            <Alert variant="destructive" dismiss={{ label: 'Dismiss message', onClick: () => setCreateError(null) }}>
              <span className="wrap-anywhere">{createError.message}</span>
              {failedMachine && (
                <Button variant="plain" className="block underline" onClick={(event) => {
                  const at = menuPosition(event.currentTarget.getBoundingClientRect(), PANEL_SIZES.browse.width);
                  if (!at) return;
                  view.projectUpdates.setProjectFolder({ conn: failedMachine.conn, at, project: failedProject, fromHome: true });
                  setCreateError(null);
                }}>
                  {failedProject ? 'Change folder' : 'New project'}
                </Button>
              )}
            </Alert>
          </div>
        )}

        <ProjectsList view={view} />

        {!newSessionAtTop && newSessionRow && (
          <div className="shrink-0 border-t border-edge-strong">{newSessionRow}</div>
        )}
      </div>
      <MachineBar view={view} />
      <ProjectFolder view={view} />
      <SearchSessions view={view} />
    </section>
  );
}

type MachineSection = {
  machine: FleetMachine;
  reading: ProjectGroupReading;
  groups: ProjectGroupView[];
};

/**
 * One named section per machine: its projects, or the note that stands in for them.
 * The session list stands its rows on it.
 */
function MachineSections({
  spaces,
  sections,
  context,
  creation,
  projectActions,
}: {
  spaces: HTMLDivElement | null;
  sections: MachineSection[];
  context: SessionRowsContext;
  creation: ProjectCreation;
  /** A project's own verbs: rename, change folder, delete. */
  projectActions?: ProjectActions;
}) {
  // One machine holds the project selection at a time; its roots follow the list order.
  const [picks, setPicks] = useState<{ machine: string; roots: string[] } | null>(null);
  const pickAnchor = useRef<string | null>(null);
  const pickedRoots = new Set(picks?.roots);
  const pickings = new Map(
    sections.map(({ machine, groups }): [string, ProjectPicking] => {
      const key = machineKey(machine.conn);
      return [
        key,
        {
          roots:
            picks?.machine === key
              ? groups.filter((group) => pickedRoots.has(group.root)).map((group) => group.root)
              : [],
          groups,
          setRoots: (roots) => setPicks(roots.length > 0 ? { machine: key, roots } : null),
          readAnchor: () => pickAnchor.current,
          setAnchor: (root) => { pickAnchor.current = root; },
        },
      ];
    }),
  );
  const visibleSections = sections.filter(
    ({ machine, groups }) => groups.length > 0 || machineRead(machine) !== 'reading',
  );
  return (
    <div>
      {visibleSections.map(({ machine, groups, reading }, sectionIndex) => {
        const key = machineKey(machine.conn);
        return (
          <section key={key} aria-label={`${machineLabel(machine.conn)} projects`}>
            {/* Every machine keeps its own named panel and landmark, even when it
              is the only one in the fleet: the landmark is a NAME, not ink. */}
            {/* Reported (paraphrased: bin that rail on the left): a machine's
              hue used to run 2px down everything it owned and close it with a
              rule, and with three machines paired that stripe was the full
              height of the glass. The reader picks a machine in the switch
              above this list, not by comparing rows 800px apart, so where one
              computer ends is the trough this gap opens and the name its
              landmark carries — the first project of the second machine can
              still never read as the fifth project of the first. */}
            {sectionIndex > 0 && <MachineGap />}
            {/* The active tab directly above the card already names this machine, so
              the list has no second selected/unselected presentation to maintain. */}
            {groups.length === 0 ? (
              <Text as="p" variant="description" className="px-(--layout-gutter) py-(--layout-lg) text-center">
                {machineRead(machine) === 'down' ? 'This machine is not answering.' : 'No projects on this machine yet.'}
              </Text>
            ) : (
              groups.map((group, groupIndex) => (
                // Nothing separates two projects: the band that opens the next
                // one brings its own paper and its own rule in over the name.
                <ProjectGroup
                  spaces={spaces}
                  key={`${key}\u0000${group.root}`}
                  group={group}
                  machine={machine}
                  context={context}
                  reading={reading}
                  creation={creation}
                  projectActions={projectActions}
                  picking={pickings.get(key)}
                  // The order already put the machine's live work on top; the
                  // project it lands on is the one that opens by itself.
                  initiallyOpen={groupIndex === 0}
                />
              ))
            )}
          </section>
        );
      })}
    </div>
  );
}
