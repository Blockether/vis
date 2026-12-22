import { useCallback, useEffect, useMemo, useRef, useState } from 'react';
import { machineKey } from '../../lib/fleet';
import type { ProjectWindows, ShelfRest } from '../../lib/gateway';
import { projectFoldKey, projectRevealKey, readProjectFold, writeProjectFold } from '../../lib/project-fold';
import type { BandWindow, SessionGroup, ArchiveView, Session, SessionGroupPage } from '../../lib/types';
import { SHELF_ROWS } from './agent-nesting';
import type { ProjectGroupProps } from './SessionProjectGroups';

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

// A page whose read has not answered yet paints nothing rather than rows from
// another place in the project (`ProjectGroup`).
export const NO_ROWS: Session[] = [];
export const NO_REST: ShelfRest[] = [];

/**
 * How many of a project's ARCHIVED groups stand on one page of them.
 *
 * Live groups are never paged: a group gathers sessions, and a band off the page hides
 * them, so the live wall is read whole. The archive keeps growing as groups are put away,
 * so it alone is cut into pages, at the TUI's step (`state/archived-groups-page-size`).
 */
const ARCHIVED_GROUPS_PAGE = 15;

export function useProjectSource(
  { group, machine, context, reading, creation }: ProjectGroupProps,
) {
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
  return {
    project, root, sessions, tally, conn, ownRows, getClient, drafts, needle, rowActions, openRow, previewId,
    preview, readFloors, pageSize, isVisible, revision, pageCheck, reads, creating, onNewSession,
    importSnapshot, base, pendingDeleteId,
  };
}

export function usePageWindow(
  { root, conn, getClient, needle, pageSize }: ReturnType<typeof useProjectSource>,
) {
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
  // THE LIST GROWS, IT IS NOT TURNED. A project shows its newest rows and reads
  // one more step from the top each time the reader scrolls to its end.
  const [steps, setSteps] = useState(1);
  const depth = steps * pageSize;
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
  const resetPage = () => {
    asked.current = '';
    setPaged(null);
    setSteps(1);
  };
  const showHeldPage = useCallback((limit: number, groupsRead: number) => {
    const api = getClient(conn);
    const question = `${limit}\u0000${bandWindow ? bandOffset : ''}\u0000${shelfLimit}`;
    if (question !== asked.current) {
      asked.current = question;
      const held = api.heldProjectPage(root, limit, '', pins.current, archived, bandWindow, shelfLimit);
      if (held)
        setPaged({
          rows: held.rows,
          total: held.total,
          awaiting: held.awaiting,
          grouped: held.grouped ?? NO_ROWS,
          groupedRest: held.groupedRest ?? NO_REST,
          bandOffset,
          view: archived,
          read: groupsRead,
        });
    }
  }, [getClient, conn, bandWindow, bandOffset, shelfLimit, root, archived]);
  return {
    resetPage, showHeldPage, setSteps, depth, groupRevealKey, sessionRevealKey, isGroupRevealed, setIsGroupRevealed, isSessionRevealed,
    setIsSessionRevealed, isGroupRevealing, isSessionRevealing, archived, groupArchived, groupPage,
    setGroupPage, bandWindow, bandOffset, pins, shelfLimits, setShelfLimits, shelfLimit, paged,
    setPaged,
  };
}

export function useDisclosure(
  { reading, initiallyOpen }: ProjectGroupProps,
  { root, conn, needle }: ReturnType<typeof useProjectSource>,
) {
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
  const [lastFold, setLastFold] = useState<typeof foldAll>();
  if (foldAll !== lastFold) {
    setLastFold(foldAll);
    if (foldAll) setIsOpen(foldAll.open);
  }
  useEffect(() => {
    if (foldAll) writeProjectFold(foldKey, foldAll.open);
  }, [foldAll, foldKey]);
  // A FILTER is a fleet-wide question and its answer may not sit behind a fold: while
  // a query is on, every project that still has rows shows them. The fold the reader
  // set is untouched and is back the moment the query is.
  const isShowing = isOpen || needle !== '';
  const searching = needle !== '';
  return {
    fold, isShowing, searching,
  };
}

export function useGroupPages(
  { root, conn, getClient }: ReturnType<typeof useProjectSource>,
  {
    resetPage, groupRevealKey, sessionRevealKey, setIsGroupRevealed, setIsSessionRevealed, archived,
    groupArchived, setGroupPage, bandWindow, bandOffset, paged,
  }: ReturnType<typeof usePageWindow>,
  { fold }: ReturnType<typeof useDisclosure>,
) {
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
  const [groups, setGroups] = useState<SessionGroup[]>([]);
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
    resetPage();
    fold(true);
  };
  // The last item may have been restored on another device.
  useEffect(() => {
    if (archived === 'only' && paged?.view === 'only' && paged.total === 0) {
      writeProjectFold(sessionRevealKey, false);
      setIsSessionRevealed(false);
    }
  }, [archived, paged, sessionRevealKey, setIsSessionRevealed]);

  const acceptGroups = useCallback((answer: SessionGroupPage | null) => {
    if (groupArchived === 'only' && answer?.total === 0) {
      writeProjectFold(groupRevealKey, false);
      setIsGroupRevealed(false);
      setGroupPage(1);
    }
    setGroups((current) => keepUnchanged(current, answer?.groups ?? []));
    setGroupTotal(answer?.total ?? 0);
    setGroupsReady({ view: groupArchived, offset: bandOffset, read: groupsRead });
    noteRefresh('groups', groupsRead);
  }, [groupArchived, bandOffset, groupsRead, noteRefresh, groupRevealKey, setIsGroupRevealed, setGroupPage]);
  return {
    groupTotal, groups, setGroups, acceptGroups, groupsRead, setGroupsRead, groupsReady,
    presentedGroups, setPresentedGroups, groupArchive, setGroupArchive, noteRefresh, revealGroups,
    revealSessions,
  };
}

export function useProjectPage(
  { root, conn, getClient, isVisible, revision, pageCheck }: ReturnType<typeof useProjectSource>,
  {
    depth, archived, groupArchived, bandWindow, bandOffset, pins, showHeldPage, shelfLimit, setPaged,
  }: ReturnType<typeof usePageWindow>,
  { groupsRead, noteRefresh }: ReturnType<typeof useGroupPages>,
  { isShowing, searching }: ReturnType<typeof useDisclosure>,
) {
  // THE PAGE IS ASKED FOR, NOT SLICED.
  //
  // A folded group asks for nothing — the read IS the paint, and a project nobody
  // opened has no page to be wrong. A query is the one answer this device holds
  // COMPLETE (the search fanout narrows a list it was given), so its pages are cut
  // below instead of read here.
  //
  // A HIDDEN LIST READS ONLY FOR A MOVE. Behind an open session a page is read only
  // for a `revision` that no page read answered yet: the read after a sent message.
  // The reader then goes back to the new order. Hiding the list reads nothing, and a
  // hidden read warms no transcript and reads no page ahead.
  // Only a head in the wall's own view can answer it. Remember an absent page too:
  // an older gateway needs a separate wall read, which can then run in parallel.
  const readGroupsAside = groupArchived !== archived;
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
  const pageRevision = useRef(revision);
  useEffect(() => {
    if (!isShowing || searching) return;
    if (!isVisible && revision === pageRevision.current) return;
    const control = new AbortController();
    let live = true;
    // Every read asks from the top of the project, as deep as the list has grown.
    const limit = depth;
    const api = getClient(conn);
    // A page this group already HOLDS paints in the frame of the tap that asked for
    // it. Only when the question changed: a poll that moved the list under an unchanged
    // page must not repaint it from a validator that is about to be revalidated anyway.
    // The window over the BANDS is part of that question: the shelves are the other half
    // of this answer, so turning their page repaints from the page held for it.
    showHeldPage(limit, groupsRead);
    const answersWall = !readGroupsAside;
    const noteWall = (page: SessionGroupPage | null | undefined) => {
      answerWall(page ?? null, archived, bandOffset, groupsRead);
      noteRefresh('page', groupsRead);
    };
    void (async () => {
      try {
        const answer = await api.listProjectPage(
          root,
          limit,
          '',
          pins.current,
          control.signal,
          true,
          archived,
          bandWindow,
          isVisible,
          shelfLimit,
        );
        if (!live) return;
        pageRevision.current = revision;
        setPaged((held) => ({
          rows: keepUnchanged(held?.rows ?? NO_ROWS, answer.rows),
          total: answer.total,
          awaiting: answer.awaiting,
          grouped: keepUnchanged(held?.grouped ?? NO_ROWS, answer.grouped),
          groupedRest: answer.groupedRest ?? NO_REST,
          bandOffset,
          view: archived,
          read: groupsRead,
        }));
        if (answersWall) noteWall(answer.groupPage);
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
    conn, root, depth, isVisible, isShowing, searching, archived, bandWindow,
    bandOffset, getClient, groupsRead, revision, pageCheck, noteRefresh, readGroupsAside, answerWall,
    shelfLimit, showHeldPage, pins, setPaged,
  ]);
  return {
    readGroupsAside, answeredWall, answerWall,
  };
}

export function useGroupShelves(
  { root, conn, getClient, isVisible, revision, pageCheck }: ReturnType<typeof useProjectSource>,
  { groupArchived, bandWindow, bandOffset, pins, shelfLimit }: ReturnType<typeof usePageWindow>,
  { groupsRead, noteRefresh }: ReturnType<typeof useGroupPages>,
  { isShowing, searching }: ReturnType<typeof useDisclosure>,
  { readGroupsAside, answerWall }: ReturnType<typeof useProjectPage>,
) {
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
    bandOffset, getClient, groupsRead, revision, pageCheck, noteRefresh, answerWall, shelfLimit, pins,
  ]);
  return {
    groupedPage,
  };
}

export function getPageBounds(
  { sessions, tally, pageSize }: ReturnType<typeof useProjectSource>,
  {
    depth, isSessionRevealing, groupArchived, groupPage, setGroupPage, bandWindow, paged,
  }: ReturnType<typeof usePageWindow>,
  { groupTotal, presentedGroups }: ReturnType<typeof useGroupPages>,
  { searching }: ReturnType<typeof useDisclosure>,
) {
  // The project's own total, as the gateway counted it. Under a query the complete
  // answer is on this device, and then what is on screen is the honest count.
  const total = searching ? sessions.length : (paged?.total ?? tally.count);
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
  // A DEEPER READ ARRIVES OVER THE ROWS BEFORE IT, NEVER OVER A HOLE. The rows last
  // answered stay on the glass until the next answer lands. Before the first answer the
  // list opens on what this device holds of this project, out of the machine's window.
  const pageRows = paged?.rows ?? null;
  // Those held rows are a HEAD, so they are only painted when they can fill the first
  // step. A group that would paint three rows and swap them for twelve waits the read out.
  const held = sessions.slice(0, pageSize);
  // AND THE MACHINE'S HEAD WINDOW IS THE ACTIVE LIST. A reveal has only its own read to
  // paint from, so it waits that read out rather than opening on the rows it is not about.
  const headFills = !isSessionRevealing && held.length >= Math.min(pageSize, tally.count);
  const painting = searching
    ? sessions.slice(0, depth)
    : (pageRows ?? (headFills ? held : NO_ROWS));
  // The end of the list asks for one more step once the last one has landed.
  const hasMore = painting.length >= depth && depth < total;
  // Reset the page when removing a band shrinks the wall.
  if (groupPage > groupPageCount) setGroupPage(1);
  return {
    groupPageCount, shownGroupPage, painting, hasMore,
  };
}
