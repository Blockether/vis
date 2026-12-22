import { hidesSession, useRemovals } from './background-delete';
import { useCallback, useEffect, useLayoutEffect, useMemo, useRef, useState } from 'react';
import { isFavorite } from '../../lib/favorites';
import {
  machineKey,
  sessionIsArchived,
  sessionIsLive,
  sessionNeedsInput,
  sessionRowKey,
  sessionWasStopped,
} from '../../lib/fleet';
import type { ShelfRest } from '../../lib/gateway';
import { useListMotion } from '../../lib/list-motion';
import type { Session, SessionGroup, SessionGroupPage } from '../../lib/types';
import { unreadAfterVisit } from '../../lib/unread';
import {
  NO_ROWS,
  NO_REST,
  type useProjectSource,
  type usePageWindow,
  type useDisclosure,
  type useGroupPages,
  type useProjectPage,
  type useGroupShelves,
  type getPageBounds,
} from './project-pages';

/** One group as a band paints it: the gateway's row, or what a row itself said. */
export type GroupBandView = {
  id: string;
  name: string;
  color: string | null;
  count: number;
  archived: boolean;
};

export type GroupStatusCounts = {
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

const NO_GROUPS: SessionGroup[] = [];

export function useProjectRows(
  { sessions, conn, ownRows, getClient }: ReturnType<typeof useProjectSource>,
  { isGroupRevealing, isSessionRevealing, groupArchived, paged }: ReturnType<typeof usePageWindow>,
  { presentedGroups, groupArchive }: ReturnType<typeof useGroupPages>,
  { searching }: ReturnType<typeof useDisclosure>,
  { painting }: ReturnType<typeof getPageBounds>,
) {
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
  const shownGroups = presentedGroups?.view === groupArchived ? presentedGroups.groups : NO_GROUPS;
  const archivedGroupIds = useMemo(
    () => new Set(shownGroups.filter((group) => group.archived_at != null).map((group) => group.id)),
    [shownGroups],
  );
  const [pendingBulk, setPendingBulk] = useState<ReadonlySet<string> | null>(null);
  const [pendingArchives, setPendingArchives] = useState<ReadonlySet<string>>(() => new Set());
  const removals = useRemovals();
  const paints = useCallback(
    (session: Session) => {
      if (hidesSession(removals, getClient(conn).base, session)) return false;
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
    [removals, getClient, conn, searching, pendingArchives, pendingBulk, groupArchive, archivedGroupIds, isGroupRevealing, isSessionRevealing],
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
  return {
    local, refiled, setRefiled, retitled, setRetitled, shownGroups, setPendingBulk,
    setPendingArchives, paints, rows,
  };
}

export function getMatchingShelves(
  { groupArchived, bandOffset, paged }: ReturnType<typeof usePageWindow>,
  { groupsRead }: ReturnType<typeof useGroupPages>,
  { readGroupsAside }: ReturnType<typeof useProjectPage>,
  { groupedPage }: ReturnType<typeof useGroupShelves>,
) {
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
  return {
    matchedRows, matchedRest,
  };
}

export function useVisibleRows(
  { conn, getClient }: ReturnType<typeof useProjectSource>,
  { groupArchived, bandOffset }: ReturnType<typeof usePageWindow>,
  { presentedGroups }: ReturnType<typeof useGroupPages>,
  { searching }: ReturnType<typeof useDisclosure>,
  { local, refiled, retitled, paints, rows }: ReturnType<typeof useProjectRows>,
  { matchedRows }: ReturnType<typeof getMatchingShelves>,
) {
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
  return {
    shelved, setPendingMoves, painted,
  };
}

export function useFollowStar(
  { rows }: ReturnType<typeof useProjectRows>,
) {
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
  return {
    rowsRef,
  };
}

export function useGroupCatalog(
  { root, conn, getClient, isVisible, reads }: ReturnType<typeof useProjectSource>,
  { groupArchived, bandWindow, bandOffset }: ReturnType<typeof usePageWindow>,
  {
    groupsRead, acceptGroups,
  }: ReturnType<typeof useGroupPages>,
  { isShowing, searching }: ReturnType<typeof useDisclosure>,
  { answeredWall }: ReturnType<typeof useProjectPage>,
) {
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
      acceptGroups(answer);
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
    acceptGroups, isShowing, searching, matching, needsLegacyWall,
  ]);
}

export function useMatchedGroups(
  { groupArchived, bandOffset }: ReturnType<typeof usePageWindow>,
  { groupsRead, groupsReady, groups, setPresentedGroups }: ReturnType<typeof useGroupPages>,
  { matchedRows, matchedRest }: ReturnType<typeof getMatchingShelves>,
) {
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
  }, [groupsReady, groupsRead, groupArchived, bandOffset, groups, matchedRows, matchedRest, setPresentedGroups]);
}

export function useGroupBands(
  { isGroupRevealing }: ReturnType<typeof usePageWindow>,
  { groupArchive }: ReturnType<typeof useGroupPages>,
  { shownGroups }: ReturnType<typeof useProjectRows>,
  { rowsRef }: ReturnType<typeof useFollowStar>,
) {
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
  // A ROW WEARS ITS GROUP'S COLOUR, NEVER A COPY OF IT. The rail down a row and the band
  // over it read the SAME group, so a recolour lands on both in the same paint.
  // Reported in this Vis session with a screenshot (paraphrased: choosing a colour changed
  // some of the rows and left the others alone) — the rows were painting a copy stamped on
  // them when the gateway read them, which a later recolour could not reach.
  const groupById = useMemo(
    () => new Map(shownGroups.map((group) => [group.id, group])),
    [shownGroups],
  );
  return {
    bands, groupById,
  };
}

export function useFiledRows(
  { conn, openRow, readFloors }: ReturnType<typeof useProjectSource>,
  { groupArchived }: ReturnType<typeof usePageWindow>,
  { presentedGroups }: ReturnType<typeof useGroupPages>,
  { searching }: ReturnType<typeof useDisclosure>,
  { painted }: ReturnType<typeof useVisibleRows>,
  { bands, groupById }: ReturnType<typeof useGroupBands>,
) {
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
  return {
    filed,
  };
}

export function useMissingGroups(
  { groupArchived, bandOffset }: ReturnType<typeof usePageWindow>,
  { groupsRead, setGroupsRead, groupsReady, groups, presentedGroups }: ReturnType<typeof useGroupPages>,
  { matchedRows }: ReturnType<typeof getMatchingShelves>,
  { filed }: ReturnType<typeof useFiledRows>,
) {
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
  }, [filed, isPictured, setGroupsRead]);
}
