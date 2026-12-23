import { hidesSession, useRemovals } from './background-delete';
import { useCallback, useEffect, useLayoutEffect, useMemo, useRef, useState } from 'react';
import { isFavorite } from '../../lib/favorites';
import {
  machineKey,
  sessionIsArchived,
  sessionIsLive,
  sessionNeedsInput,
  sessionRowKey,
  sessionSpaces,
  sessionWasStopped,
} from '../../lib/fleet';
import type { ShelfRest } from '../../lib/gateway';
import { useListMotion } from '../../lib/list-motion';
import type { Session, Space, SpacePage } from '../../lib/wire.generated';
import { unreadAfterVisit } from '../../lib/unread';
import {
  NO_ROWS,
  NO_REST,
  type useProjectSource,
  type usePageWindow,
  type useDisclosure,
  type useSpacePages,
  type useProjectPage,
  type getPageBounds,
} from './project-pages';

/** One Space as a band paints it: the gateway's row, or what a row itself said. */
export type SpaceBandView = {
  id: string;
  name: string;
  color: string | null;
  count: number;
  archived: boolean;
};

export type SpaceStatusCounts = {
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
    (sessionSpaces(held).join() !== sessionSpaces(current).join() || sessionIsArchived(held) !== sessionIsArchived(current));
  const row = moved ? held : current;
  // Only the copy read before the rename is stale. Any other title is a newer read.
  const name = retitled.get(session.id);
  return name && row.title === name.from ? { ...row, title: name.to } : row;
}

const NO_SPACES: Space[] = [];

export function useProjectRows(
  { isSpaces, sessions, conn, ownRows, getClient }: ReturnType<typeof useProjectSource>,
  { isSpaceRevealing, isSessionRevealing, spacesArchived, paged }: ReturnType<typeof usePageWindow>,
  { presentedSpaces, spaceArchive }: ReturnType<typeof useSpacePages>,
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
  const shownSpaces = presentedSpaces?.view === spacesArchived ? presentedSpaces.spaces : NO_SPACES;
  const archivedSpaceIds = useMemo(
    () => new Set(shownSpaces.filter((space) => space.archived_at != null).map((space) => space.id)),
    [shownSpaces],
  );
  const [pendingBulk, setPendingBulk] = useState<ReadonlySet<string> | null>(null);
  const [pendingArchives, setPendingArchives] = useState<ReadonlySet<string>>(() => new Set());
  const removals = useRemovals();
  const paints = useCallback(
    (session: Session) => {
      if (hidesSession(removals, getClient(conn).base, session)) return false;
      if (searching) return true;
      if (pendingArchives.has(session.id) || pendingBulk?.has(session.id)) return false;
      if (!isSpaces) return sessionIsArchived(session) === isSessionRevealing;
      // A session goes away with its Spaces only when all of them are archived. Each band
      // paints its own view, so one archived Space is enough for the archive.
      const archivedSpaces = sessionSpaces(session).filter((gid) =>
        spaceArchive?.id === gid ? spaceArchive.archived : archivedSpaceIds.has(gid)).length;
      return isSpaceRevealing
        ? sessionIsArchived(session) || archivedSpaces > 0
        : !sessionIsArchived(session) && archivedSpaces < Math.max(1, sessionSpaces(session).length);
    },
    [isSpaces, removals, getClient, conn, searching, pendingArchives, pendingBulk, spaceArchive, archivedSpaceIds, isSpaceRevealing, isSessionRevealing],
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
    local, refiled, setRefiled, retitled, setRetitled, shownSpaces, setPendingBulk,
    setPendingArchives, paints, rows,
  };
}

export function getMatchingShelves(
  { spacesArchived, bandOffset, paged }: ReturnType<typeof usePageWindow>,
  { spacesRead }: ReturnType<typeof useSpacePages>,
) {
  // Each response can land first: never put a new band's name over the previous page's
  // sessions, or create an unnamed band from rows whose own page has not arrived yet.
  const matchedRows =
    paged?.view === spacesArchived && paged.bandOffset === bandOffset && paged.read === spacesRead
      ? paged.spaceSessions
      : null;
  // The counts of the shelf rows the same answer did not carry.
  const matchedRest = matchedRows === null ? NO_REST : (paged?.spaceSessionsRest ?? NO_REST);
  return {
    matchedRows, matchedRest,
  };
}

export function useVisibleRows(
  { conn, getClient }: ReturnType<typeof useProjectSource>,
  { spacesArchived, bandOffset }: ReturnType<typeof usePageWindow>,
  { presentedSpaces }: ReturnType<typeof useSpacePages>,
  { searching }: ReturnType<typeof useDisclosure>,
  { local, refiled, retitled, paints, rows }: ReturnType<typeof useProjectRows>,
  { matchedRows }: ReturnType<typeof getMatchingShelves>,
) {
  // A BAND IS NEVER CUT BY THE SESSION PAGE. The gateway answers the FILED sessions of
  // the bands on this page complete and beside the window (`?spaces=aside`), because a
  // Space is a shelf a reader reads whole: bands cut from the current page printed a name
  // with `none on this page` under it while its sessions sat four pages down, and a
  // session filed from the sheet left the very band that had just taken it. What IS paged
  // is the ARCHIVED wall of bands, and a shelf off that page is not painted here at all
  // (`&space_limit=`). The live wall is never paged, so every live shelf is painted. A
  // shelf shows its first `SHELF_ROWS` rows and a `Show more` rule under them.
  //
  // AND A FILED ROW NEVER FALLS BETWEEN TWO READS. The page and its shelves are one answer,
  // but the shelves are painted only once the Spaces read that names them has landed too:
  // a row that answer has just filed has already left the page, so it stands on its shelf
  // from that answer meanwhile. A row dropped onto a band painted there, vanished from the
  // whole project for the Spaces roundtrip, then came back.
  const shelved = useMemo(() => {
    const api = getClient(conn);
    // A query is answered over the whole project already; its hits are the list.
    if (searching) return NO_ROWS;
    if (presentedSpaces?.view !== spacesArchived) return NO_ROWS;
    const shown = new Set(presentedSpaces.rows.map((session) => session.id));
    const landed =
      matchedRows !== null && presentedSpaces.offset === bandOffset
        ? matchedRows.filter((session) => !shown.has(session.id))
        : NO_ROWS;
    return [...presentedSpaces.rows, ...landed]
      .filter((session) => !api.isSessionDeleted(session.id))
      .map((session) => settled(session, local, refiled, retitled))
      .filter(paints);
  }, [
    searching, presentedSpaces, spacesArchived, matchedRows, bandOffset, local, refiled, retitled,
    paints, getClient, conn,
  ]);
  // Every row this project is painting: the shelves, and the page under them. A verb
  // aimed at a row - a drop, a `Move...` - has to find it wherever it stands.
  const [pendingMoves, setPendingMoves] = useState<ReadonlyMap<string, string[]>>(() => new Map());
  const painted = useMemo(() => {
    const all = [...shelved, ...rows];
    if (!pendingMoves.size) return all;
    return all.map((row) => {
      const ids = pendingMoves.get(row.id);
      return ids === undefined ? row : { ...row, space_ids: ids };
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

export function useSpaceCatalog(
  { isSpaces, root, conn, getClient, isVisible, reads }: ReturnType<typeof useProjectSource>,
  { spacesArchived, bandWindow, bandOffset }: ReturnType<typeof usePageWindow>,
  {
    spacesRead, acceptSpaces,
  }: ReturnType<typeof useSpacePages>,
  { isShowing, searching }: ReturnType<typeof useDisclosure>,
  { answeredWall }: ReturnType<typeof useProjectPage>,
) {
  // THE SPACES OF THIS MACHINE are the GATEWAY's rather than this device's: a band that
  // exists here is a band every client of the machine paints. A project has none.
  // The gateway owns the Spaces and their archive stamps, not this device.
  // A matching project head carries the wall with its rows. The fleet head can
  // update live Space names without reading the project. Older gateways may need
  // a separate read. Showing the list again does not ask for that read by itself.
  const matching = answeredWall?.page && answeredWall.view === spacesArchived &&
    answeredWall.offset === bandOffset && answeredWall.read === spacesRead ? answeredWall : null;
  const needsLegacyWall = answeredWall?.page === null;
  const wallAsked = useRef('');
  const wallRead = useRef(0);
  const wallAnswer = useRef<typeof matching>(null);
  const wasVisible = useRef(isVisible);
  useEffect(() => {
    const isBack = isVisible && !wasVisible.current;
    wasVisible.current = isVisible;
    if (!isSpaces || !isVisible) return;
    const question = `${machineKey(conn)}\u0000${root}\u0000${spacesArchived}\u0000${bandOffset}\u0000${spacesRead}\u0000${reads}`;
    const newPage = matching?.page && matching !== wallAnswer.current ? matching : null;
    if (!newPage && (question === wallAsked.current || (isBack && wallAsked.current !== ''))) return;
    const api = getClient(conn);
    const take = (answer: SpacePage | null) => {
      wallAsked.current = question;
      wallRead.current = spacesRead;
      acceptSpaces(answer);
    };
    if (newPage) {
      wallAnswer.current = newPage;
      take(newPage.page);
      return;
    }
    const carried =
      spacesArchived === 'exclude' && !bandWindow && wallRead.current === spacesRead
        ? api.headSpaces()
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
        const answer = await api.listSpaces(control.signal, spacesArchived, bandWindow);
        if (live) take(answer);
      } catch {
        // A project whose Spaces cannot be read paints as an outside every Space one. Nothing
        // else in this band depends on them, and an unreachable machine is said once,
        // by its own band.
      }
    })();
    return () => {
      live = false;
      control.abort();
    };
  }, [
    isSpaces, conn, root, isVisible, spacesArchived, bandWindow, bandOffset, getClient, spacesRead, reads,
    acceptSpaces, isShowing, searching, matching, needsLegacyWall,
  ]);
}

export function useMatchedSpaces(
  { spacesArchived, bandOffset }: ReturnType<typeof usePageWindow>,
  { spacesRead, spacesReady, spaces, setPresentedSpaces }: ReturnType<typeof useSpacePages>,
  { matchedRows, matchedRest }: ReturnType<typeof getMatchingShelves>,
) {
  useEffect(() => {
    if (
      spacesReady?.view !== spacesArchived ||
      spacesReady.offset !== bandOffset ||
      spacesReady.read !== spacesRead ||
      matchedRows === null
    ) return;
    setPresentedSpaces((current) =>
      current?.view === spacesArchived &&
      current.offset === bandOffset &&
      current.spaces === spaces &&
      current.rows === matchedRows &&
      current.rest === matchedRest
        ? current
        : { view: spacesArchived, offset: bandOffset, spaces, rows: matchedRows, rest: matchedRest },
    );
  }, [spacesReady, spacesRead, spacesArchived, bandOffset, spaces, matchedRows, matchedRest, setPresentedSpaces]);
}

export function useSpaceBands(
  { isSpaceRevealing }: ReturnType<typeof usePageWindow>,
  { spaceArchive }: ReturnType<typeof useSpacePages>,
  { shownSpaces }: ReturnType<typeof useProjectRows>,
  { rowsRef }: ReturnType<typeof useFollowStar>,
) {
  // A band for every Space on this page of the wall. A Space only a ROW names is not
  // painted under a stand-in name while this device reads it: the row waits for the
  // band that names it (`askedForSpace` below).
  const bands = useMemo<SpaceBandView[]>(
    () =>
      shownSpaces
        .map((space) => ({
          id: space.id,
          name: space.name,
          color: space.color,
          count: space.session_count,
          archived: spaceArchive?.id === space.id ? spaceArchive.archived : space.archived_at != null,
        }))
        // A REVEAL PAINTS THE ARCHIVE'S OWN BANDS AND NOTHING ELSE. A session archived inside
        // a Space that is still active belongs to THAT Space's reveal, not to a band here.
        .filter((space) => space.archived === isSpaceRevealing),
    [shownSpaces, isSpaceRevealing, spaceArchive],
  );
  // A deleted, archived or new Space moves the bands and sessions below it. They slide to
  // their new places instead of jumping there.
  useListMotion(rowsRef, bands.map((band) => band.id));
  // A ROW WEARS ITS SPACE'S COLOUR, NEVER A COPY OF IT. The rail down a row and the band
  // over it read the SAME Space, so a recolour lands on both in the same paint.
  // Reported in this Vis session with a screenshot (paraphrased: choosing a colour changed
  // some of the rows and left the others alone) — the rows were painting a copy stamped on
  // them when the gateway read them, which a later recolour could not reach.
  const spaceById = useMemo(
    () => new Map(shownSpaces.map((space) => [space.id, space])),
    [shownSpaces],
  );
  return {
    bands, spaceById,
  };
}

export function useFiledRows(
  { isSpaces, conn, openRow, readFloors }: ReturnType<typeof useProjectSource>,
  { spacesArchived }: ReturnType<typeof usePageWindow>,
  { presentedSpaces }: ReturnType<typeof useSpacePages>,
  { searching }: ReturnType<typeof useDisclosure>,
  { painted }: ReturnType<typeof useVisibleRows>,
  { bands, spaceById }: ReturnType<typeof useSpaceBands>,
) {
  // WHERE EACH ROW IS FILED, AND WHICH OF THE TWO SETS IT IS IN. A Space's rows stay
  // CONTIGUOUS under its own name, and a session in several Spaces stands in each of them.
  // A filed row is NOT in the list of its project, which keeps the project's own order.
  const filed = useMemo(() => {
    const banded = new Set(bands.map((band) => band.id));
    const bySpace = new Map<string, Session[]>();
    const statuses = new Map<string, SpaceStatusCounts>(
      bands.map((band) => [band.id, { awaiting: 0, live: 0, stopped: 0, unread: 0 }]),
    );
    const loose: Session[] = [];
    // The Spaces rows name that this page of the wall does not hold.
    const unread = new Set<string>();
    const seen = new Set<string>();
    // The shelves first, then the page: a row the reader just filed is on both until
    // the next poll lands, and it belongs to its band either way.
    for (const session of painted) {
      if (seen.has(session.id)) continue;
      seen.add(session.id);
      if (!isSpaces) {
        // A session in a Space stands there. A run parked on the reader is said here too.
        if (sessionSpaces(session).length === 0 || sessionNeedsInput(session)) loose.push(session);
        continue;
      }
      for (const gid of sessionSpaces(session)) {
        // Only the live wall can miss a Space: a Space is made live. On the archived wall a
        // row filed under a live Space is expected, and asking again finds no band for it.
        if (!spaceById.has(gid) && spacesArchived === 'exclude') unread.add(gid);
        if (!banded.has(gid)) continue;
        const held = bySpace.get(gid);
        if (held) held.push(session);
        else bySpace.set(gid, [session]);
        // Count complete, deduplicated Space rows, not the loose page or expanded rows.
        const counts = statuses.get(gid)!;
        if (!sessionIsArchived(session) && spaceById.get(gid)?.archived_at == null) {
          if (sessionNeedsInput(session)) counts.awaiting += 1;
          else if (sessionIsLive(session)) counts.live += 1;
          const key = sessionRowKey(conn, session.id);
          if (key !== openRow && unreadAfterVisit(session, readFloors?.get(key)) > 0) {
            if (sessionWasStopped(session)) counts.stopped += 1;
            else counts.unread += 1;
          }
        }
      }
    }
    // The rows a shelf limit kept on the gateway count with the rows this band holds.
    const rest = new Map<string, ShelfRest>();
    if (!searching && presentedSpaces?.view === spacesArchived) {
      for (const part of presentedSpaces.rest) {
        if (!banded.has(part.space_id)) continue;
        rest.set(part.space_id, part);
        if (spaceById.get(part.space_id)?.archived_at != null) continue;
        const counts = statuses.get(part.space_id)!;
        counts.awaiting += part.awaiting;
        counts.live += part.live;
        counts.stopped += part.stopped;
        counts.unread += part.unread;
      }
    }
    return { bySpace, statuses, loose, unread, rest };
  }, [isSpaces, painted, bands, spaceById, conn, openRow, readFloors, searching, presentedSpaces, spacesArchived]);
  return {
    filed,
  };
}

export function useMissingSpaces(
  { spacesArchived, bandOffset }: ReturnType<typeof usePageWindow>,
  { spacesRead, setSpacesRead, spacesReady, spaces, presentedSpaces }: ReturnType<typeof useSpacePages>,
  { matchedRows }: ReturnType<typeof getMatchingShelves>,
  { filed }: ReturnType<typeof useFiledRows>,
) {
  // A ROW CAN NAME A SPACE THIS DEVICE HAS NOT READ: it was made on another client after
  // this page of the wall was read. Ask for the Spaces again ONCE per such id, and only
  // after the reads under way have answered: asking while they were still out cancelled
  // the very reads that were bringing the names.
  const askedForSpace = useRef(new Set<string>());
  const isPictured =
    spacesReady?.view === spacesArchived &&
    spacesReady.offset === bandOffset &&
    spacesReady.read === spacesRead &&
    presentedSpaces?.spaces === spaces &&
    presentedSpaces.rows === matchedRows;
  useEffect(() => {
    if (!isPictured) return;
    let missing = false;
    for (const gid of filed.unread) {
      if (askedForSpace.current.has(gid)) continue;
      askedForSpace.current.add(gid);
      missing = true;
    }
    if (missing) setSpacesRead((read) => read + 1);
  }, [filed, isPictured, setSpacesRead]);
}
