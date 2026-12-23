import { useCallback, useEffect, useLayoutEffect, useMemo, useRef, useState } from 'react';
import { archiveRefusal } from '../../components/archive-refusal';
import type { SessionRowCommands } from '../../components/SessionList';
import { MENU_WIDTH } from '@/components/ui/menu-sizes';
import { menuPosition, type MenuPosition } from '../../lib/anchored-menu';
import { notifySpaceChange, onSpaceChange } from '../../lib/space-changes';
import { sessionIsArchived, sessionSpaces } from '../../lib/fleet';
import type { Session } from '../../lib/wire.generated';
import type { GatewayConn } from '../../lib/types';
import type { useProjectSource, useDisclosure, useGroupPages } from './project-pages';
import type { useProjectRows, useVisibleRows } from './project-rows';
import type { useSelectionScope, useSelectionEvents } from './project-selection';

export function useSessionFiling(
  { isSpaces, base, root, conn, getClient, rowActions }: ReturnType<typeof useProjectSource>,
  { setGroupsRead }: ReturnType<typeof useGroupPages>,
  { searching }: ReturnType<typeof useDisclosure>,
  { setRefiled, setPendingArchives }: ReturnType<typeof useProjectRows>,
  { setPendingMoves }: ReturnType<typeof useVisibleRows>,
  { latestSelectedIds, latestPainted }: ReturnType<typeof useSelectionEvents>,
) {
  const filing = useRef(new Set<string>());
  const activeConnection = useRef<GatewayConn | null>(conn);
  useLayoutEffect(() => {
    activeConnection.current = conn;
    return () => { activeConnection.current = null; };
  }, [conn]);
  // The Spaces, every project and the open conversation show the same memberships.
  useEffect(() => onSpaceChange((source, changed) => {
    if (source !== base) return;
    setRefiled(held => new Map(held).set(changed.id, changed));
    if ((isSpaces || changed.root === root) && !filing.current.has(changed.id)) setGroupsRead(read => read + 1);
  }), [isSpaces, base, root, setRefiled, setGroupsRead]);
  // Overlay only the new memberships. On refusal the latest row (including live updates) wins.
  const fileSession = useCallback(
    async (session: Session, gid: string, isMember: boolean) => {
      const id = session.id;
      if (filing.current.has(id)) throw new Error('Already changing this session.');
      filing.current.add(id);
      const others = sessionSpaces(session).filter((space) => space !== gid);
      setPendingMoves((held) => new Map(held).set(id, isMember ? [...others, gid] : others));
      return (async () => {
        const changed = await getClient(conn).setSessionInGroup(id, gid, isMember);
        if (activeConnection.current === conn) notifySpaceChange(base, changed);
      })().finally(() => {
        filing.current.delete(id);
        setPendingMoves((held) => {
          const next = new Map(held);
          next.delete(id);
          return next;
        });
      });
    },
    [base, conn, getClient, setPendingMoves],
  );
  // A row's Archive applies to the whole selection.
  const putAway = rowActions.commands.archive;
  const putAwaySession = putAway ? async (session: Session, rowConn: GatewayConn, away: boolean) => {
    setPendingArchives((ids) => new Set(ids).add(session.id));
    return (async () => {
      const moved = await putAway(session, rowConn, away);
      setRefiled((held) => new Map(held).set(moved.id, moved));
      return moved;
    })().finally(() => {
      setPendingArchives((ids) => {
        const next = new Set(ids);
        next.delete(session.id);
        return next;
      });
    });
  } : undefined;
  const archiveSelected = putAwaySession ? async (session: Session, rowConn: GatewayConn, away: boolean) => {
    const held = new Set(latestSelectedIds.current);
    const others = held.size > 1 && held.has(session.id)
      ? latestPainted.current.filter(
          (row) => row.id !== session.id && held.has(row.id) && sessionIsArchived(row) !== away,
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
  const [dropFailure, setDropFailure] = useState<string | null>(null);
  return {
    fileSession, putAway, putAwaySession, archiveSelected, dropFailure, setDropFailure,
  };
}

export function useSpaceMenu(
  { rows }: ReturnType<typeof useProjectRows>,
  { shelved }: ReturnType<typeof useVisibleRows>,
) {
  // The row's Spaces action opens the same anchored popup on a phone and a desktop.
  const [spaceMenu, setSpaceMenu] = useState<{ id: string; at: MenuPosition; onBack?: () => void } | null>(null);
  // Read the row again, so that the marks follow each change while the popup is open.
  const spaceSource = spaceMenu && (rows.find((row) => row.id === spaceMenu.id) ??
    shelved.find((row) => row.id === spaceMenu.id));
  return { spaceMenu, setSpaceMenu, spaceSource };
}

export function useBulkDrop(
  { conn, getClient }: ReturnType<typeof useProjectSource>,
  { setGroupsRead }: ReturnType<typeof useGroupPages>,
  { painted }: ReturnType<typeof useVisibleRows>,
  {
    selectionScope, selection, setSelection, setMovingSelection,
  }: ReturnType<typeof useSelectionScope>,
  { fileSession, putAwaySession, setDropFailure }: ReturnType<typeof useSessionFiling>,
) {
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
  /** Add sessions to a Space, or take them out of it. */
  const fileSessions = async (ids: string[], gid: string, isMember: boolean) => {
    if (dropping.current) return;
    const known = new Map(painted.map((session) => [session.id, session]));
    const unique = [...new Set(ids)];
    // A row can come from a project of this machine. A session of another machine is unknown here.
    const rows = unique.map((id) => known.get(id) ?? getClient(conn).cachedSession(id));
    const moving: Session[] = [];
    const completed = new Set<string>();
    for (const row of rows) {
      if (!row) return;
      if (sessionSpaces(row).some((id) => id === gid) === isMember) completed.add(row.id);
      else moving.push(row);
    }
    if (moving.length === 0) return;
    dropping.current = true;
    setMovingSelection(selection);
    setDropFailure(null);
    await (async () => {
      const results = await Promise.allSettled(moving.map((session) => fileSession(session, gid, isMember)));
      results.forEach((result, index) => {
        if (result.status === 'fulfilled') completed.add(moving[index].id);
      });
      const failed = unique.length - completed.size;
      // A partial failure keeps only the failed rows selected for retry.
      if (completed.size > 0 && failed > 0) {
        setSelection((held) => {
          if (!held || held !== selection || held.scope !== selectionScope) return held;
          const remaining = held.ids.filter((id) => !completed.has(id));
          return remaining.length > 0 ? { ...held, ids: remaining } : null;
        });
      }
      if (completed.size > unique.length - moving.length) setGroupsRead((read) => read + 1);
      if (failed > 0)
        setDropFailure(`${failed} of ${moving.length} sessions could not be ${isMember ? 'added to' : 'removed from'} the Space. Try again.`);
    })().finally(() => {
      setMovingSelection(null);
      dropping.current = false;
    });
  };
  return {
    archiveBulk, fileSessions,
  };
}

export function useRowCommands(
  { getClient, rowActions, isVisible }: ReturnType<typeof useProjectSource>,
  { setRetitled }: ReturnType<typeof useProjectRows>,
  { latestSelectedIds, latestBatchDelete }: ReturnType<typeof useSelectionEvents>,
  { fileSession, putAway, archiveSelected, setDropFailure }: ReturnType<typeof useSessionFiling>,
  { setSpaceMenu }: ReturnType<typeof useSpaceMenu>,
) {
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
  const fileRef = useRef(fileSession);
  useLayoutEffect(() => {
    archiveRef.current = archiveSelected;
    deleteRef.current = requestDelete;
    fileRef.current = fileSession;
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
    [rowActions.commands, setRetitled],
  );
  const [leaveSpace] = useState(
    () => (session: Session, _conn: GatewayConn, gid: string) => {
      setDropFailure(null);
      void fileRef.current(session, gid, false).catch(
        () => setDropFailure('Could not remove this session from its Space. Try again.'),
      );
    },
  );
  const rowCommands = useMemo<SessionRowCommands>(
    () => ({
      ...rowActions.commands,
      requestDelete: deleteRow,
      rename: renameRow,
      archive: archiveSession,
      retain,
      leaveSpace,
      chooseSpaces: (session: Session, _conn: GatewayConn, anchor: HTMLElement, onBack?: () => void) => {
        const at = menuPosition(anchor.getBoundingClientRect(), MENU_WIDTH);
        if (!at) return;
        setSpaceMenu((held) => (held?.id === session.id ? null : { id: session.id, at, onBack }));
      },
    }),
    [archiveSession, renameRow, deleteRow, retain, rowActions.commands, leaveSpace, setSpaceMenu],
  );
  return { rowCommands };
}
