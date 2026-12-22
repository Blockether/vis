import { useCallback, useEffect, useLayoutEffect, useMemo, useRef, useState } from 'react';
import { archiveRefusal } from '../../components/archive-refusal';
import type { SessionRowCommands } from '../../components/SessionList';
import { MENU_WIDTH } from '@/components/ui/menu-sizes';
import { menuPosition, type MenuPosition } from '../../lib/anchored-menu';
import { notifySpaceChange, onSpaceChange } from '../../lib/space-changes';
import { sessionIsArchived } from '../../lib/fleet';
import type { GatewayConn, Session } from '../../lib/types';
import type { useProjectSource, useDisclosure, useGroupPages } from './project-pages';
import type { useProjectRows, useVisibleRows, useGroupBands } from './project-rows';
import type { useSelectionScope, useSelectionEvents } from './project-selection';

export function useSessionFiling(
  { base, root, conn, getClient, rowActions }: ReturnType<typeof useProjectSource>,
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
  // The open conversation and the sidebar can both change this link.
  useEffect(() => onSpaceChange((source, project, moved) => {
    if (source !== base || project !== root) return;
    setRefiled(held => new Map(held).set(moved.id, moved));
    if (!filing.current.has(moved.id)) setGroupsRead(read => read + 1);
  }), [base, root, setRefiled, setGroupsRead]);
  // Overlay only the destination. On refusal the latest row (including live updates) wins.
  const assignGroup = useCallback(
    async (session: Session, gid: string | null) => {
      const id = session.id;
      if (filing.current.has(id)) throw new Error('Already moving this session.');
      filing.current.add(id);
      setPendingMoves((held) => new Map(held).set(id, gid));
      return (async () => {
        const moved = await getClient(conn).assignSessionGroup(id, gid);
        if (activeConnection.current === conn) notifySpaceChange(base, root, moved);
      })().finally(() => {
        filing.current.delete(id);
        setPendingMoves((held) => {
          const next = new Map(held);
          next.delete(id);
          return next;
        });
      });
    },
    [base, root, conn, getClient, setPendingMoves],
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
  // One session's row, wherever it stands: inside a group's area, or under the
  // project itself with everything nobody filed. A drop onto either area runs the
  // same filing verb as the row's `Move...` action.
  const [dropFailure, setDropFailure] = useState<string | null>(null);
  return {
    assignGroup, putAway, putAwaySession, archiveSelected, dropFailure, setDropFailure,
  };
}

export function useMoveSession(
  { setGroupsRead }: ReturnType<typeof useGroupPages>,
  { rows }: ReturnType<typeof useProjectRows>,
  { shelved }: ReturnType<typeof useVisibleRows>,
  { assignGroup }: ReturnType<typeof useSessionFiling>,
) {
  // The row's Move action opens the same anchored popup on a phone and a desktop.
  const [moveMenu, setMoveMenu] = useState<{ id: string; at: MenuPosition; onBack?: () => void } | null>(null);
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
  return {
    moveMenu, setMoveMenu, moveFailure, setMoveFailure, moveBusy, moving, moveSource, moveChoicesRef,
    moveSession,
  };
}

export function useBulkDrop(
  { conn }: ReturnType<typeof useProjectSource>,
  { setGroupsRead }: ReturnType<typeof useGroupPages>,
  { painted }: ReturnType<typeof useVisibleRows>,
  {
    selectionScope, selection, setSelection, setMovingSelection,
  }: ReturnType<typeof useSelectionScope>,
  { assignGroup, putAwaySession, setDropFailure }: ReturnType<typeof useSessionFiling>,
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
      // failed rows for retry.
      // A whole move keeps its rows selected in the section they moved to.
      if (completed.size > 0 && failed === 0) {
        setSelection((held) =>
          held && held === selection && held.scope === selectionScope && held.section !== undefined ? { ...held, section: gid } : held,
        );
      }
      if (completed.size > 0 && failed > 0) {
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
  return {
    archiveBulk, dropSessions,
  };
}

export function useRowCommands(
  { getClient, rowActions, isVisible }: ReturnType<typeof useProjectSource>,
  { setGroupsRead }: ReturnType<typeof useGroupPages>,
  { setRetitled }: ReturnType<typeof useProjectRows>,
  { bands }: ReturnType<typeof useGroupBands>,
  { latestSelectedIds, latestBatchDelete }: ReturnType<typeof useSelectionEvents>,
  { assignGroup, putAway, archiveSelected, setDropFailure }: ReturnType<typeof useSessionFiling>,
  { setMoveMenu, setMoveFailure, moving }: ReturnType<typeof useMoveSession>,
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
  const assignRef = useRef(assignGroup);
  useLayoutEffect(() => {
    archiveRef.current = archiveSelected;
    deleteRef.current = requestDelete;
    assignRef.current = assignGroup;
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
  // The row's own verb opens an anchored popup only when there is a group to choose.
  const rowCommands = useMemo<SessionRowCommands>(
    () => ({
      ...rowActions.commands,
      requestDelete: deleteRow,
      rename: renameRow,
      archive: archiveSession,
      retain,
      ...(bands.length > 0 && {
        moveToGroup: (session: Session, _conn: GatewayConn, anchor: HTMLElement, onBack?: () => void) => {
          if (moving.current) return;
          const at = menuPosition(anchor.getBoundingClientRect(), MENU_WIDTH);
          if (!at) return;
          setMoveFailure(null);
          setMoveMenu((held) => (held?.id === session.id ? null : { id: session.id, at, onBack }));
        },
      }),
    }),
    [archiveSession, bands.length, renameRow, deleteRow, retain, rowActions.commands, moving, setMoveFailure, setMoveMenu],
  );
  // The project's only group is the one this row is under, so there is no other
  // destination to choose: Remove from Space acts directly. A refused move leaves the row put.
  const [ungroupSession] = useState(
    () => (session: Session) => {
      setDropFailure(null);
      void assignRef.current(session, null).then(
        () => setGroupsRead((read) => read + 1),
        () => setDropFailure('Could not remove this session from its Space. Try again.'),
      );
    },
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
  return {
    rowCommands, soleGroupCommands,
  };
}
