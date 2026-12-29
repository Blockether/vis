import { removeInBackground, useRemovalNotices } from './background-delete';
import { deleteInOrder } from './delete-in-order';
import { useCallback, useLayoutEffect, useMemo, useRef, useState } from 'react';
import { useSessionExport } from '../../components/use-session-export';
import { useSessionImport } from '../../components/use-session-import';
import { useNotices } from '../../lib/use-notices';
import type { SessionListActions, SessionRowAction, SessionRowCommands } from '../../components/SessionList';
import type { ProjectActions, ProjectCreation } from './SessionProjectGroups';
import { PANEL_SIZES } from '@/components/ui/menu-sizes';
import { menuPosition, type MenuPosition } from '../../lib/anchored-menu';
import { favoriteRank, nextFavoriteRank } from '../../lib/favorites';
import { useCommands } from '../../lib/command-registry';
import { machineKey, projectPath, sessionSpaces, type FleetMachine, type ProjectGroupView } from '../../lib/fleet';
import { createAttempt, creationKey } from './creation-key';
import type { useFleet, useReadMarks } from './fleet-state';
import { clientFor, filterProjects, GatewayError, type GatewayClient, type ProjectWindows } from '../../lib/gateway';
import type { Session } from '../../lib/wire.generated';
import type { GatewayConn } from '../../lib/types';
import type { useMachineReader } from './fleet-reader';
import type { usePollReader } from './fleet-polling';
import type { Props } from '../SessionsScreen';

/**
 * How wide the folder browser is placed from. The sheet is RIGHT-aligned to the
 * control it hangs from, so the anchor math needs the width before it has ever been
 * measured — which is exactly why the number and the class that paints it live
 * together in `PANEL_SIZES` rather than being restated here.
 */
const BROWSE_WIDTH = PANEL_SIZES.browse.width;

export function useForget(
  { patchMachine }: ReturnType<typeof useFleet>,
) {
  // Apply a successful gateway deletion to exactly the machine that owned it. The
  // gateway already answered which ids disappeared, so neither a session nor a project
  // removal re-downloads the fleet merely to rediscover that answer.
  const forgetSessions = useCallback(
    (conn: GatewayConn, ids: string[], project?: Pick<ProjectGroupView, 'projectId' | 'root'>) => {
      const api = clientFor(conn);
      for (const sid of ids) {
        if (!api.isSessionDeleted(sid)) api.forgetDeletedSession(sid);
      }

      const gone = new Set(ids);
      patchMachine(machineKey(conn), (machine) => {
        const rows = machine.sessions;
        const sessions = rows && gone.size > 0 ? rows.filter((row) => !gone.has(row.id)) : rows;
        const overview = project && machine.overview
          ? filterProjects(machine.overview, (entry) =>
              project.projectId ? entry.project_id !== project.projectId : entry.root !== project.root,
            )
          : machine.overview;
        if (sessions === rows && overview === machine.overview) return machine;
        return { ...machine, sessions, overview };
      });
    },
    [patchMachine],
  );
  return {
    forgetSessions,
  };
}

export function useProjectUpdates(
  { onOpen }: Props,
  { setCreateError, patchMachine }: ReturnType<typeof useFleet>,
  { load }: ReturnType<typeof usePollReader>,
  { forgetSessions }: ReturnType<typeof useForget>,
) {
  // READS ASKED FOR ONE PROJECT, by machine and then by root: a session was created or forked
  // there. Only that project reads its page and wall again; the others keep theirs.
  const [projectNudges, setProjectNudges] = useState<
    ReadonlyMap<string, ReadonlyMap<string, number>>
  >(() => new Map());
  // The create in flight and the project header that started it. Only that
  // header replaces its plus with the busy word.
  const [creating, setCreating] = useState<{
    at: string | null;
    label: string;
  } | null>(null);
  const [projectFolder, setProjectFolder] = useState<{
    conn: GatewayConn;
    at: MenuPosition;
    /** The project that moves; absent when the chosen folder becomes a new project. */
    project?: ProjectGroupView;
    fromHome?: boolean;
  } | null>(null);
  // The create key of a new session whose request failed, by machine, project and Space.
  // A retry reuses it, so a create that reached the gateway is not made twice.
  const createKeysRef = useRef(new Map<string, string>());
  const nudgeProject = useCallback((key: string, root: string) => {
    setProjectNudges((current) => {
      const roots = new Map(current.get(key) ?? []);
      roots.set(root, (roots.get(root) ?? 0) + 1);
      return new Map(current).set(key, roots);
    });
  }, []);

  // ONE folder browser, opened from wherever the machine is named: the row above the card
  // when the list is scoped, and that machine's own band in the fleet view. It is anchored
  // on the button that was pressed, so the anchor travels with the verb.
  const openProjectFolder = useCallback((machine: FleetMachine, anchor: HTMLElement) => {
    const at = menuPosition(anchor.getBoundingClientRect(), BROWSE_WIDTH);
    if (!at) return;
    setProjectFolder({ conn: machine.conn, at });
  }, []);

  const createSession = useCallback(
    // `spaceId`: the reader asked on a SPACE's band, so the session is minted inside
    // that Space and the new row appears at the top of the band they started it in.
    async (on: GatewayConn, root: string, spaceId?: string, projectId?: string | null) => {
      const client = clientFor(on);
      const at = creationKey(client.base, root, spaceId);
      setCreateError(null);
      try {
        const idempotencyKey = createAttempt(createKeysRef.current, at);
        setCreating({ at, label: 'Creating...' });
        const session = await client.createSession({ root, projectId, spaceId, idempotencyKey });
        createKeysRef.current.delete(at);
        // Open before refreshing the fleet. The full list walk is background work,
        // while the session the reader just requested is their immediate destination.
        if (session.id) await onOpen(on, session.id, true);
        void load();
      } catch (cause) {
        const body = cause instanceof GatewayError ? cause.body as { error?: { type?: string } } | null : null;
        setCreateError(body?.error?.type === 'not-a-directory' && root
          ? { key: machineKey(on), message: `Folder unavailable: ${root}`, missingRoot: root }
          : { key: machineKey(on), message: (cause as Error).message });
      }
      setCreating(null);
    },
    [load, onOpen, setCreateError],
  );

  /** Copy the whole conversation and open the fork without waiting for the fleet read. */
  const forkSession = useCallback(
    async (session: Session, conn: GatewayConn) => {
      const forked = await clientFor(conn).forkSession(session.id);
      if (forked.id) await onOpen(conn, forked.id, true);
      void load();
    },
    [load, onOpen],
  );

  // The unit is the group ON THIS MACHINE, never "this project everywhere": the same
  // repo checked out on two machines is two projects and two deletes. A saved project is
  // one gateway request; a root-only group keeps the existing complete, best-effort walk.
  const removeProject = useCallback(
    async (project: ProjectGroupView, conn: GatewayConn) => {
      const api = clientFor(conn);
      if (project.projectId) {
        const deleted = await api.deleteProject(project.projectId);
        forgetSessions(conn, deleted, project);
        return;
      }

      const ids = await projectSessionIds(api, project.root);
      const { gone, kept } = await deleteInOrder(ids, (sid) => api.deleteSession(sid));
      const failed = kept.length;
      // A partial fan-out is exactly known too: successful ids leave while refusals keep
      // their rows. Only a complete answer removes the project itself from the overview.
      forgetSessions(conn, gone, failed === 0 ? project : undefined);
      if (failed > 0) throw new Error(`${failed} of ${ids.length} sessions could not be deleted.`);
    },
    [forgetSessions],
  );

  // Rename only the affected project. The next poll reconciles the overview.
  const projectActions = useMemo<ProjectActions>(
    () => ({
      rename: async (conn, group, name) => {
        await clientFor(conn).updateProject(group.projectId, { name });
        patchMachine(machineKey(conn), (machine) => {
          const overview = machine.overview;
          if (!overview) return machine;
          const projects = overview.projects.map((entry) =>
            entry.project_id === group.projectId ? { ...entry, name } : entry,
          );
          return { ...machine, overview: { ...overview, projects } };
        });
      },
      move: (conn, group, at) => setProjectFolder({ conn, at, project: group }),
      remove: (conn, target) => {
        const projects = Array.isArray(target) ? target : [target];
        removeInBackground(clientFor(conn).base, projects, (project) => removeProject(project, conn), projects[0]?.label);
      },
    }),
    [patchMachine, removeProject],
  );
  return {
    projectNudges, creating, projectFolder, setProjectFolder, nudgeProject, openProjectFolder, createSession,
    forkSession, projectActions,
  };
}

export function useFavorite(
  { patchMachine }: ReturnType<typeof useFleet>,
  { loadMachine }: ReturnType<typeof useMachineReader>,
  { nudgeProject }: ReturnType<typeof useProjectUpdates>,
) {
  // Optimistically update the star, revert on failure, then reload gateway-owned order.
  const toggleStar = useCallback(
    (session: Session, conn: GatewayConn) => {
      const key = machineKey(conn);
      const api = clientFor(conn);
      const before = favoriteRank(session);
      const starring = before === null;
      const withRank = (rank: number | null) => (machine: FleetMachine) =>
        machine.sessions
          ? {
              ...machine,
              sessions: machine.sessions.map((row) =>
                row.id === session.id ? { ...row, favorite_rank: rank } : row,
              ),
            }
          : machine;
      patchMachine(key, (machine) =>
        withRank(starring ? nextFavoriteRank(machine.sessions ?? []) : null)(machine),
      );
      void api
        .setSessionFavorite(session.id, starring)
        .then(async (row) => {
          patchMachine(key, withRank(favoriteRank(row)));
          await loadMachine(conn);
          // The gateway ranks a star first. The pages read that order again even when
          // the machine window looks unchanged, or the row waits for the next message.
          const overview = api.projectsOverview();
          const root = overview?.projects.find((project) => project.project_id === session.project_id)?.root;
          nudgeProject(key, (session.project_id && root) || projectPath(session));
        })
        .catch(() => patchMachine(key, withRank(before)));
    },
    [loadMachine, nudgeProject, patchMachine],
  );
  return {
    toggleStar,
  };
}

export function useRowActions(
  { patchMachine }: ReturnType<typeof useFleet>,
  { forgetSessions }: ReturnType<typeof useForget>,
) {
  // The row action belongs to one session on one machine. Renaming edits its title
  // inline; deleting asks through `ConfirmRow` exactly where that session row stood.
  // Forking from the row copies the whole conversation; a turn cuts it in the transcript.
  const [rowAction, setRowAction] = useState<SessionRowAction | null>(null);
  const startDelete = useCallback(
    (session: Session, conn: GatewayConn, ids?: string[], heights?: Record<string, number>) => {
      setRowAction({ mode: 'delete', session, conn, ...(ids && ids.length > 1 && { ids, heights }) });
    },
    [],
  );

  const cancelDelete = useCallback(() => setRowAction(null), []);

  const renameSession = useCallback(
    async (session: Session, conn: GatewayConn, title: string) => {
      const api = clientFor(conn);
      const key = machineKey(conn);
      // The gateway echoes the row it stored, so the new name arrives WITH the answer.
      // Ordering stays untouched: a row that jumps from under the thumb the instant it
      // is named reads as a bug, and the poll re-ranks it soon enough.
      const sid = session.id;
      const renamed = await api.renameSession(sid, title);
      patchMachine(key, (machine) => {
        const rows = machine.sessions;
        if (!rows || !rows.some((row) => row.id === sid)) return machine;
        return {
          ...machine,
          sessions: rows.map((row) =>
            row.id === sid ? { ...row, ...renamed, id: sid } : row,
          ),
        };
      });
    },
    [patchMachine],
  );

  const archiveSession = useCallback(
    async (session: Session, conn: GatewayConn, away: boolean) => {
      const sid = session.id;
      // The gateway stamps the row and echoes it back, so the band that paints the
      // other side of the archive lets the row go on the next paint, without a refetch.
      const moved = await clientFor(conn).setSessionArchived(sid, away);
      patchMachine(machineKey(conn), (machine) => {
        const rows = machine.sessions;
        if (!rows || !rows.some((row) => row.id === sid)) return machine;
        return {
          ...machine,
          sessions: rows.map((row) =>
            row.id === sid ? { ...row, ...moved, id: sid } : row,
          ),
        };
      });
      return moved;
    },
    [patchMachine],
  );

  function commitDelete() {
    if (rowAction?.mode !== 'delete') return;
    const { conn, ids, session } = rowAction;
    const api = clientFor(conn);
    setRowAction(null);
    removeInBackground(api.base, ids ?? [session.id], async (sid) => {
      await api.deleteSession(sid);
      forgetSessions(conn, [sid]);
    }, session.title);
  }

  // Deleting ONE session is confirmed IN the row, so the confirm has to reach
  // `commitDelete` from inside a memoised row. Through a ref, not a fresh
  // closure per paint: that would re-render every row of a 700-row list on
  // every poll.
  const commitRef = useRef<() => void>(() => {});
  useLayoutEffect(() => {
    commitRef.current = () => void commitDelete();
  });
  const confirmDelete = useCallback(() => commitRef.current(), []);
  const deleting = rowAction?.mode === 'delete' ? rowAction : null;
  return {
    startDelete, cancelDelete, renameSession, archiveSession, confirmDelete, deleting,
  };
}

/** As in Council: a Space is picked for the reader only when there is exactly one. */
function onlySpaceOf(row?: Session): string | undefined {
  const spaces = row ? sessionSpaces(row) : [];
  return spaces.length === 1 ? spaces[0] : undefined;
}

export function useSessionCommands(
  { onOpen, isVisible, openSession = null }: Props,
  { machines }: ReturnType<typeof useFleet>,
  { creating, createSession, forkSession }: ReturnType<typeof useProjectUpdates>,
  {
    startDelete, cancelDelete, renameSession, archiveSession, confirmDelete, deleting,
  }: ReturnType<typeof useRowActions>,
  { noteOpenedRead }: ReturnType<typeof useReadMarks>,
  { toggleStar }: ReturnType<typeof useFavorite>,
  { load }: ReturnType<typeof usePollReader>,
) {
  // THE OPEN SESSION'S ROW runs the Session verbs of the C-x keys and the palette.
  const openSessionRow = openSession
    ? machines
        .find((machine) => machineKey(machine.conn) === machineKey(openSession.conn))
        ?.sessions?.find((row) => row.id === openSession.sid)
    : undefined;
  const row = openSessionRow;
  const openRoot = row?.root;
  const notices = useNotices();
  useRemovalNotices(notices);
  // The import of a snapshot: the file picker, then the new session opens as a created one does.
  const sessionImport = useSessionImport(notices);
  const openImport = sessionImport.open;
  const importSnapshot = useCallback(
    (conn: GatewayConn, root: string, spaceId?: string) =>
      openImport(clientFor(conn), { root, spaceId }, (session) => {
        if (session.id) void onOpen(conn, session.id, true);
        void load();
      }),
    [openImport, onOpen, load],
  );
  const onlySpace = onlySpaceOf(row);
  // A guest creates sessions, but the gateway refuses every other verb.
  const canChange = !!openSession && !clientFor(openSession.conn).isMember;
  useCommands({
    'new-session':
      !!openSession && !!openRoot && (() => createSession(openSession.conn, openRoot, onlySpace, row?.project_id)),
    'import-session':
      canChange && !!openRoot && (() => importSnapshot(openSession.conn, openRoot, onlySpace)),
    'fork-session': canChange && !!row && row.turn_count > 0 && (() => forkSession(row, openSession.conn)),
    'archive-session': canChange && !!row && (() => archiveSession(row, openSession.conn, !row.archived_at)),
    // The delete is confirmed in the row, so it needs the list on screen.
    'delete-session': isVisible && canChange && !!row && (() => startDelete(row, openSession.conn)),
  });
  // The export of a row: the formats under the row action, then a toast with the result.
  const sessionExport = useSessionExport(notices);
  const openExport = sessionExport.open;
  const exportRow = useCallback(
    (session: Session, conn: GatewayConn, anchor: HTMLElement, onBack?: () => void) =>
      openExport(clientFor(conn), { id: session.id, title: session.title ?? '' }, anchor.getBoundingClientRect(), onBack),
    [openExport],
  );
  const rowCommands = useMemo<SessionRowCommands>(
    () => ({
      open: onOpen,
      press: (conn: GatewayConn, session: Session) => clientFor(conn).pressSession(session.id),
      read: noteOpenedRead,
      rename: renameSession,
      fork: forkSession,
      exportSession: exportRow,
      archive: archiveSession,
      isReadOnly: (conn: GatewayConn) => clientFor(conn).isMember,
      requestDelete: startDelete,
      toggleStar,
    }),
    [onOpen, noteOpenedRead, renameSession, forkSession, exportRow, archiveSession, startDelete, toggleStar],
  );
  const rowActions = useMemo<SessionListActions>(
    () => ({
      commands: rowCommands,
      deletion: {
        target: deleting,
        isBusy: false,
        error: null,
        confirm: confirmDelete,
        cancel: cancelDelete,
      },
    }),
    [rowCommands, deleting, confirmDelete, cancelDelete],
  );
  const projectCreation = useMemo<ProjectCreation>(
    () => ({ state: creating, start: createSession, importSnapshot }),
    [creating, createSession, importSnapshot],
  );
  return {
    notices, sessionImport, sessionExport, rowCommands, rowActions, projectCreation,
  };
}

/** How many rows one purge walk asks for at a time — a read nobody is watching. */
const PURGE_WALK = 200;

/**
 * Walk gateway project pages to collect the complete session ID set for purge.
 * Archived sessions are included: the project overview counts them, so a purge
 * that keeps them leaves the project in place.
 */
async function projectSessionIds(api: GatewayClient, root: string): Promise<string[]> {
  const pins: ProjectWindows = new Map();
  const ids: string[] = [];
  let after = '';
  for (;;) {
    const page = await api.listProjectPage(root, PURGE_WALK, after, pins, undefined, false, 'include');
    for (const session of page.rows) ids.push(session.id);
    if (!page.nextCursor || page.rows.length === 0 || ids.length >= page.total) break;
    after = page.nextCursor;
  }
  return ids;
}
