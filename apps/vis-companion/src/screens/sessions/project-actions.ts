import { deleteInOrder } from './delete-in-order';
import { useCallback, useEffect, useLayoutEffect, useRef, useState, type MouseEvent } from 'react';
import { COMPACT_MENU, MENU_WIDTH } from '@/components/ui/menu-sizes';
import type { SettingsTarget } from '../../lib/types';
import { EDGE_MARGIN, menuPosition, pointerAnchor, type AnchorBox } from '../../lib/anchored-menu';
import { GatewayError } from '../../lib/gateway';
import { isIosAppOnMac } from '../../lib/host';
import { hasHardwarePointer } from '../../lib/pointer';
import { isKeyboardInputElement } from '../../lib/viewport';
import type { ProjectGroupView } from '../../lib/fleet';
import type { useProjectSource, useGroupPages } from './project-pages';
import type { useProjectRows, useVisibleRows } from './project-rows';
import type { useSelectionScope, getRowSelection, SelectionSection } from './project-selection';
import type { ProjectGroupProps } from './SessionProjectGroups';

/** Where inside the group sheet the reader is standing (`ProjectGroup`). */
export type MenuStep =
  | { kind: 'root' }
  | { kind: 'bulk'; section: SelectionSection }
  | { kind: 'bulk-move'; section: SelectionSection }
  | { kind: 'new'; from?: 'project' }
  | { kind: 'group'; id: string }
  | { kind: 'delete'; id: string }
  | { kind: 'colour'; id: string }
  | { kind: 'project' }
  | { kind: 'manage' }
  | { kind: 'drop-project' }
  | { kind: 'archive-all'; ids?: string[]; preview: string[]; working: number }
  | { kind: 'archived-all'; archived: number; working: number }

/** Whether the open menu step belongs to the project's own menu, besides its root. */
export function fromProjectMenu(step: MenuStep | undefined): boolean {
  return (
    step?.kind === 'manage' ||
    step?.kind === 'drop-project' ||
    step?.kind === 'archive-all' ||
    step?.kind === 'archived-all' ||
    (step?.kind === 'new' && step.from === 'project')
  );
}

// Keep the same anchor when a compact menu opens a wider form or confirmation.
function placeMenu(step: MenuStep, anchor: AnchorBox, point?: { x: number; y: number }) {
  const compact = step.kind === 'project' || step.kind === 'manage';
  const width = compact ? Math.min(COMPACT_MENU.width, window.innerWidth - 2 * EDGE_MARGIN) : MENU_WIDTH;
  const at = menuPosition(point ? pointerAnchor(point, width) : anchor, width);
  if (!at) return null;
  return { step, anchor, point, at: compact ? { ...at, width } : at };
}

export function useGroupMenu(
  { setGroupsRead }: ReturnType<typeof useGroupPages>,
  {
    isGroupOpen, foldGroup, selectionScope, clearAnchor, setSelection,
  }: ReturnType<typeof useSelectionScope>,
  { selectedIds, selecting, clearPicks, exitSelectMode }: ReturnType<typeof getRowSelection>,
) {
  // Private Space names edit in their bands; the sheet holds only actions that need a choice.
  const [renamingGroupId, setRenamingGroupId] = useState<string | null>(null);
  const [settingsTarget, setSettingsTarget] = useState<SettingsTarget | null>(null);
  const [menu, setMenu] = useState<ReturnType<typeof placeMenu>>(null);
  const bulkMenu = menu?.step.kind === 'bulk' || menu?.step.kind === 'bulk-move' ? menu.step : null;
  const isBulkMenu = bulkMenu !== null;
  // A section whose rows left (a fold, a page, a search) ends its select mode and its menu.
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
    setFailure(null);
    setMenu(placeMenu(step, anchor.getBoundingClientRect(), point));
  }, []);
  const goTo = (step: MenuStep) => {
    setFailure(null);
    setMenu((held) => held && placeMenu(step, held.anchor, held.point));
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
  }, [isMenuOpen, isBusy, isBulkMenu, setSelection]);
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
          ? 'A session in this Space is still active. Archive it once its turn is done.'
          : failed instanceof GatewayError && failed.status === 409
            ? 'This project already has a Space with that name.'
            : 'That did not reach the machine. Try again.',
      );
    }
    setIsBusy(false);
  };
  return {
    renamingGroupId, setRenamingGroupId, settingsTarget, setSettingsTarget, menu, setMenu, bulkMenu,
    startSelectMode, runBulk, typed, setTyped, failure, setFailure, isBusy, setIsBusy, isRenamingProject,
    setIsRenamingProject, openMenu, goTo, attempt,
  };
}

export function getGroupActions(
  { root, sessions, conn, getClient }: ReturnType<typeof useProjectSource>,
  { setGroupsRead }: ReturnType<typeof useGroupPages>,
  { setRefiled, setPendingBulk }: ReturnType<typeof useProjectRows>,
  { painted }: ReturnType<typeof useVisibleRows>,
  { setMenu, setFailure, setIsBusy, goTo, attempt }: ReturnType<typeof useGroupMenu>,
) {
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
  return {
    deleteGroup, archiveAll, runProject,
  };
}

export function useProjectPicks(
  { group, projectActions, picking }: ProjectGroupProps,
  { root, conn }: ReturnType<typeof useProjectSource>,
  { pickedRoots, clearPicks }: ReturnType<typeof getRowSelection>,
  { openMenu }: ReturnType<typeof useGroupMenu>,
) {
  // SELECTING PROJECTS. Shift or Command (Control off Apple) on the header selects it like a
  // session row; a plain click folds it and ends the selection. Delete asks once, on the
  // header of the first selected project, for every selected project.
  const pickedSet = new Set(pickedRoots);
  const isPicked = pickedSet.has(root);
  const isPickLead = isPicked && pickedRoots[0] === root;
  const batch =
    isPicked && picking && pickedRoots.length > 1
      ? picking.groups.filter((one) => pickedSet.has(one.root))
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
    const others = picked.filter((one) => one.root !== root);
    const { kept: failures } = await deleteInOrder(others, (other) => projectActions.remove(conn, other));
    const kept = new Set(failures.map((other) => other.root));
    if (kept.size > 0) {
      picking.setRoots(picking.groups.map((one) => one.root).filter((one) => one === root || kept.has(one)));
      throw new Error(`${kept.size} of ${picked.length} projects could not be deleted.`);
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
  return {
    isPicked, batch, onPickClick, removePicked, sectionRef,
  };
}
