import { useCallback, useEffect, useLayoutEffect, useRef, useState, type MouseEvent } from 'react';
import { isFavorite } from '../../lib/favorites';
import { isIosAppOnMac } from '../../lib/host';
import { hasHardwarePointer } from '../../lib/pointer';
import { isKeyboardInputElement } from '../../lib/viewport';
import { SHELF_ROWS, nestAgentSessions, shelfRows } from './agent-nesting';
import { MOTION_KEY } from '../../lib/list-motion';
import { NO_ROWS, type useProjectSource, type usePageWindow, type useDisclosure } from './project-pages';
import type { Session } from '../../lib/wire.generated';
import type { GatewayConn } from '../../lib/types';
import type { useVisibleRows, useSpaceBands, useFiledRows, SpaceBandView } from './project-rows';
import type { ProjectGroupProps } from './SessionProjectGroups';

// null names the loose Sessions set; Space ids name their own bands.
export type SelectionSection = string | null;

export type SectionSelection = {
  count: number;
  total: number;
  toggleAll: () => void;
};

const NO_ROOTS: readonly string[] = [];

function selectedSectionIds(
  section: SelectionSection | undefined,
  listed: Session[],
  searching: boolean,
  bands: SpaceBandView[],
  spaceShelf: (id: string) => ReturnType<typeof shelfRows>,
) {
  if (section === null) return nestAgentSessions(listed).map(({ session }) => session.id);
  if (section === undefined || searching || !bands.some((band) => band.id === section)) return [];
  return spaceShelf(section).shown.map(({ session }) => session.id);
}

export function useSelectionScope(
  { needle }: ReturnType<typeof useProjectSource>,
  { isSessionRevealing, archived, spacesArchived, spacePage, shelfLimits }: ReturnType<typeof usePageWindow>,
  { isShowing, searching }: ReturnType<typeof useDisclosure>,
  { painted }: ReturnType<typeof useVisibleRows>,
  { bands }: ReturnType<typeof useSpaceBands>,
  { filed }: ReturnType<typeof useFiledRows>,
) {
  const selectionScope = JSON.stringify([
    spacePage, needle, archived, spacesArchived, isShowing,
  ]);
  const anchor = useRef<{ id: string; scope: string } | null>(null);
  const clearAnchor = useCallback(() => { anchor.current = null; }, []);
  const markAnchor = useCallback((id: string) => { anchor.current = { id, scope: selectionScope }; }, [selectionScope]);
  // A starred row stands in Pinned, above the projects; a search still finds it here.
  const listed = searching || isSessionRevealing
    ? (searching ? painted : filed.loose)
    : filed.loose.filter((session) => !isFavorite(session));
  const spaceShelf = (id: string) =>
    shelfRows(nestAgentSessions(filed.bySpace.get(id) ?? NO_ROWS), shelfLimits[id] ?? SHELF_ROWS);
  // Subagent sessions stand under the session that started them, in shift-selection order too.
  const visibleIds = searching
    ? nestAgentSessions(listed).map(({ session }) => session.id)
    : [
        ...bands.flatMap((band) => spaceShelf(band.id).shown.map(({ session }) => session.id)),
        ...nestAgentSessions(listed).map(({ session }) => session.id),
      ];
  const [selection, setSelection] = useState<{
    scope: string;
    ids: string[];
    section?: SelectionSection;
  } | null>(null);
  // Keep the source selection until the batch settles, even if every row has left it.
  const [movingSelection, setMovingSelection] = useState<typeof selection>(null);
  const section = selection?.section;
  const sectionIds = selectedSectionIds(section, listed, searching, bands, spaceShelf);
  const requestedIds = new Set(selection?.ids);
  const selectedIds = selection?.scope === selectionScope
    ? (section === undefined ? visibleIds : sectionIds).filter((id) => requestedIds.has(id))
    : [];
  const selecting = selection?.scope === selectionScope && sectionIds.length > 0 &&
    (selection.ids.length === 0 || selectedIds.length > 0) ? section : undefined;
  const selectedSet = new Set(selectedIds);
  if (section !== undefined && selecting === undefined && selection !== movingSelection) setSelection(null);

  return {
    listed, spaceShelf, selectionScope, anchor, markAnchor, clearAnchor, selection,
    sectionIds, selectedIds, selecting, selectedSet, setSelection, setMovingSelection,
  };
}

export function getRowSelection(
  { picking }: ProjectGroupProps,
  { previewId, preview }: ReturnType<typeof useProjectSource>,
  { searching }: ReturnType<typeof useDisclosure>,
  { bands }: ReturnType<typeof useSpaceBands>,
  {
    listed, spaceShelf, sectionIds, selectedIds, selecting, selectedSet, selectionScope, markAnchor, clearAnchor, setSelection,
  }: ReturnType<typeof useSelectionScope>,
) {
  // A project selection and a session selection never stand together, so one Delete key
  // has one batch to ask about.
  const pickedRoots = picking?.roots ?? NO_ROOTS;
  const hasPicks = pickedRoots.length > 0;
  const clearPicks = () => {
    if (picking && picking.roots.length > 0) picking.setRoots([]);
  };

  const exitSelectMode = () => {
    setSelection(null);
    clearAnchor();
  };
  const togglePick = (id: string) => {
    if (selecting === undefined || !sectionIds.includes(id)) return;
    markAnchor(id);
    setSelection((held) => {
      if (!held || held.scope !== selectionScope || held.section !== selecting) return held;
      const had = new Set(held.ids);
      const ids = sectionIds.filter((sid) => sid === id ? !had.has(sid) : had.has(sid));
      return ids.length > 0 ? { ...held, ids } : null;
    });
  };
  const sectionSelection: SectionSelection | undefined = selecting === undefined ? undefined : {
    count: selectedIds.length,
    total: sectionIds.length,
    toggleAll: () => {
      if (selectedIds.length > 0) exitSelectMode();
      else setSelection({ scope: selectionScope, section: selecting, ids: sectionIds });
    },
  };

  // A SEARCH PREVIEWS BEFORE IT OPENS. The pane beside the list shows one row's matching
  // messages: a press on another row moves the pane to it, and a press on the row it
  // already shows opens that session. The terminal switcher does the same with its
  // cursor and Enter.
  const previews = (id: string): boolean => {
    if (!preview || previewId === id) return false;
    preview(id);
    return true;
  };
  // Rows of one selectable section, in the order a range runs.
  const sectionIdsOf = (target: SelectionSection): string[] =>
    (target === null ? nestAgentSessions(listed) : spaceShelf(target).shown).map(({ session }) => session.id);
  // A session can stand in several Spaces, so the pressed row names its own band.
  const sectionOf = (id: string, row: Element): SelectionSection | undefined => {
    if (new Set(sectionIdsOf(null)).has(id)) return null;
    if (searching) return undefined;
    const place = row.closest(`[${MOTION_KEY}^="space:"]`)?.getAttribute(MOTION_KEY);
    return bands.find((band) => place === `space:${band.id}`)?.id;
  };
  return {
    sectionIds, selectedIds, selecting, selectedSet, pickedRoots, hasPicks, clearPicks,
    exitSelectMode, togglePick, sectionSelection, previews, sectionIdsOf, sectionOf,
  };
}

export function useSelectionEvents(
  { conn, rowActions }: ReturnType<typeof useProjectSource>,
  { painted }: ReturnType<typeof useVisibleRows>,
  { selectionScope, anchor, markAnchor, clearAnchor, selection, setSelection }: ReturnType<typeof useSelectionScope>,
  {
    selectedIds, selecting, hasPicks, clearPicks, exitSelectMode, togglePick, previews, sectionIdsOf,
    sectionOf,
  }: ReturnType<typeof getRowSelection>,
) {
  const latestDeleteSelection = useRef<() => boolean>(() => false);
  // Every batch action changes sessions, and a guest changes none.
  const isReadOnly = rowActions.commands.isReadOnly?.(conn) ?? false;
  // Command (Control off Apple) or Shift on a row starts the same select mode as the
  // menu, in that row's own Space or in the loose sessions.
  const onSelectionClick = (id: string, event: MouseEvent<HTMLButtonElement>): boolean => {
    // On Apple hardware Command selects; Control is the row's context-menu gesture.
    const isApple = isIosAppOnMac() || /Mac|iP(ad|hone|od)/.test(navigator.platform || navigator.userAgent);
    const isPointer = hasHardwarePointer();
    if (isPointer && isApple && event.ctrlKey) return true;
    if (isReadOnly || !isPointer || !((isApple ? event.metaKey : event.ctrlKey) || event.shiftKey)) {
      markAnchor(id);
      if (selecting === undefined) setSelection(null);
      return previews(id);
    }
    event.preventDefault();
    clearPicks();
    const target = sectionOf(id, event.currentTarget);
    if (target === undefined) return true;
    const ids = sectionIdsOf(target);
    const inSection = new Set(ids);
    const held = selection?.scope === selectionScope && selection.section === target
      ? selection.ids.filter((sid) => inSection.has(sid))
      : [];
    let next: string[];
    if (event.shiftKey) {
      const start = anchor.current?.scope === selectionScope ? ids.indexOf(anchor.current.id) : -1;
      const end = ids.indexOf(id);
      const from = start < 0 ? end : start;
      if (start < 0) markAnchor(id);
      next = ids.slice(Math.min(from, end), Math.max(from, end) + 1);
    } else {
      markAnchor(id);
      next = held.includes(id) ? held.filter((sid) => sid !== id) : [...held, id];
    }
    const picked = new Set(next);
    setSelection(next.length > 0
      ? { scope: selectionScope, section: target, ids: ids.filter((sid) => picked.has(sid)) }
      : null);
    return true;
  };
  // `SessionRow` is memoized, and a closure made per row per render re-rendered every row
  // whenever this list rendered. Rows share one handler for the life of the list, which
  // runs this render's selection through a ref.
  const latestSelectionClick = useRef(onSelectionClick);
  const latestPick = useRef(togglePick);
  const latestSelectedIds = useRef(selectedIds);
  const latestPainted = useRef(painted);
  const latestBatchDelete = useRef<(ids: string[], target: GatewayConn) => boolean>(() => false);
  // One confirm on the first selected row deletes every selected session. It stands the
  // height of every selected row, and the other selected rows step aside while it asks.
  const requestBatchDelete = (ids: string[], target: GatewayConn): boolean => {
    const first = latestPainted.current.find((session) => session.id === ids[0]);
    if (!first) return false;
    const heights = Object.fromEntries(
      ids.map((id) => [
        id,
        document.querySelector<HTMLElement>(`[data-session-row="${id}"]`)?.clientHeight ?? 0,
      ]),
    );
    rowActions.commands.requestDelete(first, target, ids, heights);
    return true;
  };
  const deleteSelection = (): boolean => {
    if (selectedIds.length === 0 || !requestBatchDelete(selectedIds, conn)) return false;
    if (selecting !== undefined) exitSelectMode();
    return true;
  };
  useLayoutEffect(() => {
    latestSelectionClick.current = onSelectionClick;
    latestPick.current = togglePick;
    latestSelectedIds.current = selectedIds;
    latestPainted.current = painted;
    latestDeleteSelection.current = deleteSelection;
    latestBatchDelete.current = requestBatchDelete;
  });
  useEffect(() => {
    if (!hasPicks) return;
    setSelection(null);
    clearAnchor();
  }, [hasPicks, clearAnchor, setSelection]);
  useEffect(() => {
    if (selecting === undefined && selectedIds.length === 0) return;
    const onKey = (event: KeyboardEvent) => {
      if (event.key === 'Escape') {
        event.preventDefault();
        setSelection(null);
        clearAnchor();
        return;
      }
      // Delete, or the Mac delete key (Backspace), asks to delete the whole selection.
      // A key typed into a field still edits that field.
      if (event.key !== 'Delete' && event.key !== 'Backspace') return;
      if (event.metaKey || event.ctrlKey || event.altKey) return;
      if (isKeyboardInputElement(event.target as Element | null)) return;
      if (latestDeleteSelection.current()) event.preventDefault();
    };
    window.addEventListener('keydown', onKey);
    return () => window.removeEventListener('keydown', onKey);
  }, [selecting, selectedIds.length, clearAnchor, setSelection]);
  const [onRowPick] = useState(() => (id: string) => latestPick.current(id));
  const [onRowSelectionClick] = useState(
    () => (id: string, event: MouseEvent<HTMLButtonElement>) => latestSelectionClick.current(id, event),
  );
  return {
    latestSelectedIds, latestPainted, latestBatchDelete, requestBatchDelete, onRowPick, onRowSelectionClick,
  };
}
