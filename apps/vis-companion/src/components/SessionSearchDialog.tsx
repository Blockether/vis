import { useEffect, useRef, type KeyboardEvent as ReactKeyboardEvent, type ReactNode } from 'react';
import { useBackLayer } from '../lib/edge-back';
import { SearchInput } from '@/components/ui/search-input';

/**
 * THE SESSION SEARCH IS A DIALOG OF ITS OWN.
 *
 * It used to be a mode of the session list: the app bar turned into the field and
 * the list under it filtered in place, so every search took over the sidebar the
 * reader was working from. Reported: a search needs its own dialog. The list now
 * stays as it was, and the search stands over it with its field and one flat list
 * of what it found (`SearchResultRows`).
 *
 * Closing the dialog clears the query, so the next search starts from recent sessions.
 * Up and Down move the picked session, in the field and in the list; Enter in the field
 * opens it.
 */
export function SessionSearchDialog({
  query,
  onQuery,
  onClose,
  activeId = null,
  onMove,
  onPick,
  results,
}: {
  /** What the field holds. */
  query: string;
  onQuery: (next: string) => void;
  /** Leave the search. The shell clears the query with it. */
  onClose: () => void;
  /** The row the arrows picked. It stays in view. */
  activeId?: string | null;
  /** Pick the next (1) or the previous (-1) session in the list. */
  onMove?: (step: 1 | -1) => void;
  /** Open the picked session. */
  onPick?: () => void;
  /** The sessions the search found, or the state that stands in for them. */
  results: ReactNode;
}) {
  const inputRef = useRef<HTMLInputElement>(null);
  // A layer while it is up: Escape and the phone's back close it, not the session under it.
  useBackLayer(onClose);
  // The caret belongs to the dialog that just opened: a search a human still has to
  // tap into asks for the tap twice.
  useEffect(() => {
    inputRef.current?.focus({ preventScroll: true });
  }, []);
  // Escape leaves, because a dialog that covers the screen has to be leavable without
  // aiming at a control. A key that something inside already handled stays its own.
  useEffect(() => {
    const onKey = (event: KeyboardEvent) => {
      if (event.key !== 'Escape' || event.defaultPrevented) return;
      event.preventDefault();
      onClose();
    };
    window.addEventListener('keydown', onKey);
    return () => window.removeEventListener('keydown', onKey);
  }, [onClose]);
  // Keep the picked row in view as the arrows move it.
  const resultsRef = useRef<HTMLDivElement>(null);
  useEffect(() => {
    if (!activeId) return;
    resultsRef.current
      ?.querySelector(`[data-result-key="${CSS.escape(activeId)}"]`)
      ?.scrollIntoView({ block: 'nearest' });
  }, [activeId]);
  const onArrow = (event: ReactKeyboardEvent) => {
    if (!onMove || event.defaultPrevented || event.altKey || event.ctrlKey || event.metaKey || event.shiftKey) return;
    if (event.nativeEvent.isComposing || (event.key !== 'ArrowDown' && event.key !== 'ArrowUp')) return;
    event.preventDefault();
    onMove(event.key === 'ArrowDown' ? 1 : -1);
  };
  // A rename field or an open menu inside a row keeps its own arrows.
  const onListKey = (event: ReactKeyboardEvent) => {
    if (event.target instanceof Element && event.target.closest('input, textarea, [role="menu"]')) return;
    onArrow(event);
  };
  const onFieldKey = (event: ReactKeyboardEvent) => {
    onArrow(event);
    if (event.key !== 'Enter' || !onPick || event.nativeEvent.isComposing) return;
    event.preventDefault();
    onPick();
  };
  return (
    // Cover the app name without taking its height away from the list.
    // A non-modal dialog: the transcript beside it stays usable.
    <section
      role="dialog"
      aria-label="Search sessions"
      data-slot="sidebar-search"
      className="absolute inset-x-0 bottom-0 top-[calc(0px-var(--rail-heading,0px))] z-30 flex min-h-0 flex-col overflow-hidden bg-panel font-mono"
    >
      <SearchInput
        ref={inputRef}
        className="min-h-[var(--rail-heading,0px)] gap-1.5 pr-[3px] [&>button:first-child]:pl-[7px] pointer-fine:pl-2 pointer-fine:pr-[9px] pointer-fine:[&>svg]:size-3.5"
        value={query}
        onChange={(event) => onQuery(event.target.value)}
        onClear={() => onQuery('')}
        onBack={onClose}
        onKeyDown={onFieldKey}
        placeholder="Search sessions…"
        aria-label="Search session titles and messages"
      />
      {/* One flat list under the field, as wide as the sidebar. */}
      <div
        ref={resultsRef}
        role="region"
        onKeyDown={onListKey}
        aria-label={query.trim() ? 'Matching sessions' : 'Recent sessions'}
        className="min-h-0 flex-1 touch-pan-y overflow-x-hidden overflow-y-auto overscroll-contain pb-3"
      >
        {results}
      </div>
    </section>
  );
}
