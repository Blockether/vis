import { useEffect, useRef, type KeyboardEvent as ReactKeyboardEvent, type ReactNode, type RefObject } from 'react';
import { SearchIcon } from './icons';
import { useBackLayer } from '../lib/edge-back';
import { CloseButton } from '@/components/ui/button';
import { Input } from '@/components/ui/input';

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
    inputRef.current?.focus();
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
    // It stands IN the sidebar, over the list it searches, not as a popup over the app.
    // A non-modal dialog: the transcript beside it stays usable.
    <section
      role="dialog"
      aria-label="Search sessions"
      data-slot="sidebar-search"
      className="absolute inset-0 z-30 flex min-h-0 flex-col bg-panel"
    >
      <div className="flex shrink-0 items-center gap-3 border-b border-edge-strong bg-panel-2 py-2 pl-3 pr-3">
        <div className="min-w-0 flex-1">
          <SearchField inputRef={inputRef} value={query} onValue={onQuery} onKeyDown={onFieldKey} />
        </div>
        {/* With a mouse, Escape closes the search, so the X is only for touch, which has no Escape. */}
        <CloseButton aria-label="Close search" onClick={onClose} className="mouse:hidden" />
      </div>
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

/** The dialog's field owns its value, its clear action and the focus that clearing returns. */
function SearchField({
  inputRef,
  value,
  onValue,
  onKeyDown,
}: {
  inputRef: RefObject<HTMLInputElement | null>;
  value: string;
  onValue: (value: string) => void;
  onKeyDown: (event: ReactKeyboardEvent) => void;
}) {
  return (
    <Input
      ref={inputRef}
      value={value}
      onChange={(event) => onValue(event.target.value)}
      onKeyDown={onKeyDown}
      type="search"
      enterKeyHint="search"
      autoCorrect="off"
      autoCapitalize="none"
      spellCheck={false}
      placeholder="Search titles and messages…"
      aria-label="Search session titles and messages"
      icon={<SearchIcon className="size-3" />}
      // The caret already says where typing goes; the accent ring only shouted it.
      inputClassName="focus:border-field-edge focus:ring-0"
    />
  );
}
