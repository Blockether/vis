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
 * stays as it was, and the search stands over the app with its field, the machine
 * it asks, the sessions it found and the messages that matched.
 *
 * On a phone, the message preview stays hidden until the query contains text.
 * Clearing the query hides it again, so recent sessions use the full available height.
 * From 40rem of dialog width, sessions and messages stay side by side, even before you type.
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
  scope = null,
  results,
  messages = null,
}: {
  /** What the field holds. */
  query: string;
  onQuery: (next: string) => void;
  /** Leave the search. The shell clears the query with it. */
  onClose: () => void;
  /** The session whose messages the pane shows. Its row stays in view. */
  activeId?: string | null;
  /** Pick the next (1) or the previous (-1) session in the list. */
  onMove?: (step: 1 | -1) => void;
  /** Open the picked session. */
  onPick?: () => void;
  /** The band under the field: where the search looks and what came back. */
  scope?: ReactNode;
  /** The sessions the search found, or the state that stands in for them. */
  results: ReactNode;
  /** The messages of the picked session; `null` leaves the pane empty while no session is listed. */
  messages?: ReactNode;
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
      ?.querySelector(`[data-session-id="${CSS.escape(activeId)}"]`)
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
      <div className="flex shrink-0 items-center gap-1 border-b border-edge-strong bg-panel-2 py-2 pl-3 pr-1">
        <div className="min-w-0 flex-1">
          <SearchField inputRef={inputRef} value={query} onValue={onQuery} onKeyDown={onFieldKey} />
        </div>
        <CloseButton aria-label="Close search" onClick={onClose} />
      </div>
        {scope && (
          <div className="sticky top-0 z-10 shrink-0 border-b border-edge-strong bg-panel-2 px-3 py-3 sm:px-4">
            {scope}
          </div>
        )}
        <div className="@container/search flex min-h-0 flex-1 flex-col">
          <div className="flex min-h-0 flex-1 flex-col @min-[40rem]/search:flex-row">
            {/* Rows answer their width to the pane they stand in (`@container`), exactly as
                they do in the list. */}
            <div
              ref={resultsRef}
              role="region"
              onKeyDown={onListKey}
              aria-label={query.trim() ? 'Matching sessions' : 'Recent sessions'}
              className="@container min-h-0 flex-1 touch-pan-y overflow-x-hidden overflow-y-auto overscroll-contain bg-page pb-3 @min-[40rem]/search:w-[clamp(20rem,45%,30rem)] @min-[40rem]/search:flex-none"
            >
              {results}
            </div>
            {/* On narrow dialogs, show messages below the sessions only while searching.
                Wide dialogs always show both panes side by side. */}
            <div
              className={`${query.trim() ? 'flex' : 'hidden'} h-[45%] min-h-0 min-w-0 shrink-0 flex-col border-t border-edge-strong @min-[40rem]/search:flex @min-[40rem]/search:h-auto @min-[40rem]/search:flex-1 @min-[40rem]/search:border-t-0 @min-[40rem]/search:border-l`}
            >
              {messages}
            </div>
          </div>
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
    />
  );
}
