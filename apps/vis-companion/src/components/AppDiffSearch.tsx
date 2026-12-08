import { useEffect, useMemo, useRef, useState, type RefObject } from 'react';

import { Button } from '@/components/ui/button';
import { Input } from '@/components/ui/input';
import {
  anchorKey,
  findDiffMatches,
  type AppDiffFile,
  type AppDiffLine,
  type DiffSearchOptions,
} from '../lib/app-diff';

/** The time for the rows around a match to mount after the scroll to it. */
const DIFF_SEARCH_SETTLE_MS = 150;
/** The input of a person who scrolls. */
const SCROLL_INPUTS = ['wheel', 'touchmove', 'pointerdown'] as const;
const SCROLL_KEYS = new Set(['ArrowUp', 'ArrowDown', 'PageUp', 'PageDown', 'Home', 'End', ' ']);

function isEditable(target: EventTarget | null): boolean {
  return target instanceof HTMLElement && (target.isContentEditable || /^(INPUT|TEXTAREA|SELECT)$/.test(target.tagName));
}

/** One state owner for find-in-diff, occurrence navigation, and focus return. */
export function useDiffSearch(
  files: readonly AppDiffFile[],
  container: RefObject<HTMLDivElement | null>,
  revealMatch: (line: AppDiffLine | undefined) => void,
) {
  const [findOpen, setFindOpen] = useState(false);
  const [query, setQuery] = useState('');
  const [matchIndex, setMatchIndex] = useState(0);
  const [searchOptions, setSearchOptions] = useState<DiffSearchOptions>({});
  const matches = useMemo(() => findDiffMatches(files, query, searchOptions), [files, query, searchOptions]);
  const currentResult = matches.length ? matches[matchIndex % matches.length] : undefined;
  const currentMatch = currentResult?.line;
  const searchAnchor = currentMatch ? anchorKey(currentMatch.anchor) : undefined;
  useEffect(() => {
    if (!searchAnchor) return;
    const reveal = () =>
      container.current
        ?.querySelector('[data-search-current="true"]')
        ?.scrollIntoView({ block: 'center', inline: 'nearest' });
    reveal();
    // The rows around the match mount after the scroll. WebKit moved the scroll as they did,
    // by thousands of pixels near the end of a long file, so reveal the match again after them,
    // unless the person scrolls first.
    const settled = window.setTimeout(() => {
      cancel();
      reveal();
    }, DIFF_SEARCH_SETTLE_MS);
    const onKey = (event: KeyboardEvent) => {
      if (SCROLL_KEYS.has(event.key) && !isEditable(event.target)) cancel();
    };
    const cancel = () => {
      window.clearTimeout(settled);
      for (const type of SCROLL_INPUTS) window.removeEventListener(type, cancel, true);
      window.removeEventListener('keydown', onKey, true);
    };
    for (const type of SCROLL_INPUTS) window.addEventListener(type, cancel, { capture: true, passive: true });
    window.addEventListener('keydown', onKey, true);
    return cancel;
  }, [container, searchAnchor, currentResult?.start]);
  const moveMatch = (delta: number) => {
    if (!matches.length) return;
    const next = (matchIndex + delta + matches.length) % matches.length;
    setMatchIndex(next);
    revealMatch(matches[next]?.line);
  };
  const toggleSearchOption = (key: keyof DiffSearchOptions) => {
    const next = { ...searchOptions, [key]: !searchOptions[key] };
    setSearchOptions(next);
    setMatchIndex(0);
    revealMatch(findDiffMatches(files, query, next)[0]?.line);
  };
  const closeFind = () => {
    setFindOpen(false);
    setQuery('');
    container.current?.focus();
  };
  const input = useRef<HTMLInputElement>(null);
  const show = () => {
    setFindOpen(true);
    input.current?.focus();
  };
  const onQuery = (value: string) => {
    setQuery(value);
    setMatchIndex(0);
    revealMatch(findDiffMatches(files, value, searchOptions)[0]?.line);
  };
  return {
    findOpen,
    query,
    matchIndex,
    matches,
    searchOptions,
    currentResult,
    searchAnchor,
    show,
    closeFind,
    moveMatch,
    toggleSearchOption,
    onQuery,
    input,
  };
}

/** The search controls stay independent from code layout and comment state. */
export function DiffSearch({ search }: { search: ReturnType<typeof useDiffSearch> }) {
  const {
    findOpen,
    query,
    matchIndex,
    matches,
    searchOptions,
    closeFind,
    moveMatch,
    toggleSearchOption,
    onQuery,
    input,
  } = search;
  if (!findOpen) return null;
  return (
    <form
      className="diff-search"
      role="search"
      onSubmit={(event) => {
        event.preventDefault();
        moveMatch(1);
      }}
      onKeyDown={(event) => {
        if (event.nativeEvent.isComposing || event.keyCode === 229) return;
        if (event.key === 'Escape') {
          event.preventDefault();
          event.stopPropagation();
          closeFind();
        }
        if (event.key === 'Enter' && event.shiftKey) {
          event.preventDefault();
          moveMatch(-1);
        }
      }}
    >
      <Input
        // The diff stylesheet sets the field size and border. Keep the input in the flex row.
        size="none"
        className="contents before:content-none after:content-none"
        autoFocus
        ref={input}
        aria-label="Find in diff"
        aria-keyshortcuts="Enter Shift+Enter Escape"
        placeholder="Find in diff"
        value={query}
        onChange={(event) => onQuery(event.target.value)}
      />
      <Button
        type="button"
        variant="diff-action"
        aria-label="Match case"
        title="Match case"
        aria-pressed={Boolean(searchOptions.caseSensitive)}
        onClick={() => toggleSearchOption('caseSensitive')}
      >
        Aa
      </Button>
      <Button
        type="button"
        variant="diff-action"
        aria-label="Whole word"
        title="Whole word"
        aria-pressed={Boolean(searchOptions.wholeWord)}
        onClick={() => toggleSearchOption('wholeWord')}
      >
        Ab|
      </Button>
      <Button
        type="button"
        variant="diff-action"
        aria-label="Regular expression"
        title="Regular expression"
        aria-pressed={Boolean(searchOptions.regex)}
        onClick={() => toggleSearchOption('regex')}
      >
        .*
      </Button>
      <output aria-live="polite">
        {matches.length ? `${(matchIndex % matches.length) + 1} of ${matches.length}` : 'No results'}
      </output>
      <Button
        type="button"
        variant="diff-action"
        aria-label="Previous match"
        title="Previous match (Shift+Enter or ⌘/Ctrl+Shift+G)"
        aria-keyshortcuts="Shift+Enter Meta+Shift+g Control+Shift+g"
        disabled={!matches.length}
        onClick={() => moveMatch(-1)}
      >
        Previous
      </Button>
      <Button type="submit" variant="diff-action" aria-label="Next match" title="Next match (Enter or ⌘/Ctrl+G)" aria-keyshortcuts="Enter Meta+g Control+g" disabled={!matches.length}>
        Next
      </Button>
      <Button type="button" variant="diff-action" title="Close find (Escape)" aria-keyshortcuts="Escape" onClick={closeFind}>
        Close
      </Button>
    </form>
  );
}
