import { useEffect, useMemo, useRef, useState, type RefObject } from 'react';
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
