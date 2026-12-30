import { Button } from '@/components/Button/Button';
import { SearchInput } from '@/components/SearchInput/SearchInput';
import { useDiffSearch } from './diff-search';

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
      <SearchInput
        type="text"
        onClear={() => onQuery('')}
        className="min-w-40 flex-1"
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
