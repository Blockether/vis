import { Fragment, type ReactNode } from 'react';
import type { SessionMatch, SessionMatchHit } from '../lib/gateway';
import { searchSegments, searchTerms } from '../lib/search-highlight';
import { Button } from '@/components/ui/button';

const MARK = 'bg-transparent font-bold text-white';

/** One found session, as the search paints it. */
export type SearchResult = {
  /** Unique across machines. */
  key: string;
  sessionId: string;
  title: string;
  /** Always shown at the right, so a reader knows where the session lives. */
  project: string;
  match: SessionMatch | null;
};

/**
 * THE SEARCH RESULTS, ONE FLAT LIST.
 *
 * Reported: the search wore the whole session list (stars, status squares, menus,
 * a project picker, a preview pane) and read as noise. Each result is now two lines:
 * the title with the words marked and its project at the right, and under it one line
 * of the first message that matched. A press opens the session at that message.
 */
export function SearchResultRows({
  results,
  needle,
  activeKey = null,
  onOpen,
}: {
  results: readonly SearchResult[];
  /** The settled query; empty lists the recents without snippets. */
  needle: string;
  /** The row the arrow keys picked. */
  activeKey?: string | null;
  onOpen: (result: SearchResult, hit: SessionMatchHit | null) => void;
}) {
  return (
    <ol className="px-1.5 py-1">
      {results.map((result) => {
        const hit = needle ? firstHit(result.match) : null;
        const snippet = hit?.snippet ?? (needle ? (result.match?.requestSnippet ?? result.match?.replySnippet) : null);
        return (
          <li key={result.key}>
            <SearchResultRow
              resultKey={result.key}
              sessionId={result.sessionId}
              title={<Marked text={result.title} needle={needle} />}
              meta={result.project}
              snippet={snippet ? <Marked text={oneLine(snippet)} needle={needle} /> : null}
              isActive={activeKey === result.key}
              onPress={() => onOpen(result, hit)}
            />
          </li>
        );
      })}
    </ol>
  );
}

/** One result: a title line with a quiet note at its right, and an optional snippet line. */
export function SearchResultRow({
  resultKey,
  sessionId,
  title,
  meta,
  snippet,
  isActive = false,
  onPress,
}: {
  /** Marks the row for the dialog, which keeps the picked one in view. */
  resultKey?: string;
  sessionId?: string;
  title: ReactNode;
  meta?: ReactNode;
  snippet?: ReactNode;
  isActive?: boolean;
  onPress: () => void;
}) {
  return (
    <Button
      variant="plain"
      nativeClick
      type="button"
      data-result-key={resultKey}
      data-session-id={sessionId}
      aria-current={isActive || undefined}
      className={`block w-full rounded-md px-2.5 py-1.5 text-left hover:bg-hover focus-visible:bg-hover focus-visible:outline-none ${isActive ? 'bg-hover' : ''}`}
      onClick={onPress}
    >
      <span className="flex min-w-0 items-baseline gap-3">
        <span data-slot="result-title" className="min-w-0 flex-1 truncate text-ui text-dialog-foreground">{title}</span>
        {meta && <span className="max-w-[40%] shrink-0 truncate text-meta text-dialog-hint">{meta}</span>}
      </span>
      {snippet && <span className="block truncate text-meta text-dialog-hint">{snippet}</span>}
    </Button>
  );
}

/** A group's name over its rows, with quiet notes: a count, what it still waits for. */
export function SearchHeading({ label, notes = [] }: { label: string; notes?: readonly string[] }) {
  return (
    <div aria-live="polite" className="flex flex-wrap items-baseline gap-x-2 px-4 pt-2.5 pb-1 text-meta text-dialog-hint">
      <span>{label}</span>
      {notes.map((note) => (
        <span key={note} className="tabular-nums">
          {note}
        </span>
      ))}
    </div>
  );
}

/** The query's words in bold, as the rest of the line stays quiet. */
export function Marked({ text, needle }: { text: string; needle: string }) {
  if (!needle) return text;
  return searchSegments(text, searchTerms(needle)).map((segment, index) =>
    segment.isMatch ? (
      <mark key={index} className={MARK}>
        {segment.text}
      </mark>
    ) : (
      <Fragment key={index}>{segment.text}</Fragment>
    ),
  );
}

/** A snippet on one line: line breaks and runs of spaces read as one space. */
export function oneLine(text: string): string {
  return text.replace(/\s+/g, ' ').trim();
}

/** The first message hit, the one a press opens; a title-only match has none. */
function firstHit(match: SessionMatch | null): SessionMatchHit | null {
  return match?.hits.find((hit) => hit.turnId) ?? match?.hits[0] ?? null;
}
