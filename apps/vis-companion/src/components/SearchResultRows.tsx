import { Fragment, type ReactNode } from 'react';
import type { SessionMatch, SessionMatchHit } from '../lib/gateway';
import { searchSegments, searchTerms } from '../lib/search-highlight';
import { Button } from '@/components/ui/button';
import { SearchResultIcon } from './icons';

const MARK = 'bg-transparent emphasis-heading text-accent-ink';

/** One found session, as the search paints it. */
export type SearchResult = {
  /** Unique across machines. */
  key: string;
  sessionId: string;
  title: string;
  /** The project disambiguates sessions with the same title. */
  project: string;
  match: SessionMatch | null;
};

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
    <ol>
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
              snippet={snippet ? <Marked text={snippet} snippet needle={needle} /> : null}
              isActive={activeKey === result.key}
              onPress={() => onOpen(result, hit)}
            />
          </li>
        );
      })}
    </ol>
  );
}

/** One result: a title, project and optional snippet. */
export function SearchResultRow({
  author,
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
  author?: 'You' | 'Vis' | 'Vis thinking';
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
      className={`flex w-full items-center gap-(--layout-gap) rounded-none px-(--layout-lg) ${author ? 'pointer-fine:px-(--layout-gutter)' : 'pointer-fine:pl-(--layout-nested) pointer-fine:pr-(--layout-gutter)'} py-(--layout-xs) text-left face-app type-copy hover:bg-hover focus-visible:bg-hover focus-visible:outline-accent-ink ${author ? 'min-h-10 pointer-fine:min-h-7' : 'session-row-height'} ${isActive ? 'bg-machine-tab-hover' : ''}`}
      onClick={onPress}
    >
      {author && (
        <SearchResultIcon
          kind={author === 'You' ? 'user' : 'vis'}
          className={`size-(--vis-icon-row) shrink-0 ${isActive ? 'text-accent-ink' : 'text-dialog-hint'}`}
        />
      )}
      <span className="min-w-0 flex-1">
        <span className="flex items-baseline gap-(--layout-md)">
          <span data-slot="result-title" className={`min-w-0 flex-1 text-dialog-foreground ${author ? 'line-clamp-2 wrap-anywhere' : 'truncate type-navigation-detail emphasis-label'}`}>
            {title}
          </span>
          {meta && <span className="max-w-[40%] shrink-0 truncate type-detail text-dialog-hint">{meta}</span>}
        </span>
        {author && <span className="sr-only">{author}</span>}
        {snippet && <span className="mt-(--layout-hairline) line-clamp-2 wrap-anywhere type-detail text-dialog-hint">{snippet}</span>}
      </span>
    </Button>
  );
}

/** A group's name over its rows, with quiet notes: a count, what it still waits for. */
export function SearchHeading({ label, notes = [] }: { label: string; notes?: readonly string[] }) {
  return (
    <div aria-live="polite" className="flex min-h-10 flex-wrap items-center gap-x-(--layout-gap) px-(--layout-lg) pointer-fine:pl-(--layout-nested) pointer-fine:pr-(--layout-gutter) pointer-fine:min-h-7 face-app type-navigation-section emphasis-label text-dialog-hint">
      <span className="mr-auto">{label}</span>
      {notes.map((note) => (
        <span key={note} className="figures-table">
          {note}
        </span>
      ))}
    </div>
  );
}

/** The query's words in bold, as the rest of the line stays quiet. */
export function Marked({ text, needle, snippet }: { text: string; needle: string; snippet?: boolean }) {
  if (!needle) return text;
  const line = snippet ? text.replace(/\s+/g, ' ').trim() : text;
  const segments = searchSegments(line, searchTerms(needle));
  // Leave room for the first match in a two-line preview.
  const prefix = segments[0];
  if (snippet && segments.length > 1 && !prefix.isMatch && prefix.text.length > 32) {
    prefix.text = '… ' + prefix.text.slice(-30).replace(/^\S*\s/, '');
  }
  return segments.map((segment, index) =>
    segment.isMatch ? (
      <mark key={index} className={MARK}>
        {segment.text}
      </mark>
    ) : (
      <Fragment key={index}>{segment.text}</Fragment>
    ),
  );
}

/** The first message hit, the one a press opens; a title-only match has none. */
function firstHit(match: SessionMatch | null): SessionMatchHit | null {
  return match?.hits.find((hit) => hit.turnId) ?? match?.hits[0] ?? null;
}
