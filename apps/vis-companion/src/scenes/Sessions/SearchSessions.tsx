import { useEffect, useRef } from 'react';
import { LoadMore } from '@/components/Button/Button';
import { Text } from '@/components/Text/Text';
import { NavigatorSkeleton } from '@/components/NavigatorSkeleton/NavigatorSkeleton';
import { SearchHeading, SearchResultRows } from '@/components/SearchResultRows/SearchResultRows';
import { OpenSessionHits } from '@/components/OpenSessionHits/OpenSessionHits';
import { SessionSearchDialog } from '@/components/SessionSearchDialog/SessionSearchDialog';
import { sessionTitle } from '@/lib/draft-messages';
import { machineLabel, projectLabel } from '@/lib/fleet';
import type { SessionsView } from './SessionsScreen';

function searchSummary(view: SessionsView) {
  const { searching, searched, searchAsked, searchHasMore, searchTotal } = view.search;
  const { searchAnswered, searchPending } = view.searchStatus;
  const { searchCounts } = view.matches;
  if (!searching || view.listed.sessions === null) return [];
  const notes: string[] = [];
  if (searched) {
    const { matches } = searchCounts;
    notes.push(searchHasMore && searchTotal > matches
      ? `${matches} of ${searchTotal} matches`
      : `${matches} ${matches === 1 ? 'match' : 'matches'}`);
  }
  if (searchPending) {
    notes.push(searchAsked.length > 1
      ? `searching ${searchAnswered.size} of ${searchAsked.length} machines...`
      : 'searching...');
  }
  return notes;
}

export function SearchSessions({ view }: { view: SessionsView }) {
  const { query, onQuery, onOpen, isSearchOpen, onCloseSearch, openSession = null } = view.props;
  const {
    searchNeedle, searching, searchHasMore, searchPaging, searchPageError,
    loadMoreSearch,
  } = view.search;
  const { searchUnreached, emptySearchStatus } = view.searchStatus;
  const { sessions } = view.listed;
  const {
    setPick, foundRows, local, selection, pickedKey, openResult, searchMatch, openPicked,
  } = view.searchSelection;
  const searchNotes = searchSummary(view);
  const searchResults =
    sessions === null ? (
      <NavigatorSkeleton />
    ) : (
      <div>
        <SearchHeading label={searching ? selection.heading : 'Recent sessions'} notes={searchNotes} />
        {foundRows.length === 0 ? (
          <Text as="p" variant="description" aria-live="polite" className="px-(--layout-gutter) py-(--layout-xxl) text-center">
            {emptySearchStatus}
          </Text>
        ) : (
          <SearchResultRows
            needle={searching ? searchNeedle : ''}
            activeKey={pickedKey}
            results={foundRows.map(({ conn, session, key }) => ({
              key,
              sessionId: session.id,
              title: sessionTitle(session.title),
              project: projectLabel([session]) || machineLabel(conn),
              match: searchMatch(session),
            }))}
            onOpen={(result, hit) => {
              const row = foundRows.find(({ key }) => key === result.key);
              if (row) openResult(row, hit);
            }}
          />
        )}
        {/* A machine that never answered is not one that found nothing. */}
        {searchUnreached.size > 0 && (
          <Text as="p" variant="description" className="px-(--layout-gutter) py-(--layout-sm) text-err">
            {searchUnreached.size} {searchUnreached.size === 1 ? 'machine' : 'machines'} did not answer
          </Text>
        )}
        {/* More results load where the list stops, as the reader scrolls there. */}
        {(searchHasMore || searchPaging || searchPageError) && (
          <SearchPageEnd autoLoad={!searching} isPaging={searchPaging} hasFailed={searchPageError} onReach={loadMoreSearch} />
        )}
      </div>
    );
  if (!isSearchOpen) return null;
  return (
    <SessionSearchDialog
      query={query}
      onQuery={onQuery}
      onClose={onCloseSearch}
      activeId={pickedKey}
      onMove={step => setPick(selection.move(step))}
      onPick={openPicked}
      results={
        <>
          {/* The open session's own hits stand first: the one search also finds in it. */}
          {openSession && searchNeedle && (
            <OpenSessionHits
              hits={local}
              activeKey={pickedKey}
              needle={searchNeedle}
              onOpen={(target) => void onOpen(openSession.conn, openSession.sid, false, target)}
            />
          )}
          {searchResults}
        </>
      }
    />
  );
}

/**
 * THE END OF THE SEARCH RESULTS, WHERE THE NEXT PAGE LOADS.
 *
 * Reported: the reader had to press "Load more results" under the last row to see more
 * matches. A mark now stands under the last row, and it asks for the next page once it
 * comes within half a pane of view. Each answered page arms it again, so a page too short
 * to fill the pane asks for the one after it. A page that failed waits for Try again:
 * asking again on its own would repeat the failure in a loop.
 */
function SearchPageEnd({ autoLoad, isPaging, hasFailed, onReach }: {
  autoLoad: boolean;
  /** A next page is on its way. */
  isPaging: boolean;
  /** The last page could not be read. */
  hasFailed: boolean;
  /** Ask every machine that has more results for its next page. */
  onReach: () => void;
}) {
  const markRef = useRef<HTMLDivElement>(null);
  const reach = useRef(onReach);
  useEffect(() => {
    reach.current = onReach;
    // Recents fill on open, even when several pages arrive in one render.
    if (autoLoad && !isPaging && !hasFailed) onReach();
  });
  const isArmed = !autoLoad && !isPaging && !hasFailed;
  useEffect(() => {
    const mark = markRef.current;
    if (!isArmed || !mark || typeof IntersectionObserver === 'undefined') return;
    const observer = new IntersectionObserver(
      (entries) => {
        if (entries.some((entry) => entry.isIntersecting)) reach.current();
      },
      { root: scrollerOf(mark), rootMargin: '0px 0px 50% 0px' },
    );
    observer.observe(mark);
    return () => observer.disconnect();
  }, [isArmed]);
  return (
    <div className="px-(--layout-gutter) pb-(--layout-md)">
      <div ref={markRef} aria-hidden="true" className="h-px" />
      {isPaging && <LoadMore aria-label="Loading more results">Loading more results…</LoadMore>}
      {hasFailed && (
        <>
          <LoadMore aria-label="Try loading more results again" variant="destructive" onClick={onReach}>
            Try again
          </LoadMore>
          <Text as="p" variant="description" ink="inherit" role="status" className="mt-(--layout-xs) text-center text-err">
            Could not load more results.
          </Text>
        </>
      )}
    </div>
  );
}

/** The nearest ancestor that scrolls `node`, or `null` when the page itself scrolls. */
function scrollerOf(node: HTMLElement): HTMLElement | null {
  for (let at = node.parentElement; at; at = at.parentElement) {
    if (/auto|scroll/.test(getComputedStyle(at).overflowY)) return at;
  }
  return null;
}
