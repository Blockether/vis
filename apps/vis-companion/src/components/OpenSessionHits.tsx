import { useEffect, useState } from 'react';
import type { GatewayClient, TranscriptSearchHit, TranscriptSearchPage, TranscriptSearchTarget } from '../lib/gateway';
import { Marked, SearchHeading, SearchResultRow, oneLine } from './SearchResultRows';
import { Button } from '@/components/ui/button';
import { Text } from '@/components/ui/text';

/** How many hits show before "Show more". */
const FIRST_HITS = 5;
const MODE = { matchCase: false, regex: false } as const;

/**
 * THE OPEN SESSION'S HITS, ABOVE THE OTHER SESSIONS.
 *
 * There is one search. It used to be two: a glass in the session header searched the
 * open transcript, and the sidebar's searched every session. The search dialog now
 * answers both: the open session's matches stand on top, each one line with who wrote
 * it, and the other sessions follow. A hit opens the session at that turn.
 */
export function OpenSessionHits({
  client,
  sid,
  needle,
  onOpen,
}: {
  client: Pick<GatewayClient, 'transcriptSearch'>;
  sid: string;
  /** The settled query; empty asks nothing. */
  needle: string;
  onOpen: (target: TranscriptSearchTarget) => void;
}) {
  const key = `${sid}\u0000${needle}`;
  const [answer, setAnswer] = useState<{ key: string; page: TranscriptSearchPage | 'failed' } | null>(null);
  const [isAll, setAll] = useState<string | null>(null);
  useEffect(() => {
    if (!needle) return;
    const controller = new AbortController();
    client.transcriptSearch(sid, needle, MODE, 0, controller.signal).then(
      (page) => !controller.signal.aborted && setAnswer({ key, page }),
      () => !controller.signal.aborted && setAnswer({ key, page: 'failed' }),
    );
    return () => controller.abort();
  }, [client, key, needle, sid]);
  if (!needle) return null;
  const page = answer?.key === key ? answer.page : null;
  const hits = page && page !== 'failed' ? (page.hits ?? []) : [];
  const shown = isAll === key ? hits : hits.slice(0, FIRST_HITS);
  const total = page && page !== 'failed' ? (page.total ?? hits.length) : 0;
  const note =
    page === null ? 'Searching this session...' : page === 'failed' ? 'Could not search this session.' : total === 0 ? 'No matches in this session.' : null;
  return (
    <section aria-label="This session">
      <SearchHeading label="This session" notes={total > 0 ? [String(total)] : []} />
      {note ? (
        <Text as="p" variant="description" aria-live="polite" className="px-4 pb-2">
          {note}
        </Text>
      ) : (
        <ol className="px-1.5">
          {shown.map((hit) => (
            <li key={`${hit.turn_id}-${hit.side}-${hit.part ?? ''}-${hit.occurrence}`}>
              <SearchResultRow
                title={<Marked text={oneLine(hit.snippet)} needle={needle} />}
                meta={hit.side === 'request' ? 'You' : hit.side === 'thinking' ? 'Vis thinking' : 'Vis'}
                onPress={() => onOpen(target(hit, needle))}
              />
            </li>
          ))}
        </ol>
      )}
      {hits.length > shown.length && (
        <div className="px-4 pb-1">
          <Button variant="meta" onClick={() => setAll(key)}>
            Show {hits.length - shown.length} more
          </Button>
        </div>
      )}
    </section>
  );
}

function target(hit: TranscriptSearchHit, needle: string): TranscriptSearchTarget {
  return {
    turnId: hit.turn_id,
    turnPosition: hit.turn_position,
    side: hit.side,
    part: hit.part,
    occurrence: hit.occurrence,
    terms: [needle],
    mode: MODE,
  };
}
