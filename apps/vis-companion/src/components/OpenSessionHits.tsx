import { Fragment, useEffect, useState } from 'react';
import type { GatewayClient, TranscriptSearchHit, TranscriptSearchPage, TranscriptSearchTarget } from '../lib/gateway';
import { searchSegments, searchTerms } from '../lib/search-highlight';
import { Button } from '@/components/ui/button';
import { Text } from '@/components/ui/text';

const MARK = 'bg-accent/20 px-0.5 font-bold text-white';
/** How many hits show before "Show more". */
const FIRST_HITS = 5;
const MODE = { matchCase: false, regex: false } as const;

/**
 * THE OPEN SESSION'S HITS, ABOVE THE OTHER SESSIONS.
 *
 * There is one search. It used to be two: a glass in the session header searched the
 * open transcript, and the sidebar's searched every session. The search dialog now
 * answers both: the open session's matches stand on top, each with its turn and who
 * wrote it, and the other sessions follow. A hit opens the session at that turn.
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
    <section aria-label="This session" className="border-b border-edge-strong">
      <div className="flex items-baseline gap-2 px-4 pt-3 pb-1 font-mono text-meta">
        <span className="font-bold text-dialog-foreground">This session</span>
        {total > 0 && <span className="text-dialog-hint tabular-nums">{total}</span>}
      </div>
      {note ? (
        <Text as="p" variant="description" aria-live="polite" className="px-4 pb-3">
          {note}
        </Text>
      ) : (
        <ol className="divide-y divide-edge">
          {shown.map((hit) => (
            <li key={`${hit.turn_id}-${hit.side}-${hit.part ?? ''}-${hit.occurrence}`}>
              <Button
                variant="plain"
                nativeClick
                type="button"
                className="block w-full py-2 pl-4 pr-3 text-left active:bg-hover focus-visible:bg-hover focus-visible:outline-none"
                onClick={() => onOpen(target(hit, needle))}
              >
                <span className="flex items-baseline gap-2 font-mono text-meta">
                  <span className="text-dialog-hint tabular-nums">Turn {hit.turn_position + 1}</span>
                  <span className={`font-bold ${hit.side === 'request' ? 'text-you-role' : 'text-vis-role'}`}>
                    {hit.side === 'request' ? 'You' : 'Vis'}
                  </span>
                  {hit.side === 'thinking' && <span className="text-dialog-hint">thinking</span>}
                </span>
                <span className="mt-1 line-clamp-3 block font-mono text-ui text-dialog-foreground [overflow-wrap:anywhere]">
                  <Marked text={hit.snippet} needle={needle} />
                </span>
              </Button>
            </li>
          ))}
        </ol>
      )}
      {hits.length > shown.length && (
        <div className="px-4 pb-2">
          <Button variant="meta-picker" onClick={() => setAll(key)}>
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

function Marked({ text, needle }: { text: string; needle: string }) {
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
