import { useEffect, useState } from 'react';
import type { GatewayClient } from '../lib/gateway';
import type { TranscriptHit } from '../lib/transcript-hit';
import type { TranscriptSearch } from '../lib/wire.generated';

/** How many hits show before "Show more". */
const FIRST_HITS = 5;
const MODE = { matchCase: false, regex: false } as const;

export function useOpenSessionHits(
  client: Pick<GatewayClient, 'transcriptSearch'> | null,
  sid: string,
  needle: string,
) {
  const key = `${sid}\u0000${needle}`;
  const [answer, setAnswer] = useState<{ client: typeof client; key: string; page: TranscriptSearch | 'failed' } | null>(null);
  const [isAll, setAll] = useState<string | null>(null);
  useEffect(() => {
    if (!needle || !client) return;
    const controller = new AbortController();
    client.transcriptSearch(sid, needle, MODE, 0, controller.signal).then(
      (page) => !controller.signal.aborted && setAnswer({ client, key, page }),
      () => !controller.signal.aborted && setAnswer({ client, key, page: 'failed' }),
    );
    return () => controller.abort();
  }, [client, key, needle, sid]);
  const page = answer?.key === key && answer.client === client ? answer.page : null;
  const hits = page && page !== 'failed' ? (page.hits ?? []) : [];
  const shown = isAll === key ? hits : hits.slice(0, FIRST_HITS);
  const total = page && page !== 'failed' ? (page.total ?? hits.length) : 0;
  const note =
    page === null ? 'Searching this session...' : page === 'failed' ? 'Could not search this session.' : total === 0 ? 'No matches in this session.' : null;
  return {
    note, total, shown, remaining: hits.length - shown.length,
    showAll: () => setAll(key),
    targetAt: (index: number) => target(shown[index], needle),
  };
}

function target(hit: TranscriptSearch['hits'][number], needle: string): TranscriptHit {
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

/** Keep the same key when a late transcript response inserts rows above it. */
export function searchSelection<T extends { key: string }>(
  hits: readonly TranscriptSearch['hits'][number][], sessions: readonly T[], openRow: string | null, pick: string | null,
) {
  const rows = [...hits.map((_, hit) => ({ key: `hit-${hit}`, hit })), ...sessions];
  const manual = rows.findIndex(row => row.key === pick);
  const current = hits.length ? 0 : rows.findIndex(row => row.key === openRow);
  const index = manual >= 0 ? manual : Math.max(current, 0);
  return {
    heading: openRow ? 'Other sessions' : 'Sessions',
    pickedKey: rows[index]?.key ?? null,
    picked: rows[index],
    move: (step: 1 | -1) => rows[index + step]?.key ?? rows[index]?.key ?? null,
  };
}
