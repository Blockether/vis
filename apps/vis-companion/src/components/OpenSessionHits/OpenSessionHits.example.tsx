import { useState } from 'react';
import { Example, Row } from '@/design/Example';
import type { TranscriptSearch } from '@/lib/wire.generated';
import { OpenSessionHits } from './OpenSessionHits';
import { useOpenSessionHits } from './use-open-session-hits';

export const group = 'Sessions';

const needle = 'header';
const found = [
  ['request', 'Keep the header in view while the list scrolls.'],
  ['reply', 'The header is now sticky. I kept its height, so the rows below do not move.'],
  ['thinking', 'The header needs its own layer.'],
  ['request', 'Can the header be smaller on a phone?'],
  ['reply', 'Yes. The header uses the compact height there.'],
  ['reply', 'I checked the header in both themes.'],
  ['request', 'Push the header fix.'],
] as const;
const page: TranscriptSearch = {
  total: found.length, next_offset: null,
  hits: found.map(([side, snippet], position) => {
    const start = snippet.indexOf(needle);
    return {
      turn_id: `turn-${position}`, turn_position: position, side, occurrence: 0, snippet,
      offsets: [{ start, end: start + needle.length }],
    };
  }),
};
const full = { transcriptSearch: async () => page };
const none = { transcriptSearch: async (): Promise<TranscriptSearch> => ({ hits: [], total: 0, next_offset: null }) };
const broken = { transcriptSearch: async () => { throw new Error('No answer'); } };

export default function OpenSessionHitsExample() {
  const [opened, setOpened] = useState(1);
  const results = [
    { label: 'found', hits: useOpenSessionHits(full, 'example', needle) },
    { label: 'no match', hits: useOpenSessionHits(none, 'example', needle) },
    { label: 'searching', hits: useOpenSessionHits(null, 'example', needle) },
    { label: 'failed', hits: useOpenSessionHits(broken, 'example', needle) },
  ];
  return (
    <Example component="OpenSessionHits" summary="Matches in the open session. A press opens the turn of the match.">
      {results.map(({ label, hits }) => (
        <Row key={label} label={label}>
          <div className="w-full min-w-0 max-w-md border border-edge bg-panel">
            <OpenSessionHits hits={hits} needle={needle} activeKey={`hit-${opened}`}
              onOpen={(target) => setOpened(target.turnPosition ?? 0)} />
          </div>
        </Row>
      ))}
    </Example>
  );
}
