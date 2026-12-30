import { Example } from '@/design/Example';
import type { ViewCompareRow } from '@/lib/wire.generated';
import { CompareGrid } from './CompareGrid';

export const group = 'Transcript';

const compared: ViewCompareRow[] = [
  { label: 'expected', text: '{ "turns": 3 }', tone: 'ok', language: 'json' },
  { label: 'received', text: '{ "turns": 2 }', tone: 'error', language: 'json' },
  { label: 'note', text: 'The last turn is missing.' },
];

export default function CompareGridExample() {
  return (
    <Example component="CompareGrid" summary="Two or more texts side by side, such as expected and received.">
      <div className="w-full min-w-0"><CompareGrid rows={compared} /></div>
    </Example>
  );
}
