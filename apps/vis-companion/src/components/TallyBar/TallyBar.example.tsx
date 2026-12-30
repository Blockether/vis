import { Example, Row } from '@/design/Example';
import { TallyBar } from './TallyBar';

export const group = 'Transcript';

const tally = [
  { label: 'passed', count: 37, tone: 'ok' as const }, { label: 'failed', count: 1, tone: 'error' as const },
  { label: 'skipped', count: 0, tone: 'idle' as const },
];

export default function TallyBarExample() {
  return (
    <Example component="TallyBar" summary="Counts as one bar, with the rest of the total.">
      <Row label="with a total"><div className="w-full min-w-0"><TallyBar segments={tally} total={120} /></div></Row>
      <Row label="counts only"><div className="w-full min-w-0"><TallyBar segments={tally} /></div></Row>
    </Example>
  );
}
