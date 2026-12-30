import { Example, Row } from '@/design/Example';
import type { ViewBadgeItem, ViewCompareRow, ViewStep } from '@/lib/wire.generated';
import { BadgeRow, CompareGrid, NumberedCode, StepsRows, TallyBar } from './ViewDetail';

export const group = 'Transcript';

const steps: ViewStep[] = [
  { id: 'read', label: 'Read the schema', tone: 'ok', value: 12 },
  { id: 'change', label: 'Change `turns`', tone: 'warn', detail: 'Two columns have no default value', value: 3 },
  { id: 'test', label: 'Run the tests', tone: 'running', detail: '38 of 120' },
  { id: 'write', label: 'Write the changelog', tone: 'idle' },
];
const badges: ViewBadgeItem[] = [
  { id: 'plain', label: 'main' }, { id: 'ok', label: 'types', tone: 'ok' }, { id: 'running', label: 'tests', tone: 'running' },
  { id: 'warn', label: 'bundle size', tone: 'warn' }, { id: 'error', label: 'lint', tone: 'error' },
];
const compared: ViewCompareRow[] = [
  { label: 'expected', text: '{ "turns": 3 }', tone: 'ok', language: 'json' },
  { label: 'received', text: '{ "turns": 2 }', tone: 'error', language: 'json' },
  { label: 'note', text: 'The last turn is missing.' },
];
const tally = [
  { label: 'passed', count: 37, tone: 'ok' as const }, { label: 'failed', count: 1, tone: 'error' as const },
  { label: 'skipped', count: 0, tone: 'idle' as const },
];

export default function ViewDetailExample() {
  return (
    <Example component="ViewDetail" summary="The parts of a result: steps, badges, counts, a comparison and code.">
      <Row label="StepsRows"><div className="w-full min-w-0"><StepsRows steps={steps} /></div></Row>
      <Row label="BadgeRow"><BadgeRow badges={badges} /></Row>
      <Row label="TallyBar">
        <div className="grid w-full min-w-0 gap-(--layout-lg)">
          <TallyBar segments={tally} total={120} />
          <TallyBar segments={tally} />
        </div>
      </Row>
      <Row label="CompareGrid"><div className="w-full min-w-0"><CompareGrid rows={compared} /></div></Row>
      <Row label="NumberedCode">
        <div className="w-full min-w-0 border border-edge bg-code">
          <NumberedCode text={'const rows = read();\nreturn rows.length;'} language="ts" start_line={41} marks={[42]} />
        </div>
      </Row>
      <Row label="empty">
        <StepsRows steps={[]} />
        <BadgeRow badges={[]} />
      </Row>
    </Example>
  );
}
