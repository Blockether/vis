import { Example, Row } from '@/design/Example';
import type { ViewStep } from '@/lib/wire.generated';
import { StepsRows } from './StepsRows';

export const group = 'Transcript';

const steps: ViewStep[] = [
  { id: 'read', label: 'Read the schema', tone: 'ok', value: 12 },
  { id: 'change', label: 'Change `turns`', tone: 'warn', detail: 'Two columns have no default value', value: 3 },
  { id: 'test', label: 'Run the tests', tone: 'running', detail: '38 of 120' },
  { id: 'write', label: 'Write the changelog', tone: 'idle' },
];

export default function StepsRowsExample() {
  return (
    <Example component="StepsRows" summary="The steps of a job, each with its state and its count.">
      <Row label="steps"><div className="w-full min-w-0"><StepsRows steps={steps} /></div></Row>
      <Row label="empty"><StepsRows steps={[]} /></Row>
    </Example>
  );
}
