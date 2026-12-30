import { Example, Row } from '@/design/Example';
import type { ViewBadgeItem } from '@/lib/wire.generated';
import { BadgeRow } from './BadgeRow';

export const group = 'Transcript';

const badges: ViewBadgeItem[] = [
  { id: 'plain', label: 'main' }, { id: 'ok', label: 'types', tone: 'ok' }, { id: 'running', label: 'tests', tone: 'running' },
  { id: 'warn', label: 'bundle size', tone: 'warn' }, { id: 'error', label: 'lint', tone: 'error' },
];

export default function BadgeRowExample() {
  return (
    <Example component="BadgeRow" summary="Short facts in a row, each with its state.">
      <Row label="badges"><BadgeRow badges={badges} /></Row>
      <Row label="empty"><BadgeRow badges={[]} /></Row>
    </Example>
  );
}
