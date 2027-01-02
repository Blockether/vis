import { Example } from '@/design/Example';
import { useVariants } from '@/design/useVariants';
import type { ViewBadgeItem } from '@/lib/wire.generated';
import { BadgeRow } from './BadgeRow';

export const group = 'Transcript';

const badges: ViewBadgeItem[] = [
  { id: 'plain', label: 'main' }, { id: 'ok', label: 'types', tone: 'ok' }, { id: 'running', label: 'tests', tone: 'running' },
  { id: 'warn', label: 'bundle size', tone: 'warn' }, { id: 'error', label: 'lint', tone: 'error' },
];

export default function BadgeRowExample() {
  const mode = useVariants('Badges', 'Empty');
  return (
    <Example component="BadgeRow" summary="Short facts in a row, each with its state." variants={mode}>
      <BadgeRow badges={mode.selected === 'Badges' ? badges : []} />
    </Example>
  );
}
