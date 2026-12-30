import { Button } from '@/components/Button/Button';
import { RefreshIcon } from '@/components/Icons/Icons';
import { Text } from '@/components/Text/Text';
import { Example } from '@/design/Example';
import { PhaseMeta } from './PhaseMeta';

export const group = 'Text';

export default function PhaseMetaExample() {
  return (
    <Example component="PhaseMeta" summary="The iteration and the time at the end of a phase line.">
      <div className="flex w-full items-center gap-(--layout-gap)">
        <Text variant="label">Running</Text>
        <PhaseMeta iteration={4} time="42s" controls={<Button variant="ghost" size="icon" aria-label="Refresh"><RefreshIcon className="size-(--icon-action)" /></Button>} />
      </div>
      <div className="flex w-full items-center gap-(--layout-gap)"><Text variant="label">Waiting</Text><PhaseMeta iteration={2} time="8s" /></div>
    </Example>
  );
}
