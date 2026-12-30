import { Button } from '@/components/Button/Button';
import { Text } from '@/components/Text/Text';
import { Example } from '@/design/Example';
import { Tooltip } from './Tooltip';

export const group = 'Overlays';

export default function TooltipExample() {
  return (
    <Example component="Tooltip" summary="A note on mouse hover or keyboard focus.">
      <Tooltip content="This note opens on hover."><Text variant="label">Hover this label</Text></Tooltip>
      <Tooltip content="This note also opens on keyboard focus." opensOnFocus><Button>Hover or focus</Button></Tooltip>
    </Example>
  );
}
