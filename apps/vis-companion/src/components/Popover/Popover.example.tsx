import { type MouseEvent, useState } from 'react';
import { Button } from '@/components/Button/Button';
import { Text } from '@/components/Text/Text';
import { Example } from '@/design/Example';
import { menuPosition, type MenuPosition } from '@/lib/anchored-menu';
import { PANEL_SIZES } from '@/lib/ui/menu-sizes';
import { Popover, PopoverContent } from './Popover';

export const group = 'Overlays';

const panels = ['menu', 'browse', 'rows'] as const;

export default function PopoverExample() {
  const [panel, setPanel] = useState<{ size: typeof panels[number]; at: MenuPosition | null }>();
  const close = () => setPanel(undefined);
  const show = (size: typeof panels[number], event: MouseEvent<HTMLButtonElement>) =>
    setPanel({ size, at: menuPosition(event.currentTarget.getBoundingClientRect(), PANEL_SIZES[size].width) });
  return (
    <Example component="Popover" summary="A panel beside its control.">
      {panels.map((size) => <Button key={size} aria-haspopup="dialog" onClick={(event) => show(size, event)}>{size}</Button>)}
      <Popover open={!!panel} onOpenChange={close}>
        {panel && (
          <PopoverContent size={panel.size} at={panel.at} label={`${panel.size} popover`} className="p-(--layout-md)">
            <div className="flex flex-col items-start gap-(--layout-md)">
              <Text variant="description">Press Escape or click outside to close.</Text>
              <Button onClick={close}>Done</Button>
            </div>
          </PopoverContent>
        )}
      </Popover>
    </Example>
  );
}
