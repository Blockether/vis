import { useId, useState, type ReactNode } from 'react';
import { menuPosition, type MenuPosition } from '@/lib/anchored-menu';
import { InfoIcon } from '@/components/Icons/Icons';
import { Button } from '@/components/Button/Button';
import { MENU_WIDTH } from '@/lib/ui/menu-sizes';
import { Popover, PopoverContent } from '@/components/Popover/Popover';
import { Text } from '@/components/Text/Text';

export function SettingInfo({ label, hint }: { label: string; hint?: ReactNode }) {
  const [at, setAt] = useState<MenuPosition | null>(null);
  const id = useId();
  if (!hint) return null;
  const name = `About ${label}`;
  return (
    <Popover open={!!at} onOpenChange={() => setAt(null)}>
      <Button
        type="button"
        variant="plain"
        nativeClick
        data-setting-info=""
        className="grid size-7 shrink-0 place-items-center text-dialog-hint hover:text-white focus-visible:text-white"
        aria-label={name}
        aria-expanded={!!at}
        aria-describedby={at ? id : undefined}
        onClick={(event) => {
          event.currentTarget.focus({ preventScroll: true });
          setAt(at ? null : menuPosition(event.currentTarget.getBoundingClientRect(), MENU_WIDTH));
        }}
        onKeyDown={(event) => {
          if (at && event.key === 'Escape') {
            event.stopPropagation();
            event.preventDefault();
            setAt(null);
          }
          if (event.key === 'Tab') setAt(null);
        }}
      >
        <InfoIcon className="size-(--icon-action)" />
      </Button>
      {at && (
        <PopoverContent id={id} role="note" size="menu" label={name} at={at} className="overflow-y-auto rounded-none border-edge-strong bg-panel-2 text-white p-(--layout-md)">
          <Text variant="description" ink="inherit" className="break-words">{hint}</Text>
        </PopoverContent>
      )}
    </Popover>
  );
}
