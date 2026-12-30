import { SaveIndicator } from '@/components/SaveIndicator/SaveIndicator';
import { type SaveStatus } from '@/lib/ui/use-save-status';
import { type ButtonHTMLAttributes, type ReactNode } from 'react';
import { ChevronIcon } from '@/components/Icons/Icons';
import { Button } from '@/components/Button/Button';
import { Text } from '@/components/Text/Text';
import { cn } from '@/lib/utils';

// The settings choice list opens from the row that shows the current value.
const SETTINGS_DISCLOSURE_CLASS =
  'flex min-h-(--layout-row) w-full min-w-0 items-center gap-(--layout-gap) px-(--layout-gutter) text-left transition-colors enabled:hover:text-accent-ink focus-visible:bg-hover focus-visible:outline-none focus-visible:ring-(length:--focus-width) focus-visible:ring-inset focus-visible:ring-accent-edge motion-reduce:transition-none';

export function SettingsDisclosure({
  status,
  icon,
  label,
  value,
  isOpen,
  className,
  ...props
}: ButtonHTMLAttributes<HTMLButtonElement> & {
  status?: SaveStatus;
  icon: ReactNode;
  label: string;
  value: string;
  isOpen: boolean;
}) {
  return (
    <Button
      variant="plain"
      nativeClick
      className={cn(SETTINGS_DISCLOSURE_CLASS, className)}
      aria-label={`${label} ${value}`}
      aria-expanded={isOpen}
      {...props}
    >
      <span className="mr-(--layout-hairline) shrink-0 text-dialog-hint">{icon}</span>
      <span className="flex min-w-0 flex-1 items-center justify-between gap-(--layout-gap)">
        <Text variant="label" ink="inherit" className="block">
          {label}<SaveIndicator status={status} label={label} />
        </Text>
        <Text variant="setting-value" className="block truncate">
          {value}
        </Text>
      </span>
      <ChevronIcon open={isOpen} className="mx-(--layout-pixel) size-(--icon-row) shrink-0 text-dialog-hint" />
    </Button>
  );
}
