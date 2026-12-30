import { SaveIndicator } from '@/components/SaveIndicator/SaveIndicator';
import { type SaveStatus } from '@/lib/ui/use-save-status';
import { useId, type ReactNode } from 'react';
import { IsNestedChoice } from '@/components/Item/item-context';
import { Text } from '@/components/Text/Text';
import { cn } from '@/lib/utils';

export function SettingsChoiceGroup({
  label,
  status,
  isNested = false,
  children,
}: {
  label: string;
  status?: SaveStatus;
  isNested?: boolean;
  children: ReactNode;
}) {
  const headingId = useId();
  return (
    <section
      role="group"
      aria-labelledby={headingId}
      className="min-w-0"
    >
      <header className={cn('flex min-h-(--layout-row) items-center px-(--layout-gutter)', isNested && 'pl-(--layout-nested)')}>
        <Text as="h4" variant="section" id={headingId}>
          {label}
        </Text>
        <SaveIndicator label={label} status={status} />
      </header>
      <IsNestedChoice.Provider value={isNested}>{children}</IsNestedChoice.Provider>
    </section>
  );
}
