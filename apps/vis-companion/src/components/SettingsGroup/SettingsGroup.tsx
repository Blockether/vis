import { type ReactNode } from 'react';
import { Text } from '@/components/Text/Text';

export function SettingsGroup({ title, children }: { title: string; children: ReactNode }) {
  return (
    <section aria-label={title}>
      <Text as="h3" variant="group" className="flex min-h-(--layout-row) items-center px-(--layout-gutter)">{title}</Text>
      {children}
    </section>
  );
}
