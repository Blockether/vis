import { type ReactNode } from 'react';
import { SettingsPanel } from '@/components/SettingsPanel/SettingsPanel';

export function ConnectionPanel({ machine, children }: { machine?: string; children: ReactNode }) {
  return (
    <SettingsPanel title={`Connect to ${machine ?? 'a machine'}`}>
      <div className="flex flex-col items-start gap-(--layout-gap) px-(--layout-gutter) py-(--layout-md) text-left">
        {children}
      </div>
    </SettingsPanel>
  );
}
