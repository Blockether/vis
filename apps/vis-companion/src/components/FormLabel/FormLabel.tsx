import { SaveIndicator } from '@/components/SaveIndicator/SaveIndicator';
import { type SaveStatus } from '@/lib/ui/use-save-status';
import type { ReactNode } from 'react';
import { SettingInfo } from '@/components/SettingInfo/SettingInfo';
import { Text } from '@/components/Text/Text';

export function FormLabel({ label, hint, tag, status, children }: {
  label: string;
  hint?: string;
  tag?: ReactNode;
  status?: SaveStatus;
  children: ReactNode;
}) {
  return (
    <div data-slot="form-label" className="@container min-w-0">
      <div className="grid min-w-0 grid-cols-[fit-content(calc(100%-3rem))_1fr] items-center gap-y-(--layout-xs) sm:@lg:grid-cols-[fit-content(10rem)_1fr_minmax(0,calc(100%-12rem))]">
        <label className="contents">
          <Text variant="label" className="break-words">{label}{tag}</Text>
          <span className="col-span-2 row-start-2 min-w-0 sm:@lg:col-span-1 sm:@lg:col-start-3 sm:@lg:row-start-1">{children}</span>
        </label>
        <span className="flex items-center">
          <SaveIndicator label={label} status={status} />
          <SettingInfo label={label} hint={hint} />
        </span>
      </div>
    </div>
  );
}
