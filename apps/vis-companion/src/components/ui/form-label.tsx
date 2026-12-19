import type { ReactNode } from 'react';
import { SettingInfo } from './setting-info';
import { Text } from './text';

export function FormLabel({ label, hint, tag, children }: {
  label: string;
  hint?: string;
  tag?: ReactNode;
  children: ReactNode;
}) {
  return (
    <div className="@container min-w-0">
      <div className="grid min-w-0 grid-cols-[fit-content(90%)_1fr] items-center gap-y-(--layout-xs) sm:@lg:grid-cols-[fit-content(10rem)_1fr_minmax(0,calc(100%-12rem))]">
        <label className="contents">
          <Text variant="label" className="break-words">{label}{tag}</Text>
          <span className="col-span-2 row-start-2 min-w-0 sm:@lg:col-span-1 sm:@lg:col-start-3 sm:@lg:row-start-1">{children}</span>
        </label>
        <SettingInfo label={label} hint={hint} />
      </div>
    </div>
  );
}
