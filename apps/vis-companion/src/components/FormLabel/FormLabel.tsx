import { SaveIndicator } from '@/components/SaveIndicator/SaveIndicator';
import { type SaveStatus } from '@/lib/ui/use-save-status';
import type { ReactNode } from 'react';
import { SettingInfo } from '@/components/SettingInfo/SettingInfo';
import { Text } from '@/components/Text/Text';

export function FormLabel({ label, hint, tag, optional, status, children }: {
  label: string;
  hint?: string;
  tag?: ReactNode;
  optional?: boolean;
  status?: SaveStatus;
  children: ReactNode;
}) {
  return (
    <div data-slot="form-label" className="@container min-w-0">
      <div className="grid min-w-0 grid-cols-[minmax(0,1fr)_auto] items-center gap-y-(--layout-xs)">
        <label className="contents">
          <Text variant="label" className="min-w-0 break-words pr-(--layout-sm)">
            {label}{optional && <>
              <sup aria-hidden="true" title="Optional" className="ml-(--layout-hairline) text-dialog-hint after:content-['*']" />{' '}
              <span className="sr-only">(optional)</span>
            </>}
            {tag}
          </Text>
          <span className="col-span-2 row-start-2 min-w-0">{children}</span>
        </label>
        <span className="col-start-2 row-start-1 flex min-h-(--layout-inline-height) items-center justify-end">
          <span className="inline-flex w-7 shrink-0 justify-center [&>[data-save-status]]:ml-0">
            <SaveIndicator label={label} status={status} />
          </span>
          <SettingInfo label={label} hint={hint} />
        </span>
      </div>
    </div>
  );
}
