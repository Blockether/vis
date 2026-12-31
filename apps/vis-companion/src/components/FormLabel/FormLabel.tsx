import { SaveIndicator } from '@/components/SaveIndicator/SaveIndicator';
import { type SaveStatus } from '@/lib/ui/use-save-status';
import { useId, type ReactNode } from 'react';
import { SettingInfo } from '@/components/SettingInfo/SettingInfo';
import { Text } from '@/components/Text/Text';

export function FormLabel({ label, name = label, group, className, hint, leading, tag, optional, status, children }: {
  label: string;
  name?: string;
  hint?: ReactNode;
  className?: string;
  /** A set of controls must not share an implicit HTML label. */
  group?: boolean;
  leading?: ReactNode;
  tag?: ReactNode;
  optional?: boolean;
  status?: SaveStatus;
  children: ReactNode;
}) {
  const id = useId();
  const Caption = group ? 'div' : 'label';
  const Field = group ? 'div' : 'span';
  return (
    <div data-slot="form-label" className={`@container min-w-0 ${className ?? ''}`}>
      <div className="grid min-w-0 grid-cols-[minmax(0,1fr)_auto] items-center gap-y-(--layout-xs)">
        <Caption className="contents">
          <Text id={group ? id : undefined} data-form-caption="" variant="label" className="min-w-0 break-words pr-(--layout-sm)">
            {leading && <span className="mr-(--layout-gap)">{leading}</span>}{label}{optional && <>
              <sup aria-hidden="true" title="Optional" className="ml-(--layout-hairline) text-dialog-hint after:content-['*']" />{' '}
              <span className="sr-only">(optional)</span>
            </>}
            {tag}
          </Text>
          <Field className="col-span-2 row-start-2 min-w-0" role={group ? 'group' : undefined} aria-labelledby={group ? id : undefined}>
            {children}
          </Field>
        </Caption>
        <span className="col-start-2 row-start-1 flex min-h-(--layout-inline-height) items-center justify-end">
          <span className="inline-flex w-7 shrink-0 justify-center [&>[data-save-status]]:ml-0">
            <SaveIndicator label={name} status={status} />
          </span>
          <SettingInfo label={name} hint={hint} />
        </span>
      </div>
    </div>
  );
}
