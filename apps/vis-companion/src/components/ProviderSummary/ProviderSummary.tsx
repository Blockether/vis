import type { RouterProvider } from '@/lib/wire.generated';
import { Text } from '@/components/Text/Text';
import { ChevronIcon } from '@/components/Icons/Icons';
import { providerAuthState } from '@/lib/provider-auth';

/** Settings and the model picker share the name, quota and fold mark. */
export function ProviderSummary({
  provider,
  detail,
  isAlarm = false,
  mark,
  isOpen,
}: {
  provider: RouterProvider;
  detail?: string;
  /** A rejected or degraded account: the detail wraps, in the ink of its state. */
  isAlarm?: boolean;
  mark?: string | null;
  /** Undefined draws no chevron: the row has nothing to fold. */
  isOpen?: boolean;
}) {
  const alarm = providerAuthState(provider) === 'rejected' ? 'text-err' : 'text-warn';
  return (
    <>
      <span className="min-w-0 flex-1">
        <Text variant="label" className="block truncate">
          {provider.label}
        </Text>
        {detail && (
          <Text
            variant="meta"
            className={isAlarm ? `mt-(--layout-hairline) block whitespace-normal ${alarm}` : 'mt-(--layout-hairline) block truncate'}
          >
            {detail}
          </Text>
        )}
      </span>
      {mark && (
        <Text variant="setting-value" className="shrink-0 figures-table">
          {mark}
        </Text>
      )}
      {isOpen !== undefined && (
        <ChevronIcon open={isOpen} className="size-(--icon-row) shrink-0 text-dialog-hint" aria-hidden />
      )}
    </>
  );
}
