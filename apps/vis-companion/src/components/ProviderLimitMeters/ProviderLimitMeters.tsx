import { keyed } from '@/lib/keyed';
import type { RouterProvider } from '@/lib/wire.generated';
import { humanMs } from '@/lib/provider-limits';
import { Text } from '@/components/Text/Text';

/** Less than a fifth left is the err ink, less than half the warn ink. */
function meterFill(left: number): string {
  if (left < 20) return 'bg-err';
  if (left <= 50) return 'bg-warn';
  return 'bg-ok';
}

/**
 * THE LIMITS OF ONE ACCOUNT, one meter for each window. The words say the value,
 * so the fill ink only repeats it; a window without a number has no meter.
 * Settings and the model picker paint the same meters.
 */
export function ProviderLimitMeters({
  provider,
  now,
  className = '',
}: {
  provider: RouterProvider;
  now: number;
  className?: string;
}) {
  const rows = provider.limits?.dynamic?.limits ?? [];
  const shown = rows.flatMap((row) => row.presentation ? [{ row, shown: row.presentation }] : []);
  if (!shown.length) return null;
  return (
    <ul aria-label={`${provider.label} limits`} className={`space-y-(--layout-control) ${className}`}>
      {keyed(shown, ({ row }) => row.id).map(({ item: { row, shown: { label, value, percent_left: left } }, key }) => {
        const resetAt = row.window?.resets_at;
        const reset = typeof resetAt === 'number' && resetAt > now ? humanMs(resetAt - now) : null;
        return (
          <li key={key} className="min-w-0">
            <span className="flex min-w-0 items-baseline gap-(--layout-md)">
              <Text variant="meta" className="min-w-0 flex-1 truncate text-white">
                {label}
              </Text>
              <Text variant="setting-value" className="shrink-0 figures-table">
                {value}
                {reset && ` · resets in ${reset}`}
              </Text>
            </span>
            {left !== undefined && (
              <span className="meter-track mt-(--layout-xs) block h-1.5 w-full bg-edge">
                <meter
                  className="sr-only"
                  aria-label={`${label} left`}
                  min={0}
                  max={100}
                  value={left}
                  aria-valuenow={left}
                />
                <span
                  className={`block h-full ${meterFill(left)}`}
                  style={{ width: `${left}%` }}
                />
              </span>
            )}
          </li>
        );
      })}
    </ul>
  );
}
