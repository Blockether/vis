import { useEffect, useRef, useState } from 'react';
import { SessionStatistics } from './SessionStatistics';
import { KeepAwake } from './KeepAwake';
import { ProviderMark } from './ProviderMark';
import { ResourcePanel } from './ResourcePanel';
import { useClock } from '../lib/clock';
import { onProviderAuthChange, ROUTER_TTL_MS, type GatewayClient } from '../lib/gateway';
import type { ProviderLimitRow, RouterProvider } from '../lib/types';
import { onAway, onWake } from '../lib/wake';
import { AppIcon, ChevronIcon } from './icons';
import { legacyQuotaValue } from './provider-limits';
import { useProviderFleet } from './provider-auth';
import { ButtonBase } from './ui/button';
import { useDialogFocus } from './ui/use-dialog-focus';
import { Popover, PopoverContent } from './ui/popover';

function resetIn(ms: number) {
  const minutes = Math.max(1, Math.floor(ms / 60_000));
  const hours = Math.floor(minutes / 60);
  if (!hours) return `${minutes}m`;
  if (hours < 24) return `${hours}h` + (minutes % 60 ? ` ${minutes % 60}m` : '');
  return `${Math.floor(hours / 24)}d` + (hours % 24 ? ` ${hours % 24}h` : '');
}

// Keep the reset and the percentage from the same window.
function lowestRemaining(provider: RouterProvider) {
  let lowest: { left: number; row: ProviderLimitRow } | undefined;
  for (const row of provider.limits?.dynamic?.limits ?? []) {
    const left = row.presentation?.percent_left;
    if (row.is_unlimited || left == null) continue;
    if (!lowest || left < lowest.left) lowest = { left, row };
  }
  return lowest;
}

export function UsageBar({ client, sessionId, onManage, compact = false, isUnderList = false }: {
  compact?: boolean;
  /** The left end stands under the session list, the right end under the reading pane. */
  isUnderList?: boolean;
  client: GatewayClient;
  sessionId?: string;
  onManage: (providerId?: string) => void;
}) {
  const [open, setOpen] = useState(false);
  const { providers, err, reload } = useProviderFleet(client, sessionId, false, false);
  useEffect(() => onProviderAuthChange(client.base, () => {
    void reload(undefined, { force: true });
  }), [client.base, reload]);
  const panel = useRef<HTMLDivElement>(null);
  const keyDown = useDialogFocus(panel, () => setOpen(false), undefined, open);
  const now = useClock(open, 60_000);
  const failed = providers?.filter((p) => p.limits?.status === 'error') ?? [];
  const rows = (providers ?? []).filter((p) => p.limits?.dynamic?.limits?.length)
    .map((provider) => ({
      provider, lowest: lowestRemaining(provider),
      stale: provider.limits?.dynamic?.note?.startsWith('Showing the last known usage') && provider.limits.fetched_at,
    }));
  const hasReading = rows.some(({ lowest }) => lowest);
  // Defer a cold phone read, but keep refreshing numbers visible outside the panel.
  const polling = !compact || open || hasReading;
  useEffect(() => {
    if (!polling) return;
    const controller = new AbortController();
    const now = Date.now();
    const expires = client.routerRefreshAt(sessionId);
    let due = expires > now ? expires : now + ROUTER_TTL_MS;
    let timer: number;
    function pause() {
      window.clearTimeout(timer);
    }
    function schedule() {
      pause();
      const current = Date.now();
      if (current >= due) {
        due = current + ROUTER_TTL_MS;
        void reload(controller.signal, { force: true });
      }
      timer = window.setTimeout(schedule, due - current);
    }
    void reload(controller.signal);
    schedule();
    const offAway = onAway(pause, true);
    const offWake = onWake(schedule);
    return () => {
      offAway();
      offWake();
      pause();
      controller.abort();
    };
  }, [client, sessionId, reload, polling]);
  const manage = (id?: string) => {
    setOpen(false);
    onManage(id);
  };
  return (
    <footer className={`flex h-[calc(2.5rem+var(--layout-safe-bottom))] pb-(--layout-safe-bottom) mouse:h-7 mouse:pb-0 shrink-0 items-center gap-(--layout-lg) border-t border-edge bg-panel-2 type-caption text-fg figures-table edge-reading edge-end ${isUnderList ? 'pl-(--layout-safe-left-md)' : 'edge-start'}`}>
      <ButtonBase type="button" aria-label="Usage" aria-haspopup="dialog" aria-expanded={open}
        className="app-focus-ring flex h-full min-w-0 items-center gap-(--layout-md) overflow-hidden transition-colors hover:text-white aria-expanded:text-white"
        onClick={() => setOpen(true)}>
        {rows.map(({ provider, lowest }) => lowest && (
          <span key={provider.id} title={`${provider.label}: ${lowest.left}% left`} className="inline-flex items-center gap-(--layout-xs)">
            <ProviderMark provider={provider} />{lowest.left}%
          </span>
        ))}
        {!hasReading && <span>{compact ? 'Usage' : providers ? '—' : '…'}</span>}
      </ButtonBase>
      <ResourcePanel client={client} />
      <KeepAwake client={client} compact={compact} />
      <SessionStatistics client={client} sessionId={sessionId} />
      <Popover open={open} onOpenChange={setOpen}>
        <PopoverContent ref={panel} tabIndex={-1} onKeyDown={keyDown} label="Usage" size="browse"
          at={{ left: 10, bottom: 32 }} className="w-[min(26rem,calc(100vw-24px))] type-detail text-fg outline-none">
          <div className="min-h-0 divide-y divide-edge overflow-y-auto overscroll-contain">
            {failed.map((provider) => (
              <p key={provider.id} className="px-(--layout-lg) py-(--layout-sm) text-warn">{provider.label}: usage unavailable</p>
            ))}
            {err && <p role="alert" className="px-(--layout-lg) py-(--layout-md) text-err">{err.text}</p>}
            {!rows.length && !err && !failed.length ? (
              <p className="px-(--layout-lg) py-(--layout-md) text-muted">{providers ? 'No usage limits reported.' : 'Loading usage…'}</p>
            ) : rows.map(({ provider, lowest, stale }) => {
              const reset = lowest?.row.window?.resets_at;
              const row = provider.limits?.dynamic?.limits?.[0];
              const value = !lowest && row && (row.presentation?.value ?? legacyQuotaValue(row));
              return (
                <ButtonBase key={provider.id} type="button" className="app-focus-ring flex min-h-10 w-full items-center gap-(--layout-gap) px-(--layout-lg) text-left hover:bg-hover"
                  aria-label={lowest ? `${provider.label}, ${lowest.left}% left` : value ? `${provider.label} (${value})` : provider.label}
                  onClick={() => manage(provider.id)}>
                  <ProviderMark provider={provider} />
                  <span className="min-w-0 flex-1 truncate emphasis-label">{provider.label}
                    {value && <span className="emphasis-regular text-muted"> ({value})</span>}
                    {provider.status?.account_type && <span className="emphasis-regular text-muted"> · {provider.status.account_type}</span>}
                    {!!stale && <span className="block type-caption text-warn" title={provider.limits?.dynamic?.note}>
                      Last known{now - stale >= 60_000 && ` · ${resetIn(now - stale)} ago`}
                    </span>}
                  </span>
                  {lowest && <span className="flex shrink-0 items-center gap-(--layout-xs)">
                    <span className="h-1 w-9 bg-edge" aria-hidden="true">
                      <span className={`block h-full ${lowest.left <= 10 ? 'bg-warn' : 'bg-muted'}`} style={{ width: `${lowest.left}%` }} />
                    </span>
                    <span className="w-[4ch] figures-table" title={`${lowest.row.presentation?.label} left`}>{lowest.left}%</span>
                    <span className="ml-(--layout-sm) flex w-[calc(7ch+1rem)] items-center gap-(--layout-xs) whitespace-nowrap type-caption text-muted" title={reset && reset > now ? 'Resets in' : undefined}>
                      {reset && reset > now ? <>
                        <AppIcon name="clock" className="size-3 shrink-0" />
                        {resetIn(reset - now)}
                      </> : null}
                    </span>
                  </span>}
                </ButtonBase>
              );
            })}
          </div>
          <ButtonBase type="button" className="app-focus-ring flex min-h-10 shrink-0 items-center justify-between border-t border-edge px-(--layout-lg) hover:bg-hover"
            onClick={() => manage()}>
            Manage Accounts…<ChevronIcon className="size-3 text-muted" />
          </ButtonBase>
        </PopoverContent>
      </Popover>
    </footer>
  );
}
