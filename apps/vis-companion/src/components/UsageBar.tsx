import { useRef, useState } from 'react';
import { useClock } from '../lib/clock';
import type { GatewayClient } from '../lib/gateway';
import type { ProviderLimitRow, RouterProvider } from '../lib/types';
import { AlertIcon, ChevronIcon, RefreshIcon } from './icons';
import { ProviderLimitMeters, useProviderFleet } from './ProviderAuth';
import { ButtonBase } from './ui/button';
import { useDialogFocus } from './ui/dialog';
import { Popover, PopoverContent } from './ui/popover';
import { Tabs } from './ui/tabs';

function resetIn(ms: number) {
  const minutes = Math.max(1, Math.floor(ms / 60_000));
  const hours = Math.floor(minutes / 60);
  if (!hours) return `${minutes}m`;
  if (hours < 24) return `${hours}h` + (minutes % 60 ? ` ${minutes % 60}m` : '');
  return `${Math.floor(hours / 24)}d` + (hours % 24 ? ` ${hours % 24}h` : '');
}

// Keep the reset and the percentage from the same window.
function mostUsed(provider: RouterProvider) {
  let peak: { used: number; row: ProviderLimitRow } | undefined;
  for (const row of provider.limits?.dynamic?.limits ?? []) {
    const left = row.presentation?.percent_left;
    if (row.is_unlimited || left == null) continue;
    const used = Math.round(100 - left);
    if (!peak || used > peak.used) peak = { used, row };
  }
  return peak;
}

function ProviderMark({ provider }: { provider: RouterProvider }) {
  const id = provider.id;
  const mark = /claude|anthropic/.test(id) ? (
    <path stroke="#d97757" strokeWidth="1.8" d="M10 1v18M1 10h18M3 3l14 14M3 17 17 3M6 2l8 16M2 14l16-8M2 6l16 8M6 18l8-16" />
  ) : /copilot/.test(id) ? (
    <g fill="none" stroke="currentColor" strokeWidth="1.6">
      <rect x="3" y="3" width="6.5" height="6" rx="2" />
      <rect x="10.5" y="3" width="6.5" height="6" rx="2" />
      <path d="M3 8v6q7 6 14 0V8M1 9v5m18-5v5M8 11v3m4-3v3" />
    </g>
  ) : /codex|openai/.test(id) ? (
    <g fill="none" stroke="currentColor" strokeWidth="1.25">
      {[0, 60, 120, 180, 240, 300].map((angle) => (
        <path key={angle} transform={`rotate(${angle} 10 10)`} d="M7 11.73V5a4.5 4.5 0 0 1 8.3 0L10 8" />
      ))}
    </g>
  ) : null;
  return (
    <span aria-hidden="true" className="inline-grid size-4 shrink-0 place-items-center font-bold">
      {mark ? <svg viewBox="0 0 20 20" className="size-full">{mark}</svg> : provider.label.slice(0, 1)}
    </span>
  );
}

const views = [{ id: 'detailed', label: 'Detailed' }, { id: 'compact', label: 'Compact' }];

export function UsageBar({ client, sessionId, onManage }: {
  client: GatewayClient;
  sessionId?: string;
  onManage: (providerId?: string) => void;
}) {
  const { providers, err, pending, refresh, reload } = useProviderFleet(client, sessionId);
  const [open, setOpen] = useState(false);
  const [view, setView] = useState('compact');
  const panel = useRef<HTMLDivElement>(null);
  const keyDown = useDialogFocus(panel, () => setOpen(false), undefined, open);
  const now = useClock(open, 60_000);
  const failed = providers?.filter((p) => p.limits?.status === 'error') ?? [];
  const rows = (providers ?? []).filter((p) => p.limits?.dynamic?.limits?.length)
    .map((provider) => ({ provider, peak: mostUsed(provider) }));
  const manage = (id?: string) => {
    setOpen(false);
    onManage(id);
  };
  const refreshButton = (
    <ButtonBase type="button" aria-label="Refresh usage" title="Refresh usage" disabled={!!pending}
      className="app-focus-ring grid size-6 shrink-0 place-items-center text-muted hover:text-fg"
      onClick={() => void refresh()}>
      <RefreshIcon isBusy={!!pending} className="size-3.5" />
    </ButtonBase>
  );
  return (
    <footer className="flex h-7 shrink-0 items-center border-t border-edge bg-panel-2 px-2 text-meta text-fg tabular-nums">
      <ButtonBase type="button" aria-label="Usage" aria-haspopup="dialog" aria-expanded={open}
        className="app-focus-ring flex h-full min-w-0 items-center gap-3 overflow-hidden px-2 hover:bg-hover aria-expanded:bg-hover"
        onClick={() => { setOpen(true); void reload(); }}>
        <span className="text-muted">Used</span>
        {rows.map(({ provider, peak }) => peak && (
          <span key={provider.id} title={`${provider.label}: ${peak.used}% used`} className="inline-flex items-center gap-1">
            <ProviderMark provider={provider} />{peak.used}%
          </span>
        ))}
        {(err || failed.length > 0) && <AlertIcon className="size-3.5 text-warn" />}
        {!rows.length && !err && <span>{providers ? '—' : '…'}</span>}
      </ButtonBase>
      {refreshButton}
      <Popover open={open} onOpenChange={setOpen}>
        <PopoverContent ref={panel} tabIndex={-1} onKeyDown={keyDown} label="Usage" size="browse"
          at={{ left: 10, bottom: 32 }} className="text-ui text-fg outline-none">
          <header className="flex items-center gap-2 px-4 py-2">
            <strong>Usage</strong><span className="truncate text-meta text-muted">· {client.base}</span>
            {refreshButton}
          </header>
          <Tabs label="Usage view" choices={views} selected={view} onSelect={setView}
            className="flex min-h-0 flex-col space-y-0" panelClassName="overflow-y-auto overscroll-contain"
            bar={{ className: 'mx-4 mb-2 flex shrink-0 border border-edge', tabClassName: 'h-7 flex-1' }}>
            {failed.map((provider) => (
              <p key={provider.id} className="px-4 py-2 text-warn">{provider.label}: usage unavailable</p>
            ))}
            {err ? <p role="alert" className="px-4 py-3 text-err">{err.text}</p> : !rows.length ? (
              <p className="px-4 py-3 text-muted">{providers ? 'No usage limits reported.' : 'Loading usage…'}</p>
            ) : rows.map(({ provider, peak }) => {
              const reset = peak?.row.window?.resets_at_ms;
              return (
                <section key={provider.id} className="border-t border-edge">
                  <ButtonBase type="button" className="app-focus-ring flex min-h-10 w-full items-center gap-2 px-4 text-left hover:bg-hover"
                    onClick={() => manage(provider.id)}>
                    <ProviderMark provider={provider} />
                    <span className="min-w-0 flex-1 truncate font-medium">{provider.label}
                      {provider.status?.account_type && <span className="font-normal text-muted"> · {provider.status.account_type}</span>}
                    </span>
                    {peak && <>
                      {reset && reset > now ? <span className="text-meta text-muted" title="Resets in">{resetIn(reset - now)}</span> : null}
                      <span className="h-1 w-9 bg-edge" aria-hidden="true">
                        <span className={`block h-full ${peak.used >= 90 ? 'bg-warn' : 'bg-muted'}`} style={{ width: `${peak.used}%` }} />
                      </span>
                      <span className="w-10 text-right tabular-nums" title={`${peak.row.presentation?.label} used`}>{peak.used}%</span>
                    </>}
                    <ChevronIcon className="size-3 text-muted" />
                  </ButtonBase>
                  {(view === 'detailed' || !peak) && <ProviderLimitMeters provider={provider} now={now} className="px-4 pb-3" />}
                </section>
              );
            })}
          </Tabs>
          <ButtonBase type="button" className="app-focus-ring flex min-h-10 shrink-0 items-center justify-between border-t border-edge px-4 hover:bg-hover"
            onClick={() => manage()}>
            Manage Accounts…<ChevronIcon className="size-3 text-muted" />
          </ButtonBase>
        </PopoverContent>
      </Popover>
    </footer>
  );
}
