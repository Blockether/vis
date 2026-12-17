import alibaba from '@lobehub/icons-static-svg/icons/alibabacloud-color.svg';
import antigravity from '@lobehub/icons-static-svg/icons/antigravity-color.svg';
import claude from '@lobehub/icons-static-svg/icons/claude-color.svg';
import copilot from '@lobehub/icons-static-svg/icons/githubcopilot.svg';
import openai from '@lobehub/icons-static-svg/icons/openai.svg';
import opencode from '@lobehub/icons-static-svg/icons/opencode.svg';
import openrouter from '@lobehub/icons-static-svg/icons/openrouter.svg';
import zai from '@lobehub/icons-static-svg/icons/zai.svg';
import { useEffect, useRef, useState } from 'react';
import { KeepAwake } from './KeepAwake';
import { ResourcePanel } from './ResourcePanel';
import { useClock } from '../lib/clock';
import type { GatewayClient } from '../lib/gateway';
import type { ProviderLimitRow, RouterProvider } from '../lib/types';
import { AlertIcon, AppIcon, ChevronIcon } from './icons';
import { legacyQuotaValue } from './provider-limits';
import { useProviderFleet } from './ProviderAuth';
import { ButtonBase } from './ui/button';
import { useDialogFocus } from './ui/dialog';
import { Popover, PopoverContent } from './ui/popover';

function resetIn(ms: number) {
  const minutes = Math.max(1, Math.floor(ms / 60_000));
  const hours = Math.floor(minutes / 60);
  if (!hours) return `${minutes}m`;
  if (hours < 24) return `${hours}h` + (minutes % 60 ? ` ${minutes % 60}m` : '');
  return `${Math.floor(hours / 24)}d` + (hours % 24 ? ` ${hours % 24}h` : '');
}

const REFRESH_MS = 3 * 60_000;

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

const logos = new Map([
  ['openai-codex', openai], ['openai', openai], ['codex', openai],
  ['github-copilot', copilot], ['copilot', copilot],
  ['anthropic-coding-plan', claude], ['anthropic', claude], ['claude', claude],
  ['zai-coding-plan', zai], ['openrouter', openrouter], ['opencode-go', opencode],
  ['alibaba-token-plan', alibaba], ['antigravity', antigravity],
]);

function ProviderMark({ provider }: { provider: RouterProvider }) {
  const logo = logos.get(provider.id);
  if (!logo) return <span aria-hidden="true">{provider.label.slice(0, 1)}</span>;
  const size = 'size-4 shrink-0';
  if (logo === claude || logo === alibaba || logo === antigravity) {
    return <img alt="" src={logo} className={size} />;
  }
  // Monochrome marks follow the text in light and dark themes.
  return <span aria-hidden="true" className={`${size} bg-current`} style={{ mask: `url("${logo}") center / contain no-repeat` }} />;
}

export function UsageBar({ client, sessionId, onManage }: {
  client: GatewayClient;
  sessionId?: string;
  onManage: (providerId?: string) => void;
}) {
  const { providers, err, reload } = useProviderFleet(client, sessionId);
  useEffect(() => {
    const controller = new AbortController();
    const timer = window.setInterval(() => {
      void reload(controller.signal, { force: true });
    }, REFRESH_MS);
    return () => {
      window.clearInterval(timer);
      controller.abort();
    };
  }, [reload]);
  const [open, setOpen] = useState(false);
  const panel = useRef<HTMLDivElement>(null);
  const keyDown = useDialogFocus(panel, () => setOpen(false), undefined, open);
  const now = useClock(open, 60_000);
  const failed = providers?.filter((p) => p.limits?.status === 'error') ?? [];
  const rows = (providers ?? []).filter((p) => p.limits?.dynamic?.limits?.length)
    .map((provider) => ({
      provider, lowest: lowestRemaining(provider),
      stale: provider.limits?.dynamic?.note?.startsWith('Showing the last known usage') && provider.limits.fetched_at_ms,
    }));
  const manage = (id?: string) => {
    setOpen(false);
    onManage(id);
  };
  return (
    <footer className="flex h-7 shrink-0 items-center border-t border-edge bg-panel-2 px-2 text-meta text-fg tabular-nums">
      <ButtonBase type="button" aria-label="Usage" aria-haspopup="dialog" aria-expanded={open}
        className="app-focus-ring flex h-full min-w-0 items-center gap-3 overflow-hidden px-2 hover:bg-hover aria-expanded:bg-hover"
        onClick={() => setOpen(true)}>
        {rows.map(({ provider, lowest, stale }) => lowest && (
          <span key={provider.id} title={`${provider.label}: ${lowest.left}% left`} className="inline-flex items-center gap-1">
            <ProviderMark provider={provider} />{lowest.left}%
            {!!stale && <AlertIcon className="size-3.5 text-warn" />}
          </span>
        ))}
        {(err || failed.length > 0) && <AlertIcon className="size-3.5 text-warn" />}
        {!rows.some(({ lowest }) => lowest) && !err && <span>{providers ? '—' : '…'}</span>}
      </ButtonBase>
      <ResourcePanel client={client} />
      <KeepAwake client={client} />
      <Popover open={open} onOpenChange={setOpen}>
        <PopoverContent ref={panel} tabIndex={-1} onKeyDown={keyDown} label="Usage" size="browse"
          at={{ left: 10, bottom: 32 }} className="w-[min(26rem,calc(100vw-24px))] text-ui text-fg outline-none">
          <div className="min-h-0 divide-y divide-edge overflow-y-auto overscroll-contain">
            {failed.map((provider) => (
              <p key={provider.id} className="px-4 py-2 text-warn">{provider.label}: usage unavailable</p>
            ))}
            {err && <p role="alert" className="px-4 py-3 text-err">{err.text}</p>}
            {!rows.length && !err ? (
              <p className="px-4 py-3 text-muted">{providers ? 'No usage limits reported.' : 'Loading usage…'}</p>
            ) : rows.map(({ provider, lowest, stale }) => {
              const reset = lowest?.row.window?.resets_at_ms;
              const row = provider.limits?.dynamic?.limits?.[0];
              const value = !lowest && row && (row.presentation?.value ?? legacyQuotaValue(row));
              return (
                <ButtonBase key={provider.id} type="button" className="app-focus-ring flex min-h-10 w-full items-center gap-2 px-4 text-left hover:bg-hover"
                  aria-label={lowest ? `${provider.label}, ${lowest.left}% left` : value ? `${provider.label} (${value})` : provider.label}
                  onClick={() => manage(provider.id)}>
                  <ProviderMark provider={provider} />
                  <span className="min-w-0 flex-1 truncate font-medium">{provider.label}
                    {value && <span className="font-normal text-muted"> ({value})</span>}
                    {provider.status?.account_type && <span className="font-normal text-muted"> · {provider.status.account_type}</span>}
                    {!!stale && <span className="block text-meta text-warn" title={provider.limits?.dynamic?.note}>
                      Last known{now - stale >= 60_000 && ` · ${resetIn(now - stale)} ago`}
                    </span>}
                  </span>
                  {lowest && <span className="flex shrink-0 items-center gap-1">
                    <span className="h-1 w-9 bg-edge" aria-hidden="true">
                      <span className={`block h-full ${lowest.left <= 10 ? 'bg-warn' : 'bg-muted'}`} style={{ width: `${lowest.left}%` }} />
                    </span>
                    <span className="w-[4ch] tabular-nums" title={`${lowest.row.presentation?.label} left`}>{lowest.left}%</span>
                    <span className="ml-2 flex w-[calc(7ch+1rem)] items-center gap-1 whitespace-nowrap text-meta text-muted" title={reset && reset > now ? 'Resets in' : undefined}>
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
          <ButtonBase type="button" className="app-focus-ring flex min-h-10 shrink-0 items-center justify-between border-t border-edge px-4 hover:bg-hover"
            onClick={() => manage()}>
            Manage Accounts…<ChevronIcon className="size-3 text-muted" />
          </ButtonBase>
        </PopoverContent>
      </Popover>
    </footer>
  );
}
