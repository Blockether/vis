import type { ProviderReport } from '../lib/wire.generated';

/** `12m`, `3h`, `6d` — coarse on purpose: this is a hint, not a countdown. */
export function humanMs(ms: number): string {
  const minutes = Math.round(ms / 60_000);
  if (minutes < 60) return `${Math.max(1, minutes)}m`;
  const hours = Math.round(minutes / 60);
  if (hours < 48) return `${hours}h`;
  return `${Math.round(hours / 24)}d`;
}

/** The gateway router skips an account with one spent window until that window resets. */
export function isQuotaSpent(report: ProviderReport | null | undefined, now: number): boolean {
  return report?.status === 'ok' && report.dynamic.limits.some(({ presentation, window }) =>
    presentation?.is_exhausted === true && (window?.resets_at === undefined || window.resets_at > now));
}
