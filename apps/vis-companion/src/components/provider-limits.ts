import type { RouterProvider } from '../lib/types';

/** `12m`, `3h`, `6d` — coarse on purpose: this is a hint, not a countdown. */
export function humanMs(ms: number): string {
  const minutes = Math.round(ms / 60_000);
  if (minutes < 60) return `${Math.max(1, minutes)}m`;
  const hours = Math.round(minutes / 60);
  if (hours < 48) return `${hours}h`;
  return `${Math.round(hours / 24)}d`;
}

/** The quota window closest to running out, for the collapsed row. */
export function providerQuotaMark(provider: RouterProvider): string | null {
  return provider.limits?.dynamic?.quota_mark ?? null;
}
