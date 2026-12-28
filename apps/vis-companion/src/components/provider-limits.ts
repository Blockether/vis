import type { ProviderLimitRow, ProviderReport, RouterProvider } from '../lib/wire.generated';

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

function rawQuotaValue(row: ProviderLimitRow): string | null {
  if (row.is_unlimited) return 'unlimited';
  if (typeof row.remaining === 'number' && row.kind === 'rate' && row.limit === 100) {
    return `${row.remaining}% left`;
  }
  const limit = typeof row.limit === 'number' ? `/${row.limit}` : '';
  if (typeof row.remaining === 'number') return `${row.remaining}${limit} left`;
  if (typeof row.used === 'number') return `${row.used}${limit} used`;
  return null;
}

/** Read the reported value and short note from a gateway without presentation. */
export function legacyQuotaValue(row: ProviderLimitRow): string | null {
  const note = row.note?.trim();
  return [rawQuotaValue(row), note && note.length <= 24 ? note : null]
    .filter(Boolean).join(' · ') || null;
}

/** The gateway's quota mark, or the first reported number from a legacy gateway. */
export function providerQuotaMark(provider: RouterProvider): string | null {
  const dynamic = provider.limits?.dynamic;
  if (dynamic?.quota_mark != null) return dynamic.quota_mark;
  const rows = dynamic?.limits;
  if (!rows || rows.some((row) => row.presentation)) return null;
  const row = rows.find((row) => !row.is_unlimited &&
    (typeof row.remaining === 'number' || typeof row.used === 'number'));
  return row ? rawQuotaValue(row) : null;
}
