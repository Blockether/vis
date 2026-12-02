import { useEffect, useState } from 'react';
import type { ProviderLimitRow, RouterProvider } from '../lib/types';

/** `12m`, `3h`, `6d` — coarse on purpose: this is a hint, not a countdown. */
export function humanMs(ms: number): string {
  const minutes = Math.round(ms / 60_000);
  if (minutes < 60) return `${Math.max(1, minutes)}m`;
  const hours = Math.round(minutes / 60);
  if (hours < 48) return `${hours}h`;
  return `${Math.round(hours / 24)}d`;
}

/**
 * A `note` only reads as a QUOTA when it is short (`100.0% remaining`). Longer
 * prose ("OpenAI Codex did not report this quota window.") is an explanation,
 * not a value, and would bury the real numbers in a one-line summary.
 */
export const QUOTA_NOTE_MAX = 24;

export function quotaNote(row: ProviderLimitRow): string | null {
  const note = row.note?.trim();
  return note && note.length <= QUOTA_NOTE_MAX ? note : null;
}

/**
 * A percentage window: the provider reports a 0-100 scale (`limit` 100) rather
 * than raw token counts. The gateway fills `remaining` for those, and the TUI
 * footer renders exactly that number — so this surface must read `remaining`
 * too, or the same account shows `6%` here and `94%` there.
 */
export function percentRemaining(row: ProviderLimitRow): number | null {
  if (typeof row.limit !== 'number' || row.limit !== 100) return null;
  if (typeof row.remaining === 'number') return Math.round(row.remaining);
  if (typeof row.used === 'number') return Math.round(100 - row.used);
  return null;
}

/**
 * Percent of a metered window that is still left. A count window (GitHub Copilot
 * premium requests: `remaining` 300 of `limit` 1500) has no 0-100 scale, so it
 * reads `remaining` against `limit`.
 */
export function percentLeft(row: ProviderLimitRow): number | null {
  const percent = percentRemaining(row);
  if (percent !== null) return percent;
  if (row.is_unlimited || typeof row.limit !== 'number' || row.limit <= 0) return null;
  if (typeof row.remaining !== 'number') return null;
  return Math.round((Math.max(0, row.remaining) / row.limit) * 100);
}

/**
 * Summary order, as the engine's `limit-row-pressure` ranks it: 0 for a window
 * with a number, 1 for an unlimited window, 2 for an unreported window. An
 * unlimited window rejects no request, so it must not take the place of one
 * that does.
 */
export function limitRowRank(row: ProviderLimitRow): number {
  if (row.is_unlimited) return 1;
  if (percentRemaining(row) !== null) return 0;
  if (typeof row.used === 'number' && typeof row.limit === 'number' && row.limit > 0) return 0;
  return quotaNote(row) !== null ? 0 : 2;
}

/**
 * One quota window in words. Providers are inconsistent on purpose here: some
 * send `used`/`limit`, some only a short note, some neither (the window exists
 * but went unreported), so each case gets its own honest rendering rather than
 * a fabricated `0%`.
 */
export function limitRowText(row: ProviderLimitRow): string | null {
  const label = row.label?.trim();
  if (!label) return null;
  if (row.is_unlimited) return `${label} unlimited`;
  const left = percentRemaining(row);
  if (left !== null) return `${label} ${left}% left`;
  if (typeof row.used === 'number' && typeof row.limit === 'number' && row.limit > 0) {
    return `${label} ${Math.round((row.used / row.limit) * 100)}% used`;
  }
  const note = quotaNote(row);
  return note ? `${label} ${note}` : label;
}

/** The quota window closest to running out, for the collapsed row. */
export function providerQuotaMark(provider: RouterProvider): string | null {
  const rows = provider.limits?.dynamic?.limits;
  if (!rows?.length) return null;
  const left = rows.map(percentLeft).filter((value): value is number => value !== null);
  return left.length ? `${Math.min(...left)}%` : null;
}

/**
 * The window name without what its row already says. `Codex 5h quota (%)` under
 * OpenAI Codex reads `5h`: the provider names it and the value carries the unit.
 */
export function limitLabel(row: ProviderLimitRow, providerLabel: string): string | null {
  const label = row.label?.trim().replace(/\s+quota(\s*\(%\))?$/i, '').trim();
  if (!label) return null;
  const [first, ...rest] = label.split(/\s+/);
  const owned = providerLabel.toLowerCase().split(/\s+/).includes(first.toLowerCase());
  return owned && rest.length ? rest.join(' ') : label;
}

/** The value of one window, in the words the meter stands beside. */
export function limitValue(row: ProviderLimitRow): string {
  if (row.is_unlimited) return 'unlimited';
  const left = percentLeft(row);
  if (left !== null) return `${left}% left`;
  if (typeof row.used === 'number' && typeof row.limit === 'number' && row.limit > 0) {
    return `${Math.round((row.used / row.limit) * 100)}% used`;
  }
  return quotaNote(row) ?? 'not reported';
}

/** A clock for reset hints. They are coarse, so it ticks once a minute. */
export function useMinuteClock(): number {
  const [now, setNow] = useState(() => Date.now());
  useEffect(() => {
    const timer = window.setInterval(() => setNow(Date.now()), 60_000);
    return () => window.clearInterval(timer);
  }, []);
  return now;
}
