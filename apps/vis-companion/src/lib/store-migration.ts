import type { StoreMigration } from './types';

/** A live status, not a connection failure. The total is not known at first. */
export function storeMigrationText(progress?: StoreMigration): string {
  if (progress?.rows_total == null) return 'Preparing the gateway store update.';
  return `Updating the gateway store: ${progress.rows_done.toLocaleString()} of ${progress.rows_total.toLocaleString()} rows.`;
}
