/** The base address that listeners and snapshots of one gateway are keyed by. */
export function normalizeBase(url: string): string {
  return url.replace(/\/+$/, '');
}
