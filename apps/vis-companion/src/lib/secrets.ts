import type { SecretInfo, SecretSource } from './wire.generated';

/** Parse secret metadata without retaining values. */
const SOURCES: readonly SecretSource[] = ['user', 'detected', 'config', 'extension'];

function sourceOf(value: unknown): SecretSource | null {
  return SOURCES.find((source) => source === value) ?? null;
}

/**
 * One `secret_info` row, or `null` for anything else. A gateway that answers a value
 * instead is not a gateway this app can read: the row keeps only the fields it knows.
 */
export function secretRow(value: unknown): SecretInfo | null {
  if (!value || typeof value !== 'object') return null;
  const row = value as Record<string, unknown>;
  const name = typeof row.name === 'string' ? row.name.trim() : '';
  const source = sourceOf(row.source);
  if (!name || !source) return null;
  const hosts = Array.isArray(row.hosts)
    ? row.hosts.filter((host): host is string => typeof host === 'string' && host.length > 0)
    : null;
  return {
    name,
    kind: typeof row.kind === 'string' && row.kind ? row.kind : 'secret',
    source,
    scope: row.scope === 'global' ? 'global' : 'session',
    hosts,
    created_at: typeof row.created_at === 'number' && Number.isFinite(row.created_at) ? row.created_at : 0,
  };
}

/** The `secret_info` rows of a list. */
export function secretRows(value: unknown): SecretInfo[] {
  const list = Array.isArray(value) ? value : [];
  return list.map(secretRow).filter((row): row is SecretInfo => row !== null);
}
