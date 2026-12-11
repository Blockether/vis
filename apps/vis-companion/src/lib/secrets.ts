import type { SecretInfo, SecretSource, SseEvent } from './types';

/**
 * THE SECRETS A SESSION CAN USE, as the gateway names them and never as values.
 *
 * Every secret reaches a model as the marker `[secret:NAME]`, so masking leaves the
 * person with two facts to see: what the gateway took out of their message, and what
 * the session holds now. This module is the wire-to-screen half of that: it reads the
 * `secret_info` rows of an event or an answer, folds them into one row per name, and
 * writes the sentences the composer and the panel show.
 *
 * A secret from configuration is NOT a row this app may change: `environment` owns it,
 * and its delete comes back as `409 secret-in-config`.
 */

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

/** The rows of a `GET /v1/sessions/:sid/secrets` answer or a `secrets.stored` frame. */
export function secretRows(value: unknown): SecretInfo[] {
  const list = Array.isArray(value) ? value : [];
  return list.map(secretRow).filter((row): row is SecretInfo => row !== null);
}

/** The rows that a `secrets.stored` event carries. */
export function storedSecrets(event: SseEvent): SecretInfo[] {
  return secretRows(event.secrets);
}

/** The held rows with `rows` folded in: one row per name, and the newest row wins. */
export function mergeSecrets(held: readonly SecretInfo[], rows: readonly SecretInfo[]): SecretInfo[] {
  const merged = [...held];
  for (const row of rows) {
    const at = merged.findIndex((have) => have.name === row.name);
    if (at >= 0) merged[at] = row;
    else merged.push(row);
  }
  return merged.sort((left, right) => left.name.localeCompare(right.name));
}

/** Whether this app may forget the secret: configuration owns a `config` one. */
export function deletable(source: SecretSource): boolean {
  return source !== 'config';
}

/** Where a value may travel: `null` is any host the jail allows. */
export function hostsLabel(hosts: readonly string[] | null): string {
  if (!hosts) return 'any host';
  return hosts.length ? hosts.join(', ') : 'no host';
}

/** One line of the panel: the class, the scope and the hosts the value may reach. */
export function secretFacts(row: SecretInfo): string {
  const scope = row.scope === 'global' ? 'every session' : 'this session';
  return `${row.kind} · ${scope} · ${hostsLabel(row.hosts)}`;
}

/** What the composer says after masking took something out of a request or a result. */
export function keptNotice(rows: readonly SecretInfo[]): string | null {
  const names = rows.map((row) => (row.kind ? `${row.name} (${row.kind})` : row.name));
  if (!names.length) return null;
  return `Secret kept: ${names.join(', ')}`;
}

/**
 * The names that an Undo of a kept notice may delete. The gateway took these out of the
 * person's own text, so they are theirs to forget; a secret from configuration is not.
 */
export function undoNames(rows: readonly SecretInfo[]): string[] {
  const names = rows
    .filter((row) => row.source === 'user' || row.source === 'detected')
    .map((row) => row.name);
  return [...new Set(names)];
}

/** The notice after a delete: the gateway answers `false` when no stored secret had the name. */
export function removedNotice(name: string, removed: boolean): string {
  return removed ? `Secret removed: ${name}` : `No secret named ${name}.`;
}
