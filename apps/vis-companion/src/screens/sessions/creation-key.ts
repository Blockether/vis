import { randomUuid } from '../../lib/uuid';

/**
 * Which plus is busy: one machine's project, and the band inside it when the reader
 * started the session on a group rather than on the project header.
 */
export function creationKey(base: string, root: string, groupId?: string): string {
  return groupId ? `${base}\u0000${root}\u0000${groupId}` : `${base}\u0000${root}`;
}

/**
 * The retry key of one create: the same plus and runtime reuse the key of a create that
 * failed, so a create that reached the gateway is not made twice.
 */
export function createAttempt(
  keys: Map<string, string>,
  at: string,
  runtimeId: string | undefined,
): { key: string; idempotencyKey: string } {
  const key = JSON.stringify([at, runtimeId ?? 'python']);
  const idempotencyKey = keys.get(key) ?? `companion:${randomUuid()}`;
  keys.set(key, idempotencyKey);
  return { key, idempotencyKey };
}
