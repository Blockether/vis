import { randomUuid } from '../../lib/uuid';

/**
 * Which plus is busy: one machine's project, and the band inside it when the reader
 * started the session on a group rather than on the project header.
 */
export function creationKey(base: string, root: string, groupId?: string): string {
  return groupId ? `${base}\u0000${root}\u0000${groupId}` : `${base}\u0000${root}`;
}

/** Reuse the key if a create on the same project or group gets no answer. */
export function createAttempt(keys: Map<string, string>, at: string): string {
  const idempotencyKey = keys.get(at) ?? `companion:${randomUuid()}`;
  keys.set(at, idempotencyKey);
  return idempotencyKey;
}
