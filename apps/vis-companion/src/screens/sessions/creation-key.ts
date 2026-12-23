import { randomUuid } from '../../lib/uuid';

/**
 * Which plus is busy: one machine's project, and the band inside it when the reader
 * started the session on a group rather than on the project header.
 */
export function creationKey(base: string, root: string, spaceId?: string): string {
  return spaceId ? `${base}\u0000${root}\u0000${spaceId}` : `${base}\u0000${root}`;
}

/** Whether a session is being created in this Space, in any project. */
export function isCreatingInSpace(at: string | null | undefined, base: string, spaceId: string): boolean {
  return at != null && at.startsWith(`${base}\u0000`) && at.endsWith(`\u0000${spaceId}`);
}

/** Reuse the key if a create on the same project or group gets no answer. */
export function createAttempt(keys: Map<string, string>, at: string): string {
  const idempotencyKey = keys.get(at) ?? `companion:${randomUuid()}`;
  keys.set(at, idempotencyKey);
  return idempotencyKey;
}
