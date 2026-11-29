/**
 * Which plus is busy: one machine's project, and the band inside it when the reader
 * started the session on a group rather than on the project header.
 */
export function creationKey(base: string, root: string, groupId?: string): string {
  return groupId ? `${base}\u0000${root}\u0000${groupId}` : `${base}\u0000${root}`;
}
