import { createContext } from 'react';
import type { SharedSpace, ShareSource } from '../lib/identity-chat';
import { readerAt } from '../lib/identity-transport';

export const OpenSharedSpace = createContext<((space: SharedSpace, through: number) => void) | null>(null);

export type PendingShare = { space: SharedSpace; ticket: string };

export function pendingShareScope({ session, turn, attachment }: ShareSource): string | null {
  try {
    const base = location.origin;
    const reader = readerAt(base);
    if (reader) return `vis.space-share.pending:${JSON.stringify([base, reader, session, turn, attachment])}:`;
  } catch { /* Without readable identity storage there is no safe share scope. */ }
  return null;
}

function pendingKey(scope: string, space: string) {
  return scope + JSON.stringify(space);
}

function parsePending(raw: string, space: string): PendingShare {
  const value = JSON.parse(raw) as { name?: unknown; ticket?: unknown } | null;
  if (!value || typeof value.name !== 'string' || typeof value.ticket !== 'string' || !value.ticket) {
    throw new Error('Invalid saved share');
  }
  return { space: { id: space, name: value.name, publish: false }, ticket: value.ticket };
}

export function getPendingShare(scope: string, space: string): PendingShare | undefined {
  const raw = localStorage.getItem(pendingKey(scope, space));
  return raw === null ? undefined : parsePending(raw, space);
}

export function listPendingShares(scope: string): PendingShare[] {
  const shares: PendingShare[] = [];
  for (let i = 0; i < localStorage.length; i++) {
    const key = localStorage.key(i);
    if (!key?.startsWith(scope)) continue;
    const space: unknown = JSON.parse(key.slice(scope.length));
    if (typeof space !== 'string') throw new Error('Invalid saved Space');
    const pending = getPendingShare(scope, space);
    if (pending) shares.push(pending);
  }
  return shares;
}

export function persistPendingShare(scope: string, { space, ticket }: PendingShare) {
  localStorage.setItem(pendingKey(scope, space.id), JSON.stringify({ name: space.name, ticket }));
}

export function clearPendingShare(scope: string, { space, ticket }: PendingShare) {
  if (getPendingShare(scope, space.id)?.ticket === ticket) localStorage.removeItem(pendingKey(scope, space.id));
}
