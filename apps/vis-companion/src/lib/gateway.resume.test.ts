// What a reconnect and a relaunch must not throw away: the facts only the list
// row carries.
import { afterEach, beforeEach, describe, expect, it, vi } from 'vitest';

import type { Session } from './types';

class MemoryStorage implements Storage {
  private readonly rows = new Map<string, string>();

  get length(): number {
    return this.rows.size;
  }

  clear(): void {
    this.rows.clear();
  }

  getItem(key: string): string | null {
    return this.rows.get(key) ?? null;
  }

  key(index: number): string | null {
    return Array.from(this.rows.keys())[index] ?? null;
  }

  removeItem(key: string): void {
    this.rows.delete(key);
  }

  setItem(key: string, value: string): void {
    this.rows.set(key, value);
  }
}

const storage = new MemoryStorage();
const conn = { url: 'http://gateway.example.com:7890' };

beforeEach(() => {
  storage.clear();
  vi.resetModules();
  vi.stubGlobal('localStorage', storage);
  vi.stubGlobal('window', globalThis);
});

afterEach(() => {
  vi.useRealTimers();
  vi.unstubAllGlobals();
  vi.restoreAllMocks();
});

// Regression, duplicate project header: `GET /v1/sessions/:sid` answers a LEAN row
// — against a live gateway it omits `workspace`, `is_unread` and `unread_answers`
// — and the reconcile took it wholesale, so opening a session DELETED the
// workspace the list had established. The row then grouped under the empty path
// and its project grew a second, nameless header beside the real one.
describe('a lean single-session payload', () => {
  const workspace = { root: '/repo/a' };

  const listRow: Session = {
    id: 's1',
    title: 'Row',
    live: false,
    current_turn_id: null,
    turn_count: 3,
    server_time_ms: 0,
    workspace,
    is_unread: true,
    unread_answers: 2,
  };

  /** Exactly what the gateway answers for one session: the list row, less those keys. */
  function leanRow(extra: Partial<Session> = {}): Record<string, unknown> {
    const { workspace: _w, is_unread: _u, unread_answers: _a, ...lean } = listRow;
    return { ...lean, ...extra };
  }

  async function warmed(detail: Record<string, unknown>) {
    vi.stubGlobal(
      'fetch',
      vi.fn(
        async (input: string) =>
          new Response(
            JSON.stringify(
              new URL(input).pathname === '/v1/sessions' ? { sessions: [listRow] } : detail,
            ),
          ),
      ),
    );
    const { GatewayClient } = await import('./gateway');
    const client = new GatewayClient(conn);
    await client.listSessions();
    return client;
  }

  it('never deletes the workspace the list established', async () => {
    const client = await warmed(leanRow());
    const merged = await client.session('s1');

    expect(merged.workspace).toEqual(workspace);
    expect(client.cachedSession('s1')?.workspace).toEqual(workspace);
    // The list snapshot is what the project headers are grouped from.
    expect(client.cachedSessions()?.[0]?.workspace).toEqual(workspace);
    expect(merged.is_unread).toBe(true);
    expect(merged.unread_answers).toBe(2);
  });

  it('still wins on every fact it does carry', async () => {
    const client = await warmed(leanRow({ title: 'Renamed', turn_count: 4 }));
    const merged = await client.session('s1');

    expect(merged.title).toBe('Renamed');
    expect(merged.turn_count).toBe(4);
    expect(merged.workspace).toEqual(workspace);
  });

  it('clears a workspace the gateway reports as gone', async () => {
    const client = await warmed(leanRow({ workspace: null }));

    await expect(client.session('s1')).resolves.toMatchObject({ workspace: null });
  });

  // The full chain the duplicate header came down: open the session (lean row
  // cached), then star it — the PATCH echo is lean too, and absorbing it wrote
  // that row back into the LIST snapshot, which is what the headers group by.
  it('survives an echoed row being absorbed back into the list', async () => {
    const client = await warmed(leanRow({ favorite_rank: 1 }));
    await client.session('s1');
    const starred = await client.setSessionFavorite('s1', true);

    expect(starred.favorite_rank).toBe(1);
    expect(starred.workspace).toEqual(workspace);
    expect(client.cachedSessions()?.[0]?.workspace).toEqual(workspace);
  });
});
