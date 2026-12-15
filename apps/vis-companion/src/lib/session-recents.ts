import { createContext, useImperativeHandle, useLayoutEffect, useRef, type RefObject } from 'react';
import { sessionRowKey } from './fleet';
import type { GatewayConn, Session } from './types';

export type Recent = { conn: GatewayConn; session: Session };
type Search = {
  current: string | null;
  rows: Recent[];
  ready: boolean;
  deleted(row: Recent): boolean;
  available(row: Recent): boolean;
  page: { hasMore: boolean; paging: boolean; failed: boolean; load(): void };
  open(row: Recent): void;
};
export type RecentSource = {
  neighbor(key: string, direction: 1 | -1): Recent | undefined;
  open(key: string, row: Recent, remaining: number): boolean;
  arrival(key: string): number;
};
// Only the native shell connects its mounted Search list and transcript header.
export type RecentRef = RefObject<RecentSource | null> | undefined;
export const RecentContext = createContext<RecentRef>(undefined);
const id = ({ conn, session }: Recent) => sessionRowKey(conn, session.id);

// The list survives a pane change. Freeze its order, not the current index:
// the new pane can take a second swipe before the deferred list catches up.
export function useRecentSource(source: RecentRef, search: Search) {
  const sequence = useRef<{ key: string; rows: Recent[]; until: number; remaining: number } | null>(null);
  const prefetched = useRef<string | null>(null);
  useLayoutEffect(() => () => {
    sequence.current = null;
    prefetched.current = null;
  }, [source]);

  useLayoutEffect(() => {
    if (!source || !search.ready) return;
    const held = sequence.current;
    // Search pages extend the one selected machine's list at the older end.
    if (held && held.until > performance.now() && search.rows.length > held.rows.length) {
      const known = new Set(held.rows.map(id));
      const last = search.rows.findIndex((row) => id(row) === id(held.rows[held.rows.length - 1]));
      if (last >= 0) held.rows.push(...search.rows.slice(last + 1).filter((row) => !known.has(id(row))));
    }
    const index = search.rows.findIndex((row) => id(row) === search.current);
    const { page } = search;
    // Search includes the open row even outside the loaded window. Never walk
    // the whole archive just because that row still sorts last after a page.
    if (index < 0 || index < search.rows.length - 3 || prefetched.current === search.current) return;
    if (page.hasMore && !page.paging && !page.failed) {
      prefetched.current = search.current;
      page.load();
    }
  });

  useImperativeHandle(source ?? null, () => ({
    neighbor(key, direction) {
      let held = sequence.current;
      if (!held || held.key !== key || performance.now() >= held.until) {
        if (!search.ready || search.rows.length < 2) return;
        held = { key, rows: [...search.rows], until: 0, remaining: 0 };
        sequence.current = held;
      }
      held.until = performance.now() + 3000;
      const at = held.rows.findIndex((row) => id(row) === key);
      if (at < 0) return;
      for (let i = at + direction; held.rows[i]; i += direction) {
        if (!search.deleted(held.rows[i])) return held.rows[i];
      }
    },
    open(key, row, remaining) {
      const held = sequence.current;
      if (!held || held.key !== key || search.deleted(row) || !search.available(row)) return false;
      held.key = id(row);
      held.until = performance.now() + 3000;
      held.remaining = remaining;
      search.open(row);
      return true;
    },
    arrival(key) {
      const held = sequence.current;
      if (!held || held.key !== key) return 0;
      const offset = held.remaining;
      held.remaining = 0;
      return offset;
    },
  }));
}
