// @vitest-environment jsdom
import { createRef } from 'react';
import { renderHook } from '@testing-library/react';
import { expect, it, vi } from 'vitest';
import { listSession } from '../screens/sessions-screen-harness';
import { sessionRowKey } from './fleet';
import { useRecentSource, type Recent, type RecentSource } from './session-recents';

const conn = { url: 'https://one.example', token: 'test' };
const key = (sid: string) => sessionRowKey(conn, sid);
const recent = (id: string) => ({ conn, session: listSession({ id }) });

it('holds the Search order for three seconds and skips deleted rows', () => {
  const source = createRef<RecentSource>();
  const clock = vi.spyOn(performance, 'now').mockReturnValue(0);
  const open = vi.fn();
  const page = { hasMore: true, paging: false, failed: false, load: vi.fn() };
  const deleted = new Set<string>();
  const [a, b, c, d] = ['a', 'b', 'c', 'd'].map(recent);
  const { rerender, unmount } = renderHook((rows: Recent[]) => useRecentSource(source, {
    current: key('a'), rows, ready: true, page, open,
    deleted: (row) => deleted.has(row.session.id), available: (row) => row !== d,
  }), { initialProps: [a, b, c] });
  try {
    expect(page.load).toHaveBeenCalledOnce();
    expect(source.current!.neighbor(key('a'), -1)).toBeUndefined();
    expect(source.current!.neighbor(key('a'), 1)).toBe(b);
    expect(source.current!.open(key('a'), b, 40)).toBe(true);
    expect(source.current!.arrival(key('b'))).toBe(40);
    expect(source.current!.arrival(key('b'))).toBe(0);
    page.hasMore = false;
    rerender([a, b, c, d]);
    rerender([c, b, a, d]);
    clock.mockReturnValue(2900);
    expect(source.current!.neighbor(key('b'), -1)).toBe(a);
    deleted.add('c');
    expect(source.current!.neighbor(key('b'), 1)).toBe(d);
    expect(source.current!.open(key('b'), d, 0)).toBe(false);
    expect(open).toHaveBeenCalledExactlyOnceWith(b);
    clock.mockReturnValue(6000);
    expect(source.current!.neighbor(key('b'), 1)).toBe(a);
    expect(source.current!.neighbor(sessionRowKey({ ...conn, url: 'https://other.example' }, 'b'), 1)).toBeUndefined();
  } finally {
    unmount();
    clock.mockRestore();
  }
});
