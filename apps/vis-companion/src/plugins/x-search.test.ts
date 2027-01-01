// @vitest-environment jsdom
import { expect, it, vi } from 'vitest';
import { browserTabs } from '@/lib/browser-control';
import { scanX } from './x-search';

it('ranks each language in the selected tab and skips stale or duplicate posts', async () => {
  vi.useFakeTimers();
  try {
    const tabs = browserTabs();
    tabs.bind({ open() {}, close() {}, focus() {} });
    const searches: string[] = [];
    const info = () => ({ focused: true, loading: false, address: 'https://x.com/home' });
    const other = vi.fn(async () => '');
    tabs.attach('other', { profile: 'Other', info, run: other });
    tabs.attach('work', {
      profile: 'Work', info, canRead: () => true,
      async run(action) {
        if (action.kind === 'navigate') searches.push(new URL(action.url).searchParams.get('q')!);
        if (action.kind !== 'evaluate') return '';
        const lang = searches.length === 1 ? 'PL' : 'EN';
        const post = { lang, published: new Date().toISOString(), subject: 'AI', area: 'code', preview: 'test',
          url: 'https://x.com/example/status/' + searches.length, likes: '2' };
        return JSON.stringify([post, { ...post, url: post.url + '0', likes: '11' },
          { ...post, url: post.url + '1', published: new Date(0).toISOString() }]);
      },
    });
    const scan = scanX(tabs, tabs.xTabs()[1].id, new AbortController().signal);
    await vi.runAllTimersAsync();
    expect((await scan).map(row => [row.lang, row.likes])).toEqual([
      ['PL', '11'], ['PL', '2'], ['EN', '11'], ['EN', '2'],
    ]);
    expect(searches).toEqual([expect.stringContaining('lang:pl'), expect.stringContaining('lang:en')]);
    expect(other).not.toHaveBeenCalled();
  } finally { vi.useRealTimers(); }
});
