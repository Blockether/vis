import { expect, it } from 'vitest';
import { rankXPages, xSearchPlan } from './x-search';

it('ranks both languages and drops stale, foreign and duplicate posts', () => {
  const { urls } = xSearchPlan();
  const batches = urls.map((url, i) => {
    const lang = i ? 'EN' : 'PL';
    expect(new URL(url).searchParams.get('q')).toContain('lang:' + lang.toLowerCase());
    const post = { lang, published: new Date().toISOString(), subject: 'AI', area: 'code', preview: 'test',
      url: 'https://x.com/example/status/' + i, likes: '2' };
    return [JSON.stringify([post, { ...post, url: post.url + '0', likes: '11' },
      { ...post, url: post.url + '1', published: new Date(0).toISOString() },
      { ...post, url: 'https://x.com.example.org/test/status/123' }]), JSON.stringify([post])];
  });
  expect(rankXPages(batches).map(row => [row.lang, row.likes])).toEqual([
    ['PL', '11'], ['PL', '2'], ['EN', '11'], ['EN', '2'],
  ]);
});
