// @vitest-environment jsdom
import { expect, it } from 'vitest';
import { directions, keys } from './browser-command';
import { browserExtensions, browserTabs, parseCall } from './browser-control';

const symbols = browserExtensions.extensions.flatMap(extension => extension.symbols);
function page(method: string) {
  const symbol = symbols.find(item => item.name === 'browser.' + method);
  if (!symbol) throw new Error('Missing Browser tool ' + method);
  return symbol.doc;
}

it('gives apropos a complete first line and doc the callable help for every Browser operation', () => {
  const sample = new Map([
    ['profile', 'Work X'], ['tab', 'tab-2'], ['url', 'https://example.test/'], ['id', 'r2'], ['ref', 'control_5'],
    ['expression', 'document.title'], ['filter', 'fetch.json'], ['text', 'Gdańsk'], ['key', 'Enter'], ['direction', 'down'],
  ]);
  for (const symbol of symbols) {
    const { name, doc, contract } = symbol;
    expect(doc.split('\n')[0].length, name).toBeLessThanOrEqual(160);
    expect(contract.description, name).toBe(doc);
    const args = contract.parameters.map(({ name }) => {
      const value = sample.get(name);
      if (!value) throw new Error('Unknown Browser parameter ' + name);
      return value;
    });
    const parsed = parseCall({ id: 'help', name, args, kwargs: {} });
    expect('browser.' + (parsed.kind === 'page' ? parsed.action.kind : parsed.kind)).toBe(name);
  }
  expect(() => parseCall({ id: 'unsupported', name: 'browser.unknown', args: [], kwargs: {} })).toThrow();
});

it('documents the actual tab record and one-block workflow for a shared page', async () => {
  const tabs = browserTabs();
  tabs.bind({
    open(slot) {
      tabs.attach(slot, {
        info: () => ({ focused: true, loading: false, address: 'https://example.test/' }),
        run: async command => command.kind,
      });
    },
    close() {},
    focus() {},
  });
  const signal = new AbortController().signal;
  const opened = await tabs.run({ kind: 'tabs.open', url: 'https://example.test/' }, () => {}, signal);
  expect(opened).toMatchObject({ id: expect.any(String), focused: true });
  if (typeof opened !== 'object' || !('id' in opened)) throw new Error('Missing tab id');
  expect(await tabs.run({ kind: 'page', tab: opened.id, action: { kind: 'snapshot' } }, () => {}, signal)).toBe('snapshot');
  const help = page('tabs.open');
  expect(help).toMatch(/await browser\.tabs\.open\(url\)\)\[['"]id['"]\]/);
  expect(help).toContain('await browser.snapshot(tab)');
  expect(page('snapshot')).toMatch(/DOM.*ref/i);
  expect(page('wait')).toMatch(/3 seconds.*ref/i);
  for (const key of keys) expect(page('press')).toContain(key);
  for (const direction of directions) expect(page('scroll')).toContain(direction);
});

it('makes diagnostic capabilities and their limits discoverable by topic', () => {
  expect(page('console')).toMatch(/JavaScript/i);
  expect(page('network.list')).toMatch(/resource timing/i);
  expect(page('network.list')).toContain('unread');
  expect(page('network.list')).toContain('unknown');
  expect(page('network.get')).toMatch(/network\.list/);
  expect(page('trace.start')).toContain('browser.trace.stop(tab)');
  expect(page('trace.start')).toContain('browser.trace.analyze(tab)');
  expect(page('heap.snapshot')).toContain('jsHeapAvailable');
  expect(page('screenshot')).toContain('PNG');
});

it('requires a bounded expression and tags JavaScript as an external action', () => {
  const name = 'browser.evaluate';
  const expr = (expression: string) => parseCall({ id: 'x', name, kwargs: { expression }, args: ['tab'] });
  expect(symbols.find(s => s.name === name)?.tag).toBe('external');
  expect(page('evaluate')).toMatch(/JavaScript.*JSON/);
  expect(expr('document.title')).toMatchObject({ action: { kind: 'evaluate', expression: 'document.title' } });
  for (const text of [' ', '€'.repeat(1400), 'a\0b']) expect(() => expr(text)).toThrow();
});

it('matches only network categories and accepts an omitted list filter', () => {
  const args = { id: 'x', name: 'browser.network.list', args: ['tab'], kwargs: {} };
  expect(parseCall(args)).toMatchObject({ action: { kind: 'network.list' } });
  expect(parseCall({ ...args, kwargs: { filter: 'FETCH.json' } })).toMatchObject({ action: { filter: 'fetch.json' } });
  expect(() => parseCall({ ...args, kwargs: { other: 'x' } })).toThrow();
  expect(() => parseCall({ ...args, name: 'browser.network.wait' })).toThrow();
  for (const filter of ['a.b.c', 'fetch?key', 'abc/', 'a'.repeat(25)]) {
    expect(() => parseCall({ ...args, kwargs: { filter } })).toThrow();
  }
  expect(page('network.wait')).toContain('trace.start');
});

it('keeps X profile labels local and does not select other sites or stale tabs', async () => {
  const tabs = browserTabs();
  const page = { profile: 'Work X', info: () => ({ focused: true, loading: false, address: 'https://x.com/home' }), run: async () => '' };
  const remove = tabs.attach('x', page);
  tabs.attach('other', { ...page, info: () => ({ ...page.info(), address: 'https://x.com.example.org/' }) });
  expect(tabs.xTabs()).toEqual([{ id: expect.any(String), profile: 'Work X' }]);
  const list = await tabs.run({ kind: 'tabs.list' }, () => {}, new AbortController().signal);
  expect(JSON.stringify(list)).not.toContain('Work X');
  remove();
  expect(tabs.xTabs()).toEqual([]);
});

it('routes browser.profiles.list and use to the focused tab and returns its fresh handle', async () => {
  const tabs = browserTabs();
  tabs.bind({ open() {}, close() {}, focus() {} });
  const signal = new AbortController().signal;
  const invoke = (method: string, args: string[]) => tabs.run(parseCall({
    id: 'profiles', name: 'browser.profiles.' + method, args, kwargs: {},
  }), () => {}, signal);
  const info = () => ({ focused: true, loading: false, address: '' });
  const next = { info, run: async () => '', profile: 'Work X' };
  const disconnect = tabs.attach('page', {
    ...next, profile: 'Default',
    profiles: () => ['Default', 'Work X'],
    switchProfile: () => { disconnect(); tabs.attach('page', next); },
  });
  const rows = await tabs.run({ kind: 'tabs.list' }, () => {}, signal);
  if (!Array.isArray(rows) || !rows[0] || typeof rows[0] === 'string') throw Error('Missing tab');
  const id = rows[0].id;
  expect(await invoke('list', [id])).toEqual(['Default', 'Work X']);
  await expect(invoke('use', [id, 'Unknown'])).rejects.toThrow('Unknown profile');
  for (const invalid of [' Work X', 'a\0b', '', 'x'.repeat(41)]) {
    expect(() => invoke('use', [id, invalid])).toThrow('Invalid browser argument profile');
  }
  const switched = await invoke('use', [id, 'Work X']);
  expect(switched).toMatchObject({ id: expect.not.stringMatching(id), focused: true });
  await expect(invoke('list', [id])).rejects.toThrow('Unknown tab');
});
