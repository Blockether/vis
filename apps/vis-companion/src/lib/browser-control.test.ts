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
    ['tab', 'tab-2'], ['url', 'https://example.test/'], ['id', 'r2'], ['ref', 'control_5'],
    ['text', 'Gdańsk'], ['key', 'Enter'], ['direction', 'down'],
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
  expect(() => parseCall({ id: 'unsupported', name: 'browser.evaluate', args: [], kwargs: {} })).toThrow();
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
