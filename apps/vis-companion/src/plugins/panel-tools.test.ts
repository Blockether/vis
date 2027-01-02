import { expect, it, vi } from 'vitest';
import { gatewayRoutes } from '../lib/vis-sdk';
import { panelTools } from './panel-tools';

it('limits a grant to one session and one disposable browser tab', async () => {
  const calls: string[] = [];
  const client = gatewayRoutes(async <T>(_method: string, path: string, body?: unknown) => {
    expect(path).toBe('/v1/sessions/here/tools');
    if (!body || typeof body !== 'object' || !('name' in body)) throw Error();
    const name = String(body.name);
    calls.push(name);
    const result = name === 'browser.tabs.open' ? {id:'a',profile:'Default',engine:'webkit'}
      : name === 'browser.profiles.use' ? {id:'b',profile:'X',engine:'webkit'}
      : name === 'browser.scan_x' ? [] : null;
    return { status: 'success', result } as T;
  });
  const approve = vi.fn(() => true);
  let current = true;
  const bridge = panelTools(client.session('here').tools.browser, 'here', () => current, approve);
  const call = (name: string, tab?: string, sid = 'here') => bridge.run(sid, {
    name, args: [], kwargs: tab ? { tab, profile: 'X' } : {},
  });
  await expect(call('shell')).rejects.toThrow();
  await expect(call('browser.tabs.open', undefined, 'other')).rejects.toThrow();
  expect(calls).toEqual([]);
  await call('browser.tabs.open');
  await expect(call('browser.profiles.use', 'foreign')).rejects.toThrow();
  await call('browser.profiles.use', 'a');
  await expect(call('browser.scan_x', 'a')).rejects.toThrow();
  await call('browser.scan_x', 'b');
  current = false;
  await expect(call('browser.scan_x', 'b')).rejects.toThrow();
  await bridge.dispose();
  expect(approve).toHaveBeenCalledOnce();
  expect(calls).toEqual(['browser.tabs.open','browser.profiles.use','browser.scan_x','browser.tabs.close']);
});

it('rejects a denied grant before accessing the browser', async () => {
  const send = vi.fn(async () => { throw Error('unexpected gateway call'); });
  const bridge = panelTools(gatewayRoutes(send).session('s').tools.browser, 's', () => true, () => false);
  await expect(bridge.run('s', {name:'browser.tabs.open', args:[], kwargs:{}})).rejects.toThrow('denied');
  expect(send).not.toHaveBeenCalled();
});

it('discards late results and closes a grant’s tab when the panel disappears', async () => {
  let active = true;
  const calls: string[] = [];
  const client = gatewayRoutes(async <T>(_method: string, _path: string, body?: unknown) => {
    if (!body || typeof body !== 'object' || !('name' in body)) throw Error();
    calls.push(String(body.name));
    active = false;
    return { status: 'success', result: body.name === 'browser.tabs.open'
      ? {id:'a',profile:'Default',engine:'webkit'} : null } as T;
  });
  const bridge = panelTools(client.session('s').tools.browser, 's', () => active, () => true);
  await expect(bridge.run('s', {name:'browser.tabs.open', args:[], kwargs:{}})).rejects.toThrow('denied');
  expect(calls).toEqual(['browser.tabs.open','browser.tabs.close']);
});

it('waits for the host permission prompt before opening a tab', async () => {
  const send = vi.fn(async () => { throw Error('unexpected gateway call'); });
  const bridge = panelTools(gatewayRoutes(send).session('s').tools.browser, 's', () => true, async () => false);
  await expect(bridge.run('s', {name:'browser.tabs.open', args:[], kwargs:{}})).rejects.toThrow('denied');
  expect(send).not.toHaveBeenCalled();
});
