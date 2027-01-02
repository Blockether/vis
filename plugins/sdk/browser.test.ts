import { expect, it } from 'vitest';
import { gatewayRoutes, type SessionToolRequest } from 'vis-sdk-ts';

it('sends built-ins, browser and extension calls as data through one session', async () => {
  const calls: SessionToolRequest[] = [];
  const { tools } = gatewayRoutes(async <T>(method: string, path: string, body?: unknown) => {
    expect(method).toBe('POST');
    expect(path).toBe('/v1/sessions/session%20a/tools');
    calls.push(body as SessionToolRequest);
    const name = calls.at(-1)?.name;
    const result = name === 'browser.tabs.open' || name === 'browser.profiles.use'
      ? {id:'one',profile:'X',engine:'firefox'} : null;
    return { status: 'success', result } as T;
  }, {session:'session a'});
  const { grep, browser } = tools;
  await grep({ query: 'hello', context: 1 });
  await browser.start({engine:'firefox'});
  await browser.tabs.open();
  await browser.profiles.use({tab:'one',profile:'X'});
  await tools.call('board.read', ['42'], {preview:true});
  await browser.stop();
  expect(calls).toEqual([
    { name:'grep', args:[], kwargs:{query:'hello',context:1} },
    { name:'browser.start', args:[], kwargs:{engine:'firefox'} },
    { name:'browser.tabs.open', args:[], kwargs:{} },
    { name:'browser.profiles.use', args:[], kwargs:{tab:'one',profile:'X'} },
    { name:'board.read', args:['42'], kwargs:{preview:true} },
    { name:'browser.stop', args:[], kwargs:{} },
  ]);
});

it('propagates a sign-in failure without starting another browser', async () => {
  const { tools } = gatewayRoutes(async <T>() =>
    ({ status: 'failure', error: { type: 'BrowserError', message: 'X sign-in required' } }) as T
  , { session: 's' });
  await expect(tools.browser.scan_x({tab:'tab'})).rejects.toThrow('X sign-in required');
});
