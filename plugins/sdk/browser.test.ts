import { expect, it } from 'vitest';
import { gatewayRoutes, type BrowserCommand } from 'vis-sdk-ts';

it('uses the same session route for the plugin and Companion', async () => {
  const calls: BrowserCommand[] = [];
  const browser = gatewayRoutes(async <T>(method: string, path: string, body?: unknown) => {
    expect(method).toBe('POST');
    expect(path).toBe('/v1/sessions/session%20a/browser/tools');
    calls.push(body as BrowserCommand);
    return { status: 'success', result: null } as T;
  }).browser('session a');
  await browser.start('firefox');
  await browser.tabs.open();
  await browser.tabs.list();
  await browser.profiles.list();
  await browser.profiles.use('one', 'X');
  await browser.scanX('two');
  await browser.tabs.close('two');
  await browser.stop();
  expect(calls).toEqual([
    { method: 'start', engine: 'firefox' }, { method: 'tabs.open' },
    { method: 'tabs.list' }, { method: 'profiles.list' },
    { method: 'profiles.use', tab: 'one', profile: 'X' },
    { method: 'scan_x', tab: 'two' }, { method: 'tabs.close', tab: 'two' },
    { method: 'stop' },
  ]);
});

it('propagates a sign-in failure without starting another browser', async () => {
  const browser = gatewayRoutes(async <T>() =>
    ({ status: 'failure', error: { type: 'BrowserError', message: 'X sign-in required' } }) as T
  ).browser('s');
  await expect(browser.scanX('tab')).rejects.toThrow('X sign-in required');
});
