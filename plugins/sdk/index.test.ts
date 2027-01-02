import { expect, expectTypeOf, it, vi } from 'vitest';
import { createVisClient, VisError, type PluginCatalog, type PluginSnapshot } from 'vis-sdk-ts';
import { GATEWAY_PROTOCOL } from '../../apps/vis-companion/src/lib/gateway-vocabulary.generated.ts';

it('uses the gateway contract for JSON paths and plugin calls without importing a view', async () => {
  const fetch = vi.fn<typeof globalThis.fetch>(async () => Response.json({ installed: true, state: null, result: 0 }));
  const vis = createVisClient({ url: 'https://gateway.test/base/', token: 'test', fetch });
  const reply = await vis.plugin({ id: 'notes', operation: 'worker', digest: 'abc', sid: 'a', action: { kind: 'read' } });
  expectTypeOf(reply).toEqualTypeOf<PluginSnapshot>();
  expect(reply.result).toBe(0);
  const [url, init] = fetch.mock.calls[0];
  expect(url).toBe('https://gateway.test/base/v1/plugins/actions/run');
  expect(init).toMatchObject({ method: 'POST', credentials: 'omit', redirect: 'error' });
  expect(new Headers(init?.headers).get('X-Vis-Protocol')).toBe(String(GATEWAY_PROTOCOL));
  expect(new Headers(init?.headers).get('Authorization')).toBe('Bearer test');
  expect(JSON.parse(String(init?.body))).toMatchObject({ operation: 'worker', sid: 'a' });
  await vis.request('GET /v1/sessions/:sid', { params: { sid: 'a/b?' }, query: new URLSearchParams({ q: 'a b' }) });
  expect(fetch.mock.calls[1][0]).toBe('https://gateway.test/base/v1/sessions/a%2Fb%3F?q=a+b');
  expect(() => vis.pluginPackage('..')).toThrow('Invalid path parameter');
  expectTypeOf(vis.plugins).returns.resolves.toEqualTypeOf<PluginCatalog>();
  if (false) {
    // @ts-expect-error Required path parameter.
    await vis.request('GET /v1/plugins/:name');
    // @ts-expect-error Unknown operation.
    await vis.request('POST /v1/plugins/actions/run', { body: { id: 'test', operation: 'other' } });
    // @ts-expect-error Body is required.
    await vis.request('POST /v1/plugins/actions/run');
  }
});

it('never replays a mutation or copies response text into an exception', async () => {
  const fetch = vi.fn<typeof globalThis.fetch>(async () => new Response('private', { status: 409 }));
  const vis = createVisClient({ url: 'https://gateway.test', fetch });
  const pending = vis.plugin({ id: 'notes', operation: 'disable', digest: 'old' });
  await expect(pending).rejects.toBeInstanceOf(VisError);
  await expect(pending).rejects.toMatchObject({ message: 'Vis gateway returned HTTP 409', status: 409 });
  expect(fetch).toHaveBeenCalledOnce();
});

it('distinguishes gateway failures and only displays public details', async () => {
  for (const is_public of [false, true]) {
    const fetch = async () => Response.json({
      error: { type: 'browser_inactive', is_public, message: 'Start the browser.' },
    }, { status: 409 });
    const client = createVisClient({ url: 'https://gateway.test', session: 's', fetch });
    await expect(client.tools.browser.tabs.list()).rejects.toMatchObject({
      status: 409, code: 'browser_inactive',
      message: is_public ? 'Start the browser.' : 'Vis gateway returned HTTP 409',
    });
  }
});
