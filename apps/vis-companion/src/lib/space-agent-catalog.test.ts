import { afterEach, beforeEach, expect, it, vi } from 'vitest';
import { loadAgentDirectory } from './space-agent-catalog';

const space = `space:${'a'.repeat(32)}`;
const audience = '1'.repeat(64);
const handle = '2'.repeat(64);
const session = 'local-only';
const login = `Vis-Identity ${'3'.repeat(64)}.${'4'.repeat(128)}`;
const key = { space, audience, login: () => login };
const catalog = { audience, own: [{ session, handle }], peers: [] };
const signal = new AbortController().signal;

beforeEach(() => { vi.stubGlobal('location', new URL('https://demo.invalid/')); });
afterEach(() => vi.unstubAllGlobals());

it('never sends a login over HTTP', async () => {
  vi.stubGlobal('location', new URL('http://127.0.0.1:5375/'));
  const post = vi.fn();
  vi.stubGlobal('fetch', post);
  expect(await loadAgentDirectory(key, signal)).toBeUndefined();
  expect(post).not.toHaveBeenCalled();
});

it('keeps session IDs local and declines a ticket after login renewal', async () => {
  const post = vi.fn<typeof fetch>().mockResolvedValueOnce(Response.json(catalog))
    .mockResolvedValueOnce(Response.json({ ticket: '5'.repeat(64), alias: 'Planner', audience, attached: false }));
  vi.stubGlobal('fetch', post);
  let current: string | null = login;
  const directory = await loadAgentDirectory({ ...key, login: () => current }, signal);
  const rows = await directory?.current()?.list(signal);
  expect(rows?.[0]?.session).toBe(session);
  expect(post.mock.calls.map(([url, init]) => [url, init?.body])).toEqual([
    ['/v1/identity/agents/catalog', JSON.stringify({ space })],
    [`/v1/identity/agents/${handle}/list`, '{}'],
  ]);
  current = null;
  expect(directory?.current()).toBeNull();
  await expect(rows?.[0]?.change(signal)).rejects.toThrow();
  expect(post).toHaveBeenCalledTimes(2);
});

it('rejects stale, ambiguous or malformed descriptors before discovery', async () => {
  const post = vi.fn<typeof fetch>();
  vi.stubGlobal('fetch', post);
  for (const value of [{ ...catalog, peers: [handle] }, { ...catalog, peers: ['../list'] },
    { ...catalog, audience: '6'.repeat(64) }, { ...catalog, peers: [{ session, handle }] }]) {
    post.mockResolvedValueOnce(Response.json(value));
    await expect(loadAgentDirectory(key, signal)).rejects.toThrow();
  }
  expect(post).toHaveBeenCalledTimes(4);
});

it('leaves ordinary chat alone when no host is registered', async () => {
  vi.stubGlobal('fetch', vi.fn().mockResolvedValue(new Response(null, { status: 404 })));
  expect(await loadAgentDirectory(key, signal)).toBeUndefined();
});
