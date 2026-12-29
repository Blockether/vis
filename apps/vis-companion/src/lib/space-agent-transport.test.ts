import { expect, it, vi } from 'vitest';
import type { SpaceAgentSnapshot } from './space-agent';
import { spaceAgentTransport } from './space-agent-transport';

const scope = '1'.repeat(64);
const space = `space:${'2'.repeat(32)}`;
const agent = '3'.repeat(64);
const binding = { scope, space, agent, audience: ['4'.repeat(64), '5'.repeat(64)] };
const login = `Vis-Identity ${'a'.repeat(64)}.${'b'.repeat(128)}`;
const ask = { scope, space, agent, question: 'Count rows' };
const ack = { scope, space, accepted: true };
const pin: SpaceAgentSnapshot = {
  role: 'member', binding, frame: binding,
  entries: [{ id: 1, agent, body: 'Done', files: [{ name: 'result.txt', media_type: 'text/plain', size: 2 }] }],
};
function fixture(reply: () => Promise<Response>) {
  const host = { login: () => login, current: () => pin, subscribe: () => () => {}, exchange: vi.fn(reply) };
  return { host, channel: spaceAgentTransport(host) };
}

it('pins a same-origin POST and consumes the offer once', async () => {
  const { host, channel } = fixture(async () => Response.json(ack));
  await expect(channel.ask(ask, pin)).resolves.toEqual(ack);
  expect(host.exchange).toHaveBeenCalledWith('ask', expect.objectContaining({
    method: 'POST', credentials: 'omit', redirect: 'error', mode: 'same-origin', cache: 'no-store',
    headers: { Authorization: login, 'Content-Type': 'application/json' }, body: JSON.stringify(ask),
  }));
  await expect(channel.ask(ask, pin)).rejects.toThrow();
  expect(host.exchange).toHaveBeenCalledTimes(1);
});

it('rejects a changed audience before sending or consuming the offer', async () => {
  const { host, channel } = fixture(async () => Response.json(ack));
  const stale = { ...pin, binding: { ...binding, audience: ['6'.repeat(64), '7'.repeat(64)] } };
  host.current = () => stale;
  await expect(channel.ask(ask, stale)).rejects.toThrow();
  await expect(channel.read(1, 0, stale, new AbortController().signal)).rejects.toThrow();
  expect(host.exchange).not.toHaveBeenCalled();
  host.current = () => pin;
  await expect(channel.ask(ask, pin)).resolves.toEqual(ack);
});

it.each([
  async () => { throw new Error('lost acknowledgement'); },
  async () => new Response(null, { status: 401 }),
  async () => Response.json({ ...ack, scope: '9'.repeat(64) }),
  async () => new Response(' '.repeat(1024) + JSON.stringify(ack)),
])('never retries an uncertain submission %#', async reply => {
  const { host, channel } = fixture(reply);
  await expect(channel.ask(ask, pin)).rejects.toThrow();
  await expect(channel.ask(ask, pin)).rejects.toThrow();
  expect(host.exchange).toHaveBeenCalledTimes(1);
});

it('discards late responses when a login changes', async () => {
  const { host, channel } = fixture(async () => Response.json(ack));
  const pending = channel.ask(ask, pin);
  host.login = () => login.replaceAll('b', 'c');
  expect(channel.current()).toBeNull();
  await expect(pending).rejects.toThrow();
  await expect(channel.read(1, 0, pin, new AbortController().signal)).rejects.toThrow();
  expect(host.exchange).toHaveBeenCalledTimes(1);
});

it('refuses unlisted, cancelled and oversized file reads', async () => {
  const { host, channel } = fixture(async () => new Response('123', { headers: { 'Content-Type': 'text/plain' } }));
  const abort = new AbortController();
  await expect(channel.read(1, 1, pin, abort.signal)).rejects.toThrow();
  await expect(channel.read(2, 0, pin, abort.signal)).rejects.toThrow();
  expect(host.exchange).not.toHaveBeenCalled();
  await expect(channel.read(1, 0, pin, abort.signal)).rejects.toThrow();
  abort.abort();
  await expect(channel.read(1, 0, pin, abort.signal)).rejects.toThrow();
  expect(host.exchange).toHaveBeenCalledTimes(1);
});
