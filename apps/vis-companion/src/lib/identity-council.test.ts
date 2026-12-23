import { expect, it, vi } from 'vitest';
import { councilAccess, councilLinks } from './identity-council';
import { sharedAttachment } from './shared-attachment';

const link = { session: 'bob-session', human: 'ab' };
const attach = vi.fn(async () => 'added' as const);
const access = (reply: unknown) => {
  const call = vi.fn(async (_operation: string, _body: object) => reply);
  return { call, council: councilAccess(call, link, 'Bob', attach) };
};

it('lists the links and refuses a malformed list', async () => {
  await expect(councilLinks(async () => ({ links: [link] }))).resolves.toEqual([link]);
  for (const reply of [null, {}, { links: [{ session: 'x' }] }]) {
    await expect(councilLinks(async () => reply)).rejects.toThrow();
  }
});

it('sends every request for its own member session only', async () => {
  const { call, council } = access({ ticket: 't', sessions: [{ id: 's1', title: null }], linked: ['s1'] });
  await expect(council.check()).resolves.toEqual({
    ticket: 't', sessions: [{ id: 's1', name: 'Untitled session' }], space: 'Council', from: 'Bob',
  });
  await expect(council.visit('any', 's1')).resolves.toBe(true);
  await expect(council.visit('any', 's2')).resolves.toBe(false);
  expect(call.mock.calls.map(([operation]) => operation)).toEqual(['council/check', 'council/manage', 'council/manage']);
  for (const [, body] of call.mock.calls) expect(body).toEqual({ session: 'bob-session' });
});

it('accepts only the state that matches the decision', async () => {
  const joined = access({ state: 'joined' });
  await expect(joined.council.decide('t', ['s1'])).resolves.toBe('bob-session');
  expect(joined.call).toHaveBeenCalledWith('council/decide', { session: 'bob-session', ticket: 't', sessions: ['s1'] });
  await expect(joined.council.decide('t', null)).rejects.toThrow();
  await expect(access({ state: 'declined' }).council.decide('t', null)).resolves.toBeNull();
});

it('opens the exact text with its author and version', async () => {
  const text = 'Aktywacje kont: 42 (zażółć)';
  const { council } = access({
    author: { human: 'ab', name: null }, sessions: ['s1'], delivery: 'd', open: 'o',
    file: { name: 'note.md', media_type: 'text/markdown', version: 3, text },
  });
  const opened = await council.open();
  expect(opened).toMatchObject({ author: 'Bob', sessions: ['s1'], delivery: 'd', openId: 'o', attachment: { version: 3 } });
  const bytes = Uint8Array.from(atob(opened.attachment.base64), char => char.charCodeAt(0));
  expect(new TextDecoder().decode(bytes)).toBe(text);
  expect(sharedAttachment(opened.attachment)).not.toBeNull();
});
