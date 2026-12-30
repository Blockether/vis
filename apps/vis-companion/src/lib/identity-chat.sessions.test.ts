// @vitest-environment jsdom
// @vitest-environment-options {"url":"https://gateway.invalid/"}

import { act, cleanup, fireEvent, render, screen, waitFor } from '@testing-library/react';
import userEvent from '@testing-library/user-event';
import { createElement, type ComponentProps } from 'react';
import { afterEach, beforeEach, expect, it, vi } from 'vitest';
import { mockGateway, reply } from '../test-gateway';
import { PIN } from './identity-transport';
import type { SessionShare, SharedSession, SpaceWrite } from './identity-chat';

let chat: typeof import('./identity-chat');
const signal = new AbortController().signal;
const room = { space: `space:${'a'.repeat(32)}`, audience: 'b'.repeat(64) };
const owner = 'c'.repeat(64);
const human = 'd'.repeat(64);
const credential = `Vis-Identity ${'ab'.repeat(32)}.${'ef'.repeat(64)}`;
const session = { session: 'opaque-session', revision: 'opaque-revision' };
const permission = { human, state: 'granted' } as const;
const row: SharedSession = {
  ...session, title: 'Review', owner, mine: false, send: true, attached: true, permissions: [permission],
};
const change: SessionShare = { ...room, ...session, action: 'invite', human };
const personWrite: SpaceWrite = { ...room, request: '00000000-0000-0000-0000-000000000001', text: 'Hello', mentions: [owner] };
const sharedWrite: SpaceWrite = { ...personWrite, ...session, text: '@Review hello' };
const file = { name: 'result.txt', size: 2, media_type: 'text/plain' };
const message = { id: 1, sender: 'Review', mine: false, sent_at: 3000 };
const page = (messages: object[]) => ({
  messages, more: false, audience: room.audience, people: [{ id: human, name: 'Reader', mine: true }],
});

beforeEach(async () => {
  vi.resetModules();
  chat = await import('./identity-chat');
  localStorage.setItem(PIN, 'cd'.repeat(32));
  // Another tab supplies a current login. Exercise the real transport without enrollment keys.
  vi.stubGlobal('BroadcastChannel', class {
    onmessage?: (event: { data: unknown }) => void;
    postMessage(data: object) {
      if ('dead' in data) queueMicrotask(() => this.onmessage?.({ data: { bearer: credential, since: Date.now(), generation: 0 } }));
    }
  });
});
afterEach(() => { cleanup(); vi.useRealTimers(); vi.unstubAllGlobals(); localStorage.clear(); });

function gateway() {
  return mockGateway({ identitySigner: new Response(new Uint8Array([0, 97, 115, 109, 1, 0, 0, 0])) });
}

it('keeps owner and recipient session rows scoped to their opaque session and revision', async () => {
  const server = gateway();
  const own = { ...row, session: 'another-token', mine: true, attached: false, send: false, permissions: [] };
  server.answer({ identityChat: { sessions: [row, own] } });
  await expect(chat.spaceSessions(room.space, room.audience, signal)).resolves.toEqual([row, own]);
  const [call] = server.to('identityChat');
  expect(call).toMatchObject({ params: { action: 'sessions' }, body: room, origin: location.origin });
  expect(call?.headers.get('authorization')).toBe(credential);
});

it('rejects malformed or ambiguous session lists instead of returning partial permission state', async () => {
  const server = gateway();
  for (const sessions of [null, [row, row], [{ ...row, revision: '' }], [{ ...row, session: null }],
    [{ ...row, title: 7 }], [{ ...row, send: 'true' }], [{ ...row, owner: 'abcd' }],
    [{ ...row, permissions: [] }], [{ ...row, permissions: [{ ...permission, state: 'pending' }] }],
    [{ ...row, permissions: [permission, { human: 'e'.repeat(64), state: 'invited' }] }],
    [{ ...row, mine: true, permissions: [permission, permission] }], [{ ...row, private_session_id: 'private' }],
  ]) {
    server.answer({ identityChat: { sessions } });
    await expect(chat.spaceSessions(room.space, room.audience, signal)).rejects.toThrow();
  }
});

it('changes session sharing separately from people sharing and requires a true acknowledgment', async () => {
  const server = gateway();
  server.answer({ identityChat: { ok: true } });
  await expect(chat.changeSessionSharing(change, signal)).resolves.toBeUndefined();
  const person = { id: human, name: 'Reader', shared: false, admission: 'bead' };
  await expect(chat.changeSpaceAccess('local', person, signal)).resolves.toBeUndefined();
  expect(server.to('identityChat').map(({ params, body }) => [params.action, body])).toEqual([
    ['session-share', change], ['share', { local: 'local', person: human, admission: 'bead' }],
  ]);
  for (const bad of [{ ...change, human: undefined }, { ...change, human: 'ff' }, { ...change, action: 'accept' } as const]) {
    await expect(chat.changeSessionSharing(bad, signal)).rejects.toThrow();
  }
  expect(server.to('identityChat')).toHaveLength(2);
  server.answer({ identityChat: { ok: 'true' } });
  await expect(chat.changeSessionSharing(change, signal)).rejects.toThrow();
});

it('validates rights independently and treats a missing right only as Send', async () => {
  const server = gateway();
  const read = { human, state: 'granted', right: 'read' } as const;
  const direct = { human, state: 'invited', right: 'direct' } as const;
  const multiple = { ...row, send: false, permissions: [read, direct] };
  server.answer({ identityChat: { sessions: [multiple] } });
  await expect(chat.spaceSessions(room.space, room.audience, signal)).resolves.toEqual([multiple]);
  for (const invalid of [{ ...multiple, send: true },
    { ...multiple, permissions: [permission, { ...permission, right: 'send' }] },
    { ...multiple, permissions: [{ ...read, right: 'unknown' }] },
  ]) {
    server.answer({ identityChat: { sessions: [invalid] } });
    await expect(chat.spaceSessions(room.space, room.audience, signal)).rejects.toThrow();
  }
  server.answer({ identityChat: { ok: true } });
  const accept = { ...room, ...session, action: 'accept', right: 'direct' } as const;
  await chat.changeSessionSharing(accept, signal);
  expect(server.to('identityChat').at(-1)?.body).toEqual(accept);
  await expect(chat.changeSessionSharing({ ...accept, action: 'attach' }, signal)).rejects.toThrow();
});

it('takes only a private receipt and a narrow history projection', async () => {
  const server = gateway();
  const scope = { ...room, ...session };
  const direct = { ...scope, request: personWrite.request, text: 'Private' };
  const started = { id: 'opaque-turn', status: 'queued' };
  const turn = { ...started, status: 'streaming', question: 'Private' };
  server.answer({ identityChat: ({ params }) => params.action === 'session-turn' ? started : { turns: [turn] } });
  await expect(chat.sendPrivateSessionTurn(direct, signal)).resolves.toEqual(started);
  await expect(chat.privateSessionHistory(scope, signal)).resolves.toEqual({ turns: [turn] });
  expect(server.to('identityChat').map(({ params, body }) => [params.action, body])).toEqual([
    ['session-turn', direct], ['session-history', scope],
  ]);
  await expect(chat.sendPrivateSessionTurn({ ...direct, request: 'invalid' }, signal)).rejects.toThrow();
  for (const turns of [[turn, turn], [{ ...turn, status: 'unknown' }], [{ ...turn, tools: [] }]]) {
    server.answer({ identityChat: { turns } });
    await expect(chat.privateSessionHistory(scope, signal)).rejects.toThrow();
  }
  server.answer({ identityChat: reply(403) });
  await expect(chat.sendPrivateSessionTurn(direct, signal)).rejects.toBeInstanceOf(chat.SpaceChatRefused);
  expect(server.to('identityChat').filter(({ params }) => params.action === 'session-turn')).toHaveLength(2);
});

it('reads only the accepted Direct receipt using the original submission body', async () => {
  const server = gateway();
  const body = { ...room, ...session, request: personWrite.request, text: 'Original private message' };
  const started = { id: 'opaque-turn', status: 'queued' };
  const completed = { ...started, status: 'completed' };
  server.answer({ identityChat: ({ params }) => params.action === 'session-turn' ? started : completed });
  const accepted = await chat.sendPrivateSessionTurn(body, signal);
  await expect(chat.privateSessionStatus(body, accepted.id, signal)).resolves.toEqual(completed);
  expect(server.to('identityChat').map(({ params, body: payload, init }) => [params.action, payload, init.cache])).toEqual([
    ['session-turn', body, 'no-store'], ['session-status', body, 'no-store'],
  ]);
  for (const invalid of [{ ...completed, id: 'different-turn' }, { ...completed, answer: 'Not a receipt' },
    { ...completed, status: 'invalid' }]) {
    server.answer({ identityChat: invalid });
    await expect(chat.privateSessionStatus(body, accepted.id, signal)).rejects.toThrow();
  }
});

it.each([401, 403, 408, 503])('does not replay a private status read after HTTP %s', async status => {
  const server = gateway();
  const body = { ...room, ...session, request: personWrite.request, text: 'Private' };
  const onRefusal = vi.fn();
  server.answer({ identityChat: reply(status) });
  await expect(chat.privateSessionStatus(body, 'opaque-turn', signal, onRefusal)).rejects.toBeInstanceOf(
    status === 401 || status === 403 ? chat.SpaceChatRefused : chat.SpaceChatUnavailable,
  );
  expect(onRefusal).toHaveBeenCalledTimes(status === 401 || status === 403 ? 1 : 0);
  expect(server.to('identityChat').map(({ params, body: payload }) => [params.action, payload])).toEqual([
    ['session-status', body],
  ]);
  expect(server.to('identitySession')).toHaveLength(0);
});

async function openPrivateSession(rights: { read: boolean; direct: boolean; interrupt: boolean }) {
  const { PrivateSpaceSession } = await import('@/scenes/PrivateSpaceSession/PrivateSpaceSession');
  const props = { ...room, ...session, ...rights, title: 'Review', onRefusal: vi.fn() };
  const view = (override?: Partial<ComponentProps<typeof PrivateSpaceSession>>) =>
    createElement(PrivateSpaceSession, { ...props, ...override });
  const { identityLogin } = await import('./identity-transport');
  await expect(identityLogin()).resolves.toBe(credential);
  vi.useFakeTimers();
  return { ...render(view()), view, onRefusal: props.onRefusal };
}

async function advance(ms = 0) {
  await act(async () => { await vi.advanceTimersByTimeAsync(ms); });
}

it.each([2_049, 4_096, 4_097])('handles a private paste of %i Unicode code points', async count => {
  const server = gateway();
  server.answer({ identityChat: { id: 'opaque-turn', status: 'completed' } });
  await openPrivateSession({ read: false, direct: true, interrupt: false });
  vi.useRealTimers();
  const user = userEvent.setup();
  const draft = screen.getByRole<HTMLTextAreaElement>('textbox', { name: 'Private message' });
  const text = '😀'.repeat(count);
  draft.focus();
  await user.paste(text);
  expect([...draft.value]).toHaveLength(count);
  const send = screen.getByRole('button', { name: 'Send privately' });
  if (count > 4_096) {
    expect(send).toBeDisabled();
    expect(draft).toHaveAccessibleDescription('Private messages can contain at most 4,096 characters.');
    await act(async () => { fireEvent.submit(send.closest('form')!); });
    expect(server.to('identityChat')).toHaveLength(0);
  } else {
    fireEvent.click(send);
    await waitFor(() => expect(draft).toHaveValue(''));
    const calls = server.to('identityChat');
    expect(calls.map(call => call.params.action)).toEqual(['session-turn']);
    expect(calls[0]?.body).toMatchObject({ text });
  }
});

it('polls an accepted Direct turn to completion without Read or resubmission', async () => {
  const server = gateway();
  let status = 'queued';
  server.answer({ identityChat: () => ({ id: 'opaque-turn', status }) });
  await openPrivateSession({ read: false, direct: true, interrupt: true });
  const draft = screen.getByRole('textbox', { name: 'Private message' });
  fireEvent.change(draft, { target: { value: 'Private request' } });
  fireEvent.click(screen.getByRole('button', { name: 'Send privately' }));
  await advance();
  expect(draft).toHaveValue('');
  expect(screen.getByText('Private turn: Queued')).toBeVisible();
  status = 'streaming';
  await advance(2_000);
  expect(screen.getByText('Private turn: Running')).toBeVisible();
  expect(screen.getByRole('button', { name: 'Interrupt turn' })).toBeEnabled();
  status = 'completed';
  await advance(2_000);
  expect(screen.getByText('Private turn: Completed')).toBeVisible();
  expect(screen.queryByRole('button', { name: 'Interrupt turn' })).toBeNull();
  await advance(6_000);
  const calls = server.to('identityChat');
  expect(calls.map(call => call.params.action)).toEqual(['session-turn', 'session-status', 'session-status']);
  const accepted = calls[0]?.body;
  expect(accepted).toMatchObject({ ...room, ...session, text: 'Private request' });
  expect(calls.slice(1).map(call => call.body)).toEqual([accepted, accepted]);
});

it.each(['Read', 'Direct'] as const)('suspends %s polling while the tab is hidden and checks immediately on return', async mode => {
  const server = gateway();
  const read = mode === 'Read';
  const check = read ? 'session-history' : 'session-status';
  const turn = { id: 'opaque-turn', status: 'streaming', question: 'Private request' };
  let finished = false;
  server.answer({ identityChat: ({ params }) => {
    if (params.action === 'session-turn') return { id: turn.id, status: 'streaming' };
    if (read) return { turns: [{ ...turn, status: finished ? 'completed' : turn.status }] };
    return { id: turn.id, status: finished ? 'completed' : turn.status };
  } });
  const visibility = vi.spyOn(document, 'hidden', 'get').mockReturnValue(false);
  try {
    await openPrivateSession({ read, direct: !read, interrupt: false });
    if (!read) {
      fireEvent.change(screen.getByRole('textbox', { name: 'Private message' }), { target: { value: 'Private request' } });
      fireEvent.click(screen.getByRole('button', { name: 'Send privately' }));
      await advance();
      await advance(2_000);
    } else await advance();
    const checks = () => server.to('identityChat').filter(call => call.params.action === check);
    expect(checks()).toHaveLength(1);
    visibility.mockReturnValue(true);
    fireEvent(document, new Event('visibilitychange'));
    await advance(6_000);
    expect(checks()).toHaveLength(1);
    finished = true;
    visibility.mockReturnValue(false);
    fireEvent(document, new Event('visibilitychange'));
    await advance();
    expect(checks()).toHaveLength(2);
    expect(screen.getByText(read ? 'Completed' : 'Private turn: Completed')).toBeVisible();
    await advance(2_000);
    expect(checks()).toHaveLength(read ? 3 : 2);
    expect(server.to('identityChat').map(call => call.params.action)).toEqual(
      read ? [check, check, check] : ['session-turn', check, check],
    );
  } finally {
    visibility.mockRestore();
  }
});

it('releases the restarted Read polling timer on unmount', async () => {
  const server = gateway();
  server.answer({ identityChat: { turns: [] } });
  const visibility = vi.spyOn(document, 'hidden', 'get').mockReturnValue(false);
  try {
    const { unmount } = await openPrivateSession({ read: true, direct: false, interrupt: false });
    await advance();
    const activeTimers = vi.getTimerCount();
    visibility.mockReturnValue(true);
    fireEvent(document, new Event('visibilitychange'));
    await advance();
    const inactiveTimers = vi.getTimerCount();
    expect(activeTimers).toBe(inactiveTimers + 1);
    visibility.mockReturnValue(false);
    fireEvent(document, new Event('visibilitychange'));
    await advance();
    expect(vi.getTimerCount()).toBe(activeTimers);
    unmount();
    expect(vi.getTimerCount()).toBe(inactiveTimers);
    visibility.mockReturnValue(true);
    fireEvent(document, new Event('visibilitychange'));
    visibility.mockReturnValue(false);
    fireEvent(document, new Event('visibilitychange'));
    await advance(6_000);
    expect(vi.getTimerCount()).toBe(inactiveTimers);
    expect(server.to('identityChat')).toHaveLength(2);
  } finally {
    visibility.mockRestore();
  }
});

it('restarts Read polling without waiting for an in-flight check from before the tab was hidden', async () => {
  const server = gateway();
  server.answer({ identityChat: () => stalledReply('headers') });
  const visibility = vi.spyOn(document, 'hidden', 'get').mockReturnValue(false);
  try {
    await openPrivateSession({ read: true, direct: false, interrupt: false });
    await advance();
    const [oldCheck] = server.to('identityChat');
    expect(oldCheck?.params.action).toBe('session-history');
    visibility.mockReturnValue(true);
    fireEvent(document, new Event('visibilitychange'));
    await advance();
    expect(oldCheck?.init.signal?.aborted).toBe(true);
    expect(server.to('identityChat')).toHaveLength(1);
    server.answer({ identityChat: { turns: [] } });
    visibility.mockReturnValue(false);
    fireEvent(document, new Event('visibilitychange'));
    await advance();
    expect(server.to('identityChat')).toHaveLength(2);
    expect(screen.getByText('No turns are visible with Read access.')).toBeVisible();
  } finally {
    visibility.mockRestore();
  }
});

it('forgets a Direct submission and stops polling when its status read is refused', async () => {
  const server = gateway();
  server.answer({ identityChat: ({ params }) => params.action === 'session-turn'
    ? { id: 'opaque-turn', status: 'queued' } : reply(403) });
  const { onRefusal } = await openPrivateSession({ read: false, direct: true, interrupt: false });
  const draft = screen.getByRole('textbox', { name: 'Private message' });
  fireEvent.change(draft, { target: { value: 'Private request' } });
  fireEvent.click(screen.getByRole('button', { name: 'Send privately' }));
  await advance();
  await advance(6_000);
  expect(onRefusal).toHaveBeenCalledOnce();
  expect(screen.queryByRole('textbox', { name: 'Private message' })).toBeNull();
  expect(server.to('identityChat').map(call => call.params.action)).toEqual(['session-turn', 'session-status']);
});

it.each(['headers', 'body'] as const)('offers an explicit retry when a Direct send stalls at %s', async stalled => {
  const server = gateway();
  server.answer({ identityChat: () => stalledReply(stalled) });
  await openPrivateSession({ read: false, direct: true, interrupt: false });
  const draft = screen.getByRole('textbox', { name: 'Private message' });
  fireEvent.change(draft, { target: { value: 'Private request' } });
  fireEvent.click(screen.getByRole('button', { name: 'Send privately' }));
  await advance(29_999);
  expect(screen.getByRole('button', { name: 'Sending…' })).toBeDisabled();
  expect(server.to('identityChat')).toHaveLength(1);
  await advance(1);
  const retry = screen.getByRole('button', { name: 'Retry private message' });
  expect(retry).toBeEnabled();
  expect(server.to('identityChat')).toHaveLength(1);
  const first = server.to('identityChat')[0];
  expect(first?.init.signal?.aborted).toBe(true);
  server.answer({ identityChat: { id: 'opaque-turn', status: 'completed' } });
  fireEvent.click(retry);
  await advance();
  expect(server.to('identityChat').map(call => [call.params.action, call.body])).toEqual([
    ['session-turn', first?.body], ['session-turn', first?.body],
  ]);
  expect(draft).toHaveValue('');
});

/** Leave either the headers or the body pending without handling client abort. */
function stalledReply(at: 'headers' | 'body'): Response | Promise<Response> {
  if (at === 'headers') return new Promise<Response>(() => {});
  return Object.assign(reply(200), { text: () => new Promise<string>(() => {}) });
}

it.each(['headers', 'body'] as const)('offers status retry when the first Direct poll stalls at %s', async stalled => {
  const server = gateway();
  server.answer({ identityChat: ({ params }) => params.action === 'session-turn'
    ? { id: 'opaque-turn', status: 'queued' } : stalledReply(stalled) });
  const { onRefusal } = await openPrivateSession({ read: false, direct: true, interrupt: false });
  const draft = screen.getByRole('textbox', { name: 'Private message' });
  fireEvent.change(draft, { target: { value: 'Private request' } });
  fireEvent.click(screen.getByRole('button', { name: 'Send privately' }));
  await advance();
  await advance(31_999);
  expect(screen.getByText('Private turn: Queued')).toBeVisible();
  expect(server.to('identityChat')).toHaveLength(2);
  await advance(1);
  const retry = screen.getByRole('button', { name: 'Retry status check' });
  fireEvent.change(draft, { target: { value: 'Next private request' } });
  expect(screen.getByRole('button', { name: 'Send privately' })).toBeDisabled();
  const beforeRetry = server.to('identityChat');
  const firstStatus = beforeRetry[1];
  expect(firstStatus?.init.signal?.aborted).toBe(true);
  server.answer({ identityChat: { id: 'opaque-turn', status: 'completed' } });
  fireEvent.click(retry);
  await advance();
  expect(onRefusal).not.toHaveBeenCalled();
  expect(screen.getByText('Private turn: Completed')).toBeVisible();
  expect(screen.getByRole('button', { name: 'Send privately' })).toBeEnabled();
  // The regular poll can coincide with the deadline, but neither kind of refresh resends the turn.
  const [send, ...checks] = server.to('identityChat');
  expect(send?.params.action).toBe('session-turn');
  expect(checks).toHaveLength(beforeRetry.length);
  expect(checks.map(call => [call.params.action, call.body])).toEqual(
    checks.map(() => ['session-status', send?.body]),
  );
});

it.each(['automatically', 'manually'])('recovers Direct status after a 503 %s without resubmitting', async retry => {
  const server = gateway();
  let online = false;
  server.answer({ identityChat: ({ params }) => params.action === 'session-turn'
    ? { id: 'opaque-turn', status: 'queued' }
    : online ? { id: 'opaque-turn', status: 'completed' } : reply(503) });
  const { onRefusal } = await openPrivateSession({ read: false, direct: true, interrupt: false });
  const draft = screen.getByRole('textbox', { name: 'Private message' });
  fireEvent.change(draft, { target: { value: 'Private request' } });
  fireEvent.click(screen.getByRole('button', { name: 'Send privately' }));
  await advance();
  await advance(2_000);
  expect(screen.queryByText('Private turn: Queued')).toBeNull();
  expect(screen.getByRole('alert')).toHaveTextContent('Could not refresh private turn status.');
  fireEvent.change(draft, { target: { value: 'Next private request' } });
  expect(screen.getByRole('button', { name: 'Send privately' })).toBeDisabled();
  online = true;
  if (retry === 'manually') {
    fireEvent.click(screen.getByRole('button', { name: 'Retry status check' }));
    await advance();
  } else await advance(2_000);
  expect(onRefusal).not.toHaveBeenCalled();
  expect(screen.getByText('Private turn: Completed')).toBeVisible();
  expect(screen.queryByRole('alert')).toBeNull();
  expect(screen.getByRole('button', { name: 'Send privately' })).toBeEnabled();
  await advance(6_000);
  const calls = server.to('identityChat');
  expect(calls.map(call => call.params.action)).toEqual(['session-turn', 'session-status', 'session-status']);
  expect(calls.slice(1).map(call => call.body)).toEqual([calls[0]?.body, calls[0]?.body]);
});

it('does not offer Interrupt for a running owner turn with no interruptible flag', async () => {
  const server = gateway();
  const turn = { id: 'owner-turn', status: 'streaming', question: 'Owner question' };
  server.answer({ identityChat: { turns: [turn] } });
  await openPrivateSession({ read: true, direct: false, interrupt: true });
  await advance();
  expect(screen.getByText('Owner question')).toBeVisible();
  expect(screen.queryByRole('button', { name: 'Interrupt turn' })).toBeNull();
});

it('reports a refused Interrupt without closing the Direct panel when a turn just completed', async () => {
  const server = gateway();
  server.answer({ identityChat: ({ params }) => {
    if (params.action === 'session-interrupt') return reply(403);
    return { id: 'opaque-turn', status: params.action === 'session-turn' ? 'streaming' : 'completed' };
  } });
  const { onRefusal } = await openPrivateSession({ read: false, direct: true, interrupt: true });
  fireEvent.change(screen.getByRole('textbox', { name: 'Private message' }), { target: { value: 'Private request' } });
  fireEvent.click(screen.getByRole('button', { name: 'Send privately' }));
  await advance();
  fireEvent.click(screen.getByRole('button', { name: 'Interrupt turn' }));
  await advance();
  expect(onRefusal).not.toHaveBeenCalled();
  expect(screen.getByRole('alert')).toHaveTextContent('Could not confirm the interruption.');
  expect(screen.getByText('Private turn: Completed')).toBeVisible();
  expect(screen.queryByRole('button', { name: 'Interrupt turn' })).toBeNull();
  expect(server.to('identityChat').map(call => call.params.action)).toEqual(['session-turn', 'session-interrupt', 'session-status']);
});

it('refreshes Read history after an interrupt race and keeps the denial visible', async () => {
  const server = gateway();
  const streaming = { id: 'shared-turn', status: 'streaming', question: 'Shared question', interruptible: true };
  let finished = false;
  server.answer({ identityChat: ({ params }) => {
    if (params.action === 'session-interrupt') {
      finished = true;
      return reply(403);
    }
    return { turns: [finished ? { ...streaming, status: 'completed', interruptible: false } : streaming] };
  } });
  const { onRefusal } = await openPrivateSession({ read: true, direct: false, interrupt: true });
  await advance();
  fireEvent.click(screen.getByRole('button', { name: 'Interrupt turn' }));
  await advance();
  expect(onRefusal).not.toHaveBeenCalled();
  expect(screen.getByRole('list', { name: 'Private history' })).toHaveTextContent('Shared question');
  expect(screen.getByText('Completed')).toBeVisible();
  expect(screen.getByRole('alert')).toHaveTextContent('Could not confirm the interruption.');
  expect(screen.queryByRole('button', { name: 'Interrupt turn' })).toBeNull();
  expect(server.to('identityChat').map(call => [call.params.action, call.body])).toEqual([
    ['session-history', { ...room, ...session }],
    ['session-interrupt', { ...room, ...session, turn: streaming.id }],
    ['session-history', { ...room, ...session }],
  ]);
});

it('hides stale Read history after a refresh error and restores it on a fresh read', async () => {
  const server = gateway();
  const turn = { id: 'shared-turn', status: 'streaming', question: 'Shared question', interruptible: true };
  server.answer({ identityChat: { turns: [turn] } });
  await openPrivateSession({ read: true, direct: false, interrupt: true });
  await advance();
  expect(screen.getByRole('button', { name: 'Interrupt turn' })).toBeEnabled();
  server.answer({ identityChat: reply(503) });
  await advance(2_000);
  expect(screen.getByRole('alert')).toHaveTextContent('Could not refresh private history.');
  expect(screen.queryByRole('list', { name: 'Private history' })).toBeNull();
  expect(screen.queryByRole('button', { name: 'Interrupt turn' })).toBeNull();
  server.answer({ identityChat: { turns: [turn] } });
  fireEvent.click(screen.getByRole('button', { name: 'Refresh private history' }));
  await advance();
  expect(screen.getByRole('button', { name: 'Interrupt turn' })).toBeEnabled();
  expect(screen.queryByRole('alert')).toBeNull();
});

it('keeps visible Read history during live refresh and ignores a response for an old revision', async () => {
  const server = gateway();
  const first = { id: 'turn-one', status: 'streaming', question: 'Private question', answer: 'First part' };
  let release: (response: object) => void = () => {};
  const delayed = new Promise<object>(resolve => { release = resolve; });
  server.answer({ identityChat: { turns: [first] } });
  const { rerender, view } = await openPrivateSession({ read: true, direct: false, interrupt: true });
  await advance();
  expect(screen.getByText('First part')).toBeVisible();
  server.answer({ identityChat: { turns: [{ ...first, answer: 'More text' }] } });
  await advance(2_000);
  expect(screen.getByText('More text')).toBeVisible();
  server.answer({ identityChat: () => delayed });
  await advance(2_000);
  const call = server.to('identityChat').at(-1);
  expect(screen.getByText('More text')).toBeVisible();
  server.answer({ identityChat: { turns: [{ ...first, id: 'turn-two', status: 'completed', answer: 'Current answer' }] } });
  rerender(view({ revision: 'new-revision' }));
  await advance();
  expect(call?.init.signal?.aborted).toBe(true);
  expect(screen.getByText('Current answer')).toBeVisible();
  await act(async () => { release({ turns: [{ ...first, answer: 'Stale answer' }] }); });
  expect(screen.queryByText('Stale answer')).toBeNull();
  expect(screen.getByText('Current answer')).toBeVisible();
  expect(screen.queryByRole('button', { name: 'Interrupt turn' })).toBeNull();
});

it('interrupts only the exact opaque turn with a narrow acknowledgement and no login replay', async () => {
  const server = gateway();
  const body = { ...room, ...session, turn: 'known-running-turn' };
  server.answer({ identityChat: { ok: true } });
  await expect(chat.interruptPrivateSessionTurn(body, signal)).resolves.toBeUndefined();
  await expect(chat.interruptPrivateSessionTurn({ ...body, turn: '' }, signal)).rejects.toThrow();
  server.answer({ identityChat: { ok: true, turn: body.turn } });
  await expect(chat.interruptPrivateSessionTurn(body, signal)).rejects.toThrow();
  server.answer({ identityChat: reply(403) });
  const onRefusal = vi.fn();
  await expect(chat.interruptPrivateSessionTurn(body, signal, onRefusal)).rejects.toBeInstanceOf(chat.SpaceChatRefused);
  expect(onRefusal).toHaveBeenCalledOnce();
  expect(server.to('identityChat').map(call => [call.params.action, call.body])).toEqual(
    Array.from({ length: 3 }, () => ['session-interrupt', body]),
  );
  expect(server.to('identitySession')).toHaveLength(0);
});

it('adds a structured mention only as a complete token and revision pair, leaving people mentions intact', async () => {
  const server = gateway();
  server.answer({ identityChat: { id: 5 } });
  await expect(chat.writeSpaceMessage(personWrite, signal)).resolves.toBe(5);
  await expect(chat.writeSpaceMessage(sharedWrite, signal)).resolves.toBe(5);
  for (const bad of [{ ...sharedWrite, revision: undefined }, { ...sharedWrite, session: undefined }, { ...sharedWrite, session: '' }]) {
    await expect(chat.writeSpaceMessage(bad, signal)).rejects.toThrow();
  }
  expect(server.to('identityChat').map(({ params, body }) => [params.action, body])).toEqual([
    ['write', personWrite], ['write', sharedWrite],
  ]);
});

it.each([401, 403, 408, 503])('does not replay a shared send or change after HTTP %s', async status => {
  const server = gateway();
  server.answer({ identityChat: reply(status) });
  const onRefusal = vi.fn();
  await expect(chat.writeSpaceMessage(sharedWrite, signal, onRefusal)).rejects.toThrow();
  await expect(chat.changeSessionSharing(change, signal, onRefusal)).rejects.toThrow();
  expect(server.to('identityChat').map(({ params, headers, init }) => [params.action, headers.get('authorization'), init.cache])).toEqual([
    ['write', credential, 'no-store'], ['session-share', credential, 'no-store'],
  ]);
  expect(server.to('identitySession')).toHaveLength(0);
  expect(onRefusal).toHaveBeenCalledTimes(status === 401 || status === 403 ? 2 : 0);
});

it('does not send an unsigned shared write or sharing decision', async () => {
  const server = gateway();
  localStorage.removeItem(PIN);
  const onRefusal = vi.fn();
  await expect(chat.writeSpaceMessage(sharedWrite, signal, onRefusal)).rejects.toBeInstanceOf(chat.SpaceChatRefused);
  await expect(chat.changeSessionSharing(change, signal, onRefusal)).rejects.toBeInstanceOf(chat.SpaceChatRefused);
  expect(onRefusal).toHaveBeenCalledTimes(2);
  expect(server.to('identityChat')).toHaveLength(0);
});

it('keeps a human target separate from a session author and reads the sender’s status', async () => {
  const server = gateway();
  const ours = { ...message, sender: 'Reader', text: '@Review hello', mine: true, target: session.session, status: 'queued' };
  const other = { ...message, id: 2, text: '@Review hello', target: session.session };
  const answer = { ...message, id: 3, mine: true, session: session.session, text: 'Ready.' };
  server.answer({ identityChat: page([ours, other, answer]) });
  await expect(chat.spaceHistory(room.space, undefined, signal)).resolves.toEqual({
    ...page([]), messages: [ours, other, answer],
  });
});

it('rejects invalid targets and status outside the sender’s targeted human message', async () => {
  const server = gateway();
  for (const extra of [{ target: null }, { target: '' }, { target: ' ' }, { target: 7 },
    { target: session.session, session: session.session }, { target: session.session, status: null, mine: true },
    { target: session.session, status: 'unknown', mine: true }, { target: session.session, status: 'queued' },
    { mine: true, status: 'queued' }, { mine: true, session: session.session, status: 'queued' },
  ]) {
    server.answer({ identityChat: page([{ ...message, text: '@Review hello', ...extra }]) });
    await expect(chat.spaceHistory(room.space, undefined, signal)).rejects.toThrow();
  }
});

it('keeps a legacy file and indexed files distinct in history and opens index zero explicitly', async () => {
  const server = gateway();
  const first = { ...message, sender: 'Reader', text: 'Hello', mentions: [owner], file };
  const second = { ...message, id: 2, session: session.session, files: [file, { ...file, name: 'other.txt' }] };
  server.answer({ identityChat: ({ params }) => params.action === 'history' ? page([first, second]) : { data: btoa('ok') } });
  await expect(chat.spaceHistory(room.space, undefined, signal)).resolves.toMatchObject({ messages: [first, second] });
  const onRefusal = vi.fn();
  await expect(chat.openSharedFile(room.space, 1, 2, signal, onRefusal)).resolves.toMatchObject({ size: 2 });
  await expect(chat.openSharedFile(room.space, 2, 2, signal, onRefusal, 0)).resolves.toMatchObject({ size: 2 });
  await expect(chat.openSharedFile(room.space, 2, 2, signal, onRefusal, -1)).rejects.toThrow();
  expect(server.to('identityChat').filter(({ params }) => params.action === 'open').map(({ body }) => body)).toEqual([
    { space: room.space, id: 1 }, { space: room.space, id: 2, index: 0 },
  ]);
  for (const extra of [{ session: null }, { session: '' }, { files: null }, { files: [null] }, { files: [{ ...file, size: 1.5 }] }]) {
    server.answer({ identityChat: page([{ ...second, ...extra }]) });
    await expect(chat.spaceHistory(room.space, undefined, signal)).rejects.toThrow();
  }
});
