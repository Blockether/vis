// @vitest-environment jsdom
// @vitest-environment-options {"url":"https://demo.invalid/"}

import { useState } from 'react';
import type { ComposerEditorElement } from '@/components/ComposerEditor/composer-box';
import { act, fireEvent, render, screen, within } from '@testing-library/react';
import { afterEach, beforeEach, expect, it, vi } from 'vitest';
import { PIN, READER, ROLE } from '@/lib/identity-transport';
import { mockGateway, reply, type GatewayCall } from '@/test-gateway';

let GatewayClient: typeof import('@/lib/gateway').GatewayClient;
let listSharedSpaces: typeof import('@/lib/identity-chat').listSharedSpaces;
let SessionAttachments: typeof import('@/scenes/SessionAttachments/SessionAttachments').SessionAttachments;
let OpenSharedSpace: typeof import('@/scenes/SessionAttachments/pending-space-share').OpenSharedSpace;
let SpaceConversation: typeof import('./SharedSpaceChat').SpaceConversation;
let useSharedSpaces: typeof import('@/lib/use-shared-spaces').useSharedSpaces;

// Exercise the production list hook and transcript together. App.sharedSpaces covers navigation.
function RoomList() {
  const [id, select] = useState<string>();
  const { spaces, checking, generation } = useSharedSpaces(true, Boolean(id));
  const room = Array.isArray(spaces) && spaces.find(item => item.id === id);
  if (room) return <SpaceConversation key={room.id} space={room} checking={checking} generation={generation} />;
  return Array.isArray(spaces) && spaces.length ? spaces.map(item =>
    <button key={item.id} onClick={() => select(item.id)}>{item.name}</button>) : <p>No Shared Spaces.</p>;
}
let offered: string;

const session = 'bob-private-session';
const file = { name: 'memo.txt', size: 8, media_type: 'text/plain' };
const scope = { id: 'team', name: 'Team room', publish: true };
const reader = { id: 'office', name: 'Read only', publish: false };
const sender = { id: 2, sender: 'Bob', mine: true, sent_at: 3000 };
const older = { id: 1, sender: 'Alice', mine: false, sent_at: 2000 };
const deleted = { ...sender, file: undefined };
const credential = `Vis-Identity ${'ab'.repeat(32)}.${'ef'.repeat(64)}`;
const button = (name: string) => screen.getByRole('button', { name });
const click = (name: string) => fireEvent.click(button(name));
function openSessions() {
  click('Right sidebar');
  fireEvent.click(screen.getByRole('tab', { name: 'Sessions' }));
}

beforeEach(async () => {
  // A new tab has no cached login or channel from the previous test.
  vi.resetModules();
  [{ GatewayClient }, { listSharedSpaces }, { SessionAttachments }, { SpaceConversation }, { OpenSharedSpace }, { useSharedSpaces }] = await Promise.all([
    import('@/lib/gateway'), import('@/lib/identity-chat'), import('@/scenes/SessionAttachments/SessionAttachments'), import('./SharedSpaceChat'), import('@/scenes/SessionAttachments/pending-space-share'), import('@/lib/use-shared-spaces'),
  ]);
  offered = credential;
  // The other signed-in browser tab hands over its current login. No keys or own modules are mocked.
  vi.stubGlobal('BroadcastChannel', class {
    onmessage?: (event: { data: unknown }) => void;
    postMessage(data: object) {
      if ('dead' in data) queueMicrotask(() => this.onmessage?.({
        data: { bearer: offered, since: Date.now(), generation: offered === credential ? 0 : 1 },
      }));
    }
  });
  localStorage.setItem(PIN, 'cd'.repeat(32));
  localStorage.setItem(ROLE, 'member');
});
afterEach(() => { vi.unstubAllEnvs(); vi.unstubAllGlobals(); vi.restoreAllMocks(); localStorage.clear(); });

function gateway(chat: (call: GatewayCall) => unknown, sharing = false) {
  return mockGateway({
    identitySigner: new Response(new Uint8Array([0, 97, 115, 109, 1, 0, 0, 0])),
    identityChat: call => {
      expect(call.origin).toBe(location.origin);
      expect(call.headers.get('authorization')).toBe(credential);
      expect(call.headers.get('content-type')).toBe('application/json');
      expect(call.init).toMatchObject({ credentials: 'omit', redirect: 'error', mode: 'same-origin', cache: 'no-store' });
      if (!sharing && call.params.action === 'sessions') return { sessions: [] };
      return chat(call);
    },
    transcript: { offset: 0, total: 1, turns: [{ turn_id: 'failed-turn', status: 'failed', attachments: [
      { id: 'stored-file', source: 'user', filename: file.name, size: file.size, media_type: file.media_type },
    ] }] },
  });
}

it('keeps the right sidebar toggle visible but disabled while checking access', () => {
  const load = vi.fn();
  render(<SpaceConversation space={scope} checking shortcuts={{ load, open: vi.fn() }} />);
  expect(screen.getByRole('button', { name: 'Right sidebar' })).toBeDisabled();
  expect(screen.queryByRole('region', { name: 'Private shortcuts' })).toBeNull();
  expect(load).not.toHaveBeenCalled();
});

const sharingPeople = [
  { id: 'a'.repeat(64), name: 'Alice', mine: false },
  { id: 'b'.repeat(64), name: 'Bob', mine: true },
];
const planner = {
  session: 'opaque-planner', title: 'Planner', owner: sharingPeople[0].id,
  mine: false, attached: true, send: true, revision: 'revision-one',
  permissions: [{ human: sharingPeople[1].id, state: 'granted' }],
};

function sharingPage(messages: object[] = []) {
  return { ...chatPage(messages), people: sharingPeople };
}

it('shares an existing session without sending its private shortcut ID', async () => {
  let attached = false;
  let permission: 'invited' | 'granted' | undefined;
  let revision = 'revision-one';
  const server = gateway(({ params, body }) => {
    if (params.action === 'history') return sharingPage();
    if (params.action === 'sessions') {
      expect(body).toEqual({ space: scope.id, audience: 'reviewed' });
      return { sessions: [{ ...planner, title: 'Draft', owner: sharingPeople[1].id, mine: true,
        attached, send: false, revision, permissions: permission ? [{ human: sharingPeople[0].id, state: permission }] : [] }] };
    }
    if (params.action === 'session-share') {
      expect(body).toMatchObject({ space: scope.id, audience: 'reviewed', revision, session: planner.session });
      if (typeof body === 'object' && body !== null && 'action' in body) {
        switch (body.action) {
          case 'attach': attached = true; break;
          case 'invite': expect(body).toMatchObject({ human: sharingPeople[0].id }); permission = 'invited'; break;
          case 'cancel': permission = undefined; break;
          case 'detach': attached = false; break;
          default: throw new Error('Unexpected change');
        }
      }
      revision += '-next';
      return { ok: true };
    }
    throw new Error('Unexpected request');
  }, true);
  const open = vi.fn();
  render(<SpaceConversation space={scope} shortcuts={{ load: async () => [{ id: session, title: 'Draft' }], open }} />);
  await screen.findByRole('textbox', { name: 'Message' });
  openSessions();
  fireEvent.click(await screen.findByRole('button', { name: 'Open Draft' }));
  expect(open).toHaveBeenCalledWith(session);
  for (const action of ['Attach Draft', 'Invite Send for Alice to Draft', 'Cancel Send invite for Alice to Draft', 'Detach Draft']) {
    await vi.waitFor(() => expect(button(action)).toBeEnabled());
    click(action);
  }
  await screen.findByRole('button', { name: 'Attach Draft' });
  expect(server.to('identityChat').filter(call => call.params.action === 'session-share')).toHaveLength(4);
  expect(JSON.stringify(server.to('identityChat').map(call => call.body))).not.toContain(session);
});

it('keeps the selected Read right after an unconfirmed invite and retries with the refreshed revision', async () => {
  const initial = { ...planner, title: 'Draft', owner: sharingPeople[1].id, mine: true, send: false, permissions: [] };
  let attempts = 0;
  let releaseCatalog = (_: object) => {};
  const refreshed = new Promise<object>(resolve => { releaseCatalog = resolve; });
  const server = gateway(({ params }) => {
    if (params.action === 'history') return sharingPage();
    if (params.action === 'sessions') {
      if (attempts === 0) return { sessions: [initial] };
      if (attempts === 1) return refreshed;
      return { sessions: [{ ...initial, revision: 'revision-three',
        permissions: [{ human: sharingPeople[0].id, right: 'read', state: 'invited' }] }] };
    }
    if (params.action === 'session-share') return attempts++ === 0 ? reply(503) : { ok: true };
    throw new Error('Unexpected request');
  }, true);
  render(<SpaceConversation space={scope} />);
  await screen.findByRole('textbox', { name: 'Message' });
  openSessions();
  fireEvent.click(await screen.findByRole('combobox', { name: 'Right for Alice to Draft' }));
  fireEvent.click(await screen.findByRole('option', { name: 'Read' }));
  const invite = 'Invite Read for Alice to Draft';
  click(invite);
  await screen.findByText('Could not confirm the change. Check the current access before trying again.');
  await screen.findByText('Checking session access…');
  expect(screen.queryByRole('button', { name: invite })).toBeNull();
  await act(async () => releaseCatalog({ sessions: [{ ...initial, revision: 'revision-two' }] }));
  expect(attempts).toBe(1);
  click(invite);
  await screen.findByText('Read invited');
  expect(server.to('identityChat').filter(call => call.params.action === 'session-share').map(call => call.body)).toEqual(
    ['revision-one', 'revision-two'].map(revision => ({ space: scope.id, audience: 'reviewed', session: planner.session,
      action: 'invite', human: sharingPeople[0].id, right: 'read', revision })),
  );
});

it('accepts Send explicitly, then sends a structured mention with the ordinary composer', async () => {
  let granted = false;
  let written = false;
  const server = gateway(({ params }) => {
    if (params.action === 'history') return sharingPage(written ? [{ ...older, sender: 'Planner', session: planner.session, text: 'Ready.' }] : []);
    if (params.action === 'sessions') return { sessions: [{ ...planner, send: granted,
      permissions: [{ human: sharingPeople[1].id, state: granted ? 'granted' : 'invited' }] }] };
    if (params.action === 'session-share') { granted = true; return { ok: true }; }
    if (params.action === 'write') { written = true; return { id: older.id }; }
    throw new Error('Unexpected request');
  }, true);
  render(<SpaceConversation space={scope} />);
  const editor = await screen.findByRole('textbox', { name: 'Message' });
  fireEvent.change(editor, { target: { value: '@Alice/Planner ready?' } });
  expect(button('Send message')).toBeDisabled();
  openSessions();
  fireEvent.click(await screen.findByRole('button', { name: 'Accept Send for Planner' }));
  await screen.findByRole('button', { name: 'Leave Send for Planner' });
  expect(server.to('identityChat').find(call => call.params.action === 'session-share')?.body)
    .toEqual({ space: scope.id, audience: 'reviewed', session: planner.session, revision: planner.revision, action: 'accept' });
  click('Right sidebar');
  fireEvent.change(editor, { target: { value: '@Alice/Pl' } });
  fireEvent.click(await screen.findByRole('option', { name: 'Alice/Planner · Session' }));
  expect(editor).toHaveValue('@Alice/Planner ');
  fireEvent.keyDown(editor, { key: 'z', metaKey: true });
  expect(editor).toHaveValue(`@${sharingPeople[0].name}/Pl`);
  expect(button('Send message')).toBeDisabled();
  fireEvent.keyDown(editor, { key: 'z', metaKey: true, shiftKey: true });
  expect(editor).toHaveValue(`@${sharingPeople[0].name}/${planner.title} `);
  fireEvent.change(editor, { target: { value: '@Alice/Planner ready?' } });
  click('Send message');
  expect(await screen.findByText('Ready.')).toBeVisible();
  expect(screen.getByText('Planner')).toBeVisible();
  expect(server.to('identityChat').find(call => call.params.action === 'write')?.body)
    .toMatchObject({ text: '@Alice/Planner ready?', mentions: [], session: planner.session, revision: planner.revision });
});

it('invalidates mention suggestions when leaving Send even if closing Sessions aborts the response', async () => {
  const another = { ...planner, session: 'opaque-notes', title: 'Notes' };
  let committed = false;
  let mutation: AbortSignal | undefined;
  const server = gateway(({ params, init }) => {
    if (params.action === 'history') return sharingPage();
    if (params.action === 'sessions') return { sessions: committed ? [another] : [planner, another] };
    if (params.action === 'session-share') {
      mutation = init.signal ?? undefined;
      committed = true;
      return new Promise(() => {});
    }
    throw new Error('Unexpected request');
  }, true);
  render(<SpaceConversation space={scope} />);
  await screen.findByRole('textbox', { name: 'Message' });
  openSessions();
  const leave = await screen.findByRole('button', { name: 'Leave Send for Planner' });
  fireEvent.change(screen.getByRole('textbox', { name: 'Message' }), { target: { value: '@Alice/' } });
  await screen.findByRole('option', { name: 'Alice/Planner · Session' });
  const reads = server.to('identityChat').filter(call => call.params.action === 'sessions').length;

  fireEvent.click(leave);
  expect(screen.queryByRole('option', { name: 'Alice/Planner · Session' })).toBeNull();
  await vi.waitFor(() => expect(mutation?.aborted).toBe(false));
  const historyReads = () => server.to('identityChat').filter(call => call.params.action === 'history').length;
  const before = historyReads();
  await act(async () => { fireEvent(window, new Event('focus')); });
  expect(historyReads()).toBe(before + 1);
  expect(server.to('identityChat').filter(call => call.params.action === 'sessions')).toHaveLength(reads);

  click('Right sidebar');
  expect(mutation?.aborted).toBe(true);
  expect(screen.queryByRole('option', { name: 'Alice/Planner · Session' })).toBeNull();
  await screen.findByRole('option', { name: 'Alice/Notes · Session' });
  expect(screen.queryByRole('option', { name: 'Alice/Planner · Session' })).toBeNull();
});

it.each(['headers', 'body'])('offers an explicit retry when a session mention stalls at %s', async stalled => {
  let writes = 0;
  const server = gateway(({ params }) => {
    if (params.action === 'history') return sharingPage();
    if (params.action === 'sessions') return { sessions: [planner] };
    if (params.action === 'write') {
      if (++writes > 1) return { id: sender.id };
      return stalled === 'headers' ? new Promise<Response>(() => {}) : Object.assign(reply(200), { text: () => new Promise<string>(() => {}) });
    }
    throw new Error('Unexpected request');
  }, true);
  render(<SpaceConversation space={scope} />);
  const editor = await screen.findByRole('textbox', { name: 'Message' });
  fireEvent.change(editor, { target: { value: '@Alice/Pl' } });
  fireEvent.click(await screen.findByRole('option', { name: 'Alice/Planner · Session' }));
  fireEvent.change(editor, { target: { value: '@Alice/Planner ready?' } });
  vi.useFakeTimers();
  try {
    click('Send message');
    await act(async () => { await vi.advanceTimersByTimeAsync(29_999); });
    expect(button('Sending…')).toBeDisabled();
    expect(writes).toBe(1);
    await act(async () => { await vi.advanceTimersByTimeAsync(1); });
    expect(button('Retry message')).toBeEnabled();
    expect(writes).toBe(1);
    const calls = () => server.to('identityChat').filter(call => call.params.action === 'write');
    expect(calls()[0]?.init.signal?.aborted).toBe(true);
    click('Retry message');
    await act(async () => { await vi.advanceTimersByTimeAsync(0); });
    expect(calls().map(call => call.body)).toEqual([calls()[0]?.body, calls()[0]?.body]);
    expect(editor).toHaveValue('');
  } finally {
    vi.useRealTimers();
  }
});

it.each(['unchanged', 'text', 'audience', 'session', 'revision'] as const)(
  'retries a refused session mention with the same request only if unchanged (%s)', async change => {
    let writes = 0;
    const server = gateway(({ params }) => {
      if (params.action === 'history') return { ...sharingPage(),
        audience: writes && change === 'audience' ? 'new-audience' : 'reviewed' };
      if (params.action === 'sessions') return { sessions: [{ ...planner,
        session: writes && change === 'session' ? 'other-planner' : planner.session,
        revision: writes && change === 'revision' ? 'revision-two' : planner.revision }] };
      // A full queue can refuse the turn even though the chat message was recorded.
      if (params.action === 'write') return ++writes === 1 ? reply(403) : { id: sender.id };
      throw new Error('Unexpected request');
    }, true);
    render(<SpaceConversation space={scope} />);
    const editor = await screen.findByRole('textbox', { name: 'Message' });
    const choosePlanner = async () => {
      fireEvent.change(editor, { target: { value: '@Alice/Pl' } });
      fireEvent.click(await screen.findByRole('option', { name: 'Alice/Planner · Session' }));
    };
    await choosePlanner();
    fireEvent.change(editor, { target: { value: '@Alice/Planner ready?' } });
    click('Send message');
    await screen.findByRole('button', { name: 'Use this audience' });
    await act(async () => {});
    expect(button('Send message')).toBeDisabled();
    expect(writes).toBe(1);
    click('Use this audience');
    if (change === 'session' || change === 'revision') {
      await screen.findByText('Choose the session again or remove the outdated mention.');
      expect(button('Send message')).toBeDisabled();
      await choosePlanner();
      fireEvent.change(editor, { target: { value: '@Alice/Planner ready?' } });
    }
    if (change === 'text') fireEvent.change(editor, { target: { value: '@Alice/Planner later?' } });
    expect(button('Send message')).toBeEnabled();
    click('Send message');
    await act(async () => {});
    const calls = server.to('identityChat').filter(call => call.params.action === 'write');
    expect(calls).toHaveLength(2);
    const [first, retry] = calls.map(call => call.body as import('@/lib/identity-chat').SpaceWrite);
    expect(retry).toEqual({ ...first,
      text: change === 'text' ? '@Alice/Planner later?' : first.text,
      audience: change === 'audience' ? 'new-audience' : first.audience,
      session: change === 'session' ? 'other-planner' : first.session,
      revision: change === 'revision' ? 'revision-two' : first.revision,
      request: expect.stringMatching(/^[\da-f-]{36}$/),
    });
    if (change === 'unchanged') expect(retry.request).toBe(first.request);
    else expect(retry.request).not.toBe(first.request);
    expect(editor).toHaveValue('');
  },
);

it('keeps the private draft across panel tabs and removes it when access ends', async () => {
  let granted = true;
  gateway(({ params }) => params.action === 'sessions' ? { sessions: granted ? [{ ...planner, send: false,
    permissions: [{ human: sharingPeople[1].id, right: 'direct', state: 'granted' }] }] : [] } : sharingPage(), true);
  render(<SpaceConversation space={scope} />);
  await screen.findByRole('textbox', { name: 'Message' });
  openSessions();
  fireEvent.click(await screen.findByRole('button', { name: `Open private session ${planner.title}` }));
  const field = () => screen.getByRole('textbox', { name: 'Private message' });
  expect(field()).toHaveAttribute('contenteditable', 'true');
  expect(field().closest('[data-composer-card]')).toContainElement(button('Send privately'));
  fireEvent.paste(field(), { clipboardData: { getData: () => 'Keep until revoked' } });
  expect(screen.getByRole('textbox', { name: 'Message' })).toHaveValue('');
  const tab = (name: string) => fireEvent.click(screen.getByRole('tab', { name }));
  tab('People');
  expect(screen.queryByRole('textbox', { name: 'Private message' })).toBeNull();
  tab('Sessions');
  await screen.findByRole('button', { name: `Leave Direct for ${planner.title}` });
  expect(field()).toHaveValue('Keep until revoked');
  tab('People');
  granted = false;
  tab('Sessions');
  await screen.findByText('No sessions available to share here.');
  expect(screen.queryByRole('textbox', { name: 'Private message' })).toBeNull();
  expect(screen.queryByText('Keep until revoked')).toBeNull();
});

it('keeps Direct, Read, Interrupt and Approve independent of room Send', async () => {
  let accepted = false;
  let completed = false;
  let revoked = false;
  const server = gateway(({ params }) => {
    if (params.action === 'history') return sharingPage();
    if (params.action === 'sessions') return { sessions: [{ ...planner, send: false,
      permissions: [
        { human: sharingPeople[1].id, right: 'direct', state: accepted ? 'granted' : 'invited' },
        ...(!revoked ? [{ human: sharingPeople[1].id, right: 'read', state: 'granted' }] : []),
        { human: sharingPeople[1].id, right: 'interrupt', state: 'invited' },
        { human: sharingPeople[1].id, right: 'approve', state: 'invited' },
      ], revision: revoked ? 'revoked-read' : accepted ? 'accepted-direct' : planner.revision }] };
    if (params.action === 'session-share') { accepted = true; return { ok: true }; }
    if (params.action === 'session-turn') return { id: 'opaque-turn', status: 'queued' };
    if (params.action === 'session-history') return { turns: completed ? [
      { id: 'opaque-turn', status: 'completed', question: 'Private prompt', answer: 'Private answer' },
    ] : [{ id: 'previous-turn', status: 'streaming', question: 'Earlier private turn' }] };
    throw new Error('Unexpected request');
  }, true);
  render(<SpaceConversation space={scope} />);
  await screen.findByRole('textbox', { name: 'Message' });
  openSessions();
  expect(await screen.findByRole('button', { name: 'Accept Interrupt for Planner' })).toBeVisible();
  expect(button('Accept Approve for Planner')).toBeVisible();
  expect(screen.queryByRole('button', { name: 'Accept Send for Planner' })).toBeNull();
  fireEvent.click(await screen.findByRole('button', { name: 'Open private session Planner' }));
  expect(screen.queryByRole('textbox', { name: 'Private message' })).toBeNull();
  await screen.findByText('Running');
  expect(screen.queryByRole('button', { name: 'Interrupt turn' })).toBeNull();
  click('Accept Direct for Planner');
  const changes = () => server.to('identityChat').filter(call => call.params.action === 'session-share');
  await screen.findByRole('button', { name: 'Leave Direct for Planner' });
  expect(changes()[0]?.body).toMatchObject({ action: 'accept', right: 'direct' });
  fireEvent.click(await screen.findByRole('button', { name: 'Open private session Planner' }));
  const privateEditor = await screen.findByRole('textbox', { name: 'Private message' });
  fireEvent.change(privateEditor, { target: { value: 'Private prompt' } });
  await vi.waitFor(() => expect(button('Send privately')).toBeEnabled());
  click('Send privately');
  expect(await screen.findByText('Private turn: Queued')).toBeVisible();
  const [send] = server.to('identityChat').filter(call => call.params.action === 'session-turn');
  expect(send?.body).toEqual({ space: scope.id, audience: 'reviewed', session: planner.session,
    revision: 'accepted-direct', request: expect.stringMatching(/^[0-9a-f-]{36}$/), text: 'Private prompt' });
  expect(server.to('identityChat').filter(call => call.params.action === 'write')).toHaveLength(0);
  const transcript = screen.getByRole('region', { name: 'Transcript' });
  expect(transcript).not.toHaveTextContent('Private prompt');
  completed = true;
  fireEvent.click(await screen.findByRole('button', { name: 'Refresh private history' }));
  expect(await screen.findByText('Private answer')).toBeVisible();
  expect(transcript).not.toHaveTextContent('Private answer');
  revoked = true;
  fireEvent(window, new Event('focus'));
  await vi.waitFor(() => expect(screen.queryByText('Private answer')).toBeNull());
  fireEvent.click(await screen.findByRole('button', { name: 'Open private session Planner' }));
  expect(screen.getByRole('textbox', { name: 'Private message' })).toBeVisible();
  expect(screen.queryByRole('button', { name: 'Refresh private history' })).toBeNull();
});

it('checks the Direct receipt when Read history omits a cancelled queued turn', async () => {
  let phase: 'before-send' | 'queued' | 'cancelled' = 'before-send';
  const server = gateway(({ params }) => {
    if (params.action === 'history') return sharingPage();
    if (params.action === 'sessions') return { sessions: [{ ...planner, send: false, permissions: [
      { human: sharingPeople[1].id, right: 'direct', state: 'granted' },
      { human: sharingPeople[1].id, right: 'read', state: 'granted' },
    ] }] };
    if (params.action === 'session-turn') {
      phase = 'queued';
      return { id: 'opaque-turn', status: 'queued' };
    }
    if (params.action === 'session-status') return { id: 'opaque-turn', status: phase === 'cancelled' ? 'cancelled' : 'queued' };
    if (params.action === 'session-history') return { turns: [
      { id: 'previous-turn', status: 'streaming', question: 'Earlier private turn' },
      ...(phase === 'queued' ? [{ id: 'opaque-turn', status: 'queued', question: 'Private prompt' }] : []),
    ] };
    throw new Error('Unexpected request');
  }, true);
  render(<SpaceConversation space={scope} />);
  await screen.findByRole('textbox', { name: 'Message' });
  openSessions();
  fireEvent.click(await screen.findByRole('button', { name: 'Open private session Planner' }));
  const editor = await screen.findByRole('textbox', { name: 'Private message' });
  await screen.findByText('Earlier private turn');
  fireEvent.change(editor, { target: { value: 'Private prompt' } });
  click('Send privately');
  await screen.findByText('Private turn: Queued');

  const calls = (action: string) => server.to('identityChat').filter(call => call.params.action === action);
  async function refreshHistory() {
    click('Refresh private history');
    await vi.waitFor(() => expect(button('Refresh private history')).toBeEnabled());
  }
  await refreshHistory();
  expect(screen.getByText('Private prompt')).toBeVisible();
  expect(calls('session-status')).toHaveLength(0);

  phase = 'cancelled';
  await refreshHistory();
  expect(screen.queryByText('Private prompt')).toBeNull();
  expect(screen.getByText('Private turn: Cancelled')).toBeVisible();
  expect(screen.queryByText('Private turn: Queued')).toBeNull();
  expect(calls('session-status').map(call => call.body)).toEqual([calls('session-turn')[0]?.body]);

  await refreshHistory();
  expect(screen.getByText('Private turn: Cancelled')).toBeVisible();
  expect(calls('session-status')).toHaveLength(1);
  expect(calls('session-turn')).toHaveLength(1);
});

it('keeps owner work read-only even with Interrupt', async () => {
  gateway(({ params }) => {
    if (params.action === 'history') return sharingPage();
    if (params.action === 'sessions') return { sessions: [{ ...planner, send: false,
      permissions: ['read', 'interrupt'].map(right => ({ human: sharingPeople[1].id, right, state: 'granted' })) }] };
    if (params.action === 'session-history') return { turns: [
      { id: 'owner-turn', status: 'streaming', question: 'Owner request' },
    ] };
    throw new Error('Unexpected request');
  }, true);
  render(<SpaceConversation space={scope} />);
  await screen.findByRole('textbox', { name: 'Message' });
  openSessions();
  fireEvent.click(await screen.findByRole('button', { name: 'Open private session Planner' }));
  expect(await screen.findByText('Owner request')).toBeVisible();
  expect(screen.queryByRole('button', { name: 'Interrupt turn' })).toBeNull();
});

it('interrupts a known running private turn without Direct or room Send', async () => {
  let interrupted = false;
  const server = gateway(({ params }) => {
    if (params.action === 'history') return sharingPage();
    if (params.action === 'sessions') return { sessions: [{ ...planner, send: false, permissions: [
      { human: sharingPeople[1].id, right: 'read', state: 'granted' },
      { human: sharingPeople[1].id, right: 'interrupt', state: 'granted' },
    ] }] };
    if (params.action === 'session-history') return { turns: [
      { id: 'opaque-ended', status: 'completed', question: 'Ended' },
      { id: 'opaque-queued', status: 'queued', question: 'Queued turn' },
      { id: 'opaque-running', interruptible: !interrupted, status: interrupted ? 'interrupted' : 'streaming', question: 'Active private turn' },
    ] };
    if (params.action === 'session-interrupt') { interrupted = true; return { ok: true }; }
    throw new Error('Unexpected request');
  }, true);
  render(<SpaceConversation space={scope} />);
  await screen.findByRole('textbox', { name: 'Message' });
  openSessions();
  fireEvent.click(await screen.findByRole('button', { name: 'Open private session Planner' }));
  const interrupt = await screen.findByRole('button', { name: 'Interrupt turn' });
  expect(screen.queryByRole('textbox', { name: 'Private message' })).toBeNull();
  expect(screen.queryByText('opaque-running')).toBeNull();
  expect(within(interrupt.closest('li')!).getByText('Active private turn')).toBeVisible();
  fireEvent.click(interrupt);
  await screen.findByText('Interrupt requested.');
  expect(interrupt).toBeDisabled();
  expect(server.to('identityChat').filter(call => call.params.action === 'session-interrupt').map(call => call.body))
    .toEqual([{ space: scope.id, audience: 'reviewed', session: planner.session, revision: planner.revision, turn: 'opaque-running' }]);
  click('Refresh private history');
  await screen.findByText('Interrupted');
  expect(screen.queryByRole('button', { name: 'Interrupt turn' })).toBeNull();
});

it('invites Approve without granting any other right', async () => {
  const server = gateway(({ params }) => {
    if (params.action === 'history') return sharingPage();
    if (params.action === 'sessions') return { sessions: [{ ...planner, title: 'Draft', owner: sharingPeople[1].id,
      mine: true, send: false, permissions: [] }] };
    if (params.action === 'session-share') return { ok: true };
    throw new Error('Unexpected request');
  }, true);
  render(<SpaceConversation space={scope} />);
  await screen.findByRole('textbox', { name: 'Message' });
  openSessions();
  fireEvent.click(await screen.findByRole('combobox', { name: 'Right for Alice to Draft' }));
  fireEvent.click(await screen.findByRole('option', { name: 'Approve' }));
  click('Invite Approve for Alice to Draft');
  await vi.waitFor(() => expect(server.to('identityChat').filter(call => call.params.action === 'session-share'))
    .toMatchObject([{ body: { action: 'invite', right: 'approve', human: sharingPeople[0].id } }]));
});

it.each([429, 503])('retries Direct after HTTP %s without changing its UUID or text', async status => {
  let attempts = 0;
  let offline = false;
  const server = gateway(({ params }) => {
    if (params.action === 'history') return sharingPage();
    if (params.action === 'sessions') return offline ? reply(503) : { sessions: [{ ...planner, send: false,
      permissions: [{ human: sharingPeople[1].id, right: 'direct', state: 'granted' }] }] };
    if (params.action === 'session-turn') return attempts++ === 0 ? reply(status) : { id: 'opaque-turn', status: 'queued' };
    throw new Error('Unexpected request');
  }, true);
  render(<SpaceConversation space={scope} />);
  await screen.findByRole('textbox', { name: 'Message' });
  openSessions();
  fireEvent.click(await screen.findByRole('button', { name: 'Open private session Planner' }));
  const draft = screen.getByRole('textbox', { name: 'Private message' });
  fireEvent.change(draft, { target: { value: 'Private prompt' } });
  click('Send privately');
  await screen.findByRole('button', { name: 'Retry private message' });
  expect(draft).toHaveAttribute('aria-disabled', 'true');
  expect(draft).toHaveAttribute('contenteditable', 'false');
  fireEvent.paste(draft, { clipboardData: { getData: () => 'Do not replace' } });
  expect(draft).not.toHaveValue('Do not replace');
  if (status === 429) expect(screen.getByText(/^The private turn queue is full/)).toBeVisible();
  offline = true;
  fireEvent(window, new Event('focus'));
  await screen.findByText(/Could not load session access/);
  expect(screen.queryByRole('textbox', { name: 'Private message' })).toBeNull();
  expect(attempts).toBe(1);
  offline = false;
  fireEvent(window, new Event('focus'));
  fireEvent.click(await screen.findByRole('button', { name: 'Retry private message' }));
  await screen.findByText('Private turn: Queued');
  const [first, second] = server.to('identityChat').filter(call => call.params.action === 'session-turn');
  expect(first?.body).toMatchObject({ text: 'Private prompt' });
  expect(second?.body).toEqual(first?.body);
  expect(server.to('identityChat').filter(call => call.params.action === 'session-history')).toHaveLength(0);
});

it.each(['same access', 'new revision', 'revoked'])('revalidates a Direct retry after accepting an unrelated invitation: %s', async access => {
  const human = sharingPeople[1].id;
  const original = { ...planner, send: false, permissions: [{ human, right: 'direct', state: 'granted' }] };
  const other = { ...planner, session: 'opaque-other', title: 'Other draft' };
  let attempts = 0;
  let accepting = false;
  let accepted = false;
  let releaseAcceptance = (_: object) => {};
  let releaseCatalog = (_: object) => {};
  const acceptance = new Promise<object>(resolve => { releaseAcceptance = resolve; });
  const refreshed = new Promise<object>(resolve => { releaseCatalog = resolve; });
  const server = gateway(async ({ params }) => {
    if (params.action === 'history') return sharingPage();
    if (params.action === 'sessions') return accepted ? refreshed : { sessions: [original, {
      ...other, send: false, permissions: [{ human, state: 'invited' }],
    }] };
    if (params.action === 'session-share') {
      accepting = true;
      const result = await acceptance;
      accepted = true;
      return result;
    }
    if (params.action === 'session-turn') return attempts++ === 0 ? reply(503) : { id: 'opaque-turn', status: 'queued' };
    throw new Error('Unexpected request');
  }, true);
  render(<SpaceConversation space={scope} />);
  await screen.findByRole('textbox', { name: 'Message' });
  openSessions();
  fireEvent.click(await screen.findByRole('button', { name: 'Open private session Planner' }));
  fireEvent.change(screen.getByRole('textbox', { name: 'Private message' }), { target: { value: 'Private prompt' } });
  click('Send privately');
  await screen.findByRole('button', { name: 'Retry private message' });

  click('Accept Send for Other draft');
  await vi.waitFor(() => expect(accepting).toBe(true));
  expect(screen.queryByRole('textbox', { name: 'Private message' })).toBeNull();
  await act(async () => releaseAcceptance({ ok: true }));
  await screen.findByText('Checking session access…');
  expect(screen.queryByRole('button', { name: 'Retry private message' })).toBeNull();
  await act(async () => releaseCatalog({ sessions: [
    ...(access === 'revoked' ? [] : [{ ...original, revision: access === 'new revision' ? 'revision-two' : original.revision }]),
    other,
  ] }));
  await screen.findByRole('button', { name: 'Leave Send for Other draft' });
  expect(attempts).toBe(1);
  if (access === 'same access') {
    expect(screen.getByRole('textbox', { name: 'Private message' })).toHaveValue('Private prompt');
    click('Retry private message');
    await screen.findByText('Private turn: Queued');
    const [first, retry] = server.to('identityChat').filter(call => call.params.action === 'session-turn');
    expect(first?.body).toMatchObject({ text: 'Private prompt' });
    expect(retry?.body).toEqual(first?.body);
  } else {
    expect(screen.queryByRole('button', { name: 'Retry private message' })).toBeNull();
    if (access === 'new revision') {
      click('Open private session Planner');
      expect(screen.getByRole('textbox', { name: 'Private message' })).toHaveValue('');
    } else expect(screen.queryByRole('button', { name: 'Open private session Planner' })).toBeNull();
  }
});

it.each(['same access', 'new revision', 'new owner', 'refusal'])('revalidates a Direct retry after a chat history outage: %s', async recovery => {
  let history: 'ok' | 'offline' | 'refused' = 'ok';
  let attempts = 0;
  let catalogPending = false;
  let release = (_: object) => {};
  const fresh = new Promise<object>(resolve => { release = resolve; });
  const newOwner = { id: 'c'.repeat(64), name: 'Carol', mine: false };
  const catalog = { sessions: [{ ...planner, send: false,
    permissions: [{ human: sharingPeople[1].id, right: 'direct', state: 'granted' }] }] };
  const server = gateway(({ params }) => {
    if (params.action === 'history') {
      if (history === 'offline') return reply(503);
      if (history === 'refused') return reply(403);
      return { ...sharingPage(), people: [...sharingPeople, newOwner] };
    }
    if (params.action === 'sessions') return catalogPending ? fresh : catalog;
    if (params.action === 'session-turn') return attempts++ === 0 ? reply(503) : { id: 'opaque-turn', status: 'queued' };
    throw new Error('Unexpected request');
  }, true);
  render(<SpaceConversation space={scope} />);
  await screen.findByRole('textbox', { name: 'Message' });
  openSessions();
  fireEvent.click(await screen.findByRole('button', { name: 'Open private session Planner' }));
  fireEvent.change(screen.getByRole('textbox', { name: 'Private message' }), { target: { value: 'Private prompt' } });
  click('Send privately');
  await screen.findByRole('button', { name: 'Retry private message' });

  history = 'offline';
  fireEvent(window, new Event('focus'));
  await screen.findByText('Could not refresh chat.');
  expect(screen.queryByRole('region', { name: 'Session sharing' })).toBeNull();
  expect(screen.queryByRole('textbox', { name: 'Private message' })).toBeNull();

  if (recovery === 'refusal') {
    history = 'refused';
    fireEvent(window, new Event('focus'));
    await screen.findByText('Could not load this chat.');
  }
  history = 'ok';
  catalogPending = true;
  fireEvent(window, new Event('focus'));
  await screen.findByText('Checking session access…');
  expect(screen.queryByRole('button', { name: 'Retry private message' })).toBeNull();
  expect(attempts).toBe(1);
  await act(async () => release({ sessions: catalog.sessions.map(item => ({ ...item,
    revision: recovery === 'new revision' ? 'revision-two' : item.revision,
    owner: recovery === 'new owner' ? newOwner.id : item.owner,
  })) }));

  if (recovery === 'same access') {
    fireEvent.click(await screen.findByRole('button', { name: 'Retry private message' }));
    await screen.findByText('Private turn: Queued');
    const [first, second] = server.to('identityChat').filter(call => call.params.action === 'session-turn');
    expect(first?.body).toMatchObject({ text: 'Private prompt' });
    expect(second?.body).toEqual(first?.body);
  } else {
    fireEvent.click(await screen.findByRole('button', { name: 'Open private session Planner' }));
    expect(screen.getByRole('textbox', { name: 'Private message' })).toHaveValue('');
    expect(screen.queryByRole('button', { name: 'Retry private message' })).toBeNull();
    expect(attempts).toBe(1);
  }
});

it.each(['restored', 'revoked', 'refused then restored'])('handles accepted Direct during a catalog outage: %s', async recovery => {
  let catalog: 'ok' | 'offline' | 'empty' | 'refused' = 'ok';
  const server = gateway(({ params }) => {
    if (params.action === 'history') return sharingPage();
    if (params.action === 'sessions') {
      if (catalog === 'offline') return reply(503);
      if (catalog === 'refused') { catalog = 'ok'; return reply(401); }
      return { sessions: catalog === 'empty' ? [] : [{ ...planner, send: false,
        permissions: [{ human: sharingPeople[1].id, right: 'direct', state: 'granted' }] }] };
    }
    if (params.action === 'session-turn') return { id: 'opaque-turn', status: 'queued' };
    if (params.action === 'session-status') return { id: 'opaque-turn', status: 'completed' };
    throw new Error('Unexpected request');
  }, true);
  const calls = (action: string) => server.to('identityChat').filter(call => call.params.action === action);
  render(<SpaceConversation space={scope} />);
  await screen.findByRole('textbox', { name: 'Message' });
  openSessions();
  fireEvent.click(await screen.findByRole('button', { name: 'Open private session Planner' }));
  fireEvent.change(screen.getByRole('textbox', { name: 'Private message' }), { target: { value: 'Private prompt' } });
  click('Send privately');
  await screen.findByText('Private turn: Queued');
  catalog = 'offline';
  fireEvent(window, new Event('focus'));
  await screen.findByText(/Could not load session access/);
  expect(screen.queryByText('Planner')).toBeNull();
  expect(screen.queryByText('Private turn: Queued')).toBeNull();
  expect(screen.queryByRole('textbox', { name: 'Private message' })).toBeNull();
  catalog = recovery === 'restored' ? 'ok' : recovery === 'revoked' ? 'empty' : 'refused';
  fireEvent(window, new Event('focus'));
  if (recovery === 'restored') {
    expect(await screen.findByText('Private turn: Completed')).toBeVisible();
    expect(calls('session-status').map(call => call.body)).toEqual([calls('session-turn')[0]?.body]);
  } else {
    if (recovery === 'revoked') expect(await screen.findByText('No sessions available to share here.')).toBeVisible();
    else {
      await vi.waitFor(() => expect(calls('sessions').length).toBeGreaterThanOrEqual(3));
      await screen.findByText(/Could not load session access/);
      fireEvent(window, new Event('focus'));
      fireEvent.click(await screen.findByRole('button', { name: 'Open private session Planner' }));
    }
    expect(screen.queryByText('Private turn: Queued')).toBeNull();
    expect(calls('session-status')).toHaveLength(0);
  }
  expect(calls('session-turn')).toHaveLength(1);
  expect(calls('session-history')).toHaveLength(0);
});

it('does not republish stale private history after a catalog outage', async () => {
  let offline = false;
  let recovered = false;
  let release = (_: object) => {};
  const fresh = new Promise<object>(resolve => { release = resolve; });
  const server = gateway(({ params }) => {
    if (params.action === 'history') return sharingPage();
    if (params.action === 'sessions') return offline ? reply(503) : { sessions: [{ ...planner, send: false,
      permissions: [{ human: sharingPeople[1].id, right: 'read', state: 'granted' }] }] };
    if (params.action === 'session-history') return recovered ? fresh : { turns: [
      { id: 'opaque-turn', status: 'completed', question: 'Previous private text' },
    ] };
    throw new Error('Unexpected request');
  }, true);
  render(<SpaceConversation space={scope} />);
  await screen.findByRole('textbox', { name: 'Message' });
  openSessions();
  fireEvent.click(await screen.findByRole('button', { name: 'Open private session Planner' }));
  await screen.findByText('Previous private text');
  offline = true;
  fireEvent(window, new Event('focus'));
  await screen.findByText(/Could not load session access/);
  expect(screen.queryByText('Previous private text')).toBeNull();
  offline = false;
  recovered = true;
  fireEvent(window, new Event('focus'));
  await screen.findByRole('region', { name: 'Private session Planner' });
  expect(screen.queryByText('Previous private text')).toBeNull();
  await vi.waitFor(() => expect(server.to('identityChat').filter(call => call.params.action === 'session-history')).toHaveLength(2));
  await act(async () => release({ turns: [] }));
  expect(await screen.findByText('No turns are visible with Read access.')).toBeVisible();
});

it('interrupts only the exact running turn with Interrupt and clears history on refusal', async () => {
  let revoked = false;
  const server = gateway(({ params }) => {
    if (params.action === 'history') return sharingPage();
    if (params.action === 'sessions') return { sessions: [{ ...planner, send: false,
      permissions: ['read', 'interrupt'].map(right => ({ human: sharingPeople[1].id, right, state: 'granted' })) }] };
    if (params.action === 'session-history') return revoked ? reply(403) : { turns: [
      { id: 'running-turn', status: 'streaming', interruptible: true, question: 'Active private turn' },
      { id: 'queued-turn', status: 'queued', question: 'Queued private turn' },
    ] };
    if (params.action === 'session-interrupt') return { ok: true };
    throw new Error('Unexpected request');
  }, true);
  render(<SpaceConversation space={scope} />);
  await screen.findByRole('textbox', { name: 'Message' });
  openSessions();
  fireEvent.click(await screen.findByRole('button', { name: 'Open private session Planner' }));
  fireEvent.click(await screen.findByRole('button', { name: 'Interrupt turn' }));
  expect(await screen.findByText('Interrupt requested.')).toBeVisible();
  expect(server.to('identityChat').filter(call => call.params.action === 'session-interrupt')).toMatchObject([
    { body: { space: scope.id, audience: 'reviewed', revision: planner.revision, session: planner.session, turn: 'running-turn' } },
  ]);
  expect(button('Interrupt turn')).toBeDisabled();
  revoked = true;
  click('Refresh private history');
  await vi.waitFor(() => {
    expect(screen.queryByRole('list', { name: 'Private history' })).toBeNull();
    expect(screen.queryByRole('region', { name: 'Private session Planner' })).toBeNull();
  });
});

it('blocks a stale session mention until it is explicitly selected again', async () => {
  let revision = planner.revision;
  const server = gateway(({ params }) => {
    if (params.action === 'history') return sharingPage();
    if (params.action === 'sessions') return { sessions: [{ ...planner, revision }] };
    throw new Error('Unexpected request');
  }, true);
  render(<SpaceConversation space={scope} />);
  const editor = await screen.findByRole('textbox', { name: 'Message' });
  fireEvent.change(editor, { target: { value: '@Alice/P' } });
  fireEvent.click(await screen.findByRole('option', { name: 'Alice/Planner · Session' }));
  fireEvent.change(editor, { target: { value: '@Alice/Planner private draft' } });
  expect(button('Send message')).toBeEnabled();
  revision = 'revision-two';
  fireEvent(window, new Event('focus'));
  await screen.findByText('Choose the session again or remove the outdated mention.');
  expect(editor).toHaveValue('@Alice/Planner private draft');
  expect(button('Send message')).toBeDisabled();
  expect(server.to('identityChat').some(call => call.params.action === 'write')).toBe(false);
});

it('refreshes status on an own session mention without changing its author or exposing the opaque target', async () => {
  let status = 'queued';
  gateway(({ params }) => {
    if (params.action === 'history') return sharingPage([
      { ...older, text: '@Alice/Planner are you there?', target: planner.session },
      { ...sender, text: '@Alice/Planner ready?', target: planner.session, status },
      { ...sender, id: 3, sender: 'Planner', mine: false, text: 'Ready.', session: planner.session },
    ]);
    throw new Error('Unexpected request');
  });
  render(<SpaceConversation space={scope} />);
  expect(await screen.findAllByText('To shared session')).toHaveLength(2);
  const [other, ours, answer] = screen.getAllByRole('listitem');
  expect(ours).toHaveTextContent('Bob You');
  expect(within(ours).getByText('Queued')).toBeVisible();
  expect(other).not.toHaveTextContent('Queued');
  expect(answer).not.toHaveTextContent('To shared session');
  expect(screen.queryByText(planner.session)).toBeNull();
  status = 'completed';
  fireEvent(window, new Event('focus'));
  expect(await screen.findByText('Completed')).toBeVisible();
  expect(screen.queryByText('Queued')).toBeNull();
});

it('opens an indexed file from a session reply without offering human withdrawal', async () => {
  const second = { ...file, name: 'result.txt', size: 5 };
  const server = gateway(({ params }) => {
    if (params.action === 'history') return sharingPage([{ ...sender, sender: 'Planner', session: planner.session, files: [file, second] }]);
    if (params.action === 'open') return { data: btoa('hello') };
    throw new Error('Unexpected request');
  });
  render(<SpaceConversation space={scope} />);
  fireEvent.click(await screen.findByRole('button', { name: 'Preview result.txt' }));
  expect(await screen.findByText('hello')).toBeVisible();
  expect(server.to('identityChat').find(call => call.params.action === 'open')?.body)
    .toEqual({ space: scope.id, id: sender.id, index: 1 });
  expect(screen.queryByRole('button', { name: 'Withdraw…' })).toBeNull();
});

it.each([true, false])('discards late indexed downloads when a file list changes (keep first: %s)', async keepFirst => {
  const second = { ...file, name: 'result.txt', size: 5 };
  let files = [file, second];
  const pending: { signal: AbortSignal | null | undefined; finish: (value: object) => void }[] = [];
  const download = vi.spyOn(HTMLAnchorElement.prototype, 'click').mockImplementation(() => {});
  gateway(({ params, init }) => {
    if (params.action === 'history') return sharingPage([{ ...sender, sender: 'Planner', session: planner.session, files, text: 'Result' }]);
    if (params.action === 'open') return new Promise(resolve => pending.push({ signal: init.signal, finish: resolve }));
    throw new Error('Unexpected request');
  });
  render(<SpaceConversation space={scope} />);
  fireEvent.click(await screen.findByRole('button', { name: 'Download memo.txt' }));
  click('Download result.txt');
  await vi.waitFor(() => expect(pending).toHaveLength(2));

  files = keepFirst ? [file] : [];
  await act(async () => fireEvent(window, new Event('focus')));
  expect(screen.queryByRole('button', { name: 'Download result.txt' })).toBeNull();
  if (keepFirst) expect(button('Download memo.txt')).toBeEnabled();
  else expect(screen.queryByRole('button', { name: 'Download memo.txt' })).toBeNull();
  expect(pending.map(request => request.signal?.aborted)).toEqual([true, true]);
  await act(async () => {
    pending[0].finish({ data: btoa('<b>hi</b>') });
    pending[1].finish({ data: btoa('hello') });
  });
  expect(download).not.toHaveBeenCalled();
});

async function openShare(sid = session) {
  const panel = render(<OpenSharedSpace.Provider value={(space, through) => {
    panel.rerender(<SpaceConversation space={space} through={through} />);
  }}>
    <SessionAttachments client={new GatewayClient({ url: location.origin })} sid={sid} onClose={() => {}} />
  </OpenSharedSpace.Provider>);
  fireEvent.click(await screen.findByRole('button', { name: 'Share memo.txt to Space' }));
  return panel;
}

async function selectAttachment() {
  const panel = await openShare();
  const review = await screen.findByRole('button', { name: 'Review for Team room' });
  expect(screen.queryByRole('button', { name: 'Review for Read only' })).toBeNull();
  fireEvent.click(review);
  return panel;
}

it('takes a stored file from a failed turn, reconfirms the changed audience, then shows ordered chat', async () => {
  let reviews = 0;
  const server = gateway(({ params, body }) => {
    switch (params.action) {
      case 'list': return { spaces: [scope, reader] };
      case 'review':
        expect(body).toEqual({ space: 'team', session, turn: 'failed-turn', attachment: 'stored-file' });
        if (++reviews === 1) return reply(403, { message: 'private refusal detail' });
        return { ...file, space: 'team', ticket: `ticket-${reviews - 1}`, audience: reviews === 2 ? ['Bob', 'Alice'] : ['Bob', 'Eve'] };
      case 'send': return reviews === 2 ? reply(403, { message: 'private refusal detail' }) : { id: sender.id };
      case 'history': return (body as { after?: number }).after === 1
        ? chatPage([{ ...sender, file }]) : chatPage([older], true);
      default: throw new Error('Unexpected request');
    }
  });
  await selectAttachment();
  const dlg = within(screen.getByRole('dialog', { name: 'Share to Space' }));
  expect(await dlg.findByRole('alert')).toHaveTextContent('No share was sent');
  expect(dlg.queryByText('private refusal detail')).toBeNull();
  click('Review again');
  expect(await dlg.findByText('Alice')).toBeVisible();
  expect(dlg.getByRole('heading', { name: 'Share to Team room' })).toHaveFocus();
  expect(dlg.getByText('Bob')).toBeVisible();
  expect(dlg.getByText(file.name)).toBeVisible();
  expect(dlg.getByText('text/plain')).toBeVisible();
  expect(server.to('identityChat').map(call => call.params.action)).toEqual(['list', 'review', 'review']);
  click('Confirm and share file');
  expect(await dlg.findByRole('alert')).toHaveTextContent('Could not confirm whether the file was shared');
  expect(dlg.queryByText('private refusal detail')).toBeNull();
  click('Start a new review…');
  click('Discard saved retry and review again');
  expect(await dlg.findByText('Eve')).toBeVisible();
  expect(dlg.queryByText('Alice')).toBeNull();
  expect(server.to('identityChat').filter(call => call.params.action === 'send')).toHaveLength(1);
  click('Confirm and share file');
  const chat = within(await screen.findByRole('region', { name: 'Chat in Team room' }));
  expect(screen.queryByRole('dialog')).toBeNull();
  expect(await chat.findByRole('button', { name: 'Download memo.txt' })).toBeVisible();
  expect(chat.getAllByRole('listitem').map(node => node.querySelector('bdi')?.textContent)).toEqual(['Alice', 'Bob']);
  expect(server.to('identityChat').slice(-4).map(({ params, body }) => [params.action, body])).toEqual([
    ['review', { space: 'team', session, turn: 'failed-turn', attachment: 'stored-file' }],
    ['send', { ticket: 'ticket-2' }], ['history', { space: 'team' }], ['history', { space: 'team', after: 1 }],
  ]);
  expect(server.to('turnAttachment')).toHaveLength(0);
});

it('retries an uncertain send with the same ticket after a gateway restart', async () => {
  let receipt: { id: number } | undefined;
  let login = credential;
  const renewed = `Vis-Identity ${'ab'.repeat(32)}.${'01'.repeat(64)}`;
  const server = gateway(({ params }) => {
    switch (params.action) {
      case 'list': return { spaces: [scope] };
      case 'review': return { ...file, space: scope.id, ticket: 'reviewed-ticket', audience: ['Bob'] };
      case 'send':
        receipt = { id: sender.id };
        throw new TypeError('Network interrupted');
      case 'history': return chatPage([{ ...sender, file }]);
      default: throw new Error('Unexpected request');
    }
  });
  await selectAttachment();
  fireEvent.click(await screen.findByRole('button', { name: 'Confirm and share file' }));
  expect(await screen.findByRole('alert')).toHaveTextContent('Could not confirm whether the file was shared');
  // The gateway lost its login and review cache, but kept the send receipt.
  login = renewed;
  offered = renewed;
  let starting = true;
  server.answer({
    identitySession: ({ body }) => {
      expect(body).toEqual({});
      return starting ? reply(503) : reply(403);
    },
    identityChat: ({ headers, params, body }) => {
      if (headers.get('authorization') !== login) return reply(403);
      if (params.action === 'send' && (body as { ticket?: string }).ticket === 'reviewed-ticket') return receipt;
      if (params.action === 'history') return chatPage([{ ...sender, file }]);
      throw new Error('Unexpected request');
    },
  });
  click('Retry same share');
  expect(await screen.findByRole('alert')).toHaveTextContent('Could not confirm whether the file was shared');
  starting = false;
  click('Retry same share');
  expect(await screen.findByRole('alert')).toHaveTextContent('Could not confirm whether the file was shared');
  // The refused write repaired the login but only a new user action sends the ticket again.
  expect(server.to('identityChat').filter(call => call.params.action === 'send')).toHaveLength(3);
  click('Retry same share');
  expect(await screen.findByRole('button', { name: 'Download memo.txt' })).toBeVisible();
  expect(server.to('identitySession').map(call => call.headers.get('authorization'))).toEqual([credential, credential]);
  expect(server.to('identityChat').filter(call => call.params.action === 'send').map(call => [call.headers.get('authorization'), call.body]))
    .toEqual([credential, credential, credential, renewed].map(bearer => [bearer, { ticket: 'reviewed-ticket' }]));
  expect(server.to('identityChat').filter(call => call.params.action === 'review')).toHaveLength(1);
});

it('resumes the same ticket after closing in flight and reloading, without sending automatically', async () => {
  let first = true;
  let listTeam = true;
  let attempted: AbortSignal | undefined;
  const alternate = { ...scope, id: 'alternate', name: 'Another room' };
  const server = gateway(({ params, init }) => {
    switch (params.action) {
      case 'list': return { spaces: listTeam ? [scope, alternate] : [alternate] };
      case 'review': return { ...file, space: scope.id, ticket: 'saved-ticket', audience: ['Bob'] };
      case 'send':
        if (!first) return { id: sender.id };
        first = false;
        attempted = init.signal ?? undefined;
        return new Promise(() => {});
      case 'history': return chatPage([{ ...sender, file }]);
      default: throw new Error('Unexpected request');
    }
  });
  localStorage.setItem(READER, 'bob');
  const panel = await selectAttachment();
  fireEvent.click(await screen.findByRole('button', { name: 'Confirm and share file' }));
  await vi.waitFor(() => expect(attempted).toBeDefined());
  panel.unmount();
  expect(attempted?.aborted).toBe(true);
  vi.resetModules();
  ({ SessionAttachments } = await import('@/scenes/SessionAttachments/SessionAttachments'));
  ({ SpaceConversation } = await import('./SharedSpaceChat'));
  ({ OpenSharedSpace } = await import('@/scenes/SessionAttachments/pending-space-share'));

  const otherSource = await openShare('different-session');
  expect(await screen.findByRole('button', { name: 'Review for Team room' })).toBeVisible();
  expect(screen.queryByRole('button', { name: 'Resume share for Team room' })).toBeNull();
  otherSource.unmount();
  localStorage.setItem(READER, 'other-reader');
  const otherReader = await openShare();
  expect(await screen.findByRole('button', { name: 'Review for Team room' })).toBeVisible();
  expect(screen.queryByRole('button', { name: 'Resume share for Team room' })).toBeNull();
  otherReader.unmount();
  localStorage.setItem(READER, 'bob');
  listTeam = false;
  const resumed = await openShare();
  fireEvent.click(await screen.findByRole('button', { name: 'Resume share for Team room' }));
  expect(screen.getByRole('alert')).toHaveTextContent('Could not confirm whether the file was shared');
  expect(server.to('identityChat').filter(call => call.params.action === 'send')).toHaveLength(1);
  click('Choose another Space');
  expect(await screen.findByRole('button', { name: 'Review for Another room' })).toBeVisible();
  expect(screen.queryByRole('button', { name: 'Review for Team room' })).toBeNull();
  click('Resume share for Team room');
  click('Retry same share');
  expect(await screen.findByRole('button', { name: 'Download memo.txt' })).toBeVisible();
  expect(server.to('identityChat').filter(call => call.params.action === 'send').map(call => call.body))
    .toEqual([{ ticket: 'saved-ticket' }, { ticket: 'saved-ticket' }]);
  expect(server.to('identityChat').filter(call => call.params.action === 'review')).toHaveLength(1);
  resumed.unmount();
  listTeam = true;
  await openShare();
  expect(await screen.findByRole('button', { name: 'Review for Team room' })).toBeVisible();
  expect(screen.queryByRole('button', { name: 'Resume share for Team room' })).toBeNull();
});

it('keeps an ambiguous 403 with a live login until a warned, explicit discard', async () => {
  let reviews = 0;
  const server = gateway(({ params }) => {
    switch (params.action) {
      case 'list': return { spaces: [scope] };
      case 'review': return { ...file, space: scope.id, ticket: `ticket-${++reviews}`, audience: ['Bob'] };
      case 'send': return reply(403);
      default: throw new Error('Unexpected request');
    }
  });
  server.answer({ identitySession: { human: [] } });
  const panel = await selectAttachment();
  fireEvent.click(await screen.findByRole('button', { name: 'Confirm and share file' }));
  expect(await screen.findByRole('alert')).toHaveTextContent('Could not confirm whether the file was shared');
  expect(server.to('identitySession')).toHaveLength(1);
  panel.unmount();
  await openShare();
  fireEvent.click(await screen.findByRole('button', { name: 'Resume share for Team room' }));
  click('Retry same share');
  expect(await screen.findByRole('alert')).toHaveTextContent('Could not confirm whether the file was shared');
  click('Start a new review…');
  expect(screen.getByRole('alert')).toHaveTextContent('may create a duplicate');
  expect(server.to('identityChat').filter(call => call.params.action === 'review')).toHaveLength(1);
  click('Keep saved retry');
  expect(button('Retry same share')).toBeVisible();
  click('Start a new review…');
  click('Discard saved retry and review again');
  expect(await screen.findByRole('button', { name: 'Confirm and share file' })).toBeVisible();
  expect(server.to('identityChat').filter(call => call.params.action === 'review')).toHaveLength(2);
  expect(server.to('identityChat').filter(call => call.params.action === 'send').map(call => call.body))
    .toEqual([{ ticket: 'ticket-1' }, { ticket: 'ticket-1' }]);
});

it('does not send if the retry ticket cannot be saved', async () => {
  const server = gateway(({ params }) => {
    switch (params.action) {
      case 'list': return { spaces: [scope] };
      case 'review': return { ...file, space: scope.id, ticket: 'unsaved-ticket', audience: ['Bob'] };
      default: throw new Error('Unexpected request');
    }
  });
  await selectAttachment();
  const confirm = await screen.findByRole('button', { name: 'Confirm and share file' });
  vi.spyOn(localStorage, 'setItem').mockImplementation(() => { throw new DOMException('Storage full', 'QuotaExceededError'); });
  fireEvent.click(confirm);
  expect(screen.getByRole('alert')).toHaveTextContent('No new request was sent');
  expect(server.to('identityChat').map(call => call.params.action)).toEqual(['list', 'review']);
});

it.each([403, 200])('clears the read-only preview on withdrawal (%i) and refreshes on reconnect', async status => {
  let withdrawn = false;
  const server = gateway(({ params }) => {
    switch (params.action) {
      case 'list': return { spaces: [reader] };
      case 'history': return chatPage([{ ...sender, mine: false, file: withdrawn ? undefined : file }]);
      case 'open': return withdrawn ? new Response(null, { status }) : { data: btoa('<b>hi</b') };
      default: throw new Error('Unexpected request');
    }
  });
  server.answer({ identitySession: { human: [] } });
  render(<RoomList />);
  fireEvent.click(await screen.findByRole('button', { name: 'Read only' }));
  fireEvent.click(await screen.findByRole('button', { name: 'Preview memo.txt' }));
  expect(await screen.findByText('<b>hi</b')).toBeVisible();
  expect(screen.queryByRole('textbox', { name: 'Message' })).toBeNull();
  expect(screen.queryByRole('button', { name: 'Withdraw…' })).toBeNull();
  withdrawn = true;
  click('Download memo.txt');
  expect(await screen.findByRole('alert')).toHaveTextContent('Could not load this chat.');
  expect(screen.queryByText('<b>hi</b')).toBeNull();
  expect(server.to('identityChat').filter(call => call.params.action === 'open').map(call => call.body))
    .toEqual([{ space: 'office', id: 2 }, { space: 'office', id: 2 }]);
  expect(server.to('identitySession').map(call => call.headers.get('authorization'))).toEqual(status === 403 ? [credential] : []);
  fireEvent(window, new Event('online'));
  expect(await screen.findByText('File withdrawn')).toBeVisible();
  expect(screen.queryByText('<b>hi</b')).toBeNull();
  expect(screen.queryByRole('button', { name: 'Download memo.txt' })).toBeNull();
});

it('confirms withdrawal, keeps the trace, and discards a late open response', async () => {
  let finish: (value: object) => void = () => {};
  let opened: AbortSignal | null | undefined;
  let withdrawn = false;
  const download = vi.spyOn(HTMLAnchorElement.prototype, 'click').mockImplementation(() => {});
  const server = gateway(({ params, init }) => {
    switch (params.action) {
      case 'list': return { spaces: [scope] };
      case 'history': return chatPage([withdrawn ? deleted : { ...sender, file }]);
      case 'open':
        opened = init.signal;
        return new Promise(resolve => { finish = resolve; });
      case 'withdraw':
        withdrawn = true;
        return { withdrawn: true };
      default: throw new Error('Unexpected request');
    }
  });
  render(<RoomList />);
  fireEvent.click(await screen.findByRole('button', { name: 'Team room' }));
  fireEvent.click(await screen.findByRole('button', { name: 'Download memo.txt' }));
  await vi.waitFor(() => expect(opened?.aborted).toBe(false));
  click('Withdraw…');
  expect(screen.getByText(/Previously downloaded copies remain/)).toBeVisible();
  expect(server.to('identityChat').some(call => call.params.action === 'withdraw')).toBe(false);
  click('Withdraw for everyone');
  expect(await screen.findByText('File withdrawn')).toBeVisible();
  expect(opened?.aborted).toBe(true);
  await act(async () => finish({ data: btoa('<b>hi</b') }));
  expect(download).not.toHaveBeenCalled();
  expect(server.to('identityChat').slice(-2).map(({ params, body }) => [params.action, body]))
    .toEqual([['withdraw', { space: 'team', id: 2 }], ['history', { space: 'team' }]]);
});

it('shows a direct Space invitation in open chat and file pickers when Bob returns', async () => {
  let shared = false;
  gateway(({ params }) => {
    if (params.action === 'list') return { spaces: shared ? [scope] : [] };
    throw new Error('Unexpected request');
  });
  render(<RoomList />);
  await screen.findByText('No Shared Spaces.');
  await openShare();
  await screen.findByText('No Shared Spaces where you can share a file.');
  shared = true;
  fireEvent(window, new Event('focus'));
  expect(await screen.findByRole('button', { name: 'Team room' })).toBeVisible();
  expect(await screen.findByRole('button', { name: 'Review for Team room' })).toBeVisible();
  shared = false;
  fireEvent(window, new Event('online'));
  expect(await screen.findByText('No Shared Spaces.')).toBeVisible();
  expect(await screen.findByText('No Shared Spaces where you can share a file.')).toBeVisible();
});

const people = [
  { id: 'alice', name: 'Alice', mine: false },
  { id: 'bob', name: 'Bob', mine: true },
];

const chatPage = (messages: object[], more = false) => ({ messages, more, people, audience: 'reviewed' });

async function openTeamChat() {
  render(<RoomList />);
  fireEvent.click(await screen.findByRole('button', { name: 'Team room' }));
  return screen.findByRole('textbox', { name: 'Message' });
}

it('edits Markdown without session commands, file chips or dropped markup', async () => {
  gateway(({ params }) => params.action === 'list' ? { spaces: [scope] } : chatPage([]));
  const input = await openTeamChat();
  expect(input).toHaveAttribute('contenteditable', 'true');
  const text = '/goal **draft** [IMAGE:aaaaaaaaaaaa] https://example.invalid';
  fireEvent.paste(input, { clipboardData: { getData: (type: string) => type === 'text/plain' ? text : '<img src="https://example.invalid">' } });
  expect(input).toHaveValue(text);
  expect(input.querySelector('[data-source]')).not.toBeNull();
  expect(input.querySelector('[data-mark],img,a')).toBeNull();
  expect(fireEvent.drop(input, { dataTransfer: { files: [], types: ['text/html'] } })).toBe(false);
});

it('restores a selected person on keyboard undo after a plain paste', async () => {
  const server = gateway(({ params }) => params.action === 'list' ? { spaces: [scope] }
    : params.action === 'write' ? { id: 1 } : chatPage([]));
  const input = await openTeamChat();
  fireEvent.change(input, { target: { value: '@' } });
  fireEvent.click(screen.getByRole('option', { name: people[0].name }));
  fireEvent.keyDown(input, { key: 'a', ctrlKey: true });
  fireEvent.paste(input, { clipboardData: { getData: () => 'replacement' } });
  expect(input).toHaveValue('replacement');
  fireEvent.keyDown(input, { key: 'z', ctrlKey: true });
  click('Send message');
  await act(async () => {});
  expect(server.to('identityChat').find(call => call.params.action === 'write')?.body)
    .toMatchObject({ mentions: [people[0].id] });
});

it('undoes and redoes the mention completion as one edit with its identity', async () => {
  const server = gateway(({ params }) => params.action === 'list' ? { spaces: [scope] }
    : params.action === 'write' ? { id: 1 } : chatPage([]));
  const input = await openTeamChat();
  fireEvent.change(input, { target: { value: 'Notes @' } });
  fireEvent.keyDown(input, { key: 'Enter' });
  expect(input).toHaveValue(`Notes @${people[0].name} `);
  fireEvent.keyDown(input, { key: 'z', ctrlKey: true });
  expect(input).toHaveValue('Notes @');
  fireEvent.keyDown(input, { key: 'z', ctrlKey: true, shiftKey: true });
  expect(input).toHaveValue(`Notes @${people[0].name} `);
  click('Send message');
  await act(async () => {});
  expect(server.to('identityChat').find(call => call.params.action === 'write')?.body)
    .toMatchObject({ mentions: [people[0].id] });
});

it('undoes addressing even if completion did not change the draft text', async () => {
  const server = gateway(({ params }) => params.action === 'list' ? { spaces: [scope] }
    : params.action === 'write' ? { id: 1 } : chatPage([]));
  const input = await openTeamChat();
  const value = `@${people[0].name} `;
  fireEvent.change(input, { target: { value, selectionStart: 2, selectionEnd: 2 } });
  fireEvent.keyDown(input, { key: 'Enter' });
  expect(input).toHaveValue(value);
  fireEvent.keyDown(input, { key: 'z', ctrlKey: true });
  expect(input).toHaveValue(value);
  click('Send message');
  await act(async () => {});
  expect(server.to('identityChat').find(call => call.params.action === 'write')?.body)
    .toMatchObject({ mentions: [] });
});

it.each([false, true])('tracks an identical paste over a recipient as a separate step (redo: %s)', async redo => {
  const server = gateway(({ params }) => params.action === 'list' ? { spaces: [scope] }
    : params.action === 'write' ? { id: 1 } : chatPage([]));
  const input = await openTeamChat();
  fireEvent.change(input, { target: { value: '@' } });
  fireEvent.keyDown(input, { key: 'Enter' });
  const label = `@${people[0].name} `;
  (input as ComposerEditorElement).setSelectionRange(0, label.length);
  fireEvent.paste(input, { clipboardData: { getData: () => label } });
  fireEvent.keyDown(input, { key: 'z', ctrlKey: true });
  if (redo) fireEvent.keyDown(input, { key: 'z', ctrlKey: true, shiftKey: true });
  expect(input).toHaveValue(label);
  click('Send message');
  await act(async () => {});
  expect(server.to('identityChat').find(call => call.params.action === 'write')?.body)
    .toMatchObject({ mentions: redo ? [] : [people[0].id] });
});

it('mentions a current room participant from People without sending or opening a session', async () => {
  const server = gateway(({ params }) => params.action === 'list' ? { spaces: [scope] }
    : params.action === 'write' ? { id: 1 } : chatPage([]));
  const input = await openTeamChat();
  fireEvent.change(input, { target: { value: 'Notes' } });
  click('Right sidebar');
  const panel = screen.getByRole('complementary', { name: 'Space sidebar' });
  expect(within(panel).getAllByRole('tab').map(tab => tab.textContent)).toEqual(['People', 'Sessions']);
  for (const tab of within(panel).getAllByRole('tab')) expect(tab.querySelector('svg')).not.toBeNull();
  expect(within(panel).getByRole('tab', { name: 'People' })).toHaveFocus();
  expect(within(panel).queryByRole('button', { name: `Mention ${people[1].name}` })).toBeNull();
  click(`Mention ${people[0].name}`);
  expect(input).toHaveFocus();
  expect(input).toHaveValue(`Notes @${people[0].name} `);
  expect(panel).not.toBeInTheDocument();
  expect(server.to('identityChat').some(call => ['write', 'sessions'].includes(call.params.action))).toBe(false);
  click('Send message');
  await act(async () => {});
  expect(server.to('identityChat').find(call => call.params.action === 'write')?.body)
    .toMatchObject({ mentions: [people[0].id] });
});

it('keeps People read-only, restores focus on Escape and clears the roster on refusal', async () => {
  let denied = false;
  gateway(() => denied ? reply(403, {}) : chatPage([]));
  render(<SpaceConversation space={reader} />);
  await screen.findByText('No messages in this chat.');
  click('Right sidebar');
  const panel = screen.getByRole('complementary', { name: 'Space sidebar' });
  expect(within(panel).getByText(people[0].name)).toBeVisible();
  expect(screen.getByRole('region', { name: 'Transcript' }).closest('[data-conversation]')).toHaveAttribute('inert');
  expect(within(panel).queryByRole('button', { name: /^Mention/ })).toBeNull();
  fireEvent.keyDown(within(panel).getByRole('tab', { name: 'People' }), { key: 'Escape' });
  expect(button('Right sidebar')).toHaveFocus();
  click('Right sidebar');
  denied = true;
  fireEvent(window, new Event('online'));
  await screen.findByText('Could not load this chat.');
  expect(screen.queryByText(people[0].name)).toBeNull();
  expect(button('Right sidebar')).toBeDisabled();
});

// Production transcript and signed transport. Please keep these regression tests.
it('shows a Space as a transcript without loading pictures from another person', async () => {
  gateway(({ params }) => params.action === 'list' ? { spaces: [scope] }
    : chatPage([{ ...older, text: '**Hello** ![tracker](https://example.invalid/pixel)' }]));
  await openTeamChat();
  expect(screen.queryByRole('dialog')).toBeNull();
  const feed = screen.getByRole('region', { name: 'Transcript' });
  const row = feed.querySelector('[data-transcript-message]');
  expect(row?.querySelector('[data-message-author]')).toHaveTextContent('Alice');
  expect(row?.querySelector('strong')).toHaveTextContent('Hello');
  expect(feed.querySelector('img')).toBeNull();
});

it('keeps text through an outage but clears it on a refusal', async () => {
  let status = 200;
  const server = gateway(({ params }) => params.action === 'list' ? (status === 503 ? reply(503) : { spaces: [scope] })
    : status === 200 ? chatPage([{ ...older, text: 'Private note' }]) : reply(status));
  server.answer({ identitySession: () => new Promise<Response>(() => {}) });
  const box = await openTeamChat();
  fireEvent.change(box, { target: { value: 'Draft' } });
  status = 503;
  fireEvent(window, new Event('online'));
  expect(await screen.findByText('Could not refresh chat.')).toBeVisible();
  expect(screen.getByText('Private note')).toBeVisible();
  expect(button('Send message')).toBeDisabled();
  status = 408;
  fireEvent(window, new Event('focus'));
  await vi.waitFor(() => expect(screen.getByRole('list')).toHaveAttribute('aria-busy', 'false'));
  expect(screen.getByText('Private note')).toBeVisible();
  status = 403;
  fireEvent(window, new Event('focus'));
  expect(await screen.findByText('Could not load this chat.')).toBeVisible();
  expect(screen.queryByText('Private note')).toBeNull();
});

// Production paginated refresh. Please keep this re-admission regression.
it('drops the old audience before the second page can fail', async () => {
  let changed = false;
  gateway(({ params, body }) => {
    if (params.action === 'list') return { spaces: [scope] };
    if ((body as { after?: number }).after) return changed ? reply(503) : chatPage([{ ...sender, text: 'Old note' }]);
    return { ...chatPage([{ ...older, text: 'First' }], true), audience: changed ? 'new' : 'reviewed' };
  });
  await openTeamChat();
  click('Load more messages');
  await screen.findByText('Old note');
  changed = true;
  fireEvent(window, new Event('focus'));
  expect(await screen.findByText('Could not load this chat.')).toBeVisible();
  expect(screen.queryByText('Old note')).toBeNull();
});

// Production renewal. Keep the draft while the browser replaces a dead login.
it('keeps the active room and draft after a successful list renewal', async () => {
  const server = gateway(({ params }) => params.action === 'list' ? { spaces: [scope] } : chatPage([{ ...older, text: 'Old private text' }]));
  const box = await openTeamChat();
  fireEvent.change(box, { target: { value: 'Unsent' } });
  offered = `Vis-Identity ${'ab'.repeat(32)}.${'12'.repeat(64)}`;
  let renewed = false;
  server.answer({
    identitySession: () => reply(403),
    identityChat: ({ params, headers }) => {
      if (params.action !== 'list') return reply(503);
      if (headers.get('authorization') !== offered) return reply(403);
      renewed = true;
      return { spaces: [scope] };
    },
  });
  fireEvent(window, new Event('online'));
  await vi.waitFor(() => expect(renewed).toBe(true));
  expect(screen.getByRole('textbox', { name: 'Message' })).toHaveValue('Unsent');
  expect(screen.queryByText('Old private text')).toBeNull();
});

// Production paginated transport. Do not mix pages across login renewal.
it('reads the first page again after a later page needs a new login', async () => {
  const server = gateway(({ params }) => params.action === 'list' ? { spaces: [scope] }
    : chatPage([{ ...older, file }], true));
  await openTeamChat();
  offered = `Vis-Identity ${'ab'.repeat(32)}.${'12'.repeat(64)}`;
  server.answer({
    identitySession: () => reply(403),
    identityChat: ({ body, headers }) => {
      const fresh = headers.get('authorization') === offered;
      if (!(body as { after?: number }).after) return chatPage([fresh ? older : { ...older, file }], true);
      return fresh ? chatPage([{ ...sender, text: 'Latest' }]) : reply(403);
    },
  });
  click('Load more messages');
  await screen.findByText('Latest');
  expect(screen.queryByRole('button', { name: 'Download memo.txt' })).toBeNull();
  expect(screen.getByText('File withdrawn')).toBeVisible();
});

// Production write refusal. Keep the draft, never the old transcript.
it('clears history if a refused write is followed by an outage', async () => {
  let refused = false;
  const server = gateway(({ params }) => {
    if (params.action === 'list') return { spaces: [scope] };
    if (params.action === 'write') { refused = true; return reply(403); }
    return refused ? reply(503) : chatPage([{ ...older, text: 'Old message' }]);
  });
  server.answer({ identitySession: { human: [] } });
  const input = await openTeamChat();
  fireEvent.change(input, { target: { value: 'Draft' } });
  click('Send message');
  await screen.findByText(/The message was refused/);
  expect(screen.queryByText('Old message')).toBeNull();
  expect(input).toHaveValue('Draft');
});

// Production shared Markdown. Keep session-only fences readable as code.
it('shows a document fence as text when there is no session attachment', async () => {
  gateway(({ params }) => params.action === 'list' ? { spaces: [scope] }
    : chatPage([{ ...older, text: '```vis-doc\nShared words\n```' }]));
  await openTeamChat();
  expect(screen.getByRole('region', { name: 'Transcript' })).toHaveTextContent('Shared words');
});

// A new login must not replay the failed withdrawal, even if its preview closed.
it('does not replay a refused withdrawal after replacing an expired login', async () => {
  const server = gateway(({ params }) => params.action === 'list' ? { spaces: [scope] } : chatPage([{ ...sender, file }]));
  await openTeamChat();
  click('Withdraw…');
  offered = `Vis-Identity ${'ab'.repeat(32)}.${'12'.repeat(64)}`;
  server.answer({
    identitySession: () => reply(403),
    identityChat: ({ params, headers }) => {
      if (headers.get('authorization') !== offered) return reply(403);
      if (params.action === 'withdraw') return { withdrawn: true };
      return chatPage([deleted]);
    },
  });
  click('Withdraw for everyone');
  expect(await screen.findByText(/The file may still be shared/)).toBeVisible();
  expect(server.to('identityChat').filter(call => call.params.action === 'withdraw').map(call => call.headers.get('authorization')))
    .toEqual([credential]);
});

// Production paginated refresh. Withdrawal must not wait for the next page.
it('removes a preview before a later history page finishes', async () => {
  let removed = false;
  gateway(({ params, body }) => {
    if (params.action === 'list') return { spaces: [scope] };
    if (params.action === 'open') return { data: btoa('Contents') };
    if ((body as { after?: number }).after) return removed ? new Promise<Response>(() => {}) : chatPage([sender]);
    return chatPage([removed ? older : { ...older, file }], true);
  });
  await openTeamChat();
  click('Load more messages');
  await screen.findByText('Bob');
  click('Preview memo.txt');
  await screen.findByText('Contents');
  removed = true;
  fireEvent(window, new Event('focus'));
  await vi.waitFor(() => expect(screen.queryByText('Contents')).toBeNull());
});

// Production refusal can unmount the file row. Keep its failure visible.
it('reports an unconfirmed withdrawal outside the removed preview', async () => {
  const server = gateway(({ params }) => {
    if (params.action === 'list') return { spaces: [scope] };
    if (params.action === 'withdraw') return reply(403);
    return chatPage([{ ...sender, file }]);
  });
  server.answer({ identitySession: { human: [] } });
  await openTeamChat();
  click('Withdraw…');
  click('Withdraw for everyone');
  expect(await screen.findByText(/The file may still be shared/)).toBeVisible();
  expect(screen.queryByText(file.name)).toBeNull();
});

// Production history. Please keep this race with a confirmed withdrawal.
it('aborts the older history before rendering the confirmed withdrawal', async () => {
  let reading: AbortSignal | null | undefined;
  let reads = 0;
  gateway(({ params, init }) => {
    if (params.action === 'list') return { spaces: [scope] };
    if (params.action === 'withdraw') return { withdrawn: true };
    if (++reads === 1) return chatPage([{ ...sender, file }]);
    if (reads === 2) reading = init.signal;
    return new Promise<Response>(() => {});
  });
  await openTeamChat();
  fireEvent(window, new Event('focus'));
  await vi.waitFor(() => expect(reading?.aborted).toBe(false));
  click('Withdraw…');
  let atRemoval: boolean | undefined;
  const observer = new MutationObserver(() => {
    if (screen.queryByText('File withdrawn')) atRemoval ??= reading?.aborted;
  });
  observer.observe(document.body, { childList: true, subtree: true });
  try {
    click('Withdraw for everyone');
    await screen.findByText('File withdrawn');
    expect(atRemoval).toBe(true);
  } finally { observer.disconnect(); }
});

// Production room list. Please keep names private during renewal.
it('hides room names while renewing a refused list', async () => {
  const server = gateway(() => ({ spaces: [scope] }));
  render(<RoomList />);
  await screen.findByRole('button', { name: 'Team room' });
  server.answer({ identitySession: () => new Promise<Response>(() => {}), identityChat: () => reply(403) });
  fireEvent(window, new Event('online'));
  await act(async () => {});
  expect(screen.queryByText('Team room')).toBeNull();
});

// Production file access. Please keep this local logout check.
it('clears the transcript when local login disappears before download', async () => {
  gateway(({ params }) => params.action === 'list' ? { spaces: [scope] } : chatPage([{ ...sender, file }]));
  await openTeamChat();
  localStorage.clear();
  click('Download memo.txt');
  await act(async () => {});
  expect(screen.queryByRole('button', { name: 'Download memo.txt' })).toBeNull();
});

it('keeps the end visible as the composer grows, but leaves a reader in history', async () => {
  const resize = new Map<Element, () => void>();
  vi.stubGlobal('ResizeObserver', class {
    private callback: () => void;
    constructor(callback: () => void) { this.callback = callback; }
    observe(node: Element) { resize.set(node, this.callback); }
    disconnect() { resize.clear(); }
  });
  try {
    gateway(({ params }) => params.action === 'list' ? { spaces: [scope] } : chatPage([older, sender]));
    await openTeamChat();
    const view = screen.getByRole('region', { name: 'Transcript' });
    let height = 400;
    Object.defineProperties(view, { scrollHeight: { value: 1000 }, clientHeight: { get: () => height } });
    view.scrollTop = 600;
    fireEvent.scroll(view);
    height = 250;
    act(() => resize.get(view)?.());
    expect(view.scrollTop).toBe(750);
    // WebKit can deliver the previous correction after the keyboard has resized the view.
    height = 220;
    fireEvent.scroll(view);
    act(() => resize.get(view)?.());
    expect(view.scrollTop).toBe(780);
    view.scrollTop = 280;
    fireEvent.scroll(view);
    height = 200;
    act(() => resize.get(view)?.());
    expect(view.scrollTop).toBe(280);
  } finally { vi.unstubAllGlobals(); }
});

it('keeps focus on the room heading but closes session controls on access renewal', async () => {
  gateway(({ params }) => params.action === 'sessions' ? { sessions: [], audience: 'reviewed' } : chatPage([sender]));
  const panel = render(<SpaceConversation space={scope} />);
  const heading = screen.getByRole('heading', { name: scope.name });
  await screen.findByText(sender.sender);
  openSessions();
  expect(screen.getByRole('region', { name: 'Session sharing' })).toBeVisible();
  heading.focus();
  panel.rerender(<SpaceConversation space={scope} generation={1} />);
  await screen.findByText(sender.sender);
  expect(screen.getByRole('heading', { name: scope.name })).toHaveFocus();
  expect(screen.queryByRole('region', { name: 'Session sharing' })).toBeNull();
});

// Production transcript. Please keep manual pagination at the reading position.
it('does not jump over the next page when loading it manually', async () => {
  gateway(({ params, body }) => params.action === 'list' ? { spaces: [scope] }
    : (body as { after?: number }).after ? chatPage([sender]) : chatPage([older], true));
  await openTeamChat();
  const view = screen.getByRole('region', { name: 'Transcript' });
  Object.defineProperty(view, 'scrollHeight', { value: 1000 });
  view.scrollTop = 300;
  click('Load more messages');
  await screen.findByText('Bob');
  expect(view.scrollTop).toBe(300);
});

// Production reconnect. Please keep this hung renewal case.
it('replaces a stalled list probe on reconnect without losing the draft', async () => {
  const server = gateway(({ params }) => params.action === 'list' ? { spaces: [scope] } : chatPage([]));
  const input = await openTeamChat();
  fireEvent.change(input, { target: { value: 'Draft' } });
  server.answer({ identitySession: () => new Promise<Response>(() => {}), identityChat: () => reply(403) });
  fireEvent(window, new Event('online'));
  await screen.findByText('Checking access…');
  server.answer({ identityChat: ({ params }) => params.action === 'list' ? { spaces: [scope] } : chatPage([]) });
  fireEvent(window, new Event('online'));
  await screen.findByText('Team room');
  expect(input).toHaveValue('Draft');
});

// Production composer. A pasted replacement is not a chosen person.
it('drops an ID when deletion joins parts of two labels', async () => {
  const server = gateway(({ params }) => {
    if (params.action === 'list') return { spaces: [scope] };
    if (params.action === 'write') return { id: 1 };
    return chatPage([]);
  });
  const input = await openTeamChat();
  fireEvent.change(input, { target: { value: '@' } });
  fireEvent.click(screen.getByRole('option', { name: 'Alice' }));
  fireEvent.input(input, { inputType: 'insertText', target: { value: '@Alice @Alice' } });
  fireEvent.input(input, { inputType: 'deleteContentBackward', target: { value: '@Alice', selectionStart: 1, selectionEnd: 1 } });
  click('Send message');
  await act(async () => {});
  expect(server.to('identityChat').find(call => call.params.action === 'write')?.body).toMatchObject({ mentions: [] });
});

it.each([false, true])('respects paste over a mention and undo (%s)', async undoPaste => {
  const server = gateway(({ params }) => {
    if (params.action === 'list') return { spaces: [scope] };
    if (params.action === 'write') return { id: 1 };
    return chatPage([]);
  });
  const input = await openTeamChat();
  fireEvent.change(input, { target: { value: '@' } });
  fireEvent.click(screen.getByRole('option', { name: 'Alice' }));
  (input as ComposerEditorElement).setSelectionRange(0, 7);
  fireEvent.paste(input, { clipboardData: { getData: () => '@Alice' } });
  fireEvent.input(input, { inputType: 'insertFromPaste', target: { value: '@Alice' } });
  if (undoPaste) fireEvent.input(input, { inputType: 'historyUndo', target: { value: '@Alice ' } });
  click('Send message');
  await act(async () => {});
  expect(server.to('identityChat').find(call => call.params.action === 'write')?.body)
    .toMatchObject({ mentions: undoPaste ? ['alice'] : [] });
});

// Production composer. Please keep pasted text distinct from a selection.
it.each([false, true])('tracks the original mention across identical edits (undo: %s)', async restore => {
  const server = gateway(({ params }) => {
    if (params.action === 'list') return { spaces: [scope] };
    if (params.action === 'write') return { id: 1 };
    return chatPage([]);
  });
  const input = await openTeamChat();
  fireEvent.change(input, { target: { value: '@' } });
  fireEvent.click(screen.getByRole('option', { name: 'Alice' }));
  fireEvent.input(input, { inputType: 'insertFromPaste', target: { value: '@Alice @Alice ', selectionStart: 7, selectionEnd: 7 } });
  fireEvent.input(input, { inputType: 'deleteContentBackward', target: { value: '@Alice ', selectionStart: 7, selectionEnd: 7 } });
  if (restore) {
    fireEvent.input(input, { inputType: 'historyUndo', target: { value: '@Alice @Alice ' } });
    fireEvent.input(input, { inputType: 'historyUndo', target: { value: '@Alice ' } });
  }
  click('Send message');
  await act(async () => {});
  expect(server.to('identityChat').find(call => call.params.action === 'write')?.body).toMatchObject({ mentions: restore ? ['alice'] : [] });
});

// Production composer. Keep replacement text separate from a selected mention.
it('drops the ID when a replacement overwrites the selected label', async () => {
  const server = gateway(({ params }) => {
    if (params.action === 'list') return { spaces: [scope] };
    if (params.action === 'write') return { id: 1 };
    return chatPage([]);
  });
  const input = await openTeamChat();
  fireEvent.change(input, { target: { value: '@' } });
  fireEvent.click(screen.getByRole('option', { name: 'Alice' }));
  (input as ComposerEditorElement).setSelectionRange(0, 7);
  fireEvent(input, new InputEvent('beforeinput', { bubbles: true, inputType: 'insertReplacementText', data: '@Alice!' }));
  fireEvent.input(input, { inputType: 'insertReplacementText', data: '@Alice!', target: { value: '@Alice!' } });
  click('Send message');
  await act(async () => {});
  expect(server.to('identityChat').find(call => call.params.action === 'write')?.body).toMatchObject({ mentions: [] });
});

// Production rendering. Please keep Markdown in participant labels literal.
it('shows a mention as the exact participant label, not a Markdown link', async () => {
  const name = '[Alice](https://example.com)';
  gateway(({ params }) => params.action === 'list' ? { spaces: [scope] }
    : chatPage([{ ...sender, text: `Hello @${name}`, mentions: [name] }]));
  await openTeamChat();
  expect(screen.getByText(`@${name}`, { selector: 'bdi' })).toBeVisible();
  expect(screen.queryByRole('link')).toBeNull();
});

it('preserves Markdown outside a selected mention', async () => {
  gateway(({ params }) => params.action === 'list' ? { spaces: [scope] }
    : chatPage([{ ...sender, text: '**Release ready** @Alice', mentions: ['Alice'] }]));
  await openTeamChat();
  expect(screen.getByText('Release ready', { selector: 'strong' })).toBeVisible();
});

it('keeps the recipient visible inside a Markdown destination', async () => {
  gateway(({ params }) => params.action === 'list' ? { spaces: [scope] }
    : chatPage([{ ...sender, text: '[docs](https://example.com/@Alice)', mentions: ['Alice'] }]));
  await openTeamChat();
  expect(screen.getByRole('region', { name: 'Transcript' })).toHaveTextContent('@Alice');
});

// Production composer. Please keep edited identifiers distinct from selected people.
it.each(['@Alice_Bob', 'Bob_@Alice', '@Alice.Bob', '@Alice@example.com'])('drops the selected ID after editing to %s', async value => {
  const server = gateway(({ params }) => {
    if (params.action === 'list') return { spaces: [scope] };
    if (params.action === 'write') return { id: 1 };
    return chatPage([]);
  });
  const input = await openTeamChat();
  fireEvent.change(input, { target: { value: '@' } });
  fireEvent.click(screen.getByRole('option', { name: 'Alice' }));
  fireEvent.change(input, { target: { value } });
  click('Send message');
  await act(async () => {});
  expect(server.to('identityChat').find(call => call.params.action === 'write')?.body).toMatchObject({ mentions: [] });
});

// Production composer. Please keep identical labels distinguishable.
it('disambiguates identical participant labels before selection', async () => {
  const server = gateway(({ params }) => {
    if (params.action === 'list') return { spaces: [scope] };
    if (params.action === 'write') return { id: 1 };
    return { ...chatPage([]), people: [...people, { id: 'alice2', name: 'Alice', mine: false }] };
  });
  const input = await openTeamChat();
  fireEvent.change(input, { target: { value: '@' } });
  fireEvent.click(screen.getByRole('option', { name: 'Alice · alice2' }));
  click('Send message');
  await act(async () => {});
  expect(server.to('identityChat').find(call => call.params.action === 'write')?.body)
    .toMatchObject({ text: '@Alice · alice2 ', mentions: ['alice2'] });
});

// Production composer. Please keep overlapping display names covered.
it('keeps the selected person when the following word completes another name', async () => {
  const server = gateway(({ params }) => {
    if (params.action === 'list') return { spaces: [scope] };
    if (params.action === 'write') return { id: 1 };
    return { ...chatPage([]), people: [...people, { id: 'alice2', name: 'Alice Lee', mine: false }] };
  });
  const input = await openTeamChat();
  fireEvent.change(input, { target: { value: '@' } });
  fireEvent.click(screen.getByRole('option', { name: 'Alice' }));
  fireEvent.change(input, { target: { value: '@Alice Lee', selectionStart: 2, selectionEnd: 2 } });
  fireEvent.click(screen.getByRole('option', { name: 'Alice' }));
  expect(input).toHaveValue('@Alice Lee');
  fireEvent.change(input, { target: { value: '@' } });
  fireEvent.click(screen.getByRole('option', { name: 'Alice Lee' }));
  fireEvent.change(input, { target: { value: '@' } });
  fireEvent.click(screen.getByRole('option', { name: 'Alice' }));
  fireEvent.change(input, { target: { value: '@Alice Lee' } });
  click('Send message');
  await act(async () => {});
  expect(server.to('identityChat').find(call => call.params.action === 'write')?.body)
    .toMatchObject({ mentions: ['alice'] });
});

it('sends only the longer mention when it replaces its prefix', async () => {
  const server = gateway(({ params }) => {
    if (params.action === 'list') return { spaces: [scope] };
    if (params.action === 'write') return { id: 1 };
    return { ...chatPage([]), people: [...people, { id: 'alice2', name: 'Alice Lee', mine: false }] };
  });
  const input = await openTeamChat();
  fireEvent.change(input, { target: { value: '@' } });
  fireEvent.click(screen.getByRole('option', { name: 'Alice' }));
  fireEvent.change(input, { target: { value: '@Alice!', selectionStart: 2, selectionEnd: 2 } });
  fireEvent.click(screen.getByRole('option', { name: 'Alice Lee' }));
  click('Send message');
  await act(async () => {});
  expect(server.to('identityChat').find(call => call.params.action === 'write')?.body)
    .toMatchObject({ text: '@Alice Lee!', mentions: ['alice2'] });
});

// Production Space composer. Please keep keyboard selection and removal covered.
it('suggests the whole room except me and sends only mentions left in the text', async () => {
  const server = gateway(({ params }) => {
    if (params.action === 'list') return { spaces: [scope] };
    if (params.action === 'write') return { id: 1 };
    return { ...chatPage([]), people: [...people, { id: 'eve', name: 'Eve Lee · 9876', mine: false }] };
  });
  const input = await openTeamChat();
  const type = (value: string) => fireEvent.change(input, { target: { value } });
  fireEvent.change(input, { target: { value: 'Hello @world', selectionStart: 7, selectionEnd: 7 } });
  fireEvent.click(screen.getByRole('option', { name: 'Alice' }));
  expect(input).toHaveValue('Hello @Alice world');
  fireEvent.change(input, { target: { value: '@Ali.com', selectionStart: 4, selectionEnd: 4 } });
  fireEvent.click(screen.getByRole('option', { name: 'Alice' }));
  expect(input).toHaveValue('@Alice .com');
  fireEvent.change(input, { target: { value: '@Alice!', selectionStart: 3, selectionEnd: 3 } });
  fireEvent.keyDown(input, { key: 'Enter' });
  expect(input).toHaveValue('@Alice!');
  fireEvent.change(input, { target: { value: '(@Alice)!', selectionStart: 2, selectionEnd: 2 } });
  fireEvent.click(screen.getByRole('option', { name: 'Eve Lee · 9876' }));
  expect(input).toHaveValue('(@Eve Lee · 9876)!');
  fireEvent.change(input, { target: { value: '@Alice!', selectionStart: 1, selectionEnd: 1 } });
  fireEvent.click(screen.getByRole('option', { name: 'Eve Lee · 9876' }));
  expect(input).toHaveValue('@Eve Lee · 9876!');
  type('@Eve L');
  expect(screen.getByRole('option', { name: 'Eve Lee · 9876' })).toBeVisible();
  type('me@example.org');
  expect(screen.queryByRole('listbox')).toBeNull();
  type('@');
  expect(screen.getAllByRole('option').map(row => row.textContent)).toEqual(['Alice', 'Eve Lee · 9876']);
  fireEvent.keyDown(input, { key: 'ArrowDown' });
  fireEvent.keyDown(input, { key: 'Enter' });
  expect(input).toHaveValue('@Eve Lee · 9876 ');
  type('@Eve Lee · 9876 @AL');
  expect(screen.getAllByRole('option')).toHaveLength(1);
  fireEvent.keyDown(input, { key: 'Enter' });
  type('@Alice ');
  type('Hey **@Alice ');
  type('Hey **@Alice**!');
  type('Hey ****!');
  fireEvent.input(input, { target: { value: 'Hey **@Alice**!' }, inputType: 'historyUndo' });
  click('Send message');
  await vi.waitFor(() => expect(server.to('identityChat').find(call => call.params.action === 'write')?.body)
    .toMatchObject({ text: 'Hey **@Alice**!', mentions: ['alice'] }));
});

const upload = { filename: 'plan.txt', media_type: 'text/plain', base64: 'SGVsbG8=' };
function attachPlan() {
  const file = new File(['Hello'], upload.filename, { type: upload.media_type });
  fireEvent.change(screen.getByLabelText('Choose attachment files'), { target: { files: [file] } });
  return screen.findByRole('button', { name: 'Remove plan.txt' });
}

it('sends only selected bytes to the chosen session and retries the exact same upload', async () => {
  let writes = 0;
  const server = gateway(({ params }) => {
    if (params.action === 'history') return sharingPage();
    if (params.action === 'sessions') return { sessions: [planner] };
    if (params.action === 'write') return ++writes === 1 ? reply(502, {}) : { id: 1 };
    throw new Error('Unexpected request');
  }, true);
  render(<SpaceConversation space={scope} />);
  const input = await screen.findByRole('textbox', { name: 'Message' });
  expect(screen.queryByText(/Visible to everyone in this Space/)).toBeNull();
  expect(screen.queryByRole('button', { name: /live voice/i })).toBeNull();
  const remove = await attachPlan();
  const label = screen.getByText(upload.filename);
  fireEvent.click(label);
  expect(label.closest('[data-slot="chip"]')).toContainElement(remove);
  expect(remove).toBeEnabled();
  fireEvent.change(input, { target: { value: '@Pl' } });
  fireEvent.click(await screen.findByRole('option', { name: 'Alice/Planner · Session' }));
  click('Send message');
  await screen.findByRole('button', { name: 'Retry message' });
  expect(button('Remove plan.txt')).toBeDisabled();
  click('Retry message');
  await vi.waitFor(() => expect(screen.queryByText(upload.filename)).toBeNull());
  const calls = server.to('identityChat').filter(call => call.params.action === 'write');
  expect(calls).toHaveLength(2);
  expect(calls[0].body).toMatchObject({ session: planner.session, revision: planner.revision, attachments: [upload] });
  expect(calls[1].body).toEqual(calls[0].body);
});

it('pastes files without invoking a session and allows removal before sending', async () => {
  const server = gateway(({ params }) => params.action === 'write' ? { id: 1 } : chatPage([]));
  render(<SpaceConversation space={scope} />);
  const input = await screen.findByRole('textbox', { name: 'Message' });
  fireEvent.click(await attachPlan());
  expect(button('Send message')).toBeDisabled();
  fireEvent.paste(input, { clipboardData: { files: [new File(['Hello'], upload.filename, { type: upload.media_type })] } });
  await screen.findByRole('button', { name: 'Remove plan.txt' });
  click('Send message');
  await vi.waitFor(() => expect(server.to('identityChat').find(call => call.params.action === 'write')?.body)
    .toEqual({ text: '', audience: 'reviewed', space: scope.id, mentions: [], request: expect.any(String), attachments: [upload] }));
});

it('keeps other messages visible when a saved file has an invisible name', async () => {
  gateway(() => chatPage([{ ...older, text: 'Earlier message' }, { ...sender, files: [{ ...file, name: '\ufeff' }] }]));
  render(<SpaceConversation space={scope} />);
  expect(await screen.findByText('Earlier message')).toBeVisible();
  expect(screen.getByText('Attachment')).toBeVisible();
});

it('keeps attachment history readable when a file caption contains only whitespace', async () => {
  gateway(() => chatPage([{ ...sender, text: '  \n', files: [file] }]));
  render(<SpaceConversation space={scope} />);
  expect(await screen.findByText(file.name)).toBeVisible();
  expect(button('Withdraw…')).toBeEnabled();
});

it('writes plain text with selected participants and reuses the request on an unknown outcome', async () => {
  let writes = 0;
  const server = gateway(({ params }) => {
    switch (params.action) {
      case 'list': return { spaces: [scope] };
      case 'history': return { people, audience: 'reviewed', more: false, messages: writes > 1
        ? [{ ...sender, text: '<b>Hi</b>\nBye', mentions: ['Alice (at send time)'] }] : [] };
      case 'write': return ++writes === 1 ? reply(502, {}) : { id: sender.id };
      default: throw new Error('Unexpected request');
    }
  });
  const input = await openTeamChat();
  fireEvent.change(input, { target: { value: '<b>Hi</b>\nBye @al' } });
  fireEvent.click(screen.getByRole('option', { name: 'Alice' }));
  click('Send message');
  expect(await screen.findByRole('alert')).toHaveTextContent('delivery is unknown');
  expect(input).toHaveAttribute('aria-disabled', 'true');
  click('Retry message');
  const line = await screen.findByText(/<b>Hi<\/b>/, { selector: 'p' });
  expect(line.closest('[data-transcript-message]')).toHaveTextContent('Bye');
  expect(screen.getByText('@Alice (at send time)')).toBeVisible();
  expect(screen.getByText('Bob')).toBeVisible();
  expect(screen.getByText('You')).toBeVisible();
  expect(screen.queryByText('File withdrawn')).toBeNull();
  const [first, retry] = server.to('identityChat').filter(call => call.params.action === 'write');
  expect(first?.body).toEqual({ space: 'team', text: '<b>Hi</b>\nBye @Alice ', mentions: ['alice'],
    audience: 'reviewed', request: expect.stringMatching(/^[\da-f-]{36}$/) });
  expect(retry?.body).toEqual(first?.body);
  expect(input).toHaveValue('');
});

it('blocks a draft on audience change until the new audience is reviewed, then allows no mentions', async () => {
  let changed = false;
  const server = gateway(({ params }) => {
    switch (params.action) {
      case 'list': return { spaces: [scope] };
      case 'history': return { people: changed ? [people[1], { id: 'eve', name: 'Eve', mine: false }] : people,
        audience: changed ? 'changed' : 'reviewed', more: false, messages: [] };
      case 'write': return { id: 2 };
      default: throw new Error('Unexpected request');
    }
  });
  const input = await openTeamChat();
  fireEvent.change(input, { target: { value: 'Hello @' } });
  fireEvent.click(screen.getByRole('option', { name: 'Alice' }));
  changed = true;
  fireEvent(window, new Event('online'));
  const transcript = within(screen.getByRole('region', { name: 'Transcript' }));
  expect(await transcript.findByRole('alert')).toHaveTextContent('The audience changed');
  expect(transcript.getByRole('status')).toHaveTextContent('Eve joined · 1 person left');
  expect(button('Send message')).toBeDisabled();
  expect(server.to('identityChat').some(call => call.params.action === 'write')).toBe(false);
  click('Use this audience');
  expect(button('Send message')).toBeDisabled();
  expect(input).toHaveValue('Hello @Alice ');
  fireEvent.change(input, { target: { value: 'Hello @' } });
  expect(screen.queryByRole('option', { name: 'Alice' })).toBeNull();
  expect(screen.getByRole('option', { name: 'Eve' })).toBeVisible();
  fireEvent.change(input, { target: { value: 'Hello' } });
  click('Send message');
  await act(async () => {});
  expect(server.to('identityChat').find(call => call.params.action === 'write')?.body)
    .toMatchObject({ space: 'team', text: 'Hello', mentions: [], audience: 'changed' });
});

it('limits messages to 4096 characters and keeps a refused draft for explicit review', async () => {
  let audience = 'reviewed';
  const server = gateway(({ params }) => {
    switch (params.action) {
      case 'list': return { spaces: [scope] };
      case 'history': return { ...chatPage([]), audience };
      case 'write':
        audience = 'changed';
        return reply(409, {});
      default: throw new Error('Unexpected request');
    }
  });
  const input = await openTeamChat();
  const longText = 'x'.repeat(4096);
  fireEvent.change(input, { target: { value: `${longText}x` } });
  expect(screen.getByRole('alert')).toHaveTextContent('characters');
  expect(button('Send message')).toBeDisabled();
  fireEvent.change(input, { target: { value: longText } });
  click('Send message');
  await vi.waitFor(() => expect(screen.getByRole('alert')).toHaveTextContent('The audience changed'));
  expect(input).toHaveValue(longText);
  expect(button('Send message')).toBeDisabled();
  expect(screen.queryByRole('button', { name: 'Retry message' })).toBeNull();
  expect(server.to('identityChat').filter(call => call.params.action === 'write').map(call => call.body))
    .toEqual([expect.objectContaining({ text: longText, audience: 'reviewed' })]);
});

it('never sends a chat request without a signed-in identity', async () => {
  localStorage.removeItem(PIN);
  const server = gateway(() => { throw new Error('Unexpected request'); });
  await expect(listSharedSpaces(new AbortController().signal)).rejects.toThrow();
  expect(server.to('identityChat')).toHaveLength(0);
});
