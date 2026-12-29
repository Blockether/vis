// @vitest-environment jsdom
// @vitest-environment-options {"url":"https://demo.invalid/"}

import { useState } from 'react';
import { act, fireEvent, render, screen, within } from '@testing-library/react';
import { afterEach, beforeEach, expect, it, vi } from 'vitest';
import { PIN, READER, ROLE } from '../lib/identity-transport';
import { mockGateway, reply, type GatewayCall } from '../test-gateway';

let GatewayClient: typeof import('../lib/gateway').GatewayClient;
let listSharedSpaces: typeof import('../lib/identity-chat').listSharedSpaces;
let SessionAttachments: typeof import('./SessionAttachments').SessionAttachments;
let OpenSharedSpace: typeof import('./pending-space-share').OpenSharedSpace;
let SpaceConversation: typeof import('./SharedSpaceChat').SpaceConversation;
let useSharedSpaces: typeof import('../lib/use-shared-spaces').useSharedSpaces;

// Exercise the production list hook and transcript together. App.sharedSpaces covers navigation.
function RoomList() {
  const [id, select] = useState<string>();
  const { spaces, refresh, checking, generation } = useSharedSpaces(true, Boolean(id));
  const room = Array.isArray(spaces) && spaces.find(item => item.id === id);
  if (room) return <SpaceConversation key={room.id} space={room} checking={checking} retryAccess={refresh} generation={generation} />;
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

beforeEach(async () => {
  // A new tab has no cached login or channel from the previous test.
  vi.resetModules();
  [{ GatewayClient }, { listSharedSpaces }, { SessionAttachments }, { SpaceConversation }, { OpenSharedSpace }, { useSharedSpaces }] = await Promise.all([
    import('../lib/gateway'), import('../lib/identity-chat'), import('./SessionAttachments'), import('./SharedSpaceChat'), import('./pending-space-share'), import('../lib/use-shared-spaces'),
  ]);
  offered = credential;
  // The other signed-in browser tab hands over its current login. No keys or own modules are mocked.
  vi.stubGlobal('BroadcastChannel', class {
    onmessage?: (event: { data: unknown }) => void;
    postMessage(data: object) {
      if ('dead' in data) queueMicrotask(() => this.onmessage?.({ data: { bearer: offered, since: Date.now() } }));
    }
  });
  localStorage.setItem(PIN, 'cd'.repeat(32));
  localStorage.setItem(ROLE, 'member');
});
afterEach(() => { vi.unstubAllEnvs(); vi.unstubAllGlobals(); vi.restoreAllMocks(); localStorage.clear(); });

function gateway(chat: (call: GatewayCall) => unknown) {
  return mockGateway({
    identitySigner: new Response(new Uint8Array([0, 97, 115, 109, 1, 0, 0, 0])),
    identityChat: call => {
      expect(call.origin).toBe(location.origin);
      expect(call.headers.get('authorization')).toBe(credential);
      expect(call.headers.get('content-type')).toBe('application/json');
      expect(call.init).toMatchObject({ credentials: 'omit', redirect: 'error', mode: 'same-origin', cache: 'no-store' });
      return chat(call);
    },
    transcript: { offset: 0, total: 1, turns: [{ turn_id: 'failed-turn', status: 'failed', attachments: [
      { id: 'stored-file', source: 'user', filename: file.name, size: file.size, media_type: file.media_type },
    ] }] },
  });
}

it('keeps My sessions visible but disabled while checking access', () => {
  const load = vi.fn();
  render(<SpaceConversation space={scope} checking shortcuts={{ load, open: vi.fn() }} />);
  expect(screen.getByRole('button', { name: 'My sessions' })).toBeDisabled();
  expect(screen.queryByRole('region', { name: 'Private shortcuts' })).toBeNull();
  expect(load).not.toHaveBeenCalled();
});

const agentRoom = { ...scope, id: `space:${'a'.repeat(32)}` };
it('refreshes agent choices on Send acceptance and login rotation without replaying the decision', async () => {
  vi.stubEnv('VITE_VIS_SPACE_AGENTS', '1');
  const audience = '1'.repeat(64);
  const human = '2'.repeat(64);
  const handle = '3'.repeat(64);
  const row = { human, alias: 'Planner', ticket: '4'.repeat(64), kind: 'invited' };
  const offer = { space: agentRoom.id, scope: '5'.repeat(64), agent: '6'.repeat(64), audience: [human, handle] };
  const history = { ...chatPage([]), audience, people: [{ id: human, name: 'Alice', mine: false }, people[1]] };
  gateway(() => history);
  const ordinary = fetch;
  const calls: string[] = [];
  let granted = false;
  vi.stubGlobal('fetch', async (input: RequestInfo | URL, init?: RequestInit) => {
    const path = String(input);
    if (!path.startsWith('/v1/identity/agents/')) return ordinary(input, init);
    const action = path.slice(path.lastIndexOf('/') + 1);
    calls.push(action);
    if (action === 'catalog') return Response.json({ audience, own: [], peers: granted ? [handle] : [] });
    if (action === 'access') return Response.json({ audience, rows: granted ? [] : [row] });
    if (action === 'accept') {
      granted = true;
      return Response.json({ accepted: true });
    }
    if (action === 'discover') {
      offer.scope = String(calls.filter(item => item === 'discover').length).repeat(64);
      return Response.json({ audience, alias: row.alias, human, offer });
    }
    if (action === 'ask') {
      expect(init?.body).toBe(JSON.stringify({ scope: offer.scope, space: offer.space, agent: offer.agent,
        question: calls.filter(item => item === 'ask').length === 1 ? 'First' : 'Second' }));
      return Response.json({ space: offer.space, scope: offer.scope, accepted: true });
    }
    throw new Error('Unplanned action');
  });
  render(<SpaceConversation space={agentRoom} shortcuts={{ load: async () => [], open: vi.fn() }} />);
  await vi.waitFor(() => expect(calls).toContain('catalog'));
  click('My sessions');
  fireEvent.click(await screen.findByRole('button', { name: 'Accept Send for @Alice/Planner' }));
  await vi.waitFor(() => expect(calls).toContain('discover'));
  const editor = screen.getByRole('textbox', { name: 'Message' });
  fireEvent.change(editor, { target: { value: '@Alice/' } });
  expect(await screen.findByRole('option', { name: 'Alice/Planner · Agent' })).toBeVisible();
  offered = `Vis-Identity ${'ab'.repeat(32)}.${'cd'.repeat(64)}`;
  await act(async () => { await (await import('../lib/identity-transport')).identityLogin(credential, true); });
  await vi.waitFor(() => expect(calls.filter(action => action === 'discover')).toHaveLength(2));
  for (const question of ['First', 'Second']) {
    const message = screen.getByRole('textbox', { name: 'Message' });
    fireEvent.change(message, { target: { value: question === 'First' ? '@Alice/P' : '@Alice/Pl' } });
    fireEvent.click(await screen.findByRole('option', { name: 'Alice/Planner · Agent' }));
    fireEvent.change(screen.getByRole('textbox', { name: 'Question for @Alice/Planner' }), { target: { value: question } });
    click('Send question');
    await screen.findByText('Question accepted.');
    click('Back to chat');
  }
  expect(calls.filter(action => action === 'ask')).toHaveLength(2);
  expect(calls.filter(action => action === 'accept')).toHaveLength(1);
});

function agentHost() {
  const binding = { space: agentRoom.id, scope: '1'.repeat(64), agent: '2'.repeat(64), audience: ['3'.repeat(64), '4'.repeat(64)] };
  const pin = { role: 'member', binding, frame: binding } as const;
  const ask = vi.fn(async () => ({ scope: binding.scope, space: binding.space, accepted: true }));
  const listeners = new Set<() => void>();
  let valid = true;
  const subscribe = (fn: () => void) => { listeners.add(fn); return () => { listeners.delete(fn); }; };
  const channel = { current: () => valid ? pin : null, subscribe, ask, read: vi.fn() };
  let attached = false;
  const change = vi.fn(async () => { attached = !attached; });
  const list = vi.fn(async () => [{ session, alias: 'Research', attached, change }]);
  const roster = { space: agentRoom.id, audience: 'reviewed', list,
    agents: [{ person: 'alice', alias: 'Planner', channel, pin }] };
  const agents = { current: () => valid ? roster : null, subscribe };
  return { agents, ask, list, change, binding, revoke() { valid = false; listeners.forEach(fn => fn()); } };
}

it('finishes loading member sessions before asking for agent access', async () => {
  const host = agentHost();
  gateway(() => chatPage([]));
  const load = async () => {
    await new Promise(resolve => setTimeout(resolve, 40));
    expect(host.list).not.toHaveBeenCalled();
    return [{ id: session, title: 'Private draft' }];
  };
  render(<SpaceConversation space={agentRoom} agents={host.agents} shortcuts={{ load, open: vi.fn() }} />);
  click('My sessions');
  expect(await screen.findByRole('button', { name: 'Attach Private draft' })).toBeVisible();
  expect(host.list).toHaveBeenCalledOnce();
});

it('attaches and detaches only the reviewed agent and never publishes the private title', async () => {
  const host = agentHost();
  const server = gateway(() => chatPage([]));
  const open = vi.fn();
  render(<SpaceConversation space={agentRoom} agents={host.agents} shortcuts={{ load: async () => [{ id: session, title: 'Private draft' }], open }} />);
  click('My sessions');
  fireEvent.click(await screen.findByRole('button', { name: 'Attach Private draft' }));
  expect(screen.getByText('@Bob/Research')).toBeVisible();
  await screen.findByRole('button', { name: 'Detach Private draft' });
  click('Open Private draft');
  expect(open).toHaveBeenCalledWith(session);
  click('Detach Private draft');
  await screen.findByRole('button', { name: 'Attach Private draft' });
  expect(host.change).toHaveBeenCalledTimes(2);
  expect(server.to('identityChat').map(c => c.params.action)).toEqual(['history']);
});

it('updates an open My sessions panel when the directory arrives late', async () => {
  gateway(() => chatPage([]));
  const host = agentHost();
  const shortcuts = { load: async () => [{ id: session, title: 'Private draft' }], open: vi.fn() };
  const view = render(<SpaceConversation space={agentRoom} shortcuts={shortcuts} />);
  click('My sessions');
  await screen.findByRole('button', { name: 'Open Private draft' });
  expect(host.list).not.toHaveBeenCalled();
  view.rerender(<SpaceConversation space={agentRoom} agents={host.agents} shortcuts={shortcuts} />);
  expect(await screen.findByRole('button', { name: 'Attach Private draft' })).toBeVisible();
  expect(host.list).toHaveBeenCalledOnce();
  expect(host.change).not.toHaveBeenCalled();
});

it('accepts Send explicitly without attaching or posting to chat', async () => {
  const host = agentHost();
  const original = host.agents.current();
  const decide = vi.fn(async () => {});
  const access = vi.fn(async () => [{ alias: 'Planner', human: 'alice', kind: 'invited' as const, decide }]);
  if (!original) throw new Error('Missing host');
  const roster = { ...original, access };
  const agents = { ...host.agents, current: () => roster };
  const server = gateway(() => chatPage([]));
  render(<SpaceConversation space={agentRoom} agents={agents} shortcuts={{ load: async () => [], open: vi.fn() }} />);
  click('My sessions');
  const accept = await screen.findByRole('button', { name: 'Accept Send for @Alice/Planner' });
  expect(decide).not.toHaveBeenCalled();
  fireEvent.click(accept);
  await vi.waitFor(() => expect(decide).toHaveBeenCalledWith('accept', expect.any(AbortSignal)));
  expect(host.change).not.toHaveBeenCalled();
  expect(server.to('identityChat').map(c => c.params.action)).toEqual(['history']);
});

it('never upgrades a private pin without an authenticated host', async () => {
  const server = gateway(({ params }) => params.action === 'history' ? chatPage([]) : { sessions: [session] });
  render(<SpaceConversation space={agentRoom} shortcuts={{ load: async () => [{ id: session, title: 'Private draft' }], open: vi.fn() }} />);
  click('My sessions');
  await screen.findByRole('button', { name: 'Open Private draft' });
  expect(screen.queryByRole('button', { name: /^(Attach|Detach) / })).toBeNull();
  expect(server.to('identityChat').map(c => c.params.action)).toEqual(['history']);
});

it('keeps the whole draft private after choosing an agent mid-message', async () => {
  gateway(() => chatPage([]));
  render(<SpaceConversation space={agentRoom} agents={agentHost().agents} />);
  const editor = await screen.findByRole('textbox', { name: 'Message' });
  const draft = '@Alice/Planner private question';
  fireEvent.change(editor, { target: { value: draft, selectionStart: 14, selectionEnd: 14 } });
  fireEvent.click(screen.getByRole('option', { name: 'Alice/Planner · Agent' }));
  click('Back to chat');
  expect(screen.getByRole('textbox', { name: 'Message' })).toHaveValue(draft);
  expect(button('Send message')).toBeDisabled();
});

it('checks the new roster after attachment without replaying the change', async () => {
  const { spaceAgentDirectory } = await import('../lib/space-agent-directory');
  const audience = '1'.repeat(64);
  gateway(() => ({ ...chatPage([]), audience }));
  const listeners = new Set<() => void>();
  const subscribe = (fn: () => void) => { listeners.add(fn); return () => { listeners.delete(fn); }; };
  const actions: string[] = [];
  let attached = false;
  const exchange = async (action: string) => {
    actions.push(action);
    if (action === 'attach') {
      attached = true;
      current = replacement;
      listeners.forEach(fn => fn());
      return Response.json({ accepted: true });
    }
    return Response.json({ ticket: '2'.repeat(64), alias: 'Research', audience, attached });
  };
  const create = () => spaceAgentDirectory({ login: () => credential, space: agentRoom.id, audience,
    own: new Map([[session, exchange]]), peers: [], subscribe: () => () => {} }, new AbortController().signal);
  const replacement = (await create()).current();
  let current = (await create()).current();
  const agents = { current: () => current, subscribe };
  render(<SpaceConversation space={agentRoom} agents={agents} shortcuts={{ load: async () => [{ id: session, title: 'Private draft' }], open: vi.fn() }} />);
  click('My sessions');
  fireEvent.click(await screen.findByRole('button', { name: 'Attach Private draft' }));
  expect(await screen.findByRole('button', { name: 'Detach Private draft' })).toBeVisible();
  expect(actions).toEqual(['list', 'attach', 'list']);
});

async function selectPlanner() {
  const host = agentHost();
  const server = gateway(() => chatPage([]));
  render(<SpaceConversation space={agentRoom} agents={host.agents} />);
  const editor = await screen.findByRole('textbox', { name: 'Message' });
  fireEvent.change(editor, { target: { value: '@Alice/' } });
  fireEvent.click(screen.getByRole('option', { name: 'Alice/Planner · Agent' }));
  fireEvent.change(screen.getByRole('textbox', { name: 'Question for @Alice/Planner' }), { target: { value: 'Plan it' } });
  return { host, server };
}

it('keeps chat drafts separate from agent questions and never sends an unselected address', async () => {
  const host = agentHost();
  const server = gateway(() => chatPage([]));
  render(<SpaceConversation space={agentRoom} agents={host.agents} />);
  const editor = await screen.findByRole('textbox', { name: 'Message' });
  fireEvent.change(editor, { target: { value: 'Notes @Alice/Planner' } });
  expect(button('Send message')).toBeDisabled();
  fireEvent.keyDown(editor, { key: 'Enter' });
  const question = screen.getByRole('textbox', { name: 'Question for @Alice/Planner' });
  expect(question).toHaveValue('');
  fireEvent.change(question, { target: { value: 'Only for the agent' } });
  click('Back to chat');
  expect(screen.getByRole('textbox', { name: 'Message' })).toHaveValue('Notes @Alice/Planner');
  expect(host.ask).not.toHaveBeenCalled();
  expect(server.to('identityChat').map(c => c.params.action)).toEqual(['history']);
});

it('keeps an agent address private after its owner leaves the Space', async () => {
  const server = gateway(() => ({ ...chatPage([]), people: people.filter(p => p.mine) }));
  render(<SpaceConversation space={agentRoom} />);
  const editor = await screen.findByRole('textbox', { name: 'Message' });
  for (const draft of ['(@Alice/Planner confidential)', 'Ask @Alice Smith/Planner confidential']) {
    fireEvent.change(editor, { target: { value: draft } });
    expect(button('Send message')).toBeDisabled();
  }
  expect(server.to('identityChat').map(c => c.params.action)).toEqual(['history']);
});

it('addresses an explicitly selected agent through MSG-06, never human chat', async () => {
  const { host, server } = await selectPlanner();
  click('Send question');
  await screen.findByText('Question accepted.');
  const { scope: token, space, agent } = host.binding;
  expect(host.ask).toHaveBeenCalledWith({ scope: token, space, agent, question: 'Plan it' }, expect.anything());
  expect(host.ask).toHaveBeenCalledOnce();
  expect(server.to('identityChat').every(c => c.params.action === 'history')).toBe(true);
});

it('never downgrades a revoked agent question to a public message', async () => {
  const { host, server } = await selectPlanner();
  act(host.revoke);
  expect(button('Send question')).toBeDisabled();
  expect(screen.queryByRole('button', { name: 'Send message' })).toBeNull();
  expect(host.ask).not.toHaveBeenCalled();
  expect(server.to('identityChat').every(c => c.params.action === 'history')).toBe(true);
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
  ({ SessionAttachments } = await import('./SessionAttachments'));
  ({ SpaceConversation } = await import('./SharedSpaceChat'));
  ({ OpenSharedSpace } = await import('./pending-space-share'));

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
  click('Refresh chat');
  await vi.waitFor(() => expect(button('Refresh chat')).toBeEnabled());
  expect(screen.getByText('Private note')).toBeVisible();
  status = 403;
  click('Refresh chat');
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
  click('Refresh chat');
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

// Production file withdrawal must survive the removal of its preview during renewal.
it('finishes a confirmed withdrawal after replacing an expired login', async () => {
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
  expect(await screen.findByText('File withdrawn')).toBeVisible();
  expect(server.to('identityChat').filter(call => call.params.action === 'withdraw')).toHaveLength(2);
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
  click('Refresh chat');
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
  click('Refresh chat');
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
  if (!(input instanceof HTMLTextAreaElement)) throw new Error('Expected composer');
  input.setSelectionRange(0, 7);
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
  if (!(input instanceof HTMLTextAreaElement)) throw new Error('Expected composer');
  input.setSelectionRange(0, 7);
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
  expect(input).toBeDisabled();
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
  expect(await screen.findByRole('alert')).toHaveTextContent('The audience changed');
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
