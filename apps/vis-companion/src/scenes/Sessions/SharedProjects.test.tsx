// @vitest-environment jsdom
import { act, fireEvent, render, screen, waitFor, within } from '@testing-library/react';
import userEvent from '@testing-library/user-event';
import { afterEach, beforeEach, expect, it, vi } from 'vitest';
import { GatewayClient } from '@/lib/gateway';
import { PIN, READER, ROLE } from '@/lib/identity-transport';
import { gatewayCall, mockGateway, reply, ROUTES } from '@/test-gateway';
import { SharedProjects, SharedProjectsProvider } from './SharedProjects';
import { SessionsScreen } from './SessionsScreen';
import { sessionsWindow } from './sessions-screen-harness';

const bearer = `Vis-Identity ${'ab'.repeat(32)}.${'ef'.repeat(64)}`;
const project = { id: 'analytics', name: 'Analytics' };
const session = { id: 'report', title: 'Report review' };
const isProject = (body: unknown) => body !== null && typeof body === 'object' && 'project' in body
  && body.project === project.id;

beforeEach(() => {
  localStorage.setItem(PIN, 'a'.repeat(64));
  localStorage.setItem(READER, 'b'.repeat(32));
  localStorage.setItem(ROLE, 'member');
  // The browser receives a live login from another tab, as in Companion.
  vi.stubGlobal('BroadcastChannel', class {
    onmessage?: (event: { data: unknown }) => void;
    postMessage(data: object) {
      if ('dead' in data) queueMicrotask(() => this.onmessage?.({ data: { bearer, since: Date.now(), generation: 0 } }));
    }
  });
});
afterEach(() => {
  localStorage.clear();
  vi.restoreAllMocks();
  vi.unstubAllGlobals();
  vi.useRealTimers();
});

function gateway() {
  const server = mockGateway({
    identitySigner: () => new Response(new Uint8Array([0, 97, 115, 109, 1, 0, 0, 0])),
    identitySession: { role: 'Member' },
    identityProjects: { projects: [project], owner: 'Alice' },
    identityProjectSessions: { sessions: [session] },
  });
  // Private history is not named by the shared gateway fixture yet.
  const historyPath = `${ROUTES.identityProjects.split(' ')[1]}/history`;
  const otherRoutes = globalThis.fetch;
  const history = vi.fn(async () => Response.json({
    messages: [{ turn_id: 'turn', question: 'Shared question', answer: 'Shared answer' }],
  }));
  const historyCalls: ReturnType<typeof gatewayCall>[] = [];
  globalThis.fetch = async (input, init) => {
    if (new URL(String(input), location.origin).pathname !== historyPath) return otherRoutes(input, init);
    historyCalls.push(gatewayCall(input, init));
    return history();
  };
  return { ...server, historyCalls, history };
}

function renderProjects(url = location.origin) {
  return render(<SharedProjectsProvider client={new GatewayClient({ url })}><SharedProjects /></SharedProjectsProvider>);
}

it('opens only granted sessions as same-origin read-only history', async () => {
  const server = gateway();
  renderProjects();
  const row = await screen.findByRole('button', { name: session.title });
  expect(screen.getByText('Read-only · Shared by Alice')).toBeVisible();
  expect(server.history).not.toHaveBeenCalled();
  fireEvent.click(row);
  expect(await screen.findByRole('dialog', { name: session.title })).toBeVisible();
  expect(await screen.findByText('Shared answer')).toBeVisible();
  expect(screen.queryByRole('textbox')).toBeNull();
  expect(server.to('identityProjectSessions').map(call => call.body)).toEqual([{ project: project.id }]);
  expect(server.historyCalls.map(call => call.body)).toEqual([{ project: project.id, session: session.id }]);
  expect(server.calls.map(call => call.route)).toEqual(['identitySigner', 'identityProjects', 'identityProjectSessions']);
  for (const call of [...server.to('identityProjects'), ...server.to('identityProjectSessions'), ...server.historyCalls]) {
    expect(call.origin).toBe(location.origin);
    expect(call.headers.get('authorization')).toBe(bearer);
    expect(call.init).toMatchObject({ mode: 'same-origin', redirect: 'error', cache: 'no-store' });
  }
});

it('links read-only project sessions to the exact shared Space without duplicating pins', async () => {
  const server = gateway();
  const pinned = { id: 'pin', title: 'Pinned report' };
  const spaces = [
    { id: 'chat-1', name: 'Research', publish: false, pins: [pinned] },
    { id: 'chat-2', name: project.name, publish: false },
  ];
  server.answer({
    listSessions: ({ query }) => sessionsWindow([], query),
    identityProjectSessions: { sessions: [
      { ...session, spaces: ['chat-1'] },
      { ...pinned, spaces: ['chat-1'] },
      { id: 'unlinked', title: 'Unlinked report' },
    ] },
  });
  const onOpen = vi.fn();
  render(<SessionsScreen conns={[{ url: location.origin, label: 'mac', token: '' }]}
    query="" onQuery={() => {}} subscriptions={null} onOpen={onOpen} isVisible onSearch={null}
    isSearchOpen={false} onCloseSearch={() => {}} sharedSpaces={spaces} onOpenSpace={() => {}} />);

  const sidebar = within(await screen.findByRole('region', { name: 'Spaces' }));
  const spaceBand = await sidebar.findByRole('button', { name: 'Space Research' });
  const linked = await sidebar.findByRole('button', { name: session.title });
  expect(spaceBand.parentElement?.parentElement).toContainElement(linked);
  expect(sidebar.getAllByRole('button', { name: session.title })).toHaveLength(1);
  expect(sidebar.getAllByRole('button', { name: pinned.title })).toHaveLength(1);
  expect(sidebar.queryByRole('button', { name: 'Unlinked report' })).toBeNull();
  const projects = within(screen.getByRole('group', { name: 'Shared projects' }));
  expect(projects.getByRole('button', { name: session.title })).toBeVisible();
  expect(server.to('identityProjectSessions')).toHaveLength(1);

  fireEvent.click(linked);
  expect(await screen.findByText('Shared answer')).toBeVisible();
  expect(screen.getByRole('dialog', { name: session.title })).toHaveAccessibleDescription('Read-only · Shared by Alice');
  expect(onOpen).not.toHaveBeenCalled();
  expect(server.historyCalls.map(call => call.body)).toEqual([{ project: project.id, session: session.id }]);

  const remaining = { id: 'release', name: 'Release notes' };
  let confirm!: (value: { sessions: [] }) => void;
  const pending = new Promise<{ sessions: [] }>(resolve => { confirm = resolve; });
  server.answer({
    identityProjects: { projects: [project, remaining] },
    identityProjectSessions: ({ body }) => isProject(body) ? { sessions: [session] } : pending,
  });
  fireEvent(window, new Event('online'));
  try {
    await waitFor(() => expect(screen.queryByRole('dialog')).toBeNull());
    expect(sidebar.queryByRole('button', { name: session.title })).toBeNull();
    expect(projects.getByRole('button', { name: session.title })).toBeVisible();
    expect(screen.queryByText(remaining.name)).toBeNull();
  } finally {
    confirm({ sessions: [] });
  }
  expect(await screen.findByText(remaining.name)).toBeVisible();
  fireEvent.click(projects.getByRole('button', { name: session.title }));
  expect(await screen.findByText('Shared answer')).toBeVisible();

  server.answer({ identityProjects: { projects: [] } });
  fireEvent(window, new Event('online'));
  await waitFor(() => expect(screen.queryByRole('dialog')).toBeNull());
  expect(screen.queryByRole('group', { name: 'Shared projects' })).toBeNull();
  expect(sidebar.getByRole('button', { name: 'Space Research' })).toBe(spaceBand);
  expect(sidebar.getByRole('button', { name: pinned.title })).toBeVisible();
});

it('does not request anything for another gateway', async () => {
  const server = gateway();
  renderProjects('https://elsewhere.example');
  await act(async () => {});
  expect(server.calls).toEqual([]);
  expect(screen.queryByText(project.name)).toBeNull();
});

it('rejects the owner catalogue even when the browser still says member', async () => {
  const server = gateway();
  server.answer({ identityProjects: { projects: [project], shares: [] } });
  renderProjects();
  await waitFor(() => expect(server.to('identityProjects')).toHaveLength(1));
  await act(async () => {});
  expect(screen.queryByText(project.name)).toBeNull();
  expect(server.to('identityProjectSessions')).toEqual([]);
});

it('removes withdrawn projects, their sessions and open history on reconnect', async () => {
  const server = gateway();
  renderProjects();
  fireEvent.click(await screen.findByRole('button', { name: session.title }));
  await screen.findByText('Shared answer');
  const remaining = { id: 'release', name: 'Release notes' };
  let confirm!: (value: { sessions: [] }) => void;
  const pending = new Promise<{ sessions: [] }>(resolve => { confirm = resolve; });
  server.answer({
    identityProjects: { projects: [remaining] },
    identityProjectSessions: () => pending,
  });
  fireEvent(window, new Event('online'));
  await waitFor(() => expect(screen.queryByRole('dialog')).toBeNull());
  expect(screen.queryByText(project.name)).toBeNull();
  expect(screen.queryByText(session.title)).toBeNull();
  expect(screen.queryByText('Shared answer')).toBeNull();
  expect(screen.queryByText(remaining.name)).toBeNull();
  confirm({ sessions: [] });
  expect(await screen.findByText(remaining.name)).toBeVisible();
});

it('removes a refused project and its open history before other projects finish refreshing', async () => {
  const server = gateway();
  const remaining = { id: 'release', name: 'Release notes' };
  server.answer({
    identityProjects: { projects: [project, remaining] },
    identityProjectSessions: ({ body }) => ({ sessions: isProject(body) ? [session] : [] }),
  });
  renderProjects();
  expect(await screen.findByText(remaining.name)).toBeVisible();
  fireEvent.click(await screen.findByRole('button', { name: session.title }));
  expect(await screen.findByText('Shared answer')).toBeVisible();

  let confirm!: (value: { sessions: [] }) => void;
  const pending = new Promise<{ sessions: [] }>(resolve => { confirm = resolve; });
  server.answer({ identityProjectSessions: ({ body }) => isProject(body) ? reply(403) : pending });
  fireEvent(window, new Event('online'));
  try {
    await waitFor(() => expect(screen.queryByRole('dialog')).toBeNull());
    expect(screen.queryByText('Shared answer')).toBeNull();
    expect(screen.queryByText(project.name)).toBeNull();
    expect(screen.queryByRole('button', { name: session.title })).toBeNull();
    expect(screen.getByText(remaining.name)).toBeVisible();
  } finally {
    await act(async () => { confirm({ sessions: [] }); });
  }
});

it.each(['catalogue', 'project sessions'])('hides withdrawn history during the login probe for a refused %s request', async request => {
  const server = gateway();
  renderProjects();
  fireEvent.click(await screen.findByRole('button', { name: session.title }));
  await screen.findByText('Shared answer');
  let release!: () => void;
  const held = new Promise<void>(resolve => { release = resolve; });
  const probe = vi.fn(async () => { await held; return { role: 'Member' }; });
  server.answer({ identitySession: probe, ...(request === 'catalogue'
    ? { identityProjects: reply(403) } : { identityProjectSessions: reply(403) }) });
  fireEvent(window, new Event('focus'));
  try {
    await waitFor(() => expect(probe).toHaveBeenCalledOnce());
    expect(screen.queryByText('Shared answer')).toBeNull();
    expect(screen.queryByText(project.name)).toBeNull();
  } finally {
    await act(async () => { release(); });
  }
});

it.each([200, 403])('retries a withheld list (%i) without exposing stale data or closing unaffected history', async status => {
  const server = gateway();
  const withdrawn = { id: 'release', name: 'Release notes' };
  const withdrawnSession = { id: 'draft', title: 'Release draft' };
  const unaffected = { id: 'planning', name: 'Planning' };
  server.answer({
    identityProjects: { projects: [project, withdrawn] },
    identityProjectSessions: ({ body }) => ({ sessions: isProject(body) ? [session] : [withdrawnSession] }),
  });
  renderProjects();
  await screen.findByRole('button', { name: withdrawnSession.title });
  const keyboard = userEvent.setup();
  const opener = await screen.findByRole('button', { name: session.title });
  opener.focus();
  await keyboard.keyboard('{Enter}');
  await screen.findByText('Shared answer');
  const dialog = screen.getByRole('dialog', { name: session.title });

  let confirmGrants!: (value: { projects: typeof project[] }) => void;
  const grants = new Promise<{ projects: typeof project[] }>(resolve => { confirmGrants = resolve; });
  let confirmHistory!: (value: Response) => void;
  server.history.mockImplementationOnce(() => new Promise(resolve => { confirmHistory = resolve; }));
  const relist = vi.fn().mockReturnValueOnce(new Response(null, { status })).mockReturnValue(grants);
  server.answer({ identityProjects: relist });
  fireEvent(window, new Event('focus'));
  await waitFor(() => expect(relist).toHaveBeenCalledTimes(2));
  expect(screen.getByRole('dialog', { name: 'Session history' })).toBe(dialog);
  expect(screen.queryByText(project.name)).toBeNull();
  expect(screen.queryByText(withdrawn.name)).toBeNull();
  expect(screen.queryByText(withdrawnSession.title)).toBeNull();
  expect(screen.queryByText(session.title)).toBeNull();
  expect(screen.queryByText('Shared answer')).toBeNull();
  expect(server.history).toHaveBeenCalledTimes(1);

  let confirmSessions!: (value: { sessions: typeof session[] }) => void;
  const sessions = new Promise<{ sessions: typeof session[] }>(resolve => { confirmSessions = resolve; });
  server.answer({ identityProjectSessions: ({ body }) => isProject(body) ? sessions : { sessions: [] } });
  confirmGrants({ projects: [project, unaffected] });
  expect(await screen.findByText(unaffected.name)).toBeVisible();
  expect(screen.getByRole('dialog', { name: 'Session history' })).toBe(dialog);
  expect(screen.queryByText(session.title)).toBeNull();
  expect(screen.queryByText('Shared answer')).toBeNull();
  confirmSessions({ sessions: [session] });
  await waitFor(() => expect(server.history).toHaveBeenCalledTimes(2));
  expect(screen.getByRole('dialog', { name: session.title })).toBe(dialog);
  expect(screen.queryByText(withdrawn.name)).toBeNull();
  expect(screen.queryByText('Shared answer')).toBeNull();
  confirmHistory(Response.json({ messages: [{ turn_id: 'fresh', question: 'Fresh question', answer: 'Fresh answer' }] }));
  expect(await screen.findByText('Fresh answer')).toBeVisible();
  const restoredOpener = screen.getByRole('button', { name: session.title });
  expect(restoredOpener).not.toBe(opener);
  expect(dialog).toHaveFocus();
  await keyboard.keyboard('{Escape}');
  expect(screen.queryByRole('dialog')).toBeNull();
  expect(restoredOpener).toHaveFocus();
  expect(server.to('identityProjectSessions').map(call => call.body)).toEqual([
    { project: project.id }, { project: withdrawn.id }, { project: project.id }, { project: unaffected.id },
  ]);
});

it('clears the catalogue and history after a second list refusal', async () => {
  const server = gateway();
  renderProjects();
  fireEvent.click(await screen.findByRole('button', { name: session.title }));
  await screen.findByText('Shared answer');
  server.answer({ identityProjects: reply(403) });
  fireEvent(window, new Event('focus'));
  await waitFor(() => expect(screen.queryByRole('dialog')).toBeNull());
  expect(screen.queryByRole('group', { name: 'Shared projects' })).toBeNull();
  expect(screen.queryByText('Shared answer')).toBeNull();
  expect(server.to('identityProjects')).toHaveLength(3);
  expect(server.to('identityProjectSessions')).toHaveLength(1);
});

it('discards an open transcript when history is refused on focus', async () => {
  const server = gateway();
  renderProjects();
  fireEvent.click(await screen.findByRole('button', { name: session.title }));
  await screen.findByText('Shared answer');
  server.history.mockResolvedValueOnce(reply(403));
  fireEvent(window, new Event('focus'));
  await waitFor(() => expect(screen.queryByText('Shared answer')).toBeNull());
  expect(server.history).toHaveBeenCalledTimes(2);
});

it('polls only while visible and checks grants when the tab becomes visible', async () => {
  vi.useFakeTimers({ toFake: ['setInterval', 'clearInterval'] });
  const visibility = vi.spyOn(document, 'visibilityState', 'get');
  const server = gateway();
  renderProjects();
  await screen.findByText(project.name);

  visibility.mockReturnValue('hidden');
  await act(async () => vi.advanceTimersByTimeAsync(30_000));
  expect(server.to('identityProjects')).toHaveLength(1);

  visibility.mockReturnValue('visible');
  server.answer({ identityProjects: { projects: [{ ...project, name: 'Updated Analytics' }] } });
  fireEvent(document, new Event('visibilitychange'));
  await screen.findByText('Updated Analytics');
  expect(server.to('identityProjects')).toHaveLength(2);
  server.answer({ identityProjects: { projects: [] } });
  await act(async () => vi.advanceTimersByTimeAsync(30_000));
  await waitFor(() => expect(screen.queryByText('Updated Analytics')).toBeNull());
  expect(server.to('identityProjects')).toHaveLength(3);
});
