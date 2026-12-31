// @vitest-environment jsdom
import { afterEach, expect, it, vi } from 'vitest';
import { fireEvent, screen, within } from '@testing-library/react';

import { useCommands } from '@/lib/command-registry';
import { isMemberAt, readerAt, ROLE } from '@/lib/identity-transport';
import { listSession, renderSessionsScreen } from './sessions-screen-harness';
import { spaceRow } from '@/test-wire';

vi.mock('@/lib/command-registry', async (original) => ({
  ...(await original<typeof import('@/lib/command-registry')>()), useCommands: vi.fn(),
}));
vi.mock('@/lib/identity-transport', async (original) => ({
  ...(await original<typeof import('@/lib/identity-transport')>()), isMemberAt: vi.fn(), readerAt: vi.fn(),
  signedFetch: (url: string, init: RequestInit) => fetch(url, init),
}));
vi.mock('@/lib/pointer', async (original) => ({
  ...(await original<typeof import('@/lib/pointer')>()), hasHardwarePointer: () => true,
}));

let restore = () => {};
afterEach(() => {
  restore();
  localStorage.removeItem(ROLE);
});

const CHANGES = ['import-session', 'fork-session', 'archive-session', 'delete-session'];

it.each([
  ['guest', true, [], 'false'],
  ['owner', false, CHANGES, 'true'],
])('gives a %s the right commands and project picks', async (_, isMember, commands, expanded) => {
  vi.mocked(isMemberAt).mockReturnValue(isMember);
  vi.mocked(readerAt).mockReturnValue(isMember ? 'pin.reader' : null);
  const conn = { url: `http://${isMember ? 'guest' : 'owner'}.example.com`, token: '', label: 'machine' };
  const row = listSession({ id: 's1', title: 'A session', turn_count: 1 });
  const view = renderSessionsScreen({
    machines: [{ sessions: [row] }], at: [conn], openSession: { conn, sid: 's1' },
  });
  restore = view.restore;
  await screen.findByText('A session');
  await vi.waitFor(() => {
    const handlers = vi.mocked(useCommands).mock.calls.map(([all]) => all)
      .filter((all) => 'fork-session' in all).at(-1);
    expect(typeof handlers?.['new-session']).toBe('function');
    expect(CHANGES.filter((id) => typeof handlers?.[id] === 'function')).toEqual(commands);
  });
  // A click with the pick key selects the project of an owner. For a guest it only folds.
  const toggle = screen.getAllByRole('button', { name: /^Collapse / }).at(-1)!;
  fireEvent.click(toggle, { metaKey: true, ctrlKey: true });
  await vi.waitFor(() => expect(toggle).toHaveAttribute('aria-expanded', expanded));
});

it('reads a signed project by the ID on its rows when the overview has no ID', async () => {
  vi.mocked(isMemberAt).mockReturnValue(false);
  vi.mocked(readerAt).mockReturnValue('pin.alice');
  const conn = { url: 'http://signed-project.example.com', token: '', label: 'machine' };
  const session = listSession({ id: 'named', title: 'Known project', root: '/home/vis/work', project_id: 'p1' });
  const view = renderSessionsScreen({ machines: [{ sessions: [session] }], at: [conn] });
  restore = view.restore;
  await screen.findByText('Known project');
  expect(view.requests).toContainEqual(expect.objectContaining({
    route: 'listSessions', query: expect.objectContaining({ project_id: 'p1' }),
  }));
  expect(view.requests.some(({ route, query }) => route === 'listSessions' && 'root' in query)).toBe(false);
});

it.each([
  { role: 'owner', isMember: false },
  { role: 'member', isMember: true },
])('organizes private Spaces ($role)', async ({ isMember }) => {
  vi.mocked(isMemberAt).mockReturnValue(isMember);
  vi.mocked(readerAt).mockReturnValue(isMember ? 'pin.bob' : 'pin.alice');
  localStorage.setItem(ROLE, 'owner');
  const conn = { url: `http://spaces-${isMember}.example.com`, token: '', label: 'machine' };
  const personal = spaceRow({ id: 'personal', name: 'Personal' });
  const session = listSession({ id: 'session', title: 'Loose session' });
  const view = renderSessionsScreen({ machines: [{ sessions: [session], spaces: [personal] }], at: [conn] });
  restore = view.restore;

  const spaces = within(await screen.findByRole('region', { name: 'Spaces' }));
  await spaces.findByRole('button', { name: 'Space Personal' });
  const menu = () => within(screen.getByRole('dialog', { name: 'Spaces' }));
  fireEvent.click(spaces.getByRole('button', { name: 'Actions for Personal' }));
  expect(menu().getByRole('button', { name: 'Rename Space' })).toBeVisible();
  if (isMember) expect(menu().queryByRole('button', { name: 'Share Space' })).toBeNull();
  fireEvent.keyDown(screen.getByRole('dialog', { name: 'Spaces' }), { key: 'Escape' });

  fireEvent.click(spaces.getByRole('button', { name: 'Actions for Spaces' }));
  fireEvent.click(menu().getByRole('button', { name: 'New Space' }));
  fireEvent.change(menu().getByRole('textbox', { name: 'Space name' }), { target: { value: 'Notes' } });
  fireEvent.click(menu().getByRole('button', { name: 'Create' }));
  const notesActions = await spaces.findByRole('button', { name: 'Actions for Notes' });
  expect(view.requests).toContainEqual(expect.objectContaining({ route: 'createSpace', body: { name: 'Notes' } }));
  fireEvent.click(notesActions);
  if (isMember) {
    expect(menu().queryAllByRole('button', { name: /Share|Delete|Archive|Import|New session|Select sessions|Choose colour/ })).toHaveLength(0);
  } else {
    expect(menu().getByRole('button', { name: 'Share Space' })).toBeVisible();
  }
  fireEvent.click(menu().getByRole('button', { name: 'Rename Space' }));
  const name = spaces.getByRole('textbox', { name: 'Rename Notes' });
  fireEvent.change(name, { target: { value: 'Research' } });
  fireEvent.keyDown(name, { key: 'Enter' });
  await spaces.findByRole('button', { name: 'Space Research' });
  expect(view.requests).toContainEqual(expect.objectContaining({ route: 'updateSpace', body: { name: 'Research' } }));

  fireEvent.click(await screen.findByRole('button', { name: 'Actions for Loose session' }));
  expect(view.requests).toContainEqual(expect.objectContaining({
    route: 'listSessions', query: expect.objectContaining({ project_id: '' }),
  }));
  expect(view.requests.some(({ route, query }) => route === 'listSessions' && 'root' in query)).toBe(false);
  const actions = within(await screen.findByRole('dialog', { name: 'Loose session actions' }));
  if (isMember) {
    expect(actions.getByRole('button', { name: 'Copy session id' })).toBeVisible();
    expect(actions.queryByRole('button', { name: /Share|Delete|Archive|Rename|Fork|Pin|Select/ })).not.toBeInTheDocument();
  }
  fireEvent.click(actions.getByRole('button', { name: 'Spaces…' }));
  const filing = within(await screen.findByRole('dialog', { name: 'Spaces of Loose session' }));
  const choice = await filing.findByRole('menuitemcheckbox', { name: 'Personal' });
  expect(choice).toHaveAttribute('aria-checked', 'false');
  fireEvent.click(choice);
  await vi.waitFor(() => expect(choice).toHaveAttribute('aria-checked', 'true'));
  expect(view.requests).toContainEqual(expect.objectContaining({ route: 'addSessionToSpace', params: { sid: session.id, gid: personal.id } }));
  expect(await spaces.findByText('Loose session')).toBeVisible();
  const filingDialog = screen.queryByRole('dialog', { name: 'Spaces of Loose session' });
  if (filingDialog) fireEvent.keyDown(filingDialog, { key: 'Escape' });
  fireEvent.click(spaces.getByRole('button', { name: 'Actions for Loose session' }));
  const filedActions = within(await screen.findByRole('dialog', { name: 'Loose session actions' }));
  fireEvent.click(filedActions.getByRole('button', { name: 'Remove from Space' }));
  await vi.waitFor(() => expect(spaces.queryByText('Loose session')).not.toBeInTheDocument());
  expect(view.requests).toContainEqual(expect.objectContaining({ route: 'removeSessionFromSpace', params: { sid: session.id, gid: personal.id } }));
  expect(await screen.findByText('Loose session')).toBeVisible();
});
