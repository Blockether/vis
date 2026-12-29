// @vitest-environment jsdom
import { afterEach, expect, it, vi } from 'vitest';
import { fireEvent, screen, within } from '@testing-library/react';

import { useCommands } from '../lib/command-registry';
import { isMemberAt, readerAt } from '../lib/identity-transport';
import { listSession, renderSessionsScreen } from './sessions-screen-harness';
import { spaceRow } from '../test-wire';

vi.mock('../lib/command-registry', async (original) => ({
  ...(await original<typeof import('../lib/command-registry')>()), useCommands: vi.fn(),
}));
vi.mock('../lib/identity-transport', async (original) => ({
  ...(await original<typeof import('../lib/identity-transport')>()), isMemberAt: vi.fn(), readerAt: vi.fn(),
  signedFetch: (url: string, init: RequestInit) => fetch(url, init),
}));
vi.mock('../lib/pointer', async (original) => ({
  ...(await original<typeof import('../lib/pointer')>()), hasHardwarePointer: () => true,
}));

let restore = () => {};
afterEach(() => restore());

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

it.each([false, true])('shows a member’s private Space without owner controls (filed session: %s)', async (filed) => {
  vi.mocked(isMemberAt).mockReturnValue(true);
  vi.mocked(readerAt).mockReturnValue('pin.bob');
  const conn = { url: `http://bob-${filed}.example.com`, token: '', label: 'machine' };
  const personal = spaceRow({ id: 'bob-personal', name: 'Personal' });
  const loose = listSession({ id: 'loose', title: 'Loose session' });
  const sessions = filed
    ? [loose, listSession({ id: 'filed', title: 'Filed session', space_ids: [personal.id] })]
    : [loose];
  const view = renderSessionsScreen({
    machines: [{ sessions, spaces: [personal] }],
    at: [conn],
  });
  restore = view.restore;

  const spaces = within(await screen.findByRole('region', { name: 'Spaces' }));
  const wall = spaces.getByRole('button', { name: 'Collapse Spaces' });
  const band = await spaces.findByRole('button', { name: 'Space Personal' });
  if (filed) {
    const row = await spaces.findByText('Filed session');
    expect(row.closest('[draggable="true"]')).toBeNull();
  }
  expect(await screen.findByText('Loose session')).toBeInTheDocument();
  expect(spaces.queryByText('Loose session')).not.toBeInTheDocument();
  expect(spaces.queryByRole('button', { name: 'Actions for Spaces' })).not.toBeInTheDocument();
  expect(spaces.queryByRole('button', { name: 'Actions for Personal' })).not.toBeInTheDocument();
  expect(spaces.queryByRole('button', { name: 'New session in Personal' })).not.toBeInTheDocument();
  expect(fireEvent.contextMenu(wall)).toBe(true);
  expect(fireEvent.contextMenu(band)).toBe(true);
  const dataTransfer = { getData: (type: string) => type === 'text/plain' ? loose.id : '' };
  expect(fireEvent.dragOver(band, { dataTransfer })).toBe(true);
  expect(fireEvent.drop(band, { dataTransfer })).toBe(true);
  expect(view.requests.some(({ route }) => route === 'listSpaces')).toBe(false);
  if (filed) {
    fireEvent.click(spaces.getByRole('button', { name: 'Actions for Filed session' }));
    const actions = within(await screen.findByRole('dialog', { name: 'Filed session actions' }));
    expect(actions.getByRole('button', { name: 'Copy session id' })).toBeVisible();
    expect(actions.queryByRole('button', { name: /Share|Space/ })).not.toBeInTheDocument();
  }
});
