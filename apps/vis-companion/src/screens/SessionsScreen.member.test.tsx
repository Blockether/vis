// @vitest-environment jsdom
import { afterEach, expect, it, vi } from 'vitest';
import { fireEvent, screen } from '@testing-library/react';

import { useCommands } from '../lib/command-registry';
import { isMemberAt, readerAt } from '../lib/identity-transport';
import { listSession, renderSessionsScreen } from './sessions-screen-harness';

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
