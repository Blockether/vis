// @vitest-environment jsdom
import { cleanup, fireEvent, render, screen, within } from '@testing-library/react';
import { afterEach, expect, it, vi } from 'vitest';

const openSessions = vi.hoisted(() => vi.fn());
vi.mock('../lib/identity-attach', () => ({ openSessions }));
import { Refused } from '../lib/identity-client';
import { OwnerHome } from './OwnerHome';

afterEach(cleanup);
const signer = vi.fn(async () => ({}) as WebAssembly.Module);
const bob = 'b'.repeat(64);
const eve = 'e'.repeat(64);

function gateway(replies: Record<string, unknown> = {}) {
  const all: Record<string, unknown> = {
    people: { people: [
      { human: 'a'.repeat(64), name: 'Alice', role: 'Owner' },
      { human: bob, name: 'Bob', role: 'Member' }, { human: eve, name: null, role: 'Member' },
    ] },
    projects: { projects: [{ id: 'p1', name: 'Growth' }], shares: [{ human: bob, project: 'p1' }] },
    council: { links: [{ session: 's1', human: bob }] },
    'people/remove': { removed: true },
    ...replies,
  };
  return vi.fn(async (operation: string, _body: object) => {
    if (!(operation in all)) throw new Refused();
    return all[operation];
  });
}

it('shows shares and Council links only at the member they belong to', async () => {
  const call = gateway();
  render(<OwnerHome call={call} machine="gateway" attach={vi.fn()} signer={signer} />);
  const first = within(await screen.findByRole('region', { name: 'Bob' }));
  const second = within(screen.getByRole('region', { name: `Member ${eve.slice(0, 8)}` }));
  expect(first.getByText('Growth · Read-only')).toBeVisible();
  expect(second.queryByText('Growth · Read-only')).toBeNull();
  expect(first.getByRole('region', { name: 'Council' })).toBeVisible();
  expect(second.queryByRole('region', { name: 'Council' })).toBeNull();
  expect(screen.queryByRole('region', { name: 'Alice' })).toBeNull();
  expect(new Set(call.mock.calls.map(([operation]) => operation))).toEqual(new Set(['people', 'projects', 'council', 'council/manage']));
});

it('keeps a joined Council link and its file after a refresh', async () => {
  const call = gateway({
    'council/manage': { ticket: 't', sessions: [{ id: 'sup', title: 'sup' }, { id: 'other', title: 'Other' }], linked: ['sup'] },
    'council/open': {
      author: { human: bob, name: 'Bob' }, sessions: ['sup'], delivery: 'd', open: 'o',
      file: { name: 'note.md', media_type: 'text/markdown', version: 1, text: 'Account activations: 42' },
    },
  });
  render(<OwnerHome call={call} machine="gateway" attach={vi.fn()} signer={signer} />);
  await screen.findByRole('region', { name: 'Bob' });
  fireEvent.click(screen.getByRole('button', { name: 'Refresh' }));
  fireEvent.click(await screen.findByRole('button', { name: 'Shared Space Council' }));
  fireEvent.click(await screen.findByRole('button', { name: 'Open shared attachment' }));
  await screen.findByRole('button', { name: 'Attach to sup' });
  expect(screen.queryByRole('button', { name: 'Check invitations' })).toBeNull();
  expect(screen.queryByRole('group', { name: 'Other' })).toBeNull();
});

it('removes exactly the confirmed person', async () => {
  const call = gateway();
  render(<OwnerHome call={call} machine="gateway" attach={vi.fn()} signer={signer} />);
  const row = within(await screen.findByRole('region', { name: 'Bob' }));
  fireEvent.click(row.getByRole('button', { name: 'Remove access' }));
  expect(call).not.toHaveBeenCalledWith('people/remove', expect.anything());
  fireEvent.click(row.getByRole('button', { name: 'Confirm removal' }));
  await screen.findByText('Bob removed');
  expect(call).toHaveBeenCalledWith('people/remove', { human: bob });
});

it('shows no people after a refused load and can try again', async () => {
  const call = gateway();
  call.mockRejectedValueOnce(new Error('/private/path'));
  render(<OwnerHome call={call} machine="gateway" attach={vi.fn()} signer={signer} />);
  await screen.findByText('Could not load people. Try Refresh.');
  expect(screen.queryByText(/private/)).toBeNull();
  fireEvent.click(screen.getByRole('button', { name: 'Refresh' }));
  await screen.findByRole('region', { name: 'Bob' });
});

it('opens the sessions of this gateway and says when it cannot', async () => {
  openSessions.mockRejectedValueOnce(new Error('/private/path')).mockResolvedValueOnce(undefined);
  render(<OwnerHome call={gateway()} machine="gateway" attach={vi.fn()} signer={signer} />);
  await screen.findByRole('region', { name: 'Bob' });
  fireEvent.click(screen.getByRole('button', { name: 'Open sessions' }));
  await screen.findByText('Could not open sessions. Try again.');
  fireEvent.click(screen.getByRole('button', { name: 'Open sessions' }));
  expect(screen.queryByText('Could not open sessions. Try again.')).toBeNull();
  expect(openSessions).toHaveBeenCalledTimes(2);
});
