// @vitest-environment jsdom
import { act, cleanup, fireEvent, render, screen, within } from '@testing-library/react';
import { afterEach, expect, it, vi } from 'vitest';

import { Refused } from '../lib/identity-client';
import { OwnerHome } from './OwnerHome';

afterEach(cleanup);
const module = {} as WebAssembly.Module;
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
  render(<OwnerHome call={call} machine="gateway" attach={vi.fn()} module={module} />);
  const first = within(await screen.findByRole('region', { name: 'Bob' }));
  const second = within(screen.getByRole('region', { name: `Member ${eve.slice(0, 8)}` }));
  expect(first.getByText('Growth · Read-only')).toBeVisible();
  expect(screen.queryByRole('button', { name: 'Shared Space chat' })).toBeNull();
  expect(second.queryByText('Growth · Read-only')).toBeNull();
  expect(first.getByRole('region', { name: 'Council' })).toBeVisible();
  expect(second.queryByRole('region', { name: 'Council' })).toBeNull();
  expect(screen.queryByRole('region', { name: 'Alice' })).toBeNull();
  expect(new Set(call.mock.calls.map(([operation]) => operation))).toEqual(new Set(['people', 'projects', 'council', 'council/manage']));
});

it('lets the owner grant or withdraw model choice only for a member with an admission', async () => {
  const admission = 'c'.repeat(64);
  const call = gateway({ people: { people: [
    { human: bob, name: 'Bob', role: 'Member', admission, allow_models: false },
    { human: eve, name: 'Eve', role: 'Member', admission },
  ] } });
  let finish!: (value: object) => void;
  const answer = new Promise<object>(resolve => { finish = resolve; });
  const otherCalls = call.getMockImplementation()!;
  const writes = vi.fn()
    .mockReturnValueOnce(answer)
    .mockRejectedValueOnce(new Refused())
    .mockResolvedValueOnce({ allowed: false });
  call.mockImplementation((operation, body) => operation === 'people/models' ? writes() : otherCalls(operation, body));
  render(<OwnerHome call={call} machine="gateway" attach={vi.fn()} module={module} />);
  const row = within(await screen.findByRole('region', { name: 'Bob' }));
  const control = row.getByRole('switch', { name: /Allow gateway models/ });
  expect(control).not.toBeChecked();
  expect(control).toHaveAccessibleDescription(/does not disable inference/i);
  expect(within(screen.getByRole('region', { name: 'Eve' })).queryByRole('switch')).toBeNull();
  fireEvent.click(control);
  expect(control).toBeDisabled();
  expect(control).not.toBeChecked();
  expect(call).toHaveBeenCalledWith('people/models', { human: bob, admission, allow: true });
  await act(async () => finish({ allowed: true }));
  expect(control).toBeChecked();
  fireEvent.click(control);
  expect(call).toHaveBeenLastCalledWith('people/models', { human: bob, admission, allow: false });
  expect(await row.findByText('Could not change model access. Try again.')).toBeVisible();
  expect(control).toBeChecked();
  expect(control).toBeEnabled();
  await act(async () => fireEvent.click(control));
  expect(control).not.toBeChecked();
  expect(row.queryByText('Could not change model access. Try again.')).toBeNull();
});

it('keeps a joined Council link and its file after a refresh', async () => {
  const call = gateway({
    'council/manage': { ticket: 't', sessions: [{ id: 'sup', title: 'sup' }, { id: 'other', title: 'Other' }], linked: ['sup'] },
    'council/open': {
      author: { human: bob, name: 'Bob' }, sessions: ['sup'], delivery: 'd', open: 'o',
      file: { name: 'note.md', media_type: 'text/markdown', version: 1, text: 'Account activations: 42' },
    },
  });
  render(<OwnerHome call={call} machine="gateway" attach={vi.fn()} module={module} />);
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
  render(<OwnerHome call={call} machine="gateway" attach={vi.fn()} module={module} />);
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
  render(<OwnerHome call={call} machine="gateway" attach={vi.fn()} module={module} />);
  await screen.findByText('Could not load people. Try Refresh.');
  expect(screen.queryByText(/private/)).toBeNull();
  fireEvent.click(screen.getByRole('button', { name: 'Refresh' }));
  await screen.findByRole('region', { name: 'Bob' });
});
