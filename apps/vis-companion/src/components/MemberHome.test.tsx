// @vitest-environment jsdom
import { cleanup, fireEvent, render, screen, waitFor } from '@testing-library/react';
import { afterEach, expect, it, vi } from 'vitest';

import { MemberHome } from './MemberHome';

afterEach(cleanup);

type Reply = unknown | ((body: Record<string, unknown>) => unknown);

function gateway(changes: Record<string, Reply> = {}) {
  const replies: Record<string, Reply> = {
    personal: { id: 'mine', total: 1, sessions: [{ id: 's1', title: 'Weekly notes' }] },
    projects: { projects: [{ id: 'growth', name: 'Growth' }] },
    'projects/sessions': { sessions: [{ id: 'g1', title: 'Activation plan' }] },
    'projects/history': { messages: [{ turn_id: 't1', question: 'Shared question', answer: 'Shared answer' }] },
    'personal/history': { title: 'Weekly notes', messages: [] },
    council: { links: [] },
    'council/invite': { state: 'pending' },
    'council/status': { state: 'joined' },
    'council/save': { path: 'note-1.md' },
    'council/review': { ticket: 'ticket-1', file: { name: 'note-1.md', media_type: 'text/markdown', text: 'Exact copy' } },
    'council/send': { sent: true },
    'council/cancel': {},
    ...changes,
  };
  return vi.fn(async (operation: string, body: object) => {
    const reply = replies[operation];
    const value = typeof reply === 'function' ? reply(body as Record<string, unknown>) : reply;
    if (value === undefined) throw new Error('refused');
    return value as unknown;
  });
}

const press = (name: string) => fireEvent.click(screen.getByRole('button', { name }));
const linked = { council: { links: [{ session: 's1' }] } };

async function openPersonal(call: ReturnType<typeof gateway>) {
  render(<MemberHome call={call} />);
  fireEvent.click(await screen.findByRole('button', { name: 'Weekly notes' }));
}

async function review(call: ReturnType<typeof gateway>) {
  await openPersonal(call);
  fireEvent.change(await screen.findByLabelText('File for the owner'), { target: { value: 'Account activations: 42' } });
  press('Review');
  await screen.findByText('Exact copy');
}

it('reads a shared project without any action on it', async () => {
  const call = gateway();
  render(<MemberHome call={call} />);
  fireEvent.click(await screen.findByRole('button', { name: 'Activation plan' }));
  await screen.findByText('Shared answer');
  expect(call).toHaveBeenCalledWith('projects/history', { project: 'growth', session: 'g1' });
  expect(screen.getByText('Read-only')).toBeVisible();
  expect(screen.queryByRole('region', { name: 'Council' })).toBeNull();
});

it('drops a withdrawn project and its transcript on refresh', async () => {
  let shared = true;
  const call = gateway({ projects: () => ({ projects: shared ? [{ id: 'growth', name: 'Growth' }] : [] }) });
  render(<MemberHome call={call} />);
  fireEvent.click(await screen.findByRole('button', { name: 'Activation plan' }));
  await screen.findByText('Shared answer');
  shared = false;
  press('Refresh');
  await screen.findByText('Session unavailable');
  expect(screen.queryByText('Shared answer')).toBeNull();
  expect(screen.queryByText('Growth')).toBeNull();
});

it('invites the owner only on request', async () => {
  const call = gateway();
  await openPersonal(call);
  const invite = await screen.findByRole('button', { name: 'Invite the owner' });
  expect(call.mock.calls.some(([operation]) => operation === 'council/invite')).toBe(false);
  fireEvent.click(invite);
  await screen.findByText('Waiting for the owner to answer.');
  expect(call).toHaveBeenCalledWith('council/invite', { session: 's1' });
});

it('sends the reviewed copy once and clears the draft', async () => {
  const call = gateway(linked);
  await review(call);
  expect(call).toHaveBeenCalledWith('council/save', { text: 'Account activations: 42' });
  expect(call).toHaveBeenCalledWith('council/review', { session: 's1', path: 'note-1.md' });
  expect(call.mock.calls.some(([operation]) => operation === 'council/send')).toBe(false);
  press('Send to the owner');
  await screen.findByText('Sent to the owner');
  expect(call.mock.calls.filter(([operation]) => operation === 'council/send')).toEqual([
    ['council/send', { session: 's1', ticket: 'ticket-1' }],
  ]);
  expect(screen.getByLabelText('File for the owner')).toHaveValue('');
});

it('keeps the text after a refused send and needs a new review', async () => {
  await review(gateway({ ...linked, 'council/send': undefined }));
  press('Send to the owner');
  await screen.findByText('Could not confirm the send. Review the file again.');
  expect(screen.queryByRole('button', { name: 'Send to the owner' })).toBeNull();
  expect(screen.getByLabelText('File for the owner')).toHaveValue('Account activations: 42');
});

it('cancels the review without sending', async () => {
  const call = gateway(linked);
  await review(call);
  press('Cancel');
  await waitFor(() => expect(call).toHaveBeenCalledWith('council/cancel', { session: 's1', ticket: 'ticket-1' }));
  expect(screen.getByLabelText('File for the owner')).toHaveValue('Account activations: 42');
  expect(call.mock.calls.some(([operation]) => operation === 'council/send')).toBe(false);
});

it('shows no data when the gateway refuses the login', async () => {
  render(<MemberHome call={gateway({ personal: undefined })} />);
  await screen.findByText('Workspace unavailable');
  expect(screen.queryByRole('navigation')).toBeNull();
});
