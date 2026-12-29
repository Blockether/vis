// @vitest-environment jsdom
import { act, cleanup, fireEvent, render, screen, waitFor } from '@testing-library/react';
import { afterEach, expect, it, vi } from 'vitest';

import { Refused } from '../lib/identity-client';
import { MemberHome } from './MemberHome';

const shareArtifact = vi.hoisted(() => vi.fn(async (..._: unknown[]) => 'File downloaded.'));
vi.mock('../lib/artifact-share', () => ({ artifactShareVerb: () => 'Save', shareArtifact }));

const openSessions = vi.hoisted(() => vi.fn(async () => {}));
vi.mock('../lib/identity-attach', () => ({ openSessions }));

afterEach(cleanup);

type Reply = unknown | ((body: Record<string, unknown>) => unknown);

function gateway(changes: Record<string, Reply> = {}) {
  const replies: Record<string, Reply> = {
    session: { role: 'Member' },
    personal: { id: 'mine', total: 1, sessions: [{ id: 's1', title: 'Weekly notes' }] },
    projects: { projects: [{ id: 'growth', name: 'Growth', files: true }] },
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
    if (value === undefined) throw new Refused('refused');
    return value as unknown;
  });
}

it('shows only explicit grants to a guest and never opens Personal', async () => {
  const call = gateway();
  render(<MemberHome call={call} guest />);
  expect(await screen.findByText('Growth')).toBeVisible();
  expect(screen.queryByText('Personal')).toBeNull();
  expect(screen.queryByText('Open sessions')).toBeNull();
  expect(screen.queryByText('New session')).toBeNull();
  expect(call.mock.calls.map(([operation]) => operation).sort()).toEqual(['projects', 'projects/sessions']);
});

it('keeps an empty guest workspace separate from Personal', async () => {
  const call = gateway({ projects: { projects: [] } });
  render(<MemberHome call={call} guest />);
  expect(await screen.findByText('No shared projects')).toBeVisible();
  expect(call.mock.calls).toEqual([['projects', {}]]);
});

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
  expect(screen.getByText('Read-only · Shared by the gateway owner')).toBeVisible();
  expect(screen.queryByRole('region', { name: 'Council' })).toBeNull();
});

it('says that an invitation expired and lets the member invite again', async () => {
  const call = gateway({ ...linked, 'council/status': { state: 'expired' } });
  await openPersonal(call);
  await screen.findByText('The invitation expired before the owner answered.');
  expect(screen.queryByText('The owner declined the invitation.')).toBeNull();
  press('Invite the owner');
  await screen.findByText('Waiting for the owner to answer.');
  expect(call).toHaveBeenCalledWith('council/invite', { session: 's1' });
});

it.each(['Refresh', 'New session'])('suspends private actions while %s checks the role', async action => {
  let finish!: (value: object) => void;
  const pending = new Promise<object>(resolve => { finish = resolve; });
  const call = gateway({ session: () => pending, 'personal/session': { session: 's1' } });
  render(<MemberHome call={call} />);
  await screen.findByText('Personal');
  call.mockClear();
  press(action);
  await waitFor(() => expect(call).toHaveBeenCalledWith('session', {}));
  expect(screen.queryByRole('button', { name: 'Weekly notes' })).toBeNull();
  expect(screen.queryByRole('button', { name: 'Open sessions' })).toBeNull();
  expect(call.mock.calls.map(([op]) => op)).toEqual(action === 'Refresh' ? ['session'] : ['personal/session', 'session']);
  await act(async () => finish({ role: 'Guest' }));
  expect(await screen.findByText('Growth')).toBeVisible();
  expect(screen.queryByText('Personal')).toBeNull();
});

it('checks the live role again before reading Personal on refresh', async () => {
  const call = gateway({ session: { role: 'Guest' } });
  render(<MemberHome call={call} />);
  await screen.findByText('Personal');
  call.mockClear();
  press('Refresh');
  await waitFor(() => expect(screen.queryByText('Personal')).toBeNull());
  expect(await screen.findByText('Growth')).toBeVisible();
  expect(screen.queryByText('Open sessions')).toBeNull();
  expect(call.mock.calls.map(([op]) => op)).toEqual(['session', 'projects', 'projects/sessions']);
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

const fileReplies = {
  'projects/files/search': { paths: ['docs/report.md'], more: false },
  'projects/files/preview': { text: 'Week 1: 42' },
  'projects/files/download': { base64: 'V2VlayAxOiA0Mg==' },
};

async function findReport(call: ReturnType<typeof gateway>) {
  render(<MemberHome call={call} />);
  fireEvent.click(await screen.findByRole('button', { name: 'Files in Growth' }));
  const field = screen.getByLabelText('Find files');
  fireEvent.change(field, { target: { value: 'report' } });
  fireEvent.submit(field);
}

it.each([true, false])('says whether more files match: %s', async (more) => {
  await findReport(gateway({
    ...fileReplies,
    'projects/files/search': { paths: ['docs/report.md'], more },
  }));
  await screen.findByRole('button', { name: 'docs/report.md' });
  expect(!!screen.queryByText('More files match. Narrow your search.')).toBe(more);
});

it('drops the sign of more files while a refusal is checked', async () => {
  let searches = 0;
  await findReport(gateway({
    ...fileReplies,
    'projects/files/search': () => {
      searches += 1;
      return searches === 1 ? { paths: ['docs/report.md'], more: true } : new Promise(() => {});
    },
    'projects/files/preview': () => { throw new Error('refused'); },
  }));
  await screen.findByText('More files match. Narrow your search.');
  press('docs/report.md');
  await vi.waitFor(() => expect(searches).toBe(2));
  await vi.waitFor(() => expect(screen.queryByText('More files match. Narrow your search.')).toBeNull());
});

it('finds, reads and saves a file of a shared project', async () => {
  const call = gateway(fileReplies);
  await findReport(call);
  fireEvent.click(await screen.findByRole('button', { name: 'docs/report.md' }));
  await screen.findByText('Week 1: 42');
  press('Save');
  await screen.findByText('File downloaded.');
  expect(call).toHaveBeenCalledWith('projects/files/search', { project: 'growth', text: 'report' });
  expect(call).toHaveBeenCalledWith('projects/files/preview', { project: 'growth', path: 'docs/report.md' });
  expect(call).toHaveBeenCalledWith('projects/files/download', { project: 'growth', path: 'docs/report.md' });
  expect(shareArtifact.mock.calls[0]?.[1]).toBe('report.md');
});

it('keeps sessions but closes an open preview when only file access ends', async () => {
  let files = true;
  await findReport(gateway({
    ...fileReplies,
    projects: () => ({ projects: [{ id: 'growth', name: 'Growth', files }] }),
  }));
  fireEvent.click(await screen.findByRole('button', { name: 'docs/report.md' }));
  await screen.findByText('Week 1: 42');
  files = false;
  press('Refresh');
  await screen.findByText('Activation plan');
  expect(screen.queryByText('Week 1: 42')).toBeNull();
  expect(screen.queryByLabelText('Files in Growth')).toBeNull();
  expect(screen.queryByLabelText('Find files')).toBeNull();
  expect(screen.getByText('You no longer have access to these files.')).toBeVisible();
});

it('drops the file of a withdrawn project on refresh', async () => {
  let shared = true;
  const call = gateway({
    ...fileReplies,
    projects: () => ({ projects: shared ? [{ id: 'growth', name: 'Growth', files: true }] : [] }),
  });
  await findReport(call);
  fireEvent.click(await screen.findByRole('button', { name: 'docs/report.md' }));
  await screen.findByText('Week 1: 42');
  shared = false;
  press('Refresh');
  await waitFor(() => expect(screen.queryByText('Growth')).toBeNull());
  expect(screen.queryByText('Week 1: 42')).toBeNull();
  expect(screen.queryByText('docs/report.md')).toBeNull();
  await screen.findByText('You no longer have access to this project.');
  press('Return to Personal');
  expect(screen.queryByText('You no longer have access to this project.')).toBeNull();
  expect(document.activeElement).toBe(screen.getByRole('region', { name: 'Personal' }));
  expect(call).not.toHaveBeenCalledWith('personal/session', expect.anything());
});

it('hides the previous workspace while the new grant check is pending', async () => {
  let checking = false;
  await findReport(gateway({
    ...fileReplies,
    projects: () => checking ? new Promise(() => {}) : { projects: [{ id: 'growth', name: 'Growth', files: true }] },
  }));
  fireEvent.click(await screen.findByRole('button', { name: 'docs/report.md' }));
  await screen.findByText('Week 1: 42');
  checking = true;
  press('Refresh');
  expect(screen.queryByText('Growth')).toBeNull();
  expect(screen.queryByText('Week 1: 42')).toBeNull();
});

it('does not ask for file access when the connection fails', async () => {
  await findReport(gateway({ 'projects/files/search': () => { throw new TypeError('Network error'); } }));
  await screen.findByText('Could not search files. Check your connection and try again.');
  expect(screen.queryByText(/Share files/)).toBeNull();
});

const denied = 'File access denied. Ask the owner to check “Share files…” for this project. File access expires when the gateway restarts.';

it('shows no file names after a refusal', async () => {
  await findReport(gateway());
  await screen.findByText(denied);
  expect(screen.queryByText('docs/report.md')).toBeNull();
});

it.each(['preview', 'download'])('clears names and text when a %s finds the share ended', async (refused) => {
  let shared = true;
  const whileShared = (reply: unknown) => () => (shared ? reply : undefined);
  const paths = ['docs/report.md', 'docs/plan.md'];
  await findReport(gateway({
    'projects/files/search': whileShared({ paths, more: false }),
    'projects/files/preview': whileShared({ text: 'Week 1: 42' }),
    'projects/files/download': whileShared({ base64: 'V2VlayAxOiA0Mg==' }),
  }));
  fireEvent.click(await screen.findByRole('button', { name: 'docs/report.md' }));
  await screen.findByText('Week 1: 42');
  shared = false;
  press(refused === 'preview' ? 'docs/plan.md' : 'Save');
  await screen.findByText(denied);
  expect(screen.queryByText('Week 1: 42')).toBeNull();
  for (const path of paths) expect(screen.queryByText(path)).toBeNull();
});

function searchFor(text: string) {
  const field = screen.getByLabelText('Find files');
  fireEvent.change(field, { target: { value: text } });
  fireEvent.submit(field.closest('form')!);
}

function lateReply() {
  let resolve: (reply: unknown) => void = () => {};
  const reply = new Promise((done) => { resolve = done; });
  const deliver = (value: unknown) => act(async () => {
    resolve(value);
    await new Promise((done) => { setTimeout(done, 20); });
  });
  return { reply, deliver };
}

it('clears the open file when a new search is refused', async () => {
  await findReport(gateway({
    ...fileReplies,
    'projects/files/search': ({ text }: Record<string, unknown>) =>
      (text === 'report' ? { paths: ['docs/report.md'], more: false } : undefined),
  }));
  fireEvent.click(await screen.findByRole('button', { name: 'docs/report.md' }));
  await screen.findByText('Week 1: 42');
  searchFor('plan');
  await screen.findByText(denied);
  expect(screen.queryByText('Week 1: 42')).toBeNull();
  expect(screen.queryByText('docs/report.md')).toBeNull();
});

it('ignores a file list that arrives after a newer search', async () => {
  const late = lateReply();
  await findReport(gateway({
    'projects/files/search': ({ text }: Record<string, unknown>) =>
      (text === 'report' ? late.reply : { paths: ['docs/plan.md'], more: false }),
  }));
  searchFor('plan');
  await screen.findByRole('button', { name: 'docs/plan.md' });
  await late.deliver({ paths: ['docs/report.md'], more: false });
  expect(screen.getByRole('button', { name: 'docs/plan.md' })).toBeTruthy();
  expect(screen.queryByText('docs/report.md')).toBeNull();
});

it.each(['preview', 'list after a refused preview'])('ignores a late %s after a newer file', async (kind) => {
  const late = lateReply();
  const paths = ['docs/report.md', 'docs/plan.md'];
  let searches = 0;
  await findReport(gateway({
    'projects/files/search': () => {
      searches += 1;
      return searches === 1 ? { paths, more: false } : late.reply;
    },
    'projects/files/preview': ({ path }: Record<string, unknown>) => {
      if (path === 'docs/plan.md') return { text: 'Plan text' };
      return kind === 'preview' ? late.reply : undefined;
    },
  }));
  fireEvent.click(await screen.findByRole('button', { name: 'docs/report.md' }));
  if (kind !== 'preview') await waitFor(() => expect(searches).toBe(2));
  press('docs/plan.md');
  await screen.findByText('Plan text');
  await late.deliver(kind === 'preview' ? { text: 'Week 1: 42' } : { paths, more: false });
  expect(screen.getByText('Plan text')).toBeTruthy();
  expect(screen.queryByText('Week 1: 42')).toBeNull();
  expect(screen.queryByText('No preview')).toBeNull();
});

it('still saves a file that has no preview', async () => {
  shareArtifact.mockClear();
  await findReport(gateway({ ...fileReplies, 'projects/files/preview': undefined }));
  fireEvent.click(await screen.findByRole('button', { name: 'docs/report.md' }));
  await screen.findByText(/No preview/);
  press('Save');
  await screen.findByText('File downloaded.');
  expect(shareArtifact).toHaveBeenCalledTimes(1);
});

it('does not save a download that arrives after a refresh', async () => {
  shareArtifact.mockClear();
  let deliver: (reply: unknown) => void = () => {};
  const late = new Promise((resolve) => { deliver = resolve; });
  const call = gateway({ ...fileReplies, 'projects/files/download': () => late });
  await findReport(call);
  fireEvent.click(await screen.findByRole('button', { name: 'docs/report.md' }));
  await screen.findByText('Week 1: 42');
  press('Save');
  press('Refresh');
  await waitFor(() => expect(screen.queryByText('Week 1: 42')).toBeNull());
  deliver({ base64: 'V2VlayAxOiA0Mg==' });
  await late;
  await new Promise((resolve) => { setTimeout(resolve, 20); });
  expect(shareArtifact).not.toHaveBeenCalled();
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

it('keeps verified Personal data but no shared names if refreshing shares fails', async () => {
  let offline = false;
  await review(gateway({
    ...linked,
    projects: () => offline ? undefined : { projects: [{ id: 'growth', name: 'Growth' }] },
  }));
  offline = true;
  press('Refresh');
  await screen.findByText('Shared projects unavailable. Refresh to try again.');
  expect(screen.queryByText('Growth')).toBeNull();
  expect(screen.getByText('Exact copy')).toBeVisible();
});

// Production MemberHome. Please keep this regression for switching views.
it('preserves the Council review across a visit to Shared Spaces', async () => {
  await review(gateway(linked));
  press('Shared Space chat');
  press('Back to workspace');
  expect(await screen.findByText('Exact copy')).toBeVisible();
  press('Cancel');
  expect(await screen.findByLabelText('File for the owner')).toHaveValue('Account activations: 42');
});

it('preserves an unsent Personal draft when refreshing shared access', async () => {
  await review(gateway(linked));
  press('Refresh');
  await screen.findByRole('button', { name: 'Files in Growth' });
  expect(screen.getByText('Exact copy')).toBeVisible();
  press('Cancel');
  expect(await screen.findByLabelText('File for the owner')).toHaveValue('Account activations: 42');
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

it('opens the own sessions and says when it cannot', async () => {
  openSessions.mockRejectedValueOnce(new Error('/private/path'));
  render(<MemberHome call={gateway()} />);
  fireEvent.click(await screen.findByRole('button', { name: 'Open sessions' }));
  await screen.findByText('Could not open sessions. Try again.');
  press('Open sessions');
  await waitFor(() => expect(screen.queryByText('Could not open sessions. Try again.')).toBeNull());
  expect(openSessions).toHaveBeenCalledTimes(2);
});
