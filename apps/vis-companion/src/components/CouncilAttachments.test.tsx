// @vitest-environment jsdom
import { act, cleanup, fireEvent, render, screen, within } from '@testing-library/react';
import { afterEach, expect, it, vi } from 'vitest';
import type { PendingAttachment } from '../lib/attachments';
import { CouncilAttachments } from './CouncilAttachments';

afterEach(cleanup);

function file(label: string) {
  return { filename: label + '.txt', media_type: 'text/plain', version: 1, size: label.length, base64: btoa(label) };
}

const invitation = {
  from: 'Bob',
  space: 'Report',
  ticket: 'private-ticket',
  sessions: [{ id: 'first', name: 'First session' }, { id: 'second', name: 'Second session' }],
};
function login() {
  return {
    check: vi.fn(async (): Promise<typeof invitation | null> => invitation),
    decide: vi.fn(async (_ticket: string, _session: string[] | null): Promise<string | null> => _session ? 'space-id' : null),
    visit: vi.fn(async (_id: string, _session: string) => true),
    open: vi.fn(async () => ({ author: 'Bob', openId: 'read-id', delivery: 'delivery-id', attachment: file('Shared text'), sessions: ['second'] })),
  };
}

function click(name: string) {
  fireEvent.click(screen.getByRole('button', { name }));
}

it.each([
  { filename: '../hidden.txt' }, { filename: 'NUL.txt' }, { media_type: 'text/plain;charset=utf8' },
  { size: 2 }, { version: 0 }, { base64: 'data:text/plain;base64,QQ==' },
])('rejects invalid metadata before offering an attachment %#', async patch => {
  const access = { ...login(), attach: vi.fn() };
  access.open.mockResolvedValue({ author: 'Bob', openId: 'read-id', delivery: 'delivery-id',
    attachment: { ...file('Report'), ...patch }, sessions: ['second'] });
  render(<CouncilAttachments access={access} />);
  await join();
  click('Open shared attachment');
  await screen.findByText('Attachment unavailable');
  expect(screen.queryByRole('button', { name: /^Attach to/ })).toBeNull();
});

it('previews a document and attaches a copy with its author and version', async () => {
  const access = { ...login(), attach: vi.fn(async (_id: string, _file: PendingAttachment) => 'added' as const) };
  render(<CouncilAttachments access={access} />);
  await join();
  click('Open shared attachment');
  fireEvent.click(await screen.findByRole('button', { name: 'Open Shared text.txt' }));
  await screen.findByText('Shared text');
  click('Close Shared text.txt');
  click('Attach to Second session');
  await screen.findByText('Attached to Second session');
  expect(access.attach).toHaveBeenCalledExactlyOnceWith('second', expect.objectContaining({
    filename: 'Shared text.txt', origin: { author: 'Bob', delivery: 'delivery-id', version: 1 },
  }));
});

async function check() {
  click('Check invitations');
  await screen.findByRole('button', { name: 'Join Council' });
}

function choose() {
  fireEvent.click(screen.getByRole('checkbox', { name: 'Second session' }));
}

async function join() {
  await check();
  choose();
  click('Join Council');
  fireEvent.click(await screen.findByRole('button', { name: 'Shared Space Report' }));
  await screen.findByRole('button', { name: 'Open shared attachment' });
}

it('checks the same membership through both links and clears stale content on denial', async () => {
  const access = login();
  render(<CouncilAttachments access={access} />);
  await join();
  expect(access.visit).toHaveBeenCalledWith('space-id', 'second');
  click('Back to sessions');
  expect(screen.queryByText('First session')).toBeNull();
  click('Spaces');
  click('Open Report from session');
  await screen.findByText('Open shared attachment');
  expect(access.visit).toHaveBeenLastCalledWith('space-id', 'second');
  click('Open shared attachment');
  await screen.findByRole('button', { name: 'Open Shared text.txt' });
  click('Back to sessions');
  expect(screen.queryByRole('button', { name: 'Open Shared text.txt' })).toBeNull();
  expect(screen.getByRole('button', { name: 'Spaces', expanded: false })).toBeTruthy();
  click('Spaces');
  access.visit.mockResolvedValueOnce(false);
  click('Shared Space Report');
  await screen.findByText('Space unavailable');
  expect(screen.queryByText('Report')).toBeNull();
  expect(screen.queryByText('Second session')).toBeNull();
  expect(access.open).toHaveBeenCalledTimes(1);
});

it('shows who invited this session and waits for both consent and a read request', async () => {
  const access = login();
  render(<CouncilAttachments access={access} />);
  expect(access.check).not.toHaveBeenCalled();
  await check();
  expect(screen.getByText(/Bob/)).toBeTruthy();
  expect(screen.getByText('Report')).toBeTruthy();
  expect(screen.getByRole('button', { name: 'Join Council' })).toBeDisabled();
  expect(screen.getByText(/prior history/)).toBeTruthy();
  expect(screen.queryByText(/private-ticket/)).toBeNull();
  click('Decline');
  await screen.findByText('Invitation declined');
  expect(access.decide).toHaveBeenCalledWith(invitation.ticket, null);
  expect(screen.queryByText(/Bob/)).toBeNull();
  await join();
  expect(access.open).not.toHaveBeenCalled();
  click('Open shared attachment');
  await screen.findByRole('button', { name: 'Open Shared text.txt' });
  expect(access.open).toHaveBeenCalledTimes(1);
  // Without a host that owns the drafts there is nowhere to attach.
  expect(screen.queryByRole('button', { name: /^Attach to/ })).toBeNull();
});

it('attaches a separate copy only to each chosen session, also with equal titles', async () => {
  const access = { ...login(), attach: vi.fn(async (_id: string, _file: PendingAttachment) => 'added' as const) };
  access.check.mockResolvedValueOnce({ ...invitation, sessions: invitation.sessions.map(s => ({ ...s, name: 'Report' })) });
  access.open.mockResolvedValue({ ...await access.open(), sessions: ['first', 'second'] });
  render(<CouncilAttachments access={access} />);
  await check();
  fireEvent.click(screen.getByRole('checkbox', { name: 'Report (second)' }));
  fireEvent.click(screen.getByRole('checkbox', { name: 'Report (first)' }));
  click('Join Council');
  const row = await screen.findByRole('group', { name: 'Report (second)' });
  fireEvent.click(within(row).getByRole('button', { name: 'Open Report from session' }));
  fireEvent.click(await screen.findByText('Open shared attachment'));
  fireEvent.click(await screen.findByRole('button', { name: 'Attach to Report (second)' }));
  await screen.findByText('Attached to Report (second)');
  expect(access.attach.mock.calls.map(([id]) => id)).toEqual(['second']);
  click('Attach to Report (first)');
  await screen.findByText('Attached to Report (first)');
  const [one, two] = access.attach.mock.calls;
  expect([one[0], two[0]]).toEqual(['second', 'first']);
  expect(one[1].id).not.toBe(two[1].id);
});

it('reports a repeated, full or failed attach once and keeps the cause private', async () => {
  const access = { ...login(), attach: vi.fn(async (): Promise<'added' | 'present' | 'full'> => 'present') };
  render(<CouncilAttachments access={access} />);
  await join();
  click('Open shared attachment');
  const attach = await screen.findByRole('button', { name: 'Attach to Second session' });
  fireEvent.click(attach);
  fireEvent.click(attach);
  await screen.findByText('Already attached to Second session');
  expect(access.attach).toHaveBeenCalledTimes(1);
  access.attach.mockResolvedValueOnce('full');
  fireEvent.click(attach);
  await screen.findByText('No room for another file in Second session');
  access.attach.mockRejectedValueOnce(new Error('/private/path'));
  fireEvent.click(attach);
  await screen.findByText('Could not attach the file. Try again.');
  expect(screen.queryByText(/private\/path/)).toBeNull();
});

async function reopen() {
  click('Back to sessions');
  click('Shared Space Report');
  await screen.findByText('Open shared attachment');
  expect(screen.queryByRole('button', { name: /^(Resume|View reply)/ })).toBeNull();
  click('Open shared attachment');
}

it.each([
  { sessions: ['first'], expected: 'Attachment unavailable' },
  { sessions: ['second', 'unknown'], expected: 'Attachment unavailable' },
  { sessions: ['second', 'second'], expected: 'Attachment unavailable' },
  { sessions: [], expected: 'Read only' },
])('never attaches to an unlinked, stale or absent target %#', async ({ sessions, expected }) => {
  const access = { ...login(), attach: vi.fn(async () => 'added' as const) };
  access.open.mockResolvedValue({ author: 'Bob', openId: 'read-id', delivery: 'delivery-id', attachment: file('Read only'), sessions });
  render(<CouncilAttachments access={access} />);
  await join();
  click('Open shared attachment');
  if (expected === 'Read only') await screen.findByRole('button', { name: 'Open Read only.txt' });
  else await screen.findByText(expected);
  expect(screen.queryByRole('button', { name: /^Attach to/ })).toBeNull();
  expect(access.attach).not.toHaveBeenCalled();
});

it('resets consent and ignores late replies after login changes', async () => {
  let resolve!: (note: { author: string; openId: string; delivery: string; attachment: ReturnType<typeof file>; sessions: string[] }) => void;
  const first = login();
  first.open.mockImplementation(() => new Promise<{ author: string; openId: string; delivery: string; attachment: ReturnType<typeof file>; sessions: string[] }>(done => { resolve = done; }));
  const view = render(<CouncilAttachments access={first} />);
  await join();
  click('Open shared attachment');
  click('Open shared attachment');
  expect(first.open).toHaveBeenCalledTimes(1);
  const next = login();
  view.rerender(<CouncilAttachments access={next} />);
  await act(async () => resolve({ author: 'Bob', openId: 'read-id', delivery: 'delivery-id', attachment: file('Old note'), sessions: ['second'] }));
  expect(screen.queryByRole('button', { name: 'Open Old note.txt' })).toBeNull();
  expect(screen.queryByText('Open shared attachment')).toBeNull();
  await join();
  click('Open shared attachment');
  await screen.findByRole('button', { name: 'Open Shared text.txt' });
  view.rerender(<CouncilAttachments access={login()} />);
  expect(screen.queryByRole('button', { name: 'Open Shared text.txt' })).toBeNull();
});

it('blocks duplicate decisions and ignores a late acceptance after login changes', async () => {
  const access = login();
  let resolve!: () => void;
  access.decide.mockImplementation(() => new Promise<string>(done => { resolve = () => done('space-id'); }));
  const view = render(<CouncilAttachments access={access} />);
  await check();
  choose();
  click('Join Council');
  click('Decline');
  expect(access.decide).toHaveBeenCalledTimes(1);
  view.rerender(<CouncilAttachments access={login()} />);
  await act(async () => resolve());
  expect(screen.queryByText('Open shared attachment')).toBeNull();
  expect(screen.queryByText(/Bob/)).toBeNull();
  expect(access.open).not.toHaveBeenCalled();
});

it('allows rechecking after empty or failed checks and never exposes error details', async () => {
  const access = login();
  const error = new Error('/private/path');
  access.check.mockResolvedValueOnce(null).mockRejectedValueOnce(error);
  access.decide.mockRejectedValueOnce(error);
  access.open.mockRejectedValueOnce(error);
  render(<CouncilAttachments access={access} />);
  click('Check invitations');
  await screen.findByText('No pending invitations');
  click('Check invitations');
  await screen.findByText('Could not check invitations');
  await check();
  choose();
  click('Join Council');
  await screen.findByText('Could not confirm your choice');
  expect(access.open).not.toHaveBeenCalled();
  expect(screen.queryByText('Open shared attachment')).toBeNull();
  await join();
  click('Open shared attachment');
  await screen.findByText('Attachment unavailable');
  expect(screen.queryByText('/private/path')).toBeNull();
});

it('drops invitations fetched under an earlier login', async () => {
  const access = login();
  let resolve!: (value: typeof invitation) => void;
  access.check.mockImplementation(() => new Promise<typeof invitation>(done => { resolve = done; }));
  const view = render(<CouncilAttachments access={access} />);
  click('Check invitations');
  click('Check invitations');
  expect(access.check).toHaveBeenCalledTimes(1);
  view.rerender(<CouncilAttachments access={login()} />);
  await act(async () => resolve(invitation));
  expect(screen.queryByText(/Bob/)).toBeNull();
  expect(screen.queryByText('Join Council')).toBeNull();
  expect(access.decide).not.toHaveBeenCalled();
});

it('requires a new choice after switching logins even for a single session', async () => {
  const view = render(<CouncilAttachments access={login()} />);
  await check();
  choose();
  const next = login();
  next.check.mockResolvedValueOnce({ ...invitation, sessions: invitation.sessions.slice(1) });
  view.rerender(<CouncilAttachments access={next} />);
  await check();
  expect(screen.getByRole('checkbox', { checked: false })).toBeTruthy();
  click('Join Council');
  expect(next.decide).not.toHaveBeenCalled();
  choose();
  click('Join Council');
  fireEvent.click(await screen.findByRole('button', { name: 'Shared Space Report' }));
  await screen.findByRole('button', { name: 'Open shared attachment' });
  expect(next.decide).toHaveBeenCalledWith(invitation.ticket, ['second']);
});

it('allows declining without a session', async () => {
  const access = login();
  access.check.mockResolvedValueOnce({ ...invitation, sessions: [] });
  render(<CouncilAttachments access={access} />);
  await check();
  expect(screen.getByText('No eligible sessions available.')).toBeVisible();
  expect(screen.queryByRole('checkbox')).toBeNull();
  click('Join Council');
  expect(access.decide).not.toHaveBeenCalled();
  click('Decline');
  await screen.findByText('Invitation declined');
  expect(access.decide).toHaveBeenCalledWith(invitation.ticket, null);
});

it.each([

  { sessions: [{ id: ' ', name: 'Blank ID' }] },
  { sessions: [{ id: 'first', name: ' ' }] },
  { sessions: [{ id: 'first', name: 'One' }, { id: 'first', name: 'Two' }] },
])('blocks joining with an invalid session list %#', async ({ sessions }) => {
  const access = login();
  access.check.mockResolvedValueOnce({ ...invitation, sessions });
  render(<CouncilAttachments access={access} />);
  click('Check invitations');
  await screen.findByText('Could not check invitations');
  expect(screen.queryByText('Join Council')).toBeNull();
  expect(access.decide).not.toHaveBeenCalled();
  expect(access.open).not.toHaveBeenCalled();
});

function managedLogin() {
  return {
    ...login(),
    attach: vi.fn(async () => 'added' as const),
    manage: vi.fn(async (_space: string) => ({
      ticket: 'manage-ticket', sessions: invitation.sessions, linked: ['second'],
    })),
    replace: vi.fn(async (_ticket: string, _sessions: string[]) => true),
  };
}

async function manage() {
  click('Manage sessions');
  await screen.findByText('Save sessions');
}

async function saveSessions() {
  click('Save sessions');
  await screen.findByRole('button', { name: 'Manage sessions' });
}

it('follows link changes and offers only sessions that the gateway allows', async () => {
  const access = managedLogin();
  render(<CouncilAttachments access={access} />);
  await join();
  click('Back to sessions');
  await manage();
  expect(access.manage).toHaveBeenCalledWith('space-id');
  fireEvent.click(screen.getByRole('checkbox', { name: 'First session', checked: false }));
  await saveSessions();
  expect(access.replace).toHaveBeenCalledWith('manage-ticket', ['second', 'first']);
  click('Shared Space Report');
  fireEvent.click(await screen.findByText('Open shared attachment'));
  await screen.findByRole('button', { name: 'Attach to Second session' });
  expect(screen.queryByRole('button', { name: 'Attach to First session' })).toBeNull();
  click('Back to sessions');
  access.manage.mockResolvedValueOnce({ ticket: 'drop', sessions: invitation.sessions, linked: ['first', 'second'] });
  await manage();
  fireEvent.click(screen.getByRole('checkbox', { name: 'First session' }));
  choose();
  await saveSessions();
  expect(access.replace).toHaveBeenLastCalledWith('drop', []);
  expect(screen.getByText('No sessions linked')).toBeTruthy();
  expect(screen.queryByRole('button', { name: 'Shared Space Report' })).toBeNull();
  access.manage.mockResolvedValueOnce({ ticket: 'restore', sessions: invitation.sessions, linked: [] });
  await manage();
  choose();
  await saveSessions();
  click('Open Report from session');
  fireEvent.click(await screen.findByText('Open shared attachment'));
  await screen.findByRole('button', { name: 'Attach to Second session' });
  expect(access.attach).not.toHaveBeenCalled();
});

it('allows a fresh check of linked sessions after a stale shortcut is denied', async () => {
  const access = managedLogin();
  render(<CouncilAttachments access={access} />);
  await join();
  click('Back to sessions');
  access.visit.mockResolvedValueOnce(false);
  click('Shared Space Report');
  await screen.findByText('Space unavailable');
  expect(screen.queryByText('Second session')).toBeNull();
  access.manage.mockResolvedValueOnce({ ticket: 'new', sessions: invitation.sessions, linked: [] });
  await manage();
  click('Cancel');
  expect(screen.getByText('No sessions linked')).toBeTruthy();
  expect(access.open).not.toHaveBeenCalled();
});

it('cancels unsaved choices and refreshes the actual links', async () => {
  const access = managedLogin();
  access.manage.mockResolvedValueOnce({ ticket: 'current', sessions: invitation.sessions, linked: ['first'] });
  render(<CouncilAttachments access={access} />);
  await join();
  click('Back to sessions');
  await manage();
  choose();
  click('Cancel');
  expect(screen.getByRole('group', { name: 'First session' })).toBeTruthy();
  expect(screen.queryByRole('group', { name: 'Second session' })).toBeNull();
  expect(access.replace).not.toHaveBeenCalled();
});

it.each([
  { linked: ['unknown'] },
  { linked: ['second', 'second'] },
  { ticket: ' ' },
  { sessions: [invitation.sessions[1], invitation.sessions[1]] },
])('closes stale links on invalid management response %#', async invalid => {
  const access = managedLogin();
  access.manage.mockResolvedValueOnce({ ticket: 'ticket', sessions: invitation.sessions, linked: ['second'], ...invalid });
  render(<CouncilAttachments access={access} />);
  await join();
  click('Back to sessions');
  click('Manage sessions');
  await screen.findByText('Sessions unavailable');
  expect(screen.queryByRole('button', { name: 'Shared Space Report' })).toBeNull();
  expect(screen.queryByRole('checkbox')).toBeNull();
  expect(access.replace).not.toHaveBeenCalled();
});

it('blocks repeat updates and requires a fresh list after failed management or save', async () => {
  const access = managedLogin();
  access.manage.mockRejectedValueOnce(new Error('secret'));
  access.replace.mockResolvedValueOnce(false);
  render(<CouncilAttachments access={access} />);
  await join();
  click('Back to sessions');
  click('Manage sessions');
  click('Manage sessions');
  await screen.findByText('Sessions unavailable');
  expect(access.manage).toHaveBeenCalledTimes(1);
  expect(screen.queryByText('secret')).toBeNull();
  await manage();
  choose();
  click('Save sessions');
  click('Save sessions');
  await screen.findByText('Sessions unavailable');
  expect(access.replace).toHaveBeenCalledTimes(1);
  expect(screen.queryByRole('button', { name: 'Open Report from session' })).toBeNull();
});

it.each([
  ['plot.png', 'image/png', 'image', '[data-image]'],
  ['report.csv', 'text/csv', 'Name,Value\nTotal,17', 'button[aria-label="Open report.csv"]'],
  ['memo.m4a', 'audio/mp4', 'audio', 'audio'],
  ['clip.mp4', 'video/mp4', 'video', 'video'],
  ['result.zip', 'application/zip', 'zip', 'button[aria-label="Download result.zip"]'],
])('uses the conversation control for %s and clears it on denial', async (filename, media_type, content, selector) => {
  const access = { ...login(), attach: vi.fn() };
  access.open.mockResolvedValueOnce({
    author: 'Bob', openId: 'read-id', delivery: 'delivery-id', sessions: ['second'],
    attachment: { filename, media_type, version: 1, size: content.length, base64: btoa(content) },
  });
  const { container } = render(<CouncilAttachments access={access} />);
  await join();
  click('Open shared attachment');
  await screen.findByText('Version 1');
  expect(container.querySelector(selector)).toBeInTheDocument();
  expect(screen.queryByRole('button', { name: /^Attach to/ })).toBeNull();
  expect(screen.getByText('Preview only. This format cannot be attached.')).toBeVisible();
  access.open.mockRejectedValueOnce(new Error('Denied'));
  await reopen();
  await screen.findByText('Attachment unavailable');
  expect(container.querySelector(selector)).toBeNull();
  expect(screen.queryByText('Attach to Second session')).toBeNull();
  expect(access.attach).not.toHaveBeenCalled();
});

it.each([btoa('a\0b'), '/w=='])('rejects invalid text bytes before preview or dispatch %s', async base64 => {
  const access = { ...login(), attach: vi.fn() };
  access.open.mockResolvedValueOnce({
    author: 'Bob', openId: 'read-id', delivery: 'delivery-id', sessions: ['second'],
    attachment: { ...file('Report'), size: atob(base64).length, base64 },
  });
  render(<CouncilAttachments access={access} />);
  await join();
  click('Open shared attachment');
  await screen.findByText('Attachment unavailable');
  expect(screen.queryByRole('button', { name: /^Attach to/ })).toBeNull();
  expect(access.attach).not.toHaveBeenCalled();
});

function grant() {
  return {
    provider: 'Report tools',
    expires_at: Date.now() + 30000,
    run: vi.fn(async () => ({ activations: 42, model_calls: 0 })),
  };
}

async function opened(check?: ReturnType<typeof grant> & { revoke?: () => Promise<boolean> }) {
  const account = login();
  const access = { ...account, attach: vi.fn(), open: async () => ({ ...await account.open(), check }) };
  const view = render(<CouncilAttachments access={access} />);
  await join();
  expect(screen.queryByText('Report tools')).toBeNull();
  click('Open shared attachment');
  await screen.findByText('Version 1');
  return { ...view, access };
}

it('checks only the open attachment on demand', async () => {
  const check = grant();
  const { access } = await opened(check);
  expect(screen.getByText('Only Shared text.txt')).toBeVisible();
  expect(document.querySelector('time')).toHaveAttribute('datetime', new Date(check.expires_at).toISOString());
  expect(screen.queryByRole('button', { name: 'Revoke access' })).toBeNull();
  expect(check.run).not.toHaveBeenCalled();
  click('Check result');
  expect(screen.getByText('Checking result…')).toBeVisible();
  expect(screen.getByRole('button', { name: 'Check result' })).toBeDisabled();
  await screen.findByText('Check complete');
  expect(check.run).toHaveBeenCalledExactlyOnceWith();
  expect(screen.queryByText('42 activations')).toBeNull();
  click('Activity');
  expect(screen.getByText('42 activations')).toBeVisible();
  expect(screen.getByText('0 model calls')).toBeVisible();
  expect(access.attach).not.toHaveBeenCalled();
});

it('hides the action and receipt after an explicit revoke', async () => {
  const revoke = vi.fn(async () => true);
  await opened({ ...grant(), revoke });
  click('Check result');
  await screen.findByText('Check complete');
  click('Activity');
  click('Revoke access');
  await screen.findByText('Access revoked');
  expect(revoke).toHaveBeenCalledTimes(1);
  expect(screen.queryByText('42 activations')).toBeNull();
  expect(screen.queryByText('Report tools')).toBeNull();
  expect(screen.queryByText('Check result')).toBeNull();
  expect(screen.getByRole('button', { name: 'Attach to Second session' })).toBeVisible();
});

it.each([undefined, { ...grant(), expires_at: 1 }, { ...grant(), expires_at: NaN }, { ...grant(), provider: '  ' }])(
  'hides unavailable grants without hiding the attachment %#', async check => {
    await opened(check);
    expect(screen.queryByText('Check result')).toBeNull();
    expect(screen.getByRole('button', { name: 'Open Shared text.txt' })).toBeVisible();
  },
);

it('checks expiry on click even when the timer is late', async () => {
  const check = grant();
  await opened(check);
  vi.useFakeTimers({ toFake: ['Date'] });
  try {
    vi.setSystemTime(check.expires_at);
    click('Check result');
    expect(check.run).not.toHaveBeenCalled();
    expect(screen.queryByText('Report tools')).toBeNull();
  } finally {
    vi.useRealTimers();
  }
});

it('drops late results after switching accounts', async () => {
  const check = grant();
  let resolve!: (value: { activations: number; model_calls: number }) => void;
  check.run.mockImplementation(() => new Promise(done => { resolve = done; }));
  const view = await opened(check);
  click('Check result');
  view.rerender(<CouncilAttachments access={login()} />);
  await act(async () => resolve({ activations: 42, model_calls: 0 }));
  expect(screen.queryByText('Activity')).toBeNull();
  expect(screen.queryByText('Report tools')).toBeNull();
});

it.each([{ activations: -1, model_calls: 0 }, { activations: 42, model_calls: 1 }, null])(
  'rejects invalid receipts and hides error details %#', async result => {
    const check = grant();
    if (result) check.run.mockResolvedValue(result);
    else check.run.mockRejectedValue(new Error('private details'));
    await opened(check);
    click('Check result');
    await screen.findByText('Check unavailable');
    expect(screen.queryByText('Activity')).toBeNull();
    expect(screen.queryByText('private details')).toBeNull();
    expect(screen.queryByText('Check result')).toBeNull();
  },
);

it('hides the check on expiry even when the response arrives later', async () => {
  const check = grant();
  let resolve!: (value: { activations: number; model_calls: number }) => void;
  check.run.mockImplementation(() => new Promise(done => { resolve = done; }));
  vi.useFakeTimers({ toFake: ['Date', 'setTimeout', 'clearTimeout'] });
  try {
    const access = login();
    render(<CouncilAttachments access={{ ...access, open: async () => ({ ...await access.open(), check }) }} />);
    await act(async () => click('Check invitations'));
    choose();
    await act(async () => click('Join Council'));
    await act(async () => click('Shared Space Report'));
    await act(async () => click('Open shared attachment'));
    click('Check result');
    expect(screen.getByText('Checking result…')).toBeVisible();
    act(() => vi.advanceTimersByTime(31000));
    expect(screen.queryByText('Report tools')).toBeNull();
    await act(async () => resolve({ activations: 42, model_calls: 0 }));
    expect(screen.queryByText('Activity')).toBeNull();
    expect(screen.queryByText('Check result')).toBeNull();
  } finally {
    vi.useRealTimers();
  }
});

it('does not claim that a failed revoke succeeded or keep the stale action', async () => {
  const check = grant();
  await opened({ ...check, revoke: async () => false });
  click('Revoke access');
  await screen.findByText('Could not confirm revocation');
  expect(screen.queryByText('Access revoked')).toBeNull();
  expect(screen.queryByText('Check result')).toBeNull();
  expect(check.run).not.toHaveBeenCalled();
});


async function openedFor(attach: (session: string, file: PendingAttachment) => Promise<'added' | 'present' | 'full'>) {
  const access = { ...login(), attach };
  const view = render(<CouncilAttachments access={access} />);
  await join();
  click('Open shared attachment');
  await screen.findByRole('button', { name: 'Attach to Second session' });
  return view;
}

it('attaches one copy to the chosen session at once, with its author and version', async () => {
  const attach = vi.fn(async (_session: string, _file: PendingAttachment) => 'added' as const);
  await openedFor(attach);
  click('Attach to Second session');
  await screen.findByText('Attached to Second session');
  expect(attach).toHaveBeenCalledOnce();
  const [session, copy] = attach.mock.calls[0];
  expect(session).toBe('second');
  expect(copy).toMatchObject({
    filename: 'Shared text.txt', origin: { author: 'Bob', delivery: 'delivery-id', version: 1 },
  });
  expect(screen.queryByRole('textbox')).toBeNull();
});

it.each([
  ['full', 'No room for another file in Second session'],
  ['present', 'Already attached to Second session'],
] as const)('says when the draft is %s', async (outcome, message) => {
  await openedFor(async () => outcome);
  click('Attach to Second session');
  expect(await screen.findByText(message)).toBeVisible();
});

it('keeps a failure private and allows another try', async () => {
  const attach = vi.fn<(session: string, file: PendingAttachment) => Promise<'added'>>()
    .mockRejectedValueOnce(new Error('/private/path')).mockResolvedValueOnce('added');
  await openedFor(attach);
  click('Attach to Second session');
  await screen.findByText('Could not attach the file. Try again.');
  expect(screen.queryByText(/private/)).toBeNull();
  click('Attach to Second session');
  await screen.findByText('Attached to Second session');
});

it('ignores a repeated click and a late result after the login changes', async () => {
  let resolve!: (outcome: 'added') => void;
  const attach = vi.fn(() => new Promise<'added'>(done => { resolve = done; }));
  const view = await openedFor(attach);
  click('Attach to Second session');
  click('Attach to Second session');
  expect(attach).toHaveBeenCalledOnce();
  view.rerender(<CouncilAttachments access={login()} />);
  await act(async () => resolve('added'));
  expect(screen.queryByText(/^Attached/)).toBeNull();
});
